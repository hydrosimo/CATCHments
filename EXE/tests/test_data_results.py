"""Test di RunResults/Network sul run di esempio, con confronto contro sed_link_summary.csv,
il bilancio di sf_sed.log e il picco di portata noto. Nessuna GUI."""
import numpy as np
import pytest

from _data_common import RUN
from catchments_app.core.dat_io import read_dat
from catchments_app.data import RunResults, Network, binio

pytestmark = pytest.mark.skipif(not (RUN / "node.bin").is_file(), reason="run di esempio assente")

OUTLET = 59                # id del nodo di chiusura del progetto dimostrativo
NT = 360                   # intervalli di calcolo (361 istanti), dt = 720 s


def _outlet_row():
    """Indice e serie Q_sf del nodo di chiusura, letti direttamente da node_flow.bin."""
    nd = binio.read_node_bin(RUN / "node.bin")
    j = int(np.flatnonzero(nd["id_lkout"] <= 0)[0])
    assert nd["id_node"][j] == OUTLET
    return j, np.asarray(binio.read_flow(RUN, "node", NT)["Q_sf"])[j]


PEAK_Q = float(_outlet_row()[1].max())   # ~341.08 m3/s, ricalcolato da node_flow.bin (t = 29.8 h)


@pytest.fixture(scope="module")
def R():
    return RunResults(RUN)


def _csv(name):
    return np.genfromtxt(RUN / name, delimiter=",", names=True)


def test_outlet_and_peak(R):
    assert R.outlet_node_id == OUTLET
    t, q = R.outlet_discharge()
    assert len(t) == R.nt + 1 == NT + 1 and t[-1] == NT * 720
    assert PEAK_Q == pytest.approx(341.08, abs=0.01)
    assert q.max() == pytest.approx(PEAK_Q, rel=1e-9)
    assert t[q.argmax()] / 3600 == pytest.approx(29.8)
    # picco alla chiusura = quello del proprio nodo; la portata non cresce di oltre l'1% a monte
    pk = R.node_peak_Q()
    assert pk[R.network.node_index(OUTLET)] == pytest.approx(PEAK_Q, rel=1e-9) and pk.max() <= PEAK_Q * 1.01
    assert R.link_peak_Q().shape == (210,)
    assert R.link_peak_Q().max() <= PEAK_Q * (1 + 1e-3)
    t2, y2 = R.link_series(100, "Q_out_sf")
    assert y2.max() == pytest.approx(R.link_peak_Q()[R.network.link_index(100)])


def test_network_geometry(R):
    net = R.network_with_geometry()
    assert len(net.nodes) == 211 and len(net.links) == 210
    assert net.outlet_node.id == OUTLET
    arr = net.link_geometry_arrays()
    assert len(arr) == 210 and all(a.shape[1] == 2 and len(a) >= 2 for a in arr)
    xmin, ymin, xmax, ymax = net.bounds()
    # dentro l'estensione del DTM di input_dhm.dat
    assert 10000 <= xmin < xmax <= 10000 + 300 * 50 and 10000 <= ymin < ymax <= 10000 + 250 * 50
    wkt = net.link_geometry_wkt()
    assert wkt[0].startswith("LINESTRING (") and wkt[0].count(",") == len(arr[0]) - 1
    # i link sono contigui: l'ultimo punto di un link coincide col primo del link a valle
    for l in net.links[:50]:
        nxt = [m for m in net.links if m.id_start == l.id_end]
        if nxt:
            assert np.hypot(*(l.xy[-1] - nxt[0].xy[0])) <= 50 * 1.5
    # area cumulata: all'uscita = somma delle aree proprie
    tot = sum(l.area_m2 for l in net.links) + sum(n.area_m2 for n in net.nodes)
    assert net.outlet_node.drained_area_m2 == pytest.approx(tot, rel=1e-9)


def test_summary_matches_csv(R):
    lk, nd = R.sediment_summary_tables()
    c = _csv("sed_link_summary.csv")
    cn = _csv("sed_node_summary.csv")
    assert len(lk) == 210 and len(nd) == 211
    assert (lk["id_link"] == c["id_link"]).all() and (nd["id_node"] == cn["id_node"]).all()
    np.testing.assert_allclose(lk["Y_musle_t"], c["Y_musle_t"], rtol=1e-12)
    np.testing.assert_allclose(lk["area_m2"], c["area_m2"], rtol=1e-12)
    np.testing.assert_allclose(nd["Y_musle_t"], cn["Y_musle_t"], rtol=1e-12)
    for k in (1, 2, 3):
        np.testing.assert_allclose(lk[f"bed_ini_t_c{k}"], c[f"bed_ini_kg_c{k}"] / 1000, rtol=1e-12)
        np.testing.assert_allclose(lk[f"bed_end_t_c{k}"], c[f"bed_end_kg_c{k}"] / 1000, rtol=1e-12)
    np.testing.assert_allclose(lk["dbed_t"], (c["bed_end_kg_c1"] + c["bed_end_kg_c2"] + c["bed_end_kg_c3"]
                                              - c["bed_ini_kg_c1"] - c["bed_ini_kg_c2"] - c["bed_ini_kg_c3"]) / 1000,
                               rtol=1e-9, atol=1e-9)
    # area dei versanti propri letta da link.bin = area del csv
    np.testing.assert_allclose(R.network.link_areas, c["area_m2"], rtol=1e-9)
    # lo spessore equivalente e' limitato dal minimo fisico (letto completamente eroso: -hb0)
    assert lk["dh_m"].min() >= -R.sediment_params()["hb0"] - 1e-9


def test_mass_balance_independent(R):
    b = R.sediment_balance()
    # ricalcolo indipendente dai CSV di sintesi e da node_sed.bin (kg -> t)
    c, cn = _csv("sed_link_summary.csv"), _csv("sed_node_summary.csv")
    hill = (c["Y_musle_t"].sum() + cn["Y_musle_t"].sum())
    bed0 = sum(c[f"bed_ini_kg_c{k}"].sum() for k in (1, 2, 3)) / 1000
    bed1 = sum(c[f"bed_end_kg_c{k}"].sum() for k in (1, 2, 3)) / 1000
    j, _ = _outlet_row()
    exp = np.asarray(binio.read_sed(RUN, "node", NT))[j].sum() * 720 / 1000
    assert b["hillslope_input_t"] == pytest.approx(hill, rel=1e-9)
    assert b["bed_initial_t"] == pytest.approx(bed0, rel=1e-9)
    assert b["bed_final_t"] == pytest.approx(bed1, rel=1e-9)
    assert b["exported_t"] == pytest.approx(exp, rel=1e-9) and exp > 0
    assert b["in_transit_t"] == pytest.approx(hill + bed0 - exp - bed1, abs=1e-6)
    # il residuo (massa in transito) e' piccolo e non negativo rispetto ai termini del bilancio
    assert 0 <= b["in_transit_t"] < 1e-3 * (hill + bed0)


def test_cumulative_export_and_classes(R):
    t, cum = R.cumulative_export()
    assert cum.shape == (3, NT + 1) and R.class_names == ["fini", "sabbia", "ghiaia"]
    assert (np.diff(cum, axis=1) >= -1e-12).all()
    # come read_sed.m: cumsum(Qs)*dt/1000
    qs = R.sediment_series("node", OUTLET)
    np.testing.assert_allclose(cum[:, -1], qs.sum(axis=1) * 720 / 1000)
    d = R.sediment_by_class("node", OUTLET)
    assert set(d) == {"fini", "sabbia", "ghiaia"}
    np.testing.assert_allclose(sum(d.values()), R.node_series(OUTLET, "Qs")[1])
    assert cum.sum(axis=0)[-1] > 5e4


def test_bed_change(R):
    t = R.net_bed_change_per_link()
    c = _csv("sed_link_summary.csv")
    ini = sum(c[f"bed_ini_kg_c{k}"] for k in (1, 2, 3))
    end = sum(c[f"bed_end_kg_c{k}"] for k in (1, 2, 3))
    np.testing.assert_allclose(t["dbed_t"], (end - ini) / 1000, atol=1e-9)
    np.testing.assert_allclose(t["dbed_t_c1"] + t["dbed_t_c2"] + t["dbed_t_c3"], t["dbed_t"], atol=1e-9)
    hb0 = read_dat(RUN / "input_sed.dat").get_float("hb0")
    assert hb0 == pytest.approx(0.3)
    np.testing.assert_allclose(t["dh_m"], hb0 * (end - ini) / ini, rtol=1e-9)


def test_main_stem_profile(R):
    p = R.main_stem_profile()
    net = R.network
    assert len(p.link_ids) >= 3
    assert np.all(np.diff(p.chainage) >= 0)
    assert p.length == pytest.approx(sum(net.link(i).length for i in p.link_ids), rel=1e-9)
    tb = p.table
    # il profilo e' continuo (quota di valle di un tratto = quota di monte del successivo)
    np.testing.assert_allclose(tb["z_down_m"][:-1], tb["z_up_m"][1:], atol=1e-6)
    assert tb["z_up_m"][0] > tb["z_down_m"][-1]               # scende verso valle
    # la pendenza calcolata coincide con quella di link.bin (fuori dal link di chiusura)
    # (escluse le pendenze minime imposte nel file e il tratto di chiusura)
    ok = tb["slope_file"][:-1] > 1.0001e-3
    assert ok.sum() >= 8
    np.testing.assert_allclose(tb["slope_calc"][:-1][ok], tb["slope_file"][:-1][ok], rtol=0.12)
    assert (tb["area_km2"][1:] >= tb["area_km2"][:-1]).all()  # area drenata crescente verso valle
    # il tratto di chiusura raccoglie la portata massima dei link dell'asta
    assert tb["Q_peak_m3s"][-1] == pytest.approx(R.link_peak_Q().max(), rel=1e-6)
    # la variazione del letto sull'asta coincide con la tabella per link
    bed = R.net_bed_change_per_link()
    for lid, dh in zip(tb["id_link"], tb["dh_m"]):
        assert dh == pytest.approx(bed.row("id_link", lid)["dh_m"])
    np.testing.assert_allclose(p.z_bed_end - p.z_bed, np.repeat(tb["dh_m"], [np.sum(p.link_of_point == i) for i in tb["id_link"]]))


def test_export_csv(R, tmp_path):
    for what in ("outlet", "link_summary", "node_summary", "bed_change", "profile", "peaks"):
        f = R.export_csv(tmp_path / f"{what}.csv", what)
        assert f.is_file() and f.stat().st_size > 100
    a = np.genfromtxt(tmp_path / "outlet.csv", delimiter=",", names=True)
    assert len(a) == NT + 1 and a["Q_m3s"].max() == pytest.approx(PEAK_Q, rel=1e-5)
    assert a["cum_tot_t"][-1] == pytest.approx(R.sediment_balance()["exported_t"], rel=1e-6)
    f = R.export_csv(tmp_path / "s.csv", "link_series", ids=[1, 2], var="Qs")
    assert np.genfromtxt(f, delimiter=",", names=True).dtype.names == ("t_h", "link1_Qs", "link2_Qs")
    with pytest.raises(ValueError):
        R.export_csv(tmp_path / "x.csv", "link_series")


def test_no_sediment_run(tmp_path):
    """Un run idrologico senza sedimento: le portate funzionano, il sedimento da' un errore chiaro."""
    import shutil
    for f in ("input_dhm.dat", "node.bin", "link.bin", "node_flow.bin", "link_flow.bin"):
        shutil.copy(RUN / f, tmp_path / f)
    r = RunResults(tmp_path)
    assert not r.has_sediment and r.outlet_discharge()[1].max() == pytest.approx(PEAK_Q)
    from catchments_app.data.binio import DataError
    with pytest.raises(DataError, match="sf_sed"):
        r.cumulative_export()
    with pytest.raises(DataError):
        r.network.link_geometry_arrays()      # senza thalweg: messaggio chiaro
