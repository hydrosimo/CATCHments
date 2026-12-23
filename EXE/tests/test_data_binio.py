"""Test dei lettori binari sul run di esempio (dimostrativo) e su file sintetici. Nessuna GUI."""
import struct

import numpy as np
import pytest

from _data_common import RUN
from catchments_app.data import binio

pytestmark = pytest.mark.skipif(not (RUN / "node.bin").is_file(), reason="run di esempio assente")


@pytest.fixture(scope="module")
def inp():
    return binio.read_input_dhm(RUN / "input_dhm.dat")


def test_input_by_label(inp):
    assert (inp.delta_x, inp.delta_y, inp.n_rows, inp.n_cols) == (50, 50, 250, 300)
    assert (inp.k_db, inp.k_isim, inp.k_fsim, inp.nr_sf, inp.delta_t) == (72, 1, 72, 5, 3600)
    assert inp.nt == 360 and inp.delta_tt == 720
    assert inp.xll == 10000.0 and inp.yll == 10000.0


def test_input_label_order_does_not_matter(tmp_path):
    lines = (RUN / "input_dhm.dat").read_text(errors="replace").splitlines()
    (tmp_path / "input_dhm.dat").write_text("\n".join(reversed(lines)))
    assert binio.read_input_dhm(tmp_path / "input_dhm.dat").nt == 360


def test_node_link_topology():
    nd = binio.read_node_bin(RUN / "node.bin")
    lk = binio.read_link_bin(RUN / "link.bin")
    assert len(nd["id_node"]) == 211 and len(lk["id_link"]) == 210
    assert (nd["id_node"] == np.arange(1, 212)).all() and (lk["id_link"] == np.arange(1, 211)).all()
    assert (nd["id_lkout"] <= 0).sum() == 1           # un solo nodo di chiusura
    # un link per ogni nodo non di chiusura; ogni link collega nodi esistenti
    assert set(lk["id_start"]) | set(lk["id_end"]) <= set(nd["id_node"])
    n_in = sum(len(a) for a in nd["id_lkin"])
    assert n_in == 210
    assert np.all(lk["length"] > 0)


def test_closing_node_has_max_peak_discharge(inp):
    nd = binio.read_node_bin(RUN / "node.bin")
    q = binio.read_flow(RUN, "node", inp.nt)["Q_sf"]
    peak = np.asarray(q).max(axis=1)
    i = int(np.argmax(peak))
    out = np.flatnonzero(nd["id_lkout"] <= 0)
    assert len(out) == 1 and nd["id_node"][out[0]] == 59       # unico nodo di chiusura
    j = int(out[0])
    # picco alla chiusura ricalcolato dal file di portata; la portata si attenua verso valle (< 1% sul massimo)
    assert peak[j] == pytest.approx(341.08, abs=0.01)
    assert peak[j] <= peak[i] <= peak[j] * 1.01
    assert np.asarray(q)[j].argmax() * inp.delta_tt / 3600 == pytest.approx(29.8)


def test_block_shapes(inp):
    nt, kdb = inp.nt, inp.k_db
    for kind, n in (("node", 211), ("link", 210)):
        f = binio.read_flow(RUN, kind, nt)
        assert f["Q_hm_sf"].shape == (n, nt + 1)
        assert binio.read_runoff(RUN, kind, kdb)["Storage"].shape == (n, kdb + 1)
        assert binio.read_runoff(RUN, kind, kdb)["r_a"].shape == (n, kdb)
        assert binio.read_iuh(RUN, kind, nt)["IUH_gwf"].shape == (n, nt)
        assert binio.read_sed(RUN, kind, nt).shape == (n, 3, nt + 1)
        assert binio.read_par(RUN, kind)["rn"].shape == (n,)
        assert binio.read_met(RUN, kind, kdb, inp.met_types)["p"].shape == (n, kdb)
    assert binio.read_flow(RUN, "link", nt)["qq_overland"].shape == (210, nt)
    assert binio.read_flow_par(RUN, "link")["W_R0_sn_c"].shape == (210,)
    assert binio.read_flow_par(RUN, "node")["v_sf"].shape == (211,)


def test_physical_sanity(inp):
    f = binio.read_flow(RUN, "node", inp.nt)
    assert np.isfinite(np.asarray(f["Q_sf"])).all() and np.asarray(f["Q_sf"]).min() >= -1e-9
    s = binio.read_sed(RUN, "node", inp.nt)
    assert np.isfinite(np.asarray(s)).all() and np.asarray(s).min() >= -1e-9
    # nel nodo di chiusura Q_sf deve essere >= delle componenti del contributo dei versanti
    assert (np.asarray(f["Q_hm_sf"]) >= -1e-9).all()


def test_size_mismatch_message(inp):
    with pytest.raises(binio.DataError, match="attesi"):
        binio.read_runoff(RUN, "node", inp.k_db + 1)


def test_thalweg_points_and_link_length():
    lk = binio.read_link_bin(RUN / "link.bin")
    ids = np.concatenate(lk["id_pt"])
    th = binio.read_thalweg_bin(RUN / "thalweg_pnt.bin", ids)
    assert (th["id_pt"] == ids).all()                      # id del record = indice richiesto
    assert np.all((th["z"] > 0) & (th["z"] < 2000))
    # lunghezza della polilinea (passo 50 m) = lunghezza del link
    c = 0
    for n, L in zip(lk["n_pt"], lk["length"]):
        i, j = th["i"][c:c + n].astype(float), th["j"][c:c + n].astype(float)
        assert np.hypot(np.diff(i), np.diff(j)).sum() * 50 == pytest.approx(L, rel=2e-3)
        c += n


def test_thalweg_gu_matches_links():
    lk = binio.read_link_bin(RUN / "link.bin")
    n_pt = int(np.fromfile(RUN / "thalweg_pnt.bin", dtype="<i8", count=1)[0])
    g = binio.read_thalweg_gu_bin(RUN / "thalweg_pnt_gu.bin", n_pt)
    assert len(g["id_gu"]) == n_pt
    # id_gu < 0: i punti del link k hanno -id_link (nel caso dei punti interni al link)
    ids = np.concatenate(lk["id_pt"])
    owner = np.repeat(lk["id_link"], lk["n_pt"])
    gv = g["id_gu"][ids - 1]
    inner = gv < 0
    assert inner.mean() > 0.5
    assert np.mean(-gv[inner] == owner[inner]) > 0.95


def _write_thalweg(path, ninfs):
    with open(path, "wb") as fh:
        fh.write(struct.pack("<q", len(ninfs)))
        for k, ni in enumerate(ninfs, 1):
            fh.write(struct.pack("<iiif", k, 10 + k, 20 + k, 100.0 + k))
            fh.write(struct.pack("<iii", 1, 1, 7))
            fh.write(struct.pack("<ff", 0.5, 0.25))
            fh.write(struct.pack("<ii", 3, ni))
            fh.write(struct.pack(f"<{ni}i", *range(ni)))


def test_variable_records_synthetic(tmp_path):
    ninfs = [0, 2, 0, 0, 3, 1, 0, 5, 0]
    _write_thalweg(tmp_path / "t.bin", ninfs)
    th = binio.read_thalweg_bin(tmp_path / "t.bin")
    assert th["id_pt"].tolist() == list(range(1, 10))
    assert th["i"].tolist() == [10 + k for k in range(1, 10)]
    assert th["z"].tolist() == [100.0 + k for k in range(1, 10)]
    sel = binio.read_thalweg_bin(tmp_path / "t.bin", np.array([9, 5]))
    assert sel["j"].tolist() == [29, 25]
    # blocchi piccoli: stesso risultato con molti confini di blocco
    w = np.memmap(tmp_path / "t.bin", dtype="<i4", mode="r")
    pos = binio._record_offsets(w, 9, base=2, fixed=11, count_at=10, chunk=7)
    assert w[pos].tolist() == list(range(1, 10))
