"""Test del nucleo senza GUI: dat_io, schemas, paths, i18n, project, steps (stati), prepare (DTM, meteo, chiusura)."""
import os
import sys
import time
from pathlib import Path

import numpy as np
import pytest

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))

from catchments_app import i18n, paths  # noqa: E402
from catchments_app.core import prepare, schemas, steps  # noqa: E402
from catchments_app.core.dat_io import DatFile, backup_file, read_dat  # noqa: E402
from catchments_app.core.project import Project, ProjectError  # noqa: E402

CATCH = Path(__file__).resolve().parents[1]
EX_RUN = CATCH / "example" / "run"
LM_EX = EX_RUN   # dtm.dat + input_lm.dat del progetto dimostrativo


# ---------------------------------------------------------------- dat_io
@pytest.mark.skipif(not EX_RUN.is_dir(), reason="esempio assente")
@pytest.mark.parametrize("fn", ["input_dhm.dat", "constant_mph.dat", "input_sed.dat"])
def test_roundtrip_byte_identical(fn):
    d = read_dat(EX_RUN / fn)
    assert d.text().encode(d.encoding) == (EX_RUN / fn).read_bytes()


def test_get_set_preserves_layout(tmp_path):
    p = tmp_path / "a.dat"
    p.write_text("! titolo\n----\nGrid spacing =   25  \nrK_1 =   1.5E-06 ! nota\nx = 1.0D-3\n", encoding="utf-8")
    d = read_dat(p)
    assert d.get_float("rk_1") == 1.5e-6 and d.get_float("x") == 1e-3 and d.get_int("grid") == 25
    assert d.items()[1].comment == "! nota"
    assert d.set("rK_1", 2.0e-6)
    assert d.lines[3].startswith("rK_1 =   ") and d.lines[3].endswith("! nota")
    assert not d.set("inesistente", 1)
    assert d.save()                      # primo salvataggio: crea .bak con l'originale
    bak = tmp_path / "a.dat.bak"
    assert "1.5E-06" in bak.read_text()
    d.set("rK_1", 3.0)
    d.save()
    assert "1.5E-06" in bak.read_text()  # il .bak originale non si sovrascrive
    assert not d.save()                  # nessuna modifica: niente scrittura


def test_backup_file_missing(tmp_path):
    assert backup_file(tmp_path / "nonesiste.dat") is None


# ---------------------------------------------------------------- schemas
@pytest.mark.skipif(not EX_RUN.is_dir(), reason="esempio assente")
@pytest.mark.parametrize("fn", ["input_dhm.dat", "constant_mph.dat", "input_sed.dat"])
def test_schema_covers_example_files(fn):
    d = read_dat(EX_RUN / fn)
    assert schemas.unknown_items(fn, d) == []
    assert schemas.validate_dat(fn, d) == []
    assert [i.label.lower() for i in d.items()] == \
        [i.label.lower() for i in DatFile.from_text(schemas.render_default(fn)).items()]


def test_render_defaults_all_files():
    for fn in schemas.INPUT_FILES:
        d = DatFile.from_text(schemas.render_default(fn))
        assert all(d.has(p.key_prefix) for p in schemas.all_params(fn)), fn
        assert schemas.validate_dat(fn, d) == [], fn
        assert all("=" not in ln for sec in schemas.get_schema(fn).sections for ln in sec.header
                   if fn in ("input_dhm.dat", "constant_mph.dat", "input_sed.dat", "input_lm.dat"))


def test_validate_detects_errors():
    d = DatFile.from_text(schemas.render_default("input_sed.dat"))
    d.set("f_hill", "0.5 0.5 0.5")
    d.set("poros", 5)
    msgs = schemas.validate_dat("input_sed.dat", d)
    assert any("somma" in m for m in msgs) and any("poros" in m for m in msgs)


# ---------------------------------------------------------------- paths / i18n
def test_paths_and_i18n():
    assert paths.exe_name("sf").lower().endswith(".exe") == sys.platform.startswith("win")
    if sys.platform.startswith("win") and (paths.bin_dir() / "sf.exe").is_file():
        assert paths.exe_path("sf") is not None
    assert paths.exe_path("programma_inesistente") is None
    assert paths.default_projects_dir().name == "projects"
    assert i18n.tr("Idrologia") == "Idrologia"
    i18n.set_language("en")
    assert i18n.tr("Idrologia") == "Hydrology" and i18n.tr("Ciao {x}", x=1) == "Ciao 1"
    i18n.set_language("it")


# ---------------------------------------------------------------- project / steps (progetto vuoto)
def test_empty_project_status(tmp_path):
    pr = Project.create(tmp_path / "p1", "Prova", "empty")
    assert Project.open(pr.folder).name == "Prova"
    with pytest.raises(ProjectError):
        Project.create(pr.folder, "Di nuovo")
    assert pr.step_status("par_gen") == "missing"       # mancano node.bin ecc.
    assert pr.step_status("landmark") == "missing"      # manca dtm.dat
    st = steps.step_state(pr, "rg")
    assert "node_met.bin" in st.missing_inputs
    assert "rk1_gen" not in steps.plan_hydrology(pr)    # opzionale: non abilitato
    assert steps.plan_hydrology(pr)[0] == "meteo_gen"


def test_stale_logic(tmp_path):
    pr = Project.create(tmp_path / "p2", "Prova", "empty")
    run = pr.run_dir
    t0 = time.time() - 1000
    names = list(steps.GMU_FILES) + ["node_met.bin", "link_met.bin", "node_par.bin", "link_par.bin",
                                     "node_flow_par.bin", "link_flow_par.bin", "node_runoff.bin", "link_runoff.bin",
                                     "node_flow.bin", "link_flow.bin", "node_iuh.bin", "link_iuh.bin"]
    # meteo: input_dhm.dat usa il tipo 3 -> servono le serie
    for v in schemas.METEO_KEYS:
        f = run / "meteo" / v / "input_dhm" / f"{v}.dat"
        f.parent.mkdir(parents=True, exist_ok=True)
        f.write_text("0\n" * 72)
        os.utime(f, (t0, t0))
    for n in names:
        (run / n).write_bytes(b"x")
        os.utime(run / n, (t0 + 100, t0 + 100))
    for n in ("input_dhm.dat", "constant_mph.dat", "input_sed.dat"):
        os.utime(run / n, (t0, t0))
    for n in steps.GMU_FILES:
        os.utime(run / n, (t0, t0))
    assert steps.plan_hydrology(pr) == []
    # dati meteo -> tutta la catena
    now = time.time()
    os.utime(run / "meteo" / "p" / "input_dhm" / "p.dat", (now, now))
    assert steps.plan_hydrology(pr) == ["meteo_gen", "rg", "sf"]
    os.utime(run / "meteo" / "p" / "input_dhm" / "p.dat", (t0, t0))
    # parametri: constant_mph.dat piu' recente -> par_gen, rg, sf ma non meteo_gen
    os.utime(run / "constant_mph.dat", (now, now))
    assert steps.plan_hydrology(pr) == ["par_gen", "rg", "sf"]
    # sedimento: solo input_sed.dat -> solo sf_sed (sed_prepare saltato: manca gu.asc)
    os.utime(run / "constant_mph.dat", (t0, t0))
    for n in ("node_sed.bin", "link_sed.bin", "sed_link_summary.csv", "sed_node_summary.csv"):
        (run / n).write_bytes(b"x")
        os.utime(run / n, (t0 + 200, t0 + 200))
    for n in steps.SED_FACTOR_FILES:
        (run / n).write_text("id,K,LS,C,P\n")
        os.utime(run / n, (t0 + 150, t0 + 150))
    assert steps.plan_sediment(pr) == []
    os.utime(run / "input_sed.dat", (now, now))
    assert steps.plan_sediment(pr) == ["sf_sed"]
    # fattori mancanti senza gu.asc: nota e nessun sed_prepare
    (run / "sed_par_node.csv").unlink()
    notes = []
    os.utime(run / "input_sed.dat", (t0, t0))
    assert steps.plan_sediment(pr, notes=notes) == []
    assert notes and "sed_prepare" in notes[0]


def test_meteo_const_signature(tmp_path):
    pr = Project.create(tmp_path / "p3", "Prova", "empty")
    sig0 = steps.meteo_sig(pr)
    d = pr.dat("constant_mph.dat")
    d.set("Precipitation p", 5.0)
    d.save()
    assert steps.meteo_sig(pr) != sig0
    d.set("Precipitation p", 0.0)
    d.save()
    assert steps.meteo_sig(pr) == sig0


# ---------------------------------------------------------------- prepare: DTM
@pytest.mark.skipif(not (LM_EX / "dtm.dat").is_file(), reason="progetto dimostrativo assente")
def test_import_dtm_matches_example(tmp_path):
    import rasterio
    from rasterio.crs import CRS
    from rasterio.transform import from_origin
    lm = read_dat(LM_EX / "input_lm.dat")
    n, m = lm.get_int("Number of row"), lm.get_int("Number of column")
    dx, xll, yll = lm.get_float("Grid spacing along the x"), lm.get_float("X low left"), lm.get_float("Y low left")
    z = np.loadtxt(LM_EX / "dtm.dat")
    assert z.shape == (n, m)
    tif = tmp_path / "dtm.tif"
    with rasterio.open(tif, "w", driver="GTiff", height=n, width=m, count=1, dtype="float32", crs=CRS.from_epsg(32633),
                       transform=from_origin(xll, yll + n * dx, dx, dx), nodata=-9999.0) as ds:
        ds.write(z.astype("float32"), 1)
    pr = Project.create(tmp_path / "p4", "Prova", "empty")
    out = prepare.import_dtm(pr, tif)
    assert (out["nrows"], out["ncols"], out["xll"], out["yll"]) == (n, m, xll, yll)
    assert "input_lm.dat" in out["written"] and pr.settings["epsg"] == 32633
    z2 = np.loadtxt(pr.run_file("dtm.dat"))
    assert np.allclose(z, z2, atol=0.0051)
    # stesso formato dell'esempio: righe di M valori, prima riga = nord
    first = pr.run_file("dtm.dat").read_text().splitlines()[0].split()
    assert len(first) == m and float(first[0]) == pytest.approx(z[0, 0], abs=0.006)
    # intestazioni uguali all'input_lm.dat dell'esempio
    new_lm = read_dat(pr.run_file("input_lm.dat"))
    for key in ("Grid spacing along the x", "Grid spacing along the y", "Number of row", "Number of column",
                "X low left", "Y low left", "NoData"):
        assert new_lm.get_float(key) == lm.get_float(key), key
    dhm = read_dat(pr.run_file("input_dhm.dat"))
    assert dhm.get_int("Number of column") == m and dhm.get_float("Y low left") == yll
    # reimportazione: i file esistenti vanno in .bak
    prepare.import_dtm(pr, tif)
    assert (pr.run_dir / "dtm.dat.bak").is_file()


def test_import_dtm_asc_nodata(tmp_path):
    asc = tmp_path / "d.asc"
    asc.write_text("ncols 3\nnrows 2\nxllcorner 100.0\nyllcorner 200.0\ncellsize 10\nNODATA_value -9999\n"
                   "1 2 3\n4 -9999 6\n")
    pr = Project.create(tmp_path / "p5", "P", "empty")
    out = prepare.import_dtm(pr, asc)
    assert out["n_valid"] == 5 and out["dx"] == 10
    assert pr.run_file("dtm.dat").read_text().splitlines()[1].split() == ["4.00", "-9999.00", "6.00"]


def test_import_dtm_errors(tmp_path):
    pr = Project.create(tmp_path / "p6", "P", "empty")
    with pytest.raises(prepare.PrepareError):
        prepare.import_dtm(pr, tmp_path / "manca.tif")


# ---------------------------------------------------------------- prepare: meteo
def test_import_meteo_csv(tmp_path):
    pr = Project.create(tmp_path / "p7", "P", "empty")
    csvp = tmp_path / "m.csv"
    csvp.write_text("ora;pioggia;temp\n" + "".join(f"{i};{i * 0.5:.1f};{10 + i * 0.1:.2f}\n" for i in range(48)))
    res = prepare.import_meteo_csv(pr, csvp, {"p": "pioggia", "T_z1": "temp"})
    assert res["n_steps"] == 48 and any("k_db" in n for n in res["notes"])
    lines = (pr.run_dir / "meteo" / "p" / "input_dhm" / "p.dat").read_text().split()
    assert len(lines) == 48 and float(lines[2]) == 1.0
    dhm = read_dat(pr.run_file("input_dhm.dat"))
    assert dhm.get_int("Total number of intervals") == 48 and dhm.get_int("End simulation interval") == 48
    assert dhm.get_int("Precipitation p input type") == 3 and dhm.get_int("Atm pressure p_a input type") == 1
    assert (pr.run_dir / "input_dhm.dat.bak").is_file()
    with pytest.raises(prepare.PrepareError):
        prepare.import_meteo_csv(pr, csvp, {"p": "colonna_inesistente"})
    with pytest.raises(prepare.PrepareError):
        prepare.import_meteo_csv(pr, csvp, {"xx": 0})


# ---------------------------------------------------------------- prepare: chiusura
def test_outlet_from_point(tmp_path):
    import shapefile
    pr = Project.create(tmp_path / "p8", "P", "empty")
    w = shapefile.Writer(str(pr.run_dir / "thalweg_net"), shapeType=shapefile.POLYLINE)
    w.field("id_ch", "N", 10)
    w.line([[(0, 0), (100, 0)]])
    w.record(7)
    w.line([[(100, 0), (100, 100)]])
    w.record(9)
    w.close()
    res = prepare.outlet_from_point(pr, 98.0, 40.0)
    assert res["id_ch_main"] == 9 and res["snapped"] and (res["x"], res["y"]) == (100.0, 40.0)
    d = read_dat(pr.run_file("input_dhm.dat"))
    assert d.get_int("ID of the outlet main channel") == 9 and d.get_float("River section x-coordinate rs_x") == 100.0
    assert d.get_float("River section x-coordinate rs_y") == 40.0
    with pytest.raises(prepare.PrepareError):
        prepare.outlet_from_point(pr, 5000.0, 5000.0, max_distance=100)
    # senza shapefile: solo coordinate, con avviso
    pr2 = Project.create(tmp_path / "p9", "P", "empty")
    r2 = prepare.outlet_from_point(pr2, 1.0, 2.0)
    assert r2["id_ch_main"] is None and r2["warning"]
