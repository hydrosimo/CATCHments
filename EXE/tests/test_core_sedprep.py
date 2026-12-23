"""sed_prepare nativo: formule, tessere WorldCover, esecuzione offline su dati sintetici e cache."""
import sys
from pathlib import Path

import numpy as np
import pytest
import rasterio
from rasterio.crs import CRS
from rasterio.transform import from_origin

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))

from catchments_app.core import sedprep, steps  # noqa: E402
from catchments_app.core.project import Project  # noqa: E402

NX, NY, RES = 40, 30, 25.0
X0, Y0 = 500000.0, 4500000.0   # angolo in basso a sinistra


def test_formulas():
    # valori di riferimento calcolati a mano con le formule di sed_prepare.py
    k = sedprep.k_epic(np.array(20.0), np.array(50.0), np.array(30.0), np.array(1.0))
    fcsand = 0.2 + 0.3 * np.exp(-0.256 * 20 * 0.5)
    fclsi = (50 / 80) ** 0.3
    forgc = 1 - 0.25 * 1 / (1 + np.exp(3.72 - 2.95))
    s = 0.8
    fhisand = 1 - 0.7 * s / (s + np.exp(-5.51 + 22.9 * s))
    assert float(k) == pytest.approx(fcsand * fclsi * forgc * fhisand)
    assert sedprep.C_TABLE[10] == 0.0012 and sedprep.C_TABLE[40] == 0.23 and sedprep.C_DEFAULT == 0.10
    assert sedprep.LAMBDA_MIN == 25 and sedprep.LAMBDA_MAX == 150 and sedprep.SLOPE_CAP_PCT == 60
    ls_flat = sedprep.rusle_ls(np.array([0.0]), np.array([100.0]))
    assert ls_flat[0] > 0
    # pendenza di un piano inclinato del 10%: z = 0.1 x
    z = np.tile(np.arange(10) * 2.5, (10, 1))
    sl = sedprep.slope_horn(z, 25.0)
    assert sl[5, 5] == pytest.approx(0.1)


def test_worldcover_tiles():
    assert sedprep.worldcover_tiles((15.1, 41.0, 15.6, 41.5)) == ["N39E015"]
    assert sedprep.worldcover_tiles((14.5, 41.0, 15.5, 41.5)) == ["N39E012", "N39E015"]
    assert sedprep.worldcover_tiles((-1.0, -1.0, 1.0, 1.0)) == ["S03W003", "S03E000", "N00W003", "N00E000"]


def _write_tif(path, arr, dtype):
    with rasterio.open(path, "w", driver="GTiff", height=NY, width=NX, count=1, dtype=dtype, crs=CRS.from_epsg(32633),
                       transform=from_origin(X0, Y0 + NY * RES, RES, RES)) as ds:
        ds.write(arr.astype(dtype), 1)


@pytest.fixture()
def syn_project(tmp_path):
    pr = Project.create(tmp_path / "s", "S", "empty")
    rr, cc = np.mgrid[0:NY, 0:NX]
    z = 100 + 0.5 * cc * RES * 0.1 + 3.0 * np.sin(rr / 4.0)
    gu = np.where(cc < 20, np.where(rr < 15, 1, -1), np.where(rr < 15, 2, -2)).astype(float)
    gu[:, 38:] = -9999
    hdr = (f"ncols {NX}\nnrows {NY}\nxllcorner {X0}\nyllcorner {Y0}\ncellsize {RES}\nNODATA_value -9999\n")
    with open(pr.run_dir / "gu.asc", "w") as f:
        f.write(hdr)
        np.savetxt(f, gu, fmt="%d")
    with open(pr.run_dir / "dtm.asc", "w") as f:
        f.write(hdr)
        np.savetxt(f, z, fmt="%.2f")
    (pr.run_dir / "link_valori.csv").write_text("id_link;length_m\n1;500\n2;400\n")
    (pr.run_dir / "node_valori.csv").write_text("id_node;area_m2\n1;1\n2;1\n")
    src_dir = tmp_path / "src"
    src_dir.mkdir()
    src = {}
    lc = np.where(cc < 20, 10, 40)                       # alberi a ovest, colture a est
    _write_tif(src_dir / "wc.tif", lc, "uint8")
    src["worldcover_grid"] = src_dir / "wc.tif"
    vals = {"sand": 300, "silt": 400, "clay": 300, "soc": 150}
    for v, x in vals.items():
        for d in sedprep.DEPTHS:
            _write_tif(src_dir / f"{v}_{d}.tif", np.full((NY, NX), x), "float32")
            src[f"{v}_{d}"] = src_dir / f"{v}_{d}.tif"
    return pr, src


def test_run_offline_with_local_sources(syn_project):
    pr, src = syn_project
    msgs = []
    res = sedprep.run_sed_prepare(pr, allow_download=False, sources=src, log=lambda m, lv="info": msgs.append(m))
    assert res["n_nodes"] == 2 and res["n_links"] == 2
    node = (pr.run_dir / "sed_par_node.csv").read_text().splitlines()
    assert node[0] == "id,K,LS,C,P" and len(node) == 3
    rows = {int(r.split(",")[0]): [float(x) for x in r.split(",")[1:]] for r in node[1:]}
    assert rows[1][2] == pytest.approx(0.0012, abs=1e-6)       # C degli alberi
    assert rows[2][2] == pytest.approx(0.23, abs=1e-6)         # C delle colture
    assert 0.05 < rows[1][0] < 0.6 and rows[1][1] > 0 and rows[1][3] == 1.0
    for f in ("sed_zonal_diagnostics.csv", "K_factor.tif", "C_factor.tif", "LS_factor.tif", "slope_pct.tif"):
        assert (pr.input_dir / f).is_file(), f
    assert sedprep.cache_ready(pr)
    # seconda esecuzione: tutto dalla cache, nessuna sorgente ne' internet
    msgs.clear()
    sedprep.run_sed_prepare(pr, allow_download=False, log=lambda m, lv="info": msgs.append(m))
    assert any("[cache]" in m for m in msgs) and not any("[locale]" in m for m in msgs)
    # i CSV esistenti nella cartella di run finiscono in .bak
    assert (pr.run_dir / "sed_par_node.csv.bak").is_file()
    assert steps.step_state(pr, "sed_prepare").status in ("done", "stale")


def test_no_download_without_consent(syn_project):
    pr, _ = syn_project
    assert not sedprep.cache_ready(pr)
    with pytest.raises(sedprep.SedPrepError, match="download"):
        sedprep.run_sed_prepare(pr, allow_download=False)
    # il piano non include sed_prepare se i dati non sono in cache e internet non e' consentito
    notes = []
    plan = steps.plan_sediment(pr, notes=notes)
    assert "sed_prepare" not in plan and any("internet" in n for n in notes)
    assert "sed_prepare" in steps.plan_sediment(pr, allow_online=True)


def test_missing_gu(tmp_path):
    pr = Project.create(tmp_path / "m", "M", "empty")
    with pytest.raises(sedprep.SedPrepError, match="gu.asc"):
        sedprep.run_sed_prepare(pr, allow_download=True)


def test_runner_runs_python_step(syn_project):
    from catchments_app.core import runner
    pr, src = syn_project
    sedprep.run_sed_prepare(pr, allow_download=False, sources=src)      # riempie la cache
    (pr.run_dir / "sed_par_node.csv").unlink()
    ok, lines = runner.run_sync(pr, ["sed_prepare"], timeout_s=60)
    assert ok, lines[-5:]
    assert (pr.run_dir / "sed_par_node.csv").is_file()
    assert pr.settings["runs"]["sed_prepare"]["exit"] == 0
    # senza gu.asc la catena non parte e lo dice
    (pr.run_dir / "gu.asc").unlink()
    ok, lines = runner.run_sync(pr, ["sed_prepare"], timeout_s=60)
    assert not ok and any("gu.asc" in t for t, _ in lines)
