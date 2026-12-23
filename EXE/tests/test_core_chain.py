"""Mini-catena reale sul caso dimostrativo copiato in una cartella temporanea (par_gen, rg, sf, sf_sed).

Verifica: stato dei passi sul template, piano di rilancio, esecuzione con gli .exe di EXE/bin/win64, risultati
uguali a quelli in CATCHments/example/run, esempio originale mai toccato.
"""
import hashlib
import os
import shutil
import sys
import time
from pathlib import Path

import numpy as np
import pytest

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))

from catchments_app import paths  # noqa: E402
from catchments_app.core import runner, steps  # noqa: E402
from catchments_app.core.project import Project  # noqa: E402

EX = Path(__file__).resolve().parents[1] / "example"
RUN = EX / "run"
NEED = ["par_gen", "rg", "sf", "sf_sed"]

pytestmark = [
    pytest.mark.skipif(not (RUN / "node.bin").is_file(), reason="progetto dimostrativo assente"),
    pytest.mark.skipif(any(paths.exe_path(n) is None for n in NEED), reason="eseguibili Fortran assenti"),
]


def _fingerprint(folder: Path) -> dict:
    out = {}
    for p in sorted(folder.glob("*")):
        if p.is_file() and p.stat().st_size < 5_000_000:
            out[p.name] = (p.stat().st_size, p.stat().st_mtime, hashlib.md5(p.read_bytes()).hexdigest())
    return out


def _same(a: Path, b: Path) -> bool:
    if a.read_bytes() == b.read_bytes():
        return True
    if a.suffix == ".csv":
        return False
    x, y = np.fromfile(a, dtype="<f8"), np.fromfile(b, dtype="<f8")
    return x.shape == y.shape and np.allclose(x, y, rtol=1e-9, atol=1e-12, equal_nan=True)


@pytest.fixture(scope="module")
def proj(tmp_path_factory):
    before = _fingerprint(RUN)
    folder = tmp_path_factory.mktemp("demo") / "demo"
    pr = Project.create(folder, "Demo", "demo")
    yield pr
    assert _fingerprint(RUN) == before, "l'esempio originale e' stato modificato"


def test_template_copy_and_initial_state(proj):
    assert (proj.run_dir / "node.bin").is_file() and not (proj.run_dir / "sf_sed.exe").exists()
    assert not (proj.run_dir / "fig").exists()
    states = steps.all_states(proj)
    for sid in ("meteo_gen", "par_gen", "rg", "sf"):
        assert states[sid].status == "done", (sid, states[sid].reasons)
    assert states["gu"].status == "done"
    assert states["sf_sed"].status == "done", states["sf_sed"].reasons
    assert steps.plan_hydrology(proj) == []
    assert steps.plan_sediment(proj) == []
    # rk1/geom/theta opzionali: abilitati ma senza input -> non pronti
    proj.set_step_enabled("theta_gen", True)
    assert steps.step_state(proj, "theta_gen").status == "missing"
    proj.set_step_enabled("theta_gen", False)


def test_preflight_reports_missing(proj, tmp_path):
    empty = Project.create(tmp_path / "vuoto", "V", "empty")
    probs = runner.preflight(empty, ["par_gen", "rg"])
    assert any("node.bin" in p for p in probs)
    # node_met.bin e' prodotto da meteo_gen: non e' un problema se meteo_gen e' nel piano
    probs2 = runner.preflight(empty, ["meteo_gen", "par_gen", "rg"])
    assert not any("node_met.bin" in p for p in probs2) and any("node_par.bin" not in p for p in probs2)


def test_chain_reproduces_example(proj):
    """par_gen e rg riproducono l'esempio al bit; sf usa il codice corretto dell'11/12/2026 (vedi test successivo)."""
    # un cambio di parametri (data piu' recente di constant_mph.dat) -> par_gen, rg, sf (non meteo_gen)
    now = time.time()
    os.utime(proj.run_file("constant_mph.dat"), (now, now))
    plan = steps.plan_hydrology(proj)
    assert plan == ["par_gen", "rg", "sf"], plan
    for n in ("node_par.bin", "node_runoff.bin", "node_flow.bin"):   # per essere certi che vengano riscritti
        proj.run_file(n).unlink()
    ok, lines = runner.run_sync(proj, plan, timeout_s=600)
    assert ok, "\n".join(t for t, _ in lines[-15:])
    for n in ("node_par.bin", "link_par.bin", "node_flow_par.bin", "link_flow_par.bin", "node_runoff.bin",
              "link_runoff.bin", "node_iuh.bin", "link_iuh.bin"):
        assert _same(proj.run_file(n), RUN / n), f"{n} diverso dall'esempio"
    for n in ("node_flow.bin", "link_flow.bin"):
        assert proj.run_file(n).stat().st_size == (RUN / n).stat().st_size
    assert (proj.run_dir / runner.LOG_NAME).is_file()
    for sid in plan:
        assert proj.step_status(sid) == "done", (sid, steps.step_state(proj, sid).reasons)


def test_sediment_chain(proj):
    flow_sf = proj.run_file("node_flow.bin").read_bytes()
    plan = steps.plan_sediment(proj)
    assert plan == ["sf_sed"], plan
    ok, lines = runner.run_sync(proj, plan, timeout_s=600)
    assert ok, "\n".join(t for t, _ in lines[-15:])
    assert proj.run_file("node_flow.bin").read_bytes() == flow_sf    # sf_sed: stesse portate di sf
    x = np.fromfile(proj.run_file("node_sed.bin"), "<f8")
    assert x.shape == np.fromfile(RUN / "node_sed.bin", "<f8").shape and np.isfinite(x).all()
    assert steps.plan_sediment(proj) == []


def test_failure_stops_chain_and_explains(proj):
    # rg senza node_met.bin: la catena non parte e dice cosa manca
    hide = proj.run_file("node_met.bin")
    hid = hide.with_name("node_met.bin.hid")
    hide.rename(hid)
    try:
        ok, lines = runner.run_sync(proj, ["rg", "sf"], timeout_s=60)
        assert not ok
        assert any("node_met.bin" in t for t, _ in lines)
    finally:
        hid.rename(hide)
