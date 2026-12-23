"""Test dell'interfaccia (offscreen): finestra principale sul progetto di progetto dimostrativo copiato in una cartella
temporanea, mappa con reticolo colorato, grafici, moduli parametri, scenari. Gli screenshot vanno in tests/_out."""
import hashlib
import os
import pathlib
import sys

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")
sys.path.insert(0, str(pathlib.Path(__file__).resolve().parents[1]))

import numpy as np
import pytest
from PySide6 import QtGui, QtWidgets

from catchments_app import paths
from catchments_app.core import schemas
from catchments_app.core.dat_io import read_dat

OUT = pathlib.Path(os.environ.get("UI_TEST_OUT", pathlib.Path(__file__).parent / "_out"))
EX = paths.example_dir()
pytestmark = pytest.mark.skipif(EX is None or not (EX / "run" / "node.bin").is_file(), reason="progetto dimostrativo assente")

app = QtWidgets.QApplication.instance() or QtWidgets.QApplication([])
for _f in ("segoeui.ttf", "arial.ttf"):
    QtGui.QFontDatabase.addApplicationFont("C:/Windows/Fonts/" + _f)

from catchments_app.ui import style
from catchments_app.ui.mainwindow import MainWindow
from catchments_app.ui.pages_results import save_scenario

style.apply_style(app)


def _hash_tree(root):
    h = hashlib.sha1()
    for p in sorted(pathlib.Path(root).rglob("*")):
        if p.is_file():
            h.update(p.name.encode())
            h.update(str(p.stat().st_size).encode())
            h.update(str(int(p.stat().st_mtime)).encode())
    return h.hexdigest()


@pytest.fixture(scope="module")
def win(tmp_path_factory):
    OUT.mkdir(exist_ok=True)
    before = _hash_tree(EX)
    w = MainWindow()
    w.resize(1500, 920)
    base = tmp_path_factory.mktemp("projects")
    p = w.open_example(base)
    assert p is not None and str(p.folder).startswith(str(base))
    w.show()
    app.processEvents()
    yield w
    w.close()
    assert _hash_tree(EX) == before, "l'esempio originale e' stato modificato"


def grab(widget, name):
    app.processEvents()
    assert widget.grab().save(str(OUT / name))
    assert (OUT / name).stat().st_size > 3000


def test_example_loaded_and_states(win):
    assert win.results is not None and win.results.has_sediment
    states = {s: win.project.step_status(s) for s in ("rg", "sf", "sf_sed")}
    assert all(v in ("done", "stale", "ready") for v in states.values())
    assert win.net_layer is not None and len(win.net_layer.lines) == 210
    # due pulsanti principali distinti, uno per passo
    assert win.hydro_page.btn_run.text().endswith("idrologia") and win.sed_page.btn_run.text().endswith("sedimento")
    assert win.hydro_page.btn_run is not win.sed_page.btn_run
    assert win.pages.currentIndex() == 3   # con risultati si apre il passo Risultati
    grab(win, "ui_finestra_principale.png")


def test_map_peak_discharge(win):
    win.go_step(3)
    win.map_bar.set_variable("peak")
    assert win.net_layer.vmax == pytest.approx(341.08, rel=1e-3)
    win.map.zoom_all()
    grab(win.pages.currentWidget(), "ui_mappa_picco_portata.png")
    win.map.export_png(OUT / "ui_mappa_export.png", scale=1.0)


def test_map_variables_and_animation(win):
    for key in ("prod", "transit", "erosion", "deposit", "net"):
        win.map_bar.set_variable(key)
        assert win.net_layer is not None
    assert win.net_layer.ramp == "blu-rosso" and win.net_layer.vmin == -win.net_layer.vmax
    win.map_bar.set_variable("net")
    grab(win.pages.currentWidget(), "ui_mappa_variazione_netta.png")
    win.map_bar.set_variable("qt")
    assert win.map.n_times() == 361 and win.time_bar.isVisible()
    win.time_bar.sl.setValue(40)
    assert win.net_layer.t_index == 40
    grab(win.pages.currentWidget(), "ui_mappa_animazione.png")
    win.map_bar.set_variable("peak")


def test_click_selects_element_and_plot(win):
    rp = win.results_page
    win.go_step(3)
    rp.select_outlet()
    assert rp.sel == ("node", 59)
    win.map_bar.set_variable("peak")
    lk = win.results.network.links[50]
    win.map.element_clicked.emit("link", lk.id)
    assert rp.sel == ("link", lk.id)
    assert "Tratto" in win.info.toPlainText()
    rp.select_outlet()
    grab(rp, "ui_idrogramma_sedimento.png")
    rp.p_hydro.save_png(OUT / "ui_idrogramma_sedimento_plot.png")


def test_results_tabs_and_no_dh_m(win):
    rp = win.results_page
    for i in (1, 2, 3):
        rp.tabs.setCurrentIndex(i)
        grab(rp, f"ui_risultati_scheda{i}.png")
    for t in (rp.t_link.table, rp.t_node.table, rp._current_table()):
        assert "dh_m" not in t.columns
    # ordinabile
    rp.t_link.sortByColumn(2, QtGui.Qt.DescendingOrder) if hasattr(QtGui, "Qt") else None
    rp.tabs.setCurrentIndex(3)
    rp.t_link.sortByColumn(2, __import__("PySide6.QtCore", fromlist=["Qt"]).Qt.DescendingOrder)
    vals = [rp.t_link.proxy.index(r, 2).data(2) for r in range(5)]
    assert vals == sorted(vals, reverse=True)
    prof = win.results.main_stem_profile()
    assert "dh_m" not in _hidden_cols(rp)


def _hidden_cols(rp):
    rp.tabs.setCurrentIndex(2)
    return rp._current_table().columns


def test_compare_scenarios(win, tmp_path):
    rp = win.results_page
    rp.tabs.setCurrentIndex(0)
    dst = save_scenario(win.project, "scenario_prova")
    from catchments_app.data import RunResults
    other = RunResults(dst)
    assert other.has_sediment
    rp.set_compare(other, "scenario_prova")
    rp.select_outlet()
    assert len(rp.compare) == 1
    grab(rp, "ui_confronto_scenari.png")
    rp.clear_compare()
    with pytest.raises(FileExistsError):
        save_scenario(win.project, "scenario_prova")


def test_param_forms_for_all_files(win):
    pg = win.params
    for fn in schemas.INPUT_FILES:
        ed = pg.editors[fn]
        assert len(ed.form.rows) == len(schemas.all_params(fn))
    win._open_param_file("input_sed.dat")
    grab(win, "ui_parametri_sedimento.png")
    win.stepper.btn_adv.setChecked(False)


def test_param_edit_save_backup_reset(win):
    ed = win.params.editors["input_sed.dat"]
    path = win.project.run_file("input_sed.dat")
    orig = path.read_text(encoding="utf-8", errors="replace")
    row = ed.form.rows["hb0"]
    assert not row.is_modified()
    row.editor.setText("0.35")
    assert row.is_modified() and row.editor.property("modified") is True
    ed.tabs.setCurrentWidget(ed.prev)
    assert "0.35" in ed.prev.toPlainText()
    assert ed.save() is True
    assert (path.parent / "input_sed.dat.bak").exists() or list(path.parent.glob("input_sed*.bak"))
    d = read_dat(path)
    assert d.get_float("hb0") == pytest.approx(0.35)
    # solo la riga hb0 e' cambiata
    new = path.read_text(encoding="utf-8", errors="replace").splitlines()
    old = orig.splitlines()
    assert len(new) == len(old) and sum(a != b for a, b in zip(new, old)) == 1
    # ripristino predefinito di un singolo parametro
    row.to_default()
    assert row.text() == "0.5" or float(row.text()) == row.p.default
    ed._reset()
    ed.load(path)
    assert not ed.is_modified()
    ed.form.rows["hb0"].editor.setText("-1")
    assert ed.form.errors()
    ed.load(path)


def test_advanced_table(win):
    ed = win.params.editors["input_dhm.dat"]
    adv = ed.adv
    assert adv.rowCount() >= 0
    assert ed.form.rows["Time interval (delta_t)"].present


def test_runner_error_path_and_plans(win):
    from catchments_app.core import steps
    notes = []
    plan = steps.plan_sediment(win.project, notes=notes)
    assert isinstance(plan, list)
    # run senza eseguibili/input: il pre-controllo emette un messaggio chiaro e la GUI non si blocca
    p2 = win.project
    msgs = []
    win.runner.log.connect(lambda t, l: msgs.append((t, l)))
    win.runner.finished.connect(lambda ok: msgs.append(("fin", ok)))
    assert win.runner.run(p2, ["nonexistent_step"]) is False
    assert any(l == "error" for t, l in msgs if isinstance(l, str))


def test_tools_page_and_about(win):
    win._open_tool(0)
    grab(win, "ui_strumenti_dam.png")
    from catchments_app.ui.pages_tools import find_outputs
    assert find_outputs(win.project.run_dir, "dam_siting.dat") == []
    from catchments_app.ui.mainwindow import ABOUT_HTML, manual_path
    for k in ("ERA5-Land", "SoilGrids", "WorldCover", "non commerciale"):
        assert k in ABOUT_HTML
    assert manual_path() is None or manual_path().suffix == ".pdf"
    from PySide6 import QtCore
    QtCore.QTimer.singleShot(400, lambda: (grab(win.about_box, "ui_informazioni.png"), win.about_box.close()))
    win.about()


def test_wizard_pages(win, tmp_path):
    from catchments_app.ui.pages_project import NewProjectWizard
    w = NewProjectWizard(win)
    w.p_name.base.setText(str(tmp_path))
    w.p_name.name.setText("prova")
    w.show()
    grab(w, "ui_wizard_nome.png")
    from _data_common import make_tif
    w.p_dtm.path.setText(str(make_tif(tmp_path / "dtm_demo.tif")))
    assert w.p_dtm.layer is not None
    w.next()
    w.next()
    app.processEvents()
    ext = w.p_dtm.layer.extent()
    w.p_outlet._pick((ext[0] + ext[2]) / 2, (ext[1] + ext[3]) / 2)
    grab(w, "ui_wizard_chiusura.png")
    w.p_meteo.mode.setCurrentIndex(1)
    csv = tmp_path / "m.csv"
    csv.write_text("time,precip_mm,temp_C\n" + "\n".join(f"{i},{i % 5},{15 + i * 0.1}" for i in range(10)))
    w.p_meteo.path.setText(str(csv))
    assert w.p_meteo.combos["p"].currentData() == 1
    w.close()
