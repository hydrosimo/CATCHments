"""Percorso guidato a 4 passi (offscreen): schermate, stati, calcolo con conferma, parametri base. Screenshot in tests/_out."""
import os
import pathlib
import sys

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")
sys.path.insert(0, str(pathlib.Path(__file__).resolve().parents[1]))

import pytest
from PySide6 import QtGui, QtWidgets

from catchments_app import paths

OUT = pathlib.Path(os.environ.get("UI_TEST_OUT", pathlib.Path(__file__).parent / "_out"))
EX = paths.example_dir()
pytestmark = pytest.mark.skipif(EX is None or not (EX / "run" / "node.bin").is_file(), reason="progetto dimostrativo assente")

app = QtWidgets.QApplication.instance() or QtWidgets.QApplication([])
for _f in ("segoeui.ttf", "segoeuib.ttf", "seguisb.ttf", "segoeuil.ttf", "arial.ttf"):
    QtGui.QFontDatabase.addApplicationFont("C:/Windows/Fonts/" + _f)

from catchments_app.core import steps
from catchments_app.core.project import Project
from catchments_app.ui import style
from catchments_app.ui.mainwindow import MainWindow, PAGE_ADV, PAGE_DATA, PAGE_HYDRO, PAGE_RESULTS, PAGE_SED
from catchments_app.ui.pages_project import add_recent

style.apply_style(app)


def grab(widget, name):
    app.processEvents()
    app.processEvents()
    assert widget.grab().save(str(OUT / name))
    assert (OUT / name).stat().st_size > 3000


@pytest.fixture(scope="module")
def win(tmp_path_factory):
    OUT.mkdir(exist_ok=True)
    w = MainWindow()
    w.resize(1500, 920)
    w.show()
    w.base = tmp_path_factory.mktemp("screens")
    yield w
    w.close()


def test_welcome_has_three_big_choices_and_recent_cards(win):
    for nm in ("Bacino A piena TR30", "Bacino B evento 2023"):
        f = win.base / nm.replace(" ", "_")
        Project.create(f, nm, "empty")
        add_recent(f)
    win.project = None
    win.show_welcome()
    assert win.central.currentIndex() == 0
    cards = [win.welcome.c_new, win.welcome.c_open, win.welcome.c_ex]
    assert [c.title_txt for c in cards] == ["Nuovo progetto", "Apri progetto", "Progetto dimostrativo"]
    assert len(win.welcome._cards) >= 2
    grab(win, "ui_01_benvenuto.png")


def test_empty_project_data_step(win):
    pe = Project.create(win.base / "vuoto", "Nuovo bacino", "empty")
    win.set_project(pe)
    assert win.pages.currentIndex() == PAGE_DATA
    assert not win.data_page.btn_next.isEnabled()
    assert not win.hydro_page.btn_run.isEnabled() and not win.sed_page.btn_run.isEnabled()
    assert [b.state for b in win.stepper.buttons][:2] == ["todo", "todo"]
    grab(win, "ui_02a_dati_vuoto.png")


def test_example_steps_and_screens(win):
    p = win.open_example(win.base)
    assert p is not None
    assert win.pages.currentIndex() == PAGE_RESULTS
    assert win.stepper.buttons[0].state == "done" and win.stepper.buttons[3].state == "done"
    # le cose da esperti sono chiuse di default
    assert win.pages.currentIndex() != PAGE_ADV and not win.stepper.btn_adv.isChecked()
    assert not win.console.isVisible() and not win.runbar.isVisible()
    win.go_step(PAGE_DATA)
    assert win.data_page.btn_next.isEnabled()
    grab(win, "ui_02_dati.png")
    win.go_step(PAGE_HYDRO)
    grab(win, "ui_03_idrologia.png")
    win.go_step(PAGE_SED)
    grab(win, "ui_03b_sedimento.png")
    win.go_step(PAGE_RESULTS)
    win.map.zoom_all(0.12)
    win.results_page.tabs.setCurrentIndex(0)
    grab(win, "ui_05_risultati.png")
    assert win.k_peak.value.text() == "341"
    win.map_bar.set_variable("net")
    grab(win, "ui_05b_risultati_bilancio_letto.png")
    win.map_bar.set_variable("peak")
    win.results_page.tabs.setCurrentIndex(1)
    grab(win, "ui_05c_risultati_bilancio.png")
    win.results_page.tabs.setCurrentIndex(2)
    grab(win, "ui_05d_risultati_profilo.png")
    win.results_page.tabs.setCurrentIndex(0)


def test_progress_bar_instead_of_console(win):
    win.go_step(PAGE_HYDRO)
    win.runbar.start("Calcolo dell'idrologia", "hydro")
    win._plan, win._busy, win._run_kind = ["meteo_gen", "par_gen", "rg", "sf"], True, "hydro"
    win._on_step_started("rg")
    win._on_progress(2, 4)
    assert "passo 3 di 4" in win.runbar.msg.text() and "deflusso" in win.runbar.msg.text()
    assert not win.console.isVisible()            # i dettagli tecnici sono chiusi
    assert win.stepper.buttons[1].state == "running"
    grab(win, "ui_04_idrologia_in_corso.png")
    win.runbar.btn_details.setChecked(True)       # "Mostra dettagli"
    assert win.console.isVisible()
    win.runbar.btn_details.setChecked(False)
    win._busy, win._run_kind = False, ""
    win.runbar.finish(True, "L'idrologia e' aggiornata. I risultati sono pronti.", True, "Fatto!")
    grab(win, "ui_04b_idrologia_fatto.png")
    win.runbar.hide()
    win.refresh_ui()


def test_basic_params_write_to_files_with_backup(win):
    win.go_step(PAGE_SED)
    bp = win.sed_page.params
    assert len(bp.rows) <= 10 and len(win.hydro_page.params.rows) <= 10
    fn, key, ed, un = [r for r in bp.rows if r[1] == "hb0"][0]
    ed.setText("0.35")
    ed.editingFinished.emit()
    assert win.params.editors["input_sed.dat"].form.rows["hb0"].is_modified()
    grab(bp, "ui_06_parametri_base.png")
    ed.setText("-3")
    ed.editingFinished.emit()
    assert ed.property("invalid") is True
    warned = []
    orig = QtWidgets.QMessageBox.warning
    QtWidgets.QMessageBox.warning = staticmethod(lambda *a, **k: warned.append(a) or 0)
    try:
        assert win._commit_params() is False   # valore non valido: avviso e nessun salvataggio
    finally:
        QtWidgets.QMessageBox.warning = orig
    assert warned
    ed.setText("0.35")
    ed.editingFinished.emit()
    path = win.project.run_file("input_sed.dat")
    assert win._commit_params() is True
    assert list(path.parent.glob("input_sed*.bak"))
    from catchments_app.core.dat_io import read_dat
    assert read_dat(path).get_float("hb0") == pytest.approx(0.35)
    ed.setText("0.2")
    ed.editingFinished.emit()
    win._commit_params()


def test_sediment_asks_single_confirmation_when_hydrology_needed(win, monkeypatch):
    asked = []
    monkeypatch.setattr(win, "_confirm", lambda title, text, yes="": asked.append((title, text, yes)) or False)
    monkeypatch.setattr(steps, "plan_sediment", lambda *a, **k: ["rg", "sf_sed"])
    started = []
    monkeypatch.setattr(win, "run_steps", lambda *a, **k: started.append(a) or True)
    win.run_sediment()
    assert len(asked) == 1 and "Prima aggiorno anche l'idrologia" in asked[0][1] and asked[0][2].startswith("Si")
    assert not started                                   # annullando non parte nulla
    monkeypatch.setattr(win, "_confirm", lambda *a, **k: True)
    win.run_sediment()
    assert started and "rg" in started[0][0] and "sf_sed" in started[0][0]
    # nessuna domanda se l'idrologia non serve
    asked.clear()
    monkeypatch.setattr(win, "_confirm", lambda title, text, yes="": asked.append(text) or True)
    monkeypatch.setattr(steps, "plan_sediment", lambda *a, **k: ["sf_sed"])
    win.run_sediment()
    assert not asked


def test_advanced_section_and_errors(win):
    win.stepper.btn_adv.setChecked(True)
    assert win.pages.currentIndex() == PAGE_ADV
    grab(win, "ui_07_avanzate.png")
    win.advanced.tabs.setCurrentIndex(1)
    grab(win, "ui_07b_avanzate_passi.png")
    win.stepper.btn_adv.setChecked(False)
    assert win.pages.currentIndex() != PAGE_ADV
    from catchments_app.ui.widgets import hint_for_error
    assert "DTM" in hint_for_error("Manca dtm.dat")
    assert "bin" in hint_for_error("Eseguibile 'gu.exe' non trovato")
