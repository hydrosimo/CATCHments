"""Finestra principale di CATCHments: percorso guidato in 4 passi (Dati, Idrologia, Sedimento, Risultati)."""
from __future__ import annotations

import logging
import sys
from pathlib import Path

import numpy as np
from PySide6 import QtCore, QtGui, QtWidgets
from PySide6.QtCore import Qt

from .. import paths
from ..core import prepare, runner as runner_mod, schemas, steps
from ..core.dat_io import read_dat
from ..core.project import Project, ProjectError
from ..data import RunResults
from ..data import binio
from ..gis import LayerPanel, MapView, NetworkLayer, RasterLayer, TimeBar
from .pages_params import ParamsPage
from .pages_project import ONLINE_NOTICE, _PageMeteo, add_recent, raster_layer, recent_projects
from .pages_results import MAP_VARS, MapResultsBar, ResultsPage, make_result_layer
from .pages_steps import (ActionPage, AdvancedPage, DataPage, HYDRO_BASIC, NewProjectDialog, SED_BASIC, WelcomePage)
from .pages_tools import ToolsPage
from .shell import Card, Kpi, RunBar, Stepper, label
from .style import PAL, app_icon, apply_style, icon, logo_pixmap
from .widgets import ConsoleWidget, FRIENDLY_STEP, StepTree, hint_for_error

log = logging.getLogger(__name__)

__all__ = ["MainWindow", "run_app", "VERSION"]

VERSION = "0.2.0"
HYDRO_IDS = ("meteo_gen", "rk1_gen", "geom_gen", "theta_gen", "par_gen", "rg", "sf")
PAGE_DATA, PAGE_HYDRO, PAGE_SED, PAGE_RESULTS, PAGE_ADV = range(5)

ABOUT_HTML = f"""
<h2>CATCHments {VERSION}</h2>
<p>Interfaccia grafica per il modello idrologico distribuito DHM, il trasporto solido (MUSLE + bilancio del letto)
e i moduli LANDMARK (reticolo, DAM_SITING, HAND).</p>
<p>I programmi di calcolo sono eseguibili Fortran lanciati in una cartella di run; la GUI non modifica mai i file
dell'utente senza creare una copia <code>.bak</code>.</p>
<h3>Licenze e dati esterni</h3>
<ul>
<li><b>ERA5-Land / Open-Meteo</b>: solo uso <b>non commerciale</b> (stima dell'umidita' iniziale).</li>
<li><b>SoilGrids</b> (ISRIC): licenza CC-BY 4.0, citare la fonte (conducibilita' idraulica, tessitura).</li>
<li><b>ESA WorldCover</b> (CC-BY 4.0) ed <b>Esri land cover</b>: copertura del suolo e scabrezza.</li>
</ul>
<p>L'uso di internet e' sempre subordinato al consenso esplicito dell'utente (Avanzate &gt; Opzioni del progetto).</p>
<p>Manuale: menu <i>Aiuto &gt; Manuale (PDF)</i> (cartella <code>CATCHments/manual</code>).</p>
"""


def manual_path() -> Path | None:
    for base in (paths.app_dir().parent / "manual", paths.app_dir() / "manual"):
        if base.is_dir():
            pdfs = sorted(base.glob("*Manuale_IT*.pdf")) + sorted(base.glob("*.pdf"))
            if pdfs:
                return pdfs[0]
    return None


def _it(v: float, dec: int = 0) -> str:
    """Numero con separatori italiani (1.234,5)."""
    return f"{v:,.{dec}f}".replace(",", "X").replace(".", ",").replace("X", ".")


class MainWindow(QtWidgets.QMainWindow):
    def __init__(self, project: Project | None = None):
        super().__init__()
        self.setWindowTitle("CATCHments")
        self.setWindowIcon(app_icon())
        self.setMinimumSize(1180, 720)
        self.resize(1500, 920)
        self.project: Project | None = None
        self.results: RunResults | None = None
        self.net_layer: NetworkLayer | None = None
        self.map_var = "peak"
        self.bg_layer: RasterLayer | None = None
        self._plan: list[str] = []
        self._step = PAGE_DATA
        self._busy = False
        self._run_kind = ""
        self.runner = runner_mod.PipelineRunner(self)
        self.runner.log.connect(self._on_log)
        self.runner.step_started.connect(self._on_step_started)
        self.runner.step_finished.connect(self._on_step_finished)
        self.runner.progress.connect(self._on_progress)
        self.runner.finished.connect(self._on_finished)
        self._build_ui()
        self._build_actions()
        self._build_menus()
        self.statusBar().showMessage("Pronto.")
        self.coord_label = QtWidgets.QLabel("")
        self.statusBar().addPermanentWidget(self.coord_label)
        self.map.cursor_moved.connect(self._cursor)
        self.data_map.cursor_moved.connect(self._cursor)
        self.show_welcome()
        self._set_busy(False)
        if project is not None:
            self.set_project(project)

    # ------------------------------------------------------------------ costruzione
    def _build_ui(self) -> None:
        self.central = QtWidgets.QStackedWidget()
        self.setCentralWidget(self.central)
        # --- schermata iniziale
        self.welcome = WelcomePage()
        self.welcome.new_requested.connect(self.new_project)
        self.welcome.open_requested.connect(self.open_project_dialog)
        self.welcome.example_requested.connect(self.open_example)
        self.welcome.recent_requested.connect(self.open_project)
        self.central.addWidget(self.welcome)
        # --- area di lavoro
        ws = QtWidgets.QWidget()
        h = QtWidgets.QHBoxLayout(ws)
        h.setContentsMargins(0, 0, 0, 0)
        h.setSpacing(0)
        self.stepper = Stepper()
        self.stepper.step_selected.connect(self.go_step)
        self.stepper.advanced_toggled.connect(self._advanced_toggled)
        self.stepper.home_requested.connect(self.show_welcome)
        self.stepper.help_requested.connect(self.open_manual)
        h.addWidget(self.stepper)
        right = QtWidgets.QWidget()
        rv = QtWidgets.QVBoxLayout(right)
        rv.setContentsMargins(0, 0, 0, 0)
        rv.setSpacing(0)
        self.pages = QtWidgets.QStackedWidget()
        rv.addWidget(self.pages, 1)
        self.console = ConsoleWidget(compact=True)
        self.runbar = RunBar(self.console)
        self.runbar.cancel_requested.connect(self.cancel_run)
        self.runbar.results_requested.connect(lambda: (self.runbar.hide(), self.go_step(PAGE_RESULTS)))
        wrap = QtWidgets.QWidget()
        wl = QtWidgets.QVBoxLayout(wrap)
        wl.setContentsMargins(40, 0, 40, 18)
        wl.addWidget(self.runbar)
        rv.addWidget(wrap)
        h.addWidget(right, 1)
        self.central.addWidget(ws)
        # --- mappe
        self.data_map = MapView()
        self.map = MapView()
        self.layer_panel = LayerPanel(self.map)
        self.time_bar = TimeBar(self.map)
        # --- passo 1: dati
        self.data_page = DataPage(self.data_map)
        self.data_page.dtm_requested.connect(self.import_dtm)
        self.data_page.outlet_requested.connect(self.start_pick_outlet)
        self.data_page.meteo_requested.connect(self.import_meteo)
        self.data_page.next_requested.connect(lambda: self.go_step(PAGE_HYDRO))
        # --- passi 2 e 3
        self.hydro_page = ActionPage(
            2, "hydro", "Idrologia", "Calcola come la pioggia si trasforma in portata lungo il torrente.",
            "Calcola idrologia", HYDRO_BASIC,
            tip="Di solito servono da pochi secondi a qualche minuto, secondo la grandezza del bacino.")
        self.sed_page = ActionPage(
            3, "sed", "Sedimento", "Stima quanto terreno viene eroso dai versanti e quanto ne trasporta il torrente.",
            "Calcola sedimento", SED_BASIC,
            tip="Passo facoltativo: se ti serve solo l'idrologia puoi fermarti al passo 2. Se l'idrologia non e' "
                "aggiornata la aggiorno io prima.")
        self.hydro_page.run_requested.connect(lambda: self.run_hydrology())
        self.sed_page.run_requested.connect(lambda: self.run_sediment())
        for pg in (self.hydro_page, self.sed_page):
            pg.results_requested.connect(lambda: self.go_step(PAGE_RESULTS))
        # --- parametri completi, albero, strumenti (dentro Avanzate)
        self.tree = StepTree()
        self.tree.step_run_requested.connect(lambda sid: self.run_steps([sid], "Calcolo di un passo tecnico"))
        self.tree.file_open_requested.connect(self._open_param_file)
        self.params = ParamsPage()
        self.params.saved.connect(self._params_saved)
        self.tools_page = ToolsPage()
        self.tools_page.run_requested.connect(self._tool_run)
        self.tools_page.layers_requested.connect(self._add_files_to_map)
        self.hydro_page.params.bind(self.params)
        self.sed_page.params.bind(self.params)
        for pg in (self.hydro_page, self.sed_page):
            pg.show_all_requested.connect(self._open_param_file)
        self.advanced = AdvancedPage(self.params, self.tree, self.tools_page, self.layer_panel)
        mb = self.advanced.maint_btns
        mb["options"].clicked.connect(self.project_options)
        mb["hydro_force"].clicked.connect(lambda: self.run_hydrology(force=True))
        mb["sed_force"].clicked.connect(lambda: self.run_sediment(force=True))
        mb["refresh"].clicked.connect(self.refresh_all)
        mb["runfolder"].clicked.connect(self.open_run_folder)
        mb["log"].clicked.connect(lambda: (self.runbar.show(), self.runbar.btn_details.setChecked(True)))
        # --- passo 4: risultati
        self.results_page = ResultsPage()
        self.results_page.element_selected.connect(self._results_selected)
        self.results_page.message.connect(self._on_log)
        self.info = QtWidgets.QTextBrowser()
        self.results_page.tabs.addTab(self.info, "Elemento")
        self.map_bar = MapResultsBar()
        self.map_bar.variable_changed.connect(self.set_map_variable)
        self.map.element_clicked.connect(self._element_clicked)
        self.data_map.point_picked.connect(self._closure_picked)
        self.map.point_picked.connect(self._closure_picked)
        self.results_stack = QtWidgets.QStackedWidget()
        self.results_stack.addWidget(self._build_results_empty())
        self.results_stack.addWidget(self._build_results())
        for w in (self.data_page, self.hydro_page, self.sed_page, self.results_stack, self.advanced):
            self.pages.addWidget(w)

    def _build_results_empty(self) -> QtWidgets.QWidget:
        w = QtWidgets.QWidget()
        v = QtWidgets.QVBoxLayout(w)
        v.setContentsMargins(40, 32, 40, 28)
        from .pages_steps import _PageHeader
        v.addWidget(_PageHeader(4, "Risultati", "Mappa, grafici e tabelle della piena e del sedimento."))
        c = Card("true")
        cl = QtWidgets.QVBoxLayout(c)
        cl.setAlignment(Qt.AlignCenter)
        cl.setSpacing(10)
        ic = QtWidgets.QLabel()
        ic.setPixmap(icon("chart", PAL["faint"]).pixmap(96, 96))
        ic.setAlignment(Qt.AlignCenter)
        cl.addWidget(ic)
        t = label("Non ci sono ancora risultati", "h2")
        t.setAlignment(Qt.AlignCenter)
        cl.addWidget(t)
        s = label("Calcola l'idrologia: appena e' pronta, qui trovi la mappa della piena e i grafici.", "help")
        s.setAlignment(Qt.AlignCenter)
        cl.addWidget(s)
        b = QtWidgets.QPushButton("Vai al calcolo dell'idrologia")
        b.setProperty("primary", True)
        b.setProperty("kind", "big")
        b.clicked.connect(lambda: self.go_step(PAGE_HYDRO))
        cl.addWidget(b, 0, Qt.AlignCenter)
        v.addWidget(c, 1)
        return w

    def _build_results(self) -> QtWidgets.QWidget:
        w = QtWidgets.QWidget()
        v = QtWidgets.QVBoxLayout(w)
        v.setContentsMargins(40, 26, 40, 18)
        v.setSpacing(14)
        from .pages_steps import _PageHeader
        v.addWidget(_PageHeader(4, "Risultati", "Fai clic su un tratto del torrente per vedere il suo grafico."))
        kr = QtWidgets.QHBoxLayout()
        kr.setSpacing(16)
        self.k_peak = Kpi("hydro", "Portata massima", PAL["blue"])
        self.k_vol = Kpi("chart", "Volume della piena", PAL["teal_lo"])
        self.k_prod = Kpi("mountain", "Sedimento prodotto", PAL["amber_lo"])
        self.k_exp = Kpi("sed", "Sedimento uscito", PAL["gravel"])
        for k in (self.k_peak, self.k_vol, self.k_prod, self.k_exp):
            kr.addWidget(k, 1)
        v.addLayout(kr)
        sp = QtWidgets.QSplitter()
        sp.setChildrenCollapsible(False)
        mc = Card("true", with_shadow=False)
        mv = QtWidgets.QVBoxLayout(mc)
        mv.setContentsMargins(14, 12, 14, 12)
        mv.setSpacing(8)
        top = QtWidgets.QHBoxLayout()
        top.addWidget(self.map_bar, 1)
        b_all = QtWidgets.QPushButton("Vedi tutto")
        b_all.setProperty("kind", "link")
        b_all.clicked.connect(lambda: self.map.zoom_all(0.12))
        b_png = QtWidgets.QPushButton("Salva immagine")
        b_png.setProperty("kind", "link")
        b_png.clicked.connect(self._export_map)
        top.addWidget(b_all)
        top.addWidget(b_png)
        mv.addLayout(top)
        mv.addWidget(self.map, 1)
        mv.addWidget(self.time_bar)
        rc = Card("true", with_shadow=False)
        rv = QtWidgets.QVBoxLayout(rc)
        rv.setContentsMargins(16, 12, 16, 12)
        rv.addWidget(self.results_page)
        sp.addWidget(mc)
        sp.addWidget(rc)
        sp.setStretchFactor(0, 5)
        sp.setStretchFactor(1, 6)
        sp.setSizes([520, 640])
        v.addWidget(sp, 1)
        return w

    def _act(self, text, slot, shortcut=None, tip=None):
        a = QtGui.QAction(text, self)
        if shortcut:
            a.setShortcut(shortcut)
        if tip:
            a.setStatusTip(tip)
        a.triggered.connect(lambda *_: slot())
        return a

    def _build_actions(self) -> None:
        A = self._act
        self.a_new = A("Nuovo progetto...", self.new_project, "Ctrl+N")
        self.a_open = A("Apri progetto...", self.open_project_dialog, "Ctrl+O")
        self.a_example = A("Progetto dimostrativo", self.open_example, None,
                           "Crea una copia del progetto dimostrativo (l'originale non viene toccato)")
        self.a_save = A("Salva le modifiche ai parametri", self.save_params, "Ctrl+S")
        self.a_png = A("Salva la mappa come immagine...", self._export_map)
        self.a_quit = A("Esci", self.close, "Ctrl+Q")
        self.a_hydro = A("Calcola idrologia", lambda: self.run_hydrology(), "F9")
        self.a_sed = A("Calcola sedimento", lambda: self.run_sediment(), "F10")
        self.a_cancel = A("Annulla il calcolo", self.cancel_run, "Esc")
        self.a_params = A("Tutti i parametri", lambda: self._open_param_file("input_dhm.dat"))
        self.a_steps = A("Passi tecnici", lambda: self._advanced_tab(1))
        self.a_dam = A("Siti per le dighe (DAM_SITING)...", lambda: self._open_tool(0))
        self.a_hand = A("Aree allagabili (HAND)...", lambda: self._open_tool(1))
        self.a_est = A("Stime automatiche dei parametri...", lambda: self._open_tool(2))
        self.a_opts = A("Opzioni del progetto (internet)...", self.project_options)
        self.a_runfolder = A("Apri la cartella di calcolo", self.open_run_folder)
        self.a_compare = A("Confronta con un altro scenario...", lambda: (self.go_step(PAGE_RESULTS),
                                                                         self.results_page._choose_compare()))
        self.a_manual = A("Manuale (PDF)", self.open_manual, "F1")
        self.a_about = A("Informazioni su CATCHments", self.about)

    def _build_menus(self) -> None:
        mb = self.menuBar()
        m = mb.addMenu("&File")
        for a in (self.a_new, self.a_open, self.a_example):
            m.addAction(a)
        self.recent_menu = m.addMenu("Progetti recenti")
        self.recent_menu.aboutToShow.connect(self._fill_recent)
        m.addSeparator()
        for a in (self.a_save, self.a_png):
            m.addAction(a)
        m.addSeparator()
        m.addAction(self.a_quit)
        m = mb.addMenu("&Calcolo")
        for a in (self.a_hydro, self.a_sed, self.a_cancel):
            m.addAction(a)
        m.addSeparator()
        m.addAction(self.a_compare)
        m = mb.addMenu("&Avanzate")
        for a in (self.a_params, self.a_steps):
            m.addAction(a)
        m.addSeparator()
        for a in (self.a_dam, self.a_hand, self.a_est):
            m.addAction(a)
        m.addSeparator()
        for a in (self.a_opts, self.a_runfolder):
            m.addAction(a)
        m = mb.addMenu("A&iuto")
        m.addAction(self.a_manual)
        m.addAction(self.a_about)

    # ------------------------------------------------------------------ navigazione e stato
    def show_welcome(self) -> None:
        if self.runner.is_running():
            return
        if self.project is not None and not self._maybe_discard_params():
            return
        self.welcome.set_recent(recent_projects())
        self.central.setCurrentIndex(0)
        self.setWindowTitle("CATCHments")

    def go_step(self, i: int) -> None:
        self.central.setCurrentIndex(1)
        self._step = i
        self.stepper.btn_adv.blockSignals(True)
        self.stepper.btn_adv.setChecked(False)
        self.stepper.btn_adv.blockSignals(False)
        self.pages.setCurrentIndex(i)
        if i == PAGE_RESULTS:
            self.results_stack.setCurrentIndex(1 if self.results is not None else 0)
        if i == PAGE_DATA:
            self.data_map.update()
        self.refresh_ui()

    def _advanced_toggled(self, on: bool) -> None:
        if on:
            self.pages.setCurrentIndex(PAGE_ADV)
            self.refresh_ui()
        else:
            self.pages.setCurrentIndex(self._step)

    def _advanced_tab(self, i: int) -> None:
        self.central.setCurrentIndex(1)
        self.stepper.btn_adv.setChecked(True)
        self.advanced.tabs.setCurrentIndex(i)

    def _open_param_file(self, fn: str) -> None:
        self.central.setCurrentIndex(1)
        self.stepper.btn_adv.setChecked(True)
        self.advanced.open_params(fn)

    def _open_tool(self, i: int) -> None:
        self.central.setCurrentIndex(1)
        self.stepper.btn_adv.setChecked(True)
        self.advanced.open_tool(i)

    # --- stato derivato dai file del progetto
    def _data_info(self) -> dict:
        p = self.project
        run = p.run_dir
        bg = self.bg_layer
        topo = (run / "node.bin").is_file() and (run / "link.bin").is_file()
        dtm_ok = bg is not None or topo or run.joinpath("dtm.dat").is_file() or run.joinpath("dtm.asc").is_file()
        if bg is not None and bg.is_dtm:
            dtm_text = (f"Celle da {abs(bg.dx):.0f} m, quota da {bg.vmin:.0f} a {bg.vmax:.0f} m.")
        elif topo:
            dtm_text = "Terreno gia' elaborato: il reticolo dei corsi d'acqua e' pronto."
        elif dtm_ok:
            dtm_text = "Terreno caricato."
        else:
            dtm_text = "Serve un file DTM (GeoTIFF o ASC) in coordinate metriche."
        rs = None
        dhm = run / "input_dhm.dat"
        if dhm.is_file():
            try:
                d = read_dat(dhm)
                x = d.get_float("River section x-coordinate rs_x")
                y = None
                for lab in schemas.RS_Y_LABELS:
                    y = d.get_float(lab)
                    if y is not None:
                        break
                if x and y:
                    rs = (x, y)
            except Exception:
                rs = None
        outlet_ok = rs is not None or topo
        outlet_text = (f"Impostata in x = {_it(rs[0], 0)}, y = {_it(rs[1], 0)}." if rs
                       else ("Gia' definita nel reticolo del progetto." if topo
                             else "Fai clic sulla mappa dove il torrente esce dal bacino."))
        meteo_dir = run / "meteo"
        has = meteo_dir.is_dir() and any(meteo_dir.rglob("*.dat"))
        met_proc = (run / "node_met.bin").is_file()
        if has:
            vars_ = sorted(d.name for d in meteo_dir.iterdir() if d.is_dir())
            meteo_text = "Serie importate: " + (", ".join(vars_) or "si") + "."
        elif met_proc:
            meteo_text = "Dati meteo gia' elaborati dal modello."
        else:
            meteo_text = "Pioggia costante, impostata nei parametri. Per un evento reale importa un file CSV."
        return {"dtm_ok": dtm_ok, "dtm_text": dtm_text, "outlet_ok": outlet_ok, "outlet_text": outlet_text,
                "meteo_ok": has or met_proc, "meteo_has": has, "meteo_text": meteo_text, "has_map": bg is not None,
                "rs": rs}

    def _states(self) -> dict:
        """Stato dei quattro passi: todo | done | stale | blocked, derivato da file e piani di lancio."""
        p = self.project
        info = self._data_info()
        ready = info["dtm_ok"] and info["outlet_ok"]
        run = p.run_dir
        has_h = (run / "node_flow.bin").is_file() and (run / "link_flow.bin").is_file()
        has_s = (run / "node_sed.bin").is_file() and (run / "sed_link_summary.csv").is_file()
        plan_h = steps.plan_hydrology(p, notes=[])
        plan_s = steps.plan_sediment(p, notes=[])
        hyd = "blocked" if not ready and not has_h else ("todo" if not has_h else ("done" if not plan_h else "stale"))
        sed = "blocked" if not ready and not has_s else ("todo" if not has_s else ("done" if not plan_s else "stale"))
        return {"info": info, "ready": ready, "hydro": hyd, "sed": sed, "has_h": has_h, "has_s": has_s}

    def refresh_ui(self) -> None:
        """Aggiorna stepper e schermate in base ai file del progetto."""
        if self.project is None:
            return
        try:
            st = self._states()
        except Exception as exc:  # non deve mai bloccare l'interfaccia
            log.exception("stato dei passi")
            self.console.append(f"Stato non aggiornato: {exc}", "warning")
            return
        info = st["info"]
        self.data_page.refresh(info)
        self.stepper.set_project_name(self.project.name)
        running = self._busy
        cur = None if self.pages.currentIndex() == PAGE_ADV else self._step

        def run_state(page_key: str, state: str, kind: str):
            if running and self._run_kind in (page_key, "both"):
                return ("running", "In corso...")
            return {"done": ("done", "Fatto"), "stale": ("stale", "Da aggiornare"), "blocked": ("todo", "Prima i dati"),
                    "todo": ("todo", "Da fare" if page_key == "hydro" else "Facoltativo")}[state]
        res_state = ("done", "Disponibili") if self.results is not None else ("todo", "Dopo il calcolo")
        self.stepper.set_states([("done", "Fatto") if st["ready"] else ("todo", "Da completare"),
                                 run_state("hydro", st["hydro"], "hydro"), run_state("sed", st["sed"], "sed"),
                                 res_state], cur)
        # pagina Idrologia
        h = "running" if running and self._run_kind in ("hydro", "both") else st["hydro"]
        txt = {"running": ("Calcolo in corso", "Sto lavorando: segui l'avanzamento qui sotto. Puoi annullare quando vuoi.",
                           "Calcolo in corso..."),
               "blocked": ("Prima servono i dati", "Torna al passo 1 e indica il terreno e la chiusura del bacino.",
                           "Calcola idrologia"),
               "todo": ("Pronta da calcolare", "Con un clic il modello trasforma la pioggia in portata lungo il torrente.",
                        "Calcola idrologia"),
               "done": ("Idrologia aggiornata", "I risultati sono pronti. Se cambi i parametri puoi ricalcolare.",
                        "Ricalcola idrologia"),
               "stale": ("Da aggiornare", "Dati o parametri sono cambiati dopo l'ultimo calcolo.", "Aggiorna idrologia")}[h]
        self.hydro_page.set_status(h, txt[0], txt[1], txt[2], results=self.results is not None and not running)
        self.hydro_page.btn_run.setEnabled(h not in ("blocked", "running") and not running)
        s = "running" if running and self._run_kind in ("sed", "both") else st["sed"]
        txt = {"running": ("Calcolo in corso", "Sto lavorando: segui l'avanzamento qui sotto. Puoi annullare quando vuoi.",
                           "Calcolo in corso..."),
               "blocked": ("Prima servono i dati", "Torna al passo 1 e indica il terreno e la chiusura del bacino.",
                           "Calcola sedimento"),
               "todo": ("Pronto da calcolare", "Un clic: se l'idrologia non e' aggiornata la aggiorno io, poi calcolo il "
                                               "sedimento.", "Calcola sedimento"),
               "done": ("Sedimento aggiornato", "I risultati sono pronti. Se cambi i parametri puoi ricalcolare.",
                        "Ricalcola sedimento"),
               "stale": ("Da aggiornare", "I dati o l'idrologia sono cambiati dopo l'ultimo calcolo del sedimento.",
                         "Aggiorna sedimento")}[s]
        self.sed_page.set_status(s, txt[0], txt[1], txt[2],
                                 results=st["has_s"] and self.results is not None and not running)
        self.sed_page.btn_run.setEnabled(s != "blocked" and not running)
        self.hydro_page.params.refresh()
        self.sed_page.params.refresh()
        self.tree.refresh(self.project)
        self._update_actions()

    def _update_actions(self) -> None:
        has = self.project is not None
        busy = self.runner.is_running()
        for a in (self.a_hydro, self.a_sed):
            a.setEnabled(has and not busy)
        for a in (self.a_save, self.a_params, self.a_steps, self.a_dam, self.a_hand, self.a_est, self.a_opts,
                  self.a_runfolder, self.a_compare, self.a_png):
            a.setEnabled(has)
        self.a_cancel.setEnabled(busy)

    def _set_busy(self, busy: bool) -> None:
        self._busy = busy
        self._update_actions()
        self.tree.setEnabled(not busy)
        self.tools_page.setEnabled(not busy)
        self.params.setEnabled(not busy)
        for pg in (self.hydro_page, self.sed_page):
            pg.params.setEnabled(not busy)
        for w in (self.data_page,):
            w.setEnabled(not busy)

    def _fill_recent(self) -> None:
        self.recent_menu.clear()
        rec = recent_projects()
        if not rec:
            self.recent_menu.addAction("(nessuno)").setEnabled(False)
        for p in rec:
            self.recent_menu.addAction(p, lambda pp=p: self.open_project(pp))

    # ------------------------------------------------------------------ progetto
    def set_project(self, proj: Project) -> None:
        self.map.stop()
        self.project = proj
        add_recent(proj.folder)
        self.setWindowTitle(f"CATCHments - {proj.name}")
        self.params.set_project(proj)
        self.tools_page.set_project(proj)
        self.results_page.set_project(proj)
        self.runbar.hide()
        self.console.text.clear()
        self.results = None
        self.reload_map()
        self.reload_results()
        self.console.append(f"Progetto aperto: {proj.folder}", "success")
        self.statusBar().showMessage(f"Progetto {proj.name}")
        # apre il passo giusto: risultati se ci sono, altrimenti il primo passo da fare
        st = self._states()
        if self.results is not None:
            first = PAGE_RESULTS
        elif not st["ready"]:
            first = PAGE_DATA
        elif st["hydro"] != "done":
            first = PAGE_HYDRO
        else:
            first = PAGE_SED
        self.go_step(first)

    def _maybe_discard_params(self) -> bool:
        if self.project is not None and self.params.any_modified():
            r = QtWidgets.QMessageBox.question(
                self, "Modifiche non salvate", "Hai cambiato dei parametri senza salvarli. Vuoi salvarli prima di continuare?",
                QtWidgets.QMessageBox.Save | QtWidgets.QMessageBox.Discard | QtWidgets.QMessageBox.Cancel)
            if r == QtWidgets.QMessageBox.Cancel:
                return False
            if r == QtWidgets.QMessageBox.Save:
                self.save_params()
        return True

    def new_project(self) -> None:
        if not self._maybe_discard_params():
            return
        dlg = NewProjectDialog(self)
        if not dlg.exec():
            return
        try:
            proj = Project.create(dlg.folder(), dlg.project_name(), "empty")
        except (ProjectError, OSError) as exc:
            QtWidgets.QMessageBox.warning(self, "Il progetto non e' stato creato",
                                          f"{exc}\n\nProva a scegliere un'altra cartella (Cambia cartella...).")
            return
        self.set_project(proj)
        self.go_step(PAGE_DATA)

    def open_project_dialog(self) -> None:
        d = QtWidgets.QFileDialog.getExistingDirectory(self, "Apri progetto: scegli la cartella del progetto",
                                                       str(paths.default_projects_dir()))
        if d:
            self.open_project(d)

    def open_project(self, folder) -> None:
        if not self._maybe_discard_params():
            return
        try:
            self.set_project(Project.open(folder))
        except ProjectError as exc:
            QtWidgets.QMessageBox.warning(self, "Questa cartella non e' un progetto",
                                          f"{exc}\n\nScegli la cartella che contiene il file project.catchments.json.")

    def open_example(self, base: Path | None = None) -> Project | None:
        if not self._maybe_discard_params():
            return None
        base = Path(base) if isinstance(base, (str, Path)) and base else paths.default_projects_dir()
        folder = base / "Progetto_dimostrativo"
        n = 1
        while folder.exists():
            n += 1
            folder = base / f"Progetto_dimostrativo_{n}"
        try:
            p = Project.create(folder, "Progetto dimostrativo", "demo")
        except ProjectError as exc:
            QtWidgets.QMessageBox.warning(self, "Esempio non disponibile", str(exc))
            return None
        self.set_project(p)
        return p

    def save_params(self) -> None:
        if self.project is None:
            return
        done = []
        for fn, ed in self.params.editors.items():
            if ed.is_modified() and ed.save():
                done.append(fn)
        for page in (self.tools_page.dam, self.tools_page.hand):
            if page.editor.is_modified() and page.editor.save():
                done.append(page.filename)
        self.console.append(("Salvati: " + ", ".join(done) + " (copie di sicurezza .bak create)") if done
                            else "Nessuna modifica da salvare.", "success" if done else "info")
        self.refresh_all()

    def _commit_params(self) -> bool:
        """Salva i parametri modificati prima di un calcolo (copia .bak); ferma tutto se ci sono valori non validi."""
        bad: list[str] = []
        for ed in self.params.editors.values():
            if ed.is_modified():
                bad += ed.form.errors()
        if bad:
            QtWidgets.QMessageBox.warning(
                self, "Controlla i valori", "Alcuni valori non sono validi:\n\n  - " + "\n  - ".join(bad[:6])
                + "\n\nCorreggili (campi in rosso) e riprova.")
            return False
        for ed in self.params.editors.values():
            if ed.is_modified():
                ed.save()
        return True

    def _params_saved(self, fn: str) -> None:
        self.console.append(f"{fn} salvato (copia di sicurezza .bak).", "success")
        self.refresh_ui()

    def refresh_all(self) -> None:
        if self.project is None:
            return
        self.params.reload()
        self.refresh_ui()

    def import_dtm(self) -> None:
        if self.project is None:
            return
        f, _ = QtWidgets.QFileDialog.getOpenFileName(self, "Scegli il file del terreno (DTM)", "",
                                                     "Raster (*.tif *.tiff *.asc);;Tutti i file (*.*)")
        if not f:
            return
        try:
            QtWidgets.QApplication.setOverrideCursor(Qt.WaitCursor)
            r = prepare.import_dtm(self.project, f)
        except Exception as exc:
            QtWidgets.QApplication.restoreOverrideCursor()
            QtWidgets.QMessageBox.warning(
                self, "Non riesco a leggere il terreno",
                f"{exc}\n\nCosa fare: serve un file GeoTIFF o ASCII grid con celle quadrate, in coordinate metriche "
                "(per esempio UTM).")
            return
        QtWidgets.QApplication.restoreOverrideCursor()
        self.console.append(f"DTM importato: {r['n_valid']} celle valide, quota {r['zmin']:.0f}..{r['zmax']:.0f} m.", "success")
        self.params.reload()
        self.reload_map()
        self.refresh_ui()

    def import_meteo(self) -> None:
        if self.project is None:
            return
        dlg = QtWidgets.QDialog(self)
        dlg.setWindowTitle("Importa i dati meteo da un file CSV")
        dlg.resize(760, 600)
        v = QtWidgets.QVBoxLayout(dlg)
        page = _PageMeteo()
        page.mode.setCurrentIndex(1)
        v.addWidget(page)
        bb = QtWidgets.QDialogButtonBox(QtWidgets.QDialogButtonBox.Ok | QtWidgets.QDialogButtonBox.Cancel)
        v.addWidget(bb)
        bb.accepted.connect(dlg.accept)
        bb.rejected.connect(dlg.reject)
        if not dlg.exec():
            return
        try:
            r = prepare.import_meteo_csv(self.project, page.path.text(), page.mapping(), delimiter=page.delim.currentData(),
                                         decimal=page.dec.currentData(), skip_rows=page.skip.value())
        except Exception as exc:
            QtWidgets.QMessageBox.warning(self, "Non riesco a importare i dati meteo",
                                          f"{exc}\n\nControlla che il file abbia una colonna per ogni variabile e che il "
                                          "separatore sia quello giusto.")
            return
        self.console.append(f"Meteo importato: {r['n_steps']} intervalli, variabili {', '.join(r['variables'])}.", "success")
        for n in r.get("notes", []):
            self.console.append(n, "warning")
        self.params.reload()
        self.refresh_ui()

    def start_pick_outlet(self) -> None:
        self.go_step(PAGE_DATA)
        self.data_map.set_tool("pick_closure")
        self.data_page.show_hint("Fai clic sulla mappa nel punto in cui il torrente esce dal bacino.")
        self.statusBar().showMessage("Fai clic sulla mappa nel punto di chiusura del bacino.")

    def _closure_picked(self, x: float, y: float) -> None:
        if self.project is None:
            return
        try:
            r = prepare.outlet_from_point(self.project, x, y)
        except Exception as exc:
            QtWidgets.QMessageBox.warning(self, "Chiusura non impostata",
                                          f"{exc}\n\nCosa fare: scegli un punto piu' vicino a un corso d'acqua.")
            return
        for m in (self.data_map, self.map):
            m.set_marker((r["x"], r["y"]))
            m.set_tool("select")
        self.data_page.show_hint("")
        self.console.append(f"Sezione di chiusura impostata in x={r['x']:.1f}, y={r['y']:.1f}"
                            + (f"; canale principale {r['id_ch_main']}" if r.get("id_ch_main") else ""), "success")
        if r.get("warning"):
            self.console.append(r["warning"], "warning")
        self.params.reload("input_dhm.dat")
        self.refresh_ui()
        self.statusBar().showMessage("Chiusura del bacino impostata.")

    def project_options(self) -> None:
        if self.project is None:
            return
        p = self.project
        dlg = QtWidgets.QDialog(self)
        dlg.setWindowTitle("Opzioni del progetto")
        dlg.setMinimumWidth(560)
        v = QtWidgets.QVBoxLayout(dlg)
        v.setContentsMargins(28, 24, 28, 20)
        v.setSpacing(10)
        v.addWidget(label("Stime automatiche e internet", "h2"))
        boxes = {}
        for sid, text in (("rk1_gen", "Stima automatica della permeabilita' del suolo (SoilGrids)"),
                          ("geom_gen", "Stima della forma degli alvei"),
                          ("theta_gen", "Stima dell'umidita' iniziale del suolo (ERA5-Land)")):
            c = QtWidgets.QCheckBox(text)
            c.setChecked(p.step_enabled(sid))
            boxes[sid] = c
            v.addWidget(c)
        lab = label(ONLINE_NOTICE, "muted")
        v.addWidget(lab)
        online = QtWidgets.QCheckBox("Acconsento all'uso di internet e accetto le licenze dei dati esterni")
        online.setChecked(p.allow_online)
        v.addWidget(online)
        refresh = QtWidgets.QCheckBox("Ricalcola sempre i fattori di erosione ogni volta che calcolo il sedimento")
        refresh.setChecked(bool(p.settings.get("sed", {}).get("refresh_factors", False)))
        v.addWidget(refresh)
        bb = QtWidgets.QDialogButtonBox(QtWidgets.QDialogButtonBox.Ok | QtWidgets.QDialogButtonBox.Cancel)
        v.addWidget(bb)
        bb.accepted.connect(dlg.accept)
        bb.rejected.connect(dlg.reject)
        if not dlg.exec():
            return
        for sid, c in boxes.items():
            p.set_step_enabled(sid, c.isChecked())
        p.allow_online = online.isChecked()
        p.settings.setdefault("sed", {})["refresh_factors"] = refresh.isChecked()
        p.save()
        self.refresh_ui()

    def open_run_folder(self) -> None:
        if self.project:
            QtGui.QDesktopServices.openUrl(QtCore.QUrl.fromLocalFile(str(self.project.run_dir)))

    # ------------------------------------------------------------------ esecuzione
    def _need_online(self, ids: list[str]) -> bool:
        """Chiede il consenso esplicito se un passo richiede internet e non e' ancora stato dato."""
        need = [s for s in ids if steps.step_needs_online(self.project, s)]
        if not need or self.project.allow_online:
            return True
        names = "\n  - ".join(FRIENDLY_STEP.get(s, s) for s in need)
        r = QtWidgets.QMessageBox.question(
            self, "Servono dati da internet",
            f"Per questo calcolo servono dati scaricati da internet:\n  - {names}\n\n{ONLINE_NOTICE}\n\n"
            "Vuoi dare il consenso per questo progetto?")
        if r == QtWidgets.QMessageBox.Yes:
            self.project.allow_online = True
            self.project.save()
            return True
        return False

    def _confirm(self, title: str, text: str, yes: str = "Si', procedi") -> bool:
        box = QtWidgets.QMessageBox(QtWidgets.QMessageBox.Question, title, text, QtWidgets.QMessageBox.NoButton, self)
        b = box.addButton(yes, QtWidgets.QMessageBox.AcceptRole)
        box.addButton("Annulla", QtWidgets.QMessageBox.RejectRole)
        box.setDefaultButton(b)
        box.exec()
        return box.clickedButton() is b

    def run_steps(self, ids: list[str], title: str = "", kind: str = "other") -> bool:
        if self.project is None:
            return False
        if self.runner.is_running():
            QtWidgets.QMessageBox.information(self, "Calcolo in corso", "Attendi la fine del calcolo o premi Annulla.")
            return False
        if not self._commit_params():
            return False
        for sid in ids:
            st = steps.STEPS[sid]
            if st.optional and not self.project.step_enabled(sid):
                self.project.set_step_enabled(sid, True)
        if not self._need_online(ids):
            return False
        self.project.save()
        self._plan = list(ids)
        self._run_kind = kind
        self.console.append(f"=== Avvio {title or ', '.join(ids)}: {' -> '.join(ids)} ===", "info")
        self.runbar.start(title or "Calcolo in corso", "sed" if kind == "sed" else "hydro")
        self._set_busy(True)
        ok = self.runner.run(self.project, ids)
        if not ok:
            self._set_busy(False)
            msg = self.runner.last_error or "Il calcolo non e' partito."
            self.runbar.finish(False, msg, title="Il calcolo non e' partito")
        self.refresh_ui()
        return ok

    def _prep_plan(self, force: bool = False) -> list[str]:
        """LANDMARK e GU (reticolo) solo quando servono e si possono lanciare."""
        out: list[str] = []
        for sid in ("landmark", "gu"):
            s = steps.step_state(self.project, sid)
            if s.problems():
                continue
            if force or s.status in ("ready", "stale", "error"):
                out.append(sid)
        if "landmark" in out and "gu" not in out and not steps.step_state(self.project, "gu").problems():
            out.append("gu")
        return out

    def run_hydrology(self, force: bool = False) -> None:
        if self.project is None:
            return
        notes: list[str] = []
        plan = steps.plan_hydrology(self.project, force=force, notes=notes)
        if not plan and not force:   # tutto aggiornato: il pulsante e' "Ricalcola"
            plan = steps.plan_hydrology(self.project, force=True, notes=notes)
        for n in notes:
            self.console.append(n, "warning")
        plan = self._prep_plan(force) + plan
        self.run_steps(plan, "Calcolo dell'idrologia", "hydro")

    def run_sediment(self, force: bool = False) -> None:
        if self.project is None:
            return
        notes: list[str] = []
        plan = steps.plan_sediment(self.project, force=force, notes=notes)
        if not plan:
            plan = steps.plan_sediment(self.project, force=True, notes=notes)
        hydro = [s for s in plan if s in HYDRO_IDS]
        for n in notes:
            self.console.append(n, "warning")
        if hydro:
            plan = self._prep_plan(force) + plan
            if not self._confirm("Calcolo del sedimento", "Prima aggiorno anche l'idrologia.\n\nPoi calcolo il sedimento: "
                                 "ci vorra' un po' piu' di tempo.", "Si', procedi"):
                return
        self.run_steps(plan, "Calcolo del sedimento", "sed" if not hydro else "both")

    def cancel_run(self) -> None:
        self.runner.cancel()
        self.runbar.set_message("Sto annullando...")

    def _tool_run(self, ids: list) -> None:
        self.run_steps(list(ids), "Calcolo dello strumento", "other")

    def _on_log(self, text: str, level: str = "info") -> None:
        self.console.append(text, level)

    def _on_step_started(self, sid: str) -> None:
        n = max(len(self._plan), 1)
        k = self._plan.index(sid) + 1 if sid in self._plan else 0
        name = FRIENDLY_STEP.get(sid, steps.STEPS[sid].name_it)
        self.runbar.set_message(f"{name}  -  passo {k} di {n}" if k else name)
        self.refresh_ui()

    def _on_step_finished(self, sid: str, code: int) -> None:
        self.console.append(f"{steps.STEPS[sid].name_it}: " + ("terminato." if code == 0 else f"errore (codice {code})."),
                            "success" if code == 0 else "error")

    def _on_progress(self, done: int, total: int) -> None:
        self.runbar.set_progress(done, total)

    def _on_finished(self, ok: bool) -> None:
        self._set_busy(False)
        self.params.reload()
        self.tools_page.after_run()
        kind = self._run_kind
        self._run_kind = ""
        if ok:
            self.console.append("Calcolo completato.", "success")
            self.reload_results()
            what = {"hydro": "L'idrologia e' aggiornata.", "sed": "Il sedimento e' calcolato.",
                    "both": "Idrologia e sedimento sono aggiornati."}.get(kind, "Calcolo completato.")
            self.runbar.finish(True, what + " I risultati sono pronti.", can_show_results=self.results is not None,
                               title="Fatto!")
        else:
            raw = self.runner.last_error or "Il calcolo si e' interrotto."
            hint = hint_for_error(raw)
            self.console.append(raw, "error")
            self.runbar.finish(False, "Qualcosa non ha funzionato. Apri 'Mostra dettagli' per il messaggio tecnico.",
                               title="Il calcolo non e' andato a buon fine")
            box = QtWidgets.QMessageBox(QtWidgets.QMessageBox.Warning, "Il calcolo non e' andato a buon fine",
                                        f"Il calcolo si e' fermato.\n\nCosa e' successo: {raw}\n\nCosa fare: {hint}",
                                        QtWidgets.QMessageBox.Ok, self)
            det = box.addButton("Mostra dettagli", QtWidgets.QMessageBox.ActionRole)
            det.clicked.connect(lambda: (self.runbar.show(), self.runbar.btn_details.setChecked(True)))
            self.error_box = box
            box.open()   # non bloccante
        self.refresh_ui()

    # ------------------------------------------------------------------ mappa e risultati
    def _find_background(self):
        p = self.project
        for c in (p.run_file("dtm.asc"), *sorted(p.input_dir.glob("**/dtm_grid.tif"))):
            if Path(c).is_file():
                try:
                    return raster_layer(c, name="Terreno", ramp="terrain", shaded=True, is_dtm=True)
                except Exception as exc:
                    log.warning("DTM non leggibile %s: %s", c, exc)
        dtm = p.run_file("dtm.dat")
        if dtm.is_file() and dtm.stat().st_size < 400_000_000 and p.run_file("input_dhm.dat").is_file():
            try:
                inp = binio.read_input_dhm(p.run_file("input_dhm.dat"))
                z = np.loadtxt(dtm, dtype=np.float32)
                z[z == inp.nodata] = np.nan
                ext = (inp.xll, inp.yll, inp.xll + inp.n_cols * inp.delta_x, inp.yll + inp.n_rows * inp.delta_y)
                return RasterLayer(z, ext, name="Terreno", ramp="terrain", shaded=True, is_dtm=True)
            except Exception as exc:
                log.warning("dtm.dat non leggibile: %s", exc)
        sl = p.input_dir / "slope_pct.tif"
        if sl.is_file():
            try:
                return raster_layer(sl, name="Pendenza (%)", ramp="grigi")
            except Exception:
                pass
        return None

    def reload_map(self) -> None:
        for m in (self.map, self.data_map):
            for L in list(m.layers):
                m.remove_layer(L)
            m.set_marker(None)
        self.net_layer = None
        self.bg_layer = None
        if self.project is None:
            return
        bg = self._find_background()
        self.bg_layer = bg
        if bg is not None:
            self.map.add_layer(bg)
            self.data_map.add_layer(bg)
        self._place_marker()
        QtCore.QTimer.singleShot(0, lambda: self.data_map.zoom_all(0.12))

    def _place_marker(self) -> None:
        """Segnalino della chiusura: il nodo di chiusura del reticolo se c'e', altrimenti la sezione impostata."""
        xy = None
        if self.results is not None:
            try:
                net = self.results.network_with_geometry()
                c = net.node_xy()[net.node_index(self.results.outlet_node_id)]
                if np.all(np.isfinite(c)):
                    xy = (float(c[0]), float(c[1]))
            except Exception:
                xy = None
        if xy is None:
            try:
                xy = self._data_info()["rs"]
            except Exception:
                xy = None
        for m in (self.map, self.data_map):
            m.set_marker(xy)

    def reload_results(self) -> None:
        """Carica rete e risultati dalla cartella di run (se ci sono) e aggiorna mappa, KPI e schede."""
        if self.project is None:
            return
        run = self.project.run_dir
        self.results = None
        if (run / "input_dhm.dat").is_file() and (run / "node.bin").is_file() and (run / "link.bin").is_file():
            try:
                r = RunResults(run)
                if r.has_flow:
                    r.network_with_geometry()
                    self.results = r
            except Exception as exc:
                self.console.append(f"Risultati non caricati: {exc}", "warning")
        self.results_page.set_results(self.results, self.project.name)
        if self.results is None and self.net_layer is not None:
            self.map.remove_layer(self.net_layer)
            self.net_layer = None
        self.map_bar.blockSignals(True)
        self.map_bar.set_variable(self.map_var)
        self.map_bar.blockSignals(False)
        self._apply_map_var(self.map_var)
        self.results_stack.setCurrentIndex(1 if self.results is not None else 0)
        self._update_kpis()
        self._place_marker()
        QtCore.QTimer.singleShot(0, lambda: self.map.zoom_all(0.12))

    def _update_kpis(self) -> None:
        res = self.results
        if res is None:
            return
        try:
            t, q = res.outlet_discharge()
            i = int(np.nanargmax(q))
            self.k_peak.set(_it(float(q[i]), 0 if q[i] >= 100 else 1), "m³/s", f"alle ore {t[i] / 3600:.1f} dall'inizio".replace(".", ","))
            vol = float((getattr(np, "trapezoid", None) or np.trapz)(q, t))
            if vol >= 1e6:
                self.k_vol.set(_it(vol / 1e6, 2), "milioni di m³", "in tutto l'evento")
            else:
                self.k_vol.set(_it(vol / 1e3, 0), "migliaia di m³", "in tutto l'evento")
        except Exception as exc:
            log.warning("KPI portata: %s", exc)
        if res.has_sediment:
            try:
                bal = res.sediment_balance()
                self.k_prod.set(_it(bal["hillslope_input_t"], 0), "t", "eroso dai versanti")
                self.k_exp.set(_it(bal["exported_t"], 0), "t", "oltre la chiusura")
            except Exception as exc:
                log.warning("KPI sedimento: %s", exc)
                self.k_prod.set("-", "", "non disponibile")
                self.k_exp.set("-", "", "non disponibile")
        else:
            self.k_prod.set("-", "", "calcola il sedimento (passo 3)")
            self.k_exp.set("-", "", "calcola il sedimento (passo 3)")

    def set_map_variable(self, key: str) -> None:
        self.map_var = key
        self._apply_map_var(key)

    def _apply_map_var(self, key: str) -> None:
        res = self.results
        sel = self.net_layer.selected if self.net_layer is not None else None
        had_net = self.net_layer is not None
        if self.net_layer is not None:
            self.map.remove_layer(self.net_layer)
            self.net_layer = None
        self.time_bar.labels = None
        if res is None:
            self.map.set_time_index(0)
            self.time_bar.sync()
            return
        try:
            lay, labels = make_result_layer(res, key or "peak")
        except Exception as exc:
            self.console.append(f"Non posso colorare il reticolo: {exc}", "warning")
            lay, labels = make_result_layer(res, "peak")
            self.map_bar.blockSignals(True)
            self.map_bar.set_variable("")
            self.map_bar.blockSignals(False)
        net = res.network_with_geometry()
        xy = np.nan_to_num(net.node_xy(), nan=-1e12)
        lay.nodes, lay.node_ids = xy, net.node_ids
        lay.name = "Reticolo: " + lay.name
        if not key:
            lay.set_values(None)
            lay.name = "Reticolo"
        self.net_layer = self.map.add_layer(lay, zoom=not had_net and not any(L.is_dtm for L in self.map.layers
                                                                              if isinstance(L, RasterLayer)))
        if not self.map.dtm() and not had_net:
            self.map.zoom_to_layer(lay)
        self.time_bar.labels = labels
        self.time_bar.sync()
        self.map.set_time_index(0)
        if sel:
            lay.set_selected(*sel)
        self.map.update()

    def _element_clicked(self, kind: str, i: int) -> None:
        self._show_element(kind, i)
        if self.results is not None:
            self.results_page.select_element(kind, i, emit=False)

    def _results_selected(self, kind: str, i: int) -> None:
        if self.net_layer is not None:
            self.net_layer.set_selected(kind, i)
        self._show_element(kind, i)

    def _show_element(self, kind: str, i: int) -> None:
        res = self.results
        if res is None:
            return
        net = res.network
        rows = []
        try:
            if kind == "link":
                l = net.link(i)
                rows += [("Tratto (link)", i), ("Nodo di monte", l.id_start), ("Nodo di valle", l.id_end),
                         ("Lunghezza", f"{l.length:.0f} m"), ("Pendenza", f"{l.slope:.4f}"),
                         ("Area propria", f"{l.area_m2 / 1e6:.3f} km²"), ("Area drenata", f"{l.drained_area_m2 / 1e6:.2f} km²"),
                         ("Portata massima", f"{res.link_peak_Q()[l.index]:.2f} m³/s")]
            else:
                n = net.node(i)
                rows += [("Nodo", i), ("Tratti entranti", ", ".join(map(str, n.lk_in)) or "-"),
                         ("Tratto uscente", n.lk_out or "- (chiusura)"), ("Area propria", f"{n.area_m2 / 1e6:.3f} km²"),
                         ("Area drenata", f"{n.drained_area_m2 / 1e6:.2f} km²"),
                         ("Portata massima", f"{res.node_peak_Q()[n.index]:.2f} m³/s")]
            if res.has_sediment and (res.run_dir / "sed_link_summary.csv").is_file():
                lk, nd = res.sediment_summary_tables()
                t, col = (lk, "id_link") if kind == "link" else (nd, "id_node")
                rw = t.row(col, i)
                rows += [("Sedimento prodotto", f"{rw['Y_musle_t']:.1f} t"),
                         ("Sedimento transitato", f"{rw['export_t']:.1f} t")]
                if kind == "link":
                    d = rw["dbed_t"]
                    rows.append(("Bilancio del letto", f"{d:+.1f} t ({'deposito' if d > 0 else 'erosione'})"))
        except Exception as exc:
            rows.append(("Errore", str(exc)))
        html = ("<table cellpadding=6>" + "".join(f"<tr><td style='color:{PAL['muted']}'>{a}</td><td><b>{b}</b></td></tr>"
                                                  for a, b in rows) + "</table>")
        self.info.setHtml(html)

    def _add_files_to_map(self, files: list) -> None:
        self.go_step(PAGE_RESULTS) if self.results is not None else None
        colors = ["#d64545", "#12a39a", "#9467bd", "#f0a23a"]
        for k, f in enumerate(files):
            f = Path(f)
            try:
                from ..gis import VectorLayer
                if f.suffix.lower() == ".shp":
                    L = VectorLayer.from_shapefile(f, color=colors[k % 4])
                else:
                    L = raster_layer(f, name=f.stem, ramp="viridis")
                    L.opacity = 0.7
                self.map.add_layer(L, zoom=False)
                self.console.append(f"Livello aggiunto alla mappa: {f.name}", "success")
            except Exception as exc:
                self.console.append(f"Impossibile caricare {f.name}: {exc}", "error")

    def _export_map(self) -> None:
        f, _ = QtWidgets.QFileDialog.getSaveFileName(self, "Salva la mappa come immagine", "mappa.png", "PNG (*.png)")
        if f:
            self.map.export_png(f)
            self.console.append(f"Mappa salvata in {f}", "success")

    def _cursor(self, x, y, z) -> None:
        self.coord_label.setText(f"x = {x:.0f}   y = {y:.0f}" + (f"   quota = {z:.0f} m" if z is not None else ""))

    # ------------------------------------------------------------------ aiuto
    def open_manual(self) -> None:
        p = manual_path()
        if p is None:
            QtWidgets.QMessageBox.information(self, "Manuale", "Il manuale PDF non e' stato trovato nella cartella "
                                              "CATCHments/manual.")
            return
        QtGui.QDesktopServices.openUrl(QtCore.QUrl.fromLocalFile(str(p)))

    def about(self) -> None:
        box = QtWidgets.QMessageBox(self)
        box.setWindowTitle("Informazioni su CATCHments")
        box.setTextFormat(Qt.RichText)
        box.setText(ABOUT_HTML)
        box.setIconPixmap(logo_pixmap("icona", 72))
        box.setWindowIcon(app_icon())
        box.addButton("Apri il manuale", QtWidgets.QMessageBox.ActionRole).clicked.connect(self.open_manual)
        box.addButton(QtWidgets.QMessageBox.Close)
        self.about_box = box
        box.exec()

    def closeEvent(self, ev):
        if self.runner.is_running():
            r = QtWidgets.QMessageBox.question(self, "Calcolo in corso", "Un calcolo e' in corso: vuoi interromperlo e uscire?")
            if r != QtWidgets.QMessageBox.Yes:
                ev.ignore()
                return
            self.runner.cancel()
        if not self._maybe_discard_params():
            ev.ignore()
            return
        ev.accept()


def run_app(argv: list[str] | None = None) -> int:
    """Avvia l'applicazione (usato da `python -m catchments_app`)."""
    argv = list(argv if argv is not None else sys.argv)
    app = QtWidgets.QApplication.instance() or QtWidgets.QApplication(argv)
    app.setApplicationName("CATCHments")
    app.setOrganizationName("CATCHments")
    apply_style(app)
    app.setWindowIcon(app_icon())
    win = MainWindow()
    if len(argv) > 1 and (Path(argv[1]) / "project.catchments.json").is_file():
        win.open_project(argv[1])
    win.show()
    return app.exec()
