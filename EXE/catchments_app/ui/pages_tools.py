"""Strumenti: DAM_SITING e HAND (moduli di LANDMARK) e stime dei parametri lanciabili singolarmente."""
from __future__ import annotations

import logging
import time
from pathlib import Path

from PySide6 import QtWidgets
from PySide6.QtCore import Qt, Signal

from ..core import steps
from .pages_params import FileEditor

log = logging.getLogger(__name__)

__all__ = ["ToolsPage", "find_outputs"]

PATTERNS = {
    "dam_siting.dat": ("dam*.shp", "dam*.asc", "dam*.tif"),
    "hand.dat": ("hand*.shp", "hand*.asc", "hand*.tif", "*_hand.asc", "slope_storage*.asc"),
}
EST_INFO = {
    "rk1_gen": ("input_rk1.dat", "Conducibilita' idraulica rK_1 da SoilGrids (CC-BY 4.0). Richiede internet."),
    "geom_gen": ("input_geom.dat", "Geometria dell'alveo (W_R0, P_R0) e scabrezza (ESA WorldCover / Esri land cover). "
                                   "La scabrezza da copertura del suolo richiede internet."),
    "theta_gen": ("input_theta.dat", "Umidita' iniziale del suolo da ERA5-Land / Open-Meteo (solo uso non commerciale). "
                                     "Richiede internet."),
}


def find_outputs(run_dir: Path, filename: str, since: float | None = None) -> list[Path]:
    """File risultato (shapefile/asc/tif) di DAM_SITING o HAND presenti in `run_dir`."""
    out: list[Path] = []
    for pat in PATTERNS.get(filename, ()):
        for p in sorted(Path(run_dir).glob(pat)):
            if p not in out and (since is None or p.stat().st_mtime >= since):
                out.append(p)
    return out


class _ModulePage(QtWidgets.QWidget):
    def __init__(self, filename: str, run_text: str, parent=None):
        super().__init__(parent)
        self.filename = filename
        lay = QtWidgets.QVBoxLayout(self)
        self.editor = FileEditor(filename)
        lay.addWidget(self.editor, 3)
        box = QtWidgets.QGroupBox("Esecuzione e risultati")
        g = QtWidgets.QVBoxLayout(box)
        self.run_btn = QtWidgets.QPushButton(run_text)
        self.run_btn.setProperty("primary", True)
        self.list = QtWidgets.QListWidget()
        self.list.setMaximumHeight(110)
        self.show_btn = QtWidgets.QPushButton("Mostra in mappa i file selezionati")
        self.refresh_btn = QtWidgets.QPushButton("Cerca i risultati")
        row = QtWidgets.QHBoxLayout()
        row.addWidget(self.run_btn)
        row.addWidget(self.refresh_btn)
        row.addWidget(self.show_btn)
        g.addLayout(row)
        g.addWidget(self.list)
        lay.addWidget(box)


class ToolsPage(QtWidgets.QTabWidget):
    """`run_requested(step_ids)` lancia passi; `layers_requested(paths)` chiede alla mappa di caricarli."""

    run_requested = Signal(list)
    layers_requested = Signal(list)

    def __init__(self, parent=None):
        super().__init__(parent)
        self.project = None
        self._t0 = 0.0
        self.dam = _ModulePage("dam_siting.dat", "Lancia DAM_SITING (LANDMARK)")
        self.hand = _ModulePage("hand.dat", "Lancia HAND (LANDMARK)")
        self.addTab(self.dam, "DAM_SITING")
        self.addTab(self.hand, "HAND")
        for page in (self.dam, self.hand):
            page.run_btn.clicked.connect(lambda _=False, p=page: self._run_module(p))
            page.refresh_btn.clicked.connect(lambda _=False, p=page: self.refresh_outputs(p))
            page.show_btn.clicked.connect(lambda _=False, p=page: self._show(p))
        self.est: dict[str, tuple[FileEditor, QtWidgets.QPushButton]] = {}
        host = QtWidgets.QTabWidget()
        for sid, (fn, text) in EST_INFO.items():
            w = QtWidgets.QWidget()
            lay = QtWidgets.QVBoxLayout(w)
            info = QtWidgets.QLabel(text)
            info.setWordWrap(True)
            info.setStyleSheet("color:#4a5560;")
            ed = FileEditor(fn)
            btn = QtWidgets.QPushButton(f"Esegui la stima ({steps.STEPS[sid].name_it.split(':')[0]})")
            btn.setProperty("primary", True)
            btn.clicked.connect(lambda _=False, s=sid: self.run_requested.emit([s]))
            lay.addWidget(info)
            lay.addWidget(ed, 1)
            lay.addWidget(btn)
            host.addTab(w, steps.STEPS[sid].name_it.split(":")[0])
            self.est[sid] = (ed, btn)
        self.addTab(host, "Stime dei parametri")

    def set_project(self, project) -> None:
        self.project = project
        for page in (self.dam, self.hand):
            page.editor.load(project.run_file(page.filename) if project else None)
            self.refresh_outputs(page)
        for sid, (ed, btn) in self.est.items():
            ed.load(project.run_file(EST_INFO[sid][0]) if project else None)

    def _run_module(self, page: _ModulePage) -> None:
        if self.project is None:
            return
        ed = page.editor
        if ed.path is not None and (ed.is_modified() or not ed.path.is_file()):
            ed.save()
        self._t0 = time.time() - 2
        self.run_requested.emit(["landmark"])

    def refresh_outputs(self, page: _ModulePage, since: float | None = None) -> None:
        page.list.clear()
        if self.project is None:
            return
        for p in find_outputs(self.project.run_dir, page.filename, since):
            it = QtWidgets.QListWidgetItem(p.name)
            it.setFlags(it.flags() | Qt.ItemIsUserCheckable)
            it.setCheckState(Qt.Checked)
            it.setData(Qt.UserRole, str(p))
            page.list.addItem(it)
        if page.list.count() == 0:
            page.list.addItem("(nessun risultato trovato: lanciare il modulo)")

    def after_run(self) -> None:
        for page in (self.dam, self.hand):
            self.refresh_outputs(page)

    def _show(self, page: _ModulePage) -> None:
        paths = [Path(page.list.item(i).data(Qt.UserRole)) for i in range(page.list.count())
                 if page.list.item(i).data(Qt.UserRole) and page.list.item(i).checkState() == Qt.Checked]
        if not paths:
            QtWidgets.QMessageBox.information(self, "Nessun risultato", "Non ci sono file da mostrare: lanciare prima il modulo.")
            return
        self.layers_requested.emit(paths)
