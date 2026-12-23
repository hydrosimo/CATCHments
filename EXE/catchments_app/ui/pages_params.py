"""Pannello Parametri: moduli generati dagli schemi + tabella avanzata + anteprima del file."""
from __future__ import annotations

import logging
from pathlib import Path

from PySide6 import QtWidgets
from PySide6.QtCore import Signal

from ..core import schemas
from ..core.dat_io import read_dat
from .widgets import AdvancedTable, FilePreview, ParamForm

log = logging.getLogger(__name__)

__all__ = ["FileEditor", "ParamsPage"]


class FileEditor(QtWidgets.QWidget):
    """Editor di un singolo file di input: schede Parametri / Avanzata / Anteprima e pulsanti di salvataggio."""

    saved = Signal(str)

    def __init__(self, filename: str, parent=None, show_title: bool = True):
        super().__init__(parent)
        self.filename = filename
        self.path: Path | None = None
        lay = QtWidgets.QVBoxLayout(self)
        lay.setContentsMargins(0, 0, 0, 0)
        if show_title:
            t = QtWidgets.QLabel(f"<b>{schemas.get_schema(filename).title_it}</b>  <span style='color:#7a838c'>({filename})</span>")
            t.setWordWrap(True)
            lay.addWidget(t)
        self.form = ParamForm(filename)
        self.adv = AdvancedTable(filename)
        self.prev = FilePreview()
        self.tabs = QtWidgets.QTabWidget()
        self.tabs.addTab(self.form, "Parametri")
        self.tabs.addTab(self.adv, "Avanzata")
        self.tabs.addTab(self.prev, "Anteprima del file")
        lay.addWidget(self.tabs, 1)
        self.note = QtWidgets.QLabel("")
        self.note.setWordWrap(True)
        lay.addWidget(self.note)
        row = QtWidgets.QHBoxLayout()
        self.btn_save = QtWidgets.QPushButton("Salva (con copia .bak)")
        self.btn_save.setProperty("primary", True)
        self.btn_reset = QtWidgets.QPushButton("Ripristina predefiniti")
        self.btn_reload = QtWidgets.QPushButton("Ricarica dal file")
        for b in (self.btn_save, self.btn_reset, self.btn_reload):
            row.addWidget(b)
        row.addStretch(1)
        lay.addLayout(row)
        self.btn_save.clicked.connect(self.save)
        self.btn_reset.clicked.connect(self._reset)
        self.btn_reload.clicked.connect(lambda: self.load(self.path))
        self.form.changed.connect(self._update_state)
        self.adv.changed.connect(self._update_state)
        self.tabs.currentChanged.connect(lambda i: self._update_state())

    def load(self, path: Path | str | None) -> None:
        self.path = Path(path) if path else None
        self.form.load(self.path)
        exists = bool(self.path and self.path.is_file())
        if exists:
            self.adv.load(read_dat(self.path))
        else:
            self.adv.load(self.form.dat)
        self.note.setText("" if exists else "Il file non esiste ancora: sono mostrati i valori predefiniti; "
                                              "il salvataggio lo crea.")
        self._update_state()

    def is_modified(self) -> bool:
        return self.form.is_modified() or self.adv.is_modified()

    def _update_state(self) -> None:
        mod = self.is_modified()
        self.btn_save.setEnabled(self.path is not None and (mod or not (self.path and self.path.is_file())))
        errs = self.form.errors()
        if errs:
            self.note.setText("Valori da correggere: " + "; ".join(errs[:4]) + (" ..." if len(errs) > 4 else ""))
            self.note.setStyleSheet("color:#c62828;")
        else:
            self.note.setStyleSheet("color:#4a5560;")
            if self.path and self.path.is_file():
                self.note.setText("Modifiche non salvate (evidenziate in giallo)." if mod else "")
        if self.tabs.currentWidget() is self.prev:
            dat = self.form.dat
            if dat is not None:
                txt = self.form.preview_text()
                if self.adv.is_modified():
                    from ..core.dat_io import DatFile
                    d = DatFile.from_text(txt)
                    self.adv.apply_to(d)
                    txt = d.text()
                self.prev.setPlainText(txt)

    def save(self) -> bool:
        if self.path is None:
            return False
        errs = self.form.errors()
        if errs:
            r = QtWidgets.QMessageBox.question(
                self, "Valori fuori limite", "Alcuni valori sono fuori dai limiti consigliati:\n\n" + "\n".join(errs[:8])
                + "\n\nSalvare comunque?")
            if r != QtWidgets.QMessageBox.Yes:
                return False
        dat = self.form.apply_to_dat()
        self.adv.apply_to(dat)
        try:
            changed = dat.save(self.path, backup=True)
        except OSError as exc:
            QtWidgets.QMessageBox.critical(self, "Salvataggio non riuscito",
                                           f"Impossibile scrivere {self.path}:\n{exc}\n\nControllare i permessi della cartella.")
            return False
        self.load(self.path)
        if changed:
            self.saved.emit(self.filename)
        return changed

    def _reset(self) -> None:
        self.form.reset_all()


class ParamsPage(QtWidgets.QWidget):
    """Elenco dei file di input a sinistra e relativo editor a destra."""

    saved = Signal(str)

    def __init__(self, parent=None, files: tuple[str, ...] | None = None):
        super().__init__(parent)
        self.project = None
        self.files = files or schemas.INPUT_FILES
        lay = QtWidgets.QVBoxLayout(self)
        lay.setContentsMargins(2, 2, 2, 2)
        self.combo = QtWidgets.QComboBox()
        for fn in self.files:
            self.combo.addItem(f"{schemas.get_schema(fn).title_it}  [{fn}]", fn)
        lay.addWidget(self.combo)
        self.stack = QtWidgets.QStackedWidget()
        self.editors: dict[str, FileEditor] = {}
        for fn in self.files:
            ed = FileEditor(fn)
            ed.saved.connect(self.saved)
            self.editors[fn] = ed
            self.stack.addWidget(ed)
        lay.addWidget(self.stack, 1)
        self.combo.currentIndexChanged.connect(self._switch)

    def _switch(self, i: int) -> None:
        if self.project is not None and 0 <= i < len(self.files):
            self.stack.setCurrentIndex(i)

    def set_project(self, project) -> None:
        self.project = project
        for fn, ed in self.editors.items():
            ed.load(project.run_file(fn) if project else None)

    def open_file(self, filename: str) -> None:
        i = self.files.index(filename) if filename in self.files else -1
        if i >= 0:
            self.combo.setCurrentIndex(i)
            self.stack.setCurrentIndex(i)

    def reload(self, filename: str | None = None) -> None:
        for fn, ed in self.editors.items():
            if filename in (None, fn) and self.project is not None:
                ed.load(self.project.run_file(fn))

    def any_modified(self) -> bool:
        return any(e.is_modified() for e in self.editors.values())
