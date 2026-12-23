"""Widget riusabili: modulo parametri generato dagli schemi, tabella avanzata, anteprima, console, albero passi."""
from __future__ import annotations

import logging
import time
from pathlib import Path

from PySide6 import QtCore, QtGui, QtWidgets
from PySide6.QtCore import Qt, Signal

from ..core import schemas, steps
from ..core.dat_io import DatFile, fmt_value, norm_label, read_dat
from .style import LEVEL_COLORS, STATUS_COLORS, STATUS_LABELS, icon, status_icon

log = logging.getLogger(__name__)

__all__ = ["ParamForm", "AdvancedTable", "FilePreview", "ConsoleWidget", "StepTree", "repolish", "hint_for_error",
           "FRIENDLY_STEP"]


def repolish(w: QtWidgets.QWidget) -> None:
    w.style().unpolish(w)
    w.style().polish(w)


FRIENDLY_STEP = {
    "landmark": "Estraggo il reticolo dei corsi d'acqua dal terreno",
    "gu": "Divido il bacino in tratti e versanti",
    "meteo_gen": "Preparo i dati meteo",
    "rk1_gen": "Stimo la permeabilita' del suolo (da internet)",
    "geom_gen": "Stimo la forma degli alvei",
    "theta_gen": "Stimo l'umidita' iniziale del suolo (da internet)",
    "par_gen": "Assegno i parametri del suolo ai tratti",
    "rg": "Calcolo quanta pioggia diventa deflusso",
    "sf": "Faccio scorrere la piena lungo il reticolo",
    "sed_prepare": "Preparo i fattori di erosione del suolo",
    "sf_sed": "Calcolo erosione e trasporto di sedimento",
}


def hint_for_error(text: str) -> str:
    """Rimedio in italiano semplice per i messaggi d'errore piu' comuni."""
    t = text.lower()
    if "eseguibile" in t and "non trovato" in t:
        return ("I programmi di calcolo non sono stati trovati. Reinstallare l'applicazione oppure controllare che la "
                "cartella bin accanto al programma contenga i file .exe.")
    if "dtm.dat" in t or "dtm.asc" in t:
        return "Manca il terreno: nel passo 1 (Dati) scegliere il file del DTM."
    if "internet" in t or "online" in t:
        return ("Questo calcolo scarica dati da internet. Controllare la connessione e dare il consenso in "
                "Avanzate > Opzioni, oppure disattivare la stima automatica.")
    if "manca il file" in t or "mancano" in t:
        return ("Mancano dei dati di partenza. Controllare il passo 1 (Dati): terreno, sezione di chiusura e meteo "
                "devono essere impostati.")
    if "annullat" in t:
        return "Il calcolo e' stato interrotto. Si puo' rilanciare quando si vuole."
    return "Aprire 'Mostra dettagli' per leggere il messaggio tecnico; il log completo e' nella cartella di run del progetto."


# ----------------------------------------------------------------------------- modulo parametri
def _fmt(v) -> str:
    return fmt_value(v)


def _same(kind: str, a: str, b: str) -> bool:
    a, b = (a or "").strip(), (b or "").strip()
    if a == b:
        return True
    try:
        if kind in ("float", "int", "bool", "choice"):
            return abs(float(a.replace("D", "E")) - float(b.replace("D", "E"))) <= 1e-12 * max(1.0, abs(float(b.replace("D", "E"))))
        if kind == "floatlist":
            la = [float(x.replace("D", "E")) for x in a.split()]
            lb = [float(x.replace("D", "E")) for x in b.split()]
            return len(la) == len(lb) and all(abs(x - y) <= 1e-12 * max(1, abs(y)) for x, y in zip(la, lb))
    except ValueError:
        pass
    return " ".join(a.split()) == " ".join(b.split())


class _Row:
    """Una riga del modulo: etichetta, editor, unita', ripristino."""

    def __init__(self, form: "ParamForm", p: schemas.Param):
        self.p = p
        self.form = form
        self.orig = ""
        self.present = True
        k = p.kind
        if k == "choice" and p.choices:
            self.editor = QtWidgets.QComboBox()
            for val, lab in p.choices:
                self.editor.addItem(f"{val} - {lab}" if not isinstance(val, str) else lab, val)
            self.editor.currentIndexChanged.connect(self._edited)
        elif k == "bool":
            self.editor = QtWidgets.QCheckBox("attivo")
            self.editor.toggled.connect(self._edited)
        else:
            self.editor = QtWidgets.QLineEdit()
            self.editor.textChanged.connect(self._edited)
            if k in ("float", "int"):
                self.editor.setMaximumWidth(190)
        tip = p.help_it or p.label_it
        lim = []
        if p.vmin is not None:
            lim.append(f"min {p.vmin:g}")
        if p.vmax is not None:
            lim.append(f"max {p.vmax:g}")
        tip += f"\nPredefinito: {_fmt(p.default)} {p.unit}".rstrip()
        if lim:
            tip += "\nLimiti: " + ", ".join(lim)
        tip += f"\n(etichetta nel file: {p.key_prefix})"
        self.editor.setToolTip(tip)
        self.label = QtWidgets.QLabel(p.label_it)
        self.label.setToolTip(tip)
        self.label.setWordWrap(True)
        self.unit = QtWidgets.QLabel(p.unit)
        self.unit.setStyleSheet("color:#5f6b76;")
        self.reset = QtWidgets.QToolButton()
        self.reset.setIcon(icon("refresh", "#66778a"))
        self.reset.setIconSize(QtCore.QSize(16, 16))
        self.reset.setToolTip("Ripristina il valore predefinito")
        self.reset.clicked.connect(self.to_default)
        self.helpl = QtWidgets.QLabel(p.help_it)
        self.helpl.setWordWrap(True)
        self.helpl.setStyleSheet("color:#7a838c; font-size:8.5pt;")

    # valori
    def text(self) -> str:
        e = self.editor
        if isinstance(e, QtWidgets.QComboBox):
            d = e.currentData()
            return _fmt(d)
        if isinstance(e, QtWidgets.QCheckBox):
            return "1" if e.isChecked() else "0"
        return e.text().strip()

    def set_text(self, t: str) -> None:
        e = self.editor
        e.blockSignals(True)
        if isinstance(e, QtWidgets.QComboBox):
            idx = -1
            for i in range(e.count()):
                if _same("choice", _fmt(e.itemData(i)), t):
                    idx = i
                    break
            if idx < 0:
                e.addItem(f"{t} (valore del file)", t)
                idx = e.count() - 1
            e.setCurrentIndex(idx)
        elif isinstance(e, QtWidgets.QCheckBox):
            try:
                e.setChecked(float(t) != 0)
            except ValueError:
                e.setChecked(False)
        else:
            e.setText(t)
        e.blockSignals(False)
        self.refresh()

    def to_default(self) -> None:
        self.set_text(_fmt(self.p.default))
        self.form._changed()

    def _edited(self, *a) -> None:
        self.refresh()
        self.form._changed()

    def is_modified(self) -> bool:
        return not _same(self.p.kind, self.text(), self.orig)

    def validate(self) -> str:
        p = self.p
        t = self.text()
        if p.kind in ("float", "int"):
            try:
                x = float(t.replace("D", "E").replace("d", "e"))
            except ValueError:
                return "non e' un numero"
            if p.kind == "int" and abs(x - round(x)) > 1e-9:
                return "deve essere intero"
            if p.vmin is not None and x < p.vmin:
                return f"sotto il minimo ({p.vmin:g})"
            if p.vmax is not None and x > p.vmax:
                return f"sopra il massimo ({p.vmax:g})"
        elif p.kind == "floatlist":
            try:
                [float(x.replace("D", "E")) for x in t.split()]
            except ValueError:
                return "elenco di numeri separati da spazi"
        return ""

    def refresh(self) -> None:
        mod = self.is_modified()
        err = self.validate() if self.present else ""
        self.editor.setProperty("modified", mod)
        self.editor.setProperty("invalid", bool(err))
        self.label.setProperty("modifiedLabel", mod)
        non_def = not _same(self.p.kind, self.text(), _fmt(self.p.default))
        self.reset.setEnabled(non_def)
        if err:
            self.editor.setToolTip(f"ATTENZIONE: {err}\n" + self.editor.toolTip().split("\n", 1)[-1])
        for w in (self.editor, self.label):
            repolish(w)


class ParamForm(QtWidgets.QScrollArea):
    """Modulo di modifica di un file `.dat` generato dallo schema in `core.schemas`."""

    changed = Signal()
    saved = Signal(str)

    def __init__(self, filename: str, parent=None):
        super().__init__(parent)
        self.filename = filename
        self.schema = schemas.get_schema(filename)
        self.path: Path | None = None
        self.dat: DatFile | None = None
        self.rows: dict[str, _Row] = {}
        self.setWidgetResizable(True)
        host = QtWidgets.QWidget()
        self.setWidget(host)
        outer = QtWidgets.QVBoxLayout(host)
        if self.schema.description_it:
            d = QtWidgets.QLabel(self.schema.description_it)
            d.setWordWrap(True)
            d.setStyleSheet("color:#4a5560;")
            outer.addWidget(d)
        for gname, params in schemas.groups(filename).items():
            box = QtWidgets.QGroupBox(gname)
            g = QtWidgets.QGridLayout(box)
            g.setColumnStretch(1, 1)
            g.setColumnMinimumWidth(0, 190)
            r = 0
            for p in params:
                row = _Row(self, p)
                self.rows[p.key_prefix] = row
                g.addWidget(row.label, r, 0)
                g.addWidget(row.editor, r, 1)
                g.addWidget(row.unit, r, 2)
                g.addWidget(row.reset, r, 3)
                r += 1
                if p.help_it:
                    g.addWidget(row.helpl, r, 0, 1, 4)
                    r += 1
            outer.addWidget(box)
        outer.addStretch(1)

    # ---------------------------------------------------------------- io
    def load(self, path: Path | str | None) -> None:
        """Carica il file (se esiste; altrimenti mostra i valori predefiniti)."""
        self.path = Path(path) if path else None
        if self.path and self.path.is_file():
            self.dat = read_dat(self.path)
        else:
            self.dat = DatFile.from_text(schemas.render_default(self.filename), self.path)
        for key, row in self.rows.items():
            v = self.dat.get(key)
            if v is None and key == schemas.RS_Y_LABELS[0]:
                v = self.dat.get(schemas.RS_Y_LABELS[1])
            row.present = v is not None
            row.orig = v if v is not None else _fmt(row.p.default)
            row.set_text(row.orig)
            row.editor.setEnabled(True)
        self.changed.emit()

    def is_modified(self) -> bool:
        return any(r.is_modified() for r in self.rows.values())

    def errors(self) -> list[str]:
        return [f"{r.p.label_it}: {r.validate()}" for r in self.rows.values() if r.validate()]

    def apply_to_dat(self) -> DatFile:
        """Copia nel DatFile solo i valori modificati (le altre righe restano identiche)."""
        assert self.dat is not None
        for key, row in self.rows.items():
            if not row.is_modified():
                continue
            val = row.text()
            ok = self.dat.set(key, val)
            if not ok and key == schemas.RS_Y_LABELS[0]:
                ok = self.dat.set(schemas.RS_Y_LABELS[1], val)
            if not ok:
                self.dat.append(key, val)
        return self.dat

    def save(self) -> bool:
        """Salva con copia `.bak`. Ritorna True se il file e' cambiato."""
        if self.path is None:
            raise ValueError("Nessun file associato al modulo.")
        dat = self.apply_to_dat()
        changed = dat.save(self.path, backup=True)
        self.load(self.path)
        self.saved.emit(self.filename)
        return changed

    def reset_all(self) -> None:
        for row in self.rows.values():
            row.set_text(_fmt(row.p.default))
        self._changed()

    def preview_text(self) -> str:
        if self.dat is None:
            return ""
        import copy
        d = copy.copy(self.dat)
        d.lines = list(self.dat.lines)
        d._items = None
        for key, row in self.rows.items():
            if row.is_modified():
                if not d.set(key, row.text()) and key == schemas.RS_Y_LABELS[0]:
                    d.set(schemas.RS_Y_LABELS[1], row.text())
        return d.text()

    def _changed(self) -> None:
        self.changed.emit()


class AdvancedTable(QtWidgets.QTableWidget):
    """Parametri del file non descritti dallo schema: etichetta (sola lettura) e valore (modificabile)."""

    changed = Signal()

    def __init__(self, filename: str, parent=None):
        super().__init__(0, 3, parent)
        self.filename = filename
        self.setHorizontalHeaderLabels(["Parametro", "Valore", "Riga"])
        self.horizontalHeader().setStretchLastSection(False)
        self.horizontalHeader().setSectionResizeMode(0, QtWidgets.QHeaderView.Stretch)
        self.setAlternatingRowColors(True)
        self._orig: list[str] = []
        self._nth: list[int] = []
        self._items = []
        self.itemChanged.connect(self._ed)
        self._busy = False

    def load(self, dat: DatFile) -> None:
        self._busy = True
        its = schemas.unknown_items(self.filename, dat)
        self._items = its
        self.setRowCount(len(its))
        self._orig, self._nth = [], []
        allits = dat.items()
        for r, it in enumerate(its):
            a = QtWidgets.QTableWidgetItem(it.label)
            a.setFlags(a.flags() & ~Qt.ItemIsEditable)
            b = QtWidgets.QTableWidgetItem(it.value)
            c = QtWidgets.QTableWidgetItem(str(it.line + 1))
            c.setFlags(c.flags() & ~Qt.ItemIsEditable)
            self.setItem(r, 0, a)
            self.setItem(r, 1, b)
            self.setItem(r, 2, c)
            self._orig.append(it.value)
            n = norm_label(it.label)
            self._nth.append(sum(1 for x in allits if x.line < it.line and norm_label(x.label).startswith(n)))
        self._busy = False

    def _ed(self, item):
        if self._busy or item.column() != 1:
            return
        mod = item.text().strip() != self._orig[item.row()].strip()
        item.setBackground(QtGui.QColor("#fff3c4") if mod else QtGui.QBrush())
        self.changed.emit()

    def apply_to(self, dat: DatFile) -> int:
        n = 0
        for r, it in enumerate(self._items):
            t = self.item(r, 1).text().strip()
            if t != self._orig[r].strip():
                if dat.set(it.label, t, self._nth[r]):
                    n += 1
        return n

    def is_modified(self) -> bool:
        return any(self.item(r, 1).text().strip() != self._orig[r].strip() for r in range(self.rowCount()))


class FilePreview(QtWidgets.QPlainTextEdit):
    def __init__(self, parent=None):
        super().__init__(parent)
        self.setReadOnly(True)
        self.setLineWrapMode(QtWidgets.QPlainTextEdit.NoWrap)
        f = QtGui.QFontDatabase.systemFont(QtGui.QFontDatabase.FixedFont)
        f.setPointSize(9)
        self.setFont(f)


# ----------------------------------------------------------------------------- console
class ConsoleWidget(QtWidgets.QWidget):
    """Console del run: barra di avanzamento + log con colori per livello."""

    def __init__(self, parent=None, compact: bool = False):
        super().__init__(parent)
        lay = QtWidgets.QVBoxLayout(self)
        lay.setContentsMargins(4, 4, 4, 4)
        top = QtWidgets.QHBoxLayout()
        self.status = QtWidgets.QLabel("Pronto.")
        self.bar = QtWidgets.QProgressBar()
        self.bar.setRange(0, 1)
        self.bar.setValue(0)
        self.bar.setMaximumWidth(320)
        self.clear_btn = QtWidgets.QPushButton("Pulisci")
        self.clear_btn.clicked.connect(lambda: self.text.clear())
        top.addWidget(self.status, 1)
        top.addWidget(self.bar)
        top.addWidget(self.clear_btn)
        if compact:
            for w in (self.status, self.bar, self.clear_btn):
                w.hide()
        else:
            lay.addLayout(top)
        self.text = QtWidgets.QTextEdit()
        self.text.setReadOnly(True)
        f = QtGui.QFontDatabase.systemFont(QtGui.QFontDatabase.FixedFont)
        f.setPointSize(9)
        self.text.setFont(f)
        self.text.setStyleSheet("background:#0f2236; color:#d6e4f3; border:0; border-radius:10px; padding:8px;")
        self.text.document().setMaximumBlockCount(20000)
        lay.addWidget(self.text, 1)

    def append(self, msg: str, level: str = "info") -> None:
        col = LEVEL_COLORS.get(level, LEVEL_COLORS["info"])
        for line in str(msg).splitlines() or [""]:
            esc = line.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")
            self.text.append(f'<span style="color:#7f95ab">{time.strftime("%H:%M:%S")}</span> '
                             f'<span style="color:{col}">{esc}</span>')
        sb = self.text.verticalScrollBar()
        sb.setValue(sb.maximum())

    def set_progress(self, done: int, total: int) -> None:
        self.bar.setRange(0, max(total, 1))
        self.bar.setValue(done)
        self.bar.setFormat(f"{done}/{total} passi")

    def set_status(self, text: str) -> None:
        self.status.setText(text)


# ----------------------------------------------------------------------------- albero del progetto
class StepTree(QtWidgets.QTreeWidget):
    """Albero del progetto: passi della catena con stato colorato e file di input."""

    step_run_requested = Signal(str)
    file_open_requested = Signal(str)

    def __init__(self, parent=None):
        super().__init__(parent)
        self.setHeaderLabels(["Progetto", "Stato"])
        self.setColumnWidth(0, 230)
        self.setRootIsDecorated(True)
        self.setAlternatingRowColors(True)
        self.setContextMenuPolicy(Qt.CustomContextMenu)
        self.customContextMenuRequested.connect(self._menu)
        self.itemDoubleClicked.connect(self._dbl)
        self._step_items: dict[str, QtWidgets.QTreeWidgetItem] = {}

    def refresh(self, project) -> None:
        self.clear()
        self._step_items.clear()
        if project is None:
            return
        root = QtWidgets.QTreeWidgetItem([project.name, ""])
        f = root.font(0)
        f.setBold(True)
        root.setFont(0, f)
        self.addTopLevelItem(root)
        states = steps.all_states(project)
        for gid, gname in steps.GROUPS.items():
            g = QtWidgets.QTreeWidgetItem([gname, ""])
            g.setFont(0, f)
            root.addChild(g)
            for sid, st in steps.STEPS.items():
                if st.group != gid:
                    continue
                s = states[sid]
                disabled = st.optional and not project.step_enabled(sid)
                it = QtWidgets.QTreeWidgetItem([st.name_it, "disattivato" if disabled else STATUS_LABELS[s.status]])
                it.setData(0, Qt.UserRole, ("step", sid))
                it.setIcon(0, status_icon("missing" if disabled else s.status))
                it.setForeground(1, QtGui.QColor(STATUS_COLORS["missing"] if disabled else STATUS_COLORS[s.status]))
                tip = st.desc_it
                if s.reasons:
                    tip += "\n" + "\n".join(s.reasons)
                for pr in s.problems():
                    tip += "\n! " + pr
                it.setToolTip(0, tip)
                it.setToolTip(1, tip)
                g.addChild(it)
                self._step_items[sid] = it
        fi = QtWidgets.QTreeWidgetItem(["File di input", ""])
        fi.setFont(0, f)
        root.addChild(fi)
        for fn in schemas.INPUT_FILES:
            ex = project.run_file(fn).is_file()
            it = QtWidgets.QTreeWidgetItem([fn, "" if ex else "assente"])
            it.setData(0, Qt.UserRole, ("file", fn))
            it.setForeground(1, QtGui.QColor(STATUS_COLORS["missing"]))
            fi.addChild(it)
        root.setExpanded(True)
        for i in range(root.childCount()):
            root.child(i).setExpanded(True)

    def _dbl(self, item, col):
        d = item.data(0, Qt.UserRole)
        if d and d[0] == "file":
            self.file_open_requested.emit(d[1])

    def _menu(self, pos):
        it = self.itemAt(pos)
        d = it.data(0, Qt.UserRole) if it else None
        if not d:
            return
        m = QtWidgets.QMenu(self)
        if d[0] == "step":
            m.addAction("Lancia solo questo passo", lambda: self.step_run_requested.emit(d[1]))
        else:
            m.addAction("Modifica i parametri", lambda: self.file_open_requested.emit(d[1]))
        m.exec(self.viewport().mapToGlobal(pos))
