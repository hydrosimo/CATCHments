"""Schermate del percorso guidato: benvenuto, Dati, Idrologia, Sedimento e sezione Avanzate."""
from __future__ import annotations

import json
import logging
import time
from pathlib import Path

from PySide6 import QtCore, QtGui, QtWidgets
from PySide6.QtCore import Qt, Signal

from .. import paths
from .pages_params import ParamsPage
from .pages_tools import ToolsPage
from .shell import ActionCard, Card, HeroBanner, h_line, label
from .style import PAL, draw_icon, icon, shadow
from .widgets import StepTree

log = logging.getLogger(__name__)

__all__ = ["WelcomePage", "DataPage", "ActionPage", "BasicParams", "AdvancedPage", "NewProjectDialog",
           "project_summary", "HYDRO_BASIC", "SED_BASIC"]

# (file, etichetta nel file, nome semplice, unita', frase di aiuto)
HYDRO_BASIC = [
    ("input_dhm.dat", "Time interval (delta_t)", "Passo di calcolo", "secondi", "Ogni quanto il modello calcola (3600 = 1 ora)."),
    ("input_dhm.dat", "End simulation interval (k_fsim)", "Durata della simulazione", "passi",
     "Numero di passi da simulare, non oltre la lunghezza dei dati meteo."),
    ("constant_mph.dat", "rk_theta_up (gi)", "Umidita' iniziale del suolo (strato superiore)", "da 0 a 1",
     "0 = suolo asciutto, 1 = saturo."),
    ("constant_mph.dat", "rk_theta_low (ri)", "Umidita' iniziale del suolo (strato profondo)", "da 0 a 1",
     "Come sopra, per lo strato piu' profondo."),
    ("constant_mph.dat", "rK_1", "Permeabilita' del suolo", "m/s", "Quanto in fretta l'acqua si infiltra."),
    ("constant_mph.dat", "v_sf", "Velocita' dell'acqua sui versanti", "m/s", "Velocita' del deflusso superficiale."),
    ("constant_mph.dat", "v_gwf", "Velocita' dell'acqua nel sottosuolo", "m/s", "Velocita' del deflusso sotterraneo."),
    ("constant_mph.dat", "rkS_sf_c", "Scabrezza dell'alveo (Strickler)", "m^(1/3)/s",
     "Piu' e' alto, piu' l'alveo e' liscio e veloce."),
]
SED_BASIC = [
    ("input_sed.dat", "hb0", "Spessore di letto che si puo' erodere", "m", "Strato di sedimento disponibile nel fondo."),
    ("input_sed.dat", "Q_bf", "Portata a bordo pieno alla chiusura", "m3/s", "Portata oltre la quale il fiume esce dall'alveo."),
    ("input_sed.dat", "K_usle", "Erodibilita' del suolo (K)", "", "Quanto il suolo si stacca facilmente."),
    ("input_sed.dat", "LS_usle", "Effetto di lunghezza e pendenza (LS)", "", "Piu' alto sui versanti lunghi e ripidi."),
    ("input_sed.dat", "C_usle", "Copertura vegetale (C)", "da 0 a 1", "0 = molto protetto, 1 = suolo nudo."),
    ("input_sed.dat", "P_usle", "Pratiche di conservazione (P)", "da 0 a 1", "1 = nessuna pratica di protezione."),
]


def project_summary(folder: str | Path) -> dict:
    """Nome, cartella, data e stato di un progetto (per le schede dei progetti recenti)."""
    f = Path(folder)
    name, created = f.name, ""
    try:
        d = json.loads((f / "project.catchments.json").read_text(encoding="utf-8"))
        name = d.get("name", name)
    except (OSError, ValueError):
        pass
    run = f / "run"
    sed = (run / "node_sed.bin").is_file()
    hydro = (run / "node_flow.bin").is_file()
    try:
        ts = (f / "project.catchments.json").stat().st_mtime
        created = time.strftime("%d/%m/%Y", time.localtime(ts))
    except OSError:
        pass
    state = "Con idrologia e sedimento" if sed else ("Con idrologia" if hydro else "In preparazione")
    return {"name": name, "folder": str(f), "date": created, "state": state, "done": hydro}


# ----------------------------------------------------------------------------- benvenuto
class _RecentCard(QtWidgets.QPushButton):
    def __init__(self, info: dict, parent=None):
        super().__init__(parent)
        self.info = info
        self.setCursor(Qt.PointingHandCursor)
        self.setFixedHeight(92)
        self.setFlat(True)
        self._hover = False
        self.setToolTip(info["folder"])
        shadow(self, blur=18, dy=3, alpha=22)

    def enterEvent(self, ev):
        self._hover = True
        self.update()

    def leaveEvent(self, ev):
        self._hover = False
        self.update()

    def paintEvent(self, ev):
        p = QtGui.QPainter(self)
        p.setRenderHint(QtGui.QPainter.Antialiasing)
        p.setRenderHint(QtGui.QPainter.TextAntialiasing)
        r = QtCore.QRectF(1, 1, self.width() - 2, self.height() - 2)
        p.setPen(QtGui.QPen(QtGui.QColor(PAL["blue"] if self._hover else PAL["border"]), 2 if self._hover else 1))
        p.setBrush(QtGui.QColor("white"))
        p.drawRoundedRect(r, 14, 14)
        done = self.info["done"]
        c = QtGui.QColor(PAL["teal"] if done else PAL["amber"])
        tile = QtCore.QRectF(16, 20, 52, 52)
        p.setPen(Qt.NoPen)
        p.setBrush(QtGui.QColor(c.red(), c.green(), c.blue(), 38))
        p.drawRoundedRect(tile, 14, 14)
        draw_icon(p, "map" if not done else "chart", tile.adjusted(12, 12, -12, -12), c.darker(115), fill=0.2)
        f = QtGui.QFont(self.font())
        f.setPointSizeF(11.5)
        f.setBold(True)
        p.setFont(f)
        p.setPen(QtGui.QColor(PAL["navy"]))
        fm = QtGui.QFontMetrics(f)
        W = int(r.width() - 96)
        p.drawText(QtCore.QRectF(84, 16, W, 26), Qt.AlignLeft | Qt.AlignVCenter,
                   fm.elidedText(self.info["name"], Qt.ElideRight, W))
        f2 = QtGui.QFont(self.font())
        f2.setPointSizeF(9.5)
        p.setFont(f2)
        p.setPen(QtGui.QColor(c.darker(125)))
        p.drawText(QtCore.QRectF(84, 42, W, 20), Qt.AlignLeft | Qt.AlignVCenter, self.info["state"])
        p.setPen(QtGui.QColor(PAL["faint"]))
        fm2 = QtGui.QFontMetrics(f2)
        p.drawText(QtCore.QRectF(84, 62, W, 20), Qt.AlignLeft | Qt.AlignVCenter,
                   fm2.elidedText(("Ultima modifica " + self.info["date"]) if self.info["date"] else "", Qt.ElideRight, W))
        p.end()


class WelcomePage(QtWidgets.QWidget):
    """Schermata iniziale: tre grandi scelte e progetti recenti come schede."""

    new_requested = Signal()
    open_requested = Signal()
    example_requested = Signal()
    recent_requested = Signal(str)

    def __init__(self, parent=None):
        super().__init__(parent)
        v = QtWidgets.QVBoxLayout(self)
        v.setContentsMargins(0, 0, 0, 0)
        v.setSpacing(0)
        v.addWidget(HeroBanner())
        scroll = QtWidgets.QScrollArea()
        scroll.setWidgetResizable(True)
        host = QtWidgets.QWidget()
        scroll.setWidget(host)
        b = QtWidgets.QVBoxLayout(host)
        b.setContentsMargins(64, 0, 64, 40)
        b.setSpacing(18)
        row = QtWidgets.QHBoxLayout()
        row.setSpacing(24)
        self.c_new = ActionCard("new", "Nuovo progetto", "Parti da un tuo terreno (DTM) e dai tuoi dati di pioggia.",
                                PAL["blue"])
        self.c_open = ActionCard("open", "Apri progetto", "Riprendi un progetto salvato su questo computer.", PAL["teal_lo"])
        self.c_ex = ActionCard("mountain", "Progetto dimostrativo",
                               "Un bacino gia' pronto con i risultati: il modo piu' veloce per provare.", PAL["amber_lo"])
        for c in (self.c_new, self.c_open, self.c_ex):
            row.addWidget(c, 1)
        wrap = QtWidgets.QWidget()
        wl = QtWidgets.QVBoxLayout(wrap)
        wl.setContentsMargins(0, 0, 0, 18)
        wl.addLayout(row)
        b.addSpacing(28)
        b.addWidget(wrap)
        b.addSpacing(6)
        self.h_recent = label("Progetti recenti", "h2")
        b.addWidget(self.h_recent)
        self.grid = QtWidgets.QGridLayout()
        self.grid.setSpacing(16)
        b.addLayout(self.grid)
        self.empty = Card("flat", with_shadow=False)
        el = QtWidgets.QVBoxLayout(self.empty)
        el.setContentsMargins(24, 20, 24, 20)
        el.addWidget(label("Qui compariranno i progetti che apri o crei. Per iniziare prova il progetto dimostrativo.", "help"))
        b.addWidget(self.empty)
        b.addStretch(1)
        v.addWidget(scroll, 1)
        self.c_new.clicked.connect(self.new_requested)
        self.c_open.clicked.connect(self.open_requested)
        self.c_ex.clicked.connect(self.example_requested)
        self._cards: list[_RecentCard] = []

    def set_recent(self, folders: list[str]) -> None:
        for c in self._cards:
            c.deleteLater()
        self._cards.clear()
        infos = [project_summary(f) for f in folders[:6]]
        self.empty.setVisible(not infos)
        for i, info in enumerate(infos):
            c = _RecentCard(info)
            c.clicked.connect(lambda _=False, f=info["folder"]: self.recent_requested.emit(f))
            self.grid.addWidget(c, i // 3, i % 3)
            self._cards.append(c)
        for col in range(3):
            self.grid.setColumnStretch(col, 1)


class NewProjectDialog(QtWidgets.QDialog):
    """Nuovo progetto: basta il nome (la cartella e' proposta, si puo' cambiare)."""

    def __init__(self, parent=None):
        super().__init__(parent)
        self.setWindowTitle("Nuovo progetto")
        self.setMinimumWidth(560)
        v = QtWidgets.QVBoxLayout(self)
        v.setContentsMargins(32, 28, 32, 24)
        v.setSpacing(12)
        v.addWidget(label("Nuovo progetto", "h2"))
        v.addWidget(label("Scegli un nome. Poi, nel passo 1, indicherai il terreno, la chiusura del bacino e i dati meteo.",
                          "help"))
        self.name = QtWidgets.QLineEdit()
        self.name.setPlaceholderText("per esempio: Bacino A, piena 30 anni")
        v.addSpacing(6)
        v.addWidget(label("Nome del progetto", "h3"))
        v.addWidget(self.name)
        self.base = paths.default_projects_dir()
        self.where = label("", "muted")
        row = QtWidgets.QHBoxLayout()
        row.addWidget(self.where, 1)
        b = QtWidgets.QPushButton("Cambia cartella...")
        b.setProperty("kind", "link")
        b.clicked.connect(self._browse)
        row.addWidget(b)
        v.addLayout(row)
        self.err = label("", "muted")
        self.err.setStyleSheet(f"color:{PAL['red']};")
        v.addWidget(self.err)
        bb = QtWidgets.QHBoxLayout()
        bb.addStretch(1)
        self.cancel = QtWidgets.QPushButton("Annulla")
        self.ok = QtWidgets.QPushButton("Crea il progetto")
        self.ok.setProperty("primary", True)
        self.ok.setEnabled(False)
        bb.addWidget(self.cancel)
        bb.addWidget(self.ok)
        v.addSpacing(8)
        v.addLayout(bb)
        self.cancel.clicked.connect(self.reject)
        self.ok.clicked.connect(self.accept)
        self.name.textChanged.connect(self._upd)
        self.name.returnPressed.connect(lambda: self.ok.isEnabled() and self.accept())
        self._upd()

    def _browse(self) -> None:
        d = QtWidgets.QFileDialog.getExistingDirectory(self, "Dove salvare il progetto", str(self.base))
        if d:
            self.base = Path(d)
            self._upd()

    def folder(self) -> Path:
        safe = "".join(c if c.isalnum() or c in "-_." else "_" for c in self.name.text().strip())
        return self.base / safe

    def _upd(self) -> None:
        f = self.folder()
        ok = bool(self.name.text().strip())
        busy = ok and f.exists() and any(f.iterdir())
        self.where.setText(f"Verra' salvato in: {f}" if ok else f"Cartella dei progetti: {self.base}")
        self.err.setText("Esiste gia' una cartella con questo nome: scegli un altro nome." if busy else "")
        self.ok.setEnabled(ok and not busy)

    def project_name(self) -> str:
        return self.name.text().strip()


# ----------------------------------------------------------------------------- parametri di base
class BasicParams(Card):
    """I pochi parametri che contano, con nomi semplici. Scrivono nei moduli completi (stessi file, copia .bak al salvataggio)."""

    show_all_requested = Signal(str)
    modified = Signal()

    def __init__(self, spec: list, title: str = "Parametri principali", subtitle: str = "", parent=None):
        super().__init__("true", with_shadow=True, parent=parent)
        self.spec = spec
        self.params_page: ParamsPage | None = None
        self.rows = []   # (file, key, QLineEdit, QLabel errore)
        v = QtWidgets.QVBoxLayout(self)
        v.setContentsMargins(26, 22, 26, 18)
        v.setSpacing(4)
        v.addWidget(label(title, "h3"))
        if subtitle:
            v.addWidget(label(subtitle, "help"))
        v.addSpacing(6)
        g = QtWidgets.QGridLayout()
        g.setHorizontalSpacing(14)
        g.setVerticalSpacing(10)
        g.setColumnStretch(0, 1)
        r = 0
        for fn, key, name, unit, help_ in spec:
            col = QtWidgets.QVBoxLayout()
            col.setSpacing(0)
            col.addWidget(label(name, ""))
            hl = label(help_, "muted")
            hl.setStyleSheet(f"color:{PAL['faint']}; font-size:9pt;")
            col.addWidget(hl)
            ed = QtWidgets.QLineEdit()
            ed.setFixedWidth(130)
            ed.setAlignment(Qt.AlignRight)
            un = label(unit, "muted", wrap=False)
            un.setFixedWidth(70)
            g.addLayout(col, r, 0)
            g.addWidget(ed, r, 1)
            g.addWidget(un, r, 2)
            ed.editingFinished.connect(lambda f=fn, k=key, e=ed: self._edited(f, k, e))
            self.rows.append((fn, key, ed, un))
            r += 1
        v.addLayout(g)
        v.addStretch(1)
        v.addSpacing(6)
        v.addWidget(h_line())
        foot = QtWidgets.QHBoxLayout()
        self.note = label("", "muted", wrap=True)
        foot.addWidget(self.note, 1)
        self.btn_all = QtWidgets.QPushButton("Mostra tutti i parametri")
        self.btn_all.setProperty("kind", "link")
        foot.addWidget(self.btn_all)
        v.addLayout(foot)
        self.btn_all.clicked.connect(lambda: self.show_all_requested.emit(self.spec[0][0]))

    def bind(self, page: ParamsPage) -> None:
        self.params_page = page
        self.refresh()

    def _row(self, fn: str, key: str):
        ed = self.params_page.editors.get(fn) if self.params_page else None
        return ed.form.rows.get(key) if ed else None

    def refresh(self) -> None:
        """Rilegge i valori dai moduli completi (che leggono i file del progetto)."""
        for fn, key, ed, un in self.rows:
            row = self._row(fn, key)
            ed.blockSignals(True)
            ed.setText(row.text() if row is not None else "")
            ed.blockSignals(False)
            ed.setEnabled(row is not None)
            ed.setProperty("invalid", False)
            ed.setProperty("modified", bool(row is not None and row.is_modified()))
            ed.style().unpolish(ed)
            ed.style().polish(ed)
        self._note()

    def _edited(self, fn: str, key: str, ed: QtWidgets.QLineEdit) -> None:
        row = self._row(fn, key)
        if row is None or not isinstance(row.editor, QtWidgets.QLineEdit):
            return
        row.editor.setText(ed.text().strip())
        err = row.validate()
        ed.setProperty("invalid", bool(err))
        ed.setProperty("modified", row.is_modified())
        ed.setToolTip(("Attenzione: " + err) if err else "")
        ed.style().unpolish(ed)
        ed.style().polish(ed)
        self._note()
        self.modified.emit()

    def _note(self) -> None:
        bad, mod = [], False
        for fn, key, ed, un in self.rows:
            row = self._row(fn, key)
            if row is None:
                continue
            mod = mod or row.is_modified()
            e = row.validate()
            if e:
                bad.append(f"{[s for s in self.spec if s[1] == key][0][2]}: {e}")
        if bad:
            self.note.setText("Controlla: " + "; ".join(bad[:2]))
            self.note.setStyleSheet(f"color:{PAL['red']};")
        elif mod:
            self.note.setText("Modifiche pronte: si salvano da sole al calcolo (con copia di sicurezza).")
            self.note.setStyleSheet(f"color:{PAL['amber_lo']};")
        else:
            self.note.setText("Valori attuali del progetto.")
            self.note.setStyleSheet(f"color:{PAL['muted']};")


# ----------------------------------------------------------------------------- passo Dati
class _Badge(QtWidgets.QWidget):
    def __init__(self, num: int, parent=None):
        super().__init__(parent)
        self.num, self.done = num, False
        self.setFixedSize(38, 38)

    def set_done(self, d: bool) -> None:
        self.done = d
        self.update()

    def paintEvent(self, ev):
        p = QtGui.QPainter(self)
        p.setRenderHint(QtGui.QPainter.Antialiasing)
        p.setPen(Qt.NoPen)
        p.setBrush(QtGui.QColor(PAL["teal"] if self.done else PAL["sky"]))
        p.drawEllipse(QtCore.QRectF(1, 1, 36, 36))
        if self.done:
            draw_icon(p, "check", QtCore.QRectF(9, 9, 20, 20), "white", width=4.2)
        else:
            f = QtGui.QFont(self.font())
            f.setBold(True)
            f.setPointSizeF(12)
            p.setFont(f)
            p.setPen(QtGui.QColor(PAL["blue"]))
            p.drawText(self.rect(), Qt.AlignCenter, str(self.num))
        p.end()


class _TaskCard(Card):
    def __init__(self, num: int, title: str, button: str, parent=None):
        super().__init__("true", parent=parent)
        v = QtWidgets.QVBoxLayout(self)
        v.setContentsMargins(20, 16, 20, 16)
        v.setSpacing(8)
        top = QtWidgets.QHBoxLayout()
        top.setSpacing(14)
        self.badge = _Badge(num)
        top.addWidget(self.badge, 0, Qt.AlignTop)
        col = QtWidgets.QVBoxLayout()
        col.setSpacing(2)
        self.title = label(title, "h3")
        self.detail = label("", "muted")
        col.addWidget(self.title)
        col.addWidget(self.detail)
        top.addLayout(col, 1)
        v.addLayout(top)
        self.btn = QtWidgets.QPushButton(button)
        v.addWidget(self.btn)

    def set_state(self, done: bool, detail: str, button: str | None = None, primary: bool | None = None) -> None:
        self.badge.set_done(done)
        self.detail.setText(detail)
        if button:
            self.btn.setText(button)
        if primary is not None:
            self.btn.setProperty("primary", primary)
            self.btn.style().unpolish(self.btn)
            self.btn.style().polish(self.btn)


class _PageHeader(QtWidgets.QWidget):
    def __init__(self, step: int, title: str, help_: str, parent=None):
        super().__init__(parent)
        v = QtWidgets.QVBoxLayout(self)
        v.setContentsMargins(0, 0, 0, 0)
        v.setSpacing(2)
        k = label(f"PASSO {step} DI 4", "muted", wrap=False)
        k.setStyleSheet(f"color:{PAL['blue']}; font-weight:700; letter-spacing:2px; font-size:9pt;")
        v.addWidget(k)
        v.addWidget(label(title, "h1", wrap=False))
        self.help = label(help_, "help")
        v.addWidget(self.help)


class DataPage(QtWidgets.QWidget):
    """Passo 1: terreno (DTM), chiusura del bacino sulla mappa, dati meteo."""

    dtm_requested = Signal()
    outlet_requested = Signal()
    meteo_requested = Signal()
    next_requested = Signal()

    def __init__(self, data_map: QtWidgets.QWidget, parent=None):
        super().__init__(parent)
        self.map = data_map
        v = QtWidgets.QVBoxLayout(self)
        v.setContentsMargins(40, 32, 40, 28)
        v.setSpacing(18)
        v.addWidget(_PageHeader(1, "Dati del bacino",
                                "Tre cose da indicare: il terreno, dove si chiude il bacino e la pioggia. Poi si calcola."))
        row = QtWidgets.QHBoxLayout()
        row.setSpacing(26)
        left = QtWidgets.QVBoxLayout()
        left.setSpacing(16)
        self.t_dtm = _TaskCard(1, "Il terreno", "Scegli il file del terreno (DTM)...")
        self.t_out = _TaskCard(2, "La chiusura del bacino", "Indicala sulla mappa")
        self.t_met = _TaskCard(3, "La pioggia (dati meteo)", "Importa da un file CSV...")
        for t in (self.t_dtm, self.t_out, self.t_met):
            left.addWidget(t)
        left.addStretch(1)
        lw = QtWidgets.QWidget()
        lw.setLayout(left)
        lw.setFixedWidth(410)
        row.addWidget(lw)
        # mappa
        self.map_card = Card("true", with_shadow=False)
        mv = QtWidgets.QVBoxLayout(self.map_card)
        mv.setContentsMargins(10, 10, 10, 10)
        mv.setSpacing(8)
        self.hint = Card("amber", with_shadow=False)
        hl = QtWidgets.QHBoxLayout(self.hint)
        hl.setContentsMargins(14, 10, 14, 10)
        self.hint_lbl = label("", "", wrap=False)
        self.hint_lbl.setStyleSheet(f"color:{PAL['amber_lo']}; font-weight:600;")
        hl.addWidget(self.hint_lbl, 1)
        self.hint.hide()
        mv.addWidget(self.hint)
        self.stack = QtWidgets.QStackedWidget()
        empty = QtWidgets.QWidget()
        el = QtWidgets.QVBoxLayout(empty)
        el.setAlignment(Qt.AlignCenter)
        ic = QtWidgets.QLabel()
        ic.setPixmap(icon("mountain", PAL["faint"]).pixmap(88, 88))
        ic.setAlignment(Qt.AlignCenter)
        el.addWidget(ic)
        t = label("Qui comparira' il tuo terreno", "h3")
        t.setAlignment(Qt.AlignCenter)
        el.addWidget(t)
        s = label("Scegli il file del terreno (DTM) a sinistra: la mappa si aprira' da sola.", "help")
        s.setAlignment(Qt.AlignCenter)
        el.addWidget(s)
        self.stack.addWidget(empty)
        self.stack.addWidget(self.map)
        mv.addWidget(self.stack, 1)
        mapwrap = QtWidgets.QFrame()
        mapwrap.setStyleSheet("QFrame { border-radius: 10px; }")
        row.addWidget(self.map_card, 1)
        v.addLayout(row, 1)
        foot = QtWidgets.QHBoxLayout()
        self.missing = label("", "help")
        foot.addWidget(self.missing, 1)
        self.btn_next = QtWidgets.QPushButton("Continua con l'idrologia")
        self.btn_next.setIcon(icon("arrow", "white"))
        self.btn_next.setLayoutDirection(Qt.RightToLeft)
        self.btn_next.setIconSize(QtCore.QSize(20, 20))
        self.btn_next.setProperty("primary", True)
        self.btn_next.setProperty("kind", "big")
        foot.addWidget(self.btn_next)
        v.addLayout(foot)
        self.t_dtm.btn.clicked.connect(self.dtm_requested)
        self.t_out.btn.clicked.connect(self.outlet_requested)
        self.t_met.btn.clicked.connect(self.meteo_requested)
        self.btn_next.clicked.connect(self.next_requested)

    def show_hint(self, text: str) -> None:
        self.hint_lbl.setText(text)
        self.hint.setVisible(bool(text))

    def refresh(self, info: dict) -> None:
        self.t_dtm.set_state(info["dtm_ok"], info["dtm_text"], "Cambia il file del terreno..." if info["dtm_ok"]
                             else "Scegli il file del terreno (DTM)...", primary=not info["dtm_ok"])
        self.t_out.set_state(info["outlet_ok"], info["outlet_text"],
                             "Cambia la chiusura sulla mappa" if info["outlet_ok"] else "Indicala sulla mappa",
                             primary=info["dtm_ok"] and not info["outlet_ok"])
        self.t_out.btn.setEnabled(info["dtm_ok"])
        self.t_met.set_state(info["meteo_ok"], info["meteo_text"],
                             "Cambia i dati meteo..." if info["meteo_has"] else "Importa da un file CSV...")
        self.stack.setCurrentIndex(1 if info.get("has_map", info["dtm_ok"]) else 0)
        ready = info["dtm_ok"] and info["outlet_ok"]
        self.btn_next.setEnabled(ready)
        miss = [n for n, ok in (("il terreno", info["dtm_ok"]), ("la chiusura del bacino", info["outlet_ok"])) if not ok]
        self.missing.setText("" if ready else "Per continuare indica ancora: " + " e ".join(miss) + ".")


# ----------------------------------------------------------------------------- passi Idrologia / Sedimento
class ActionPage(QtWidgets.QWidget):
    """Una schermata con UN solo pulsante principale, una frase di aiuto e i parametri principali."""

    run_requested = Signal()
    results_requested = Signal()
    show_all_requested = Signal(str)

    def __init__(self, step: int, kind: str, title: str, help_: str, run_text: str, spec: list, tip: str = "",
                 parent=None):
        super().__init__(parent)
        self.kind = kind
        accent = PAL["blue"] if kind == "hydro" else PAL["amber_lo"]
        self.accent = accent
        v = QtWidgets.QVBoxLayout(self)
        v.setContentsMargins(40, 32, 40, 28)
        v.setSpacing(18)
        v.addWidget(_PageHeader(step, title, help_))
        row = QtWidgets.QHBoxLayout()
        row.setSpacing(26)
        # carta di stato con il pulsante principale
        self.card = Card("true")
        self.card.setFixedWidth(440)
        c = QtWidgets.QVBoxLayout(self.card)
        c.setContentsMargins(30, 30, 30, 26)
        c.setSpacing(12)
        self.tile = QtWidgets.QLabel()
        self.tile.setFixedSize(84, 84)
        c.addWidget(self.tile, 0, Qt.AlignLeft)
        self.status_title = label("", "h2")
        self.status_text = label("", "help")
        c.addWidget(self.status_title)
        c.addWidget(self.status_text)
        c.addSpacing(10)
        self.btn_run = QtWidgets.QPushButton(run_text)
        self.btn_run.setProperty("primary", kind == "hydro")
        self.btn_run.setProperty("kind", "big" if kind == "hydro" else "amberbig")
        if kind == "sed":
            self.btn_run.setProperty("kind", "amber")
            self.btn_run.setStyleSheet("font-size:13pt; padding:14px 30px; border-radius:14px;")
        self.btn_run.setIcon(icon("play", "white" if kind == "hydro" else "#2c1c04"))
        self.btn_run.setIconSize(QtCore.QSize(22, 22))
        self.btn_run.setMinimumHeight(58)
        c.addWidget(self.btn_run)
        self.btn_results = QtWidgets.QPushButton("Vedi i risultati")
        self.btn_results.setProperty("kind", "link")
        c.addWidget(self.btn_results, 0, Qt.AlignLeft)
        self.tip = None
        if tip:
            self.tip = Card("tint", with_shadow=False)
            tl = QtWidgets.QHBoxLayout(self.tip)
            tl.setContentsMargins(14, 10, 14, 10)
            tl.setSpacing(10)
            ti = QtWidgets.QLabel()
            ti.setPixmap(icon("info", PAL["blue"]).pixmap(22, 22))
            ti.setAlignment(Qt.AlignTop)
            tl.addWidget(ti, 0, Qt.AlignTop)
            tl.addWidget(label(tip, ""), 1)
            c.addWidget(self.tip)
        c.addStretch(1)
        row.addWidget(self.card)
        self.params = BasicParams(spec, "Parametri principali",
                                  "Vanno bene cosi' per una prima prova. Cambiali solo se conosci il bacino.")
        row.addWidget(self.params, 1)
        v.addLayout(row, 1)
        self.btn_run.clicked.connect(self.run_requested)
        self.btn_results.clicked.connect(self.results_requested)
        self.params.show_all_requested.connect(self.show_all_requested)
        self.set_status("todo", "", "")

    def set_status(self, state: str, title: str, text: str, button: str | None = None, results: bool = False) -> None:
        """state: todo | done | stale | blocked."""
        col = {"todo": self.accent, "done": PAL["teal"], "stale": PAL["amber"], "blocked": PAL["faint"],
               "running": PAL["blue_hi"]}[state]
        pm = QtGui.QPixmap(168, 168)
        pm.fill(Qt.transparent)
        p = QtGui.QPainter(pm)
        p.setRenderHint(QtGui.QPainter.Antialiasing)
        cc = QtGui.QColor(col)
        g = QtGui.QLinearGradient(0, 0, 168, 168)
        g.setColorAt(0, cc.lighter(115))
        g.setColorAt(1, cc.darker(108))
        p.setPen(Qt.NoPen)
        p.setBrush(g)
        p.drawRoundedRect(QtCore.QRectF(0, 0, 168, 168), 46, 46)
        draw_icon(p, "check" if state == "done" else ("hydro" if self.kind == "hydro" else "sed"),
                  QtCore.QRectF(38, 38, 92, 92), "white", fill=0.28, width=3.2)
        p.end()
        pm.setDevicePixelRatio(2.0)
        self.tile.setPixmap(pm)
        self.status_title.setText(title)
        self.status_text.setText(text)
        if button:
            self.btn_run.setText(button)
        self.btn_results.setVisible(results)


# ----------------------------------------------------------------------------- Avanzate
class AdvancedPage(QtWidgets.QWidget):
    """Tutto cio' che serve agli esperti, chiuso di default: parametri completi, passi tecnici, strumenti, manutenzione."""

    def __init__(self, params: ParamsPage, tree: StepTree, tools: ToolsPage, layers: QtWidgets.QWidget | None = None,
                 parent=None):
        super().__init__(parent)
        v = QtWidgets.QVBoxLayout(self)
        v.setContentsMargins(40, 32, 40, 28)
        v.setSpacing(14)
        k = label("AVANZATE", "muted", wrap=False)
        k.setStyleSheet(f"color:{PAL['amber_lo']}; font-weight:700; letter-spacing:2px; font-size:9pt;")
        v.addWidget(k)
        v.addWidget(label("Impostazioni per esperti", "h1", wrap=False))
        v.addWidget(label("Non servono per un uso normale: il percorso a 4 passi basta. Qui ci sono tutti i parametri "
                          "del modello, i singoli passi di calcolo, gli strumenti (dighe, HAND, stime) e la manutenzione.",
                          "help"))
        self.tabs = QtWidgets.QTabWidget()
        v.addWidget(self.tabs, 1)
        self.params = params
        self.tree = tree
        self.tools = tools
        self.tabs.addTab(params, "Tutti i parametri")
        steps_w = QtWidgets.QWidget()
        sl = QtWidgets.QVBoxLayout(steps_w)
        sl.setContentsMargins(14, 14, 14, 14)
        sl.addWidget(label("Passi tecnici del calcolo. Doppio clic su un file per modificarlo; tasto destro su un passo "
                           "per lanciarlo da solo.", "help"))
        sl.addWidget(tree, 1)
        self.tabs.addTab(steps_w, "Passi tecnici")
        self.tabs.addTab(tools, "Strumenti")
        if layers is not None:
            lw = QtWidgets.QWidget()
            ll = QtWidgets.QVBoxLayout(lw)
            ll.setContentsMargins(14, 14, 14, 14)
            ll.addWidget(label("Livelli della mappa dei risultati: spunta per mostrare o nascondere, trascina per "
                               "cambiare l'ordine, doppio clic per lo stile.", "help"))
            ll.addWidget(layers, 1)
            self.tabs.addTab(lw, "Livelli della mappa")
        self.maint = QtWidgets.QWidget()
        ml = QtWidgets.QVBoxLayout(self.maint)
        ml.setContentsMargins(24, 22, 24, 22)
        ml.setSpacing(10)
        self.maint_btns: dict[str, QtWidgets.QPushButton] = {}
        for key, text, tip in (
                ("options", "Opzioni del progetto (internet, stime automatiche)...", "Consenso all'uso di internet e stime."),
                ("hydro_force", "Ricalcola tutta l'idrologia da zero", "Ignora cio' che e' gia' aggiornato."),
                ("sed_force", "Ricalcola tutto il sedimento (anche i fattori di erosione)", ""),
                ("refresh", "Aggiorna lo stato dei passi", ""),
                ("runfolder", "Apri la cartella di calcolo del progetto", "Contiene tutti i file di input e di output."),
                ("log", "Mostra i dettagli dell'ultimo calcolo", "Apre l'elenco dettagliato dei messaggi del calcolo.")):
            b = QtWidgets.QPushButton(text)
            b.setToolTip(tip)
            b.setMinimumHeight(44)
            b.setStyleSheet("text-align:left; padding-left:18px;")
            ml.addWidget(b)
            self.maint_btns[key] = b
        ml.addStretch(1)
        self.tabs.addTab(self.maint, "Manutenzione")

    def open_params(self, filename: str) -> None:
        self.params.open_file(filename)
        self.tabs.setCurrentWidget(self.params)

    def open_tool(self, i: int) -> None:
        self.tabs.setCurrentWidget(self.tools)
        self.tools.setCurrentIndex(i)
