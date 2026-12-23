"""Componenti dell'interfaccia guidata: carte, stepper laterale a 4 passi, barra di avanzamento leggibile, schede di azione."""
from __future__ import annotations

from PySide6 import QtCore, QtGui, QtWidgets
from PySide6.QtCore import Qt, Signal

from .style import PAL, draw_icon, icon, logo_pixmap, shadow
from .widgets import ConsoleWidget, repolish

__all__ = ["Card", "StepButton", "Stepper", "RunBar", "ActionCard", "label", "h_line", "STEP_DEFS", "HeroBanner", "Kpi"]

# (icona, titolo, sottotitolo "da fare")
STEP_DEFS = (("data", "Dati", "Terreno, chiusura, meteo"),
             ("hydro", "Idrologia", "Dalla pioggia alla piena"),
             ("sed", "Sedimento", "Erosione e trasporto solido"),
             ("results", "Risultati", "Mappa, grafici, tabelle"))


def label(text: str = "", role: str = "", wrap: bool = True, parent=None) -> QtWidgets.QLabel:
    lb = QtWidgets.QLabel(text, parent)
    if role:
        lb.setProperty("role", role)
    lb.setWordWrap(wrap)
    return lb


def h_line() -> QtWidgets.QFrame:
    f = QtWidgets.QFrame()
    f.setFixedHeight(1)
    f.setStyleSheet(f"background:{PAL['border']}; border:0;")
    return f


class Card(QtWidgets.QFrame):
    """Carta bianca con angoli arrotondati e ombra morbida."""

    def __init__(self, kind: str = "true", with_shadow: bool = True, parent=None):
        super().__init__(parent)
        self.setProperty("card", kind)
        self.setObjectName("card")
        if with_shadow:
            shadow(self)


# ----------------------------------------------------------------------------- stepper
class StepButton(QtWidgets.QAbstractButton):
    """Un passo: cerchio con icona grande, titolo e stato (da fare / fatto / da aggiornare / in corso)."""

    SUBS = {"done": "Fatto", "stale": "Da aggiornare", "running": "In corso...", "todo": "Da fare"}

    def __init__(self, idx: int, total: int, icon_name: str, title: str, hint: str, parent=None):
        super().__init__(parent)
        self.idx, self.total, self.icon_name, self.title, self.hint = idx, total, icon_name, title, hint
        self.state = "todo"
        self.sub = hint
        self.current = False
        self.setCheckable(False)
        self.setCursor(Qt.PointingHandCursor)
        self.setMouseTracking(True)
        self.setFixedHeight(96)
        self.setMinimumWidth(250)
        self._hover = False

    def set_state(self, state: str, sub: str | None = None, current: bool | None = None) -> None:
        self.state = state
        self.sub = sub if sub is not None else self.SUBS.get(state, "")
        if current is not None:
            self.current = current
        self.update()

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
        W, H = self.width(), self.height()
        r = QtCore.QRectF(12, 6, W - 24, H - 12)
        if self.current or self._hover:
            p.setPen(Qt.NoPen)
            p.setBrush(QtGui.QColor(255, 255, 255, 36 if self.current else 16))
            p.drawRoundedRect(r, 16, 16)
        if self.current:
            p.setBrush(QtGui.QColor(PAL["amber"]))
            p.drawRoundedRect(QtCore.QRectF(r.left(), r.center().y() - 20, 5, 40), 2.5, 2.5)
        cx, cy, R = r.left() + 42, H / 2.0, 25.0
        # tratti di collegamento tra i passi
        ln = QtGui.QPen(QtGui.QColor(255, 255, 255, 40), 2.5, Qt.SolidLine, Qt.RoundCap)
        if self.idx > 0:
            p.setPen(ln)
            p.drawLine(QtCore.QPointF(cx, 0), QtCore.QPointF(cx, cy - R - 3))
        if self.idx < self.total - 1:
            p.setPen(QtGui.QPen(QtGui.QColor(PAL["teal"]) if self.state == "done" else QtGui.QColor(255, 255, 255, 40),
                                2.5, Qt.SolidLine, Qt.RoundCap))
            p.drawLine(QtCore.QPointF(cx, cy + R + 3), QtCore.QPointF(cx, H))
        # cerchio
        c = QtCore.QPointF(cx, cy)
        if self.current:
            p.setPen(Qt.NoPen)
            p.setBrush(QtGui.QColor("#ffffff"))
        else:
            p.setPen(QtGui.QPen(QtGui.QColor(255, 255, 255, 70), 1.6))
            p.setBrush(QtGui.QColor(255, 255, 255, 22))
        p.drawEllipse(c, R, R)
        col = {"done": "#5fe0d4", "stale": "#f6c66f", "running": "#8fc2ff", "todo": "#a9c1dd"}[self.state]
        if self.current:
            col = PAL["blue"]
        draw_icon(p, self.icon_name, QtCore.QRectF(cx - 15, cy - 15, 30, 30), col, fill=0.22, width=3.2)
        # distintivo di stato
        if self.state in ("done", "stale", "running"):
            bc = {"done": PAL["teal"], "stale": PAL["amber"], "running": PAL["blue_hi"]}[self.state]
            b = QtCore.QPointF(cx + 18, cy + 18)
            p.setPen(QtGui.QPen(QtGui.QColor(PAL["navy"]), 3))
            p.setBrush(QtGui.QColor(bc))
            p.drawEllipse(b, 10, 10)
            if self.state == "done":
                draw_icon(p, "check", QtCore.QRectF(b.x() - 6.5, b.y() - 6.5, 13, 13), "#ffffff", width=4.4)
            elif self.state == "stale":
                p.setPen(QtGui.QPen(QtGui.QColor("#ffffff"), 2.2, Qt.SolidLine, Qt.RoundCap))
                p.drawLine(QtCore.QPointF(b.x(), b.y() - 4), QtCore.QPointF(b.x(), b.y() + 1))
                p.drawPoint(QtCore.QPointF(b.x(), b.y() + 4.5))
            else:
                draw_icon(p, "refresh", QtCore.QRectF(b.x() - 6, b.y() - 6, 12, 12), "#ffffff", width=4.6)
        # testi
        x = cx + R + 18
        f = QtGui.QFont(self.font())
        f.setPointSizeF(12.5)
        f.setWeight(QtGui.QFont.Bold if self.current else QtGui.QFont.DemiBold)
        p.setFont(f)
        p.setPen(QtGui.QColor("#ffffff" if self.current else "#dbe7f4"))
        p.drawText(QtCore.QRectF(x, cy - 28, W - x - 14, 26), Qt.AlignLeft | Qt.AlignBottom,
                   f"{self.idx + 1}. {self.title}")
        f2 = QtGui.QFont(self.font())
        f2.setPointSizeF(9.8)
        p.setFont(f2)
        sc = {"done": "#5fe0d4", "stale": "#f6c66f", "running": "#8fc2ff", "todo": "#8fa9c6"}[self.state]
        p.setPen(QtGui.QColor(sc))
        p.drawText(QtCore.QRectF(x, cy + 1, W - x - 14, 22), Qt.AlignLeft | Qt.AlignTop, self.sub)
        p.end()


class _SideButton(QtWidgets.QPushButton):
    def __init__(self, text: str, icon_name: str, parent=None):
        super().__init__(text, parent)
        self.setIcon(icon(icon_name, "#c6d8ec"))
        self.setIconSize(QtCore.QSize(22, 22))
        self.setCursor(Qt.PointingHandCursor)
        self.setCheckable(True)
        self.setStyleSheet(
            "QPushButton { background: transparent; border: 0; color: #c6d8ec; text-align: left; padding: 10px 16px;"
            " border-radius: 12px; font-weight: 500; }"
            "QPushButton:hover { background: rgba(255,255,255,0.09); color: #ffffff; }"
            "QPushButton:checked { background: rgba(255,255,255,0.16); color: #ffffff; }")


class Stepper(QtWidgets.QFrame):
    """Barra laterale blu profondo: logo, 4 passi, e in basso Home / Avanzate / Aiuto."""

    step_selected = Signal(int)
    advanced_toggled = Signal(bool)
    home_requested = Signal()
    help_requested = Signal()

    def __init__(self, parent=None):
        super().__init__(parent)
        self.setObjectName("sidebar")
        self.setFixedWidth(270)
        v = QtWidgets.QVBoxLayout(self)
        v.setContentsMargins(0, 0, 0, 14)
        v.setSpacing(0)
        head = QtWidgets.QWidget()
        hl = QtWidgets.QHBoxLayout(head)
        hl.setContentsMargins(24, 26, 16, 14)
        hl.setSpacing(12)
        logo = QtWidgets.QLabel()
        logo.setPixmap(logo_pixmap("icona_negativo", 46))
        logo.setFixedSize(46, 46)
        logo.setStyleSheet("background:transparent;")
        tx = QtWidgets.QVBoxLayout()
        tx.setSpacing(0)
        t = QtWidgets.QLabel("CATCHments")
        t.setStyleSheet("color:#ffffff; font-size:15pt; font-weight:700; background:transparent;")
        s = QtWidgets.QLabel("Piene e trasporto solido")
        s.setStyleSheet("color:#6cb9f2; font-size:9.5pt; background:transparent;")
        tx.addWidget(t)
        tx.addWidget(s)
        hl.addWidget(logo)
        hl.addLayout(tx, 1)
        v.addWidget(head)
        cap = QtWidgets.QLabel("PERCORSO")
        cap.setStyleSheet("color:#6f8cab; font-size:8.5pt; font-weight:700; letter-spacing:2px; padding-left:26px;"
                          " padding-top:10px; padding-bottom:6px; background:transparent;")
        v.addWidget(cap)
        self.buttons: list[StepButton] = []
        for i, (ic, title, hint) in enumerate(STEP_DEFS):
            b = StepButton(i, len(STEP_DEFS), ic, title, hint)
            b.clicked.connect(lambda _=False, k=i: self.step_selected.emit(k))
            v.addWidget(b)
            self.buttons.append(b)
        v.addStretch(1)
        self.project_label = QtWidgets.QLabel("")
        self.project_label.setWordWrap(True)
        self.project_label.setStyleSheet("color:#8fa9c6; font-size:9.5pt; padding:0 24px 10px 24px; background:transparent;")
        v.addWidget(self.project_label)
        box = QtWidgets.QVBoxLayout()
        box.setContentsMargins(12, 0, 12, 0)
        box.setSpacing(2)
        self.btn_home = _SideButton("Schermata iniziale", "home")
        self.btn_adv = _SideButton("Avanzate", "gear")
        self.btn_help = _SideButton("Aiuto e manuale", "help")
        self.btn_home.setCheckable(False)
        self.btn_help.setCheckable(False)
        for b in (self.btn_home, self.btn_adv, self.btn_help):
            box.addWidget(b)
        v.addLayout(box)
        self.btn_home.clicked.connect(self.home_requested)
        self.btn_help.clicked.connect(self.help_requested)
        self.btn_adv.toggled.connect(self.advanced_toggled)

    def set_project_name(self, name: str) -> None:
        self.project_label.setText(f"Progetto\n{name}" if name else "")

    def set_states(self, states: list[tuple[str, str | None]], current: int | None) -> None:
        for i, (b, (st, sub)) in enumerate(zip(self.buttons, states)):
            b.set_state(st, sub, current=(i == current))


# ----------------------------------------------------------------------------- avanzamento
class RunBar(QtWidgets.QFrame):
    """Barra di avanzamento con messaggio leggibile; i dettagli tecnici (console) si aprono solo su richiesta."""

    cancel_requested = Signal()
    results_requested = Signal()

    def __init__(self, console: ConsoleWidget, parent=None):
        super().__init__(parent)
        self.setProperty("card", "true")
        self.setObjectName("runbar")
        shadow(self, blur=24, dy=-2, alpha=28)
        v = QtWidgets.QVBoxLayout(self)
        v.setContentsMargins(20, 14, 20, 14)
        v.setSpacing(10)
        row = QtWidgets.QHBoxLayout()
        row.setSpacing(16)
        self.icon_lbl = QtWidgets.QLabel()
        self.icon_lbl.setFixedSize(46, 46)
        row.addWidget(self.icon_lbl)
        mid = QtWidgets.QVBoxLayout()
        mid.setSpacing(4)
        self.title = label("", "h3", wrap=False)
        self.msg = label("", "help", wrap=False)
        self.bar = QtWidgets.QProgressBar()
        self.bar.setRange(0, 100)
        self.bar.setTextVisible(False)
        self.bar.setFixedHeight(10)
        mid.addWidget(self.title)
        mid.addWidget(self.msg)
        mid.addWidget(self.bar)
        row.addLayout(mid, 1)
        self.btn_details = QtWidgets.QPushButton("Mostra dettagli")
        self.btn_details.setProperty("kind", "link")
        self.btn_details.setCheckable(True)
        self.btn_cancel = QtWidgets.QPushButton("Annulla")
        self.btn_cancel.setProperty("kind", "danger")
        self.btn_results = QtWidgets.QPushButton("Vedi i risultati")
        self.btn_results.setProperty("primary", True)
        self.btn_close = QtWidgets.QPushButton("Chiudi")
        self.btn_close.setProperty("kind", "link")
        for b in (self.btn_details, self.btn_results, self.btn_cancel, self.btn_close):
            row.addWidget(b)
        v.addLayout(row)
        self.console = console
        console.setVisible(False)
        console.setMinimumHeight(170)
        console.setMaximumHeight(240)
        v.addWidget(console)
        self.btn_details.toggled.connect(self._toggle)
        self.btn_cancel.clicked.connect(self.cancel_requested)
        self.btn_close.clicked.connect(self.hide)
        self.btn_results.clicked.connect(self.results_requested)
        self._mode = "idle"
        self.hide()

    def _toggle(self, on: bool) -> None:
        self.console.setVisible(on)
        self.btn_details.setText("Nascondi dettagli" if on else "Mostra dettagli")

    def _set_icon(self, name: str, color: str) -> None:
        pm = QtGui.QPixmap(92, 92)
        pm.fill(Qt.transparent)
        p = QtGui.QPainter(pm)
        p.setRenderHint(QtGui.QPainter.Antialiasing)
        p.setPen(Qt.NoPen)
        c = QtGui.QColor(color)
        p.setBrush(QtGui.QColor(c.red(), c.green(), c.blue(), 32))
        p.drawRoundedRect(QtCore.QRectF(0, 0, 92, 92), 26, 26)
        draw_icon(p, name, QtCore.QRectF(22, 22, 48, 48), color, fill=0.25, width=3.2)
        p.end()
        pm.setDevicePixelRatio(2.0)
        self.icon_lbl.setPixmap(pm)

    def start(self, title: str, icon_name: str = "hydro") -> None:
        self._mode = "run"
        self._set_icon(icon_name, PAL["blue"])
        self.title.setText(title)
        self.msg.setText("Avvio del calcolo...")
        self.bar.setRange(0, 0)   # indeterminata finche' non arriva il primo avanzamento
        self.btn_cancel.show()
        self.btn_cancel.setEnabled(True)
        self.btn_results.hide()
        self.btn_close.hide()
        self.btn_details.show()
        self.show()

    def set_message(self, text: str) -> None:
        self.msg.setText(text)

    def set_progress(self, done: int, total: int) -> None:
        self.bar.setRange(0, max(total, 1) * 10)
        self.bar.setValue(done * 10)

    def finish(self, ok: bool, message: str, can_show_results: bool = False, title: str | None = None) -> None:
        self._mode = "ok" if ok else "err"
        self._set_icon("check" if ok else "warn", PAL["teal"] if ok else PAL["red"])
        if title:
            self.title.setText(title)
        self.msg.setText(message)
        self.bar.setRange(0, 100)
        self.bar.setValue(100 if ok else self.bar.value())
        self.btn_cancel.hide()
        self.btn_close.show()
        self.btn_results.setVisible(ok and can_show_results)
        self.show()


class Kpi(Card):
    """Numero chiave dei risultati: didascalia, valore grande, unita' e nota."""

    def __init__(self, icon_name: str, caption: str, accent: str = PAL["blue"], parent=None):
        super().__init__("true", parent=parent)
        self.accent = accent
        h = QtWidgets.QHBoxLayout(self)
        h.setContentsMargins(16, 12, 16, 12)
        h.setSpacing(14)
        self.tile = QtWidgets.QLabel()
        pm = QtGui.QPixmap(96, 96)
        pm.fill(Qt.transparent)
        p = QtGui.QPainter(pm)
        p.setRenderHint(QtGui.QPainter.Antialiasing)
        c = QtGui.QColor(accent)
        p.setPen(Qt.NoPen)
        p.setBrush(QtGui.QColor(c.red(), c.green(), c.blue(), 34))
        p.drawRoundedRect(QtCore.QRectF(0, 0, 96, 96), 26, 26)
        draw_icon(p, icon_name, QtCore.QRectF(24, 24, 48, 48), accent, fill=0.22, width=3.2)
        p.end()
        pm.setDevicePixelRatio(2.0)
        self.tile.setPixmap(pm)
        self.tile.setFixedSize(48, 48)
        h.addWidget(self.tile)
        col = QtWidgets.QVBoxLayout()
        col.setSpacing(0)
        self.cap = label(caption, "muted", wrap=False)
        row = QtWidgets.QHBoxLayout()
        row.setSpacing(6)
        self.value = label("-", "kpi", wrap=False)
        self.unit = label("", "kpiunit", wrap=False)
        row.addWidget(self.value)
        row.addWidget(self.unit, 0, Qt.AlignBottom)
        row.addStretch(1)
        self.sub = label("", "muted", wrap=False)
        self.sub.setStyleSheet(f"color:{PAL['faint']}; font-size:9pt;")
        col.addWidget(self.cap)
        col.addLayout(row)
        col.addWidget(self.sub)
        h.addLayout(col, 1)

    def set(self, value: str, unit: str = "", sub: str = "") -> None:
        self.value.setText(value)
        self.unit.setText(unit)
        self.sub.setText(sub)


# ----------------------------------------------------------------------------- schermata iniziale
class HeroBanner(QtWidgets.QWidget):
    """Fascia di benvenuto: sfumatura blu profondo -> blu con linee di livello stilizzate."""

    def __init__(self, parent=None):
        super().__init__(parent)
        self.setFixedHeight(230)
        lay = QtWidgets.QVBoxLayout(self)
        lay.setContentsMargins(64, 38, 64, 30)
        lay.setSpacing(6)
        row = QtWidgets.QHBoxLayout()
        row.setSpacing(18)
        logo = QtWidgets.QLabel()
        logo.setPixmap(logo_pixmap("logo_negativo", 74))
        logo.setStyleSheet("background:transparent;")
        row.addWidget(logo, 0, Qt.AlignTop)
        row.addStretch(1)
        lay.addLayout(row)
        pay = QtWidgets.QLabel("PIENE E TRASPORTO SOLIDO A SCALA DI BACINO")
        pay.setStyleSheet("color:#6cb9f2; font-size:11pt; font-weight:600; letter-spacing:3px; background:transparent;"
                          " padding-left:4px;")
        lay.addWidget(pay)
        s = QtWidgets.QLabel("Dalla pioggia alla piena e al trasporto di sedimento, in quattro passi.")
        s.setStyleSheet("color:#bcd2ea; font-size:13pt; background:transparent;")
        lay.addWidget(s)
        lay.addStretch(1)

    def paintEvent(self, ev):
        p = QtGui.QPainter(self)
        p.setRenderHint(QtGui.QPainter.Antialiasing)
        W, H = self.width(), self.height()
        g = QtGui.QLinearGradient(0, 0, W, H)
        g.setColorAt(0, QtGui.QColor(PAL["navy"]))
        g.setColorAt(0.65, QtGui.QColor("#133a7a"))
        g.setColorAt(1, QtGui.QColor("#1f5fa8"))
        p.fillRect(self.rect(), g)
        # linee di livello morbide
        import math
        for k in range(9):
            path = QtGui.QPainterPath()
            y0 = H * (0.15 + 0.11 * k)
            path.moveTo(0, y0)
            for x in range(0, W + 20, 20):
                y = y0 + 16 * math.sin(x / 170.0 + k * 0.7) + 10 * math.sin(x / 63.0 + k)
                path.lineTo(x, y)
            a = 26 if k % 3 else 44
            p.setPen(QtGui.QPen(QtGui.QColor(255, 255, 255, a), 1.4))
            p.drawPath(path)
        p.end()


class ActionCard(QtWidgets.QPushButton):
    """Grande pulsante-scheda: tessera colorata con icona, titolo e frase di spiegazione."""

    def __init__(self, icon_name: str, title: str, desc: str, accent: str = PAL["blue"], parent=None):
        super().__init__(parent)
        self.icon_name, self.title_txt, self.desc, self.accent = icon_name, title, desc, accent
        self.setCursor(Qt.PointingHandCursor)
        self.setFixedHeight(150)
        self.setMinimumWidth(260)
        self.setFlat(True)
        self._hover = False
        shadow(self, blur=26, dy=6, alpha=30)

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
        p.setPen(QtGui.QPen(QtGui.QColor(self.accent if self._hover else PAL["border"]), 2 if self._hover else 1))
        p.setBrush(QtGui.QColor("#ffffff") if not self.isDown() else QtGui.QColor(PAL["sky"]))
        p.drawRoundedRect(r, 18, 18)
        a = QtGui.QColor(self.accent)
        tile = QtCore.QRectF(24, 24, 64, 64)
        g = QtGui.QLinearGradient(tile.topLeft(), tile.bottomRight())
        g.setColorAt(0, a.lighter(120))
        g.setColorAt(1, a)
        p.setPen(Qt.NoPen)
        p.setBrush(g)
        p.drawRoundedRect(tile, 18, 18)
        draw_icon(p, self.icon_name, tile.adjusted(14, 14, -14, -14), "#ffffff", fill=0.28, width=3.2)
        f = QtGui.QFont(self.font())
        f.setPointSizeF(14.5)
        f.setBold(True)
        p.setFont(f)
        p.setPen(QtGui.QColor(PAL["navy"]))
        p.drawText(QtCore.QRectF(104, 24, r.width() - 120, 30), Qt.AlignLeft | Qt.AlignVCenter, self.title_txt)
        f2 = QtGui.QFont(self.font())
        f2.setPointSizeF(10.5)
        p.setFont(f2)
        p.setPen(QtGui.QColor(PAL["muted"]))
        p.drawText(QtCore.QRectF(104, 58, r.width() - 120, 70), Qt.AlignLeft | Qt.AlignTop | Qt.TextWordWrap, self.desc)
        # freccia
        draw_icon(p, "arrow", QtCore.QRectF(r.width() - 40, r.height() - 38, 22, 22),
                  self.accent if self._hover else PAL["faint"], fill=0, width=3.4)
        p.end()
