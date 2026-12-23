"""Tema grafico moderno (blu profondo + teal/ambra), icone vettoriali disegnate via codice e fogli di stile.

Nessuna immagine esterna: le icone sono disegnate con QPainter su una griglia 48x48 e scalate a piacere; le piccole
immagini per le frecce dei menu a tendina e delle caselle di spunta vengono generate una volta in una cartella temporanea.
"""
from __future__ import annotations

import sys
import tempfile
from pathlib import Path

from PySide6 import QtCore, QtGui, QtWidgets
from PySide6.QtCore import Qt

__all__ = ["logo_pixmap", "app_icon", "STATUS_COLORS", "STATUS_LABELS", "LEVEL_COLORS", "apply_style", "icon", "draw_icon", "status_icon", "ACCENT",
           "PAL", "shadow", "font_family", "ICON_NAMES"]

# ----------------------------------------------------------------------------- palette
PAL = {
    "navy": "#0e2a5c",        # blu profondo (barra laterale)
    "navy2": "#16407f",
    "blue": "#1f5fa8",        # azione principale
    "blue_hi": "#2b74c7",
    "blue_lo": "#174d8c",
    "sky": "#e6f0fb",         # sfondo tenue dell'azzurro
    "teal": "#12a39a",        # fatto / conferma
    "teal_lo": "#0e867e",
    "teal_bg": "#dff4f2",
    "amber": "#f0a23a",       # attenzione / sedimento
    "amber_lo": "#c97d12",
    "amber_bg": "#fdf0da",
    "red": "#d64545",
    "red_bg": "#fbe6e6",
    "bg": "#f3f6fa",          # sfondo dell'applicazione
    "card": "#ffffff",
    "text": "#14283f",
    "muted": "#66778a",
    "faint": "#98a6b5",
    "border": "#dbe3ec",
    "border_hi": "#b9c8d9",
    "fines": "#8fa8bd",       # sedimento fine: grigio-azzurro
    "sand": "#e3a93a",        # sabbia: ambra
    "gravel": "#8a5a3c",      # ghiaia: marrone
    "flow": "#1f5fa8",        # portata: blu
}
ACCENT = PAL["blue"]
STATUS_COLORS = {"missing": "#98a6b5", "ready": PAL["blue"], "stale": PAL["amber_lo"], "done": PAL["teal"],
                 "error": PAL["red"]}
STATUS_LABELS = {"missing": "mancante", "ready": "pronto", "stale": "da aggiornare", "done": "eseguito",
                 "error": "errore"}
LEVEL_COLORS = {"info": "#14283f", "warning": "#b36b00", "error": "#c62828", "success": "#0e867e", "debug": "#777777"}

_FONTS_WIN = ("Inter", "Segoe UI Variable Text", "Segoe UI", "Arial")
_FONTS_LINUX = ("Inter", "Noto Sans", "DejaVu Sans", "Liberation Sans")


def font_family() -> str:
    """Primo carattere disponibile tra quelli scelti per la piattaforma (Segoe UI/Inter su Windows, Noto/DejaVu su Linux)."""
    have = set(QtGui.QFontDatabase.families())
    for f in (_FONTS_WIN if sys.platform.startswith("win") else _FONTS_LINUX):
        if f in have:
            return f
    return QtWidgets.QApplication.font().family()


# ----------------------------------------------------------------------------- icone
ICON_NAMES = ("hydro", "sed", "stop", "play", "new", "open", "save", "chart", "map", "tool", "info", "refresh",
              "params", "pick", "data", "mountain", "cloud", "check", "warn", "gear", "home", "export", "compare",
              "help", "folder", "arrow", "chevron_down", "chevron_right", "pin", "terminal", "clock", "layers")


def _poly(*pts) -> QtGui.QPolygonF:
    return QtGui.QPolygonF([QtCore.QPointF(x, y) for x, y in pts])


def draw_icon(p: QtGui.QPainter, name: str, rect: QtCore.QRectF, color: str | QtGui.QColor = ACCENT,
              fill: float = 0.16, width: float = 3.0) -> None:
    """Disegna l'icona `name` nel rettangolo `rect` (griglia interna 48x48, tratto arrotondato, riempimento tenue)."""
    c = QtGui.QColor(color)
    p.save()
    p.setRenderHint(QtGui.QPainter.Antialiasing)
    p.translate(rect.x(), rect.y())
    p.scale(rect.width() / 48.0, rect.height() / 48.0)
    p.setPen(QtGui.QPen(c, width, Qt.SolidLine, Qt.RoundCap, Qt.RoundJoin))
    soft = QtGui.QColor(c.red(), c.green(), c.blue(), int(255 * fill))
    p.setBrush(Qt.NoBrush)
    n = name
    if n == "hydro":
        path = QtGui.QPainterPath()
        path.moveTo(24, 5)
        path.cubicTo(38, 21, 40, 28, 37, 33)
        path.cubicTo(33, 42, 15, 42, 11, 33)
        path.cubicTo(8, 28, 10, 21, 24, 5)
        p.setBrush(soft)
        p.drawPath(path)
        p.setBrush(Qt.NoBrush)
        p.drawArc(QtCore.QRectF(16, 26, 14, 10), 200 * 16, 140 * 16)
    elif n == "sed":
        p.setBrush(soft)
        for (x, y, r) in ((13, 36, 7), (30, 36, 8), (21.5, 22.5, 7.5), (36, 21, 4.5)):
            p.drawEllipse(QtCore.QPointF(x, y), r, r)
    elif n == "stop":
        p.setBrush(c)
        p.drawRoundedRect(QtCore.QRectF(12, 12, 24, 24), 5, 5)
    elif n == "play":
        p.setBrush(c)
        p.drawPolygon(_poly((16, 9), (16, 39), (39, 24)))
    elif n == "new":
        p.setBrush(soft)
        p.drawRoundedRect(QtCore.QRectF(10, 5, 28, 38), 5, 5)
        p.drawLine(24, 17, 24, 31)
        p.drawLine(17, 24, 31, 24)
    elif n in ("open", "folder"):
        path = QtGui.QPainterPath()
        path.moveTo(5, 14)
        path.lineTo(5, 38)
        path.quadTo(5, 41, 8, 41)
        path.lineTo(40, 41)
        path.quadTo(43, 41, 43, 38)
        path.lineTo(43, 18)
        path.quadTo(43, 15, 40, 15)
        path.lineTo(23, 15)
        path.lineTo(19, 9)
        path.lineTo(8, 9)
        path.quadTo(5, 9, 5, 12)
        path.closeSubpath()
        p.setBrush(soft)
        p.drawPath(path)
    elif n == "save":
        p.setBrush(soft)
        p.drawRoundedRect(QtCore.QRectF(7, 7, 34, 34), 5, 5)
        p.drawRect(QtCore.QRectF(15, 7, 17, 11))
        p.drawRect(QtCore.QRectF(14, 26, 20, 15))
    elif n in ("chart", "results"):
        p.drawLine(8, 6, 8, 40)
        p.drawLine(8, 40, 42, 40)
        path = QtGui.QPainterPath()
        path.moveTo(10, 36)
        path.cubicTo(16, 36, 18, 12, 25, 14)
        path.cubicTo(32, 16, 30, 33, 42, 34)
        p.setPen(QtGui.QPen(c, width, Qt.SolidLine, Qt.RoundCap, Qt.RoundJoin))
        area = QtGui.QPainterPath(path)
        area.lineTo(42, 40)
        area.lineTo(10, 40)
        area.closeSubpath()
        p.setBrush(soft)
        p.setPen(Qt.NoPen)
        p.drawPath(area)
        p.setBrush(Qt.NoBrush)
        p.setPen(QtGui.QPen(c, width, Qt.SolidLine, Qt.RoundCap, Qt.RoundJoin))
        p.drawPath(path)
    elif n == "map":
        p.setBrush(soft)
        p.drawPolygon(_poly((6, 12), (18, 8), (30, 12), (42, 8), (42, 36), (30, 40), (18, 36), (6, 40)))
        p.drawLine(18, 8, 18, 36)
        p.drawLine(30, 12, 30, 40)
    elif n in ("tool", "gear"):
        p.setBrush(soft)
        p.drawEllipse(QtCore.QPointF(24, 24), 8, 8)
        import math
        for k in range(8):
            a = math.radians(k * 45)
            p.drawLine(QtCore.QPointF(24 + 12 * math.cos(a), 24 + 12 * math.sin(a)),
                       QtCore.QPointF(24 + 17 * math.cos(a), 24 + 17 * math.sin(a)))
        p.setBrush(Qt.NoBrush)
        p.drawEllipse(QtCore.QPointF(24, 24), 12, 12)
    elif n == "info":
        p.setBrush(soft)
        p.drawEllipse(QtCore.QPointF(24, 24), 18, 18)
        p.drawLine(24, 22, 24, 33)
        p.drawPoint(24, 15)
    elif n == "help":
        p.setBrush(soft)
        p.drawEllipse(QtCore.QPointF(24, 24), 18, 18)
        path = QtGui.QPainterPath()
        path.moveTo(18, 19)
        path.cubicTo(18, 11, 31, 11, 30, 19)
        path.cubicTo(30, 24, 24, 24, 24, 29)
        p.setBrush(Qt.NoBrush)
        p.drawPath(path)
        p.drawPoint(24, 35)
    elif n == "refresh":
        p.drawArc(QtCore.QRectF(9, 9, 30, 30), 40 * 16, 280 * 16)
        p.setBrush(c)
        p.drawPolygon(_poly((37, 5), (41, 20), (27, 17)))
    elif n == "params":
        for y in (12, 24, 36):
            p.drawLine(8, y, 40, y)
        p.setBrush(QtGui.QColor("white"))
        for x, y in ((16, 12), (31, 24), (21, 36)):
            p.drawEllipse(QtCore.QPointF(x, y), 4.5, 4.5)
    elif n in ("pick", "pin"):
        path = QtGui.QPainterPath()
        path.moveTo(24, 43)
        path.cubicTo(12, 30, 9, 25, 9, 19)
        path.cubicTo(9, 11, 16, 5, 24, 5)
        path.cubicTo(32, 5, 39, 11, 39, 19)
        path.cubicTo(39, 25, 36, 30, 24, 43)
        p.setBrush(soft)
        p.drawPath(path)
        p.setBrush(c)
        p.drawEllipse(QtCore.QPointF(24, 19), 4.5, 4.5)
    elif n in ("data", "layers"):
        p.setBrush(soft)
        p.drawPolygon(_poly((24, 6), (42, 15), (24, 24), (6, 15)))
        p.setBrush(Qt.NoBrush)
        p.drawPolyline(_poly((6, 24), (24, 33), (42, 24)))
        p.drawPolyline(_poly((6, 33), (24, 42), (42, 33)))
    elif n == "mountain":
        p.setBrush(soft)
        p.drawPolygon(_poly((4, 40), (18, 14), (26, 28), (32, 20), (44, 40)))
        p.setBrush(Qt.NoBrush)
        p.drawPolyline(_poly((13, 24), (18, 28), (22, 22)))
    elif n == "cloud":
        path = QtGui.QPainterPath()
        path.moveTo(13, 28)
        path.cubicTo(5, 28, 5, 16, 14, 16)
        path.cubicTo(15, 7, 31, 6, 33, 16)
        path.cubicTo(43, 15, 44, 28, 35, 28)
        path.closeSubpath()
        p.setBrush(soft)
        p.drawPath(path)
        for x in (15, 24, 33):
            p.drawLine(x, 34, x - 2, 41)
    elif n == "check":
        p.setPen(QtGui.QPen(c, width + 0.8, Qt.SolidLine, Qt.RoundCap, Qt.RoundJoin))
        p.drawPolyline(_poly((11, 25), (20, 34), (37, 14)))
    elif n == "warn":
        p.setBrush(soft)
        p.drawPolygon(_poly((24, 6), (43, 39), (5, 39)))
        p.drawLine(24, 18, 24, 28)
        p.drawPoint(24, 33)
    elif n == "export":
        p.drawLine(24, 6, 24, 29)
        p.drawPolyline(_poly((15, 15), (24, 6), (33, 15)))
        p.drawPolyline(_poly((8, 28), (8, 40), (40, 40), (40, 28)))
    elif n == "compare":
        p.drawLine(8, 17, 38, 17)
        p.drawPolyline(_poly((31, 10), (38, 17), (31, 24)))
        p.drawLine(40, 32, 10, 32)
        p.drawPolyline(_poly((17, 25), (10, 32), (17, 39)))
    elif n == "arrow":
        p.drawLine(8, 24, 38, 24)
        p.drawPolyline(_poly((27, 13), (38, 24), (27, 35)))
    elif n == "home":
        p.setBrush(soft)
        p.drawPolygon(_poly((8, 24), (24, 9), (40, 24), (40, 40), (29, 40), (29, 29), (19, 29), (19, 40), (8, 40)))
    elif n == "chevron_down":
        p.setPen(QtGui.QPen(c, width + 0.6, Qt.SolidLine, Qt.RoundCap, Qt.RoundJoin))
        p.drawPolyline(_poly((12, 18), (24, 30), (36, 18)))
    elif n == "chevron_right":
        p.setPen(QtGui.QPen(c, width + 0.6, Qt.SolidLine, Qt.RoundCap, Qt.RoundJoin))
        p.drawPolyline(_poly((18, 12), (30, 24), (18, 36)))
    elif n == "terminal":
        p.setBrush(soft)
        p.drawRoundedRect(QtCore.QRectF(5, 8, 38, 32), 5, 5)
        p.drawPolyline(_poly((13, 18), (20, 24), (13, 30)))
        p.drawLine(24, 31, 34, 31)
    elif n == "clock":
        p.setBrush(soft)
        p.drawEllipse(QtCore.QPointF(24, 24), 18, 18)
        p.drawPolyline(_poly((24, 12), (24, 24), (32, 29)))
    p.restore()


def logo_pixmap(name: str, height: int) -> QtGui.QPixmap:
    """Logo ufficiale `name` (icona, icona_negativo, logo, logo_negativo, logo_payoff) alto `height` px logici, nitido
    anche su schermi ad alta densita' (reso a 2x). Pixmap vuoto se il file manca."""
    from .. import paths
    src = QtGui.QImage(str(paths.logo_path(name)))
    if src.isNull():
        return QtGui.QPixmap()
    img = src.scaledToHeight(int(height * 2), Qt.SmoothTransformation)
    pm = QtGui.QPixmap.fromImage(img)
    pm.setDevicePixelRatio(2.0)
    return pm


def app_icon() -> QtGui.QIcon:
    """Icona dell'applicazione (finestra e barra applicazioni) multi-dimensione dal simbolo ufficiale."""
    from .. import paths
    src = QtGui.QImage(str(paths.logo_path("icona")))
    ic = QtGui.QIcon()
    if src.isNull():
        return ic
    for s in (16, 24, 32, 48, 64, 128, 256):
        ic.addPixmap(QtGui.QPixmap.fromImage(src.scaled(s, s, Qt.KeepAspectRatio, Qt.SmoothTransformation)))
    return ic


def icon(name: str, color: str = ACCENT, size: int = 96) -> QtGui.QIcon:
    """Icona vettoriale (QPainter) alla risoluzione `size` px, adatta anche agli schermi ad alta densita'."""
    pm = QtGui.QPixmap(size, size)
    pm.fill(Qt.transparent)
    p = QtGui.QPainter(pm)
    draw_icon(p, name, QtCore.QRectF(0, 0, size, size), color)
    p.end()
    return QtGui.QIcon(pm)


def status_icon(status: str) -> QtGui.QIcon:
    pm = QtGui.QPixmap(32, 32)
    pm.fill(Qt.transparent)
    p = QtGui.QPainter(pm)
    p.setRenderHint(QtGui.QPainter.Antialiasing)
    col = QtGui.QColor(STATUS_COLORS.get(status, "#999999"))
    p.setPen(Qt.NoPen)
    p.setBrush(col)
    p.drawEllipse(7, 7, 18, 18)
    p.end()
    return QtGui.QIcon(pm)


def shadow(widget: QtWidgets.QWidget, blur: float = 28, dy: float = 6, alpha: int = 34) -> None:
    """Ombra morbida sotto una carta."""
    e = QtWidgets.QGraphicsDropShadowEffect(widget)
    e.setBlurRadius(blur)
    e.setOffset(0, dy)
    e.setColor(QtGui.QColor(11, 42, 74, alpha))
    widget.setGraphicsEffect(e)


# ----------------------------------------------------------------------------- immagini di servizio per il QSS
def _asset_dir() -> Path:
    d = Path(tempfile.gettempdir()) / "catchments_ui_assets_v2"
    d.mkdir(parents=True, exist_ok=True)
    return d


def _make_assets() -> dict[str, str]:
    d = _asset_dir()
    out = {}

    def save(name, painter_fn, size=36):
        pm = QtGui.QPixmap(size, size)
        pm.fill(Qt.transparent)
        p = QtGui.QPainter(pm)
        p.setRenderHint(QtGui.QPainter.Antialiasing)
        painter_fn(p, size)
        p.end()
        f = d / name
        pm.save(str(f), "PNG")
        out[name] = f.as_posix()

    save("down.png", lambda p, s: draw_icon(p, "chevron_down", QtCore.QRectF(6, 6, s - 12, s - 12), PAL["muted"], width=3.4))
    save("up.png", lambda p, s: (p.translate(s, s), p.rotate(180), draw_icon(p, "chevron_down",
                                 QtCore.QRectF(6, 6, s - 12, s - 12), PAL["muted"], width=3.4)))

    def box(on):
        def fn(p, s):
            r = QtCore.QRectF(3, 3, s - 6, s - 6)
            p.setPen(QtGui.QPen(QtGui.QColor(PAL["teal"] if on else PAL["border_hi"]), 2.4))
            p.setBrush(QtGui.QColor(PAL["teal"] if on else "#ffffff"))
            p.drawRoundedRect(r, 7, 7)
            if on:
                draw_icon(p, "check", QtCore.QRectF(5, 5, s - 10, s - 10), "#ffffff", width=3.8)
        return fn
    save("check_off.png", box(False))
    save("check_on.png", box(True))
    return out


QSS = """
* { outline: 0; }
QMainWindow, QDialog, QWizard, QWizardPage { background: @bg@; color: @text@; }
QWidget { color: @text@; }
QLabel { background: transparent; }
QToolTip { background: @navy@; color: #ffffff; border: 0; padding: 7px 10px; border-radius: 6px; }

/* ---- menu */
QMenuBar { background: @card@; border-bottom: 1px solid @border@; padding: 2px 6px; }
QMenuBar::item { padding: 6px 12px; background: transparent; border-radius: 6px; }
QMenuBar::item:selected { background: @sky@; color: @blue@; }
QMenu { background: @card@; border: 1px solid @border@; border-radius: 10px; padding: 6px; }
QMenu::item { padding: 8px 28px 8px 14px; border-radius: 6px; }
QMenu::item:selected { background: @sky@; color: @blue@; }
QMenu::separator { height: 1px; background: @border@; margin: 6px 8px; }

/* ---- pulsanti */
QPushButton { background: @card@; border: 1px solid @border_hi@; border-radius: 10px; padding: 9px 18px;
    color: @text@; font-weight: 500; }
QPushButton:hover { background: @sky@; border-color: @blue@; color: @blue@; }
QPushButton:pressed { background: #d4e5f8; }
QPushButton:disabled { color: @faint@; background: #eef2f6; border-color: @border@; }
QPushButton[primary="true"], QPushButton:default { background: @blue@; color: #ffffff; border: 1px solid @blue_lo@;
    font-weight: 600; }
QPushButton[primary="true"]:hover { background: @blue_hi@; color: #ffffff; }
QPushButton[primary="true"]:pressed { background: @blue_lo@; }
QPushButton[primary="true"]:disabled { background: #a9bfd6; border-color: #a9bfd6; color: #eef3f8; }
QPushButton[kind="amber"] { background: @amber@; color: #2c1c04; border: 1px solid @amber_lo@; font-weight: 600; }
QPushButton[kind="amber"]:hover { background: #f5b657; color: #2c1c04; }
QPushButton[kind="amber"]:disabled { background: #ecd9b9; border-color: #ecd9b9; color: #9a8a70; }
QPushButton[kind="big"] { font-size: 13pt; padding: 14px 30px; border-radius: 14px; }
QPushButton[kind="link"] { background: transparent; border: 0; color: @blue@; padding: 6px 8px; font-weight: 500; }
QPushButton[kind="link"]:hover { background: @sky@; color: @blue_lo@; }
QPushButton[kind="danger"] { color: @red@; border-color: #efc2c2; }
QPushButton[kind="danger"]:hover { background: @red_bg@; border-color: @red@; color: @red@; }
QToolButton { border: 1px solid transparent; border-radius: 8px; padding: 5px 8px; background: transparent; }
QToolButton:hover { background: @sky@; border-color: #c6dbf1; }
QToolButton:pressed { background: #d4e5f8; }
QToolButton:disabled { color: @faint@; }
QToolButton::menu-indicator { image: none; width: 0; }
QToolButton[kind="menu"] { background: @card@; border: 1px solid @border_hi@; border-radius: 10px; padding: 8px 14px;
    font-weight: 500; }
QToolButton[kind="menu"]:hover { background: @sky@; border-color: @blue@; color: @blue@; }

/* ---- campi di inserimento */
QLineEdit, QPlainTextEdit, QTextEdit, QTextBrowser, QSpinBox, QDoubleSpinBox, QComboBox { background: @card@;
    border: 1px solid @border_hi@; border-radius: 9px; padding: 7px 10px; selection-background-color: @blue@;
    selection-color: #ffffff; }
QLineEdit:focus, QComboBox:focus, QSpinBox:focus, QDoubleSpinBox:focus { border: 1px solid @blue@; }
QLineEdit:disabled, QComboBox:disabled { background: #eef2f6; color: @faint@; }
QLineEdit[modified="true"], QComboBox[modified="true"] { background: #fff6dc; border-color: @amber@; }
QLineEdit[invalid="true"] { background: @red_bg@; border-color: @red@; }
QLabel[modifiedLabel="true"] { color: @amber_lo@; font-weight: 600; }
QComboBox { padding-right: 30px; min-height: 22px; }
QComboBox::drop-down { border: 0; width: 28px; }
QComboBox::down-arrow { image: url(@down@); width: 14px; height: 14px; }
QComboBox QAbstractItemView { background: @card@; border: 1px solid @border@; border-radius: 8px; padding: 4px;
    selection-background-color: @sky@; selection-color: @blue@; outline: 0; }
QSpinBox::up-button, QDoubleSpinBox::up-button, QSpinBox::down-button, QDoubleSpinBox::down-button { width: 0; border: 0; }
QCheckBox { spacing: 10px; }
QCheckBox::indicator { width: 18px; height: 18px; image: url(@check_off@); }
QCheckBox::indicator:checked { image: url(@check_on@); }
QCheckBox::indicator:disabled { opacity: 0.5; }
QRadioButton { spacing: 8px; }

/* ---- schede, gruppi, tabelle */
QTabWidget::pane { border: 1px solid @border@; border-radius: 12px; background: @card@; top: -1px; }
QTabBar { background: transparent; }
QTabBar::tab { background: transparent; border: 0; border-bottom: 3px solid transparent; padding: 10px 18px;
    margin-right: 4px; color: @muted@; font-weight: 500; }
QTabBar::tab:hover { color: @blue@; }
QTabBar::tab:selected { color: @blue@; border-bottom: 3px solid @blue@; font-weight: 600; }
QGroupBox { border: 1px solid @border@; border-radius: 12px; margin-top: 16px; padding: 14px 10px 8px 10px;
    background: @card@; }
QGroupBox::title { subcontrol-origin: margin; left: 14px; padding: 0 6px; color: @navy2@; font-weight: 600; }
QTreeWidget, QListWidget, QTableView, QTableWidget { background: @card@; border: 1px solid @border@; border-radius: 10px;
    alternate-background-color: #f7f9fc; gridline-color: #e8edf3; selection-background-color: @sky@;
    selection-color: @text@; }
QTreeWidget::item, QListWidget::item { padding: 5px 4px; }
QHeaderView::section { background: #f1f5f9; border: 0; border-bottom: 1px solid @border@; padding: 8px 10px;
    font-weight: 600; color: @navy2@; }
QTableCornerButton::section { background: #f1f5f9; border: 0; }
QProgressBar { border: 0; border-radius: 6px; text-align: center; background: #e3eaf2; height: 12px; color: transparent; }
QProgressBar::chunk { border-radius: 6px; background: qlineargradient(x1:0,y1:0,x2:1,y2:0, stop:0 @teal@, stop:1 @blue@); }
QStatusBar { background: @card@; border-top: 1px solid @border@; color: @muted@; }
QStatusBar::item { border: 0; }
QSplitter::handle { background: transparent; }
QSplitter::handle:horizontal { width: 10px; }
QSplitter::handle:vertical { height: 10px; }

/* ---- barre di scorrimento sottili */
QScrollArea { border: 0; background: transparent; }
QScrollBar:vertical { background: transparent; width: 12px; margin: 2px; }
QScrollBar::handle:vertical { background: #c3cfdc; border-radius: 4px; min-height: 36px; margin: 0 2px; }
QScrollBar::handle:vertical:hover { background: #9fb1c4; }
QScrollBar:horizontal { background: transparent; height: 12px; margin: 2px; }
QScrollBar::handle:horizontal { background: #c3cfdc; border-radius: 4px; min-width: 36px; margin: 2px 0; }
QScrollBar::handle:horizontal:hover { background: #9fb1c4; }
QScrollBar::add-line, QScrollBar::sub-line { width: 0; height: 0; border: 0; }
QScrollBar::add-page, QScrollBar::sub-page { background: transparent; }

/* ---- componenti dell'interfaccia guidata */
QFrame[card="true"] { background: @card@; border: 1px solid @border@; border-radius: 16px; }
QFrame[card="flat"] { background: @card@; border: 1px solid @border@; border-radius: 12px; }
QFrame[card="tint"] { background: @sky@; border: 1px solid #cfe1f5; border-radius: 12px; }
QFrame[card="amber"] { background: @amber_bg@; border: 1px solid #f0d6a8; border-radius: 12px; }
QFrame[card="teal"] { background: @teal_bg@; border: 1px solid #b7e3df; border-radius: 12px; }
QFrame[card="danger"] { background: @red_bg@; border: 1px solid #efc2c2; border-radius: 12px; }
QFrame#sidebar { background: qlineargradient(x1:0,y1:0,x2:0,y2:1, stop:0 @navy@, stop:1 #0a2048); border: 0; }
QLabel[role="h1"] { font-size: 22pt; font-weight: 700; color: @navy@; }
QLabel[role="h2"] { font-size: 15pt; font-weight: 700; color: @navy@; }
QLabel[role="h3"] { font-size: 11.5pt; font-weight: 600; color: @navy@; }
QLabel[role="help"] { font-size: 11pt; color: @muted@; }
QLabel[role="muted"] { color: @muted@; }
QLabel[role="kpi"] { font-size: 21pt; font-weight: 700; color: @navy@; }
QLabel[role="kpiunit"] { font-size: 10pt; color: @muted@; }
QLabel[role="chip"] { background: @sky@; color: @blue@; border-radius: 10px; padding: 3px 10px; font-weight: 600; }
QLabel[role="chipdone"] { background: @teal_bg@; color: @teal_lo@; border-radius: 10px; padding: 3px 10px; font-weight: 600; }
QLabel[role="chipwarn"] { background: @amber_bg@; color: @amber_lo@; border-radius: 10px; padding: 3px 10px; font-weight: 600; }
QLabel[role="chiperr"] { background: @red_bg@; color: @red@; border-radius: 10px; padding: 3px 10px; font-weight: 600; }
"""


def build_qss() -> str:
    q = QSS
    a = _make_assets()
    rep = dict(PAL)
    rep.update(down=a["down.png"], up=a["up.png"], check_off=a["check_off.png"], check_on=a["check_on.png"])
    for k, v in rep.items():
        q = q.replace(f"@{k}@", v)
    return q


def apply_style(app: QtWidgets.QApplication) -> None:
    app.setStyle("Fusion")
    pal = app.palette()
    pal.setColor(QtGui.QPalette.Window, QtGui.QColor(PAL["bg"]))
    pal.setColor(QtGui.QPalette.Base, QtGui.QColor(PAL["card"]))
    pal.setColor(QtGui.QPalette.Text, QtGui.QColor(PAL["text"]))
    pal.setColor(QtGui.QPalette.WindowText, QtGui.QColor(PAL["text"]))
    pal.setColor(QtGui.QPalette.Highlight, QtGui.QColor(PAL["blue"]))
    pal.setColor(QtGui.QPalette.HighlightedText, QtGui.QColor("#ffffff"))
    app.setPalette(pal)
    f = app.font()
    f.setFamily(font_family())
    f.setPointSizeF(10.5)
    f.setStyleStrategy(QtGui.QFont.PreferAntialias)
    app.setFont(f)
    app.setStyleSheet(build_qss())
