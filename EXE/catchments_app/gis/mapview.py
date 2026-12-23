"""MapView: canvas GIS (pan/zoom, layer, scala grafica, freccia nord, barra colori, legenda, export PNG)."""
from __future__ import annotations

import math

import numpy as np
from PySide6 import QtCore, QtGui, QtWidgets
from PySide6.QtCore import Qt, Signal

from .layers import (Layer, NetworkLayer, RasterLayer, Viewport, ramp_lut, tr)

TOOLS = ("pan", "zoombox", "pick_closure")


def _nice(v):
    e = 10 ** math.floor(math.log10(v))
    for m in (1, 2, 5, 10):
        if v <= m * e:
            return m * e
    return 10 * e


class MapView(QtWidgets.QWidget):
    element_clicked = Signal(str, int)
    point_picked = Signal(float, float)
    cursor_moved = Signal(float, float, object)  # x, y, quota (float o None)
    layers_changed = Signal()
    view_changed = Signal()
    time_changed = Signal(int)

    def __init__(self, parent=None):
        super().__init__(parent)
        self.setMouseTracking(True)
        self.setMinimumSize(200, 150)
        self.layers: list[Layer] = []
        self.cx, self.cy, self.scale = 0.0, 0.0, 1.0
        self.tool = "select"  # 'select' (pan + click selezione) | 'pan' | 'zoombox' | 'pick_closure'
        self.bg = QtGui.QColor(236, 241, 246)
        self.marker_text = "Chiusura"
        self.show_scalebar = self.show_north = self.show_colorbar = self.show_legend = True
        self._drag = None
        self._box = None
        self._marker = None
        self._moved = False
        self._timer = QtCore.QTimer(self)
        self._timer.timeout.connect(self._tick)
        self._ti = 0

    # ------------------------------------------------------------ layer
    def add_layer(self, layer: Layer, zoom=None):
        self.layers.append(layer)
        layer.changed.connect(self.update)
        if zoom is None:
            zoom = len(self.layers) == 1
        if zoom and layer.extent():
            self.zoom_to_layer(layer)
        self.layers_changed.emit()
        self.update()
        return layer

    def remove_layer(self, layer):
        self.layers.remove(layer)
        self.layers_changed.emit()
        self.update()

    def set_layer_order(self, order):
        self.layers = list(order)
        self.update()

    def dtm(self):
        for L in reversed(self.layers):
            if isinstance(L, RasterLayer) and L.is_dtm:
                return L
        return None

    def network(self):
        for L in reversed(self.layers):
            if isinstance(L, NetworkLayer):
                return L
        return None

    # ------------------------------------------------------------ vista
    def viewport(self, w=None, h=None, k=1.0, scale=None):
        return Viewport(self.cx, self.cy, scale or self.scale, w or self.width(), h or self.height(), k)

    def zoom_to_extent(self, ext, margin=0.05):
        if not ext:
            return
        x0, y0, x1, y1 = ext
        self.cx, self.cy = (x0 + x1) / 2, (y0 + y1) / 2
        w, h = max(self.width(), 50), max(self.height(), 50)
        self.scale = max((x1 - x0) / w, (y1 - y0) / h, 1e-9) * (1 + 2 * margin)
        self._view_changed()

    def zoom_to_layer(self, layer):
        self.zoom_to_extent(layer.data_extent() if hasattr(layer, "data_extent") else layer.extent())

    def zoom_all(self, margin=0.05):
        es = [(L.data_extent() if hasattr(L, "data_extent") else L.extent()) for L in self.layers if L.extent()]
        if es:
            a = np.array(es)
            self.zoom_to_extent((a[:, 0].min(), a[:, 1].min(), a[:, 2].max(), a[:, 3].max()), margin)

    def zoom_at(self, px, py, factor):
        vp = self.viewport()
        x, y = vp.to_world(px, py)
        self.scale *= factor
        self.cx = x - (px - self.width() / 2) * self.scale
        self.cy = y + (py - self.height() / 2) * self.scale
        self._view_changed()

    def _view_changed(self):
        self.view_changed.emit()
        self.update()

    def set_tool(self, tool):
        self.tool = tool
        self.setCursor({"pan": Qt.OpenHandCursor, "zoombox": Qt.CrossCursor, "pick_closure": Qt.CrossCursor}
                       .get(tool, Qt.ArrowCursor))

    # ------------------------------------------------------------ animazione
    def set_time_index(self, i):
        self._ti = int(i)
        for L in self.layers:
            if isinstance(L, NetworkLayer) and L.n_times:
                L.set_time_index(i)
        self.time_changed.emit(self._ti)

    def n_times(self):
        return max([L.n_times for L in self.layers if isinstance(L, NetworkLayer)] or [0])

    def play(self, interval_ms=100):
        self._timer.start(interval_ms)

    def stop(self):
        self._timer.stop()

    def _tick(self):
        n = self.n_times()
        if n:
            self.set_time_index((self._ti + 1) % n)

    # ------------------------------------------------------------ disegno
    def paint_to(self, p: QtGui.QPainter, vp: Viewport, k=1.0):
        p.fillRect(0, 0, int(vp.w), int(vp.h), self.bg)
        p.setRenderHint(QtGui.QPainter.Antialiasing, True)
        for L in self.layers:
            if L.visible:
                p.save()
                p.setOpacity(L.opacity)
                L.paint(p, vp)
                p.restore()
        if self._marker is not None:
            q = vp.to_px(np.array([self._marker]))[0]
            c = QtCore.QPointF(*q)
            p.save()
            p.setPen(Qt.NoPen)
            p.setBrush(QtGui.QColor(240, 162, 58, 70))
            p.drawEllipse(c, 17 * k, 17 * k)
            p.setPen(QtGui.QPen(QtGui.QColor(255, 255, 255), 3 * k))
            p.setBrush(QtGui.QColor(240, 162, 58))
            p.drawEllipse(c, 8 * k, 8 * k)
            p.setPen(Qt.NoPen)
            p.setBrush(QtGui.QColor(20, 40, 63))
            p.drawEllipse(c, 2.6 * k, 2.6 * k)
            f = p.font()
            f.setPointSizeF(9 * k)
            f.setBold(True)
            p.setFont(f)
            txt = self.marker_text
            tw = QtGui.QFontMetricsF(f).horizontalAdvance(txt)
            rr = QtCore.QRectF(c.x() + 16 * k, c.y() - 11 * k, tw + 18 * k, 22 * k)
            if rr.right() > vp.w - 4 * k:   # vicino al bordo destro: etichetta a sinistra
                rr.moveRight(c.x() - 16 * k)
            p.setBrush(QtGui.QColor(20, 40, 63, 235))
            p.drawRoundedRect(rr, 11 * k, 11 * k)
            p.setPen(QtGui.QColor("white"))
            p.drawText(rr, Qt.AlignCenter, txt)
            p.restore()
        p.save()
        p.scale(k, k)
        self._overlays(p, vp.w / k, vp.h / k, vp.scale * k)
        p.restore()

    def paintEvent(self, ev):
        p = QtGui.QPainter(self)
        self.paint_to(p, self.viewport())
        if self._box is not None:
            p.setPen(QtGui.QPen(QtGui.QColor(0, 90, 200), 1, Qt.DashLine))
            p.setBrush(QtGui.QColor(0, 90, 200, 40))
            p.drawRect(QtCore.QRectF(*self._box).normalized())

    def _overlays(self, p, w, h, scale):
        p.setRenderHint(QtGui.QPainter.TextAntialiasing, True)
        f = p.font()
        f.setPointSizeF(9)
        p.setFont(f)
        fm = QtGui.QFontMetrics(f)
        ink = QtGui.QColor(20, 40, 63)
        muted = QtGui.QColor(102, 119, 138)
        if self.show_scalebar:
            L = _nice(scale * 110)
            px = L / scale
            x0, y0 = 22, h - 26
            self._panel(p, QtCore.QRectF(x0 - 10, y0 - 24, px + 20 + 4, 42), 10)
            p.setPen(QtGui.QPen(ink, 2, Qt.SolidLine, Qt.RoundCap))
            p.drawLine(QtCore.QPointF(x0, y0), QtCore.QPointF(x0 + px, y0))
            for xx in (x0, x0 + px):
                p.drawLine(QtCore.QPointF(xx, y0 - 4), QtCore.QPointF(xx, y0 + 4))
            txt = f"{L / 1000:g} km" if L >= 1000 else f"{L:g} m"
            p.setPen(ink)
            p.drawText(QtCore.QPointF(x0, y0 - 8), txt)
        if self.show_north:
            cx, cy = w - 36, 38
            self._panel(p, QtCore.QRectF(cx - 20, cy - 20, 40, 40), 20)
            p.setPen(Qt.NoPen)
            p.setBrush(ink)
            p.drawPolygon(QtGui.QPolygonF([QtCore.QPointF(cx, cy - 14), QtCore.QPointF(cx - 6.5, cy + 8),
                                           QtCore.QPointF(cx, cy + 3.5), QtCore.QPointF(cx + 6.5, cy + 8)]))
            p.setBrush(QtGui.QColor(240, 162, 58))
            p.drawPolygon(QtGui.QPolygonF([QtCore.QPointF(cx, cy - 14), QtCore.QPointF(cx - 4, cy - 3),
                                           QtCore.QPointF(cx + 4, cy - 3)]))
        if self.show_colorbar:
            for L in reversed(self.layers):
                cb = L.colorbar() if L.visible else None
                if cb:
                    self._colorbar(p, w, h, cb, fm)
                    break
        if self.show_legend:
            items = [it for L in self.layers if L.visible for it in L.legend_items()]
            if items:
                bw = max(fm.horizontalAdvance(t) for _, t in items) + 56
                bh = 16 + 22 * len(items)
                x0, y0 = 12, h - 62 - bh
                self._panel(p, QtCore.QRectF(x0, y0, bw, bh), 10)
                for i, (c, t) in enumerate(items):
                    yy = y0 + 12 + 22 * i
                    p.setBrush(c)
                    p.setPen(Qt.NoPen)
                    p.drawRoundedRect(QtCore.QRectF(x0 + 12, yy + 2, 18, 12), 4, 4)
                    p.setPen(ink)
                    p.drawText(QtCore.QPointF(x0 + 40, yy + 13), t)

    @staticmethod
    def _panel(p, r: QtCore.QRectF, radius: float = 12) -> None:
        """Pannello bianco semitrasparente con ombra lieve (sovrapposizioni della mappa)."""
        p.setPen(Qt.NoPen)
        p.setBrush(QtGui.QColor(11, 42, 74, 26))
        p.drawRoundedRect(r.translated(0, 2.5), radius, radius)
        p.setBrush(QtGui.QColor(255, 255, 255, 232))
        p.drawRoundedRect(r, radius, radius)

    @staticmethod
    def _num(v: float) -> str:
        s = f"{v:.3g}" if abs(v) < 1000 else f"{v:.0f}"
        return s.replace(".", ",")

    def _colorbar(self, p, w, h, cb, fm):
        """Barra colori pulita: sfumatura continua con angoli arrotondati, soli valori estremi e intermedi, titolo su 2 righe."""
        name, vmin, vmax, title = cb
        lines = str(title).split("\n")
        bar_h = float(min(170, max(90, h * 0.32)))
        bw = 12.0
        pw = 118.0
        ph = bar_h + 30 + 16 * len(lines)
        x0, y0 = w - pw - 12, h - ph - 14
        self._panel(p, QtCore.QRectF(x0, y0, pw, ph), 12)
        p.setPen(QtGui.QColor(20, 40, 63))
        f = QtGui.QFont(p.font())
        f.setBold(True)
        p.setFont(f)
        for i, t in enumerate(lines):
            p.drawText(QtCore.QRectF(x0 + 12, y0 + 8 + 16 * i, pw - 20, 16), Qt.AlignLeft | Qt.AlignVCenter,
                       fm.elidedText(t, Qt.ElideRight, int(pw - 20)))
        f.setBold(False)
        p.setFont(f)
        by = y0 + 16 + 16 * len(lines)
        g = QtGui.QLinearGradient(0, by + bar_h, 0, by)
        lut = ramp_lut(name, 32)
        for i in range(32):
            g.setColorAt(i / 31, QtGui.QColor(*[int(v) for v in lut[i, :3]]))
        p.setPen(Qt.NoPen)
        p.setBrush(g)
        p.drawRoundedRect(QtCore.QRectF(x0 + 12, by, bw, bar_h), 6, 6)
        p.setPen(QtGui.QColor(102, 119, 138))
        for j in range(5):
            fr = j / 4
            yy = by + bar_h - fr * bar_h
            p.drawLine(QtCore.QPointF(x0 + 12 + bw + 3, yy), QtCore.QPointF(x0 + 12 + bw + 7, yy))
            p.setPen(QtGui.QColor(20, 40, 63))
            p.drawText(QtCore.QRectF(x0 + 12 + bw + 11, yy - 8, pw - bw - 30, 16), Qt.AlignLeft | Qt.AlignVCenter,
                       self._num(vmin + fr * (vmax - vmin)))
            p.setPen(QtGui.QColor(102, 119, 138))

    # ------------------------------------------------------------ export
    def render_image(self, width=None, scale=1.0) -> QtGui.QImage:
        """Immagine con la vista corrente; scale = fattore di risoluzione (2 = doppia)."""
        w, h = self.width(), self.height()
        if width:
            scale = width / w
        W, H = max(1, int(w * scale)), max(1, int(h * scale))
        img = QtGui.QImage(W, H, QtGui.QImage.Format_ARGB32)
        p = QtGui.QPainter(img)
        self.paint_to(p, Viewport(self.cx, self.cy, self.scale / scale, W, H, scale), scale)
        p.end()
        return img

    def export_png(self, path, scale=3.0, width=None):
        return self.render_image(width, scale).save(str(path), "PNG")

    # ------------------------------------------------------------ mouse
    def wheelEvent(self, ev):
        f = 0.8 if ev.angleDelta().y() > 0 else 1.25
        pt = ev.position()
        self.zoom_at(pt.x(), pt.y(), f)

    def mousePressEvent(self, ev):
        if ev.button() in (Qt.LeftButton, Qt.MiddleButton):
            self._drag = (ev.position(), self.cx, self.cy)
            self._moved = False
            if self.tool == "zoombox" and ev.button() == Qt.LeftButton:
                self._box = (ev.position().x(), ev.position().y(), 0, 0)

    def mouseMoveEvent(self, ev):
        pt = ev.position()
        vp = self.viewport()
        x, y = vp.to_world(pt.x(), pt.y())
        d = self.dtm()
        self.cursor_moved.emit(x, y, d.value_at(x, y) if d else None)
        if self._drag is None:
            return
        p0, cx0, cy0 = self._drag
        dx, dy = pt.x() - p0.x(), pt.y() - p0.y()
        if abs(dx) + abs(dy) > 3:
            self._moved = True
        if self._box is not None:
            self._box = (p0.x(), p0.y(), dx, dy)
            self.update()
        elif self._moved and (self.tool != "pick_closure" or bool(ev.buttons() & Qt.MiddleButton)):
            self.cx, self.cy = cx0 - dx * self.scale, cy0 + dy * self.scale
            self._view_changed()

    def mouseReleaseEvent(self, ev):
        if self._drag is None:
            return
        p0 = self._drag[0]
        pt = ev.position()
        self._drag = None
        if self._box is not None:
            r = QtCore.QRectF(*self._box).normalized()
            self._box = None
            if r.width() > 5 and r.height() > 5:
                vp = self.viewport()
                xa, yb = vp.to_world(r.left(), r.top())
                xb, ya = vp.to_world(r.right(), r.bottom())
                self.zoom_to_extent((xa, ya, xb, yb), margin=0.0)
            self.update()
            return
        if self._moved or ev.button() != Qt.LeftButton:
            return
        x, y = self.viewport().to_world(pt.x(), pt.y())
        if self.tool == "pick_closure":
            self._marker = (x, y)
            self.point_picked.emit(x, y)
            self.update()
        elif self.tool == "select":
            self.pick_at(x, y)

    def pick_at(self, x, y, tol_px=6):
        """Seleziona l'elemento piu' vicino (ultimo layer di rete visibile) ed emette element_clicked."""
        for L in reversed(self.layers):
            if isinstance(L, NetworkLayer) and L.visible:
                hit = L.hit_test(x, y, tol_px * self.scale)
                L.set_selected(*(hit if hit else (None, None)))
                if hit:
                    self.element_clicked.emit(hit[0], hit[1])
                    return hit
        return None

    def set_marker(self, xy):
        self._marker = xy
        self.update()

    def resizeEvent(self, ev):
        self.update()


class TimeBar(QtWidgets.QWidget):
    """Slider + play/pausa collegati a MapView.set_time_index (animazione per link)."""

    def __init__(self, mapview: MapView, labels=None, parent=None):
        super().__init__(parent)
        self.mv, self.labels = mapview, labels
        lay = QtWidgets.QHBoxLayout(self)
        lay.setContentsMargins(0, 0, 0, 0)
        self.btn = QtWidgets.QPushButton(tr("Avvia animazione"))
        self.btn.setCheckable(True)
        self.sl = QtWidgets.QSlider(Qt.Horizontal)
        self.lbl = QtWidgets.QLabel("")
        self.lbl.setMinimumWidth(90)
        self.step = QtWidgets.QSpinBox()
        self.step.setRange(10, 2000)
        self.step.setValue(100)
        self.step.setSuffix(" ms")
        self.step.hide()   # velocita' fissa: meno controlli da capire
        for w in (self.btn, self.sl, self.lbl, self.step):
            lay.addWidget(w)
        self.sl.valueChanged.connect(self._slide)
        self.btn.toggled.connect(self._play)
        mapview.time_changed.connect(self._ext)
        mapview.layers_changed.connect(self.sync)
        self.sync()

    def sync(self):
        n = self.mv.n_times()
        self.setVisible(n > 1)
        self.sl.setRange(0, max(n - 1, 0))

    def _slide(self, i):
        self.mv.set_time_index(i)

    def _ext(self, i):
        self.sl.blockSignals(True)
        self.sl.setValue(i)
        self.sl.blockSignals(False)
        self.lbl.setText(str(self.labels[i]) if self.labels is not None and i < len(self.labels) else str(i))

    def _play(self, on):
        self.btn.setText("Pausa" if on else "Avvia animazione")
        self.mv.play(self.step.value()) if on else self.mv.stop()
