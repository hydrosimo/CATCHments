"""Layer del GIS integrato: RasterLayer, VectorLayer, NetworkLayer, rampe colori e pannello elenco layer.

Nessuna dipendenza dagli altri pacchetti dell'app: si ricevono array numpy, oggetti semplici e percorsi.
La convenzione di ordine e' quella di MapView.layers: indice 0 = sotto, ultimo = sopra.
"""
from __future__ import annotations

import numpy as np
from PySide6 import QtCore, QtGui, QtWidgets
from PySide6.QtCore import Qt, Signal

try:  # i18n opzionale
    from catchments_app.i18n import tr
except Exception:  # pragma: no cover
    def tr(s):
        return s

# --------------------------------------------------------------------------- rampe colori
RAMPS = {
    # tinta ipsometrica morbida (verde salvia -> sabbia -> terra -> neve) pensata per l'ombreggiatura
    "terrain": [(0, (184, 208, 196)), (0.18, (208, 224, 192)), (0.42, (234, 228, 188)), (0.68, (218, 192, 160)),
                (0.88, (200, 176, 156)), (1, (248, 244, 238))],
    "viridis": [(0, (68, 1, 84)), (0.25, (59, 82, 139)), (0.5, (33, 145, 140)), (0.75, (94, 201, 98)),
                (1, (253, 231, 37))],
    "plasma": [(0, (140, 200, 214)), (0.35, (66, 136, 190)), (0.7, (118, 66, 150)), (1, (58, 18, 80))],
    "blu-rosso": [(0, (36, 104, 170)), (0.25, (139, 190, 222)), (0.5, (244, 244, 240)),
                  (0.75, (240, 160, 120)), (1, (180, 40, 48))],
    "grigi": [(0, (244, 247, 250)), (0.5, (150, 172, 196)), (1, (52, 76, 108))],
    "idro": [(0, (118, 198, 214)), (0.5, (36, 118, 190)), (1, (10, 38, 96))],
    "caldo": [(0, (253, 226, 150)), (0.35, (246, 164, 74)), (0.7, (212, 84, 52)), (1, (118, 24, 40))],
}
DIVERGING = ("blu-rosso",)


def ramp_lut(name: str, n: int = 256) -> np.ndarray:
    """LUT (n,4) uint8 RGBA per una rampa."""
    stops = RAMPS.get(name, RAMPS["viridis"])
    pos = np.array([s[0] for s in stops], float)
    col = np.array([s[1] for s in stops], float)
    t = np.linspace(0, 1, n)
    lut = np.empty((n, 4), np.uint8)
    for i in range(3):
        lut[:, i] = np.interp(t, pos, col[:, i]).round()
    lut[:, 3] = 255
    return lut


def hillshade(z: np.ndarray, dx: float, dy: float, az: float = 315.0, alt: float = 45.0, zf: float = 1.0):
    """Ombreggiatura 0..1 (NaN dove z e' NaN->0.5). az in gradi dal nord orario, alt in gradi."""
    zz = np.where(np.isfinite(z), z, np.nanmean(z) if np.isfinite(z).any() else 0.0).astype(np.float32)
    gy, gx = np.gradient(zz * zf, dy, dx)  # gy: lungo le righe (verso sud)
    # normale: (-dz/dx, -dz/dy_nord, 1); dz/dy_nord = -gy
    nx, ny = -gx, gy
    a, h = np.radians(az), np.radians(alt)
    lx, ly, lz = np.sin(a) * np.cos(h), np.cos(a) * np.cos(h), np.sin(h)
    s = (nx * lx + ny * ly + lz) / np.sqrt(nx * nx + ny * ny + 1.0)
    return np.clip(s, 0, 1).astype(np.float32)


class Viewport:
    """Trasformazione mondo -> pixel. scale = unita' mondo per pixel; k = moltiplicatore spessori (export)."""

    def __init__(self, cx, cy, scale, w, h, k=1.0):
        self.cx, self.cy, self.scale, self.w, self.h, self.k = cx, cy, scale, w, h, k

    def to_px(self, xy: np.ndarray) -> np.ndarray:
        out = np.empty_like(xy, dtype=float)
        out[:, 0] = (xy[:, 0] - self.cx) / self.scale + self.w / 2
        out[:, 1] = self.h / 2 - (xy[:, 1] - self.cy) / self.scale
        return out

    def to_world(self, px, py):
        return self.cx + (px - self.w / 2) * self.scale, self.cy - (py - self.h / 2) * self.scale

    def world_rect(self):
        x0, y1 = self.to_world(0, 0)
        x1, y0 = self.to_world(self.w, self.h)
        return x0, y0, x1, y1


def _poly(p: np.ndarray) -> QtGui.QPolygonF:
    return QtGui.QPolygonF([QtCore.QPointF(x, y) for x, y in p])


def _simplify_px(p: np.ndarray) -> np.ndarray:
    """Elimina i vertici che cadono nello stesso pixel del precedente (semplificazione per scala)."""
    if len(p) < 3:
        return p
    r = np.round(p)
    keep = np.ones(len(p), bool)
    keep[1:] = np.any(r[1:] != r[:-1], axis=1)
    keep[-1] = True
    return p[keep]


class Layer(QtCore.QObject):
    changed = Signal()

    def __init__(self, name="layer"):
        super().__init__()
        self.name = name
        self.visible = True
        self.opacity = 1.0

    def extent(self):  # (xmin, ymin, xmax, ymax) o None
        return None

    def paint(self, painter, vp):  # pragma: no cover
        pass

    def colorbar(self):
        """None oppure (nome_rampa, vmin, vmax, titolo)."""
        return None

    def legend_items(self):
        """Lista di (QColor, testo)."""
        return []

    def _emit(self):
        self.changed.emit()


# --------------------------------------------------------------------------- raster
class RasterLayer(Layer):
    def __init__(self, data, extent, name="raster", ramp="viridis", vmin=None, vmax=None,
                 shaded=False, nodata=None, sun_az=315.0, sun_alt=45.0, z_factor=1.0, is_dtm=False):
        """data: array 2D (riga 0 = nord); extent=(xmin,ymin,xmax,ymax) dei bordi esterni delle celle."""
        super().__init__(name)
        a = np.asarray(data, dtype=np.float32)
        if nodata is not None:
            a = np.where(a == np.float32(nodata), np.nan, a)
        self.data = a
        self.ext = tuple(float(v) for v in extent)
        self.ramp, self.shaded, self.is_dtm = ramp, shaded, is_dtm
        self.sun_az, self.sun_alt, self.z_factor = sun_az, sun_alt, z_factor
        fin = a[np.isfinite(a)]
        self.vmin = float(vmin) if vmin is not None else (float(np.percentile(fin[::7], 1)) if fin.size else 0.0)
        self.vmax = float(vmax) if vmax is not None else (float(np.percentile(fin[::7], 99)) if fin.size else 1.0)
        self.ny, self.nx = a.shape
        self.dx = (self.ext[2] - self.ext[0]) / self.nx
        self.dy = (self.ext[3] - self.ext[1]) / self.ny
        self._hs = None
        self._hs_key = None
        self._cache = None
        self._ckey = None
        self._lut = None

    @classmethod
    def from_file(cls, path, **kw):
        import rasterio
        with rasterio.open(path) as r:
            a = r.read(1).astype(np.float32)
            b = r.bounds
            nd = r.nodata
        return cls(a, (b.left, b.bottom, b.right, b.top), nodata=nd, **kw)

    def extent(self):
        return self.ext

    def data_extent(self):
        """Riquadro delle sole celle con dato (esclude i margini NoData): serve per centrare lo zoom."""
        if getattr(self, "_dext", None) is None:
            ok = np.isfinite(self.data)
            rows, cols = np.nonzero(ok.any(axis=1))[0], np.nonzero(ok.any(axis=0))[0]
            if len(rows) == 0 or len(cols) == 0:
                self._dext = self.ext
            else:
                self._dext = (self.ext[0] + cols[0] * self.dx, self.ext[3] - (rows[-1] + 1) * self.dy,
                              self.ext[0] + (cols[-1] + 1) * self.dx, self.ext[3] - rows[0] * self.dy)
        return self._dext

    def invalidate(self):
        self._ckey = None
        self._cache = None
        self.changed.emit()

    def set_style(self, **kw):
        for k, v in kw.items():
            setattr(self, k, v)
        self.invalidate()

    def value_at(self, x, y):
        c = int(np.floor((x - self.ext[0]) / self.dx))
        r = int(np.floor((self.ext[3] - y) / self.dy))
        if 0 <= r < self.ny and 0 <= c < self.nx:
            v = float(self.data[r, c])
            return v if np.isfinite(v) else None
        return None

    def colorbar(self):
        return (self.ramp, self.vmin, self.vmax, self.name)

    def _shade(self):
        key = (self.sun_az, self.sun_alt, self.z_factor)
        if self._hs is None or self._hs_key != key:
            self._hs = hillshade(self.data, abs(self.dx), abs(self.dy), self.sun_az, self.sun_alt, self.z_factor)
            self._hs_key = key
        return self._hs

    def render(self, vp: Viewport) -> QtGui.QImage:
        key = (vp.cx, vp.cy, vp.scale, vp.w, vp.h, self.ramp, self.vmin, self.vmax, self.shaded,
               self.sun_az, self.sun_alt, self.z_factor)
        if self._ckey == key and self._cache is not None:
            return self._cache
        w, h = int(vp.w), int(vp.h)
        X = vp.cx + (np.arange(w) + 0.5 - vp.w / 2) * vp.scale
        Y = vp.cy - (np.arange(h) + 0.5 - vp.h / 2) * vp.scale
        cols = np.floor((X - self.ext[0]) / self.dx).astype(np.int64)
        rows = np.floor((self.ext[3] - Y) / self.dy).astype(np.int64)
        cv = (cols >= 0) & (cols < self.nx)
        rv = (rows >= 0) & (rows < self.ny)
        cc, rr = np.clip(cols, 0, self.nx - 1), np.clip(rows, 0, self.ny - 1)
        v = self.data[rr[:, None], cc[None, :]]
        ok = rv[:, None] & cv[None, :] & np.isfinite(v)
        if self._lut is None or self._lut[0] != self.ramp:
            self._lut = (self.ramp, ramp_lut(self.ramp))
        lut = self._lut[1]
        span = (self.vmax - self.vmin) or 1.0
        idx = np.clip(((np.nan_to_num(v) - self.vmin) / span * 255).astype(np.int32), 0, 255)
        rgba = lut[idx].astype(np.float32)
        if self.shaded:
            s = self._shade()[rr[:, None], cc[None, :]]
            f = (0.50 + 0.62 * s)[..., None]
            rgba[..., :3] *= f
        rgba[..., 3] = np.where(ok, 255, 0)
        buf = np.ascontiguousarray(np.clip(rgba, 0, 255).astype(np.uint8))
        img = QtGui.QImage(buf.data, w, h, 4 * w, QtGui.QImage.Format_RGBA8888).copy()
        self._cache, self._ckey = img, key
        return img

    def paint(self, painter, vp):
        painter.drawImage(0, 0, self.render(vp))


# --------------------------------------------------------------------------- vettoriale
class VectorLayer(Layer):
    def __init__(self, parts, kind="line", name="vector", color="#d62728", width=1.5, fill=None, point_size=6,
                 attrs=None):
        """parts: lista di array (n,2). kind: 'line' | 'polygon' | 'point'."""
        super().__init__(name)
        self.kind = kind
        self.parts = [np.asarray(p, float).reshape(-1, 2) for p in parts if len(p)]
        self.color, self.width, self.fill, self.point_size = QtGui.QColor(color), width, fill, point_size
        self.attrs = attrs
        self._bb = np.array([[p[:, 0].min(), p[:, 1].min(), p[:, 0].max(), p[:, 1].max()] for p in self.parts]) \
            if self.parts else np.zeros((0, 4))

    @classmethod
    def from_shapefile(cls, path, **kw):
        import shapefile
        sf = shapefile.Reader(str(path))
        t = sf.shapeType
        parts, kind = [], "line"
        if t in (1, 11, 21, 8, 18, 28):
            kind = "point"
        elif t in (5, 15, 25):
            kind = "polygon"
        for s in sf.shapes():
            if not s.points:
                continue
            pts = np.asarray(s.points, float)[:, :2]
            if kind == "point":
                parts.extend([p.reshape(1, 2) for p in pts])
            else:
                idx = list(s.parts) + [len(pts)]
                parts.extend(pts[idx[i]:idx[i + 1]] for i in range(len(idx) - 1))
        import pathlib
        kw.setdefault("name", pathlib.Path(path).stem)
        if kind == "polygon":
            kw.setdefault("fill", QtGui.QColor(31, 119, 180, 90))
        return cls(parts, kind=kind, **kw)

    def extent(self):
        if not len(self._bb):
            return None
        b = self._bb
        return (b[:, 0].min(), b[:, 1].min(), b[:, 2].max(), b[:, 3].max())

    def legend_items(self):
        return [(self.color, self.name)]

    def paint(self, painter, vp):
        x0, y0, x1, y1 = vp.world_rect()
        b = self._bb
        vis = np.nonzero((b[:, 2] >= x0) & (b[:, 0] <= x1) & (b[:, 3] >= y0) & (b[:, 1] <= y1))[0]
        pen = QtGui.QPen(self.color, self.width * vp.k)
        pen.setCosmetic(True)
        pen.setJoinStyle(Qt.RoundJoin)
        painter.setPen(pen)
        if self.kind == "point":
            painter.setBrush(self.color)
            r = self.point_size * vp.k / 2
            pp = vp.to_px(np.array([self.parts[i][0] for i in vis])) if len(vis) else []
            for x, y in pp:
                painter.drawEllipse(QtCore.QPointF(x, y), r, r)
            return
        painter.setBrush(QtGui.QBrush(QtGui.QColor(self.fill)) if (self.kind == "polygon" and self.fill is not None)
                         else Qt.NoBrush)
        for i in vis:
            if (b[i, 2] - b[i, 0]) < vp.scale * 0.5 and (b[i, 3] - b[i, 1]) < vp.scale * 0.5:
                continue  # invisibile a questa scala
            p = _simplify_px(vp.to_px(self.parts[i]))
            if len(p) < 2:
                continue
            if self.kind == "polygon":
                painter.drawPolygon(_poly(p))
            else:
                painter.drawPolyline(_poly(p))


# --------------------------------------------------------------------------- reticolo
class NetworkLayer(Layer):
    def __init__(self, lines, values=None, ids=None, name="reticolo", ramp="viridis", vmin=None, vmax=None,
                 wmin=1.0, wmax=6.0, nodes=None, node_ids=None, label="valore", kind="link"):
        """lines: lista di array (n,2). values: (L,) oppure matrice (T,L) per l'animazione temporale.
        Colore e spessore sono proporzionali al valore (spessore con rampa lineare wmin..wmax sul valore assoluto)."""
        super().__init__(name)
        self.lines = [np.asarray(p, float).reshape(-1, 2) for p in lines]
        n = len(self.lines)
        self.ids = np.asarray(ids if ids is not None else np.arange(1, n + 1))
        self.kind, self.label, self.ramp = kind, label, ramp
        self.wmin, self.wmax = wmin, wmax
        self.nodes = None if nodes is None else np.asarray(nodes, float).reshape(-1, 2)
        self.node_ids = np.asarray(node_ids if node_ids is not None else
                                   (np.arange(1, len(self.nodes) + 1) if self.nodes is not None else []))
        self.selected = None  # (kind, id)
        self.t_index = 0
        self._bb = np.array([[p[:, 0].min(), p[:, 1].min(), p[:, 0].max(), p[:, 1].max()] for p in self.lines]) \
            if n else np.zeros((0, 4))
        self._lut = None
        self.set_values(values, vmin, vmax)

    def set_values(self, values, vmin=None, vmax=None):
        self.series = None
        self.values = None
        if values is not None:
            v = np.asarray(values, float)
            if v.ndim == 2:
                self.series, self.values = v, v[0]
            else:
                self.values = v
        ref = self.series if self.series is not None else self.values
        if ref is not None and np.isfinite(ref).any():
            self._autor = (float(np.nanmin(ref)), float(np.nanmax(ref)))
        else:
            self._autor = (0.0, 1.0)
        self.vmin = vmin if vmin is not None else self._autor[0]
        self.vmax = vmax if vmax is not None else self._autor[1]
        if self.vmin == self.vmax:
            self.vmax = self.vmin + 1.0
        self.changed.emit()

    @property
    def n_times(self):
        return 0 if self.series is None else self.series.shape[0]

    def set_time_index(self, i):
        if self.series is None:
            return
        self.t_index = int(np.clip(i, 0, self.series.shape[0] - 1))
        self.values = self.series[self.t_index]
        self.changed.emit()

    def set_selected(self, kind, id_):
        self.selected = None if kind is None else (kind, id_)
        self.changed.emit()

    def extent(self):
        if not len(self._bb):
            return None
        b = self._bb
        return (b[:, 0].min(), b[:, 1].min(), b[:, 2].max(), b[:, 3].max())

    def colorbar(self):
        return (self.ramp, self.vmin, self.vmax, self.label or self.name) if self.values is not None else None

    def _colors(self):
        if self._lut is None or self._lut[0] != self.ramp:
            self._lut = (self.ramp, ramp_lut(self.ramp))
        t = np.clip((np.nan_to_num(self.values, nan=self.vmin) - self.vmin) / (self.vmax - self.vmin), 0, 1)
        return self._lut[1][(t * 255).astype(int)], t

    def _widths(self):
        if self.ramp in DIVERGING:
            m = max(abs(self.vmin), abs(self.vmax)) or 1.0
            f = np.clip(np.abs(np.nan_to_num(self.values)) / m, 0, 1)
        else:
            f = np.clip((np.nan_to_num(self.values, nan=self.vmin) - self.vmin) / (self.vmax - self.vmin), 0, 1)
        return self.wmin + (self.wmax - self.wmin) * f

    def paint(self, painter, vp):
        x0, y0, x1, y1 = vp.world_rect()
        b = self._bb
        vis = np.nonzero((b[:, 2] >= x0) & (b[:, 0] <= x1) & (b[:, 3] >= y0) & (b[:, 1] <= y1))[0]
        if self.values is not None:
            cols, _ = self._colors()
            wid = self._widths()
        sel = self.selected[1] if (self.selected and self.selected[0] == self.kind) else None
        for i in vis:
            p = _simplify_px(vp.to_px(self.lines[i]))
            if len(p) < 2:
                continue
            if self.values is not None:
                c = QtGui.QColor(*[int(v) for v in cols[i]])
                w = wid[i]
            else:
                c, w = QtGui.QColor("#1f5fa8"), self.wmin
            poly = _poly(p)
            cp = QtGui.QPen(QtGui.QColor(255, 255, 255, 150), (w + 2.2) * vp.k)   # alone chiaro: stacca dal terreno
            cp.setCapStyle(Qt.RoundCap)
            cp.setJoinStyle(Qt.RoundJoin)
            painter.setPen(cp)
            painter.drawPolyline(poly)
            pen = QtGui.QPen(c, w * vp.k)
            pen.setCapStyle(Qt.RoundCap)
            pen.setJoinStyle(Qt.RoundJoin)
            painter.setPen(pen)
            painter.drawPolyline(poly)
            if sel is not None and self.ids[i] == sel:
                hp = QtGui.QPen(QtGui.QColor(240, 162, 58), (w + 5) * vp.k)
                hp.setCapStyle(Qt.RoundCap)
                painter.setPen(hp)
                painter.drawPolyline(_poly(p))
                painter.setPen(pen)
                painter.drawPolyline(_poly(p))
        if self.nodes is not None and len(self.nodes):
            pp = vp.to_px(self.nodes)
            ok = (pp[:, 0] > -5) & (pp[:, 0] < vp.w + 5) & (pp[:, 1] > -5) & (pp[:, 1] < vp.h + 5)
            painter.setPen(QtGui.QPen(QtGui.QColor(11, 42, 74, 170), 1 * vp.k))
            r = 2.2 * vp.k
            seln = self.selected[1] if (self.selected and self.selected[0] == "node") else None
            for j in np.nonzero(ok)[0]:
                painter.setBrush(QtGui.QColor(240, 162, 58) if self.node_ids[j] == seln else QtGui.QColor("white"))
                painter.drawEllipse(QtCore.QPointF(*pp[j]), r * (1.8 if self.node_ids[j] == seln else 1), r *
                                    (1.8 if self.node_ids[j] == seln else 1))

    def hit_test(self, x, y, tol):
        """Restituisce (kind, id) dell'elemento piu' vicino entro tol (unita' mondo), altrimenti None."""
        if self.nodes is not None and len(self.nodes):
            d = np.hypot(self.nodes[:, 0] - x, self.nodes[:, 1] - y)
            j = int(np.argmin(d))
            if d[j] <= tol:
                return ("node", int(self.node_ids[j]))
        b = self._bb
        cand = np.nonzero((b[:, 0] - tol <= x) & (b[:, 2] + tol >= x) & (b[:, 1] - tol <= y) & (b[:, 3] + tol >= y))[0]
        best, bd = None, tol
        for i in cand:
            p = self.lines[i]
            a, c = p[:-1], p[1:]
            ab = c - a
            L2 = np.maximum((ab ** 2).sum(1), 1e-12)
            t = np.clip(((x - a[:, 0]) * ab[:, 0] + (y - a[:, 1]) * ab[:, 1]) / L2, 0, 1)
            d = np.hypot(a[:, 0] + t * ab[:, 0] - x, a[:, 1] + t * ab[:, 1] - y).min()
            if d < bd:
                best, bd = i, d
        return None if best is None else (self.kind, int(self.ids[best]))


# --------------------------------------------------------------------------- pannello layer
class StyleDialog(QtWidgets.QDialog):
    def __init__(self, layer, parent=None):
        super().__init__(parent)
        self.layer = layer
        self.setWindowTitle(tr("Proprieta' layer") + " - " + layer.name)
        f = QtWidgets.QFormLayout(self)
        self.name = QtWidgets.QLineEdit(layer.name)
        f.addRow(tr("Nome"), self.name)
        self.op = QtWidgets.QSlider(Qt.Horizontal)
        self.op.setRange(0, 100)
        self.op.setValue(int(layer.opacity * 100))
        f.addRow(tr("Trasparenza (opacita' %)"), self.op)
        self.ramp = self.vmin = self.vmax = self.shade = self.az = self.alt = self.color = self.width = None
        if hasattr(layer, "ramp"):
            self.ramp = QtWidgets.QComboBox()
            self.ramp.addItems(list(RAMPS))
            self.ramp.setCurrentText(layer.ramp)
            f.addRow(tr("Rampa colori"), self.ramp)
            self.vmin = QtWidgets.QDoubleSpinBox()
            self.vmax = QtWidgets.QDoubleSpinBox()
            for s, v in ((self.vmin, layer.vmin), (self.vmax, layer.vmax)):
                s.setRange(-1e12, 1e12)
                s.setDecimals(4)
                s.setValue(v)
            f.addRow(tr("Minimo"), self.vmin)
            f.addRow(tr("Massimo"), self.vmax)
        if isinstance(layer, RasterLayer):
            self.shade = QtWidgets.QCheckBox(tr("Ombreggiatura"))
            self.shade.setChecked(layer.shaded)
            self.az = QtWidgets.QSpinBox()
            self.az.setRange(0, 360)
            self.az.setValue(int(layer.sun_az))
            self.alt = QtWidgets.QSpinBox()
            self.alt.setRange(1, 90)
            self.alt.setValue(int(layer.sun_alt))
            f.addRow(self.shade)
            f.addRow(tr("Azimut sole (gradi)"), self.az)
            f.addRow(tr("Altezza sole (gradi)"), self.alt)
        if isinstance(layer, VectorLayer):
            self.color = QtWidgets.QPushButton(layer.color.name())
            self.color.clicked.connect(self._pick)
            self._col = QtGui.QColor(layer.color)
            f.addRow(tr("Colore"), self.color)
            self.width = QtWidgets.QDoubleSpinBox()
            self.width.setRange(0.2, 20)
            self.width.setValue(layer.width)
            f.addRow(tr("Spessore"), self.width)
        if isinstance(layer, NetworkLayer):
            self.width = QtWidgets.QDoubleSpinBox()
            self.width.setRange(0.2, 30)
            self.width.setValue(layer.wmax)
            f.addRow(tr("Spessore massimo"), self.width)
        bb = QtWidgets.QDialogButtonBox(QtWidgets.QDialogButtonBox.Ok | QtWidgets.QDialogButtonBox.Cancel)
        bb.accepted.connect(self._apply)
        bb.rejected.connect(self.reject)
        f.addRow(bb)

    def _pick(self):
        c = QtWidgets.QColorDialog.getColor(self._col, self)
        if c.isValid():
            self._col = c
            self.color.setText(c.name())

    def _apply(self):
        L = self.layer
        L.name = self.name.text() or L.name
        L.opacity = self.op.value() / 100
        if self.ramp is not None:
            L.ramp = self.ramp.currentText()
            L.vmin, L.vmax = self.vmin.value(), self.vmax.value()
        if isinstance(L, RasterLayer):
            L.shaded, L.sun_az, L.sun_alt = self.shade.isChecked(), self.az.value(), self.alt.value()
            L.invalidate()
        if isinstance(L, VectorLayer):
            L.color, L.width = self._col, self.width.value()
        if isinstance(L, NetworkLayer):
            L.wmax = max(self.width.value(), L.wmin)
        L.changed.emit()
        self.accept()


class LayerPanel(QtWidgets.QListWidget):
    """Elenco layer: checkbox visibilita', trascinamento per l'ordine (in alto = sopra), doppio click = stile."""

    def __init__(self, mapview=None, parent=None):
        super().__init__(parent)
        self.setDragDropMode(QtWidgets.QAbstractItemView.InternalMove)
        self.setDefaultDropAction(Qt.MoveAction)
        self.mapview = None
        self._busy = False
        self.itemChanged.connect(self._item_changed)
        self.itemDoubleClicked.connect(self._edit)
        self.model().rowsMoved.connect(self._moved)
        if mapview is not None:
            self.set_mapview(mapview)

    def set_mapview(self, mv):
        self.mapview = mv
        mv.layers_changed.connect(self.refresh)
        self.refresh()

    def refresh(self):
        self._busy = True
        self.clear()
        for L in reversed(self.mapview.layers):
            it = QtWidgets.QListWidgetItem(L.name)
            it.setFlags(it.flags() | Qt.ItemIsUserCheckable | Qt.ItemIsDragEnabled)
            it.setCheckState(Qt.Checked if L.visible else Qt.Unchecked)
            it.setData(Qt.UserRole, L)
            self.addItem(it)
        self._busy = False

    def _item_changed(self, it):
        if self._busy:
            return
        L = it.data(Qt.UserRole)
        L.visible = it.checkState() == Qt.Checked
        self.mapview.update()

    def _moved(self, *a):
        if self._busy:
            return
        order = [self.item(i).data(Qt.UserRole) for i in range(self.count())]
        self.mapview.set_layer_order(list(reversed(order)))

    def _edit(self, it):
        L = it.data(Qt.UserRole)
        if StyleDialog(L, self).exec():
            self.mapview.update()
            self.refresh()
