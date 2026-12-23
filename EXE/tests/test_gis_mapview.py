import os
import pathlib

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

import numpy as np
import pytest
from PySide6 import QtCore, QtWidgets
from PySide6.QtCore import Qt
from PySide6.QtTest import QTest

from catchments_app.gis import (LayerPanel, MapView, NetworkLayer, RasterLayer, TimeBar, VectorLayer, ramp_lut)

ROOT = pathlib.Path(__file__).resolve().parents[1]
DTM = ROOT / "example" / "input" / "dtm.asc"
SLOPE = DTM   # secondo raster di prova (stesso dtm sintetico)
DEMO_RUN = ROOT / "example" / "run"
OUT = pathlib.Path(os.environ.get("GIS_TEST_OUT", pathlib.Path(__file__).parent / "_out"))

app = QtWidgets.QApplication.instance() or QtWidgets.QApplication([])
from PySide6 import QtGui as _G
for _f in ("segoeui.ttf", "arial.ttf"):
    _G.QFontDatabase.addApplicationFont("C:/Windows/Fonts/" + _f)


def synth(n=3, T=5):
    """Dtm sintetico 200x300 + reticolo a pettine."""
    yy, xx = np.mgrid[0:200, 0:300]
    z = (100 + 50 * np.sin(xx / 30.0) + 0.3 * yy).astype(np.float32)
    dtm = RasterLayer(z, (1000, 2000, 1300, 2200), name="DTM", ramp="terrain", shaded=True, is_dtm=True)
    lines = [np.array([[1000 + 20 * i, 2000], [1000 + 20 * i, 2100 + 4 * i], [1150, 2100 + 4 * i]], float)
             for i in range(10)]
    vals = np.abs(np.random.default_rng(0).normal(size=(T, 10)))
    return dtm, lines, vals


def make_view(w=600, h=400):
    mv = MapView()
    mv.resize(w, h)
    return mv


def test_ramps():
    for n in ("terrain", "viridis", "blu-rosso"):
        assert ramp_lut(n).shape == (256, 4)


def test_raster_value_and_render():
    dtm, _, _ = synth()
    assert dtm.value_at(1150, 2100) == pytest.approx(float(dtm.data[100, 150]))
    assert dtm.value_at(0, 0) is None
    mv = make_view()
    mv.add_layer(dtm)
    img = mv.render_image()
    assert img.width() == 600
    k = mv.render_image(scale=2)
    assert k.width() == 1200
    c1 = dtm._cache
    mv.render_image()
    # cache: seconda render con stessa vista riusa l'immagine
    assert dtm._ckey is not None and c1 is not None


def test_zoom_centered_on_cursor():
    mv = make_view()
    dtm, _, _ = synth()
    mv.add_layer(dtm)
    x, y = mv.viewport().to_world(100, 80)
    mv.zoom_at(100, 80, 0.5)
    x2, y2 = mv.viewport().to_world(100, 80)
    assert (x2, y2) == pytest.approx((x, y))


def test_network_click_and_time():
    dtm, lines, vals = synth()
    mv = make_view()
    mv.add_layer(dtm)
    net = mv.add_layer(NetworkLayer(lines, vals, ids=np.arange(101, 111), ramp="blu-rosso"))
    assert net.n_times == 5
    got = []
    mv.element_clicked.connect(lambda k, i: got.append((k, i)))
    vp = mv.viewport()
    p = vp.to_px(np.array([[1000 + 20 * 3, 2050]]))[0]
    QTest.mouseClick(mv, Qt.LeftButton, Qt.NoModifier, QtCore.QPoint(int(p[0]), int(p[1])))
    assert got == [("link", 104)]
    assert net.selected == ("link", 104)
    mv.set_time_index(3)
    assert np.allclose(net.values, vals[3])
    mv.render_image()


def test_pick_closure_and_box():
    dtm, _, _ = synth()
    mv = make_view()
    mv.add_layer(dtm)
    pts = []
    mv.point_picked.connect(lambda x, y: pts.append((x, y)))
    mv.set_tool("pick_closure")
    QTest.mouseClick(mv, Qt.LeftButton, Qt.NoModifier, QtCore.QPoint(300, 200))
    assert len(pts) == 1 and pts[0] == pytest.approx(mv.viewport().to_world(300, 200), abs=1)
    mv.set_tool("zoombox")
    s0 = mv.scale
    QTest.mousePress(mv, Qt.LeftButton, Qt.NoModifier, QtCore.QPoint(100, 100))
    QTest.mouseMove(mv, QtCore.QPoint(250, 200))
    QTest.mouseRelease(mv, Qt.LeftButton, Qt.NoModifier, QtCore.QPoint(250, 200))
    assert mv.scale < s0


def test_layer_panel_order():
    dtm, lines, vals = synth()
    mv = make_view()
    mv.add_layer(dtm)
    net = mv.add_layer(NetworkLayer(lines, vals[0]))
    pan = LayerPanel(mv)
    assert pan.count() == 2 and pan.item(0).text() == net.name
    pan.item(0).setCheckState(Qt.Unchecked)
    assert net.visible is False
    mv.set_layer_order([net, dtm])
    assert mv.layers[0] is net


def test_timebar():
    dtm, lines, vals = synth()
    mv = make_view()
    mv.add_layer(NetworkLayer(lines, vals))
    tb = TimeBar(mv)
    tb.sl.setValue(2)
    assert mv.network().t_index == 2


@pytest.mark.skipif(not DTM.exists(), reason="dati di esempio assenti")
def test_real_data_png():
    OUT.mkdir(exist_ok=True)
    dtm = RasterLayer.from_file(DTM, name="DTM", ramp="terrain", shaded=True, is_dtm=True)
    mv = make_view(1000, 700)
    mv.add_layer(dtm)
    # reticolo dimostrativo: shapefile del progetto dimostrativo se nello stesso sistema di coordinate, altrimenti sintetico
    e = dtm.extent()
    net = None
    shp = next(iter(DEMO_RUN.glob("thalweg_net.[sS][hH][pP]")), DEMO_RUN / "none.shp")
    if shp.exists():
        v = VectorLayer.from_shapefile(shp)
        ve = v.extent()
        if ve and ve[0] >= e[0] and ve[2] <= e[2] and ve[1] >= e[1] and ve[3] <= e[3]:
            rng = np.random.default_rng(1)
            vals = np.cumsum(rng.random(len(v.parts)))
            net = NetworkLayer(v.parts, vals, name="reticolo", ramp="plasma", wmin=1, wmax=5)
    if net is None:
        rng = np.random.default_rng(2)
        cx, cy = (e[0] + e[2]) / 2, (e[1] + e[3]) / 2
        lines = []
        for i in range(60):
            a = rng.random() * 6.28
            r = np.linspace(0, 20000 + 10000 * rng.random(), 25)
            lines.append(np.c_[cx + r * np.cos(a + r / 15000), cy + r * np.sin(a + r / 15000)])
        net = NetworkLayer(lines, rng.random(60) ** 2 * 100, ramp="plasma", wmin=0.8, wmax=5, label="portata [m3/s]")
    mv.add_layer(net)
    mv.set_tool("select")
    mv.zoom_all()
    assert mv.export_png(OUT / "mappa_reale.png", scale=1.0)
    assert (OUT / "mappa_reale.png").stat().st_size > 5000
    if SLOPE.exists():
        mv.add_layer(RasterLayer.from_file(SLOPE, name="pendenza %", ramp="viridis"), zoom=False).opacity = 0.5
        mv.export_png(OUT / "mappa_reale_pendenza.png", scale=1.0)
