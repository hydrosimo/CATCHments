"""Test di geo.py: raster (GeoTIFF sintetico), ASC, ombreggiatura, campionamento."""
import numpy as np
import pytest

from _data_common import make_tif
from catchments_app.data import geo


def test_asc_roundtrip(tmp_path):
    f = tmp_path / "a.asc"
    f.write_text("ncols 4\nnrows 3\nxllcorner 1000\nyllcorner 2000\ncellsize 10\nNODATA_value -9999\n"
                 "1 2 3 4\n5 6 -9999 8\n9 10 11 12\n")
    (tmp_path / "a.prj").write_text("PROJCS[\"demo\"]")
    r = geo.read_asc(f)
    assert r.shape == (3, 4) and r.extent == (1000, 1040, 2000, 2030) and r.crs.startswith("PROJCS")
    assert np.isnan(r.data[1, 2]) and r.data[0, 0] == 1
    # campionamento: riga 0 = nord
    assert r.sample(1005, 2025)[0] == 1 and r.sample(1035, 2005)[0] == 12
    assert np.isnan(r.sample(900, 2005)[0]) and np.isnan(r.sample(1025, 2015)[0])
    assert geo.read_raster(f).shape == (3, 4)        # via read_raster
    with pytest.raises(FileNotFoundError):
        geo.read_raster(tmp_path / "no.asc")


def test_hillshade_direction():
    # pendio che sale verso est (versante rivolto a ovest)
    x = np.tile(np.arange(50.0), (50, 1)) * 10.0     # z cresce verso est, dx = 10 m
    west_sun = geo.hillshade(x, 10, 10, azimuth=270, altitude=30)[25, 25]
    east_sun = geo.hillshade(x, 10, 10, azimuth=90, altitude=30)[25, 25]
    assert west_sun > east_sun                        # versante rivolto a ovest, sole a ovest: illuminato
    flat = geo.hillshade(np.zeros((5, 5)), 10, 10, altitude=45)
    assert flat[2, 2] == pytest.approx(np.sin(np.deg2rad(45)))
    z = np.full((4, 4), np.nan)
    assert np.isnan(geo.hillshade(z, 1, 1)).all()


@pytest.mark.skipif(not geo.HAVE_RASTERIO, reason="rasterio non disponibile")
def test_geotiff(tmp_path):
    SLOPE = make_tif(tmp_path / "grid.tif", shape=(150, 200))     # GeoTIFF sintetico (CRS di prova)
    r = geo.read_raster(SLOPE)
    assert r.shape == (150, 200) and r.crs and "32633" in r.crs
    x0, x1, y0, y1 = r.extent
    assert x1 > x0 and y1 > y0 and r.dx > 0 and r.dy > 0
    lo, hi = r.valid_range
    assert 0 < lo < hi
    # il campionamento nel centro di una cella restituisce il valore della cella
    row, col = r.shape[0] // 2, r.shape[1] // 2
    v = r.data[row, col]
    got = r.sample(x0 + (col + 0.5) * r.dx, y1 - (row + 0.5) * r.dy)[0]
    assert (np.isnan(v) and np.isnan(got)) or got == v
    small = geo.read_raster(SLOPE, max_pixels=5000)
    assert small.data.size <= 5000 and small.full_shape == r.shape
    assert small.extent[0] == pytest.approx(x0) and small.extent[3] == pytest.approx(y1)
    hs = r.hillshade()
    assert hs.shape == r.shape and np.nanmin(hs) >= 0 and np.nanmax(hs) <= 1
