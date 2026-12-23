"""Percorsi comuni dei test del pacchetto data (eseguibili senza GUI)."""
import sys
from pathlib import Path

EXE = Path(__file__).resolve().parents[1]
if str(EXE) not in sys.path:
    sys.path.insert(0, str(EXE))
RUN = EXE / "example" / "run"
INPUT = EXE / "example" / "input"


def make_tif(path, shape=(150, 200), res=50.0, x0=10000.0, y0=10000.0, epsg=32633):
    """GeoTIFF sintetico di prova (solo fixture: CRS metrico arbitrario)."""
    import numpy as np
    import rasterio
    from rasterio.crs import CRS
    from rasterio.transform import from_origin
    ny, nx = shape
    yy, xx = np.mgrid[0:ny, 0:nx]
    z = (100 + 0.05 * xx * res / 10 + 8 * np.sin(yy / 12.0)).astype("float32")
    with rasterio.open(path, "w", driver="GTiff", height=ny, width=nx, count=1, dtype="float32",
                       crs=CRS.from_epsg(epsg) if epsg else None,
                       transform=from_origin(x0, y0 + ny * res, res, res), nodata=-9999.0) as ds:
        ds.write(z, 1)
    return path
