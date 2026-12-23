"""Punto di ingresso di CATCHments (usato da PyInstaller e da `python CATCHments.py`).

`CATCHments --selftest` esegue una verifica rapida del pacchetto (eseguibili, esempio, lettura dei
risultati, lettura/scrittura GeoTIFF) senza aprire la finestra.
"""
import os
import sys
from pathlib import Path


def _frozen_env() -> None:
    """Imposta i percorsi dei dati GDAL/PROJ quando l'app e' congelata."""
    if not getattr(sys, "frozen", False):
        return
    base = Path(getattr(sys, "_MEIPASS", Path(sys.executable).parent))
    for var, sub in (("GDAL_DATA", "rasterio/gdal_data"), ("PROJ_DATA", "rasterio/proj_data"),
                     ("PROJ_LIB", "rasterio/proj_data")):
        p = base / sub
        if p.is_dir():
            os.environ.setdefault(var, str(p))


def _selftest() -> int:
    import tempfile
    if sys.stdout is None:  # eseguibile senza console: scrive il risultato in un file
        sys.stdout = open(Path(tempfile.gettempdir()) / "catchments_selftest.txt", "w", encoding="utf-8")
    import numpy as np
    import rasterio
    from rasterio.transform import from_origin
    from catchments_app import paths
    from catchments_app.core.project import Project
    from catchments_app.data.results import RunResults

    missing = [n for n in ("landmark", "gu", "meteo_gen", "rk1_gen", "geom_gen", "theta_gen",
                           "par_gen", "rg", "sf", "sf_sed") if paths.exe_path(n) is None]
    print("eseguibili mancanti:", missing or "nessuno")
    ex = paths.example_dir()
    print("esempio:", ex)
    # i risultati sono mappati in memoria (memmap): su Windows i file restano aperti fino alla chiusura
    with tempfile.TemporaryDirectory(ignore_cleanup_errors=True) as td:
        p = Project.create(Path(td) / "t", "t", template="demo")
        r = RunResults(p.run_dir)
        print("picco alla chiusura (m3/s):", round(float(np.max(r.outlet_discharge()[1]
              if isinstance(r.outlet_discharge(), tuple) else r.outlet_discharge())), 1),
              "sedimento:", r.has_sediment)
        f = Path(td) / "a.tif"
        with rasterio.open(f, "w", driver="GTiff", height=4, width=4, count=1, dtype="float32",
                           transform=from_origin(0, 4, 1, 1)) as d:
            d.write(np.arange(16, dtype="float32").reshape(4, 4), 1)
        with rasterio.open(f) as d:
            print("GeoTIFF letto, somma =", float(d.read(1).sum()))
    ok = not missing and ex is not None
    print("SELFTEST", "OK" if ok else "FALLITO")
    return 0 if ok else 1


_frozen_env()

if __name__ == "__main__":
    if "--selftest" in sys.argv:
        sys.exit(_selftest())
    from catchments_app.__main__ import main
    sys.exit(main())
