"""Avvio: `python -m catchments_app`."""
from __future__ import annotations

import logging
import sys


def main() -> int:
    logging.basicConfig(level=logging.INFO, format="%(levelname)s %(name)s: %(message)s")
    log = logging.getLogger(__name__)
    try:
        from catchments_app.ui import mainwindow
    except ImportError as exc:  # interfaccia non ancora disponibile
        log.error("Interfaccia non disponibile: %s", exc)
        return 1
    entry = getattr(mainwindow, "run_app", None) or getattr(mainwindow, "main", None)
    if entry is None:
        log.error("ui.mainwindow non espone run_app() ne' main()")
        return 1
    return int(entry(sys.argv) or 0)


if __name__ == "__main__":
    sys.exit(main())
