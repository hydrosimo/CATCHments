"""Percorsi dell'applicazione: cartella dell'app, eseguibili Fortran, progetti.

Funziona sia da sorgente sia congelato (PyInstaller). Tutti i percorsi sono `pathlib.Path`.
"""
from __future__ import annotations

import os
import sys
from pathlib import Path

__all__ = [
    "is_frozen", "platform_tag", "app_dir", "bin_dir", "exe_name", "exe_path",
    "default_projects_dir", "example_dir", "assets_dir", "logo_path",
]


def is_frozen() -> bool:
    """True se l'app gira come eseguibile congelato."""
    return bool(getattr(sys, "frozen", False))


def platform_tag() -> str:
    """`win64` su Windows, `linux64` altrove."""
    return "win64" if sys.platform.startswith("win") else "linux64"


def app_dir() -> Path:
    """Cartella `EXE/` (sorgente) o cartella dell'eseguibile (congelato)."""
    if is_frozen():
        return Path(sys.executable).resolve().parent
    return Path(__file__).resolve().parent.parent


def _candidate_bin_dirs() -> list[Path]:
    tag = platform_tag()
    out: list[Path] = []
    env = os.environ.get("CATCHMENTS_BIN")
    if env:
        out.append(Path(env))
    meipass = getattr(sys, "_MEIPASS", None)
    if meipass:
        out.append(Path(meipass) / "bin" / tag)
    out.append(app_dir() / "bin" / tag)
    out.append(Path(__file__).resolve().parent.parent / "bin" / tag)
    return out


def bin_dir() -> Path:
    """Cartella degli eseguibili Fortran (la prima candidata esistente, altrimenti la predefinita)."""
    cands = _candidate_bin_dirs()
    for c in cands:
        if c.is_dir():
            return c
    return cands[0]


def exe_name(name: str) -> str:
    """Nome del file eseguibile per la piattaforma (aggiunge `.exe` su Windows)."""
    if sys.platform.startswith("win") and not name.lower().endswith(".exe"):
        return name + ".exe"
    return name


def exe_path(name: str) -> Path | None:
    """Percorso dell'eseguibile `name` oppure None se non trovato."""
    fname = exe_name(name)
    for d in _candidate_bin_dirs():
        p = d / fname
        if p.is_file():
            return p
    return None


def default_projects_dir() -> Path:
    """Area di lavoro predefinita: `<app_dir>/projects` (creata se manca, se possibile)."""
    p = app_dir() / "projects"
    try:
        p.mkdir(parents=True, exist_ok=True)
    except OSError:
        pass
    return p


def assets_dir() -> Path:
    """Cartella `assets/` (sorgente, accanto all'eseguibile o dentro `_MEIPASS` se congelato)."""
    cands = []
    meipass = getattr(sys, "_MEIPASS", None)
    if meipass:
        cands.append(Path(meipass) / "assets")
    cands += [app_dir() / "assets", app_dir() / "_internal" / "assets",
              Path(__file__).resolve().parent.parent / "assets"]
    for c in cands:
        if c.is_dir():
            return c
    return cands[0]


def logo_path(name: str = "icona") -> Path:
    """File del logo ufficiale `assets/logo/CATCHments_<name>.png` (icona, icona_negativo, logo, logo_negativo, logo_payoff)."""
    return assets_dir() / "logo" / f"CATCHments_{name}.png"


def example_dir() -> Path | None:
    """Cartella del progetto dimostrativo (`CATCHments/example`), se disponibile."""
    env = os.environ.get("CATCHMENTS_EXAMPLE")
    cands = [Path(env)] if env else []
    cands += [app_dir() / "example", app_dir().parent / "example"]
    meipass = getattr(sys, "_MEIPASS", None)
    if meipass:
        cands.append(Path(meipass) / "example")
    for c in cands:
        if (c / "run").is_dir():
            return c
    return None


if __name__ == "__main__":
    import logging
    logging.basicConfig(level=logging.INFO)
    log = logging.getLogger(__name__)
    log.info("app_dir=%s bin_dir=%s sf=%s", app_dir(), bin_dir(), exe_path("sf"))
