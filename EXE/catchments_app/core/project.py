"""Progetto CATCHments: cartella con `input/`, `run/`, `results/` e `project.catchments.json`.

I programmi Fortran lavorano nella cartella `run/`. Il file di progetto contiene le impostazioni dell'app
(CRS, passi opzionali abilitati, consenso a usare internet, registro degli ultimi lanci).
"""
from __future__ import annotations

import copy
import json
import logging
import shutil
import time
from pathlib import Path

from . import schemas
from .dat_io import DatFile, read_dat

log = logging.getLogger(__name__)

__all__ = ["Project", "ProjectError", "PROJECT_FILE", "TEMPLATES"]

PROJECT_FILE = "project.catchments.json"
TEMPLATES = ("empty", "demo")
SCHEMA_VERSION = 1

DEFAULT_SETTINGS = {
    "version": SCHEMA_VERSION,
    "name": "",
    "created": "",
    "template": "empty",
    "epsg": 25833,                 # CRS dei dati (usato da sed_prepare e dall'importazione del DTM)
    "utm_zone": 33,
    "hemisphere": "N",
    "allow_online": False,         # consenso a scaricare dati da internet (SoilGrids, WorldCover, ERA5)
    "enabled_steps": {"rk1_gen": False, "geom_gen": False, "theta_gen": False},
    "runs": {},                    # id passo -> {"exit": int, "time": float, "sig": str}
    "sed": {"refresh_factors": False},
}

_RUN_SKIP_DIRS = {"fig"}
_RUN_SKIP_SUFFIX = {".exe", ".log", ".obj", ".pdb"}
_INPUT_SKIP_DIRS = {"cache", "cache_v2"}


class ProjectError(Exception):
    """Errore comprensibile all'utente (cartella esistente, progetto non valido, ...)."""


def _deep_update(base: dict, new: dict) -> dict:
    for k, v in new.items():
        if isinstance(v, dict) and isinstance(base.get(k), dict):
            _deep_update(base[k], v)
        else:
            base[k] = v
    return base


class Project:
    """Progetto aperto. Non modifica mai i file dell'utente senza `.bak` (vedi `DatFile.save`)."""

    def __init__(self, folder: Path | str, settings: dict | None = None):
        self.folder = Path(folder)
        self.settings: dict = copy.deepcopy(DEFAULT_SETTINGS)
        if settings:
            _deep_update(self.settings, settings)
        if not self.settings.get("name"):
            self.settings["name"] = self.folder.name

    # ------------------------------------------------------------------ percorsi
    @property
    def name(self) -> str:
        return str(self.settings.get("name") or self.folder.name)

    @name.setter
    def name(self, value: str) -> None:
        self.settings["name"] = value

    @property
    def input_dir(self) -> Path:
        return self.folder / "input"

    @property
    def run_dir(self) -> Path:
        return self.folder / "run"

    @property
    def results_dir(self) -> Path:
        return self.folder / "results"

    @property
    def project_file(self) -> Path:
        return self.folder / PROJECT_FILE

    def run_file(self, name: str) -> Path:
        """Percorso di un file nella cartella di run."""
        return self.run_dir / name

    def dat(self, name: str) -> DatFile:
        """Legge `run/<name>`; FileNotFoundError con messaggio chiaro se manca."""
        p = self.run_file(name)
        if not p.is_file():
            raise FileNotFoundError(f"Il file {name} non esiste nella cartella di run ({self.run_dir}).")
        return read_dat(p)

    # ------------------------------------------------------------------ creazione / apertura
    @classmethod
    def create(cls, folder: Path | str, name: str, template: str = "empty") -> "Project":
        """Crea un progetto nuovo in `folder` (che non deve contenere gia' un progetto).

        template `empty`: file di input con valori predefiniti; `demo`: copia del caso dimostrativo
        (`CATCHments/example`, non modificato) senza figure, eseguibili, log e cache.
        """
        if template not in TEMPLATES:
            raise ProjectError(f"Modello di progetto sconosciuto: {template}. Disponibili: {', '.join(TEMPLATES)}")
        folder = Path(folder)
        if (folder / PROJECT_FILE).exists():
            raise ProjectError(f"In {folder} esiste gia' un progetto: aprirlo invece di crearlo.")
        if folder.exists() and any(folder.iterdir()):
            raise ProjectError(f"La cartella {folder} non e' vuota: scegliere una cartella nuova o vuota.")
        proj = cls(folder, {"name": name, "template": template,
                            "created": time.strftime("%Y-%m-%d %H:%M:%S")})
        for d in (proj.input_dir, proj.run_dir, proj.results_dir):
            d.mkdir(parents=True, exist_ok=True)
        if template == "empty":
            proj._write_defaults()
        else:
            proj._copy_example()
        proj.save()
        return proj

    def _write_defaults(self) -> None:
        for fn in ("input_dhm.dat", "constant_mph.dat", "input_sed.dat"):
            (self.run_dir / fn).write_text(schemas.render_default(fn), encoding="utf-8", newline="\n")

    def _copy_example(self) -> None:
        from .. import paths
        ex = paths.example_dir()
        if ex is None:
            raise ProjectError("Cartella del progetto dimostrativo non trovata (CATCHments/example).")
        _copy_tree(ex / "run", self.run_dir, _RUN_SKIP_DIRS, _RUN_SKIP_SUFFIX)
        if (ex / "input").is_dir():
            _copy_tree(ex / "input", self.input_dir, _INPUT_SKIP_DIRS, set())

    @classmethod
    def open(cls, folder: Path | str) -> "Project":
        """Apre un progetto esistente."""
        folder = Path(folder)
        pf = folder / PROJECT_FILE
        if not pf.is_file():
            raise ProjectError(f"{folder} non contiene un progetto CATCHments ({PROJECT_FILE} mancante).")
        try:
            data = json.loads(pf.read_text(encoding="utf-8"))
        except (OSError, ValueError) as exc:
            raise ProjectError(f"File di progetto illeggibile ({pf}): {exc}") from exc
        proj = cls(folder, data)
        for d in (proj.input_dir, proj.run_dir, proj.results_dir):
            d.mkdir(parents=True, exist_ok=True)
        return proj

    def save(self) -> None:
        """Scrive `project.catchments.json`."""
        self.folder.mkdir(parents=True, exist_ok=True)
        tmp = self.project_file.with_suffix(".json.tmp")
        tmp.write_text(json.dumps(self.settings, indent=2, ensure_ascii=False), encoding="utf-8")
        tmp.replace(self.project_file)

    # ------------------------------------------------------------------ passi
    def step_status(self, step_id: str) -> str:
        """`missing` | `ready` | `stale` | `done` | `error` (vedi `steps.step_state`)."""
        from . import steps
        return steps.step_state(self, step_id).status

    def step_enabled(self, step_id: str) -> bool:
        from . import steps
        st = steps.STEPS[step_id]
        if not st.optional:
            return True
        return bool(self.settings.get("enabled_steps", {}).get(step_id, False))

    def set_step_enabled(self, step_id: str, enabled: bool) -> None:
        self.settings.setdefault("enabled_steps", {})[step_id] = bool(enabled)

    @property
    def allow_online(self) -> bool:
        return bool(self.settings.get("allow_online", False))

    @allow_online.setter
    def allow_online(self, value: bool) -> None:
        self.settings["allow_online"] = bool(value)

    def record_run(self, step_id: str, exit_code: int, sig: str = "") -> None:
        """Registra l'esito di un lancio (usato per `error` e per la firma delle forzanti costanti)."""
        self.settings.setdefault("runs", {})[step_id] = {"exit": int(exit_code), "time": time.time(), "sig": sig}
        self.save()


def _copy_tree(src: Path, dst: Path, skip_dirs: set[str], skip_suffix: set[str]) -> None:
    """Copia ricorsiva che preserva le date dei file (servono per lo stato `stale/done`)."""
    dst.mkdir(parents=True, exist_ok=True)
    for item in src.iterdir():
        if item.is_dir():
            if item.name in skip_dirs:
                continue
            _copy_tree(item, dst / item.name, skip_dirs, skip_suffix)
        elif item.suffix.lower() not in skip_suffix:
            shutil.copy2(item, dst / item.name)


if __name__ == "__main__":
    import tempfile
    logging.basicConfig(level=logging.INFO)
    with tempfile.TemporaryDirectory() as td:
        p = Project.create(Path(td) / "prova", "Prova", "empty")
        log.info("creato %s, passi: %s", p.folder, p.step_status("par_gen"))
