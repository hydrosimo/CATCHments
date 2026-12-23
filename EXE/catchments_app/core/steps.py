"""La catena di calcolo: passi, stato (missing/ready/stale/done/error) e piani di lancio.

Lo stato si basa sul confronto delle date dei file nella cartella di run, secondo la tabella di rilancio
(§6 di SCHEMA_CODICE.txt):

    dati meteo ............................ meteo_gen, par_gen, rg, sf / sf_sed
    data dell'evento ...................... theta_gen, par_gen, rg, sf / sf_sed
    parametri del suolo ................... par_gen, rg, sf / sf_sed
    parametri degli alvei ................. par_gen, sf / sf_sed
    solo input_sed.dat o fattori MUSLE .... sf_sed

Affinamenti: `constant_mph.dat` fa invecchiare `meteo_gen` solo se cambiano i valori meteo costanti (firma del
contenuto salvata al lancio); `rk1_gen`/`geom_gen`/`theta_gen` riscrivono `constant_mph.dat`, che quindi non li
invecchia.
"""
from __future__ import annotations

import hashlib
import logging
import os
from dataclasses import dataclass, field
from pathlib import Path

from .. import paths
from . import schemas
from .dat_io import read_dat

log = logging.getLogger(__name__)

__all__ = [
    "Step", "StepState", "STEPS", "GROUPS", "step_state", "all_states", "plan_hydrology", "plan_sediment",
    "explain_plan", "step_needs_online", "check_ready_to_run", "meteo_sig", "step_sig", "gu_sig", "STALE_TOLERANCE_S",
    "SED_FACTOR_FILES", "hydrology_up_to_date",
]

STALE_TOLERANCE_S = 2.0   # differenza di date sotto cui due file sono considerati contemporanei

GMU_FILES = ("node.bin", "link.bin", "thalweg_pnt.bin", "thalweg_pnt_gu.bin")
SED_FACTOR_FILES = ("sed_par_node.csv", "sed_par_link.csv")


@dataclass(frozen=True)
class Step:
    id: str
    name_it: str
    exe: str | None                 # nome dell'eseguibile (None per i passi in Python)
    group: str                      # prep | hydro | sed
    reads: tuple[str, ...]          # input obbligatori (relativi a run/)
    writes: tuple[str, ...]         # output che provano l'esecuzione
    deps: tuple[str, ...] = ()      # passi a monte (propagano lo stato `stale`)
    optional_reads: tuple[str, ...] = ()   # influenzano lo stato ma non sono obbligatori
    ignore_in_stale: tuple[str, ...] = ()  # file letti ma anche riscritti dal passo
    optional_writes: tuple[str, ...] = ()
    online: bool = False
    optional: bool = False          # abilitato dall'utente (settings["enabled_steps"])
    python: bool = False
    desc_it: str = ""


GROUPS = {"prep": "Preparazione", "hydro": "Idrologia", "sed": "Sedimento"}

STEPS: dict[str, Step] = {s.id: s for s in (
    Step("landmark", "LANDMARK: reticolo dai DTM", "landmark", "prep",
         ("dtm.dat", "input_lm.dat"), ("thalweg_pnt.bin", "thalweg_net.bin"),
         desc_it="Estrae talweg e creste dal DTM."),
    Step("gu", "GU: nodi, link e versanti", "gu", "prep",
         ("thalweg_pnt.bin", "input_dhm.dat"), ("node.bin", "link.bin", "thalweg_pnt_gu.bin"),
         deps=("landmark",), ignore_in_stale=("input_dhm.dat",), optional_reads=("thalweg_net.bin",), optional_writes=("gu.asc",),
         desc_it="Divide il bacino in nodi, link e versanti."),
    Step("meteo_gen", "meteo_gen: forzanti su nodi e link", "meteo_gen", "hydro",
         ("input_dhm.dat", "constant_mph.dat") + GMU_FILES, ("node_met.bin", "link_met.bin"),
         ignore_in_stale=("constant_mph.dat",), desc_it="Porta i dati meteo su ogni nodo e link."),
    Step("rk1_gen", "rk1_gen: conducibilita' idraulica (SoilGrids)", "rk1_gen", "hydro",
         ("input_rk1.dat", "gu.asc", "constant_mph.dat"), ("rk1_ini.dat",),
         ignore_in_stale=("constant_mph.dat",), online=True, optional=True,
         desc_it="Stima rK_1 dalla tessitura del suolo e aggiorna constant_mph.dat."),
    Step("geom_gen", "geom_gen: geometria degli alvei", "geom_gen", "hydro",
         ("input_geom.dat", "input_dhm.dat", "constant_mph.dat", "thalweg_pnt.bin", "node.bin", "link.bin"),
         ("geom_ini.dat",), ignore_in_stale=("constant_mph.dat",), online=True, optional=True,
         desc_it="Stima W_R0_sn_c e P_R0_sn_c (e rkS_sf_c) dalle sezioni del DTM ad alta risoluzione."),
    Step("theta_gen", "theta_gen: umidita' iniziale (ERA5-Land)", "theta_gen", "hydro",
         ("input_theta.dat", "gu.asc", "constant_mph.dat"), ("theta_ini.dat",),
         ignore_in_stale=("constant_mph.dat",), online=True, optional=True,
         desc_it="Stima rk_theta_up e rk_theta_low alla data dell'evento."),
    Step("par_gen", "par_gen: parametri su nodi e link", "par_gen", "hydro",
         ("input_dhm.dat", "constant_mph.dat") + GMU_FILES,
         ("node_par.bin", "link_par.bin", "node_flow_par.bin", "link_flow_par.bin"),
         deps=("rk1_gen", "geom_gen", "theta_gen"), desc_it="Assegna i parametri a ogni nodo e link."),
    Step("rg", "rg: bilancio idrologico dei versanti", "rg", "hydro",
         ("input_dhm.dat", "node_met.bin", "link_met.bin", "node_par.bin", "link_par.bin") + GMU_FILES,
         ("node_runoff.bin", "link_runoff.bin"), deps=("meteo_gen", "par_gen"),
         desc_it="Pioggia -> deflusso superficiale e sotterraneo di ogni versante."),
    Step("sf", "sf: propagazione nel reticolo", "sf", "hydro",
         ("input_dhm.dat", "node_runoff.bin", "link_runoff.bin", "node_flow_par.bin", "link_flow_par.bin") + GMU_FILES,
         ("node_flow.bin", "link_flow.bin", "node_iuh.bin", "link_iuh.bin"), deps=("rg",),
         desc_it="Propaga il deflusso nel reticolo (Muskingum-Cunge)."),
    Step("sed_prepare", "sed_prepare: fattori MUSLE (K, LS, C)", None, "sed",
         ("gu.asc",), SED_FACTOR_FILES, online=True, python=True,
         optional_reads=("link_valori.csv", "node_valori.csv", "dtm.asc", "dtm.dat"),
         desc_it="Fattori K, LS, C per ogni nodo e link da SoilGrids, WorldCover e DTM."),
    Step("sf_sed", "sf_sed: portate e trasporto solido", "sf_sed", "sed",
         ("input_dhm.dat", "input_sed.dat", "node_runoff.bin", "link_runoff.bin", "node_flow_par.bin",
          "link_flow_par.bin") + GMU_FILES,
         ("node_sed.bin", "link_sed.bin", "sed_link_summary.csv", "sed_node_summary.csv"),
         deps=("rg",), optional_reads=SED_FACTOR_FILES,
         desc_it="Come sf, piu' produzione (MUSLE) e trasporto di sedimento."),
)}

HYDRO_CHAIN = ("meteo_gen", "rk1_gen", "geom_gen", "theta_gen", "par_gen", "rg", "sf")


@dataclass
class StepState:
    step_id: str
    status: str                                   # missing | ready | stale | done | error
    missing_inputs: list[str] = field(default_factory=list)
    missing_exe: bool = False
    reasons: list[str] = field(default_factory=list)

    def problems(self) -> list[str]:
        """Messaggi in italiano su cio' che impedisce il lancio."""
        st = STEPS[self.step_id]
        out = []
        if self.missing_exe:
            out.append(f"Eseguibile '{paths.exe_name(st.exe)}' non trovato in {paths.bin_dir()}.")
        for m in self.missing_inputs:
            out.append(f"Manca il file di input '{m}' nella cartella di run.")
        return out


# ----------------------------------------------------------------------------- file dinamici
def _input_types(project) -> dict[str, int]:
    p = project.run_file("input_dhm.dat")
    if not p.is_file():
        return {}
    d = read_dat(p)
    out = {}
    for v in schemas.METEO_VARS:
        out[v[0]] = d.get_int(v[1], 1)
    for row in schemas.RG_PARAMS + schemas.SF_PARAMS:
        out[row[0]] = d.get_int(row[0] + " input type", 1)
    out["_k_db"] = d.get_int("Total number of intervals (k_db)", 0)
    return out


def _series_files(base: str, name: str, t: int, k_db: int) -> list[str]:
    """File richiesti per una variabile di tipo t (2 raster, 3 serie, 4 raster per intervallo)."""
    if t == 3:
        return [f"{base}/{name}/{'input_dhm/' if base == 'meteo' else ''}{name}.dat"]
    pre = f"{base}/{name}/{'input_dhm/' if base == 'meteo' else ''}"
    if t == 2:
        return [f"{pre}i_basin_{name}.asc", f"{pre}{name}.asc"]
    if t == 4:
        return [f"{pre}i_basin_{name}.asc", f"{pre}{name}_1.asc"]
    return []


def meteo_required_files(project) -> list[str]:
    """File meteo richiesti da `input_dhm.dat` (relativi a run/, con `/`)."""
    types = _input_types(project)
    out: list[str] = []
    for v in schemas.METEO_VARS:
        out += _series_files("meteo", v[0], types.get(v[0], 1), types.get("_k_db", 0))
    return out


def param_required_files(project) -> list[str]:
    """File `parameters/...` richiesti dai parametri non uniformi/non stazionari."""
    types = _input_types(project)
    out: list[str] = []
    for row in schemas.RG_PARAMS + schemas.SF_PARAMS:
        name = row[0].split(" (")[0]
        out += _series_files("parameters", name, types.get(row[0], 1), types.get("_k_db", 0))
    return out


def meteo_sig(project) -> str:
    """Firma dei valori meteo costanti di constant_mph.dat (serve a `meteo_gen`)."""
    p = project.run_file("constant_mph.dat")
    if not p.is_file():
        return ""
    d = read_dat(p)
    txt = "|".join(f"{v[3]}={d.get(v[3], '')}" for v in schemas.METEO_VARS)
    return hashlib.sha1(txt.encode()).hexdigest()[:16]


_SIG_MSG = {
    "meteo_gen": "Sono cambiati i valori meteo costanti in constant_mph.dat.",
    "gu": "Sono cambiati griglia o sezione di chiusura in input_dhm.dat.",
}


def gu_sig(project) -> str:
    """Firma della parte di input_dhm.dat letta da GU (griglia e chiusura): le altre righe non lo invecchiano."""
    p = project.run_file("input_dhm.dat")
    if not p.is_file():
        return ""
    d = read_dat(p)
    labels = [x.key_prefix for x in schemas.all_params("input_dhm.dat")[:10]]
    txt = "|".join(f"{k}={d.get(k, d.get(schemas.RS_Y_LABELS[1], '') if k == schemas.RS_Y_LABELS[0] else '')}"
                   for k in labels)
    return hashlib.sha1(txt.encode()).hexdigest()[:16]


def step_sig(project, step_id: str) -> str:
    """Firma del contenuto rilevante di un file condiviso (vuota se il passo non ne usa)."""
    if step_id == "meteo_gen":
        return meteo_sig(project)
    if step_id == "gu":
        return gu_sig(project)
    return ""


def _dtm_for_sedprep(project) -> list[str]:
    return [n for n in ("dtm.asc", "dtm.dat") if project.run_file(n).is_file()]


def _resolve_reads(project, st: Step) -> tuple[list[str], list[str]]:
    """(obbligatori, opzionali) per il passo, includendo i file dipendenti dalle opzioni."""
    req = list(st.reads)
    opt = list(st.optional_reads)
    if st.id == "meteo_gen":
        req += meteo_required_files(project)
    elif st.id == "par_gen":
        req += param_required_files(project)
    elif st.id == "geom_gen":
        p = project.run_file("input_geom.dat")
        if p.is_file():
            name = read_dat(p).get("File DTM ad alta risoluzione")
            if name:
                req.append(name)
    elif st.id == "sed_prepare":
        if not _dtm_for_sedprep(project):
            req.append("dtm.asc")
    return req, opt


def _abs(project, rel: str) -> Path:
    p = Path(rel)
    return p if p.is_absolute() else project.run_dir / rel


def _mtime(p: Path) -> float | None:
    try:
        return p.stat().st_mtime
    except OSError:
        return None


# ----------------------------------------------------------------------------- stato
def step_state(project, step_id: str, _cache: dict | None = None) -> StepState:
    """Stato di un passo. `_cache` evita di ricalcolare i passi a monte quando si valutano tutti."""
    if _cache is None:
        _cache = {}
    if step_id in _cache:
        return _cache[step_id]
    st = STEPS[step_id]
    req, opt = _resolve_reads(project, st)
    missing = [r for r in req if not _abs(project, r).exists()]
    exe_missing = bool(st.exe) and paths.exe_path(st.exe) is None
    out_m = [_mtime(project.run_file(w)) for w in st.writes]
    have = [m for m in out_m if m is not None]
    state = StepState(step_id, "missing", missing, exe_missing)

    rec = project.settings.get("runs", {}).get(step_id)
    if len(have) < len(st.writes):
        # nessun output (o parziale): non eseguito
        if rec and rec.get("exit", 0) != 0:
            state.status = "error"
            state.reasons.append(f"L'ultimo lancio e' terminato con errore (codice {rec['exit']}).")
        elif missing or exe_missing:
            state.status = "missing"
        else:
            state.status = "ready"
        if have:
            state.reasons.append("Output incompleti: il passo va rilanciato.")
        _cache[step_id] = state
        return state

    oldest_out = min(have)
    ignore = set(st.ignore_in_stale)
    sig_changed = False
    if rec and rec.get("sig") and rec["sig"] != step_sig(project, step_id):
        sig_changed = True
        state.reasons.append(_SIG_MSG.get(step_id, "Sono cambiati gli input rilevanti."))
    newer = []
    for r in list(req) + list(opt):
        if r in ignore:
            continue
        m = _mtime(_abs(project, r))
        if m is not None and m > oldest_out + STALE_TOLERANCE_S:
            newer.append(r)
    if newer:
        state.reasons.append("Input piu' recenti degli output: " + ", ".join(newer) + ".")
    for d in st.deps:
        if d in STEPS and (not STEPS[d].optional or project.step_enabled(d)):
            ds = step_state(project, d, _cache)
            if ds.status in ("stale", "error"):
                state.reasons.append(f"Il passo a monte '{d}' e' obsoleto.")
    if rec and rec.get("exit", 0) != 0 and rec.get("time", 0) > oldest_out:
        state.status = "error"
        state.reasons.insert(0, f"L'ultimo lancio e' terminato con errore (codice {rec['exit']}).")
    elif newer or sig_changed or state.reasons:
        state.status = "stale"
    else:
        state.status = "done"
    _cache[step_id] = state
    return state


def all_states(project) -> dict[str, StepState]:
    cache: dict = {}
    return {sid: step_state(project, sid, cache) for sid in STEPS}


def step_needs_online(project, step_id: str) -> bool:
    """True se il passo, con le impostazioni attuali, richiede internet."""
    st = STEPS[step_id]
    if not st.online:
        return False
    if step_id == "geom_gen":
        p = project.run_file("input_geom.dat")
        if p.is_file():
            return read_dat(p).get_int("Scabrezza da copertura del suolo", 0) == 1
        return False
    if step_id == "sed_prepare":
        from . import sedprep
        return not sedprep.cache_ready(project)
    return True


def check_ready_to_run(project, step_id: str) -> list[str]:
    """Elenco di problemi (italiano) che impediscono di lanciare il passo; vuoto se si puo' lanciare."""
    return step_state(project, step_id).problems()


# ----------------------------------------------------------------------------- piani
def _chain_enabled(project, chain) -> list[str]:
    return [s for s in chain if project.step_enabled(s)]


def _select(project, chain, force, allow_online, notes) -> list[str]:
    cache: dict = {}
    plan: list[str] = []
    for sid in chain:
        stt = step_state(project, sid, cache)
        st = STEPS[sid]
        need = force or stt.status != "done"
        # propagazione: se un passo a monte e' nel piano, questo va rilanciato
        if not need and any(d in plan for d in st.deps):
            need = True
            stt.reasons.append("Un passo a monte viene rilanciato.")
        if not need:
            continue
        if step_needs_online(project, sid) and not allow_online:
            notes.append(f"{sid}: richiede internet ma l'accesso online non e' consentito; passo saltato.")
            continue
        plan.append(sid)
    return plan


def plan_hydrology(project, force: bool = False, allow_online: bool | None = None,
                   notes: list[str] | None = None) -> list[str]:
    """Passi da lanciare per aggiornare l'idrologia, in ordine.

    meteo_gen, [rk1_gen, geom_gen, theta_gen se abilitati], par_gen, rg, sf: solo quelli non `done`
    (o tutti con `force`), piu' quelli a valle di un passo rilanciato. I passi che richiedono internet
    sono inclusi solo se `allow_online` (default: impostazione del progetto).
    """
    notes = notes if notes is not None else []
    allow = project.allow_online if allow_online is None else allow_online
    return _select(project, _chain_enabled(project, HYDRO_CHAIN), force, allow, notes)


def hydrology_up_to_date(project) -> bool:
    """True se non serve rilanciare nulla fino a `rg` (le portate di `sf_sed` bastano alla parte sedimento)."""
    chain = _chain_enabled(project, HYDRO_CHAIN[:-1])
    return not _select(project, chain, False, True, [])


def plan_sediment(project, force: bool = False, allow_online: bool | None = None, refresh_factors: bool | None = None,
                  notes: list[str] | None = None) -> list[str]:
    """Passi da lanciare per il sedimento: idrologia se obsoleta (fino a `rg`), `sed_prepare` se mancano i
    fattori MUSLE (e si puo'), `sf_sed`. `sf` non serve: `sf_sed` riscrive le stesse portate."""
    notes = notes if notes is not None else []
    allow = project.allow_online if allow_online is None else allow_online
    refresh = project.settings.get("sed", {}).get("refresh_factors", False) if refresh_factors is None else refresh_factors
    plan = _select(project, _chain_enabled(project, HYDRO_CHAIN[:-1]), force, allow, notes)
    # fattori MUSLE
    missing_factors = [f for f in SED_FACTOR_FILES if not project.run_file(f).is_file()]
    if missing_factors or refresh or force:
        ss = step_state(project, "sed_prepare")
        if ss.missing_inputs:
            if missing_factors:
                notes.append("sed_prepare saltato (manca " + ", ".join(ss.missing_inputs)
                             + "): sf_sed usera' i fattori uniformi di input_sed.dat.")
        elif step_needs_online(project, "sed_prepare") and not allow:
            notes.append("sed_prepare richiede dati da internet (non in cache) ma l'accesso online non e' "
                         "consentito: sf_sed usera' i fattori uniformi di input_sed.dat.")
        else:
            plan.append("sed_prepare")
    # sf_sed
    cache: dict = {}
    ssed = step_state(project, "sf_sed", cache)
    if force or ssed.status != "done" or any(s in plan for s in ("meteo_gen", "rk1_gen", "geom_gen", "theta_gen",
                                                                  "par_gen", "rg", "sed_prepare")):
        plan.append("sf_sed")
    return plan


def explain_plan(project, ids: list[str]) -> list[str]:
    """Una riga in italiano per ogni passo del piano: perche' va lanciato."""
    cache: dict = {}
    out = []
    for sid in ids:
        s = step_state(project, sid, cache)
        why = {"ready": "non ancora eseguito", "missing": "mancano input o eseguibile",
               "stale": "obsoleto", "error": "ultimo lancio fallito", "done": "aggiornato (rilancio richiesto)"}[s.status]
        detail = " ".join(s.reasons)
        out.append(f"{STEPS[sid].name_it}: {why}." + (f" {detail}" if detail else ""))
    return out


if __name__ == "__main__":
    import sys
    from .project import Project
    logging.basicConfig(level=logging.INFO)
    pr = Project.open(sys.argv[1])
    for sid, s in all_states(pr).items():
        log.info("%-12s %s %s", sid, s.status, s.reasons)
