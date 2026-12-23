"""Esecuzione della catena: `PipelineRunner` lancia gli eseguibili Fortran con `cwd = run_dir`.

Segnali: `log(str, level)`, `step_started(id)`, `step_finished(id, exit_code)`, `progress(done, total)`,
`finished(ok)`. Prima di partire controlla che esistano eseguibili e input (tenendo conto di cio' che i passi
precedenti del piano produrranno) e dice chiaramente cosa manca. Se un passo fallisce la catena si ferma.
Il log completo e' in `run/catchments_run.log`.
"""
from __future__ import annotations

import logging
import re
import time
from pathlib import Path

from PySide6.QtCore import QCoreApplication, QEventLoop, QObject, QProcess, Qt, QThread, QTimer, Signal, Slot

from .. import paths
from . import steps
from .dat_io import backup_file

log = logging.getLogger(__name__)

__all__ = ["PipelineRunner", "run_sync", "preflight", "LOG_NAME"]

LOG_NAME = "catchments_run.log"
_ANSI = re.compile(r"\x1b\[[0-9;]*[A-Za-z]")

_HINTS = {
    "meteo_gen": "Controllare i file in meteo/<variabile>/input_dhm/ (una riga per intervallo) e k_db in input_dhm.dat.",
    "par_gen": "Controllare constant_mph.dat e input_dhm.dat (tipi di input) e i file in parameters/ se usati.",
    "rg": "Controllare che meteo_gen e par_gen siano stati eseguiti con gli stessi input_dhm.dat e constant_mph.dat.",
    "sf": "Controllare che rg e par_gen siano aggiornati e i parametri dell'alveo in constant_mph.dat.",
    "sf_sed": "Controllare input_sed.dat (niente '=' nei commenti, somma delle frazioni = 1) e i CSV dei fattori MUSLE.",
    "landmark": "Controllare dtm.dat e input_lm.dat (righe e colonne coerenti con la matrice).",
    "gu": "Controllare thalweg_pnt.bin e thalweg_net.bin (opzioni di salvataggio di input_lm.dat) e l'ID del canale principale.",
    "rk1_gen": "Serve internet e gu.asc; controllare input_rk1.dat.",
    "geom_gen": "Controllare il DTM ad alta risoluzione (GeoTIFF non compresso, stesso CRS) e input_geom.dat.",
    "theta_gen": "Serve internet e gu.asc; controllare data e fuso in input_theta.dat.",
    "sed_prepare": "Servono gu.asc e il DTM; per SoilGrids/WorldCover serve internet oppure la cache.",
}


def preflight(project, step_ids: list[str]) -> list[str]:
    """Problemi che impediscono il lancio dell'intero piano (lista vuota se tutto a posto).

    Un input mancante non e' un problema se e' scritto da un passo precedente del piano.
    """
    problems: list[str] = []
    produced: set[str] = set()
    for sid in step_ids:
        if sid not in steps.STEPS:
            problems.append(f"Passo sconosciuto: {sid}.")
            continue
        st = steps.STEPS[sid]
        state = steps.step_state(project, sid)
        if state.missing_exe:
            problems.append(f"Eseguibile '{paths.exe_name(st.exe)}' non trovato (cartella cercata: {paths.bin_dir()}).")
        for m in state.missing_inputs:
            if m not in produced:
                problems.append(f"{st.name_it}: manca il file di input '{m}' nella cartella di run ({project.run_dir}).")
        produced.update(st.writes)
        produced.update(st.optional_writes)
    return problems


class _PyWorker(QObject):
    """Esegue sed_prepare in un thread separato."""
    message = Signal(str, str)
    done = Signal(bool, str)

    def __init__(self, project):
        super().__init__()
        self.project = project
        self._cancel = False

    def cancel(self):
        self._cancel = True

    @Slot()
    def run(self):
        try:
            from . import sedprep
            res = sedprep.run_sed_prepare(
                self.project, allow_download=self.project.allow_online,
                log=lambda m, lvl="info": self.message.emit(m, lvl), should_cancel=lambda: self._cancel)
            self.done.emit(True, str(res.get("summary", "")))
        except Exception as exc:  # errore comprensibile all'utente
            log.exception("sed_prepare fallito")
            self.done.emit(False, str(exc))


class PipelineRunner(QObject):
    log = Signal(str, str)
    step_started = Signal(str)
    step_finished = Signal(str, int)
    progress = Signal(int, int)
    finished = Signal(bool)

    def __init__(self, parent: QObject | None = None):
        super().__init__(parent)
        self._project = None
        self._queue: list[str] = []
        self._total = 0
        self._current: str | None = None
        self._proc: QProcess | None = None
        self._thread: QThread | None = None
        self._worker: _PyWorker | None = None
        self._cancelled = False
        self._running = False
        self._logfile: Path | None = None
        self._tail: list[str] = []
        self._t0 = 0.0
        self.last_error: str = ""

    # ------------------------------------------------------------------ API
    def is_running(self) -> bool:
        return self._running

    def run(self, project, step_ids: list[str]) -> bool:
        """Avvia la catena. Ritorna False (e emette `finished(False)`) se il pre-controllo fallisce."""
        if self._running:
            self._emit("Una catena e' gia' in esecuzione.", "error")
            return False
        self._project = project
        self._queue = list(step_ids)
        self._total = len(self._queue)
        self._cancelled = False
        self.last_error = ""
        project.run_dir.mkdir(parents=True, exist_ok=True)
        self._logfile = project.run_dir / LOG_NAME
        self._append_file(f"\n===== {time.strftime('%Y-%m-%d %H:%M:%S')} catena: {', '.join(step_ids) or '(vuota)'} =====\n")
        problems = preflight(project, self._queue)
        if problems:
            for p in problems:
                self._emit(p, "error")
            self.last_error = "\n".join(problems)
            self._emit("Catena non avviata: correggere i problemi sopra.", "error")
            self.finished.emit(False)
            return False
        self._running = True
        self.progress.emit(0, self._total)
        QTimer.singleShot(0, self._next)
        return True

    def cancel(self) -> None:
        """Annulla il passo in corso e svuota la coda."""
        if not self._running:
            return
        self._cancelled = True
        self._queue.clear()
        self._emit("Annullamento richiesto dall'utente.", "warning")
        if self._proc is not None and self._proc.state() != QProcess.NotRunning:
            self._proc.kill()
        if self._worker is not None:
            self._worker.cancel()

    # ------------------------------------------------------------------ interni
    def _emit(self, text: str, level: str = "info") -> None:
        self.log.emit(text, level)
        self._append_file(f"[{level}] {text}\n")

    def _append_file(self, text: str) -> None:
        if self._logfile is None:
            return
        try:
            with open(self._logfile, "a", encoding="utf-8", errors="replace") as f:
                f.write(text)
        except OSError:
            pass

    def _finish(self, ok: bool) -> None:
        self._running = False
        self._current = None
        self._emit("Catena completata." if ok else "Catena interrotta.", "info" if ok else "error")
        self.finished.emit(ok)

    def _next(self) -> None:
        if not self._queue:
            self._finish(not self._cancelled)
            return
        sid = self._queue.pop(0)
        st = steps.STEPS[sid]
        self._current = sid
        self._tail = []
        self._t0 = time.time()
        self.step_started.emit(sid)
        self._emit(f"--- {st.name_it} ---", "info")
        if st.python:
            self._start_python(sid)
        else:
            self._start_process(sid)

    def _start_process(self, sid: str) -> None:
        st = steps.STEPS[sid]
        exe = paths.exe_path(st.exe)
        if exe is None:
            self._fail(sid, -1, f"Eseguibile '{paths.exe_name(st.exe)}' non trovato in {paths.bin_dir()}.")
            return
        if st.optional:  # rk1_gen/geom_gen/theta_gen riscrivono constant_mph.dat: backup dell'originale
            bak = backup_file(self._project.run_file("constant_mph.dat"))
            if bak:
                self._emit(f"Copia di sicurezza: {bak.name}", "info")
        proc = QProcess(self)
        self._proc = proc
        proc.setProgram(str(exe))
        proc.setWorkingDirectory(str(self._project.run_dir))
        proc.readyReadStandardOutput.connect(lambda: self._read(proc, "info"))
        proc.readyReadStandardError.connect(lambda: self._read(proc, "error"))
        proc.errorOccurred.connect(lambda err, p=proc: self._proc_error(sid, p, err))
        proc.finished.connect(lambda code, status, p=proc: self._proc_finished(sid, p, code, status))
        self._emit(f"Lancio {exe.name} in {self._project.run_dir}", "info")
        proc.start()

    def _read(self, proc: QProcess, level: str) -> None:
        data = proc.readAllStandardError() if level == "error" else proc.readAllStandardOutput()
        text = bytes(data).decode("utf-8", errors="replace")
        for line in text.replace("\r", "\n").split("\n"):
            line = _ANSI.sub("", line).rstrip()
            if not line.strip():
                continue
            self._tail.append(line)
            del self._tail[:-15]
            self._emit(line, level)

    def _proc_error(self, sid: str, proc: QProcess, err) -> None:
        if err == QProcess.FailedToStart:
            self._fail(sid, -1, f"Impossibile avviare {proc.program()}: {proc.errorString()}")

    def _proc_finished(self, sid: str, proc: QProcess, code: int, status) -> None:
        if self._proc is not proc or self._current != sid:
            return
        self._read(proc, "info")
        self._read(proc, "error")
        self._proc = None
        if self._cancelled:
            self.step_finished.emit(sid, -2)
            self._finish(False)
            return
        if status == QProcess.CrashExit:
            self._fail(sid, code if code else -1, "Il programma e' terminato in modo anomalo (crash).")
            return
        if code != 0:
            self._fail(sid, code, f"Il programma ha restituito il codice {code}.")
            return
        self._check_outputs_and_go(sid, code)

    def _check_outputs_and_go(self, sid: str, code: int) -> None:
        st = steps.STEPS[sid]
        stale = []
        for w in st.writes:
            p = self._project.run_file(w)
            if not p.is_file() or p.stat().st_mtime < self._t0 - steps.STALE_TOLERANCE_S:
                stale.append(w)
        if stale:  # i programmi Fortran con `stop "messaggio"` escono con codice 0
            self._fail(sid, code, "Il programma e' terminato senza produrre: " + ", ".join(stale) + ".")
            return
        sig = steps.step_sig(self._project, sid)
        self._project.record_run(sid, 0, sig)
        self.step_finished.emit(sid, 0)
        self.progress.emit(self._total - len(self._queue), self._total)
        QTimer.singleShot(0, self._next)

    def _fail(self, sid: str, code: int, why: str) -> None:
        st = steps.STEPS[sid]
        msg = f"Passo '{st.name_it}' fallito. {why}"
        hint = _HINTS.get(sid)
        if hint:
            msg += " " + hint
        if self._tail:
            msg += " Ultime righe del programma: " + " | ".join(self._tail[-5:])
        self.last_error = msg
        self._emit(msg, "error")
        try:
            self._project.record_run(sid, code if code else -1)
        except OSError:
            pass
        self.step_finished.emit(sid, code if code else -1)
        self._queue.clear()
        self._finish(False)

    # ------------------------------------------------------------------ passo in Python (sed_prepare)
    def _start_python(self, sid: str) -> None:
        self._thread = QThread(self)
        self._worker = _PyWorker(self._project)
        self._worker.moveToThread(self._thread)
        self._thread.started.connect(self._worker.run)
        self._worker.message.connect(self._emit, Qt.QueuedConnection)
        self._worker.done.connect(self._py_done, Qt.QueuedConnection)   # eseguito nel thread principale
        self._thread.start()

    @Slot(bool, str)
    def _py_done(self, ok: bool, msg: str) -> None:
        sid = self._current or ""
        if self._thread is not None:
            self._thread.quit()
            self._thread.wait(5000)
        self._thread = None
        self._worker = None
        if self._cancelled:
            self.step_finished.emit(sid, -2)
            self._finish(False)
            return
        if not ok:
            self._fail(sid, 1, msg)
            return
        if msg:
            self._emit(msg, "info")
        self._project.record_run(sid, 0)
        self.step_finished.emit(sid, 0)
        self.progress.emit(self._total - len(self._queue), self._total)
        QTimer.singleShot(0, self._next)


def run_sync(project, step_ids: list[str], timeout_s: float = 600.0, on_log=None) -> tuple[bool, list[tuple[str, str]]]:
    """Esegue la catena e attende la fine (per test e script). Ritorna (ok, righe di log)."""
    app = QCoreApplication.instance() or QCoreApplication([])
    runner = PipelineRunner()
    lines: list[tuple[str, str]] = []
    result = {"ok": False}
    loop = QEventLoop()

    def _log(text, level):
        lines.append((text, level))
        if on_log:
            on_log(text, level)

    def _fin(ok):
        result["ok"] = ok
        loop.quit()

    runner.log.connect(_log)
    runner.finished.connect(_fin)
    QTimer.singleShot(int(timeout_s * 1000), lambda: (runner.cancel(), loop.quit()))
    if runner.run(project, step_ids):
        loop.exec()
    return result["ok"], lines


if __name__ == "__main__":
    import sys
    from .project import Project
    logging.basicConfig(level=logging.INFO)
    pr = Project.open(sys.argv[1])
    ids = sys.argv[2:] or steps.plan_hydrology(pr)
    ok, _ = run_sync(pr, ids, on_log=lambda t, l: log.info("[%s] %s", l, t))
    sys.exit(0 if ok else 1)
