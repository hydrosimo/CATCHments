"""Lettura/scrittura dei file di input `chiave = valore` preservando commenti, ordine e allineamento.

Il valore e' dopo l'ULTIMO `=` della riga (come `get_txt` e `read_sed.m`). I commenti iniziano con `!` o `#`
(anche in coda alla riga, preceduti da uno spazio); le righe di soli trattini sono separatori.
Attenzione: i programmi Fortran leggono questi file per posizione/`=`: i commenti non devono contenere `=`.
"""
from __future__ import annotations

import logging
import re
import shutil
from dataclasses import dataclass
from pathlib import Path

log = logging.getLogger(__name__)

__all__ = ["Item", "DatFile", "read_dat", "backup_file", "parse_float", "fmt_value", "norm_label"]

_INLINE_COMMENT = re.compile(r"\s[!#]")


def norm_label(s: str) -> str:
    """Etichetta normalizzata: minuscola, spazi collassati."""
    return " ".join(s.lower().split())


def parse_float(text: str) -> float:
    """Converte numeri anche in formato Fortran (`1.0D-3`, `3.6E06`)."""
    t = text.strip().split()[0] if text.strip() else ""
    return float(t.replace("D", "E").replace("d", "e"))


def fmt_value(v) -> str:
    """Formatta un valore per la scrittura in un file `.dat`."""
    if isinstance(v, bool):
        return "1" if v else "0"
    if isinstance(v, int):
        return str(v)
    if isinstance(v, float):
        return repr(float(v)) if abs(v) < 1e15 and (v == 0 or abs(v) >= 1e-4) else f"{v:.10E}"
    if isinstance(v, (list, tuple)):
        return " ".join(fmt_value(x) for x in v)
    return str(v)


def backup_file(path: Path) -> Path | None:
    """Copia `path` in `path.bak` se esiste e se non c'e' gia' un `.bak`.

    Il primo `.bak` custodisce il file originale dell'utente e non viene mai sovrascritto;
    ai salvataggi successivi la copia precedente resta in `.bak`. Ritorna il percorso del backup.
    """
    path = Path(path)
    if not path.is_file():
        return None
    bak = path.with_name(path.name + ".bak")
    if bak.exists():
        return bak
    shutil.copy2(path, bak)
    return bak


@dataclass
class Item:
    label: str
    value: str
    line: int
    section: str = ""
    comment: str = ""


def _is_comment(stripped: str) -> bool:
    return stripped.startswith("!") or stripped.startswith("#")


def _is_dashes(stripped: str) -> bool:
    return len(stripped) >= 3 and set(stripped) <= {"-", "=", " "} and "-" in stripped


class DatFile:
    """File `.dat` in memoria; `lines` conserva le righe originali (senza terminatore)."""

    def __init__(self, path: Path | str | None = None, lines: list[str] | None = None,
                 encoding: str = "utf-8", newline: str = "\n", bom: bool = False,
                 final_nl: bool = True):
        self.path = Path(path) if path is not None else None
        self.lines: list[str] = lines if lines is not None else []
        self.encoding = encoding
        self.newline = newline
        self.bom = bom
        self.final_nl = final_nl
        self._items: list[Item] | None = None

    # ----------------------------------------------------------------- parsing
    @classmethod
    def from_text(cls, text: str, path: Path | str | None = None) -> "DatFile":
        newline = "\r\n" if "\r\n" in text else "\n"
        return cls(path, text.splitlines(), newline=newline)

    def text(self) -> str:
        return self.newline.join(self.lines) + (self.newline if self.lines and self.final_nl else "")

    def _parse(self) -> list[Item]:
        items: list[Item] = []
        section = ""
        after_dashes = False
        for i, raw in enumerate(self.lines):
            s = raw.strip()
            if not s:
                continue
            if _is_dashes(s):
                after_dashes = True
                continue
            if _is_comment(s):
                body = s.lstrip("!#").strip()
                m = re.match(r"^-+\s*(.*?)\s*-*$", body)
                if m and body.startswith("-") and m.group(1):
                    section = m.group(1)
                elif after_dashes and body:
                    section = body
                after_dashes = False
                continue
            after_dashes = False
            eq = raw.rfind("=")
            if eq < 0:
                continue
            label = raw[:eq].strip()
            rest = raw[eq + 1:]
            comment = ""
            m = _INLINE_COMMENT.search(rest)
            if m:
                comment = rest[m.start():].strip()
                rest = rest[:m.start()]
            items.append(Item(label, rest.strip(), i, section, comment))
        return items

    def items(self) -> list[Item]:
        """Elenco delle righe di dato."""
        if self._items is None:
            self._items = self._parse()
        return list(self._items)

    def _find(self, prefix: str, nth: int = 0) -> Item | None:
        p = norm_label(prefix)
        n = 0
        for it in self.items():
            if norm_label(it.label).startswith(p):
                if n == nth:
                    return it
                n += 1
        return None

    def has(self, label_prefix: str) -> bool:
        return self._find(label_prefix) is not None

    def get(self, label_prefix: str, default=None) -> str | None:
        """Valore (testo) della prima riga la cui etichetta inizia con il prefisso."""
        it = self._find(label_prefix)
        return it.value if it is not None else default

    def get_float(self, prefix: str, default=None):
        v = self.get(prefix)
        if v is None or not v.strip():
            return default
        try:
            return parse_float(v)
        except ValueError:
            return default

    def get_int(self, prefix: str, default=None):
        v = self.get(prefix)
        if v is None or not v.strip():
            return default
        try:
            return int(round(parse_float(v)))
        except ValueError:
            return default

    def get_floats(self, prefix: str, default=None):
        """Lista di numeri separati da spazi (es. `d_c = 0.00002 0.0005 0.02`)."""
        v = self.get(prefix)
        if v is None:
            return default
        try:
            return [parse_float(t) for t in v.split()]
        except ValueError:
            return default

    # ----------------------------------------------------------------- modifica
    def set(self, label_prefix: str, value, nth: int = 0) -> bool:
        """Cambia solo il valore; etichetta, allineamento e commento in coda restano. False se non trovata."""
        it = self._find(label_prefix, nth)
        if it is None:
            return False
        raw = self.lines[it.line]
        eq = raw.rfind("=")
        rest = raw[eq + 1:]
        m = _INLINE_COMMENT.search(rest)
        tail = rest[m.start():] if m else ""
        body = rest[:m.start()] if m else rest
        gap = len(body) - len(body.lstrip())
        new = fmt_value(value)
        trailing = ""
        if tail:
            pad = len(body) - len(body.rstrip()) + 1
            trailing = " " * pad + tail.lstrip()
        self.lines[it.line] = raw[:eq + 1] + " " * max(gap, 1) + new + trailing
        self._items = None
        return True

    def append(self, label: str, value, comment: str = "") -> None:
        """Aggiunge una riga `label = value` in fondo."""
        line = f"{label} = {fmt_value(value)}"
        if comment:
            line += f"   ! {comment}"
        self.lines.append(line)
        self._items = None

    # ----------------------------------------------------------------- scrittura
    def save(self, path: Path | str | None = None, backup: bool = True) -> bool:
        """Salva (con `.bak` del file esistente se `backup`). Ritorna False se il contenuto e' invariato."""
        target = Path(path) if path is not None else self.path
        if target is None:
            raise ValueError("Nessun percorso di destinazione per il salvataggio.")
        data = self.text().encode(self.encoding, errors="replace")
        if self.bom:
            data = b"\xef\xbb\xbf" + data
        if target.is_file():
            if target.read_bytes() == data:
                return False
            if backup:
                backup_file(target)
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(data)
        if self.path is None:
            self.path = target
        return True


def read_dat(path: Path | str) -> DatFile:
    """Legge un file `.dat` (UTF-8 o, in alternativa, cp1252; mai eccezioni di codifica)."""
    p = Path(path)
    raw = p.read_bytes()
    bom = raw.startswith(b"\xef\xbb\xbf")
    if bom:
        raw = raw[3:]
    enc = "utf-8"
    try:
        text = raw.decode("utf-8")
    except UnicodeDecodeError:
        enc = "cp1252"
        try:
            text = raw.decode("cp1252")
        except UnicodeDecodeError:
            text = raw.decode("utf-8", errors="replace")
            enc = "utf-8"
    newline = "\r\n" if "\r\n" in text else "\n"
    return DatFile(p, text.splitlines(), encoding=enc, newline=newline, bom=bom,
                   final_nl=text.endswith("\n") or not text)


if __name__ == "__main__":
    import sys
    logging.basicConfig(level=logging.INFO)
    for it in read_dat(sys.argv[1]).items():
        log.info("%s | %s | %s", it.section, it.label, it.value)
