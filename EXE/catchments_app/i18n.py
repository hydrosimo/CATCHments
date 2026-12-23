"""Internazionalizzazione minima: `tr()` con dizionario; l'italiano e' la lingua di default.

Le chiavi sono le stringhe italiane originali. Per aggiungere una lingua:
`register("en", {"Idrologia": "Hydrology"})` e poi `set_language("en")`.
"""
from __future__ import annotations

__all__ = ["tr", "set_language", "get_language", "register"]

_lang = "it"
_catalogs: dict[str, dict[str, str]] = {
    "it": {},
    "en": {
        "Idrologia": "Hydrology",
        "Sedimento": "Sediment",
        "Progetto": "Project",
        "Risultati": "Results",
        "Strumenti": "Tools",
        "Aiuto": "Help",
        "File": "File",
        "mancante": "missing",
        "pronto": "ready",
        "obsoleto": "stale",
        "eseguito": "done",
        "errore": "error",
    },
}


def set_language(lang: str) -> None:
    """Imposta la lingua corrente (`it` di default)."""
    global _lang
    _lang = lang if lang in _catalogs else "it"


def get_language() -> str:
    return _lang


def register(lang: str, mapping: dict[str, str]) -> None:
    """Aggiunge/aggiorna le traduzioni di una lingua."""
    _catalogs.setdefault(lang, {}).update(mapping)


def tr(text: str, **kwargs) -> str:
    """Traduce `text`; con `kwargs` applica `str.format`."""
    out = _catalogs.get(_lang, {}).get(text, text)
    if kwargs:
        try:
            out = out.format(**kwargs)
        except (KeyError, IndexError, ValueError):
            pass
    return out
