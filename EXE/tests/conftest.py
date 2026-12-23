"""Isola le impostazioni (progetti recenti) dei test: non toccano quelle dell'utente."""
import tempfile

from PySide6 import QtCore

_d = tempfile.mkdtemp(prefix="catch_qs_")
QtCore.QSettings.setDefaultFormat(QtCore.QSettings.IniFormat)
QtCore.QSettings.setPath(QtCore.QSettings.IniFormat, QtCore.QSettings.UserScope, _d)
