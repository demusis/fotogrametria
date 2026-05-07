"""
Utilitário centralizado para memorizar o último diretório utilizado em
QFileDialogs, persistido via QSettings entre sessões.
"""

import os
from PySide6.QtCore import QSettings


_SETTINGS_KEY = "Fotogrametria/lastDir"


def _settings() -> QSettings:
    return QSettings("POLITEC", "Fotogrametria")


def get_last_dir() -> str:
    """Retorna o último diretório utilizado, ou string vazia se inexistente."""
    s = _settings()
    d = s.value(_SETTINGS_KEY, "")
    if d and os.path.isdir(d):
        return d
    return ""


def update_last_dir(path: str) -> None:
    """Atualiza o último diretório a partir de um caminho de arquivo ou pasta.

    Se *path* for um arquivo, armazena o diretório-pai.
    Se *path* for um diretório, armazena-o diretamente.
    """
    if not path:
        return
    d = path if os.path.isdir(path) else os.path.dirname(path)
    if d:
        s = _settings()
        s.setValue(_SETTINGS_KEY, d)
