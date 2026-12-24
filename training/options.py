"""Option types and exit status shared by the command line tools."""

from __future__ import annotations

from argparse import ArgumentTypeError
import math
from pathlib import Path
import subprocess
import sys
from typing import Any, Callable


def checked(convert: Callable[[str], Any], accepts: Callable[[Any], bool], rule: str) -> Callable[[str], Any]:
    """An argparse type that also checks the value."""
    def parse(text: str) -> Any:
        value = convert(text)
        if not accepts(value):
            raise ArgumentTypeError(f"{rule} olmalı: {text}")
        return value
    parse.__name__ = convert.__name__
    return parse


def path(text: str) -> Path:
    return Path(text).expanduser().resolve()


COUNT = checked(int, lambda value: value > 0, "pozitif")
INDEX = checked(int, lambda value: value >= 0, "sıfır veya pozitif")
RATE = checked(float, lambda value: 0 < value < math.inf, "pozitif ve sonlu")
RATIO = checked(float, lambda value: 0 <= value < math.inf, "sıfır veya pozitif ve sonlu")
SHARE = checked(float, lambda value: 0 <= value <= 1, "0 ile 1 arasında")
PART = checked(float, lambda value: 0 < value < 1, "0'dan büyük, 1'den küçük")
FRACTION = checked(float, lambda value: 0 <= value < 1, "0 veya 1'den küçük pozitif")
DEVICE: dict[str, Any] = dict(choices=("auto", "cpu", "mps", "cuda"), default="auto", help="ağın çalıştığı aygıt")


def run(command: Callable[[], bool | None]) -> int:
    """Exit status of a command: 1 if it answers False, 2 with a message if it fails."""
    try:
        return 1 if command() is False else 0
    except (RuntimeError, ValueError, OverflowError, OSError, subprocess.SubprocessError) as error:
        print(f"Hata: {error}", file=sys.stderr)
        return 2
