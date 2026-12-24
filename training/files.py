"""Atomic writes, file identities and checked commands shared by the training tools."""

from __future__ import annotations

from contextlib import contextmanager
import fcntl
import hashlib
import json
from pathlib import Path
import subprocess
from typing import Any, Iterator, Sequence
import uuid

import numpy as np


@contextmanager
def atomic_path(path: Path) -> Iterator[Path]:
    """A temporary path beside `path` that takes its place when the block succeeds."""
    path.parent.mkdir(parents=True, exist_ok=True)
    temporary = path.with_name(f".{path.name}.{uuid.uuid4().hex}.tmp")
    try:
        yield temporary
        temporary.replace(path)
    finally:
        temporary.unlink(missing_ok=True)


def atomic_bytes(path: Path, value: bytes) -> None:
    with atomic_path(path) as temporary:
        temporary.write_bytes(value)


def atomic_text(path: Path, value: str) -> None:
    atomic_bytes(path, value.encode("utf-8"))


def atomic_json(path: Path, value: Any) -> None:
    atomic_text(path, json.dumps(value, indent=2, ensure_ascii=False))


def atomic_npy(path: Path, array: np.ndarray) -> None:
    with atomic_path(path) as temporary, temporary.open("wb") as stream:
        np.save(stream, array, allow_pickle=False)


def require_file(path: Path, label: str) -> Path:
    path = Path(path).expanduser().resolve()
    if not path.is_file():
        raise RuntimeError(f"{label} bulunamadı: {path}")
    return path


def file_identity(path: Path) -> dict[str, Any]:
    path = path.resolve()
    stat = path.stat()
    return {"path": str(path), "size": stat.st_size, "mtime_ns": stat.st_mtime_ns}


def file_sha256(path: Path) -> str:
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


@contextmanager
def unchanged(path: Path, label: str) -> Iterator[dict[str, Any]]:
    """The identity of an input; an error if the file changes inside the block."""
    identity = file_identity(path)
    yield identity
    if file_identity(path) != identity:
        raise RuntimeError(f"{label} işlem sırasında değişti; çıktı yayımlanmadı: {path}")


@contextmanager
def advisory_lock(path: Path) -> Iterator[None]:
    """Exclusive lock; an error if another process holds it."""
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("a") as stream:
        try:
            fcntl.flock(stream, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError as exc:
            raise RuntimeError(f"Başka bir işlem çalışıyor: {path}") from exc
        yield


def run_checked(command: Sequence[Any], cwd: Path | None = None, input: str | None = None) -> str:
    """Standard output of a command; a failure is an error with the command's own message."""
    command = [str(item) for item in command]
    result = subprocess.run(command, cwd=cwd, input=input, capture_output=True, text=True, check=False)
    if result.returncode:
        raise RuntimeError(f"Komut başarısız ({result.returncode}): {' '.join(command)}\n"
                           f"{(result.stderr or result.stdout).strip()}")
    return result.stdout
