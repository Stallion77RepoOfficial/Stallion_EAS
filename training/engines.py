"""The engine's sources, and engine binaries with a chosen network inside."""

from __future__ import annotations

import hashlib
from pathlib import Path
import shutil
import sys
import tempfile

from files import advisory_lock, atomic_path, file_sha256, run_checked, unchanged

ENGINE = Path(__file__).resolve().parent.parent / "engine"
NETWORK = ENGINE / "nets" / "stallion.nnue"
PLATFORM = "mac" if sys.platform == "darwin" else "linux"
BINARY = ENGINE / f"stallion_eas_{PLATFORM}"
SOURCES = ("Makefile", "Makefile.rules", f"Makefile.{PLATFORM}", "net_embed.S", "src", "fathom")
BACKUPS = Path(__file__).resolve().parent / "runs" / "backups"
# Search and network alone decide the moves of an engine that is measured.
MEASURED = {"UseOpeningBook": "false", "UseSyzygy": "false", "UCI_LimitStrength": "false", "Threads": "1"}


def source_fingerprint(engine: Path = ENGINE) -> str:
    """Hash of everything the binary is built from, except the network."""
    digest = hashlib.sha256()
    for name in SOURCES:
        path = engine / name
        for file in sorted(path.rglob("*.[ch]*")) if path.is_dir() else [path]:
            digest.update(file.relative_to(engine).as_posix().encode() + b"\0")
            digest.update(file.read_bytes())
    return digest.hexdigest()[:16]


def embedded_engine(network: Path, cache: Path, engine: Path = ENGINE) -> Path:
    """An engine binary with this network inside, built once for each pair of sources and network."""
    with unchanged(network, "NNUE"):
        binary = cache / f"{source_fingerprint(engine)}-{file_sha256(network)[:16]}" / BINARY.name
        if not binary.is_file():
            cache.mkdir(parents=True, exist_ok=True)
            with tempfile.TemporaryDirectory(prefix="build-", dir=cache) as directory:
                work = Path(directory)
                for name in SOURCES:
                    copy = shutil.copytree if (engine / name).is_dir() else shutil.copy2
                    copy(engine / name, work / name)
                (work / "nets").mkdir()
                shutil.copy2(network, work / "nets" / NETWORK.name)
                run_checked(["make", "-C", work])
                with atomic_path(binary) as temporary:
                    shutil.move(work / BINARY.name, temporary)
    return binary


def install(network: Path, binary: Path, sha256: dict[str, str], target: Path = NETWORK, engine: Path = ENGINE) -> None:
    """Makes a network and the binary that holds it the main ones, and keeps the replaced files in BACKUPS.

    `sha256` tells what the new files (candidate, candidate-engine) and the replaced network (baseline) must be.
    """
    target_binary = engine / BINARY.name
    with advisory_lock(target.with_suffix(".promotion.lock")):
        if file_sha256(target) != sha256["baseline"]:
            raise RuntimeError(f"Değiştirilecek ağ bu arada değişmiş: {target}")
        for path in filter(Path.is_file, (target, target_binary)):
            with atomic_path(BACKUPS / f"{path.stem}.{file_sha256(path)[:16]}{path.suffix}") as backup:
                shutil.copy2(path, backup)
        with atomic_path(target) as new_network, atomic_path(target_binary) as new_binary:
            shutil.copy2(network, new_network)
            shutil.copy2(binary, new_binary)
            if (file_sha256(new_network), file_sha256(new_binary)) != (sha256["candidate"], sha256["candidate-engine"]):
                raise RuntimeError(f"Aday ağ veya motoru bu arada değişmiş: {network}")
