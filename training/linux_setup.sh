#!/usr/bin/env bash
# Prepares a Debian or Ubuntu x86-64 machine for the training tools: compilers, a Python environment, the engine and
# the programs that this folder holds only for macOS. Needs root and the internet; a second run only builds what is missing.
# STOCKFISH_ARCH names the CPU of another machine that the result is for.
set -euo pipefail
cd "$(dirname "$(readlink -f "$0")")"
export DEBIAN_FRONTEND=noninteractive
unset "${!UV_@}" PYTHONPATH  # settings of a notebook's own Python; UV_INSTALL_DIR would move uv
JOBS=$(nproc)
BUILD=$(mktemp -d)
trap 'rm -rf "$BUILD"' EXIT

is_linux() { [[ -f $1 && $(head -c 4 "$1" | tr -d '\0') == $'\x7fELF' ]]; }
clone() { git -c advice.detachedHead=false clone --quiet --depth 1 --branch "$@"; }

apt-get update -qq
apt-get install -y -qq g++ make cmake git curl unzip ca-certificates libgl1-mesa-dev qt6-base-dev \
  '?name("^(qt6-svg-dev|libqt6svg6-dev|qt6-5compat-dev|libqt6core5compat6-dev)$")' >/dev/null  # Debian and Ubuntu names

if [[ ! -x .venv/bin/python ]] || ! .venv/bin/python -c 'import torch, chess, numpy, pyarrow' 2>/dev/null; then
  curl -LsSf https://astral.sh/uv/install.sh | env UV_UNMANAGED_INSTALL="$BUILD/uv" sh >/dev/null
  export UV_PYTHON_INSTALL_DIR=$PWD/.python
  "$BUILD/uv/uv" venv --quiet --clear --python 3.12 .venv
  "$BUILD/uv/uv" pip install --quiet --python .venv/bin/python --torch-backend cpu -r requirements.txt
fi

if ! is_linux cutechess-cli; then
  clone v1.5.1 https://github.com/cutechess/cutechess "$BUILD/cutechess"
  cmake -S "$BUILD/cutechess" -B "$BUILD/cutechess/build" -DCMAKE_BUILD_TYPE=Release -DWITH_TESTS=OFF >/dev/null
  cmake --build "$BUILD/cutechess/build" --target cli --parallel "$JOBS" >/dev/null
  install "$(find "$BUILD/cutechess/build" -name cutechess-cli -type f)" cutechess-cli
fi

if ! is_linux stockfish; then
  clone sf_19 https://github.com/official-stockfish/Stockfish "$BUILD/stockfish"
  make -C "$BUILD/stockfish/src" -j "$JOBS" build ARCH="${STOCKFISH_ARCH:-native}" >/dev/null
  install "$BUILD/stockfish/src/stockfish" stockfish
fi

# Version 26-06; the 19.04 of Debian and Ubuntu computes other EAS scores.
if ! is_linux assets/pgn-extract; then
  git init --quiet "$BUILD/pgn-extract"
  git -C "$BUILD/pgn-extract" fetch --quiet --depth 1 https://github.com/kentdjb/pgn-extract e69e863b70f2fb8ed7916752db95e1c771daf4f0
  git -C "$BUILD/pgn-extract" -c advice.detachedHead=false checkout --quiet FETCH_HEAD
  make -C "$BUILD/pgn-extract" -j "$JOBS" >/dev/null
  install "$BUILD/pgn-extract/build/bin/pgn-extract" assets/pgn-extract
fi

make --quiet -C ../engine linux
make --quiet all

# All 34,700 games of the book that openings.epd is a sample of.
if [[ ! -f openings-all.epd ]]; then
  read -r url sha256 < <(.venv/bin/python -c 'import json; s = json.load(open("openings.source.json")); print(s["source"], s["source_zip_sha256"])')
  curl -LsSf "$url" -o "$BUILD/book.zip"
  echo "$sha256  $BUILD/book.zip" | sha256sum --check --quiet
  unzip -q "$BUILD/book.zip" -d "$BUILD/book"
  .venv/bin/python - "$BUILD"/book/*.pgn <<'PY'
from pathlib import Path
import sys

import chess.pgn

import matches

fens = {}
with open(sys.argv[1]) as stream:
    while game := chess.pgn.read_game(stream):
        fens[" ".join(game.end().board().fen().split()[:4]) + " 0 1"] = None
matches.write_openings(Path("openings-all.epd"), list(fens))
PY
fi
echo "Hazır: $(wc -l < openings-all.epd) açılış, $JOBS iş parçacığı"
