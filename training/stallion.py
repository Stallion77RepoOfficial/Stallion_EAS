#!/usr/bin/env python3
"""Command line of the Stallion EAS training tools; `stallion.py <command> -h` lists the options."""

from __future__ import annotations

import argparse
from datetime import datetime
from itertools import count
import math
import os
from pathlib import Path
from typing import Any, Callable

import datasets
from engines import BINARY, ENGINE, NETWORK
import evolution
from files import require_file
import matches
from options import COUNT, DEVICE, FRACTION, INDEX, PART, RATE, RATIO, SHARE, checked, path, run
import pgn_reports
from sbin_tool import FILTERS, OPENINGS, engine

ROOT = Path(__file__).resolve().parent
DATA = ROOT / "data"
RUNS = ROOT / "runs"


# Option types

def _book(text: str) -> Path | None:
    return None if text == "none" else path(text)


def _words(text: str) -> tuple[str, ...]:
    return tuple(word.strip() for word in text.split(",") if word.strip())


def _shares(text: str) -> tuple[float, ...]:
    return tuple(map(float, text.split(",")))


def _range(text: str) -> tuple[int, ...]:
    return tuple(map(int, text.split("-")))


REASONS = checked(_words, lambda names: set(names) <= set(FILTERS), f"{', '.join(FILTERS)} adlarından seçilmiş")
PHASE_SHARES = checked(_shares, lambda shares: len(shares) == 4 and min(shares) >= 0 and 0 < sum(shares) < math.inf,
                       "virgülle ayrılmış dört oran")
MOVES = checked(_range, lambda bounds: len(bounds) == 2 and 0 <= bounds[0] <= bounds[1], "en az-en çok biçiminde")


# Pipeline

DATA_STEPS = ("prepare", "extract", "datagen")
REPORT_STEPS = ("eas", "sacrifices", "iwins")
STEPS = (*DATA_STEPS, "train", "match", *REPORT_STEPS)
PIPELINE = checked(_words, lambda names: names and set(names) <= set(STEPS) and len(set(names) & set(DATA_STEPS)) < 2,
                   f"{', '.join(STEPS)} adımlarından seçilmiş, en çok bir veri adımlı")


def _changed(args: argparse.Namespace, **values: Any) -> argparse.Namespace:
    return argparse.Namespace(**{**vars(args), **values})


def pipeline(args: argparse.Namespace) -> bool:
    """Runs the steps in their fixed order, for every phase and round."""
    if "prepare" in args.steps and args.phase != "aggressive":
        raise ValueError("prepare yalnızca --phase aggressive ile kullanılır.")
    if args.promote and "match" not in args.steps:
        raise ValueError("--promote için match adımı gerekli.")
    if "match" in args.steps and "train" not in args.steps and not args.candidate:
        raise ValueError("match adımı için train adımı veya --candidate gerekli.")
    if "match" not in args.steps and set(REPORT_STEPS) & set(args.steps) and not args.pgn:
        raise ValueError("Rapor adımları için match adımı veya --pgn gerekli.")
    if {"train", "match"} & set(args.steps):
        require_file(args.baseline, "Taban ağ")
    ready = {"base": args.dataset, "aggressive": args.aggressive_dataset if args.phase == "all" else args.dataset}
    won = True
    for phase in ("base", "aggressive") if args.phase == "all" else (args.phase,):
        for number in range(1, args.max_iters + 1) if args.max_iters else count(1):
            prefix = args.run_dir / f"{phase}-{number}"
            pgn = prefix.with_suffix(".pgn")
            dataset = ready[phase] or prefix.with_suffix(".sbin")
            candidate = prefix.with_suffix(".nnue") if "train" in args.steps else args.candidate
            if "train" in args.steps and candidate.exists():
                raise ValueError(f"Aday ağ zaten var; yeni bir --run-dir verin: {candidate}")
            shared = _changed(args, phase=phase, seed=args.seed + number - 1)
            if number > 1:  # later rounds go on where the first one stopped
                shared = _changed(shared, skip_lines=None, reset_offset=False)
            steps = {
                **{step: _changed(shared, output=dataset) for step in DATA_STEPS if not ready[phase]},
                "train": _changed(shared, dataset=dataset, output=candidate, seed=args.seed,
                                  resume=args.resume or (None if args.warm_start else args.baseline)),
                "match": _changed(shared, candidate=candidate, pgnout=pgn, json_out=pgn.with_suffix(".json")),
                **{step: _changed(shared, pgn=pgn if "match" in args.steps else args.pgn,
                                  output=prefix.with_suffix(f".{step}.{'txt' if step == 'eas' else 'pgn'}"))
                   for step in REPORT_STEPS},
            }
            for step in STEPS:
                if step in args.steps and step in steps:
                    won &= COMMANDS[step][0](steps[step]) is not False
    return won


def train(args: argparse.Namespace) -> None:
    import trainer  # loads PyTorch, which the other commands do not need

    trainer.train(args)


COMMANDS: dict[str, tuple[Callable[[argparse.Namespace], bool | None], str]] = {
    "extract": (datasets.extract, "arşivden faz kotalı (base) veya feda ve keskin konumlu (aggressive) veri seti seçer"),
    "prepare": (datasets.prepare, "yalnızca feda bulmacalarından aggressive veri seti hazırlar"),
    "mine": (datasets.mine, "ağın etiketten en çok saptığı konumları seçer"),
    "datagen": (datasets.datagen, "motoru kendisiyle oynatıp konumları ve sonuçları kaydeder"),
    "label": (datasets.label, "konumları öğretmen motorla yeniden etiketler"),
    "mistakes": (datasets.mistakes, "self-play oyunlarında puan kaybettiren hamleleri öğretmenle doğrular"),
    "train": (train, "ağ eğitir; en iyi ağı .nnue, koşunun durumunu .pt olarak yazar"),
    "match": (matches.match, "aday ve taban ağı cutechess ile oynatır"),
    "gauntlet": (matches.gauntlet, "adayı sabit güçteki Stockfish'e karşı hızla sınar"),
    "evolve": (evolution.evolve, "veri, eğitim ve maç turlarını tekrarlar; Elo ve EAS kazanan ağı ana ağ yapar"),
    "eas": (pgn_reports.eas, "PGN'den EAS V6.0 raporu üretir"),
    "sacrifices": (pgn_reports.sacrifices, "PGN'den feda içeren galibiyetleri seçer"),
    "iwins": (pgn_reports.iwins, "PGN'den ilginç galibiyetleri seçer"),
    "pipeline": (pipeline, "seçilen adımları sırayla çalıştırır"),
}

# Every option once: its name, its argparse settings and the commands that read it. A default given
# per command is a dictionary; options without a default that a command needs are in REQUIRED.
OPTIONS: tuple[tuple[str, dict[str, Any], str], ...] = (
    ("--source", dict(type=path, default=DATA / "evals.sbin", help="konum arşivi"), "extract mine pipeline"),
    ("--puzzles", dict(type=path, default=DATA / "puzzle_sacrifices.sbin", help="feda bulmacaları"),
     "extract prepare pipeline"),
    ("--dataset", dict(type=path, help="kullanılacak veri seti; pipeline'da veri adımının yerini alır"),
     "train label mistakes pipeline"),
    ("--aggressive-dataset", dict(type=path, help="--phase all: aggressive fazın veri seti"), "pipeline"),
    ("--output", dict(type=path, default={
        "extract": DATA / "train.sbin", "prepare": DATA / "aggressive-prepared.sbin", "mine": DATA / "base_hard.sbin",
        "datagen": DATA / "selfplay.sbin", "mistakes": DATA / "verified-errors.sbin",
        "train": RUNS / "train-{time}" / "candidate.nnue", "eas": ROOT / "statistics_EAS_ratinglist.txt",
        "sacrifices": ROOT / "games_with_sacrifices.pgn", "iwins": ROOT / "interesting_wins.pgn"}, help="çıktı dosyası"),
     "extract prepare mine datagen label mistakes train eas sacrifices iwins"),
    ("--phase", dict(choices=("base", "aggressive"), default="base", help="base: güç, aggressive: feda verisi"), "extract"),
    ("--phase", dict(choices=("base", "aggressive", "all"), default="base",
                     help="base: güç, aggressive: feda verisi, all: ikisi sırayla"), "pipeline"),
    ("--target", dict(type=COUNT, default={"mistakes": 4000}, help="konum sayısı (prepare: verilmezse bütün bulmacalar)"),
     "extract prepare mine mistakes pipeline"),
    ("--allow-short-dataset", dict(action="store_true", help="hedefe ulaşmayan veriyi de yaz"),
     "extract prepare mistakes pipeline"),
    ("--offset-file", dict(type=path, default=DATA / "stream_offset.json", help="arşivde kalınan yerlerin kaydı"),
     "extract mine pipeline"),
    ("--skip-lines", dict(type=INDEX, help="kalınan yer yerine bu kayıttan başla"), "extract mine pipeline"),
    ("--reset-offset", dict(action="store_true", help="kalınan yer yerine arşivin başından başla"), "extract mine pipeline"),
    ("--no-offset", dict(action="store_true", help="rastgele bir kayıttan başla ve kalınan yeri kaydetme"),
     "extract mine pipeline"),
    ("--sbin-labels", dict(choices=("cp", "wdl"), default="wdl", help="etiket: CP'den hesapla veya kayıttakini kullan"),
     "extract mine pipeline"),
    ("--wdl-lambda", dict(type=SHARE, default=0.0, help="CP etiketine karışan oyun sonucunun payı"),
     "extract mine label pipeline"),
    ("--base-filters", dict(type=REASONS, default="mate,check,tactical", help="base ve mine'da atlanan konumlar"),
     "extract mine pipeline"),
    ("--aggressive-filters", dict(type=REASONS, default="", help="aggressive veride atlanan konumlar"),
     "extract prepare pipeline"),
    ("--phase-dist", dict(type=PHASE_SHARES, default="35,35,20,10", help="endgame,late_middle,midgame,opening oranları"),
     "extract pipeline"),
    ("--random-dist", dict(action="store_true", help="faz oranlarını rastgele seç"), "extract pipeline"),
    ("--puzzle-ratio", dict(type=SHARE, default=0.2, help="aggressive verinin bulmaca payı"), "extract pipeline"),
    ("--sac-ratio", dict(type=SHARE, default=0.5, help="aggressive verinin feda payı; kalanı keskin konum"), "extract pipeline"),
    ("--augment-mirror", dict(action="store_true", help="aggressive: rok hakkı olmayan konumların aynasını da ekle"),
     "extract pipeline"),
    ("--model", dict(type=path, default=NETWORK, help="hatası ölçülen ağ"), "mine"),
    ("--pool-size", dict(type=COUNT, default=15_000_000, help="hatası ölçülen konum sayısı"), "mine"),
    ("--engine", dict(type=path, default=BINARY, help="oynayan motor"), "datagen pipeline"),
    ("--engine", dict(type=path, help="öğretmen motor"), "label mistakes"),
    ("--depth", dict(type=COUNT, help="arama derinliği sınırı"), "datagen label pipeline"),
    ("--nodes", dict(type=COUNT, help="arama düğümü sınırı"), "datagen label mistakes pipeline"),
    ("--screen-nodes", dict(type=COUNT, default=2000, help="ilk taramanın düğüm sınırı"), "mistakes"),
    ("--min-loss", dict(type=PART, default=0.1, help="hata sayılan en küçük beklenen puan kaybı"), "mistakes"),
    ("--label-calibration", dict(choices=("cp", "teacher_wdl", "preserve"), default="cp",
                                 help="hedef: öğretmenin CP'sinden, öğretmenin WDL'sinden veya eskisi kalsın"), "label"),
    ("--cp-scale", dict(type=RATE, default=float(engine().scale), help="10'a 1 kazanma oranına denk gelen CP"), "label"),
    ("--allow-tactical", dict(action="store_true", help="mat, şah ve taktik konumları süzme"), "label mistakes"),
    ("--limit", dict(type=COUNT, help="öğretmene sorulacak konum sayısı"), "label"),
    ("--replay-ratio", dict(type=RATIO, default=0.0, help="taban ağın etiketlediği koruma konumlarının öğretmene oranı"), "label"),
    ("--games", dict(type=COUNT, default=100, help="oyun sayısı"), "datagen match gauntlet pipeline"),
    ("--concurrency", dict(type=COUNT, default=4, help="aynı anda çalışan oyun veya motor sayısı"),
     "datagen label mistakes match gauntlet pipeline"),
    ("--random-chance", dict(type=SHARE, default=0.05, help="self-play'de rastgele hamle olasılığı"), "datagen pipeline"),
    ("--opening-moves", dict(type=MOVES, default="4-8", help="--book none: rastgele açılış hamlesi sayısı"), "datagen pipeline"),
    ("--max-moves", dict(type=COUNT, default=80, help="en uzun oyun"), "datagen sacrifices iwins pipeline"),
    ("--book", dict(type=_book, default=OPENINGS, help="EPD açılış kitabı veya none"),
     "datagen match gauntlet pipeline"),
    ("--epochs", dict(type=COUNT, default=12, help="veri setinden geçiş sayısı"), "train pipeline"),
    ("--batch-size", dict(type=COUNT, default=1024, help="adım başına konum"), "train pipeline"),
    ("--lr", dict(type=RATE, default=2e-4, help="başlangıç öğrenme oranı; koşu boyunca sıfıra iner"), "train pipeline"),
    ("--head-lr", dict(type=RATE, help="ilk katmandan sonraki katmanların öğrenme oranı (--lr)"), "train pipeline"),
    ("--freeze-bias", dict(action="store_true", help="bias değerlerini eğitme"), "train pipeline"),
    ("--freeze-head", dict(action="store_true", help="ilk katmandan sonraki katmanları eğitme"), "train pipeline"),
    ("--resume", dict(type=path, help=".nnue: bu ağdan başla (pipeline: --baseline), .pt: yarım kalan koşuyu sürdür"),
     "train pipeline"),
    ("--warm-start", dict(type=path, help="bir .pt dosyasındaki en iyi ağdan yeni koşu başlat"), "train pipeline"),
    ("--patience", dict(type=COUNT, default=8, help="doğrulama kaybı bu kadar geçiş iyileşmezse dur"), "train pipeline"),
    ("--validation", dict(type=PART, default=0.05, help="doğrulamaya ayrılan pay"), "train pipeline"),
    ("--no-swa", dict(dest="swa", action="store_false", help="koşunun ikinci yarısının ortalama ağını üretme"), "train pipeline"),
    ("--feature-dropout", dict(type=FRACTION, default=0.0, help="eğitimde rastgele silinen girdilerin payı"), "train pipeline"),
    ("--device", DEVICE, "mine label train pipeline evolve"),
    ("--candidate", dict(type=path, help="aday ağ"), "match gauntlet pipeline"),
    ("--baseline", dict(type=path, default=NETWORK, help="taban ağ"), "label match pipeline"),
    ("--tc", dict(default="5+0.05", help="cutechess süre kontrolü"), "match gauntlet pipeline"),
    ("--sprt", dict(action="store_true", help="0 ile 15 Elo arasında SPRT ile erken karar ver"), "match pipeline"),
    ("--promote", dict(action="store_true", help="SPRT ve --confirmation geçerse adayı ana ağ yap"), "match pipeline"),
    ("--sprt-elo", dict(type=RATE, default=matches.SPRT_ELO, help="SPRT'nin aradığı Elo artışı"), "match pipeline"),
    ("--sprt-elo", dict(type=RATE, default=10.0, help="SPRT'lerin aradığı Elo artışı"), "evolve"),
    ("--eas-gain", dict(type=RATIO, help="--promote: iki testin oyunlarında EAS da bu yüzdeden çok artmış olmalı"),
     "match pipeline"),
    ("--eas-gain", dict(type=RATIO, default=0.0, help="EAS'ın aşması gereken artış yüzdesi"), "evolve"),
    ("--match-nodes", dict(type=COUNT, help="süre yerine hamle başına düğüm; yüklü makinede de adil"), "match pipeline"),
    ("--match-nodes", dict(type=COUNT, default=20_000, help="maçlarda hamle başına düğüm"), "evolve"),
    ("--confirmation", dict(type=path, help="başka açılışlarla geçilmiş ikinci SPRT'nin JSON'u"), "match pipeline"),
    ("--engine-src", dict(type=path, default=ENGINE, help="motorların derlendiği klasör"), "match gauntlet pipeline"),
    ("--cutechess", dict(type=path, default=ROOT / "cutechess-cli", help="cutechess-cli programı"), "match gauntlet pipeline"),
    ("--pgnout", dict(type=path, default=RUNS / "{command}-{time}.pgn", help="oyunların PGN'i"), "match gauntlet"),
    ("--json-out", dict(type=path, help="sonuç dosyası (PGN'in yanına)"), "match gauntlet"),
    ("--stockfish", dict(type=path, default=ROOT / "stockfish", help="rakip Stockfish"), "gauntlet"),
    ("--anchor-elo", dict(type=COUNT, default=2400, help="rakibin UCI_Elo değeri"), "gauntlet"),
    ("--min-score", dict(type=SHARE, default=0.25, help="geçmek için gereken skor"), "gauntlet"),
    ("--pgn", dict(type=path, help="incelenecek PGN"), "eas sacrifices iwins pipeline"),
    ("--assets", dict(type=path, default=ROOT / "assets", help="pgn-extract ve desen dosyaları"),
     "match eas sacrifices iwins pipeline"),
    ("--sac-type", dict(type=int, choices=(0, 1, 2, 3, 4, 5, 9), default=0, help="feda edilen piyon değeri; 0: hepsi, 9: vezir"),
     "sacrifices pipeline"),
    ("--player", dict(help="yalnızca bu oyuncunun galibiyetleri"), "iwins pipeline"),
    ("--steps", dict(type=PIPELINE, default="extract,train,match", help="adımlar: " + ", ".join(STEPS)), "pipeline"),
    ("--run-dir", dict(type=path, default=RUNS / "{time}", help="çıktı klasörü"), "pipeline"),
    ("--max-iters", dict(type=INDEX, default=1, help="adımların tekrar sayısı; 0: durdurulana kadar"), "pipeline"),
    ("--hours", dict(type=RATE, help="bu süre dolunca dur (verilmezse durdurulana kadar)"), "evolve"),
    ("--export", dict(type=path, default=RUNS / "evolve", help="tur günlüğü ve en son terfi eden ağ ile motor"), "evolve"),
    ("--run-dir", dict(type=path, default=RUNS / "evolve-work", help="turların geçici dosyaları"), "evolve"),
    ("--games", dict(type=COUNT, default=16_000, help="tur başına self-play oyunu"), "evolve"),
    ("--nodes", dict(type=COUNT, default=1000, help="self-play'de hamle başına düğüm"), "evolve"),
    ("--teacher", dict(type=path, default=ROOT / "stockfish", help="öğretmen motor"), "evolve"),
    ("--teacher-nodes", dict(type=COUNT, default=20_000, help="öğretmenin konum başına düğümü"), "evolve"),
    ("--positions", dict(type=COUNT, default=200_000, help="tur başına öğretmen etiketli konum"), "evolve"),
    ("--mistakes", dict(type=COUNT, default=5_000, help="tur başına aranan en çok hata"), "evolve"),
    ("--pool", dict(type=COUNT, default=2_000_000, help="turlar boyunca saklanan en çok öğretmen konumu"), "evolve"),
    ("--replay-ratio", dict(type=RATIO, default=2.0, help="koruma konumlarının öğretmene oranı"), "evolve"),
    ("--concurrency", dict(type=COUNT, default=os.cpu_count(), help="aynı anda çalışan motor veya oyun sayısı"), "evolve"),
    ("--book", dict(type=path, default=OPENINGS, help="eğitime ve iki teste bölünen EPD kitabı"), "evolve"),
    ("--epochs", dict(type=COUNT, default=4, help="veri setinden geçiş sayısı"), "evolve"),
    ("--batch-size", dict(type=COUNT, default=2048, help="adım başına konum"), "evolve"),
    ("--lr", dict(type=RATE, default=2e-5, help="ilk katmanın öğrenme oranı"), "evolve"),
    ("--head-lr", dict(type=RATE, default=3e-4, help="sonraki katmanların öğrenme oranı"), "evolve"),
    ("--seed", dict(type=int, default=42, help="rastgelelik tohumu"),
     "extract prepare mine datagen mistakes train match gauntlet pipeline"),
    ("--verbose", dict(action="store_true", help="ilerlemeyi yaz"), "datagen label mistakes train match gauntlet pipeline"),
)
REQUIRED = {"extract": ("--target",), "mine": ("--target",), "label": ("--dataset", "--engine"),
            "mistakes": ("--dataset", "--engine"), "train": ("--dataset",), "match": ("--candidate",),
            "gauntlet": ("--candidate",), "eas": ("--pgn",), "sacrifices": ("--pgn",), "iwins": ("--pgn",)}


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(description="Stallion EAS eğitim araçları")
    commands = parser.add_subparsers(dest="command", required=True, metavar="komut")
    time = f"{datetime.now():%Y%m%d-%H%M%S-%f}"
    for command, (_, text) in COMMANDS.items():
        sub = commands.add_parser(command, help=text, description=text)
        for option, settings, users in OPTIONS:
            if command not in users.split():
                continue
            argument = sub.add_argument(option, **settings)
            argument.required = option in REQUIRED.get(command, ())
            if isinstance(argument.default, dict):
                argument.default = argument.default.get(command)
            if isinstance(argument.default, Path):
                argument.default = Path(str(argument.default).format(command=command, time=time))
    return parser


def main() -> int:
    args = build_parser().parse_args()
    if args.command in ("match", "gauntlet") and args.json_out is None:
        args.json_out = args.pgnout.with_suffix(".json")
    return run(lambda: COMMANDS[args.command][0](args))


if __name__ == "__main__":
    raise SystemExit(main())
