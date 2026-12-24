#!/usr/bin/env python3
"""Gives a network of format STLNN16 a deep head (STLNN2): its data, its training and an exact check."""

from __future__ import annotations

import argparse
import math
from pathlib import Path
import re
import time
from typing import Any, Callable, Iterator

import numpy as np
import torch
from torch import Tensor
from torch.nn import functional

from engines import NETWORK, embedded_engine
from files import atomic_json, file_identity, require_file, run_checked
from nnue import ENGINE, Network
import nnue_model
from nnue_model import Average, BATCH, DEEP, Model, State
from options import COUNT, DEVICE, FRACTION, INDEX, PART, RATE, RATIO, SHARE, path, run
import sbin_tool
from sbin_tool import Dataset, FILTERS
from trainer import Candidates, split_rows

CORE = 1024  # channels to choose the inputs of the deep head from; it reads the first ones
PAWNS = np.array([0, 0, 1, 1, 3, 3, 3, 3, 5, 5, 9, 9, 0, 0, 0, 0])  # value of each piece code in a record


def load_shallow(source: Path) -> Model:
    """The network with a new deep head that adds nothing yet."""
    if Network(source).deep:
        raise ValueError(f"Ağın derin başlığı zaten var; train_binpack_v2.py veya stallion.py train ile eğitin: {source}")
    return nnue_model.load_model(source, deep=True)


def convert(args: argparse.Namespace) -> None:
    torch.manual_seed(args.seed)
    nnue_model.export_network(load_shallow(args.baseline).state_dict(), args.output)
    print(f"{args.output}: aynı değerlendirme, eğitilmemiş derin başlık")


def verify_parity(args: argparse.Namespace) -> None:
    """The engine with this network must evaluate openings exactly like nnue.py."""
    fens = sbin_tool.load_openings(args.epd)[:args.count]
    expected = Network(args.network).evaluate(sbin_tool.pack_positions([(fen, 0.5, 0) for fen in fens]))
    engine = embedded_engine(args.network, sbin_tool.ROOT / "runs" / "engine-cache")
    answer = run_checked([engine], input="".join(f"position fen {fen}\neval\n" for fen in fens) + "quit\n")
    found = np.array(re.findall(r"^NNUE raw:\s*(-?\d+)", answer, re.M), np.int64)
    if len(found) != len(fens):
        raise RuntimeError(f"Motor {len(fens)} konumdan {len(found)} tanesini değerlendirdi.")
    wrong = np.flatnonzero(found != expected)
    if len(wrong):
        raise RuntimeError(f"{len(wrong)}/{len(fens)} konumda fark var; ilki {fens[wrong[0]]}: "
                           f"motor {found[wrong[0]]}, nnue.py {expected[wrong[0]]}")
    print(f"{args.network}: {len(fens)} konumda motorla aynı")


# Data

def _labelled(source: Path) -> Dataset:
    """A dataset that tells which rows a teacher labelled."""
    dataset = sbin_tool.read_dataset(require_file(source, "Etiketli SBIN"))
    if dataset.groups is None or dataset.kinds is None:
        raise ValueError(f"Yanında .groups.npy ve .kinds.npy dosyaları olmalı: {source}")
    return dataset


def mix_datasets(args: argparse.Namespace) -> None:
    """All of a self-play dataset with some rows of a live one; the self-play teacher rows get kind 2."""
    output = sbin_tool.dataset_output(args.output, args.selfplay, args.live)
    selfplay, live = _labelled(args.selfplay), _labelled(args.live)
    selfplay = selfplay._replace(kinds=np.where(selfplay.kinds > 0, 2, 0).astype(np.uint8))
    rng = np.random.default_rng(args.seed)
    close = np.abs(live.records["eval"]) < args.live_max_cp
    taught = rng.permutation(np.flatnonzero((live.kinds == 1) & close))[:args.live_teacher]
    replayed = rng.permutation(np.flatnonzero(live.kinds == 0))[:args.live_replay]
    rows = np.concatenate((taught, replayed))
    columns = [np.concatenate((ours, theirs[rows].astype(ours.dtype))) for ours, theirs in zip(selfplay, live)]
    order = rng.permutation(len(columns[0]))
    sbin_tool.write_dataset(output, Dataset(*(column[order] for column in columns)))
    counts = {"selfplay_positions": len(selfplay.records), "live_teacher": len(taught), "live_replay": len(replayed)}
    atomic_json(output.with_suffix(".mix.json"), {
        "selfplay": file_identity(args.selfplay), "live": file_identity(args.live), "output": file_identity(output),
        "live_max_cp": args.live_max_cp, "seed": args.seed, **counts})
    print(f"{output}: {len(order):,} konum; " + ", ".join(f"{name}={count:,}" for name, count in counts.items()))


def _material(records: np.ndarray) -> tuple[np.ndarray, np.ndarray]:
    """White's and Black's material in pawns."""
    codes = np.concatenate((records["pieces"] & 15, records["pieces"] >> 4), axis=1)
    white, black = (np.where(codes % 2 == color, PAWNS[codes], 0).sum(axis=1) for color in (0, 1))
    return white, black


def _balanced(records: np.ndarray, score: np.ndarray, rng: np.random.Generator) -> np.ndarray:
    """Rows in which no kind of position is more frequent than its mirror image.

    A kind is an output bucket, the side with more material and a range of scores for the side to
    move. Its mirror image has material and score reversed; equal material with a score near zero
    is its own mirror image.
    """
    bucket = np.minimum((np.bitwise_count(records["occupied"]).astype(np.int64) - 1) // 2, ENGINE.outputs - 1)
    white, black = _material(records)
    side = np.sign(sbin_tool.for_white(records, white - black))
    level = np.sign(score) * np.digitize(np.abs(score), (25, 100, 250, 500), right=True)
    shape = (ENGINE.outputs, 3, 9)
    kind = np.ravel_multi_index((bucket, 1 + side, 4 + level), shape)
    image = np.ravel_multi_index((bucket, 1 - side, 4 - level), shape)
    order = rng.permutation(len(kind))
    order = order[np.argsort(kind[order], kind="stable")]
    place = np.arange(len(order)) - np.searchsorted(kind[order], kind[order])  # within the kind
    return np.sort(order[place < np.bincount(kind, minlength=math.prod(shape))[image[order]]])


def _stockfish_expected(records: np.ndarray) -> np.ndarray:
    """White's expected score by Stockfish's win rate model, in which 100 centipawns win half of the games."""
    material = np.clip(sum(_material(records)), 17, 78) / 58
    slope = 4.9250 + 1.9833 * material - 1.9167 * material**2
    pawns = records["eval"] / 100
    win, loss = (1 / (1 + np.exp(np.clip(slope * (1 - value), -60, 60))) for value in (pawns, -pawns))
    return 0.5 + 0.5 * (win - loss)


def clean_recal(args: argparse.Namespace) -> None:
    """A balanced choice of quiet teacher rows with new labels, and replay rows that hold the baseline in place."""
    output = sbin_tool.dataset_output(args.output, args.dataset)
    baseline = require_file(args.baseline, "Taban ağ")
    dataset = _labelled(args.dataset)
    rng = np.random.default_rng(args.seed)
    taught, replayed = np.flatnonzero(dataset.kinds == 1), np.flatnonzero(dataset.kinds == 0)
    records = dataset.records[taught]
    turned = records.copy()  # the other side to move
    turned["flags"] ^= 1
    turned["ep_file"] = 0
    quiet = sbin_tool.screen(records, FILTERS) == 0
    calm = quiet & (sbin_tool.screen(turned, FILTERS) == 0)
    score = sbin_tool.for_white(records, records["eval"])
    usable = np.flatnonzero(calm & (np.abs(score) < args.max_abs_cp))
    kept = usable[_balanced(records[usable], score[usable] - args.tempo_cp, rng)]

    chosen = records[kept]
    if args.cp_scale:
        sbin_tool.calibrate_labels(chosen, args.wdl_lambda, args.cp_scale)
    else:
        expected = (1 - args.wdl_lambda) * _stockfish_expected(chosen) + args.wdl_lambda * chosen["stored_wdl"] / 65535
        chosen["wdl"] = np.rint(expected * 65535)

    needed = max(0, args.target_replay - len(replayed))
    spare = rng.permutation(np.setdiff1d(np.flatnonzero(quiet), kept))
    spare = spare[np.argsort(~calm[spare], kind="stable")][:needed]
    if len(spare) < needed:
        raise RuntimeError(f"{needed:,} ek koruma konumu gerekli, {len(spare):,} uygun konum kaldı.")
    extra = records[spare]
    if needed:
        nnue_model.label_with_network(extra, baseline, args.device)

    rows = np.concatenate((taught[kept], replayed, taught[spare]))
    records = np.concatenate((chosen, dataset.records[replayed], extra))
    kinds = np.repeat(np.array([1, 0], np.uint8), (len(kept), len(replayed) + needed))
    order = rng.permutation(len(rows))
    sbin_tool.write_dataset(output, Dataset(records[order], dataset.groups[rows[order]], kinds[order]))
    atomic_json(output.with_suffix(".recal.json"), {
        "source": file_identity(args.dataset), "baseline": file_identity(baseline), "output": file_identity(output),
        **{name: getattr(args, name) for name in ("cp_scale", "wdl_lambda", "tempo_cp", "max_abs_cp", "seed")},
        "teacher_positions": len(kept), "replay_positions": len(replayed) + needed})
    print(f"{output}: {len(kept):,}/{len(taught):,} öğretmen + {len(replayed) + needed:,} koruma konumu")


# Training

@torch.no_grad()
def _sort_core(model: Model) -> None:
    """Brings the core channels with the largest output weights to the front; the evaluation stays the same."""
    outputs = model.output_weights.view(-1, ENGINE.hidden)
    order = outputs[:, :CORE].square().mean(dim=0).argsort(descending=True)
    for values in (model.embedding.weight, model.feature_bias, outputs):
        values[..., :CORE] = values[..., order]


@torch.no_grad()
def _head_data(model: Model, records: np.ndarray, rows: np.ndarray) -> list[Tensor]:
    """All the deep head needs to train while the other layers rest: its inputs, their output, buckets and targets."""
    device = model.feature_bias.device
    parts = []
    for batch in sbin_tool.batches(records, rows, BATCH):
        *inputs, buckets, targets = nnue_model.tensors(batch, device)
        activation = model.activation(*inputs)
        columns = model.deep_inputs(activation).to(torch.uint8), model.skip_units(activation, buckets), buckets, targets
        parts.append([column[:batch.valid].cpu() for column in columns])
    return [torch.cat(column) for column in zip(*parts)]


def train(args: argparse.Namespace) -> None:
    """Trains the new head on the resting network, then all layers together."""
    source, baseline = require_file(args.dataset, "Eğitim veri seti"), require_file(args.baseline, "Taban ağ")
    torch.manual_seed(args.seed)
    device = nnue_model.pick_device(args.device)
    dataset = sbin_tool.read_dataset(source)
    records = dataset.records
    kinds = np.ones(len(records), np.uint8) if dataset.kinds is None else dataset.kinds
    training, validation = split_rows(dataset, args.validation)
    own_games = kinds == 2
    if own_games[validation].any():
        validation = validation[own_games[validation]]
    teacher = np.concatenate((training[kinds[training] > 0],
                              np.tile(training[own_games[training]], args.selfplay_repeat - 1)))
    replay, rng = training[kinds[training] == 0], np.random.default_rng(args.seed)
    head_rows, all_rows = (np.concatenate((teacher, rng.permutation(replay)[:count]))
                           for count in (args.p1_replay, args.p2_replay))
    if min(len(head_rows), len(all_rows)) < args.batch_size or not len(validation):
        raise ValueError(f"Veri yetersiz: {len(teacher):,} öğretmen ve {len(validation):,} doğrulama konumu.")
    history: list[dict[str, Any]] = []

    def loss_of(model: Model) -> float:
        return nnue_model.evaluate(model, sbin_tool.batches(records, validation, BATCH)).entropy

    def epochs(phase: int, count: int, positions: int, rates: dict[str, float],
               batches: Callable[[int], Iterator[list[Tensor]]],
               forward: Callable[..., tuple[Tensor, Tensor]]) -> Iterator[tuple[float, State]]:
        """Trains the parameters that have a rate; yields the validation loss and the model after every epoch."""
        optimizer = nnue_model.adamw(model, rates, dict.fromkeys(("l2_weight", "l3_weight", "l4_weight"), args.deep_wd))
        steps = positions // args.batch_size
        for epoch in range(count):
            started = time.perf_counter()
            total = torch.zeros((), device=device)
            for step, (*inputs, buckets, targets) in enumerate(batches(epoch)):
                progress = (epoch * steps + step) / (count * steps)
                nnue_model.scale_learning_rates(optimizer, 0.05 + 0.95 * 0.5 * (1 + math.cos(math.pi * progress)))
                logits, deep = forward(*inputs, buckets)
                loss = functional.binary_cross_entropy_with_logits(logits, targets)
                penalty = nnue_model.deep_penalty(deep, buckets, args.deep_l2_weight, args.zmean_weight)
                optimizer.zero_grad(set_to_none=True)
                (loss + penalty).backward()
                optimizer.step()
                nnue_model.clamp_parameters(model)
                total += loss.detach()
            entry = {"phase": phase, "epoch": epoch + 1, "train_loss": total.item() / steps, "validation_loss": loss_of(model),
                     "positions_per_second": round(steps * args.batch_size / (time.perf_counter() - started))}
            if not math.isfinite(entry["train_loss"] + entry["validation_loss"]):
                raise RuntimeError("Eğitim sonlu olmayan kayıp üretti.")
            history.append(entry)
            if args.verbose:
                print(f"  Aşama {phase}, geçiş {epoch + 1}/{count}: train={entry['train_loss']:.6f} "
                      f"validation={entry['validation_loss']:.6f} {entry['positions_per_second']:,} pos/s", flush=True)
            yield entry["validation_loss"], nnue_model.cpu_state(model)

    def lowest(results: Iterator[tuple[float, State]]) -> tuple[float, State]:
        return min(results, key=lambda result: result[0])

    model = load_shallow(baseline).to(device)
    _sort_core(model)
    candidates = Candidates(args.output, device, lambda candidate: (loss_of(candidate), {}))
    candidates.add("step0", nnue_model.cpu_state(model))

    data = _head_data(model, records, head_rows)

    def head_batches(epoch: int) -> Iterator[list[Tensor]]:
        order = torch.randperm(len(head_rows))
        for start in range(0, len(order) - args.batch_size + 1, args.batch_size):
            yield [column[order[start:start + args.batch_size]].to(device) for column in data]

    def head_forward(inputs: Tensor, skip: Tensor, buckets: Tensor) -> tuple[Tensor, Tensor]:
        deep = model.deep_units(inputs.float(), buckets)
        return model.logits(skip + deep), deep

    _, first = lowest(epochs(1, args.phase1_epochs, len(head_rows), dict.fromkeys(DEEP, args.p1_deep_lr),
                             head_batches, head_forward))
    candidates.add("p1", first)
    data.clear()

    if args.phase2_epochs:
        def all_batches(epoch: int) -> Iterator[list[Tensor]]:
            seed = args.seed + 1000 + epoch
            order = np.random.default_rng(seed).permutation(all_rows)
            for batch in sbin_tool.batches(records, order, args.batch_size, dropout=args.phase2_dropout,
                                           seed=seed * len(order), drop_last=True):
                yield nnue_model.tensors(batch, device)

        average = Average()

        def averaged(results: Iterator[tuple[float, State]]) -> Iterator[tuple[float, State]]:
            for epoch, result in enumerate(results):
                if epoch >= args.phase2_epochs - args.swa_epochs:
                    average.add(result[1])
                yield result

        model.load_state_dict(first)
        rates = {"embedding.weight": args.p2_ft_lr, "feature_bias": args.p2_ft_lr, "output_weights": args.p2_skip_lr,
                 "output_biases": args.p2_skip_lr, **dict.fromkeys(DEEP, args.p2_deep_lr)}
        loss, second = lowest(averaged(epochs(2, args.phase2_epochs, len(all_rows), rates, all_batches,
                                              model.forward_with_deep)))
        candidates.add("p2", second)
        if average.count > 1 and candidates.add("p2swa", average.state()) < loss:
            second = average.state()
        candidates.add("p2half", Average(first, second).state())
    candidates.publish({"dataset": file_identity(source), "baseline": file_identity(baseline), "history": history})


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="command", required=True, metavar="komut")

    def add(name: str, command: Callable[[argparse.Namespace], None], text: str) -> Callable[..., Any]:
        sub = commands.add_parser(name, help=text, description=text)
        sub.set_defaults(run=command)
        return sub.add_argument

    option = add("convert", convert, "ağa, değerlendirmesini değiştirmeyen bir derin başlık ekler")
    option("--baseline", type=path, required=True, help="derin başlıksız ağ")
    option("--output", type=path, required=True, help="yeni ağ")
    option("--seed", type=int, default=42, help="rastgelelik tohumu")

    option = add("verify-parity", verify_parity, "motorun ağı Python ile birebir aynı değerlendirdiğini sınar")
    option("--network", type=path, default=NETWORK, help="sınanan ağ")
    option("--epd", type=path, default=sbin_tool.OPENINGS, help="konumlar")
    option("--count", type=COUNT, default=200, help="konum sayısı")

    option = add("mix-datasets", mix_datasets, "etiketli self-play ve canlı oyun verilerini karıştırır")
    option("--selfplay", type=path, required=True, help="tamamı alınan veri seti")
    option("--live", type=path, required=True, help="bir kısmı alınan veri seti")
    option("--output", type=path, required=True, help="yeni veri seti")
    option("--live-teacher", type=INDEX, default=200_000, help="canlı veriden öğretmen konumu sayısı")
    option("--live-max-cp", type=COUNT, default=600, help="bu CP'den uzak canlı öğretmen konumlarını alma")
    option("--live-replay", type=INDEX, default=400_000, help="canlı veriden koruma konumu sayısı")
    option("--seed", type=int, default=42, help="rastgelelik tohumu")

    option = add("clean-recal", clean_recal, "sakin öğretmen konumlarını dengeler ve yeniden etiketler")
    option("--dataset", type=path, required=True, help="etiketli veri seti")
    option("--baseline", type=path, required=True, help="koruma konumlarını etiketleyen ağ")
    option("--output", type=path, required=True, help="yeni veri seti")
    option("--cp-scale", type=RATE, help="etiket için 10'a 1 kazanma oranına denk gelen CP; verilmezse Stockfish'in modeli")
    option("--wdl-lambda", type=SHARE, default=0.0, help="etikete karışan oyun sonucunun payı")
    option("--tempo-cp", type=int, default=15, help="hamle sırasının değeri; denge bu skorun çevresinde kurulur")
    option("--max-abs-cp", type=COUNT, default=1500, help="bu CP'den uzak öğretmen konumlarını alma")
    option("--target-replay", type=INDEX, default=600_000, help="koruma konumu sayısı")
    option("--device", **DEVICE)
    option("--seed", type=int, default=42, help="rastgelelik tohumu")

    option = add("train", train, "önce derin başlığı, sonra bütün ağı eğitir")
    option("--dataset", type=path, required=True, help="eğitim verisi")
    option("--baseline", type=path, required=True, help="derin başlıksız ağ")
    option("--output", type=path, required=True, help="en iyi ağ; adaylar yanına yazılır")
    option("--phase1-epochs", type=COUNT, default=12, help="yalnızca derin başlığın eğitildiği geçişler")
    option("--phase2-epochs", type=INDEX, default=4, help="bütün ağın eğitildiği geçişler")
    option("--swa-epochs", type=INDEX, default=2, help="ortalaması alınan son geçişler")
    option("--p1-replay", type=INDEX, default=150_000, help="1. aşamadaki koruma konumları")
    option("--p2-replay", type=INDEX, default=200_000, help="2. aşamadaki koruma konumları")
    option("--batch-size", type=COUNT, default=4096, help="adım başına konum")
    option("--validation", type=PART, default=0.05, help="doğrulamaya ayrılan pay")
    option("--phase2-dropout", type=FRACTION, default=0.0, help="2. aşamada rastgele silinen girdilerin payı")
    option("--p1-deep-lr", type=RATE, default=1.5e-3, help="1. aşama: derin başlığın öğrenme oranı")
    option("--p2-ft-lr", type=RATE, default=1.5e-5, help="2. aşama: ilk katmanın öğrenme oranı")
    option("--p2-skip-lr", type=RATE, default=6e-5, help="2. aşama: çıkış ağırlıklarının öğrenme oranı")
    option("--p2-deep-lr", type=RATE, default=1.5e-4, help="2. aşama: derin başlığın öğrenme oranı")
    option("--selfplay-repeat", type=COUNT, default=1, help="self-play öğretmen konumlarının bir geçişteki tekrarı")
    option("--deep-wd", type=RATIO, default=1e-3, help="derin başlığın ağırlık azaltması")
    option("--deep-l2-weight", type=RATIO, default=0.04, help="derin çıktının büyüklük cezası")
    option("--zmean-weight", type=RATIO, default=0.25, help="derin çıktının kova ortalaması cezası")
    option("--device", **DEVICE)
    option("--seed", type=int, default=42, help="rastgelelik tohumu")
    option("--verbose", action="store_true", help="ilerlemeyi yaz")
    args = parser.parse_args()
    return run(lambda: args.run(args))


if __name__ == "__main__":
    raise SystemExit(main())
