#!/usr/bin/env python3
"""Trains a whole network on a Stockfish .binpack file, optionally together with a SBIN dataset.

In stage A only the channels after the core and the deep head learn, in stage B all layers.
"""

from __future__ import annotations

import argparse
from contextlib import ExitStack, closing
import ctypes
from ctypes import c_char_p, c_double, c_int, c_int64, c_size_t, c_uint64, c_void_p
from itertools import count, repeat
import math
from pathlib import Path
import time
from typing import Any, Callable, Iterator, NamedTuple

import numpy as np
import torch
from torch.nn import functional

from files import file_identity, require_file
from nnue import ENGINE, LN10
import nnue_model
from nnue_model import Average, BATCH, DEEP, Model
from options import COUNT, DEVICE, INDEX, PART, RATE, RATIO, SHARE, path, run
import sbin_tool
from sbin_tool import Batch, CsrBatch
from trainer import Candidates, split_rows

CORE = 1024  # channels of the original network; the later ones add to it


class Source(NamedTuple):
    """Where positions come from."""

    share: float               # of every step
    training: Iterator[Batch]  # endless
    validation: Callable[[], Iterator[Batch]]


class Binpack:
    """Positions of a .binpack file, read by native threads into a pool that batches are drawn from."""

    def __init__(self, source: Path, args: argparse.Namespace) -> None:
        batch = ctypes.POINTER(CsrBatch)
        self.library = sbin_tool.load_library("libbinpack_loader", {
            "bp_error": (c_char_p, []),
            "bp_open": (c_void_p, [c_char_p, c_size_t, c_size_t, c_int, c_int, c_double, c_double, c_double, c_size_t,
                                   c_int, c_uint64]),
            "bp_validation_size": (c_size_t, [c_void_p]),
            "bp_validation_batch": (c_int64, [c_void_p, c_size_t, c_size_t, batch]),
            "bp_next_batch": (c_int64, [c_void_p, c_size_t, batch]),
            "bp_stats": (None, [c_void_p, np.ctypeslib.ndpointer(np.uint64, shape=(5,), flags="C_CONTIGUOUS,WRITEABLE")]),
            "bp_close": (None, [c_void_p]),
        })
        self.stream = self.library.bp_open(
            str(source).encode(), args.val_chunks, args.max_val, args.max_abs_cp, args.mat_unit, args.draw_keep_prob,
            args.cp_scale_e, args.wdl_lambda, args.pool_cap, args.workers, args.seed)
        if not self.stream:
            raise self._error()

    def _error(self) -> RuntimeError:
        return RuntimeError(f"Binpack okunamadı: {self.library.bp_error().decode()}")

    def training(self, size: int) -> Iterator[Batch]:
        def fill(batch: Batch) -> None:
            if self.library.bp_next_batch(self.stream, size, batch.csr) < 0:
                raise self._error()

        return sbin_tool.prefetch(size, repeat(fill))

    def validation(self) -> Iterator[Batch]:
        size = self.library.bp_validation_size(self.stream)

        def filler(start: int) -> Callable[[Batch], None]:
            def fill(batch: Batch) -> None:
                batch.valid = min(BATCH, size - start)
                if self.library.bp_validation_batch(self.stream, start, BATCH, batch.csr) < 0:
                    raise self._error()
            return fill

        return sbin_tool.prefetch(BATCH, map(filler, range(0, size, BATCH)))

    def stats(self) -> dict[str, int]:
        values = np.empty(5, np.uint64)
        self.library.bp_stats(self.stream, values)
        return dict(zip(("read", "quiet", "sharp", "kept", "epoch"), values.tolist()))

    def close(self) -> None:
        self.library.bp_close(self.stream)


def sbin_source(args: argparse.Namespace, size: int) -> Source:
    dataset = sbin_tool.read_dataset(require_file(args.aux_sbin, "Ek veri seti"))
    training, validation = split_rows(dataset, args.aux_validation)
    if len(training) < size or not len(validation):
        raise ValueError(f"Ek veri yetersiz: {len(training):,} eğitim ve {len(validation):,} doğrulama konumu.")

    def batches() -> Iterator[Batch]:
        for epoch in count():
            order = np.random.default_rng((args.seed, epoch)).permutation(training)
            yield from sbin_tool.batches(dataset.records, order, size, drop_last=True)

    return Source(args.aux_ratio, batches(), lambda: sbin_tool.batches(dataset.records, validation, BATCH))


def warm_up(step: int, steps: int) -> float:
    return min(1.0, 0.1 + 0.9 * step / steps)


def stage_a_rate(step: int, steps: int) -> float:
    """Full rates after a warm-up; they fall to 55% in the last third."""
    hold = round(steps * 2 / 3)
    return min(warm_up(step, min(50, max(1, steps // 10))), 1 - 0.45 * (step - hold) / max(1, steps - hold))


def train(args: argparse.Namespace) -> None:
    binpack, baseline = require_file(args.binpack, "Binpack"), require_file(args.baseline, "Taban ağ")
    torch.manual_seed(args.seed)
    device = nnue_model.pick_device(args.device)
    logit_scale = ENGINE.scale / LN10 / args.pred_scale_e
    aux_size = round(args.batch_size * args.aux_ratio) if args.aux_sbin else 0
    history: list[dict[str, Any]] = []
    with ExitStack() as stack:
        stream = Binpack(binpack, args)
        stack.callback(stream.close)
        batches = stack.enter_context(closing(stream.training(args.batch_size - aux_size)))
        sources = [Source(1 - args.aux_ratio if aux_size else 1.0, batches, stream.validation)]
        if aux_size:
            sources.append(sbin_source(args, aux_size))
            stack.enter_context(closing(sources[1].training))

        def assess(model: Model) -> tuple[float, dict[str, Any]]:
            """How far the predictions are from the targets, as the mean divergence of all sources."""
            losses = [nnue_model.evaluate(model, source.validation(), logit_scale) for source in sources]
            divergence = sum(source.share * (loss.entropy - loss.floor) for source, loss in zip(sources, losses))
            return divergence, {"validation": [loss._asdict() for loss in losses]}

        model = nnue_model.load_model(baseline, deep=True).to(device)
        candidates = Candidates(args.output, device, assess)
        candidates.add("0", nnue_model.cpu_state(model))
        core = [values.detach()[..., :CORE] for values in
                (model.embedding.weight, model.feature_bias, model.output_weights.view(-1, ENGINE.hidden))]

        def stage(first: int, steps: int, rates: dict[str, float], core_share: float,
                  rate: Callable[[int], tuple[float, float]]) -> Iterator[int]:
            """Trains for some steps; the core channels go only this share of each step."""
            optimizer = nnue_model.adamw(model, rates, dict.fromkeys(("l2_weight", "l3_weight", "l4_weight"), args.deep_wd))
            started, total, last = time.perf_counter(), torch.zeros((), device=device), 0
            for step in range(1, steps + 1):
                nnue_model.scale_learning_rates(optimizer, *rate(step))
                optimizer.zero_grad(set_to_none=True)
                for source in sources:
                    *inputs, buckets, targets = nnue_model.tensors(next(source.training), device)
                    logits, deep = model.forward_with_deep(*inputs, buckets)
                    loss = functional.binary_cross_entropy_with_logits(logits * logit_scale, targets)
                    penalty = nnue_model.deep_penalty(deep, buckets, args.deep_l2_weight, args.zmean_weight)
                    (source.share * (loss + penalty)).backward()
                    total += source.share * loss.detach()
                with torch.no_grad():
                    if not core_share:  # nor may it count in the clipping
                        model.embedding.weight.grad[:, :CORE] = 0
                        model.feature_bias.grad[:CORE] = 0
                        model.output_weights.grad.view(-1, ENGINE.hidden)[:, :CORE] = 0
                    torch.nn.utils.clip_grad_norm_(model.parameters(), args.grad_clip)
                    before = [values.clone() for values in core]
                    optimizer.step()
                    for values, old in zip(core, before):
                        values.lerp_(old, 1 - core_share)
                nnue_model.clamp_parameters(model)
                if step % 125 == 0 or step == steps:
                    entry = {"step": first + step, "train_loss": total.item() / (step - last), "positions_per_second":
                             round((step - last) * args.batch_size / (time.perf_counter() - started)), **stream.stats()}
                    if not math.isfinite(entry["train_loss"]):
                        raise RuntimeError("Eğitim sonlu olmayan kayıp üretti.")
                    history.append(entry)
                    if args.verbose:
                        print(f"  {entry['step']:,}/{args.stage_a_steps + args.stage_b_steps:,} adım: "
                              f"loss={entry['train_loss']:.5f} {entry['positions_per_second']:,} pos/s", flush=True)
                    started, total, last = time.perf_counter(), torch.zeros((), device=device), step
                yield first + step

        rates = {"embedding.weight": args.stage_a_ft_lr, "feature_bias": args.stage_a_fb_lr,
                 "output_weights": args.stage_a_ow_lr, "output_biases": args.stage_a_ob_lr,
                 **dict.fromkeys(DEEP, args.stage_a_deep_lr)}
        for step in stage(0, args.stage_a_steps, rates, args.stage_a_core_damp,
                          lambda step: (stage_a_rate(step, args.stage_a_steps), 0.0)):
            if step in (args.stage_a_steps // 2, args.stage_a_steps):
                candidates.add(str(step), nnue_model.cpu_state(model))

        warm = min(50, max(1, args.stage_b_steps // 20))

        def stage_b_rate(step: int) -> tuple[float, float]:
            """A warm-up, then a cosine down to the lowest rate."""
            if step <= warm:
                return warm_up(step, warm), 0.0
            progress = (step - warm) / max(1, args.stage_b_steps - warm)
            return 0.5 * (1 + math.cos(math.pi * progress)), args.min_lr

        rates = {"embedding.weight": args.stage_b_ft_lr, "feature_bias": args.stage_b_fb_lr,
                 "output_weights": args.stage_b_ow_lr, "output_biases": args.stage_b_ow_lr,
                 **dict.fromkeys(DEEP, args.stage_b_deep_lr)}
        marks = {args.stage_a_steps + round(args.stage_b_steps * part): part for part in (0.3, 0.6, 0.7, 0.8, 0.9, 1.0)}
        average = Average()
        for step in stage(args.stage_a_steps, args.stage_b_steps, rates, args.stage_b_core_damp, stage_b_rate):
            if step in marks:
                state = nnue_model.cpu_state(model)
                candidates.add(str(step), state)
                if marks[step] >= 0.6:
                    average.add(state)
        if average.count > 1:
            candidates.add("swa", average.state())
        candidates.publish({"binpack": file_identity(binpack), "baseline": file_identity(baseline), "history": history})


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    option = parser.add_argument
    option("--binpack", type=path, required=True, help="Stockfish eğitim verisi")
    option("--aux-sbin", type=path, help="birlikte kullanılan SBIN veri seti")
    option("--aux-ratio", type=PART, default=0.35, help="--aux-sbin: her adımdaki payı")
    option("--aux-validation", type=PART, default=0.05, help="--aux-sbin: doğrulamaya ayrılan pay")
    option("--baseline", type=path, required=True, help="başlangıç ağı")
    option("--output", type=path, required=True, help="en iyi ağ; adaylar yanına yazılır")
    option("--batch-size", type=COUNT, default=8192, help="adım başına konum")
    option("--stage-a-steps", type=INDEX, default=750, help="A aşamasının adım sayısı")
    option("--stage-b-steps", type=INDEX, default=2500, help="B aşamasının adım sayısı")
    option("--stage-a-core-damp", type=SHARE, default=0.0, help=f"A: ilk {CORE} kanalın adım payı; 0: donuk, 1: serbest")
    option("--stage-b-core-damp", type=SHARE, default=0.5, help=f"B: ilk {CORE} kanalın adım payı; 0: donuk, 1: serbest")
    option("--max-abs-cp", type=COUNT, default=31_999, help="skoru bundan büyük konumları alma")
    option("--pred-scale-e", type=RATE, default=320.0, help="tahmin: e'ye 1 kazanma oranına denk gelen ağ skoru")
    option("--cp-scale-e", type=RATE, default=410.0, help="hedef: e'ye 1 kazanma oranına denk gelen binpack skoru")
    option("--wdl-lambda", type=SHARE, default=0.02, help="hedefe karışan oyun sonucunun payı")
    option("--draw-keep-prob", type=SHARE, default=0.35, help="eşit ve berabere konumların alınan payı")
    option("--mat-unit", type=COUNT, default=150, help="bir piyonluk üstünlüğün binpack skoru")
    option("--val-chunks", type=COUNT, default=32, help="doğrulamaya ayrılan son parça sayısı")
    option("--max-val", type=COUNT, default=100_000, help="en çok doğrulama konumu")
    option("--pool-cap", type=COUNT, default=524_288, help="konumların çekildiği karışık havuzun boyutu")
    option("--workers", type=COUNT, default=4, help="okuyucu iş parçacığı sayısı")
    option("--deep-l2-weight", type=RATIO, default=5e-4, help="derin çıktının büyüklük cezası")
    option("--zmean-weight", type=RATIO, default=5e-3, help="derin çıktının kova ortalaması cezası")
    option("--stage-a-ft-lr", type=RATE, default=3e-3, help="A: ilk katmanın öğrenme oranı")
    option("--stage-a-fb-lr", type=RATE, default=2e-3, help="A: ilk katman biaslarının öğrenme oranı")
    option("--stage-a-ow-lr", type=RATE, default=2.5e-3, help="A: çıkış ağırlıklarının öğrenme oranı")
    option("--stage-a-ob-lr", type=RATE, default=1.5e-3, help="A: çıkış biaslarının öğrenme oranı")
    option("--stage-a-deep-lr", type=RATE, default=2e-3, help="A: derin başlığın öğrenme oranı")
    option("--stage-b-ft-lr", type=RATE, default=1e-3, help="B: ilk katmanın öğrenme oranı")
    option("--stage-b-fb-lr", type=RATE, default=8e-4, help="B: ilk katman biaslarının öğrenme oranı")
    option("--stage-b-ow-lr", type=RATE, default=1e-3, help="B: çıkış katmanının öğrenme oranı")
    option("--stage-b-deep-lr", type=RATE, default=1.5e-3, help="B: derin başlığın öğrenme oranı")
    option("--min-lr", type=RATIO, default=3e-5, help="B: öğrenme oranlarının son değeri")
    option("--deep-wd", type=RATIO, default=1e-4, help="derin başlığın ağırlık azaltması")
    option("--grad-clip", type=RATE, default=2.0, help="gradyan normunun üst sınırı")
    option("--device", **DEVICE)
    option("--seed", type=INDEX, default=501, help="rastgelelik tohumu")
    option("--verbose", action="store_true", help="ilerlemeyi yaz")
    args = parser.parse_args()
    return run(lambda: train(args))


if __name__ == "__main__":
    raise SystemExit(main())
