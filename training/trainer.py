"""Training of engine networks on SBIN datasets."""

from __future__ import annotations

from argparse import Namespace
import hashlib
import math
from pathlib import Path
import shutil
import time
from typing import Any, Callable

import numpy as np
import torch
from torch.nn import functional

from files import atomic_json, atomic_path, file_identity, require_file
from nnue import ENGINE, Network, describe
import nnue_model
from nnue_model import Average, Model, State
import sbin_tool
from sbin_tool import Dataset

# Changes with the arithmetic of the model; a checkpoint does not continue a run of another version.
TRAINING_VERSION = "qat-i16-i32-v4"


# Validation split

def _components(*labelings: np.ndarray) -> np.ndarray:
    """A number for every row, equal for rows that a chain of equal labels connects."""
    labelings = tuple(np.unique(labels, return_inverse=True)[1] for labels in labelings)
    component = np.arange(len(labelings[0]))
    while True:
        before = component
        for labels in labelings:
            lowest = np.full(labels.max() + 1, len(labels))
            np.minimum.at(lowest, labels, component)
            component = lowest[labels]
        if np.array_equal(component, before):
            return component


def split_rows(dataset: Dataset, share: float) -> tuple[np.ndarray, np.ndarray]:
    """Rows for training and for validation.

    Positions that look the same to the network, and opening families, stay on one side, also when
    only other rows connect them. If the dataset has teacher labels, only those validate.
    """
    keys = sbin_tool.group_keys(dataset.records)
    if dataset.groups is not None:
        component = _components(dataset.groups, keys)
        lowest = np.full(len(keys), np.iinfo(np.uint64).max, np.uint64)
        np.minimum.at(lowest, component, keys)
        # The lowest key as it is would send most large families to validation.
        for row in np.unique(component):
            digest = hashlib.blake2b(int(lowest[row]).to_bytes(8, "little"), digest_size=8).digest()
            lowest[row] = int.from_bytes(digest, "little")
        keys = lowest[component]
    held_out = keys >> np.uint64(32) < np.uint64(int(share * 2**32))
    validation = held_out
    if dataset.kinds is not None and (dataset.kinds > 0).any():
        validation = held_out & (dataset.kinds > 0)
    return np.flatnonzero(~held_out), np.flatnonzero(validation)


# Training

@torch.no_grad()
def _wake_channels(model: Model) -> None:
    """Gives random inputs to channels without any weight; what the network computes stays the same."""
    used = model.output_weights.view(ENGINE.outputs, 2, ENGINE.hidden).ne(0).any(dim=1).any(dim=0)
    if model.deep:
        inputs = model.l2_weight.view(-1, 2, ENGINE.deep_slice).ne(0).any(dim=1).any(dim=0)
        used[:ENGINE.deep_slice] |= inputs
    idle = ~used & model.feature_bias.eq(0) & model.embedding.weight.eq(0).all(dim=0)
    if idle.any():
        noise = torch.randn(ENGINE.features, int(idle.sum())) * 0.02
        model.embedding.weight[:, idle] = noise.to(model.embedding.weight.device)


def _optimizer(args: Namespace, model: Model) -> torch.optim.Optimizer:
    rates = {}
    for name, _ in model.named_parameters():
        first_layer = name in ("embedding.weight", "feature_bias")
        if not (args.freeze_bias and name.endswith(("bias", "biases")) or args.freeze_head and not first_layer):
            rates[name] = args.lr if first_layer else args.head_lr or args.lr
    tuning = args.resume or args.warm_start
    return nnue_model.adamw(model, rates, {} if tuning else dict.fromkeys(rates, 1e-5))


def network_output(path: Path) -> Path:
    if path.suffix != ".nnue":
        raise ValueError(f"Ağ çıktısının uzantısı .nnue olmalı: {path}")
    return path


class Candidates:
    """Networks of one run, written beside its output; the one with the lowest loss becomes the output."""

    def __init__(self, output: Path, device: torch.device, assess: Callable[[Model], tuple[float, dict[str, Any]]]) -> None:
        self.output, self.device, self.assess = network_output(output), device, assess
        self.reports: dict[str, dict[str, Any]] = {}

    def _path(self, name: str) -> Path:
        return self.output.with_name(f"{self.output.stem}-{name}.nnue")

    def add(self, name: str, state: State) -> float:
        """The loss of a new candidate."""
        loss, details = self.assess(nnue_model.from_state(state).to(self.device))
        nnue_model.export_network(state, self._path(name))
        self.reports[name] = {"loss": loss, **details, **describe(Network(self._path(name)))}
        return loss

    def publish(self, report: dict[str, Any]) -> None:
        """Copies the best candidate to the output, and writes what is known about all of them."""
        best = min(self.reports, key=lambda name: self.reports[name]["loss"])
        with atomic_path(self.output) as temporary:
            shutil.copyfile(self._path(best), temporary)
        atomic_json(self.output.with_suffix(".metrics.json"), {**report, "selected": best, "candidates": self.reports})
        first = next(iter(self.reports.values()))["loss"]
        print(f"{self.output}: {best}, doğrulama kaybı {first:.6f} → {self.reports[best]['loss']:.6f}")


def _start_model(args: Namespace) -> Model:
    """A new network, an engine network, or the best network of an earlier run in full precision."""
    if args.warm_start:
        return nnue_model.from_state(torch.load(args.warm_start, map_location="cpu", weights_only=True)["best_model"])
    if args.resume:
        return nnue_model.load_model(args.resume)
    return Model(deep=False)


def train(args: Namespace) -> None:
    """Trains a network and writes the best one for the engine, with a checkpoint beside it."""
    if args.resume and args.warm_start:
        raise ValueError("--resume ve --warm-start birlikte kullanılamaz.")
    source = require_file(args.dataset, "Eğitim veri seti")
    output = network_output(args.output)
    checkpoint = output.with_suffix(".pt")
    torch.manual_seed(args.seed)
    device = nnue_model.pick_device(args.device)
    dataset = sbin_tool.read_dataset(source)
    training, validation = split_rows(dataset, args.validation)
    steps = len(training) // args.batch_size
    if not steps or not len(validation):
        raise ValueError(f"Veri yetersiz: {len(training):,} eğitim ve {len(validation):,} doğrulama konumu; "
                         "--validation ve --batch-size değerlerini gözden geçirin.")
    settings = {"dataset": file_identity(source), "training_version": TRAINING_VERSION,
                "split": hashlib.sha256(np.concatenate((training, validation))).hexdigest(),
                **{name: getattr(args, name) for name in ("seed", "batch_size", "lr", "head_lr", "epochs", "feature_dropout",
                                                          "freeze_bias", "freeze_head", "swa")}}

    def loss_of(model: Model) -> float:
        return nnue_model.evaluate(model, sbin_tool.batches(dataset.records, validation, args.batch_size)).entropy

    history: list[dict[str, Any]] = []
    average, stale = Average(), 0  # epochs without an improvement
    if args.resume and args.resume.suffix == ".pt":
        saved = torch.load(args.resume, map_location="cpu", weights_only=True)
        changed = [name for name, value in settings.items() if saved["settings"][name] != value]
        if changed:
            raise ValueError(f"Checkpoint farklı ayarlarla üretilmiş ({', '.join(changed)}); "
                             "yeni ayarlarla başlamak için --warm-start kullanın.")
        model = nnue_model.from_state(saved["model"]).to(device)
        optimizer = _optimizer(args, model)
        optimizer.load_state_dict(saved["optimizer"])
        torch.set_rng_state(saved["rng_state"])
        history, stale = saved["history"], saved["stale_epochs"]
        average.total, average.count = saved["average"], saved["averaged_epochs"]
        best, best_loss = saved["best_model"], saved["best_validation"]
    else:
        model = _start_model(args).to(device)
        optimizer = _optimizer(args, model)
        _wake_channels(model)
        best, best_loss = nnue_model.cpu_state(model), loss_of(model)
        if args.verbose:
            print(f"Başlangıç kuantize doğrulama kaybı={best_loss:.6f}", flush=True)
    nnue_model.export_network(best, output)

    def save() -> None:
        with atomic_path(checkpoint) as temporary:
            torch.save({"settings": settings, "model": model.state_dict(), "optimizer": optimizer.state_dict(),
                        "rng_state": torch.get_rng_state(), "history": history, "stale_epochs": stale,
                        "average": average.total, "averaged_epochs": average.count,
                        "best_model": best, "best_validation": best_loss}, temporary)

    for epoch in range(len(history), args.epochs):
        if stale >= args.patience:
            break
        started = time.perf_counter()
        order = training[np.random.default_rng(args.seed + epoch).permutation(len(training))]
        total = torch.zeros((), device=device)
        for step, batch in enumerate(sbin_tool.batches(dataset.records, order, args.batch_size, drop_last=True,
                                                       dropout=args.feature_dropout, seed=(args.seed + epoch) * steps)):
            progress = (epoch * steps + step) / (args.epochs * steps)
            nnue_model.scale_learning_rates(optimizer, 0.5 * (1 + math.cos(math.pi * progress)))
            *inputs, targets = nnue_model.tensors(batch, device)
            loss = functional.binary_cross_entropy_with_logits(model(*inputs), targets)
            optimizer.zero_grad(set_to_none=True)
            loss.backward()
            optimizer.step()
            nnue_model.clamp_parameters(model)
            total += loss.detach()
            if args.verbose and (step + 1) % max(1, steps // 20) == 0:
                print(f"  [Epoch {epoch + 1}/{args.epochs}] {step + 1:,}/{steps:,} loss={total.item() / (step + 1):.6f}",
                      flush=True)
        loss_value = loss_of(model)
        if not math.isfinite(total.item() + loss_value):
            raise RuntimeError("Eğitim sonlu olmayan kayıp üretti.")
        speed = steps * args.batch_size / (time.perf_counter() - started)
        history.append({"epoch": epoch + 1, "train_loss": total.item() / steps, "validation_loss": loss_value,
                        "positions_per_second": round(speed)})
        stale = 0 if loss_value < best_loss else stale + 1
        if loss_value <= best_loss:  # an equal loss keeps the progress that the file's integers do not show yet
            best, best_loss = nnue_model.cpu_state(model), loss_value
            nnue_model.export_network(best, output)
        if args.swa and epoch + 1 >= args.epochs // 2:
            average.add(nnue_model.cpu_state(model))
        save()
        atomic_json(output.with_suffix(".metrics.json"), history)
        if args.verbose:
            print(f"Epoch {epoch + 1}/{args.epochs} train={total.item() / steps:.6f} validation={loss_value:.6f} "
                  f"{speed:,.0f} pos/s", flush=True)

    if average.count > 1:
        state = average.state()
        loss_value = loss_of(nnue_model.from_state(state).to(device))
        nnue_model.export_network(state, output.with_name(f"{output.stem}-swa.nnue"))
        if loss_value < best_loss:
            best, best_loss = state, loss_value
            nnue_model.export_network(best, output)
            save()
    print(f"{output}: doğrulama kaybı {best_loss:.6f}")
