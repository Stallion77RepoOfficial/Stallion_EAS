"""The engine's network as a PyTorch model that trains on its own quantized forward pass."""

from __future__ import annotations

from pathlib import Path
from typing import Any, Iterable, Mapping, NamedTuple

import numpy as np
import torch
from torch import Tensor, nn
from torch.nn import functional

from nnue import BASE_TABLES, DEEP_TABLES, ENGINE, LN10, QAB, Network, write_network
import sbin_tool

TABLES = {table.name: table for table in BASE_TABLES + DEEP_TABLES}
DEEP = tuple(table.name for table in DEEP_TABLES)
SCALES = {name: table.scale for name, table in TABLES.items()}
BATCH = 4096  # positions per batch where nothing is trained

# Largest magnitudes while training. All are within the engine's limits; the first ones
# also keep the sums over a board inside int16.
TRAINING_LIMITS = {
    "embedding.weight": 1.75, "feature_bias": 3.0, "output_weights": 127 / SCALES["output_weights"], "output_biases": 3.0,
    "l2_weight": 127 / SCALES["l2_weight"], "l2_bias": 4.0,
    "l3_weight": 127 / SCALES["l3_weight"], "l3_bias": 4.0, "l4_weight": 6.0,
}


class FeatureTransformer(torch.autograd.Function):
    """Sum of the active rows as the file stores them; the gradient belongs to the float weights."""

    @staticmethod
    def forward(ctx: Any, weight: Tensor, indices: Tensor, offsets: Tensor, t_bags: Tensor, t_offsets: Tensor) -> Tensor:
        ctx.save_for_backward(t_bags, t_offsets)
        return functional.embedding_bag(indices, (weight * ENGINE.qa).round_(), offsets, mode="sum",
                                        include_last_offset=True)

    @staticmethod
    def backward(ctx: Any, grad: Tensor) -> tuple[Tensor | None, ...]:
        t_bags, t_offsets = ctx.saved_tensors
        rows = functional.embedding_bag(t_bags, grad.contiguous(), t_offsets, mode="sum", include_last_offset=True)
        return rows.mul_(ENGINE.qa), None, None, None, None


def _through(value: Tensor, exact: Tensor) -> Tensor:
    """The exact integer result with the gradient of the smooth value."""
    return value + (exact - value).detach()


def _rounded(value: Tensor) -> Tensor:
    return _through(value, value.round())


class Model(nn.Module):
    """Parameters are the file's coefficients divided by their scale, so 1.0 is a full activation or a logit."""

    def __init__(self, deep: bool) -> None:
        super().__init__()
        self.deep = deep
        self.embedding = nn.EmbeddingBag(ENGINE.features, ENGINE.hidden,
                                         _weight=torch.randn(ENGINE.features, ENGINE.hidden) * 0.02)
        self.feature_bias = nn.Parameter(torch.zeros(ENGINE.hidden))
        self.output_weights = nn.Parameter(torch.randn(ENGINE.outputs, 2 * ENGINE.hidden) * 0.02)
        self.output_biases = nn.Parameter(torch.zeros(ENGINE.outputs))
        if deep:  # its output starts at zero, behind layers that can learn
            self.l2_weight = nn.Parameter(torch.randn(ENGINE.outputs, ENGINE.l2, 2 * ENGINE.deep_slice) * 0.08)
            self.l2_bias = nn.Parameter(torch.full((ENGINE.outputs, ENGINE.l2), 0.1))
            self.l3_weight = nn.Parameter(torch.randn(ENGINE.outputs, ENGINE.l3, ENGINE.l2) * 0.2)
            self.l3_bias = nn.Parameter(torch.full((ENGINE.outputs, ENGINE.l3), 0.1))
            self.l4_weight = nn.Parameter(torch.zeros(ENGINE.outputs, ENGINE.l3))

    def _stored(self, name: str) -> Tensor:
        """A parameter as the integers of the file."""
        return _rounded(getattr(self, name) * SCALES[name])

    def activation(self, indices: Tensor, offsets: Tensor, t_bags: Tensor, t_offsets: Tensor) -> Tensor:
        """Clipped hidden layer, 0..QA: the rows of the side to move, then those of the other side."""
        accumulator = FeatureTransformer.apply(self.embedding.weight, indices, offsets, t_bags, t_offsets)
        return (accumulator + self._stored("feature_bias")).clamp(0, ENGINE.qa)

    def skip_units(self, activation: Tensor, buckets: Tensor) -> Tensor:
        """Output of the squared activations, in units of output_biases."""
        us, them = activation.square().chunk(2)
        weights = self._stored("output_weights")
        every = functional.linear(us, weights[:, :ENGINE.hidden]) + functional.linear(them, weights[:, ENGINE.hidden:])
        total = every.gather(1, buckets.unsqueeze(1)).squeeze(1) / ENGINE.qa
        return _through(total, total.trunc()) + self._stored("output_biases")[buckets]

    def deep_inputs(self, activation: Tensor) -> Tensor:
        """The u8 inputs of the deep head."""
        inputs = activation[:, :ENGINE.deep_slice].square() / 512
        return torch.cat(_through(inputs, inputs.floor()).chunk(2), dim=1)

    def deep_units(self, inputs: Tensor, buckets: Tensor) -> Tensor:
        """Output of the deep head, in units of output_biases."""
        def layer(x: Tensor, name: str) -> Tensor:
            weight = self._stored(f"{name}_weight")
            every = functional.linear(x, weight.flatten(0, 1)).view(len(x), ENGINE.outputs, -1)
            picked = every.gather(1, buckets.view(-1, 1, 1).expand(-1, 1, every.shape[2])).squeeze(1)
            total = (picked + self._stored(f"{name}_bias")[buckets]) / 64
            return _through(total.clamp(0, 127), total.floor().clamp(0, 127))

        return (layer(layer(inputs, "l2"), "l3") * self._stored("l4_weight")[buckets]).sum(dim=1)

    @staticmethod
    def logits(units: Tensor) -> Tensor:
        """The engine's evaluation of an output, as the logit of the expected score."""
        cp = units * ENGINE.scale / QAB
        return _through(cp, cp.trunc()).clamp(-ENGINE.max_eval, ENGINE.max_eval) * (LN10 / ENGINE.scale)

    def forward_with_deep(self, indices: Tensor, offsets: Tensor, t_bags: Tensor, t_offsets: Tensor,
                          buckets: Tensor) -> tuple[Tensor, Tensor]:
        activation = self.activation(indices, offsets, t_bags, t_offsets)
        deep = self.deep_units(self.deep_inputs(activation), buckets)
        return self.logits(self.skip_units(activation, buckets) + deep), deep

    def forward(self, indices: Tensor, offsets: Tensor, t_bags: Tensor, t_offsets: Tensor, buckets: Tensor) -> Tensor:
        if self.deep:
            return self.forward_with_deep(indices, offsets, t_bags, t_offsets, buckets)[0]
        return self.logits(self.skip_units(self.activation(indices, offsets, t_bags, t_offsets), buckets))


State = dict[str, Tensor]


def pick_device(name: str) -> torch.device:
    """The named device; auto is the fastest one of this machine."""
    if name == "auto":
        name = "cuda" if torch.cuda.is_available() else "mps" if torch.backends.mps.is_available() else "cpu"
    return torch.device(name)


# Network files

def load_model(path: Path, deep: bool = False) -> Model:
    """The model of a network file; deep adds a silent deep head to a network without one."""
    network = Network(path)
    model = Model(deep or network.deep)
    parameters = dict(model.named_parameters())
    with torch.no_grad():
        for name, table in network.tables.items():
            if name == "l2_weight":  # back to (bucket, neuron, input)
                table = table.transpose(0, 2, 1, 3).reshape(parameters[name].shape)
            parameters[name].copy_(torch.from_numpy(np.divide(table, SCALES[name], dtype=np.float32)))
    return model


def from_state(state: Mapping[str, Tensor]) -> Model:
    """The model that a state_dict belongs to."""
    model = Model("l2_weight" in state)
    model.load_state_dict(state)
    return model


def export_network(state: Mapping[str, Tensor], path: Path) -> None:
    """Rounds a model's parameters to the engine's integers and writes the network."""
    tables = {}
    for name, values in state.items():
        exact = np.rint(values.cpu().numpy().astype(np.float64) * SCALES[name])
        if name == "l2_weight":  # grouped by four inputs
            exact = exact.reshape(*exact.shape[:2], -1, 4).transpose(0, 2, 1, 3)
        tables[name] = np.ascontiguousarray(exact, TABLES[name].dtype)
        if not np.array_equal(tables[name], exact):
            raise OverflowError(f"NNUE parametresi {TABLES[name].dtype} ile temsil edilemiyor: {name}")
    write_network(path, tables)


# Predictions

def tensors(batch: sbin_tool.Batch, device: torch.device) -> list[Tensor]:
    """A batch on the device: the inputs of the model, then the targets."""
    return [torch.from_numpy(array).to(device) for array in batch.arrays()]


@torch.no_grad()
def expected_scores(model: Model, records: np.ndarray) -> np.ndarray:
    """The network's expected score of the side to move for each record."""
    device = model.feature_bias.device
    return np.concatenate([torch.sigmoid(model(*tensors(batch, device)[:-1]))[:batch.valid].cpu().numpy()
                           for batch in sbin_tool.batches(records, np.arange(len(records)), BATCH)])


def label_with_network(records: np.ndarray, network: Path, device_name: str) -> None:
    """Sets the labels to the network's own predictions, which training then holds in place."""
    device = pick_device(device_name)
    scores = expected_scores(load_model(network).to(device), records)
    records["wdl"] = np.rint(sbin_tool.for_white(records, scores, 1) * 65535)
    if device.type == "mps":
        torch.mps.empty_cache()


class Losses(NamedTuple):
    """Means over some positions."""

    entropy: float  # cross entropy of the expected scores
    floor: float    # its smallest possible value
    square: float   # squared error


@torch.no_grad()
def evaluate(model: Model, batches: Iterable[sbin_tool.Batch], logit_scale: float = 1.0) -> Losses:
    device = model.feature_bias.device
    totals, count = torch.zeros(3, device=device), 0
    for batch in batches:
        *inputs, targets = tensors(batch, device)
        logits, targets = model(*inputs)[:batch.valid] * logit_scale, targets[:batch.valid]
        totals += torch.stack((functional.binary_cross_entropy_with_logits(logits, targets, reduction="sum"),
                               functional.binary_cross_entropy(targets, targets, reduction="sum"),
                               (torch.sigmoid(logits) - targets).square().sum()))
        count += batch.valid
    return Losses(*(totals / count).tolist())


# Training

def cpu_state(model: Model) -> State:
    return {name: value.detach().cpu().clone() for name, value in model.state_dict().items()}


class Average:
    """Mean of several states of a model."""

    def __init__(self, *states: State) -> None:
        self.total: State | None = None
        self.count = 0
        for state in states:
            self.add(state)

    def add(self, state: State) -> None:
        self.total = state if self.total is None else {name: self.total[name] + state[name] for name in state}
        self.count += 1

    def state(self) -> State:
        return {name: value / self.count for name, value in self.total.items()}


def adamw(model: Model, rates: Mapping[str, float], decay: Mapping[str, float]) -> torch.optim.Optimizer:
    """An optimizer of the parameters that have a learning rate; the others stay as they are."""
    for name, parameter in model.named_parameters():
        parameter.requires_grad_(name in rates)
    return torch.optim.AdamW([{"params": [model.get_parameter(name)], "lr": rate, "initial_lr": rate,
                               "weight_decay": decay.get(name, 0.0)} for name, rate in rates.items()], fused=True)


def scale_learning_rates(optimizer: torch.optim.Optimizer, factor: float, lowest: float = 0.0) -> None:
    """Rates between the lowest one (factor 0) and the initial ones (factor 1)."""
    for group in optimizer.param_groups:
        group["lr"] = lowest + (group["initial_lr"] - lowest) * factor


@torch.no_grad()
def clamp_parameters(model: Model) -> None:
    """Keeps the parameters that the last step trained within TRAINING_LIMITS."""
    for name, parameter in model.named_parameters():
        if parameter.grad is not None:
            parameter.clamp_(-TRAINING_LIMITS[name], TRAINING_LIMITS[name])


def deep_penalty(deep: Tensor, buckets: Tensor, square_weight: float, mean_weight: float) -> Tensor:
    """Keeps the deep head small, and zero on average in every output bucket."""
    pawns = deep * (ENGINE.scale / QAB / 100)
    empty = torch.zeros(ENGINE.outputs, device=deep.device)
    counts = empty.index_add(0, buckets, torch.ones_like(pawns))
    means = empty.index_add(0, buckets, pawns) / counts.clamp(min=1)
    return square_weight * pawns.square().mean() + mean_weight * means.square().sum() / counts.count_nonzero()
