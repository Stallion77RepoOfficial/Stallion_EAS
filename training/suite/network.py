"""The network editor: what each channel reads and says, and edited networks saved as candidates."""

from __future__ import annotations

from functools import cached_property, lru_cache
import json
from pathlib import Path
from typing import Any

import chess
import numpy as np

from engines import source_fingerprint
from files import file_sha256
from nnue import BASE_TABLES, DEEP_TABLES, ENGINE, QAB, Inference, Network, truncated_division, write_network
import sbin_tool
from store import Row
from workspace import Job, Workspace, network_sha256

KING_BUCKETS = ENGINE.features // 768
SQUARES_OF_BUCKET = [[chess.square_name(square) for square in chess.SQUARES
                      if sbin_tool.native().sbin_king_bucket(square) == bucket] for bucket in range(KING_BUCKETS)]
# Output buckets by the number of pieces: 23-32, 11-22 and 2-10.
PHASES = {"opening": slice(11, 16), "middlegame": slice(5, 11), "endgame": slice(0, 5)}
ZONES = (("Merkez (d4/e4/d5/e5)", slice(3, 5), slice(3, 5)), ("Geniş merkez (c3–f6)", slice(2, 6), slice(2, 6)),
         ("Vezir kanadı (a–c)", slice(0, 8), slice(0, 3)), ("Şah kanadı (f–h)", slice(0, 8), slice(5, 8)),
         ("1–2. yatay", slice(0, 2), slice(0, 8)), ("6–8. yatay", slice(5, 8), slice(0, 8)))
LIMITS = {table.name: table.limit for table in BASE_TABLES + DEEP_TABLES}
OPERATIONS = {
    "set_input": ("feature", "channel", "value"),
    "set_bias": ("channel", "value"),
    "set_output": ("bucket", "side", "channel", "value"),
    "set_output_bias": ("bucket", "value"),
    "scale_inputs": ("king_bucket", "piece", "channel", "percent"),
    "shift_inputs": ("king_bucket", "piece", "channel", "amount"),
    "silence": ("channel",),
    "clear": ("channel",),
    "copy": ("source", "target"),
    "swap": ("source", "target"),
    "split": ("source", "target"),
    "merge": ("source", "target"),
    "remix": ("seed", "max_outputs", "share", "noise"),
}
VALUES = {"feature": range(ENGINE.features), "channel": range(ENGINE.hidden), "source": range(ENGINE.hidden),
          "target": range(ENGINE.hidden), "bucket": range(ENGINE.outputs), "side": range(2), "piece": range(12),
          "king_bucket": range(KING_BUCKETS), "value": range(-32767, 32768), "percent": range(-400, 401),
          "amount": range(-512, 513), "seed": range(2**31), "max_outputs": range(17), "share": range(1, 91), "noise": range(17)}


def centipawns(raw: np.ndarray) -> np.ndarray:
    return truncated_division(raw * 100, ENGINE.normalization)


def _fitting(table: str, values: Any) -> np.ndarray:
    """The values, if the engine accepts them in this table."""
    values = np.asarray(values, np.int64)
    if np.abs(values).max() > LIMITS[table]:
        raise ValueError(f"Katsayı ±{LIMITS[table]} sınırını aşıyor.")
    return values


def _strongest(parts: np.ndarray) -> list[int]:
    """For each channel the number of its largest part, from 1; the number after the last one for a tie, 0 without any."""
    largest = parts.max(axis=0)
    winner = np.where((parts == largest).sum(axis=0) > 1, len(parts), parts.argmax(axis=0)) + 1
    return np.where(largest == 0, 0, winner).tolist()


class Draft(Network):
    """A private copy of a network with edits, which its file does not get."""

    def __init__(self, path: Path, operations: list[Row]) -> None:
        super().__init__(path, "c")
        self.path, self.operations = path, operations
        self.inputs, self.bias = self.tables["embedding.weight"], self.tables["feature_bias"]
        self.outputs = self.tables["output_weights"].reshape(ENGINE.outputs, 2, ENGINE.hidden)
        for operation in operations:
            self._apply(operation)

    # Edits

    def _apply(self, operation: Row) -> None:
        kind, fields = operation.get("kind"), {name: value for name, value in operation.items() if name != "kind"}
        if kind not in OPERATIONS or set(fields) != set(OPERATIONS[kind]):
            raise ValueError(f"Bilinmeyen veya eksik düzenleme: {operation}")
        for name, value in fields.items():
            if type(value) is not int or value not in VALUES[name]:
                raise ValueError(f"{name}: {VALUES[name][0]} ile {VALUES[name][-1]} arasında bir tamsayı gerekli.")
        if "source" in fields and fields["source"] == fields["target"]:
            raise ValueError("Kaynak ve hedef farklı kanallar olmalı.")
        getattr(self, f"_{kind}")(**fields)

    def _set_input(self, feature: int, channel: int, value: int) -> None:
        self.inputs[feature, channel] = _fitting("embedding.weight", value)

    def _set_bias(self, channel: int, value: int) -> None:
        self.bias[channel] = _fitting("feature_bias", value)

    def _set_output(self, bucket: int, side: int, channel: int, value: int) -> None:
        self.outputs[bucket, side, channel] = _fitting("output_weights", value)

    def _set_output_bias(self, bucket: int, value: int) -> None:
        self.tables["output_biases"][bucket] = _fitting("output_biases", value)

    def squares(self, king_bucket: int, piece: int, channel: int) -> np.ndarray:
        """The input weights of a channel for one piece on all squares."""
        start = (12 * king_bucket + piece) * 64
        return self.inputs[start:start + 64, channel]

    def _scale_inputs(self, king_bucket: int, piece: int, channel: int, percent: int) -> None:
        weights = self.squares(king_bucket, piece, channel)
        weights[:] = _fitting("embedding.weight", np.rint(weights * (percent / 100)))

    def _shift_inputs(self, king_bucket: int, piece: int, channel: int, amount: int) -> None:
        weights = self.squares(king_bucket, piece, channel)
        weights[:] = _fitting("embedding.weight", weights.astype(np.int64) + amount)

    def links(self, channel: int) -> np.ndarray:
        """The weights of a channel in the deep head: (bucket, neuron, side)."""
        links = np.zeros((ENGINE.outputs, ENGINE.l2, 2), np.int64)
        if self.deep and channel < ENGINE.deep_slice:
            for side, entry in enumerate((channel, channel + ENGINE.deep_slice)):
                links[..., side] = self.tables["l2_weight"][:, entry // 4, :, entry % 4]
        return links

    def _link_counts(self) -> np.ndarray:
        """How many weights every channel has in the deep head."""
        counts = np.zeros(ENGINE.hidden, np.int64)
        if self.deep:
            entries = np.count_nonzero(self.tables["l2_weight"], axis=(0, 2)).reshape(2, ENGINE.deep_slice)
            counts[:ENGINE.deep_slice] = entries.sum(axis=0)
        return counts

    def _set_links(self, channel: int, links: np.ndarray) -> None:
        if self.deep and channel < ENGINE.deep_slice:
            for side, entry in enumerate((channel, channel + ENGINE.deep_slice)):
                self.tables["l2_weight"][:, entry // 4, :, entry % 4] = _fitting("l2_weight", links[..., side])
        elif links.any():
            raise ValueError(f"Derin başlığa yalnızca ilk {ENGINE.deep_slice} kanal bağlanabilir.")

    def _silence(self, channel: int) -> None:
        """A channel that nothing reads: the evaluation without it."""
        self.outputs[..., channel] = 0
        self._set_links(channel, np.zeros_like(self.links(channel)))

    def _clear(self, channel: int) -> None:
        self._silence(channel)
        self.inputs[:, channel] = self.bias[channel] = 0

    def _copy(self, source: int, target: int) -> None:
        for table in (self.inputs, self.bias, self.outputs):
            table[..., target] = table[..., source]
        self._set_links(target, self.links(source))

    def _swap(self, source: int, target: int) -> None:
        links = self.links(source), self.links(target)
        for table in (self.inputs, self.bias, self.outputs):
            table[..., [source, target]] = table[..., [target, source]]
        self._set_links(source, links[1])
        self._set_links(target, links[0])

    def _split(self, source: int, target: int) -> None:
        """Hands half of the output weights to an unused channel with the same inputs; no evaluation changes."""
        if self.outputs[..., target].any() or self.links(target).any():
            raise ValueError("Bölmek için hedef kanalın hiçbir çıkışı olmamalı.")
        outputs = self.outputs[..., source].copy()
        self.inputs[:, target], self.bias[target] = self.inputs[:, source], self.bias[source]
        self.outputs[..., source] = truncated_division(outputs, 2)
        self.outputs[..., target] = outputs - self.outputs[..., source]

    def _merge(self, source: int, target: int) -> None:
        """Gives all output weights to one of two channels with the same inputs; no evaluation changes."""
        if self.bias[source] != self.bias[target] or not np.array_equal(self.inputs[:, source], self.inputs[:, target]):
            raise ValueError("Birleştirmek için iki kanalın bütün girişleri ve bias değeri aynı olmalı.")
        outputs = self.outputs[..., source].astype(np.int64) + self.outputs[..., target]
        self.outputs[..., target] = _fitting("output_weights", outputs)
        self._set_links(target, self.links(source) + self.links(target))
        self._clear(source)

    def _remix(self, seed: int, max_outputs: int, share: int, noise: int) -> None:
        """Mixes the inputs of strong channels into those with few output weights, which also take over
        half of a strong channel's weights where they have none."""
        outputs = self.outputs.reshape(-1, ENGINE.hidden)
        used = np.count_nonzero(outputs, axis=0)
        weak = np.flatnonzero((used <= max_outputs) & (self._link_counts() == 0))
        strong = np.flatnonzero((used > max(max_outputs, 8)) & (np.count_nonzero(np.abs(outputs) >= 2, axis=0) >= 4))
        if not len(weak) or len(strong) < 2:
            raise ValueError(f"Karıştırılacak kanal yok: en çok {max_outputs} çıkışlı {len(weak)} kanal, "
                             f"kaynak olabilecek {len(strong)} güçlü kanal var.")
        random, mixed = np.random.default_rng(seed), share / 100
        donors = random.permutation(strong)
        for number, channel in enumerate(weak):
            first, second = donors[number % len(donors)], donors[(7 * number + 13) % len(donors)]
            parts = ([(channel, 1 - mixed), (first, 0.7 * mixed), (second, 0.3 * mixed)] if used[channel]
                     else [(first, 1 - mixed), (second, mixed)])
            mixture = np.rint(sum(weight * self.inputs[:, part] for part, weight in parts))
            mixture += random.integers(-noise, noise + 1, len(mixture)) * (mixture != 0)
            self.bias[channel] = np.rint(sum(weight * self.bias[part] for part, weight in parts))
            self.inputs[:, channel] = _fitting("embedding.weight", mixture)
            taken = np.where(outputs[:, channel] == 0, truncated_division(outputs[:, first], 2), 0)
            outputs[:, channel] += taken
            outputs[:, first] -= taken

    # Views

    @cached_property
    def overview(self) -> Row:
        """For every channel its largest output weight, the number of its connections, and what dominates it."""
        weights, rows = np.abs(self.outputs.astype(np.int64)), self.inputs.reshape(KING_BUCKETS, 12, 64, ENGINE.hidden)
        gains = np.stack([np.maximum(rows[:, piece], 0).sum(axis=(0, 1)) for piece in range(12)])
        return {"largest": weights.max(axis=(0, 1)).tolist(),
                "connections": (np.count_nonzero(weights, axis=(0, 1)) + self._link_counts()).tolist(),
                "phase": _strongest(np.stack([weights[part].sum(axis=1).mean(axis=0) for part in PHASES.values()])),
                "side": _strongest(weights.sum(axis=0)), "piece": _strongest(gains[:6] + gains[6:])}

    def profile(self, channel: int) -> Row:
        """Sums of what one channel reads and of what it says."""
        weights = self.inputs[:, channel].astype(np.int64)
        outputs = self.outputs[..., channel].astype(np.int64)
        gains, losses = (np.maximum(sign * weights, 0).reshape(KING_BUCKETS, 12, 64) for sign in (1, -1))

        def sums(axes: tuple[int, int]) -> list[Row]:
            return [{"gain": int(gain), "loss": int(loss)} for gain, loss in zip(gains.sum(axis=axes), losses.sum(axis=axes))]

        pieces, buckets = weights.reshape(KING_BUCKETS, 12, 64), sums((1, 2))
        board = gains.sum(axis=(0, 1)).reshape(8, 8), losses.sum(axis=(0, 1)).reshape(8, 8)
        order = np.argsort(weights, kind="stable")
        return {
            "phases": {name: {"mean": float(np.abs(outputs[part]).sum(axis=1).mean()), "net": int(outputs[part].sum())}
                       for name, part in PHASES.items()},
            "sides": [{"total": int(np.abs(side).sum()), "net": int(side.sum())} for side in outputs.T],
            "pieces": [{**both, "min": int(pieces[:, piece].min()), "max": int(pieces[:, piece].max()),
                        "nonzero": int(np.count_nonzero(pieces[:, piece]))} for piece, both in enumerate(sums((0, 2)))],
            "zones": [{"name": name, "gain": int(board[0][ranks, files].sum()), "loss": int(board[1][ranks, files].sum()),
                       "squares": board[0][ranks, files].size} for name, ranks, files in ZONES],
            "king_buckets": sorted(({"bucket": bucket, **both} for bucket, both in enumerate(buckets)),
                                   key=lambda item: -item["gain"] - item["loss"])[:6],
            "features": [{"feature": int(feature), "weight": int(weights[feature])}
                         for feature in (*order[:-7:-1], *order[:6]) if weights[feature]],
        }

    def without_each(self, inference: Inference) -> np.ndarray:
        """The raw evaluation without each single channel."""
        deep = np.full(ENGINE.hidden, inference.deep)
        if self.deep:
            channels = np.arange(ENGINE.deep_slice)
            inputs = np.tile(inference.deep_inputs, (ENGINE.deep_slice, 1))
            inputs[channels, channels] = inputs[channels, channels + ENGINE.deep_slice] = 0
            deep[:ENGINE.deep_slice] = self.deep_head(inputs, inference.bucket)
        return self.raw(inference.terms.sum() - inference.terms, deep, inference.bucket)

    def position(self, fen: str, channel: int) -> Row:
        """The evaluation of a position, and the part of one channel in it; the side to move comes first."""
        board = require_board(fen)
        inference = self.infer(sbin_tool.pack_positions([(board.fen(), 0.5, 0)]), 0)
        raw = self.raw(inference.terms.sum(), inference.deep, inference.bucket)
        accumulator = inference.accumulator[:, channel]
        return {"white": board.turn, "in_check": board.is_check(), "bucket": inference.bucket, "raw": int(raw),
                "cp": int(centipawns(raw)), "deep_cp": int(centipawns(truncated_division(inference.deep * ENGINE.scale, QAB))),
                "terms": inference.terms.tolist(), "accumulator": accumulator.tolist(),
                "activation": (np.clip(accumulator, 0, ENGINE.qa) ** 2).tolist(),
                "features": [[{"feature": int(feature), "weight": int(self.inputs[feature, channel])} for feature in side]
                             for side in inference.features]}


def require_board(fen: str) -> chess.Board:
    board = chess.Board(fen)
    if not board.is_valid():
        raise ValueError("Geçerli bir satranç konumu (FEN) gerekli.")
    return board


# The editor

@lru_cache(maxsize=1)
def _draft(path: Path, sha256: str, operations: str) -> Draft:
    return Draft(path, json.loads(operations))


def selected(work: Workspace, selection: Row) -> tuple[Draft, str]:
    """The network a user has opened, with the edits, and the SHA256 it has without them."""
    path = work.network(selection["model_run_id"])
    sha256 = network_sha256(path)
    if selection["base_sha256"] not in (None, sha256):
        raise ValueError("Kaynak ağ bu arada değişti; düzenleyiciyi yeniden açın.")
    return _draft(path, sha256, json.dumps(selection["operations"])), sha256


def inspect(work: Workspace, selection: Row) -> Row:
    """Everything the editor shows about a network and one of its channels."""
    draft, sha256 = selected(work, selection)
    channel, king_bucket, piece = (selection[name] for name in ("channel", "king_bucket", "piece"))
    weights, links = draft.inputs[:, channel], draft.links(channel)
    return {"sha256": sha256, "engine_source": source_fingerprint(), "features": ENGINE.features, "channels": ENGINE.hidden,
            "king_buckets": SQUARES_OF_BUCKET, "overview": draft.overview, "channel": channel, "bias": int(draft.bias[channel]),
            "outputs": draft.outputs[..., channel].tolist(), "output_biases": draft.tables["output_biases"].tolist(),
            "links": np.abs(links).sum(axis=(1, 2)).tolist() if draft.deep else None,
            "inputs": {"min": int(weights.min()), "max": int(weights.max()), "nonzero": int(np.count_nonzero(weights)),
                       "squares": draft.squares(king_bucket, piece, channel).tolist()},
            "profile": draft.profile(channel),
            "position": draft.position(selection["fen"], channel) if selection["fen"] else None}


def engine_with(job: Job, draft: Draft, folder: Path) -> tuple[Path, str]:
    """An engine with this network inside, and the SHA256 of the network; with edits, both are made in `folder`."""
    if not draft.operations:
        return job.engine(draft.path), network_sha256(draft.path)
    network = folder / "draft.nnue"
    write_network(network, draft.tables)
    return job.engine(network, folder), file_sha256(network)


def edit(job: Job) -> None:
    """Saves an edited network as a candidate."""
    draft, sha256 = selected(job.work, job.config)
    job.work.snapshot(job.work.network(job.config["model_run_id"]))
    job.note("Ağırlıklar uygulanıyor.", baseline_sha256=sha256)
    candidate = job.folder / "candidate.nnue"
    write_network(candidate, draft.tables)
    if file_sha256(candidate) == sha256:
        raise ValueError("Düzenlemeler ağı değiştirmiyor.")
    job.note(None, candidate_sha256=file_sha256(candidate))
