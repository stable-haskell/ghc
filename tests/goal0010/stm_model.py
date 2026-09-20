# SPDX-License-Identifier: Apache-2.0
"""Independent STM reference model (Goal 0010).

Serializability oracle for single-capability validate/commit/retry/orElse.
Does not model reachability classification (Goal 0012).
"""
from __future__ import annotations

from dataclasses import dataclass, field
from typing import Any, Callable


@dataclass
class TVarModel:
    version: int = 1
    value: Any = None
    watchers: list[int] = field(default_factory=list)  # fiber ids


@dataclass
class Txn:
    reads: dict[int, tuple[int, Any]] = field(default_factory=dict)  # tvar id -> (ver, val)
    writes: dict[int, Any] = field(default_factory=dict)
    retry: bool = False


class StmModel:
    def __init__(self) -> None:
        self.tvars: dict[int, TVarModel] = {}
        self.next_id = 1
        self.trace: list[str] = []
        self.blocked: dict[int, int] = {}  # fiber -> tvar

    def new_tvar(self, value: Any) -> int:
        tid = self.next_id
        self.next_id += 1
        self.tvars[tid] = TVarModel(value=value)
        self.trace.append("stm-new")
        return tid

    def _read(self, txn: Txn, tid: int) -> Any:
        if tid in txn.writes:
            self.trace.append("stm-read")
            return txn.writes[tid]
        if tid not in txn.reads:
            tv = self.tvars[tid]
            txn.reads[tid] = (tv.version, tv.value)
        self.trace.append("stm-read")
        return txn.reads[tid][1]

    def _write(self, txn: Txn, tid: int, value: Any) -> None:
        if tid not in txn.reads and tid not in txn.writes:
            tv = self.tvars[tid]
            txn.reads[tid] = (tv.version, tv.value)
        txn.writes[tid] = value

    def atomically(self, fiber: int, body: Callable[[Txn], None]) -> str:
        txn = Txn()
        try:
            body(txn)
        except _Retry:
            txn.retry = True
        if txn.retry:
            for tid in txn.reads:
                self.tvars[tid].watchers.append(fiber)
                self.blocked[fiber] = tid
                self.trace.append("stm-retry")
            return "RETRY"
        for tid, (ver, _) in txn.reads.items():
            if self.tvars[tid].version != ver:
                self.trace.append("stm-abort")
                return "ABORTED"
        for tid, value in txn.writes.items():
            tv = self.tvars[tid]
            tv.version += 1
            tv.value = value
            self.trace.append("stm-write")
            for w in list(tv.watchers):
                tv.watchers.remove(w)
                self.blocked.pop(w, None)
                self.trace.append("stm-wake")
        self.trace.append("stm-commit")
        return "COMMITTED"

    def or_else(
        self,
        fiber: int,
        left: Callable[[Txn], None],
        right: Callable[[Txn], None],
    ) -> str:
        left_txn = Txn()
        try:
            left(left_txn)
        except _Retry:
            left_txn.retry = True
        if not left_txn.retry:
            return self._commit(left_txn)

        self.trace.append("stm-orelse")
        right_txn = Txn()
        try:
            right(right_txn)
        except _Retry:
            right_txn.retry = True
        if not right_txn.retry:
            return self._commit(right_txn)

        # union reads, park
        for tid in set(left_txn.reads) | set(right_txn.reads):
            self.tvars[tid].watchers.append(fiber)
            self.blocked[fiber] = tid
            self.trace.append("stm-retry")
        return "RETRY"

    def _commit(self, txn: Txn) -> str:
        for tid, (ver, _) in txn.reads.items():
            if self.tvars[tid].version != ver:
                self.trace.append("stm-abort")
                return "ABORTED"
        for tid, value in txn.writes.items():
            tv = self.tvars[tid]
            tv.version += 1
            tv.value = value
            self.trace.append("stm-write")
            for w in list(tv.watchers):
                tv.watchers.remove(w)
                self.blocked.pop(w, None)
                self.trace.append("stm-wake")
        self.trace.append("stm-commit")
        return "COMMITTED"

    def cancel(self, fiber: int) -> None:
        tid = self.blocked.pop(fiber, None)
        if tid is None:
            return
        tv = self.tvars[tid]
        if fiber in tv.watchers:
            tv.watchers.remove(fiber)
            self.trace.append("stm-cancel-watch")


class _Retry(Exception):
    pass


def retry() -> None:
    raise _Retry()
