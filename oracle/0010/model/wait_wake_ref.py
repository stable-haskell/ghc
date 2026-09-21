# SPDX-License-Identifier: Apache-2.0
"""Goal 0023 wait/wake reference model (INV-TEST-001, coordinator-owned).

FACT: Option 4 fiber rules (operator D2) — each fiber has one owning
capability; every cross-capability effect is a message through ``postToOwner``,
applied by the owner at a drain / semantic safe point. Shared objects share one
logical RTS object lock in this model (D2 first implementation).

FACT: MVar ops follow GHC ``PrimOps.cmm`` (MR-10): put-into-empty wakes all
queued readers then at most one taker (EMPTY after taker, FULL otherwise);
take refill from a putter leaves FULL; ``mvar_read`` head-inserts (LIFO among
readers). Separate take/put/read queues are equivalent to GHC's single queue.

HYPOTHESIS surface for layer-2 differential: a layer-2 RTS trace for a schedule
id must be one of the traces this model allows for that id (inclusion).

Seams (WE-11 / WE-17): ``park`` and ``postToOwner`` only. No production hooks.

Invariants checked here match protocol note r2 WD harness list as restated in
r3 (invariants 1–15). Implementation WPs must not edit this file.
"""
from __future__ import annotations

from dataclasses import dataclass, field
from enum import Enum, auto
from typing import Any, Callable, Iterable, Iterator, Optional


class FiberState(Enum):
    RUNNING = auto()
    BLOCKED = auto()
    READY = auto()
    DONE = auto()


class MsgKind(Enum):
    WAKEUP = auto()
    THROWTO = auto()
    BH_WAKE = auto()
    SHUTDOWN = auto()


class EdgeKind(Enum):
    MVAR = auto()
    STM = auto()
    TIMER = auto()
    NIO = auto()
    THROWTO = auto()
    BLACKHOLE = auto()


@dataclass
class TraceEvent:
    """One observed step. Layer-2 inclusion compares against these."""

    label: str
    fiber: Optional[int] = None
    detail: dict[str, Any] = field(default_factory=dict)


@dataclass
class Message:
    kind: MsgKind
    target: int
    value: Any = None
    token: int = 0
    exception: Any = None


@dataclass
class WaitEdge:
    kind: EdgeKind
    resource: str
    fiber: int
    token: int
    armed: bool = True


@dataclass
class Fiber:
    fid: int
    owner: int
    state: FiberState = FiberState.RUNNING
    token: int = 0
    reg: Any = None
    resume: Optional[str] = None
    edge: Optional[WaitEdge] = None
    on_runq: bool = False
    throwto_acks: list[str] = field(default_factory=list)
    unwinding: bool = False


@dataclass
class MVar:
    name: str
    cell: Any = None
    take_q: list[int] = field(default_factory=list)
    put_q: list[tuple[int, Any]] = field(default_factory=list)
    read_q: list[int] = field(default_factory=list)


@dataclass
class TVar:
    name: str
    value: Any = 0
    watchers: dict[int, set[str]] = field(default_factory=dict)  # fiber -> tvar names


@dataclass
class BlackHole:
    name: str
    result: Any = None
    published: bool = False
    waiters: list[int] = field(default_factory=list)
    effect_count: int = 0


class InvariantError(AssertionError):
    """Safety or liveness invariant violated."""


class WaitWakeRef:
    """Single-threaded executable reference model with explicit seams."""

    def __init__(self, n_caps: int = 2) -> None:
        self.n_caps = n_caps
        self.fibers: dict[int, Fiber] = {}
        self.inboxes: list[list[Message]] = [[] for _ in range(n_caps)]
        self.mvars: dict[str, MVar] = {}
        self.tvars: dict[str, TVar] = {}
        self.blackholes: dict[str, BlackHole] = {}
        self.nio_waiters: dict[str, list[int]] = {}
        self.next_token = 1
        self.trace: list[TraceEvent] = []
        self.put_values: list[Any] = []
        self.take_values: list[Any] = []
        self.in_flight: list[Any] = []
        self.steps = 0
        self._seam_hooks: list[Callable[[str, dict[str, Any]], None]] = []
        # Lock-interior bookkeeping (layer-3 static check inputs).
        self.lock_stack: list[int] = []  # object ids held
        self.lock_order_violations = 0
        self.ready_under_lock = 0

    # ---- registration -----------------------------------------------------

    def add_fiber(self, fid: int, owner: int) -> Fiber:
        f = Fiber(fid=fid, owner=owner % self.n_caps)
        self.fibers[fid] = f
        return f

    def add_mvar(self, name: str) -> MVar:
        mv = MVar(name=name)
        self.mvars[name] = mv
        return mv

    def add_tvar(self, name: str, value: Any = 0) -> TVar:
        tv = TVar(name=name, value=value)
        self.tvars[name] = tv
        return tv

    def add_blackhole(self, name: str) -> BlackHole:
        bh = BlackHole(name=name)
        self.blackholes[name] = bh
        return bh

    def on_seam(self, hook: Callable[[str, dict[str, Any]], None]) -> None:
        """Harness registers preemption only at park / postToOwner."""
        self._seam_hooks.append(hook)

    def _fire_seam(self, name: str, **detail: Any) -> None:
        for h in self._seam_hooks:
            h(name, detail)

    def _emit(self, label: str, fiber: Optional[int] = None, **detail: Any) -> None:
        self.trace.append(TraceEvent(label=label, fiber=fiber, detail=dict(detail)))

    def _fresh_token(self) -> int:
        t = self.next_token
        self.next_token += 1
        return t

    # ---- lock helpers (one RTS lock modelled as id 0; extras for order) ---

    def acquire(self, lock_id: int) -> None:
        if self.lock_stack and lock_id <= self.lock_stack[-1]:
            # WE-11: WD-4 set acquired in increasing id.
            if lock_id < self.lock_stack[-1]:
                self.lock_order_violations += 1
        self.lock_stack.append(lock_id)

    def release(self, lock_id: int) -> None:
        assert self.lock_stack and self.lock_stack[-1] == lock_id
        self.lock_stack.pop()

    # ---- seams ------------------------------------------------------------

    def park(self, fid: int, blocker: str, edge: WaitEdge) -> None:
        """WE-1 park seam. Preemption point for the controlled scheduler."""
        f = self.fibers[fid]
        assert f.state == FiberState.RUNNING
        tok = self._fresh_token()
        f.token = tok
        edge.token = tok
        f.edge = edge
        f.state = FiberState.BLOCKED
        f.on_runq = False
        self._emit("park", fid, blocker=blocker, kind=edge.kind.name, token=tok)
        self._fire_seam("park", fiber=fid, blocker=blocker, token=tok)

    def postToOwner(self, fid: int, msg: Message) -> None:
        """WE-3 postToOwner seam. Preemption point for the controlled scheduler."""
        assert msg.target == fid
        f = self.fibers[fid]
        self.inboxes[f.owner].append(msg)
        self._emit("postToOwner", fid, kind=msg.kind.name, token=msg.token)
        self._fire_seam("postToOwner", fiber=fid, kind=msg.kind.name, token=msg.token)

    def drain_owner(self, cap: int) -> int:
        """Apply every pending message for one capability (safe-point drain)."""
        applied = 0
        q = self.inboxes[cap]
        while q:
            msg = q.pop(0)
            self._apply(msg)
            applied += 1
        return applied

    def drain_all(self) -> int:
        total = 0
        for c in range(self.n_caps):
            total += self.drain_owner(c)
        return total

    def _apply(self, msg: Message) -> None:
        f = self.fibers[msg.target]
        if msg.kind == MsgKind.WAKEUP:
            if f.state == FiberState.BLOCKED and f.token == msg.token:
                # WE-2 / ADR 0013: payload before publish (state).
                if msg.value is not None:
                    f.reg = msg.value
                    # MVar hand-offs only: value was placed in in_flight by put.
                    if msg.value in self.in_flight:
                        self.in_flight.remove(msg.value)
                        self.take_values.append(msg.value)
                self._disarm_edge(f)
                self._ready(f)
                self._emit("wake_applied", f.fid, value=msg.value)
            else:
                # undeliverable — return value to in-flight if it was a hand-off
                if msg.value is not None and msg.value in self.in_flight:
                    pass  # stays in_flight for conservation
                self._emit("wake_lost", f.fid, token=msg.token)
            return
        if msg.kind == MsgKind.THROWTO:
            self._apply_throwto(f, msg)
            return
        if msg.kind == MsgKind.BH_WAKE:
            if f.state == FiberState.BLOCKED and f.token == msg.token:
                f.reg = msg.value
                self._disarm_edge(f)
                self._ready(f)
                self._emit("bh_wake_applied", f.fid)
            return
        if msg.kind == MsgKind.SHUTDOWN:
            if f.state == FiberState.BLOCKED:
                f.reg = ("closed", msg.value)
                self._disarm_edge(f)
                self._ready(f)
            return

    def _apply_throwto(self, f: Fiber, msg: Message) -> None:
        ack = "delivered" if f.state != FiberState.DONE else "target_done"
        if f.state == FiberState.DONE:
            # CC-4 / quiescence: sender parked on finished target becomes READY
            # via separate ack path; here we record the ack once.
            if ack not in f.throwto_acks:
                f.throwto_acks.append(ack)
            self._emit("throwto_ack", f.fid, ack=ack)
            self._ready_throwto_senders(f.fid)
            return
        if f.state == FiberState.BLOCKED and f.edge is not None:
            # cancel wait (WE-5 removed)
            self._unlink(f)
            f.unwinding = True
            f.reg = ("async", msg.exception)
            self._disarm_edge(f)
            self._ready(f)
            ack = "delivered"
        elif f.state == FiberState.READY or f.state == FiberState.RUNNING:
            f.unwinding = True
            ack = "delivered"
        if ack not in f.throwto_acks:
            f.throwto_acks.append(ack)
        self._emit("throwto_ack", f.fid, ack=ack)
        if ack == "delivered":
            self._ready_throwto_senders(f.fid)

    def _ready_throwto_senders(self, target: int) -> None:
        """Exactly-once: each sender BLOCKED on throwto:target becomes READY."""
        key = f"throwto:{target}"
        for s in self.fibers.values():
            if (
                s.state == FiberState.BLOCKED
                and s.edge is not None
                and s.edge.kind == EdgeKind.THROWTO
                and s.edge.resource == key
            ):
                self._disarm_edge(s)
                self._ready(s)

    def _ready(self, f: Fiber) -> None:
        if self.lock_stack:
            self.ready_under_lock += 1
        if f.state == FiberState.DONE:
            self._emit("ready_of_done", f.fid)
            raise InvariantError(f"ready refuses DONE (inv 5); fiber={f.fid}")
        if f.on_runq:
            raise InvariantError(f"double enqueue (inv 4); fiber={f.fid}")
        f.state = FiberState.READY
        f.on_runq = True
        self._emit("ready", f.fid)

    def dequeue_ready(self, fid: int) -> None:
        f = self.fibers[fid]
        assert f.state == FiberState.READY and f.on_runq
        f.on_runq = False
        f.state = FiberState.RUNNING
        self._emit("run", fid)

    def mark_done(self, fid: int) -> None:
        f = self.fibers[fid]
        f.state = FiberState.DONE
        f.on_runq = False
        if f.edge is not None and f.edge.armed:
            raise InvariantError(f"armed edge after DONE (inv 6); fiber={fid}")
        self._emit("done", fid)

    def _disarm_edge(self, f: Fiber) -> None:
        if f.edge is not None:
            f.edge.armed = False
            f.edge = None

    def _unlink(self, f: Fiber) -> None:
        if f.edge is None:
            return
        kind = f.edge.kind
        res = f.edge.resource
        if kind == EdgeKind.MVAR:
            mv = self.mvars[res]
            if f.fid in mv.take_q:
                mv.take_q.remove(f.fid)
            mv.put_q[:] = [(i, v) for (i, v) in mv.put_q if i != f.fid]
            if f.fid in mv.read_q:
                mv.read_q.remove(f.fid)
        elif kind == EdgeKind.STM:
            for tv in self.tvars.values():
                tv.watchers.pop(f.fid, None)
        elif kind == EdgeKind.BLACKHOLE:
            bh = self.blackholes[res]
            if f.fid in bh.waiters:
                bh.waiters.remove(f.fid)
        elif kind == EdgeKind.NIO:
            ws = self.nio_waiters.get(res, [])
            if f.fid in ws:
                ws.remove(f.fid)

    # ---- MVar operations (GHC PrimOps.cmm under one object lock) -----------
    #
    # Separate take/put/read queues are equivalent to GHC's single queue where
    # readers are head-inserted (LIFO among readers) and takers/putters are
    # tail FIFO. Put-into-empty serves all readers, then at most one taker;
    # leaves EMPTY if a taker was served, else FULL. Take refill from a putter
    # leaves FULL (PerformPut). Readers observe without consuming.

    def mvar_put(self, fid: int, name: str, value: Any) -> None:
        """Put under object lock; wake via postToOwner (no foreign fiber write)."""
        mv = self.mvars[name]
        lock_id = 1 + abs(hash(name)) % 1000
        self.acquire(lock_id)
        handoff: Optional[tuple[int, int, Any]] = None  # (tid, token, value)
        try:
            self.put_values.append(value)
            if mv.cell is not None:
                # FULL: park putter (tail FIFO).
                edge = WaitEdge(EdgeKind.MVAR, name, fid, 0)
                mv.put_q.append((fid, value))
                self.park(fid, f"mvar:{name}:put", edge)
                return
            # EMPTY: serve all readers, then at most one taker (GHC putMVarzh).
            readers = list(mv.read_q)
            mv.read_q.clear()
            for rid in readers:
                rf = self.fibers[rid]
                if rf.state == FiberState.BLOCKED:
                    # Readers observe without consuming the put value.
                    self.postToOwner(
                        rid, Message(MsgKind.WAKEUP, rid, value=value, token=rf.token)
                    )
            if mv.take_q:
                tid = mv.take_q.pop(0)
                t = self.fibers[tid]
                assert t.state == FiberState.BLOCKED
                self.in_flight.append(value)
                handoff = (tid, t.token, value)
                # Cell stays EMPTY after a taker hand-off.
                self._emit("mvar_put_handoff", fid, name=name, value=value, taker=tid)
            else:
                mv.cell = value
                self._emit("mvar_fill", fid, name=name, value=value)
                return
        finally:
            self.release(lock_id)
        if handoff is not None:
            tid, tok, v = handoff
            self.postToOwner(tid, Message(MsgKind.WAKEUP, tid, value=v, token=tok))

    def mvar_take(self, fid: int, name: str) -> None:
        mv = self.mvars[name]
        lock_id = 1 + abs(hash(name)) % 1000
        self.acquire(lock_id)
        try:
            if mv.cell is not None:
                v = mv.cell
                mv.cell = None
                self.take_values.append(v)
                # Refill from put_q if any — leave FULL (GHC PerformPut).
                # When the cell was FULL, takeQ/readQ must be empty.
                if mv.put_q:
                    pfid, pv = mv.put_q.pop(0)
                    mv.cell = pv
                    pf = self.fibers[pfid]
                    if pf.state == FiberState.BLOCKED:
                        self.postToOwner(
                            pfid, Message(MsgKind.WAKEUP, pfid, value=None, token=pf.token)
                        )
                f = self.fibers[fid]
                f.reg = v
                self._emit("mvar_take_imm", fid, name=name, value=v)
                return
            edge = WaitEdge(EdgeKind.MVAR, name, fid, 0)
            mv.take_q.append(fid)
            self.park(fid, f"mvar:{name}:take", edge)
        finally:
            self.release(lock_id)

    def mvar_read(self, fid: int, name: str) -> None:
        """readMVar: observe without consuming; LIFO among readers (head-insert)."""
        mv = self.mvars[name]
        lock_id = 1 + abs(hash(name)) % 1000
        self.acquire(lock_id)
        try:
            if mv.cell is not None:
                f = self.fibers[fid]
                f.reg = mv.cell
                self._emit("mvar_read_imm", fid, name=name, value=mv.cell)
                return
            edge = WaitEdge(EdgeKind.MVAR, name, fid, 0)
            mv.read_q.insert(0, fid)  # GHC: readers head-inserted
            self.park(fid, f"mvar:{name}:read", edge)
        finally:
            self.release(lock_id)

    def mvar_try_put(self, fid: int, name: str, value: Any) -> bool:
        """tryPutMVar: same hand-off as put when EMPTY; else False without parking."""
        mv = self.mvars[name]
        lock_id = 1 + abs(hash(name)) % 1000
        self.acquire(lock_id)
        handoff: Optional[tuple[int, int, Any]] = None
        try:
            if mv.cell is not None:
                self._emit("mvar_try_put_fail", fid, name=name)
                return False
            self.put_values.append(value)
            readers = list(mv.read_q)
            mv.read_q.clear()
            for rid in readers:
                rf = self.fibers[rid]
                if rf.state == FiberState.BLOCKED:
                    self.postToOwner(
                        rid, Message(MsgKind.WAKEUP, rid, value=value, token=rf.token)
                    )
            if mv.take_q:
                tid = mv.take_q.pop(0)
                t = self.fibers[tid]
                assert t.state == FiberState.BLOCKED
                self.in_flight.append(value)
                handoff = (tid, t.token, value)
                self._emit("mvar_try_put_handoff", fid, name=name, value=value, taker=tid)
            else:
                mv.cell = value
                self._emit("mvar_try_put", fid, name=name, value=value)
                return True
        finally:
            self.release(lock_id)
        if handoff is not None:
            tid, tok, v = handoff
            self.postToOwner(tid, Message(MsgKind.WAKEUP, tid, value=v, token=tok))
        return True

    def mvar_try_take(self, fid: int, name: str) -> bool:
        """tryTakeMVar: same refill as take when FULL; else False without parking."""
        mv = self.mvars[name]
        lock_id = 1 + abs(hash(name)) % 1000
        self.acquire(lock_id)
        try:
            if mv.cell is None:
                self._emit("mvar_try_take_fail", fid, name=name)
                return False
            v = mv.cell
            mv.cell = None
            self.take_values.append(v)
            if mv.put_q:
                pfid, pv = mv.put_q.pop(0)
                mv.cell = pv
                pf = self.fibers[pfid]
                if pf.state == FiberState.BLOCKED:
                    self.postToOwner(
                        pfid, Message(MsgKind.WAKEUP, pfid, value=None, token=pf.token)
                    )
            f = self.fibers[fid]
            f.reg = v
            self._emit("mvar_try_take", fid, name=name, value=v)
            return True
        finally:
            self.release(lock_id)

    def mvar_try_read(self, fid: int, name: str) -> bool:
        """tryReadMVar: observe when FULL without parking or consuming."""
        mv = self.mvars[name]
        lock_id = 1 + abs(hash(name)) % 1000
        self.acquire(lock_id)
        try:
            if mv.cell is None:
                self._emit("mvar_try_read_fail", fid, name=name)
                return False
            f = self.fibers[fid]
            f.reg = mv.cell
            self._emit("mvar_try_read", fid, name=name, value=mv.cell)
            return True
        finally:
            self.release(lock_id)

    # ---- STM multi-watch (inv 13) -----------------------------------------

    def stm_retry(self, fid: int, tvar_names: Iterable[str]) -> None:
        names = set(tvar_names)
        edge = WaitEdge(EdgeKind.STM, ",".join(sorted(names)), fid, 0)
        for n in names:
            tv = self.tvars[n]
            tv.watchers.setdefault(fid, set()).update(names)
        self.park(fid, f"stm:{edge.resource}", edge)

    def tvar_write(self, name: str, value: Any) -> None:
        tv = self.tvars[name]
        tv.value = value
        woken: list[tuple[int, int]] = []
        for fid, watched in list(tv.watchers.items()):
            if name in watched:
                f = self.fibers[fid]
                if f.state == FiberState.BLOCKED:
                    woken.append((fid, f.token))
                # clear all watches for that fiber
                for tv2 in self.tvars.values():
                    tv2.watchers.pop(fid, None)
        for fid, tok in woken:
            self.postToOwner(fid, Message(MsgKind.WAKEUP, fid, value=None, token=tok))

    # ---- black hole (inv 9 + quiescence) ----------------------------------

    def bh_enter(self, fid: int, name: str) -> None:
        bh = self.blackholes[name]
        if bh.published:
            self.fibers[fid].reg = bh.result
            return
        edge = WaitEdge(EdgeKind.BLACKHOLE, name, fid, 0)
        bh.waiters.append(fid)
        self.park(fid, f"bh:{name}", edge)

    def bh_publish(self, name: str, result: Any) -> None:
        bh = self.blackholes[name]
        bh.effect_count += 1
        bh.result = result
        bh.published = True
        waiters = list(bh.waiters)
        bh.waiters.clear()
        for fid in waiters:
            f = self.fibers[fid]
            if f.state == FiberState.BLOCKED:
                self.postToOwner(
                    fid, Message(MsgKind.BH_WAKE, fid, value=result, token=f.token)
                )

    # ---- NIO / close (inv 12, 15) -----------------------------------------

    def nio_wait(self, fid: int, name: str) -> None:
        edge = WaitEdge(EdgeKind.NIO, name, fid, 0)
        self.nio_waiters.setdefault(name, []).append(fid)
        self.park(fid, f"nio:{name}", edge)

    def nio_signal(self, name: str) -> None:
        ws = self.nio_waiters.get(name, [])
        if not ws:
            return
        fid = ws.pop(0)
        f = self.fibers[fid]
        if f.state == FiberState.BLOCKED:
            self.postToOwner(fid, Message(MsgKind.WAKEUP, fid, value="ready", token=f.token))

    def nio_close(self, name: str) -> None:
        ws = list(self.nio_waiters.get(name, []))
        self.nio_waiters[name] = []
        for fid in ws:
            f = self.fibers[fid]
            if f.state == FiberState.BLOCKED:
                self.postToOwner(
                    fid, Message(MsgKind.SHUTDOWN, fid, value="closed", token=f.token)
                )

    # ---- throwTo ----------------------------------------------------------

    def throw_to(self, sender: int, target: int, exc: Any = "kill") -> None:
        """Sender parks on target's blocked-exceptions queue via postToOwner."""
        t = self.fibers[target]
        edge = WaitEdge(EdgeKind.THROWTO, f"throwto:{target}", sender, 0)
        self.park(sender, f"throwto:{target}", edge)
        self.postToOwner(target, Message(MsgKind.THROWTO, target, exception=exc))
        # When target is DONE, quiescence obliges sender READY (CC-4).
        if t.state == FiberState.DONE:
            s = self.fibers[sender]
            if s.state == FiberState.BLOCKED:
                self._disarm_edge(s)
                self._ready(s)

    # ---- invariant checks -------------------------------------------------

    def check_safety(self) -> None:
        # Inv 1: value conservation
        from collections import Counter

        cell_vals = [mv.cell for mv in self.mvars.values() if mv.cell is not None]
        put_q_vals = [v for mv in self.mvars.values() for (_, v) in mv.put_q]
        accounted = list(self.take_values) + cell_vals + list(self.in_flight) + put_q_vals
        c_put = Counter(map(repr, self.put_values))
        c_acc = Counter(map(repr, accounted))
        if c_put != c_acc:
            raise InvariantError(
                f"value conservation (inv 1): puts={self.put_values} "
                f"accounted={accounted}"
            )
        if any(v is None for v in self.take_values):
            raise InvariantError("null take (inv 1)")

        # Inv 4: run queue at most once, only READY
        seen_runq: set[int] = set()
        for f in self.fibers.values():
            if f.on_runq:
                if f.fid in seen_runq:
                    raise InvariantError(f"runq duplicate {f.fid}")
                seen_runq.add(f.fid)
                if f.state != FiberState.READY:
                    raise InvariantError(f"on runq but not READY: {f.fid}")

        # Inv 2/3: at most one blocking wait; queue agrees with BLOCKED
        for f in self.fibers.values():
            if f.state == FiberState.BLOCKED and f.edge is None:
                raise InvariantError(f"BLOCKED without edge (inv 2): {f.fid}")
            if f.state != FiberState.BLOCKED and f.edge is not None and f.edge.armed:
                raise InvariantError(f"armed edge while not BLOCKED (inv 2): {f.fid}")

        for mv in self.mvars.values():
            for tid in mv.take_q:
                t = self.fibers[tid]
                if t.state != FiberState.BLOCKED:
                    raise InvariantError(f"take_q member not BLOCKED: {tid}")
            for rid in mv.read_q:
                r = self.fibers[rid]
                if r.state != FiberState.BLOCKED:
                    raise InvariantError(f"read_q member not BLOCKED: {rid}")
            for pfid, _ in mv.put_q:
                p = self.fibers[pfid]
                if p.state != FiberState.BLOCKED:
                    raise InvariantError(f"put_q member not BLOCKED: {pfid}")
            # FULL implies no take/read waiters (they would have been served).
            if mv.cell is not None and (mv.take_q or mv.read_q):
                raise InvariantError(
                    f"FULL MVar {mv.name} still has take/read waiters "
                    f"(take={mv.take_q} read={mv.read_q})"
                )

        # Inv 6: no armed edge after DONE
        for f in self.fibers.values():
            if f.state == FiberState.DONE and f.edge is not None and f.edge.armed:
                raise InvariantError(f"armed edge after DONE: {f.fid}")

        # Inv 7: throwTo ack at most once
        for f in self.fibers.values():
            if len(f.throwto_acks) > 1:
                raise InvariantError(f"throwTo ack not exactly-once: {f.fid} {f.throwto_acks}")

        if self.lock_order_violations:
            raise InvariantError(f"lock order (CC-15): {self.lock_order_violations}")

    def check_liveness(self, fair: bool = True) -> None:
        """Inv 12 at quiescence; fair-schedule strengthening when fair=True."""
        # Drain remaining messages first under fair assumption.
        if fair:
            self.drain_all()
        for f in self.fibers.values():
            if f.state != FiberState.BLOCKED:
                continue
            if f.edge is None:
                continue
            if self._condition_holds(f):
                raise InvariantError(
                    f"quiescence (inv 12): fiber {f.fid} still BLOCKED but "
                    f"condition holds on {f.edge.resource}"
                )

    def _condition_holds(self, f: Fiber) -> bool:
        assert f.edge is not None
        k, res = f.edge.kind, f.edge.resource
        if k == EdgeKind.MVAR:
            mv = self.mvars[res]
            if any(i == f.fid for i, _ in mv.put_q):
                # Putter proceeds when the cell is empty (take drained it).
                return mv.cell is None
            # Taker or reader: proceeds when FULL or a putter will refill.
            return mv.cell is not None or bool(mv.put_q)
        if k == EdgeKind.BLACKHOLE:
            return self.blackholes[res].published
        if k == EdgeKind.NIO:
            return False  # only signal/close satisfy
        if k == EdgeKind.THROWTO:
            tid = int(res.split(":")[1])
            # Satisfied once the target has begun unwinding or is DONE (delivery/ack).
            t = self.fibers[tid]
            return t.state == FiberState.DONE or t.unwinding or "delivered" in t.throwto_acks
        if k == EdgeKind.STM:
            return False
        return False

    def check_all(self, fair: bool = True) -> None:
        self.check_safety()
        self.check_liveness(fair=fair)


def allowed_trace_labels(trace: Iterable[TraceEvent]) -> set[tuple]:
    """Normalize for inclusion checks: (label, fiber)."""
    return {(e.label, e.fiber) for e in trace}


def inclusion(observed: Iterable[TraceEvent], allowed: Iterable[TraceEvent]) -> bool:
    """DECISION surface: observed event multiset labels ⊆ allowed prefixes.

    Layer-2 inclusion: every observed (label, fiber) pair must appear in the
    reference trace for the same schedule id. Detail dicts may differ.
    """
    from collections import Counter

    o = Counter((e.label, e.fiber) for e in observed)
    a = Counter((e.label, e.fiber) for e in allowed)
    return all(o[k] <= a[k] for k in o)
