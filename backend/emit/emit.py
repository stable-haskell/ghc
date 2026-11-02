#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Python face of the emitter: encode a Block and invoke Emit.java.

The Class-File API lives in Java. This module does not import it, and
``backend/lowering/ir.py`` does not either (AC7). Names come from
``backend/naming`` via the Block's already-assigned ``name``.

Uncovered (GOAL-0004-FREEZE.md §2):

* Exact bytecode size of a shard; ``backend/split`` plans from a
  conservative IR cost, and this module consumes ``continue``.
* Semantic correctness of every primop beyond verifier-acceptance;
  ``+#`` is exercised, the rest are emitted and verified.
* Classfile SourceFile / LineNumberTable; they are omitted so a path
  cannot leak into the artifact (R3.5 / LEAKY).
"""
from __future__ import annotations

import os
import subprocess
import sys
from pathlib import Path

from lowering.ir import (
    Block,
    Op,
    OpApply,
    OpCase,
    OpJump,
    OpLit,
    OpReturn,
    OpUnbox,
)
from naming.names import parse_qualified
from lowering.lower import MAX_EXPR_DEPTH
from recursion_guard import raised_recursion
from split.plan import (
    POOL_MAX,
    Plan,
    Shard,
    check_plan,
    estimate_class_pool,
    max_case_depth,
)
from split.plan import Refusal as PlanRefusal

HERE = Path(__file__).resolve().parent
BACKEND = HERE.parent
RUNTIME_SRC = BACKEND / "runtime"
EMIT_SRC = HERE

_JAVA = os.environ.get("JAVA", "java")
_JAVAC = os.environ.get("JAVAC", "javac")

# JVMS §4.1 methods_count is a u2. Not a Goal 0001 budget.
METHODS_COUNT_MAX = 65535


class Refusal(ValueError):
    """Emission declined. Not a crash."""


def check_method_count(n: int) -> None:
    """Refuse a class whose method table would not fit in a u2."""
    if n > METHODS_COUNT_MAX:
        raise Refusal(
            f"methods_count {n} exceeds METHODS_COUNT_MAX={METHODS_COUNT_MAX} "
            "(JVMS §4.1 u2)"
        )


def _csv(xs: tuple[int, ...]) -> str:
    return ",".join(str(x) for x in xs)


def _enc_ops(ops: tuple[Op, ...], lines: list[str]) -> None:
    for op in ops:
        if isinstance(op, OpApply):
            lines.append(
                f"op APPLY {op.form} args {_csv(op.args)} dests {_csv(op.dests)}"
            )
        elif isinstance(op, OpUnbox):
            lines.append(f"op UNBOX {op.form} {op.scrutinee} {op.dest}")
        elif isinstance(op, OpLit):
            lines.append(f"op LIT {op.text} {op.dest}")
        elif isinstance(op, OpJump):
            lines.append(f"op JUMP {op.label} args {_csv(op.args)}")
        elif isinstance(op, OpReturn):
            lines.append(f"op RETURN {_csv(op.slots)}")
        elif isinstance(op, OpCase):
            lines.append(f"op CASE {op.scrutinee}")
            for tag, body in op.alts:
                lines.append(f"alt {tag}")
                _enc_ops(body, lines)
            lines.append("endcase")
        else:
            raise Refusal(f"no emission for {type(op).__name__}")


def _max_slot(block: Block) -> int:
    m = -1

    def hit(n: int) -> None:
        nonlocal m
        if n > m:
            m = n

    def walk(ops: tuple[Op, ...]) -> None:
        for op in ops:
            if isinstance(op, OpApply):
                for n in op.args:
                    hit(n)
                for n in op.dests:
                    hit(n)
            elif isinstance(op, OpUnbox):
                hit(op.scrutinee)
                hit(op.dest)
            elif isinstance(op, OpLit):
                hit(op.dest)
            elif isinstance(op, OpJump):
                for n in op.args:
                    hit(n)
            elif isinstance(op, OpReturn):
                for n in op.slots:
                    hit(n)
            elif isinstance(op, OpCase):
                hit(op.scrutinee)
                for _tag, body in op.alts:
                    walk(body)

    for n in block.params:
        hit(n)
    walk(block.body)
    for j in block.joins:
        for n in j.params:
            hit(n)
        walk(j.body)
    return m + 1 if m >= 0 else 0


def encode_block(block: Block, continue_to: str | None = None) -> str:
    if max_case_depth(block.body) > MAX_EXPR_DEPTH:
        raise Refusal(
            f"emit nesting exceeds {MAX_EXPR_DEPTH} "
            "(F9 nested strict case)"
        )
    for join in block.joins:
        if max_case_depth(join.body) > MAX_EXPR_DEPTH:
            raise Refusal(
                f"emit nesting exceeds {MAX_EXPR_DEPTH} "
                "(F9 nested strict case)"
            )
    named = parse_qualified(block.name)
    lines = [
        "GHC-JVM-BLOCK-v0",
        f"identity {block.identity}",
        f"class {named.class_name}",
        f"member {named.member_name}",
        f"slots {_max_slot(block)}",
        f"params {len(block.params)}",
    ]
    _enc_ops(block.body, lines)
    if continue_to:
        lines.append(f"continue {continue_to}")
    for j in block.joins:
        lines.append(f"join {j.label} {_csv(j.params)}")
        _enc_ops(j.body, lines)
        lines.append("endjoin")
    return "\n".join(lines) + "\n"


def compile_skeleton(out: Path) -> Path:
    """javac --release 25 runtime + emit into ``out``. Returns ``out``."""
    out.mkdir(parents=True, exist_ok=True)
    sources = sorted(RUNTIME_SRC.glob("*.java")) + sorted(EMIT_SRC.glob("*.java"))
    if not sources:
        raise Refusal("no Java sources under backend/runtime or backend/emit")
    cmd = [_JAVAC, "--release", "25", "-d", str(out), *[str(p) for p in sources]]
    r = subprocess.run(cmd, capture_output=True, text=True)
    if r.returncode != 0:
        raise Refusal(f"javac failed rc={r.returncode}: {r.stderr}")
    return out


def classfile_dir(root: Path, binary: str) -> Path:
    """Package path for a binary name. Caller chooses ``root``."""
    return root.joinpath(*binary.split(".")) .with_suffix(".class")


def emit_class(
    blocks: list[Block] | tuple[Block, ...],
    work: Path,
    cp: Path | None = None,
    continues: tuple[str | None, ...] | None = None,
) -> tuple[bytes, str, tuple[str, ...]]:
    """Emit one class for one module. Return (bytes, binary_name, members).

    Names fix ``class = ghcjvm.p{profile}.{module}``. Two bindings of the
    same module are two methods of that class, not two classes (HIGH-2).
    """
    if not blocks:
        raise Refusal("no blocks")
    named = [parse_qualified(b.name) for b in blocks]
    class_name = named[0].class_name
    for n in named:
        if n.class_name != class_name:
            raise Refusal(
                f"blocks of distinct modules: {named[0].identity} vs {n.identity}"
            )
    members = tuple(n.member_name for n in named)
    if len(set(members)) != len(members):
        raise Refusal("duplicate member in module class")
    check_method_count(len(members))
    if continues is None:
        continues = tuple(None for _ in blocks)
    if len(continues) != len(blocks):
        raise Refusal("continues length does not match blocks")
    have = frozenset(members)
    for c in continues:
        if c is not None and c not in have:
            raise Refusal(
                f"continue target {c!r} is not a member of this class"
            )
    # Unsplit blocks have continues all-None. Skipping check_plan
    # here was the M2 hole: emit_block bypassed join-body and
    # final-shard rules. Do not copy those rules into this module.
    # D-023: the recursive plan checks below must run under the raised
    # limit, not under the caller's ambient limit.
    with raised_recursion(MAX_EXPR_DEPTH * 10 + 500):
        try:
            _check_plans_by_identity(blocks, continues)
        except PlanRefusal as exc:
            raise Refusal(str(exc)) from exc
        # R09: per-identity plans cannot see two bindings that share a class.
        # Always charge the class-level pool, including unsplit diagnostic emits
        # (SPLIT_BLOCK_MAX may be skipped; the classfile u2 may not).
        class_pool = estimate_class_pool(tuple(blocks))
        if class_pool > POOL_MAX:
            raise Refusal(
                f"class pool estimate {class_pool} exceeds POOL_MAX={POOL_MAX}"
            )
        order = sorted(range(len(blocks)), key=lambda i: named[i].member_name)
        enc = "".join(encode_block(blocks[i], continues[i]) for i in order)
    work.mkdir(parents=True, exist_ok=True)
    if cp is None:
        cp = compile_skeleton(work / "cp")
    block_txt = work / "block.txt"
    block_txt.write_text(enc, encoding="utf-8")
    dest = work / "emitted.class"
    tmp = work / "emitted.class.tmp"
    cmd = [
        _JAVA, "-cp", str(cp), "ghcjvm.emit.Emit",
        "--in", str(block_txt), "--out", str(tmp),
    ]
    r = subprocess.run(cmd, capture_output=True, text=True)
    if r.returncode != 0:
        raise Refusal(f"Emit rc={r.returncode}: {r.stderr or r.stdout}")
    data = tmp.read_bytes()
    marker = work / "emitted.class.name"
    try:
        _refuse_dest_overwrite(dest, marker, class_name, data)
    except Refusal:
        tmp.unlink(missing_ok=True)
        raise
    dest.write_bytes(data)
    marker.write_text(class_name, encoding="utf-8")
    tmp.unlink(missing_ok=True)
    return data, class_name, members


def _check_plans_by_identity(
    blocks: list[Block] | tuple[Block, ...],
    continues: tuple[str | None, ...],
) -> None:
    """Run check_plan on each identity's shard chain.

    One class holds every binding of a module. A plain $s0 next to a
    sharded binding is two chains, not one dense 0..n-1 list.
    """
    groups: dict[str, list[tuple[Block, str | None]]] = {}
    order: list[str] = []
    for b, c in zip(blocks, continues):
        ident = parse_qualified(b.name).identity
        if ident not in groups:
            order.append(ident)
            groups[ident] = []
        groups[ident].append((b, c))
    for ident in order:
        items = sorted(
            groups[ident],
            key=lambda bc: parse_qualified(bc[0].name).shard,
        )
        shards: list[Shard] = []
        for b, c in items:
            parsed = parse_qualified(b.name)
            shards.append(Shard(parsed.shard, b, c))
        # Budgets belong to the planner. Unsplit diagnostic emits
        # (oversized negative controls) still need join/final-shard
        # rules; SPLIT_BLOCK_MAX must not block those emits.
        chain = any(c is not None for _b, c in items)
        check_plan(Plan(tuple(shards)), budgets=chain)


def _refuse_dest_overwrite(
    dest: Path, marker: Path, class_name: str, data: bytes
) -> None:
    """Refuse replacing dest with a *different* class's bytes.

    dest is always ``emitted.class``. Re-emitting the same class is
    allowed; Xml then XML is not. The marker records the last class.
    """
    if not dest.exists() or dest.read_bytes() == data:
        return
    prev = marker.read_text(encoding="utf-8") if marker.exists() else ""
    if prev == class_name:
        return
    raise Refusal(
        f"overwrite of {dest} would replace class {prev!r} "
        f"with {class_name!r}"
    )


def emit_block(block: Block, work: Path, cp: Path | None = None) -> tuple[bytes, str, str]:
    """Return (class_bytes, binary_name, member_name) for a one-method class."""
    data, binary, members = emit_class((block,), work, cp)
    return data, binary, members[0]


def inspect_clinit(class_bytes: bytes, work: Path) -> str:
    cp = compile_skeleton(work / "cp")
    dest = work / "inspect.class"
    dest.write_bytes(class_bytes)
    cmd = [_JAVA, "-cp", str(cp), "ghcjvm.emit.Emit", "--inspect", str(dest)]
    r = subprocess.run(cmd, capture_output=True, text=True)
    if r.returncode != 0:
        raise Refusal(f"inspect rc={r.returncode}: {r.stderr or r.stdout}")
    line = r.stdout.strip().splitlines()[-1]
    if not line.startswith("clinit="):
        raise Refusal(f"inspect produced no clinit= line: {r.stdout!r}")
    return line.split("=", 1)[1]


def inspect_sizes(class_bytes: bytes, work: Path, cp: Path | None = None) -> dict[str, int]:
    """Map ``pool`` and each method name to code_length. Consume-only."""
    work.mkdir(parents=True, exist_ok=True)
    if cp is None:
        cp = compile_skeleton(work / "cp")
    dest = work / "sizes.class"
    dest.write_bytes(class_bytes)
    cmd = [_JAVA, "-cp", str(cp), "ghcjvm.emit.Emit", "--sizes", str(dest)]
    r = subprocess.run(cmd, capture_output=True, text=True)
    if r.returncode != 0:
        raise Refusal(f"sizes rc={r.returncode}: {r.stderr or r.stdout}")
    out: dict[str, int] = {}
    for line in r.stdout.splitlines():
        if line.startswith("pool="):
            out["pool"] = int(line.split("=", 1)[1])
        elif line.startswith("code "):
            name, _, rest = line[len("code "):].partition("=")
            out[name] = int(rest)
    if "pool" not in out:
        raise Refusal(f"sizes produced no pool= line: {r.stdout!r}")
    return out
