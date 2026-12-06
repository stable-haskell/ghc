#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""SPEC-GEN slice A1: per-family Spec-block generator.

Reads the pinned ``primops/generated/table.jsonl`` plus the per-family claim
files ``primops/families/*.json`` (sorted glob, no index) and emits the Spec
block deterministically (sorted, ``\\n``, UTF-8).

Design: ``coord/tasks/SPEC-GEN-NOTE.md`` sections Design + Revision R1-R9 +
Round 3 (R3 wins on conflicts). This slice implements the SG-16 fail-closed
schema rules; the migration slices S1..S7 wire the emission into the build.

Derivation (verified against the live tree at base ``aa2f6892``):

- Claims are keyed by ``internal_name`` (R8); external names are derived.
- Call arity/results come from the single-definition saturation rule
  ``generate_primops.stg_call_arity`` (never restated per family).
- Table reps map to ``Rep`` lanes via ``table_rep_to_lane`` (stream-A-owned
  default map): ``State#`` to ``VOID``; ``Int#``/``Word#``/``Char#`` (no
  separate Char lane yet, so ``WORD``)/``Double#``/``Float#``/sized widths to
  word lanes; ``Addr#`` to reference lane ``ADDR``; array/mutvar/mvar/tvar/
  bytearray/stablename carriers to ``UNLIFTED``; function types and bare
  type variables to representative ``LIFTED``.
  (HELLO-STABLENAME: ``StableName#`` joins the carrier heads; the
  ``StableName#`` carrier is ``UNLIFTED`` like the other object carriers.)
- A position is rep-polymorphic iff its saturated rep is a bare type
  variable; this reproduces ``argRepPoly``/``resultRepPoly`` for all rows.
- ``codegen_owned``/``control_effect``/``parks`` are split per-claim flags
  (R7); ``parks`` implies ``codegen_owned`` (Round 3 (b)).

Fail-closed rules (SG-16), each with a single-hunk mutant in the A1 gate:

- SG16-1: duplicate ``internal_name`` across family files (or twice in one
  file) fails.
- SG16-2: a claimed ``internal_name`` absent from ``table.jsonl`` fails.
- SG16-3: claiming a vector row fails (the AR-6 trap survives migration).
- SG16-4: an unknown key (family file top level or per-claim) fails.
- SG16-5: an invalid value fails (non-boolean flag, missing required key,
  ``schema_version`` mismatch, ``family``/filename mismatch, malformed
  ``java_class``, empty or non-object ``claims``, unknown table rep).
- SG16-6: Java family-class correspondence fails either way (a declared
  class file missing, or an undeclared ``*Family.java`` present). The
  classes land in S2; until then this check runs against an explicit
  ``--java-dir`` (scratch fixtures in the A1 gate).

Nothing reads the emitted block yet (S4 wires the build); the A1 gate
proves emission equals the live inventory instead of consuming it.
"""
from __future__ import annotations

import argparse
import collections
import hashlib
import json
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
import generate_primops as gen  # noqa: E402

SCHEMA_VERSION = 1
FAMILIES_DIRNAME = "families"
TABLE_PATH = ROOT / "primops" / "generated" / "table.jsonl"
FAMILIES_DIR = ROOT / "primops" / FAMILIES_DIRNAME
NAMES_PATH = ROOT / "primops" / "implemented-names.txt"

_TOP_KEYS = ("schema_version", "family", "java_class", "claims")
_CLAIM_KEYS = ("codegen_owned", "control_effect", "parks")

# Note [B3 spec single-pass template probes]: the template tuples in
# ``generate_primops`` were probed linearly per claim (``internal in
# gen.VBA_TEMPLATES``); the frozensets below mirror them once so every
# ``build_inventory`` claim probes O(1) with identical matches.
_VBA_TEMPLATE_SET = frozenset(gen.VBA_TEMPLATES)
_VINT_TEMPLATE_SET = frozenset(gen.VINT_TEMPLATES)
_VARITH_TEMPLATE_SET = frozenset(gen.VARITH_TEMPLATES)
_VFMA_TEMPLATE_SET = frozenset(gen.VFMA_TEMPLATES)
_VSTRUCT_TEMPLATE_SET = frozenset(gen.VSTRUCT_TEMPLATES)
_VOFFADDR_TEMPLATE_SET = frozenset(gen.VOFFADDR_TEMPLATES)
# Optional per-claim lane pins: {"arg": {index: lane}, "result": {index: lane}}
# indices address the stg_call_arity-filtered lists (the same positions the
# emitted row reports). A pin is allowed ONLY where the table rep is a bare
# variable spelling (ambiguous by nature); concrete reps must derive
# generically and can never be pinned (checked in build_inventory).
_CLAIM_OPT_KEYS = ("lane_pins",)
_PIN_LANES = frozenset(
    {
        "VOID", "ADDR", "WORD", "WORD8", "WORD16", "WORD32", "WORD64",
        "INT", "INT8", "INT16", "INT32", "INT64", "FLOAT", "DOUBLE",
        "LIFTED", "UNLIFTED",
        # BOXED is pin-only: the generic derivation never emits it.
        # First consumer: addrToAny# levpoly boxed-only admission.
        "BOXED",
    }
)
_FAMILY_ID = re.compile(r"[a-z][a-z0-9]*")
_VBA_TABLE_REP = re.compile(
    r"(Int8|Int16|Int32|Int64|Word8|Word16|Word32|Word64|Float|Double)X(\d+)#"
)


def _vba_expanded_rows(
    family: str,
    internal: str,
    claim: dict[str, object],
    table: dict[str, dict[str, object]],
) -> list[dict[str, object]]:
    """Expand one vecbytearray template claim to 30 concrete Spec rows.

    Single-source complement to the table regen: concrete rows are found
    in the table by their deterministic ``{template}_{Element}{lanes}``
    internal names (30 exactly, else fail closed) and laned through the
    same saturation + ``table_rep_to_lane`` path as scalar claims. The
    A1 gate asserts this emission equals ``family_claimed_names`` (which
    derives from the catalog), so catalog/table drift fails loudly.
    """
    found: list[tuple[str, dict[str, object]]] = []
    # Note [B3 spec single-pass template scan]: the internal + "_"
    # prefix was rebuilt per table row; it is hoisted once so the scan
    # performs no per-row allocation with identical matches.
    prefix = internal + "_"
    for t_internal, row in table.items():
        if t_internal.startswith(prefix):
            found.append((t_internal, row))
    if len(found) != 30:
        _fail(
            f"family {family}: template {internal!r} expands to "
            f"{len(found)} table rows, want 30"
        )
    rows: list[dict[str, object]] = []
    for t_internal, row in sorted(found):
        operand_reps = row["operand_reps"]
        result_reps = row["result_reps"]
        assert isinstance(operand_reps, list) and isinstance(result_reps, list)
        call_ops, call_res = gen.stg_call_arity(
            [str(x) for x in operand_reps], [str(x) for x in result_reps]
        )
        arg_lanes, arg_poly = _lane_and_poly(call_ops)
        res_lanes, res_poly = _lane_and_poly(call_res)
        rows.append(
            {
                "family": family,
                "internal_name": t_internal,
                "name": row["name"],
                "arity": len(call_ops),
                "results": len(call_res),
                "arg_reps": arg_lanes,
                "result_reps": res_lanes,
                "arg_poly": arg_poly,
                "res_poly": res_poly,
                "codegen_owned": claim["codegen_owned"],
                "control_effect": claim["control_effect"],
                "parks": claim["parks"],
            }
        )
    return rows


def _vint_expanded_rows(
    family: str,
    internal: str,
    claim: dict[str, object],
    table: dict[str, dict[str, object]],
) -> list[dict[str, object]]:
    """Expand one vecintegral template claim to 24 concrete Spec rows.

    Single-source complement to the table regen: concrete rows are found
    in the table by their deterministic ``{template}_{Element}{lanes}``
    internal names (24 exactly, else fail closed) and laned through the
    same saturation + ``table_rep_to_lane`` path as scalar claims. The
    A1 gate asserts this emission equals ``family_claimed_names`` (which
    derives from the catalog), so catalog/table drift fails loudly.
    """
    found: list[tuple[str, dict[str, object]]] = []
    # Note [B3 spec single-pass template scan]: the internal + "_"
    # prefix was rebuilt per table row; it is hoisted once so the scan
    # performs no per-row allocation with identical matches.
    prefix = internal + "_"
    for t_internal, row in table.items():
        if t_internal.startswith(prefix):
            found.append((t_internal, row))
    if len(found) != 24:
        _fail(
            f"family {family}: template {internal!r} expands to "
            f"{len(found)} table rows, want 24"
        )
    rows: list[dict[str, object]] = []
    for t_internal, row in sorted(found):
        operand_reps = row["operand_reps"]
        result_reps = row["result_reps"]
        assert isinstance(operand_reps, list) and isinstance(result_reps, list)
        call_ops, call_res = gen.stg_call_arity(
            [str(x) for x in operand_reps], [str(x) for x in result_reps]
        )
        arg_lanes, arg_poly = _lane_and_poly(call_ops)
        res_lanes, res_poly = _lane_and_poly(call_res)
        rows.append(
            {
                "family": family,
                "internal_name": t_internal,
                "name": row["name"],
                "arity": len(call_ops),
                "results": len(call_res),
                "arg_reps": arg_lanes,
                "result_reps": res_lanes,
                "arg_poly": arg_poly,
                "res_poly": res_poly,
                "codegen_owned": claim["codegen_owned"],
                "control_effect": claim["control_effect"],
                "parks": claim["parks"],
            }
        )
    return rows


def _varith_expanded_rows(
    family: str,
    internal: str,
    claim: dict[str, object],
    table: dict[str, dict[str, object]],
) -> list[dict[str, object]]:
    """Expand one vecarith template claim to its concrete Spec rows.

    Per-template counts (30/30/30/6/18) mirror the pinned catalog;
    rows are found by deterministic ``{template}_{Element}{lanes}``
    internal names, else fail closed.
    """
    want = {
        "VecAddOp": 30,
        "VecSubOp": 30,
        "VecMulOp": 30,
        "VecDivOp": 6,
        "VecNegOp": 18,
    }[internal]
    found: list[tuple[str, dict[str, object]]] = []
    # Note [B3 spec single-pass template scan]: the internal + "_"
    # prefix was rebuilt per table row; it is hoisted once so the scan
    # performs no per-row allocation with identical matches.
    prefix = internal + "_"
    for t_internal, row in table.items():
        if t_internal.startswith(prefix):
            found.append((t_internal, row))
    if len(found) != want:
        _fail(
            f"family {family}: template {internal!r} expands to "
            f"{len(found)} table rows, want {want}"
        )
    rows: list[dict[str, object]] = []
    for t_internal, row in sorted(found):
        operand_reps = row["operand_reps"]
        result_reps = row["result_reps"]
        assert isinstance(operand_reps, list) and isinstance(result_reps, list)
        call_ops, call_res = gen.stg_call_arity(
            [str(x) for x in operand_reps], [str(x) for x in result_reps]
        )
        arg_lanes, arg_poly = _lane_and_poly(call_ops)
        res_lanes, res_poly = _lane_and_poly(call_res)
        rows.append(
            {
                "family": family,
                "internal_name": t_internal,
                "name": row["name"],
                "arity": len(call_ops),
                "results": len(call_res),
                "arg_reps": arg_lanes,
                "result_reps": res_lanes,
                "arg_poly": arg_poly,
                "res_poly": res_poly,
                "codegen_owned": claim["codegen_owned"],
                "control_effect": claim["control_effect"],
                "parks": claim["parks"],
            }
        )
    return rows


def _vfma_expanded_rows(
    family: str,
    internal: str,
    claim: dict[str, object],
    table: dict[str, dict[str, object]],
) -> list[dict[str, object]]:
    """Expand one vecfmaminmax template claim to its concrete Spec rows
    (6/6/6/6/30/30), else fail closed."""
    want = {
        "VecFMAdd": 6,
        "VecFMSub": 6,
        "VecFNMAdd": 6,
        "VecFNMSub": 6,
        "VecMinOp": 30,
        "VecMaxOp": 30,
    }[internal]
    found: list[tuple[str, dict[str, object]]] = []
    # Note [B3 spec single-pass template scan]: the internal + "_"
    # prefix was rebuilt per table row; it is hoisted once so the scan
    # performs no per-row allocation with identical matches.
    prefix = internal + "_"
    for t_internal, row in table.items():
        if t_internal.startswith(prefix):
            found.append((t_internal, row))
    if len(found) != want:
        _fail(
            f"family {family}: template {internal!r} expands to "
            f"{len(found)} table rows, want {want}"
        )
    rows: list[dict[str, object]] = []
    for t_internal, row in sorted(found):
        operand_reps = row["operand_reps"]
        result_reps = row["result_reps"]
        assert isinstance(operand_reps, list) and isinstance(result_reps, list)
        call_ops, call_res = gen.stg_call_arity(
            [str(x) for x in operand_reps], [str(x) for x in result_reps]
        )
        arg_lanes, arg_poly = _lane_and_poly(call_ops)
        res_lanes, res_poly = _lane_and_poly(call_res)
        rows.append(
            {
                "family": family,
                "internal_name": t_internal,
                "name": row["name"],
                "arity": len(call_ops),
                "results": len(call_res),
                "arg_reps": arg_lanes,
                "result_reps": res_lanes,
                "arg_poly": arg_poly,
                "res_poly": res_poly,
                "codegen_owned": claim["codegen_owned"],
                "control_effect": claim["control_effect"],
                "parks": claim["parks"],
            }
        )
    return rows


def _vstruct_expanded_rows(
    family: str,
    internal: str,
    claim: dict[str, object],
    table: dict[str, dict[str, object]],
) -> list[dict[str, object]]:
    """Expand one vecstruct template claim to 30 concrete Spec rows."""
    want = {
        "VecBroadcastOp": 30,
        "VecPackOp": 30,
        "VecUnpackOp": 30,
        "VecInsertOp": 30,
        "VecShuffleOp": 30,
    }[internal]
    found: list[tuple[str, dict[str, object]]] = []
    # Note [B3 spec single-pass template scan]: the internal + "_"
    # prefix was rebuilt per table row; it is hoisted once so the scan
    # performs no per-row allocation with identical matches.
    prefix = internal + "_"
    for t_internal, row in table.items():
        if t_internal.startswith(prefix):
            found.append((t_internal, row))
    if len(found) != want:
        _fail(
            f"family {family}: template {internal!r} expands to "
            f"{len(found)} table rows, want {want}"
        )
    rows: list[dict[str, object]] = []
    for t_internal, row in sorted(found):
        operand_reps = row["operand_reps"]
        result_reps = row["result_reps"]
        assert isinstance(operand_reps, list) and isinstance(result_reps, list)
        call_ops, call_res = gen.stg_call_arity(
            [str(x) for x in operand_reps], [str(x) for x in result_reps]
        )
        arg_lanes, arg_poly = _lane_and_poly(call_ops)
        res_lanes, res_poly = _lane_and_poly(call_res)
        rows.append(
            {
                "family": family,
                "internal_name": t_internal,
                "name": row["name"],
                "arity": len(call_ops),
                "results": len(call_res),
                "arg_reps": arg_lanes,
                "result_reps": res_lanes,
                "arg_poly": arg_poly,
                "res_poly": res_poly,
                "codegen_owned": claim["codegen_owned"],
                "control_effect": claim["control_effect"],
                "parks": claim["parks"],
            }
        )
    return rows


def _voffaddr_expanded_rows(
    family: str,
    internal: str,
    claim: dict[str, object],
    table: dict[str, dict[str, object]],
) -> list[dict[str, object]]:
    """Expand one vecoffaddr template claim to 30 concrete Spec rows."""
    want = {
        "VecIndexOffAddrOp": 30,
        "VecReadOffAddrOp": 30,
        "VecWriteOffAddrOp": 30,
        "VecIndexScalarOffAddrOp": 30,
        "VecReadScalarOffAddrOp": 30,
        "VecWriteScalarOffAddrOp": 30,
    }[internal]
    found: list[tuple[str, dict[str, object]]] = []
    # Note [B3 spec single-pass template scan]: the internal + "_"
    # prefix was rebuilt per table row; it is hoisted once so the scan
    # performs no per-row allocation with identical matches.
    prefix = internal + "_"
    for t_internal, row in table.items():
        if t_internal.startswith(prefix):
            found.append((t_internal, row))
    if len(found) != want:
        _fail(
            f"family {family}: template {internal!r} expands to "
            f"{len(found)} table rows, want {want}"
        )
    rows: list[dict[str, object]] = []
    for t_internal, row in sorted(found):
        operand_reps = row["operand_reps"]
        result_reps = row["result_reps"]
        assert isinstance(operand_reps, list) and isinstance(result_reps, list)
        call_ops, call_res = gen.stg_call_arity(
            [str(x) for x in operand_reps], [str(x) for x in result_reps]
        )
        arg_lanes, arg_poly = _lane_and_poly(call_ops)
        res_lanes, res_poly = _lane_and_poly(call_res)
        rows.append(
            {
                "family": family,
                "internal_name": t_internal,
                "name": row["name"],
                "arity": len(call_ops),
                "results": len(call_res),
                "arg_reps": arg_lanes,
                "result_reps": res_lanes,
                "arg_poly": arg_poly,
                "res_poly": res_poly,
                "codegen_owned": claim["codegen_owned"],
                "control_effect": claim["control_effect"],
                "parks": claim["parks"],
            }
        )
    return rows


_JAVA_CLASS = re.compile(r"[A-Z][A-Za-z0-9]*")
_BARE_VAR = re.compile(r"[a-z][A-Za-z0-9_']*")

_WORD_LANES = {
    "Int#": "INT",
    "Word#": "WORD",
    # No separate Char lane yet: live Spec uses WORD for Char# positions.
    "Char#": "WORD",
    "Double#": "DOUBLE",
    "Float#": "FLOAT",
    "Int8#": "INT8",
    "Int16#": "INT16",
    "Int32#": "INT32",
    "Int64#": "INT64",
    "Word8#": "WORD8",
    "Word16#": "WORD16",
    "Word32#": "WORD32",
    "Word64#": "WORD64",
}
_CARRIER_HEADS = frozenset(
    {
        "Array#",
        "SmallArray#",
        "MutableArray#",
        "SmallMutableArray#",
        "MutVar#",
        "MVar#",
        "TVar#",
        "ByteArray#",
        "MutableByteArray#",
        "StableName#",
        # Weak# is a reference lane (the ghcjvm.rts.Weak carrier). First
        # consumer Goal-0024 weak family; later weak WPs reuse unchanged.
        "Weak#",
        # Compact# is an unlifted carrier lane (the CompactRegion
        # object). Pinned compactPrimTyCon is unliftedRepTy.
        "Compact#",
        # PromptTag# is an unlifted carrier lane (committed Spec
        # registerPromptTagFamily pins Rep.UNLIFTED).
        "PromptTag#",
    }
)


class SpecGenError(Exception):
    """Fail-closed SPEC-GEN validation failure."""


def _fail(msg: str) -> None:
    raise SpecGenError(msg)


def _no_dup_object(pairs: list[tuple[str, object]]) -> dict[str, object]:
    obj: dict[str, object] = {}
    for key, value in pairs:
        if key in obj:
            _fail(f"duplicate key {key!r}")
        obj[key] = value
    return obj


def load_json_strict(path: Path) -> object:
    try:
        text = path.read_text(encoding="utf-8")
    except OSError as exc:
        _fail(f"{path}: cannot read: {exc}")
    try:
        return json.loads(text, object_pairs_hook=_no_dup_object)
    except SpecGenError:
        raise
    except json.JSONDecodeError as exc:
        _fail(f"{path}: invalid JSON: {exc}")
    raise AssertionError("unreachable")


def load_table(path: Path = TABLE_PATH) -> dict[str, dict[str, object]]:
    """Load table.jsonl keyed by internal_name (SG16-2/3 need exact rows)."""
    if not path.is_file():
        _fail(f"missing table {path}")
    table: dict[str, dict[str, object]] = {}
    for lineno, line in enumerate(path.read_text(encoding="utf-8").splitlines(), 1):
        if not line.strip():
            continue
        try:
            row = json.loads(line)
        except json.JSONDecodeError as exc:
            _fail(f"{path}:{lineno}: invalid JSON: {exc}")
        if not isinstance(row, dict):
            _fail(f"{path}:{lineno}: row is not an object")
        assert isinstance(row, dict)
        for key in ("internal_name", "name", "operand_reps", "result_reps", "vector"):
            if key not in row:
                _fail(f"{path}:{lineno}: row missing {key!r}")
        internal = row["internal_name"]
        if not isinstance(internal, str) or not internal:
            _fail(f"{path}:{lineno}: bad internal_name")
        if internal in table:
            _fail(f"{path}:{lineno}: duplicate internal_name {internal!r}")
        if not isinstance(row["name"], str) or not row["name"]:
            _fail(f"{path}:{lineno}: bad name for {internal!r}")
        for key in ("operand_reps", "result_reps"):
            reps = row[key]
            if not isinstance(reps, list) or not all(isinstance(x, str) for x in reps):
                _fail(f"{path}:{lineno}: bad {key} for {internal!r}")
        if not isinstance(row["vector"], str):
            _fail(f"{path}:{lineno}: bad vector for {internal!r}")
        table[internal] = row
    if not table:
        _fail(f"{path}: empty table")
    return table


def load_family_file(path: Path) -> dict[str, object]:
    """Load and schema-check one family file (SG16-4/5)."""
    data = load_json_strict(path)
    if not isinstance(data, dict):
        _fail(f"{path}: top level is not an object")
    assert isinstance(data, dict)
    for key in data:
        if key not in _TOP_KEYS:
            _fail(f"{path}: unknown top-level key {key!r} (SG16-4)")
    for key in _TOP_KEYS:
        if key not in data:
            _fail(f"{path}: missing required key {key!r} (SG16-5)")
    if type(data["schema_version"]) is not int or data["schema_version"] != SCHEMA_VERSION:
        _fail(f"{path}: schema_version {data['schema_version']!r} != {SCHEMA_VERSION} (SG16-5)")
    family = data["family"]
    if not isinstance(family, str) or not _FAMILY_ID.fullmatch(family):
        _fail(f"{path}: bad family id {family!r} (SG16-5)")
    if family != path.stem:
        _fail(f"{path}: family {family!r} != filename stem {path.stem!r} (SG16-5)")
    java_class = data["java_class"]
    if not isinstance(java_class, str) or not _JAVA_CLASS.fullmatch(java_class):
        _fail(f"{path}: bad java_class {java_class!r} (SG16-5)")
    claims = data["claims"]
    if not isinstance(claims, dict) or not claims:
        _fail(f"{path}: claims is not a non-empty object (SG16-5)")
    assert isinstance(claims, dict)
    for internal, claim in claims.items():
        if not isinstance(internal, str) or not internal:
            _fail(f"{path}: bad claim key {internal!r} (SG16-5)")
        if not isinstance(claim, dict):
            _fail(f"{path}: claim {internal!r} is not an object (SG16-5)")
        assert isinstance(claim, dict)
        for key in claim:
            if key not in _CLAIM_KEYS and key not in _CLAIM_OPT_KEYS:
                _fail(f"{path}: claim {internal!r} unknown key {key!r} (SG16-4)")
        for key in _CLAIM_KEYS:
            if key not in claim:
                _fail(f"{path}: claim {internal!r} missing {key!r} (SG16-5)")
            if type(claim[key]) is not bool:
                _fail(f"{path}: claim {internal!r} key {key!r} is not a boolean (SG16-5)")
        _check_lane_pins(path, internal, claim.get("lane_pins"))
    return {"schema_version": data["schema_version"], "family": family,
            "java_class": java_class, "claims": claims, "path": str(path)}


def _check_lane_pins(path: Path, internal: str, pins: object) -> None:
    """Shape-check an optional claim lane_pins value (SG16-5).

    Expected: {"arg": {index: lane}, "result": {index: lane}} with
    JSON-object index keys and known lane names. Range and
    bare-variable-target checks run in build_inventory, where the
    table row is available.
    """
    if pins is None:
        return
    if not isinstance(pins, dict):
        _fail(f"{path}: claim {internal!r} lane_pins is not an object (SG16-5)")
    assert isinstance(pins, dict)
    for side, table in pins.items():
        if side not in ("arg", "result"):
            _fail(f"{path}: claim {internal!r} lane_pins bad side {side!r} (SG16-5)")
        if not isinstance(table, dict):
            _fail(f"{path}: claim {internal!r} lane_pins[{side}] not an object (SG16-5)")
        assert isinstance(table, dict)
        for index, lane in table.items():
            if not isinstance(index, str) or not index.isdigit():
                _fail(f"{path}: claim {internal!r} lane_pins bad index {index!r} (SG16-5)")
            if lane not in _PIN_LANES:
                _fail(f"{path}: claim {internal!r} lane_pins bad lane {lane!r} (SG16-5)")


def _apply_lane_pins(
    fam: str, internal: str, claim: dict, call_ops: list[str], call_res: list[str],
    arg_lanes: list[str], res_lanes: list[str],
) -> None:
    """Apply claim lane_pins over derived lanes, fail-closed (SG16-5).

    A pin is allowed only where the table rep is a bare variable
    spelling (ambiguous by nature, e.g. a_levpoly); concrete reps must
    derive generically and can never be pinned.
    """
    pins = claim.get("lane_pins")
    if pins is None:
        return
    assert isinstance(pins, dict)
    for side, table in pins.items():
        assert isinstance(table, dict)
        reps = call_ops if side == "arg" else call_res
        lanes = arg_lanes if side == "arg" else res_lanes
        for index, lane in table.items():
            i = int(index)
            if i >= len(reps):
                _fail(f"family {fam}: claim {internal!r} lane_pins {side}[{i}] "
                      f"out of range (SG16-5)")
            if _BARE_VAR.fullmatch(gen.normalize_rep(reps[i])) is None:
                _fail(f"family {fam}: claim {internal!r} lane_pins {side}[{i}] "
                      f"targets concrete rep {reps[i]!r} (SG16-5)")
            lanes[i] = str(lane)


def load_families(families_dir: Path = FAMILIES_DIR) -> list[dict[str, object]]:
    """Load all family files via sorted glob; fail on duplicate claims."""
    if not families_dir.is_dir():
        _fail(f"missing families dir {families_dir}")
    files = sorted(families_dir.glob("*.json"))
    if not files:
        _fail(f"no family files in {families_dir}")
    families = [load_family_file(p) for p in files]
    seen: dict[str, str] = {}
    for fam in families:
        claims = fam["claims"]
        assert isinstance(claims, dict)
        for internal in claims:
            if internal in seen:
                _fail(
                    f"duplicate internal_name {internal!r}: "
                    f"{seen[internal]} and {fam['family']} (SG16-1)"
                )
            seen[internal] = str(fam["family"])
    return families


def table_rep_to_lane(rep: str) -> str:
    """Map one saturated table rep to a Rep lane name (SG16-5 on unknown)."""
    r = gen.normalize_rep(rep)
    if r.startswith("State#"):
        return "VOID"
    if r == "Addr#":
        # Addr# is a reference lane (the ghcjvm.rts.Addr carrier), not a
        # word lane. First consumer HELLO-EQADDR (SG-15/F6): S2b landed
        # without addr families, so this WP owns the mapping; later addr
        # WPs reuse it unchanged. (EQ-4: supersedes the pre-S2b
        # provisional entry that parked Addr# in _WORD_LANES.)
        return "ADDR"
    if r == "ThreadId#":
        # ThreadId# is an unlifted token lane. Live Thread2 Specs carry it
        # as Rep.UNLIFTED (myThreadId# results, threadStatus# argument);
        # the mapping matches live exactly. Added at MEM180-ByteArray
        # integration: thread.json claims could never resolve without it
        # (spec_gen.check was red on ThreadId# since Thread2 landed).
        return "UNLIFTED"
    if r.startswith("StablePtr#"):
        # StablePtr# is a reference lane on the ADDR carrier
        # (StableTable.StablePtr objects, Goal 0024 S1-CARRIER binding),
        # not an UNLIFTED carrier head: make/deRef/eq lane it as ADDR.
        return "ADDR"
    if r in _WORD_LANES:
        return _WORD_LANES[r]
    head = r.split()[0].split("(")[0]
    if head == "BCO":
        # BCO is LIFTED (pinned Types/Prim.hs: unlike most primitive
        # types; primops.txt.pp MkApUpd0_Op/NewBCOOp), not an unlifted
        # carrier head. The ghcjvm.rts.Bco object rides the LIFTED lane.
        return "LIFTED"
    if head in _CARRIER_HEADS:
        return "UNLIFTED"
    if r == "(# #)":
        # Unboxed unit carries no value and needs no lane (first
        # consumers: the raise trio, the only (# #) rows in the table).
        return "VOID"
    vec = _VBA_TABLE_REP.fullmatch(r)
    if vec is not None:
        # MEM180-ByteArray concrete lane: GHC ElementXlanes# spelling to
        # the exact live JSTG rep (F-VEC-REF-001). Pinned-shape validated.
        element, lanes = vec.group(1), int(vec.group(2))
        if (element, lanes) not in gen.VBA_PINNED_SHAPES:
            _fail(f"table rep {rep!r} is not a pinned vector shape (SG16-5)")
        return f"vec:{lanes}:{element.lower()}"
    if "->" in r or r.startswith("("):
        # Function-typed positions are concrete lifted closures.
        return "LIFTED"
    if _BARE_VAR.fullmatch(r):
        # Bare type variables carry representative LIFTED in the Spec.
        return "LIFTED"
    _fail(f"unknown table rep {rep!r} (SG16-5: no lane mapping)")
    raise AssertionError("unreachable")


def is_poly_rep(rep: str) -> bool:
    """True iff the saturated rep is a levity/representation-polymorphic variable.

    Pinned-kind rule (genprimopcode Main.hs:891-895, Types/Prim.hs:458-465):
    bare ``a``/``b``/``c``/``s`` map to alpha/beta/gamma/deltaTyVarSpec
    with liftedTypeKind: ordinary LIFTED, never polymorphic. Only the
    ``*_levpoly``/``*_reppoly`` spellings (separate handlers
    Main.hs:896-913) keep the polymorphic classification. Whole-table
    sweep confirms no other bare spellings occur.
    """
    normed = gen.normalize_rep(rep)
    if normed in ("a", "b", "c", "s"):
        return False
    return _BARE_VAR.fullmatch(normed) is not None


# Note [B3 spec single-pass lane+poly]: every row previously walked
# its saturated rep lists four times (lane + poly flags over args and
# results); one walk per list derives both with identical rows.
def _lane_and_poly(reps: list[str]) -> tuple[list[str], list[bool]]:
    """(lane names, poly flags) over one saturated rep list."""
    lanes: list[str] = []
    polys: list[bool] = []
    for rep in reps:
        lanes.append(table_rep_to_lane(rep))
        polys.append(is_poly_rep(rep))
    return (lanes, polys)


def build_inventory(
    table: dict[str, dict[str, object]],
    families: list[dict[str, object]],
) -> list[dict[str, object]]:
    """Resolve claims to Spec rows, sorted by external name (R8)."""
    rows: list[dict[str, object]] = []
    for fam in families:
        claims = fam["claims"]
        assert isinstance(claims, dict)
        for internal, claim in sorted(claims.items()):
            assert isinstance(claim, dict)
            if internal not in table:
                _fail(f"family {fam['family']}: unknown internal_name {internal!r} (SG16-2)")
            row = table[internal]
            vector = row["vector"]
            assert isinstance(vector, str)
            if gen.is_vector_row(vector):
                if fam["family"] == "vecbytearray" and internal in _VBA_TEMPLATE_SET:
                    rows.extend(
                        _vba_expanded_rows(
                            str(fam["family"]), internal, claim, table
                        )
                    )
                    continue
                if fam["family"] == "vecintegral" and internal in _VINT_TEMPLATE_SET:
                    rows.extend(
                        _vint_expanded_rows(
                            str(fam["family"]), internal, claim, table
                        )
                    )
                    continue
                if fam["family"] == "vecarith" and internal in _VARITH_TEMPLATE_SET:
                    rows.extend(
                        _varith_expanded_rows(
                            str(fam["family"]), internal, claim, table
                        )
                    )
                    continue
                if fam["family"] == "vecfmaminmax" and internal in _VFMA_TEMPLATE_SET:
                    rows.extend(
                        _vfma_expanded_rows(
                            str(fam["family"]), internal, claim, table
                        )
                    )
                    continue
                if fam["family"] == "vecstruct" and internal in _VSTRUCT_TEMPLATE_SET:
                    rows.extend(
                        _vstruct_expanded_rows(
                            str(fam["family"]), internal, claim, table
                        )
                    )
                    continue
                if fam["family"] == "vecoffaddr" and internal in _VOFFADDR_TEMPLATE_SET:
                    rows.extend(
                        _voffaddr_expanded_rows(
                            str(fam["family"]), internal, claim, table
                        )
                    )
                    continue
                _fail(f"family {fam['family']}: vector-row claim {internal!r} (SG16-3)")
            operand_reps = row["operand_reps"]
            result_reps = row["result_reps"]
            assert isinstance(operand_reps, list) and isinstance(result_reps, list)
            call_ops, call_res = gen.stg_call_arity(
                [str(x) for x in operand_reps], [str(x) for x in result_reps]
            )
            arg_lanes, arg_poly = _lane_and_poly(call_ops)
            res_lanes, res_poly = _lane_and_poly(call_res)
            assert isinstance(claim, dict)
            _apply_lane_pins(str(fam["family"]), internal, claim,
                             call_ops, call_res, arg_lanes, res_lanes)
            rows.append(
                {
                    "family": fam["family"],
                    "internal_name": internal,
                    "name": row["name"],
                    "arity": len(call_ops),
                    "results": len(call_res),
                    "arg_reps": arg_lanes,
                    "result_reps": res_lanes,
                    "arg_poly": arg_poly,
                    "res_poly": res_poly,
                    "codegen_owned": claim["codegen_owned"],
                    "control_effect": claim["control_effect"],
                    "parks": claim["parks"],
                }
            )
    names = [str(r["name"]) for r in rows]
    if len(set(names)) != len(names):
        # Note [B3 spec single-pass dupe scan]: ``names.count`` per
        # name was O(N^2); one Counter pass finds the same duplicates.
        dupes = sorted(
            n for n, c in collections.Counter(names).items() if c > 1
        )
        _fail(f"duplicate external names in claims: {dupes[:5]} (SG16-1)")
    rows.sort(key=lambda r: str(r["name"]))
    for row in rows:
        if row["parks"] and not row["codegen_owned"]:
            _fail(
                f"{row['name']}: parks without codegen_owned "
                "(Round 3 (b): a parking primop with a plain emitter is unsound)"
            )
    return rows


def emit_spec_block(rows: list[dict[str, object]]) -> str:
    """Digest lines ``name|arity|results|argReps|resultReps`` (sorted, LF)."""
    lines = [
        "%s|%d|%d|%s|%s\n"
        % (
            row["name"],
            row["arity"],
            row["results"],
            ",".join(str(x) for x in row["arg_reps"]),  # type: ignore[union-attr]
            ",".join(str(x) for x in row["result_reps"]),  # type: ignore[union-attr]
        )
        for row in rows
    ]
    return "".join(lines)


def emit_names(rows: list[dict[str, object]]) -> str:
    """Implemented name set, one per line (sorted, LF, trailing newline)."""
    return "".join(f"{row['name']}\n" for row in rows)


def inventory_digest(rows: list[dict[str, object]]) -> str:
    """SHA-256 over the emitted block bytes (the ``inventoryDigest`` formula)."""
    return hashlib.sha256(emit_spec_block(rows).encode("utf-8")).hexdigest()


def validate_java_classes(
    families: list[dict[str, object]], java_primops_dir: Path
) -> None:
    """Either-way family file <-> Java class check (SG16-6).

    ``java_primops_dir`` is the ``ghcjvm/compiler/primops`` source directory
    (lands in S2). The reverse arm only considers ``*Family.java`` so a
    future stream-A-owned support class with another name is unaffected.
    """
    if not java_primops_dir.is_dir():
        _fail(f"missing java primops dir {java_primops_dir} (SG16-6)")
    declared = {}
    for fam in families:
        java_class = str(fam["java_class"])
        if java_class in declared:
            _fail(f"java_class {java_class} declared twice (SG16-6)")
        declared[java_class] = str(fam["family"])
        if not (java_primops_dir / f"{java_class}.java").is_file():
            _fail(
                f"family {fam['family']}: missing Java class {java_class}.java (SG16-6)"
            )
    for candidate in sorted(java_primops_dir.glob("*Family.java")):
        if candidate.stem not in declared:
            _fail(f"undeclared Java family class {candidate.name} (SG16-6)")


def check(
    table_path: Path = TABLE_PATH,
    families_dir: Path = FAMILIES_DIR,
    java_primops_dir: Path | None = None,
) -> list[dict[str, object]]:
    table = load_table(table_path)
    families = load_families(families_dir)
    rows = build_inventory(table, families)
    if java_primops_dir is not None:
        validate_java_classes(families, java_primops_dir)
    return rows


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--table", type=Path, default=TABLE_PATH)
    parser.add_argument("--families", type=Path, default=FAMILIES_DIR)
    parser.add_argument(
        "--java-dir",
        type=Path,
        default=None,
        help="ghcjvm/compiler/primops source dir for the SG16-6 either-way check",
    )
    parser.add_argument(
        "action",
        choices=("block", "names", "check"),
        help="emit the Spec block, emit the name set, or validate and print digest/count",
    )
    args = parser.parse_args(argv)
    try:
        rows = check(args.table, args.families, args.java_dir)
    except SpecGenError as exc:
        print(f"spec_gen: {exc}", file=sys.stderr)
        return 1
    if args.action == "block":
        sys.stdout.write(emit_spec_block(rows))
    elif args.action == "names":
        sys.stdout.write(emit_names(rows))
    else:
        print(f"spec_gen: {len(rows)} rows digest={inventory_digest(rows)}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
