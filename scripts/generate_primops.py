#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Generate the checked-in GHC-JVM primop table from pinned primops.txt.pp.

Reads the pinned GHC ``primops.txt.pp`` (see ``primops/PIN.json``), expands
``bytearray_access_ops`` / ``addr_access_ops`` via the pinned AccessOps
algorithm, and emits table rows plus refusing compiler/RTS stubs, failing
test skeletons, and documentation rows under ``primops/generated/``.

Does not rewrite production ``Primops.java`` or ``Admission.java``.
"""
from __future__ import annotations

import argparse
import hashlib
import json
import re
import shutil
import sys
from dataclasses import asdict, dataclass
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
PIN_PATH = ROOT / "primops" / "PIN.json"
TARGET_DEFINED_PATH = ROOT / "primops" / "target_defined.json"
IMPLEMENTED_NAMES_PATH = ROOT / "primops" / "implemented-names.txt"
GENERATED = ROOT / "primops" / "generated"
BASELINE_PATH = ROOT / "primops" / "baseline" / "spec-inventory.txt"
FAMILIES_DIR = ROOT / "primops" / "families"
TABLE_JSONL_PATH = GENERATED / "table.jsonl"

# Top-level genprimopcode tokens we recognise. Anything else fails closed
# so a future ``#if``-introduced directive cannot be silently skipped.
KNOWN_TOP_LEVEL = frozenset(
    {
        "section",
        "defaults",
        "primtype",
        "primop",
        "pseudoop",
        "haddock",
        "bytearray_access_ops",
        "addr_access_ops",
        "thats_all_folks",
    }
)

# Note [B3 hoisted primop patterns]
# The parser below used to compile its ``re`` patterns on every call:
# ``normalize_rep`` (per signature, operand, and result), ``parse_attrs``
# (per primop block), and ``top_level_token`` (per source line). Each
# pattern is compiled once at module load; matching semantics are
# identical, so every emitted row is byte-identical.
_WS_RE = re.compile(r"\s+")
_PRIMTYPE_RE = re.compile(r"^primtype\b")
_PSEUDOOP_RE = re.compile(r"^pseudoop\b")
_PRIMOP_HEAD_RE = re.compile(r"^primop\s+\S+")
_SECTION_RE = re.compile(r'section\s+"([^"]*)"')
_PRIMOP_LINE_RE = re.compile(
    r'primop\s+(\S+)\s+"([^"]+)"\s*(.*)$',
)
_ATTR_KEY_RE = re.compile(
    r"\b(effect|out_of_line|commutable|code_size|work_free|cheap|strictness|"
    r"fixity|vector|deprecated_msg|div_like|defined_bits|can_fail_warning)\s*=\s*"
)
_ATTR_KEY_PREFIX_RE = re.compile(
    r"^(effect|out_of_line|commutable|code_size|work_free|cheap|strictness|"
    r"fixity|vector|deprecated_msg|div_like|defined_bits|can_fail_warning)\s*="
)
_PRIMOP_COUNT_RE = re.compile(r"^primop\s+\S+", re.M)
_NONSPACE_RE = re.compile(r"(\S+)")
_SAFE_ID_RE = re.compile(r"[^A-Za-z0-9_]")

# AccessOps expansion size (AccessOps.hs byteArrayAccessOps / addrAccessOps).
ACCESS_OPS_PER_DIRECTIVE = 90

# MEM180-ByteArray template expansion (Goal 0024 SIMD memory). The six
# pinned vector templates expand deterministically to 180 concrete rows
# from the reviewed catalog. Every other vector-row claim still fails
# closed (SG16-3 / AR-6 trap preserved).
VBA_CATALOG_PATH = (
    ROOT / "tests" / "primops" / "fixtures" / "vec-bytearray" / "concrete-shapes.json"
)
VBA_TEMPLATES = (
    "VecIndexByteArrayOp",
    "VecReadByteArrayOp",
    "VecWriteByteArrayOp",
    "VecIndexScalarByteArrayOp",
    "VecReadScalarByteArrayOp",
    "VecWriteScalarByteArrayOp",
)
VBA_PINNED_SHAPES = frozenset(
    {
        ("Int8", 16), ("Int16", 8), ("Int32", 4), ("Int64", 2),
        ("Int8", 32), ("Int16", 16), ("Int32", 8), ("Int64", 4),
        ("Int8", 64), ("Int16", 32), ("Int32", 16), ("Int64", 8),
        ("Word8", 16), ("Word16", 8), ("Word32", 4), ("Word64", 2),
        ("Word8", 32), ("Word16", 16), ("Word32", 8), ("Word64", 4),
        ("Word8", 64), ("Word16", 32), ("Word32", 16), ("Word64", 8),
        ("Float", 4), ("Double", 2),
        ("Float", 8), ("Double", 4),
        ("Float", 16), ("Double", 8),
    }
)
VBA_HELPER_ARITY = {
    "indexArray": (2, 1),
    "readArray": (3, 2),
    "writeArray": (4, 1),
    "indexArrayAs": (2, 1),
    "readArrayAs": (3, 2),
    "writeArrayAs": (4, 1),
}
VBA_HELPER_TEMPLATE = {
    "indexArray": "VecIndexByteArrayOp",
    "readArray": "VecReadByteArrayOp",
    "writeArray": "VecWriteByteArrayOp",
    "indexArrayAs": "VecIndexScalarByteArrayOp",
    "readArrayAs": "VecReadScalarByteArrayOp",
    "writeArrayAs": "VecWriteScalarByteArrayOp",
}


def load_vba_catalog(path: Path | None = None) -> list[dict[str, object]]:
    """Validated MEM180-ByteArray concrete catalog (single source).

    Fails closed unless the catalog pins the review-bound revision,
    carries exactly the six templates, and holds 180 unique,
    self-consistent operations covering all 30 shapes per template.
    The optional path override exists only for mutant tests.
    """
    catalog = VBA_CATALOG_PATH if path is None else path
    try:
        raw = catalog.read_bytes()
    except OSError:
        die(f"missing vecbytearray catalog {VBA_CATALOG_PATH}")
        raise AssertionError("unreachable")
    try:
        data = json.loads(raw.decode("utf-8"))
    except (UnicodeDecodeError, json.JSONDecodeError) as exc:
        die(f"vecbytearray catalog unreadable: {exc}")
        raise AssertionError("unreachable")
    if not isinstance(data, dict) or data.get("schema_version") != 1:
        die("vecbytearray catalog: schema_version != 1")
    pin = load_pin()
    if data.get("pinned_ghc_revision") != pin["rev"]:
        die("vecbytearray catalog pinned_ghc_revision drifts from PIN.json rev")
    if list(data.get("templates") or []) != list(VBA_TEMPLATES):
        die("vecbytearray catalog templates != pinned six")
    ops = data.get("operations")
    if not isinstance(ops, list) or len(ops) != 180:
        die(f"vecbytearray catalog: expected 180 operations, found {len(ops) if isinstance(ops, list) else ops!r}")
    seen: dict[str, str] = {}
    per_template: dict[str, set[tuple[str, int]]] = {t: set() for t in VBA_TEMPLATES}
    for op in ops:
        if not isinstance(op, dict):
            die("vecbytearray catalog: operation is not an object")
        for key in ("name", "element", "lanes", "rep", "helper", "arity", "results",
                    "arg_reps", "result_reps", "vector_bytes", "index_scale_bytes",
                    "element_bits"):
            if key not in op:
                die(f"vecbytearray catalog: operation missing {key!r}")
        name = str(op["name"])
        element = str(op["element"])
        lanes = op["lanes"]
        if not isinstance(lanes, int):
            die(f"vecbytearray catalog {name}: lanes not an int")
        if name in seen:
            die(f"vecbytearray catalog: duplicate name {name!r}")
        seen[name] = name
        if str(op["rep"]) != f"vec:{lanes}:{element.lower()}":
            die(f"vecbytearray catalog {name}: rep inconsistent with shape")
        helper = str(op["helper"])
        if helper not in VBA_HELPER_ARITY:
            die(f"vecbytearray catalog {name}: unknown helper {helper!r}")
        want_arity = VBA_HELPER_ARITY[helper]
        if (op["arity"], op["results"]) != want_arity:
            die(f"vecbytearray catalog {name}: arity != {want_arity}")
        template = VBA_HELPER_TEMPLATE[helper]
        if ("ArrayAs" in name) != template.endswith("ScalarByteArrayOp"):
            die(f"vecbytearray catalog {name}: helper/name scalar mismatch")
        if (element, lanes) not in VBA_PINNED_SHAPES:
            die(f"vecbytearray catalog {name}: shape not pinned")
        per_template[template].add((element, lanes))
    for template, shapes in per_template.items():
        if shapes != VBA_PINNED_SHAPES:
            die(f"vecbytearray catalog {template}: covers {len(shapes)} shapes, want 30")
    return [dict(op) for op in ops if isinstance(op, dict)]


def vba_template_of(op: dict[str, object]) -> str:
    """Pinned template internal name for one catalog operation."""
    return VBA_HELPER_TEMPLATE[str(op["helper"])]


# INTDIV48 template expansion (Goal 0024 SIMD integer). The two pinned
# vector templates expand deterministically to 48 concrete rows from
# the reviewed catalog. Every other vector-row claim still fails
# closed (SG16-3 / AR-6 trap preserved).
VINT_CATALOG_PATH = (
    ROOT / "tests" / "primops" / "fixtures" / "vecintdiv" / "concrete-shapes.json"
)
VINT_TEMPLATES = (
    "VecQuotOp",
    "VecRemOp",
)
VINT_PINNED_SHAPES = frozenset(
    {
        ("Int8", 16), ("Int8", 32), ("Int8", 64),
        ("Int16", 8), ("Int16", 16), ("Int16", 32),
        ("Int32", 4), ("Int32", 8), ("Int32", 16),
        ("Int64", 2), ("Int64", 4), ("Int64", 8),
        ("Word8", 16), ("Word8", 32), ("Word8", 64),
        ("Word16", 8), ("Word16", 16), ("Word16", 32),
        ("Word32", 4), ("Word32", 8), ("Word32", 16),
        ("Word64", 2), ("Word64", 4), ("Word64", 8),
    }
)
VINT_HELPER_ARITY = {
    "quot": (2, 1),
    "rem": (2, 1),
}
VINT_HELPER_TEMPLATE = {
    "quot": "VecQuotOp",
    "rem": "VecRemOp",
}


def load_vint_catalog(path: Path | None = None) -> list[dict[str, object]]:
    """Validated INTDIV48 concrete catalog (single source).

    Fails closed unless the catalog pins the review-bound revision,
    carries exactly the two templates, and holds 48 unique,
    self-consistent operations covering all 24 shapes per template.
    The optional path override exists only for mutant tests.
    """
    catalog = VINT_CATALOG_PATH if path is None else path
    try:
        raw = catalog.read_bytes()
    except OSError:
        die(f"missing vecintegral catalog {VINT_CATALOG_PATH}")
        raise AssertionError("unreachable")
    try:
        data = json.loads(raw.decode("utf-8"))
    except (UnicodeDecodeError, json.JSONDecodeError) as exc:
        die(f"vecintegral catalog unreadable: {exc}")
        raise AssertionError("unreachable")
    if not isinstance(data, dict) or data.get("schema_version") != 1:
        die("vecintegral catalog: schema_version != 1")
    pin = load_pin()
    if data.get("pinned_ghc_revision") != pin["rev"]:
        die("vecintegral catalog pinned_ghc_revision drifts from PIN.json rev")
    if list(data.get("templates") or []) != list(VINT_TEMPLATES):
        die("vecintegral catalog templates != pinned two")
    ops = data.get("operations")
    if not isinstance(ops, list) or len(ops) != 48:
        die(f"vecintegral catalog: expected 48 operations, found {len(ops) if isinstance(ops, list) else ops!r}")
    seen: dict[str, str] = {}
    per_template: dict[str, set[tuple[str, int]]] = {t: set() for t in VINT_TEMPLATES}
    for op in ops:
        if not isinstance(op, dict):
            die("vecintegral catalog: operation is not an object")
        for key in ("name", "element", "lanes", "rep", "helper", "arity", "results",
                    "arg_reps", "result_reps", "vector_bytes", "element_bits"):
            if key not in op:
                die(f"vecintegral catalog: operation missing {key!r}")
        name = str(op["name"])
        element = str(op["element"])
        lanes = op["lanes"]
        if not isinstance(lanes, int):
            die(f"vecintegral catalog {name}: lanes not an int")
        if name in seen:
            die(f"vecintegral catalog: duplicate name {name!r}")
        seen[name] = name
        rep = f"vec:{lanes}:{element.lower()}"
        if str(op["rep"]) != rep:
            die(f"vecintegral catalog {name}: rep inconsistent with shape")
        if list(op["arg_reps"] or []) != [rep, rep]:
            die(f"vecintegral catalog {name}: arg_reps != [V, V]")
        if list(op["result_reps"] or []) != [rep]:
            die(f"vecintegral catalog {name}: result_reps != [V]")
        helper = str(op["helper"])
        if helper not in VINT_HELPER_ARITY:
            die(f"vecintegral catalog {name}: unknown helper {helper!r}")
        want_arity = VINT_HELPER_ARITY[helper]
        if (op["arity"], op["results"]) != want_arity:
            die(f"vecintegral catalog {name}: arity != {want_arity}")
        template = VINT_HELPER_TEMPLATE[helper]
        if not name.startswith(helper):
            die(f"vecintegral catalog {name}: helper/name mismatch")
        if (element, lanes) not in VINT_PINNED_SHAPES:
            die(f"vecintegral catalog {name}: shape not pinned")
        per_template[template].add((element, lanes))
    for template, shapes in per_template.items():
        if shapes != VINT_PINNED_SHAPES:
            die(f"vecintegral catalog {template}: covers {len(shapes)} shapes, want 24")
    return [dict(op) for op in ops if isinstance(op, dict)]


def vint_template_of(op: dict[str, object]) -> str:
    """Pinned template internal name for one catalog operation."""
    return VINT_HELPER_TEMPLATE[str(op["helper"])]


VARITH_CATALOG_PATH = (
    ROOT / "tests" / "primops" / "fixtures" / "vecarith" / "concrete-shapes.json"
)
VARITH_TEMPLATES = (
    "VecAddOp",
    "VecSubOp",
    "VecMulOp",
    "VecDivOp",
    "VecNegOp",
)
VARITH_ALL_SHAPES = frozenset(
    {
        ("Int8", 16), ("Int16", 8), ("Int32", 4), ("Int64", 2),
        ("Int8", 32), ("Int16", 16), ("Int32", 8), ("Int64", 4),
        ("Int8", 64), ("Int16", 32), ("Int32", 16), ("Int64", 8),
        ("Word8", 16), ("Word16", 8), ("Word32", 4), ("Word64", 2),
        ("Word8", 32), ("Word16", 16), ("Word32", 8), ("Word64", 4),
        ("Word8", 64), ("Word16", 32), ("Word32", 16), ("Word64", 8),
        ("Float", 4), ("Double", 2),
        ("Float", 8), ("Double", 4),
        ("Float", 16), ("Double", 8),
    }
)
VARITH_FLOAT_SHAPES = frozenset(
    {
        ("Float", 4), ("Double", 2),
        ("Float", 8), ("Double", 4),
        ("Float", 16), ("Double", 8),
    }
)
VARITH_SIGNED_SHAPES = frozenset(
    {
        ("Int8", 16), ("Int16", 8), ("Int32", 4), ("Int64", 2),
        ("Int8", 32), ("Int16", 16), ("Int32", 8), ("Int64", 4),
        ("Int8", 64), ("Int16", 32), ("Int32", 16), ("Int64", 8),
        ("Float", 4), ("Double", 2),
        ("Float", 8), ("Double", 4),
        ("Float", 16), ("Double", 8),
    }
)
VARITH_TEMPLATE_SHAPES = {
    "VecAddOp": VARITH_ALL_SHAPES,
    "VecSubOp": VARITH_ALL_SHAPES,
    "VecMulOp": VARITH_ALL_SHAPES,
    "VecDivOp": VARITH_FLOAT_SHAPES,
    "VecNegOp": VARITH_SIGNED_SHAPES,
}
VARITH_HELPER_ARITY = {
    "plus": (2, 1),
    "minus": (2, 1),
    "times": (2, 1),
    "divide": (2, 1),
    "negate": (1, 1),
}
VARITH_HELPER_TEMPLATE = {
    "plus": "VecAddOp",
    "minus": "VecSubOp",
    "times": "VecMulOp",
    "divide": "VecDivOp",
    "negate": "VecNegOp",
}


def load_varith_catalog(path: Path | None = None) -> list[dict[str, object]]:
    """Validated ARITH114 concrete catalog (single source)."""
    catalog = VARITH_CATALOG_PATH if path is None else path
    try:
        raw = catalog.read_bytes()
    except OSError:
        die(f"missing vecarith catalog {VARITH_CATALOG_PATH}")
        raise AssertionError("unreachable")
    try:
        data = json.loads(raw.decode("utf-8"))
    except (UnicodeDecodeError, json.JSONDecodeError) as exc:
        die(f"vecarith catalog unreadable: {exc}")
        raise AssertionError("unreachable")
    if not isinstance(data, dict) or data.get("schema_version") != 1:
        die("vecarith catalog: schema_version != 1")
    pin = load_pin()
    if data.get("pinned_ghc_revision") != pin["rev"]:
        die("vecarith catalog pinned_ghc_revision drifts from PIN.json rev")
    if list(data.get("templates") or []) != list(VARITH_TEMPLATES):
        die("vecarith catalog templates != pinned five")
    ops = data.get("operations")
    if not isinstance(ops, list) or len(ops) != 114:
        die(f"vecarith catalog: expected 114 operations, found {len(ops) if isinstance(ops, list) else ops!r}")
    seen: dict[str, str] = {}
    per_template: dict[str, set[tuple[str, int]]] = {t: set() for t in VARITH_TEMPLATES}
    for op in ops:
        if not isinstance(op, dict):
            die("vecarith catalog: operation is not an object")
        for key in ("name", "element", "lanes", "rep", "helper", "arity", "results",
                    "arg_reps", "result_reps", "vector_bytes", "element_bits"):
            if key not in op:
                die(f"vecarith catalog: operation missing {key!r}")
        name = str(op["name"])
        element = str(op["element"])
        lanes = op["lanes"]
        if not isinstance(lanes, int):
            die(f"vecarith catalog {name}: lanes not an int")
        if name in seen:
            die(f"vecarith catalog: duplicate name {name!r}")
        seen[name] = name
        rep = f"vec:{lanes}:{element.lower()}"
        if str(op["rep"]) != rep:
            die(f"vecarith catalog {name}: rep inconsistent with shape")
        helper = str(op["helper"])
        if helper not in VARITH_HELPER_ARITY:
            die(f"vecarith catalog {name}: unknown helper {helper!r}")
        want_arity = VARITH_HELPER_ARITY[helper]
        if (op["arity"], op["results"]) != want_arity:
            die(f"vecarith catalog {name}: arity != {want_arity}")
        if list(op["arg_reps"] or []) != [rep] * want_arity[0]:
            die(f"vecarith catalog {name}: arg_reps mismatch")
        if list(op["result_reps"] or []) != [rep]:
            die(f"vecarith catalog {name}: result_reps != [V]")
        template = VARITH_HELPER_TEMPLATE[helper]
        if not name.startswith(helper):
            die(f"vecarith catalog {name}: helper/name mismatch")
        if (element, lanes) not in VARITH_ALL_SHAPES:
            die(f"vecarith catalog {name}: shape not pinned")
        per_template[template].add((element, lanes))
    for template, shapes in per_template.items():
        if shapes != VARITH_TEMPLATE_SHAPES[template]:
            die(f"vecarith catalog {template}: covers {len(shapes)} shapes, want {len(VARITH_TEMPLATE_SHAPES[template])}")
    return [dict(op) for op in ops if isinstance(op, dict)]


def varith_template_of(op: dict[str, object]) -> str:
    """Pinned template internal name for one catalog operation."""
    return VARITH_HELPER_TEMPLATE[str(op["helper"])]


VFMA_CATALOG_PATH = (
    ROOT / "tests" / "primops" / "fixtures" / "vecfmaminmax" / "concrete-shapes.json"
)
VFMA_TEMPLATES = (
    "VecFMAdd",
    "VecFMSub",
    "VecFNMAdd",
    "VecFNMSub",
    "VecMinOp",
    "VecMaxOp",
)
VFMA_TEMPLATE_SHAPES = {
    "VecFMAdd": VARITH_FLOAT_SHAPES,
    "VecFMSub": VARITH_FLOAT_SHAPES,
    "VecFNMAdd": VARITH_FLOAT_SHAPES,
    "VecFNMSub": VARITH_FLOAT_SHAPES,
    "VecMinOp": VARITH_ALL_SHAPES,
    "VecMaxOp": VARITH_ALL_SHAPES,
}
VFMA_HELPER_ARITY = {
    "fmadd": (3, 1),
    "fmsub": (3, 1),
    "fnmadd": (3, 1),
    "fnmsub": (3, 1),
    "min": (2, 1),
    "max": (2, 1),
}
VFMA_HELPER_TEMPLATE = {
    "fmadd": "VecFMAdd",
    "fmsub": "VecFMSub",
    "fnmadd": "VecFNMAdd",
    "fnmsub": "VecFNMSub",
    "min": "VecMinOp",
    "max": "VecMaxOp",
}


def load_vfma_catalog(path: Path | None = None) -> list[dict[str, object]]:
    """Validated FMAMINMAX84 concrete catalog (single source)."""
    catalog = VFMA_CATALOG_PATH if path is None else path
    try:
        raw = catalog.read_bytes()
    except OSError:
        die(f"missing vecfmaminmax catalog {VFMA_CATALOG_PATH}")
        raise AssertionError("unreachable")
    try:
        data = json.loads(raw.decode("utf-8"))
    except (UnicodeDecodeError, json.JSONDecodeError) as exc:
        die(f"vecfmaminmax catalog unreadable: {exc}")
        raise AssertionError("unreachable")
    if not isinstance(data, dict) or data.get("schema_version") != 1:
        die("vecfmaminmax catalog: schema_version != 1")
    pin = load_pin()
    if data.get("pinned_ghc_revision") != pin["rev"]:
        die("vecfmaminmax catalog pinned_ghc_revision drifts from PIN.json rev")
    if list(data.get("templates") or []) != list(VFMA_TEMPLATES):
        die("vecfmaminmax catalog templates != pinned six")
    ops = data.get("operations")
    if not isinstance(ops, list) or len(ops) != 84:
        die(f"vecfmaminmax catalog: expected 84 operations, found {len(ops) if isinstance(ops, list) else ops!r}")
    seen: dict[str, str] = {}
    per_template: dict[str, set[tuple[str, int]]] = {t: set() for t in VFMA_TEMPLATES}
    for op in ops:
        if not isinstance(op, dict):
            die("vecfmaminmax catalog: operation is not an object")
        for key in ("name", "element", "lanes", "rep", "helper", "arity", "results",
                    "arg_reps", "result_reps", "vector_bytes", "element_bits"):
            if key not in op:
                die(f"vecfmaminmax catalog: operation missing {key!r}")
        name = str(op["name"])
        element = str(op["element"])
        lanes = op["lanes"]
        if not isinstance(lanes, int):
            die(f"vecfmaminmax catalog {name}: lanes not an int")
        if name in seen:
            die(f"vecfmaminmax catalog: duplicate name {name!r}")
        seen[name] = name
        rep = f"vec:{lanes}:{element.lower()}"
        if str(op["rep"]) != rep:
            die(f"vecfmaminmax catalog {name}: rep inconsistent with shape")
        helper = str(op["helper"])
        if helper not in VFMA_HELPER_ARITY:
            die(f"vecfmaminmax catalog {name}: unknown helper {helper!r}")
        want_arity = VFMA_HELPER_ARITY[helper]
        if (op["arity"], op["results"]) != want_arity:
            die(f"vecfmaminmax catalog {name}: arity != {want_arity}")
        if list(op["arg_reps"] or []) != [rep] * want_arity[0]:
            die(f"vecfmaminmax catalog {name}: arg_reps mismatch")
        if list(op["result_reps"] or []) != [rep]:
            die(f"vecfmaminmax catalog {name}: result_reps != [V]")
        template = VFMA_HELPER_TEMPLATE[helper]
        if not name.startswith(helper):
            die(f"vecfmaminmax catalog {name}: helper/name mismatch")
        if (element, lanes) not in VARITH_ALL_SHAPES:
            die(f"vecfmaminmax catalog {name}: shape not pinned")
        per_template[template].add((element, lanes))
    for template, shapes in per_template.items():
        if shapes != VFMA_TEMPLATE_SHAPES[template]:
            die(f"vecfmaminmax catalog {template}: covers {len(shapes)} shapes, want {len(VFMA_TEMPLATE_SHAPES[template])}")
    return [dict(op) for op in ops if isinstance(op, dict)]


def vfma_template_of(op: dict[str, object]) -> str:
    """Pinned template internal name for one catalog operation."""
    return VFMA_HELPER_TEMPLATE[str(op["helper"])]


VSTRUCT_CATALOG_PATH = (
    ROOT / "tests" / "primops" / "fixtures" / "vecstruct" / "concrete-shapes.json"
)
VSTRUCT_TEMPLATES = (
    "VecBroadcastOp",
    "VecPackOp",
    "VecUnpackOp",
    "VecInsertOp",
    "VecShuffleOp",
)
VSTRUCT_TEMPLATE_SHAPES = {
    "VecBroadcastOp": VARITH_ALL_SHAPES,
    "VecPackOp": VARITH_ALL_SHAPES,
    "VecUnpackOp": VARITH_ALL_SHAPES,
    "VecInsertOp": VARITH_ALL_SHAPES,
    "VecShuffleOp": VARITH_ALL_SHAPES,
}
VSTRUCT_SCALAR = {
    "Int8": "Int8#", "Int16": "Int16#", "Int32": "Int32#", "Int64": "Int64#",
    "Word8": "Word8#", "Word16": "Word16#", "Word32": "Word32#",
    "Word64": "Word64#", "Float": "Float#", "Double": "Double#",
}
VSTRUCT_HELPER_TEMPLATE = {
    "broadcast": "VecBroadcastOp",
    "pack": "VecPackOp",
    "unpack": "VecUnpackOp",
    "insert": "VecInsertOp",
    "shuffle": "VecShuffleOp",
}


def vstruct_expected(helper: str, element: str, lanes: int):
    """Expected (name, arg_reps, result_reps) for one STRUCT operation."""
    core = f"{element}X{lanes}"
    vec = core + "#"
    scalar = VSTRUCT_SCALAR[element]
    if helper == "broadcast":
        return f"broadcast{core}#", [scalar], [vec]
    if helper == "pack":
        return f"pack{core}#", [scalar] * lanes, [vec]
    if helper == "unpack":
        return f"unpack{core}#", [vec], [scalar] * lanes
    if helper == "insert":
        return f"insert{core}#", [vec, scalar, "Int#"], [vec]
    if helper == "shuffle":
        return f"shuffle{core}#", [vec, vec] + ["Int#"] * lanes, [vec]
    raise AssertionError(f"unknown vstruct helper {helper!r}")


def load_vstruct_catalog(path: Path | None = None) -> list[dict[str, object]]:
    """Validated STRUCT150 concrete catalog (single source)."""
    catalog = VSTRUCT_CATALOG_PATH if path is None else path
    try:
        raw = catalog.read_bytes()
    except OSError:
        die(f"missing vecstruct catalog {VSTRUCT_CATALOG_PATH}")
        raise AssertionError("unreachable")
    try:
        data = json.loads(raw.decode("utf-8"))
    except (UnicodeDecodeError, json.JSONDecodeError) as exc:
        die(f"vecstruct catalog unreadable: {exc}")
        raise AssertionError("unreachable")
    if not isinstance(data, dict) or data.get("schema_version") != 1:
        die("vecstruct catalog: schema_version != 1")
    pin = load_pin()
    if data.get("pinned_ghc_revision") != pin["rev"]:
        die("vecstruct catalog pinned_ghc_revision drifts from PIN.json rev")
    if list(data.get("templates") or []) != list(VSTRUCT_TEMPLATES):
        die("vecstruct catalog templates != pinned five")
    ops = data.get("operations")
    if not isinstance(ops, list) or len(ops) != 150:
        die(f"vecstruct catalog: expected 150 operations, found {len(ops) if isinstance(ops, list) else ops!r}")
    seen: dict[str, str] = {}
    per_template: dict[str, set[tuple[str, int]]] = {t: set() for t in VSTRUCT_TEMPLATES}
    for op in ops:
        if not isinstance(op, dict):
            die("vecstruct catalog: operation is not an object")
        for key in ("name", "element", "lanes", "rep", "helper", "arity", "results",
                    "arg_reps", "result_reps", "vector_bytes", "element_bits"):
            if key not in op:
                die(f"vecstruct catalog: operation missing {key!r}")
        name = str(op["name"])
        element = str(op["element"])
        lanes = op["lanes"]
        if not isinstance(lanes, int):
            die(f"vecstruct catalog {name}: lanes not an int")
        if name in seen:
            die(f"vecstruct catalog: duplicate name {name!r}")
        seen[name] = name
        rep = f"vec:{lanes}:{element.lower()}"
        if str(op["rep"]) != rep:
            die(f"vecstruct catalog {name}: rep inconsistent with shape")
        helper = str(op["helper"])
        if helper not in VSTRUCT_HELPER_TEMPLATE:
            die(f"vecstruct catalog {name}: unknown helper {helper!r}")
        if element not in VSTRUCT_SCALAR:
            die(f"vecstruct catalog {name}: unknown element {element!r}")
        want_name, want_args, want_res = vstruct_expected(helper, element, lanes)
        if name != want_name:
            die(f"vecstruct catalog {name}: want {want_name}")
        if (op["arity"], op["results"]) != (len(want_args), len(want_res)):
            die(f"vecstruct catalog {name}: arity != {(len(want_args), len(want_res))}")
        if list(op["arg_reps"] or []) != want_args:
            die(f"vecstruct catalog {name}: arg_reps mismatch")
        if list(op["result_reps"] or []) != want_res:
            die(f"vecstruct catalog {name}: result_reps mismatch")
        template = VSTRUCT_HELPER_TEMPLATE[helper]
        if (element, lanes) not in VARITH_ALL_SHAPES:
            die(f"vecstruct catalog {name}: shape not pinned")
        per_template[template].add((element, lanes))
    for template, shapes in per_template.items():
        if shapes != VSTRUCT_TEMPLATE_SHAPES[template]:
            die(f"vecstruct catalog {template}: covers {len(shapes)} shapes, want {len(VSTRUCT_TEMPLATE_SHAPES[template])}")
    return [dict(op) for op in ops if isinstance(op, dict)]


def vstruct_template_of(op: dict[str, object]) -> str:
    """Pinned template internal name for one catalog operation."""
    return VSTRUCT_HELPER_TEMPLATE[str(op["helper"])]


VOFFADDR_CATALOG_PATH = (
    ROOT / "tests" / "primops" / "fixtures" / "vecoffaddr" / "concrete-shapes.json"
)
VOFFADDR_TEMPLATES = (
    "VecIndexOffAddrOp",
    "VecReadOffAddrOp",
    "VecWriteOffAddrOp",
    "VecIndexScalarOffAddrOp",
    "VecReadScalarOffAddrOp",
    "VecWriteScalarOffAddrOp",
)
VOFFADDR_TEMPLATE_SHAPES = {
    "VecIndexOffAddrOp": VARITH_ALL_SHAPES,
    "VecReadOffAddrOp": VARITH_ALL_SHAPES,
    "VecWriteOffAddrOp": VARITH_ALL_SHAPES,
    "VecIndexScalarOffAddrOp": VARITH_ALL_SHAPES,
    "VecReadScalarOffAddrOp": VARITH_ALL_SHAPES,
    "VecWriteScalarOffAddrOp": VARITH_ALL_SHAPES,
}
VOFFADDR_HELPER_TEMPLATE = {
    "index": "VecIndexOffAddrOp",
    "read": "VecReadOffAddrOp",
    "write": "VecWriteOffAddrOp",
    "indexAs": "VecIndexScalarOffAddrOp",
    "readAs": "VecReadScalarOffAddrOp",
    "writeAs": "VecWriteScalarOffAddrOp",
}


def voffaddr_expected(helper: str, element: str, lanes: int):
    """Expected (name, arg_reps, result_reps) for one OffAddr operation."""
    core = f"{element}X{lanes}"
    vec = core + "#"
    base = helper[:-2] if helper.endswith("As") else helper
    stem = f"{base}{element}OffAddrAs{core}" if helper.endswith("As") else f"{base}{core}OffAddr"
    name = stem + "#"
    if base == "index":
        return name, ["Addr#", "Int#"], [vec]
    if base == "read":
        return name, ["Addr#", "Int#", "State# s"], ["State# s", vec]
    if base == "write":
        return name, ["Addr#", "Int#", vec, "State# s"], ["State# s"]
    raise AssertionError(f"unknown voffaddr helper {helper!r}")


def load_voffaddr_catalog(path: Path | None = None) -> list[dict[str, object]]:
    """Validated OffAddr180 concrete catalog (single source)."""
    catalog = VOFFADDR_CATALOG_PATH if path is None else path
    try:
        raw = catalog.read_bytes()
    except OSError:
        die(f"missing vecoffaddr catalog {VOFFADDR_CATALOG_PATH}")
        raise AssertionError("unreachable")
    try:
        data = json.loads(raw.decode("utf-8"))
    except (UnicodeDecodeError, json.JSONDecodeError) as exc:
        die(f"vecoffaddr catalog unreadable: {exc}")
        raise AssertionError("unreachable")
    if not isinstance(data, dict) or data.get("schema_version") != 1:
        die("vecoffaddr catalog: schema_version != 1")
    pin = load_pin()
    if data.get("pinned_ghc_revision") != pin["rev"]:
        die("vecoffaddr catalog pinned_ghc_revision drifts from PIN.json rev")
    if list(data.get("templates") or []) != list(VOFFADDR_TEMPLATES):
        die("vecoffaddr catalog templates != pinned six")
    ops = data.get("operations")
    if not isinstance(ops, list) or len(ops) != 180:
        die(f"vecoffaddr catalog: expected 180 operations, found {len(ops) if isinstance(ops, list) else ops!r}")
    seen: dict[str, str] = {}
    per_template: dict[str, set[tuple[str, int]]] = {t: set() for t in VOFFADDR_TEMPLATES}
    for op in ops:
        if not isinstance(op, dict):
            die("vecoffaddr catalog: operation is not an object")
        for key in ("name", "element", "lanes", "rep", "helper", "arity", "results",
                    "arg_reps", "result_reps", "vector_bytes", "element_bits"):
            if key not in op:
                die(f"vecoffaddr catalog: operation missing {key!r}")
        name = str(op["name"])
        element = str(op["element"])
        lanes = op["lanes"]
        if not isinstance(lanes, int):
            die(f"vecoffaddr catalog {name}: lanes not an int")
        if name in seen:
            die(f"vecoffaddr catalog: duplicate name {name!r}")
        seen[name] = name
        rep = f"vec:{lanes}:{element.lower()}"
        if str(op["rep"]) != rep:
            die(f"vecoffaddr catalog {name}: rep inconsistent with shape")
        helper = str(op["helper"])
        if helper not in VOFFADDR_HELPER_TEMPLATE:
            die(f"vecoffaddr catalog {name}: unknown helper {helper!r}")
        want_name, want_args, want_res = voffaddr_expected(helper, element, lanes)
        if name != want_name:
            die(f"vecoffaddr catalog {name}: want {want_name}")
        if (op["arity"], op["results"]) != (len(want_args), len(want_res)):
            die(f"vecoffaddr catalog {name}: arity != {(len(want_args), len(want_res))}")
        if list(op["arg_reps"] or []) != want_args:
            die(f"vecoffaddr catalog {name}: arg_reps mismatch")
        if list(op["result_reps"] or []) != want_res:
            die(f"vecoffaddr catalog {name}: result_reps mismatch")
        template = VOFFADDR_HELPER_TEMPLATE[helper]
        if (element, lanes) not in VARITH_ALL_SHAPES:
            die(f"vecoffaddr catalog {name}: shape not pinned")
        per_template[template].add((element, lanes))
    for template, shapes in per_template.items():
        if shapes != VOFFADDR_TEMPLATE_SHAPES[template]:
            die(f"vecoffaddr catalog {template}: covers {len(shapes)} shapes, want {len(VOFFADDR_TEMPLATE_SHAPES[template])}")
    return [dict(op) for op in ops if isinstance(op, dict)]


def voffaddr_template_of(op: dict[str, object]) -> str:
    """Pinned template internal name for one catalog operation."""
    return VOFFADDR_HELPER_TEMPLATE[str(op["helper"])]


@dataclass(frozen=True)
class PrimopRow:
    index: int
    internal_name: str
    name: str
    category: str
    section: str
    operand_reps: list[str]
    result_reps: list[str]
    can_fail: bool
    can_fail_warning: str
    effect_class: str
    target_defined: bool
    implemented: bool
    vector: str
    type_sig: str


@dataclass
class ParseState:
    section: str = ""
    defaults_effect: str = "NoEffect"


@dataclass(frozen=True)
class _ElementType:
    """Mirrors AccessOps.hs ``ElementType`` (utils/genprimopcode/AccessOps.hs)."""

    name: str
    rep_ty: str
    # width unused for table rows; kept for fidelity to the Haskell source.
    width: int | None


@dataclass(frozen=True)
class _AccessOpEntry:
    internal_name: str
    name: str
    type_sig: str
    effect: str
    can_fail_warning: str


def die(msg: str, code: int = 1) -> None:
    print(f"generate_primops: {msg}", file=sys.stderr)
    raise SystemExit(code)


# ---------------------------------------------------------------------------
# AccessOps expansion
#
# Algorithm copied from GHC ``utils/genprimopcode/AccessOps.hs`` at the same
# pin as ``primops/PIN.json`` / ``sources/manifest.json`` ghc-src
# (rev 2c2ebfa8a18a017f023d3681efc98e6731281abd). Do not hand-write the 180
# rows — regenerate from these constructors when the pin moves.
#
# Citations (AccessOps.hs):
#   elementTypes           lines 18–44
#   unalignedElementTypes  lines 46–48
#   mkIndexByteArrayOp …   lines 77–147
#   byteArrayAccessOps     lines 150–157
#   mkIndexOffAddrOp …     lines 161–234
#   addrAccessOps          lines 237–244
# ---------------------------------------------------------------------------

def _access_element_types() -> list[_ElementType]:
    # AccessOps.hs elementTypes (lines 18–44).
    fixed = [
        _ElementType("Char", "Char#", 1),
        _ElementType("WideChar", "Char#", 4),
        _ElementType("Int", "Int#", None),
        _ElementType("Word", "Word#", None),
        _ElementType("Addr", "Addr#", None),
        _ElementType("Float", "Float#", 4),
        _ElementType("Double", "Double#", 8),
        _ElementType("StablePtr", "StablePtr# a", None),
    ]
    sized: list[_ElementType] = []
    for n in (8, 16, 32, 64):
        sized.append(_ElementType(f"Int{n}", f"Int{n}#", n // 8))
        sized.append(_ElementType(f"Word{n}", f"Word{n}#", n // 8))
    return fixed + sized


def _access_unaligned_element_types() -> list[_ElementType]:
    # AccessOps.hs unalignedElementTypes (lines 46–48): drop Int8/Word8.
    return [e for e in _access_element_types() if e.name not in ("Int8", "Word8")]


def _ty_mutable_bytearray_s() -> str:
    return "MutableByteArray# s"


def _ty_state_s() -> str:
    return "State# s"


def _ty_read_res(e: _ElementType) -> str:
    # readResTy: State# s -> (# State# s, elt #)
    return f"{_ty_state_s()} -> (# {_ty_state_s()}, {e.rep_ty} #)"


def _ty_write_res(e: _ElementType) -> str:
    # writeResTy: elt -> State# s -> State# s
    return f"{e.rep_ty} -> {_ty_state_s()} -> {_ty_state_s()}"


def _mk_index_bytearray(e: _ElementType) -> _AccessOpEntry:
    # AccessOps.hs mkIndexByteArrayOp (lines 77–87).
    return _AccessOpEntry(
        internal_name=f"IndexByteArrayOp_{e.name}",
        name=f"index{e.name}Array#",
        type_sig=f"ByteArray# -> Int# -> {e.rep_ty}",
        effect="CanFail",
        can_fail_warning="",
    )


def _mk_unaligned_index_bytearray(e: _ElementType) -> _AccessOpEntry:
    # AccessOps.hs mkUnalignedIndexByteArrayOp (lines 89–99).
    return _AccessOpEntry(
        internal_name=f"IndexByteArrayOp_Word8As{e.name}",
        name=f"indexWord8ArrayAs{e.name}#",
        type_sig=f"ByteArray# -> Int# -> {e.rep_ty}",
        effect="CanFail",
        can_fail_warning="",
    )


def _mk_read_bytearray(e: _ElementType) -> _AccessOpEntry:
    # AccessOps.hs mkReadByteArrayOp (lines 101–111).
    return _AccessOpEntry(
        internal_name=f"ReadByteArrayOp_{e.name}",
        name=f"read{e.name}Array#",
        type_sig=f"{_ty_mutable_bytearray_s()} -> Int# -> {_ty_read_res(e)}",
        effect="ReadWriteEffect",
        can_fail_warning="YesWarnCanFail",
    )


def _mk_unaligned_read_bytearray(e: _ElementType) -> _AccessOpEntry:
    # AccessOps.hs mkUnalignedReadByteArrayOp (lines 113–123).
    return _AccessOpEntry(
        internal_name=f"ReadByteArrayOp_Word8As{e.name}",
        name=f"readWord8ArrayAs{e.name}#",
        type_sig=f"{_ty_mutable_bytearray_s()} -> Int# -> {_ty_read_res(e)}",
        effect="ReadWriteEffect",
        can_fail_warning="YesWarnCanFail",
    )


def _mk_write_bytearray(e: _ElementType) -> _AccessOpEntry:
    # AccessOps.hs mkWriteByteArrayOp (lines 125–135).
    return _AccessOpEntry(
        internal_name=f"WriteByteArrayOp_{e.name}",
        name=f"write{e.name}Array#",
        type_sig=f"{_ty_mutable_bytearray_s()} -> Int# -> {_ty_write_res(e)}",
        effect="ReadWriteEffect",
        can_fail_warning="YesWarnCanFail",
    )


def _mk_unaligned_write_bytearray(e: _ElementType) -> _AccessOpEntry:
    # AccessOps.hs mkUnalignedWriteByteArrayOp (lines 137–147).
    return _AccessOpEntry(
        internal_name=f"WriteByteArrayOp_Word8As{e.name}",
        name=f"writeWord8ArrayAs{e.name}#",
        type_sig=f"{_ty_mutable_bytearray_s()} -> Int# -> {_ty_write_res(e)}",
        effect="ReadWriteEffect",
        can_fail_warning="YesWarnCanFail",
    )


def bytearray_access_ops() -> list[_AccessOpEntry]:
    # AccessOps.hs byteArrayAccessOps (lines 150–157).
    ets = _access_element_types()
    uets = _access_unaligned_element_types()
    return (
        [_mk_index_bytearray(e) for e in ets]
        + [_mk_unaligned_index_bytearray(e) for e in uets]
        + [_mk_read_bytearray(e) for e in ets]
        + [_mk_unaligned_read_bytearray(e) for e in uets]
        + [_mk_write_bytearray(e) for e in ets]
        + [_mk_unaligned_write_bytearray(e) for e in uets]
    )


def _mk_index_off_addr(e: _ElementType) -> _AccessOpEntry:
    # AccessOps.hs mkIndexOffAddrOp (lines 161–172).
    return _AccessOpEntry(
        internal_name=f"IndexOffAddrOp_{e.name}",
        name=f"index{e.name}OffAddr#",
        type_sig=f"Addr# -> Int# -> {e.rep_ty}",
        effect="CanFail",
        can_fail_warning="",
    )


def _mk_unaligned_index_off_addr(e: _ElementType) -> _AccessOpEntry:
    # AccessOps.hs mkUnalignedIndexOffAddrOp (lines 174–184).
    return _AccessOpEntry(
        internal_name=f"IndexOffAddrOp_Word8As{e.name}",
        name=f"indexWord8OffAddrAs{e.name}#",
        type_sig=f"Addr# -> Int# -> {e.rep_ty}",
        effect="CanFail",
        can_fail_warning="",
    )


def _mk_read_off_addr(e: _ElementType) -> _AccessOpEntry:
    # AccessOps.hs mkReadOffAddrOp (lines 186–197).
    return _AccessOpEntry(
        internal_name=f"ReadOffAddrOp_{e.name}",
        name=f"read{e.name}OffAddr#",
        type_sig=f"Addr# -> Int# -> {_ty_read_res(e)}",
        effect="ReadWriteEffect",
        can_fail_warning="YesWarnCanFail",
    )


def _mk_unaligned_read_off_addr(e: _ElementType) -> _AccessOpEntry:
    # AccessOps.hs mkUnalignedReadOffAddrOp (lines 199–209).
    return _AccessOpEntry(
        internal_name=f"ReadOffAddrOp_Word8As{e.name}",
        name=f"readWord8OffAddrAs{e.name}#",
        type_sig=f"Addr# -> Int# -> {_ty_read_res(e)}",
        effect="ReadWriteEffect",
        can_fail_warning="YesWarnCanFail",
    )


def _mk_write_off_addr(e: _ElementType) -> _AccessOpEntry:
    # AccessOps.hs mkWriteOffAddrOp (lines 211–222).
    return _AccessOpEntry(
        internal_name=f"WriteOffAddrOp_{e.name}",
        name=f"write{e.name}OffAddr#",
        type_sig=f"Addr# -> Int# -> {_ty_write_res(e)}",
        effect="ReadWriteEffect",
        can_fail_warning="YesWarnCanFail",
    )


def _mk_unaligned_write_off_addr(e: _ElementType) -> _AccessOpEntry:
    # AccessOps.hs mkUnalignedWriteOffAddrOp (lines 224–234).
    return _AccessOpEntry(
        internal_name=f"WriteOffAddrOp_Word8As{e.name}",
        name=f"writeWord8OffAddrAs{e.name}#",
        type_sig=f"Addr# -> Int# -> {_ty_write_res(e)}",
        effect="ReadWriteEffect",
        can_fail_warning="YesWarnCanFail",
    )


def addr_access_ops() -> list[_AccessOpEntry]:
    # AccessOps.hs addrAccessOps (lines 237–244).
    ets = _access_element_types()
    uets = _access_unaligned_element_types()
    return (
        [_mk_index_off_addr(e) for e in ets]
        + [_mk_unaligned_index_off_addr(e) for e in uets]
        + [_mk_read_off_addr(e) for e in ets]
        + [_mk_unaligned_read_off_addr(e) for e in uets]
        + [_mk_write_off_addr(e) for e in ets]
        + [_mk_unaligned_write_off_addr(e) for e in uets]
    )


def access_ops_expansion_count() -> int:
    """Independent size of one AccessOps directive (must stay 90)."""
    n = len(bytearray_access_ops())
    if n != ACCESS_OPS_PER_DIRECTIVE:
        die(f"bytearray_access_ops expansion size {n} != {ACCESS_OPS_PER_DIRECTIVE}")
    n2 = len(addr_access_ops())
    if n2 != ACCESS_OPS_PER_DIRECTIVE:
        die(f"addr_access_ops expansion size {n2} != {ACCESS_OPS_PER_DIRECTIVE}")
    return ACCESS_OPS_PER_DIRECTIVE


def independent_expected_row_count(source_text: str) -> int:
    """``primop `` lines plus AccessOps expansions (not the generator's parse)."""
    # See Note [B3 hoisted primop patterns].
    primop_lines = len(_PRIMOP_COUNT_RE.findall(source_text))
    per = access_ops_expansion_count()
    ba = 0
    aa = 0
    for raw in source_text.splitlines():
        s = strip_line_comment(raw).strip()
        if s == "bytearray_access_ops":
            ba += 1
        elif s == "addr_access_ops":
            aa += 1
    return primop_lines + per * (ba + aa)


def consume_braced_haddock(lines: list[str], start: int) -> int:
    """If ``lines[start]`` opens a ``{...}`` haddock, return index after it."""
    if start >= len(lines):
        return start
    s = strip_line_comment(lines[start]).strip()
    if not s.startswith("{"):
        return start
    depth = 0
    j = start
    while j < len(lines):
        chunk = strip_line_comment(lines[j])
        for ch in chunk:
            if ch == "{":
                depth += 1
            elif ch == "}":
                depth -= 1
                if depth == 0:
                    return j + 1
        j += 1
    die(f"unterminated haddock block starting at line {start + 1}")
    return start  # unreachable


def top_level_token(stripped: str) -> str | None:
    """Return the top-level keyword for a non-empty, non-comment line."""
    # See Note [B3 hoisted primop patterns].
    if stripped.startswith("----"):
        return None  # decorative separator; not a semantic token
    if stripped.startswith("{"):
        return "haddock"
    if stripped.startswith("section "):
        return "section"
    if stripped == "defaults":
        return "defaults"
    if _PRIMTYPE_RE.match(stripped):
        return "primtype"
    if _PSEUDOOP_RE.match(stripped):
        return "pseudoop"
    if _PRIMOP_HEAD_RE.match(stripped):
        return "primop"
    if stripped == "bytearray_access_ops":
        return "bytearray_access_ops"
    if stripped == "addr_access_ops":
        return "addr_access_ops"
    if stripped == "thats_all_folks":
        return "thats_all_folks"
    # First whitespace-delimited word for unknown-token diagnostics.
    return stripped.split()[0]


def load_pin() -> dict:
    if not PIN_PATH.is_file():
        die(f"missing pin file {PIN_PATH}")
    return json.loads(PIN_PATH.read_text(encoding="utf-8"))


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def candidate_sources(pin: dict) -> list[Path]:
    rel = pin["relative_path"]
    env = Path(__import__("os").environ["PRIMOPS_TXT"]) if "PRIMOPS_TXT" in __import__("os").environ else None
    out: list[Path] = []
    if env is not None:
        out.append(env)
    out.append(ROOT / ".cache" / "ghc-native" / "src" / rel)
    # Sibling main-tree cache (worktree bootstrap may not copy .cache).
    sibling = ROOT.parent / "jvm-ghc" / ".cache" / "ghc-native" / "src" / Path(rel)
    out.append(sibling)
    out.append(ROOT / pin["vendor_path"])
    return out


def resolve_source(pin: dict, *, require: bool) -> Path | None:
    expected = pin["sha256"]
    seen: list[str] = []
    for path in candidate_sources(pin):
        if not path.is_file():
            seen.append(f"missing:{path}")
            continue
        digest = sha256_file(path)
        if digest != expected:
            seen.append(f"hash-mismatch:{path}:{digest}")
            continue
        return path
    if require:
        obtain = "\n".join(f"  - {line}" for line in pin.get("obtain", []))
        detail = "\n".join(f"  - {s}" for s in seen) or "  (no candidates)"
        die(
            "pinned primops.txt.pp not found or hash mismatch (fail closed).\n"
            f"expected sha256={expected}\ntried:\n{detail}\nobtain:\n{obtain}"
        )
    return None


def strip_line_comment(line: str) -> str:
    if "--" not in line:
        return line
    # Keep strings intact: comments in this file never sit inside quotes on
    # attribute lines we care about; attribute values use { ... } blocks.
    return line.split("--", 1)[0]


def split_top_arrows(sig: str) -> list[str]:
    parts: list[str] = []
    buf: list[str] = []
    depth_paren = 0
    depth_unboxed = 0
    i = 0
    while i < len(sig):
        if sig.startswith("(#", i):
            depth_unboxed += 1
            buf.append("(#")
            i += 2
            continue
        if sig.startswith("#)", i):
            depth_unboxed = max(0, depth_unboxed - 1)
            buf.append("#)")
            i += 2
            continue
        ch = sig[i]
        if ch == "(":
            depth_paren += 1
            buf.append(ch)
            i += 1
            continue
        if ch == ")":
            depth_paren = max(0, depth_paren - 1)
            buf.append(ch)
            i += 1
            continue
        if ch == "-" and i + 1 < len(sig) and sig[i + 1] == ">" and depth_paren == 0 and depth_unboxed == 0:
            parts.append("".join(buf).strip())
            buf = []
            i += 2
            continue
        buf.append(ch)
        i += 1
    tail = "".join(buf).strip()
    if tail:
        parts.append(tail)
    return [p for p in parts if p]


def split_unboxed_tuple(inner: str) -> list[str]:
    parts: list[str] = []
    buf: list[str] = []
    depth_paren = 0
    depth_unboxed = 0
    i = 0
    while i < len(inner):
        if inner.startswith("(#", i):
            depth_unboxed += 1
            buf.append("(#")
            i += 2
            continue
        if inner.startswith("#)", i):
            depth_unboxed = max(0, depth_unboxed - 1)
            buf.append("#)")
            i += 2
            continue
        ch = inner[i]
        if ch == "(":
            depth_paren += 1
            buf.append(ch)
            i += 1
            continue
        if ch == ")":
            depth_paren = max(0, depth_paren - 1)
            buf.append(ch)
            i += 1
            continue
        if ch == "," and depth_paren == 0 and depth_unboxed == 0:
            parts.append("".join(buf).strip())
            buf = []
            i += 1
            continue
        buf.append(ch)
        i += 1
    tail = "".join(buf).strip()
    if tail:
        parts.append(tail)
    return [p for p in parts if p]


def normalize_rep(rep: str) -> str:
    # See Note [B3 hoisted primop patterns].
    return _WS_RE.sub(" ", rep.strip())


def explode_result(res: str) -> list[str]:
    res = normalize_rep(res)
    if res.startswith("(#") and res.endswith("#)"):
        inner = res[2:-2].strip()
        if not inner:
            return []  # (# #) void
        return [normalize_rep(p) for p in split_unboxed_tuple(inner)]
    return [res]


def parse_type_sig(sig: str) -> tuple[list[str], list[str]]:
    sig = normalize_rep(sig)
    if not sig:
        return [], []
    parts = split_top_arrows(sig)
    if not parts:
        return [], []
    if len(parts) == 1:
        return [], explode_result(parts[0])
    operands = [normalize_rep(p) for p in parts[:-1]]
    results = explode_result(parts[-1])
    return operands, results


def unwrap_parens(rep: str) -> str:
    """Strip balanced outer ``(...)`` wrappers; leave ``(# ... #)`` alone."""
    r = normalize_rep(rep)
    while r.startswith("(") and not r.startswith("(#") and r.endswith(")"):
        depth = 0
        end = -1
        i = 0
        while i < len(r):
            if r.startswith("(#", i):
                depth += 1
                i += 2
                continue
            if r.startswith("#)", i):
                depth = max(0, depth - 1)
                i += 2
                continue
            ch = r[i]
            if ch == "(":
                depth += 1
            elif ch == ")":
                depth -= 1
                if depth == 0:
                    end = i
                    break
            i += 1
        if end != len(r) - 1:
            break
        r = r[1:-1].strip()
    return r


def stg_call_arity(
    operand_reps: list[str], result_reps: list[str]
) -> tuple[list[str], list[str]]:
    """W1.10 / X10R-1 saturation rule — single definition.

    ``primops.txt.pp`` / ``table.jsonl`` store *declared type* arity. Some
    exception-family rows (``maskAsyncExceptions#`` and siblings) declare a
    result that is itself ``State# s -> (# State# s, a #)``. GHC STG saturates
    that application at the call site:

    - call arity = type arity + one ``State#``
    - call results = flattened unboxed-tuple result of that function

    ``Primops.Spec`` and ``implemented-specs.tsv`` record the saturated STG
    call shape. Both levels are correct; this rule is the only reconciliation
    used by ``scripts/check_primops.py`` and the compiler TABLE×Spec gate.
    """
    ops = [normalize_rep(x) for x in operand_reps]
    res = [normalize_rep(x) for x in result_reps]
    if len(res) != 1:
        return ops, res
    fn = unwrap_parens(res[0])
    if "->" not in fn:
        return ops, res
    fn_ops, fn_res = parse_type_sig(fn)
    if len(fn_ops) != 1 or not normalize_rep(fn_ops[0]).startswith("State#"):
        return ops, res
    return ops + [normalize_rep(fn_ops[0])], list(fn_res)


def is_vector_row(vector: str) -> bool:
    """True for unexpanded SIMD/vector table rows (share external names with Array).

    AR-6 / AS-5: ``implemented=(name in implemented)`` must not mark
    ``Vec{Index,Read,Write}ByteArrayOp`` rows when ``indexArray#`` /
    ``readArray#`` / ``writeArray#`` are implemented (scalar Array ops).
    """
    return bool(vector) and vector not in ("[]",)


def overlay_implemented(name: str, vector: str, implemented: set[str]) -> bool:
    """R4-overlay rule, single definition (D5/SG3-12).

    A table row is implemented iff its external name is in the implemented
    set AND the row is scalar: vector ByteArray rows share external names
    with Array# index/read/write and must never inherit the flag (AR-6).
    """
    return name in implemented and not is_vector_row(vector)


def load_baseline_names(path: Path = BASELINE_PATH) -> frozenset[str]:
    """Strict baseline-name load (D1/D12): sorted unique 5-field rows.

    Shapes are the guard's job
    (``tests/primops/test_spec_baseline_guard.py``); this is the name set
    the D1 count derives from. Any malformation fails closed: a corrupt
    baseline must never yield a quiet count.
    """
    if not path.is_file():
        die(f"missing Spec baseline {path}")
    raw = path.read_bytes()
    try:
        text = raw.decode("utf-8")
    except UnicodeDecodeError:
        die(f"Spec baseline {path} is not UTF-8")
        raise AssertionError("unreachable")
    if not text.endswith("\n") or text.startswith("\n"):
        die(f"Spec baseline {path}: must be newline-terminated non-empty lines")
    names: list[str] = []
    prev: str | None = None
    for line in text.splitlines():
        fields = line.split("|")
        if len(fields) != 5 or not fields[0]:
            die(f"Spec baseline {path}: bad row shape: {line!r}")
        if prev is not None and not prev < fields[0]:
            die(f"Spec baseline {path}: not strictly sorted at {fields[0]!r}")
        prev = fields[0]
        names.append(fields[0])
    if not names:
        die(f"Spec baseline {path}: empty inventory")
    return frozenset(names)


def _no_dup_object(pairs: list[tuple[str, object]]) -> dict[str, object]:
    """``json`` object hook that fails closed on duplicate keys (SG16-1)."""
    out: dict[str, object] = {}
    for key, value in pairs:
        if key in out:
            die(f"duplicate key {key!r} in family file JSON")
        out[key] = value
    return out


def family_claimed_names(
    table_path: Path = TABLE_JSONL_PATH,
    families_dir: Path = FAMILIES_DIR,
) -> frozenset[str]:
    """External names claimed by the family JSONs (D1 count input).

    Mirrors ``scripts/spec_gen.py`` ``build_inventory`` NAME logic only:
    claims are keyed by ``internal_name`` and external names derive via
    ``table.jsonl``. Unknown internals (SG16-2), vector-row claims (SG16-3),
    duplicate internals across files and duplicate external names (SG16-1)
    all fail closed. Shapes, arity and flags are spec_gen/A1's job and are
    deliberately out of scope here; the A1 gate asserts this set equals
    ``spec_gen.check``'s emission, so the two cannot silently diverge.
    """
    # Note [B3 indexed template claims]
    # Vector-row claims used to reload and revalidate a whole catalog file
    # per claim and then scan all its operations per claim
    # (claims x operations), plus a final ``externals.count`` scan per
    # external (quadratic duplicate detection). Each catalog is now loaded
    # once per ``family_claimed_names`` call and indexed by template, so
    # claims resolve with O(1) lookups; duplicate detection is one pass
    # over a counter dict. Claim order, error precedence, and messages are
    # unchanged: catalogs still load lazily on first need, in file order.
    if not table_path.is_file():
        die(f"missing table {table_path}")
    internal_to_name: dict[str, str] = {}
    internal_to_vector: dict[str, str] = {}
    for lineno, line in enumerate(
        table_path.read_text(encoding="utf-8").splitlines(), 1
    ):
        if not line.strip():
            continue
        try:
            row = json.loads(line)
        except json.JSONDecodeError as exc:
            die(f"{table_path}:{lineno}: invalid JSON: {exc}")
            raise AssertionError("unreachable")
        if not isinstance(row, dict):
            die(f"{table_path}:{lineno}: row is not an object")
        internal = row.get("internal_name")
        name = row.get("name")
        vector = row.get("vector")
        if not isinstance(internal, str) or not internal:
            die(f"{table_path}:{lineno}: bad internal_name")
        if internal in internal_to_name:
            die(f"{table_path}:{lineno}: duplicate internal_name {internal!r}")
        if not isinstance(name, str) or not name:
            die(f"{table_path}:{lineno}: bad name for {internal!r}")
        if not isinstance(vector, str):
            die(f"{table_path}:{lineno}: bad vector for {internal!r}")
        internal_to_name[internal] = name
        internal_to_vector[internal] = vector
    if not internal_to_name:
        die(f"{table_path}: empty table")
    if not families_dir.is_dir():
        die(f"missing families dir {families_dir}")
    files = sorted(families_dir.glob("*.json"))
    if not files:
        die(f"no family files in {families_dir}")
    seen: dict[str, str] = {}
    externals: list[str] = []
    # See Note [B3 indexed template claims]: lazily built once per family,
    # in claim order, so the first vector-row claim for a family pays the
    # catalog load and later claims hit the index.
    template_names_cache: dict[str, dict[str, list[str]]] = {}
    for fam_path in files:
        try:
            doc = json.loads(
                fam_path.read_text(encoding="utf-8"),
                object_pairs_hook=_no_dup_object,
            )
        except json.JSONDecodeError as exc:
            die(f"{fam_path}: invalid JSON: {exc}")
            raise AssertionError("unreachable")
        if not isinstance(doc, dict):
            die(f"{fam_path}: top level is not an object")
        claims = doc.get("claims")
        if not isinstance(claims, dict) or not claims:
            die(f"{fam_path}: claims is not a non-empty object")
        for internal in claims:
            if not isinstance(internal, str) or not internal:
                die(f"{fam_path}: bad claim key {internal!r}")
            if internal in seen:
                die(
                    f"duplicate internal_name {internal!r}: "
                    f"{seen[internal]} and {fam_path.name} (SG16-1)"
                )
            seen[internal] = fam_path.name
            if internal not in internal_to_name:
                die(
                    f"{fam_path.name}: unknown internal_name "
                    f"{internal!r} (SG16-2)"
                )
            if is_vector_row(internal_to_vector[internal]):
                if fam_path.stem == "vecbytearray" and internal in VBA_TEMPLATES:
                    by_template = template_names_cache.get("vecbytearray")
                    if by_template is None:
                        by_template = {}
                        for op in load_vba_catalog():
                            by_template.setdefault(
                                vba_template_of(op), []).append(str(op["name"]))
                        template_names_cache["vecbytearray"] = by_template
                    externals.extend(by_template.get(internal, []))
                    continue
                if fam_path.stem == "vecintegral" and internal in VINT_TEMPLATES:
                    by_template = template_names_cache.get("vecintegral")
                    if by_template is None:
                        by_template = {}
                        for op in load_vint_catalog():
                            by_template.setdefault(
                                vint_template_of(op), []).append(str(op["name"]))
                        template_names_cache["vecintegral"] = by_template
                    externals.extend(by_template.get(internal, []))
                    continue
                if fam_path.stem == "vecarith" and internal in VARITH_TEMPLATES:
                    by_template = template_names_cache.get("vecarith")
                    if by_template is None:
                        by_template = {}
                        for op in load_varith_catalog():
                            by_template.setdefault(
                                varith_template_of(op), []).append(str(op["name"]))
                        template_names_cache["vecarith"] = by_template
                    externals.extend(by_template.get(internal, []))
                    continue
                if fam_path.stem == "vecfmaminmax" and internal in VFMA_TEMPLATES:
                    by_template = template_names_cache.get("vecfmaminmax")
                    if by_template is None:
                        by_template = {}
                        for op in load_vfma_catalog():
                            by_template.setdefault(
                                vfma_template_of(op), []).append(str(op["name"]))
                        template_names_cache["vecfmaminmax"] = by_template
                    externals.extend(by_template.get(internal, []))
                    continue
                if fam_path.stem == "vecstruct" and internal in VSTRUCT_TEMPLATES:
                    by_template = template_names_cache.get("vecstruct")
                    if by_template is None:
                        by_template = {}
                        for op in load_vstruct_catalog():
                            by_template.setdefault(
                                vstruct_template_of(op), []).append(str(op["name"]))
                        template_names_cache["vecstruct"] = by_template
                    externals.extend(by_template.get(internal, []))
                    continue
                if fam_path.stem == "vecoffaddr" and internal in VOFFADDR_TEMPLATES:
                    by_template = template_names_cache.get("vecoffaddr")
                    if by_template is None:
                        by_template = {}
                        for op in load_voffaddr_catalog():
                            by_template.setdefault(
                                voffaddr_template_of(op), []).append(str(op["name"]))
                        template_names_cache["vecoffaddr"] = by_template
                    externals.extend(by_template.get(internal, []))
                    continue
                die(
                    f"{fam_path.name}: vector-row claim "
                    f"{internal!r} (SG16-3)"
                )
            externals.append(internal_to_name[internal])
    if len(set(externals)) != len(externals):
        name_counts: dict[str, int] = {}
        for claimed in externals:
            name_counts[claimed] = name_counts.get(claimed, 0) + 1
        dupes = sorted(
            name for name, count in name_counts.items() if count > 1)
        die(f"duplicate external names in claims: {dupes[:5]} (SG16-1)")
    return frozenset(externals)


def derived_implemented_count() -> int:
    """D1 inventory count: |baseline| + |family-claimed names outside it|.

    Single definition replacing every ``IMPLEMENTED_COUNT`` / ``385`` /
    ``PIN_COUNT`` literal: a family WP adds rows by claiming them, and the
    count follows the claims. Never edited per WP; the baseline half moves
    only with the baseline file at review tags (D12).
    """
    baseline = load_baseline_names()
    return len(baseline) + len(family_claimed_names() - baseline)


# D1 (SG4-4): the implemented count is DERIVED from the ratified baseline
# plus family-file claims, never pinned per WP. Former literal: 385.
IMPLEMENTED_COUNT = derived_implemented_count()

def extract_type_and_attrs(body_lines: list[str]) -> tuple[str, str, dict[str, str]]:
    """Return (category_maybe_empty, type_sig, attrs) from a primop block body."""
    text = "\n".join(strip_line_comment(l) for l in body_lines)
    # Split off trailing haddock { ... } at brace depth, then attributes after `with`.
    # Strategy: find `with` at line-start-ish outside braces.
    attrs: dict[str, str] = {}
    with_idx = None
    depth = 0
    i = 0
    while i < len(text):
        ch = text[i]
        if ch == "{":
            depth += 1
            i += 1
            continue
        if ch == "}":
            depth = max(0, depth - 1)
            i += 1
            continue
        if depth == 0 and text.startswith("with", i) and (i == 0 or text[i - 1].isspace()):
            # ensure not part of a longer word
            end = i + 4
            if end >= len(text) or text[end].isspace() or text[end] == "\n":
                with_idx = i
                break
        i += 1

    head = text if with_idx is None else text[:with_idx]
    attr_text = "" if with_idx is None else text[with_idx + 4 :]

    # Remove haddock { ... } blocks from head for type extraction.
    cleaned: list[str] = []
    depth = 0
    for ch in head:
        if ch == "{":
            depth += 1
            continue
        if ch == "}":
            depth = max(0, depth - 1)
            continue
        if depth == 0:
            cleaned.append(ch)
    head_clean = "".join(cleaned)

    # Parse attributes: key = value, value may be {...} or a token.
    if attr_text.strip():
        attrs.update(parse_attrs(attr_text))

    tokens = head_clean.split()
    category = ""
    type_tokens: list[str] = []
    if tokens and tokens[0] in ("Compare", "GenPrimOp"):
        category = tokens[0]
        type_tokens = tokens[1:]
    else:
        type_tokens = tokens
    type_sig = normalize_rep(" ".join(type_tokens))
    return category, type_sig, attrs


def parse_attrs(attr_text: str) -> dict[str, str]:
    attrs: dict[str, str] = {}
    # Tokenise by finding key = value pairs.
    # See Note [B3 hoisted primop patterns]: the key pattern is compiled
    # once, and the value match runs positionally (no per-attribute
    # slice copy).
    pos = 0
    text = attr_text
    while True:
        m = _ATTR_KEY_RE.search(text, pos)
        if not m:
            break
        key = m.group(1)
        i = m.end()
        if i < len(text) and text[i] == "{":
            depth = 0
            j = i
            while j < len(text):
                if text[j] == "{":
                    depth += 1
                elif text[j] == "}":
                    depth -= 1
                    if depth == 0:
                        j += 1
                        break
                j += 1
            attrs[key] = text[i:j].strip()
            pos = j
        else:
            mval = _NONSPACE_RE.match(text, i)
            if not mval:
                break
            attrs[key] = mval.group(1)
            pos = mval.end()
    return attrs


# Note [B3 precomputed line views]
# ``parse_primops`` re-examines lines many times: the primop-body scan
# re-strips the blank-lookahead window, and the body collector re-strips
# lines it appends. Both views (comment-stripped, and stripped) are
# computed once up front, so each source line is stripped exactly once
# and the parse stays a single forward pass.
def parse_primops(source_text: str, *, target_defined: set[str], implemented: set[str]) -> list[PrimopRow]:
    lines = source_text.splitlines()
    code = [strip_line_comment(l) for l in lines]
    stripped_lines = [c.strip() for c in code]
    state = ParseState()
    rows: list[PrimopRow] = []
    i = 0
    index = 0

    def is_block_terminator(s: str) -> bool:
        tok = top_level_token(s) if s else None
        if tok in {
            "primop",
            "primtype",
            "pseudoop",
            "section",
            "defaults",
            "bytearray_access_ops",
            "addr_access_ops",
            "thats_all_folks",
        }:
            return True
        if s.startswith("#") or s.startswith("----"):
            return True
        return False

    def append_row(
        *,
        internal: str,
        name: str,
        category: str,
        type_sig: str,
        effect: str,
        can_fail_warning: str,
        vector: str,
    ) -> None:
        nonlocal index
        if effect not in {"NoEffect", "CanFail", "ReadWriteEffect", "ThrowsException"}:
            die(f"unknown effect {effect!r} for primop {name}")
        operands, results = parse_type_sig(type_sig)
        index += 1
        rows.append(
            PrimopRow(
                index=index,
                internal_name=internal,
                name=name,
                category=category,
                section=state.section,
                operand_reps=operands,
                result_reps=results,
                can_fail=(effect == "CanFail"),
                can_fail_warning=can_fail_warning,
                effect_class=effect,
                # Scalar rows only: vector ByteArray rows share external names
                # with Array# index/read/write (AR-6 / TA-4). Do not mark
                # Vec{Index,Read,Write}ByteArrayOp target_defined by name.
                target_defined=overlay_implemented(name, vector, target_defined),
                implemented=overlay_implemented(name, vector, implemented),
                vector=vector,
                type_sig=type_sig,
            )
        )

    def append_access_entries(entries: list[_AccessOpEntry]) -> None:
        for e in entries:
            append_row(
                internal=e.internal_name,
                name=e.name,
                category="GenPrimOp",
                type_sig=e.type_sig,
                effect=e.effect,
                can_fail_warning=e.can_fail_warning,
                vector="[]",
            )

    while i < len(lines):
        raw = lines[i]
        # See Note [B3 precomputed line views].
        line = code[i].rstrip()
        stripped = stripped_lines[i]
        if not stripped:
            i += 1
            continue
        if stripped.startswith("#"):
            # Consume cpp directives, including backslash-continued #define bodies.
            # Continuation lines do not start with '#'; leave them inside this skip.
            # Bare unknown genprimopcode tokens outside cpp still fail closed below.
            while i < len(lines):
                cur = lines[i].rstrip()
                i += 1
                if not cur.endswith("\\"):
                    break
            continue
        if stripped.startswith("----"):
            i += 1
            continue

        tok = top_level_token(stripped)
        if tok is None:
            die(f"unrecognised top-level line {i + 1}: {raw!r}")
        if tok not in KNOWN_TOP_LEVEL:
            die(
                f"unknown top-level token {tok!r} at line {i + 1} "
                f"(fail closed; known={sorted(KNOWN_TOP_LEVEL)})"
            )

        if tok == "thats_all_folks":
            break

        if tok == "haddock":
            i = consume_braced_haddock(lines, i)
            continue

        if tok == "section":
            # See Note [B3 hoisted primop patterns].
            m = _SECTION_RE.match(stripped)
            state.section = m.group(1) if m else stripped
            i += 1
            # Optional section documentation on following lines.
            i = consume_braced_haddock(lines, i)
            continue

        if tok == "defaults":
            j = i + 1
            block: list[str] = []
            while j < len(lines):
                # See Note [B3 precomputed line views].
                s = stripped_lines[j]
                if is_block_terminator(s):
                    break
                if s and not _ATTR_KEY_PREFIX_RE.match(s):
                    break
                if s:
                    block.append(s)
                j += 1
            attrs = parse_attrs("\n".join(block))
            if "effect" in attrs:
                state.defaults_effect = attrs["effect"].rstrip(".`")
            i = j
            continue

        if tok == "primtype":
            i += 1
            while i < len(lines):
                # See Note [B3 precomputed line views].
                s = stripped_lines[i]
                if not s:
                    i += 1
                    continue
                if is_block_terminator(s):
                    break
                if s.startswith("{"):
                    i = consume_braced_haddock(lines, i)
                    continue
                i += 1
            continue

        if tok == "pseudoop":
            # Recognised but not expanded into table rows (not AccessOps surface).
            i += 1
            while i < len(lines):
                # See Note [B3 precomputed line views].
                s = stripped_lines[i]
                if not s:
                    i += 1
                    continue
                if is_block_terminator(s):
                    break
                if s.startswith("{"):
                    i = consume_braced_haddock(lines, i)
                    continue
                i += 1
            continue

        if tok == "bytearray_access_ops":
            append_access_entries(bytearray_access_ops())
            i += 1
            continue

        if tok == "addr_access_ops":
            append_access_entries(addr_access_ops())
            i += 1
            continue

        if tok == "primop":
            # See Note [B3 hoisted primop patterns].
            m = _PRIMOP_LINE_RE.match(stripped)
            if not m:
                die(f"unparseable primop line {i + 1}: {raw}")
            internal, name, rest = m.group(1), m.group(2), m.group(3)
            body = [rest] if rest.strip() else []
            j = i + 1
            while j < len(lines):
                # See Note [B3 precomputed line views].
                s = stripped_lines[j]
                if not s:
                    k = j + 1
                    while k < len(lines) and not stripped_lines[k]:
                        k += 1
                    if k >= len(lines):
                        break
                    nxt = stripped_lines[k]
                    if is_block_terminator(nxt):
                        break
                    body.append("")
                    j += 1
                    continue
                if is_block_terminator(s):
                    break
                body.append(code[j])
                j += 1
            cat_rest, type_sig, attrs = extract_type_and_attrs(body)
            category = cat_rest
            if not category:
                die(f"missing category for primop {name} at line {i + 1}")
            effect = attrs.get("effect", state.defaults_effect).rstrip(".`")
            if category == "Compare" and not type_sig:
                die(f"Compare primop {name} missing type at line {i + 1}")
            append_row(
                internal=internal,
                name=name,
                category=category,
                type_sig=type_sig,
                effect=effect,
                can_fail_warning=attrs.get("can_fail_warning", ""),
                vector=attrs.get("vector", "[]"),
            )
            i = j
            continue

        die(f"internal error: unhandled token {tok!r} at line {i + 1}")
    return rows


def load_implemented() -> set[str]:
    if not IMPLEMENTED_NAMES_PATH.is_file():
        die(f"missing {IMPLEMENTED_NAMES_PATH}")
    names = [ln.strip() for ln in IMPLEMENTED_NAMES_PATH.read_text(encoding="utf-8").splitlines() if ln.strip()]
    if len(names) != IMPLEMENTED_COUNT:
        die(f"expected {IMPLEMENTED_COUNT} implemented names, found {len(names)}")
    return set(names)


def load_target_defined() -> set[str]:
    data = json.loads(TARGET_DEFINED_PATH.read_text(encoding="utf-8"))
    names = set(data["names"])
    # Sanity: every edge_row primop is in names.
    for edge in data.get("edge_rows", []):
        for n in edge["primops"]:
            if n not in names:
                die(f"edge {edge['id']} names {n} missing from target_defined.names")
    edges = data.get("edge_rows", [])
    d5_ids = {e["id"] for e in edges if str(e.get("id", "")).startswith("D5-")}
    expected_d5 = {f"D5-{i:02d}" for i in range(1, 12)}
    if d5_ids != expected_d5:
        die(f"expected D5-01..D5-11 edge_rows intact, found {sorted(d5_ids)}")
    if len(edges) < 11:
        die(f"expected at least 11 edge_rows, found {len(edges)}")
    return names


def write_table(rows: list[PrimopRow], out_dir: Path) -> None:
    out_dir.mkdir(parents=True, exist_ok=True)
    jsonl = out_dir / "table.jsonl"
    tsv = out_dir / "table.tsv"
    meta = out_dir / "table.meta.json"
    with jsonl.open("w", encoding="utf-8", newline="\n") as f:
        for row in rows:
            f.write(json.dumps(asdict(row), separators=(",", ":"), ensure_ascii=False))
            f.write("\n")
    headers = [
        "index",
        "internal_name",
        "name",
        "category",
        "section",
        "operand_reps",
        "result_reps",
        "can_fail",
        "can_fail_warning",
        "effect_class",
        "target_defined",
        "implemented",
        "vector",
        "type_sig",
    ]
    with tsv.open("w", encoding="utf-8", newline="\n") as f:
        f.write("\t".join(headers) + "\n")
        for row in rows:
            vals = [
                str(row.index),
                row.internal_name,
                row.name,
                row.category,
                row.section.replace("\t", " "),
                json.dumps(row.operand_reps, separators=(",", ":")),
                json.dumps(row.result_reps, separators=(",", ":")),
                "true" if row.can_fail else "false",
                row.can_fail_warning.replace("\t", " "),
                row.effect_class,
                "true" if row.target_defined else "false",
                "true" if row.implemented else "false",
                row.vector.replace("\t", " "),
                row.type_sig.replace("\t", " "),
            ]
            f.write("\t".join(vals) + "\n")
    meta.write_text(
        json.dumps(
            {
                "schema_version": 1,
                "row_count": len(rows),
                "distinct_names": len({r.name for r in rows}),
                "implemented_count": sum(1 for r in rows if r.implemented),
                "target_defined_count": sum(1 for r in rows if r.target_defined),
                "can_fail_count": sum(1 for r in rows if r.can_fail),
                "can_fail_warning_count": sum(1 for r in rows if r.can_fail_warning),
            },
            indent=2,
            sort_keys=True,
        )
        + "\n",
        encoding="utf-8",
    )


def java_string(s: str) -> str:
    return json.dumps(s, ensure_ascii=False)


def write_compiler_stubs(rows: list[PrimopRow], out_dir: Path) -> None:
    out_dir.mkdir(parents=True, exist_ok=True)
    path = out_dir / "RefusingPrimopTable.java"
    refused = [r for r in rows if not r.implemented]
    lines = [
        "// SPDX-License-Identifier: Apache-2.0",
        "// GENERATED by scripts/generate_primops.py — do not edit.",
        "// Not wired into production compiler. Future Admission/Primops dual-read may import this.",
        "package ghcjvm.compiler.primops.generated;",
        "",
        "import java.util.Collections;",
        "import java.util.LinkedHashMap;",
        "import java.util.Map;",
        "",
        "/** Refusing stubs for every GHC primop not yet implemented in Primops.java. */",
        "public final class RefusingPrimopTable {",
        "  private RefusingPrimopTable() {}",
        "",
        "  public static final class Row {",
        "    public final String internalName;",
        "    public final String name;",
        "    public final String[] operandReps;",
        "    public final String[] resultReps;",
        "    public final boolean canFail;",
        "    public final String effectClass;",
        "    public final boolean targetDefined;",
        "",
        "    public Row(String internalName, String name, String[] operandReps, String[] resultReps,",
        "        boolean canFail, String effectClass, boolean targetDefined) {",
        "      this.internalName = internalName;",
        "      this.name = name;",
        "      this.operandReps = operandReps;",
        "      this.resultReps = resultReps;",
        "      this.canFail = canFail;",
        "      this.effectClass = effectClass;",
        "      this.targetDefined = targetDefined;",
        "    }",
        "  }",
        "",
        "  private static final Map<String, Row> BY_INTERNAL;",
        "  static {",
        "    Map<String, Row> m = new LinkedHashMap<>();",
    ]
    for r in refused:
        op = ", ".join(java_string(x) for x in r.operand_reps)
        res = ", ".join(java_string(x) for x in r.result_reps)
        lines.append(
            "    m.put("
            + java_string(r.internal_name)
            + ", new Row("
            + java_string(r.internal_name)
            + ", "
            + java_string(r.name)
            + ", new String[] {"
            + op
            + "}, new String[] {"
            + res
            + "}, "
            + ("true" if r.can_fail else "false")
            + ", "
            + java_string(r.effect_class)
            + ", "
            + ("true" if r.target_defined else "false")
            + "));"
        )
    lines += [
        "    BY_INTERNAL = Collections.unmodifiableMap(m);",
        "  }",
        "",
        "  public static Map<String, Row> all() { return BY_INTERNAL; }",
        "",
        "  /** Always refuses: production emitters live in Primops.java until Goal 0024 wiring. */",
        "  public static void refuse(String name) {",
        "    throw new UnsupportedOperationException(\"primop not implemented: \" + name);",
        "  }",
        "}",
        "",
    ]
    path.write_text("\n".join(lines), encoding="utf-8")


def write_rts_stubs(rows: list[PrimopRow], out_dir: Path) -> None:
    out_dir.mkdir(parents=True, exist_ok=True)
    path = out_dir / "RefusingPrimopRts.java"
    refused = [r for r in rows if not r.implemented]
    lines = [
        "// SPDX-License-Identifier: Apache-2.0",
        "// GENERATED by scripts/generate_primops.py — do not edit.",
        "// Not wired into production RTS.",
        "package ghcjvm.rts.primops.generated;",
        "",
        "import java.util.Collections;",
        "import java.util.LinkedHashSet;",
        "import java.util.Set;",
        "",
        "/** Refusing RTS entry points for unimplemented primops (skeleton only). */",
        "public final class RefusingPrimopRts {",
        "  private RefusingPrimopRts() {}",
        "",
        "  private static final Set<String> REFUSED;",
        "  static {",
        "    Set<String> s = new LinkedHashSet<>();",
    ]
    # Unique by external name for RTS surface (duplicates: vector vs array share names).
    seen: set[str] = set()
    for r in refused:
        if r.name in seen:
            continue
        seen.add(r.name)
        lines.append(f"    s.add({java_string(r.name)});")
    lines += [
        "    REFUSED = Collections.unmodifiableSet(s);",
        "  }",
        "",
        "  public static Set<String> refusedNames() { return REFUSED; }",
        "",
        "  public static void refuse(String name) {",
        "    throw new UnsupportedOperationException(\"RTS primop not implemented: \" + name);",
        "  }",
        "}",
        "",
    ]
    path.write_text("\n".join(lines), encoding="utf-8")


def write_test_skeletons(rows: list[PrimopRow], out_dir: Path) -> None:
    out_dir.mkdir(parents=True, exist_ok=True)
    path = out_dir / "test_unimplemented_primop_skeletons.py"
    refused = [r for r in rows if not r.implemented]
    names = []
    seen: set[str] = set()
    for r in refused:
        if r.name in seen:
            continue
        seen.add(r.name)
        names.append(r.name)

    def safe_id(n: str) -> str:
        # See Note [B3 hoisted primop patterns].
        return _SAFE_ID_RE.sub("_", n)

    body = [
        "#!/usr/bin/env python3",
        "# SPDX-License-Identifier: Apache-2.0",
        "# GENERATED by scripts/generate_primops.py — do not edit.",
        "# Failing skeletons for unimplemented primops. Not wired into make check yet.",
        '"""Each unimplemented primop must eventually gain a differential case.',
        "",
        "These tests fail on purpose until Goal 0024 family WPs implement the op.",
        "Each primop has a distinct test id so family WPs can flip one at a time.",
        '"""',
        "from __future__ import annotations",
        "",
        "import unittest",
        "",
        "UNIMPLEMENTED = [",
    ]
    for n in names:
        body.append(f"    {json.dumps(n)},")
    body += [
        "]",
        "",
        "",
        "class UnimplementedPrimopSkeletons(unittest.TestCase):",
        "    def test_count(self) -> None:",
        f"        self.assertEqual(len(UNIMPLEMENTED), {len(names)})",
        "",
    ]
    for n in names:
        sid = safe_id(n)
        body += [
            f"    def test_unimplemented_{sid}(self) -> None:",
            f"        self.fail(",
            f"            'primop {n} still lacks differential evidence; '",
            f"            'see primops/generated/doc-rows.md'",
            f"        )",
            "",
        ]
    body += [
        "",
        "if __name__ == '__main__':",
        "    unittest.main()",
        "",
    ]
    path.write_text("\n".join(body), encoding="utf-8")


def write_doc_rows(rows: list[PrimopRow], out_dir: Path) -> None:
    out_dir.mkdir(parents=True, exist_ok=True)
    path = out_dir / "doc-rows.md"
    lines = [
        "<!-- SPDX-License-Identifier: Apache-2.0 -->",
        "<!-- GENERATED by scripts/generate_primops.py — do not edit. -->",
        "",
        "# Primop table (generated)",
        "",
        f"Rows: {len(rows)}. Implemented: {sum(1 for r in rows if r.implemented)}. "
        f"CanFail: {sum(1 for r in rows if r.can_fail)}. "
        f"can_fail_warning: {sum(1 for r in rows if r.can_fail_warning)}. "
        f"Target-defined: {sum(1 for r in rows if r.target_defined)}.",
        "",
        "| # | name | operands | results | CanFail | warn | effect | TD | impl | section |",
        "|---|---|---|---|---|---|---|---|---|---|",
    ]
    for r in rows:
        op = ", ".join(r.operand_reps) if r.operand_reps else "—"
        res = ", ".join(r.result_reps) if r.result_reps else "—"
        warn = r.can_fail_warning or "—"
        lines.append(
            f"| {r.index} | `{r.name}` | `{op}` | `{res}` | "
            f"{'Y' if r.can_fail else 'N'} | {warn} | {r.effect_class} | "
            f"{'Y' if r.target_defined else 'N'} | {'Y' if r.implemented else 'N'} | {r.section} |"
        )
    lines.append("")
    path.write_text("\n".join(lines), encoding="utf-8")


def expand_vba_table_rows(
    rows: list[PrimopRow], *, target_defined: set[str], implemented: set[str]
) -> list[PrimopRow]:
    """Deterministic MEM180-ByteArray concrete rows from the pinned catalog.

    Validates the six template rows are present as unexpanded vector rows
    with the pinned operand/result shapes, then appends one scalar-shaped
    (``vector="[]"``) concrete row per catalog operation. Concrete rows
    inherit effect/can_fail/warning/section from their template; the
    vector-lane rep uses the GHC ``ElementXlanes#`` spelling.
    """
    by_internal = {r.internal_name: r for r in rows}
    template_shapes = {
        "VecIndexByteArrayOp": (["ByteArray#", "Int#"], ["VECTOR"]),
        "VecReadByteArrayOp": (
            ["MutableByteArray# s", "Int#", "State# s"], ["State# s", "VECTOR"]),
        "VecWriteByteArrayOp": (
            ["MutableByteArray# s", "Int#", "VECTOR", "State# s"], ["State# s"]),
        "VecIndexScalarByteArrayOp": (["ByteArray#", "Int#"], ["VECTOR"]),
        "VecReadScalarByteArrayOp": (
            ["MutableByteArray# s", "Int#", "State# s"], ["State# s", "VECTOR"]),
        "VecWriteScalarByteArrayOp": (
            ["MutableByteArray# s", "Int#", "VECTOR", "State# s"], ["State# s"]),
    }
    for template, (want_ops, want_res) in template_shapes.items():
        row = by_internal.get(template)
        if row is None or not is_vector_row(row.vector):
            die(f"vecbytearray expansion: template {template} missing or scalar")
        if row.operand_reps != want_ops or row.result_reps != want_res:
            die(f"vecbytearray expansion: template {template} shape drifted")
    catalog = load_vba_catalog()
    table_names = {r.name for r in rows}
    out: list[PrimopRow] = []
    index = len(rows)
    for op in catalog:
        name = str(op["name"])
        element = str(op["element"])
        lanes = int(str(op["lanes"]))
        helper = str(op["helper"])
        template = vba_template_of(op)
        trow = by_internal[template]
        vec = f"{element}X{lanes}#"
        if helper in ("indexArray", "indexArrayAs"):
            operands = ["ByteArray#", "Int#"]
            results = [vec]
            type_sig = f"ByteArray# -> Int# -> {vec}"
        elif helper in ("readArray", "readArrayAs"):
            operands = ["MutableByteArray# s", "Int#", "State# s"]
            results = ["State# s", vec]
            type_sig = (
                f"MutableByteArray# s -> Int# -> State# s -> (# State# s, {vec} #)"
            )
        else:
            operands = ["MutableByteArray# s", "Int#", vec, "State# s"]
            results = ["State# s"]
            type_sig = (
                f"MutableByteArray# s -> Int# -> {vec} -> State# s -> State# s"
            )
        if name in table_names:
            die(f"vecbytearray expansion: {name} collides with a table name")
        table_names.add(name)
        index += 1
        out.append(
            PrimopRow(
                index=index,
                internal_name=f"{template}_{element}{lanes}",
                name=name,
                category="GenPrimOp",
                section=trow.section,
                operand_reps=operands,
                result_reps=results,
                can_fail=trow.can_fail,
                can_fail_warning=trow.can_fail_warning,
                effect_class=trow.effect_class,
                target_defined=overlay_implemented(name, "[]", target_defined),
                implemented=overlay_implemented(name, "[]", implemented),
                vector="[]",
                type_sig=type_sig,
            )
        )
    return out


def expand_vint_table_rows(
    rows: list[PrimopRow], *, target_defined: set[str], implemented: set[str]
) -> list[PrimopRow]:
    """Deterministic INTDIV48 concrete rows from the pinned catalog.

    Validates the two template rows are present as unexpanded vector rows
    with the pinned operand/result shapes, then appends one scalar-shaped
    (``vector="[]"``) concrete row per catalog operation. Concrete rows
    inherit effect/can_fail/warning/section from their template; the
    vector-lane rep uses the GHC ``ElementXlanes#`` spelling.
    """
    by_internal = {r.internal_name: r for r in rows}
    template_shapes = {
        "VecQuotOp": (["VECTOR", "VECTOR"], ["VECTOR"]),
        "VecRemOp": (["VECTOR", "VECTOR"], ["VECTOR"]),
    }
    for template, (want_ops, want_res) in template_shapes.items():
        row = by_internal.get(template)
        if row is None or not is_vector_row(row.vector):
            die(f"vecintegral expansion: template {template} missing or scalar")
        if row.operand_reps != want_ops or row.result_reps != want_res:
            die(f"vecintegral expansion: template {template} shape drifted")
    catalog = load_vint_catalog()
    table_names = {r.name for r in rows}
    out: list[PrimopRow] = []
    index = len(rows)
    for op in catalog:
        name = str(op["name"])
        element = str(op["element"])
        lanes = int(str(op["lanes"]))
        template = vint_template_of(op)
        trow = by_internal[template]
        vec = f"{element}X{lanes}#"
        operands = [vec, vec]
        results = [vec]
        type_sig = f"{vec} -> {vec} -> {vec}"
        if name in table_names:
            die(f"vecintegral expansion: {name} collides with a table name")
        table_names.add(name)
        index += 1
        out.append(
            PrimopRow(
                index=index,
                internal_name=f"{template}_{element}{lanes}",
                name=name,
                category="GenPrimOp",
                section=trow.section,
                operand_reps=operands,
                result_reps=results,
                can_fail=trow.can_fail,
                can_fail_warning=trow.can_fail_warning,
                effect_class=trow.effect_class,
                target_defined=overlay_implemented(name, "[]", target_defined),
                implemented=overlay_implemented(name, "[]", implemented),
                vector="[]",
                type_sig=type_sig,
            )
        )
    return out


def expand_varith_table_rows(
    rows: list[PrimopRow], *, target_defined: set[str], implemented: set[str]
) -> list[PrimopRow]:
    """Deterministic ARITH114 concrete rows from the pinned catalog."""
    by_internal = {r.internal_name: r for r in rows}
    template_shapes = {
        "VecAddOp": (["VECTOR", "VECTOR"], ["VECTOR"]),
        "VecSubOp": (["VECTOR", "VECTOR"], ["VECTOR"]),
        "VecMulOp": (["VECTOR", "VECTOR"], ["VECTOR"]),
        "VecDivOp": (["VECTOR", "VECTOR"], ["VECTOR"]),
        "VecNegOp": (["VECTOR"], ["VECTOR"]),
    }
    for template, (want_ops, want_res) in template_shapes.items():
        row = by_internal.get(template)
        if row is None or not is_vector_row(row.vector):
            die(f"vecarith expansion: template {template} missing or scalar")
        if row.operand_reps != want_ops or row.result_reps != want_res:
            die(f"vecarith expansion: template {template} shape drifted")
    catalog = load_varith_catalog()
    table_names = {r.name for r in rows}
    out: list[PrimopRow] = []
    index = len(rows)
    for op in catalog:
        name = str(op["name"])
        element = str(op["element"])
        lanes = int(str(op["lanes"]))
        template = varith_template_of(op)
        trow = by_internal[template]
        vec = f"{element}X{lanes}#"
        arity = int(str(op["arity"]))
        operands = [vec] * arity
        results = [vec]
        type_sig = " -> ".join(operands + results)
        if name in table_names:
            die(f"vecarith expansion: {name} collides with a table name")
        table_names.add(name)
        index += 1
        out.append(
            PrimopRow(
                index=index,
                internal_name=f"{template}_{element}{lanes}",
                name=name,
                category="GenPrimOp",
                section=trow.section,
                operand_reps=operands,
                result_reps=results,
                can_fail=trow.can_fail,
                can_fail_warning=trow.can_fail_warning,
                effect_class=trow.effect_class,
                target_defined=overlay_implemented(name, "[]", target_defined),
                implemented=overlay_implemented(name, "[]", implemented),
                vector="[]",
                type_sig=type_sig,
            )
        )
    return out


def expand_vfma_table_rows(
    rows: list[PrimopRow], *, target_defined: set[str], implemented: set[str]
) -> list[PrimopRow]:
    """Deterministic FMAMINMAX84 concrete rows from the pinned catalog."""
    by_internal = {r.internal_name: r for r in rows}
    template_shapes = {
        "VecFMAdd": (["VECTOR", "VECTOR", "VECTOR"], ["VECTOR"]),
        "VecFMSub": (["VECTOR", "VECTOR", "VECTOR"], ["VECTOR"]),
        "VecFNMAdd": (["VECTOR", "VECTOR", "VECTOR"], ["VECTOR"]),
        "VecFNMSub": (["VECTOR", "VECTOR", "VECTOR"], ["VECTOR"]),
        "VecMinOp": (["VECTOR", "VECTOR"], ["VECTOR"]),
        "VecMaxOp": (["VECTOR", "VECTOR"], ["VECTOR"]),
    }
    for template, (want_ops, want_res) in template_shapes.items():
        row = by_internal.get(template)
        if row is None or not is_vector_row(row.vector):
            die(f"vecfmaminmax expansion: template {template} missing or scalar")
        if row.operand_reps != want_ops or row.result_reps != want_res:
            die(f"vecfmaminmax expansion: template {template} shape drifted")
    catalog = load_vfma_catalog()
    table_names = {r.name for r in rows}
    out: list[PrimopRow] = []
    index = len(rows)
    for op in catalog:
        name = str(op["name"])
        element = str(op["element"])
        lanes = int(str(op["lanes"]))
        template = vfma_template_of(op)
        trow = by_internal[template]
        vec = f"{element}X{lanes}#"
        arity = int(str(op["arity"]))
        operands = [vec] * arity
        results = [vec]
        type_sig = " -> ".join(operands + results)
        if name in table_names:
            die(f"vecfmaminmax expansion: {name} collides with a table name")
        table_names.add(name)
        index += 1
        out.append(
            PrimopRow(
                index=index,
                internal_name=f"{template}_{element}{lanes}",
                name=name,
                category="GenPrimOp",
                section=trow.section,
                operand_reps=operands,
                result_reps=results,
                can_fail=trow.can_fail,
                can_fail_warning=trow.can_fail_warning,
                effect_class=trow.effect_class,
                target_defined=overlay_implemented(name, "[]", target_defined),
                implemented=overlay_implemented(name, "[]", implemented),
                vector="[]",
                type_sig=type_sig,
            )
        )
    return out


def _vec_type_sig(operands: list[str], results: list[str]) -> str:
    """GHC-style type signature; multi-results use the (# #) tuple form."""
    tail = [f"(# {', '.join(results)} #)"] if len(results) > 1 else list(results)
    return " -> ".join(operands + tail)


def expand_vstruct_table_rows(
    rows: list[PrimopRow], *, target_defined: set[str], implemented: set[str]
) -> list[PrimopRow]:
    """Deterministic STRUCT150 concrete rows from the pinned catalog."""
    by_internal = {r.internal_name: r for r in rows}
    template_shapes = {
        "VecBroadcastOp": (["SCALAR"], ["VECTOR"]),
        "VecPackOp": (["VECTUPLE"], ["VECTOR"]),
        "VecUnpackOp": (["VECTOR"], ["VECTUPLE"]),
        "VecInsertOp": (["VECTOR", "SCALAR", "Int#"], ["VECTOR"]),
        "VecShuffleOp": (["VECTOR", "VECTOR", "INTVECTUPLE"], ["VECTOR"]),
    }
    for template, (want_ops, want_res) in template_shapes.items():
        row = by_internal.get(template)
        if row is None or not is_vector_row(row.vector):
            die(f"vecstruct expansion: template {template} missing or scalar")
        if row.operand_reps != want_ops or row.result_reps != want_res:
            die(f"vecstruct expansion: template {template} shape drifted")
    catalog = load_vstruct_catalog()
    table_names = {r.name for r in rows}
    out: list[PrimopRow] = []
    index = len(rows)
    for op in catalog:
        name = str(op["name"])
        element = str(op["element"])
        lanes = int(str(op["lanes"]))
        template = vstruct_template_of(op)
        trow = by_internal[template]
        operands = [str(x) for x in (op["arg_reps"] or [])]
        results = [str(x) for x in (op["result_reps"] or [])]
        type_sig = _vec_type_sig(operands, results)
        if name in table_names:
            die(f"vecstruct expansion: {name} collides with a table name")
        table_names.add(name)
        index += 1
        out.append(
            PrimopRow(
                index=index,
                internal_name=f"{template}_{element}{lanes}",
                name=name,
                category="GenPrimOp",
                section=trow.section,
                operand_reps=operands,
                result_reps=results,
                can_fail=trow.can_fail,
                can_fail_warning=trow.can_fail_warning,
                effect_class=trow.effect_class,
                target_defined=overlay_implemented(name, "[]", target_defined),
                implemented=overlay_implemented(name, "[]", implemented),
                vector="[]",
                type_sig=type_sig,
            )
        )
    return out


def expand_voffaddr_table_rows(
    rows: list[PrimopRow], *, target_defined: set[str], implemented: set[str]
) -> list[PrimopRow]:
    """Deterministic OffAddr180 concrete rows from the pinned catalog."""
    by_internal = {r.internal_name: r for r in rows}
    template_shapes = {
        "VecIndexOffAddrOp": (["Addr#", "Int#"], ["VECTOR"]),
        "VecReadOffAddrOp": (["Addr#", "Int#", "State# s"], ["State# s", "VECTOR"]),
        "VecWriteOffAddrOp": (["Addr#", "Int#", "VECTOR", "State# s"], ["State# s"]),
        "VecIndexScalarOffAddrOp": (["Addr#", "Int#"], ["VECTOR"]),
        "VecReadScalarOffAddrOp": (
            ["Addr#", "Int#", "State# s"], ["State# s", "VECTOR"]),
        "VecWriteScalarOffAddrOp": (
            ["Addr#", "Int#", "VECTOR", "State# s"], ["State# s"]),
    }
    for template, (want_ops, want_res) in template_shapes.items():
        row = by_internal.get(template)
        if row is None or not is_vector_row(row.vector):
            die(f"vecoffaddr expansion: template {template} missing or scalar")
        if row.operand_reps != want_ops or row.result_reps != want_res:
            die(f"vecoffaddr expansion: template {template} shape drifted")
    catalog = load_voffaddr_catalog()
    table_names = {r.name for r in rows}
    out: list[PrimopRow] = []
    index = len(rows)
    for op in catalog:
        name = str(op["name"])
        element = str(op["element"])
        lanes = int(str(op["lanes"]))
        template = voffaddr_template_of(op)
        trow = by_internal[template]
        operands = [str(x) for x in (op["arg_reps"] or [])]
        results = [str(x) for x in (op["result_reps"] or [])]
        type_sig = _vec_type_sig(operands, results)
        if name in table_names:
            die(f"vecoffaddr expansion: {name} collides with a table name")
        table_names.add(name)
        index += 1
        out.append(
            PrimopRow(
                index=index,
                internal_name=f"{template}_{element}{lanes}",
                name=name,
                category="GenPrimOp",
                section=trow.section,
                operand_reps=operands,
                result_reps=results,
                can_fail=trow.can_fail,
                can_fail_warning=trow.can_fail_warning,
                effect_class=trow.effect_class,
                target_defined=overlay_implemented(name, "[]", target_defined),
                implemented=overlay_implemented(name, "[]", implemented),
                vector="[]",
                type_sig=type_sig,
            )
        )
    return out


def generate_into(out_dir: Path, source: Path, pin: dict) -> list[PrimopRow]:
    target_defined = load_target_defined()
    implemented = load_implemented()
    text = source.read_text(encoding="utf-8")
    vba_rows = len(load_vba_catalog())
    vint_rows = len(load_vint_catalog())
    varith_rows = len(load_varith_catalog())
    vfma_rows = len(load_vfma_catalog())
    vstruct_rows = len(load_vstruct_catalog())
    voffaddr_rows = len(load_voffaddr_catalog())
    expected_independent = independent_expected_row_count(text) + vba_rows + vint_rows + varith_rows + vfma_rows + vstruct_rows + voffaddr_rows
    if expected_independent != pin["expected_primop_rows"]:
        die(
            f"PIN expected_primop_rows={pin['expected_primop_rows']} drifts from "
            f"independent count {expected_independent} "
            f"(primop lines + AccessOps expansions + {vba_rows} vecbytearray"
            f" + {vint_rows} vecintegral + {varith_rows} vecarith"
            f" + {vfma_rows} vecfmaminmax + {vstruct_rows} vecstruct"
            f" + {voffaddr_rows} vecoffaddr)"
        )
    rows = parse_primops(text, target_defined=target_defined, implemented=implemented)
    rows = rows + expand_vba_table_rows(
        rows, target_defined=target_defined, implemented=implemented
    )
    rows = rows + expand_vint_table_rows(
        rows, target_defined=target_defined, implemented=implemented
    )
    rows = rows + expand_varith_table_rows(
        rows, target_defined=target_defined, implemented=implemented
    )
    rows = rows + expand_vfma_table_rows(
        rows, target_defined=target_defined, implemented=implemented
    )
    rows = rows + expand_vstruct_table_rows(
        rows, target_defined=target_defined, implemented=implemented
    )
    rows = rows + expand_voffaddr_table_rows(
        rows, target_defined=target_defined, implemented=implemented
    )
    expected = pin["expected_primop_rows"]
    if len(rows) != expected:
        die(f"expected {expected} primop rows, parsed {len(rows)}")
    distinct = len({r.name for r in rows})
    if distinct != pin["expected_distinct_names"]:
        die(f"expected {pin['expected_distinct_names']} distinct names, got {distinct}")
    # Every implemented name must appear.
    table_names = {r.name for r in rows}
    missing = sorted(implemented - table_names)
    if missing:
        die(f"implemented names missing from GHC table: {missing[:10]}")
    extra_flags = [r.name for r in rows if r.implemented and r.name not in implemented]
    if extra_flags:
        die(f"internal implemented flag inconsistency: {extra_flags[:10]}")
    impl_rows = [r for r in rows if r.implemented]
    # Vector rows must never be flagged implemented via name collision (AR-6).
    vector_impl = [r for r in impl_rows if is_vector_row(r.vector)]
    if vector_impl:
        sample = [(r.internal_name, r.name, r.vector) for r in vector_impl[:5]]
        die(f"vector rows must not be marked implemented: {sample}")
    # Vector rows must never be flagged target_defined via name collision (TA-4).
    vector_td = [r for r in rows if r.target_defined and is_vector_row(r.vector)]
    if vector_td:
        sample = [(r.internal_name, r.name, r.vector) for r in vector_td[:5]]
        die(f"vector rows must not be marked target_defined: {sample}")
    # Count distinct implemented names (scalar rows only after the vector trap).
    if len({r.name for r in impl_rows}) != IMPLEMENTED_COUNT:
        die(
            f"expected {IMPLEMENTED_COUNT} distinct implemented names in table, "
            f"got {len({r.name for r in impl_rows})}"
        )

    write_table(rows, out_dir)
    write_compiler_stubs(rows, out_dir / "compiler-stubs")
    write_rts_stubs(rows, out_dir / "rts-stubs")
    write_test_skeletons(rows, out_dir / "test-skeletons")
    write_doc_rows(rows, out_dir)
    (out_dir / "SOURCE_SHA256").write_text(sha256_file(source) + "\n", encoding="utf-8")
    return rows


def sync_vendor_if_needed(source: Path, pin: dict) -> None:
    vendor = ROOT / pin["vendor_path"]
    vendor.parent.mkdir(parents=True, exist_ok=True)
    if not vendor.is_file() or sha256_file(vendor) != pin["sha256"]:
        if sha256_file(source) != pin["sha256"]:
            die("refusing to vendor a source that does not match PIN.json sha256")
        shutil.copy2(source, vendor)


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--out",
        type=Path,
        default=GENERATED,
        help="output directory (default: primops/generated)",
    )
    parser.add_argument(
        "--check-only",
        action="store_true",
        help="generate to a temp dir and exit (used by check_primops)",
    )
    args = parser.parse_args(argv)
    pin = load_pin()
    source = resolve_source(pin, require=True)
    assert source is not None
    if not args.check_only:
        # Keep vendor byte-identical to the resolved pin.
        sync_vendor_if_needed(source, pin)
    generate_into(args.out, source, pin)
    print(f"generate_primops: wrote {pin['expected_primop_rows']} rows to {args.out}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
