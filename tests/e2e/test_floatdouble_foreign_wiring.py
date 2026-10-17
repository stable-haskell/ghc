#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Float/Double classifier FOREIGN wiring test (Goal 0028 slice).

Asserts the TEN exact classifier shapes admit and lower to the frozen
raw-bit helper ABI, and that neighbouring shapes refuse with attributed
kinds. This file owns shape-level evidence only: it never reads the
carried lattice oracles (tests/e2e/test_float_classification.py,
tests/e2e/test_double_classification.py) and extends nothing in the
failing-first harness (tests/e2e/test_foreign_lowering_floatdouble.py).

Frozen shapes (inspected, not inferred):
- float five:  foreign ccall unsafe static (float, void#) -> [int]
- double five: foreign ccall unsafe static (double, void#) -> [int]
Lowering: value lanes already ride raw bits as longs, so the emit calls
the (J)J helper directly (no bit conversion): ghcjvm.rts.FloatClassifyOps
reads the low 32 bits, ghcjvm.rts.DoubleClassifyOps the full 64.

Provenance:
- Rep spellings: frontend/src/GhcJvm/Frontend/Export.hs (repJ).
- Token-last/value-only-result convention: real O1 export
  tests/primops/fixtures/primfloatencode/PrimFloatEncodeSlice.jstg.json
  plus the committed memmove row (Admission.memmoveCopy/Codegen.emitMemmoveCopy).
- Lane convention (every value lane rides long): Codegen.compareLiteral
  (lload + longBitsToDouble/intBitsToFloat) and FloatFamily/DoubleFamily.

Bounds: /tmp scratch only, no network, `javac --release 25 -Xlint:all
-Werror` scratch build, `java -Xmx2g` children with a 120s timeout each.
RED-UNVERIFIED (integrator-owned): JVM differential legs (need the
Loader allowlist integration) and the prepared-install lattice replay.
"""
from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
COMPILER_SRC = ROOT / "jvm" / "compiler" / "src"
RTS_SRC = ROOT / "jvm" / "rts" / "src"
VALIDATOR_SRC = ROOT / "jvm" / "validator" / "src"
CHILD_TIMEOUT = 120

FLOAT_OWNER = "ghcjvm/rts/FloatClassifyOps"
DOUBLE_OWNER = "ghcjvm/rts/DoubleClassifyOps"

# (label, value-lane rep, helper owner, helper method)
ROWS = (
    ("isFloatNaN", "float", FLOAT_OWNER, "isFloatNaN"),
    ("isFloatInfinite", "float", FLOAT_OWNER, "isFloatInfinite"),
    ("isFloatDenormalized", "float", FLOAT_OWNER, "isFloatDenormalized"),
    ("isFloatNegativeZero", "float", FLOAT_OWNER, "isFloatNegativeZero"),
    ("isFloatFinite", "float", FLOAT_OWNER, "isFloatFinite"),
    ("isDoubleNaN", "double", DOUBLE_OWNER, "isDoubleNaN"),
    ("isDoubleInfinite", "double", DOUBLE_OWNER, "isDoubleInfinite"),
    ("isDoubleDenormalized", "double", DOUBLE_OWNER, "isDoubleDenormalized"),
    ("isDoubleNegativeZero", "double", DOUBLE_OWNER, "isDoubleNegativeZero"),
    ("isDoubleFinite", "double", DOUBLE_OWNER, "isDoubleFinite"),
)
BY_LABEL = {label: (lane, owner, method) for label, lane, owner, method in ROWS}

REALWORLD = {
    "entity": "binding",
    "module": "GHC.Internal.Prim",
    "name": "realWorld#",
    "ns": "v",
    "unit": "ghc-internal",
}


def make_doc(module: str, label: str, lane: str, *, token_reps=(),
             result_reps=("int",), op_extra=None,
             op_replace=None) -> str:
    """Minimal closure whose case scrutinee is the foreign op shape.

    Canonical JSON (compact separators): the JSTG reader accepts only
    canonical documents.
    """
    x = {"entity": "binding", "name": "x", "ns": "v", "ord": 0}
    wild = {"entity": "binding", "name": "wild", "ns": "v", "ord": 0}
    op = {
        "conv": "ccall",
        "is_function": True,
        "k": "foreign",
        "label": label,
        "safety": "unsafe",
        "target": "static",
    }
    if op_extra:
        op.update(op_extra)
    if op_replace is not None:
        op = op_replace
    args = [{"var": x}, {"var": dict(REALWORLD)}]
    doc = {
        "bindings": [{
            "binds": [{
                "binder": {
                    "exported": True,
                    "id": {"entity": "binding", "module": module,
                           "name": "entry", "ns": "v", "unit": "main"},
                    "reps": ["lifted"],
                },
                "rhs": {
                    "args": [{"id": x, "reps": [lane]}],
                    "body": {
                        "alt_type": {"rep": "int", "t": "prim"},
                        "alts": [{
                            "binders": [],
                            "con": {"c": "default"},
                            "rhs": {"e": "lit", "lit": {
                                "l": "number", "type": "int", "value": "0"}},
                        }],
                        "binder": {"id": wild, "reps": ["int"]},
                        "e": "case",
                        "scrut": {
                            "args": args,
                            "e": "op",
                            "op": op,
                            "result_reps": list(result_reps),
                        },
                    },
                    "ccs": "dont-care",
                    "free": [],
                    "kind": "closure",
                    "type_reps": ["int"],
                    "update": "reentrant",
                },
            }],
            "kind": "bind",
            "rec": False,
        }],
        "constructors": [],
        "externals": [{
            "arity": 0, "details": "other", "id": dict(REALWORLD),
            "lf": "absent", "reps": list(token_reps),
        }],
        "format": "jstg",
        "interface": {"hash": "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "imports": []},
        "module": {"name": module, "unit": "main"},
        "opt": "-O1",
        "opt_flags": ["Opt_ForceRecomp"],
        "producer": {"frontend": "floatdouble-wiring-test", "ghc": "9.14"},
        "profile": {
            "jstg_abi": "jstg-2.2-draft",
            "machine_model": "jvm64",
            "profile_id": "stable-ghc-9.14",
            "source_profile": "stable-ghc-9.14",
            "word_bits": 64,
        },
        "requires": [],
        "tycons": [],
        "version": "2.2-draft",
    }
    return json.dumps(doc, separators=(",", ":"))


def javac_bin() -> str:
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / "javac"
        if cand.is_file():
            return str(cand)
    found = shutil.which("javac")
    if found:
        return found
    raise unittest.SkipTest("SKIP: no javac on PATH or JAVA_HOME")


def java_bin() -> str:
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / "java"
        if cand.is_file():
            return str(cand)
    found = shutil.which("java")
    if found:
        return found
    raise unittest.SkipTest("SKIP: no java on PATH or JAVA_HOME")


_CLASSES: Path | None = None


def classes() -> Path:
    """Strict scratch build of the compiler lane (once per process)."""
    global _CLASSES
    if _CLASSES is not None:
        return _CLASSES
    out = Path(tempfile.mkdtemp(prefix="fdwiring-classes-"))
    sources = []
    for root in (COMPILER_SRC, RTS_SRC, VALIDATOR_SRC):
        sources.extend(sorted(root.rglob("*.java")))
    # Scratch-only exclusion: the bcprov-backed MD5 file needs a Nix
    # dependency jar; nothing under test references it (Loader names it
    # only as an allowlist string). The committed gate builds the full
    # tree with bcprov.
    sources = [p for p in sources if p.name != "FingerprintMd5.java"]
    assert sources, "no java sources found"
    cmd = [javac_bin(), "--release", "25", "-Xlint:all", "-Werror",
           "-J-Xmx2g", "-d", str(out), *(str(p) for p in sources)]
    proc = subprocess.run(cmd, capture_output=True, text=True,
                          timeout=CHILD_TIMEOUT, cwd=str(ROOT))
    if proc.returncode != 0:
        raise AssertionError(f"scratch javac failed:\n{proc.stderr}")
    _CLASSES = out
    return out


def compile_doc(test: unittest.TestCase, module: str, text: str):
    work = Path(tempfile.mkdtemp(prefix="fdwiring-"))
    test.addCleanup(shutil.rmtree, work, True)
    src = work / "doc.jstg.json"
    src.write_text(text, encoding="utf-8")
    jar = work / "out.jar"
    proc = subprocess.run(
        [java_bin(), "-Xmx2g", "-cp", str(classes()),
         "ghcjvm.compiler.Main", "--jar", str(jar), str(src)],
        capture_output=True, text=True, timeout=CHILD_TIMEOUT, cwd=str(work))
    entries = {}
    if jar.is_file():
        import zipfile
        with zipfile.ZipFile(jar) as zf:
            for name in zf.namelist():
                entries[name] = zf.read(name)
    return proc, entries


def manifest_of(entries: dict, module: str) -> dict:
    raw = entries.get(f"hs/main/{module}.link.json")
    assert raw is not None, "missing link manifest"
    return json.loads(raw.decode("utf-8"))


def blob_of(entries: dict, module: str) -> bytes:
    raw = entries.get(f"hs/main/{module}.class")
    assert raw is not None, "missing class blob"
    return bytes(raw)


def assert_admits(test: unittest.TestCase, label: str) -> None:
    lane, owner, method = BY_LABEL[label]
    module = "Wire" + label
    proc, entries = compile_doc(test, module, make_doc(module, label, lane))
    test.assertEqual(proc.returncode, 0, proc.stderr)
    test.assertNotIn("foreign operation", proc.stderr, proc.stderr)
    manifest = manifest_of(entries, module)
    test.assertEqual(len(manifest["bindings"]), 1)
    binding = manifest["bindings"][0]
    test.assertEqual(binding["id"]["name"], "entry")
    test.assertEqual(binding.get("kind"), "function", manifest)
    test.assertNotIn("refusal", binding, manifest)
    blob = blob_of(entries, module)
    test.assertIn(owner.encode("latin-1"), blob)
    test.assertIn(method.encode("latin-1"), blob)
    test.assertIn(b"(J)J", blob)


def assert_refuses(test: unittest.TestCase, module: str, text: str,
                   reason: str) -> None:
    proc, entries = compile_doc(test, module, text)
    # A refused binding is recorded, not fatal (R1Refused precedent).
    test.assertEqual(proc.returncode, 0, proc.stderr)
    test.assertIn(f"refused {module}.entry: {reason}", proc.stderr,
                    proc.stderr)
    manifest = manifest_of(entries, module)
    test.assertEqual(len(manifest["bindings"]), 1)
    binding = manifest["bindings"][0]
    test.assertEqual(binding["id"]["name"], "entry")
    test.assertEqual(binding.get("kind"), "refused", manifest)
    test.assertEqual(binding.get("refusal"), reason, manifest)


class AdmitLower(unittest.TestCase):
    """Each of the ten exact shapes admits and lowers to its helper."""

    maxDiff = 4096

    def test_float_nan(self) -> None:
        assert_admits(self, "isFloatNaN")

    def test_float_infinite(self) -> None:
        assert_admits(self, "isFloatInfinite")

    def test_float_denormalized(self) -> None:
        assert_admits(self, "isFloatDenormalized")

    def test_float_negative_zero(self) -> None:
        assert_admits(self, "isFloatNegativeZero")

    def test_float_finite(self) -> None:
        assert_admits(self, "isFloatFinite")

    def test_double_nan(self) -> None:
        assert_admits(self, "isDoubleNaN")

    def test_double_infinite(self) -> None:
        assert_admits(self, "isDoubleInfinite")

    def test_double_denormalized(self) -> None:
        assert_admits(self, "isDoubleDenormalized")

    def test_double_negative_zero(self) -> None:
        assert_admits(self, "isDoubleNegativeZero")

    def test_double_finite(self) -> None:
        assert_admits(self, "isDoubleFinite")


class NeighbourRefusal(unittest.TestCase):
    """Neighbouring shapes refuse with attributed kinds and reasons."""

    maxDiff = 4096

    @staticmethod
    def _drop_token(text: str) -> str:
        # Arity 1: value lane only, token dropped.
        doc = json.loads(text)
        scrut = doc["bindings"][0]["binds"][0]["rhs"]["body"]["scrut"]
        scrut["args"] = scrut["args"][:1]
        return json.dumps(doc, separators=(",", ":"))

    def _full_neighbourhood(self, label: str) -> None:
        lane, _, _ = BY_LABEL[label]
        other_lane = "double" if lane == "float" else "float"
        other_result = "double" if lane == "float" else "float"
        dynamic_op = {"conv": "ccall", "k": "foreign",
                      "safety": "unsafe", "target": "dynamic"}
        cases = [
            ("capiconv", lambda m: make_doc(
                m, label, lane, op_extra={"conv": "capi"}),
             f"foreign operation {label}"),
            ("safesafety", lambda m: make_doc(
                m, label, lane, op_extra={"safety": "safe"}),
             f"foreign operation {label}"),
            ("dynamictarget", lambda m: make_doc(
                m, label, lane, op_replace=dynamic_op),
             "foreign operation <dynamic>"),
            ("nonfunction", lambda m: make_doc(
                m, label, lane, op_extra={"is_function": False}),
             f"foreign operation {label}"),
            ("droppedtoken", lambda m: self._drop_token(
                make_doc(m, label, lane)),
             f"foreign operation {label}"),
            ("nonvoidtoken", lambda m: make_doc(
                m, label, lane, token_reps=("int",)),
             f"foreign operation {label}"),
            ("swappedlane", lambda m: make_doc(m, label, other_lane),
             f"foreign operation {label}"),
            ("swappedresult", lambda m: make_doc(
                m, label, lane, result_reps=(other_result,)),
             f"foreign operation {label}"),
            ("boguslabel", lambda m: make_doc(m, label + "Bogus", lane),
             f"foreign operation {label}Bogus"),
        ]
        for name, build, reason in cases:
            with self.subTest(label=label, mutation=name):
                module = f"Wire{label}{name}"
                assert_refuses(self, module, build(module), reason)

    def test_float_neighbourhood(self) -> None:
        self._full_neighbourhood("isFloatNaN")

    def test_double_neighbourhood(self) -> None:
        self._full_neighbourhood("isDoubleNaN")

    def test_other_labels_refuse_bogus(self) -> None:
        for label in [r[0] for r in ROWS
                      if r[0] not in ("isFloatNaN", "isDoubleNaN")]:
            with self.subTest(label=label):
                lane, _, _ = BY_LABEL[label]
                module = f"Wire{label}Bogus"
                assert_refuses(
                    self, module, make_doc(module, label + "Bogus", lane),
                    f"foreign operation {label}Bogus")

    def test_other_labels_refuse_swapped_lane(self) -> None:
        for label in [r[0] for r in ROWS
                      if r[0] not in ("isFloatNaN", "isDoubleNaN")]:
            with self.subTest(label=label):
                lane, _, _ = BY_LABEL[label]
                other = "double" if lane == "float" else "float"
                module = f"Wire{label}Swap"
                assert_refuses(
                    self, module, make_doc(module, label, other),
                    f"foreign operation {label}")


if __name__ == "__main__":
    unittest.main()
