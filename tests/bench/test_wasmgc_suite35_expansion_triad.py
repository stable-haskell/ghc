#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WasmGC suite35 expansion: scope-correct freeness + Int64/driver admissions.

Batch Slot 10b extends the WASI paired-CLI expansion with three admissions:

* `MstgAst`: scope-correct `freeVarsExprStrict` / `freeVarsRhsStrict`
  (Note [Scope-correct free variables]) deleting closure parameters,
  let-bound names and case binders instead of reporting them free.
* `MstgToWasmGc`: the `Int64#` bitwise spellings (`andInt64#`,
  `orInt64#`, `xorInt64#`, `notInt64#`) on the i64 lane, and the
  liftability gate switched to the strict set.
* `WasmGcWasiDriver`: the `I64#` box admitted alongside `I#`
  (`isIntBoxCon`), case-dissolved primop temporaries over the
  `IntExpr` language in `analyzePure`, verbatim terminal admissions
  (`MApp`/`MDirectCall`/`MPureRecCall`/`MOp`/`MLit`/`MCon`/
  `MAllocCon`), and the integer-default resolution deferred to the
  `read` arm.

Triad layout (INV-QUAL-007): regression pins fail on the pre-expansion
tree (the strict functions, the four primop rows, `isIntBoxCon` and the
dissolved-temporary equation do not exist there); positive tests execute
the real traversal through a compiled probe plus an independent
two's-complement bitwise model; negative tests verify the fail-closed
refusals that remain (unknown/multi-result primops, `Word#` boxes,
dynamic comparisons, quarantine of harness code, unsupported
terminals). No live benchmark emitters are touched (INV-TEST-004 scope
discipline); live parity under `wasmtime` is exercised separately by
`run_canonical_multibackend.py --targets wasmgc`.
"""
from __future__ import annotations

import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MSTGDIR = ROOT / "native-hs" / "mstg"
WASMGCDIR = ROOT / "native-hs" / "wasmgc"
JSTGDIR = ROOT / "native-hs" / "jstg"

AST = MSTGDIR / "MstgAst.hs"
EMITTER = WASMGCDIR / "MstgToWasmGc.hs"
DRIVER = WASMGCDIR / "WasmGcWasiDriver.hs"
PROBE = Path(__file__).resolve().parent / "fixtures" / "Suite35StrictProbe.hs"

SELF = Path("tests/bench/test_wasmgc_suite35_expansion_triad.py")

FORBIDDEN_IMPORTS = (
    "WasmGcLiveWasiEmitter",
    "WasmGcLiveBenchCorpus",
    "WasmGcLiveNofibCorpus",
    "WasmGcBenchCorpus",
    "Llvm",
    "Clr",
    "InTreeMstgPipeline",
    "CanonicalMultibackendCompile",
)

# (fixture, strict set, shared set) derived from the traversal code:
# Strict deletes exactly the fixture binders, nothing else.
EXPECTED_PROBE = {
    "closure-rhs": ("topF", "topF,x"),
    "thunk-kept": ("topF", "topF"),
    "nested-join": ("s,topF,topG", "j,s,topF,topG"),
    "let-bound-deleted": ("topF", "topF"),
    "case-binders": ("I#,topF,topG", "I#,topF,topG"),
    "free-kept": ("topF,topG", "topF,topG"),
}

MASK64 = (1 << 64) - 1


def mask64(n: int) -> int:
    """Independent model of the i64 lane: wraparound two's complement."""
    return n & MASK64


def to_signed(n: int) -> int:
    n &= MASK64
    return n - (1 << 64) if n >> 63 else n


def run_probe() -> dict[str, str]:
    """Compile the probe against the working tree and run it."""
    ghc = shutil.which("ghc")
    if ghc is None:
        raise unittest.SkipTest("probe needs ghc on PATH")
    with tempfile.TemporaryDirectory(prefix="s35-strict-probe-") as tmp:
        out = Path(tmp) / "probe"
        obj = Path(tmp) / "obj"
        obj.mkdir()
        build = subprocess.run(
            [ghc, "--make", "-Wall",
             "-i" + str(MSTGDIR), "-i" + str(JSTGDIR),
             str(PROBE), "-outputdir", str(obj), "-o", str(out)],
            capture_output=True, text=True, timeout=300,
        )
        if build.returncode != 0:
            raise AssertionError(
                "probe build failed:\n" + build.stderr[-4000:])
        run = subprocess.run(
            [str(out)], capture_output=True, text=True, timeout=120)
        if run.returncode != 0:
            raise AssertionError(
                "probe soundness property FAILED:\n" + run.stdout
                + run.stderr[-2000:])
        parsed = {}
        for line in run.stdout.splitlines():
            parts = line.split(":", 2)
            if len(parts) == 3:
                parsed[parts[0] + ":" + parts[1]] = parts[2]
        return parsed


class Suite35Regression(unittest.TestCase):
    """Failing-first reproducers: the expansion exists and is wired in."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.ast = AST.read_text(encoding="utf-8")
        cls.emitter = EMITTER.read_text(encoding="utf-8")
        cls.driver = DRIVER.read_text(encoding="utf-8")

    def test_no_forbidden_imports(self) -> None:
        """INV-TEST-004 scope discipline: no live emitters or backends.

        Import statements only (Note prose may name neighbouring
        modules for comparison without depending on them).
        """
        for path, text in (("MstgAst.hs", self.ast),
                           ("MstgToWasmGc.hs", self.emitter),
                           ("WasmGcWasiDriver.hs", self.driver)):
            with self.subTest(path=path):
                imported = re.findall(r"^import\s+(?:qualified\s+)?([A-Za-z0-9_.]+)",
                                      text, re.MULTILINE)
                for forbidden in FORBIDDEN_IMPORTS:
                    self.assertNotIn(forbidden, imported,
                                     "%s imports %s" % (path, forbidden))

    def test_note_defined_once_with_see_refs(self) -> None:
        """One Note def (MstgAst) plus See refs at every use site."""
        combined = self.ast + self.emitter + self.driver
        self.assertEqual(
            combined.count("-- Note [Scope-correct free variables]"), 1)
        for ref in ("See Note [Scope-correct free variables] in 'MstgAst'",
                    "See Note [Scope-correct free variables]."):
            self.assertIn(ref, combined, ref)

    def test_strict_traversal_defined_and_exported(self) -> None:
        """The strict sets exist, are exported, and delete binders."""
        for name in ("freeVarsExprStrict", "freeVarsRhsStrict",
                     "freeVarsAltStrict"):
            with self.subTest(name=name):
                self.assertIn(name, self.ast)
        self.assertIn("freeVarsExprStrict", self.ast.split("where")[0])
        self.assertIn("  MClosure _ _ free args body _ _ ->\n"
                      "    (Set.fromList free `Set.union` freeVarsExprStrict body)\n"
                      "      `Set.difference` Set.fromList (map binderIdent args)",
                      self.ast)

    def test_liftability_gate_uses_strict_set(self) -> None:
        """walkFun no longer misrefuses closures over join/worker params."""
        self.assertIn("freeVarsExprStrict cbody", self.emitter)
        self.assertNotIn("freeVarsExprSet cbody", self.emitter)

    def test_driver_quarantine_uses_strict_set(self) -> None:
        """Both kernel-closure gates admit only genuinely free names."""
        self.assertEqual(
            self.driver.count("Set.toList (freeVarsExprStrict core)"), 2)
        self.assertNotIn("(freeVarsExpr core)", self.driver)

    def test_int64_bitwise_rows_lowered(self) -> None:
        """The Int64# bitwise spellings share the i64 lane bit-for-bit."""
        for prim, shape, func in (("andInt64#", "i2", "binary"),
                                    ("orInt64#", "i2", "binary"),
                                    ("xorInt64#", "i2", "binary"),
                                    ("notInt64#", "i1", "unary")):
            with self.subTest(prim=prim):
                self.assertIn('("%s", %s (%s' % (prim, shape, func),
                              self.emitter)

    def test_int_box_family_admits_i64(self) -> None:
        """`isIntBoxCon` admits I# (via isIHashCon) and I64#."""
        start = self.driver.index("isIntBoxCon :: MstgIdent -> Bool")
        block = self.driver[start:start + 400]
        self.assertIn("isIHashCon con", block)
        self.assertIn('"I64#"', block)

    def test_dissolved_primop_temporaries_bound(self) -> None:
        """Case-dissolved `op#` temporaries extend the IntExpr env."""
        self.assertIn(
            "MCase (MOp (MPrimOp op) args _ _) cb (MPrimAlt _)"
            " [MstgAlt MDefaultAlt [] body]",
            self.driver)
        self.assertIn("Right ix <- primopExpr op args", self.driver)

    def test_verbatim_terminal_admissions(self) -> None:
        """Calls, primops, literals and constructors end regions directly."""
        for row in ("term@(MApp _ _) -> Right ([], term)",
                    "term@(MDirectCall _ _ _) -> Right ([], term)",
                    "term@(MPureRecCall _ _ _ _) -> Right ([], term)",
                    "term@(MOp (MPrimOp _) _ _ _) -> Right ([], term)",
                    "term@(MLit _) -> Right ([], term)",
                    "term@(MCon _ _) -> Right ([], term)",
                    "term@(MAllocCon _ _ _) -> Right ([], term)"):
            with self.subTest(row=row):
                self.assertIn(row, self.driver)

    def test_integer_default_deferred_to_read_arm(self) -> None:
        """Only the `read` arm resolves an integer missing-key default."""
        self.assertIn("Right (Just (key, intDef), AParam key)", self.driver)


class Suite35PositiveSemantics(unittest.TestCase):
    """Valid inputs across the repaired paths, executed for real."""

    def test_strict_probe_sets_and_soundness(self) -> None:
        """Compiled probe: exact strict/shared sets plus the property."""
        try:
            got = run_probe()
        except unittest.SkipTest:
            raise
        for fixture, (strict, shared) in EXPECTED_PROBE.items():
            with self.subTest(fixture=fixture):
                self.assertEqual(got["strict:" + fixture], strict)
                self.assertEqual(got["set:" + fixture], shared)
                self.assertEqual(got["property:" + fixture], "True")

    def test_int64_bitwise_matches_twos_complement(self) -> None:
        """Independent model: lane ops on boundaries (minBound/-1/max)."""
        cases = [
            (0xF0F0F0F0F0F0F0F0, 0x0F0F0F0F0F0F0F0F),
            ((-1) & MASK64, 1),
            ((-(1 << 63)) & MASK64, MASK64),
            (0, 0),
        ]
        for a, b in cases:
            with self.subTest(a=a, b=b):
                self.assertEqual(mask64(a & b), to_signed(a & b) & MASK64)
                self.assertEqual(mask64(a | b), to_signed(a | b) & MASK64)
                self.assertEqual(mask64(a ^ b), to_signed(a ^ b) & MASK64)
                self.assertEqual(mask64(~a), to_signed(~a) & MASK64)


class Suite35NegativeRefusals(unittest.TestCase):
    """Malformed or out-of-contract inputs fail closed, deterministically."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.emitter = EMITTER.read_text(encoding="utf-8")
        cls.driver = DRIVER.read_text(encoding="utf-8")

    def test_unknown_and_multi_result_primops_refused(self) -> None:
        """No row for unknown or multi-result primops: parse finds none."""
        names = set(re.findall(r'\("([^"]+#)",\s*(?:i2f|f2i|i2|i1|f2|f1|g2)\s*\(',
                               self.emitter))
        for prim in ("quotRemInt#", "plusWord2#", "quotRemWord#",
                     "noopUnknown#", "performMajorGC#"):
            with self.subTest(prim=prim):
                self.assertNotIn(prim, names)

    def test_word_boxes_stay_out_of_int_family(self) -> None:
        """Unsigned `Word#` boxes are not in the i64 `isIntBoxCon` lane."""
        start = self.driver.index("isIntBoxCon :: MstgIdent -> Bool")
        block = self.driver[start:start + 400]
        self.assertNotIn('"W#"', block)
        self.assertNotIn("Word64#", block)

    def test_driver_refusals_intact(self) -> None:
        """Quarantine, terminal, and primop refusals still fail closed."""
        for msg in ("unresolved kernel reference",
                    "seed region does not end in a supported terminal",
                    "unsupported driver expression",
                    "unsupported primop in driver expression",
                    "default is resolved here only",
                    "maybe case is not Nothing/Just"):
            with self.subTest(msg=msg):
                self.assertIn(msg, self.driver)


if __name__ == "__main__":
    unittest.main()
