# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for scalarized call-site results + divisor-guard fold.

A saturated call to a known single-field-strict function whose result is
immediately scrutinized by a matching single-alternative case delivers the
payload with no box and no allocation charge (``Note [Scalarized call-site
results]`` in ``Codegen.java``); a guarded ``remInt#`` divisor check whose
``-1`` arm routes to the same outcome as a zero remainder folds that arm
away when the dividend is already evaluated (``tryFoldDivNegOneGuard`` in
``PeepholeLicmPass``). Everything keys on constructor shapes, alternative
counts, binder lanes, and evaluated-ness: no workload, module, or symbol
recognition beyond the pre-existing call-site intrinsic tables.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the ``matchScalarResult`` gate, the ``Note [Scalarized
  call-site results]`` contract, and the ``div-neg-one-guard-fold``
  matcher; the committed ``CallSiteScalarResultCheck`` pins zero ``NEW
  Con$W1`` on scalar word-bit/modInt callers with no ``Fiber.enter``, a
  folded ``-1`` divisor arm for evaluated dividends, a local-forwarder hop
  collapsing to the boot call before scalarization (the benchmark wrapper
  path), and ``Loader.check`` green on every module. A revert to the
  boxing path or the retained guard fails here.
* positive (``+``): every fixture links through the verifying loader and
  evaluates exactly, including ``0``/``minBound``/``maxBound`` word edges
  and signed ``mod`` parity against the ``Math.floorMod`` oracle
  (``MIN_VALUE``/``-1`` included), plus timed divisor-guard edges.
* negative (``-``): a live case binder keeps exactly the call-site box, an
  unknown callee keeps the imported call, a thunk dividend keeps the
  divisor guard (with its ``-1`` arm), and a zero divisor fails closed
  instead of returning a value.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "jvm/compiler/src/ghcjvm/compiler/Codegen.java"
PEEPHOLE = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/PeepholeLicmPass.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/CallSiteScalarResultCheck.java"

# Workload ids that must never shape the added optimization code
# (INV-QUAL-006: zero workload special-casing). Scoped to the added
# lines (tagged ``b82-scalar-divfold``).
# Matching is whole-word: ordinary vocabulary (stack, Fiber) must not
# trip the gate.
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "sieve",
    "spectral",
    "thunk-rbtree",
    "higher-order-pap",
    "nqueens",
    "rbtree",
    "rb-tree",
    "bytestring",
    "json-parse",
    "bignum",
    "tak",
    "collatz",
    "primes",
    "word-bitops",
    "thunk-sieve",
)

CHANGE_TAG = "b82-scalar-divfold"

# Regression markers: the scalar-result gate and the guard-fold matcher.
# A revert of either optimization loses these.
REGRESSION_TOKENS = (
    "matchScalarResult",
    "Note [Scalarized call-site results]",
    "ScalarResult scalar",
    "tryFoldDivNegOneGuard",
    "foldDivNegOneGuards",
    "div-neg-one-guard-fold",
)

# Java-check legs that must exist in the committed check.
CHECK_LEGS = (
    "wordBitCases",
    "baseArithCases",
    "divGuardCases",
    "forwardedWordBitCases",
    "mkSumBody",
    "mkModStub",
    "mkTdiv",
    "mkTdivT",
    "scanCaller",
    "checkLoader",
)

# Positive (+) markers the Java check must print.
POSITIVE_MARKERS = (
    "ok said: regression scalar word-bit sites keep the Long fast path",
    "ok said: regression scalar word-bit sites need no fiber enter",
    "ok said: regression scalar word-bit sites allocate no boxes",
    "ok said: regression scalar modInt site needs no fiber enter",
    "ok said: regression scalar modInt site allocates no boxes",
    "ok said: regression divisor guard -1 arm folds with evaluated dividend",
    "ok said: regression local word-bit forwarder retargets to the boot call",
    "ok said: regression forwarded popCount site keeps the Long fast path",
    "ok said: regression forwarded popCount site needs no fiber enter",
    "ok said: regression forwarded definition keeps one box",
    "ok said: regression forwarded popCount call site needs no box",
    "ok said: positive forwarded popCount edge 0 exact",
    "ok said: positive word-bit edge 0 scalar exact",
    "ok said: positive modInt edge -9223372036854775808 -1 scalar exact",
    "ok said: positive div guard edge 10 0 exact",
    "call-site-scalar-result-cases ok",
)

# Negative (-) markers the Java check must print.
NEGATIVE_MARKERS = (
    "ok said: negative live case binder keeps exactly the call-site box",
    "ok said: negative unknown callee keeps the imported call",
    "ok said: negative live mod binder keeps exactly the call-site box",
    "ok said: negative modInt zero divisor fails closed",
    "ok said: negative thunk dividend keeps the divisor guard",
    "ok said: negative thunk dividend keeps the minus-one arm",
)


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


def _added_lines() -> str:
    """Code lines around the change tag (the only lines this slice adds)."""
    out = []
    for path in (CODEGEN, PEEPHOLE):
        lines = path.read_text(encoding="utf-8").splitlines()
        tagged = [i for i, l in enumerate(lines) if CHANGE_TAG in l]
        assert tagged, "change tag %r absent from %s" % (CHANGE_TAG, path)
        for i in tagged:
            out.extend(lines[max(0, i - 10): i + 11])
    return "\n".join(out)


class ScalarDivfoldFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The emitter/opt changes and their Java check are in place."""
        for path in (CODEGEN, PEEPHOLE, CHECK):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_no_benchmark_special_casing_in_added_lines(self) -> None:
        """INV-QUAL-006: no workload id shapes the added optimization."""
        code = _code_without_comments(_added_lines())
        for token in FORBIDDEN_TOKENS:
            self.assertIsNone(
                re.search(r"\b%s\b" % re.escape(token), code, re.I),
                "added optimization special-cases workload %r" % token)

    def test_no_benchmark_special_casing_in_check(self) -> None:
        """INV-QUAL-006: the committed check is workload-agnostic too."""
        code = _code_without_comments(
            CHECK.read_text(encoding="utf-8"))
        for token in FORBIDDEN_TOKENS:
            self.assertIsNone(
                re.search(r"\b%s\b" % re.escape(token), code, re.I),
                "check special-cases workload %r" % token)

    def test_no_module_or_symbol_recognition_in_added_lines(self) -> None:
        """The gates key on shapes and lanes, never on names."""
        code = _code_without_comments(_added_lines())
        self.assertNotIn("getModule", code)
        self.assertNotIn("getName", code)
        self.assertNotIn("module()", code)

    def test_regression_markers_present(self) -> None:
        """The scalar gate and guard-fold matcher a revert loses."""
        codegen = CODEGEN.read_text(encoding="utf-8")
        peephole = PEEPHOLE.read_text(encoding="utf-8")
        for token in REGRESSION_TOKENS:
            self.assertIn(token, codegen + peephole,
                          "regression marker missing: " + token)

    def test_check_covers_triad_legs(self) -> None:
        """The committed Java check covers the full triad."""
        text = CHECK.read_text(encoding="utf-8")
        for leg in CHECK_LEGS:
            self.assertIn(leg, text, "check leg missing: " + leg)


def _built_classes() -> Path | None:
    """Built compiler-test classes, or None when not yet built."""
    test_classes = ROOT / ".build" / "jvm" / "compiler-test"
    probe = (test_classes / "ghcjvm" / "compiler"
             / "CallSiteScalarResultCheck.class")
    if probe.is_file():
        return test_classes
    return None


def _run_check() -> subprocess.CompletedProcess:
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "compiler", "compiler-test"))
    cmd = [shutil.which("java"), "-Xmx1g", "-XX:ActiveProcessorCount=4",
           "-cp", cp, "ghcjvm.compiler.CallSiteScalarResultCheck"]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


class JavaScalarDivfoldTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if shutil.which("java") is None:
            raise unittest.SkipTest("no working java on PATH")
        if _built_classes() is None:
            raise unittest.SkipTest(
                "built compiler-test classes absent "
                "(run compiler-test-build-fast first)")
        cls.proc = _run_check()

    def test_positive_legs_pass(self) -> None:
        """Fast paths, Loader.check, linked parity, guard edges hold."""
        proc = self.proc
        self.assertEqual(proc.returncode, 0,
                         "CallSiteScalarResultCheck failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL said:", proc.stdout,
                         "check refusal failure:\n" + proc.stdout[-4000:])

    def test_negatives_fail_closed(self) -> None:
        """Retained boxes, retained guards, and refused divisors behave."""
        out = self.proc.stdout
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, out, "missing negative marker: " + marker)


if __name__ == "__main__":
    unittest.main()
