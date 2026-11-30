# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for small algebraic int-tag dispatch.

Two data alternatives with a default (or an otherwise-tail) now lower
through the same int-tag JVM switch the 3+ case uses, and the leftover
one-way legacy chain compares int tags directly (no ``i2l`` / ``lcmp``).
The bare two-way split with no default keeps its W21-1 single-compare
fast path. Everything is keyed only on alternative count and tag
distinctness: no workload, module, binder, or constructor recognition.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the two-way switch gate (``alts.size() < 2``), the W21-1
  priority guard, and the int-tag legacy chain shape; the committed
  ``SmallAlgIntDispatchCheck`` pins one ``tableswitch`` (dense) / one
  ``lookupswitch`` (sparse) in the hot ``$direct`` entry with no
  ``LCMP`` / ``I2L`` left in block code, and an int-compare one-way
  chain. A revert to the three-alternative gate or the long chain fails
  here.
* positive (``+``): every fixture links through the verifying loader and
  evaluates exactly (dense ``40 -> 40/41``, sparse ``40 -> 40/140`` with
  the default on unknown tags), plus a timed warm dispatch loop, with
  ``Loader.check`` green on every module.
* negative (``-``): duplicate tags keep the first-match legacy chain
  (no switch, first arm wins); a missing constructor descriptor refuses
  at compile time; and ``-O0`` (``none``) returns the document
  identically with zero passes.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "jvm/compiler/src/ghcjvm/compiler/Codegen.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/SmallAlgIntDispatchCheck.java"

# Workload ids that must never shape the added dispatch code
# (INV-QUAL-006: zero workload special-casing). Scoped to the added
# lines (tagged ``rem-p2-perf-sub2x``) because the pre-existing file
# legitimately names GHC modules such as GHC.Internal.Bignum.Integer.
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

CHANGE_TAG = "rem-p2-perf-sub2x"

# Regression markers: the two-way switch gate, the W21-1 priority guard,
# and the int-tag legacy chain shape.
REGRESSION_TOKENS = (
    "alts.size() < 2",
    "alts.size() == 2 && deflt == null && slot == null",
    "cb.if_icmpne(next)",
    "cb.istore(tag.slot())",
)

# Java-check legs that must exist in the committed check.
CHECK_LEGS = (
    "regressionTwoWayDenseSwitch",
    "regressionTwoWaySparseSwitch",
    "regressionOneWayIntChain",
    "positiveTwoWayParity",
    "positiveSparseParity",
    "positiveWarmDispatch",
    "negativeDuplicateKeepsFirst",
    "negativeMissingDescriptorRefuses",
    "negativeNoneIsIdentity",
)

# Positive (+) markers the Java check must print.
POSITIVE_MARKERS = (
    "ok said: regression dense two-way uses tableswitch",
    "ok said: regression sparse two-way uses lookupswitch",
    "ok said: regression one-way compares int tags",
    "ok said: positive dense first arm exact",
    "ok said: positive dense second arm exact",
    "ok said: positive sparse first arm exact",
    "ok said: positive sparse second arm exact",
    "ok said: positive sparse default exact",
    "ok said: positive warm dispatch exact",
    "ok said: positive warm dispatch ms=",
    "small-alg-int-dispatch-cases ok",
)

# Negative (-) markers the Java check must print.
NEGATIVE_MARKERS = (
    "ok said: negative duplicate tags use no switch",
    "ok said: negative duplicate tags take the first arm",
    "ok said: negative missing descriptor refuses",
    "ok said: negative none spec is the identical document",
)


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


def _added_lines() -> str:
    """Code lines around the change tag (the only lines this slice adds)."""
    lines = CODEGEN.read_text(encoding="utf-8").splitlines()
    tagged = [i for i, l in enumerate(lines) if CHANGE_TAG in l]
    assert tagged, "change tag %r absent from %s" % (CHANGE_TAG, CODEGEN)
    out = []
    for i in tagged:
        out.extend(lines[max(0, i - 10): i + 11])
    return "\n".join(out)


class SmallAlgIntDispatchFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The emitter change and its Java check are in place."""
        for path in (CODEGEN, CHECK):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_no_benchmark_special_casing_in_added_lines(self) -> None:
        """INV-QUAL-006: no workload id shapes the added dispatch code."""
        code = _code_without_comments(_added_lines())
        for token in FORBIDDEN_TOKENS:
            self.assertIsNone(
                re.search(r"\b%s\b" % re.escape(token), code, re.I),
                "added dispatch code special-cases workload %r" % token)

    def test_no_benchmark_special_casing_in_check(self) -> None:
        """INV-QUAL-006: the committed check is workload-agnostic too."""
        code = _code_without_comments(
            CHECK.read_text(encoding="utf-8"))
        for token in FORBIDDEN_TOKENS:
            self.assertIsNone(
                re.search(r"\b%s\b" % re.escape(token), code, re.I),
                "check special-cases workload %r" % token)

    def test_no_module_or_symbol_recognition_in_added_lines(self) -> None:
        """The gate keys on counts and tags, never on names."""
        code = _code_without_comments(_added_lines())
        self.assertNotIn("getModule", code)
        self.assertNotIn("getName", code)
        self.assertNotIn("module()", code)

    def test_regression_markers_present(self) -> None:
        """The two-way gate, W21-1 guard, and int chain a revert loses."""
        codegen = CODEGEN.read_text(encoding="utf-8")
        for token in REGRESSION_TOKENS:
            self.assertIn(token, codegen,
                          "regression marker missing: " + token)

    def test_legacy_chain_has_no_long_ops(self) -> None:
        """The int-tag chain stores/compares ints near the change tag."""
        region = _code_without_comments(_added_lines())
        self.assertNotIn("i2l", region)
        self.assertNotIn("lcmp", region)
        self.assertNotIn("LCMP", region)

    def test_check_covers_triad_legs(self) -> None:
        """The committed Java check covers the full triad."""
        text = CHECK.read_text(encoding="utf-8")
        for leg in CHECK_LEGS:
            self.assertIn(leg, text, "check leg missing: " + leg)


def _built_classes() -> Path | None:
    """Built compiler-test classes, or None when not yet built."""
    test_classes = ROOT / ".build" / "jvm" / "compiler-test"
    probe = (test_classes / "ghcjvm" / "compiler"
             / "SmallAlgIntDispatchCheck.class")
    if probe.is_file():
        return test_classes
    return None


def _run_check() -> subprocess.CompletedProcess:
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "compiler", "compiler-test"))
    cmd = [shutil.which("java"), "-Xmx1g", "-XX:ActiveProcessorCount=4",
           "-cp", cp, "ghcjvm.compiler.SmallAlgIntDispatchCheck"]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


class JavaSmallAlgIntDispatchTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if shutil.which("java") is None:
            raise unittest.SkipTest("no working java on PATH")
        if _built_classes() is None:
            raise unittest.SkipTest(
                "built compiler-test classes absent "
                "(run compiler-test-build-fast first)")
        proc = _run_check()
        cls.proc = proc

    def test_positive_legs_pass(self) -> None:
        """Switch shapes, Loader.check, linked parity, warm timing hold."""
        proc = self.proc
        self.assertEqual(proc.returncode, 0,
                         "SmallAlgIntDispatchCheck failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL said:", proc.stdout,
                         "check refusal failure:\n" + proc.stdout[-4000:])

    def test_negatives_fail_closed(self) -> None:
        """Duplicates, missing descriptors, and -O0 behave exactly."""
        out = self.proc.stdout
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, out, "missing negative marker: " + marker)


if __name__ == "__main__":
    unittest.main()
