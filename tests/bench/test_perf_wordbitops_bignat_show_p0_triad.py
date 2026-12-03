# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for general small-wrapper beta-reduction (perf-parity-100pct P0).

Inspection (requirement 1): ``word-bitops:direct`` pays ``0.148x`` because
its unboxed primop cascades lower with no closure entry and no box traffic,
while ``word-bitops:wrapper`` pays ``4.379x`` through a lifted wrapper per
iteration. Three pre-existing gates provably miss that wrapper shape:

* ``WordBitCallSiteIntrinsic`` only names ``ghc-internal:GHC.Internal.Word``
  symbols, so a module-local wrapper can never hit the call-site fast path
  (``test_inspection_wrapper_gap_shape`` pins the module constant and the
  ``$fBitsWord``/``byteSwap``-family tables).
* ``ForwarderCallThroughPass`` only registers bodies that are exactly
  ``App(g, [x1..xn])`` (pure hop ``f x = g x``), so an unbox/primop/rebox
  wrapper body never registers there (pinned below).
* ``KnownHofSpecializePass`` wrapper beta-reduction runs only inside HOF
  clones, so a plain loop calling a small wrapper keeps the call.

``SmallWrapperInlinePass`` (``small-wrapper-inline``, wired in the
``JstgOpt`` default pipeline immediately before the always-last
forwarder call-through) closes the gap generally: a saturated call to a
module-local small closed ``reentrant`` wrapper beta-reduces to the
wrapper body with formals bound to the actuals. The wrapper binding stays;
only call sites are retargeted. Keyed only on binding shape, saturation,
node budgets, and representation-agnostic expression shapes: no benchmark,
module, symbol, literal, or constant recognition (``INV-QUAL-006``), with a
``Note [Small wrapper inline]`` contract.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: both small closed functions register and exactly the one
  saturated wrapper site inlines (the wrapper binding stays, zero
  remaining wrapper call sites), the output verifies, ``Loader.check``
  passes on every class, and double byte-swap executes the identity on
  every 64-bit edge (``0``/``1``/``-1``/``7``/``MIN``/``MAX``/``2^63``/
  ``0x123456789ABCDEF0``) pre and post.
* positive (``+``): the wired ``default`` pipeline carries the inline end
  to end (wrapper sites gone from the backend input) with byte-identical
  execution; an unboxed ``Int#`` wrapper (``go 20 22 = 62``) and a
  higher-order wrapper applied to a variable (``use 21 = 42``) inline and
  execute exactly; ``-Xverify:all`` passes on every loaded class.
* negative (``-``): thunks, under/over-saturated sites, self-recursion,
  oversized bodies, non-reentrant/profiled/nested-closure wrappers, and
  shadowed wrapper keys never rewrite (fail closed, zero rewrites), and
  ``"none"`` (``-O0``) returns the document identically.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/SmallWrapperInlinePass.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/SmallWrapperInlineCheck.java"
JSTGOPT = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/JstgOpt.java"
TMC_ORDER = ROOT / "jvm/compiler/test/ghcjvm/compiler/Wave34TTmcSlabJsonSub2xCheck.java"
FORWARDER = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/ForwarderCallThroughPass.java"
WORD_BIT = ROOT / "jvm/compiler/src/ghcjvm/compiler/WordBitCallSiteIntrinsic.java"

# Files this lane must never touch (sibling-owned files, the benchmark
# corpus, and the sibling-owned order pin besides the one evolved line).
# The git-consistency leg enforces this against the working tree.
PROTECTED_PATHS = (
    "jvm/compiler/src/ghcjvm/compiler/FoldShowLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/opt/StreamFoldFusionPass.java",
    "jvm/compiler/src/ghcjvm/compiler/opt/PeepholeLicmPass.java",
    "jvm/compiler/src/ghcjvm/compiler/opt/EnumFoldFusionPass.java",
    "jvm/compiler/src/ghcjvm/compiler/opt/IntWordConstFoldPass.java",
    "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
    "jvm/compiler/src/ghcjvm/compiler/Primops.java",
    "benchmarks/suite",
)

# Workload ids that must never shape the touched compiler code
# (INV-TEST-004/INV-QUAL-006: zero workload special-casing). Whole-word
# matching like the sibling word-bitops triad: GHC primop vocabulary
# (``byteSwap64#``, ``+#``) is compiler vocabulary, not workload
# recognition. Comments are stripped before scanning; doc comments may
# name workload shapes.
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
    "bignat",
    "tak",
    "collatz",
    "primes",
    "word-bitops",
    "thunk-sieve",
    "integer-divmod",
    "divmod",
)

# Regression markers: the wrapper-inline generalization the old pipeline
# lacks, plus its budgets and freshening discipline.
REGRESSION_TOKENS = (
    "Note [Small wrapper inline]",
    "See Note [Small wrapper inline]",
    "small-wrapper-inline",
    "wrap-inline",
    "WRAP_INLINE",
    "SmallWrapperInlinePass",
    "MAX_BODY_NODES",
    "MAX_SITES_PER_WRAPPER",
    "MAX_SITES_PER_DOC",
    "swi_",
    "isLocal()",
)

# Wiring markers: the pass is registered, default-on between lambda-lift
# and the always-last forwarder call-through, and the pinned order test
# evolved with it.
WIRING_TOKENS = (
    "new SmallWrapperInlinePass()",
    '"small-wrapper-inline"',
)

# Java-check legs that must exist in the committed check.
CHECK_LEGS = (
    "regressionWordWrapperInlines",
    "positiveDefaultWiredEndToEnd",
    "positiveUnboxedAndHigherOrder",
    "negativeThunkNeverInlines",
    "negativeSaturationGates",
    "negativeRecursiveOversizedUpdatableCcsNested",
    "negativeShadowedKeysKept",
    "negativeNoneIsIdentity",
    "testForNameWired",
)

# Regression markers the Java check must print.
REGRESSION_MARKERS = (
    "ok swi: regression registers both small wrappers",
    "ok swi: regression inlines the saturated wrapper site",
    "ok swi: regression keeps the wrapper binding",
    "ok swi: regression retargets every wrapper site",
    "ok swi: regression pre/post execute the identity exactly",
    "small-wrapper-inline-cases ok",
)

# Positive (+) markers the Java check must print.
POSITIVE_MARKERS = (
    "ok swi: default pipeline runs",
    "ok swi: default pipeline carries the inline to the backend",
    "ok swi: positive default pre/post agree",
    "ok swi: positive unboxed wrapper site inlines",
    "ok swi: positive higher-order wrapper site inlines",
    "ok swi: positive inlines exactly the saturated sites",
    "ok swi: positive unboxed pre/post agree exactly",
    "ok swi: positive higher-order pre/post agree exactly",
)

# Negative (-) markers the Java check must print.
NEGATIVE_MARKERS = (
    "ok swi: negative thunk alias never rewrites",
    "ok swi: negative under/over-saturated sites keep the call",
    "ok swi: negative recursion/size/update/ccs/nesting never rewrite",
    "ok swi: negative shadowed site keeps the call",
    "ok swi: none spec is the identical document",
    "ok swi: forname resolves",
)


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


class SmallWrapperInlineFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The pass, its Java check, and the wiring are in place."""
        for path in (PASS, CHECK, JSTGOPT, TMC_ORDER, FORWARDER, WORD_BIT):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_no_benchmark_special_casing(self) -> None:
        """INV-QUAL-006: no benchmark id shapes the touched compiler code."""
        for path in (PASS, CHECK):
            code = _code_without_comments(path.read_text(encoding="utf-8"))
            for token in FORBIDDEN_TOKENS:
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(token), code, re.I),
                    "%s special-cases workload %r" % (path.name, token))

    def test_regression_wrapper_shape(self) -> None:
        """The wrapper-inline generalization shape is present."""
        text = PASS.read_text(encoding="utf-8")
        for token in REGRESSION_TOKENS:
            self.assertIn(token, text, "regression marker missing: " + token)

    def test_wiring_present(self) -> None:
        """The pass is registered, default-on, and the order pin evolved."""
        jstgopt = JSTGOPT.read_text(encoding="utf-8")
        for token in WIRING_TOKENS:
            self.assertIn(token, jstgopt, "wiring marker missing: " + token)
        order = TMC_ORDER.read_text(encoding="utf-8")
        self.assertIn('"small-wrapper-inline"', order,
                      "pinned pass-order test must list the new pass")

    def test_check_covers_triad_legs(self) -> None:
        """The committed Java check covers the full triad."""
        text = CHECK.read_text(encoding="utf-8")
        for leg in CHECK_LEGS:
            self.assertIn(leg, text, "check leg missing: " + leg)

    def test_inspection_wrapper_gap_shape(self) -> None:
        """The wrapper gap the new pass closes is pinned, not assumed.

        The word-bit call-site tables only name GHC.Internal.Word symbols
        (a module-local wrapper cannot hit them), and the forwarder
        collapse only accepts bodies that are exactly ``App(g, [x1..xn])``
        (an unbox/primop/rebox wrapper body never registers there).
        """
        word_bit = WORD_BIT.read_text(encoding="utf-8")
        self.assertIn('MODULE = "GHC.Internal.Word"', word_bit,
                      "call-site tables must stay scoped to GHC.Internal.Word")
        forwarder = FORWARDER.read_text(encoding="utf-8")
        self.assertIn("!(cl.body() instanceof App app)", forwarder,
                      "forwarder collapse must stay App-bodied only")


def _git_dir() -> Path | None:
    """The repository git dir, or None when git metadata is absent.

    In a worktree ``.git`` is a pointer file; at an export boundary it
    may be absent entirely. Callers skip cleanly on None.
    """
    dotgit = ROOT / ".git"
    if dotgit.is_dir():
        return dotgit
    if dotgit.is_file():
        return dotgit
    return None


class GitConsistency(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _git_dir() is None:
            raise unittest.SkipTest("no .git metadata; skipping git legs")
        if shutil.which("git") is None:
            raise unittest.SkipTest("no git on PATH; skipping git legs")

    def test_protected_paths_untouched(self) -> None:
        """Sibling-owned files and the benchmark corpus stay unmodified."""
        proc = subprocess.run(
            ["git", "status", "--short", "--", *PROTECTED_PATHS],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        if proc.returncode != 0:
            raise unittest.SkipTest(
                "git status refused: " + proc.stderr[-500:])
        self.assertEqual(proc.stdout.strip(), "",
                         "protected paths modified:\n" + proc.stdout)


def _built_classes() -> Path | None:
    """Built compiler-test classes, or None when not yet built."""
    test_classes = ROOT / ".build" / "jvm" / "compiler-test"
    probe = (test_classes / "ghcjvm" / "compiler"
             / "SmallWrapperInlineCheck.class")
    if probe.is_file():
        return test_classes
    return None


def _run_check() -> subprocess.CompletedProcess:
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "compiler", "compiler-test"))
    cmd = [shutil.which("java"), "-Xverify:all", "-Xmx1g",
           "-XX:ActiveProcessorCount=4",
           "-cp", cp, "ghcjvm.compiler.SmallWrapperInlineCheck"]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


class JavaSmallWrapperInlineTriad(unittest.TestCase):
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

    def test_regression_inlines_and_commutes(self) -> None:
        """General wrapper inline fires, keeps the binding, stays exact."""
        proc = self.proc
        self.assertEqual(proc.returncode, 0,
                         "SmallWrapperInlineCheck failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in REGRESSION_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL swi:", proc.stdout,
                         "check refusal failure:\n" + proc.stdout[-4000:])

    def test_positives_hold(self) -> None:
        """Every positive leg holds with byte-identical execution."""
        out = self.proc.stdout
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, out, "missing positive marker: " + marker)

    def test_negatives_fail_closed(self) -> None:
        """Every refusal shape fails closed with zero rewrites."""
        out = self.proc.stdout
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, out, "missing negative marker: " + marker)


if __name__ == "__main__":
    unittest.main()
