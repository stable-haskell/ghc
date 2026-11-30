# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the general saturated-forwarder call-through.

``ForwarderCallThroughPass`` (``forwarder-call-through``, wired last in the
``JstgOpt`` default pipeline) collapses saturated calls to module-local
single-hop forwarders (``f x1..xn = g x1..xn`` with an external ``g``) into
direct calls to ``g``. On the Tier-2 ``word-bitops`` wrapper variant this
removes one local call hop per element at each of the four boxed-wrapper
sites (``wrapPop``/``wrapClz``/``wrapCtz``/``wrapSwap`` into their
``GHC.Internal.Word`` instance methods), which the Wave-44 dashboard
flagged as regressed ``0.420x -> 0.575x`` vs Wave 40. The rule is keyed
strictly on binder keys and expression shapes: no benchmark, module,
symbol, or literal recognition.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the Note contract plus its ``See Note`` anchors, the
  external-target / saturation / capture / cost-centre vetoes, the
  shadow-tracking scope, and the duplicate-key ambiguity drop. A revert
  loses these markers and fails here.
* positive (``+``): the general collapse fires end to end through the
  committed ``ForwarderCallThroughCheck`` -- exactly three
  ``rewrote/forward-call`` rewrites on the wrapper-shaped fixture, every
  saturated site retargeted while the forwarder binding stays in place,
  green ``Loader.check`` on both classes, and byte-identical linked
  evaluation (84). No allocation delta is claimed: the check asserts call
  retargeting plus execution agreement.
* negative (``-``): every refusal shape fails closed -- thunk aliases keep
  sharing, under-saturated sites keep the local call, local (non-external)
  targets / captured environments / profiling cost centres never register,
  reordered or literal arguments and tick-wrapped bodies never rewrite,
  shadowed uses keep the local call, and ``-O0`` (``none``) returns the
  document identically -- with zero rewrites and the document returned
  identically (or the target bind retained where weaker rules may still
  mark it).
"""

from __future__ import annotations

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/ForwarderCallThroughPass.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/ForwarderCallThroughCheck.java"

# Benchmark/workload ids that must never shape the touched compiler code
# (INV-TEST-004: zero benchmark/symbol special-casing). Comments are
# stripped before scanning; only code literals count.
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "sieve",
    "spectral",
    "thunk-rbtree",
    "higher-order-pap",
    "word-bitops",
    "wrapPop",
    "wrapClz",
    "wrapCtz",
    "wrapSwap",
    "popCount",
    "countLeadingZeros",
    "countTrailingZeros",
    "byteSwap",
)

# Regression markers: the forwarder generalization the old
# call-site-only-intrinsics code lacks, plus the scope-ambiguity guards.
REGRESSION_TOKENS = (
    "Note [Forwarder call-through]",
    "See Note [Forwarder call-through]",
    "FORWARD_CALL",
    "external",
    "ambiguous",
    "shadow",
    "saturated",
)

# Java-check legs that must exist in the committed check.
CHECK_LEGS = (
    "regressionForwarderCollapses",
    "positiveDefaultWiredEndToEnd",
    "positiveArityTwoAndNested",
    "negativeThunkNeverCollapses",
    "negativeUndersaturatedSiteKept",
    "negativeLocalTargetCaptureAndCcs",
    "negativeShadowedUseKept",
    "negativeNonForwarderShapes",
    "negativeNoneIsIdentity",
    "testForNameWired",
)

# Positive (+) markers the Java check must print.
POSITIVE_MARKERS = (
    "ok fwdct: regression registers exactly one forwarder",
    "ok fwdct: regression collapses every saturated site",
    "ok fwdct: regression keeps the forwarder binding",
    "ok fwdct: regression retargets every site",
    "ok fwdct: default pipeline runs",
    "ok fwdct: default pipeline records the collapse",
    "ok fwdct: pre-pipeline executes",
    "ok fwdct: post-pipeline executes",
    "ok fwdct: pre/post agree",
    "ok fwdct: arity-two collapses both sites",
    "forwarder-call-through-cases ok",
)

# Negative (-) legs: every refusal shape fails closed.
NEGATIVE_MARKERS = (
    "ok fwdct: thunk alias never rewrites",
    "ok fwdct: saturated site collapses",
    "ok fwdct: under-saturated site keeps the local call",
    "ok fwdct: local/capture/ccs never rewrite",
    "ok fwdct: outer site collapses",
    "ok fwdct: shadowed site keeps the local call",
    "ok fwdct: reordered/literal/ticked shapes never rewrite",
    "ok fwdct: none spec is the identical document",
    "ok fwdct: forname resolves",
)


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


class ForwarderFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The pass and its Java check are in place."""
        for path in (PASS, CHECK):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_no_benchmark_special_casing(self) -> None:
        """INV-TEST-004: no benchmark id shapes the touched compiler code."""
        code = _code_without_comments(
            PASS.read_text(encoding="utf-8")).lower()
        for token in FORBIDDEN_TOKENS:
            self.assertNotIn(token.lower(), code,
                             "%s special-cases benchmark %r"
                             % (PASS.name, token))

    def test_regression_forwarder_shape(self) -> None:
        """The forwarder generalization shape is present in the pass."""
        text = PASS.read_text(encoding="utf-8")
        for token in REGRESSION_TOKENS:
            self.assertIn(token, text, "regression marker missing: " + token)

    def test_check_covers_triad_legs(self) -> None:
        """The committed Java check covers the full triad."""
        text = CHECK.read_text(encoding="utf-8")
        for leg in CHECK_LEGS:
            self.assertIn(leg, text, "check leg missing: " + leg)


def _built_classes() -> Path | None:
    """Built compiler-test classes, or None when not yet built."""
    test_classes = ROOT / ".build" / "jvm" / "compiler-test"
    probe = (test_classes / "ghcjvm" / "compiler"
             / "ForwarderCallThroughCheck.class")
    if probe.is_file():
        return test_classes
    return None


def _run_check() -> subprocess.CompletedProcess:
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "compiler", "compiler-test"))
    cmd = [shutil.which("java"), "-Xmx1g", "-XX:ActiveProcessorCount=4",
           "-cp", cp, "ghcjvm.compiler.ForwarderCallThroughCheck"]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


class JavaForwarderTriad(unittest.TestCase):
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

    def test_positive_collapse_fires_and_commutes(self) -> None:
        """General collapse fires, drops the hop, keeps evaluation."""
        proc = self.proc
        self.assertEqual(proc.returncode, 0,
                         "ForwarderCallThroughCheck failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL fwdct:", proc.stdout,
                         "check refusal failure:\n" + proc.stdout[-4000:])

    def test_negatives_fail_closed(self) -> None:
        """Every refusal shape fails closed with zero rewrites."""
        out = self.proc.stdout
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, out, "missing negative marker: " + marker)


if __name__ == "__main__":
    unittest.main()
