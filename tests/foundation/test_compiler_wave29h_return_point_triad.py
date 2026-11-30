# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the loop-only ``inline-loop-worker`` caller gate.

Defect (``darwin-5`` strict compiler gate, right after ``d579bf690``):
``PeepholeLicmPass`` phase 2 harvested a provably non-recursive worker
from a top-level ``rec`` group and then inlined it into a *non-looping*
group mate -- a 1-shot caller bundled into the same ``rec`` group by the
frontend -- erasing a genuine non-tail call and its ``RETURN_POINT``
return frame. ``Wave29HRtsCatchAndMVarCheck`` caught it:
``generated RETURN_POINT sites call pushContinuation
(pushContinuation=0 pushInfo=0)``.

Fix (general, zero benchmark/test special-casing): inline targets stay
loop-only. A worker inlines into a group member only when that member
lies on a dependency cycle inside its own group (``recursiveBindKeys``:
the member reaches itself following free group-key mentions, covering
self-recursive loops and mutually-recursive loop nests, top-level and
nested alike). A member calling a group mate on a DAG edge is not a loop
body, so its genuine non-tail calls and ``RETURN_POINT`` frames survive
while true loops keep the worker inline plus redrive.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the loop-only caller gate shape is present in the pass
  (``recursiveBindKeys``, per-group ``loopKeys``, the Note contract) and
  the ``Wave29HRtsCatchAndMVarCheck`` return-frame assertion is intact
  (``pushCont >= 1``, never weakened).
* positive (``+``): genuine loops still receive the worker inline --
  the committed ``RecGroupWorkerHarvestCheck`` stays 18/18 green, and
  ``CallSiteScalarResultCheck`` stays green.
* negative (``-``): a 1-shot caller sharing a ``rec`` group with a
  harvested worker keeps its call -- the committed
  ``Wave29HRtsCatchAndMVarCheck`` return-frame test compiles the
  non-looping caller and observes ``pushContinuation >= 1`` plus exact
  evaluation (1007, mask restored, stack clean).
"""

from __future__ import annotations

import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/PeepholeLicmPass.java"
WAVE29H = ROOT / "jvm/compiler/test/ghcjvm/compiler/Wave29HRtsCatchAndMVarCheck.java"
HARVEST = ROOT / "jvm/compiler/test/ghcjvm/compiler/RecGroupWorkerHarvestCheck.java"
CALLSITE = ROOT / "jvm/compiler/test/ghcjvm/compiler/CallSiteScalarResultCheck.java"

# Benchmark/workload ids that must never shape the touched compiler code
# (INV-TEST-004 / INV-QUAL-006: zero benchmark-name/symbol special-casing).
# Wave tags (``W29H``) are the repo's normal pass/check naming
# convention, not workload recognition; only concrete test-symbol and
# workload ids count as special-casing here.
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "sieve",
    "spectral",
    "w29hcallee",
    "w29hcaller",
    "getmaskingstate",
)

# Regression markers: the loop-only caller gate the pre-fix pass lacks.
REGRESSION_TOKENS = (
    "Note [Rec-group worker harvest]",
    "recursiveBindKeys",
    "loopKeys",
    "dependency cycle",
)


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    import re

    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


class ReturnPointFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The pass and the checks are in place."""
        for path in (PASS, WAVE29H, HARVEST, CALLSITE):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_no_benchmark_special_casing(self) -> None:
        """INV-QUAL-006: no workload/test id shapes the touched pass."""
        code = _code_without_comments(
            PASS.read_text(encoding="utf-8")).lower()
        for token in FORBIDDEN_TOKENS:
            self.assertNotIn(token.lower(), code,
                             "%s special-cases %r" % (PASS.name, token))

    def test_regression_caller_gate_shape(self) -> None:
        """The loop-only caller gate is present in the pass."""
        text = PASS.read_text(encoding="utf-8")
        for token in REGRESSION_TOKENS:
            self.assertIn(token, text, "regression marker missing: " + token)

    def test_return_frame_assertion_intact(self) -> None:
        """INV-TEST-003: the return-frame assertion was never weakened."""
        text = WAVE29H.read_text(encoding="utf-8")
        self.assertIn("pushCont >= 1", text,
                      "return-frame assertion weakened or missing")
        self.assertIn("generated RETURN_POINT sites call pushContinuation",
                      text, "return-frame check label missing")


def _built_classes() -> Path | None:
    """Built compiler-test classes, or None when not yet built."""
    test_classes = ROOT / ".build" / "jvm" / "compiler-test"
    probe = (test_classes / "ghcjvm" / "compiler"
             / "Wave29HRtsCatchAndMVarCheck.class")
    if probe.is_file():
        return test_classes
    return None


def _run_check(main: str) -> subprocess.CompletedProcess:
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "compiler", "compiler-test"))
    cmd = [shutil.which("java"), "-Xmx1g", "-XX:ActiveProcessorCount=4",
           "-Djava.io.tmpdir=" + str(ROOT / ".build" / "tmp"),
           "-cp", cp, main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=600)


class JavaReturnPointTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if shutil.which("java") is None:
            raise unittest.SkipTest("no working java on PATH")
        if _built_classes() is None:
            raise unittest.SkipTest(
                "built compiler-test classes absent "
                "(run compiler-test-build-fast first)")
        cls.wave29h = _run_check("ghcjvm.compiler.Wave29HRtsCatchAndMVarCheck")
        cls.harvest = _run_check("ghcjvm.compiler.RecGroupWorkerHarvestCheck")
        cls.callsite = _run_check("ghcjvm.compiler.CallSiteScalarResultCheck")

    def test_regression_return_frame_survives(self) -> None:
        """The 1-shot caller keeps its call and return frame."""
        proc = self.wave29h
        self.assertEqual(proc.returncode, 0,
                         "Wave29HRtsCatchAndMVarCheck failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        self.assertIn("Wave29HRtsCatchAndMVarCheck OK", proc.stdout,
                      "success marker missing:\n" + proc.stdout[-4000:])

    def test_positive_loops_keep_worker_inline(self) -> None:
        """True loops still receive the harvested worker (18/18)."""
        proc = self.harvest
        self.assertEqual(proc.returncode, 0,
                         "RecGroupWorkerHarvestCheck failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        self.assertIn("rec-group-worker-harvest-cases ok", proc.stdout,
                      "harvest success marker missing:\n" + proc.stdout[-4000:])
        self.assertNotIn("FAIL rgwh:", proc.stdout,
                         "harvest refusal failure:\n" + proc.stdout[-4000:])

    def test_positive_callsite_scalar_intact(self) -> None:
        """Call-site scalarization is unaffected by the caller gate."""
        proc = self.callsite
        self.assertEqual(proc.returncode, 0,
                         "CallSiteScalarResultCheck failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        self.assertIn("call-site-scalar-result-cases ok", proc.stdout,
                      "callsite success marker missing:\n"
                      + proc.stdout[-4000:])
        self.assertNotIn("FAIL said:", proc.stdout,
                         "callsite failure:\n" + proc.stdout[-4000:])


if __name__ == "__main__":
    unittest.main()
