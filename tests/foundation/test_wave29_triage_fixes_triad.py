# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the wave29-triage reconciliations.

Defects (``feat/wave29-triage``): three skipped/flaky Wave 29 checks plus
one flaky Wave 34 RTS check failed on genuine evolution or scheduling
assumptions, plus one Wave 29V diagnosis leg:

* ``Wave29BBRealBootBracketAndSyncUnwindCheck``: the ``Pap.of* within
  direct cold arms`` pin counted only ``Fiber.tryEnterDirect`` grants while
  ``$direct`` workers also enter through the identical-discipline
  ``Fiber.tryEnterApplyDirect`` (256-deep under the fast gates so a 64-deep
  ``bracket_`` saturation chain stays inline). Legs whose cold arms ride
  the apply-direct entry observed ``papOfs > tryEnters`` and failed.
* ``Wave29GFfiShowAndThreadCheck`` s2: the ``$wlimb`` worker pin demanded a
  ``$jvmDirect`` twin, but the Wave 28F Stage-3F caller-link evolution
  correctly declines it -- the only callers are the impure benchmark
  runners (CLI lookup/IO), so the ``NO_ADMITTED_CALLER`` verdict leaves
  ``$wlimb`` with its ``$sdirect`` worker only. Value semantics still ride
  the ``$sdirect``/eager path.
* ``Wave34AXMutVarCasAndForeignPtrFinalizeCheck`` ``addConc`` raced leg:
  (a) no start gate -- a descheduled writer let the loop run the full 50k
  uncontended iterations, and the weak-registry backpressure below then
  exhausted the fixed ``resets < 100`` cap (``status=4``); (b) the
  ``EXIT_FAULT`` arm was capped at 100 resets although the CAS already
  committed and only the weak-pass bounce differs (``Abi.YIELD`` and
  ``Abi.EXIT_FAULT`` share the value 4; the emitted worker returns either
  verbatim and the dispatcher drives the pending pass).
* ``Wave29VJvmDirectUnsafeFfiAndAtomicCasCheck``: diagnosis leg -- no
  product or check edit in this slice; the check must run green end to
  end (bytecode + admission + behavioral + micro gates) to close the
  triage.

Fixes (check-side reconciliations; no product-code change, no weakened
assertion -- INV-TEST-003):

* BB: ``countTryEnterDirect`` becomes ``countTryEnterGrants`` summing both
  ``tryEnterDirect`` and ``tryEnterApplyDirect``; the ``papOfs <=
  tryEnters`` pin and all zero-legacy/zero-alloc/lazy-pop/unwind pins stay
  intact.
* G: s2 pins ``$wlimb`` ``$sdirect`` (manifest record + emitted method)
  and the absence of its ``$jvmDirect`` twin, then asserts
  ``$jvmDirect`` on the fused show loops (``sff_jloop``,
  ``sff_jloop_1``); digit-sum value legs unchanged.
* AX: start gate spins until ``writerSpins > 0`` (30s bound) before
  racing; the ``EXIT_FAULT`` arm is uncapped (counts the committed
  install, drains the test registry, keeps racing); the final verdict
  still requires ``falls > 0`` and ``oks > 0``.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the reconciled pins are present in the checks and none of
  the semantic assertions was weakened.
* positive (``+``): valid general/boundary inputs still exercise the
  repaired paths end to end -- the four checks run green here.
* negative (``-``): adversarial inputs still fail closed -- legacy pushes
  stay absent, ``Pap`` allocation stays zero, the nofold/materialized
  refusal legs hold, thunk/CFinalizers contents refuse ``FALLBACK``, the
  W29V callback variant refuses with ``unresolved C symbol``, and no
  check reports a failure marker.
"""

from __future__ import annotations

import concurrent.futures
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
COMPILER_TEST_DIR = ROOT / "jvm/compiler/test/ghcjvm/compiler"
RTS_TEST_DIR = ROOT / "jvm/rts/test/ghcjvm/rts"
WBB = COMPILER_TEST_DIR / "Wave29BBRealBootBracketAndSyncUnwindCheck.java"
WG = COMPILER_TEST_DIR / "Wave29GFfiShowAndThreadCheck.java"
WV = COMPILER_TEST_DIR / "Wave29VJvmDirectUnsafeFfiAndAtomicCasCheck.java"
WAX = RTS_TEST_DIR / "Wave34AXMutVarCasAndForeignPtrFinalizeCheck.java"


class Wave29TriageFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The four checks under triage are in place."""
        for path in (WBB, WG, WV, WAX):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))


class Wave29TriageRegressionPins(unittest.TestCase):
    def test_wave29bb_counts_both_direct_entries(self) -> None:
        """INV-TEST-003: Pap/tryEnter pin tracks both grant sites."""
        text = WBB.read_text(encoding="utf-8")
        self.assertIn("countTryEnterGrants", text,
                      "dual-entry grant census missing")
        self.assertIn("tryEnterApplyDirect", text,
                      "apply-direct grant pin missing")
        self.assertIn("tryEnterDirect", text, "direct grant pin gone")
        self.assertIn("Pap.of* within direct cold arms", text,
                      "Pap/tryEnter bound pin missing")
        self.assertIn("zero standard pushes", text,
                      "legacy-push refusal weakened or missing")
        self.assertIn("zero new Pap", text, "no-alloc pin missing")

    def test_wave29g_wlimb_sdirect_without_jvmdirect_twin(self) -> None:
        """s2 pins $sdirect for $wlimb and $jvmDirect for fused loops."""
        text = WG.read_text(encoding="utf-8")
        self.assertIn("s2-wlimb-sdirect", text,
                      "$wlimb $sdirect reconciliation missing")
        self.assertIn("s2-wlimb-no-jvmdirect-twin", text,
                      "no-twin pin missing")
        self.assertIn("sdirectMethods", text,
                      "$sdirect emission scanner missing")
        self.assertIn("NO_ADMITTED_CALLER", text,
                      "caller-link verdict rationale missing")
        self.assertIn("sff_jloop", text, "fused-loop $jvmDirect pin gone")
        self.assertIn("s2-digitsum", text, "digit-sum value oracle missing")
        self.assertIn("s4te-manifest-sff_jloop", text,
                      "s4te manifest reconciliation missing")
        self.assertIn("s4te-sff_jloop-no-jvmdirect-twin", text,
                      "s4te no-twin pin missing")

    def test_wave34ax_start_gate_and_uncapped_drain(self) -> None:
        """Raced addConc gates the writer and drains without a cap."""
        text = WAX.read_text(encoding="utf-8")
        self.assertIn("writer spinning before race", text,
                      "writer start gate missing")
        self.assertIn("writerSpins.get() == 0", text,
                      "start-gate spin condition missing")
        self.assertIn("Weak.resetForTest()", text, "registry drain missing")
        self.assertIn("declines lost race", text,
                      "falls>0 verdict missing")
        self.assertIn("succeeds uncontended", text,
                      "oks>0 verdict missing")
        self.assertNotIn("resets < 100", text,
                         "fixed reset cap still present")

    def test_wave29g_s4syn_elem_refused_fail_closed(self) -> None:
        """Deleted-rule fallout: generic elem over ThreadId fails closed."""
        text = WG.read_text(encoding="utf-8")
        self.assertIn("s4syn-elem-refused", text,
                      "elem refusal pin missing")
        self.assertIn("$fEqThreadId", text,
                      "refusal target pin missing")
        self.assertIn("eq_thread", text,
                      "refusal reason pin missing")
        self.assertNotIn("s4syn-elem-mid-hit", text,
                        "removed elem behavioral leg resurrected")
        self.assertNotIn("s4syn-elem-miss", text,
                        "removed elem behavioral leg resurrected")

    def test_wave29v_diagnosis_shape_intact(self) -> None:
        """W29V keeps fired/checksum/refusal pins (no silent skip)."""
        text = WV.read_text(encoding="utf-8")
        self.assertIn("checkFired", text, "fired pin missing")
        self.assertIn("checksum", text, "checksum oracle missing")
        self.assertIn("unresolved C symbol", text,
                      "callback refusal pin missing")
        self.assertIn("w29v-micro-reported", text, "micro gate missing")


def _built_classes() -> Path | None:
    """Built test classes, or None when not yet built."""
    probe = (ROOT / ".build" / "jvm" / "compiler-test" / "ghcjvm"
             / "compiler" / "Wave29BBRealBootBracketAndSyncUnwindCheck.class")
    if probe.is_file():
        return ROOT / ".build" / "jvm"
    return None


def _run_check(main: str, modules: tuple[str, ...]) -> subprocess.CompletedProcess:
    cp = ":".join(str(ROOT / ".build" / "jvm" / m) for m in modules)
    import tempfile

    tmp = tempfile.mkdtemp(prefix="w29triage-")
    cmd = [shutil.which("java"), "-Xmx2g", "-XX:ActiveProcessorCount=4",
           "-Djava.io.tmpdir=" + tmp,
           "--enable-native-access=ALL-UNNAMED",
           "-Dghcjvm.allowUserFfi=true",
           "-cp", cp, main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=1200)


class JavaWave29TriageTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if shutil.which("java") is None:
            raise unittest.SkipTest("no working java on PATH")
        if _built_classes() is None:
            raise unittest.SkipTest(
                "built test classes absent "
                "(run jvm_module_build_fast for rts/rts-test/compiler/compiler-test first)")
        with concurrent.futures.ThreadPoolExecutor(max_workers=2) as pool:
            future_bb = pool.submit(
                _run_check,
                "ghcjvm.compiler.Wave29BBRealBootBracketAndSyncUnwindCheck",
                ("rts", "compiler", "compiler-test"))
            future_g = pool.submit(
                _run_check,
                "ghcjvm.compiler.Wave29GFfiShowAndThreadCheck",
                ("rts", "compiler", "compiler-test"))
            future_v = pool.submit(
                _run_check,
                "ghcjvm.compiler.Wave29VJvmDirectUnsafeFfiAndAtomicCasCheck",
                ("rts", "compiler", "compiler-test"))
            future_ax = pool.submit(
                _run_check,
                "ghcjvm.rts.Wave34AXMutVarCasAndForeignPtrFinalizeCheck",
                ("rts", "rts-test"))
            cls.bb = future_bb.result()
            cls.g = future_g.result()
            cls.v = future_v.result()
            cls.ax = future_ax.result()

    def _assert_green(self, proc: subprocess.CompletedProcess,
                      name: str, marker: str) -> None:
        self.assertEqual(
            proc.returncode, 0,
            "%s failed:\n%s\n%s" % (name, proc.stderr[-4000:],
                                    proc.stdout[-4000:]))
        self.assertIn(marker, proc.stdout,
                      "%s success marker missing:\n%s" % (name,
                                                          proc.stdout[-4000:]))
        for bad in ("FAIL ", "AssertionError"):
            self.assertNotIn(bad, proc.stdout,
                             "%s reports a failure:\n%s" % (name,
                                                            proc.stdout[-4000:]))

    def test_regression_wave29bb_bracket_unwind(self) -> None:
        """BB green with both direct-entry grants censused."""
        self._assert_green(
            self.bb, "Wave29BB",
            "Wave29BBRealBootBracketAndSyncUnwindCheck: ")
        self.assertIn("0 failed", self.bb.stdout,
                      "BB failures:\n" + self.bb.stdout[-4000:])

    def test_regression_wave29g_show_thread(self) -> None:
        """G green with $sdirect $wlimb and fused-loop $jvmDirect."""
        self._assert_green(self.g, "Wave29G", "wave29g: ")

    def test_regression_wave29v_ffi_cas(self) -> None:
        """V green end to end (diagnosis leg, iter=1)."""
        self._assert_green(self.v, "Wave29V", "wave29v: ")

    def test_regression_wave34ax_cas_finalize(self) -> None:
        """AX green with gated writer and uncapped drain."""
        self._assert_green(
            self.ax, "Wave34AX",
            "wave34ax-mutvar-cas-and-foreignptr-finalize-cases ")

    def test_negative_no_failure_markers(self) -> None:
        """No check reports a refusal/decline failure marker."""
        for name, proc in (("Wave29BB", self.bb), ("Wave29G", self.g),
                           ("Wave29V", self.v), ("Wave34AX", self.ax)):
            self.assertNotIn("failed:", proc.stdout,
                             "%s failure list present:\n%s"
                             % (name, proc.stdout[-4000:]))
            self.assertEqual(proc.returncode, 0,
                             "%s exit nonzero" % name)


if __name__ == "__main__":
    unittest.main()
