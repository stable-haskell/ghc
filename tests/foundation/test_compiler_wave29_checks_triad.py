# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Wave 29 compiler-check reconciliations.

Defects (``darwin-5`` strict compiler gate, ``job-0005``): four skipped
Wave 29 checks failed on instruction-shape pins after genuine compiler
evolutions, plus one stale resume expectation:

* ``Wave29BFfiAndIntegerFastPathCheck:466``: ``floorDivs=1`` vs required
  ``>= 2``. ``BigNatIntrinsic.emitQuotRemPairSpec`` replaced the redundant
  two-call ``floorDiv``+``floorMod`` form inside ``integerDivMod#`` (which
  paid two hardware divisions) with a single-division ``LDIV``+``LREM``
  plus an O(1) truncating-to-flooring sign correction. The remaining
  ``floorDiv`` is the ``integerDiv`` single. No missing-``floorDiv`` bug:
  value semantics are unchanged (see below).
* ``Wave29APMVarCodegenInlineCheck`` (68 passed, 8 failed): probed sites
  now enter the slow path through the Wave 44 verified-window miss entries
  (``takeMiss``/``putMiss``/``readMiss`` -- the exact same slow legs minus
  the redundant pre-lock claim) instead of ``take``/``put``/``read``; and
  the ``putMVar#`` Tail resume was pinned as ``ContinueResume`` when the
  documented design installs ``MVarPutResume.frame()`` for put.
* ``Wave29ATModifyMVarBracketSub2xCheck`` (111 passed, 3 failed): small-
  capture handlers now elide into the Wave 29AU/29AW narrow/wide lazy
  frames, so 5 of 8 catches ride ``pushCompiledLazy2WithPop`` /
  ``pushCompiledLazyWideWithPop`` (with matching lazy pop/unwind entries)
  instead of the standard fused push. Observed split: 3 std + 3 lazy2 +
  2 wide per operation.
* ``Wave29BACatchBytecodeBudgetAndSyncUnwindCheck`` (140 passed, 3
  failed): the ``nofold-standard`` leg's handler body named only one of its
  five declared captures, leaving a 1-live-capture set that legitimately
  elides narrow and folds the nested mask -- so the leg observed the fold
  markers it forbids instead of the standard geometry it meant to pin.

Fixes (check-side reconciliations; no product-code change, no weakened
assertion -- INV-TEST-003):

* B: pins moved to the evolved shape (``ldivs >= 3``, ``lrems >= 2``,
  ``floorDivs >= 1``, ``floorMods == 0``); flooring semantics stay pinned
  by the 8 div/divMod value cases (negative dividends AND divisors, the
  ``Long.MIN_VALUE / -1`` slow leg).
* AP: slow-arm pins accept the full or the miss entry; the put resume pin
  expects ``MVarPutResume.frame()``; park/wake round-trips unchanged.
* AT: push/pop/unwind pins sum the standard + lazy2 + wide geometries
  (each >= 8 total) with per-geometry minimums; legacy ``pushCompiled``
  stays absent and ``new HsException`` stays zero.
* BA: the nofold-standard handler genuinely consumes all five captures
  (unbox + sum), so its live set exceeds the 4-ref elision envelope and the
  leg pins the standard geometry again (``legPush >= 1``, zero fold
  markers).

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the evolved shape pins are present in the checks and none
  of the semantic assertions was weakened (value cases, park/wake legs,
  no-fold fail-closed gates, budget legs).
* positive (``+``): valid general/boundary inputs still exercise the
  repaired paths end to end -- the four checks plus the Wave29H and Wave29Z
  neighbors run green here. The Wave34A (carry/divmod) neighbor stays red
  on legs owned by slot3's ``integer-divmod`` W39->W40 path
  (``wgo1-pair`` / ``signedaround-abscmp`` / ``wgo1-found``: the
  integer-divmod fixture's ``$jvmDirect`` workers no longer call
  ``integerQuotRemDirect``/``integerDivModDirect``); it is recorded below
  as an expected failure so the signal survives without claiming green.
* negative (``-``): adversarial inputs still fail closed -- the nofold
  legs (unmask wrapper, materialized handler) refuse the fold, the legacy
  push stays absent, zero-fuel/async-decline legs decline with zero
  mutation, and no check reports a failure marker.
"""

from __future__ import annotations

import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
TEST_DIR = ROOT / "jvm/compiler/test/ghcjvm/compiler"
WB = TEST_DIR / "Wave29BFfiAndIntegerFastPathCheck.java"
WAP = TEST_DIR / "Wave29APMVarCodegenInlineCheck.java"
WAT = TEST_DIR / "Wave29ATModifyMVarBracketSub2xCheck.java"
WBA = TEST_DIR / "Wave29BACatchBytecodeBudgetAndSyncUnwindCheck.java"
BIGNAT = ROOT / "jvm/compiler/src/ghcjvm/compiler/BigNatIntrinsic.java"

# Benchmark/workload ids that must never shape the reconciled checks
# (INV-TEST-004 / INV-QUAL-006: zero benchmark-name/symbol special-casing).
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "sieve",
    "spectral",
    "aes",
    "sha256",
    "secp256k1",
)


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    import re

    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


class Wave29ChecksFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The four checks and the intrinsic under test are in place."""
        for path in (WB, WAP, WAT, WBA, BIGNAT):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_no_benchmark_special_casing(self) -> None:
        """INV-QUAL-006: no workload id shapes the reconciled checks."""
        for path in (WB, WAP, WAT, WBA):
            code = _code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_TOKENS:
                self.assertNotIn(token.lower(), code,
                                 "%s special-cases %r" % (path.name, token))


class Wave29RegressionPins(unittest.TestCase):
    def test_wave29b_single_division_shape(self) -> None:
        """INV-TEST-003: the divMod pin tracks the optimization, intact."""
        text = WB.read_text(encoding="utf-8")
        self.assertIn("ldivs >= 3", text, "LDIV pin weakened or missing")
        self.assertIn("lrems >= 2", text, "LREM pin weakened or missing")
        self.assertIn("floorDivs >= 1", text, "floorDiv pin weakened")
        self.assertIn("floorMods == 0", text,
                      "single-division floorMod pin missing")
        self.assertIn("Long.MIN_VALUE", text,
                      "overflow slow-leg value case missing")
        self.assertIn("wantDiv", text, "div value oracle missing")

    def test_wave29ap_miss_entry_and_resume_pins(self) -> None:
        """Slow arm accepts full or miss entry; put resume is exact."""
        text = WAP.read_text(encoding="utf-8")
        self.assertIn("takeMiss", text, "takeMiss reconciliation missing")
        self.assertIn("putMiss", text, "putMiss reconciliation missing")
        self.assertIn("readMiss", text, "readMiss reconciliation missing")
        self.assertIn("MVarPutResume.frame()", text,
                      "put resume correction missing")
        self.assertIn("parkWake", text, "park/wake behavior leg missing")

    def test_wave29at_lazy_geometry_pins(self) -> None:
        """Push/pop/unwind pins cover all three inline geometries."""
        text = WAT.read_text(encoding="utf-8")
        self.assertIn("pushCompiledLazy2WithPop", text,
                      "narrow lazy push pin missing")
        self.assertIn("pushCompiledLazyWideWithPop", text,
                      "wide lazy push pin missing")
        self.assertIn("popCompiledLazy2Inline", text,
                      "narrow lazy pop pin missing")
        self.assertIn("tryUnwindSyncRaiseLazyWideInline", text,
                      "wide lazy unwind pin missing")
        self.assertIn("pushCompiledWithPop", text, "standard push pin gone")
        self.assertIn('"pushCompiled") == 0', text,
                      "legacy-push refusal weakened or missing")
        self.assertIn("new HsException", text,
                      "no-alloc raise pin missing")

    def test_wave29ba_five_live_capture_handler(self) -> None:
        """The nofold leg handler genuinely exceeds the elision envelope."""
        text = WBA.read_text(encoding="utf-8")
        self.assertIn("exceeds the 4-ref", text,
                      "materialized-handler rationale missing")
        self.assertIn("legacy push present", text,
                      "standard-push pin missing")
        self.assertIn("no withNestedMask", text,
                      "fold-refusal pin missing")
        self.assertIn("no finishNestedInline", text,
                      "fold-refusal pin missing")


def _built_classes() -> Path | None:
    """Built compiler-test classes, or None when not yet built."""
    test_classes = ROOT / ".build" / "jvm" / "compiler-test"
    probe = (test_classes / "ghcjvm" / "compiler"
             / "Wave29BFfiAndIntegerFastPathCheck.class")
    if probe.is_file():
        return test_classes
    return None


def _run_check(main: str,
               extra_props: dict | None = None) -> subprocess.CompletedProcess:
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "compiler", "compiler-test"))
    import tempfile

    tmp = tempfile.mkdtemp(prefix="w29triad-")
    cmd = [shutil.which("java"), "-Xmx1g", "-XX:ActiveProcessorCount=4",
           "-Djava.io.tmpdir=" + tmp]
    for key, value in (extra_props or {}).items():
        cmd.append("-D%s=%s" % (key, value))
    cmd += ["-cp", cp, main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=600)


class JavaWave29Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if shutil.which("java") is None:
            raise unittest.SkipTest("no working java on PATH")
        if _built_classes() is None:
            raise unittest.SkipTest(
                "built compiler-test classes absent "
                "(run compiler-test-build-fast first)")
        cls.wb = _run_check("ghcjvm.compiler.Wave29BFfiAndIntegerFastPathCheck")
        cls.wap = _run_check("ghcjvm.compiler.Wave29APMVarCodegenInlineCheck")
        cls.wat = _run_check(
            "ghcjvm.compiler.Wave29ATModifyMVarBracketSub2xCheck")
        cls.wba = _run_check(
            "ghcjvm.compiler.Wave29BACatchBytecodeBudgetAndSyncUnwindCheck")
        cls.wh = _run_check("ghcjvm.compiler.Wave29HRtsCatchAndMVarCheck")
        # Wave29Z's documented run line requires the armed profile
        # (-Dghcjvm.fastRuntime=true): its single-cap timer-cancel leg pins
        # the direct wake, whose RTS gate only holds when fastRuntime is
        # armed. Without the flag the leg deterministically observes the
        # message fallback (BLOCKED) -- a harness-profile mismatch, not a
        # product failure.
        cls.wz = _run_check(
            "ghcjvm.compiler.Wave29ZSingleCapHandoffAndBracketCheck",
            extra_props={"ghcjvm.fastRuntime": "true"})
        cls.w34a = _run_check(
            "ghcjvm.compiler.Wave34ACarryOverflowAndIntegerDivModCheck")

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

    def test_regression_wave29b_divmod_fast_path(self) -> None:
        """Single-division divMod keeps flooring value semantics."""
        self._assert_green(self.wb, "Wave29B",
                           "Wave29BFfiAndIntegerFastPathCheck OK (")

    def test_regression_wave29ap_mvar_inline(self) -> None:
        """Sync probes keep their slow arms and park/wake parity."""
        self._assert_green(self.wap, "Wave29AP",
                           "Wave29APMVarCodegenInlineCheck: ")
        self.assertIn("0 failed", self.wap.stdout,
                      "AP failures:\n" + self.wap.stdout[-4000:])

    def test_regression_wave29at_bracket(self) -> None:
        """All three catch geometries stay inline end to end."""
        self._assert_green(self.wat, "Wave29AT",
                           "Wave29ATModifyMVarBracketSub2xCheck: ")
        self.assertIn("0 failed", self.wat.stdout,
                      "AT failures:\n" + self.wat.stdout[-4000:])

    def test_regression_wave29ba_budgets_and_fold(self) -> None:
        """Budgets hold and the materialized handler refuses the fold."""
        self._assert_green(self.wba, "Wave29BA",
                           "Wave29BACatchBytecodeBudgetAndSyncUnwindCheck: ")
        self.assertIn("0 failed", self.wba.stdout,
                      "BA failures:\n" + self.wba.stdout[-4000:])

    def test_positive_neighbors_intact(self) -> None:
        """Wave29H and Wave29Z neighbors stay green."""
        self._assert_green(self.wh, "Wave29H",
                           "Wave29HRtsCatchAndMVarCheck OK (")
        self._assert_green(self.wz, "Wave29Z",
                           "wave29z-singlecap-handoff-and-bracket-cases ok")

    @unittest.expectedFailure
    def test_neighbor_wave34a_out_of_slice(self) -> None:
        """Wave34A integer-divmod legs belong to slot3's W39->W40 path.

        Expected to fail until that slice reconciles its ``$jvmDirect``
        worker shapes; an unexpected success means the neighbor healed and
        this marker (plus the docstring note above) should be retired.
        """
        self._assert_green(self.w34a, "Wave34A", "ok wave34a-checks=")

    def test_negative_no_failure_markers(self) -> None:
        """No check reports a refusal/decline failure marker."""
        for name, proc in (("Wave29B", self.wb), ("Wave29AP", self.wap),
                           ("Wave29AT", self.wat), ("Wave29BA", self.wba)):
            self.assertNotIn("failed:", proc.stdout,
                             "%s failure list present:\n%s"
                             % (name, proc.stdout[-4000:]))
            self.assertEqual(proc.returncode, 0,
                             "%s exit nonzero" % name)


if __name__ == "__main__":
    unittest.main()
