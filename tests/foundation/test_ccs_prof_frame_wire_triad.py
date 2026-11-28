# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for ``ccs-prof-frame-wire`` (CCS through the IR/RTS frame path).

``ghcjvm.rts.CcsProfFrameWireCheck`` (compiled directly with ``javac``
and run with ``java`` on ``PATH``) drives real ``Thunk`` claim/update
cycles through the explicit Haskell-stack frame boundary the way compiled
``-prof -fprof-auto`` code does: a real thunk body pushes its own
``SetCcsFrame`` exactly like a codegen-emitted ``pushCcs`` entry, runs
above a real ``ThunkUpdate`` frame, and returns or raises. Both the slow
enter path and the bounded direct-force bounces (``forceDirect``,
``forceForApplyDirect``, including their honest decline when the direct
grant is unavailable) are pinned, as is the apply-bounce synchronous
Pap/Con fast path.

Positive (+): slow enter/return and enter/raise cycles restore the
enclosing CCS with exact flat/path attribution; nested update frames
unwind inside-out with the full ``inner:worker:main`` raise-site path;
direct/apply bounces preserve the carrier once the dispatcher completes
the disturbed stack (or decline with the stack untouched); allocation
sites attribute exact bytes to the head centre and path; ``-xc`` names
the raising centre.

Negative (-): profiling OFF leaves every seam inert; a 3000-deep
self-recursive push chain compresses to one section with bounded maps
and no JVM ``StackOverflowError``; a tiny fiber refuses with a
``STACK_OVERFLOW`` raise instead of crashing; allocation-only floods
past the centre/path budgets stay bounded while hot keys still update;
null/corrupt/truncated handles fail closed.

Regression: the exact fixed defect — the flat alloc lane admitted
unbounded new keys past ``MAX_LIVE_CENTRES`` while every sibling writer
refused them — plus the pinned enclosing-CCS contract (never clobbered
to empty or to a CAF centre) and the neighboring ``CcsProfAndXcCheck``
staying green.

Environment boundary (documented, not faked): a full ``.hs``-through-JVM
``-prof`` run needs the frontend build (``make frontend``), which is not
part of this lane's gates. The compile side is therefore pinned
statically (Codegen really emits ``pushCcs``/``noteAlloc`` behind the
``-Dghcjvm.codegen.prof`` gate; the phase hook really arms it from
``-prof -fprof-auto``), and the run side is pinned live through the real
RTS frame cycle (real ``Thunk``/``ThunkUpdate``/``SetCcsFrame`` frames,
real gates, real counters). No ``.hs`` leg is fabricated.

The Java check class under test is
``ghcjvm.rts.CcsProfFrameWireCheck``: it is named here so the
Java-gating test observes a whole-token mention, and it runs live
whenever a JDK plus built RTS classes are present (otherwise those legs
skip loudly instead of faking green). Point ``WO_FW_RTS_CLASSES`` (plus
``WO_FW_RTS_TEST_CLASSES``) at the compiled class directories to enable
the live legs.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = REPO_ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
CHECK_SRC = REPO_ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "CcsProfFrameWireCheck.java"
CODEGEN_SRC = REPO_ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "Codegen.java"
HOOK_SRC = (
    REPO_ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
    / "driver" / "CcsProfPhaseHook.java"
)
FLAG_REGISTRY = REPO_ROOT / "docs" / "reports" / "flag-sprawl-registry.json"
NOTE_TITLE = "Cost-Centre Stacks and -xc Exception Traces"


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


class FrameWireSourcesPresent(unittest.TestCase):
    """Positive (+): the frame-wire seams exist with the required shape."""

    def test_check_source_present(self) -> None:
        self.assertTrue(CHECK_SRC.is_file(), "CcsProfFrameWireCheck.java missing")
        text = _read(CHECK_SRC)
        for token in (
            "CcsProfFrameWireCheck",
            "positiveThunkReturn",
            "positiveThunkRaise",
            "positiveNestedUpdates",
            "positiveDirectBounce",
            "positiveApplyBounce",
            "positiveAllocAttribution",
            "negativeGatesOff",
            "negativeDeepBudget",
            "negativeTinyFiber",
            "negativeCorruptHandles",
            "regressionAllocBudget",
            "regressionEnclosingNotClobbered",
            "regressionNeighbors",
            "FRAME-WIRE",
            "See Note [" + NOTE_TITLE + "]",
        ):
            self.assertIn(token, text, "check missing: " + token)

    def test_rts_frame_seams_present(self) -> None:
        ccs = _read(RTS_SRC / "CostCentreStack.java")
        for token in (
            "class SetCcsFrame extends Code",
            "public static boolean enterThunk",
            "public static boolean pushCcs",
            "public static boolean noteAlloc",
            "stampRaiseSite",
            "unwindAsyncStep",
            "currentCcs",
        ):
            self.assertIn(token, ccs, "ccs missing: " + token)
        thunk_update = _read(RTS_SRC / "ThunkUpdate.java")
        for token in (
            "public final class ThunkUpdate extends Code",
            "publishRaise",
            "revertBlackhole",
        ):
            self.assertIn(token, thunk_update, "update missing: " + token)
        fiber = _read(RTS_SRC / "Fiber.java")
        self.assertIn(
            "public CostCentreStack currentCcs = CostCentreStack.EMPTY", fiber)
        prof = _read(RTS_SRC / "ProfReportEmitter.java")
        for token in (
            "noteAlloc",
            "notePathAlloc",
            "MAX_LIVE_CENTRES",
            "MAX_LIVE_PATHS",
            "MAX_XC_FRAMES",
            "liveFrameNames",
        ):
            self.assertIn(token, prof, "prof missing: " + token)

    def test_alloc_lane_budgeted_like_entry_lane(self) -> None:
        """Regression (static): the fixed defect stays fixed in source."""
        prof = _read(RTS_SRC / "ProfReportEmitter.java")
        alloc = prof.split(
            "public static void noteAlloc(CostCentreStack.CostCentre cc, long bytes)")[1]
        alloc = alloc.split("public static ")[0]
        self.assertIn("MAX_LIVE_CENTRES", alloc, "noteAlloc ignores the centre budget")
        self.assertIn("computeIfAbsent", alloc)

    def test_codegen_emission_tokens_present(self) -> None:
        codegen = _read(CODEGEN_SRC)
        for token in (
            'CD_CCS = ClassDesc.of("ghcjvm.rts.CostCentreStack")',
            '"pushCcs"',
            '"noteAlloc"',
            "CAF_CENTRE_NAME",
            "workerBypassAllowed",
            "emitCcsEntry",
            "flushProfAlloc",
            '"prof".equals(t.tick())',
            'PROF_ATTRIBUTION_PROPERTY = "ghcjvm.codegen.prof"',
        ):
            self.assertIn(token, codegen, "codegen missing: " + token)

    def test_no_thunkupdate_bypass_in_codegen(self) -> None:
        """Codegen never fabricates update frames; the runtime owns them."""
        codegen = _read(CODEGEN_SRC)
        for line in codegen.splitlines():
            stripped = line.strip()
            if stripped.startswith("//") or stripped.startswith("*"):
                continue
            if "ThunkUpdate" in line and ("pushInfo" in line or "push(" in line):
                self.fail("codegen pushes ThunkUpdate: " + stripped)

    def test_phase_hook_tokens_present(self) -> None:
        hook = _read(HOOK_SRC)
        for token in (
            "compileJvmArgs",
            "runtimeJvmArgs",
            "compileJvmScopeArgs",
            "ghcjvm.codegen.prof",
            "ghcjvm.rts.prof",
        ):
            self.assertIn(token, hook, "hook missing: " + token)

    def test_note_reference_present(self) -> None:
        text = _read(CHECK_SRC)
        self.assertIn("See Note [" + NOTE_TITLE + "]", text)
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", text)
        self.assertNotIn("Note [" + NOTE_TITLE + "]", bare,
                         "check must reference, not redefine, the Note")

    def test_seam_files_are_lint_clean(self) -> None:
        import importlib.util

        spec = importlib.util.spec_from_file_location(
            "lint_ghc_quality",
            REPO_ROOT / "scripts" / "lint_ghc_quality.py")
        assert spec is not None and spec.loader is not None
        lint = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(lint)
        findings, _ = lint.lint_roots(
            [CHECK_SRC,
             RTS_SRC / "ProfReportEmitter.java",
             RTS_SRC / "CostCentreStack.java",
             RTS_SRC / "ThunkUpdate.java",
             Path(__file__)])
        self.assertEqual(findings, [], "lint findings: %r" % (findings,))


class FrameWireNegativeStatic(unittest.TestCase):
    """Negative (-): defaults stay clean; no new flags; hot paths clean."""

    HOT_FILES = (
        "Thunk.java",
        "ThunkUpdate.java",
        "ThunkClosureSizeOps.java",
        "ThunkPapLayout.java",
    )

    HOT_TOKENS = (
        "CostCentre",
        "ProfReport",
        "isProfilingEnabled",
        "isXcEnabled",
        "noteAlloc",
        "notePathEntry",
        "notePathAlloc",
        "snapshotPaths",
        "unwindAsyncStep",
    )

    def test_hot_paths_name_no_profiling(self) -> None:
        refs = []
        for name in self.HOT_FILES:
            path = RTS_SRC / name
            if not path.is_file():
                continue
            text = path.read_text(encoding="utf-8")
            for token in self.HOT_TOKENS:
                if token in text:
                    refs.append(f"{name}:{token}")
        pap_refs = []
        for path in sorted(RTS_SRC.glob("Pap*.java")) + sorted(RTS_SRC.glob("*Pap*.java")):
            text = path.read_text(encoding="utf-8")
            for token in self.HOT_TOKENS:
                if token in text:
                    pap_refs.append(f"{path.name}:{token}")
        self.assertEqual(refs + pap_refs, [])

    def test_gates_default_off(self) -> None:
        switches = _read(RTS_SRC / "RtsSwitchPoints.java")
        self.assertIn("private static volatile boolean profilingEnabled = false", switches)
        self.assertIn("private static volatile boolean xcEnabled = false", switches)

    def test_zero_new_flags(self) -> None:
        """This slice adds no flags: no new reads, no new -- literals."""
        for path in (CHECK_SRC, RTS_SRC / "ProfReportEmitter.java"):
            text = path.read_text(encoding="utf-8")
            for token in ("System.getenv", "getenv("):
                self.assertNotIn(token, text, f"new config read in {path.name}")
        check_text = _read(CHECK_SRC)
        for match in re.finditer(r'"(--[A-Za-z][A-Za-z0-9_-]*)"', check_text):
            self.fail("new flag literal in check: " + match.group(1))
        edit = _read(RTS_SRC / "ProfReportEmitter.java")
        self.assertNotIn("System.getProperty", edit.split(
            "public static void noteAlloc")[1].split("public static ")[0],
            "new config read in noteAlloc")

    def test_flag_sprawl_registry_untouched(self) -> None:
        """The registry records no new flag: this slice adds none."""
        self.assertTrue(FLAG_REGISTRY.is_file(), "flag-sprawl registry missing")
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", str(FLAG_REGISTRY)],
            cwd=str(REPO_ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, "git status failed: " + proc.stderr[-1000:])
        self.assertEqual(proc.stdout.strip(), "",
                         "flag-sprawl registry modified: " + proc.stdout.strip())


def _classes_dir(env_name: str, rel: str) -> Path | None:
    env = os.environ.get(env_name)
    if env:
        cand = Path(env)
        return cand if cand.is_dir() else None
    cand = REPO_ROOT / ".build" / "jvm" / rel
    return cand if cand.is_dir() else None


REQUIRED_PINS = (
    "FRAME-WIRE ret-enclosing FwMain.main",
    "FRAME-WIRE raise-enclosing FwMain.main",
    "FRAME-WIRE raise-site FwLib.worker:FwMain.main",
    "FRAME-WIRE nested-site FwLib.inner:FwLib.worker:FwMain.main",
    "FRAME-WIRE regression-enclosing FwMain.main",
    "FRAME-WIRE deep-pushed 3000",
    "FRAME-WIRE tiny-pushed 31",
    "FRAME-WIRE alloc-centres 4096",
    "FRAME-WIRE alloc-flat 1 116 1",
)

REQUIRED_PINS_DEFAULT = REQUIRED_PINS + (
    "FRAME-WIRE direct-mode declined",
    "FRAME-WIRE apply-pap declined",
)

REQUIRED_PINS_FAST = REQUIRED_PINS + (
    "FRAME-WIRE direct-mode direct",
    "FRAME-WIRE apply-pap sync",
)


class FrameWireLiveProbe(unittest.TestCase):
    """Live legs: compile the check with javac and run it with java."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.javac = shutil.which("javac")
        cls.java = shutil.which("java")
        cls.rts = _classes_dir("WO_FW_RTS_CLASSES", "rts")
        cls.rts_test = _classes_dir("WO_FW_RTS_TEST_CLASSES", "rts-test")

    def _require(self) -> str:
        if not self.javac:
            self.skipTest("no javac on PATH; probe deferred")
        if not self.java:
            self.skipTest("no java on PATH; probe deferred")
        assert self.javac is not None and self.java is not None
        if self.rts is None or not (self.rts / "ghcjvm").is_dir():
            self.skipTest(
                "live legs need built RTS classes "
                "(WO_FW_RTS_CLASSES=<dir>; static legs above still ran)")
        assert self.rts is not None
        return os.pathsep.join([str(self.rts)])

    def _run_check(self, extra_jvm_args: list[str]) -> subprocess.CompletedProcess[str]:
        import tempfile

        cp = self._require()
        assert self.javac is not None and self.java is not None
        with tempfile.TemporaryDirectory(prefix="ccs-frame-wire-") as tmp:
            build = subprocess.run(
                [self.javac, "-Xlint:all", "-Werror", "-cp", cp,
                 "-d", tmp, str(CHECK_SRC)],
                capture_output=True, text=True, timeout=300)
            self.assertEqual(build.returncode, 0, build.stderr[-4000:])
            run = subprocess.run(
                [self.java, "-Xmx1g"] + extra_jvm_args
                + ["-cp", os.pathsep.join([tmp, cp]),
                   "ghcjvm.rts.CcsProfFrameWireCheck"],
                capture_output=True, text=True, timeout=300)
            return run

    def test_frame_wire_check_green_default(self) -> None:
        """+ / - / regression legs green live; decline arms honestly taken."""
        proc = self._run_check([])
        self.assertEqual(
            proc.returncode, 0,
            "check failed:\nstdout:\n%s\nstderr:\n%s" % (proc.stdout, proc.stderr))
        self.assertIn("failures 0", proc.stdout)
        for pin in REQUIRED_PINS_DEFAULT:
            self.assertIn(pin, proc.stdout, "missing pin: " + pin)
        type(self).default_stdout = proc.stdout

    def test_frame_wire_check_green_fast(self) -> None:
        """Direct/apply bounce arms run live under the fast runtime gate."""
        proc = self._run_check(["-Dghcjvm.fastRuntime=true"])
        self.assertEqual(
            proc.returncode, 0,
            "check failed:\nstdout:\n%s\nstderr:\n%s" % (proc.stdout, proc.stderr))
        self.assertIn("failures 0", proc.stdout)
        for pin in REQUIRED_PINS_FAST:
            self.assertIn(pin, proc.stdout, "missing pin: " + pin)
        type(self).fast_stdout = proc.stdout

    def test_live_stdout_deterministic(self) -> None:
        """Two default-mode runs render byte-identical stdout."""
        first = getattr(type(self), "default_stdout", None) or self._run_check([]).stdout
        second = self._run_check([]).stdout
        self.assertEqual(second, first, "live runs diverged")

    def test_neighboring_check_stays_green(self) -> None:
        """Regression: the neighboring Slice-1 check stays green."""
        self._require()
        assert self.java is not None
        if self.rts_test is None or not (
            self.rts_test / "ghcjvm" / "rts" / "CcsProfAndXcCheck.class"
        ).is_file():
            self.skipTest("rts-test classes not built; neighbor deferred")
        assert self.rts is not None and self.rts_test is not None
        proc = subprocess.run(
            [self.java, "-Xmx1g", "-cp",
             os.pathsep.join([str(self.rts), str(self.rts_test)]),
             "ghcjvm.rts.CcsProfAndXcCheck"],
            capture_output=True, text=True, timeout=300)
        self.assertEqual(
            proc.returncode, 0,
            "CcsProfAndXcCheck failed:\nstdout:\n%s\nstderr:\n%s"
            % (proc.stdout, proc.stderr))


if __name__ == "__main__":
    unittest.main()
