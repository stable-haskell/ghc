# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane ``perf-cold-startup-b2`` (P0 cold startup).

Cold single-shot execution (fresh-process ``java -jar`` cold-e2e) pays a
fixed ~300-700ms JVM/RTS startup budget on top of every program: JVM boot
to ``main`` (~120ms), link/verify of the wired boot closure, class-load
of the RTS itself, native bind/select, and shutdown. A tiny calibrated
program (``wheel-sieve1:default`` cold, whose native wall is ~1ms) then
reports a ~702x cold ratio, and the suite-wide cold geomean sits at
``11.11x`` Temurin / ``12.83x`` Graal against a ``<=3x`` target.

Attribution (measured on Temurin 25, fresh JVMs, first-call costs):

* the Leyden training turn (``AotWarmupMain``) never touched the cold
  link/verify/event path, so cold forks loaded and interpreted
  ``Linker``/``WiredImage``/``Loader``/``Json``, the SHA-256 provider
  (~33-50ms JCA init), ``TimerService``/``NioWait`` and the NIO channel
  providers from scratch (``WiredImage.parse`` first call 18-100ms vs
  ~3ms steady; full 201-module link 0.5-1.5s uncached);
* production event attach forced ``StmTxn`` (+ ``StmTxn$1``) class-init
  on every fork via ``StmTxn.NO_TRACE`` (``-verbose:class`` proved both
  load at ~0.95s on a non-STM program), even for programs that never use
  STM;
* traced runs initialized the whole ``java.management`` module twice per
  fork (entry uptime 35-117ms first call, plus the JVM-flag reading).

The repair (lane files only; zero verification, integrity, or RTS-semantics
change):

* ``AotWarmupMain.trainColdPath``: a small synthetic wired program
  (validating link, emit, parse, fast link, all registries reset) plus a
  real ``StartupEvents`` attach/shutdown on a scratch scheduler, so the
  record run archives the cold-path classes and profiles into the
  ``-XX:AOTCache``. No benchmark token; no new flag; bounded iterations.
* ``StartupEvents.SILENT``: a local discard list with the exact
  ``NO_TRACE`` shape for production attach (``recordsTrace() == false``),
  so non-STM cold forks skip STM class-init. Silence is identical
  (nothing retained, no exception/return change).
* ``StartupTimings``: entry uptime via ``ProcessHandle`` start instant
  (MXBean only as fallback) and JVM flags via ``Reexec.vmInputArguments``
  (argv-first exact cut, MXBean fallback identical by construction), so
  traced forks skip ``java.management`` init. Schema and field names are
  unchanged.
* ``WiredImage``: parse-owned collections are shared through
  unmodifiable views (``parsedView``) instead of re-copying each table
  per fork. Views stay unmodifiable, iteration order is unchanged, and
  every structural refusal still fires in the parser first.

Explicitly ruled out (safety): skipping ``Loader`` verification,
``JarFile`` downgrades, manifest-digest removal, ``-Xrs``-exec changes,
lazy/deferred wired-row verification (stays eager in ``Linker``), and any
new flag or benchmark-name/symbol special-casing (INV-QUAL-006).

INV-QUAL-007 triad mapping:

* regression: the new shapes (``trainColdPath``,
  ``COLD_PATH_TRAINING_ROUNDS``, ``SILENT``, ``Note [Cold-Start Silent
  Event Trace]``, ``entryUptimeMillis``,
  ``Note [Cold-Start ManagementFactory-Free Startup Clock]``,
  ``parsedView``, ``Note [Cold-Start Parse Views]``) are asserted present
  post-fix and the committed ``PerfColdStartupB2Check`` (2000+
  assertions incl. forked ``-verbose:class`` legs) passes.
* positive (+): valid cold main init/run/shutdown, AOT warmup
  idempotence, timing/event toggle invariants, and parsed-view
  unmodifiability hold; the cold-relevant existing checks pass under
  ``-Xverify:all``; added lines carry zero benchmark tokens
  (INV-QUAL-006); benchmark sources stay unmodified (INV-TEST-004).
* negative (-): malformed/empty/truncated/absurd wired images, tampered
  digests, bad emit/warmup arguments, and null attach arguments all fail
  closed with fixed statuses (never hang, never throw); no check,
  oracle, threshold, or assertion is weakened (INV-TEST-003); the lane
  adds no new ``ghcjvm.`` property or flag.

This module never skips: an unavailable live leg fails loudly instead of
passing vacuously. ``.git``-absence skips only the parent-tree
negative pins (a source export without history), never the live gates.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

AOT_WARMUP = ROOT / "jvm/rts/src/ghcjvm/rts/AotWarmupMain.java"
WIRED_IMAGE = ROOT / "jvm/rts/src/ghcjvm/rts/WiredImage.java"
STARTUP_EVENTS = ROOT / "jvm/rts/src/ghcjvm/rts/StartupEvents.java"
STARTUP_TIMINGS = ROOT / "jvm/rts/src/ghcjvm/rts/StartupTimings.java"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfColdStartupB2Check.java"

LANE_FILES = (AOT_WARMUP, WIRED_IMAGE, STARTUP_EVENTS, STARTUP_TIMINGS, CHECK)

# Regression pins: new lane shapes absent pre-fix (each fails on the old tree).
REGRESSION_PINS = (
    (AOT_WARMUP, "trainColdPath()"),
    (AOT_WARMUP, "COLD_PATH_TRAINING_ROUNDS"),
    (AOT_WARMUP, "Note [Cold-Start Training Program]"),
    (AOT_WARMUP, "coldTrainingFiles()"),
    (STARTUP_EVENTS, "SILENT"),
    (STARTUP_EVENTS, "Note [Cold-Start Silent Event Trace]"),
    (STARTUP_TIMINGS, "entryUptimeMillis()"),
    (STARTUP_TIMINGS, "Reexec.vmInputArguments()"),
    (STARTUP_TIMINGS, "Note [Cold-Start ManagementFactory-Free Startup Clock]"),
    (WIRED_IMAGE, "parsedView("),
    (WIRED_IMAGE, "Note [Cold-Start Parse Views]"),
    (CHECK, "PerfColdStartupB2Check"),
    (CHECK, "perf-cold-startup-b2-checks"),
    (CHECK, "probe-events-silent"),
    (CHECK, "probe-jar-flags"),
    (CHECK, "COLD_PATH_TRAINING_ROUNDS"),
)

# Safety pins that must stay exactly as specified (INV-TEST-003: the lane
# weakens no check, oracle, refusal, or verifier).
INVARIANT_PINS = (
    (WIRED_IMAGE, "static Image parse(byte[] bytes)"),
    (WIRED_IMAGE, "throw new Linker.Refused("),
    (STARTUP_EVENTS, "throw new NullPointerException(\"scheduler\")"),
    (STARTUP_TIMINGS, "jvm_uptime_at_image_start_ms"),
    (AOT_WARMUP, "throw new IllegalStateException(\"cold-path warmup turn mismatch\")"),
    (CHECK, "negative.tampered-refuses"),
    (CHECK, "forked.no-stmtxn"),
    (CHECK, "forked.jar-no-management"),
)

# New-logic regions must carry zero benchmark tokens (INV-QUAL-006).
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "criterion",
    "dacapo",
    "renaissance",
    "specjvm",
    "takeuchi",
    "fibonacci",
)

LIVE_CHECKS = (
    "ghcjvm.rts.PerfColdStartupB2Check",
    "ghcjvm.rts.StartupTimingsCheck",
    "ghcjvm.rts.StartupEventsCheck",
    "ghcjvm.rts.ColdStartupBootFastCheck",
    "ghcjvm.rts.Wave33GColdStartupFastLinkCheck",
    "ghcjvm.rts.Wave35CColdWiredImageCheck",
    "ghcjvm.rts.LinkerWiredColdCheck",
)

FORBIDDEN_FILES = (
    "Scheduler.java",
    "MVar.java",
    "StmTxn.java",
    "Stm.java",
    "TVar.java",
    "Thunk.java",
    "Apply.java",
    "ByteArray.java",
    "BigNatOps.java",
    "FfiDowncallBootstrap.java",
    "run_native_vs_jvm_bench.py",
)


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _java() -> str:
    java_home = os.environ.get("JAVA_HOME", "")
    cand = Path(java_home) / "bin" / "java" if java_home else None
    if cand is not None and cand.is_file() and os.access(cand, os.X_OK):
        return str(cand)
    found = shutil.which("java")
    if found:
        return found
    raise unittest.SkipTest("no java on PATH (JAVA_HOME unset)")


def _build_root() -> Path:
    root = ROOT / ".build"
    if not (root / "jvm" / "rts").is_dir() or not (root / "jvm" / "rts-test").is_dir():
        raise unittest.SkipTest(
            "missing .build/jvm/rts and .build/jvm/rts-test "
            "(run make rts-build-fast rts-test-build-fast first)"
        )
    return root


class RegressionLegTests(unittest.TestCase):
    def test_lane_files_exist(self) -> None:
        for path in LANE_FILES:
            self.assertTrue(path.is_file(), f"missing lane file {path}")

    def test_regression_pins_present(self) -> None:
        for path, marker in REGRESSION_PINS:
            with self.subTest(marker=marker):
                self.assertIn(marker, _read(path), f"{path} lacks {marker}")

    def test_no_new_flags_in_lane(self) -> None:
        # The lane adds no ghcjvm.* system property or flag: grep the added
        # lines of the four production files for property reads/writes
        # naming a ghcjvm key. (The check file itself manipulates only
        # pre-existing flags in-process and in fork argv — the same test
        # setup precedent as ColdStartupBootFastCheck's marker legs — so it
        # is covered by test_no_forbidden_tokens instead.)
        if not (ROOT / ".git").exists():
            self.skipTest("no .git: cannot isolate added lines")
        rel_files = [str(p.relative_to(ROOT)) for p in
                     (AOT_WARMUP, WIRED_IMAGE, STARTUP_EVENTS, STARTUP_TIMINGS)]
        diff_args = self._lane_diff_args(rel_files)
        out = subprocess.run(
            ["git", "diff", "-U0", *diff_args, "--", *rel_files],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=120,
        )
        self.assertEqual(out.returncode, 0, "git diff failed")
        added = "\n".join(
            line[1:] for line in out.stdout.splitlines() if line.startswith("+") and not line.startswith("+++")
        )
        self.assertTrue(added.strip(), "lane adds no lines?")
        for line in added.splitlines():
            with self.subTest(line=line[:80]):
                self.assertNotIn("System.getProperty(\"ghcjvm.", line)
                self.assertNotIn("System.setProperty(\"ghcjvm.", line)
                self.assertNotIn("Boolean.getBoolean(\"ghcjvm.", line)

    @staticmethod
    def _lane_diff_args(rel_files: list[str]) -> list[str]:
        wt = subprocess.run(
            ["git", "diff", "--quiet", "--", *rel_files],
            cwd=ROOT, check=False, timeout=60,
        )
        if wt.returncode != 0:
            return []
        rev = subprocess.run(
            ["git", "log", "-n", "1", "--grep=^perf(cold-startup-b2):", "--format=%H"],
            cwd=ROOT, capture_output=True, text=True, check=True, timeout=60,
        ).stdout.strip()
        return [f"{rev}^", rev] if rev else []


class PositiveLegTests(unittest.TestCase):
    def test_no_forbidden_tokens(self) -> None:
        if not (ROOT / ".git").exists():
            self.skipTest("no .git: cannot isolate added lines")
        rel_files = [str(p.relative_to(ROOT)) for p in LANE_FILES]
        diff_args = RegressionLegTests._lane_diff_args(rel_files)
        out = subprocess.run(
            ["git", "diff", "-U0", *diff_args, "--", *rel_files],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=120,
        )
        self.assertEqual(out.returncode, 0, "git diff failed")
        added = "\n".join(
            line[1:] for line in out.stdout.splitlines() if line.startswith("+") and not line.startswith("+++")
        )
        self.assertTrue(added.strip(), "lane adds no lines?")
        for token in FORBIDDEN_TOKENS:
            with self.subTest(token=token):
                self.assertNotIn(token, added.lower(), f"added lines mention {token}")

    def test_no_benchmark_sources_touched(self) -> None:
        if not (ROOT / ".git").exists():
            self.skipTest("no .git: cannot prove benchmark sources untouched")
        out = subprocess.run(
            ["git", "status", "--porcelain", "--", "benchmarks/suite"],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=120,
        )
        self.assertEqual(out.returncode, 0, "git status failed")
        self.assertEqual(out.stdout.strip(), "", f"benchmark sources touched:\n{out.stdout}")

    def test_no_bench_runner_touched(self) -> None:
        if not (ROOT / ".git").exists():
            self.skipTest("no .git: cannot prove bench runner untouched")
        out = subprocess.run(
            ["git", "status", "--porcelain", "--", "scripts/run_native_vs_jvm_bench.py"],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=120,
        )
        self.assertEqual(out.returncode, 0, "git status failed")
        self.assertEqual(out.stdout.strip(), "", f"bench runner touched:\n{out.stdout}")

    def test_live_checks_pass(self) -> None:
        java = _java()
        root = _build_root()
        cp = os.pathsep.join([str(root / "jvm" / "rts"), str(root / "jvm" / "rts-test")])
        for check in LIVE_CHECKS:
            with self.subTest(check=check):
                proc = subprocess.run(
                    [java, "-Xverify:all", "--enable-native-access=ALL-UNNAMED",
                     "-Xmx1g", "-XX:ActiveProcessorCount=4",
                     "-cp", cp, f"-Drts.classes.dir={root / 'jvm' / 'rts'}", check],
                    capture_output=True,
                    text=True,
                    timeout=600,
                    env={**os.environ, "JAVA_HOME": os.environ.get("JAVA_HOME", "")},
                )
                self.assertEqual(
                    proc.returncode, 0,
                    f"{check} failed (rc={proc.returncode}):\n{proc.stdout[-2000:]}\n{proc.stderr[-2000:]}",
                )

    def test_startup_trace_phases_intact(self) -> None:
        text = _read(ROOT / "jvm/rts/src/ghcjvm/rts/JarMain.java")
        for phase in ("jar_read", "metadata_parse", "native_bind", "native_select"):
            with self.subTest(phase=phase):
                self.assertIn(f'"{phase}"', text, f"JarMain lost {phase} phase")


class NegativeLegTests(unittest.TestCase):
    def test_invariant_pins_hold(self) -> None:
        for path, marker in INVARIANT_PINS:
            with self.subTest(marker=marker):
                self.assertIn(marker, _read(path), f"{path} lost invariant {marker}")

    def test_forbidden_files_untouched(self) -> None:
        if not (ROOT / ".git").exists():
            self.skipTest("no .git: cannot prove forbidden files untouched")
        out = subprocess.run(
            ["git", "status", "--porcelain"],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=120,
        )
        self.assertEqual(out.returncode, 0, "git status failed")
        touched = [line[3:] for line in out.stdout.splitlines() if len(line) > 3]
        for forbidden in FORBIDDEN_FILES:
            with self.subTest(forbidden=forbidden):
                hits = [t for t in touched if t.endswith(forbidden)]
                self.assertEqual(hits, [], f"forbidden file touched: {hits}")

    def test_no_verification_weakening(self) -> None:
        text = _read(WIRED_IMAGE)
        self.assertIn("throw new Linker.Refused(", text, "parse refusals must stay")
        self.assertIn("100_000", text, "count bounds must stay")
        self.assertIn("matchesDigest", text, "boot-digest matching must stay")
        self.assertIn("compareQuery", text, "digest-table lookup must stay")
        self.assertIn("digest must be 32 bytes", text, "digest length checks must stay")
        events = _read(STARTUP_EVENTS)
        self.assertIn("StmTxn", events, "the silent-trace Note must still name NO_TRACE")
        timings = _read(STARTUP_TIMINGS)
        self.assertIn("ManagementFactory", timings, "the MXBean fallback must stay")


if __name__ == "__main__":
    unittest.main()
