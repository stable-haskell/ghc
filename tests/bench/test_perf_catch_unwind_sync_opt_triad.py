# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane perf-catch-unwind-sync-opt-p0.

The ``exception-catch-unwind`` ``sync`` shape is a deep tower of lazy compiled
catches (the ``Base.bracket`` 3-ref handler goes through the WIDE geometry):
every level unwraps one handler install. Two hot methods sat outside HotSpot
C2's inline budget on that path: ``tryDirectLazyTransferWide`` at 470 B
(``FreqInlineSize`` is 325 B, so C2 declined to inline the wide direct entry
at the hot ``unwindLazyWide`` call site) and ``unwindLazyWide`` itself at
exactly 325 B (zero headroom). The slice shares the three cold-dispatcher
direct-leg gates in ``canTakeDirectLeg`` and moves the wide 7-way worker
dispatch verbatim to ``invokeWideDirectWorker`` (``jvm/rts/src/ghcjvm/rts/
CatchFrame.java`` only; zero ``Fiber.java`` diff):

* ``tryDirectLazyTransferWide`` 470 B -> 320 B (now inlinable),
* ``unwindLazyWide`` 325 B -> 282 B,
* ``unwindLazy`` 232 B -> 189 B,
* ``unwindCompiledStandard`` 221 B -> 178 B,
* every other hot fast-path method unchanged and ``<= 325`` B (measured from
  the compiled class bytes by the new check).
* New Java check ``jvm/rts/test/ghcjvm/rts/CatchSyncWideInlineBudgetCheck.java``
  (house style, ``main`` + checks/failures tally).

100% general-purpose: identity-based ``Info`` + slot-count/lane-mask
geometry, zero benchmark, symbol, or workload special-casing
(INV-QUAL-006), preserving INV-STACK-001..005 (explicit-stack accounting,
no Java-stack-carried Haskell state) and INV-RTS-002 (throwTo delivery,
masking, async-exception safety at the exact unmask boundary).

Measurement (pinned Temurin 25,
``-Dghcjvm.allowUserFfi=true -Dghcjvm.rts.counters=true``; min (median) of
repeated JVM runs on a noisy host, so absolute ns bounces run to run and the
deterministic budget/image verdicts lead; scratch bench drives the real
``Fiber.raise`` pre-pass plus the dispatcher-equivalent ``unwind`` install
per level):

* wide single-install, ns/op before -> after:
  min 1404.4 -> 258.8 (median 1481.9 -> 675.1).
* 64-deep mask+wide tower, ns/op per level before -> after:
  min 1235.3 -> 218.3 (median 2011.7 -> 1070.2).
* bytes/op: zero heap allocation per install on every leg before and after
  (``syncPapFallback`` counter does not move); the win is code shape
  (inlining), not fewer allocations.

INV-QUAL-007 triad mapping (legs live in ``CatchSyncWideInlineBudgetCheck``,
asserted by this module):

* regression: the repair-site pins (the shared ``canTakeDirectLeg``
  predicate used at all three install legs, the ``invokeWideDirectWorker``
  move, the Note/See-Note pair), the C2 budget pins (every hot fast-path
  method ``<= 325`` B from the class bytes), the diff scope (only
  ``CatchFrame.java`` under ``jvm/rts/src``), the frozen-file freeze
  (Scheduler/Fiber/MVar/StmTxn/Thunk/BlackHole/Caf/Loader/RtsCounters plus
  the untouched siblings MaskFrame/RtsExceptions/ApplyFrame and the owned
  neighbors CatchRetryFrame/CatchStmFrame/StmCatchOps), no new flags, and no
  benchmark/symbol special-casing.
* positive (+): valid behavior that must stay green — covered wide shapes
  (``(1,1)``, ``(0,1)``) and the narrow shape install Pap-free in BOTH grant
  modes (direct scalar worker with the grant, exact Pap-free install without
  it); the shared gate agrees with the historical per-site order on a full
  flag/tag matrix; the armed-async (cancel-path) state takes the exact
  Pap-free install instead of the direct leg; the deep tower installs every
  level exactly once with a balanced stack; ns/op reported live.
* negative (-): the shared gate refuses (checking, delivering, dirty poll,
  drained fuel, overflow tag, missing grant) with zero fiber mutation; the
  wide direct entry declines (null raise, retry/overflow tags, null or
  non-``FUNCTION`` entry, out-of-envelope counts, scalar-uncovered shape,
  closed drain, arity mismatch, missing worker, drained fuel) with zero fiber
  mutation; the probe rejects CLI misuse.
"""
from __future__ import annotations

import hashlib
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RTS_SRC = ROOT / "jvm/rts/src"
RTS_TEST = ROOT / "jvm/rts/test"
CATCH_FRAME = ROOT / "jvm/rts/src/ghcjvm/rts/CatchFrame.java"
SYNC_OPT_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/CatchSyncWideInlineBudgetCheck.java"

FLAG_REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 600

# Files this lane must not touch (work-order scope: CatchFrame.java only,
# plus the new check and this triad).
FROZEN_FILES = (
    "Scheduler.java",
    "Fiber.java",
    "MVar.java",
    "StmTxn.java",
    "Thunk.java",
    "BlackHole.java",
    "Caf.java",
    "Loader.java",
    "RtsCounters.java",
    "Dispatcher.java",
    "Info.java",
    "Apply.java",
    "CatchRetryFrame.java",
    "CatchStmFrame.java",
    "StmCatchOps.java",
)

# Owned/adjacent siblings this slice leaves untouched.
UNTOUCHED_SIBLINGS = (
    "MaskFrame.java",
    "RtsExceptions.java",
    "ApplyFrame.java",
)


def _resolve_tool(name: str) -> str | None:
    """JAVA_HOME-first tool resolution (devshell sets JAVA_HOME; CI has PATH)."""
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / name
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    return shutil.which(name)


def _java_runs() -> bool:
    java = _resolve_tool("java")
    javac = _resolve_tool("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _git_ok() -> bool:
    """True when .git comparisons can run; the lane skips them otherwise."""
    proc = subprocess.run(
        ["git", "rev-parse", "--git-dir"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    return proc.returncode == 0


def _build_check(tmp: Path) -> Path:
    """Strict-javac the committed check against the worktree RTS sources."""
    javac = _resolve_tool("javac")
    assert javac is not None, "javac is required"
    classes = tmp / "classes"
    classes.mkdir()
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(RTS_SRC) + os.pathsep + str(RTS_TEST),
         str(SYNC_OPT_CHECK)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _base_cmd(classes: Path, extra: list[str], args: list[str]) -> list[str]:
    java = _resolve_tool("java")
    assert java is not None, "java is required"
    return [java, "-Xmx384m", "-Xverify:all"] + extra + [
        "-cp", str(classes), "ghcjvm.rts.CatchSyncWideInlineBudgetCheck"] + args


def _run(classes: Path, args: list[str]) -> subprocess.CompletedProcess:
    return subprocess.run(
        _base_cmd(classes, ["-Dghcjvm.allowUserFfi=true",
                            "-Dghcjvm.rts.counters=true"], args),
        capture_output=True, text=True, timeout=RUN_TIMEOUT)


def _run_plain(classes: Path, args: list[str]) -> subprocess.CompletedProcess:
    """Default flags: no -D properties at all (slow-default install path)."""
    return subprocess.run(
        _base_cmd(classes, [], args),
        capture_output=True, text=True, timeout=RUN_TIMEOUT)


def _run_xint(classes: Path, args: list[str]) -> subprocess.CompletedProcess:
    return subprocess.run(
        _base_cmd(classes, ["-Xint", "-Dghcjvm.allowUserFfi=true",
                            "-Dghcjvm.rts.counters=true"], args),
        capture_output=True, text=True, timeout=RUN_TIMEOUT)


def _metrics(out: str) -> dict[str, float]:
    vals: dict[str, float] = {}
    for line in out.splitlines():
        m = re.match(r"metric (\S+)=(\S+)", line.strip())
        if m:
            try:
                vals[m.group(1)] = float(m.group(2).split()[0])
            except ValueError:
                continue
    return vals


class ToolchainReportTests(unittest.TestCase):
    def test_toolchain_report(self) -> None:
        self.assertTrue(_java_runs(), msg="java+javac are required")
        java = _resolve_tool("java")
        assert java is not None
        proc = subprocess.run([java, "-version"], capture_output=True,
                              text=True, timeout=60)
        version = (proc.stderr or proc.stdout).strip().splitlines()[0]
        print("toolchain java: " + version[:200])
        self.assertIn("25", version, msg="expected JDK 25 series")
        self.assertTrue(CATCH_FRAME.is_file(), msg="missing CatchFrame.java")
        self.assertTrue(SYNC_OPT_CHECK.is_file(),
                        msg="missing CatchSyncWideInlineBudgetCheck.java")
        digest = hashlib.sha256(CATCH_FRAME.read_bytes()).hexdigest()
        self.assertRegex(digest, r"\A[0-9a-f]{64}\Z")
        print("catchframe sha256: " + digest)


class RegressionTests(unittest.TestCase):
    """Regression: the repair sites are present and general."""

    def test_shared_gate_present_and_shared(self) -> None:
        src = CATCH_FRAME.read_text()
        self.assertIn("static boolean canTakeDirectLeg(", src,
                      msg="shared gate missing")
        # Definition + three install-leg call sites.
        uses = src.count("canTakeDirectLeg(f, raised, tag, allowUserFfi)")
        self.assertEqual(uses, 3, msg=f"expected 3 shared-gate sites, saw {uses}")

    def test_wide_dispatch_outlined(self) -> None:
        src = CATCH_FRAME.read_text()
        self.assertIn("static int invokeWideDirectWorker(", src,
                      msg="outlined worker missing")
        self.assertIn("return invokeWideDirectWorker(f, fun,", src,
                      msg="entry no longer delegates to the worker")
        # The dispatch arms live exactly once (in the worker, not the entry).
        self.assertEqual(src.count("fun.invokeDirectW2R1(f, w0, w1, argument)"), 1,
                         msg="dispatch arms duplicated")

    def test_note_pair_present(self) -> None:
        src = CATCH_FRAME.read_text()
        self.assertIn("Note [Direct-leg gate and wide dispatch budget]", src)
        check_src = SYNC_OPT_CHECK.read_text()
        flat = re.sub(r"\s+", " ", check_src.replace("*", ""))
        self.assertIn("See Note [Direct-leg gate and wide dispatch budget]", flat)

    def test_lane_owns_only_catch_frame(self) -> None:
        if not _git_ok():
            self.skipTest("no .git present; skipping worktree-scope compare")
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", "jvm/rts/src/ghcjvm/rts"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, msg="git status failed")
        touched = [ln for ln in (proc.stdout or "").splitlines()
                   if ln.strip() and not ln.startswith("??")]
        java_touched = [ln for ln in touched if ln.strip().endswith(".java")]
        self.assertLessEqual(len(java_touched), 1, msg=f"touched: {touched}")
        for line in java_touched:
            self.assertTrue(line.strip().endswith("CatchFrame.java"),
                            msg=f"unexpected RTS edit: {line}")

    def test_frozen_and_siblings_unmodified(self) -> None:
        if not _git_ok():
            self.skipTest("no .git present; skipping worktree-scope compare")
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", "jvm/rts/src/ghcjvm/rts"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, msg="git status failed")
        touched = [ln for ln in (proc.stdout or "").splitlines()
                   if ln.strip() and not ln.startswith("??")]
        for line in touched:
            for frozen in FROZEN_FILES + UNTOUCHED_SIBLINGS:
                self.assertFalse(line.strip().endswith(frozen),
                                 msg=f"frozen/sibling file touched: {line}")

    def test_no_benchmark_special_casing(self) -> None:
        src = CATCH_FRAME.read_text()
        src = re.sub(r"/\*.*?\*/", "", src, flags=re.DOTALL)
        code = "\n".join(
            line.split("//")[0] for line in src.splitlines()).lower()
        for token in ("nofib", "criterion", "benchmark suite",
                      "exception-catch-unwind", "bracket_nev", "modifymvar_nev",
                      "microbenchmark", "sync-profile", "catch-sync",
                      "typed-transfer", "deep-sync", "sync-deep", "p0-ofn",
                      "catch-unwind-p0", "wide-inline-budget"):
            self.assertNotIn(token, code,
                             msg=f"benchmark-specific token: {token}")

    def test_no_new_flags(self) -> None:
        # A new runtime flag would be a new ghcjvm.* system-property read.
        # Documentation and identifier names (Note titles, helper names) are
        # not flags, so the pin scopes to getProperty/getBoolean literals.
        src = CATCH_FRAME.read_text()
        props = set(re.findall(r"getProperty\(\s*\"([^\"]+)\"", src))
        props |= set(re.findall(r"getBoolean\(\s*\"([^\"]+)\"", src))
        for prop in props:
            self.assertIn(prop, ("ghcjvm.fastRuntime", "ghcjvm.allowUserFfi"),
                          msg=f"new system property flag: {prop}")
        if FLAG_REGISTRY.is_file():
            registry = FLAG_REGISTRY.read_text()
            self.assertNotIn("direct-leg", registry.lower())
            self.assertNotIn("wide-dispatch", registry.lower())


class ProbeCache:
    """Build the committed check once; run every leg once per flag mode."""

    _tmpdirs: list = []
    _ready = False
    classes: Path | None = None
    grant: dict[str, subprocess.CompletedProcess] = {}
    plain: subprocess.CompletedProcess | None = None
    xint: subprocess.CompletedProcess | None = None

    @classmethod
    def ensure(cls, test: unittest.TestCase) -> None:
        if cls._ready:
            return
        assert _java_runs(), "java+javac are required"
        tmpdir = tempfile.TemporaryDirectory(prefix="perf-catch-unwind-sync-opt-")
        cls._tmpdirs.append(tmpdir)
        classes = _build_check(Path(tmpdir.name))
        cls.classes = classes
        legs: dict[str, list[str]] = {
            "all": [],
            "sizes": ["sizes"],
            "direct": ["direct"],
            "gate": ["gate"],
            "cancel": ["cancel"],
            "neg": ["neg"],
            "timing": ["timing"],
            "tower": ["tower"],
        }
        for key, leg in legs.items():
            proc = _run(classes, leg)
            assert proc.returncode == 0, (f"probe {key} failed:\n"
                                         + (proc.stdout or "")[-2000:]
                                         + (proc.stderr or "")[-1000:])
            cls.grant[key] = proc
        plain = _run_plain(classes, [])
        assert plain.returncode == 0, ("plain-flags probe failed:\n"
                                      + (plain.stdout or "")[-2000:]
                                      + (plain.stderr or "")[-1000:])
        cls.plain = plain
        xint = _run_xint(classes, [])
        assert xint.returncode == 0, ("xint probe failed:\n"
                                     + (xint.stdout or "")[-2000:]
                                     + (xint.stderr or "")[-1000:])
        cls.xint = xint
        cls._ready = True


class PositiveTests(unittest.TestCase):
    """Positive (+): budgets, direct installs, gate matrix, cancel, tower."""

    @classmethod
    def setUpClass(cls) -> None:
        ProbeCache.ensure(cls)

    def test_sizes_leg_green(self) -> None:
        proc = ProbeCache.grant["sizes"]
        self.assertIn("catch-sync-wide-inline-budget", proc.stdout or "")
        self.assertNotIn("FAIL", proc.stdout or "")
        vals = _metrics(proc.stdout or "")
        worst = vals.get("max-hot-bytes", 0.0)
        self.assertGreater(worst, 0.0, msg="missing max-hot-bytes")
        self.assertLessEqual(worst, 325.0, msg=f"hot method over budget: {worst}")
        print(f"sizes: every hot fast-path method <= 325 B (worst {worst:.0f})")

    def test_direct_installs_both_modes(self) -> None:
        for name, proc in (("grant", ProbeCache.grant["direct"]),
                           ("plain", ProbeCache.plain)):
            assert proc is not None
            self.assertIn("catch-sync-wide-inline-budget", proc.stdout or "")
            self.assertNotIn("FAIL", proc.stdout or "")
        print("direct: (1,1)/(0,1)/N1 install Pap-free with and without the grant")

    def test_gate_matrix_green(self) -> None:
        proc = ProbeCache.grant["gate"]
        self.assertIn("catch-sync-wide-inline-budget", proc.stdout or "")
        self.assertNotIn("FAIL", proc.stdout or "")
        print("gate: shared predicate matches the historical order, declines pure")

    def test_cancel_armed_install(self) -> None:
        proc = ProbeCache.grant["cancel"]
        self.assertIn("catch-sync-wide-inline-budget", proc.stdout or "")
        self.assertNotIn("FAIL", proc.stdout or "")
        print("cancel: armed async declines the direct leg, Pap-free install lands")

    def test_tower_balance(self) -> None:
        proc = ProbeCache.grant["tower"]
        vals = _metrics(proc.stdout or "")
        self.assertIn("catch-sync-wide-inline-budget", proc.stdout or "")
        self.assertNotIn("FAIL", proc.stdout or "")
        self.assertEqual(vals.get("wide-tower-levels-installed", 0.0), 80.0,
                         msg="tower installed count wrong")
        print("tower: 80/80 levels install with a balanced stack, zero Pap")

    def test_timing_reported(self) -> None:
        proc = ProbeCache.grant["timing"]
        vals = _metrics(proc.stdout or "")
        self.assertIn("catch-sync-wide-inline-budget", proc.stdout or "")
        self.assertNotIn("FAIL", proc.stdout or "")
        ns = vals.get("wide-single-ns-per-op", 0.0)
        self.assertGreater(ns, 0.0, msg="non-positive timing")
        self.assertLess(ns, 100000.0, msg="timing out of sanity bounds")
        print(f"timing: wide single-install at {ns:.1f} ns/op")

    def test_plain_and_xint_suites_green(self) -> None:
        assert ProbeCache.plain is not None
        assert ProbeCache.xint is not None
        for name, proc in (("plain", ProbeCache.plain), ("xint", ProbeCache.xint)):
            self.assertIn("catch-sync-wide-inline-budget", proc.stdout or "",
                          msg=f"{name} suite missing tally")
            self.assertNotIn("FAIL", proc.stdout or "", msg=f"{name} suite FAILED")
        print("modes: full suite green with default flags and under -Xint")


class NegativeTests(unittest.TestCase):
    """Negative (-): fail-closed declines and CLI misuse refusal."""

    @classmethod
    def setUpClass(cls) -> None:
        ProbeCache.ensure(cls)

    def test_neg_leg_green(self) -> None:
        proc = ProbeCache.grant["neg"]
        self.assertIn("catch-sync-wide-inline-budget", proc.stdout or "")
        self.assertNotIn("FAIL", proc.stdout or "")
        print("neg: corrupt shapes decline with zero fiber mutation")

    def test_probe_rejects_misuse(self) -> None:
        assert ProbeCache.classes is not None
        for argv in (["bogus"], ["sizes", "extra"], ["direct", "extra"],
                     ["gate", "extra"], ["cancel", "extra"], ["neg", "extra"],
                     ["timing", "extra"], ["tower", "extra"]):
            proc = _run(ProbeCache.classes, argv)
            self.assertNotEqual(proc.returncode, 0,
                                msg=f"probe accepted {argv}")


if __name__ == "__main__":
    unittest.main()
