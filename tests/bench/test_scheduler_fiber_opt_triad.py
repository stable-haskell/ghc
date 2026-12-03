# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the scheduler-fiber hot-path slice.

Context: JFR on the ``stm-contended-bank`` / ``mvar-pingpong`` /
``thread-ring`` shapes attributes ~4.65% each to ``Scheduler.isFastRuntime``
(re-reading two ``System.getProperty`` tables per probe, several probes per
dispatch turn), ``Scheduler.finishDoneAndChain``, ``Fiber.saveAndUnmount``
(unconditional overflow-bank call plus an unconditional fill of the mounted
prefix on every unmount), ``Fiber.pollBits``, and ~3.39% to
``Fiber.clearRefs`` on the exception-catch-unwind path.

The slice samples the fast-runtime profile once per dispatch turn
(``fastRuntimeAtInit || isFastRuntime()`` threaded as a local through the
revert/release arms), drops the pre-lock async legs of the fused DONE hint
(the in-lock re-verification subsumes them provably), skips the outlined
overflow-bank call on the common at-most-two live extent, scrubs the mounted
prefix with guarded stores (post-state identical to the fill), and probes
the cheap plain-field legs of ``hasQueuedAsync`` before the pending-deque
call. See Note [Scheduler Fast-Runtime Single Probe] in ``Scheduler.java``
and Note [Unmount Guarded Scrub] in ``Fiber.java``.

+ / - / regression:
  * regression: the single-probe shape (construction-sampled flag gating
    every hot probe, one local per DONE turn) and the guarded unmount scrub
    exist in the working tree and are absent pre-change (verified against
    ``git show HEAD:``); the new SchedFiberHotPathOptCheck runs green.
    Fails before the slice (markers/properties absent).
  * positive (+): unmount round-trips (0/1/2/overflow live refs), every
    poll-word leg, MVar handoff to DONE, batch DONE chaining in both
    profiles; retained scheduler/MVar/STM checks
    (SchedCheck, AsyncCheck, OwnershipCheck (drives the MVarCheck
    harnesses), ThrowToDeliveryCheck, Slot2MVarDispatchTrimCheck,
    Wave42HotPathC2BudgetCheck) stay green; the slice adds zero
    benchmark-name lines (INV-QUAL-006).
  * negative (-): standalone/double unmount no-ops, DONE with queued async
    takes the exact slow death drain (RELEASED, queue empty, no strand),
    live fibers are never carrier-recycled, throwing entries fault to DONE
    with the message recorded; audit_flag_sprawl stays clean.
"""
from __future__ import annotations

import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
REPO = ROOT
SCHED = REPO / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Scheduler.java"
FIBER = REPO / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Fiber.java"
CHECK = REPO / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "SchedFiberHotPathOptCheck.java"

# One pickaxe marker per lane file: each marker is introduced by the lane
# commit in its own file, so the oldest-first parent lookup lands on the
# pre-change tree both before (empty pickaxe -> HEAD fallback) and after
# the lane commits.
_PATH_MARKERS = {
    "Scheduler.java": "Scheduler Fast-Runtime Single Probe",
    "Fiber.java": "Unmount Guarded Scrub",
}


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _resolve_parent_rev(path: Path) -> str:
    """Parent of the commit that introduced the lane's Note marker.

    Uses ``git log --reverse --format=%P -S <marker>`` (oldest-first,
    full parent hashes, never bare ``HEAD:`` once committed) and falls
    back to ``HEAD`` when the marker is still uncommitted. One marker
    per file: the scheduler marker lives in ``Scheduler.java`` while
    ``Fiber.java`` carries the unmount-scrub marker, so a single
    path-scoped pickaxe goes empty for ``Fiber.java`` and its ``HEAD``
    fallback turns post-change once committed.
    """
    marker = _PATH_MARKERS.get(path.name, "Scheduler Fast-Runtime Single Probe")
    proc = subprocess.run(
        ["git", "log", "--reverse", "--format=%P", "-S", marker, "--",
         path.relative_to(REPO).as_posix()],
        cwd=str(REPO), capture_output=True, text=True, timeout=60,
    )
    if proc.returncode != 0:
        return "HEAD"
    parents = proc.stdout.strip().split()
    if not parents:
        return "HEAD"
    first_parent = parents[0].split()[0] if parents[0] else ""
    if not first_parent:
        return "HEAD"
    verify = subprocess.run(
        ["git", "cat-file", "-e", f"{first_parent}:{path.relative_to(REPO).as_posix()}"],
        cwd=str(REPO), capture_output=True, timeout=60,
    )
    return first_parent if verify.returncode == 0 else "HEAD"


def _head_source(path: Path, rev: str) -> str:
    """Committed (pre-change) bytes of a tracked file for fail-first proof."""
    proc = subprocess.run(
        ["git", "show", f"{rev}:{path.relative_to(REPO).as_posix()}"],
        cwd=str(REPO), capture_output=True, text=True, check=True, timeout=60,
    )
    return proc.stdout


_BUILT = False


def _ensure_built() -> None:
    """Build rts-test once per triad run (fulljavac is minutes, not seconds)."""
    global _BUILT
    if _BUILT:
        return
    build = REPO / "scripts" / "jvm_module_build_fast.py"
    subprocess.run(
        [sys.executable, str(build), "rts-test"],
        cwd=str(REPO),
        check=True,
        capture_output=True,
        text=True,
        timeout=600,
    )
    _BUILT = True


def _java_run(check: str, extra_flags: list[str] | None = None) -> subprocess.CompletedProcess[str]:
    build_root = REPO / ".build"
    cp = (
        str(build_root / "jvm" / "rts")
        + ":"
        + str(build_root / "jvm" / "compiler")
        + ":"
        + str(build_root / "jvm" / "rts-test")
    )
    return subprocess.run(
        ["java", "--enable-native-access=ALL-UNNAMED", "-Xverify:all", *(extra_flags or []),
         "-Xmx1g", "-XX:ActiveProcessorCount=4", "-cp", cp, check],
        cwd=str(REPO),
        capture_output=True,
        text=True,
        timeout=300,
    )


class SingleProbeRegression(unittest.TestCase):
    """The single-probe shape and guarded scrub exist; absent pre-change."""

    def test_note_anchors_present(self):
        self.assertIn("Note [Scheduler Fast-Runtime Single Probe]", _read(SCHED))
        self.assertIn("Note [Unmount Guarded Scrub]", _read(FIBER))
        self.assertIn("See Note [Scheduler Fast-Runtime Single Probe]", _read(SCHED))
        self.assertIn("See Note [Unmount Guarded Scrub]", _read(FIBER))

    def test_single_probe_shape(self):
        src = _read(SCHED)
        # Construction-sampled flag gates the hot probes.
        self.assertGreater(src.count("fastRuntimeAtInit || isFastRuntime()"), 5,
                           "hot gates must short-circuit through the sampled flag")
        # One local per DONE turn, shared by the revert/release arms.
        self.assertIn("boolean fastRt = fastRuntimeAtInit || isFastRuntime();", src)
        # Fast leg first in the static OR (one probe instead of two when set).
        body = src[src.index("static boolean isFastRuntime()"):]
        body = body[:body.index("}", body.index("{") + 1) + 1]
        self.assertLess(body.index("isFastRuntimeCached()"), body.index("isAllowUserFfi()"))

    def test_fused_hint_keeps_inbox_weak_only(self):
        src = _read(SCHED)
        start = src.index("boolean fused = !c.inboxPending")
        end = src.index(";", start)
        hint = src[start:end]
        self.assertIn("!Weak.isPendingPass()", hint)
        self.assertNotIn("deferredAsync", hint)
        self.assertNotIn("hasPendingAsync", hint)

    def test_guarded_scrub_shape(self):
        src = _read(FIBER)
        # The warm unmount pays exactly one outlined call (no inline fill):
        # the overflow banks plus the guarded prefix scrub live in the cold
        # helper, keeping saveAndUnmount under its C2 inline budget.
        self.assertIn("saveUnmountOverflowBanks(wLane, rLane, liveWords, liveRefs);", src)
        helper = src[src.index("private void saveUnmountOverflowBanks("):]
        helper = helper[:helper.index("\n  }\n") + len("\n  }\n")]
        self.assertIn("if (liveWords > 2) {", helper)
        self.assertIn("if (liveRefs > 2) {", helper)
        self.assertIn("if (rLane[0] != null) {", helper)
        self.assertIn("int n = Math.min(liveRefs, rLane.length);", helper)
        self.assertIn("Arrays.fill(rLane, 2, n, null);", helper)

    def test_absent_pre_change(self):
        for path in (SCHED, FIBER):
            rev = _resolve_parent_rev(path)
            old = _head_source(path, rev)
            for token in ("Scheduler Fast-Runtime Single Probe",
                          "See Note [Scheduler Fast-Runtime Single Probe]",
                          "Unmount Guarded Scrub",
                          "if (rLane[0] != null) {",
                          "int n = Math.min(liveRefs, rLane.length);"):
                self.assertNotIn(token, old, f"{token} already present pre-change")
        # The behavioral check itself is new in this slice: it cannot exist
        # pre-change, so pin its presence in the working tree instead.
        self.assertTrue(CHECK.is_file(), "SchedFiberHotPathOptCheck.java absent")
        self.assertIn("sched-fiber-opt-cases ok", _read(CHECK))

    def test_check_runs_green(self):
        _ensure_built()
        # Both profiles: pure (default gates) and fast (packaged gates, the
        # JFR-observed shape with the fused DONE chain).
        for flags in ([], ["-Dghcjvm.fastRuntime=true"]):
            with self.subTest(flags=flags):
                proc = _java_run("ghcjvm.rts.SchedFiberHotPathOptCheck", flags)
                self.assertEqual(proc.returncode, 0,
                                 f"flags={flags} stdout={proc.stdout[-2000:]}"
                                 f"\nstderr={proc.stderr[-2000:]}")
                self.assertIn("sched-fiber-opt-cases ok", proc.stdout)
                self.assertNotIn("FAIL", proc.stdout)


class HotPathPositive(unittest.TestCase):
    """Valid inputs keep working: round-trips, legs, handoff, chaining."""

    def test_check_positive_legs(self):
        _ensure_built()
        common = ("ok sched-fiber-opt:budget-unmount",
                  "ok sched-fiber-opt:prefix-null-zero",
                  "ok sched-fiber-opt:prefix-null-one",
                  "ok sched-fiber-opt:prefix-null-two",
                  "ok sched-fiber-opt:prefix-null-overflow",
                  "ok sched-fiber-opt:restored-zero",
                  "ok sched-fiber-opt:restored-one",
                  "ok sched-fiber-opt:restored-two",
                  "ok sched-fiber-opt:restored-overflow",
                  "ok sched-fiber-opt:overflow-cleared-overflow",
                  "ok sched-fiber-opt:standalone-noop",
                  "ok sched-fiber-opt:double-unmount-noop",
                  "ok sched-fiber-opt:unmounted-zero",
                  "ok sched-fiber-opt:unmounted-one",
                  "ok sched-fiber-opt:unmounted-two",
                  "ok sched-fiber-opt:unmounted-overflow",
                  "ok sched-fiber-opt:park0-one",
                  "ok sched-fiber-opt:park0-two",
                  "ok sched-fiber-opt:park0-overflow",
                  "ok sched-fiber-opt:park1-two",
                  "ok sched-fiber-opt:park1-overflow",
                  "ok sched-fiber-opt:overflow-overflow",
                  "ok sched-fiber-opt:no-overflow-zero",
                  "ok sched-fiber-opt:no-overflow-one",
                  "ok sched-fiber-opt:no-overflow-two",
                  "ok sched-fiber-opt:poll-clean",
                  "ok sched-fiber-opt:poll-delivering",
                  "ok sched-fiber-opt:poll-limit",
                  "ok sched-fiber-opt:poll-skip",
                  "ok sched-fiber-opt:poll-queued-deque",
                  "ok sched-fiber-opt:poll-queued-deferred",
                  "ok sched-fiber-opt:poll-queued-slot",
                  "ok sched-fiber-opt:poll-debug",
                  "ok sched-fiber-opt:poll-drained",
                  "ok sched-fiber-opt:mvar-park",
                  "ok sched-fiber-opt:mvar-put",
                  "ok sched-fiber-opt:mvar-woken",
                  "ok sched-fiber-opt:mvar-quiet",
                  "ok sched-fiber-opt:mvar-done",
                  "ok sched-fiber-opt:drain-done",
                  "ok sched-fiber-opt:drain-released")
        # Pure profile: single-step fallback chains one fiber.
        proc = _java_run("ghcjvm.rts.SchedFiberHotPathOptCheck")
        self.assertEqual(proc.returncode, 0)
        for leg in common + ("ok sched-fiber-opt:batch-fallback",
                             "ok sched-fiber-opt:batch-fallback-one"):
            with self.subTest(mode="pure", leg=leg):
                self.assertIn(leg, proc.stdout, f"missing + leg {leg}")
        # Fast profile: the fused DONE chain links both fibers in one batch.
        fast = _java_run("ghcjvm.rts.SchedFiberHotPathOptCheck",
                         ["-Dghcjvm.fastRuntime=true"])
        self.assertEqual(fast.returncode, 0)
        for leg in common + ("ok sched-fiber-opt:batch-ran",
                             "ok sched-fiber-opt:batch-done"):
            with self.subTest(mode="fast", leg=leg):
                self.assertIn(leg, fast.stdout, f"missing + leg {leg}")

    def test_retained_sched_checks_stay_green(self):
        _ensure_built()
        for check in ("ghcjvm.rts.SchedCheck",
                      "ghcjvm.rts.AsyncCheck",
                      "ghcjvm.rts.OwnershipCheck",
                      "ghcjvm.rts.ThrowToDeliveryCheck",
                      "ghcjvm.rts.Slot2MVarDispatchTrimCheck",
                      "ghcjvm.rts.Wave42HotPathC2BudgetCheck"):
            with self.subTest(check=check):
                proc = _java_run(check)
                self.assertEqual(proc.returncode, 0,
                                 f"{check} stdout={proc.stdout[-1500:]}\nstderr={proc.stderr[-1500:]}")
                self.assertNotIn("FAIL", proc.stdout)

    def test_no_benchmark_specific_prose_in_slice(self):
        # INV-QUAL-006: the new optimization must not name benchmarks. One
        # pre-existing benchmark-adjacent line lives in Fiber.java; pin the
        # exact count so this slice adds zero new name lines.
        tokens = ("pingpong", "thread-ring", "thread_ring", "contended-bank",
                  "stm-contended", "mvar-pingpong")
        for path in (SCHED, FIBER):
            rev = _resolve_parent_rev(path)
            old = [line for line in _head_source(path, rev).splitlines()
                   if any(t in line for t in tokens)]
            current = [line for line in _read(path).splitlines()
                       if any(t in line for t in tokens)]
            self.assertEqual(current, old,
                             f"{path.name} must add no benchmark-name lines")


class HotPathNegative(unittest.TestCase):
    """Refusals and races fail closed: drains, declines, recorded faults."""

    def test_check_negative_legs(self):
        _ensure_built()
        legs = ("ok sched-fiber-opt:standalone-noop",
                "ok sched-fiber-opt:double-unmount-noop",
                "ok sched-fiber-opt:drain-stepped",
                "ok sched-fiber-opt:drain-done",
                "ok sched-fiber-opt:drain-released",
                "ok sched-fiber-opt:drain-empty",
                "ok sched-fiber-opt:recycle-not-quiescent",
                "ok sched-fiber-opt:recycle-declined",
                "ok sched-fiber-opt:fault-stepped",
                "ok sched-fiber-opt:fault-done",
                "ok sched-fiber-opt:fault-recorded")
        # Both profiles: the slow death drain, recycle decline, and fault
        # recording are profile-independent (fast mode additionally covers
        # the fused DONE slow-fallback and the batch fault arm).
        for flags in ([], ["-Dghcjvm.fastRuntime=true"]):
            proc = _java_run("ghcjvm.rts.SchedFiberHotPathOptCheck", flags)
            self.assertEqual(proc.returncode, 0, f"flags={flags}")
            for leg in legs:
                with self.subTest(flags=flags, leg=leg):
                    self.assertIn(leg, proc.stdout, f"missing - leg {leg}")

    def test_flag_sprawl_stays_clean(self):
        # Scoped flag-sprawl verdict for this slice. The full
        # ``audit_flag_sprawl.py --check`` needs the whole tree plus
        # ``docs/reports/flag-sprawl-registry.json``, neither of which is
        # fully present in a sparse lane worktree; instead this reuses the
        # audit's own property-name patterns on exactly the two touched
        # files: every property read must already be registered at HEAD,
        # and the diff must introduce zero new property names (this slice
        # reorders and short-circuits the two pre-existing reads,
        # ``ghcjvm.allowUserFfi`` and ``ghcjvm.fastRuntime``, only).
        import importlib.util
        import json
        spec = importlib.util.spec_from_file_location(
            "audit_flag_sprawl", str(REPO / "scripts" / "audit_flag_sprawl.py"))
        mod = importlib.util.module_from_spec(spec)
        sys.modules["audit_flag_sprawl"] = mod
        spec.loader.exec_module(mod)
        reg_proc = subprocess.run(
            ["git", "show", "HEAD:docs/reports/flag-sprawl-registry.json"],
            cwd=str(REPO), capture_output=True, text=True, check=True, timeout=60)
        registered = {(e["kind"], e["name"]) for e in json.loads(reg_proc.stdout)["flags"]}

        def prop_names(text: str) -> set[str]:
            names: set[str] = set()
            for line in text.splitlines():
                for m in mod.SYSPROP_PARSE_RE.finditer(line):
                    if mod._is_property_name(m.group("name")):
                        names.add(m.group("name"))
                line_wo = mod.SYSPROP_PARSE_RE.sub("", line)
                for m in mod.SYSPROP_CALL_RE.finditer(line_wo):
                    if mod._is_property_name(m.group("name")):
                        names.add(m.group("name"))
            return names

        rels = ("jvm/rts/src/ghcjvm/rts/Scheduler.java",
                "jvm/rts/src/ghcjvm/rts/Fiber.java")
        for rel in rels:
            live = prop_names((REPO / rel).read_text(encoding="utf-8"))
            for name in live:
                with self.subTest(file=rel, name=name):
                    self.assertIn(("sysprop", name), registered,
                                  f"unregistered property read: {name}")
            old = subprocess.run(["git", "show", f"HEAD:{rel}"],
                                 cwd=str(REPO), capture_output=True, text=True,
                                 check=True, timeout=60).stdout
            diff = subprocess.run(["git", "diff", "HEAD", "--", rel],
                                  cwd=str(REPO), capture_output=True, text=True,
                                  check=True, timeout=60).stdout
            added = prop_names("\n".join(
                line[1:] for line in diff.splitlines() if line.startswith("+")))
            self.assertLessEqual(added, prop_names(old),
                                 f"{rel} diff introduces new property names: "
                                 f"{added - prop_names(old)}")


if __name__ == "__main__":
    unittest.main()
