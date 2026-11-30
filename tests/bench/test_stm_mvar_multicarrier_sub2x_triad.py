# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Wave 45 multi-carrier STM fused-publish slice.

Context: the multi-carrier locked ``StmTxn`` commit path (``stm-contended-bank``)
validated every read set under the ordered commit locks and then RE-READ every
written TVar's version inside ``TVar.applyWriteLocked`` — a dead acquire re-read
plus a dead abort branch per written TVar per commit (no writer can interleave:
every version/value mutation holds the same commit lock, and the lock-free
single-carrier lane cannot run concurrently with a locked multi-carrier commit).
``TVar.publishWriteLocked`` publishes the already-validated write with the exact
publication / watcher-drain / trace discipline and no re-check; all five locked
commit sites (``finishInline2Locked``, ``finishInlineGeneral`` NO_TRACE loop,
``applyWritesTracedLocked``, ``commitUnderLocksFlat``, ``commitUnderLocks``)
publish through it. ``applyWriteLocked`` keeps its exact contract for the
single-capability lock-acquisition fallback and direct white-box test use.

+ / - / regression:
  * regression: the fused method exists with check-free publication, every
    locked commit site calls it (and no locked commit site calls the checked
    write), and the new StmFusedPublishCheck drives the production paths.
    Fails before the fusion (method/calls absent).
  * positive (+): behavioral equivalence across inline sizes (1/2/3/8),
    overflow (9), traced notes, watcher-drain wake delivery, multi-threaded
    bank conservation; retained STM/MVar/Wave29AX/Wave10 checks stay green;
    Wave29AX bytecode budgets stay green; the Wave 45 prose references no
    benchmark (INV-QUAL-006).
  * negative (-): stale-version commits still abort at validation with zero
    partial publish (traced and untraced), empty-read retry still aborts,
    park/cancel leaves no watcher residue; Wave34AJ keeps exactly its 4 known
    pre-existing Pap/CSD failures (no new breakage from this slice).
"""
from __future__ import annotations

import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
REPO = ROOT
RT = REPO / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
TVAR = RT / "TVar.java"
STMTXN = RT / "StmTxn.java"
CHECK = REPO / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "StmFusedPublishCheck.java"

# Pre-existing Wave34AJ Pap/CSD direct-entry failures on master, unrelated to
# this STM/MVar slice (Linker/Pap upgrade legs owned elsewhere). The triad pins
# the exact failing LEG NAMES (detail text after the name can vary run to run)
# so any NEW failing leg breaks the gate.
KNOWN_W34AJ_FAILURES = frozenset({
    "w34aj-premat-upgrade",
    "w34aj-arity1-exact",
    "w34aj-arity2-exact",
    "w34aj-arity3-exact",
})


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _method_body(src: str, signature: str) -> str:
    """Body of the first method starting with `signature` (2-space indent)."""
    start = src.index(signature)
    brace = src.index("{", start)
    # Body ends at the first "\n  }" closing the 2-space-indented method.
    end = src.index("\n  }", brace)
    return src[brace:end]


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


class FusedPublishRegression(unittest.TestCase):
    """The fusion is present and every locked commit site uses it."""

    def test_publish_method_exists_with_check_free_publication(self):
        src = _read(TVAR)
        self.assertIn("void publishWriteLocked(", src, "fused publish method absent")
        body = _method_body(src, "void publishWriteLocked(long expectedVersion")
        self.assertIn("VALUE.setRelease(this, newValue);", body)
        self.assertIn("VERSION.setRelease(this, expectedVersion + 1);", body)
        # The point of the fusion: no version re-read, no abort branch.
        self.assertNotIn("getAcquire", body, "fused publish must not re-read the version")
        self.assertNotIn("return false", body)
        self.assertNotIn("return true", body)

    def test_checked_write_kept_for_fallback_and_tests(self):
        src = _read(TVAR)
        body = _method_body(src, "boolean applyWriteLocked(long expectedVersion")
        self.assertIn("VERSION.getAcquire(this)", body,
                      "applyWriteLocked lost its version check")
        self.assertIn("publishWriteLocked(expectedVersion, newValue, deferred);", body,
                      "checked write must share the fused publication body")

    def test_all_locked_commit_sites_publish_fused(self):
        src = _read(STMTXN)
        self.assertEqual(src.count("publishWriteLocked("), 6,
                         "expected 2 (finishInline2Locked) + 1 (general) + 1 (traced)"
                         " + 1 (flat) + 1 (general overflow)")
        # No locked commit site may call the checked write anymore.
        self.assertNotIn(".applyWriteLocked(", src,
                        "a locked commit path still pays the dead re-check")
        self.assertNotIn("TRACED_ABORTED", src, "dead abort sentinel retained")

    def test_fused_check_runs_green(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.StmFusedPublishCheck")
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
        self.assertIn("stm-fused-publish-cases", proc.stdout)


class FusedPublishPositive(unittest.TestCase):
    """Valid inputs keep working: equivalence, retained checks, budgets."""

    def test_fused_check_positive_legs(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.StmFusedPublishCheck")
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok fused: 2tvar 500 transfers commit",
                    "ok fused: 2tvar conservation",
                    "ok fused: 1tvar commits",
                    "ok fused: 3tvar commits",
                    "ok fused: 8tvar commits",
                    "ok fused: 9tvar overflow commits",
                    "ok fused: 9tvar overflow visible",
                    "ok fused: traced 2tvar commits",
                    "ok fused: traced commit notes",
                    "ok fused: retry parks",
                    "ok fused: waking commit commits",
                    "ok fused: canonical edge awoke",
                    "ok fused: woken value visible",
                    "ok fused: 4-thread bank joins",
                    "ok fused: 4-thread bank conserves"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing + leg {leg}")

    def test_retained_stm_mvar_checks_stay_green(self):
        _ensure_built()
        for check in ("ghcjvm.rts.StmCheck",
                      "ghcjvm.rts.StmMultiTVarRetryCheck",
                      "ghcjvm.rts.StmOrElseResumeCheck",
                      "ghcjvm.rts.StmOrElseRetryLitmusCheck",
                      "ghcjvm.rts.StmRetryCancelRaceCheck",
                      "ghcjvm.rts.StmWakeGenerationCheck",
                      "ghcjvm.rts.StmChildLogCheck",
                      "ghcjvm.rts.MVarMissEntryCheck",
                      "ghcjvm.rts.MVarPutRegisterCheck",
                      "ghcjvm.rts.P2MVarThreadRingCheck",
                      "ghcjvm.rts.Wave7StmMVarPerfCheck",
                      "ghcjvm.rts.Wave10MVarFastPathCheck",
                      "ghcjvm.rts.Wave40MVarStmFastPathCheck",
                      "ghcjvm.rts.Wave41MVarStmLitmusCheck",
                      "ghcjvm.rts.Wave42MVarStmFastPathCheck"):
            with self.subTest(check=check):
                proc = _java_run(check)
                self.assertEqual(proc.returncode, 0,
                                 f"{check} stdout={proc.stdout[-1500:]}\nstderr={proc.stderr[-1500:]}")

    def test_wave29ax_stays_green_with_budgets(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.Wave29AXConcurrencyAndCancelSub2xCheck")
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
        # Slot 1 single-lock adds the postToOwnerLocked budget pin, moving
        # the Wave29AX case count 188 -> 189 (all cases still green).
        self.assertIn("wave29ax-concurrency-and-cancel-sub2x-cases 189", proc.stdout)
        self.assertNotIn("FAIL", proc.stdout)

    def test_no_benchmark_specific_prose_in_fusion(self):
        # INV-QUAL-006: the new optimization must not name benchmarks. The
        # files already mention benchmark shapes in pre-existing prose, so
        # pin the exact count: this slice must add zero new name lines.
        tokens = ("pingpong", "thread-ring", "thread_ring", "contended-bank",
                  "stm-contended", "mvar-pingpong")
        for path in (TVAR, STMTXN):
            current = [l for l in _read(path).splitlines()
                       if any(t in l for t in tokens)]
            old = subprocess.run(
                ["git", "show", f"HEAD:{path.relative_to(REPO).as_posix()}"],
                cwd=str(REPO), capture_output=True, text=True,
                check=True, timeout=60).stdout.splitlines()
            old_hits = [l for l in old if any(t in l for t in tokens)]
            self.assertEqual(current, old_hits,
                             f"{path.name}: Wave 45 must add no benchmark-name lines")


class FusedPublishNegative(unittest.TestCase):
    """Refusals and races fail closed: stale aborts, no partial publish."""

    def test_fused_check_negative_legs(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.StmFusedPublishCheck")
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok fused: stale 2tvar aborts",
                    "ok fused: no partial publish",
                    "ok fused: empty retry aborts",
                    "ok fused: traced stale aborts",
                    "ok fused: traced abort noted",
                    "ok fused: traced stale published nothing",
                    "ok fused: 2tvar retry parks",
                    "ok fused: cancel releases park",
                    "ok fused: cancel drained watchers",
                    "ok fused: re-park after cancel"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing - leg {leg}")

    def test_wave34aj_keeps_exactly_known_failures(self):
        # Unrelated Pap/CSD legs: this slice must introduce no NEW failure.
        _ensure_built()
        proc = _java_run("ghcjvm.rts.Wave34AJCsdProxyUnwrapCheck")
        names = set()
        for line in proc.stdout.splitlines():
            if line.startswith("FAIL "):
                parts = line.split(":", 1)
                names.add(parts[0].split(" ", 1)[1] if len(parts) > 1 else line)
        self.assertIn("80 passed, 4 failed", proc.stdout, proc.stdout[-1500:])
        self.assertEqual(names, KNOWN_W34AJ_FAILURES,
                        f"Wave34AJ failure set changed: {sorted(names)}")


if __name__ == "__main__":
    unittest.main()
