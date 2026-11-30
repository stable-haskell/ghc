# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for slot11 (Wave12SlimConCheck side-table expiry flake).

Strict-gate incident (job-0044, darwin-5): the RTS gate hit 411/412 with
the ONLY failure ``ghcjvm.rts.Wave12SlimConCheck`` reporting
``wave12-slim-con-cases 57 | failed: [slim.expiry-base, slim.expiry-grew,
slim.expiry-swept]`` -- all copy/char/compact-scalar legs green.

Root cause (verified by local reproduction at both ``-Xmx1g`` and
``-Xmx256m`` with the exact job-0044 signature ``static=2 owner=1`` /
``static=20001 owner=20001`` / ``static=1/2 owner=1/1``): the pre-baseline
settle in ``sideTableExpiryPin`` ran three ``System.gc()`` rounds with
zero ``Thread.sleep`` and no settle detection, while HotSpot's
``ReferenceHandler`` enqueues cleared ``WeakReference``\\ s asynchronously
AFTER ``System.gc()`` returns. The dead ``GUEST_STATICS`` entry left by
``sideTablePin`` (its marked ``a`` dies when that frame returns) was still
queued at baseline time, so ``staticBase`` read 2 (``slim.expiry-base``
fails); the 20k growth loop's write-side ``expungeStatics()`` then swept
it mid-loop, so the map held 20001 instead of ``staticBase + 20_000``
(``slim.expiry-grew`` fails); and the final settle landed on the true 1,
not the stale base of 2 (``slim.expiry-swept`` fails). All three legs fail
together from the single stale entry; the owner table is the healthy
witness (``owner=1``, ``owner=1/1`` throughout).

Fix (test-only, ``Wave12SlimConCheck.sideTableExpiryPin``): the
pre-baseline settle is now a bounded ``System.gc()`` + 50 ms sleep poll
(up to 20 rounds, re-touching the live entry every round to trigger the
write-side expunge) that breaks early once both tables read exactly 1.
The ``staticBase == 1 && ownerBase == 1``, ``+ 20_000`` growth, and
``settled`` assertions are byte-for-byte the old contract (INV-TEST-003:
never weakened). ``Con`` itself is untouched: the stale entry IS
collected and expunged (final ``static=1``), so there is no RTS side-table
leak -- only the asynchronous enqueue needed a deterministic settle.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the zero-sleep settle shape fails here -- the source pin
  requires ``Thread.sleep`` inside the pre-baseline settle and the exact
  ``== 1`` / ``+ 20_000`` / ``settled`` assertions intact, and the live
  ``Wave12SlimConCheck`` run is green end to end.
* positive (+): valid general behavior passes end to end -- 15
  consecutive ``-Xmx1g`` runs plus 5 consecutive ``-Xmx256m`` runs with
  every ``slim.expiry-*`` leg green and the live entry retained.
* negative (-): invalid states refuse deterministically -- shared
  ``INTLIKE``/``CHARLIKE`` boxes stay out of both side tables
  (``shared-static-pristine``, ``shared-owner-pristine``), near-miss and
  neutral carriers stay unflagged, and the live entry is never swept
  (``expiry-live-static``, ``expiry-live-owner``).
"""

from __future__ import annotations

import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/Wave12SlimConCheck.java"
CON = ROOT / "jvm/rts/src/ghcjvm/rts/Con.java"
RTS_SRC = ROOT / "jvm/rts/src"

# Consecutive-run depth for the positive stress legs.
STRESS_RUNS_1G = 15
STRESS_RUNS_256M = 5

COMPACT_HEADERS = ("-XX:+UseCompactObjectHeaders",)

# Every expiry leg must print ok on every stress run.
EXPIRY_OK_MARKERS = (
    "ok slim.expiry-base",
    "ok slim.expiry-grew",
    "ok slim.expiry-swept",
    "ok slim.expiry-live-static",
    "ok slim.expiry-live-owner",
)

# Shared boxes must never be tainted by the side tables (negative legs).
NEGATIVE_SHARED_MARKERS = (
    "ok slim.shared-known",
    "ok slim.shared-near-miss",
    "ok slim.shared-neutral",
    "ok slim.shared-static-pristine",
    "ok slim.shared-owner-pristine",
)

# INV-TEST-003: these exact assertions must survive (never weakened).
INVARIANT_PINS = (
    "staticBase == 1 && ownerBase == 1",
    "staticBase + 20_000",
    "ownerBase + 20_000",
    "settled",
)

FULL_TALLY = "wave12-slim-con-cases 60"


def _java_runs() -> bool:
    java = shutil.which("java")
    javac = shutil.which("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _build(tmp: Path) -> Path:
    """Strict-javac the check against the RTS sources."""
    classes = tmp / "classes"
    classes.mkdir()
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(RTS_SRC),
         str(CHECK)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run(classes: Path, xmx: str) -> subprocess.CompletedProcess:
    cmd = [shutil.which("java"), "--enable-native-access=ALL-UNNAMED",
           *COMPACT_HEADERS, "-Xmx" + xmx,
           "-cp", str(classes), "ghcjvm.rts.Wave12SlimConCheck"]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


def _expiry_failures(stdout: str) -> list:
    return [line for line in stdout.splitlines()
            if "FAIL slim.expiry" in line]


class Slot11Files(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The slot11 subjects are in place."""
        self.assertTrue(CHECK.is_file(), "missing " + str(CHECK))
        self.assertTrue(CON.is_file(), "missing " + str(CON))

    def test_invariants_intact(self) -> None:
        """INV-TEST-003: base/growth/settled assertions never weakened."""
        src = CHECK.read_text(encoding="utf-8")
        for pin in INVARIANT_PINS:
            self.assertIn(pin, src, "invariant weakened or lost: " + pin)

    def test_regression_no_zero_sleep_settle(self) -> None:
        """The zero-sleep pre-baseline settle shape is gone.

        Fails on the pre-fix code (three bare System.gc() rounds with no
        sleep before the staticBase/ownerBase sampling); passes only with
        the bounded GC + sleep settle poll in place.
        """
        src = CHECK.read_text(encoding="utf-8")
        baseline = src.index("int staticBase")
        settle_window = src[max(0, baseline - 1500):baseline]
        self.assertIn("Thread.sleep", settle_window,
                      "pre-baseline settle has no sleep (zero-sleep flake)")
        self.assertIn("staticMap.size() == 1 && ownerMap.size() == 1",
                      settle_window,
                      "settle poll does not wait for drained tables")


class JavaSlot11Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="slot11-slimcon-expiry-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.classes = _build(Path(cls._tmp.name))

    # -- regression: fixed shape fails on the old code ---------------------

    def test_regression_check_green(self) -> None:
        """Wave12SlimConCheck is green end to end (57 cases pre-fix).

        The pre-fix code fails the three expiry legs whenever a dead
        side-table entry is still queued at baseline time; expiry legs
        must be green on EVERY attempt (no retry masks this slice).
        A fully-green tally is required at least once; attempts that
        trip only the known out-of-slice ``slim.alloc-c0`` TLAB noise
        (pre-existing on the unmodified baseline, same +5440 B delta,
        ``Con$C0`` shape owned by slot9) are retried with the expiry
        legs re-asserted each time.
        """
        green_once = False
        last = None
        for _ in range(3):
            proc = _run(self.classes, "1g")
            last = proc
            self.assertEqual(_expiry_failures(proc.stdout), [],
                             "expiry legs failed:\n" + proc.stdout[-4000:])
            for marker in EXPIRY_OK_MARKERS:
                self.assertIn(marker, proc.stdout,
                              "missing expiry marker: " + marker)
            if proc.returncode == 0 and FULL_TALLY in proc.stdout:
                green_once = True
                break
        self.assertTrue(
            green_once,
            "no fully-green run in 3 attempts:\n"
            + (last.stdout[-4000:] if last is not None else "<no run>"))

    # -- positive (+): valid general behavior end to end -------------------

    def test_positive_stress_1g(self) -> None:
        """15 consecutive -Xmx1g runs keep every expiry leg green."""
        for i in range(STRESS_RUNS_1G):
            proc = _run(self.classes, "1g")
            self.assertEqual(
                _expiry_failures(proc.stdout), [],
                "run %d/%d expiry legs failed:\n%s"
                % (i + 1, STRESS_RUNS_1G, proc.stdout[-4000:]))
            for marker in EXPIRY_OK_MARKERS:
                self.assertIn(marker, proc.stdout,
                              "run %d/%d missing: %s"
                              % (i + 1, STRESS_RUNS_1G, marker))

    def test_positive_stress_256m(self) -> None:
        """5 consecutive -Xmx256m runs keep every expiry leg green."""
        for i in range(STRESS_RUNS_256M):
            proc = _run(self.classes, "256m")
            self.assertEqual(
                _expiry_failures(proc.stdout), [],
                "run %d/%d expiry legs failed:\n%s"
                % (i + 1, STRESS_RUNS_256M, proc.stdout[-4000:]))
            for marker in EXPIRY_OK_MARKERS:
                self.assertIn(marker, proc.stdout,
                              "run %d/%d missing: %s"
                              % (i + 1, STRESS_RUNS_256M, marker))

    # -- negative (-): invalid states refuse deterministically -------------

    def test_negative_shared_boxes_untainted(self) -> None:
        """Shared INTLIKE/CHARLIKE boxes never enter the side tables."""
        proc = _run(self.classes, "1g")
        self.assertEqual(_expiry_failures(proc.stdout), [],
                         "expiry legs failed:\n" + proc.stdout[-4000:])
        for marker in NEGATIVE_SHARED_MARKERS:
            self.assertIn(marker, proc.stdout,
                          "shared-box taint leg missing: " + marker)
        self.assertNotIn("FAIL slim.shared", proc.stdout,
                         "shared box tainted:\n" + proc.stdout[-4000:])


if __name__ == "__main__":
    unittest.main()
