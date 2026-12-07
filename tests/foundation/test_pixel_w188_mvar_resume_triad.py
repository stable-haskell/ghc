# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the w188-02 pixel MVar put-resume hardening.

Hardens ``rts``/``concurrent`` MVar fairness, ``tryPutMVar#``/``putMVar#``
waiter wakeups, and ``Blocker`` queue cleanup under async exceptions in
``MVar.java`` / ``MVarPutResume.java`` / ``Blocker.java``:

* ``MVar.link`` outside a take/put/read park (``linkingKind`` never armed by
  ``parkLocked``, e.g. a direct ``Fiber.park`` on the MVar) fell into the FIFO
  spill with a null channel and died with an unactionable ``NullPointerException``
  *after* acquiring a waiter node, leaking ``mvarWaiterLive=true`` plus the
  stale edge (the fiber cache then bypasses reuse for every later park).
  Fix: validate the kind before the spill, release the waiter first
  (``INV-HEAP-002``), and refuse deterministically with
  ``IllegalStateException("MVar.link outside a take/put/read park (kind=…)")``.
* ``MVarPutResume.run`` selected the put arm for *every* label other than 1/2,
  so a stray label reached ``run`` (``info(int)`` already refuses those at
  frame creation) silently executed a ``put`` — publishing ``f.r[1]`` under a
  misread ``f.r[0]``. Fix: refuse unknown labels with the identical
  ``refuseLabelSlow`` refusal ``info(int)`` uses.
* Fairness and wakeup order were correct but pinned only by prose: the
  readers-broadcast-then-single-taker sequence in ``putIntoEmptyLocked``, the
  head-first single-slot polls, and the unlink-in-cancel contract in
  ``Blocker`` are now pinned structurally (regression leg) and exercised
  end to end (positive/negative legs).

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact pre-fix shape fails here — the link guard
  (``linkOutsideParkCold`` + exact message + release-before-throw), the
  resume label guard (``label != 0 && != 1 && != 2`` + ``throw
  refuseLabelSlow(label)`` in ``run``), the fairness order
  (readers broadcast before the single-taker poll; poll before postHandOff
  before release), and the ``Blocker`` cleanup contract (unlink-in-cancel vs
  link-until-afterWake, ``LOST`` never undoes an applied wake). The committed
  Java probes fail on pre-fix code (NPE with a leaked live waiter; label 3
  silently publishing) and pass here (exact ``IllegalStateException`` with a
  released waiter; identical ``IllegalArgumentException`` refusal).
* positive (+): valid general, boundary, and real-corpus inputs pass end to
  end — P2 ping-pong/ring twins with exact ``seed + 2 * rounds`` / ``seed +
  hops`` finals (put and sync-fast variants), FIFO head-first wake order with
  drained queues, take-refill waiter wakeups (putter READY, cell FULL again),
  steady waiter census, sync-fast and miss-entry hand-offs, and the put
  register/emission checks.
* negative (-): invalid and adverse inputs refuse deterministically — direct
  link outside a park, unknown resume labels, empty-take/full-put misses,
  cancel/double-cancel, stale-token and stale-wake no-ops, async ``throwTo``
  exactly-once delivery with queue cleanup, and null-fiber refusals.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MVAR = ROOT / "jvm/rts/src/ghcjvm/rts/MVar.java"
PUT_RESUME = ROOT / "jvm/rts/src/ghcjvm/rts/MVarPutResume.java"
BLOCKER = ROOT / "jvm/rts/src/ghcjvm/rts/Blocker.java"

# Benchmark ids that must never shape the touched RTS code.
FORBIDDEN_BENCH_TOKENS = (
    "mvar-pingpong",
    "thread-ring",
    "threadring",
    "pingpong",
    "ping-pong",
)

# w188-02 link-guard markers (absent pre-fix: the spill NPE'd instead).
LINK_GUARD_MARKERS = (
    "linkOutsideParkCold",
    "MVar.link outside a take/put/read park (kind=",
    "throw linkOutsideParkCold(linkingKind);",
)

# w188-02 resume-label markers (absent pre-fix: label 3 ran the put arm).
RESUME_GUARD_MARKERS = (
    "if (label != 0 && label != 1 && label != 2) {",
    "throw refuseLabelSlow(label);",
)

# w188-02 Blocker cleanup-contract markers (absent pre-fix).
BLOCKER_CONTRACT_MARKERS = (
    "Unlink-in-cancel",
    "Link-until-afterWake",
    "CancelResult#LOST",
)

# P2 positive legs (exact finals + FIFO order + steady census).
P2_POSITIVE = (
    "ok p2:pong-seed3-put-final",
    "ok p2:pong-seed11-put-final",
    "ok p2:ring-seed5-put-final",
    "ok p2:ring-seed17-put-final",
    "ok p2:fifo3-put-put[0]",
    "ok p2:fifo3-put-order[0]",
    "ok p2:fifo3-put-drained",
    "ok p2:alloc-steady",
    "ok p2:no-overflow-deque",
    "p2-mvar-thread-ring-cases ok",
)

# P2 fast-variant positive legs (sync-fast hand-offs + refill wakeups).
P2_FAST_POSITIVE = (
    "ok p2:pong-seed3-fast-final",
    "ok p2:fifo3-fast-drained",
    "ok p2:refill-take",
    "ok p2:refill-putter-ready",
    "ok p2:refill-take2",
    "ok p2:refill-empty",
)

# P2 negative legs (refusal / adverse inputs / async delivery).
P2_NEGATIVE = (
    "ok p2:neg-tryTake-empty",
    "ok p2:neg-tryPutDirect-full",
    "ok p2:neg-full-intact",
    "ok p2:neg-park",
    "ok p2:neg-cancel",
    "ok p2:neg-double-cancel",
    "ok p2:neg-cancel-token-lost",
    "ok p2:neg-stale-noop",
    "ok p2:throwto-delivered",
    "ok p2:throwto-unlinked",
    "ok p2:throwto-ready",
)

# Miss-entry positive/negative legs (verified-window hand-offs + cleanup).
MISS_POSITIVE = (
    "ok miss:take-park-wake-value",
    "ok miss:put-park-wake-published",
    "mvar-miss-entry-cases ok",
)
MISS_NEGATIVE = (
    "ok miss:cancel-take-unlinked",
    "ok miss:cancel-put-unlinked",
    "ok miss:null-refuses",
)


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc prose may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


class TriadFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in (MVAR, PUT_RESUME, BLOCKER):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_no_benchmark_special_casing(self) -> None:
        for path in (MVAR, PUT_RESUME, BLOCKER):
            code = _code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_BENCH_TOKENS:
                self.assertNotIn(token, code,
                                 "%s special-cases benchmark %r"
                                 % (path.name, token))

    def test_regression_link_guard(self) -> None:
        """Link outside a park refuses (no NPE) with the waiter released."""
        src = MVAR.read_text(encoding="utf-8")
        for marker in LINK_GUARD_MARKERS:
            self.assertIn(marker, src, "link guard marker missing: " + marker)
        guard = src.index("throw linkOutsideParkCold(linkingKind);")
        release = src.index("releaseWaiter(w);", src.index("linkingKind != KIND_READ"))
        self.assertLess(
            release, guard,
            "link must release the waiter before refusing (no live leak)")

    def test_regression_resume_label_guard(self) -> None:
        """Unknown resume labels refuse like info(int) instead of put-arm."""
        src = PUT_RESUME.read_text(encoding="utf-8")
        run = src.index("public int run(int label, Fiber f)")
        region = src[run:src.index("Object pending =", run)]
        for marker in RESUME_GUARD_MARKERS:
            self.assertIn(marker, region,
                            "resume label marker missing in run: " + marker)

    def test_regression_blocker_contract(self) -> None:
        """Queue-cleanup contract names both lane shapes and LOST."""
        src = BLOCKER.read_text(encoding="utf-8")
        for marker in BLOCKER_CONTRACT_MARKERS:
            self.assertIn(marker, src, "blocker marker missing: " + marker)

    def test_regression_fairness_order(self) -> None:
        """Readers broadcast before the single-taker poll; poll before wake."""
        src = MVAR.read_text(encoding="utf-8")
        body = src[src.index("private void putIntoEmptyLocked"):]
        body = body[:body.index("\n  }\n")]
        wake = body.index("wakeAll(readQ, raw);")
        poll = body.index("pollTakerIn(c)")
        self.assertLess(
            wake, poll,
            "putIntoEmptyLocked must broadcast readers before polling a taker")
        refill = src[src.index("private void wakePutterLocked"):]
        refill = refill[:refill.index("\n  }\n")]
        self.assertLess(
            refill.index("pollPutterIn(c)"), refill.index("postWake(putter)"),
            "wakePutterLocked must poll before waking")
        self.assertLess(
            refill.index("postWake(putter)"),
            refill.index("releaseWaiter(putter)"),
            "wakePutterLocked must wake before releasing")
        poll_taker = src[src.index("private Waiter pollTakerIn"):]
        poll_taker = poll_taker[:poll_taker.index("\n  }\n")]
        self.assertLess(
            poll_taker.index("c.singleTaker = null;"),
            poll_taker.index("return pollTakerDeque();"),
            "taker poll must serve the single head slot before the FIFO deque")
        spill = src[src.index("private void linkSpillCold"):]
        spill = spill[:spill.index("\n  }\n")]
        self.assertIn("q.addFirst(w);", spill,
                      "readers must head-insert (LIFO among readers)")
        self.assertIn("q.addLast(w);", spill,
                      "takers/putters must tail-insert (FIFO)")

    def test_jmm_ordering_preserved(self) -> None:
        """INV-RTS-004: acquire/CAS/release and volatile full bit intact."""
        src = MVAR.read_text(encoding="utf-8")
        for token in ("STATE.compareAndSet(this, EMPTY, v)",
                      "STATE.getAcquire(this)",
                      "volatile boolean full;"):
            self.assertIn(token, src, "ordering mechanism lost: " + token)


def _java() -> str:
    """java launcher: JAVA_HOME first (bare envs), else PATH (nix develop)."""
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = str(Path(home) / "bin" / "java")
        if Path(cand).is_file():
            return cand
    found = shutil.which("java")
    if found is None:
        raise unittest.SkipTest("no working java on PATH")
    return found


def _products() -> str:
    """Classpath over the repo's built RTS + RTS-test + compiler products."""
    mods = ("rts", "rts-test", "compiler")
    missing = [m for m in mods if not (ROOT / ".build" / "jvm" / m).is_dir()]
    if missing:
        raise unittest.SkipTest(
            "built classes unavailable (.build/jvm/%s); build the RTS first"
            % ", ".join(missing))
    return ":".join(str(ROOT / ".build" / "jvm" / m) for m in mods)


_CACHE: dict = {}


def _run(main: str, extra_props: tuple = ()) -> subprocess.CompletedProcess:
    key = (main, extra_props)
    if key not in _CACHE:
        cmd = [_java(), "--enable-native-access=ALL-UNNAMED",
               "-Xverify:all", "-Xmx1g", "-XX:ActiveProcessorCount=4",
               *extra_props, "-cp", _products(), main]
        _CACHE[key] = subprocess.run(
            cmd, cwd=str(ROOT), capture_output=True, text=True, timeout=590)
    return _CACHE[key]


class JavaTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _java()
        # Fail fast when the products are missing instead of per-test skips.
        _products()

    @staticmethod
    def _assert_clean(proc: subprocess.CompletedProcess, where: str) -> str:
        out = proc.stdout
        assert proc.returncode == 0, \
            "%s failed:\n%s\n%s" % (where, proc.stderr[-4000:], out[-4000:])
        assert "FAIL " not in out, \
            "%s leg failed:\n%s" % (where, out[-4000:])
        return out

    def test_positive_p2_fairness_wakeups(self) -> None:
        out = self._assert_clean(
            _run("ghcjvm.rts.P2MVarThreadRingCheck"), "p2")
        for marker in P2_POSITIVE:
            self.assertIn(marker, out, "missing p2 marker: " + marker)
        tally = re.search(r"^ok p2:quiet-steps (\d+)$", out, re.MULTILINE)
        self.assertIsNotNone(tally, "missing p2 quiet-steps tally")
        self.assertGreaterEqual(int(tally.group(1)), 1000,
                                "pump executed too few hot steps")

    def test_positive_p2_fast_refill(self) -> None:
        out = self._assert_clean(
            _run("ghcjvm.rts.P2MVarThreadRingCheck",
                 ("-Dghcjvm.fastRuntime=true",)), "p2-fast")
        for marker in P2_FAST_POSITIVE:
            self.assertIn(marker, out, "missing p2-fast marker: " + marker)

    def test_negative_p2_refusals_async(self) -> None:
        out = self._assert_clean(
            _run("ghcjvm.rts.P2MVarThreadRingCheck"), "p2-negative")
        for marker in P2_NEGATIVE:
            self.assertIn(marker, out, "missing p2-negative marker: " + marker)

    def test_positive_miss_entry(self) -> None:
        out = self._assert_clean(
            _run("ghcjvm.rts.MVarMissEntryCheck"), "miss-entry")
        for marker in MISS_POSITIVE:
            self.assertIn(marker, out, "missing miss marker: " + marker)
        tally = re.search(r"failures=(\d+)", out)
        self.assertIsNotNone(tally, "missing miss failures tally")
        self.assertEqual(int(tally.group(1)), 0, "miss legs failed")

    def test_negative_miss_entry_cleanup(self) -> None:
        out = self._assert_clean(
            _run("ghcjvm.rts.MVarMissEntryCheck"), "miss-negative")
        for marker in MISS_NEGATIVE:
            self.assertIn(marker, out, "missing miss marker: " + marker)

    def test_positive_wave10_fast_paths(self) -> None:
        for props in ((), ("-Dghcjvm.fastRuntime=true",)):
            out = self._assert_clean(
                _run("ghcjvm.rts.Wave10MVarFastPathCheck", props),
                "wave10 %s" % (props,))
            self.assertIn("Wave10MVarFastPathCheck PASS", out,
                          "missing wave10 PASS")

    def test_positive_put_registers(self) -> None:
        out = self._assert_clean(
            _run("ghcjvm.rts.MVarPutRegisterCheck"), "put-register")
        self.assertIn("MVarPutRegisterCheck PASS 51", out,
                      "missing put-register PASS")


if __name__ == "__main__":
    unittest.main()
