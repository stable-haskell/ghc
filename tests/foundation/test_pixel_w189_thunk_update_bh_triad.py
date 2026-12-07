# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for pixel W189-05: thunk
blackhole update, duplicate-work journal revert, and enter JMM guards.

Defect classes hardened in the owned paths
(``Thunk.java`` / ``ThunkUpdate.java`` / ``ThunkRevertJournal.java``):

* D1 (blackhole update, duplicate self-work): a body returning its own
  updatee (``let x = x``-shaped or hand-built) fell through
  ``ThunkUpdate.run`` into ``thunk.publish(result)``, installing a
  self-indirection that ``enter`` hands out as a value instead of looping.
  The fix raises GHC ``<<loop>>`` non-termination via the outlined
  ``refuseSelfUpdate`` cold arm, so ``unwind`` publishes the permanent
  re-raise exactly like a body raise.
* D2 (duplicate-work suspension re-claim): the ``enterSuspendedApStack``
  ABA arm re-published whatever the re-read snapshot held, including a
  ``UNEVAL_SENTINEL``/blackhole left by a winning revert (or a test-seam
  plant) -- a corrupt indirection over a sentinel. The fix re-shares only
  genuinely published snapshots and re-resolves otherwise (never publish
  a non-value).
* D3 (duplicate-work journal revert): a checkpoint taken mid-claim had no
  owner witness, so a step-back could yank a different worker's live
  duplicate claim. ``revertBlackholeIfOwner`` reverts only under the same
  owner's witness; a foreign live claim is preserved fail-closed
  (``alreadySettled``).
* D4 (``enter`` JMM ordering guards): locked waiter readers
  (``drainWaitersLocked``/``link``/``unlink``) used plain slot loads while
  ``parkWaiter``/``revertBlackhole`` under the same lock already acquire.
  The fix unifies every locked reader on ``getAcquire`` so each pairs with
  lock-free release publishers (INV-RTS-004). Behavior-identical by the
  claim protocol (only bare-``Fiber`` slots publish lock-free, and those
  carry no waiter list), pinned by source predicates plus the contended
  park/wake hammer.

Scope (disjoint ownership): ``jvm/rts/src/ghcjvm/rts/Thunk.java``,
``jvm/rts/src/ghcjvm/rts/ThunkUpdate.java``,
``jvm/rts/src/ghcjvm/rts/ThunkRevertJournal.java``, plus this module.
Upstream ``concurrent/should_run`` shapes and the ``DapRuntimeGate`` /
``PerfThunkUpdateB3`` / ``PerfRtsThunkCafB3`` oracles are read, never
edited (INV-TEST-001..004).

INV-QUAL-007 triad mapping (all legs in this module):

* regression: the fixed sources pin the four repair spans, two failing-first
  syntheses model the real defect classes (S1: excised self-update guard
  installs the self-indirection and the driver aborts red at ``self-raise``
  (RETURN instead of ``<<loop>>``); S2: excised witness arm settles the
  mid-claim revert and the driver aborts red at ``mid-reverted``), and the
  fixed tree runs the driver green in both lanes.
* positive (+): valid, boundary, and testsuite-mirror inputs end to end:
  claim/publish/share, single waiter park/wake/share, suspension
  re-claim/revert, self-update permanent ``<<loop>>``, mid-claim revert
  with exactly-once body re-run, and the 8-thread contended claim hammer
  (single winner, every waiter shares).
* negative (-): out-of-contract shapes fail closed with counters and flags
  untouched: foreign live claims preserved, published indirections fenced
  (never unpublished), non-Thunk updatees fault, empty/null checkpoints
  no-op, ``enter`` never hands out the updatee itself; the owned sources
  carry no test-name special-casing and neither broken synthesis shape.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

THUNK = ROOT / "jvm/rts/src/ghcjvm/rts/Thunk.java"
UPDATE = ROOT / "jvm/rts/src/ghcjvm/rts/ThunkUpdate.java"
JRNL = ROOT / "jvm/rts/src/ghcjvm/rts/ThunkRevertJournal.java"

if os.environ.get("BUILD_ROOT"):
    _br = Path(os.environ["BUILD_ROOT"])
    BUILD_ROOT = _br if _br.is_absolute() else ROOT / _br
else:
    BUILD_ROOT = ROOT / ".build"
RTS = BUILD_ROOT / "jvm" / "rts"
RTS_TEST = BUILD_ROOT / "jvm" / "rts-test"

_PINNED_JAVA_HOME = Path(
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3"
    "/Library/Java/JavaVirtualMachines/temurin-25.jdk/Contents/Home")


def _java_home() -> Path | None:
    for cand in (os.environ.get("JAVA_HOME"), str(_PINNED_JAVA_HOME)):
        if cand:
            home = Path(cand)
            if (home / "bin" / "java").is_file() and (home / "bin" / "javac").is_file():
                return home
    return None


CHECK_TIMEOUT_S = 300

# Embedded runtime driver (package ghcjvm.rts): pins exactly the edges no
# committed harness covers. Compiled to a temp dir against the built RTS;
# every leg prints "ok <name>" and any failure exits nonzero.
DRIVER_SRC = r"""// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

public final class W189ThunkUpdateBhDriver {
  private W189ThunkUpdateBhDriver() {}

  static int checks;

  static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      throw new AssertionError(name + ": " + detail);
    }
    checks++;
  }

  static final Info CON_INFO = Info.constructor("W189Con", 1, new byte[] {Abi.REP_WORD});

  static Con wordCon(long w) {
    return new Con.W1(CON_INFO, w);
  }

  static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
  }

  static final class ConstBody extends Code {
    final Object value;
    final Info self;
    final AtomicInteger count = new AtomicInteger();

    ConstBody(String name, Object value) {
      this.value = value;
      this.self = Info.thunk(this, 0, name);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count.incrementAndGet();
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  static void claimPublishShare() {
    Con value = wordCon(0x1891L);
    Thunk t = new Thunk(new ConstBody("w189-share", value).entry());
    Fiber owner = bareFiber();
    check("share-claim", t.tryClaimUnevaluated(owner), "claim lost");
    t.publish(value);
    check("share-state", t.stateAcquire() == Thunk.INDIRECTION,
        "state=" + t.stateAcquire());
    check("share-payload", t.payload() == value, "payload=" + t.payload());
    Fiber other = bareFiber();
    other.r[0] = t;
    check("share-enter",
        t.enter(other) == Abi.RETURN && other.r[0] == value, "r0=" + other.r[0]);
  }

  static void waiterWake() {
    Con value = wordCon(0x1892L);
    Thunk t = new Thunk(new ConstBody("w189-wake", value).entry());
    Fiber owner = bareFiber();
    check("wake-claimed", t.tryClaimUnevaluated(owner), "claim lost");
    Fiber w = bareFiber();
    int st = t.enter(w);
    check("wake-park", st == Abi.BLOCK && w.blockedOn == t,
        "st=" + st + " blockedOn=" + w.blockedOn);
    t.publish(value);
    check("wake-ready", w.blockedOn == null && w.state == FiberState.READY,
        "blockedOn=" + w.blockedOn + " state=" + w.state);
    check("wake-share",
        t.enter(w) == Abi.RETURN && w.r[0] == value, "r0=" + w.r[0]);
  }

  static void suspensionReclaimRevert() {
    Con value = wordCon(0x1894L);
    Thunk t = new Thunk(new ConstBody("w189-susp", value).entry());
    Fiber f = bareFiber();
    f.r[0] = t;
    check("susp-claimed", t.enter(f) == Abi.CONTINUE, "claim status changed");
    ApStack ap = new ApStack(List.of());
    t.publishApStack(ap);
    check("susp-published",
        t.stateAcquire() == Thunk.INDIRECTION && t.payload() == ap,
        "state=" + t.stateAcquire());
    ThunkRevertJournal journal = new ThunkRevertJournal();
    journal.checkpoint(t);
    f.r[0] = t;
    int resumed = t.enter(f);
    check("susp-reclaimed",
        resumed == Abi.CONTINUE && t.stateAcquire() == Thunk.BLACKHOLE,
        "status=" + resumed + " state=" + t.stateAcquire());
    ThunkRevertJournal.RevertOutcome out = journal.revertTo(0);
    check("susp-reverted", out.reverted == 1, "reverted=" + out.reverted);
    check("susp-intact",
        t.stateAcquire() == Thunk.INDIRECTION && t.payload() == ap,
        "state=" + t.stateAcquire());
  }

  static void selfUpdateLoop() {
    Thunk t = new Thunk(new ConstBody("w189-self", wordCon(7L)).entry());
    Fiber f = bareFiber();
    t.installUpdateFrameForTest(f);
    f.r[0] = t;
    Info frame = ThunkUpdate.frame();
    int st = frame.code.run(frame.label, f);
    check("self-raise", st == Abi.RAISE && f.raised != null, "st=" + st);
    check("self-indirect", t.stateAcquire() == Thunk.INDIRECTION,
        "state=" + t.stateAcquire());
    check("self-no-self-publish", !(t.payload() instanceof Thunk),
        "payload=" + t.payload());
    Fiber g = bareFiber();
    g.r[0] = t;
    check("self-reraise", t.enter(g) == Abi.RAISE, "re-enter did not re-raise");
  }

  static void midClaimRevert() {
    Con value = wordCon(0x1895L);
    ConstBody body = new ConstBody("w189-midclaim", value);
    Thunk t = new Thunk(body.entry());
    Fiber f = bareFiber();
    check("mid-claimed", t.tryClaimUnevaluated(f), "claim lost");
    ThunkRevertJournal journal = new ThunkRevertJournal();
    journal.checkpoint(t);
    ThunkRevertJournal.RevertOutcome out = journal.revertTo(0);
    check("mid-reverted", out.reverted == 1, "reverted=" + out.reverted);
    check("mid-uneval", t.stateAcquire() == Thunk.UNEVALUATED,
        "state=" + t.stateAcquire());
    Fiber g = bareFiber();
    g.r[0] = t;
    check("mid-reclaim", t.enter(g) == Abi.CONTINUE, "re-claim status changed");
    Info entry = body.entry();
    int bodySt = entry.code.run(entry.label, g);
    check("mid-body", bodySt == Abi.RETURN && g.r[0] == value, "st=" + bodySt);
    Info frame = ThunkUpdate.frame();
    int updateSt = frame.code.run(frame.label, g);
    check("mid-published",
        updateSt == Abi.RETURN && g.r[0] == value
            && t.stateAcquire() == Thunk.INDIRECTION && t.payload() == value
            && body.count.get() == 1,
        "st=" + updateSt + " count=" + body.count.get());
  }

  static void foreignClaimPreserved() {
    Thunk t = new Thunk(new ConstBody("w189-foreign", wordCon(1L)).entry());
    Fiber f = bareFiber();
    check("foreign-claimed", t.tryClaimUnevaluated(f), "claim lost");
    ThunkRevertJournal journal = new ThunkRevertJournal();
    journal.checkpoint(t);
    check("foreign-died", t.revertOwnerDeathForTest(), "owner-death revert lost");
    Fiber g = bareFiber();
    check("foreign-reclaimed", t.tryClaimUnevaluated(g), "reclaim lost");
    ThunkRevertJournal.RevertOutcome out = journal.revertTo(0);
    check("foreign-settled",
        out.reverted == 0 && out.alreadySettled == 1,
        "reverted=" + out.reverted + " settled=" + out.alreadySettled);
    check("foreign-owner",
        t.stateAcquire() == Thunk.BLACKHOLE && t.blackholeOwnerAcquire() == g,
        "state=" + t.stateAcquire());
  }

  static void publishedFence() {
    Con value = wordCon(0x1896L);
    Thunk t = new Thunk(new ConstBody("w189-fence", value).entry());
    ThunkRevertJournal journal = new ThunkRevertJournal();
    journal.checkpoint(t);
    Fiber f = bareFiber();
    check("fence-claimed", t.tryClaimUnevaluated(f), "claim lost");
    t.publish(value);
    ThunkRevertJournal.RevertOutcome out = journal.revertTo(0);
    check("fence-counted", out.irreversibleFences == 1,
        "fences=" + out.irreversibleFences);
    check("fence-intact",
        t.stateAcquire() == Thunk.INDIRECTION && t.payload() == value,
        "state=" + t.stateAcquire());
  }

  static void nonThunkUpdateeFault() {
    Fiber f = bareFiber();
    Con value = wordCon(0x1897L);
    f.pushR(value);
    f.pushInfo(ThunkUpdate.frame());
    f.r[0] = value;
    Info frame = ThunkUpdate.frame();
    int st = frame.code.run(frame.label, f);
    check("nonthunk-fault", st == Abi.FAULT, "st=" + st);
  }

  static void journalNoops() {
    ThunkRevertJournal empty = new ThunkRevertJournal();
    ThunkRevertJournal.RevertOutcome noop = empty.revertTo(0);
    check("noop-empty",
        noop.reverted == 0 && noop.alreadySettled == 0 && noop.irreversibleFences == 0,
        "reverted=" + noop.reverted);
    ThunkRevertJournal journal = new ThunkRevertJournal();
    journal.checkpoint(null);
    check("noop-null", journal.size() == 0, "size=" + journal.size());
  }

  static void contendedHammer() throws Exception {
    Con value = wordCon(0x1893L);
    Thunk t = new Thunk(new ConstBody("w189-hammer", value).entry());
    int n = 8;
    AtomicInteger winners = new AtomicInteger();
    AtomicInteger parked = new AtomicInteger();
    AtomicReference<Throwable> err = new AtomicReference<>();
    CountDownLatch start = new CountDownLatch(1);
    CountDownLatch done = new CountDownLatch(n);
    Object[] observed = new Object[n];
    for (int i = 0; i < n; i++) {
      final int id = i;
      Thread th = new Thread(() -> {
        Fiber f = bareFiber();
        try {
          if (!start.await(30, TimeUnit.SECONDS)) {
            throw new AssertionError("hammer start latch timed out");
          }
          if (t.tryClaimUnevaluated(f)) {
            winners.incrementAndGet();
            try {
              Thread.sleep(200);
            } catch (InterruptedException ie) {
              Thread.currentThread().interrupt();
            }
            t.publish(value);
            observed[id] = value;
          } else {
            boolean staged = false;
            long deadline = System.nanoTime() + 10_000_000_000L;
            Object got = null;
            for (;;) {
              if (t.stateAcquire() == Thunk.INDIRECTION) {
                int st = t.enter(f);
                if (st == Abi.RETURN) {
                  got = f.r[0];
                  break;
                }
              } else if (!staged) {
                int first = t.enter(f);
                if (first == Abi.RETURN) {
                  got = f.r[0];
                  break;
                }
                if (first == Abi.BLOCK) {
                  parked.incrementAndGet();
                }
                staged = true;
              } else {
                Thread.yield();
              }
              if (System.nanoTime() > deadline) {
                throw new AssertionError("hammer waiter starved");
              }
            }
            observed[id] = got;
          }
        } catch (Throwable th2) {
          err.compareAndSet(null, th2);
        } finally {
          done.countDown();
        }
      });
      th.setDaemon(true);
      th.start();
    }
    start.countDown();
    if (!done.await(60, TimeUnit.SECONDS)) {
      throw new AssertionError("hammer join timed out");
    }
    check("hammer-error", err.get() == null, String.valueOf(err.get()));
    check("hammer-single-winner", winners.get() == 1, "winners=" + winners.get());
    check("hammer-parked", parked.get() >= 1, "parked=" + parked.get());
    boolean all = true;
    for (Object o : observed) {
      all &= (o == value);
    }
    check("hammer-shared", all, "not all waiters shared the published value");
    check("hammer-settled",
        t.stateAcquire() == Thunk.INDIRECTION && t.payload() == value,
        "state=" + t.stateAcquire());
  }

  public static void main(String[] args) throws Exception {
    String lane = args.length > 0 ? args[0] : "acquire";
    boolean fast = "fast".equals(lane);
    RtsSwitchPoints.resetForTests();
    if (fast) {
      RtsSwitchPoints.registerSingleCarrier(Thread.currentThread());
    }
    try {
      claimPublishShare();
      waiterWake();
      suspensionReclaimRevert();
      selfUpdateLoop();
      midClaimRevert();
      foreignClaimPreserved();
      publishedFence();
      nonThunkUpdateeFault();
      journalNoops();
      if (fast) {
        System.out.println("skip hammer-single-carrier");
      } else {
        contendedHammer();
      }
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    System.out.println("w189-driver-" + lane + "-cases " + checks);
  }
}"""

# Exact single-span pre-fix syntheses; each replaces one frozen line with the
# real historical/broken shape. Kept literal so any reshaping of the fix
# loudly updates the synthesis instead of silently testing the wrong delta.
_S1_SELF_SPAN = """\
    if (result == thunk) {
      return refuseSelfUpdate(f, thunk);
    }
"""
_S1_SELF_BROKEN = ""

_S2_WITNESS_SPAN = """\
 else if (e.prevState == Thunk.BLACKHOLE && cur == Thunk.BLACKHOLE) {
      // W189-05: duplicate-work witness (INV-RTS-002/004). A checkpoint
      // taken mid-claim reverts only while the same owner's claim still
      // stands (time travel over a live claim); a different worker's live
      // duplicate claim is preserved fail-closed instead of yanked. The
      // owning fiber's update frame is restored by the paired stack
      // snapshot; a foreign frame keeps running undisturbed.
      if (e.thunk.revertBlackholeIfOwner(e.prevOwner)) {
        out.reverted++;
      } else {
        out.alreadySettled++;
      }
    }"""
_S2_WITNESS_BROKEN = ""


def _s1_prefixed(source: str) -> str:
    if _S1_SELF_SPAN not in source:
        raise AssertionError("S1 self-update span changed; update the synthesis")
    replay = source.replace(_S1_SELF_SPAN, _S1_SELF_BROKEN, 1)
    if "refuseSelfUpdate(f, thunk)" in replay:
        raise AssertionError("S1 synthesis failed to excise the span")
    return replay


def _s2_prefixed(source: str) -> str:
    if _S2_WITNESS_SPAN not in source:
        raise AssertionError("S2 witness span changed; update the synthesis")
    replay = source.replace(_S2_WITNESS_SPAN, _S2_WITNESS_BROKEN, 1)
    if "revertBlackholeIfOwner" in replay:
        raise AssertionError("S2 synthesis failed to excise the span")
    return replay


def _run_child(argv: list[str], timeout_s: int) -> tuple[int, str]:
    proc = subprocess.run(
        [str(a) for a in argv],
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout_s,
        cwd=str(ROOT),
        stdin=subprocess.DEVNULL,
        text=True,
    )
    return proc.returncode, proc.stdout


def _code_text(path: Path) -> str:
    """Source minus comments: prose may cite the case, code must not."""
    import re

    text = path.read_text(encoding="utf-8")
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(line.split("//", 1)[0] for line in text.splitlines())


class PixelW189ThunkUpdateBhTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.java_home = _java_home()
        missing = [p for p in (RTS, RTS_TEST) if not p.exists()]
        if cls.java_home is None or missing:
            raise unittest.SkipTest(
                "missing build inputs (run make rts-build-fast "
                "rts-test-build-fast): %s" % (missing or ["no working JDK"]))
        cls.java = str(cls.java_home / "bin" / "java")
        cls.javac = str(cls.java_home / "bin" / "javac")
        code, out = _run_child([cls.java, "-version"], 60)
        if code != 0:
            raise unittest.SkipTest("no working java: %s" % out)
        cls.workdir = Path(tempfile.mkdtemp(prefix="w189-driver-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.workdir), True)
        srcdir = cls.workdir / "src"
        srcdir.mkdir(parents=True, exist_ok=True)
        cls.driver_classes = cls.workdir / "classes"
        cls.driver_classes.mkdir(parents=True, exist_ok=True)
        driver_src = srcdir / "W189ThunkUpdateBhDriver.java"
        driver_src.write_text(DRIVER_SRC, encoding="utf-8")
        code, out = _run_child(
            [cls.javac, "-Xlint:all", "-Werror", "-d", str(cls.driver_classes),
             "-cp", str(RTS), str(driver_src)], CHECK_TIMEOUT_S)
        if code != 0:
            raise AssertionError("driver javac failed:\n" + out)
        cls.thunk_src = THUNK.read_text(encoding="utf-8")
        cls.update_src = UPDATE.read_text(encoding="utf-8")
        cls.jrnl_src = JRNL.read_text(encoding="utf-8")
        cls._fixed_cache: dict[tuple[str, tuple[str, ...]], tuple[int, str]] = {}

    def _run_main(self, main: str, lane: str, extra_cp: list[str] | None = None,
                  extra_flags: list[str] | None = None) -> tuple[int, str]:
        if extra_cp is None:
            key = (main + "#" + lane, tuple(extra_flags or ()))
            if key not in self._fixed_cache:
                cp = os.pathsep.join([str(self.driver_classes), str(RTS_TEST), str(RTS)])
                self._fixed_cache[key] = _run_child(
                    [self.java, "-Xmx1g", "-Xverify:all",
                     "--enable-native-access=ALL-UNNAMED",
                     *(extra_flags or []), "-cp", cp, main, lane], CHECK_TIMEOUT_S)
            return self._fixed_cache[key]
        cp = os.pathsep.join(
            [str(p) for p in extra_cp]
            + [str(self.driver_classes), str(RTS_TEST), str(RTS)])
        return _run_child(
            [self.java, "-Xmx1g", "-Xverify:all", "--enable-native-access=ALL-UNNAMED",
             *(extra_flags or []), "-cp", cp, main, lane], CHECK_TIMEOUT_S)

    def _compile_overlay(self, filename: str, source_text: str, workdir: Path) -> Path:
        src = workdir / filename
        src.write_text(source_text, encoding="utf-8")
        outdir = workdir / "classes"
        outdir.mkdir(parents=True, exist_ok=True)
        code, out = _run_child(
            [self.javac, "-Xlint:all", "-Werror", "-d", str(outdir),
             "-cp", str(RTS), str(src)], CHECK_TIMEOUT_S)
        if code != 0:
            raise AssertionError("overlay javac failed:\n" + out)
        return outdir

    # ---- regression: predicates pin the frozen shapes ----

    def test_regression_acquire_readers_pinned(self) -> None:
        self.assertIn(
            "Object cur = STATE_OR_PAYLOAD.getAcquire(this);",
            self.thunk_src.split("List<Waiter> drainWaitersLocked()")[1].split("}")[0],
            "regression: drainWaitersLocked lost its acquire read (D4 hole)")
        link = self.thunk_src.split("public void link(")[1].split("private boolean unlink")[0]
        self.assertIn("STATE_OR_PAYLOAD.getAcquire(this)", link,
                      "regression: link lost its acquire read (D4 hole)")
        unlink = self.thunk_src.split("private boolean unlink(")[1].split("}")[0]
        self.assertIn("STATE_OR_PAYLOAD.getAcquire(this)", unlink,
                      "regression: unlink lost its acquire read (D4 hole)")

    def test_regression_self_update_guard_pinned(self) -> None:
        self.assertIn(_S1_SELF_SPAN, self.update_src,
                      "regression: ThunkUpdate.run lost the self-update guard (D1 hole)")
        self.assertIn("private static int refuseSelfUpdate(Fiber f, Thunk thunk)",
                      self.update_src,
                      "regression: refuseSelfUpdate outline missing")

    def test_regression_suspension_reshare_guard_pinned(self) -> None:
        self.assertIn("instead (never\n      // publish a non-value)", self.thunk_src,
                      "regression: suspension ABA arm lost the non-value guard (D2 hole)")

    def test_regression_witness_arm_pinned(self) -> None:
        self.assertIn(_S2_WITNESS_SPAN, self.jrnl_src,
                      "regression: journal lost the duplicate-work witness arm (D3 hole)")
        self.assertIn("boolean revertBlackholeIfOwner(Fiber owner)",
                      self.thunk_src,
                      "regression: revertBlackholeIfOwner witness missing")

    def test_regression_s1_self_publish_goes_red(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w189-s1-") as tmp:
            overlay = self._compile_overlay(
                "ThunkUpdate.java", _s1_prefixed(self.update_src), Path(tmp))
            code, output = self._run_main(
                "ghcjvm.rts.W189ThunkUpdateBhDriver", "acquire", extra_cp=[overlay])
        self.assertNotEqual(code, 0, "S1 overlay must fail:\n" + output)
        self.assertIn("FAIL self-raise", output,
                      "S1 must install the self-indirection instead of raising:\n" + output)

    def test_regression_s2_unwitnessed_revert_goes_red(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w189-s2-") as tmp:
            overlay = self._compile_overlay(
                "ThunkRevertJournal.java", _s2_prefixed(self.jrnl_src), Path(tmp))
            code, output = self._run_main(
                "ghcjvm.rts.W189ThunkUpdateBhDriver", "acquire", extra_cp=[overlay])
        self.assertNotEqual(code, 0, "S2 overlay must fail:\n" + output)
        self.assertIn("FAIL mid-reverted", output,
                      "S2 must settle the mid-claim revert instead of reverting:\n" + output)

    def test_regression_fixed_tree_green(self) -> None:
        for lane in ("acquire", "fast"):
            with self.subTest(lane=lane):
                code, output = self._run_main(
                    "ghcjvm.rts.W189ThunkUpdateBhDriver", lane)
                self.assertEqual(code, 0, "fixed tree must pass %s:\n%s" % (lane, output))
                self.assertIn("w189-driver-%s-cases " % lane, output,
                              "fixed tree %s missing summary:\n%s" % (lane, output))

    # ---- positive (+) ----

    def _acquire_output(self) -> str:
        code, output = self._run_main("ghcjvm.rts.W189ThunkUpdateBhDriver", "acquire")
        self.assertEqual(code, 0, "positive: driver failed:\n" + output)
        return output

    def test_positive_claim_publish_share(self) -> None:
        output = self._acquire_output()
        for needle in ("ok share-claim", "ok share-state", "ok share-payload",
                       "ok share-enter"):
            self.assertIn(needle, output, "positive: missing %s:\n%s" % (needle, output))

    def test_positive_waiter_wake_and_hammer(self) -> None:
        output = self._acquire_output()
        for needle in ("ok wake-claimed", "ok wake-park", "ok wake-ready", "ok wake-share",
                       "ok hammer-error", "ok hammer-single-winner", "ok hammer-parked",
                       "ok hammer-shared", "ok hammer-settled"):
            self.assertIn(needle, output, "positive: missing %s:\n%s" % (needle, output))

    def test_positive_suspension_and_midclaim(self) -> None:
        output = self._acquire_output()
        for needle in ("ok susp-claimed", "ok susp-published", "ok susp-reclaimed",
                       "ok susp-reverted", "ok susp-intact", "ok mid-claimed",
                       "ok mid-reverted", "ok mid-uneval", "ok mid-reclaim",
                       "ok mid-body", "ok mid-published"):
            self.assertIn(needle, output, "positive: missing %s:\n%s" % (needle, output))

    def test_positive_self_loop_permanent(self) -> None:
        for lane in ("acquire", "fast"):
            with self.subTest(lane=lane):
                code, output = self._run_main(
                    "ghcjvm.rts.W189ThunkUpdateBhDriver", lane)
                self.assertEqual(code, 0, "positive: driver failed %s:\n%s" % (lane, output))
                for needle in ("ok self-raise", "ok self-indirect",
                               "ok self-no-self-publish", "ok self-reraise"):
                    self.assertIn(needle, output,
                                  "positive: missing %s (%s):\n%s" % (needle, lane, output))

    def test_positive_fast_lane_green(self) -> None:
        code, output = self._run_main("ghcjvm.rts.W189ThunkUpdateBhDriver", "fast")
        self.assertEqual(code, 0, "positive: fast lane failed:\n" + output)
        self.assertIn("skip hammer-single-carrier", output,
                      "positive: fast lane must skip the hammer:\n" + output)
        for needle in ("ok share-enter", "ok wake-share", "ok susp-intact",
                       "ok mid-published"):
            self.assertIn(needle, output, "positive: missing %s:\n%s" % (needle, output))

    # ---- negative (-) ----

    def _negative_output(self, lane: str = "acquire") -> str:
        code, output = self._run_main("ghcjvm.rts.W189ThunkUpdateBhDriver", lane)
        self.assertEqual(code, 0, "negative: driver failed %s:\n%s" % (lane, output))
        return output

    def test_negative_foreign_claim_preserved(self) -> None:
        for lane in ("acquire", "fast"):
            with self.subTest(lane=lane):
                output = self._negative_output(lane)
                for needle in ("ok foreign-claimed", "ok foreign-died",
                               "ok foreign-reclaimed", "ok foreign-settled",
                               "ok foreign-owner"):
                    self.assertIn(needle, output,
                                  "negative: missing %s (%s):\n%s" % (needle, lane, output))

    def test_negative_published_fence_and_faults(self) -> None:
        output = self._negative_output()
        for needle in ("ok fence-claimed", "ok fence-counted", "ok fence-intact",
                       "ok nonthunk-fault", "ok noop-empty", "ok noop-null"):
            self.assertIn(needle, output, "negative: missing %s:\n%s" % (needle, output))

    def test_negative_no_test_name_special_casing(self) -> None:
        for path in (THUNK, UPDATE, JRNL):
            code_text = _code_text(path)
            self.assertNotIn("w189", code_text,
                             "negative: %s branches on the test name" % path.name)
            self.assertNotIn("W189", code_text,
                             "negative: %s branches on the test name" % path.name)

    def test_negative_no_broken_shapes(self) -> None:
        self.assertNotIn("Object current = STATE_OR_PAYLOAD.getAcquire(this);\n"
                         "      publish(current);",
                         self.thunk_src,
                         "negative: unguarded ABA re-publish shape present")
        self.assertIn("if (current == UNEVAL_SENTINEL",
                      self.thunk_src,
                      "negative: ABA non-value guard missing")
        self.assertIn("if (e.thunk.revertBlackholeIfOwner(e.prevOwner))",
                      self.jrnl_src,
                      "negative: witness call missing from journal revert")


if __name__ == "__main__":
    unittest.main()

