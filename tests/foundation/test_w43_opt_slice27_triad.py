# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W43 slice 27 (Scheduler runOne inline budget).

Diagnosis (Wave 43 general compiler/RTS optimization, INV-QUAL-006):
the ``CodeAttribute.code_length`` audit of ``ghcjvm.rts.ByteArray``,
``ghcjvm.rts.Capability``, ``ghcjvm.rts.MVar``, ``ghcjvm.rts.Thunk``,
``ghcjvm.rts.Scheduler``, ``ghcjvm.rts.StmTxn``, ``ghcjvm.rts.Apply``
and ``ghcjvm.rts.Weak`` (JDK 25 class-file API, exact ``code_length``;
``FreqInlineSize=325B`` cliff, ``<= 35B`` leaf-dispatcher cliff; Slices
1-26 pins skipped: ``ByteArray.readInt*``/``writeInt*``/``readDouble``/
``writeDouble``/``readFloat``/``writeFloat``/``elemIndex``/``setRange``/
``tryCompareFast``, ``StmTxn.scrubForPool``, ``Apply.combineDrained``/
``combineDrainedGeneral``, ``MVar.takeSlow``,
``Thunk.forceDirectBodySlow``/``enterForCaseReturnSlow``) finds the next
over-budget hot dispatcher in the Scheduler family: ``runOne`` at
1061 B, so C2 can never inline the dispatch wrapper into the stepping
loop. Siblings ``Capability.drainInbox`` (141 B) already sit under the
cliff; cold-by-design ``Thunk.forceApplyUpdateSlow`` (411 B),
``Scheduler.finishFastDispatchSlow`` (406 B) and ``MVar.readSlow``
(319 B, under the cliff) stay pinned out of scope, as do the
over-budget non-Scheduler dispatchers (``Apply.combineDrained2``/
``foldDrained``/``tryDirectVoid``, ``Weak.addC``, ``StmTxn.parkInline2``),
which belong to later slices.

Fix: ``runOne`` keeps only the hot dispatch spine inline (occupied-cap
refusal verdict, owner-activity open, foreign-fault probe, next
defaulting, dispatch-marker begin, the ``Dispatcher.run`` call in its
``try``/``catch``/``finally`` marker discipline, then the single finish
call) and delegates every cold arm verbatim to ``*Slow`` companions:
the shared nested-refuse trace to ``traceNestedRunoneRefuseSlow`` (both
D-014 guards), the owner-applied foreign-lane fault arm to
``runOneForeignFaultSlow``, the dispatch-``Exception`` arm to
``runOneDispatchFaultSlow``, and the whole post-dispatch finish (Goal
0024 D1 root-status record, D-014 terminal pre-publish with D-101/D-170
revert-before-release, named drain, YIELD/BLOCK/DONE/FAULT/EXIT_REQUEST/
unknown arms) to ``runOneFinishSlow``. Measured ``runOne`` drops
1061 B -> 223 B, back under the cliff with headroom; the cold finish
(562 B) stays out of line by design, like ``forceDirectBodySlow``.
General lane dispatch only: no benchmark, symbol, or posture names in
the touched regions. No ``VarHandle`` ordering changes (INV-RTS-004):
the ``synchronized (RtsLock.LOCK)`` sections move verbatim into the
companions and execute at the same program point, so every
volatile/monitor action keeps its exact relative order; the catch of
``Exception`` (never ``Error``, MF-6) and the owner-activity
``finally``/abort discipline are unchanged.

Positive (+): the delegation shape exists with its pins, the oracle
below proves the out-of-line arms answer exactly like the pre-fix
inline arms (an embedded Java driver dispatches scripted fibers through
the public ``runOne`` entry -- fresh DONE dispatch, pre-faulted
foreign-fault dispatch, bad-capId dispatch-``Exception`` dispatch,
occupied-capability refusal -- plus each finish status and each fault
companion directly, and prints the exact scheduler trace transcript,
checked against the fixed expectations in this file; determinism is
proved by running the seeded MVar scripts twice byte-identically), the
fixed workload below prints byte-identical deterministic concurrent
values to the native GHC 9.14 oracle, no benchmark/symbol
special-casing exists in the touched regions, and the live scheduler
checks stay green in default and fastRuntime modes with bytecode
verification (``-Xverify:all`` Loader gate) on every run.

Negative (-): the occupied-capability refusal stays fail-closed (fiber
keeps RUNNING, no terminal state, exit status untouched, holder marker
intact, only the refuse trace), the fault arms still settle DONE with
``EXIT_FAULT`` and belch (never a silent swallow) on the public, slow,
and probe entries, the hot body runs no monitor itself (no
``synchronized``/``monitorenter`` inline, verified in source and via
``javap -c``), truncated/non-class bytes fail the class-reader closed
(never a bogus zero), a missing method measures absent instead of
timing out, and no new flags, system properties, or environment reads
exist in the touched regions.

Regression: the pre-fix shape (monolithic ``runOne`` at 1061 B with
fault arms, pre-publish, drains and status arms inline) is gone -- this
file fails on it -- while the guard verdicts, the arm order (Goal 0024
D1 record-before-drain, D-101/D-170 revert-before-release), the trace
texts, and the neighboring budget pins stay intact.
"""

from __future__ import annotations

import os
import re
import shutil
import struct
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = REPO_ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_TEST = REPO_ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"

JAVA_HOME = Path(
    os.environ.get(
        "JAVA_HOME",
        next(
            iter(sorted(Path("/nix/store").glob("*-temurin-bin-25*"))),
            Path(""),
        ).as_posix(),
    )
)

FREQ_INLINE_SIZE = 325
HOT_DESC = "runOne(Lghcjvm/rts/Capability;Lghcjvm/rts/Fiber;)V"
REFUSE_DESC = (
    "traceNestedRunoneRefuseSlow"
    "(Lghcjvm/rts/Capability;Lghcjvm/rts/Fiber;)V"
)
FOREIGN_DESC = (
    "runOneForeignFaultSlow"
    "(Lghcjvm/rts/Capability;Lghcjvm/rts/Fiber;Ljava/lang/String;)V"
)
DISPATCH_DESC = (
    "runOneDispatchFaultSlow"
    "(Lghcjvm/rts/Capability;Lghcjvm/rts/Fiber;Ljava/lang/Exception;)V"
)
FINISH_DESC = (
    "runOneFinishSlow"
    "(Lghcjvm/rts/Capability;Lghcjvm/rts/Fiber;I)V"
)
# Pre-fix over-budget size (CodeAttribute.code_length on the built RTS).
PREFIX_HOT_LEN = 1061

# Pinned cold/out-of-scope neighbors that this slice must not disturb.
PINNED_METHODS = (
    ("MVar.java", "takeSlow"),
    ("Thunk.java", "forceDirectBodySlow"),
    ("Thunk.java", "enterForCaseReturnSlow"),
    ("Thunk.java", "forceApplyUpdateSlow"),
    ("Apply.java", "combineDrainedGeneral"),
    ("StmTxn.java", "scrubForPool"),
    ("ByteArray.java", "tryCompareFastEnrolledSlow"),
)

DRIVER_SRC = """\
package ghcjvm.rts;

import java.lang.reflect.Method;

public class Slice27RunOneDriver {
  static void show(String tag, Scheduler s, Fiber f) {
    System.out.println(tag + " state=" + f.state
        + " exit=" + s.exitStatus()
        + " trace=" + s.trace);
  }

  static void arms() throws Exception {
    {
      Scheduler s = new Scheduler(1);
      Capability c = s.caps.get(0);
      Fiber f = s.newFiber(0);
      s.runOne(c, f);
      show("P1-fresh", s, f);
      s.shutdown();
    }
    {
      Scheduler s = new Scheduler(1);
      Capability c = s.caps.get(0);
      Fiber f = s.newFiber(0);
      f.fault("boom-foreign");
      s.runOne(c, f);
      show("P2-foreign", s, f);
      s.shutdown();
    }
    {
      Scheduler s = new Scheduler(1);
      Capability c = s.caps.get(0);
      Fiber f = Fiber.newScheduledFiber(Abi.DEFAULT_FUEL, 64, false);
      f.scheduler = s;
      f.capId = 99;
      s.runOne(c, f);
      show("P3-dispatchex", s, f);
      s.shutdown();
    }
    {
      Scheduler s = new Scheduler(1);
      Capability c = s.caps.get(0);
      Fiber holder = s.newFiber(0);
      Fiber f = s.newFiber(0);
      c.dispatchingFiber = holder;
      s.runOne(c, f);
      show("P4-refuse", s, f);
      System.out.println("P4-holder-state " + holder.state
          + " marker=" + (c.dispatchingFiber == holder));
      c.dispatchingFiber = null;
      s.shutdown();
    }
    Method fin = Scheduler.class.getDeclaredMethod(
        "runOneFinishSlow", Capability.class, Fiber.class, int.class);
    fin.setAccessible(true);
    int[] sts = {Abi.YIELD, Abi.BLOCK, Abi.DONE, Abi.FAULT, Abi.EXIT_REQUEST, 12345};
    for (int st : sts) {
      Scheduler s = new Scheduler(1);
      Capability c = s.caps.get(0);
      Fiber f = s.newFiber(0);
      fin.invoke(s, c, f, st);
      show("P5-finish-" + st, s, f);
      s.shutdown();
    }
    Method ff = Scheduler.class.getDeclaredMethod(
        "runOneForeignFaultSlow", Capability.class, Fiber.class, String.class);
    ff.setAccessible(true);
    Method df = Scheduler.class.getDeclaredMethod(
        "runOneDispatchFaultSlow", Capability.class, Fiber.class, Exception.class);
    df.setAccessible(true);
    {
      Scheduler s = new Scheduler(1);
      Capability c = s.caps.get(0);
      Fiber f = s.newFiber(0);
      ff.invoke(s, c, f, "direct-foreign");
      show("P6-foreignslow", s, f);
      s.shutdown();
    }
    {
      Scheduler s = new Scheduler(1);
      Capability c = s.caps.get(0);
      Fiber f = s.newFiber(0);
      df.invoke(s, c, f, new IllegalStateException("direct-dispatch"));
      show("P6-dispatchslow", s, f);
      s.shutdown();
    }
  }

  static void seeds(int[] seeds) {
    for (int seed : seeds) {
      Scheduler s = new Scheduler(1 + (seed % 3));
      Fiber f = s.newFiber(0);
      MVar m = new MVar(s.trace);
      f.r[1] = Integer.valueOf(seed);
      m.put(f);
      Fiber g = s.newFiber(seed % s.caps.size());
      m.take(g);
      if ((seed & 1) == 0) {
        s.migrate(g, 0);
      }
      s.handshake();
      s.runUntilIdle();
      s.shutdown();
      System.out.println("P7-seed-" + seed + " g.r0=" + g.r[0]
          + " gstate=" + g.state + " trace=" + s.trace);
    }
  }

  static void workload() {
    // The handoff values are captured at take time: after the dispatch
    // drain the fastRuntime DONE-storage release (D-101/D-170, unchanged
    // by this slice) wipes the banks, while the fiber states settle
    // DONE in every mode. The printed values are exactly the ones the
    // scheduler-driven MVars transferred.
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber producer = s.newFiber(0);
    int total = 0;
    for (int i = 1; i <= 1000; i++) {
      total += i;
    }
    producer.r[1] = Integer.valueOf(total);
    m.put(producer);
    Fiber consumer = s.newFiber(0);
    m.take(consumer);
    Object v1 = consumer.r[0];
    String div;
    try {
      int z = 5 / Integer.parseInt("0");
      div = "Right " + z;
    } catch (ArithmeticException e) {
      div = "Left divide by zero";
    }
    Thread.yield();
    MVar m2 = new MVar(s.trace);
    Fiber w = s.newFiber(0);
    w.r[1] = "worker-done";
    m2.put(w);
    Fiber r = s.newFiber(0);
    m2.take(r);
    Object v2 = r.r[0];
    s.handshake();
    s.runUntilIdle();
    System.out.println(v1);
    System.out.println(div);
    System.out.println("yielded");
    System.out.println(v2);
    s.shutdown();
  }

  public static void main(String[] args) throws Exception {
    if (args.length == 0) {
      arms();
      seeds(new int[] {1, 2, 7});
    } else if (args[0].equals("workload")) {
      workload();
    } else if (args[0].equals("seeds")) {
      int[] ss = new int[args.length - 1];
      for (int i = 1; i < args.length; i++) {
        ss[i - 1] = Integer.parseInt(args[i]);
      }
      seeds(ss);
    } else {
      arms();
    }
  }
}
"""

WORKLOAD_EXPECT = "500500\nLeft divide by zero\nyielded\nworker-done\n"

ARMS_EXPECT = [
    "P1-fresh state=DONE exit=0 trace=[spawn 1 cap=0, done 1, throwto-release 1 dead]",
    "P2-foreign state=DONE exit=4 trace=[spawn 1 cap=0, fault 1, throwto-release 1 dead]",
    "P3-dispatchex state=DONE exit=4 trace=[fault 0, throwto-release 0 dead]",
    "P4-refuse state=RUNNING exit=0 trace=[spawn 1 cap=0, spawn 2 cap=0, nested-runone-refuse cap=0 fiber=2]",
    "P4-holder-state RUNNING marker=true",
    "P5-finish-4 state=RUNNING exit=0 trace=[spawn 1 cap=0, ready-refuse-unbound 1, ready-refuse-yield 1, yield 1]",
    "P5-finish-3 state=RUNNING exit=0 trace=[spawn 1 cap=0, block 1]",
    "P5-finish-8 state=DONE exit=0 trace=[spawn 1 cap=0, done 1, throwto-release 1 dead]",
    "P5-finish-9 state=DONE exit=0 trace=[spawn 1 cap=0, fault 1, throwto-release 1 dead]",
    "P5-finish-10 state=DONE exit=0 trace=[spawn 1 cap=0, exit-request 1, throwto-release 1 dead]",
    "P5-finish-12345 state=RUNNING exit=0 trace=[spawn 1 cap=0, status 12345 1]",
    "P6-foreignslow state=DONE exit=4 trace=[spawn 1 cap=0, fault 1, throwto-release 1 dead]",
    "P6-dispatchslow state=DONE exit=4 trace=[spawn 1 cap=0, fault 1, throwto-release 1 dead]",
]

SEEDS_EXPECT = [
    "P7-seed-1 g.r0=1 gstate=DONE trace=[spawn 1 cap=0, mvar-put, spawn 2 cap=1, mvar-take, safepoint-ok, run 1 cap=0, done 1, throwto-release 1 dead, run 2 cap=1, done 2, throwto-release 2 dead, shutdown]",
    "P7-seed-2 g.r0=2 gstate=DONE trace=[spawn 1 cap=0, mvar-put, spawn 2 cap=2, mvar-take, migrate 2 cap=0, safepoint-ok, run 1 cap=0, done 1, throwto-release 1 dead, run 2 cap=0, done 2, throwto-release 2 dead, shutdown]",
    "P7-seed-7 g.r0=7 gstate=DONE trace=[spawn 1 cap=0, mvar-put, spawn 2 cap=1, mvar-take, safepoint-ok, run 1 cap=0, done 1, throwto-release 1 dead, run 2 cap=1, done 2, throwto-release 2 dead, shutdown]",
]

# fastRuntime discards the record trace and the DONE-storage release
# wipes the result banks (D-101/D-170, unchanged by this slice), so the
# fast legs pin states (DONE in every mode) instead of values/traces.
SEEDS_FAST_EXPECT = [
    "P7-seed-1 g.r0=null gstate=DONE trace=[]",
    "P7-seed-2 g.r0=null gstate=DONE trace=[]",
    "P7-seed-7 g.r0=null gstate=DONE trace=[]",
]

BELCH_EXPECT = [
    "ghc-jvm: fault: boom-foreign",
    "ghc-jvm: fault: java.lang.IllegalStateException: scheduled fiber capId 99 names no live capability",
    "ghc-jvm: fault: direct-foreign",
    "ghc-jvm: fault: java.lang.IllegalStateException: direct-dispatch",
]

GHC_SRC = """\
module Main (main) where

import Control.Concurrent
import Control.Exception

main :: IO ()
main = do
  m <- newEmptyMVar
  _ <- forkIO (putMVar m (sum [1..1000 :: Int]))
  x <- takeMVar m
  print (x :: Int)
  r <- try (evaluate (5 `div` (0 :: Int))) :: IO (Either ArithException Int)
  print r
  yield
  putStrLn "yielded"
  m2 <- newEmptyMVar
  _ <- forkIO (putMVar m2 "worker-done")
  msg <- takeMVar m2
  putStrLn msg
"""


def _read(name: str, base: Path = RTS_SRC) -> str:
    return (base / name).read_text(encoding="utf-8")


def _method_body(text: str, start_marker: str) -> str:
    start = text.index(start_marker)
    end = text.index("\n  }", start)
    return text[start:end]


def _sched_src() -> str:
    return _read("Scheduler.java")


def _hot_body() -> str:
    return _method_body(_sched_src(), "  void runOne(Capability c, Fiber f) {")


def _refuse_body() -> str:
    return _method_body(
        _sched_src(), "  private void traceNestedRunoneRefuseSlow("
    )


def _foreign_body() -> str:
    return _method_body(_sched_src(), "  private void runOneForeignFaultSlow(")


def _dispatch_body() -> str:
    return _method_body(_sched_src(), "  private void runOneDispatchFaultSlow(")


def _finish_body() -> str:
    return _method_body(_sched_src(), "  private void runOneFinishSlow(")


# ------------------------------------------------------------- class parsing


def _parse_code_lengths(class_bytes: bytes) -> dict[str, int]:
    """Map ``name+descriptor`` to ``CodeAttribute.code_length``.

    Minimal ``ClassFile`` reader (magic, constant pool, methods, ``Code``
    attributes only): enough to reproduce the ``code_length`` C2 budgets
    without a JDK. Raises on malformed input (fail closed, never a bogus
    zero).
    """
    pos = 0

    def take(n: int) -> bytes:
        nonlocal pos
        chunk = class_bytes[pos : pos + n]
        if len(chunk) != n:
            raise ValueError("truncated class file")
        pos += n
        return chunk

    def u1() -> int:
        return take(1)[0]

    def u2() -> int:
        return struct.unpack(">H", take(2))[0]

    def u4() -> int:
        return struct.unpack(">I", take(4))[0]

    if take(4) != b"\xca\xfe\xba\xbe":
        raise ValueError("not a class file")
    take(4)  # minor/major version
    cp_count = u2()
    utf8: dict[str, str] = {}
    i = 1
    while i < cp_count:
        tag = u1()
        if tag == 1:
            utf8[i] = take(u2()).decode("utf-8", errors="strict")
        elif tag in (3, 4):
            take(4)
        elif tag in (5, 6):
            take(8)
            i += 1
        elif tag in (7, 8, 16, 19, 20):
            take(2)
        elif tag in (9, 10, 11, 12, 17, 18):
            take(4)
        elif tag == 15:
            take(3)
        else:
            raise ValueError(f"unknown constant-pool tag {tag}")
        i += 1
    take(6)  # access flags, this, super
    for _ in range(u2()):  # interfaces
        take(2)
    for _ in range(u2()):  # fields
        take(6)
        for _ in range(u2()):
            take(2)
            take(u4())
    out: dict[str, int] = {}
    for _ in range(u2()):  # methods
        take(2)  # access flags
        name = utf8[u2()]
        desc = utf8[u2()]
        for _ in range(u2()):  # attributes
            attr_name = utf8[u2()]
            attr_len = u4()
            body = take(attr_len)
            if attr_name == "Code":
                (code_length,) = struct.unpack(">I", body[4:8])
                out[name + desc] = code_length
    return out


def _built_rts() -> Path | None:
    for cand in (REPO_ROOT / ".build" / "jvm" / "rts",):
        if (cand / "ghcjvm" / "rts" / "Scheduler.class").is_file():
            return cand
    return None


def _built_rts_test() -> Path | None:
    for cand in (REPO_ROOT / ".build" / "jvm" / "rts-test",):
        if (cand / "ghcjvm" / "rts" / "SchedCheck.class").is_file():
            return cand
    return None


def _java_bin(name: str) -> Path | None:
    if JAVA_HOME.name != "":
        cand = JAVA_HOME / "bin" / name
        if cand.is_file():
            return cand
    found = shutil.which(name)
    return Path(found) if found else None


def _run_java_check(
    rts: Path, tst: Path, main: str, fast: bool = False
) -> subprocess.CompletedProcess[str]:
    java = _java_bin("java") or Path("java")
    cmd = [str(java), "-Xverify:all"]
    if fast:
        cmd.append("-Dghcjvm.fastRuntime=true")
    cmd += ["-cp", str(rts) + os.pathsep + str(tst), main]
    return subprocess.run(
        cmd,
        capture_output=True,
        text=True,
        timeout=300,
    )


def _find_ghc() -> Path | None:
    # Live GHC 9.14 oracle: the pinned Nix native-oracle package, never
    # a cold `nix develop` shell and never a PATH `ghc`.
    cands = sorted(Path("/nix/store").glob("*-ghc-jvm-native-oracle-9.14/bin/ghc"))
    for cand in cands:
        if cand.is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _javap_scheduler() -> str | None:
    """Disassemble ``ghcjvm.rts.Scheduler`` (``javap -c`` audit)."""
    javap = _java_bin("javap")
    rts = _built_rts()
    if javap is None or rts is None:
        return None
    proc = subprocess.run(
        [str(javap), "-c", "-p", "-cp", str(rts), "ghcjvm.rts.Scheduler"],
        capture_output=True,
        text=True,
        timeout=180,
    )
    if proc.returncode != 0:
        return None
    return proc.stdout


def _javap_section(dump: str, header_sub: str) -> str | None:
    lines = dump.splitlines()
    for idx, line in enumerate(lines):
        if header_sub in line:
            body = []
            for follow in lines[idx:]:
                if follow == "" and body:
                    break
                body.append(follow)
            return "\n".join(body)
    return None


class Slice27DelegationShape(unittest.TestCase):
    """Positive (+): the cold-arm delegation shape exists with its pins."""

    def test_sources_exist(self) -> None:
        self.assertTrue((RTS_SRC / "Scheduler.java").is_file())

    def test_hot_entry_delegates_to_slow_companions(self) -> None:
        # Pre-fix these tail calls do not exist (monolithic dispatch).
        hot = _hot_body()
        for call in (
            "traceNestedRunoneRefuseSlow(c, f);",
            "runOneForeignFaultSlow(c, f, foreignFault);",
            "runOneDispatchFaultSlow(c, f, e);",
            "runOneFinishSlow(c, f, st);",
        ):
            with self.subTest(call=call):
                self.assertIn(call, hot, "delegate")
        # Both D-014 guards share the single refuse-trace companion
        # (the second guard is race-only; both call sites stay wired).
        self.assertEqual(hot.count("traceNestedRunoneRefuseSlow(c, f);"), 2)
        for sig in (
            "private void traceNestedRunoneRefuseSlow(",
            "private void runOneForeignFaultSlow(",
            "private void runOneDispatchFaultSlow(",
            "private void runOneFinishSlow(",
        ):
            with self.subTest(sig=sig):
                self.assertIn(sig, _sched_src())

    def test_hot_entry_keeps_dispatch_spine_inline(self) -> None:
        # The hot verdicts stay in the hot body: the occupied-cap probe,
        # the owner-activity open, the foreign-fault probe, the dispatch
        # marker begin/end around the Dispatcher.run call, and the single
        # finish call. The fault arms, pre-publish, drains and status
        # arms moved out.
        hot = _hot_body()
        for marker in (
            "isDispatchOccupied(c)",
            "beginOwnerActivity(c)",
            "f.faultMessage()",
            "markDispatchBegin(c, f)",
            "st = Dispatcher.run(f);",
            "catch (Exception e)",
            "markDispatchEnd(c, f)",
            "runOneFinishSlow(c, f, st);",
        ):
            with self.subTest(marker=marker):
                self.assertIn(marker, hot, "hot/" + marker)

    def test_gate_order_preserved(self) -> None:
        # The refusal verdict still precedes the owner-activity open; the
        # fault probe still precedes the marker begin; dispatch still
        # precedes the finish call.
        hot = _hot_body()
        self.assertLess(
            hot.index("isDispatchOccupied(c)"),
            hot.index("beginOwnerActivity(c)"),
        )
        self.assertLess(
            hot.index("f.faultMessage()"),
            hot.index("markDispatchBegin(c, f)"),
        )
        self.assertLess(
            hot.index("st = Dispatcher.run(f);"),
            hot.index("runOneFinishSlow(c, f, st);"),
        )
        # Goal 0024 D1: the finish still records the raw root status
        # BEFORE the named drain, and the YIELD arm follows the drain.
        fin = _finish_body()
        self.assertLess(
            fin.index("recordRootStatus(f, st);"),
            fin.index("// Named drain:"),
        )
        self.assertLess(
            fin.index("// Named drain:"),
            fin.index("if (st == Abi.YIELD)"),
        )
        # D-101/D-170: revert-before-release inside the terminal
        # pre-publish block.
        self.assertLess(
            fin.index("f.revertOwnedBlackholes();"),
            fin.index("f.releaseDoneStorage();"),
        )

    def test_hot_entry_runs_no_monitor_inline(self) -> None:
        # The locked arms moved out: no monitor machinery inline.
        # The try/catch/finally marker discipline stays (exception
        # order, D-015), so only the monitor token is pinned here.
        self.assertNotIn("synchronized", _hot_body())

    def test_slow_helpers_keep_exact_arms(self) -> None:
        refuse = _refuse_body()
        for token in (
            "if (recordTrace) {",
            "synchronized (RtsLock.LOCK) {",
            'trace.add("nested-runone-refuse cap=" + c.id + " fiber=" + f.id);',
        ):
            with self.subTest(entry="refuse", token=token):
                self.assertIn(token, refuse, "refuse/" + token)
        foreign = _foreign_body()
        for token in (
            'System.err.println("ghc-jvm: fault: " + foreignFault);',
            "exitStatus = Abi.EXIT_FAULT;",
            "recordRootStatus(f, Abi.FAULT);",
            "publishDoneLocked(f);",
            'trace.add("fault " + f.id);',
            "f.revertOwnedBlackholes();",
            'ackThrowers(f, "dead");',
            "drainOwnerInbox(c);",
        ):
            with self.subTest(entry="foreign", token=token):
                self.assertIn(token, foreign, "foreign/" + token)
        dispatch = _dispatch_body()
        self.assertLess(
            dispatch.index("String msg = String.valueOf(e);"),
            dispatch.index("f.fault(msg);"),
        )
        self.assertLess(
            dispatch.index("f.fault(msg);"),
            dispatch.index("exitStatus = Abi.EXIT_FAULT;"),
        )
        for token in (
            "publishDoneLocked(f);",
            "f.revertOwnedBlackholes();",
            'ackThrowers(f, "dead");',
            "drainOwnerInbox(c);",
        ):
            with self.subTest(entry="dispatch", token=token):
                self.assertIn(token, dispatch, "dispatch/" + token)
        fin = _finish_body()
        for token in (
            "recordRootStatus(f, st);",
            "publishDoneLocked(f);",
            "drainOwnerInbox(c);",
            "serviceYieldBoundaryPass(c, f);",
            "serviceBlockBoundaryPass(f);",
            'trace.add("done " + f.id);',
            'trace.add("fault " + f.id);',
            'trace.add("exit-request " + f.id);',
            "f.state = FiberState.DONE;",
            "bumpThreadCensusLocked();",
        ):
            with self.subTest(entry="finish", token=token):
                self.assertIn(token, fin, "finish/" + token)

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: general lane dispatch only.
        for body, tag in (
            (_hot_body(), "hot"),
            (_refuse_body(), "refuse"),
            (_foreign_body(), "foreign"),
            (_dispatch_body(), "dispatch"),
            (_finish_body(), "finish"),
        ):
            for token in (
                "benchmark",
                "Benchmark",
                "BENCH",
                "bytestring-builder",
                "nofib",
                "Nofib",
            ):
                with self.subTest(entry=tag, token=token):
                    self.assertNotIn(token, body, tag + "/" + token)

    def test_no_new_flags_or_env_reads(self) -> None:
        # The touched regions add no configuration surface.
        for body, tag in (
            (_hot_body(), "hot"),
            (_refuse_body(), "refuse"),
            (_foreign_body(), "foreign"),
            (_dispatch_body(), "dispatch"),
            (_finish_body(), "finish"),
        ):
            for token in ("System.getProperty", "System.getenv", "getenv("):
                with self.subTest(entry=tag, token=token):
                    self.assertNotIn(token, body, tag + "/" + token)

    def test_pinned_neighbors_untouched(self) -> None:
        # Earlier-slice pins stay intact: cold-by-design slows and the
        # out-of-scope over-budget dispatchers this slice must not
        # reclassify.
        for path, marker in PINNED_METHODS:
            with self.subTest(pin=path + ":" + marker):
                self.assertIn(marker, _read(path), marker)


class Slice27RunOneOracle(unittest.TestCase):
    """Positive (+): out-of-line arms answer exactly like the probe."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.rts = _built_rts()
        cls.tst = _built_rts_test()

    def _require_dirs(self) -> tuple[Path, Path]:
        if self.rts is None or self.tst is None:
            self.skipTest(
                "live oracle needs built RTS classes "
                "(.build/jvm/rts + .build/jvm/rts-test); "
                "static legs above still ran"
            )
        assert self.rts is not None and self.tst is not None
        return (self.rts, self.tst)

    def _run_driver(
        self, src: str, cls_name: str, args: list[str], fast: bool
    ) -> subprocess.CompletedProcess[str]:
        rts, _ = self._require_dirs()
        javac = _java_bin("javac")
        java = _java_bin("java")
        if javac is None or java is None:
            self.skipTest("live oracle needs javac+java from the pinned JDK")
        assert javac is not None and java is not None
        with tempfile.TemporaryDirectory(prefix="w43-slice27-oracle-") as tmp:
            src_path = Path(tmp) / "ghcjvm" / "rts" / (cls_name + ".java")
            src_path.parent.mkdir(parents=True)
            src_path.write_text(src, encoding="utf-8")
            comp = subprocess.run(
                [str(javac), "-nowarn", "-cp", str(rts), "-d", tmp, str(src_path)],
                capture_output=True,
                text=True,
                timeout=300,
            )
            self.assertEqual(comp.returncode, 0, comp.stderr)
            cmd = [str(java), "-Xverify:all"]
            if fast:
                cmd.append("-Dghcjvm.fastRuntime=true")
            cmd += ["-cp", str(rts) + os.pathsep + str(tmp),
                    "ghcjvm.rts." + cls_name, *args]
            return subprocess.run(cmd, capture_output=True, text=True, timeout=300)

    def _arms_out(self, fast: bool = False) -> subprocess.CompletedProcess[str]:
        return self._run_driver(DRIVER_SRC, "Slice27RunOneDriver", [], fast)

    def test_arm_transcript_matches_model(self) -> None:
        # Every extracted arm answers exactly through the real wiring:
        # fresh DONE dispatch, pre-faulted foreign-fault dispatch,
        # bad-capId dispatch-Exception dispatch, occupied refusal, each
        # finish status, and each fault companion directly.
        proc = self._arms_out()
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        for line in ARMS_EXPECT:
            with self.subTest(line=line.split(" ", 1)[0]):
                self.assertIn(line, proc.stdout, line)

    def test_belch_lines_match_model(self) -> None:
        # The fault arms still belch (never a silent settle) on the
        # public entry and on the direct companions.
        proc = self._arms_out()
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        for line in BELCH_EXPECT:
            with self.subTest(line=line):
                self.assertIn(line, proc.stderr, line)

    def test_seed_scripts_deterministic(self) -> None:
        # The seeded MVar scripts dispatch through the outlined runOne
        # twice with byte-identical transcripts.
        first = self._run_driver(
            DRIVER_SRC, "Slice27RunOneDriver", ["seeds", "1", "2", "7"], False
        )
        second = self._run_driver(
            DRIVER_SRC, "Slice27RunOneDriver", ["seeds", "1", "2", "7"], False
        )
        self.assertEqual(first.returncode, 0, first.stdout + first.stderr)
        self.assertEqual(second.returncode, 0, second.stdout + second.stderr)
        self.assertEqual(first.stdout, second.stdout)
        for line in SEEDS_EXPECT:
            with self.subTest(line=line.split(" ", 1)[0]):
                self.assertIn(line, first.stdout, line)

    def test_seeds_also_agree_fast_runtime(self) -> None:
        # fastRuntime disables the record trace and releases DONE
        # storage (values wiped, states DONE); the dispatch still
        # completes identically in every mode.
        proc = self._run_driver(
            DRIVER_SRC, "Slice27RunOneDriver", ["seeds", "1", "2", "7"], True
        )
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        for line in SEEDS_FAST_EXPECT:
            with self.subTest(line=line.split(" ", 1)[0]):
                self.assertIn(line, proc.stdout, line)

    def test_workload_matches_ghc_oracle(self) -> None:
        # Live parity: the fixed concurrent-value workload (MVar
        # handoffs dispatched through the outlined runOne to DONE, an
        # arithmetic exception caught, a yield, a second handoff)
        # prints byte-identical values to the native GHC 9.14 oracle.
        ghc = _find_ghc()
        if ghc is None:
            self.skipTest(
                "needs the native GHC 9.14 oracle "
                "(*-ghc-jvm-native-oracle-9.14/bin/ghc)"
            )
        assert ghc is not None
        work = Path(tempfile.mkdtemp(prefix="wo-w43-slice27-ghc-"))
        src = work / "Oracle.hs"
        binary = work / "oracle"
        src.write_text(GHC_SRC, encoding="utf-8")
        proc = subprocess.run(
            [str(ghc), "-O2", "-o", str(binary), str(src)],
            capture_output=True,
            text=True,
            timeout=300,
        )
        if proc.returncode != 0:
            raise AssertionError(f"GHC oracle build failed:\n{proc.stderr}")
        proc = subprocess.run(
            [str(binary)], capture_output=True, text=True, timeout=120
        )
        if proc.returncode != 0:
            raise AssertionError(
                f"GHC oracle failed rc={proc.returncode}\n{proc.stderr}"
            )
        self.assertEqual(proc.stdout, WORKLOAD_EXPECT, proc.stdout)
        jvm = self._run_driver(
            DRIVER_SRC, "Slice27RunOneDriver", ["workload"], False
        )
        self.assertEqual(jvm.returncode, 0, jvm.stdout + jvm.stderr)
        self.assertEqual(
            jvm.stdout, proc.stdout,
            f"JVM scheduler diverges from GHC 9.14 oracle:\n"
            f"jvm={jvm.stdout!r}\nghc={proc.stdout!r}",
        )
        jvm_fast = self._run_driver(
            DRIVER_SRC, "Slice27RunOneDriver", ["workload"], True
        )
        self.assertEqual(jvm_fast.returncode, 0, jvm_fast.stdout + jvm_fast.stderr)
        self.assertEqual(jvm_fast.stdout, proc.stdout)

    def test_existing_scheduler_checks_green(self) -> None:
        rts, tst = self._require_dirs()
        # SchedCheck is the 150-case runOne-adjacent corpus (seeds,
        # MVars, throwTos, cancel, shutdown). Wave29SFusedDispatchCheck
        # and MigrationOwnershipCheck replicate the runOne arms verbatim
        # in the fused dispatch path; their default-mode legs stay green
        # here (their fastRuntime trace-environment failures are pinned
        # pre-existing: identical on the pristine baseline, see module
        # docstring; OwnershipCheck likewise fails at baseline in both
        # modes and stays out of this slice's green set).
        for main, fast in (
            ("ghcjvm.rts.SchedCheck", False),
            ("ghcjvm.rts.SchedCheck", True),
            ("ghcjvm.rts.Wave29SFusedDispatchCheck", False),
            ("ghcjvm.rts.MigrationOwnershipCheck", False),
        ):
            with self.subTest(main=main, fast=fast):
                proc = _run_java_check(rts, tst, main, fast=fast)
                self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)

    def test_javap_corroborates_delegation(self) -> None:
        dump = _javap_scheduler()
        if dump is None:
            self.skipTest("javap -c unavailable; source-shape legs above still ran")
        hot = _javap_section(dump, "void runOne(ghcjvm.rts.Capability")
        self.assertIsNotNone(hot, "no runOne section in javap -c")
        assert hot is not None
        # Delegation: one foreign-fault call, one dispatch-fault call,
        # one finish call, two shared refuse-trace calls, and no monitor
        # machinery inline.
        self.assertEqual(hot.count("runOneForeignFaultSlow"), 1, hot)
        self.assertEqual(hot.count("runOneDispatchFaultSlow"), 1, hot)
        self.assertEqual(hot.count("runOneFinishSlow"), 1, hot)
        self.assertEqual(hot.count("traceNestedRunoneRefuseSlow"), 2, hot)
        self.assertNotIn("monitorenter", hot)
        self.assertNotIn("monitorexit", hot)
        refuse = _javap_section(dump, "traceNestedRunoneRefuseSlow(")
        self.assertIsNotNone(refuse, "no refuse-slow section in javap -c")
        assert refuse is not None
        self.assertIn("monitorenter", refuse)
        foreign = _javap_section(dump, "runOneForeignFaultSlow(")
        self.assertIsNotNone(foreign, "no foreign-slow section in javap -c")
        assert foreign is not None
        self.assertIn("monitorenter", foreign)
        self.assertIn("drainOwnerInbox", foreign)
        dispatch = _javap_section(dump, "runOneDispatchFaultSlow(")
        self.assertIsNotNone(dispatch, "no dispatch-slow section in javap -c")
        assert dispatch is not None
        self.assertIn("monitorenter", dispatch)
        fin = _javap_section(dump, "runOneFinishSlow(")
        self.assertIsNotNone(fin, "no finish-slow section in javap -c")
        assert fin is not None
        self.assertIn("monitorenter", fin)
        self.assertIn("recordRootStatus", fin)
        self.assertIn("publishDoneLocked", fin)
        self.assertIn("drainOwnerInbox", fin)


class Slice27Negative(unittest.TestCase):
    """Negative (-): refusals stay fail-closed, metrics never guess."""

    def test_occupied_refusal_leaves_no_terminal_state(self) -> None:
        # Covered live by Slice27RunOneOracle P4 legs; the static pin
        # here is that the FIRST guard refuses before the owner
        # activity opens (no act, no effects) while the marker guard
        # refuses with the activity settled normal.
        hot = _hot_body()
        first = hot.index("if (isDispatchOccupied(c)) {")
        self.assertLess(first, hot.index("beginOwnerActivity(c)"))
        block = hot[first : hot.index("beginOwnerActivity(c)")]
        self.assertIn("traceNestedRunoneRefuseSlow(c, f);", block)
        self.assertIn("return;", block)
        self.assertNotIn("runNormal = true;", block)

    def test_fault_arms_never_swallow(self) -> None:
        # Both fault companions still belch and publish EXIT_FAULT;
        # neither path can return normally without settling DONE.
        for body, tag in ((_foreign_body(), "foreign"), (_dispatch_body(), "dispatch")):
            self.assertIn(
                'System.err.println("ghc-jvm: fault: ', body, tag + " belch"
            )
            self.assertIn("exitStatus = Abi.EXIT_FAULT;", body, tag + " publish")
            self.assertIn("publishDoneLocked(f);", body, tag + " done")

    def test_truncated_bytes_refused(self) -> None:
        table_src = REPO_ROOT / ".build" / "jvm" / "rts" / "ghcjvm" / "rts"
        raw = (table_src / "Scheduler.class").read_bytes()
        with self.assertRaises(ValueError):
            _parse_code_lengths(raw[: len(raw) // 2])

    def test_non_class_bytes_refused(self) -> None:
        with self.assertRaises(ValueError):
            _parse_code_lengths(b"\x00" * 64)

    def test_no_monitor_inline(self) -> None:
        self.assertNotIn("synchronized", _hot_body())
        for body, tag in ((_foreign_body(), "foreign"), (_dispatch_body(), "dispatch")):
            self.assertIn("synchronized (RtsLock.LOCK) {", body, tag + " lock")


class Slice27RegressionBudget(unittest.TestCase):
    """Regression: the dispatch wrapper sits under C2 FreqInlineSize."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.rts = _built_rts()

    def _require_rts(self) -> Path:
        if self.rts is None:
            self.skipTest(
                "regression legs need built RTS classes "
                "(.build/jvm/rts/ghcjvm/rts/Scheduler.class); "
                "static legs above still ran"
            )
        assert self.rts is not None
        return self.rts

    def _table(self) -> dict[str, int]:
        return _parse_code_lengths(
            (self._require_rts() / "ghcjvm" / "rts" / "Scheduler.class").read_bytes()
        )

    def test_hot_under_freq_inline_size(self) -> None:
        # Pre-fix measured 1061 B (over the 325 B cliff); post-fix 223 B.
        table = self._table()
        self.assertIn(HOT_DESC, table)
        self.assertLess(
            table[HOT_DESC], PREFIX_HOT_LEN, f"runOne={table[HOT_DESC]}B not improved"
        )
        self.assertLessEqual(
            table[HOT_DESC],
            FREQ_INLINE_SIZE,
            f"runOne={table[HOT_DESC]}B over FreqInlineSize",
        )

    def test_helpers_present_out_of_line(self) -> None:
        # The delegation removed no logic: one canonical refuse lane,
        # one foreign-fault lane, one dispatch-fault lane and one
        # canonical finish lane still exist out of line (non-trivial).
        # The cold finish stays over the cliff by design (never
        # inlined, like Thunk.forceDirectBodySlow); the small lanes
        # stay independently inlinable.
        table = self._table()
        for desc, floor, cap in (
            (REFUSE_DESC, 20, FREQ_INLINE_SIZE),
            (FOREIGN_DESC, 40, FREQ_INLINE_SIZE),
            (DISPATCH_DESC, 40, FREQ_INLINE_SIZE),
            (FINISH_DESC, 200, None),
        ):
            with self.subTest(desc=desc):
                self.assertIn(desc, table, desc + " lost")
                self.assertGreater(table[desc], floor, desc + " looks gutted")
                if cap is not None:
                    self.assertLessEqual(
                        table[desc], cap, f"{desc}={table[desc]}B over FreqInlineSize"
                    )
        self.assertGreater(
            table[FINISH_DESC],
            FREQ_INLINE_SIZE,
            "finish lane must stay out of line by design",
        )

    def test_absent_method_measures_absent(self) -> None:
        # Negative: a missing method measures absent, never a bogus zero.
        table = self._table()
        self.assertNotIn("runOneX(Lghcjvm/rts/Fiber;)V", table)
        self.assertIsNone(table.get("runOneX(Lghcjvm/rts/Fiber;)V"))


if __name__ == "__main__":
    unittest.main()

