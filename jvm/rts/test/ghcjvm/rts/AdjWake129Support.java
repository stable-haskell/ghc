// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import ghcjvm.rts.AdjWake129Codes.Cont;
import ghcjvm.rts.AdjWake129Codes.DelayLeaf;
import ghcjvm.rts.AdjWake129Codes.Nest;
import ghcjvm.rts.AdjWake129Codes.Sink;
import java.util.function.BooleanSupplier;

/**
 * Harness for the fib129 wake checks: real adjustor stubs, a REAL timer
 * service attached before dispatch (the capability carrier's ingress
 * polls {@code fireDue} on every step), and the bound-carrier chain
 * starter. Code bodies live in {@link AdjWake129Codes}.
 */
final class AdjWake129Support {
  private AdjWake129Support() {}

  interface Case {
    void run() throws Throwable;
  }

  /** Run one case, printing the ok/FAIL line the python triad pins. */
  static boolean runOne(String name, Case body) {
    try {
      body.run();
      System.out.println("ok " + name);
      return true;
    } catch (Throwable t) {
      System.out.println("FAIL " + name + " :: " + t);
      t.printStackTrace(System.out);
      return false;
    }
  }

  /** Print the per-main summary line; exit-code verdict is the caller's. */
  static void summary(String tag, int passed, int failed) {
    System.out.println(tag + " passed=" + passed + " failed=" + failed);
  }

  static void req(boolean condition, String detail) {
    if (!condition) {
      throw new AssertionError(detail);
    }
  }

  static Addr adjustor(Code code) {
    Pap pap = Pap.ofFunction(code.info(0));
    StableTable.StablePtr hptr = StableTable.RUNTIME.mkPtr(pap);
    byte[] bytes = new byte[] {(byte) 'L', (byte) 'L', 0};
    NativeSegment seg = new NativeSegment(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      seg.setByte(i, bytes[i]);
    }
    Object stub = MallocOps.invokeForeign("createAdjustor", "addr,addr,addr->addr",
        new Object[] {hptr, 0L, Addr.nativeAddr(seg, 0)});
    req(stub instanceof Addr, "createAdjustor answered " + stub);
    return (Addr) stub;
  }

  static void freeQuietly(Addr stub) {
    try {
      MallocOps.freeHaskellFunPtr(stub);
    } catch (RuntimeException ignored) {
    }
  }

  static void freeAll(Addr[] stubs) {
    for (Addr s : stubs) {
      if (s != null) {
        freeQuietly(s);
      }
    }
  }

  /** Scheduler with a REAL timer service attached before any dispatch. */
  static Scheduler timed() {
    Scheduler sch = new Scheduler(1);
    sch.attachTimers(new TimerService(TimerService.Mode.REAL, sch.trace));
    return sch;
  }

  /** Step capability 0 until {@code done} or the deadline passes. */
  static void pump(Scheduler sch, long ms, BooleanSupplier done) {
    long end = System.nanoTime() + ms * 1_000_000L;
    while (System.nanoTime() < end && !done.getAsBoolean()) {
      sch.stepCapability(0);
      try {
        Thread.sleep(2L);
      } catch (InterruptedException e) {
        throw new AssertionError(e);
      }
    }
  }

  /** Wait until the leaf is parked on its timer handle. */
  static void awaitBlocked(DelayLeaf leaf, Scheduler sch) {
    pump(sch, 10000L, () -> leaf.seen != null
        && leaf.seen.blockedOn instanceof TimerService.Handle
        && leaf.seen.state == FiberState.BLOCKED);
    req(leaf.seen != null
            && leaf.seen.blockedOn instanceof TimerService.Handle
            && leaf.seen.state == FiberState.BLOCKED,
        "leaf never blocked on timer, calls=" + leaf.calls.get());
  }

  /**
   * Start the callback chain on a bound carrier thread: outer nest, then
   * (optionally) one more nest level, then the delay leaf. Returns the
   * carrier thread; adjustor stubs land in {@code stubsOut}.
   */
  static Thread startChain(Scheduler sch, Sink sink, DelayLeaf leaf,
      boolean twoLevels, Addr[] stubsOut) {
    Cont outerCont = new Cont();
    outerCont.sink = sink;
    Nest outer = new Nest();
    outer.cont = outerCont;
    Addr leafStub = adjustor(leaf);
    stubsOut[0] = leafStub;
    if (twoLevels) {
      Nest inner = new Nest();
      inner.cont = new Cont();
      inner.next = leafStub;
      Addr innerStub = adjustor(inner);
      stubsOut[1] = innerStub;
      outer.next = innerStub;
    } else {
      outer.next = leafStub;
    }
    Fiber parent = sch.newFiber(0);
    sch.block(parent);
    ThreadOps.ForkOsThread assoc =
        ThreadOps.forkOS_createThread(parent, outer.info(0));
    assoc.carrier().start();
    return assoc.carrier();
  }

  static HsException boom() {
    return new HsException(HsException.USER, "adjwake129-boom");
  }

  /** Fresh fiber behind a continue-resume frame (direct-call seam). */
  static Fiber parkable(Scheduler sch) {
    Fiber f = sch.newFiber(0);
    f.next = ContinueResume.frame();
    return f;
  }
}
