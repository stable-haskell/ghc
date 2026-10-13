// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Focused check for the GC-trace accessors (Goal 0024 weak family).
 * Each U-* ask site gets a shape probe: the accessor returns the
 * documented data without mutating or consuming the source.
 */
public final class WeakAccessorsCheck {
  private static int failures;

  private static void check(String name, boolean condition, String detail) {
    if (condition) {
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static final class NeverCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during accessors check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  public static void main(String[] args) {
    thunkEnv();
    apStackFrames();
    fiberPending();
    stableEnum();
    cafEnum();
    mvarPeek();
    stmTxnLog();
    if (failures != 0) {
      System.out.println("weak-accessors-cases FAILED: " + failures);
      System.exit(1);
    }
    System.out.println("weak-accessors-cases PASS");
  }

  private static void thunkEnv() {
    Object a = new Object();
    Object b = new Object();
    Thunk t = new Thunk(Info.thunk(new NeverCode(), 0, "env"), new long[] {7L}, new Object[] {a, b});
    check("thunk.refs", t.refs().length == 2 && t.refs()[0] == a && t.refs()[1] == b, "refs");
    check("thunk.words", t.words().length == 1 && t.words()[0] == 7L, "words");
    check("thunk.owner-null", t.blackholeOwner() == null, "owner");
  }

  private static void apStackFrames() {
    ApStack.FrameSnap snap =
        new ApStack.FrameSnap(Info.thunk(new NeverCode(), 0, "s"), new long[0], new Object[] {new Object()});
    ApStack stack = new ApStack(List.of(snap));
    check("apstack.frames", stack.frames().size() == 1 && stack.frames().get(0) == snap, "frames");
  }

  private static void fiberPending() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    HsException e1 = new HsException("t1", new Object());
    HsException e2 = new HsException("t2", new Object());
    f.enqueueAsync(new AsyncReq(1L, e1, "s1"));
    f.enqueueAsync(new AsyncReq(2L, e2, "s2"));
    List<AsyncReq> snap = f.pendingAsyncSnapshot();
    check("fiber.pending-size", snap.size() == 2 && snap.size() == f.pendingAsyncCount(), "size");
    check("fiber.pending-content",
        snap.get(0).exception == e2 && snap.get(1).exception == e1, "newest-first");
    check("fiber.pending-nondrain", f.pendingAsyncCount() == 2, "count");
  }

  private static void stableEnum() {
    StableTable table = new StableTable();
    Object keep = new Object();
    StableTable.StablePtr p1 = table.mkPtr(keep);
    StableTable.StablePtr p2 = table.mkPtr(new Object());
    table.free(p2.id);
    List<StableTable.StablePtr> live = table.livePtrs();
    check("stable.live", live.size() == 1 && live.get(0) == p1 && live.get(0).referent == keep, "live");
  }

  private static void cafEnum() {
    CafRegistry reg = new CafRegistry();
    Object c1 = new Object();
    Object c2 = new Object();
    reg.putIfAbsent("k1", c1);
    reg.putIfAbsent("k2", c2);
    List<Object> cells = reg.cellsSnapshot();
    check("caf.cells", cells.size() == 2 && cells.contains(c1) && cells.contains(c2), "cells");
  }

  private static void mvarPeek() {
    MVar m = new MVar();
    check("mvar.peek-empty", m.peekTrace() == null, "empty");
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    Object v = new Object();
    f.r[1] = v;
    int st = m.tryPut(f);
    check("mvar.peek-full", st == Abi.CONTINUE && m.peekTrace() == v, "full");
    check("mvar.peek-nonconsuming", m.isFull() && m.peekTrace() == v, "still-full");
  }

  private static void stmTxnLog() {
    List<String> trace = new ArrayList<>();
    StmTxn txn = new StmTxn(trace);
    TVar tv = new TVar("w0", trace);
    TVar tv2 = new TVar("r0", trace);
    Object w = new Object();
    txn.write(tv, w);
    Object r = txn.read(tv2);
    check("stm.writes", txn.writesSnapshot().size() == 1 && txn.writesSnapshot().get(tv) == w, "writes");
    check("stm.reads", txn.readsSnapshot().containsKey(tv2) && r.equals("r0"), "reads");
    StmTxn child = txn.beginOrElse();
    check("stm.parent", child.parent() == txn, "parent");
    check("stm.child-empty",
        child.readsSnapshot().isEmpty() && child.writesSnapshot().isEmpty(), "child");
  }
}
