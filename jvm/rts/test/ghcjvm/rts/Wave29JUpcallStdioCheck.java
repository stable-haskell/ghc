// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.concurrent.atomic.AtomicLong;

/**
 * Wave 29J Gate-1 check: pure FFI upcalls ({@code handleUpcall} /
 * {@code evalUpcallClosure} / {@code invokeForeignExport}) skip redundant
 * {@code fflush(NULL)} calls while keeping entry dirty-marking and conditional
 * exit draining P2-1/P2-3/P2-5 exact.
 */
public final class Wave29JUpcallStdioCheck {
  private Wave29JUpcallStdioCheck() {}

  private static int passed;
  private static int total;

  private static void check(String name, boolean cond, String detail) {
    total++;
    if (!cond) {
      throw new AssertionError("FAILED: " + name + " :: " + detail);
    }
    passed++;
    System.out.println("ok - " + name);
  }

  private static long flushCalls() throws Exception {
    Field f = MallocOps.class.getDeclaredField("cStdioFlushCalls");
    f.setAccessible(true);
    return f.getLong(null);
  }

  private static long dirtySeq() throws Exception {
    Field f = MallocOps.class.getDeclaredField("CSTDIO_DIRTY_SEQ");
    f.setAccessible(true);
    return ((AtomicLong) f.get(null)).get();
  }

  private static Object callHandleUpcall(
      Object closure, boolean isStablePtr, String typeDesc, Object[] rawArgs) throws Exception {
    Method m =
        MallocOps.class.getDeclaredMethod(
            "handleUpcall", Object.class, boolean.class, String.class, Object[].class);
    m.setAccessible(true);
    try {
      return m.invoke(null, closure, isStablePtr, typeDesc, (Object) rawArgs);
    } catch (InvocationTargetException e) {
      Throwable c = e.getCause();
      if (c instanceof Exception ex) {
        throw ex;
      }
      if (c instanceof Error err) {
        throw err;
      }
      throw new IllegalStateException(c);
    }
  }

  private static final class MarkingCode extends Code {
    private final Info self;
    private final Object result;

    MarkingCode(Object result) {
      this.result = result;
      this.self = Info.thunk(this, 0, "w29j-mark-cstdio");
    }

    @Override
    public int run(int label, Fiber f) {
      MallocOps.markCStdioDirty();
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void pureEvalUpcallZeroFlush() throws Exception {
    MallocOps.flushCStdioIfNeeded();
    check("w29j-eval-clean-start", !MallocOps.isCStdioDirty(), "not clean");
    long f0 = flushCalls();
    long d0 = dirtySeq();
    Object probe = Con.of0(7);
    Object res = MallocOps.evalUpcallForTest(probe, new Object[0]);
    check("w29j-eval-result", res == probe, "got " + res);
    check("w29j-eval-zero-flush", flushCalls() == f0, "flushes=" + (flushCalls() - f0));
    check("w29j-eval-dirty-delta", dirtySeq() == d0 + 1, "delta=" + (dirtySeq() - d0));
    check("w29j-eval-stays-dirty", MallocOps.isCStdioDirty(), "entry mark lost");
    MallocOps.flushCStdioIfNeeded();
    check("w29j-eval-explicit-drain", !MallocOps.isCStdioDirty(), "still dirty");
  }

  private static void pureHandleUpcallZeroFlush() throws Exception {
    MallocOps.flushCStdioIfNeeded();
    check("w29j-handle-clean-start", !MallocOps.isCStdioDirty(), "not clean");
    Info wordInfo = Info.constructor("W29J.I#", 1, new byte[] {Abi.REP_WORD});
    Object probe = new Con.W1(wordInfo, 42L);
    long f0 = flushCalls();
    long d0 = dirtySeq();
    Object res = callHandleUpcall(probe, false, "L", new Object[0]);
    check("w29j-handle-result", res instanceof Long l && l == 42L, "got " + res);
    check("w29j-handle-zero-flush", flushCalls() == f0, "flushes=" + (flushCalls() - f0));
    check("w29j-handle-dirty-delta", dirtySeq() == d0 + 1, "delta=" + (dirtySeq() - d0));
    check("w29j-handle-stays-dirty", MallocOps.isCStdioDirty(), "entry mark lost");
    MallocOps.flushCStdioIfNeeded();
    check("w29j-handle-explicit-drain", !MallocOps.isCStdioDirty(), "still dirty");
  }

  private static void dirtyCallbackDrainsOnExit() throws Exception {
    MallocOps.flushCStdioIfNeeded();
    Object answer = Con.of0(11);
    Thunk dirty = Thunk.of0(new MarkingCode(answer).self);
    long f0 = flushCalls();
    long d0 = dirtySeq();
    Object res = MallocOps.evalUpcallForTest(dirty, new Object[0]);
    check("w29j-dirty-result", res == answer, "got " + res);
    check("w29j-dirty-marks", dirtySeq() == d0 + 2, "delta=" + (dirtySeq() - d0));
    check("w29j-dirty-drained", !MallocOps.isCStdioDirty(), "still dirty");
    check("w29j-dirty-flush-bounded", flushCalls() - f0 <= 1, "flushes=" + (flushCalls() - f0));
  }

  public static void main(String[] args) throws Exception {
    pureEvalUpcallZeroFlush();
    pureHandleUpcallZeroFlush();
    dirtyCallbackDrainsOnExit();
    System.out.println("wave29j-upcall-stdio: " + passed + "/" + total + " checks passed");
    if (passed != total) {
      throw new AssertionError("wave29j-upcall-stdio: " + passed + "/" + total);
    }
  }
}
