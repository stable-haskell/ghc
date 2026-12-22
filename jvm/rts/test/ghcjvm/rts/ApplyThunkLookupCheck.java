// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import com.sun.management.ThreadMXBean;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.management.ManagementFactory;

/** Exercise the lookup used by the ref, word and void apply sites after forcing a fresh thunk. */
public final class ApplyThunkLookupCheck {
  private ApplyThunkLookupCheck() {}

  public static final class Blocks extends Code {
    private final int value;

    Blocks(int value) {
      this.value = value;
    }

    private int b1(Fiber f) {
      throw new AssertionError("entered inaccessible block");
    }

    public int b2(Fiber f) {
      return value;
    }

    @Override
    public int run(int label, Fiber f) {
      return label == 1 ? b1(f) : b2(f);
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("unexpected info lookup");
    }
  }

  private static MethodHandle resolve(Info info) throws Throwable {
    return (MethodHandle) RESOLVER.invokeExact(info);
  }

  private static final MethodHandle RESOLVER;

  static {
    try {
      RESOLVER = MethodHandles.privateLookupIn(ApplyBootstrap.class, MethodHandles.lookup())
          .findStatic(ApplyBootstrap.class, "resolveThunkBlockHandle",
              MethodType.methodType(MethodHandle.class, Info.class));
    } catch (ReflectiveOperationException ex) {
      throw new ExceptionInInitializerError(ex);
    }
  }

  private static void checkMiss(Info info) throws Throwable {
    if (resolve(info) != null) {
      throw new AssertionError("ineligible block resolved");
    }
  }

  public static void main(String[] args) throws Throwable {
    Blocks code = new Blocks(17);
    Info inaccessible = Info.thunk(code, 1, "private");
    Info missing = Info.thunk(code, 3, "missing");
    checkMiss(null);
    checkMiss(Info.block(code, 2, Abi.FUNCTION, "function", 0, 0, 0, 0));
    ThreadMXBean mx = ManagementFactory.getPlatformMXBean(ThreadMXBean.class);
    if (mx == null || !mx.isThreadAllocatedMemorySupported()) {
      throw new AssertionError("thread allocation measurement unavailable");
    }
    if (!mx.isThreadAllocatedMemoryEnabled()) {
      mx.setThreadAllocatedMemoryEnabled(true);
    }
    // One warmup batch covers method-handle linkage and the first misses.
    // Repeated publicLookup failures used to build exceptions on every apply.
    for (int i = 0; i < 1024; ++i) {
      checkMiss(inaccessible);
      checkMiss(missing);
    }
    long start = mx.getCurrentThreadAllocatedBytes();
    for (int i = 0; i < 4096; ++i) {
      checkMiss(inaccessible);
      checkMiss(missing);
    }
    long bytes = mx.getCurrentThreadAllocatedBytes() - start;
    if (start < 0 || bytes < 0 || bytes > 65536) {
      throw new AssertionError("repeated thunk lookup misses allocated " + bytes + " bytes");
    }

    // A miss must not suppress a public sibling or share its bound receiver.
    MethodHandle first = resolve(Info.thunk(code, 2, "public"));
    MethodHandle second = resolve(Info.thunk(new Blocks(23), 2, "public"));
    if ((int) first.invokeExact((Fiber) null) != 17
        || (int) second.invokeExact((Fiber) null) != 23) {
      throw new AssertionError("wrong public thunk receiver");
    }
    System.out.println("ok thunk lookup, 8192 warm misses allocated " + bytes + " bytes");
  }
}
