// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.ByteBuffer;
import java.util.concurrent.atomic.AtomicBoolean;

/** Regression checks for NativeSegment close refusal and retry state. */
public final class NativeSegmentCloseCheck {
  private NativeSegmentCloseCheck() {}

  private static final FunctionDescriptor QSORT_DESC =
      FunctionDescriptor.ofVoid(
          ValueLayout.ADDRESS, ValueLayout.JAVA_LONG, ValueLayout.JAVA_LONG, ValueLayout.ADDRESS);
  private static final FunctionDescriptor COMPARE_DESC =
      FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.ADDRESS);

  private static final class CloseAttempt {
    private final NativeSegment owner;
    private final MemorySegment segment;
    private final AtomicBoolean attempted = new AtomicBoolean();
    private volatile Throwable closeFailure;
    private volatile boolean scopeAliveAfterFailure;
    private volatile boolean ownerOpenAfterFailure;
    private volatile boolean closeReturnedNormally;
    private volatile int calls;

    CloseAttempt(NativeSegment owner, MemorySegment segment) {
      this.owner = owner;
      this.segment = segment;
    }

    int compare(MemorySegment left, MemorySegment right) {
      calls++;
      if (attempted.compareAndSet(false, true)) {
        try {
          owner.close();
          closeReturnedNormally = true;
        } catch (Throwable failure) {
          closeFailure = failure;
          scopeAliveAfterFailure = segment.scope().isAlive();
          ownerOpenAfterFailure = !owner.isClosed();
        }
      }
      // Never let a Java exception cross the native upcall boundary.
      return 0;
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: NativeSegmentCloseCheck");
    }
    PosixFdOps.requireNativeAccess();
    activeDowncallRefusesClose();
    ordinaryAndBorrowedClose();
    leasedCloseRefuses();
    System.out.println("native-segment-close-cases 5");
  }

  @SuppressWarnings("restricted")
  private static void activeDowncallRefusesClose() throws Throwable {
    NativeSegment owner = new NativeSegment(12);
    Throwable primary = null;
    try (Arena callbackArena = Arena.ofConfined()) {
      MemorySegment segment = owner.segment();
      segment.set(ValueLayout.JAVA_INT, 0, 3);
      segment.set(ValueLayout.JAVA_INT, 4, 2);
      segment.set(ValueLayout.JAVA_INT, 8, 1);

      Linker linker = Linker.nativeLinker();
      MethodHandle qsort = bindQsort(linker);
      CloseAttempt attempt = new CloseAttempt(owner, segment);
      MethodHandle comparator =
          MethodHandles.lookup()
              .findVirtual(
                  CloseAttempt.class,
                  "compare",
                  MethodType.methodType(int.class, MemorySegment.class, MemorySegment.class))
              .bindTo(attempt);
      MemorySegment stub = linker.upcallStub(comparator, COMPARE_DESC, callbackArena);

      qsort.invokeExact(segment, 3L, 4L, stub);

      require(attempt.calls > 0, "qsort did not invoke its comparator");
      require(!attempt.closeReturnedNormally, "close succeeded during an active downcall");
      require(attempt.closeFailure instanceof IllegalStateException,
          "active close failure " + attempt.closeFailure);
      require(attempt.scopeAliveAfterFailure, "scope died during active downcall");
      require(attempt.ownerOpenAfterFailure,
          "owner stayed logically closed after active close refusal");
      require(!owner.isClosed() && segment.scope().isAlive(), "owner changed before downcall return");

      owner.close();
      require(owner.isClosed() && !segment.scope().isAlive(), "retry did not close the scope");
      owner.close();
      require(owner.isClosed(), "repeated close changed the closed state");
    } catch (Throwable failure) {
      primary = failure;
      throw failure;
    } finally {
      try {
        owner.close();
      } catch (Throwable cleanup) {
        if (primary == null) {
          throw cleanup;
        }
        if (primary != cleanup) {
          primary.addSuppressed(cleanup);
        }
      }
    }
  }

  private static void ordinaryAndBorrowedClose() {
    NativeSegment allocated = new NativeSegment(1);
    allocated.setByte(0, (byte) 7);
    allocated.close();
    require(allocated.isClosed(), "ordinary close did not revoke owner");
    allocated.close();

    ByteBuffer direct = ByteBuffer.allocateDirect(1);
    NativeSegment borrowed = NativeSegment.borrowPinnedBuffer(direct);
    borrowed.setByte(0, (byte) 9);
    expectRefused(borrowed::close, "borrowed close");
    require(!borrowed.isClosed() && borrowed.getByte(0) == 9,
        "borrowed close refusal changed owner or bytes");

    NativeSegment readOnly = NativeSegment.readOnlyCString(new byte[] {4, 0});
    expectRefused(readOnly::close, "automatic owner close");
    require(!readOnly.isClosed() && readOnly.getByte(0) == 4,
        "automatic close refusal changed owner or bytes");
  }

  /** A segment with an in-flight safe-io lease refuses close; release unblocks it. */
  private static void leasedCloseRefuses() {
    NativeSegment seg = new NativeSegment(32);
    NativeOpLease lease = NativeOpLease.acquire(1L, seg.addr(0), 8L);
    try {
      expectRefused(seg::close, "leased close");
      require(!seg.isClosed() && NativeOpLease.leasedCount(seg) == 1,
          "leased close refusal changed owner or pins");
    } finally {
      lease.release();
    }
    require(NativeOpLease.leasedCount(seg) == 0, "release did not unpin");
    seg.close();
    require(seg.isClosed(), "close after release did not revoke owner");
  }

  @SuppressWarnings("restricted")
  private static MethodHandle bindQsort(Linker linker) {
    RuntimeException last = null;
    for (String candidate : PosixFdOps.LIBRARY_CANDIDATES) {
      try {
        SymbolLookup lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
        var symbol = lookup.find("qsort");
        if (symbol.isPresent()) {
          return linker.downcallHandle(symbol.get(), QSORT_DESC);
        }
      } catch (RuntimeException failure) {
        last = failure;
      }
    }
    throw new IllegalStateException("REFUSED: qsort unavailable in frozen libc candidates", last);
  }

  private static void expectRefused(Runnable action, String what) {
    try {
      action.run();
      throw new AssertionError(what + " unexpectedly succeeded");
    } catch (IllegalStateException expected) {
      require(expected.getMessage() != null && expected.getMessage().startsWith("REFUSED"),
          what + " wrong refusal: " + expected.getMessage());
    }
  }

  private static void require(boolean condition, String message) {
    if (!condition) throw new AssertionError(message);
  }
}
