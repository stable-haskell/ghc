// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

/**
 * Behavioral checks for {@link StrerrorOps#strerrorCString(int)}, the
 * pinned native unsafe {@code strerror} leg.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <classes> ghcjvm.rts.StrerrorCStringCheck}. Exits nonzero on any
 * failure. The coordinator runs this on both pinned JVMs; this check
 * itself performs no compilation of generated code. It also drives
 * eight threads calling {@code strerrorCString} concurrently over
 * distinct unknown errnos (latch-released together, fixed bounded
 * iteration count, no sleeps): every snapshot must byte-match that
 * thread's own precomputed serial libc oracle, which the
 * unsynchronized downcall-plus-copy race violated by returning
 * another caller's text or a hybrid from libc's shared buffer.
 *
 * <p>Contract under test: every call returns a NATIVE {@link Addr} over a
 * private read-only snapshot (bounded, byte-exact, NUL included) taken
 * immediately from libc's process-lifetime buffer, never the writable
 * libc storage itself. The snapshot is independent of later
 * {@code strerror} calls, guest writes fail closed, the RTS errno cell
 * is preserved, real host unknown errnos succeed, and the snapshot
 * helper refuses null/NULL/unterminated/out-of-cap inputs without
 * touching unmapped memory (negative rows use finite arena segments
 * only, never arbitrary pointers).
 */
public final class StrerrorCStringCheck {
  private StrerrorCStringCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static String refusedMessage(Runnable r) {
    try {
      r.run();
    } catch (IllegalStateException e) {
      String msg = e.getMessage();
      return msg != null && msg.startsWith("REFUSED") ? msg : "WRONG REFUSAL: " + msg;
    } catch (Throwable t) {
      return "WRONG THROWABLE: " + t;
    }
    return null;
  }

  private static boolean isRefused(String msg, String discriminant) {
    return msg != null && msg.startsWith("REFUSED") && msg.contains(discriminant);
  }

  /** Bytes of a returned snapshot Addr, read through its owner segment. */
  private static byte[] snapshotBytes(Addr a) {
    NativeSegment seg = (NativeSegment) a.owner;
    long size = seg.byteSize();
    byte[] out = new byte[(int) size];
    for (int i = 0; i < size; i++) {
      out[i] = seg.getByte(i);
    }
    return out;
  }

  // The XSI call can return EINVAL for an unknown errno even when
  // strerror supplies text. Capture the latter directly and serially
  // before starting the workers. Use the same verified library, with
  // a separate handle and byte scan, and retain no borrowed pointer.
  @SuppressWarnings("restricted")
  private static byte[] serialUnknownMessage(int errnum) {
    String library = StrerrorOps.boundLibrary();
    if (!PosixLibcLookup.libcCandidates().contains(library)) {
      throw new AssertionError("unexpected libc");
    }
    try (Arena arena = Arena.ofConfined()) {
      var symbol = SymbolLookup.libraryLookup(library, arena).findOrThrow("strerror");
      var call = Linker.nativeLinker().downcallHandle(symbol,
          FunctionDescriptor.of(ValueLayout.ADDRESS, ValueLayout.JAVA_INT));
      MemorySegment address = (MemorySegment) call.invokeExact(errnum);
      if (address.address() == 0) {
        throw new AssertionError("null strerror");
      }
      MemorySegment data = address.reinterpret(512);
      for (int i = 0; i < 512; ++i) {
        if (data.get(ValueLayout.JAVA_BYTE, i) == 0) {
          return data.asSlice(0, i + 1).toArray(ValueLayout.JAVA_BYTE);
        }
      }
      throw new AssertionError("unterminated strerror");
    } catch (Throwable t) {
      throw new AssertionError("serial strerror oracle", t);
    }
  }

  /** Independent oracle: the checked XSI strerror_r leg's bytes, NUL included. */
  private static byte[] strerrorRBytes(int errnum) {
    NativeSegment msg = new NativeSegment(512);
    try {
      int rc = StrerrorOps.strerror(errnum, Addr.nativeAddr(msg, 0), 512);
      if (rc != 0) {
        throw new IllegalStateException("oracle rc=" + rc);
      }
      int nul = -1;
      for (int i = 0; i < 512; i++) {
        if (msg.getByte(i) == 0) {
          nul = i;
          break;
        }
      }
      if (nul < 0) {
        throw new IllegalStateException("oracle unterminated");
      }
      byte[] out = new byte[nul + 1];
      for (int i = 0; i <= nul; i++) {
        out[i] = msg.getByte(i);
      }
      return out;
    } finally {
      msg.close();
    }
  }

  public static void main(String[] args) {
    positiveKnownMatchesStrerrorR();
    positiveEexistText();
    positiveUnknownErrno();
    regressionSnapshotIndependence();
    positiveProfileAndReadOnly();
    positiveErrnoPreserved();
    regressionConcurrentUnknownErrno();
    negativeWriteRefused();
    negativeBoundLibraryPinned();
    negativeSnapshotBoundaries();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("strerror-cstring-cases " + passed);
  }

  private static void positiveKnownMatchesStrerrorR() {
    byte[] oracle = strerrorRBytes(2);
    Addr a = StrerrorOps.strerrorCString(2);
    byte[] got = snapshotBytes(a);
    check("positive.enoent-byte-exact-vs-strerror-r",
        Arrays.equals(oracle, got),
        "oracle=" + Arrays.toString(oracle) + " got=" + Arrays.toString(got));
    check("positive.enoent-nul-included",
        got.length > 1 && got[got.length - 1] == 0,
        "len=" + got.length);
  }

  private static void positiveEexistText() {
    byte[] want = "File exists\u0000".getBytes(StandardCharsets.UTF_8);
    Addr a = StrerrorOps.strerrorCString(DeviceErrno.EEXIST);
    check("positive.eexist-text",
        Arrays.equals(want, snapshotBytes(a)),
        "got=" + Arrays.toString(snapshotBytes(a)));
  }

  private static void positiveUnknownErrno() {
    DeviceErrno.set(DeviceErrno.EBADF);
    Addr a = StrerrorOps.strerrorCString(0x3FFF_FFFF);
    byte[] got = snapshotBytes(a);
    boolean terminated = got.length > 1 && got[got.length - 1] == 0;
    boolean innerNul = false;
    for (int i = 0; terminated && i < got.length - 1; i++) {
      innerNul |= got[i] == 0;
    }
    check("positive.unknown-terminated", terminated && !innerNul,
        "len=" + got.length);
    check("positive.unknown-bounded",
        got.length <= StrerrorOps.STRERROR_CSTRING_MAX_BYTES,
        "len=" + got.length);
    check("positive.unknown-errno", DeviceErrno.get() == DeviceErrno.EBADF,
        "errno=" + DeviceErrno.get());
  }

  /**
   * Regression for the writable-borrow hazard: two unknown errnos
   * format into libc's reusable static buffer, so a borrowed result
   * would be overwritten by the second call. A snapshot result must
   * keep the first call's bytes and a distinct owner.
   */
  private static void regressionSnapshotIndependence() {
    Addr first = StrerrorOps.strerrorCString(0x3FFF_FFFF);
    byte[] firstBytes = snapshotBytes(first);
    Addr second = StrerrorOps.strerrorCString(0x3FFF_FFFE);
    byte[] secondBytes = snapshotBytes(second);
    check("regression.distinct-owners", first.owner != second.owner,
        "owners aliased");
    check("regression.first-bytes-survive-second-call",
        Arrays.equals(firstBytes, snapshotBytes(first)),
        "first mutated after second call");
    check("regression.unknown-values-differ",
        !Arrays.equals(firstBytes, secondBytes),
        "both unknown errnos read identically");
  }

  private static void positiveProfileAndReadOnly() {
    Addr a = StrerrorOps.strerrorCString(2);
    check("positive.profile-native", a.profile() == Addr.Profile.NATIVE,
        "profile=" + a.profile());
    boolean shape = a.owner instanceof NativeSegment seg
        && seg.segment().isReadOnly()
        && seg.byteSize() == snapshotBytes(a).length
        && seg.byteSize() < Long.MAX_VALUE;
    check("positive.readonly-bounded-owner", shape, "owner=" + a.owner);
    if (a.owner instanceof NativeSegment seg) {
      check("positive.token-zero", a.token == 0L, "token=" + a.token);
      check("positive.size-is-string-plus-nul",
          seg.byteSize() == strerrorRBytes(2).length,
          "size=" + seg.byteSize());
    }
  }

  private static void positiveErrnoPreserved() {
    DeviceErrno.set(DeviceErrno.EBADF);
    StrerrorOps.strerrorCString(2);
    check("positive.errno-known", DeviceErrno.get() == DeviceErrno.EBADF,
        "errno=" + DeviceErrno.get());
    StrerrorOps.strerrorCString(0x3FFF_FFFF);
    check("positive.errno-unknown", DeviceErrno.get() == DeviceErrno.EBADF,
        "errno=" + DeviceErrno.get());
  }

  /**
   * Regression, positive and negative cases for
   * the same race: eight workers, each pinned to its own distinct
   * unknown errno, are latch-released together and loop a fixed
   * bounded number of times. Every returned snapshot must byte-match
   * that worker's precomputed serial libc oracle (independent
   * private-buffer reference computed on the main thread before any
   * worker starts), its per-thread errno sentinel must survive every
   * call, and a snapshot retained from iteration 0 must still read
   * identically after all workers finish. Pre-fix, the
   * unsynchronized downcall-plus-copy let a concurrent
   * unknown-errno call overwrite libc's reusable static buffer
   * mid-copy, surfacing here as another worker's text or a hybrid.
   * No sleeps and no scheduling assumptions: the start latch only
   * maximizes overlap, correctness never depends on it, and the
   * completion latch is awaited under a fixed timeout so a deadlock
   * fails (workers are daemon threads, so the check can still exit).
   */
  private static void regressionConcurrentUnknownErrno() {
    final int threads = 8;
    final int iterations = 1500;
    final int[] errnos = new int[threads];
    final byte[][] oracle = new byte[threads][];
    for (int t = 0; t < threads; t++) {
      errnos[t] = 0x3FFF_FE00 + t;
      oracle[t] = serialUnknownMessage(errnos[t]);
    }
    boolean distinct = true;
    for (int a = 0; a < threads; a++) {
      for (int b = a + 1; b < threads; b++) {
        distinct &= !Arrays.equals(oracle[a], oracle[b]);
      }
    }
    check("regression.concurrent-oracles-distinct", distinct,
        "distinct unknown errnos share oracle text; race would be vacuous");

    final CountDownLatch ready = new CountDownLatch(threads);
    final CountDownLatch start = new CountDownLatch(1);
    final CountDownLatch done = new CountDownLatch(threads);
    final String[] failures = new String[threads];
    final Addr[] retained = new Addr[threads];
    final byte[][] retainedBytes = new byte[threads][];
    for (int t = 0; t < threads; t++) {
      final int idx = t;
      final int sentinel = DeviceErrno.EBADF + 1 + idx;
      Thread worker = new Thread(() -> {
        try {
          DeviceErrno.set(sentinel);
          ready.countDown();
          if (!start.await(30L, TimeUnit.SECONDS)) {
            failures[idx] = "start latch timeout";
            return;
          }
          for (int iter = 0; iter < iterations; iter++) {
            Addr a = StrerrorOps.strerrorCString(errnos[idx]);
            byte[] got = snapshotBytes(a);
            if (!Arrays.equals(oracle[idx], got)) {
              failures[idx] = "iter=" + iter + " errno=" + errnos[idx]
                  + " want=" + Arrays.toString(oracle[idx])
                  + " got=" + Arrays.toString(got);
              return;
            }
            if (DeviceErrno.get() != sentinel) {
              failures[idx] = "iter=" + iter + " errno cell=" + DeviceErrno.get()
                  + " want=" + sentinel;
              return;
            }
            if (iter == 0) {
              retained[idx] = a;
              retainedBytes[idx] = got;
            }
          }
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
          failures[idx] = "interrupted: " + e;
        } catch (Throwable th) {
          failures[idx] = "threw: " + th;
        } finally {
          done.countDown();
        }
      }, "strerror-concurrent-" + t);
      worker.setDaemon(true);
      worker.start();
    }
    boolean allReady;
    boolean finished;
    try {
      allReady = ready.await(30L, TimeUnit.SECONDS);
      start.countDown();
      finished = done.await(60L, TimeUnit.SECONDS);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      allReady = false;
      finished = false;
    }
    check("regression.concurrent-all-started", allReady, "workers did not arm");
    check("regression.concurrent-bounded-completion", finished,
        "workers did not finish within timeout (deadlock?)");
    if (!finished) {
      return;
    }
    String firstFailure = null;
    for (int t = 0; t < threads; t++) {
      if (failures[t] != null && firstFailure == null) {
        firstFailure = "thread=" + t + " " + failures[t];
      }
    }
    check("regression.concurrent-each-own-errno-text", firstFailure == null,
        String.valueOf(firstFailure));
    boolean retainedOk = true;
    for (int t = 0; t < threads; t++) {
      retainedOk &= retained[t] != null
          && Arrays.equals(retainedBytes[t], snapshotBytes(retained[t]));
    }
    check("positive.concurrent-retained-snapshots-independent", retainedOk,
        "a retained snapshot changed after concurrent calls");
    boolean sequentialOk = true;
    for (int t = 0; t < threads; t++) {
      sequentialOk &= Arrays.equals(oracle[t],
          snapshotBytes(StrerrorOps.strerrorCString(errnos[t])));
    }
    check("positive.concurrent-sequential-afterwards", sequentialOk,
        "post-concurrent sequential call mismatched its oracle");
  }

  private static void negativeWriteRefused() {
    Addr a = StrerrorOps.strerrorCString(2);
    NativeSegment seg = (NativeSegment) a.owner;
    byte[] before = snapshotBytes(a);
    String mInt = refusedMessage(() -> seg.setInt(0, 0));
    check("negative.write-int-refused", isRefused(mInt, "read-only"),
        String.valueOf(mInt));
    boolean byteThrew = false;
    try {
      seg.setByte(0, (byte) 'X');
    } catch (IllegalArgumentException e) {
      byteThrew = e.getMessage().contains("read-only");
    }
    check("negative.write-byte-refused", byteThrew, "setByte admitted");
    check("negative.bytes-unmoved-after-writes",
        Arrays.equals(before, snapshotBytes(a)), "snapshot mutated");
  }

  private static void negativeBoundLibraryPinned() {
    StrerrorOps.strerrorCString(2);
    String lib = StrerrorOps.boundLibrary();
    check("negative.bound-library-frozen",
        PosixLibcLookup.libcCandidates().contains(lib),
        "lib=" + lib);
  }

  private static byte[] snapshotOf(byte[] data, long bound) {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment seg = arena.allocate(data.length, 1);
      if (data.length > 0) {
        seg.copyFrom(MemorySegment.ofArray(data));
      }
      return StrerrorOps.snapshotCStringBytes(seg, bound);
    }
  }

  private static void negativeSnapshotBoundaries() {
    String mNull = refusedMessage(() -> StrerrorOps.snapshotCStringBytes(null, 16));
    check("negative.snapshot-null", isRefused(mNull, "null"), String.valueOf(mNull));
    String mNil = refusedMessage(
        () -> StrerrorOps.snapshotCStringBytes(MemorySegment.NULL, 16));
    check("negative.snapshot-null-segment", isRefused(mNil, "null"),
        String.valueOf(mNil));
    String mUnterm = refusedMessage(() -> snapshotOf(new byte[] {'A', 'B', 'C'}, 16));
    check("negative.snapshot-unterminated", isRefused(mUnterm, "unterminated"),
        String.valueOf(mUnterm));
    String mSmall = refusedMessage(
        () -> snapshotOf(new byte[] {'a', 'b', 'c', 0}, 2));
    check("negative.snapshot-bound-too-small",
        isRefused(mSmall, "unterminated"), String.valueOf(mSmall));
    String mZero = refusedMessage(() -> snapshotOf(new byte[] {0}, 0));
    check("negative.snapshot-bound-zero", isRefused(mZero, "bound"),
        String.valueOf(mZero));
    String mNeg = refusedMessage(() -> snapshotOf(new byte[] {0}, -1));
    check("negative.snapshot-bound-negative", isRefused(mNeg, "bound"),
        String.valueOf(mNeg));
    String mOver = refusedMessage(
        () -> snapshotOf(new byte[] {0},
            (long) StrerrorOps.STRERROR_CSTRING_MAX_BYTES + 1L));
    check("negative.snapshot-bound-over-cap", isRefused(mOver, "bound"),
        String.valueOf(mOver));

    byte[] high = snapshotOf(new byte[] {(byte) 0xFF, (byte) 0x80, 'A', 0}, 16);
    check("negative.snapshot-high-bytes-exact",
        Arrays.equals(high, new byte[] {(byte) 0xFF, (byte) 0x80, 'A', 0}),
        Arrays.toString(high));
    byte[] empty = snapshotOf(new byte[] {0}, 16);
    check("negative.snapshot-empty-string",
        Arrays.equals(empty, new byte[] {0}), Arrays.toString(empty));
    // A finite segment never reads past its own size, even when the
    // caller's bound is larger than the segment.
    byte[] exact = snapshotOf(new byte[] {'x', 0}, 4096);
    check("negative.snapshot-finite-segment",
        Arrays.equals(exact, new byte[] {'x', 0}), Arrays.toString(exact));
    check("negative.snapshot-helper-segment-kind",
        ValueLayout.JAVA_BYTE.byteSize() == 1, "layout assumption");
  }
}
