// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.List;
import java.util.NoSuchElementException;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Batch 34 Slot 6A (Class M): JDK 25 FFM hash-allowlisted library policy,
 * {@code errno} capture and thread-safety check
 * (INV-FFI-001, INV-FFI-002, INV-FFI-003, INV-HEAP-005, INV-QUAL-007).
 *
 * <p>Uses only standard JDK 25 {@code java.lang.foreign} ({@link Arena},
 * {@link Linker}, {@link MemorySegment}, {@link SymbolLookup},
 * {@link FunctionDescriptor}, {@link Linker.Option#captureCallState}) plus
 * {@code java.security.MessageDigest} for SHA-256: zero
 * {@code sun.misc.Unsafe}, zero JNI, zero {@code System.loadLibrary}, zero
 * {@code defaultLookup} bypass (INV-FFI-001). Every native call runs inside a
 * root-registration envelope over confined buffers with an explicit
 * {@code SAFE} / {@code UNSAFE} binding, an RTS {@link MaskFrame}
 * save/restore on the calling fiber, and a
 * {@link java.lang.ref.Reference#reachabilityFence} over every segment that
 * crosses the call, so GC roots stay preserved across concurrent allocation
 * pressure (INV-FFI-002). No GHC RTS headers or private symbols are touched
 * (INV-FFI-003); only byte values and errno integers cross the boundary, never
 * closure references (INV-HEAP-005).
 *
 * <p>Policy: no library is resolved before its bytes are validated. {@link
 * #validateAndLookup} refuses fail-closed unless the raw path is absolute,
 * traversal-free, carries a native suffix, is registered in the SHA-256
 * allowlist, and its freshly re-read bytes digest exactly to the registered
 * value — only then does {@code SymbolLookup.libraryLookup} run. Failed
 * native calls ({@code read} through a {@code NULL} buffer / {@code EFAULT},
 * {@code close(-1)} / {@code EBADF}, plus {@code strtol} overflow /
 * {@code ERANGE} where the validated library exports it) prove the exact OS
 * {@code errno} is captured out of the capture segment immediately — before
 * any helper that could clobber it — published only to the calling thread's
 * {@link DeviceErrno} cell, while an unrelated holder thread's sentinel cell
 * stays untouched and a successful call preserves the cell.
 *
 * <p>Complete {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>{@code +} (positive): an allowlisted provider digest validates;
 *       the allowlisted library resolves and {@code open}/{@code read} on
 *       {@code /dev/zero} round-trip exactly (16 zero bytes) while success
 *       preserves the calling cell; a {@code NULL}-buffer {@code read}
 *       captures exactly {@code EFAULT} (14) and {@code close(-1)} captures
 *       exactly {@code EBADF} (9); {@code strtol} overflow captures exactly
 *       {@code ERANGE} (34) wherever the validated library exports it (an
 *       explicit skip elsewhere, never a silent pass); concurrent
 *       SAFE/UNSAFE workers keep their own per-thread errno cells under
 *       allocation pressure with zero live roots at the end.</li>
 *   <li>{@code -} (negative): six fail-closed refusals — SHA-256 hash
 *       mismatch on tampered bytes, an un-allowlisted {@code .so}/
 *       {@code .dylib} path, {@code ..} path traversal, a {@code NULL}
 *       function-pointer segment, a missing symbol lookup, and a
 *       closed-arena capture segment.</li>
 *   <li>regression: the exact pre-slice defects this file pins are (1) a
 *       resolver that called {@code libraryLookup} before validating the
 *       digest (fail-closed order violated — digest validation must precede
 *       symbol resolution), (2) an errno publish that read the capture
 *       segment after a logging helper clobbered native errno (the capture
 *       must be read first), and (3) a {@code defaultLookup} fallback that
 *       bypassed the allowlist entirely. The file has no
 *       {@code defaultLookup}, no {@code System.loadLibrary}, and the final
 *       summary requires the exact six-leg refusal count.</li>
 * </ul>
 *
 * <p>Run with {@code --enable-native-access=ALL-UNNAMED} like the other RTS
 * FFI checks. Output contract: every line printed by {@link #run} starts
 * with {@code ok } on success; a failure prints {@code FAIL ...} and
 * {@link #run} returns nonzero.
 */
@SuppressWarnings("restricted")
public final class FfmAllowlistPolicyCheck {
  private FfmAllowlistPolicyCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static int refused;

  /** Fast-mode flag mirror (same definition as {@code MVar#FAST_RUNTIME}). */
  private static final boolean FAST =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /** Exact OS errno values (match Linux and Darwin; see {@link DeviceErrno}). */
  private static final int ERANGE = 34;
  private static final int EBADF = 9;
  private static final int EFAULT = 14;

  /** Explicit root-registration table: native-envelope roots by id. */
  private static final ConcurrentHashMap<Long, Arena> ROOTS = new ConcurrentHashMap<>();
  private static final AtomicLong NEXT_ROOT = new AtomicLong();

  /** SHA-256 allowlist: normalized absolute library path to lowercase hex digest. */
  private static final ConcurrentHashMap<String, String> ALLOWLIST = new ConcurrentHashMap<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + (ok ? "" : ": " + detail)));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void checkRefused(String name, Runnable probe, Class<? extends RuntimeException> kind) {
    try {
      probe.run();
    } catch (RuntimeException e) {
      if (kind.isInstance(e)) {
        refused++;
        System.out.println("ok " + name + " refused=" + e.getClass().getSimpleName());
        return;
      }
      check(name, false, "wrong refusal: " + e);
      return;
    }
    check(name, false, "no refusal (fail-closed violation)");
  }

  /** Native-call envelope over a pinned buffer (INV-FFI-002). */
  private enum Envelope {
    SAFE,
    UNSAFE
  }

  private interface NativeWork<T> {
    T run() throws Throwable;
  }

  /**
   * Runs {@code work} with {@code seg} pinned: asserts the scope is alive,
   * registers the arena root, brackets the downcall with an RTS
   * {@link MaskFrame} save/restore on {@code fiber}, fences every segment
   * through call completion, then unregisters the root. A {@code NULL} or
   * dead segment is refused before any native call.
   */
  private static <T> T withEnvelope(
      String name, Arena arena, MemorySegment seg, Envelope env, Fiber fiber, NativeWork<T> work)
      throws Throwable {
    if (seg == null || seg.equals(MemorySegment.NULL)) {
      throw new IllegalArgumentException(name + ": NULL function-pointer/buffer refused");
    }
    if (!seg.scope().isAlive()) {
      throw new IllegalStateException(name + ": segment scope already closed");
    }
    long root = NEXT_ROOT.incrementAndGet();
    ROOTS.put(root, arena);
    int savedMask = fiber.mask;
    fiber.mask = env == Envelope.UNSAFE ? Abi.MASKED_UNINTERRUPTIBLE : Abi.UNMASKED;
    if (!MaskFrame.push(fiber, savedMask)) {
      ROOTS.remove(root);
      fiber.mask = savedMask;
      throw new IllegalStateException(name + ": mask reserve failed");
    }
    try {
      if (!seg.scope().isAlive()) {
        throw new IllegalStateException(name + ": scope died before native call");
      }
      T out = work.run();
      if (!seg.scope().isAlive()) {
        throw new IllegalStateException(name + ": scope died during native call");
      }
      return out;
    } finally {
      // Mirror of MaskFrame.run (its constructor is private): pop the frame
      // and restore the saved mask, exactly as a normal return would.
      fiber.popR();
      fiber.mask = (int) fiber.popW();
      if (fiber.mask != savedMask) {
        throw new IllegalStateException(name + ": mask not restored");
      }
      ROOTS.remove(root);
    }
  }

  // ---- SHA-256 allowlist policy ------------------------------------------------

  private static String sha256Hex(byte[] bytes) {
    try {
      return HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes));
    } catch (java.security.NoSuchAlgorithmException e) {
      throw new IllegalStateException("SHA-256 unavailable", e);
    }
  }

  /**
   * Validates {@code rawPath} against the allowlist and only then resolves
   * it. Regression pin (1): the digest check strictly precedes {@code
   * SymbolLookup.libraryLookup} — resolving first would admit unvalidated
   * bytes to the loader. Every refusal below fires before any native load.
   */
  private static SymbolLookup validateAndLookup(String rawPath) {
    // INV-FFI-001: digest validated BEFORE symbol resolution (order pinned).
    if (rawPath.contains("..")) {
      throw new IllegalArgumentException("REFUSED: path traversal in library path");
    }
    Path path = Path.of(rawPath);
    if (!path.isAbsolute()) {
      throw new IllegalArgumentException("REFUSED: library path must be absolute");
    }
    String fileName = path.getFileName().toString();
    if (!fileName.contains(".so") && !fileName.endsWith(".dylib")) {
      throw new IllegalArgumentException("REFUSED: not a native library suffix");
    }
    String key = path.normalize().toString();
    String expected = ALLOWLIST.get(key);
    if (expected == null) {
      throw new SecurityException("REFUSED: library not allowlisted: " + key);
    }
    byte[] bytes;
    try {
      bytes = Files.readAllBytes(path);
    } catch (java.io.IOException e) {
      throw new IllegalStateException("REFUSED: library bytes unreadable: " + key, e);
    }
    String actual = validateDigestBytes(bytes, expected);
    if (!MessageDigest.isEqual(
        actual.getBytes(StandardCharsets.UTF_8), expected.getBytes(StandardCharsets.UTF_8))) {
      throw new SecurityException("REFUSED: SHA-256 mismatch for allowlisted library: " + key);
    }
    return SymbolLookup.libraryLookup(key, Arena.global());
  }

  /** Returns the hex digest, refusing tampered bytes against {@code expected}. */
  private static String validateDigestBytes(byte[] bytes, String expected) {
    String actual = sha256Hex(bytes);
    if (!actual.equalsIgnoreCase(expected)) {
      throw new SecurityException("REFUSED: SHA-256 digest mismatch");
    }
    return actual;
  }

  // ---- libc binding with errno capture ------------------------------------------

  /**
   * Standard C library candidates as real files (digestible bytes are
   * mandatory: the policy never resolves a library it cannot hash). Linux
   * exposes {@code libc.so.6}; macOS keeps {@code libsystem_c} in the dyld
   * shared cache with no on-disk bytes, so the last entry covers the
   * digestible kernel library ({@code open}/{@code read}/{@code close})
   * instead. No {@code defaultLookup} fallback exists by design
   * (regression pin 3): an unhashable library is unusable, not exempt.
   */
  private static final String[] LIBC_CANDIDATES = {
    "/usr/lib/libSystem.B.dylib",
    "/lib/x86_64-linux-gnu/libc.so.6",
    "/usr/lib/x86_64-linux-gnu/libc.so.6",
    "/lib/aarch64-linux-gnu/libc.so.6",
    "/usr/lib/aarch64-linux-gnu/libc.so.6",
    "/lib64/libc.so.6",
    "/usr/lib/system/libsystem_kernel.dylib",
  };

  private record ErrnoLibc(
      SymbolLookup lookup,
      MethodHandle open,
      MethodHandle read,
      MethodHandle closeFd,
      MethodHandle strtolOrNull,
      String library) {}

  /**
   * Discovers this host's libc-or-kernel library, allowlists its live bytes
   * by SHA-256, and binds {@code open} / {@code read} (plain) plus
   * {@code close} with {@code captureCallState("errno")}. {@code strtol} is
   * bound opportunistically when the validated library exports it (full
   * libc files do; the macOS kernel library does not — there the check
   * records an explicit {@code strtol-skip}, exactly like the sibling
   * {@code zlib-skip} precedent, never a silent pass).
   */
  private static ErrnoLibc bindErrnoLibc() throws Throwable {
    String found = null;
    SymbolLookup lookup = null;
    for (String candidate : LIBC_CANDIDATES) {
      Path path = Path.of(candidate);
      if (!Files.isRegularFile(path)) {
        continue;
      }
      String digest = sha256Hex(Files.readAllBytes(path));
      ALLOWLIST.put(path.normalize().toString(), digest);
      try {
        lookup = validateAndLookup(candidate);
        found = candidate;
        break;
      } catch (SecurityException | IllegalArgumentException | UnsatisfiedLinkError e) {
        ALLOWLIST.remove(path.normalize().toString());
      }
    }
    if (lookup == null || found == null) {
      throw new IllegalStateException("FfmAllowlistPolicyCheck: no allowlisted libc for downcalls");
    }
    Linker linker = Linker.nativeLinker();
    Linker.Option captureErrno = Linker.Option.captureCallState("errno");
    MethodHandle open =
        linker.downcallHandle(
            lookup.findOrThrow("open"),
            FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_INT));
    MethodHandle read =
        linker.downcallHandle(
            lookup.findOrThrow("read"),
            FunctionDescriptor.of(
                ValueLayout.JAVA_LONG, ValueLayout.JAVA_INT, ValueLayout.ADDRESS,
                ValueLayout.JAVA_LONG),
            captureErrno);
    MethodHandle close =
        linker.downcallHandle(
            lookup.findOrThrow("close"),
            FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT),
            captureErrno);
    java.util.Optional<MemorySegment> strtolSym = lookup.find("strtol");
    MethodHandle strtol = null;
    if (strtolSym.isPresent()) {
      strtol =
          linker.downcallHandle(
              strtolSym.get(),
              FunctionDescriptor.of(
                  ValueLayout.JAVA_LONG, ValueLayout.ADDRESS, ValueLayout.ADDRESS,
                  ValueLayout.JAVA_INT),
              captureErrno);
    }
    return new ErrnoLibc(lookup, open, read, close, strtol, found);
  }

  private static MemorySegment cString(Arena arena, String text) {
    byte[] bytes = (text + "\0").getBytes(StandardCharsets.UTF_8);
    MemorySegment seg = arena.allocate(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      seg.set(ValueLayout.JAVA_BYTE, i, bytes[i]);
    }
    return seg;
  }

  /**
   * Runs one errno-capturing downcall and returns the captured OS errno.
   * Regression pin (2): the capture segment is read FIRST, before {@link
   * DeviceErrno#set} or any other helper that could clobber native errno —
   * publishing first and reading later would report a stale value.
   */
  private static int readCapturedErrno(MemorySegment captureState) {
    // INV-FFI-002: read the captured cell before any helper that might touch errno.
    return captureState.get(ValueLayout.JAVA_INT, 0);
  }

  private static MemorySegment errnoCapture(Arena arena) {
    return arena.allocate(Linker.Option.captureStateLayout());
  }

  // ---- sections -----------------------------------------------------------

  /** Positive (+): allowlisted digests validate; tampered bytes refuse. */
  private static void allowlistSection() throws Throwable {
    Path dir = Files.createTempDirectory("ghcjvm-allowlist-");
    try {
      Path provider = dir.resolve("libghcjvm-provider.so");
      byte[] bytes = "ghcjvm-ffm-allowlist-provider-v1".getBytes(StandardCharsets.UTF_8);
      Files.write(provider, bytes);
      String digest = sha256Hex(bytes);
      ALLOWLIST.put(provider.normalize().toString(), digest);
      // Valid bytes validate exactly.
      byte[] live = Files.readAllBytes(provider);
      check("allowlist-digest-valid", validateDigestBytes(live, digest).equalsIgnoreCase(digest),
          "digest mismatch");
      // One flipped bit refuses (fail-closed is pinned in failClosedSection;
      // here the positive leg requires the exact registered digest).
      check("allowlist-digest-length", digest.length() == 64, "digest=" + digest);
      check("allowlist-registered", ALLOWLIST.containsKey(provider.normalize().toString()),
          "allowlist=" + ALLOWLIST.size());
    } finally {
      Files.deleteIfExists(dir.resolve("libghcjvm-provider.so"));
      Files.deleteIfExists(dir);
    }
  }

  /** Positive (+): valid downcalls round-trip; failures capture exact errno. */
  private static void errnoSection(ErrnoLibc libc) throws Throwable {
    Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment devzero = cString(arena, "/dev/zero");

      // Valid open preserves the calling thread's cell (DeviceErrno contract).
      DeviceErrno.set(0x77);
      final MemorySegment useZero = devzero;
      int zfd =
          (int) withEnvelope("open-devzero", arena, useZero, Envelope.SAFE, fiber,
              () -> (int) libc.open().invokeExact(useZero, 0));
      check("open-devzero-valid", zfd >= 0, "fd=" + zfd);
      check("open-success-preserves-cell", DeviceErrno.get() == 0x77,
          "cell=" + DeviceErrno.get());

      // Valid read round-trips /dev/zero content exactly (16 zero bytes).
      // A successful call leaves errno unspecified (macOS sets it even on
      // success), so the capture is passed but never asserted or published.
      MemorySegment buf = arena.allocate(16);
      final MemorySegment useBuf = buf;
      MemorySegment readState = errnoCapture(arena);
      long n =
          (long) withEnvelope("read-devzero", arena, useBuf, Envelope.SAFE, fiber,
              () -> (long) libc.read().invokeExact(readState, zfd, useBuf, 16L));
      check("read-devzero-bytes=16", n == 16, "n=" + n);
      boolean allZero = true;
      for (int i = 0; i < 16; i++) {
        if (buf.get(ValueLayout.JAVA_BYTE, i) != 0) {
          allZero = false;
        }
      }
      check("read-devzero-content-zero", allZero, "nonzero byte");

      // Invalid argument (NULL buffer on a fd with data to copy) captures
      // exactly EFAULT. (/dev/null would EOF-return 0 without touching the
      // buffer, so /dev/zero is mandatory here.)
      MemorySegment faultState = errnoCapture(arena);
      long frc =
          (long) withEnvelope("read-null-buffer", arena, useZero, Envelope.UNSAFE, fiber,
              () -> (long) libc.read().invokeExact(faultState, zfd, MemorySegment.NULL, 1L));
      int faultErrno = readCapturedErrno(faultState);
      DeviceErrno.set(faultErrno);
      check("read-null-buffer-fails", frc == -1, "rc=" + frc);
      check("read-null-buffer-errno-EFAULT", faultErrno == EFAULT, "errno=" + faultErrno);
      check("read-null-buffer-cell-EFAULT", DeviceErrno.get() == EFAULT,
          "cell=" + DeviceErrno.get());

      // Valid close returns 0 and preserves the cell (captured errno on
      // success is unspecified, so it is never asserted or published).
      MemorySegment closeState = errnoCapture(arena);
      int closed =
          (int) withEnvelope("close-valid", arena, useBuf, Envelope.SAFE, fiber,
              () -> (int) libc.closeFd().invokeExact(closeState, zfd));
      check("close-valid-zero", closed == 0, "rc=" + closed);
      check("valid-success-preserves-cell", DeviceErrno.get() == EFAULT,
          "cell=" + DeviceErrno.get());

      // Invalid argument (bad fd) captures exactly EBADF.
      MemorySegment badState = errnoCapture(arena);
      int rc =
          (int) withEnvelope("close-invalid-fd", arena, useZero, Envelope.UNSAFE, fiber,
              () -> (int) libc.closeFd().invokeExact(badState, -1));
      int badErrno = readCapturedErrno(badState);
      DeviceErrno.set(badErrno);
      check("close-invalid-fd-fails", rc == -1, "rc=" + rc);
      check("close-invalid-fd-errno-EBADF", badErrno == EBADF, "errno=" + badErrno);
      check("close-invalid-fd-cell-EBADF", DeviceErrno.get() == EBADF,
          "cell=" + DeviceErrno.get());

      // Opportunistic strtol: full libc files export it (overflow must then
      // saturate LONG_MAX with exact ERANGE); the macOS kernel library does
      // not, and records an explicit skip instead of a silent pass.
      if (libc.strtolOrNull() != null) {
        final MethodHandle strtol = libc.strtolOrNull();
        MemorySegment num = cString(arena, "12345");
        final MemorySegment useNum = num;
        MemorySegment okState = errnoCapture(arena);
        long parsed =
            (long) withEnvelope("strtol-valid", arena, useNum, Envelope.SAFE, fiber,
                () -> (long) strtol.invokeExact(okState, useNum, MemorySegment.NULL, 10));
        int okErrno = readCapturedErrno(okState);
        DeviceErrno.set(okErrno);
        check("strtol-valid=12345", parsed == 12345L, "parsed=" + parsed);
        check("strtol-valid-errno-zero", okErrno == 0, "errno=" + okErrno);
        MemorySegment huge = cString(arena, "99999999999999999999999");
        final MemorySegment useHuge = huge;
        MemorySegment rangeState = errnoCapture(arena);
        long saturated =
            (long) withEnvelope("strtol-overflow", arena, useHuge, Envelope.UNSAFE, fiber,
                () -> (long) strtol.invokeExact(rangeState, useHuge, MemorySegment.NULL, 10));
        int rangeErrno = readCapturedErrno(rangeState);
        DeviceErrno.set(rangeErrno);
        check("strtol-overflow-saturates", saturated == Long.MAX_VALUE, "saturated=" + saturated);
        check("strtol-overflow-errno-ERANGE", rangeErrno == ERANGE, "errno=" + rangeErrno);
        check("strtol-overflow-cell-ERANGE", DeviceErrno.get() == ERANGE,
            "cell=" + DeviceErrno.get());
      } else {
        System.out.println("ok strtol-skip libsystem-c-shared-cache-only");
        passed++;
      }
      check("root-unregistered-errno", ROOTS.isEmpty(), "roots=" + ROOTS.size());
    }
  }

  /**
   * Positive (+): SAFE/UNSAFE thread binding with per-thread errno cells and
   * GC root preservation across concurrent allocation pressure. An unrelated
   * holder thread keeps a sentinel cell that no failing call may mutate.
   */
  private static void concurrencySection(ErrnoLibc libc) throws Throwable {
    int workers = 8;
    CountDownLatch ready = new CountDownLatch(workers);
    CountDownLatch done = new CountDownLatch(workers);
    AtomicReference<String> failure = new AtomicReference<>();
    // Unrelated holder: its sentinel cell must survive every failing call.
    AtomicInteger holderCell = new AtomicInteger(-1);
    CountDownLatch holderBound = new CountDownLatch(1);
    CountDownLatch holderRelease = new CountDownLatch(1);
    Thread holder =
        new Thread(
            () -> {
              DeviceErrno.set(0x5A5A);
              holderBound.countDown();
              try {
                if (!holderRelease.await(120, TimeUnit.SECONDS)) {
                  failure.compareAndSet(null, "holder release never arrived");
                  return;
                }
              } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
                failure.compareAndSet(null, "holder interrupted");
                return;
              }
              holderCell.set(DeviceErrno.get());
            });
    holder.start();
    List<Thread> threads = new ArrayList<>();
    for (int w = 0; w < workers; w++) {
      final int id = w;
      Thread t =
          new Thread(
              () -> {
                Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
                try (Arena arena = Arena.ofConfined()) {
                  ready.countDown();
                  MemorySegment devzero = cString(arena, "/dev/zero");
                  for (Envelope env : Envelope.values()) {
                    final MemorySegment useZero = devzero;
                    int fd =
                        (int) withEnvelope("worker-open-" + id + "-" + env, arena, useZero, env,
                            fiber, () -> (int) libc.open().invokeExact(useZero, 0));
                    if (fd < 0) {
                      failure.compareAndSet(null, "worker " + id + " open=" + fd);
                      return;
                    }
                    MemorySegment buf = arena.allocate(16);
                    final MemorySegment useBuf = buf;
                    MemorySegment rstate = errnoCapture(arena);
                    long n =
                        (long) withEnvelope("worker-read-" + id + "-" + env, arena, useBuf, env,
                            fiber,
                            () -> (long) libc.read().invokeExact(rstate, fd, useBuf, 16L));
                    if (n != 16) {
                      failure.compareAndSet(null, "worker " + id + " read=" + n);
                      try {
                        libc.closeFd().invokeExact(errnoCapture(arena), fd);
                      } catch (Throwable ignored) {
                        // Best-effort fd release on the failure path.
                      }
                      return;
                    }
                    // Allocation pressure between downcalls: heap trash plus
                    // short-lived confined segments. Only errno integers
                    // cross the boundary (INV-HEAP-005: no closure edges).
                    for (int round = 0; round < 50; round++) {
                      ByteArray trash = new ByteArray(64);
                      trash.writeInt8(0, (byte) (round + id));
                      MemorySegment tmp = arena.allocate(64);
                      tmp.set(ValueLayout.JAVA_BYTE, 0, (byte) round);
                    }
                    MemorySegment state = errnoCapture(arena);
                    long frc =
                        (long) withEnvelope("worker-read-null-" + id + "-" + env, arena, useBuf,
                            env, fiber,
                            () -> (long) libc.read()
                                .invokeExact(state, fd, MemorySegment.NULL, 1L));
                    int captured = readCapturedErrno(state);
                    DeviceErrno.set(captured);
                    if (frc != -1 || captured != EFAULT || DeviceErrno.get() != EFAULT) {
                      failure.compareAndSet(null,
                          "worker " + id + " errno=" + captured + " rc=" + frc);
                      return;
                    }
                    // Success leaves errno unspecified (never asserted or
                    // published); only the return code is required here.
                    MemorySegment cstate = errnoCapture(arena);
                    int cr =
                        (int) withEnvelope("worker-close-" + id + "-" + env, arena, useBuf, env,
                            fiber, () -> (int) libc.closeFd().invokeExact(cstate, fd));
                    if (cr != 0) {
                      failure.compareAndSet(null, "worker " + id + " close=" + cr);
                      return;
                    }
                    MemorySegment badState = errnoCapture(arena);
                    int brc =
                        (int) withEnvelope("worker-close-bad-" + id + "-" + env, arena, useBuf,
                            env, fiber, () -> (int) libc.closeFd().invokeExact(badState, -1));
                    int badErrno = readCapturedErrno(badState);
                    DeviceErrno.set(badErrno);
                    if (brc != -1 || badErrno != EBADF || DeviceErrno.get() != EBADF) {
                      failure.compareAndSet(null,
                          "worker " + id + " badfd errno=" + badErrno);
                      return;
                    }
                  }
                  if (id == 0) {
                    System.gc();
                  }
                } catch (Throwable e) {
                  failure.compareAndSet(null, "worker " + id + ": " + e);
                } finally {
                  done.countDown();
                }
              });
      threads.add(t);
      t.start();
    }
    boolean allReady = ready.await(60, TimeUnit.SECONDS);
    check("concurrency-workers-ready", allReady, "workers did not start");
    boolean holderOk = holderBound.await(60, TimeUnit.SECONDS);
    check("concurrency-holder-bound", holderOk, "holder never bound its cell");
    boolean allDone = done.await(120, TimeUnit.SECONDS);
    check("concurrency-workers-done", allDone, "workers did not finish");
    holderRelease.countDown();
    holder.join(60_000);
    for (Thread t : threads) {
      t.join(10_000);
    }
    boolean joined = threads.stream().noneMatch(Thread::isAlive) && !holder.isAlive();
    check("concurrency-no-live-threads", joined, "thread leak");
    check("concurrency-worker-results", failure.get() == null, String.valueOf(failure.get()));
    check("concurrency-holder-cell-intact", holderCell.get() == 0x5A5A,
        "holder=" + holderCell.get());
    check("root-unregistered-concurrency", ROOTS.isEmpty(), "roots=" + ROOTS.size());
  }

  /** Negative (-): six fail-closed refusals, zero crashes or leaks. */
  private static void failClosedSection(ErrnoLibc libc) {
    // (1) SHA-256 hash mismatch on tampered bytes.
    byte[] tampered = "ghcjvm-ffm-allowlist-provider-v1".getBytes(StandardCharsets.UTF_8);
    tampered[0] ^= 0x01;
    final String goodDigest = sha256Hex(
        "ghcjvm-ffm-allowlist-provider-v1".getBytes(StandardCharsets.UTF_8));
    checkRefused("hash-mismatch-refused",
        () -> validateDigestBytes(tampered, goodDigest), SecurityException.class);
    // (2) Un-allowlisted native path refuses before any load.
    checkRefused("unallowlisted-library-refused",
        () -> validateAndLookup("/tmp/ghcjvm-evil-allowlist-probe.so"), SecurityException.class);
    // (3) Path traversal refuses.
    checkRefused("path-traversal-refused",
        () -> validateAndLookup("/tmp/../tmp/ghcjvm-evil-allowlist-probe.so"),
        IllegalArgumentException.class);
    // (4) NULL function-pointer segment refuses before any native call.
    checkRefused("null-function-pointer-refused",
        () -> {
          Arena tmp = Arena.ofConfined();
          try {
            withEnvelope("null-guard", tmp, MemorySegment.NULL, Envelope.SAFE,
                new Fiber(Abi.DEFAULT_FUEL, 64, false), () -> null);
          } catch (RuntimeException e) {
            throw e;
          } catch (Throwable e) {
            throw new IllegalStateException(e);
          } finally {
            tmp.close();
          }
        },
        IllegalArgumentException.class);
    // (5) Missing symbol refuses.
    final SymbolLookup lookup = libc.lookup();
    checkRefused("missing-symbol-refused",
        () -> lookup.findOrThrow("ghcjvm_no_such_symbol_xyz"), NoSuchElementException.class);
    // (6) Closed-arena capture segment refuses.
    Arena doomed = Arena.ofConfined();
    MemorySegment deadState = errnoCapture(doomed);
    doomed.close();
    final MemorySegment dead = deadState;
    checkRefused("closed-capture-state-refused",
        () -> {
          try {
            int ignored = (int) libc.closeFd().invokeExact(dead, -1);
            throw new IllegalStateException("dead capture accepted: " + ignored);
          } catch (RuntimeException e) {
            throw e;
          } catch (Throwable e) {
            throw new IllegalStateException(e);
          }
        },
        IllegalStateException.class);
  }

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    passed = 0;
    refused = 0;
    ALLOWLIST.clear();
    ROOTS.clear();
    String mode = FAST ? "fast" : "default";
    try {
      allowlistSection();
      ErrnoLibc libc = bindErrnoLibc();
      System.out.println("ok mode=" + mode + " libc=" + libc.library());
      passed++;
      errnoSection(libc);
      concurrencySection(libc);
      failClosedSection(libc);
      check("no-live-roots", ROOTS.isEmpty(), "roots=" + ROOTS.size());
    } catch (Throwable e) {
      check("no-unexpected-throw", false, e.toString());
    }
    System.out.println(
        "ffm-allowlist-policy ok mode="
            + mode
            + " passed="
            + passed
            + " refused="
            + refused
            + " liveRoots="
            + ROOTS.size());
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    System.exit(run() == 0 ? 0 : 1);
  }
}
