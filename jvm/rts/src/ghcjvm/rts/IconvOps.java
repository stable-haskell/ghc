// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemoryLayout;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.io.ByteArrayOutputStream;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.HashMap;
import java.util.Locale;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.concurrent.atomic.AtomicLong;

/**
 * FFI-A iconv operations (Goal 0024): narrow lanes for the Hello205
 * {@code hs_iconv_open}/{@code hs_iconv}/{@code hs_iconv_close} foreign
 * rows, over real {@code iconv_open/iconv/iconv_close} through the pinned
 * JDK Foreign Function &amp; Memory API (INV-FFI-001): no JNI, no
 * {@code Unsafe}, no private APIs, no generated shim.
 *
 * <p>Covered JSTG rows (205-corpus census, exact labels):
 * <ul>
 *   <li>{@code ccall} {@code hs_iconv_open}, unsafe,
 *   {@code (addr,addr,void#)->int64}: arg 0 is tocode, arg 1 is fromcode
 *   (Haskell {@code hs_iconv_open to_str from_str}, Iconv.hs:145, applied
 *   left to right into C {@code hs_iconv_open(tocode, fromcode)},
 *   iconv.c:5).</li>
 *   <li>{@code ccall} {@code hs_iconv}, unsafe,
 *   {@code (int64,addr,addr,addr,addr,void#)->word64}: positions are
 *   {@code (cd,inbuf.inleft.outbuf.outleft)} (Haskell Iconv.hs:182 into C
 *   {@code hs_iconv(cd, inbuf, inbytesleft, outbuf, outbytesleft)},
 *   iconv.c:10). The four cell arguments are the Haskell {@code with}
 *   cells: {@code inbuf/outbuf} hold absolute machine addresses of NATIVE
 *   buffer memory, and {@code inleft/outleft} hold {@code size_t}
 *   counts.</li>
 *   <li>{@code ccall} {@code hs_iconv_close}, unsafe,
 *   {@code (int64,void#)->int32}.</li>
 * </ul>
 *
 * <p>Descriptor rule: the codeset names and the four cells are owned NATIVE
 * {@link Addr} refs reusing the frozen physical REF route (owner/span/
 * lifetime metadata); raw scalar addresses are forbidden for storage. The
 * conversion descriptor itself is a numeric private registry handle
 * (INV-HEAP-005: the {@code iconv_t} never escapes as a raw ref); only
 * {@code -1} (error, Haskell {@code throwErrnoIfMinus1}) and positive ids
 * cross the lane. Zero is never a valid handle.
 *
 * <p>ICONV-OWN-001 (no raw-pointer libc call): every address libc
 * dereferences is derived from a validated F-A2 registration — never from
 * a raw cell word. {@link #convert} REQUIRES F-A2-registered pointer
 * cells: the preflight validates both pointer cells through {@link
 * Addr#readAddrOff(long)} (owner-open, span, registration, staleness), so
 * absent or stale words refuse loudly with no native call, errno
 * untouched, and cells unchanged. The preflight further validates that
 * all four cells are writable (never read-only, never lifted-intersecting:
 * libc semantically writes every cell), that both pointee Addrs are
 * NATIVE with open owners and in-span offsets, and that both pointee
 * spans ({@code offset+count}, unsigned) lie inside their segments. The
 * input pointee is read-only-legal (conversion consumes it); the output
 * pointee must be writable. Both pointee spans carry the FULL-range
 * F-STAB guard: libc must neither consume nor clobber a lifted cell's
 * non-authoritative bytes.
 *
 * <p>The call hands libc arena shadow cells, not the real {@code with}
 * memory: libc advances the shadows in place exactly like C, while the
 * real cells stay exactly as preflight validated them until the trusted
 * epilogue runs. The prologue retains the session, all cell owners, and
 * both pointee owners in locals across the downcall. The epilogue runs on
 * ALL call outcomes including {@code -1}: errno from the captured call
 * state, then the advanced pointer bits are ALWAYS published (raw word
 * stores, so partial E2BIG progress lands), then both pointer cells are
 * REINSTALLED F-A2 same-owner/new-offset (span-validated, F-STAB
 * disjointness from the installer), all under the cd session lock. A
 * linkage failure skips the epilogue — the call never happened, so the
 * shadows are discarded and the cells stay preflight-valid. A zero-valued
 * INPUT word ({@code NULL}) rides through unregistered (shift-state
 * reset); libc defines it, and a nonzero post-word on a NULL cell stays
 * unregistered (loud on the next load) since there is no owner to
 * reinstall to. A zero-valued OUTPUT word paired with positive output
 * capacity is refused before any call (ordinary conversion would hand
 * libc an invalid address to write through); a zero-valued OUTPUT word
 * with zero output capacity rides through (no write is possible),
 * which admits the defined NULL-input/NULL-output shift-state reset.
 *
 * <p>Handles are private {@link Session} records ({@code iconv_t} plus the
 * tocode/fromcode names), created by {@link #open} and removed by {@link
 * #close}: the table is bounded by open/close (add-once, remove-once per
 * id; ids never reuse). Each session carries its own lock: concurrent
 * converts on one {@code iconv_t} serialize (the descriptor is not
 * thread-safe for concurrent use), and close vs convert are mutually
 * excluded — close blocks until the in-flight convert (call plus
 * epilogue) completes, and a convert racing a completed close refuses on
 * the membership re-check. No concurrent remove/close can land
 * mid-convert.
 *
 * <p>Errno: failures ({@code (iconv_t)-1}, {@code (size_t)-1}, nonzero
 * close status) set the {@link DeviceErrno} cell from the downcall's
 * captured call state; success preserves it. Unknown/closed handles and
 * malformed addresses refuse loudly before any call (C leaves an invalid
 * descriptor undefined; no errno is invented for it).
 *
 * <p>Binding discipline follows {@link NativeMath} (explicit frozen
 * absolute-path lookup, fail-closed gate, one-way selection, errno
 * capture as the only option). The first candidate library providing all
 * three symbols wins: Darwin libiconv, else the libc candidates (glibc
 * carries iconv; Linux predicted, unverified on this host).
 */
public final class IconvOps {
  private IconvOps() {}

  /** Argument list too long / output full (7 on Linux and Darwin). */
  public static final int E2BIG = 7;

  /**
   * Illegal byte sequence: 92 on Darwin, 84 on Linux (selected from
   * {@code os.name}, the {@link DeviceErrno} EAGAIN precedent).
   */
  public static final int EILSEQ = eilseq();

  private static int eilseq() {
    return System.getProperty("os.name", "").startsWith("Mac") ? 92 : 84;
  }

  /**
   * Frozen iconv providers, absolute paths only, tried in order. First
   * the Darwin libiconv names (dyld-cache-resident), then the libc
   * candidates (glibc carries the iconv symbols; Linux predicted,
   * unverified on this host).
   */
  static final String[] LIBRARY_CANDIDATES = {
    "/usr/lib/libiconv.dylib",
    "/usr/lib/libiconv.2.dylib",
    "/lib/x86_64-linux-gnu/libc.so.6",
    "/usr/lib/x86_64-linux-gnu/libc.so.6",
    "/lib/aarch64-linux-gnu/libc.so.6",
    "/usr/lib/aarch64-linux-gnu/libc.so.6",
    "/lib64/libc.so.6",
  };

  /** Frozen symbol rows, dispatch order. */
  private static final String[] NAMES = {
    "iconv_open", "iconv", "iconv_close",
  };

  private static final int OPEN = 0;
  private static final int CONVERT = 1;
  private static final int CLOSE = 2;

  /** Downcall descriptors in dispatch order; 64-bit {@code size_t}. */
  private static final FunctionDescriptor[] DESCRIPTORS = {
    // iconv_t iconv_open(const char*, const char*)
    FunctionDescriptor.of(ValueLayout.ADDRESS, ValueLayout.ADDRESS, ValueLayout.ADDRESS),
    // size_t iconv(iconv_t, char**, size_t*, char**, size_t*)
    FunctionDescriptor.of(
        ValueLayout.JAVA_LONG,
        ValueLayout.ADDRESS,
        ValueLayout.ADDRESS,
        ValueLayout.ADDRESS,
        ValueLayout.ADDRESS,
        ValueLayout.ADDRESS),
    // int iconv_close(iconv_t)
    FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS),
  };

  /** Captured-state layout ({@code struct{int errno}}); the state segment leads each call. */
  private static final MemoryLayout ERRNO_LAYOUT = Linker.Option.captureStateLayout();

  /** Four shadow cells (inbuf, inleft, outbuf, outleft), 8 bytes each. */
  private static final long SHADOW_BYTES = 32L;

  /**
   * Generous bound on the recorded codeset names: real charset names are
   * tens of bytes; anything longer refuses before the call (no iconv_t
   * leak: the record decodes from the validated slices pre-call).
   */
  private static final long MAX_CODESET_RECORD = 16L * 1024L;

  /**
   * Wave 33H lazy native binding: resolved symbol addresses plus the
   * winning library path. Startup selection ({@link #bind}) resolves
   * every frozen symbol eagerly (fail-closed {@code EXIT_LOAD} on a
   * missing library or symbol); the expensive {@code downcallHandle}
   * adapters link on first use ({@link #handle}/{@link #linkHandle}),
   * so cold launches that never touch iconv pay no adapter cost.
   */
  private static final class Binding {
    final MemorySegment[] addresses;
    volatile MethodHandle[] handles;
    final Object handleLock = new Object();
    final String library;

    Binding(MemorySegment[] addresses, String library) {
      this.addresses = addresses;
      this.handles = new MethodHandle[NAMES.length];
      this.library = library;
    }
  }

  private static final Object SELECT_LOCK = new Object();

  /** Null until {@link #selectNativeProfile} succeeds; never cleared. */
  private static volatile Binding nativeBinding;

  /**
   * One open conversion: the private {@code iconv_t} address (a
   * zero-length global-scope holder, never escaping), the recorded
   * codeset names, and the session lock serializing this cd's converts
   * against each other and against close.
   */
  private static final class Session {
    final MemorySegment desc;
    final String tocode;
    final String fromcode;
    final Object lock = new Object();

    Session(MemorySegment desc, String tocode, String fromcode) {
      this.desc = desc;
      this.tocode = tocode;
      this.fromcode = fromcode;
    }
  }

  /** Guards {@link #SESSIONS}; held only for lookup/insert/remove, never across a call. */
  private static final Object SESSIONS_LOCK = new Object();

  /** Open handle id to its session. Bounded by open/close: add-once, remove-once, no id reuse. */
  private static final HashMap<Long, Session> SESSIONS = new HashMap<>();

  /** Next handle id; ids start at 1 (0 is never valid, -1 is the error lane). */
  private static final AtomicLong NEXT_ID = new AtomicLong(1L);

  /**
   * True once {@link #selectNativeProfile} has succeeded. Never unsets.
   * Package-private: trusted in-package callers only.
   */
  static boolean isNativeProfile() {
    return nativeBinding != null;
  }

  /**
   * The bound iconv provider path. Requires the native profile.
   * Package-private: binding provenance for checks and review records.
   */
  static String boundLibrary() {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: IconvOps boundLibrary requires the native profile");
    }
    return binding.library;
  }

  /**
   * Fail-closed native-access gate. Package-private: trusted in-package
   * callers only.
   */
  static void requireNativeAccess() {
    if (!IconvOps.class.getModule().isNativeAccessEnabled()) {
      throw new IllegalStateException(
          "REFUSED: IconvOps requires JVM native access for this module"
              + " (--enable-native-access=ALL-UNNAMED); refusing to bind iconv"
              + " without the grant");
    }
  }

  /**
   * One-way, idempotent native-profile selection. Package-private:
   * startup selection and same-package checks only.
   */
  static void selectNativeProfile() {
    if (nativeBinding != null) {
      return;
    }
    synchronized (SELECT_LOCK) {
      if (nativeBinding != null) {
        return;
      }
      requireNativeAccess();
      nativeBinding = bind();
    }
  }

  // The restricted call below (explicit library load) is part of the
  // native surface of this seam; the downcall link moved to linkHandle
  // (lazy, on first use). Suppression is scoped to these methods only,
  // and the JVM still requires --enable-native-access at run time.
  //
  // <p>Startup contract: every frozen symbol must resolve here, eagerly,
  // or selection throws leaving the pure profile in force (fail-closed
  // exit 5 upstream). Only the downcallHandle adapter construction is
  // deferred.
  @SuppressWarnings("restricted")
  private static Binding bind() {
    RuntimeException last = null;
    for (String candidate : PosixLibcLookup.extended(LIBRARY_CANDIDATES)) {
      SymbolLookup lookup;
      try {
        lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
      } catch (RuntimeException e) {
        last = e;
        continue;
      }
      MemorySegment[] addresses = new MemorySegment[NAMES.length];
      boolean complete = true;
      for (int i = 0; i < NAMES.length; i++) {
        var found = lookup.find(NAMES[i]);
        if (found.isEmpty()) {
          complete = false;
          break;
        }
        addresses[i] = found.get();
      }
      if (!complete) {
        continue;
      }
      return new Binding(addresses, candidate);
    }
    throw new IllegalStateException(
        "IconvOps native-profile selection failed: no frozen iconv candidate"
            + " provided every symbol"
            + (last == null ? "" : ": " + last),
        last);
  }

  /** Lazily links (and memoizes) one downcall handle; thread-safe per handle. */
  @SuppressWarnings("restricted")
  private static MethodHandle linkHandle(Binding binding, int index) {
    try {
      return Linker.nativeLinker()
          .downcallHandle(
              binding.addresses[index],
              DESCRIPTORS[index],
              Linker.Option.captureCallState("errno"));
    } catch (IllegalCallerException e) {
      throw new IllegalStateException(
          "REFUSED: IconvOps native-profile selection denied while linking: " + e, e);
    } catch (RuntimeException e) {
      throw new IllegalStateException("IconvOps downcall linking failed: " + e, e);
    }
  }

  private static MethodHandle handle(int index, String facade) {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw refuseNoProfile(facade);
    }
    MethodHandle h = binding.handles[index];
    if (h != null) {
      return h;
    }
    synchronized (binding.handleLock) {
      h = binding.handles[index];
      if (h == null) {
        h = linkHandle(binding, index);
        MethodHandle[] next = binding.handles.clone();
        next[index] = h;
        binding.handles = next;
      }
      return h;
    }
  }

  /**
   * The live NATIVE owner/offset of a storage address, refusing null,
   * non-NATIVE profiles, and closed/missing owners before any syscall.
   */
  private static NativeSegment liveOwner(Addr addr, String what) {
    if (addr == null) {
      throw refuseNullAddr(what);
    }
    if (addr.profile() != Addr.Profile.NATIVE) {
      throw refuseNonNative(what);
    }
    if (!(addr.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw refuseClosedOwner(what);
    }
    return seg;
  }

  /**
   * A verified NUL-terminated codeset slice: scans for the terminator
   * from the offset within the span (libc must not read past the
   * allocation) and returns the real-address slice. Refuses negative
   * offsets and unterminated spans.
   */
  private static MemorySegment cstringSlice(Addr addr, String what) {
    NativeSegment seg = liveOwner(addr, what);
    long offset = addr.token;
    long size = seg.byteSize();
    if (offset < 0L || Long.compareUnsigned(offset, size) > 0) {
      throw refuseOffsetOutside(what, size);
    }
    long at = offset;
    while (at < size && seg.getByte(at) != 0) {
      at++;
    }
    if (at >= size) {
      throw refuseUnterminated(what);
    }
    return seg.segment().asSlice(offset, at - offset + 1);
  }

  /** The recorded codeset text of a verified slice (terminator dropped), decoded pre-call. */
  private static String cstringText(MemorySegment slice, String what) {
    long len = slice.byteSize() - 1;
    if (len < 0L || len > MAX_CODESET_RECORD) {
      throw refuseRecordOverBound(what, len);
    }
    byte[] bytes = new byte[(int) len];
    if (len > 0) {
      MemorySegment.copy(slice, 0, MemorySegment.ofArray(bytes), 0, len);
    }
    return new String(bytes, StandardCharsets.US_ASCII);
  }

  /**
   * One 8-byte {@code with} cell's live owner. Contents are unrestricted
   * (zero rides through to libc); the span must hold the full cell,
   * overflow-safe.
   */
  private static NativeSegment cellOwner(Addr addr, String what) {
    NativeSegment seg = liveOwner(addr, what);
    long offset = addr.token;
    long size = seg.byteSize();
    if (offset < 0L || offset > size - 8L || size < 8L) {
      throw refuseCellOutside(what, size);
    }
    return seg;
  }

  /** A preflight-validated pointer cell: owner, offset, F-A2 pointee, and current word. */
  private record PtrCell(NativeSegment cellSeg, long cellOff, Addr pointee, long word) {}

  /** A preflight-validated count cell: owner, offset, and current {@code size_t} word. */
  private record CountCell(NativeSegment seg, long off, long count) {}

  /** A validated registration pair: cell owner/offset, pointee owner/offset, and word bits. */
  private record CellTarget(
      NativeSegment cellSeg, long cellOff, NativeSegment target, long targetOff, long bits) {}

  /**
   * Pointer-cell preflight: shape (NATIVE, open, full 8-byte span),
   * writability (libc semantically writes every cell), the 8-byte F-STAB
   * guard, then F-A2 validation through {@link Addr#readAddrOff(long)}
   * (registration plus staleness). A PURE result is the zero rule: the
   * word must be 0 and rides through as {@code NULL} (shift-state reset);
   * a nonzero word disagreeing with a PURE load is a torn observation
   * and fails closed.
   */
  private static PtrCell preflightPtrCell(Addr cell, String what) {
    String op = "convert " + what;
    NativeSegment seg = cellOwner(cell, op);
    if (seg.segment().isReadOnly()) {
      throw refuseReadOnlyCell(op);
    }
    cell.refuseIfLiftedIntersect("IconvOps " + op + " cell", cell.token, 8);
    Addr pointee = cell.readAddrOff(0);
    long word = seg.getLong(cell.token);
    if (pointee.profile() != Addr.Profile.NATIVE) {
      if (word != 0L) {
        throw refuseTornWord(op);
      }
      return new PtrCell(seg, cell.token, null, 0L);
    }
    return new PtrCell(seg, cell.token, pointee, word);
  }

  /** Count-cell preflight: shape, writability, and the 8-byte F-STAB guard. */
  private static CountCell preflightCountCell(Addr cell, String what) {
    String op = "convert " + what;
    NativeSegment seg = cellOwner(cell, op);
    if (seg.segment().isReadOnly()) {
      throw refuseReadOnlyCell(op);
    }
    cell.refuseIfLiftedIntersect("IconvOps " + op + " cell", cell.token, 8);
    return new CountCell(seg, cell.token, seg.getLong(cell.token));
  }

  /**
   * Pointee-span preflight: the unsigned {@code offset+count} span must
   * lie inside the target (so libc cannot read or write past the
   * allocation). The output pointee must be writable; the input pointee
   * is read-only-legal. Both spans carry the FULL-range F-STAB guard: a
   * NULL pointee has no span and skips (libc defines the call).
   */
  private static void preflightPointee(PtrCell p, long count, boolean writable, String what) {
    if (p.pointee == null) {
      return;
    }
    NativeSegment target = (NativeSegment) p.pointee.owner;
    long off = p.pointee.token;
    long size = target.byteSize();
    if (off < 0L
        || Long.compareUnsigned(off, size) > 0
        || Long.compareUnsigned(count, size - off) > 0) {
      throw refusePointeeSpan(what, off, count, size);
    }
    if (writable && target.segment().isReadOnly()) {
      throw refusePointeeReadOnly(what);
    }
    p.pointee.refuseIfLiftedIntersect("IconvOps convert " + what + " pointee", off, count);
  }

  /**
   * Merge-preserving F-A2 install: co-registered cells on this source
   * survive (rebuilt as fresh targets), the additions win on collision.
   * F-STAB disjointness is enforced by {@link Addr#installPointerCells}
   * (an F-A2 cell overlapping a lifted cell refuses there).
   */
  private static void installMerged(
      NativeSegment source, Map<Long, Addr.PointerTarget> additions) {
    Map<Long, Addr.PointerTarget> merged = new LinkedHashMap<>();
    NativeSegment.PointerCellTable existing = source.pointerCells();
    if (existing != null) {
      for (Map.Entry<Long, NativeSegment.PointerCell> entry : existing.cells().entrySet()) {
        merged.put(
            entry.getKey(),
            new Addr.PointerTarget(entry.getValue().target(), entry.getValue().targetOffset()));
      }
    }
    merged.putAll(additions);
    Addr.installPointerCells(source, merged);
  }

  /**
   * Trusted same-package registration of one conversion's two pointer
   * cells (the Haskell {@code with} pair): validates both cells
   * (NATIVE, open, full 8-byte span, writable — never read-only — and
   * the 8-byte F-STAB guard against lifted intersection) and both
   * pointee Addrs (NATIVE, open, offset in {@code [0, size]}), writes
   * the pointer words, then release-publishes the F-A2 tables. Both
   * F-STAB preflights land before either raw store, so a refusal
   * preserves both cells' bytes and tables. Direction-agnostic:
   * read-only pointees register fine (read-only input is legal);
   * {@link #convert} applies the output-writability rule. NULL cells
   * are never registered (they ride through unregistered). A shared
   * source owner additionally refuses overlapping (but unequal) cell
   * ranges, since one word cannot hold two pointers.
   */
  static void registerCells(Addr inPtrCell, Addr inPointee, Addr outPtrCell, Addr outPointee) {
    // Validate everything before any state change.
    CellTarget in = validatedPair(inPtrCell, inPointee, "inbuf");
    CellTarget out = validatedPair(outPtrCell, outPointee, "outbuf");
    if (in.cellSeg == out.cellSeg
        && in.cellOff != out.cellOff
        && Math.abs(in.cellOff - out.cellOff) < 8L) {
      throw refuseOverlap();
    }
    // Trusted-producer order: words first, then release-publish. Each
    // install merges co-registered cells, so a shared-source pair
    // composes across the two installs (an identical cell twice is
    // last-wins coherent).
    in.cellSeg.setLong(in.cellOff, in.bits);
    out.cellSeg.setLong(out.cellOff, out.bits);
    installMerged(in.cellSeg, Map.of(in.cellOff, new Addr.PointerTarget(in.target, in.targetOff)));
    installMerged(
        out.cellSeg, Map.of(out.cellOff, new Addr.PointerTarget(out.target, out.targetOff)));
  }

  /** Validate one registration pair; no state change. */
  private static CellTarget validatedPair(Addr cell, Addr pointee, String what) {
    String op = "registerCells " + what;
    NativeSegment seg = cellOwner(cell, op);
    if (seg.segment().isReadOnly()) {
      throw refuseReadOnlyCell(op);
    }
    // F-STAB preflight BEFORE any store: a lifted cell owns its full
    // 8-byte range's meaning, so registering over it (even partially)
    // would clobber non-authoritative bytes before the installer could
    // refuse. Both pairs validate before either word is written.
    cell.refuseIfLiftedIntersect("IconvOps " + op + " cell", cell.token, 8);
    if (pointee == null) {
      throw refuseNullPointee(op);
    }
    if (pointee.profile() != Addr.Profile.NATIVE) {
      throw refusePointeeNonNative(op);
    }
    if (!(pointee.owner instanceof NativeSegment target) || target.isClosed()) {
      throw refusePointeeOwner(op);
    }
    long targetOff = pointee.token;
    if (targetOff < 0L || targetOff > target.byteSize()) {
      throw refusePointeeOffset(op, target.byteSize());
    }
    long bits;
    try {
      bits = Math.addExact(target.baseAddress(), targetOff);
    } catch (ArithmeticException e) {
      throw refusePointeeOverflow(op);
    }
    return new CellTarget(seg, cell.token, target, targetOff, bits);
  }

  /**
   * Epilogue reinstall: same owner, advanced offset, span-validated. A
   * NULL pre-call has no owner to reinstall to (the zero rule covers a
   * 0 post-word; a nonzero post-word stays unregistered and refuses on
   * the next load). The publish already landed, so a reinstall refusal
   * leaves an honestly stale cell, never a silent retarget.
   */
  private static void reinstall(PtrCell p, long newWord, String what) {
    if (p.pointee == null) {
      return;
    }
    NativeSegment target = (NativeSegment) p.pointee.owner;
    long newOff = newWord - target.baseAddress();
    if (newOff < 0L || newOff > target.byteSize()) {
      throw refuseAdvancedOutside(what, target.byteSize());
    }
    installMerged(
        p.cellSeg, Map.of(p.cellOff, new Addr.PointerTarget(target, newOff)));
  }

  private static int capturedErrno(MemorySegment state) {
    return state.get(ValueLayout.JAVA_INT, 0);
  }

  private static IllegalStateException failed(String symbol, Throwable cause) {
    return new IllegalStateException("IconvOps downcall failed: " + symbol + ": " + cause, cause);
  }

  /*
   * Outlined convert-path refusal builders (See Note [B3 Compact Cont Inline Budget] in {@link
   * HsHandle}): every `convert`/`convertLocked`/`close`/`registerCells` entry funnels its
   * refusal arms through these cold builders, so the hot entries pay one branch plus one call
   * and no string concatenation. Each message is verbatim (same class, same text, same cause
   * shape); only the formatting moved. Zero new flags, zero workload identity (INV-QUAL-006).
   */

  private static IllegalStateException refuseNoProfile(String facade) {
    return new IllegalStateException("REFUSED: IconvOps " + facade + " requires the native profile;"
        + " pure profile has no iconv binding");
  }

  private static IllegalStateException refuseNullAddr(String what) {
    return new IllegalStateException("REFUSED: IconvOps " + what + " with null Addr");
  }

  private static IllegalStateException refuseNonNative(String what) {
    return new IllegalStateException(
        "REFUSED: IconvOps " + what + " address is not a NATIVE Addr");
  }

  private static IllegalStateException refuseClosedOwner(String what) {
    return new IllegalStateException(
        "REFUSED: IconvOps " + what + " native Addr owner closed or missing");
  }

  private static IllegalStateException refuseOffsetOutside(String what, long size) {
    return new IllegalStateException(
        "REFUSED: IconvOps " + what + " offset outside segment of " + size);
  }

  private static IllegalStateException refuseUnterminated(String what) {
    return new IllegalStateException(
        "REFUSED: IconvOps " + what + " codeset not NUL-terminated in span");
  }

  private static IllegalStateException refuseRecordOverBound(String what, long len) {
    return new IllegalStateException(
        "REFUSED: IconvOps " + what + " codeset record length " + len + " over bound");
  }

  private static IllegalStateException refuseCellOutside(String what, long size) {
    return new IllegalStateException(
        "REFUSED: IconvOps " + what + " cell outside segment of " + size);
  }

  private static IllegalStateException refuseReadOnlyCell(String op) {
    return new IllegalStateException(
        "REFUSED: IconvOps " + op + " cell is on read-only native storage");
  }

  private static IllegalStateException refuseTornWord(String op) {
    return new IllegalStateException(
        "REFUSED: IconvOps " + op + " observed a torn pointer word");
  }

  private static IllegalStateException refusePointeeSpan(
      String what, long off, long count, long size) {
    return new IllegalStateException("REFUSED: IconvOps convert "
        + what
        + " pointee span "
        + Long.toUnsignedString(off)
        + "+"
        + Long.toUnsignedString(count)
        + " over segment of "
        + size);
  }

  private static IllegalStateException refusePointeeReadOnly(String what) {
    return new IllegalStateException(
        "REFUSED: IconvOps convert " + what + " pointee is on read-only native storage");
  }

  private static IllegalStateException refuseUnknownHandle(String op, long cd) {
    return new IllegalStateException(
        "REFUSED: IconvOps " + op + " on unknown or closed handle " + cd);
  }

  private static IllegalStateException refuseNullOutput() {
    return new IllegalStateException("REFUSED: IconvOps convert outbuf has a NULL output pointer"
        + " with positive output capacity (ordinary conversion would hand"
        + " libc an invalid write address; zero-capacity NULL output"
        + " rides through as shift-state reset)");
  }

  private static IllegalStateException refuseNullPointee(String op) {
    return new IllegalStateException("REFUSED: IconvOps " + op + " with null pointee Addr");
  }

  private static IllegalStateException refusePointeeNonNative(String op) {
    return new IllegalStateException("REFUSED: IconvOps "
        + op
        + " pointee is not a NATIVE Addr (NULL cells ride through"
        + " unregistered; they are never registered)");
  }

  private static IllegalStateException refusePointeeOwner(String op) {
    return new IllegalStateException(
        "REFUSED: IconvOps " + op + " pointee owner closed or missing");
  }

  private static IllegalStateException refusePointeeOffset(String op, long size) {
    return new IllegalStateException("REFUSED: IconvOps " + op + " pointee offset outside segment of "
        + size);
  }

  private static IllegalStateException refusePointeeOverflow(String op) {
    return new IllegalStateException("REFUSED: IconvOps " + op + " pointee address overflow");
  }

  private static IllegalStateException refuseOverlap() {
    return new IllegalStateException(
        "REFUSED: IconvOps registerCells inbuf/outbuf cells overlap in one source owner");
  }

  private static IllegalStateException refuseAdvancedOutside(String what, long size) {
    return new IllegalStateException("REFUSED: IconvOps convert " + what
        + " advanced pointer outside segment of " + size);
  }

  /**
   * {@code iconv_t iconv_open(tocode, fromcode)}: zero-copy against the
   * verified codeset slices. Unknown charsets fail with -1/EINVAL from
   * libc, like C; success mints a fresh positive handle id and records
   * the session ({@code iconv_t} plus codeset names).
   *
   * @param tocode NATIVE {@link Addr} of a NUL-terminated codeset name
   * @param fromcode NATIVE {@link Addr} of a NUL-terminated codeset name
   * @return handle id (positive), or -1 with errno set
   */
  public static long open(Addr tocode, Addr fromcode) {
    MethodHandle h = handle(OPEN, "open");
    MemorySegment to = cstringSlice(tocode, "open tocode");
    MemorySegment from = cstringSlice(fromcode, "open fromcode");
    // Record text decodes pre-call, so a refusal cannot leak an iconv_t.
    String toText = cstringText(to, "open tocode");
    String fromText = cstringText(from, "open fromcode");
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(ERRNO_LAYOUT);
      MemorySegment rc = (MemorySegment) h.invokeExact(state, to, from);
      if (rc.address() == -1L) {
        DeviceErrno.set(capturedErrno(state));
        return -1L;
      }
      long id = NEXT_ID.getAndIncrement();
      Session sess = new Session(MemorySegment.ofAddress(rc.address()), toText, fromText);
      synchronized (SESSIONS_LOCK) {
        SESSIONS.put(Long.valueOf(id), sess);
      }
      return id;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("iconv_open", t);
    }
  }

  /**
   * {@code size_t iconv(cd, inbuf, inleft, outbuf, outleft)} against
   * arena shadow cells, which iconv advances in place exactly like C.
   * Both pointer cells must be F-A2-registered (see {@link
   * #registerCells}): unregistered or stale words refuse before any
   * call, with errno untouched and cells unchanged. A NULL input word
   * rides through unregistered (shift-state reset); a NULL output word
   * with positive output capacity refuses before any call (it would
   * hand libc an invalid write address), while a NULL output word with
   * zero output capacity rides through — the defined
   * NULL-input/NULL-output shift-state reset. On every call outcome
   * including {@code -1}, the epilogue sets errno, publishes the
   * advanced words, and reinstalls both pointer cells same-owner/
   * new-offset under the cd session lock.
   *
   * @param cd handle id from {@link #open}
   * @return irreversible-conversion count, or -1 ({@code (size_t)-1},
   *     all-ones word64) with errno set (E2BIG/EILSEQ/EINVAL)
   */
  public static long convert(
      long cd, Addr inBuf, Addr inLeft, Addr outBuf, Addr outLeft) {
    MethodHandle h = handle(CONVERT, "convert");
    Session sess;
    synchronized (SESSIONS_LOCK) {
      sess = SESSIONS.get(Long.valueOf(cd));
      if (sess == null) {
        throw refuseUnknownHandle("convert", cd);
      }
    }
    // Per-cd session lock: converts on one iconv_t serialize, and close
    // blocks until the in-flight convert (call plus epilogue) finishes.
    // The membership re-check under the table lock closes the
    // lookup-to-lock race: a close completing in between removes the
    // entry, and this convert refuses instead of using a dead iconv_t.
    // Lock order is session -> table here; no path takes table ->
    // session, so there is no cycle.
    synchronized (sess.lock) {
      synchronized (SESSIONS_LOCK) {
        if (SESSIONS.get(Long.valueOf(cd)) != sess) {
          throw refuseUnknownHandle("convert", cd);
        }
      }
      return convertLocked(h, sess, inBuf, inLeft, outBuf, outLeft);
    }
  }

  /**
   * The session-locked body of {@link #convert}: preflight, shadowed
   * call, epilogue. The session, all cell owners, and both pointee
   * owners stay in locals across the downcall (the epilogue uses them,
   * so no fence is needed). A segment close racing this call is
   * UNQUALIFIED (ADR 0022 D5): it fails loud in the epilogue reinstall
   * instead of silently retargeting.
   */
  private static long convertLocked(
      MethodHandle h, Session sess, Addr inBuf, Addr inLeft, Addr outBuf, Addr outLeft) {
    PtrCell inPtr = preflightPtrCell(inBuf, "inbuf");
    CountCell inCount = preflightCountCell(inLeft, "inleft");
    PtrCell outPtr = preflightPtrCell(outBuf, "outbuf");
    CountCell outCount = preflightCountCell(outLeft, "outleft");
    preflightPointee(inPtr, inCount.count, false, "inbuf");
    preflightPointee(outPtr, outCount.count, true, "outbuf");
    // NULL-output guard: the zero rule admits a NULL pointee past the
    // span checks (it has no span), which is exactly right for the
    // NULL-input shift-state reset — but a NULL *outbuf paired with
    // positive output capacity would hand libc an invalid output
    // address to write through. Only that incoherent pair refuses
    // here, before the shadows exist: no native call, errno untouched,
    // cells and bytes preserved. A NULL *outbuf with zero output
    // capacity rides through (no write is possible), which admits the
    // defined NULL-input/NULL-output shift-state reset. The count
    // holds size_t bits, so any nonzero word is positive capacity.
    if (outPtr.pointee == null && outCount.count != 0L) {
      throw refuseNullOutput();
    }
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment shadow = arena.allocate(SHADOW_BYTES, 8);
      shadow.set(ValueLayout.JAVA_LONG, 0, inPtr.word);
      shadow.set(ValueLayout.JAVA_LONG, 8, inCount.count);
      shadow.set(ValueLayout.JAVA_LONG, 16, outPtr.word);
      shadow.set(ValueLayout.JAVA_LONG, 24, outCount.count);
      MemorySegment state = arena.allocate(ERRNO_LAYOUT);
      long rc =
          (long)
              h.invokeExact(
                  state,
                  sess.desc,
                  shadow.asSlice(0, 8),
                  shadow.asSlice(8, 8),
                  shadow.asSlice(16, 8),
                  shadow.asSlice(24, 8));
      if (rc == -1L) {
        DeviceErrno.set(capturedErrno(state));
      }
      long inWord = shadow.get(ValueLayout.JAVA_LONG, 0);
      long inLeftNew = shadow.get(ValueLayout.JAVA_LONG, 8);
      long outWord = shadow.get(ValueLayout.JAVA_LONG, 16);
      long outLeftNew = shadow.get(ValueLayout.JAVA_LONG, 24);
      // Publish: the advanced words are truth about what libc did,
      // including partial progress on -1 (E2BIG). Trusted raw word
      // stores; a later reinstall refusal cannot unwrite them (the
      // next load then stale-refuses honestly).
      inPtr.cellSeg.setLong(inPtr.cellOff, inWord);
      inCount.seg.setLong(inCount.off, inLeftNew);
      outPtr.cellSeg.setLong(outPtr.cellOff, outWord);
      outCount.seg.setLong(outCount.off, outLeftNew);
      reinstall(inPtr, inWord, "inbuf");
      reinstall(outPtr, outWord, "outbuf");
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("iconv", t);
    }
  }

  /**
   * {@code int iconv_close(cd)}: releases the handle. Unknown or
   * already-closed handles refuse (C leaves an invalid descriptor
   * undefined; no errno is invented). The sole remover serializes
   * against an in-flight convert on the session lock, so the
   * descriptor is released only after that convert's epilogue.
   *
   * @return 0, or -1 with errno set
   */
  public static int close(long cd) {
    MethodHandle h = handle(CLOSE, "close");
    Session sess;
    synchronized (SESSIONS_LOCK) {
      sess = SESSIONS.remove(Long.valueOf(cd));
      if (sess == null) {
        throw refuseUnknownHandle("close", cd);
      }
    }
    synchronized (sess.lock) {
      try (Arena arena = Arena.ofConfined()) {
        MemorySegment state = arena.allocate(ERRNO_LAYOUT);
        int rc = (int) h.invokeExact(state, sess.desc);
        if (rc != 0) {
          DeviceErrno.set(capturedErrno(state));
        }
        return rc;
      } catch (IllegalStateException e) {
        throw e;
      } catch (Throwable t) {
        throw failed("iconv_close", t);
      }
    }
  }

  // ---- w276-s3b: handle-encoding modes + pure transcoding ----
  // GHC TextEncoding error modes over UTF-8/UTF-16/Latin1/ASCII. The native
  // lane above stays byte-exact C iconv; this hand-rolled lane (no charset
  // decoder) gives deterministic STRICT/REPLACE/TRANSLITERATE/IGNORE
  // behaviour for hSetEncoding/hGetContents consumers. STRICT refuses
  // malformed input and unmappable output; TRANSLITERATE also applies on
  // decode (malformed -> U+FFFD, then '?' if the target cannot hold it).

  /** Decoding/encoding error mode (GHC {@code TextEncoding} modes). */
  public enum ErrorMode {
    STRICT,
    REPLACE,
    TRANSLITERATE,
    IGNORE,
    // W302: lossless-or-refuse roundtrip (libiconv //ROUNDTRIP): bytes
    // that do not convert map to U+DC00..U+DCFF so they encode back
    // byte-identically (encoding004 testRoundtripping).
    ROUNDTRIP
  }

  /** A canonical codeset plus its error mode, parsed from e.g. {@code UTF-8//TRANSLIT}. */
  public record ParsedEncoding(String codeset, ErrorMode mode) {}

  private static IllegalStateException refuseEncoding(String why) {
    return new IllegalStateException("REFUSED: IconvOps " + why);
  }

  /**
   * Canonicalise a handle-encoding name (aliases accepted, any {@code //suffix}
   * stripped). Supported: UTF-8, UTF-16, UTF-16LE, UTF-16BE, ISO-8859-1,
   * US-ASCII. Unknown/null/empty names refuse loudly; no errno is touched.
   */
  public static String canonicalCodeset(String name) {
    if (name == null) {
      throw refuseEncoding("encoding name is null");
    }
    String base = name.trim();
    int slash = base.indexOf("//");
    if (slash >= 0) {
      base = base.substring(0, slash).trim();
    }
    String n = base.toUpperCase(Locale.ROOT).replace('_', '-');
    return switch (n) {
      case "UTF-8", "UTF8" -> "UTF-8";
      case "UTF-16", "UTF16" -> "UTF-16";
      case "UTF-16LE", "UTF16LE" -> "UTF-16LE";
      case "UTF-16BE", "UTF16BE" -> "UTF-16BE";
      case "ISO-8859-1", "ISO8859-1", "ISO8859", "ISO-8859", "LATIN1", "LATIN-1" -> "ISO-8859-1";
      case "US-ASCII", "USASCII", "ASCII", "ANSI-X3.4-1968" -> "US-ASCII";
      // W302 (encoding004): representative DBCS/SBCS codesets.
      case "CP936", "MSCP936", "GBK" -> "CP936";
      case "CP1251", "MSCP1251", "WINDOWS-1251" -> "CP1251";
      default -> throw refuseEncoding(
          "unsupported encoding '" + (base.length() <= 32 ? base : base.substring(0, 32) + "...") + "'");
    };
  }

  /**
   * Parse {@code codeset[//TRANSLIT|//IGNORE|//REPLACE|//STRICT|//ROUNDTRIP]}.
   * ROUNDTRIP is STRICT (lossless-or-refuse). Unknown suffixes refuse.
   */
  public static ParsedEncoding parseEncoding(String name) {
    if (name == null) {
      throw refuseEncoding("encoding name is null");
    }
    String base = name.trim();
    int slash = base.indexOf("//");
    if (slash < 0) {
      return new ParsedEncoding(canonicalCodeset(base), ErrorMode.STRICT);
    }
    String suffix = base.substring(slash + 2).trim().toUpperCase(Locale.ROOT);
    ErrorMode mode =
        switch (suffix) {
          case "TRANSLIT" -> ErrorMode.TRANSLITERATE;
          case "IGNORE" -> ErrorMode.IGNORE;
          case "REPLACE" -> ErrorMode.REPLACE;
          case "STRICT" -> ErrorMode.STRICT;
          case "ROUNDTRIP" -> ErrorMode.ROUNDTRIP;
          default -> throw refuseEncoding("unsupported encoding suffix '//" + suffix + "'");
        };
    return new ParsedEncoding(canonicalCodeset(base.substring(0, slash)), mode);
  }

  /**
   * The native {@code iconv_open} codeset for a target+mode: TRANSLITERATE /
   * IGNORE gain the libiconv {@code //TRANSLIT}//{@code //IGNORE} suffix only
   * for the narrow targets (Latin1/ASCII) where unmappable output exists.
   */
  public static String iconvCodeset(String name, ErrorMode mode) {
    if (mode == null) {
      throw refuseEncoding("error mode is null");
    }
    String codeset = canonicalCodeset(name);
    if (mode == ErrorMode.ROUNDTRIP) {
      return codeset + "//ROUNDTRIP";
    }
    boolean narrow = codeset.equals("ISO-8859-1") || codeset.equals("US-ASCII");
    if (!narrow) {
      return codeset;
    }
    return switch (mode) {
      case TRANSLITERATE -> codeset + "//TRANSLIT";
      case IGNORE -> codeset + "//IGNORE";
      case STRICT, REPLACE, ROUNDTRIP -> codeset;
    };
  }

  /** STRICT transcoding between supported encodings. */
  public static byte[] transcode(byte[] input, String fromEncoding, String toEncoding) {
    return transcode(input, fromEncoding, toEncoding, ErrorMode.STRICT);
  }

  /**
   * Transcode {@code input} between supported encodings under {@code mode}.
   * Generic UTF-16 decodes by BOM (default little-endian) and encodes with a
   * little-endian BOM; UTF-16LE/BE carry no BOM. Refusals are
   * {@link IllegalStateException} with {@code REFUSED:} diagnostics.
   */
  public static byte[] transcode(
      byte[] input, String fromEncoding, String toEncoding, ErrorMode mode) {
    if (input == null) {
      throw refuseEncoding("transcode input is null");
    }
    if (mode == null) {
      throw refuseEncoding("error mode is null");
    }
    ParsedEncoding peFrom = parseEncoding(fromEncoding);
    ParsedEncoding peTo = parseEncoding(toEncoding);
    String from = peFrom.codeset();
    String to = peTo.codeset();
    // W302: a //ROUNDTRIP (or other) suffix on either name selects that
    // mode when the caller passed plain STRICT, mirroring mkTextEncoding
    // ("CP936//ROUNDTRIP") in GHC.IO.Encoding.Iconv.
    ErrorMode eff = mode;
    if (eff == ErrorMode.STRICT) {
      if (peFrom.mode() != ErrorMode.STRICT) {
        eff = peFrom.mode();
      } else if (peTo.mode() != ErrorMode.STRICT) {
        eff = peTo.mode();
      }
    }
    int[] cps = decodeAll(input, from, eff);
    return encodeAll(cps, to, eff);
  }

  private static IllegalStateException refuseDecode(String from, int at) {
    return refuseEncoding("malformed " + from + " input at byte " + at);
  }

  private static IllegalStateException refuseEncode(String to, int cp, int at) {
    return refuseEncoding(
        "code point U+" + Integer.toHexString(cp) + " unmappable in " + to + " at index " + at);
  }

  /** Whether a malformed sequence is consumed; STRICT refuses here. */
  private static boolean onMalformed(String from, int at, ErrorMode mode, IntBuf out) {
    if (mode == ErrorMode.STRICT) {
      throw refuseDecode(from, at);
    }
    if (mode != ErrorMode.IGNORE) {
      out.add(0xFFFD);
    }
    return true;
  }

  private static final class IntBuf {
    int[] a = new int[16];
    int n;

    void add(int v) {
      if (n == a.length) {
        a = Arrays.copyOf(a, n * 2);
      }
      a[n++] = v;
    }
  }

  private static int[] decodeAll(byte[] in, String from, ErrorMode mode) {
    IntBuf out = new IntBuf();
    switch (from) {
      case "UTF-8" -> decodeUtf8(in, mode, out);
      case "UTF-16", "UTF-16LE", "UTF-16BE" -> decodeUtf16(in, from, mode, out);
      case "ISO-8859-1" -> {
        for (byte b : in) {
          out.add(b & 0xFF);
        }
      }
      case "US-ASCII" -> {
        for (int i = 0; i < in.length; i++) {
          int b = in[i] & 0xFF;
          if (b > 0x7F) {
            if (mode == ErrorMode.ROUNDTRIP) {
              out.add(0xDC00 + b);
            } else {
              onMalformed(from, i, mode, out);
            }
          } else {
            out.add(b);
          }
        }
      }
      case "CP1251" -> decodeCp1251(in, mode, out);
      case "CP936" -> decodeCp936(in, mode, out);
      default -> throw refuseEncoding("unsupported encoding '" + from + "'");
    }
    return Arrays.copyOf(out.a, out.n);
  }

  private static void decodeUtf8(byte[] in, ErrorMode mode, IntBuf out) {
    int i = 0;
    while (i < in.length) {
      int b0 = in[i] & 0xFF;
      if (b0 < 0x80) {
        out.add(b0);
        i++;
        continue;
      }
      int len = b0 >= 0xF0 ? 4 : b0 >= 0xE0 ? 3 : b0 >= 0xC2 ? 2 : 0;
      int cp = len == 2 ? b0 & 0x1F : len == 3 ? b0 & 0x0F : len == 4 ? b0 & 0x07 : -1;
      boolean bad = len == 0 || i + len > in.length;
      for (int k = 1; !bad && k < len; k++) {
        int bx = in[i + k] & 0xFF;
        if ((bx & 0xC0) != 0x80) {
          bad = true;
        } else {
          cp = (cp << 6) | (bx & 0x3F);
        }
      }
      if (!bad && (cp < (len == 2 ? 0x80 : len == 3 ? 0x800 : 0x10000)
          || cp > 0x10FFFF || (cp >= 0xD800 && cp <= 0xDFFF))) {
        bad = true;
      }
      if (bad) {
        if (mode == ErrorMode.ROUNDTRIP) {
          out.add(0xDC00 + b0);
        } else {
          onMalformed("UTF-8", i, mode, out);
        }
        i++;
      } else {
        out.add(cp);
        i += len;
      }
    }
  }

  private static int unit(byte[] in, int i, boolean le) {
    int a = in[i] & 0xFF;
    int b = in[i + 1] & 0xFF;
    return le ? a | (b << 8) : (a << 8) | b;
  }

  private static void decodeUtf16(byte[] in, String from, ErrorMode mode, IntBuf out) {
    boolean le = !from.equals("UTF-16BE");
    int i = 0;
    if (from.equals("UTF-16") && in.length >= 2) {
      int b0 = in[0] & 0xFF;
      int b1 = in[1] & 0xFF;
      if (b0 == 0xFF && b1 == 0xFE) {
        le = true;
        i = 2;
      } else if (b0 == 0xFE && b1 == 0xFF) {
        le = false;
        i = 2;
      }
    }
    while (i < in.length) {
      if (i + 2 > in.length) {
        onMalformed(from, i, mode, out);
        break;
      }
      int u = unit(in, i, le);
      if (u >= 0xD800 && u <= 0xDBFF) {
        if (i + 4 <= in.length) {
          int v = unit(in, i + 2, le);
          if (v >= 0xDC00 && v <= 0xDFFF) {
            out.add(0x10000 + ((u - 0xD800) << 10) + (v - 0xDC00));
            i += 4;
            continue;
          }
        }
        onMalformed(from, i, mode, out);
        i += 2;
      } else if (u >= 0xDC00 && u <= 0xDFFF) {
        onMalformed(from, i, mode, out);
        i += 2;
      } else {
        out.add(u);
        i += 2;
      }
    }
  }

  private static byte[] encodeAll(int[] cps, String to, ErrorMode mode) {
    ByteArrayOutputStream out = new ByteArrayOutputStream();
    if (to.equals("UTF-16")) {
      out.write(0xFF);
      out.write(0xFE);
    }
    for (int idx = 0; idx < cps.length; idx++) {
      int cp = cps[idx];
      switch (to) {
        case "UTF-8" -> writeUtf8(out, cp);
        case "UTF-16", "UTF-16LE", "UTF-16BE" -> writeUtf16(out, cp, !to.equals("UTF-16BE"));
        case "ISO-8859-1" -> writeNarrow(out, cp, 0xFF, to, mode, idx);
        case "US-ASCII" -> writeNarrow(out, cp, 0x7F, to, mode, idx);
        case "CP1251" -> writeCp1251(out, cp, mode, idx);
        case "CP936" -> writeCp936(out, cp, mode, idx);
        default -> throw refuseEncoding("unsupported encoding '" + to + "'");
      }
    }
    return out.toByteArray();
  }

  private static void writeUtf8(ByteArrayOutputStream out, int cp) {
    if (cp < 0x80) {
      out.write(cp);
    } else if (cp < 0x800) {
      out.write(0xC0 | (cp >> 6));
      out.write(0x80 | (cp & 0x3F));
    } else if (cp < 0x10000) {
      out.write(0xE0 | (cp >> 12));
      out.write(0x80 | ((cp >> 6) & 0x3F));
      out.write(0x80 | (cp & 0x3F));
    } else {
      out.write(0xF0 | (cp >> 18));
      out.write(0x80 | ((cp >> 12) & 0x3F));
      out.write(0x80 | ((cp >> 6) & 0x3F));
      out.write(0x80 | (cp & 0x3F));
    }
  }

  private static void writeUnit(ByteArrayOutputStream out, int u, boolean le) {
    if (le) {
      out.write(u & 0xFF);
      out.write((u >> 8) & 0xFF);
    } else {
      out.write((u >> 8) & 0xFF);
      out.write(u & 0xFF);
    }
  }

  private static void writeUtf16(ByteArrayOutputStream out, int cp, boolean le) {
    if (cp < 0x10000) {
      writeUnit(out, cp, le);
    } else {
      int v = cp - 0x10000;
      writeUnit(out, 0xD800 + (v >> 10), le);
      writeUnit(out, 0xDC00 + (v & 0x3FF), le);
    }
  }

  private static void writeNarrow(
      ByteArrayOutputStream out, int cp, int max, String to, ErrorMode mode, int idx) {
    if (cp <= max) {
      out.write(cp);
      return;
    }
    if (mode == ErrorMode.ROUNDTRIP) {
      int raw = roundtripByte(cp);
      if (raw >= 0) {
        out.write(raw);
        return;
      }
    }
    switch (mode) {
      case STRICT, ROUNDTRIP -> throw refuseEncode(to, cp, idx);
      case IGNORE -> {
        // drop the unmappable code point
      }
      case REPLACE -> out.write('?');
      case TRANSLITERATE -> {
        String t = transliterate(cp);
        if (t == null) {
          out.write('?');
        } else {
          for (int i = 0; i < t.length(); i++) {
            out.write((byte) t.charAt(i));
          }
        }
      }
    }
  }


  // W302 (encoding004): CP1251 single-byte table (byte 0x98 undefined,
  // marked -1); CP936 via the JDK GBK charset (byte-identical mapping
  // for the CP936 repertoire, incl. 0x80 -> U+20AC). //ROUNDTRIP maps
  // each undecodable byte to U+DC80+byte and back (glibc convention),
  // which is what makes arbitrary mutant bytes roundtrip losslessly.
  private static final int[] CP1251_DECODE = {
      0, 1, 2, 3, 4, 5, 6, 7,
      8, 9, 10, 11, 12, 13, 14, 15,
      16, 17, 18, 19, 20, 21, 22, 23,
      24, 25, 26, 27, 28, 29, 30, 31,
      32, 33, 34, 35, 36, 37, 38, 39,
      40, 41, 42, 43, 44, 45, 46, 47,
      48, 49, 50, 51, 52, 53, 54, 55,
      56, 57, 58, 59, 60, 61, 62, 63,
      64, 65, 66, 67, 68, 69, 70, 71,
      72, 73, 74, 75, 76, 77, 78, 79,
      80, 81, 82, 83, 84, 85, 86, 87,
      88, 89, 90, 91, 92, 93, 94, 95,
      96, 97, 98, 99, 100, 101, 102, 103,
      104, 105, 106, 107, 108, 109, 110, 111,
      112, 113, 114, 115, 116, 117, 118, 119,
      120, 121, 122, 123, 124, 125, 126, 127,
      1026, 1027, 8218, 1107, 8222, 8230, 8224, 8225,
      8364, 8240, 1033, 8249, 1034, 1036, 1035, 1039,
      1106, 8216, 8217, 8220, 8221, 8226, 8211, 8212,
      -1, 8482, 1113, 8250, 1114, 1116, 1115, 1119,
      160, 1038, 1118, 1032, 164, 1168, 166, 167,
      1025, 169, 1028, 171, 172, 173, 174, 1031,
      176, 177, 1030, 1110, 1169, 181, 182, 183,
      1105, 8470, 1108, 187, 1112, 1029, 1109, 1111,
      1040, 1041, 1042, 1043, 1044, 1045, 1046, 1047,
      1048, 1049, 1050, 1051, 1052, 1053, 1054, 1055,
      1056, 1057, 1058, 1059, 1060, 1061, 1062, 1063,
      1064, 1065, 1066, 1067, 1068, 1069, 1070, 1071,
      1072, 1073, 1074, 1075, 1076, 1077, 1078, 1079,
      1080, 1081, 1082, 1083, 1084, 1085, 1086, 1087,
      1088, 1089, 1090, 1091, 1092, 1093, 1094, 1095,
      1096, 1097, 1098, 1099, 1100, 1101, 1102, 1103
  };

  private static final java.util.Map<Integer, Integer> CP1251_ENCODE = buildCp1251Encode();

  private static java.util.Map<Integer, Integer> buildCp1251Encode() {
    java.util.Map<Integer, Integer> m = new java.util.HashMap<>();
    for (int b = 0; b < 256; b++) {
      int cp = CP1251_DECODE[b];
      if (cp >= 0) {
        m.putIfAbsent(cp, b);
      }
    }
    return java.util.Map.copyOf(m);
  }

  /**
   * The raw byte a ROUNDTRIP escape code point stands for, or -1. Decoders
   * emit only U+DC00..U+DCFF escapes. U+E000..U+E0FF are genuine code
   * points (GBK user-defined pairs AAA1.. decode to them), never escapes:
   * treating them here rewrites AAA1 to byte 0x00 instead of preserving
   * U+E000 through the GBK encoder.
   */
  private static int roundtripByte(int cp) {
    if (cp >= 0xDC00 && cp <= 0xDCFF) {
      return cp - 0xDC00;
    }
    return -1;
  }

  private static void decodeCp1251(byte[] in, ErrorMode mode, IntBuf out) {
    for (int i = 0; i < in.length; i++) {
      int b = in[i] & 0xFF;
      int cp = CP1251_DECODE[b];
      if (cp >= 0) {
        out.add(cp);
      } else if (mode == ErrorMode.ROUNDTRIP) {
        out.add(0xDC00 + b);
      } else if (mode == ErrorMode.STRICT) {
        throw refuseDecode("CP1251", i);
      } else if (mode != ErrorMode.IGNORE) {
        out.add(0xFFFD);
      }
    }
  }

  private static void writeCp1251(ByteArrayOutputStream out, int cp, ErrorMode mode, int idx) {
    if (mode == ErrorMode.ROUNDTRIP) {
      int raw = roundtripByte(cp);
      if (raw >= 0) {
        out.write(raw);
        return;
      }
    }
    Integer b = CP1251_ENCODE.get(cp);
    if (b != null) {
      out.write(b);
      return;
    }
    switch (mode) {
      case STRICT, ROUNDTRIP -> throw refuseEncode("CP1251", cp, idx);
      case IGNORE -> {
      }
      case REPLACE -> out.write('?');
      case TRANSLITERATE -> {
        String t = transliterate(cp);
        if (t == null) {
          out.write('?');
        } else {
          for (int i = 0; i < t.length(); i++) {
            out.write((byte) t.charAt(i));
          }
        }
      }
    }
  }

  private static void decodeCp936(byte[] in, ErrorMode mode, IntBuf out) {
    java.nio.charset.CharsetDecoder dec =
        java.nio.charset.Charset.forName("GBK").newDecoder()
            .onMalformedInput(java.nio.charset.CodingErrorAction.REPORT)
            .onUnmappableCharacter(java.nio.charset.CodingErrorAction.REPORT);
    int i = 0;
    while (i < in.length) {
      int b0 = in[i] & 0xFF;
      if (b0 < 0x80) {
        out.add(b0);
        i++;
        continue;
      }
      int paired = -1;
      if (b0 == 0x80) {
        paired = 0x20AC;
      } else if (i + 1 < in.length) {
        int b1 = in[i + 1] & 0xFF;
        boolean trail = (b1 >= 0x40 && b1 <= 0x7E) || (b1 >= 0x80 && b1 <= 0xFE);
        if (trail) {
          try {
            java.nio.CharBuffer cb =
                dec.decode(java.nio.ByteBuffer.wrap(new byte[] {(byte) b0, (byte) b1}));
            if (cb.length() == 1) {
              paired = cb.charAt(0);
            }
          } catch (java.nio.charset.CharacterCodingException e) {
            paired = -1;
          }
          // A2E3 also decodes to U+20AC, but writeCp936 emits the canonical
          // single byte 0x80 for U+20AC. Under //ROUNDTRIP escape the lead
          // byte instead so A2E3 roundtrips byte-identically; the single
          // byte 0x80 branch above is unaffected.
          if (paired == 0x20AC && mode == ErrorMode.ROUNDTRIP) {
            paired = -1;
          }
        }
      }
      if (paired >= 0) {
        out.add(paired);
        i += b0 == 0x80 ? 1 : 2;
      } else if (mode == ErrorMode.ROUNDTRIP) {
        out.add(0xDC00 + b0);
        i++;
      } else if (mode == ErrorMode.STRICT) {
        throw refuseDecode("CP936", i);
      } else {
        if (mode != ErrorMode.IGNORE) {
          out.add(0xFFFD);
        }
        i++;
      }
    }
  }

  private static void writeCp936(ByteArrayOutputStream out, int cp, ErrorMode mode, int idx) {
    if (mode == ErrorMode.ROUNDTRIP) {
      int raw = roundtripByte(cp);
      if (raw >= 0) {
        out.write(raw);
        return;
      }
    }
    if (cp == 0x20AC) {
      out.write(0x80);
      return;
    }
    try {
      java.nio.ByteBuffer bb =
          java.nio.charset.Charset.forName("GBK").newEncoder()
              .onMalformedInput(java.nio.charset.CodingErrorAction.REPORT)
              .onUnmappableCharacter(java.nio.charset.CodingErrorAction.REPORT)
              .encode(java.nio.CharBuffer.wrap(Character.toChars(cp)));
      while (bb.hasRemaining()) {
        out.write(bb.get() & 0xFF);
      }
    } catch (java.nio.charset.CharacterCodingException e) {
      switch (mode) {
        case STRICT, ROUNDTRIP -> throw refuseEncode("CP936", cp, idx);
        case IGNORE -> {
        }
        case REPLACE -> out.write('?');
        case TRANSLITERATE -> {
          String t = transliterate(cp);
          if (t == null) {
            out.write('?');
          } else {
            for (int i = 0; i < t.length(); i++) {
              out.write((byte) t.charAt(i));
            }
          }
        }
      }
    }
  }

  /**
   * ASCII approximation for common Latin-1 letters and punctuation, or null
   * when no approximation is defined (the caller emits {@code ?}).
   */
  private static String transliterate(int cp) {
    return switch (cp) {
      case 0xC0, 0xC1, 0xC2, 0xC3, 0xC4, 0xC5 -> "A";
      case 0xC6 -> "AE";
      case 0xC7 -> "C";
      case 0xC8, 0xC9, 0xCA, 0xCB -> "E";
      case 0xCC, 0xCD, 0xCE, 0xCF -> "I";
      case 0xD0 -> "D";
      case 0xD1 -> "N";
      case 0xD2, 0xD3, 0xD4, 0xD5, 0xD6, 0xD8 -> "O";
      case 0xD9, 0xDA, 0xDB, 0xDC -> "U";
      case 0xDD -> "Y";
      case 0xDF -> "ss";
      case 0xE0, 0xE1, 0xE2, 0xE3, 0xE4, 0xE5 -> "a";
      case 0xE6 -> "ae";
      case 0xE7 -> "c";
      case 0xE8, 0xE9, 0xEA, 0xEB -> "e";
      case 0xEC, 0xED, 0xEE, 0xEF -> "i";
      case 0xF0 -> "d";
      case 0xF1 -> "n";
      case 0xF2, 0xF3, 0xF4, 0xF5, 0xF6, 0xF8 -> "o";
      case 0xF9, 0xFA, 0xFB, 0xFC -> "u";
      case 0xFD, 0xFF -> "y";
      case 0x20AC -> "EUR";
      case 0xA9 -> "(C)";
      case 0xAE -> "(R)";
      case 0x2122 -> "TM";
      case 0x2026 -> "...";
      case 0x2018, 0x2019, 0x201C, 0x201D -> "\"";
      case 0x2013, 0x2014 -> "-";
      case 0xA0 -> " ";
      default -> null;
    };
  }
}
