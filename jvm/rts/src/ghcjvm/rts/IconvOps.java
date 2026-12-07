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
import java.nio.charset.StandardCharsets;
import java.util.HashMap;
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
}
