// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.VarHandle;
import java.nio.ByteOrder;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.Map;

/**
 * Address profiles (Goal 0011 / W1.14). Native addresses wrap a segment offset;
 * pure addresses are opaque tokens. Cross-profile operations fail closed with a
 * loud REFUSED diagnostic, except {@code eqAddr#}: addresses from different
 * backings are unequal (operator ruling HELLO-NULLADDR-M2, no ADR — null
 * equals only null). {@code int2Addr#}/{@code addr2Int#} are UNRESOLVED
 * target-defined edges and are refused rather than silently emulated.
 *
 * <p>GHC lowers Addr compares and {@code remAddr#} as unsigned word ops
 * ({@code mo_wordULt}/{@code URem}); this class matches that contract via
 * {@link Long#compareUnsigned} / {@link Long#remainderUnsigned}. Native
 * {@code remAddr#} uses the absolute FFM address, not the segment offset
 * (alignPtr / modulus above base alignment).
 *
 * <p>{@code MANAGED} (Goal 0028 heap-address slice, HEAPADDR-PROFILE) is
 * the bounded JVM identity-roundtrip variant for {@code anyToAddr#} /
 * {@code addrToAny#}: the owner is a private opaque {@link Anchor}
 * holding the exact original object strongly (physical lifetime only,
 * never a semantic edge — WeakTrace stops before it), the token is a
 * byte offset (0 at creation). No native address, no StablePtr, no
 * fake integer, no global registry. Equality is original-object
 * identity plus token; only the zero-offset inverse is valid;
 * numeric/ordered/memory/FFI uses refuse (no fake native bits).
 */
@SuppressWarnings("restricted")
public final class Addr {
  public enum Profile {
    NATIVE,
    PURE,
    /**
     * Immutable static bytes (H0 / H1). Top-level and expression-level string
     * literals, and {@code TrNameS} {@code Addr#} fields, point here. Not a
     * machine address: the address is the owner object plus the token offset
     * (H2a). {@code plusAddr#} moves the offset within the same owner;
     * {@code eqAddr#} compares owner identity and offset, so distinct static
     * objects are distinct addresses even when their bytes agree (GHC:
     * usually {@code 0#}). {@code indexCharOffAddr#} reads the payload with
     * the NUL-terminator read rule from the token offset; {@link
     * Addr#staticPayload} and {@link FdWrite} likewise observe the suffix
     * {@code [token, len)} and refuse a token outside {@code [0, len]}
     * (native: a {@code write(2)} from {@code plusAddr# lit n#} writes the
     * suffix). {@code minusAddr#} on static addresses stays REFUSED
     * (target-defined: native defines it within one literal; H2b may lift
     * this). The 1-byte immutable read closure ({@code readInt8OffAddr#}
     * and its Char/Word8/index siblings, all sharing {@link
     * Addr#readInt8Off}) is served with the same NUL-terminator rule
     * (H2b adoption); every other operation stays refused; a
     * cross-profile {@code eqAddr#} comparison answers false instead
     * (different backings are unequal).
     */
    STATIC,
    /**
     * Managed-heap identity address (HEAPADDR-PROFILE). The owner is
     * always an opaque {@link Anchor} (never the raw original: {@code
     * owner} is public, so the referent stays behind the private
     * wrapper). Token is a byte offset from the identity origin.
     */
    MANAGED
  }

  /**
   * Opaque physical anchor for {@link Profile#MANAGED} addresses.
   *
   * <p>ADR0019 classification: administrative, NON-semantic carrier.
   * Holds the exact original object strongly (physical lifetime: the
   * referent stays valid while the Addr is reachable) but contributes
   * no Haskell reachability edge — WeakTrace offers native segments
   * only and stops at Addr/Anchor, so an address-only-referenced
   * original still reads semantically dead. Not a StablePtr (no
   * table, no registry, no indirection following). The referent is
   * reachable only through {@link Addr#anchorReferent}, a restricted
   * runtime accessor; no raw closure escapes into arbitrary Java code
   * through the public {@code owner} field.
   */
  static final class Anchor {
    private final Object referent;

    private Anchor(Object referent) {
      this.referent = referent;
    }
  }

  /**
   * Singleton sentinel owner for inert Addr# words (Goal0037 addr253):
   * 64 bits reinterpreted from a pure ByteArray word (the CheckBoundsOK
   * {@code 0x7b}-filled arrays), carried only so guest code can copy the
   * word back into a ByteArray. It holds no carrier, no segment, no table
   * and no root: the token is the copied bits and nothing else. The
   * profile stays {@link Profile#PURE} (the owner bijection gains this
   * one sentinel shape), but every authority-bearing Addr operation —
   * machine words, numeric compares/differences, memory access, FFI
   * ingress — refuses an inert owner explicitly, so even bits colliding
   * with a live native handle grant nothing. The strict internal
   * {@code eqAddr#} lanes ({@link #eq}, {@link #eqPlus}, raw-owner
   * {@code eqAddr}) compare inert words only with inert words; the
   * Haskell carrier lane ({@link #eqCarrier} / {@link #eqPlusCarrier},
   * see Note [Address equality after byte copies]) compares an inert word numerically with an owner-null
   * pure word of equal token bits. Inert never equals a native, static
   * or managed address on any lane, and numerical equality grants no
   * provenance or authority.
   */
  static final class InertWords {
    static final InertWords INSTANCE = new InertWords();

    private InertWords() {}
  }

  /** Aligned little-endian long handle: Addr word atomics (ADR 0022 D1 sibling). */
  private static final VarHandle VH_WORD_ATOMIC =
      ValueLayout.JAVA_LONG.withOrder(ByteOrder.LITTLE_ENDIAN).varHandle();

  // F-A2 pointer-cell tables live ON the source NativeSegment owner as a
  // volatile immutable-table reference (see NativeSegment): per-owner
  // release/acquire publication, no static registry, nothing here to root.
  // Entries hold only target segments, offsets, and expected bits.

  public final long token; // pure identity or native offset
  public final Object owner; // NativeSegment or null for pure; profile() is derived (W13-3 slim)

  private Addr(long token, Object owner) {
    this.token = token;
    this.owner = owner;
  }

  /**
   * W13-3 slim {@code Addr} (32B -&gt; 16-24B): the profile is derived from the
   * owner in exact 1-to-1 bijection (null or {@link InertWords} -&gt; PURE,
   * NativeSegment -&gt; NATIVE, byte[] -&gt; STATIC, Anchor -&gt; MANAGED). No
   * per-instance profile field. The inert sentinel shares PURE (a fifth
   * profile constant would break exhaustive profile switches in sibling
   * RTS files); inertness is the owner shape, tested by
   * {@link #isInertWord()} wherever a pure token would grant authority.
   */
  public Profile profile() {
    return profileOf(owner);
  }

  /**
   * W13-3 2-lane profile projection: the profile of an unboxed
   * {@code (Object owner, long offset)} {@code Addr#} lane pair without
   * allocating an {@code Addr}. Unknown owners refuse loudly (never null).
   */
  public static Profile profileOf(Object owner) {
    if (owner == null || owner instanceof InertWords) {
      return Profile.PURE;
    }
    if (owner instanceof NativeSegment) {
      return Profile.NATIVE;
    }
    if (owner instanceof byte[]) {
      return Profile.STATIC;
    }
    if (owner instanceof Anchor) {
      return Profile.MANAGED;
    }
    throw coldUnknownOwner(owner);
  }

  /** True when this Addr is an inert reinterpreted word (sentinel-owned, no authority). */
  boolean isInertWord() {
    return owner instanceof InertWords;
  }

  /**
   * An inert Addr# word carrying {@code bits} verbatim (zero is the
   * canonical {@code nullAddr#}, matching the F-A2 zero rule). Package-
   * private: only the pure ByteArray reinterpretation lane mints these.
   * Raw loads canonicalize zero here; reboxing an existing inert lane
   * must NOT route through this method, since {@code box(inertOwner, 0)}
   * has to keep the sentinel owner (exactly as {@code plus(-token)}).
   */
  static Addr inertWord(long bits) {
    if (bits == 0L) {
      return NULL_ADDR;
    }
    return new Addr(bits, InertWords.INSTANCE);
  }

  /**
   * Machine word for a ByteArray pointer-word store: inert words store
   * their copied bits (that copy is their only purpose); every other
   * profile keeps the exact {@link #wordBits()} contract (native absolute
   * address, pure token, static/managed/closed refuse).
   */
  long byteArrayWordBits() {
    if (isInertWord()) {
      return token;
    }
    return wordBits();
  }

  /** Preallocated pure-zero singleton: {@code nullAddr()} and {@code pure(0L)} allocate 0 bytes. */
  private static final Addr NULL_ADDR = new Addr(0L, null);

  /**
   * W13-3 2-lane reboxing: rebuild an {@code Addr} from an unboxed
   * {@code (Object owner, long offset)} pair without consulting any profile
   * field (the owner bijection is exact). Pure and null use the singleton
   * fast path; native revalidates the open owner; static/managed wrap the
   * owner directly (no copy, no registry). Used by {@code $addr2} return
   * legs and Pap/boot-archive callers that still need a boxed value.
   */
  public static Addr box(Object owner, long token) {
    if (owner == null) {
      return pure(token);
    }
    if (owner instanceof InertWords) {
      // 2-lane reboxing preserves inertness (never a raw pure token),
      // including at zero: routing through inertWord(0) would return
      // the ownerless NULL_ADDR and a later plus(bits) would re-mint
      // an ordinary pure address from inert bits. Keep the passed
      // sentinel owner verbatim, exactly as plus(-token) does. The
      // canonical zero-to-null rule stays in inertWord for raw loads.
      return new Addr(token, owner);
    }
    if (owner instanceof NativeSegment seg) {
      return nativeAddr(seg, token);
    }
    return new Addr(token, owner);
  }

  public static Addr pure(long token) {
    if (token == 0L) {
      return NULL_ADDR;
    }
    return new Addr(token, null);
  }

  public static Addr nativeAddr(NativeSegment seg, long offset) {
    if (seg == null || seg.isClosed()) {
      throw new IllegalStateException("REFUSED: nativeAddr on closed or null segment");
    }
    return new Addr(offset, seg);
  }

  /** GHC {@code nullAddr#} — pure zero token (not a native null). Zero-alloc singleton. */
  public static Addr nullAddr() {
    return NULL_ADDR;
  }

  /**
   * A managed-heap identity address anchoring {@code referent} (zero
   * offset). The referent sits behind the opaque {@link Anchor}, never
   * raw in the public {@code owner} field. Null is refused; carrier
   * validation (lifted only, no Addr/vector/numeric) belongs to {@code
   * HeapAddrOps.fromValue} and admission, not here.
   */
  public static Addr managedAddr(Object referent) {
    if (referent == null) {
      throw new IllegalStateException("REFUSED: managedAddr with null referent");
    }
    return new Addr(0L, new Anchor(referent));
  }

  /**
   * The exact original object anchored by a managed address.
   * Restricted runtime accessor (same package only): validates the
   * MANAGED profile and the opaque anchor, and refuses anything else
   * loudly (never a {@code ClassCastException}, never null).
   */
  static Object anchorReferent(Addr a) {
    if (a == null || a.profile() != Profile.MANAGED || !(a.owner instanceof Anchor anchor)) {
      throw new IllegalStateException(
          "REFUSED: anchorReferent requires a MANAGED Addr with an opaque anchor");
    }
    return anchor.referent;
  }

  /**
   * A static {@code Addr#} over an immutable copy of {@code payload}.
   * The bytes are the string literal (or other static region), not a native
   * mapping and not a pure token.
   */
  public static Addr staticBytes(byte[] payload) {
    byte[] copy = payload == null ? new byte[0] : payload.clone();
    return new Addr(0L, copy);
  }

  /**
   * A copy of the static suffix visible from this address: bytes {@code
   * [token, len)} (H2a fix H2-1: native {@code write(2)} from {@code
   * plusAddr# lit n#} writes the suffix, so the offset is honoured, not
   * ignored). Refuses a native or pure address, and a token outside {@code
   * [0, len]}.
   */
  public byte[] staticPayload() {
    if (profile() != Profile.STATIC) {
      throw coldProfileMsg("REFUSED: staticPayload on ", profile(), " Addr");
    }
    byte[] bytes = (byte[]) owner;
    if (token < 0 || token > bytes.length) {
      throw coldRefusedSpan2("REFUSED: staticPayload token ", token, " outside [0,", bytes.length, "]");
    }
    return Arrays.copyOfRange(bytes, (int) token, bytes.length);
  }

  public long asNativeOffset() {
    refuseIfStatic("asNativeOffset");
    require(Profile.NATIVE);
    return token;
  }

  public long asPureToken() {
    refuseIfStatic("asPureToken");
    require(Profile.PURE);
    if (isInertWord()) {
      throw coldInertWord("asPureToken");
    }
    return token;
  }

  /**
   * Machine word for unsigned Addr ops: pure token, or native absolute address
   * ({@code segment.address() + offset}).
   */
  long wordBits() {
    refuseIfStatic("wordBits");
    if (isInertWord()) {
      throw coldInertWord("wordBits");
    }
    if (profile() == Profile.MANAGED) {
      // Central guard: a managed identity address has no machine word.
      // Never fall back to the token (that would fabricate native bits
      // for remAddr#/compares/stores/CAS); refuse loudly instead.
      throw new IllegalStateException(
          "REFUSED: wordBits on a MANAGED Addr (identity only, no machine word)");
    }
    if (profile() == Profile.NATIVE) {
      requireOpenOwner();
      return ((NativeSegment) owner).baseAddress() + token;
    }
    return token;
  }

  /**
   * {@code plusAddr#}. Same-profile only; native requires a live owner. On a
   * static address the owner is kept and the token offset moves, like GHC
   * pointer arithmetic over the literal bytes; the offset is unchecked here
   * and bounds-checked on read.
   */
  public Addr plus(long bytes) {
    if (bytes == 0L) {
      // W8-4: Addr is immutable (token, owner are final; profile derived), so a zero
      // displacement is identity-safe. Validate exactly as the general path
      // (anchor shape, open native owner) but avoid allocating a wrapper.
      if (profile() == Profile.MANAGED && !(owner instanceof Anchor)) {
        throw new IllegalStateException("REFUSED: plusAddr# on a MANAGED Addr without an opaque anchor");
      }
      if (profile() == Profile.NATIVE) {
        requireOpenOwner();
      }
      return this;
    }
    if (profile() == Profile.MANAGED) {
      // Explicit managed branch: the anchor is preserved (a PURE
      // fallback would silently drop it via a null owner). Nonzero
      // offsets cannot invert (addrToAny# requires zero offset).
      if (!(owner instanceof Anchor anchor)) {
        throw new IllegalStateException("REFUSED: plusAddr# on a MANAGED Addr without an opaque anchor");
      }
      return new Addr(token + bytes, anchor);
    }
    if (profile() == Profile.STATIC) {
      return new Addr(token + bytes, owner);
    }
    if (isInertWord()) {
      // plusAddr# on an inert word stays inert (sentinel preserved).
      return new Addr(token + bytes, owner);
    }
    if (profile() == Profile.NATIVE) {
      requireOpenOwner();
      return new Addr(token + bytes, owner);
    }
    return new Addr(token + bytes, null);
  }

  /**
   * W28G: object-lane {@code plusAddr#} for the {@code $jvmDirect}
   * emitter (whose reference lanes are {@code Object} locals): the
   * exact semantics of {@code ((Addr) addrObj).plus(bytes)}.
   */
  public static Object plusCarrier(Object addrObj, long bytes) {
    return ((Addr) addrObj).plus(bytes);
  }

  /**
   * {@code minusAddr#}. Same profile and (for native) same owner; otherwise
   * REFUSED. On static addresses stays REFUSED (target-defined: native
   * defines it within one literal, e.g. {@code minusAddr# (plusAddr# lit 3#)
   * lit == 3}; this runtime keeps no byte-span identity yet). An open
   * native address minus the pure null token, either order, is the signed
   * absolute word. See Note [Null minusAddr#].
   */
  public long minus(Addr other) {
    refuseIfStatic("minusAddr#");
    if (other == null) {
      throw coldNullAddr("minusAddr#");
    }
    if (other.profile() == Profile.STATIC) {
      throw coldStaticRegion("minusAddr#");
    }
    // See Note [Null minusAddr#].
    Long vsNull = pureNullDifference(owner, token, other.owner, other.token);
    if (vsNull != null) {
      return vsNull;
    }
    if (this.profile() != other.profile()) {
      throw coldCrossProfile("minusAddr#", this.profile(), other.profile());
    }
    if (profile() == Profile.NATIVE
        && owner != other.owner
        && Boolean.getBoolean("ghcjvm.allowUserFfi")
        && owner instanceof NativeSegment seg1
        && other.owner instanceof NativeSegment seg2
        && !seg1.isClosed()
        && !seg2.isClosed()) {
      // D-136: a borrowExternal segment names no bounded span (its size is
      // Long.MAX_VALUE), so it is never a container — only an interior
      // pointer into one. (isLibcHeapBorrow implies isExternalBorrow, so
      // the external check covers libc-heap borrows too.) Allow the
      // subtraction only for an external pointer inside a bounded peer, in
      // either direction; two unrelated external borrows refuse below.
      Long borrowed = minusBorrowResult(seg1, seg2, wordBits(), other.wordBits());
      if (borrowed != null) {
        return borrowed;
      }
    }
    // D-135: same profile and (for native) same owner on every profile;
    // unrelated owners still refuse via requireCompatible.
    requireCompatible(other, "minusAddr#");
    if (profile() == Profile.NATIVE) {
      // B3-BULK: requireCompatible just validated both sides open on the
      // same owner, hence the same absolute base: the word difference is
      // bit-identical to the token difference, without two baseAddress
      // re-resolutions (each a second open check plus an FFM address read).
      return token - other.token;
    }
    return token - other.token;
  }

  /**
   * B3-BULK machine word after {@code requireCompatible} already validated
   * both sides (same profile, both owners open, same NATIVE owner).
   * Skips wordBits()'s second validation round; MANAGED still refuses
   * with the identical diagnostic, and NATIVE folds the live segment
   * address without a second open check.
   */
  private long wordBitsValidated() {
    if (isInertWord()) {
      throw coldInertWord("wordBits");
    }
    if (profile() == Profile.MANAGED) {
      throw new IllegalStateException(
          "REFUSED: wordBits on a MANAGED Addr (identity only, no machine word)");
    }
    if (profile() == Profile.NATIVE) {
      return ((NativeSegment) owner).segmentOpen().address() + token;
    }
    return token;
  }

  public static long minusCarrier(Object left, Object right) {
    if (left instanceof Addr a && right instanceof Addr b) {
      return a.minus(b);
    }
    Long vsNull = pureNullStableCarrier(left, right);
    if (vsNull != null) {
      return vsNull;
    }
    if (Boolean.getBoolean("ghcjvm.allowUserFfi")) {
      // D-113: known carriers subtract by machine word; unknown carriers
      // refuse instead of contributing address zero. A stale StablePtr is
      // not a known carrier.
      Long lv = carrierBits(left);
      Long rv = carrierBits(right);
      if (lv == null || rv == null) {
        throw new IllegalStateException("REFUSED: minusAddr# on a non-address carrier");
      }
      return lv - rv;
    }
    throw new IllegalStateException("REFUSED: minusAddr# on a non-address carrier");
  }

  /** Machine-word bits for a known minusAddr# carrier, or null when unknown. */
  private static Long carrierBits(Object carrier) {
    if (carrier instanceof StableTable.StablePtr sp) {
      // Live table identity only. A forged or released carrier must not
      // donate its id (that would invent a pointer the table does not own).
      if (!StableTable.RUNTIME.contains(sp)) {
        return null;
      }
      return sp.id;
    }
    if (carrier instanceof Addr a) {
      return a.wordBits();
    }
    return null;
  }

  /*
   * Note [Null minusAddr#]
   * ~~~~~~~~~~~~~~~~~~~~~
   * GHC {@code p `minusPtr` nullPtr} is a signed machine-word subtraction.
   * The pure null token is owner null and token 0: not a Java null, and
   * not an inert sentinel ({@code box(InertWords, 0)} keeps that owner).
   * An open native lane against that token, either order, yields the
   * signed absolute word on the object, fused-after-plus, and 2-lane
   * paths. A {@code StablePtr} that {@code StableTable.RUNTIME.contains}
   * still owns yields its signed id against that same token, either
   * order, without turning the StablePtr into an Addr. Inert words,
   * forged or released stable pointers, managed, static, and closed
   * owners, and nonzero pure tokens, keep the refusal they already had.
   * D-136 external borrows and {@code allowUserFfi} known-carrier
   * subtraction stay in their own arms and do not accept a stale id.
   */
  private static Long pureNullDifference(Object o1, long t1, Object o2, long t2) {
    boolean leftNull = o1 == null && t1 == 0L;
    boolean rightNull = o2 == null && t2 == 0L;
    if (leftNull == rightNull) {
      return null;
    }
    Object other = leftNull ? o2 : o1;
    long otherToken = leftNull ? t2 : t1;
    if (other instanceof NativeSegment seg && !seg.isClosed()) {
      long word = seg.baseAddress() + otherToken;
      return leftNull ? 0L - word : word;
    }
    if (otherToken == 0L
        && other instanceof StableTable.StablePtr sp
        && StableTable.RUNTIME.contains(sp)) {
      return leftNull ? 0L - sp.id : sp.id;
    }
    return null;
  }

  /** Live StablePtr against a pure-null {@code Addr}, either order. */
  private static Long pureNullStableCarrier(Object left, Object right) {
    if (left instanceof Addr a && a.owner == null && a.token == 0L
        && right instanceof StableTable.StablePtr) {
      return pureNullDifference(null, 0L, right, 0L);
    }
    if (right instanceof Addr a && a.owner == null && a.token == 0L
        && left instanceof StableTable.StablePtr) {
      return pureNullDifference(left, 0L, null, 0L);
    }
    return null;
  }

  // ---------------------------------------------------------- P0 perf-parity
  // B3: cold diagnostic builders for the foreign/byte-array/Addr fast path.
  // Every hot entry below delegates its refusal/diagnostic string formatting
  // here, so the hot bodies carry zero invokedynamic string concatenation
  // and stay under the C2 325-byte inline budget. Each builder reproduces
  // the exact pre-B3 exception type and message byte-for-byte (INV-QUAL-007
  // regression pins the messages); VarHandle/JMM ordering is untouched
  // (this block performs no memory access, only exception construction).
  // The one production allowUserFfi lookup stays on the cold unaligned arm
  // of resolvePointerTarget, mirroring the OffAddrPointerOps discipline.
  private static IllegalStateException coldUnknownOwner(Object owner) {
    return new IllegalStateException(
        "REFUSED: Addr with unknown owner " + owner.getClass().getName());
  }

  private static IllegalStateException coldCrossProfile(String op, Profile p1, Profile p2) {
    return new IllegalStateException("REFUSED: " + op + " cross-profile: " + p1 + " vs " + p2);
  }

  private static IllegalStateException coldNullAddr(String op) {
    return new IllegalStateException("REFUSED: " + op + " with null Addr");
  }

  private static IllegalStateException coldStaticRegion(String op) {
    return new IllegalStateException("REFUSED: " + op + " on a static Addr# byte region");
  }

  private static IllegalStateException coldWrongProfile(Profile have, Profile want) {
    return new IllegalStateException(
        "REFUSED: wrong-profile Addr op: have " + have + " want " + want);
  }

  private static IllegalStateException coldDistinctOwner(String op) {
    return new IllegalStateException(
        "REFUSED: " + op + " across distinct NativeSegment owners");
  }

  private static IllegalStateException coldManagedAnchor(String op) {
    return new IllegalStateException(
        "REFUSED: " + op + " on a MANAGED Addr without an opaque anchor");
  }

  private static IllegalStateException coldManagedIdentity(String op) {
    return new IllegalStateException(
        "REFUSED: " + op + " across distinct managed originals (identity-scoped only)");
  }

  private static IllegalStateException coldInertWord(String op) {
    return new IllegalStateException(
        "REFUSED: " + op + " on an inert Addr# word (non-authoritative ByteArray reinterpretation)");
  }

  private static IndexOutOfBoundsException coldIndexWidthOverflow(long index, long width) {
    return new IndexOutOfBoundsException("index*width overflow: " + index + "*" + width);
  }

  private static IllegalStateException coldRefusedAt(String prefix, long value) {
    return new IllegalStateException(prefix + value);
  }

  private static IndexOutOfBoundsException coldOobAt(String prefix, long value) {
    return new IndexOutOfBoundsException(prefix + value);
  }

  private static IndexOutOfBoundsException coldOobBoxed(String prefix, Object value) {
    return new IndexOutOfBoundsException(prefix + value);
  }

  private static IllegalStateException coldRefusedSpan2(
      String p1, long v1, String p2, long v2, String p3) {
    return new IllegalStateException(p1 + v1 + p2 + v2 + p3);
  }

  private static IndexOutOfBoundsException coldOobSpan2(
      String p1, long v1, String p2, long v2, String p3) {
    return new IndexOutOfBoundsException(p1 + v1 + p2 + v2 + p3);
  }

  private static IllegalStateException coldProfileMsg(String p1, Profile p, String p2) {
    return new IllegalStateException(p1 + p + p2);
  }

  private static IndexOutOfBoundsException coldFastSpan(String op, long at, long width, long size) {
    return new IndexOutOfBoundsException(
        op + " offset " + at + " width " + width + " over " + size + " bytes");
  }

  private static IndexOutOfBoundsException coldLaneSpan(String op, long token) {
    return new IndexOutOfBoundsException(op + " lane out of span: " + token);
  }

  private static IndexOutOfBoundsException coldLaneUnaligned(String op, long token) {
    return new IndexOutOfBoundsException(op + " unaligned lane: " + token);
  }

  private static IndexOutOfBoundsException coldOobSpan3(
      String p1, long v1, String p2, long v2, String p3, long v3, String p4) {
    return new IndexOutOfBoundsException(p1 + v1 + p2 + v2 + p3 + v3 + p4);
  }

  private static IllegalStateException coldLiftedRange(String op, long cell) {
    return new IllegalStateException(
        "REFUSED: " + op + " range intersects a registered lifted cell at " + cell);
  }

  /**
   * Cold external-borrow arm shared by the four minusAddr# bodies. Resolves
   * both absolute bases (null when a base faults, so the caller runs the
   * exact requireCompatible fallback) and answers the word difference when
   * an external borrow sits inside a bounded peer, else null. Order and
   * refusal contract match the pre-B3 inline block exactly.
   */
  private static Long minusBorrowResult(
      NativeSegment seg1, NativeSegment seg2, long w1, long w2) {
    final long base1;
    final long base2;
    try {
      base1 = seg1.baseAddress();
      base2 = seg2.baseAddress();
    } catch (IllegalStateException e) {
      return null;
    }
    long size1 = seg1.byteSize();
    long size2 = seg2.byteSize();
    boolean seg1Bounded = !seg1.isExternalBorrow() && size1 < Long.MAX_VALUE;
    boolean seg2Bounded = !seg2.isExternalBorrow() && size2 < Long.MAX_VALUE;
    boolean w1In2 = seg2Bounded && Long.compareUnsigned(w1 - base2, size2) <= 0;
    boolean w2In1 = seg1Bounded && Long.compareUnsigned(w2 - base1, size1) <= 0;
    if ((seg1.isExternalBorrow() && w1In2) || (seg2.isExternalBorrow() && w2In1)) {
      return w1 - w2;
    }
    return null;
  }

  /** Cold lifted-cell scan for the readAddrOffAddr# bodies (exact prior refusal). */
  private static void refuseLiftedCellAt(NativeSegment src, String prefix, long at) {
    NativeSegment.StablePtrCellTable lifted = src.liftedCells();
    if (lifted == null) {
      return;
    }
    for (long other : lifted.cells().keySet()) {
      if (at < other + 8 && other < at + 8) {
        throw new IllegalStateException(prefix + other);
      }
    }
  }

  /**
   * Cold pointer-target tail shared by the readAddrOffAddr# bodies: cell
   * lookup, the allowUserFfi unregistered-word borrow, target validation,
   * and the staleness check. The zero rule and span checks stay inline in
   * the hot entries; everything from the table lookup on runs here with
   * the exact pre-B3 order and diagnostics.
   */
  private static Addr resolvePointerTarget(
      NativeSegment src, NativeSegment.PointerCellTable table, long bits, long at) {
    NativeSegment.PointerCell cell = table == null ? null : table.get(at);
    if (cell == null) {
      // D-109/D-137: C-written cells in native-touched owners decode under
      // allowUserFfi as NATIVE external borrows (never pure); pure-only
      // owners still refuse even under allowUserFfi.
      if (Boolean.getBoolean("ghcjvm.allowUserFfi") && src.isNativeTouched()) {
        // Weak237: a live registered wrapper address borrowed here keeps
        // that registration's lightweight identity (id + descriptor), so
        // the alias classifies with the original signature and stale
        // status -- never as an ordinary unstamped native address.
        NativeSegment borrowed =
            NativeSegment.borrowExternal(
                MemorySegment.ofAddress(bits).reinterpret(Long.MAX_VALUE));
        MallocOps.stampKnownWrapper(borrowed, bits);
        return borrowed.addr(0);
      }
      throw coldRefusedAt("REFUSED: readAddrOffAddr# unregistered pointer cell at ", at);
    }
    NativeSegment target = cell.target();
    if (target.isClosed()) {
      throw new IllegalStateException("REFUSED: readAddrOffAddr# target closed");
    }
    long targetSize = target.byteSize();
    long targetOff = cell.targetOffset();
    if (targetOff < 0 || targetOff > targetSize) {
      throw coldRefusedAt("REFUSED: readAddrOffAddr# target offset out of span: ", targetOff);
    }
    long current;
    try {
      current = Math.addExact(target.baseAddress(), targetOff);
    } catch (ArithmeticException e) {
      throw new IllegalStateException("REFUSED: readAddrOffAddr# target address overflow");
    }
    if (bits != cell.expectedBits() || bits != current) {
      throw coldRefusedAt("REFUSED: readAddrOffAddr# stale or unregistered pointer word at ", at);
    }
    return nativeAddr(target, targetOff);
  }

  /**
   * ByteArray logical-word resolution (Goal0037 addr253, pinned lane): the
   * caller ({@code ByteArrayPointerOps}) holds
   * {@code synchronized (arr.pinMonitor())} across the shape check, the
   * logical-span read, and this resolution, so the bytes, the owner, and
   * its registration tables are one atomic Pin-ordered snapshot that a
   * racing unpin/re-pin cannot split; {@code at} therefore names a
   * full 8-byte word inside the logical length at any byte offset,
   * aligned or not. Only now is the pinned contents owner consulted
   * ({@code null} when unpinned or contents were never taken). A lifted
   * cell intersecting the word refuses before anything else. A registered
   * F-A2 cell partially overlapping the word refuses, even beside an
   * exact cell; an exact cell resolves only when its target is open and
   * in span and the word still equals both the registered bits and the
   * live target address — a changed word (zero included) stale-refuses,
   * never inert and never null. With no overlapping registered cell the
   * word is inert data ({@link #inertWord}): bits colliding with a live
   * handle grant nothing. The {@code OffAddr} lane
   * ({@link #readAddrOffAt}) stays strict for every owner except a pure
   * ByteArray contents owner, which resolves here instead (see
   * {@link #resolveByteArrayContentsWord8}).
   */
  static Addr resolveByteArrayWord(NativeSegment src, long at, long logicalBits) {
    if (src == null) {
      return inertWord(logicalBits);
    }
    if (src.isClosed()) {
      throw new IllegalStateException(
          "REFUSED: readAddrOffAddr# source owner closed or missing");
    }
    refuseLiftedCellAt(
        src, "REFUSED: readAddrOffAddr# intersecting a lifted StablePtr cell at ", at);
    NativeSegment.PointerCellTable table = src.pointerCells();
    Long overlap = table == null ? null : table.firstOverlappingOffset(at);
    if (overlap != null) {
      for (long other : table.cells().keySet()) {
        if (other != at && at < other + 8 && other < at + 8) {
          throw coldPartialOverlap(at, other);
        }
      }
    }
    long bits = src.getLongOpen(at);
    if (overlap == null) {
      return inertWord(bits);
    }
    NativeSegment.PointerCell cell = table.get(at);
    NativeSegment target = cell.target();
    if (target.isClosed()) {
      throw new IllegalStateException("REFUSED: readAddrOffAddr# target closed");
    }
    long targetOff = cell.targetOffset();
    if (targetOff < 0 || targetOff > target.byteSize()) {
      throw coldRefusedAt("REFUSED: readAddrOffAddr# target offset out of span: ", targetOff);
    }
    long current;
    try {
      current = Math.addExact(target.baseAddress(), targetOff);
    } catch (ArithmeticException e) {
      throw new IllegalStateException("REFUSED: readAddrOffAddr# target address overflow");
    }
    if (bits != cell.expectedBits() || bits != current) {
      throw coldRefusedAt("REFUSED: readAddrOffAddr# stale or unregistered pointer word at ", at);
    }
    return nativeAddr(target, targetOff);
  }

  /**
   * Word8-as-Addr load over a pure pinned ByteArray contents owner (the
   * {@code mutableByteArrayContents#} / {@code byteArrayContents#} base of
   * upstream {@code UnalignedAddrPrimOps}): when this Addr's owner is a
   * ByteArray bridge view that C has never touched
   * ({@link NativeSegment#canIndexGuestBytes()}), the full 8-byte word at
   * {@code token + byteOffset} resolves through the same
   * {@link #resolveByteArrayWord} discipline as the ByteArray carrier lane
   * — lifted intersections and partial overlaps refuse, an exactly
   * registered cell keeps its native provenance, and every other word
   * (aligned or unaligned) is inert data with the zero word mapping to
   * {@code nullAddr#}. The span check is the full-cell element rule.
   * Returns {@code null} when this Addr is not such an owner (any other
   * native, pure, static, managed or closed owner), so the caller keeps
   * the strict F-A2 OffAddr lane unchanged: no arbitrary long-to-Addr
   * minting and no checked-C reinterpretation outside pure ByteArray
   * storage. An inert result grants no dereference or FFI authority.
   */
  Addr resolveByteArrayContentsWord8(long byteOffset) {
    if (!(owner instanceof NativeSegment seg) || !seg.canIndexGuestBytes() || seg.isClosed()) {
      return null;
    }
    long at;
    try {
      at = Math.addExact(token, byteOffset);
    } catch (ArithmeticException e) {
      throw new IndexOutOfBoundsException("addr+offset overflow");
    }
    long size = seg.byteSize();
    if (at < 0 || at > size - 8) {
      throw coldOobAt("readAddrOffAddr# cell out of span: ", at);
    }
    return resolveByteArrayWord(seg, at, 0L);
  }

  private static IllegalStateException coldPartialOverlap(long at, long other) {
    return new IllegalStateException(
        "REFUSED: readAddrOffAddr# bytearray word at "
            + at
            + " partially overlaps a registered pointer cell at "
            + other);
  }

  /**
   * Pure ByteArray store overlap guard (Goal0037 addr253): the caller
   * ({@code ByteArrayPointerOps}) has already shape-checked the carrier,
   * validated the word against the carrier's actual logical span (after
   * any shrink), and holds {@code synchronized (arr.pinMonitor())}, so
   * {@code src} — the pinned contents owner sampled under that monitor —
   * cannot be swapped by a racing unpin/re-pin before the store lands
   * (Pin -&gt; owner ordering; this guard never acquires a Pin monitor).
   * Lifted StablePtr intersections refuse exactly as the pinned
   * {@code writeInt64OffAddr#} lane refused. An inert word additionally
   * refuses any overlap with a registered F-A2 cell, exact or partial:
   * inert data must never be written onto a registered slot, coincident
   * bits included, because a later load would mint native provenance
   * from data alone. Non-inert values keep their validated behaviour
   * (the write lands and a changed word stale-refuses on load).
   */
  static void refuseByteArrayStoreOverlap(NativeSegment src, long at, boolean inertValue) {
    if (src == null) {
      return;
    }
    if (src.isClosed()) {
      throw new IllegalStateException("REFUSED: native Addr owner closed or missing");
    }
    refuseLiftedOn(src, "writeInt64OffAddr#", at, 8);
    if (!inertValue) {
      return;
    }
    NativeSegment.PointerCellTable table = src.pointerCells();
    Long overlap = table == null ? null : table.firstOverlappingOffset(at);
    if (overlap != null) {
      throw coldInertRegisteredOverwrite(at, overlap);
    }
  }

  private static IllegalStateException coldInertRegisteredOverwrite(long at, long cell) {
    return new IllegalStateException(
        "REFUSED: inert ByteArray word at "
            + at
            + " overwrites a registered pointer cell at "
            + cell);
  }

  /** Cold install-time overlap scan for installPointerCells (exact prior refusal). */
  private static void refuseInstallOverlap(
      NativeSegment.StablePtrCellTable lifted, long cellOff) {
    if (lifted == null) {
      return;
    }
    for (long other : lifted.cells().keySet()) {
      if (cellOff < other + 8 && other < cellOff + 8) {
        throw coldRefusedSpan2("REFUSED: installPointerCells F-A2 cell at ", cellOff,
            " overlaps a lifted StablePtr cell at ", other, "");
      }
    }
  }

  /** Cold same-owner overlap lane for xorWords (ordered scalar updates, exact semantics). */
  private static void xorOverlapWords(
      Object dstAbs, long dstOff, Object srcAbs, long srcOff, int wordCount) {
    for (int i = 0; i < wordCount; i++) {
      long d = fastReadInt64(dstAbs, dstOff + ((long) i * 8L));
      long s = fastReadInt64(srcAbs, srcOff + ((long) i * 8L));
      fastWriteInt64(dstAbs, dstOff + ((long) i * 8L), d ^ s);
    }
  }

  /**
   * {@code remAddr#}: unsigned address modulo (GHC {@code mo_wordURem}). Native
   * uses the absolute address, not the segment offset.
   */
  public long rem(long modulus) {
    refuseIfStatic("remAddr#");
    if (modulus == 0L) {
      throw new IllegalStateException("REFUSED: remAddr# by zero");
    }
    // B3-BULK: the NATIVE lane folds the already-validated absolute
    // address directly instead of re-resolving it through wordBits()'s
    // second profile/open/baseAddress round. PURE tokens keep the exact
    // old path (wordBits returns the token); MANAGED still refuses
    // inside wordBits, exactly as before.
    if (profile() == Profile.NATIVE) {
      NativeSegment seg = openNative("remAddr#");
      return Long.remainderUnsigned(seg.segmentOpen().address() + token, modulus);
    }
    return Long.remainderUnsigned(wordBits(), modulus);
  }

  /**
   * {@code eqAddr#}. Addresses from different backings are unequal (operator
   * ruling HELLO-NULLADDR-M2: cross-profile answers false in both orders;
   * nullAddr#, the PURE zero token, equals only itself). Same-profile
   * semantics are unchanged: pure tokens compare by value, distinct native
   * owners compare absolute addresses (GHC: usually {@code 0#}), static
   * addresses compare owner identity and token offset, and managed
   * addresses compare original-object identity and token offset.
   */
  public boolean eq(Addr other) {
    if (other == null) {
      throw new IllegalStateException("REFUSED: eqAddr# with null Addr");
    }
    if (profile() != other.profile()) {
      return false;
    }
    if (isInertWord() || other.isInertWord()) {
      // Inert words equal only inert words with identical bits; an inert
      // word never equals a pure token that happens to share its bits.
      return isInertWord() == other.isInertWord() && token == other.token;
    }
    if (profile() == Profile.MANAGED) {
      // Original-object identity plus token (never a token-value
      // fallback: distinct wrappers of the same original compare
      // equal, structurally equal originals do not).
      if (!(owner instanceof Anchor anchor) || !(other.owner instanceof Anchor otherAnchor)) {
        throw new IllegalStateException("REFUSED: eqAddr# on a MANAGED Addr without an opaque anchor");
      }
      return anchor.referent == otherAnchor.referent && token == other.token;
    }
    if (profile() == Profile.STATIC) {
      return owner == other.owner && token == other.token;
    }
    if (profile() == Profile.NATIVE) {
      requireOpenOwner();
      if (!(other.owner instanceof NativeSegment oseg) || oseg.isClosed()) {
        throw new IllegalStateException("REFUSED: eqAddr# other owner closed or missing");
      }
      // GHC eqAddr#: compare machine words; cross-segment → 0# unless aliases.
      // B3-BULK: both sides just validated open above; skip the second round.
      return wordBitsValidated() == other.wordBitsValidated();
    }
    return token == other.token;
  }

  /**
   * True for the two owner shapes of a pure-profile word token: owner-null
   * pure and the inert sentinel. Both carry only their token bits and
   * neither grants authority; any other owner (including an unknown one,
   * which the strict lanes refuse by profile dispatch) is false here.
   */
  private static boolean pureFamilyOwner(Object owner) {
    return owner == null || owner instanceof InertWords;
  }

  /**
   * Carrier-aware {@code eqAddr#} (Goal 0028 sharedCAF): both {@code Addr}
   * compare by {@link #eq}, except the pure-family numerical lane below;
   * both {@code StablePtr} compare carrier identity; mixed carriers
   * answer false (cross-profile precedent); Java null refuses loudly
   * (never a valid Addr# value). No numeric pointer is invented.
   *
   * <p>Note [Address equality after byte copies]
   * Production lowering uses this entry for both {@code eqAddr#} and {@code neAddr#}. When
   * both operands are pure-family words (owner-null pure or inert, in
   * either combination) equality is numerical token equality, so an
   * inert word read back from a ByteArray equals the owner-null pure
   * {@code nullAddr#.plus(bits)} it was stored from — signed bounds
   * included, token bits compared verbatim. This grants no provenance:
   * the inert side still refuses every authority-bearing operation, and
   * native/managed/static operands never enter this lane (they keep the
   * strict {@link #eq} semantics, so inert still never equals them).
   * The internal strict lanes ({@link #eq}, {@link #eqPlus}, raw-owner
   * {@code eqAddr}) are unchanged.
   */
  public static boolean eqCarrier(Object a, Object b) {
    if (a == null || b == null) {
      throw new IllegalStateException("REFUSED: eqAddr# with null carrier");
    }
    if (a instanceof Addr aa && b instanceof Addr bb) {
      if (pureFamilyOwner(aa.owner) && pureFamilyOwner(bb.owner)) {
        return aa.token == bb.token;
      }
      return aa.eq(bb);
    }
    if (a instanceof StableTable.StablePtr sa && b instanceof StableTable.StablePtr sb) {
      return sa.equals(sb);
    }
    return false;
  }

  /**
   * {@code memchr} over an {@code Addr#} carrier: the C {@code memchr(s, c, n)}
   * contract (first occurrence of the byte {@code c} in the first {@code n}
   * bytes at {@code s}, or null when absent). The needle converts to unsigned
   * char exactly like C; a negative length refuses loudly (fail-closed; C
   * would be undefined). Out-of-span reads refuse through the ordinary
   * {@code readInt8Off} span checks. A non-{@code Addr} carrier refuses. The
   * result is a borrowed {@code Addr} at the match offset or Java null when
   * the byte is absent in scope, matching the libc null contract the
   * {@code eqAddr#}-against-{@code null-addr} source pattern tests for.
   */
  public static Object memchrCarrier(Object addrObj, long c, long n) {
    if (!(addrObj instanceof Addr base)) {
      throw new IllegalStateException("REFUSED: memchr on a non-address carrier");
    }
    if (n < 0) {
      throw coldOobAt("memchr negative length: ", n);
    }
    if (n == 0) {
      return null;
    }
    byte needle = (byte) (c & 0xFFL);
    // B3-BULK: the NATIVE scan below resolves the open owner once and
    // streams 8-byte words (SWAR hit mask, same shape as
    // MallocOps.memchrSegment) instead of paying per-byte profile/open
    // dispatch; the STATIC scan hoists the single dispatch and runs one
    // array load per byte with the identical NUL-terminator rule. Any
    // other profile (or a closed/corrupt NATIVE owner) falls through to
    // the first scalar read, which raises the identical refusal the
    // bytewise loop raised on its first iteration.
    if (base.profile() == Profile.NATIVE
        && base.owner instanceof NativeSegment seg
        && !seg.isClosed()) {
      return memchrNativeBulk(base, seg, needle, n);
    }
    if (base.profile() == Profile.STATIC && base.owner instanceof byte[] bytes) {
      return memchrStaticScan(base, bytes, needle, n);
    }
    base.readInt8Off(0);
    throw new AssertionError("unreachable: memchr scalar refusal");
  }

  /**
   * B3-BULK word-at-a-time {@code memchr} over one validated NATIVE span.
   * The owner is already known open; the span {@code [token, token+n)} is
   * validated once (overflow-checked, unsigned, end-exact-capable), then
   * 8-byte LE-unaligned words stream through the SWAR hit mask with a
   * byte tail. Read-only by construction (no store, no lifted-cell write
   * scan: reads overlapping lifted bytes stay readable, exactly like the
   * scalar loop); the FFM span check behind each load stays as backstop.
   */
  private static Object memchrNativeBulk(Addr base, NativeSegment seg, byte needle, long n) {
    long start = base.token;
    long size = seg.byteSize();
    long end;
    try {
      end = Math.addExact(start, n);
    } catch (ArithmeticException e) {
      throw new IndexOutOfBoundsException("addr+offset overflow");
    }
    if (start < 0 || end > size) {
      throw coldOobSpan3("memchr range [", start, " +", n, ") over ", size, "");
    }
    long repeated = (needle & 0xFFL) * 0x0101010101010101L;
    long off = start;
    while (off + 8L <= end) {
      long w = seg.getLongOpen(off);
      long hit = memchrSwarHit(w, repeated);
      if (hit != 0L) {
        return base.plus((off - start) + (Long.numberOfTrailingZeros(hit) >>> 3));
      }
      off += 8L;
    }
    while (off < end) {
      if (seg.getByteOpen(off) == needle) {
        return base.plus(off - start);
      }
      off++;
    }
    return null;
  }

  /** B3-BULK word-SWAR zero-byte detection on {@code w ^ repeated} (see MallocOps.memchrSegment). */
  private static long memchrSwarHit(long w, long repeated) {
    long x = w ^ repeated;
    return (x - 0x0101010101010101L) & ~x & 0x8080808080808080L;
  }

  /**
   * B3-BULK hoisted {@code memchr} over a STATIC literal: one dispatch,
   * then one array load per byte with the exact scalar edge behavior
   * (the NUL terminator at {@code len} reads as zero when covered, same
   * overflow/OOB diagnostics at the same offsets).
   */
  private static Object memchrStaticScan(Addr base, byte[] bytes, byte needle, long n) {
    long at = base.token;
    for (long k = 0; k < n; k++) {
      if (at < 0 || at > bytes.length) {
        throw coldOobSpan2(
            "static readInt8OffAddr# offset ", k, " outside [0,", bytes.length, "]");
      }
      byte b = (at == bytes.length) ? (byte) 0 : bytes[(int) at];
      if (b == needle) {
        return base.plus(k);
      }
      try {
        at = Math.addExact(at, 1L);
      } catch (ArithmeticException e) {
        throw new IndexOutOfBoundsException("static addr+offset overflow");
      }
    }
    return null;
  }

  /** {@code ltAddr#} (unsigned). */
  public boolean lt(Addr other) {
    refuseIfStatic("ltAddr#");
    requireCompatible(other, "ltAddr#");
    return Long.compareUnsigned(wordBitsValidated(), other.wordBitsValidated()) < 0;
  }

  /** {@code leAddr#} (unsigned). */
  public boolean le(Addr other) {
    refuseIfStatic("leAddr#");
    requireCompatible(other, "leAddr#");
    return Long.compareUnsigned(wordBitsValidated(), other.wordBitsValidated()) <= 0;
  }

  /** {@code gtAddr#} (unsigned). */
  public boolean gt(Addr other) {
    refuseIfStatic("gtAddr#");
    requireCompatible(other, "gtAddr#");
    return Long.compareUnsigned(wordBitsValidated(), other.wordBitsValidated()) > 0;
  }

  /** {@code geAddr#} (unsigned). */
  public boolean ge(Addr other) {
    refuseIfStatic("geAddr#");
    requireCompatible(other, "geAddr#");
    return Long.compareUnsigned(wordBitsValidated(), other.wordBitsValidated()) >= 0;
  }

  /**
   * Target-defined / UNRESOLVED: refuse rather than invent a machine pointer.
   * See COMPATIBILITY-CONTRACT §2 target-defined (pure-profile Addr# numeric
   * conversion) and Goal 0003/0004 interface maps.
   */
  public static Addr fromInt(long ignored) {
    throw new IllegalStateException(
        "REFUSED: int2Addr# is target-defined/UNRESOLVED on jvm-ghc (no silent machine-address emulation)");
  }

  /**
   * Target-defined / UNRESOLVED: refuse rather than expose a host pointer bit
   * pattern as Haskell {@code Int#}.
   */
  public long toInt() {
    refuseIfStatic("addr2Int#");
    throw new IllegalStateException(
        "REFUSED: addr2Int# is target-defined/UNRESOLVED on jvm-ghc (no silent machine-address emulation)");
  }

  /**
   * W7-3: single-check open-segment resolution for the NATIVE scalar lanes.
   * Reads {@code profile} once, the owner once and the closed flag once, in
   * exactly the historical refusal order (static, then profile, then
   * open-owner) with byte-identical diagnostics. Callers then run the
   * overflow-checked address arithmetic and the lifted-cell scan inline, so
   * the hot path performs one {@code instanceof}, one closed check and one
   * volatile lifted-table read instead of re-validating profile/owner at
   * every layer. Span checks, closed/owner checks and exception types are
   * unchanged (the store itself still goes through the owner's span check).
   */
  private NativeSegment openNative(String op) {
    // W20-5 single-capability fast path: one instanceof plus one plain
    // closed read. Refusal parity: non-segment owners miss the instanceof
    // and take the legacy path (same op-specific STATIC diagnostic);
    // closed owners miss the plain check (closedPlain is set on every
    // close path) and refuse below with the identical message.
    Object fast = owner;
    if (fast instanceof NativeSegment segFast
        && RtsSwitchPoints.isSingleCapability()
        && !segFast.closedPlain()) {
      return segFast;
    }
    refuseIfStatic(op);
    require(Profile.NATIVE);
    Object o = owner;
    // Message kept identical to requireOpenOwner (which this subsumes here).
    if (!(o instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException("REFUSED: native Addr owner closed or missing");
    }
    return seg;
  }

  /**
   * W7-3: lifted-cell scan over an already-resolved open segment. Same
   * refusal contract as {@link #refuseIfLiftedIntersect} without re-reading
   * profile/owner; the caller guarantees a NATIVE open owner. The empty
   * fast path is one volatile table read.
   */
  private static void refuseLiftedOn(NativeSegment seg, String op, long at, long width) {
    if (width <= 0) {
      return;
    }
    // W20-5: skip even the volatile table read when no table was ever
    // installed (monotonic plain flag, same-thread contract as closedPlain).
    if (RtsSwitchPoints.isSingleCapability() && !seg.liftedEverPlain()) {
      return;
    }
    // W13-3: inlineable 1-volatile-read fast path for the common no-table case.
    if (!seg.hasLiftedCells()) {
      return;
    }
    NativeSegment.StablePtrCellTable t = seg.liftedCells();
    if (t == null || t.cells().isEmpty()) {
      return;
    }
    for (long cell : t.cells().keySet()) {
      if (at < cell + 8 && cell < at + width) {
        throw coldLiftedRange(op, cell);
      }
    }
  }

  /**
   * Note [W294 Envelope-Pad Byte Read]: a 1-byte native read at an offset
   * in the owner's same-base physical envelope pad {@code [logicalSize,
   * envelopeSize)} (the {@code roundUp4} alignment slack; NoFib
   * {@code shootout/fannkuch-redux} reads one carry byte past a 10-byte
   * {@code allocaArray}, where native memmove-era allocation slop yields
   * a zero byte) reads as zero — the pad is zero-filled and never read
   * physically, exactly the AddrCopyOps Note [W292 Envelope-Pad Source]
   * doctrine for copy tails, and the native analogue of the STATIC
   * NUL-terminator read at {@code len}. Any offset at or past the
   * envelope end is a real OOB and keeps the FFM/lane refusal; writes to
   * the pad stay refused (only reads are admitted) and multi-byte lanes
   * keep their exact span checks, so CheckBounds-style protection for
   * every other access is unchanged. External/libc borrows carry their
   * exact segment as envelope, so they contribute no pad.
   */
  private static boolean isEnvelopePadByte(NativeSegment seg, long at) {
    long size = seg.byteSize();
    if (at < size) {
      return false;
    }
    MemorySegment envelope = seg.atomicStorage().envelope();
    return envelope.byteSize() > size
        && envelope.address() == seg.segmentOpen().address()
        && at < envelope.byteSize();
  }

  /** Convert the internal miss marker to the canonical null pointer used by Addr#. */
  public static Addr memchr(Addr base, long needle, long len) {
    Object hit = memchrCarrier(base, needle, len);
    return hit == null ? nullAddr() : (Addr) hit;
  }

  // The bytestring builder ABI takes the value before the destination.
  // writeNativeBytes validates the whole span and owner before mutation.
  private static Addr writeAscii(Addr dest, String digits) {
    dest.writeNativeBytes(0, digits.getBytes(java.nio.charset.StandardCharsets.US_ASCII));
    return dest.plus(digits.length());
  }

  // cbits/itoa.c writes exactly width decimal digits, backwards from
  // the end of the field. Enforce its domain before touching the buffer.
  private static String padded(long value, int width) {
    String text = Long.toString(value);
    if (value < 0 || text.length() > width) {
      throw new IllegalArgumentException("REFUSED: value outside padded decimal field");
    }
    return "0".repeat(width - text.length()) + text;
  }

  public static Addr intDec(long value, Addr dest) {
    return writeAscii(dest, Integer.toString((int) value));
  }

  public static Addr longLongIntDec(long value, Addr dest) {
    return writeAscii(dest, Long.toString(value));
  }

  public static Addr uintDec(long value, Addr dest) {
    return writeAscii(dest, Integer.toUnsignedString((int) value));
  }

  public static Addr uintHex(long value, Addr dest) {
    return writeAscii(dest, Integer.toHexString((int) value));
  }

  public static Addr longLongUintDec(long value, Addr dest) {
    return writeAscii(dest, Long.toUnsignedString(value));
  }

  public static Addr longLongUintHex(long value, Addr dest) {
    return writeAscii(dest, Long.toHexString(value));
  }

  public static void intDecPadded9(long value, Addr dest) {
    writeAscii(dest, padded((int) value, 9));
  }

  public static void longLongIntDecPadded18(long value, Addr dest) {
    writeAscii(dest, padded(value, 18));
  }

  /** Native {@code writeInt8OffAddr#} at {@code this + offset}. */
  public void writeInt8Off(long offset, byte v) {
    // W20-5 single-capability fast path: like readInt8Off, plus the
    // lifted-cell scan is skipped only when no table was ever installed
    // (monotonic plain flag, same-thread contract as closedPlain).
    Object o = owner;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && !seg.liftedEverPlain()) {
      seg.setByteOpen(byteAddress(offset), v);
      return;
    }
    NativeSegment seg = openNative("writeInt8OffAddr#");
    long at = byteAddress(offset);
    refuseLiftedOn(seg, "writeInt8OffAddr#", at, 1);
    // W8-4: single open check per operation (openNative above); the store
    // itself stays span-checked by FFM with no cached open across operations.
    seg.setByteOpen(at, v);
  }

  /**
   * {@code readInt8OffAddr#} at {@code this + offset}: native memory, or
   * (H2b fix) one signed byte of a static region. Static bytes are an
   * immutable copy, so serving them is a readonly safe load. The
   * effective index admits exactly the stored bytes plus the literal
   * NUL terminator at {@code len} (same convention as {@link
   * #readCharOff(long)}); a negative offset is valid when the effective
   * index lands in span. The final token+offset addition is checked
   * (no silent wrap) and before/past-span refuses with {@code
   * IndexOutOfBoundsException}. Static writes, wide reads, and atomics
   * stay refused; pure and managed addresses stay refused.
   */
  public byte readInt8Off(long offset) {
    // W20-5 single-capability fast path: one instanceof plus one plain
    // closed read instead of profile()/openNative()'s repeated dispatch and
    // volatile closed read. Refusal parity: STATIC/PURE/MANAGED owners miss
    // the instanceof and take the legacy path; a closed owner misses the
    // plain check (closedPlain is set on every close path) and refuses
    // below; overflow and span behavior are unchanged (addExact throws
    // identically, FFM still span-checks).
    Object o = owner;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()) {
      long at = byteAddress(offset);
      // See Note [W294 Envelope-Pad Byte Read]: pad bytes read zero; every
      // other past-end offset keeps the exact FFM span refusal below.
      return isEnvelopePadByte(seg, at) ? (byte) 0 : seg.getByteOpen(at);
    }
    if (profile() == Profile.STATIC) {
      long at;
      try {
        at = Math.addExact(token, offset);
      } catch (ArithmeticException e) {
        throw new IndexOutOfBoundsException("static addr+offset overflow");
      }
      byte[] bytes = (byte[]) owner;
      if (at < 0 || at > bytes.length) {
        throw coldOobSpan2(
            "static readInt8OffAddr# offset ", offset, " outside [0,", bytes.length, "]");
      }
      if (at == bytes.length) {
        return (byte) 0;
      }
      return bytes[(int) at];
    }
    NativeSegment seg = openNative("readInt8OffAddr#");
    long at = byteAddress(offset);
    return isEnvelopePadByte(seg, at) ? (byte) 0 : seg.getByteOpen(at);
  }

  /**
   * Native {@code readWideCharOffAddr#} at element {@code index}. GHC scales
   * the offset by the 4-byte WideChar width (AccessOps
   * {@code mkReadOffAddrOp}: "offset in 4-byte words", pinned GHC 9.14),
   * so the byte span is {@code [token + index*4, token + index*4 + 4)}.
   * The 4 bytes load little-endian and zero-extend to the word lane,
   * matching {@link ByteArrayOps#indexWideChar}; verified bit-equal to
   * native on LE hosts including unaligned bases (HELLO-WIDECHAR
   * pinned-oracle differential). Index scaling and the base addition
   * refuse silent wrap ({@link IndexOutOfBoundsException}, BA-8
   * sibling); out-of-span reads fault via FFM. Pure and static
   * addresses stay refused: the {@code read} (mutable) OffAddr family
   * reads live memory, and static-literal support belongs to the
   * {@code index} (immutable) sibling, not this primop.
   */
  public long readWideCharOff(long index) {
    // B3-BULK single-capability fast path: one open-owner guard instead of
    // the openNative dispatch pair. The range guard admits exactly
    // arithmetic the legacy multiplyExact/addExact would accept without
    // wrapping (overflow and negative lanes fall through to the legacy
    // sequence with identical diagnostics); span faults stay with FFM.
    Object o = owner;
    long t = token;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && (t | index) >= 0L && index <= (1L << 59) && t <= (1L << 61)) {
      return seg.getIntOpen(t + (index << 2)) & 0xffffffffL;
    }
    NativeSegment seg = openNative("readWideCharOffAddr#");
    long byteOff;
    try {
      byteOff = Math.multiplyExact(index, 4L);
    } catch (ArithmeticException e) {
      throw coldIndexWidthOverflow(index, 4);
    }
    long at;
    try {
      at = Math.addExact(token, byteOff);
    } catch (ArithmeticException e) {
      throw new IndexOutOfBoundsException("addr+offset overflow");
    }
    return seg.getIntOpen(at) & 0xffffffffL;
  }

  /**
   * Native {@code writeWideCharOffAddr#}: store the low 32 bits at
   * {@code token + index*4}, using the same little-endian unaligned layout
   * as {@link #readWideCharOff(long)}. This is a mutable-memory operation;
   * pure and static addresses remain refused. Checked offset arithmetic
   * and the owner's full-span check happen before any memory is changed.
   */
  public void writeWideCharOff(long index, long value) {
    // B3-BULK single-capability fast path: one open-owner guard and no
    // lifted-cell scan (the monotonic never-installed flag makes
    // refuseLiftedOn a proven no-op; same contract as the writeInt64Off
    // fast path). Legacy sequence below is unchanged.
    Object o = owner;
    long t = token;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && !seg.liftedEverPlain()
        && (t | index) >= 0L && index <= (1L << 59) && t <= (1L << 61)) {
      seg.setIntOpen(t + (index << 2), (int) value);
      return;
    }
    NativeSegment seg = openNative("writeWideCharOffAddr#");
    long byteOff;
    try {
      byteOff = Math.multiplyExact(index, 4L);
    } catch (ArithmeticException e) {
      throw coldIndexWidthOverflow(index, 4);
    }
    long at;
    try {
      at = Math.addExact(token, byteOff);
    } catch (ArithmeticException e) {
      throw new IndexOutOfBoundsException("addr+offset overflow");
    }
    refuseLiftedOn(seg, "writeWideCharOffAddr#", at, 4);
    seg.setIntOpen(at, (int) value);
  }

  /** Native signed 16-bit {@code readInt16OffAddr#} at element {@code index}. */
  public long readInt16Off(long index) {
    // B3-BULK single-capability fast path (same range-guard contract as
    // readInt64Off; legacy sequence below is unchanged).
    Object o = owner;
    long t = token;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && (t | index) >= 0L && index <= (1L << 59) && t <= (1L << 61)) {
      return seg.getShortOpen(t + (index << 1));
    }
    NativeSegment seg = openNative("readInt16OffAddr#");
    return seg.getShortOpen(elementAddress(index, 2));
  }

  /** Native {@code writeInt16OffAddr#}; stores the low 16 bits at element {@code index}. */
  public void writeInt16Off(long index, long value) {
    // B3-BULK single-capability fast path: one open-owner guard and no
    // lifted-cell scan (monotonic never-installed flag; same contract as
    // the writeInt64Off fast path). Legacy sequence below is unchanged.
    Object o = owner;
    long t = token;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && !seg.liftedEverPlain()
        && (t | index) >= 0L && index <= (1L << 59) && t <= (1L << 61)) {
      seg.setShortOpen(t + (index << 1), (short) value);
      return;
    }
    NativeSegment seg = openNative("writeInt16OffAddr#");
    long at = elementAddress(index, 2);
    refuseLiftedOn(seg, "writeInt16OffAddr#", at, 2);
    seg.setShortOpen(at, (short) value);
  }

  /** Native {@code readInt64OffAddr#} at element {@code index}; preserves all 64 bits. */
  public long readInt64Off(long index) {
    Object o = owner;
    long t = token;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && (t | index) >= 0L && index <= (1L << 59) && t <= (1L << 61)) {
      return seg.getLongOpen(t + (index << 3));
    }
    NativeSegment seg = openNative("readInt64OffAddr#");
    return seg.getLongOpen(elementAddress(index, 8));
  }

  /** Native {@code writeInt64OffAddr#}; stores all 64 bits at element {@code index}. */
  public void writeInt64Off(long index, long value) {
    Object o = owner;
    long t = token;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && !seg.liftedEverPlain()
        && (t | index) >= 0L && index <= (1L << 59) && t <= (1L << 61)) {
      seg.setLongOpen(t + (index << 3), value);
      return;
    }
    NativeSegment seg = openNative("writeInt64OffAddr#");
    long at = elementAddress(index, 8);
    refuseLiftedOn(seg, "writeInt64OffAddr#", at, 8);
    seg.setLongOpen(at, value);
  }

  /** Native 16-bit load at raw byte offset {@code offset}, used by Word8As* OffAddr# ops. */
  public long readInt16OffAt(long offset) {
    // B3-BULK single-capability fast path: one open-owner guard; checkedAdd
    // keeps the exact overflow diagnostic and FFM refuses out-of-span.
    Object o = owner;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()) {
      return seg.getShortOpen(checkedAdd(token, offset));
    }
    NativeSegment seg = openNative("readInt16OffAddr#");
    return seg.getShortOpen(byteAddress(offset));
  }

  /** Native 16-bit store at raw byte offset {@code offset}. */
  public void writeInt16OffAt(long offset, long value) {
    // B3-BULK single-capability fast path: one open-owner guard and no
    // lifted-cell scan (monotonic never-installed flag; same contract as
    // the writeInt32OffAt fast path). Legacy sequence below is unchanged.
    Object o = owner;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && !seg.liftedEverPlain()) {
      seg.setShortOpen(checkedAdd(token, offset), (short) value);
      return;
    }
    NativeSegment seg = openNative("writeInt16OffAddr#");
    long at = byteAddress(offset);
    refuseLiftedOn(seg, "writeInt16OffAddr#", at, 2);
    seg.setShortOpen(at, (short) value);
  }

  /** Native signed 32-bit load at raw byte offset {@code offset}; sign-extends into a long. */
  public long readInt32OffAt(long offset) {
    // B3-BULK single-capability fast path: one open-owner guard; checkedAdd
    // keeps the exact overflow diagnostic and FFM refuses out-of-span.
    Object o = owner;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()) {
      return seg.getIntOpen(checkedAdd(token, offset));
    }
    NativeSegment seg = openNative("readInt32OffAddr#");
    return seg.getIntOpen(byteAddress(offset));
  }

  /** Native 32-bit store at raw byte offset {@code offset}; stores the low 32 bits. */
  public void writeInt32OffAt(long offset, long value) {
    // W34AV single-capability fast path: one open-owner guard and no
    // lifted-cell scan (monotonic never-installed flag; same contract as the
    // writeInt64Off fast path). Legacy sequence below is unchanged.
    Object o = owner;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && !seg.liftedEverPlain()) {
      seg.setIntOpen(byteAddress(offset), (int) value);
      return;
    }
    NativeSegment legacySeg = openNative("writeInt32OffAddr#");
    long at = byteAddress(offset);
    refuseLiftedOn(legacySeg, "writeInt32OffAddr#", at, 4);
    legacySeg.setIntOpen(at, (int) value);
  }

  /** Native 64-bit load at raw byte offset {@code offset}. */
  public long readInt64OffAt(long offset) {
    // B3-BULK single-capability fast path: one open-owner guard; checkedAdd
    // keeps the exact overflow diagnostic and FFM refuses out-of-span.
    Object o = owner;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()) {
      return seg.getLongOpen(checkedAdd(token, offset));
    }
    NativeSegment seg = openNative("readInt64OffAddr#");
    return seg.getLongOpen(byteAddress(offset));
  }

  /** Native 64-bit store at raw byte offset {@code offset}. */
  public void writeInt64OffAt(long offset, long value) {
    // W34AV single-capability fast path: one open-owner guard and no
    // lifted-cell scan (monotonic never-installed flag; same contract as the
    // writeInt64Off fast path). Legacy sequence below is unchanged.
    Object o = owner;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && !seg.liftedEverPlain()) {
      seg.setLongOpen(byteAddress(offset), value);
      return;
    }
    NativeSegment legacySeg = openNative("writeInt64OffAddr#");
    long at = byteAddress(offset);
    refuseLiftedOn(legacySeg, "writeInt64OffAddr#", at, 8);
    legacySeg.setLongOpen(at, value);
  }

  /**
   * Whole-span native byte read (MEM-NATIVE-SPAN-001, SIMD native MEM freeze).
   *
   * <p>Frozen edge policy, in order: STATIC refused, then PURE refused
   * (including {@code nullAddr#}; profile refusals precede argument
   * validation), then the owner must be open. {@code start =
   * addExact(token, byteOffset)}; overflow, negative length, {@code start}
   * outside {@code [0, size]}, or {@code length > size - start} throw
   * {@link IndexOutOfBoundsException}. Negative offsets are legal exactly
   * when the full span lies inside the same NATIVE owner.
   *
   * <p>Reads succeed on read-only native owners and return a fresh raw byte
   * array; no lifted cell is decoded or followed (reads overlapping lifted
   * bytes stay UNQUALIFIED per F-STAB), and no Java owner escapes. Byte
   * order is irrelevant at this layer; vector bit (de)serialization in the
   * frozen LE order is the caller's job. One bulk transfer; no atomicity
   * versus concurrent native readers/writers, and close races stay
   * UNQUALIFIED.
   */
  byte[] readNativeBytes(long byteOffset, int byteLength) {
    refuseIfStatic("readNativeBytes");
    require(Profile.NATIVE);
    requireOpenOwner();
    if (byteLength < 0) {
      throw coldOobAt("readNativeBytes negative length: ", byteLength);
    }
    long start = byteAddress(byteOffset);
    NativeSegment seg = (NativeSegment) owner;
    long size = seg.byteSize();
    if (start < 0 || start > size || byteLength > size - start) {
      throw coldOobSpan3("readNativeBytes span [", start, " +", byteLength, ") over ", size, "");
    }
    byte[] out = new byte[byteLength];
    // B3-BULK: one static bulk transfer instead of the slice-plus-copyFrom
    // pair, so C2/Graal sees a single FFM call on the hot path. Identical
    // bytes (distinct segments, no overlap); span already validated above.
    MemorySegment.copy(seg.segmentOpen(), start, MemorySegment.ofArray(out), 0, byteLength);
    return out;
  }

  /**
   * Whole-span native byte write (MEM-NATIVE-SPAN-001, SIMD native MEM freeze).
   *
   * <p>Frozen edge policy, in order: STATIC refused, then PURE refused
   * (including {@code nullAddr#}), then the owner must be open, then null
   * bytes refused, then the full span is validated exactly as in
   * {@link #readNativeBytes(long, int)}. Read-only native owners refuse
   * before any byte changes. The input is snapshotted into a private staged
   * array, the entire span is checked with
   * {@link #refuseIfLiftedIntersect(String, long, long)}, and only then one
   * bounded full-span copy runs: no validation failure occurs after the
   * first destination byte changes. Disjoint lifted cells permit the write,
   * per scalar-write intersect-only semantics. One bulk transfer; no
   * atomicity versus concurrent native readers/writers, and close races
   * stay UNQUALIFIED.
   */
  void writeNativeBytes(long byteOffset, byte[] bytes) {
    refuseIfStatic("writeNativeBytes");
    require(Profile.NATIVE);
    requireOpenOwner();
    if (bytes == null) {
      throw new IllegalStateException("REFUSED: writeNativeBytes with null bytes");
    }
    long start = byteAddress(byteOffset);
    NativeSegment seg = (NativeSegment) owner;
    long size = seg.byteSize();
    if (start < 0 || start > size || bytes.length > size - start) {
      throw coldOobSpan3("writeNativeBytes span [", start, " +", bytes.length, ") over ", size, "");
    }
    if (seg.segmentOpen().isReadOnly()) {
      throw new IllegalStateException("REFUSED: writeNativeBytes on a read-only NATIVE owner");
    }
    byte[] staged = bytes.clone();
    refuseIfLiftedIntersect("writeNativeBytes", start, staged.length);
    // B3-BULK: one static bulk transfer instead of the slice-plus-copyFrom
    // pair (same single-call rationale as readNativeBytes above).
    MemorySegment.copy(MemorySegment.ofArray(staged), 0, seg.segmentOpen(), start, staged.length);
  }

  /**
   * Trusted install-time pointer target: a native segment plus a byte
   * offset. Only the trusted in-package RTS producer (and its checks) call
   * {@link #installPointerCells}; there is no PURE/STATIC/StablePtr target
   * form, and guest values cannot be named here.
   */
  static record PointerTarget(NativeSegment owner, long offset) {}

  /**
   * Trusted package-private install of one source owner's completed
   * immutable pointer-cell table (F-A2). The producer writes all pointer
   * words first, then release-publishes the table once onto the source
   * owner; the load path acquires it (volatile read) before the raw load
   * on every path, including the zero path. Source cells must be full
   * 8-byte in-span cells; targets must be open native segments with
   * offsets in {@code [0, size]} (end-exact offsets may be transported;
   * byte dereference of one faults). Expected bits are derived here from
   * the live target address — never supplied by the caller — so a later
   * raw-word change refuses at load. A replacement table cannot retarget
   * an already returned Addr (those retain their own owner independently).
   * Concurrent unsynchronized raw-native mutation versus this table, close
   * races, and ByteArray Pin/atomics interactions stay UNQUALIFIED (ADR
   * 0022 D5 holds).
   */
  static void installPointerCells(NativeSegment source, Map<Long, PointerTarget> cells) {
    if (source == null || source.isClosed()) {
      throw new IllegalStateException(
          "REFUSED: installPointerCells on a closed or missing source owner");
    }
    if (cells == null) {
      throw new IllegalStateException("REFUSED: installPointerCells with null cells");
    }
    long srcSize = source.byteSize();
    NativeSegment.StablePtrCellTable lifted = source.liftedCells();
    Map<Long, NativeSegment.PointerCell> built = new LinkedHashMap<>();
    for (Map.Entry<Long, PointerTarget> entry : cells.entrySet()) {
      Long cellOff = entry.getKey();
      if (cellOff == null || cellOff < 0 || cellOff > srcSize - 8) {
        throw coldOobBoxed("installPointerCells source cell out of span: ", cellOff);
      }
      // F-STAB install-time disjointness: an F-A2 cell must not overlap
      // any lifted cell's full 8-byte range (one memory cell holds one
      // value; overlapping tables would disagree silently). The lifted
      // installer mirrors this guard in the other direction.
      refuseInstallOverlap(lifted, cellOff);
      PointerTarget target = entry.getValue();
      if (target == null || target.owner() == null || target.owner().isClosed()) {
        throw new IllegalStateException(
            "REFUSED: installPointerCells with a closed or missing target owner");
      }
      long targetSize = target.owner().byteSize();
      long targetOff = target.offset();
      if (targetOff < 0 || targetOff > targetSize) {
        throw coldOobAt("installPointerCells target offset out of span: ", targetOff);
      }
      long bits;
      try {
        bits = Math.addExact(target.owner().baseAddress(), targetOff);
      } catch (ArithmeticException e) {
        throw new IllegalStateException(
            "REFUSED: installPointerCells target address overflow");
      }
      built.put(cellOff, new NativeSegment.PointerCell(target.owner(), targetOff, bits));
    }
    NativeSegment.PointerCellTable table = NativeSegment.PointerCellTable.fromValidatedMap(built);
    source.setPointerCells(table);
  }

  /**
   * Native {@code readAddrOffAddr#} at element {@code index} (F-A2 bounded
   * bridge). NATIVE source required; checked signed {@code index*8} and
   * token addition, then an explicit full-8-byte source-span check —
   * negative indices are legal when the cell stays in span. The published
   * table is acquired before the raw load on every path, including the
   * zero path, so the load observes the registered words. Stored bytes
   * are the actual absolute 64-bit native pointer word (LE unaligned load,
   * reusing the existing primitive); no tag decoding and no low-bit
   * clearing. Zero returns {@link #nullAddr()} after the span checks.
   * Nonzero succeeds only for a trusted-registered cell whose loaded bits
   * exactly equal the registered target address; unknown, changed,
   * unregistered, or closed-target words refuse loudly. There is no
   * address-range search, no same-owner assumption, and never an arbitrary
   * {@code long} to {@code Addr} reinterpretation. The source owner
   * retains registered targets while the table entry is live; the
   * returned Addr retains its target independently, so dropping the
   * source/record never invalidates it.
   */
  public Addr readAddrOff(long index) {
    refuseIfStatic("readAddrOffAddr#");
    require(Profile.NATIVE);
    requireOpenOwner();
    return readAddrOffAt(elementAddress(index, 8));
  }

  /**
   * Byte-offset pointer load used by {@code OffAddrPointerOps} and {@code ByteArrayPointerOps}
   * when {@code ghcjvm.allowUserFfi} permits unaligned byte offsets.
   */
  Addr readAddrOffByteOffset(long byteOffset) {
    refuseIfStatic("readAddrOffAddr#");
    require(Profile.NATIVE);
    requireOpenOwner();
    return readAddrOffAt(byteAddress(byteOffset));
  }

  private Addr readAddrOffAt(long at) {
    NativeSegment src = (NativeSegment) owner;
    long size = src.byteSize();
    if (at < 0 || at > size - 8) {
      throw coldOobAt("readAddrOffAddr# cell out of span: ", at);
    }
    // F-STAB cross-kind guard BEFORE the zero rule: a lifted cell owns
    // its full 8-byte range's meaning (bytes are non-authoritative and may
    // be zero), so an Addr-typed load intersecting any lifted cell refuses
    // instead of returning null or consulting the F-A2 table. Separate
    // tables alone do not refuse; this explicit range check does. The
    // null-table fast path is one volatile read.
    // D-109: the lifted-cell scan runs on every profile: an Addr-typed
    // load intersecting a lifted cell refuses instead of consulting F-A2.
    refuseLiftedCellAt(src, "REFUSED: readAddrOffAddr# intersecting a lifted StablePtr cell at ", at);
    // Acquire the published table BEFORE the raw load on every path: the
    // volatile read synchronizes-with the install's release, so the load
    // below observes the registered words. A stale pre-acquire zero must
    // not bypass publication and return null.
    NativeSegment.PointerCellTable table = src.pointerCells();
    long bits = src.getLongOpen(at);
    if (bits == 0L) {
      return nullAddr();
    }
    return resolvePointerTarget(src, table, bits, at);
  }

  /**
   * Native {@code setAddrRange#}: fill {@code [this, this+len)} with the low
   * 8 bits of {@code byteValue} (C memset unsigned-char conversion; F-N1-narrow).
   * NATIVE-only; pure/static refused. Fail-closed bounds (F-B1): negative
   * length refuses; the base must be in-span-or-end-exact even for zero length;
   * token arithmetic is overflow-checked; overruns refuse before any write.
   * No keepAlive fence (F-L1). Byte fill is endian-free (F-E1 vacuous).
   */
  public void setRange(long len, long byteValue) {
    // B3-BULK single-capability fast path: one open-owner guard and no
    // lifted-cell scan (monotonic never-installed flag; same contract as
    // the scalar write fast paths). The span checks below are the exact
    // legacy checks in the exact order, and the fill runs on the live
    // segment without fill()'s second open check (same-operation owner,
    // W8-4 contract); FFM span faults stay as backstop.
    Object o = owner;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && !seg.liftedEverPlain()) {
      if (len < 0) {
        throw coldOobAt("setAddrRange# negative length: ", len);
      }
      long size = seg.byteSize();
      if (token < 0 || token > size) {
        throw coldOobAt("setAddrRange# base out of span: ", token);
      }
      if (len > size - token) {
        throw new IndexOutOfBoundsException("setAddrRange# range overruns span");
      }
      seg.segmentOpen().asSlice(token, len).fill((byte) byteValue);
      return;
    }
    refuseIfStatic("setAddrRange#");
    require(Profile.NATIVE);
    requireOpenOwner();
    if (len < 0) {
      throw coldOobAt("setAddrRange# negative length: ", len);
    }
    NativeSegment seg = (NativeSegment) owner;
    long size = seg.byteSize();
    if (token < 0 || token > size) {
      throw coldOobAt("setAddrRange# base out of span: ", token);
    }
    if (len > size - token) {
      throw new IndexOutOfBoundsException("setAddrRange# range overruns span");
    }
    refuseIfLiftedIntersect("setAddrRange#", token, len);
    seg.fill(token, len, (byte) byteValue);
  }

  /**
   * Guards one 8-byte atomic lane at this address's token: NATIVE-only
   * (pure/static refused), owner open, token 8-aligned (A1 unaligned
   * rule: {@link IndexOutOfBoundsException}), and {@code [token,
   * token+8)} in span. Returns the live segment; the caller performs
   * exactly one volatile handle op at the token under the allocation's
   * storage-only gate (Goal 0024 narrow-Addr gate; no source monitor is
   * taken on this lane, as before).
   */
  private NativeSegment atomicLane(String op) {
    refuseIfStatic(op);
    require(Profile.NATIVE);
    requireOpenOwner();
    NativeSegment seg = (NativeSegment) owner;
    long size = seg.byteSize();
    if (token < 0 || token > size - 8) {
      throw coldLaneSpan(op, token);
    }
    if ((token & 7) != 0) {
      throw coldLaneUnaligned(op, token);
    }
    return seg;
  }

  /** Native {@code atomicReadWordAddr#}: volatile 64-bit load at this address. */
  public long atomicReadWord() {
    NativeSegment seg = atomicLane("atomicReadWordAddr#");
    synchronized (seg.atomicStorage().gate()) {
      return (long) VH_WORD_ATOMIC.getVolatile(seg.segmentOpen(), token);
    }
  }

  /** Native {@code atomicWriteWordAddr#}: volatile 64-bit store at this address. */
  public void atomicWriteWord(long value) {
    NativeSegment seg = atomicLane("atomicWriteWordAddr#");
    refuseIfLiftedIntersect("atomicWriteWordAddr#", token, 8);
    synchronized (seg.atomicStorage().gate()) {
      VH_WORD_ATOMIC.setVolatile(seg.segmentOpen(), token, value);
    }
  }

  /**
   * Native {@code atomicCasWordAddr#}: single-witness compare-and-swap;
   * returns the observed prior word.
   */
  public long casWord(long expect, long update) {
    NativeSegment seg = atomicLane("atomicCasWordAddr#");
    refuseIfLiftedIntersect("atomicCasWordAddr#", token, 8);
    synchronized (seg.atomicStorage().gate()) {
      return (long) VH_WORD_ATOMIC.compareAndExchange(seg.segmentOpen(), token, expect, update);
    }
  }

  /** Native {@code atomicExchangeWordAddr#}: swap, returning the prior word. */
  public long exchangeWord(long value) {
    NativeSegment seg = atomicLane("atomicExchangeWordAddr#");
    refuseIfLiftedIntersect("atomicExchangeWordAddr#", token, 8);
    synchronized (seg.atomicStorage().gate()) {
      return (long) VH_WORD_ATOMIC.getAndSet(seg.segmentOpen(), token, value);
    }
  }

  /** Native {@code fetchAddWordAddr#}: add, returning the prior word (wraps mod 2^64). */
  public long fetchAddWord(long operand) {
    NativeSegment seg = atomicLane("fetchAddWordAddr#");
    refuseIfLiftedIntersect("fetchAddWordAddr#", token, 8);
    synchronized (seg.atomicStorage().gate()) {
      return (long) VH_WORD_ATOMIC.getAndAdd(seg.segmentOpen(), token, operand);
    }
  }

  /** Native {@code fetchSubWordAddr#}: subtract, returning the prior word (wraps mod 2^64). */
  public long fetchSubWord(long operand) {
    NativeSegment seg = atomicLane("fetchSubWordAddr#");
    refuseIfLiftedIntersect("fetchSubWordAddr#", token, 8);
    synchronized (seg.atomicStorage().gate()) {
      return (long) VH_WORD_ATOMIC.getAndAdd(seg.segmentOpen(), token, -operand);
    }
  }

  /** Native {@code fetchAndWordAddr#}: bitwise and, returning the prior word. */
  public long fetchAndWord(long operand) {
    NativeSegment seg = atomicLane("fetchAndWordAddr#");
    refuseIfLiftedIntersect("fetchAndWordAddr#", token, 8);
    synchronized (seg.atomicStorage().gate()) {
      return (long) VH_WORD_ATOMIC.getAndBitwiseAnd(seg.segmentOpen(), token, operand);
    }
  }

  /** Native {@code fetchOrWordAddr#}: bitwise or, returning the prior word. */
  public long fetchOrWord(long operand) {
    NativeSegment seg = atomicLane("fetchOrWordAddr#");
    refuseIfLiftedIntersect("fetchOrWordAddr#", token, 8);
    synchronized (seg.atomicStorage().gate()) {
      return (long) VH_WORD_ATOMIC.getAndBitwiseOr(seg.segmentOpen(), token, operand);
    }
  }

  /** Native {@code fetchXorWordAddr#}: bitwise xor, returning the prior word. */
  public long fetchXorWord(long operand) {
    NativeSegment seg = atomicLane("fetchXorWordAddr#");
    refuseIfLiftedIntersect("fetchXorWordAddr#", token, 8);
    synchronized (seg.atomicStorage().gate()) {
      return (long) VH_WORD_ATOMIC.getAndBitwiseXor(seg.segmentOpen(), token, operand);
    }
  }

  private long elementAddress(long index, long width) {
    long scaled;
    try {
      scaled = Math.multiplyExact(index, width);
    } catch (ArithmeticException e) {
      throw coldIndexWidthOverflow(index, width);
    }
    return byteAddress(scaled);
  }

  private long byteAddress(long offset) {
    try {
      return Math.addExact(token, offset);
    } catch (ArithmeticException e) {
      throw new IndexOutOfBoundsException("addr+offset overflow");
    }
  }

  /**
   * Note [Indexing a guest CString span]
   * GHC's allocaBytes freezes a pinned array, obtains its contents address
   * and keeps it alive while withCStringLen fills it and calls its consumer.
   * A pure index in that consumer relies on the caller keeping the bytes
   * stable. The writable FFM view alone cannot distinguish this case from
   * a mutable native allocation. Require the exact ByteArray bridge and
   * exclude owners exposed to C. Length-delimited buffers need not have a
   * terminator. Only actual payload bytes qualify on this path.
   *
   * STATIC literals and read-only snapshots retain the synthesized NUL.
   */
  public char readCharOff(long offset) {
    if (profile() == Profile.STATIC && owner instanceof byte[] bytes) {
      long i;
      try {
        i = Math.addExact(token, offset);
      } catch (ArithmeticException overflow) {
        throw new IllegalStateException("REFUSED: indexCharOffAddr# address overflow");
      }
      if (i < 0 || i > bytes.length) {
        throw coldRefusedSpan2("REFUSED: indexCharOffAddr# at ", i,
            " over a static literal of ", bytes.length, " bytes");
      }
      if (i == bytes.length) {
        return '\0';
      }
      return (char) (bytes[(int) i] & 0xff);
    }
    if (profile() == Profile.NATIVE && owner instanceof NativeSegment seg) {
      return indexNativeChar(seg, token, offset);
    }
    throw coldProfileMsg(
        "REFUSED: indexCharOffAddr# on a ", profile(), " Addr (STATIC literal or read-only NATIVE only)");
  }

  private static char indexNativeChar(NativeSegment seg, long base, long offset) {
    if (seg.isClosed()) {
      throw new IllegalStateException("REFUSED: indexCharOffAddr# over a closed NATIVE carrier");
    }
    boolean guestSpan = !seg.segmentOpen().isReadOnly() && !Boolean.getBoolean("ghcjvm.allowUserFfi");
    if (guestSpan && !seg.canIndexGuestBytes()) {
      throw new IllegalStateException(
          "REFUSED: indexCharOffAddr# over mutable NATIVE (STATIC literal or read-only NATIVE only)");
    }
    long i;
    try {
      i = Math.addExact(base, offset);
    } catch (ArithmeticException overflow) {
      throw new IllegalStateException("REFUSED: indexCharOffAddr# address overflow");
    }
    long size = seg.byteSize();
    if (guestSpan && (i < 0 || i >= size)) {
      throw coldRefusedSpan2("REFUSED: indexCharOffAddr# at ", i,
          " over a pinned ByteArray span of ", size, " bytes");
    }
    if (i < 0 || i > size) {
      // See Note [W294 Envelope-Pad Byte Read]: pad bytes read as the
      // same synthesized zero as the terminator at size.
      if (i > size && isEnvelopePadByte(seg, i)) {
        return '\0';
      }
      throw coldRefusedSpan2("REFUSED: indexCharOffAddr# at ", i,
          " over a read-only NATIVE span of ", size, " bytes");
    }
    if (i == size) {
      return '\0';
    }
    return (char) (seg.getByteOpen(i) & 0xff);
  }

  private void refuseIfStatic(String op) {
    if (profile() == Profile.STATIC) {
      throw coldStaticRegion(op);
    }
  }

  private void require(Profile want) {
    if (profile() != want) {
      throw coldWrongProfile(profile(), want);
    }
  }

  private void requireOpenOwner() {
    // W20-5 single-capability fast path (message-neutral: only open
    // segments take it; everything else refuses below identically).
    if (RtsSwitchPoints.isSingleCapability()
        && owner instanceof NativeSegment segFast
        && !segFast.closedPlain()) {
      return;
    }
    if (!(owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException("REFUSED: native Addr owner closed or missing");
    }
  }

  /**
   * F-STAB: refuse a write whose {@code [at, at+width)} bytes intersect a
   * registered lifted cell (the cell's bytes are non-authoritative, so an
   * overlapping write would leave a ghost carrier where GHC observes the
   * new bytes). Non-native owners carry no lifted tables and pass
   * trivially, as do empty ranges and owners without a table (one volatile
   * read on the fast path). Call after profile/span validation, before the
   * store; unstable addresses that the store's own span check would refuse
   * simply skip the guard.
   */
  void refuseIfLiftedIntersect(String op, long at, long width) {
    // D-136: the lifted-cell write refusal runs on every profile, including
    // allowUserFfi: a store over a registered StablePtr cell leaves a ghost
    // carrier where GHC observes the new bytes.
    if (width <= 0
        || profile() != Profile.NATIVE
        || !(owner instanceof NativeSegment seg)) {
      return;
    }
    // W20-5: skip even the volatile table read when no table was ever
    // installed (monotonic plain flag, same-thread contract as closedPlain).
    if (RtsSwitchPoints.isSingleCapability() && !seg.liftedEverPlain()) {
      return;
    }
    // W13-3: inlineable fast path (one volatile read) for buffers with no lifted cells.
    if (!seg.hasLiftedCells()) {
      return;
    }
    NativeSegment.StablePtrCellTable t = seg.liftedCells();
    if (t == null || t.cells().isEmpty()) {
      return;
    }
    for (long cell : t.cells().keySet()) {
      if (at < cell + 8 && cell < at + width) {
        throw coldLiftedRange(op, cell);
      }
    }
  }

  private void requireCompatible(Addr other, String op) {
    if (other == null) {
      throw coldNullAddr(op);
    }
    if (profile() != other.profile()) {
      throw coldCrossProfile(op, profile(), other.profile());
    }
    if (isInertWord() || other.isInertWord()) {
      throw coldInertWord(op);
    }
    if (profile() == Profile.NATIVE) {
      requireOpenOwner();
      if (owner != other.owner) {
        throw coldDistinctOwner(op);
      }
    }
    if (profile() == Profile.MANAGED) {
      // Matching profile alone must not fall through to a blind token
      // diff: managed subtraction is defined only within one anchored
      // original (callers needing numeric words already refused in
      // wordBits; this keeps minusAddr# anchor-scoped).
      if (!(owner instanceof Anchor anchor) || !(other.owner instanceof Anchor otherAnchor)) {
        throw coldManagedAnchor(op);
      }
      if (anchor.referent != otherAnchor.referent) {
        throw coldManagedIdentity(op);
      }
    }
  }

  // ---------------------------------------------------------- Wave 10-4:
  // plus-delta scalarization. Each method below is the exact semantic
  // composition {@code this.plus(plusDelta).<op>(...)} without allocating
  // the transient wrapper: the plus-half validation runs first (same order
  // and diagnostics as {@link #plus(long)}), the effective token is the
  // same wrapping {@code token + plusDelta} bits, and the op half mirrors
  // the unfused body with that token (same overflow checks, span checks,
  // lifted-cell scans, and refusal diagnostics). Codegen fuses only
  // non-escaping plus-bound locals into these and materializes a real
  // {@code Addr} whenever the value escapes, so allocation behavior only
  // changes where the transient was provably dead.

  /** Plus-half validation of {@link #plus(long)}, shared by every fused method. */
  private void plusValidate() {
    // W20-5 single-capability fast path: an open native owner needs neither
    // the profile dispatch nor the volatile closed read (message-neutral:
    // every other profile/owner refuses below identically).
    if (RtsSwitchPoints.isSingleCapability()
        && owner instanceof NativeSegment segFast
        && !segFast.closedPlain()) {
      return;
    }
    if (profile() == Profile.MANAGED && !(owner instanceof Anchor)) {
      throw new IllegalStateException("REFUSED: plusAddr# on a MANAGED Addr without an opaque anchor");
    }
    if (profile() == Profile.NATIVE) {
      requireOpenOwner();
    }
  }

  /** Wrapping effective token of {@code this.plus(plusDelta)} (no allocation, no validation). */
  private long effToken(long plusDelta) {
    return token + plusDelta;
  }

  /** Overflow-checked {@code base + offset} with the {@code byteAddress} diagnostic. */
  private static long checkedAdd(long base, long offset) {
    try {
      return Math.addExact(base, offset);
    } catch (ArithmeticException e) {
      throw new IndexOutOfBoundsException("addr+offset overflow");
    }
  }

  /** Overflow-checked {@code base + index * width} with the {@code elementAddress} diagnostics. */
  private static long checkedElement(long base, long index, long width) {
    long scaled;
    try {
      scaled = Math.multiplyExact(index, width);
    } catch (ArithmeticException e) {
      throw coldIndexWidthOverflow(index, width);
    }
    return checkedAdd(base, scaled);
  }

  /** {@link #wordBits()} evaluated at an effective token (identical refusals). */
  private long wordBitsAt(long base) {
    refuseIfStatic("wordBits");
    if (isInertWord()) {
      throw coldInertWord("wordBits");
    }
    if (profile() == Profile.MANAGED) {
      throw new IllegalStateException(
          "REFUSED: wordBits on a MANAGED Addr (identity only, no machine word)");
    }
    if (profile() == Profile.NATIVE) {
      requireOpenOwner();
      return ((NativeSegment) owner).baseAddress() + base;
    }
    return base;
  }

  /** Fused {@code plusAddr#} then {@code readInt8OffAddr#}: 8-bit group (byte offset, no scaling). */
  public byte readInt8OffPlus(long plusDelta, long offset) {
    // Single-capability fast path (general byte-loop lowering, same contract as
    // readInt32OffAtPlus/readInt64OffPlus): one open-owner guard instead of the
    // plusValidate + openNative pair. Refusal parity: non-segment or closed
    // owners miss the guard and run the exact legacy sequence below (STATIC
    // NUL rule included); checkedAdd keeps the exact overflow diagnostic and
    // the FFM span check refuses out-of-span identically.
    Object o = owner;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()) {
      long at = checkedAdd(token + plusDelta, offset);
      return isEnvelopePadByte(seg, at) ? (byte) 0 : seg.getByteOpen(at);
    }
    plusValidate();
    long base = effToken(plusDelta);
    if (profile() == Profile.STATIC) {
      long at;
      try {
        at = Math.addExact(base, offset);
      } catch (ArithmeticException e) {
        throw new IndexOutOfBoundsException("static addr+offset overflow");
      }
      byte[] bytes = (byte[]) owner;
      if (at < 0 || at > bytes.length) {
        throw coldOobSpan2(
            "static readInt8OffAddr# offset ", offset, " outside [0,", bytes.length, "]");
      }
      if (at == bytes.length) {
        return (byte) 0;
      }
      return bytes[(int) at];
    }
    NativeSegment seg = openNative("readInt8OffAddr#");
    long at = checkedAdd(base, offset);
    return isEnvelopePadByte(seg, at) ? (byte) 0 : seg.getByteOpen(at);
  }

  /** Fused {@code plusAddr#} then {@code writeInt8OffAddr#}. */
  public void writeInt8OffPlus(long plusDelta, long offset, byte v) {
    // Single-capability fast path (general byte-loop lowering, same contract as
    // writeInt32OffAtPlus/writeInt64OffPlus): one open-owner guard and no
    // lifted-cell scan (the monotonic never-installed flag makes refuseLiftedOn
    // a proven no-op; same contract as the writeInt8Off fast path). Legacy
    // sequence below is unchanged.
    Object o = owner;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && !seg.liftedEverPlain()) {
      seg.setByteOpen(checkedAdd(token + plusDelta, offset), v);
      return;
    }
    plusValidate();
    long base = effToken(plusDelta);
    NativeSegment seg = openNative("writeInt8OffAddr#");
    long at = checkedAdd(base, offset);
    refuseLiftedOn(seg, "writeInt8OffAddr#", at, 1);
    seg.setByteOpen(at, v);
  }

  /** Fused {@code plusAddr#} then element-indexed {@code readInt16OffAddr#}. */
  public long readInt16OffPlus(long plusDelta, long index) {
    // B3-BULK single-capability fast path (same range-guard contract as
    // readInt64OffPlus; legacy sequence below is unchanged).
    Object o = owner;
    long base = token + plusDelta;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && (base | index) >= 0L && index <= (1L << 59) && base <= (1L << 61)) {
      return seg.getShortOpen(base + (index << 1));
    }
    plusValidate();
    long legacyBase = effToken(plusDelta);
    NativeSegment legacySeg = openNative("readInt16OffAddr#");
    return legacySeg.getShortOpen(checkedElement(legacyBase, index, 2));
  }

  /** Fused {@code plusAddr#} then element-indexed {@code writeInt16OffAddr#}. */
  public void writeInt16OffPlus(long plusDelta, long index, long value) {
    // B3-BULK single-capability fast path: one open-owner guard instead of
    // the plusValidate + openNative pair, and no lifted-cell scan (the
    // monotonic never-installed flag makes refuseLiftedOn a proven no-op;
    // same contract as the writeInt64OffPlus fast path).
    Object o = owner;
    long base = token + plusDelta;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && !seg.liftedEverPlain()
        && (base | index) >= 0L && index <= (1L << 59) && base <= (1L << 61)) {
      seg.setShortOpen(base + (index << 1), (short) value);
      return;
    }
    plusValidate();
    long legacyBase = effToken(plusDelta);
    NativeSegment legacySeg = openNative("writeInt16OffAddr#");
    long at = checkedElement(legacyBase, index, 2);
    refuseLiftedOn(legacySeg, "writeInt16OffAddr#", at, 2);
    legacySeg.setShortOpen(at, (short) value);
  }

  /** Fused {@code plusAddr#} then byte-offset {@code readInt16OffAddr#} ({@code readInt16OffAt}). */
  public long readInt16OffAtPlus(long plusDelta, long offset) {
    // B3-BULK single-capability fast path: one open-owner guard instead of
    // the plusValidate + openNative pair; checkedAdd keeps the exact
    // overflow diagnostic and FFM refuses out-of-span identically.
    Object o = owner;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()) {
      return seg.getShortOpen(checkedAdd(token + plusDelta, offset));
    }
    plusValidate();
    long base = effToken(plusDelta);
    NativeSegment legacySeg = openNative("readInt16OffAddr#");
    return legacySeg.getShortOpen(checkedAdd(base, offset));
  }

  /** Fused {@code plusAddr#} then byte-offset {@code writeInt16OffAddr#}. */
  public void writeInt16OffAtPlus(long plusDelta, long offset, long value) {
    // B3-BULK single-capability fast path: one open-owner guard and no
    // lifted-cell scan (monotonic never-installed flag; same contract as
    // the writeInt32OffAtPlus fast path).
    Object o = owner;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && !seg.liftedEverPlain()) {
      seg.setShortOpen(checkedAdd(token + plusDelta, offset), (short) value);
      return;
    }
    plusValidate();
    long base = effToken(plusDelta);
    NativeSegment legacySeg = openNative("writeInt16OffAddr#");
    long at = checkedAdd(base, offset);
    refuseLiftedOn(legacySeg, "writeInt16OffAddr#", at, 2);
    legacySeg.setShortOpen(at, (short) value);
  }

  /** Fused {@code plusAddr#} then byte-offset signed 32-bit load. */
  public long readInt32OffAtPlus(long plusDelta, long offset) {
    // W34AV single-capability fast path: one open-owner guard instead of the
    // plusValidate + openNative pair; checkedAdd keeps the exact overflow
    // diagnostic and the FFM span check refuses out-of-span identically.
    Object o = owner;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()) {
      return seg.getIntOpen(checkedAdd(token + plusDelta, offset));
    }
    plusValidate();
    long base = effToken(plusDelta);
    NativeSegment legacySeg = openNative("readInt32OffAddr#");
    return legacySeg.getIntOpen(checkedAdd(base, offset));
  }

  /** Fused {@code plusAddr#} then byte-offset 32-bit store. */
  public void writeInt32OffAtPlus(long plusDelta, long offset, long value) {
    // W34AV single-capability fast path: one open-owner guard instead of the
    // plusValidate + openNative pair, and no lifted-cell scan (monotonic
    // never-installed flag; same contract as the writeInt64Off fast path).
    Object o = owner;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && !seg.liftedEverPlain()) {
      seg.setIntOpen(checkedAdd(token + plusDelta, offset), (int) value);
      return;
    }
    plusValidate();
    long base = effToken(plusDelta);
    NativeSegment legacySeg = openNative("writeInt32OffAddr#");
    long at = checkedAdd(base, offset);
    refuseLiftedOn(legacySeg, "writeInt32OffAddr#", at, 4);
    legacySeg.setIntOpen(at, (int) value);
  }

  /** Fused {@code plusAddr#} then element-indexed {@code readInt64OffAddr#}. */
  public long readInt64OffPlus(long plusDelta, long index) {
    // W34AV single-capability fast path: one open-owner guard instead of the
    // plusValidate + openNative pair. Refusal parity: non-segment or closed
    // owners miss the guard and run the exact legacy sequence below; the
    // range guard admits exactly the arithmetic checkedElement would accept,
    // and the FFM span check still refuses out-of-span identically.
    Object o = owner;
    long base = token + plusDelta;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && (base | index) >= 0L && index <= (1L << 59) && base <= (1L << 61)) {
      return seg.getLongOpen(base + (index << 3));
    }
    plusValidate();
    long legacyBase = effToken(plusDelta);
    NativeSegment legacySeg = openNative("readInt64OffAddr#");
    return legacySeg.getLongOpen(checkedElement(legacyBase, index, 8));
  }

  /** Fused {@code plusAddr#} then element-indexed {@code writeInt64OffAddr#}. */
  public void writeInt64OffPlus(long plusDelta, long index, long value) {
    // W34AV single-capability fast path: one open-owner guard instead of the
    // plusValidate + openNative pair, and no lifted-cell scan (the monotonic
    // never-installed flag makes refuseLiftedOn a proven no-op; same contract
    // as the writeInt64Off fast path). Legacy sequence below is unchanged.
    Object o = owner;
    long base = token + plusDelta;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && !seg.liftedEverPlain()
        && (base | index) >= 0L && index <= (1L << 59) && base <= (1L << 61)) {
      seg.setLongOpen(base + (index << 3), value);
      return;
    }
    plusValidate();
    long legacyBase = effToken(plusDelta);
    NativeSegment legacySeg = openNative("writeInt64OffAddr#");
    long at = checkedElement(legacyBase, index, 8);
    refuseLiftedOn(legacySeg, "writeInt64OffAddr#", at, 8);
    legacySeg.setLongOpen(at, value);
  }

  /** Fused {@code plusAddr#} then byte-offset 64-bit load. */
  public long readInt64OffAtPlus(long plusDelta, long offset) {
    // W34AV single-capability fast path: one open-owner guard instead of the
    // plusValidate + openNative pair; checkedAdd keeps the exact overflow
    // diagnostic and the FFM span check refuses out-of-span identically.
    Object o = owner;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()) {
      return seg.getLongOpen(checkedAdd(token + plusDelta, offset));
    }
    plusValidate();
    long base = effToken(plusDelta);
    NativeSegment legacySeg = openNative("readInt64OffAddr#");
    return legacySeg.getLongOpen(checkedAdd(base, offset));
  }

  /** Fused {@code plusAddr#} then byte-offset 64-bit store. */
  public void writeInt64OffAtPlus(long plusDelta, long offset, long value) {
    // W34AV single-capability fast path: one open-owner guard instead of the
    // plusValidate + openNative pair, and no lifted-cell scan (monotonic
    // never-installed flag; same contract as the writeInt64Off fast path).
    Object o = owner;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && !seg.liftedEverPlain()) {
      seg.setLongOpen(checkedAdd(token + plusDelta, offset), value);
      return;
    }
    plusValidate();
    long base = effToken(plusDelta);
    NativeSegment legacySeg = openNative("writeInt64OffAddr#");
    long at = checkedAdd(base, offset);
    refuseLiftedOn(legacySeg, "writeInt64OffAddr#", at, 8);
    legacySeg.setLongOpen(at, value);
  }

  /** Fused {@code plusAddr#} then element-indexed {@code readWideCharOffAddr#} (x4). */
  public long readWideCharOffPlus(long plusDelta, long index) {
    // B3-BULK single-capability fast path: one open-owner guard instead of
    // the plusValidate + openNative pair. Refusal parity: non-segment or
    // closed owners miss the guard and run the exact legacy sequence
    // below; the range guard admits exactly the arithmetic the legacy
    // multiplyExact/addExact would accept, and FFM still refuses
    // out-of-span identically.
    Object o = owner;
    long base = token + plusDelta;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && (base | index) >= 0L && index <= (1L << 59) && base <= (1L << 61)) {
      return seg.getIntOpen(base + (index << 2)) & 0xffffffffL;
    }
    plusValidate();
    long legacyBase = effToken(plusDelta);
    NativeSegment legacySeg = openNative("readWideCharOffAddr#");
    long byteOff;
    try {
      byteOff = Math.multiplyExact(index, 4L);
    } catch (ArithmeticException e) {
      throw coldIndexWidthOverflow(index, 4);
    }
    long at;
    try {
      at = Math.addExact(legacyBase, byteOff);
    } catch (ArithmeticException e) {
      throw new IndexOutOfBoundsException("addr+offset overflow");
    }
    return legacySeg.getIntOpen(at) & 0xffffffffL;
  }

  /** Fused {@code plusAddr#} then element-indexed {@code writeWideCharOffAddr#} (x4). */
  public void writeWideCharOffPlus(long plusDelta, long index, long value) {
    // B3-BULK single-capability fast path: one open-owner guard instead of
    // the plusValidate + openNative pair, and no lifted-cell scan (the
    // monotonic never-installed flag makes refuseLiftedOn a proven no-op;
    // same contract as the writeInt64OffPlus fast path).
    Object o = owner;
    long base = token + plusDelta;
    if (o instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && !seg.liftedEverPlain()
        && (base | index) >= 0L && index <= (1L << 59) && base <= (1L << 61)) {
      seg.setIntOpen(base + (index << 2), (int) value);
      return;
    }
    plusValidate();
    long legacyBase = effToken(plusDelta);
    NativeSegment legacySeg = openNative("writeWideCharOffAddr#");
    long byteOff;
    try {
      byteOff = Math.multiplyExact(index, 4L);
    } catch (ArithmeticException e) {
      throw coldIndexWidthOverflow(index, 4);
    }
    long at;
    try {
      at = Math.addExact(legacyBase, byteOff);
    } catch (ArithmeticException e) {
      throw new IndexOutOfBoundsException("addr+offset overflow");
    }
    refuseLiftedOn(legacySeg, "writeWideCharOffAddr#", at, 4);
    legacySeg.setIntOpen(at, (int) value);
  }

  /**
   * Fused {@code plusAddr#} on this side then {@code eqAddr#}. Unfused order
   * runs the plus half first, so the plus validation (closed owner, managed
   * anchor) precedes the comparison's own null check.
   */
  public boolean eqPlus(Addr other, long plusDelta) {
    plusValidate();
    long base = effToken(plusDelta);
    if (other == null) {
      throw new IllegalStateException("REFUSED: eqAddr# with null Addr");
    }
    if (profile() != other.profile()) {
      return false;
    }
    if (isInertWord() || other.isInertWord()) {
      return isInertWord() == other.isInertWord() && base == other.token;
    }
    if (profile() == Profile.MANAGED) {
      if (!(owner instanceof Anchor anchor) || !(other.owner instanceof Anchor otherAnchor)) {
        throw new IllegalStateException("REFUSED: eqAddr# on a MANAGED Addr without an opaque anchor");
      }
      return anchor.referent == otherAnchor.referent && base == other.token;
    }
    if (profile() == Profile.STATIC) {
      return owner == other.owner && base == other.token;
    }
    if (profile() == Profile.NATIVE) {
      requireOpenOwner();
      if (!(other.owner instanceof NativeSegment oseg) || oseg.isClosed()) {
        throw new IllegalStateException("REFUSED: eqAddr# other owner closed or missing");
      }
      return wordBitsAt(base) == other.wordBits();
    }
    return base == other.token;
  }

  /** Fused {@code plusAddr#} on this side then {@code ltAddr#} (unsigned). */
  public boolean ltPlus(Addr other, long plusDelta) {
    refuseIfStatic("ltAddr#");
    plusValidate();
    requireCompatible(other, "ltAddr#");
    return Long.compareUnsigned(wordBitsAt(effToken(plusDelta)), other.wordBits()) < 0;
  }

  /** Fused {@code plusAddr#} on this side then {@code leAddr#} (unsigned). */
  public boolean lePlus(Addr other, long plusDelta) {
    refuseIfStatic("leAddr#");
    plusValidate();
    requireCompatible(other, "leAddr#");
    return Long.compareUnsigned(wordBitsAt(effToken(plusDelta)), other.wordBits()) <= 0;
  }

  /** Fused {@code plusAddr#} on this side then {@code gtAddr#} (unsigned). */
  public boolean gtPlus(Addr other, long plusDelta) {
    refuseIfStatic("gtAddr#");
    plusValidate();
    requireCompatible(other, "gtAddr#");
    return Long.compareUnsigned(wordBitsAt(effToken(plusDelta)), other.wordBits()) > 0;
  }

  /** Fused {@code plusAddr#} on this side then {@code geAddr#} (unsigned). */
  public boolean gePlus(Addr other, long plusDelta) {
    refuseIfStatic("geAddr#");
    plusValidate();
    requireCompatible(other, "geAddr#");
    return Long.compareUnsigned(wordBitsAt(effToken(plusDelta)), other.wordBits()) >= 0;
  }

  /** Fused {@code plusAddr#} on the other side then {@code ltAddr#}: {@code this < base.plus(plusDelta)}. */
  public boolean ltByPlus(Addr base, long plusDelta) {
    if (base == null) {
      throw new IllegalStateException("REFUSED: ltAddr# with null Addr");
    }
    base.plusValidate();
    refuseIfStatic("ltAddr#");
    requireCompatible(base, "ltAddr#");
    return Long.compareUnsigned(wordBits(), base.wordBitsAt(base.effToken(plusDelta))) < 0;
  }

  /** Fused {@code plusAddr#} on the other side then {@code leAddr#}. */
  public boolean leByPlus(Addr base, long plusDelta) {
    if (base == null) {
      throw new IllegalStateException("REFUSED: leAddr# with null Addr");
    }
    base.plusValidate();
    refuseIfStatic("leAddr#");
    requireCompatible(base, "leAddr#");
    return Long.compareUnsigned(wordBits(), base.wordBitsAt(base.effToken(plusDelta))) <= 0;
  }

  /** Fused {@code plusAddr#} on the other side then {@code gtAddr#}. */
  public boolean gtByPlus(Addr base, long plusDelta) {
    if (base == null) {
      throw new IllegalStateException("REFUSED: gtAddr# with null Addr");
    }
    base.plusValidate();
    refuseIfStatic("gtAddr#");
    requireCompatible(base, "gtAddr#");
    return Long.compareUnsigned(wordBits(), base.wordBitsAt(base.effToken(plusDelta))) > 0;
  }

  /** Fused {@code plusAddr#} on the other side then {@code geAddr#}. */
  public boolean geByPlus(Addr base, long plusDelta) {
    if (base == null) {
      throw new IllegalStateException("REFUSED: geAddr# with null Addr");
    }
    base.plusValidate();
    refuseIfStatic("geAddr#");
    requireCompatible(base, "geAddr#");
    return Long.compareUnsigned(wordBits(), base.wordBitsAt(base.effToken(plusDelta))) >= 0;
  }

  /**
   * Fused {@code plusAddr#} on this side then {@code minusAddr#}: {@code
   * this.plus(plusDelta).minus(other)} without the transient. Mirrors {@link
   * #minus(Addr)} with this side's effective token, including the
   * external-borrow word path.
   */
  public long minusPlus(Addr other, long plusDelta) {
    refuseIfStatic("minusAddr#");
    plusValidate();
    long base = effToken(plusDelta);
    if (other == null) {
      throw coldNullAddr("minusAddr#");
    }
    if (other.profile() == Profile.STATIC) {
      throw coldStaticRegion("minusAddr#");
    }
    Long vsNull = pureNullDifference(owner, base, other.owner, other.token);
    if (vsNull != null) {
      return vsNull;
    }
    if (this.profile() != other.profile()) {
      throw coldCrossProfile("minusAddr#", this.profile(), other.profile());
    }
    if (profile() == Profile.NATIVE
        && owner != other.owner
        && Boolean.getBoolean("ghcjvm.allowUserFfi")
        && owner instanceof NativeSegment seg1
        && other.owner instanceof NativeSegment seg2
        && !seg1.isClosed()
        && !seg2.isClosed()) {
      Long borrowed = minusBorrowResult(seg1, seg2, wordBitsAt(base), other.wordBits());
      if (borrowed != null) {
        return borrowed;
      }
    }
    requireCompatible(other, "minusAddr#");
    if (profile() == Profile.NATIVE) {
      // B3-BULK: same validated owner, same base — bit-identical token
      // difference without two address re-resolutions (see minus(Addr)).
      return base - other.token;
    }
    return base - other.token;
  }

  /**
   * Fused {@code plusAddr#} on the other side then {@code minusAddr#}:
   * {@code this.minus(base.plus(plusDelta))} without the transient.
   */
  public long minusByPlus(Addr base, long plusDelta) {
    if (base == null) {
      throw new IllegalStateException("REFUSED: minusAddr# with null Addr");
    }
    base.plusValidate();
    long bEff = base.effToken(plusDelta);
    refuseIfStatic("minusAddr#");
    if (base.profile() == Profile.STATIC) {
      throw coldStaticRegion("minusAddr#");
    }
    Long vsNull = pureNullDifference(owner, token, base.owner, bEff);
    if (vsNull != null) {
      return vsNull;
    }
    if (this.profile() != base.profile()) {
      throw coldCrossProfile("minusAddr#", this.profile(), base.profile());
    }
    if (profile() == Profile.NATIVE
        && owner != base.owner
        && Boolean.getBoolean("ghcjvm.allowUserFfi")
        && owner instanceof NativeSegment seg1
        && base.owner instanceof NativeSegment seg2
        && !seg1.isClosed()
        && !seg2.isClosed()) {
      Long borrowed = minusBorrowResult(seg1, seg2, wordBits(), base.wordBitsAt(bEff));
      if (borrowed != null) {
        return borrowed;
      }
    }
    requireCompatible(base, "minusAddr#");
    if (profile() == Profile.NATIVE) {
      // B3-BULK: same validated owner, same base — bit-identical token
      // difference without two address re-resolutions (see minus(Addr)).
      return token - bEff;
    }
    return token - bEff;
  }

  /**
   * Carrier-aware fused {@code eqAddr#} with the left operand plus-bound:
   * {@code eqPlusCarrier(base, delta, other)} answers {@code
   * eqCarrier(base.plus(delta), other)}. Unfused evaluation order runs the
   * plus half first, so the plus-side operand validates before the
   * comparison half: a non-address base refuses like {@code plusAddr#}
   * (never a silent identity), a closed native owner, a managed base
   * without an opaque anchor, or an unknown owner refuses before the
   * other carrier is even examined, and only then does a null {@code other}
   * refuse like {@code eqAddr#}. Mixed carriers answer false exactly like
   * {@link #eqCarrier}.
   *
   * <p>The numerical comparison in {@link #eqCarrier}
   * applies at the exact effective offset {@code base.token + delta}
   * (wrapping, exactly as {@link #plus} and {@link #effToken} compute
   * it): an inert base plus-bound compares numerically with an
   * owner-null pure {@code other} at that effective token, and vice
   * versa, signed bounds included. Every other profile pair keeps the
   * strict {@link #eqPlus} semantics; no provenance is granted.
   */
  public static boolean eqPlusCarrier(Object base, long plusDelta, Object other) {
    if (!(base instanceof Addr a)) {
      throw new IllegalStateException("REFUSED: plusAddr# on a non-address carrier");
    }
    a.plusValidate();
    long eff = a.effToken(plusDelta);
    if (other == null) {
      throw new IllegalStateException("REFUSED: eqAddr# with null carrier");
    }
    if (other instanceof Addr b) {
      if (pureFamilyOwner(a.owner) && pureFamilyOwner(b.owner)) {
        return eff == b.token;
      }
      return a.eqPlus(b, plusDelta);
    }
    return false;
  }

  /**
   * Fused {@code minusAddr#} with the left operand plus-bound. The
   * {@code Addr}/{@code Addr} fast path avoids the transient; exotic
   * carriers fall back to materializing one transient (identical semantics
   * via {@link #minusCarrier}).
   */
  public static long minusPlusCarrier(Object base, long plusDelta, Object other) {
    if (base instanceof Addr a && other instanceof Addr b) {
      return a.minusPlus(b, plusDelta);
    }
    if (!(base instanceof Addr ab)) {
      throw new IllegalStateException("REFUSED: minusAddr# on a non-address carrier");
    }
    return minusCarrier(ab.plus(plusDelta), other);
  }

  /**
   * Fused {@code minusAddr#} with the right operand plus-bound, with the
   * same transient fallback for exotic carriers.
   */
  public static long minusByPlusCarrier(Object left, Object base, long plusDelta) {
    if (left instanceof Addr a && base instanceof Addr b) {
      return a.minusByPlus(b, plusDelta);
    }
    if (!(base instanceof Addr ab)) {
      throw new IllegalStateException("REFUSED: minusAddr# on a non-address carrier");
    }
    return minusCarrier(left, ab.plus(plusDelta));
  }

  /**
   * Wave 10-4 P4: zero-allocation strict validation of
   * {@code case plusAddr#(base, delta)}. Exactly the refusal half of {@link
   * #plus(long)} — non-address carriers refuse, managed addresses without
   * an opaque anchor refuse, and closed native owners refuse — without
   * allocating the transient wrapper. Codegen emits this at the case site
   * so unused or conditionally used binders refuse identically to unfused
   * {@code plusAddr#} instead of skipping validation.
   */
  public static void validatePlusCarrier(Object base, long plusDelta) {
    if (!(base instanceof Addr a)) {
      throw new IllegalStateException("REFUSED: plusAddr# on a non-address carrier");
    }
    a.plusValidate();
    a.effToken(plusDelta);
  }

  // ---------------------------------------------------------- W13-3 2-lane
  // (Object owner, long offset) unboxed Addr# ABI. Every method below is the
  // zero-alloc static counterpart of the instance lane with the identical
  // refusal diagnostics, Anchor opacity (INV-HEAP-005: owner is Addr.Anchor,
  // never the raw referent), and WeakTrace non-root rules (ADR 0019). The
  // instance methods above remain the boxing adapters; codegen and the
  // AddrAbiLowering helpers call these directly so Addr# arguments and
  // results travel as (owner, offset) without allocating new Addr wrappers.
  // Owner bijection: null/InertWords <-> PURE, NativeSegment <-> NATIVE,
  // byte[] <-> STATIC, Anchor <-> MANAGED (see profileOf).

  private static void refuseIfStaticOwner(Object owner, String op) {
    if (profileOf(owner) == Profile.STATIC) {
      throw coldStaticRegion(op);
    }
  }

  private static void requireOwner(Object owner, Profile want) {
    Profile have = profileOf(owner);
    if (have != want) {
      throw coldWrongProfile(have, want);
    }
  }

  private static void requireOpenOwnerStatic(Object owner) {
    // W20-5 single-capability fast path (message-neutral: only open
    // segments take it; everything else refuses below identically).
    if (RtsSwitchPoints.isSingleCapability()
        && owner instanceof NativeSegment segFast
        && !segFast.closedPlain()) {
      return;
    }
    if (!(owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException("REFUSED: native Addr owner closed or missing");
    }
  }

  private static NativeSegment openNativeStatic(Object owner, String op) {
    // W20-5 single-capability fast path (message-neutral: non-segment
    // owners still take the legacy path with its op-specific diagnostic).
    if (RtsSwitchPoints.isSingleCapability()
        && owner instanceof NativeSegment segFast
        && !segFast.closedPlain()) {
      return segFast;
    }
    refuseIfStaticOwner(owner, op);
    requireOwner(owner, Profile.NATIVE);
    if (!(owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException("REFUSED: native Addr owner closed or missing");
    }
    return seg;
  }

  private static void plusValidateStatic(Object owner) {
    if (profileOf(owner) == Profile.MANAGED && !(owner instanceof Anchor)) {
      throw new IllegalStateException("REFUSED: plusAddr# on a MANAGED Addr without an opaque anchor");
    }
    if (profileOf(owner) == Profile.NATIVE) {
      requireOpenOwnerStatic(owner);
    }
  }

  private static long wordBitsStatic(Object owner, long token) {
    refuseIfStaticOwner(owner, "wordBits");
    if (owner instanceof InertWords) {
      throw coldInertWord("wordBits");
    }
    if (profileOf(owner) == Profile.MANAGED) {
      throw new IllegalStateException(
          "REFUSED: wordBits on a MANAGED Addr (identity only, no machine word)");
    }
    if (profileOf(owner) == Profile.NATIVE) {
      requireOpenOwnerStatic(owner);
      return ((NativeSegment) owner).baseAddress() + token;
    }
    return token;
  }

  private static long byteAddressStatic(long base, long offset) {
    try {
      return Math.addExact(base, offset);
    } catch (ArithmeticException e) {
      throw new IndexOutOfBoundsException("addr+offset overflow");
    }
  }

  private static long elementAddressStatic(long base, long index, long width) {
    long scaled;
    try {
      scaled = Math.multiplyExact(index, width);
    } catch (ArithmeticException e) {
      throw coldIndexWidthOverflow(index, width);
    }
    return byteAddressStatic(base, scaled);
  }

  private static void requireCompatibleStatic(Object o1, long t1, Object o2, long t2, String op) {
    Profile p1 = profileOf(o1);
    Profile p2 = profileOf(o2);
    if (p1 != p2) {
      throw coldCrossProfile(op, p1, p2);
    }
    if (o1 instanceof InertWords || o2 instanceof InertWords) {
      throw coldInertWord(op);
    }
    if (p1 == Profile.NATIVE) {
      requireOpenOwnerStatic(o1);
      if (o1 != o2) {
        throw coldDistinctOwner(op);
      }
      if (!(o2 instanceof NativeSegment seg2) || seg2.isClosed()) {
        // Matches the instance path: the other owner must also be open;
        // requireCompatible on lanes reports the same distinct-owner refusal
        // when identities differ, and the closed check fires via wordBits.
        throw coldDistinctOwner(op);
      }
    }
    if (p1 == Profile.MANAGED) {
      if (!(o1 instanceof Anchor anchor) || !(o2 instanceof Anchor otherAnchor)) {
        throw coldManagedAnchor(op);
      }
      if (anchor.referent != otherAnchor.referent) {
        throw coldManagedIdentity(op);
      }
    }
  }

  private static void refuseIfLiftedIntersectStatic(Object owner, String op, long at, long width) {
    if (width <= 0
        || profileOf(owner) != Profile.NATIVE
        || !(owner instanceof NativeSegment seg)) {
      return;
    }
    if (!seg.hasLiftedCells()) {
      return;
    }
    NativeSegment.StablePtrCellTable t = seg.liftedCells();
    if (t == null || t.cells().isEmpty()) {
      return;
    }
    for (long cell : t.cells().keySet()) {
      if (at < cell + 8 && cell < at + width) {
        throw coldLiftedRange(op, cell);
      }
    }
  }

  /** 2-lane {@code plusAddr#}: validates like {@link #plus(long)}, returns the new offset (owner unchanged). */
  public static long plusAddr(Object owner, long token, long bytes) {
    plusValidateStatic(owner);
    if (profileOf(owner) == Profile.MANAGED && !(owner instanceof Anchor)) {
      throw new IllegalStateException("REFUSED: plusAddr# on a MANAGED Addr without an opaque anchor");
    }
    return token + bytes;
  }

  /** 2-lane {@code minusAddr#} with identical diagnostics to {@link #minus(Addr)}. */
  public static long minusAddr(Object o1, long t1, Object o2, long t2) {
    Long vsNull = pureNullDifference(o1, t1, o2, t2);
    if (vsNull != null) {
      return vsNull;
    }
    refuseIfStaticOwner(o1, "minusAddr#");
    if (profileOf(o2) == Profile.STATIC) {
      throw coldStaticRegion("minusAddr#");
    }
    Profile p1 = profileOf(o1);
    Profile p2 = profileOf(o2);
    if (p1 != p2) {
      throw coldCrossProfile("minusAddr#", p1, p2);
    }
    if (p1 == Profile.NATIVE
        && o1 != o2
        && Boolean.getBoolean("ghcjvm.allowUserFfi")
        && o1 instanceof NativeSegment seg1
        && o2 instanceof NativeSegment seg2
        && !seg1.isClosed()
        && !seg2.isClosed()) {
      Long borrowed = minusBorrowResult(seg1, seg2, wordBitsStatic(o1, t1), wordBitsStatic(o2, t2));
      if (borrowed != null) {
        return borrowed;
      }
    }
    requireCompatibleStatic(o1, t1, o2, t2, "minusAddr#");
    if (p1 == Profile.NATIVE) {
      // B3-BULK: requireCompatibleStatic just validated both lanes open on
      // the same owner, hence the same absolute base: the word difference
      // is bit-identical to the lane difference (see minus(Addr)).
      return t1 - t2;
    }
    return t1 - t2;
  }

  /** 2-lane {@code eqAddr#} with identical semantics to {@link #eq(Addr)}. */
  public static boolean eqAddr(Object o1, long t1, Object o2, long t2) {
    Profile p1 = profileOf(o1);
    Profile p2 = profileOf(o2);
    if (p1 != p2) {
      return false;
    }
    if ((o1 instanceof InertWords) != (o2 instanceof InertWords)) {
      return false;
    }
    if (o1 instanceof InertWords) {
      return t1 == t2;
    }
    if (p1 == Profile.MANAGED) {
      if (!(o1 instanceof Anchor anchor) || !(o2 instanceof Anchor otherAnchor)) {
        throw new IllegalStateException("REFUSED: eqAddr# on a MANAGED Addr without an opaque anchor");
      }
      return anchor.referent == otherAnchor.referent && t1 == t2;
    }
    if (p1 == Profile.STATIC) {
      return o1 == o2 && t1 == t2;
    }
    if (p1 == Profile.NATIVE) {
      requireOpenOwnerStatic(o1);
      if (!(o2 instanceof NativeSegment oseg) || oseg.isClosed()) {
        throw new IllegalStateException("REFUSED: eqAddr# other owner closed or missing");
      }
      return wordBitsStatic(o1, t1) == wordBitsStatic(o2, t2);
    }
    return t1 == t2;
  }

  /** 2-lane {@code ltAddr#} (unsigned). */
  public static boolean ltAddr(Object o1, long t1, Object o2, long t2) {
    refuseIfStaticOwner(o1, "ltAddr#");
    requireCompatibleStatic(o1, t1, o2, t2, "ltAddr#");
    return Long.compareUnsigned(wordBitsStatic(o1, t1), wordBitsStatic(o2, t2)) < 0;
  }

  /** 2-lane {@code leAddr#} (unsigned). */
  public static boolean leAddr(Object o1, long t1, Object o2, long t2) {
    refuseIfStaticOwner(o1, "leAddr#");
    requireCompatibleStatic(o1, t1, o2, t2, "leAddr#");
    return Long.compareUnsigned(wordBitsStatic(o1, t1), wordBitsStatic(o2, t2)) <= 0;
  }

  /** 2-lane {@code gtAddr#} (unsigned). */
  public static boolean gtAddr(Object o1, long t1, Object o2, long t2) {
    refuseIfStaticOwner(o1, "gtAddr#");
    requireCompatibleStatic(o1, t1, o2, t2, "gtAddr#");
    return Long.compareUnsigned(wordBitsStatic(o1, t1), wordBitsStatic(o2, t2)) > 0;
  }

  /** 2-lane {@code geAddr#} (unsigned). */
  public static boolean geAddr(Object o1, long t1, Object o2, long t2) {
    refuseIfStaticOwner(o1, "geAddr#");
    requireCompatibleStatic(o1, t1, o2, t2, "geAddr#");
    return Long.compareUnsigned(wordBitsStatic(o1, t1), wordBitsStatic(o2, t2)) >= 0;
  }

  /** 2-lane {@code remAddr#} (unsigned). */
  public static long remAddr(Object owner, long token, long modulus) {
    refuseIfStaticOwner(owner, "remAddr#");
    if (modulus == 0L) {
      throw new IllegalStateException("REFUSED: remAddr# by zero");
    }
    if (profileOf(owner) == Profile.NATIVE) {
      requireOpenOwnerStatic(owner);
    }
    return Long.remainderUnsigned(wordBitsStatic(owner, token), modulus);
  }

  /** 2-lane {@code readInt8OffAddr#} (signed byte, STATIC NUL-terminated). */
  public static byte readInt8Off(Object owner, long base, long offset) {
    // W20-5 single-capability fast path: identical refusal and value
    // behavior to the legacy path (openNativeStatic + byteAddressStatic +
    // FFM span check), with one instanceof plus one plain closed read.
    if (owner instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()) {
      long at;
      try {
        at = Math.addExact(base, offset);
      } catch (ArithmeticException e) {
        throw new IndexOutOfBoundsException("addr+offset overflow");
      }
      return isEnvelopePadByte(seg, at) ? (byte) 0 : seg.getByteOpen(at);
    }
    if (profileOf(owner) == Profile.STATIC) {
      long at;
      try {
        at = Math.addExact(base, offset);
      } catch (ArithmeticException e) {
        throw new IndexOutOfBoundsException("static addr+offset overflow");
      }
      byte[] bytes = (byte[]) owner;
      if (at < 0 || at > bytes.length) {
        throw coldOobSpan2(
            "static readInt8OffAddr# offset ", offset, " outside [0,", bytes.length, "]");
      }
      if (at == bytes.length) {
        return (byte) 0;
      }
      return bytes[(int) at];
    }
    NativeSegment seg = openNativeStatic(owner, "readInt8OffAddr#");
    long at = byteAddressStatic(base, offset);
    return isEnvelopePadByte(seg, at) ? (byte) 0 : seg.getByteOpen(at);
  }

  /** 2-lane {@code readWord8OffAddr#} (unsigned byte). */
  public static long readWord8Off(Object owner, long base, long offset) {
    return Byte.toUnsignedLong(readInt8Off(owner, base, offset));
  }

  /**
   * W28G: fused {@code plusAddr#} + {@code readWord8OffAddr#} for the
   * {@code $jvmDirect} emitter: the exact semantics of
   * {@code ((Addr) addrObj).plus(plusBytes)} followed by
   * {@code readInt8Off(offset) & 0xFF}, without allocating the
   * intermediate {@code Addr} wrapper. Validation mirrors {@link
   * #plus(long)} exactly (zero-displacement identity checks, MANAGED
   * anchor, NATIVE open owner, same effective owner in every profile),
   * and the read delegates to {@link #readInt8Off(Object, long, long)},
   * so bounds and refusal behavior are identical edge-for-edge.
   */
  public static long readPlusUint8Off(Object addrObj, long plusBytes, long offset) {
    Addr a = (Addr) addrObj;
    if (plusBytes == 0L) {
      // Identity path validates exactly like plus(0) and allocates
      // nothing (see plus(long)).
      a.plus(0L);
      return Byte.toUnsignedLong(readInt8Off(a.owner, a.token, offset));
    }
    if (a.profile() == Profile.MANAGED && !(a.owner instanceof Anchor)) {
      throw new IllegalStateException(
          "REFUSED: plusAddr# on a MANAGED Addr without an opaque anchor");
    }
    if (a.profile() == Profile.NATIVE) {
      a.requireOpenOwner();
    }
    long base = a.token + plusBytes;
    return Byte.toUnsignedLong(readInt8Off(a.owner, base, offset));
  }

  /** 2-lane immutable {@code indexInt8OffAddr#} (same STATIC/NUL rule as {@link #readInt8Off(Object,long,long)}). */
  public static byte indexInt8OffAddr(Object owner, long base, long offset) {
    return readInt8Off(owner, base, offset);
  }

  /** 2-lane {@code indexCharOffAddr#}. See Note [Indexing a guest CString span]. */
  public static char indexCharOffAddr(Object owner, long base, long offset) {
    return readCharOff(owner, base, offset);
  }

  /** 2-lane {@code readCharOffAddr#} body shared with {@link #indexCharOffAddr}. */
  public static char readCharOff(Object owner, long base, long offset) {
    if (profileOf(owner) == Profile.STATIC && owner instanceof byte[] bytes) {
      long i;
      try {
        i = Math.addExact(base, offset);
      } catch (ArithmeticException overflow) {
        throw new IllegalStateException("REFUSED: indexCharOffAddr# address overflow");
      }
      if (i < 0 || i > bytes.length) {
        throw coldRefusedSpan2("REFUSED: indexCharOffAddr# at ", i,
            " over a static literal of ", bytes.length, " bytes");
      }
      if (i == bytes.length) {
        return '\0';
      }
      return (char) (bytes[(int) i] & 0xff);
    }
    if (profileOf(owner) == Profile.NATIVE && owner instanceof NativeSegment seg) {
      return indexNativeChar(seg, base, offset);
    }
    throw coldProfileMsg("REFUSED: indexCharOffAddr# on a ", profileOf(owner),
        " Addr (STATIC literal or read-only NATIVE only)");
  }

  /** 2-lane {@code readWideCharOffAddr#} (index in 4-byte words). */
  public static long readWideCharOff(Object owner, long base, long index) {
    // B3-BULK single-capability fast path (same range-guard contract as
    // the instance lane; legacy sequence below is unchanged).
    if (owner instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && (base | index) >= 0L && index <= (1L << 59) && base <= (1L << 61)) {
      return seg.getIntOpen(base + (index << 2)) & 0xffffffffL;
    }
    NativeSegment seg = openNativeStatic(owner, "readWideCharOffAddr#");
    long byteOff;
    try {
      byteOff = Math.multiplyExact(index, 4L);
    } catch (ArithmeticException e) {
      throw coldIndexWidthOverflow(index, 4);
    }
    long at;
    try {
      at = Math.addExact(base, byteOff);
    } catch (ArithmeticException e) {
      throw new IndexOutOfBoundsException("addr+offset overflow");
    }
    return seg.getIntOpen(at) & 0xffffffffL;
  }

  /** 2-lane {@code readInt16OffAddr#} (element index, width 2). */
  public static long readInt16Off(Object owner, long base, long index) {
    // B3-BULK single-capability fast path (same range-guard contract as
    // the instance lane; legacy sequence below is unchanged).
    if (owner instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && (base | index) >= 0L && index <= (1L << 59) && base <= (1L << 61)) {
      return seg.getShortOpen(base + (index << 1));
    }
    NativeSegment seg = openNativeStatic(owner, "readInt16OffAddr#");
    return seg.getShortOpen(elementAddressStatic(base, index, 2));
  }

  /** 2-lane 16-bit load at a raw byte offset. */
  public static long readInt16OffAt(Object owner, long base, long offset) {
    // B3-BULK single-capability fast path: one open-owner guard;
    // byteAddressStatic keeps the exact overflow diagnostic.
    if (owner instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()) {
      return seg.getShortOpen(byteAddressStatic(base, offset));
    }
    NativeSegment seg = openNativeStatic(owner, "readInt16OffAddr#");
    return seg.getShortOpen(byteAddressStatic(base, offset));
  }

  /** 2-lane signed 32-bit load at a raw byte offset. */
  public static long readInt32Off(Object owner, long base, long offset) {
    // B3-BULK single-capability fast path: one open-owner guard;
    // byteAddressStatic keeps the exact overflow diagnostic.
    if (owner instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()) {
      return seg.getIntOpen(byteAddressStatic(base, offset));
    }
    NativeSegment seg = openNativeStatic(owner, "readInt32OffAddr#");
    return seg.getIntOpen(byteAddressStatic(base, offset));
  }

  /** 2-lane 32-bit load alias for {@code readInt32OffAddr#} byte-offset form. */
  public static long readInt32OffAt(Object owner, long base, long offset) {
    return readInt32Off(owner, base, offset);
  }

  /** 2-lane {@code readInt64OffAddr#} (element index, width 8). */
  public static long readInt64Off(Object owner, long base, long index) {
    NativeSegment seg = openNativeStatic(owner, "readInt64OffAddr#");
    return seg.getLongOpen(elementAddressStatic(base, index, 8));
  }

  /** 2-lane 64-bit load at a raw byte offset. */
  public static long readInt64OffAt(Object owner, long base, long offset) {
    // B3-BULK single-capability fast path: one open-owner guard;
    // byteAddressStatic keeps the exact overflow diagnostic.
    if (owner instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()) {
      return seg.getLongOpen(byteAddressStatic(base, offset));
    }
    NativeSegment seg = openNativeStatic(owner, "readInt64OffAddr#");
    return seg.getLongOpen(byteAddressStatic(base, offset));
  }

  /** 2-lane {@code writeInt8OffAddr#}. */
  public static void writeInt8Off(Object owner, long base, long offset, byte v) {
    // W20-5 single-capability fast path: identical behavior to the legacy
    // path; the lifted-cell scan is skipped only when no table was ever
    // installed on this owner.
    if (owner instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && !seg.liftedEverPlain()) {
      long at;
      try {
        at = Math.addExact(base, offset);
      } catch (ArithmeticException e) {
        throw new IndexOutOfBoundsException("addr+offset overflow");
      }
      seg.setByteOpen(at, v);
      return;
    }
    NativeSegment seg = openNativeStatic(owner, "writeInt8OffAddr#");
    long at = byteAddressStatic(base, offset);
    refuseLiftedOn(seg, "writeInt8OffAddr#", at, 1);
    seg.setByteOpen(at, v);
  }

  /** 2-lane 16-bit element store. */
  public static void writeInt16Off(Object owner, long base, long index, long value) {
    // B3-BULK single-capability fast path: one open-owner guard and no
    // lifted-cell scan (monotonic never-installed flag; same contract as
    // the 2-lane writeInt64Off fast path). Legacy sequence below is unchanged.
    if (owner instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && !seg.liftedEverPlain()
        && (base | index) >= 0L && index <= (1L << 59) && base <= (1L << 61)) {
      seg.setShortOpen(base + (index << 1), (short) value);
      return;
    }
    NativeSegment seg = openNativeStatic(owner, "writeInt16OffAddr#");
    long at = elementAddressStatic(base, index, 2);
    refuseLiftedOn(seg, "writeInt16OffAddr#", at, 2);
    seg.setShortOpen(at, (short) value);
  }

  /** 2-lane 16-bit store at a raw byte offset. */
  public static void writeInt16OffAt(Object owner, long base, long offset, long value) {
    // B3-BULK single-capability fast path: one open-owner guard and no
    // lifted-cell scan (monotonic never-installed flag; same contract as
    // the 2-lane writeInt32Off fast path). Legacy sequence below is unchanged.
    if (owner instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && !seg.liftedEverPlain()) {
      seg.setShortOpen(byteAddressStatic(base, offset), (short) value);
      return;
    }
    NativeSegment seg = openNativeStatic(owner, "writeInt16OffAddr#");
    long at = byteAddressStatic(base, offset);
    refuseLiftedOn(seg, "writeInt16OffAddr#", at, 2);
    seg.setShortOpen(at, (short) value);
  }

  /** 2-lane 32-bit store at a raw byte offset. */
  public static void writeInt32Off(Object owner, long base, long offset, long value) {
    // W34AV single-capability fast path: one open-owner guard and no
    // lifted-cell scan (monotonic never-installed flag; same contract as the
    // writeInt64Off fast path). Legacy sequence below is unchanged.
    if (owner instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && !seg.liftedEverPlain()) {
      seg.setIntOpen(byteAddressStatic(base, offset), (int) value);
      return;
    }
    NativeSegment legacySeg = openNativeStatic(owner, "writeInt32OffAddr#");
    long at = byteAddressStatic(base, offset);
    refuseLiftedOn(legacySeg, "writeInt32OffAddr#", at, 4);
    legacySeg.setIntOpen(at, (int) value);
  }

  /** 2-lane 32-bit store alias for {@code writeInt32OffAddr#} byte-offset form. */
  public static void writeInt32OffAt(Object owner, long base, long offset, long value) {
    writeInt32Off(owner, base, offset, value);
  }

  /** 2-lane 64-bit element store. */
  public static void writeInt64Off(Object owner, long base, long index, long value) {
    // W34AV single-capability fast path: one open-owner guard and no
    // lifted-cell scan (monotonic never-installed flag; same contract as the
    // writeInt64Off fast path). The range guard admits exactly the arithmetic
    // elementAddressStatic would accept; legacy sequence below is unchanged.
    if (owner instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && !seg.liftedEverPlain()
        && (base | index) >= 0L && index <= (1L << 59) && base <= (1L << 61)) {
      seg.setLongOpen(base + (index << 3), value);
      return;
    }
    NativeSegment legacySeg = openNativeStatic(owner, "writeInt64OffAddr#");
    long at = elementAddressStatic(base, index, 8);
    refuseLiftedOn(legacySeg, "writeInt64OffAddr#", at, 8);
    legacySeg.setLongOpen(at, value);
  }

  /** 2-lane 64-bit store at a raw byte offset. */
  public static void writeInt64OffAt(Object owner, long base, long offset, long value) {
    // W34AV single-capability fast path: one open-owner guard and no
    // lifted-cell scan (monotonic never-installed flag; same contract as the
    // writeInt64Off fast path). Legacy sequence below is unchanged.
    if (owner instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && !seg.liftedEverPlain()) {
      seg.setLongOpen(byteAddressStatic(base, offset), value);
      return;
    }
    NativeSegment legacySeg = openNativeStatic(owner, "writeInt64OffAddr#");
    long at = byteAddressStatic(base, offset);
    refuseLiftedOn(legacySeg, "writeInt64OffAddr#", at, 8);
    legacySeg.setLongOpen(at, value);
  }

  /** 2-lane {@code writeWideCharOffAddr#} (index in 4-byte words). */
  public static void writeWideCharOff(Object owner, long base, long index, long value) {
    // B3-BULK single-capability fast path: one open-owner guard and no
    // lifted-cell scan (monotonic never-installed flag; same contract as
    // the 2-lane writeInt64Off fast path). Legacy sequence below is unchanged.
    if (owner instanceof NativeSegment seg
        && RtsSwitchPoints.isSingleCapability()
        && !seg.closedPlain()
        && !seg.liftedEverPlain()
        && (base | index) >= 0L && index <= (1L << 59) && base <= (1L << 61)) {
      seg.setIntOpen(base + (index << 2), (int) value);
      return;
    }
    NativeSegment seg = openNativeStatic(owner, "writeWideCharOffAddr#");
    long byteOff;
    try {
      byteOff = Math.multiplyExact(index, 4L);
    } catch (ArithmeticException e) {
      throw coldIndexWidthOverflow(index, 4);
    }
    long at;
    try {
      at = Math.addExact(base, byteOff);
    } catch (ArithmeticException e) {
      throw new IndexOutOfBoundsException("addr+offset overflow");
    }
    refuseLiftedOn(seg, "writeWideCharOffAddr#", at, 4);
    seg.setIntOpen(at, (int) value);
  }

  /**
   * 2-lane byte-offset {@code readAddrOffAddr#} at absolute offset {@code at}:
   * returns the boxed target (null word returns the zero-alloc
   * {@link #nullAddr()} singleton). Identical span, lifted-cell,
   * publication, and refusal contract to {@link #readAddrOff(long)}.
   */
  public static Addr readAddrOffAt(Object owner, long at) {
    if (profileOf(owner) == Profile.STATIC) {
      throw coldStaticRegion("readAddrOffAddr#");
    }
    requireOwner(owner, Profile.NATIVE);
    requireOpenOwnerStatic(owner);
    NativeSegment src = (NativeSegment) owner;
    long size = src.byteSize();
    if (at < 0 || at > size - 8) {
      throw coldOobAt("readAddrOffAddr# cell out of span: ", at);
    }
    refuseLiftedCellAt(src, "REFUSED: readAddrOffAddr# intersecting a lifted StablePtr cell at ", at);
    boolean hasTable = src.hasPointerCells();
    NativeSegment.PointerCellTable table = hasTable ? src.pointerCells() : null;
    long bits = src.getLongOpen(at);
    if (bits == 0L) {
      return nullAddr();
    }
    return resolvePointerTarget(src, table, bits, at);
  }

  /** 2-lane element-indexed {@code readAddrOffAddr#}. */
  public static Addr readAddrOff(Object owner, long base, long index) {
    refuseIfStaticOwner(owner, "readAddrOffAddr#");
    requireOwner(owner, Profile.NATIVE);
    requireOpenOwnerStatic(owner);
    long scaled;
    try {
      scaled = Math.multiplyExact(index, 8L);
    } catch (ArithmeticException e) {
      throw coldIndexWidthOverflow(index, 8);
    }
    long at;
    try {
      at = Math.addExact(base, scaled);
    } catch (ArithmeticException e) {
      throw new IndexOutOfBoundsException("addr+offset overflow");
    }
    return readAddrOffAt(owner, at);
  }

  /** 2-lane byte-offset {@code readAddrOffAddr#} from a base plus a byte offset. */
  public static Addr readAddrOffByteOffset(Object owner, long base, long byteOffset) {
    refuseIfStaticOwner(owner, "readAddrOffAddr#");
    requireOwner(owner, Profile.NATIVE);
    requireOpenOwnerStatic(owner);
    long at;
    try {
      at = Math.addExact(base, byteOffset);
    } catch (ArithmeticException e) {
      throw new IndexOutOfBoundsException("addr+offset overflow");
    }
    return readAddrOffAt(owner, at);
  }

  /** Opaque referent behind a 2-lane MANAGED owner (INV-HEAP-005: never the raw referent in the lane). */
  static Object anchorReferentOwner(Object owner) {
    if (!(owner instanceof Anchor anchor)) {
      throw new IllegalStateException(
          "REFUSED: anchorReferent requires a MANAGED Addr with an opaque anchor");
    }
    return anchor.referent;
  }

  // ---------------------------------------------------------- W20-5
  // counted-loop validation hoisting and direct fast lanes. A counted
  // guest loop over [baseOff, baseOff + n) with no free/parking/foreign
  // call in its body validates ONCE via validateSpan and then runs every
  // iteration through a fast lane, so HotSpot C2 sees no per-iteration
  // profile dispatch, no volatile liveness/lifted reads, and no repeated
  // exact-add arithmetic. Standalone fast-lane calls without a preceding
  // validateSpan still fail closed (unsigned bounds check plus, for
  // native, the FFM span/scope backstop), but the caller contract is
  // validate-then-run: liveness, writability, and lifted-cell freedom
  // are the span check's job, enforced once.

  /**
   * W20-5 one-shot span validation for a counted loop over
   * {@code [baseOffset, baseOffset + byteLen)} on one owner. Checks, once:
   * A boxed {@code Addr} carrier is unwrapped first (base applies at the
   * box's token offset, like the scalar instance paths):
   * the profile (NATIVE segment or STATIC bytes; PURE/MANAGED/other
   * refuse), NATIVE liveness ({@code !isClosed()}), NATIVE writability for
   * {@code write} (read-only segments refuse), the unsigned span
   * ({@code [baseOffset, baseOffset + byteLen)} inside the extent, with the
   * same end-exact rule the scalar paths enforce, including zero-length
   * end-exact acceptance and past-end/negative/overflowing refusal), and
   * the lifted-cell intersection over the whole span. STATIC writes
   * refuse; STATIC reads admit the NUL-terminator end (a zero-length span
   * at {@code bytes.length} validates, matching the scalar NUL rule).
   *
   * <p>Refusal types match the scalar family: bounds violations throw
   * {@link IndexOutOfBoundsException}, lifecycle/profile/writability
   * violations throw {@link IllegalStateException} with a {@code REFUSED:}
   * diagnostic. Nothing is mutated before a refusal (fail-closed).
   */
  public static void validateSpan(Object owner, long baseOffset, long byteLen, boolean write) {
    if (byteLen < 0) {
      throw coldOobAt("validateSpan negative length ", byteLen);
    }
    if (owner instanceof Addr a) {
      // A boxed carrier (segment Addr, staticBytes, pure, managedAddr):
      // validate the underlying carrier at the box's offset, exactly as
      // the scalar instance paths do. token+base overflow refuses like
      // the span addExact below.
      owner = a.owner;
      try {
        baseOffset = Math.addExact(a.token, baseOffset);
      } catch (ArithmeticException e) {
        throw new IndexOutOfBoundsException("validateSpan addr+base overflow");
      }
    }
    if (owner instanceof NativeSegment seg) {
      if (seg.isClosed()) {
        throw new IllegalStateException("REFUSED: validateSpan over a closed NATIVE carrier");
      }
      if (write && seg.segmentOpen().isReadOnly()) {
        throw new IllegalStateException("REFUSED: validateSpan write over a read-only NATIVE segment");
      }
      long size = seg.byteSize();
      long end;
      try {
        end = Math.addExact(baseOffset, byteLen);
      } catch (ArithmeticException e) {
        throw new IndexOutOfBoundsException("validateSpan addr+len overflow");
      }
      // Unsigned form refuses negative bases, past-end ends, and (via the
      // second comparison) inverted ranges with one branch each.
      if (Long.compareUnsigned(baseOffset, end) > 0
          || Long.compareUnsigned(end, size) > 0) {
        // See Note [W294 Envelope-Pad Byte Read]: a sole 1-byte READ of
        // an envelope-pad byte (fannkuch-redux carry read at offset ==
        // size) validates, so the direct lanes behind this span check
        // read the synthesized zero; every wider/past-pad span refuses.
        if (!write && byteLen == 1 && isEnvelopePadByte(seg, baseOffset)) {
          refuseLiftedOn(seg, "validateSpan", baseOffset, byteLen);
          return;
        }
        throw coldOobSpan3("validateSpan [", baseOffset, ",", end,
            ") over a NATIVE span of ", size, " bytes");
      }
      refuseLiftedOn(seg, "validateSpan", baseOffset, byteLen);
      return;
    }
    if (owner instanceof byte[] bytes) {
      if (write) {
        throw new IllegalStateException("REFUSED: validateSpan write over a static Addr# byte region");
      }
      long end;
      try {
        end = Math.addExact(baseOffset, byteLen);
      } catch (ArithmeticException e) {
        throw new IndexOutOfBoundsException("validateSpan addr+len overflow");
      }
      if (Long.compareUnsigned(baseOffset, end) > 0
          || Long.compareUnsigned(end, bytes.length) > 0) {
        throw coldOobSpan3("validateSpan [", baseOffset, ",", end,
            ") over a static literal of ", bytes.length, " bytes");
      }
      return;
    }
    throw coldProfileMsg("REFUSED: validateSpan on a ", profileOf(owner),
        " Addr (NATIVE segment or STATIC bytes only)");
  }

  /**
   * Single unsigned-bound pre-check shared by the fast lanes: admits
   * exactly {@code [at, at + width)} inside an extent of {@code size}
   * bytes, else throws {@link IndexOutOfBoundsException}. The caller runs
   * this before the direct load/store; the FFM span check behind the
   * load/store stays as the authoritative backstop.
   */
  private static void checkFastSpan(long at, long width, long size, String op) {
    if (width > size || Long.compareUnsigned(at, size - width) > 0) {
      throw coldFastSpan(op, at, width, size);
    }
  }

  /**
   * W20-5 direct 1-byte read at an absolute owner offset. The caller must
   * have validated the span ({@link #validateSpan}); standalone misuse
   * still fails closed via the unsigned bounds check (plus the FFM
   * span/scope backstop on native). STATIC serves the NUL-terminator
   * end exactly like {@link #readInt8Off(Object,long,long)}.
   */
  public static byte fastReadWord8(Object owner, long byteOffset) {
    if (owner instanceof Addr a) {
      owner = a.owner;
      try {
        byteOffset = Math.addExact(a.token, byteOffset);
      } catch (ArithmeticException e) {
        throw new IndexOutOfBoundsException("fastReadWord8 addr+base overflow");
      }
    }
    if (owner instanceof NativeSegment seg) {
      // See Note [W294 Envelope-Pad Byte Read]: the STATIC arm below
      // serves the terminator end; the native pad end reads zero too.
      if (isEnvelopePadByte(seg, byteOffset)) {
        return (byte) 0;
      }
      checkFastSpan(byteOffset, 1, seg.byteSize(), "fastReadWord8");
      return seg.getByteOpen(byteOffset);
    }
    if (owner instanceof byte[] bytes) {
      if (byteOffset == bytes.length) {
        return (byte) 0;
      }
      checkFastSpan(byteOffset, 1, bytes.length, "fastReadWord8");
      return bytes[(int) byteOffset];
    }
    throw new IllegalStateException(
        coldProfileMsg("REFUSED: fastReadWord8 on a ", profileOf(owner), " Addr (NATIVE segment or STATIC bytes only)"));
  }

  /**
   * W20-5 direct 1-byte store at an absolute owner offset. The caller must
   * have validated the span with {@code write=true}; standalone misuse
   * fails closed (bounds, read-only native, and STATIC writes refuse).
   */
  public static void fastWriteWord8(Object owner, long byteOffset, byte v) {
    if (owner instanceof Addr a) {
      owner = a.owner;
      try {
        byteOffset = Math.addExact(a.token, byteOffset);
      } catch (ArithmeticException e) {
        throw new IndexOutOfBoundsException("fastWriteWord8 addr+base overflow");
      }
    }
    if (owner instanceof NativeSegment seg) {
      if (seg.segmentOpen().isReadOnly()) {
        throw new IllegalStateException("REFUSED: fastWriteWord8 over a read-only NATIVE segment");
      }
      checkFastSpan(byteOffset, 1, seg.byteSize(), "fastWriteWord8");
      seg.setByteOpen(byteOffset, v);
      return;
    }
    throw new IllegalStateException(
        coldProfileMsg("REFUSED: fastWriteWord8 on a ", profileOf(owner), " Addr (writable NATIVE segment only)"));
  }

  /**
   * W20-5 direct zero-extended 1-byte read at an absolute owner offset.
   * Same contract as {@link #fastReadWord8}.
   */
  public static long fastReadWord8AsLong(Object owner, long byteOffset) {
    return Byte.toUnsignedLong(fastReadWord8(owner, byteOffset));
  }

  /**
   * W20-5 direct 4-byte little-endian read at an absolute owner offset.
   * Same validation contract as {@link #fastReadWord8}; STATIC stays
   * refused (multi-byte static loads are not served).
   */
  public static long fastReadInt32(Object owner, long byteOffset) {
    if (owner instanceof Addr a) {
      owner = a.owner;
      try {
        byteOffset = Math.addExact(a.token, byteOffset);
      } catch (ArithmeticException e) {
        throw new IndexOutOfBoundsException("fastReadInt32 addr+base overflow");
      }
    }
    if (owner instanceof NativeSegment seg) {
      checkFastSpan(byteOffset, 4, seg.byteSize(), "fastReadInt32");
      return seg.getIntOpen(byteOffset);
    }
    throw new IllegalStateException(
        coldProfileMsg("REFUSED: fastReadInt32 on a ", profileOf(owner), " Addr (NATIVE segment only)"));
  }

  /**
   * W20-5 direct 4-byte little-endian store at an absolute owner offset.
   * Same contract as {@link #fastWriteWord8} for the 4-byte width.
   */
  public static void fastWriteInt32(Object owner, long byteOffset, long value) {
    if (owner instanceof Addr a) {
      owner = a.owner;
      try {
        byteOffset = Math.addExact(a.token, byteOffset);
      } catch (ArithmeticException e) {
        throw new IndexOutOfBoundsException("fastWriteInt32 addr+base overflow");
      }
    }
    if (owner instanceof NativeSegment seg) {
      if (seg.segmentOpen().isReadOnly()) {
        throw new IllegalStateException("REFUSED: fastWriteInt32 over a read-only NATIVE segment");
      }
      checkFastSpan(byteOffset, 4, seg.byteSize(), "fastWriteInt32");
      seg.setIntOpen(byteOffset, (int) value);
      return;
    }
    throw new IllegalStateException(
        coldProfileMsg("REFUSED: fastWriteInt32 on a ", profileOf(owner), " Addr (writable NATIVE segment only)"));
  }

  /**
   * W20-5 direct 8-byte little-endian read at an absolute owner offset.
   * Same validation contract as {@link #fastReadWord8}; STATIC stays
   * refused (multi-byte static loads are not served).
   */
  public static long fastReadInt64(Object owner, long byteOffset) {
    if (owner instanceof Addr a) {
      owner = a.owner;
      try {
        byteOffset = Math.addExact(a.token, byteOffset);
      } catch (ArithmeticException e) {
        throw new IndexOutOfBoundsException("fastReadInt64 addr+base overflow");
      }
    }
    if (owner instanceof NativeSegment seg) {
      checkFastSpan(byteOffset, 8, seg.byteSize(), "fastReadInt64");
      return seg.getLongOpen(byteOffset);
    }
    throw new IllegalStateException(
        coldProfileMsg("REFUSED: fastReadInt64 on a ", profileOf(owner), " Addr (NATIVE segment only)"));
  }

  /**
   * W20-5 direct 8-byte little-endian store at an absolute owner offset.
   * Same contract as {@link #fastWriteWord8} for the 8-byte width.
   */
  public static void fastWriteInt64(Object owner, long byteOffset, long value) {
    if (owner instanceof Addr a) {
      owner = a.owner;
      try {
        byteOffset = Math.addExact(a.token, byteOffset);
      } catch (ArithmeticException e) {
        throw new IndexOutOfBoundsException("fastWriteInt64 addr+base overflow");
      }
    }
    if (owner instanceof NativeSegment seg) {
      if (seg.segmentOpen().isReadOnly()) {
        throw new IllegalStateException("REFUSED: fastWriteInt64 over a read-only NATIVE segment");
      }
      checkFastSpan(byteOffset, 8, seg.byteSize(), "fastWriteInt64");
      seg.setLongOpen(byteOffset, value);
      return;
    }
    throw new IllegalStateException(
        coldProfileMsg("REFUSED: fastWriteInt64 on a ", profileOf(owner), " Addr (writable NATIVE segment only)"));
  }

  /**
   * W31: bulk unsigned-byte checksum over {@code [baseOffset, baseOffset +
   * byteLen)} on one owner. Validate-then-run (W20-5): the whole span is
   * validated once with {@link #validateSpan} (bounds precedence and
   * lifted-cell freedom precede any read, nothing is observed on refusal),
   * then 8-byte words stream through the {@code fastReadInt64} lane into
   * 256-word windows delegated to the dual-mode {@link SimdVectorOps}
   * kernel ({@code STATIC bytes} payloads accumulate through the byte lane
   * instead, which C2 {@code SuperWord} vectorizes directly). Returns the
   * sum of the unsigned byte values.
   */
  public static long sumBytes(Object owner, long baseOffset, int byteLen) {
    if (byteLen < 0) {
      throw coldOobAt("sumBytes len ", byteLen);
    }
    validateSpan(owner, baseOffset, byteLen, false);
    Object abs = absoluteOwner(owner);
    long off = absoluteOffset(owner, baseOffset);
    if (abs instanceof byte[] bytes) {
      return sumStaticBytes(bytes, off, byteLen);
    }
    long total = 0;
    long[] window = new long[256];
    int remaining = byteLen;
    while (remaining >= 8) {
      int chunk = Math.min(remaining & ~7, 2048);
      int words = chunk >>> 3;
      for (int i = 0; i < words; i++) {
        window[i] = fastReadInt64(abs, off);
        off += 8;
      }
      total += SimdVectorOps.sumUnsignedBytes(window, 0, chunk);
      remaining -= chunk;
    }
    while (remaining > 0) {
      total += fastReadWord8AsLong(abs, off);
      off++;
      remaining--;
    }
    return total;
  }

  /**
   * W31: bulk population count over {@code wordCount} 8-byte words from
   * {@code baseOffset}. Same validate-then-run contract as {@link
   * #sumBytes}; {@code STATIC bytes} payloads are refused (multi-byte
   * static loads are not served, matching {@link #fastReadInt64}).
   */
  public static long popCountWords(Object owner, long baseOffset, int wordCount) {
    if (wordCount < 0) {
      throw coldOobAt("popCountWords count ", wordCount);
    }
    long byteLen;
    try {
      byteLen = Math.multiplyExact((long) wordCount, 8L);
    } catch (ArithmeticException e) {
      throw coldOobAt("popCountWords count ", wordCount);
    }
    validateSpan(owner, baseOffset, byteLen, false);
    Object abs = absoluteOwner(owner);
    long off = absoluteOffset(owner, baseOffset);
    long total = 0;
    long[] window = new long[256];
    int remaining = wordCount;
    while (remaining > 0) {
      int chunk = Math.min(remaining, 256);
      for (int i = 0; i < chunk; i++) {
        window[i] = fastReadInt64(abs, off);
        off += 8;
      }
      total += SimdVectorOps.popCountLongs(window, 0, chunk);
      remaining -= chunk;
    }
    return total;
  }

  /**
   * W31: bulk byte search over {@code [baseOffset, baseOffset + byteLen)}:
   * offset of the first {@code needle} byte relative to {@code baseOffset},
   * or {@code -1}. Same validate-then-run contract as {@link #sumBytes}.
   */
  public static int indexOfByte(Object owner, long baseOffset, int byteLen, byte needle) {
    if (byteLen < 0) {
      throw coldOobAt("indexOfByte len ", byteLen);
    }
    validateSpan(owner, baseOffset, byteLen, false);
    Object abs = absoluteOwner(owner);
    long off = absoluteOffset(owner, baseOffset);
    if (abs instanceof byte[] bytes) {
      return scanStaticBytes(bytes, off, byteLen, needle);
    }
    long[] window = new long[256];
    int consumed = 0;
    int remaining = byteLen;
    while (remaining >= 8) {
      int chunk = Math.min(remaining & ~7, 2048);
      int words = chunk >>> 3;
      for (int i = 0; i < words; i++) {
        window[i] = fastReadInt64(abs, off + ((long) i * 8L));
      }
      int hit = SimdVectorOps.indexOfByte(window, 0, chunk, needle);
      if (hit >= 0) {
        return consumed + hit;
      }
      off += chunk;
      consumed += chunk;
      remaining -= chunk;
    }
    for (int k = 0; k < remaining; k++) {
      if (fastReadWord8(abs, off + k) == needle) {
        return consumed + k;
      }
    }
    return -1;
  }

  /**
   * W31: lane-wise bulk {@code dst[i] ^= src[i]} over {@code wordCount}
   * 8-byte words. Both spans are validated once ({@code write=true} on the
   * destination, {@code false} on the source); words stream through the
   * 8-byte fast lanes in 256-word windows delegated to the dual-mode
   * {@link SimdVectorOps} kernel. S2-3: when both spans live on the same
   * owner and overlap partially, the update runs word-by-word in index
   * order (a windowed read-compute-write would observe its own writes and
   * diverge from scalar order); disjoint and identical spans keep the
   * windowed path.
   */
  public static void xorWords(Object dstOwner, long dstBase, Object srcOwner, long srcBase,
      int wordCount) {
    if (wordCount < 0) {
      throw coldOobAt("xorWords count ", wordCount);
    }
    long byteLen;
    try {
      byteLen = Math.multiplyExact((long) wordCount, 8L);
    } catch (ArithmeticException e) {
      throw coldOobAt("xorWords count ", wordCount);
    }
    validateSpan(dstOwner, dstBase, byteLen, true);
    validateSpan(srcOwner, srcBase, byteLen, false);
    Object dstAbs = absoluteOwner(dstOwner);
    long dstOff = absoluteOffset(dstOwner, dstBase);
    Object srcAbs = absoluteOwner(srcOwner);
    long srcOff = absoluteOffset(srcOwner, srcBase);
    if (dstAbs == srcAbs && dstOff != srcOff
        && dstOff < srcOff + byteLen && srcOff < dstOff + byteLen) {
      // Partial same-owner overlap: ordered scalar lane updates.
      xorOverlapWords(dstAbs, dstOff, srcAbs, srcOff, wordCount);
      return;
    }
    long[] dw = new long[256];
    long[] sw = new long[256];
    int remaining = wordCount;
    while (remaining > 0) {
      int chunk = Math.min(remaining, 256);
      for (int i = 0; i < chunk; i++) {
        dw[i] = fastReadInt64(dstAbs, dstOff + ((long) i * 8L));
        sw[i] = fastReadInt64(srcAbs, srcOff + ((long) i * 8L));
      }
      SimdVectorOps.xorLongs(dw, 0, dw, 0, sw, 0, chunk);
      for (int i = 0; i < chunk; i++) {
        fastWriteInt64(dstAbs, dstOff + ((long) i * 8L), dw[i]);
      }
      dstOff += (long) chunk * 8L;
      srcOff += (long) chunk * 8L;
      remaining -= chunk;
    }
  }

  /** W31: unwrap a boxed {@code Addr} carrier to its absolute owner. */
  private static Object absoluteOwner(Object owner) {
    if (owner instanceof Addr a) {
      return a.owner;
    }
    return owner;
  }

  /** W31: resolve a span base through a boxed {@code Addr} carrier token. */
  private static long absoluteOffset(Object owner, long baseOffset) {
    if (owner instanceof Addr a) {
      try {
        return Math.addExact(a.token, baseOffset);
      } catch (ArithmeticException e) {
        throw new IndexOutOfBoundsException("bulk addr+base overflow");
      }
    }
    return baseOffset;
  }

  /** W31: unsigned-byte sum over a {@code STATIC bytes} payload slice. */
  private static long sumStaticBytes(byte[] bytes, long baseOffset, int byteLen) {
    long end;
    try {
      end = Math.addExact(baseOffset, (long) byteLen);
    } catch (ArithmeticException e) {
      throw new IndexOutOfBoundsException("sumStaticBytes range overflow");
    }
    // Backstop re-check (validateSpan already admitted this exact span).
    if (baseOffset < 0 || end > (long) bytes.length) {
      throw coldOobSpan3("sumStaticBytes [", baseOffset, ", ", end, ") of ", bytes.length, "");
    }
    long total = 0;
    int off = (int) baseOffset;
    int i = 0;
    int stop4 = byteLen & ~3;
    long a0 = 0;
    long a1 = 0;
    long a2 = 0;
    long a3 = 0;
    for (; i < stop4; i += 4) {
      a0 += bytes[off + i] & 0xFFL;
      a1 += bytes[off + i + 1] & 0xFFL;
      a2 += bytes[off + i + 2] & 0xFFL;
      a3 += bytes[off + i + 3] & 0xFFL;
    }
    total = a0 + a1 + a2 + a3;
    for (; i < byteLen; i++) {
      total += bytes[off + i] & 0xFFL;
    }
    return total;
  }

  /** W31: byte search over a {@code STATIC bytes} payload slice. */
  private static int scanStaticBytes(byte[] bytes, long baseOffset, int byteLen, byte needle) {
    long end;
    try {
      end = Math.addExact(baseOffset, (long) byteLen);
    } catch (ArithmeticException e) {
      throw new IndexOutOfBoundsException("scanStaticBytes range overflow");
    }
    if (baseOffset < 0 || end > (long) bytes.length) {
      throw coldOobSpan3("scanStaticBytes [", baseOffset, ", ", end, ") of ", bytes.length, "");
    }
    int off = (int) baseOffset;
    for (int k = 0; k < byteLen; k++) {
      if (bytes[off + k] == needle) {
        return k;
      }
    }
    return -1;
  }

  /**
   * W20-5 lane-level {@code plusAddr#} carrier validation: the exact
   * anchor-shape and open-owner checks of {@link #plus(long)} for a
   * caller that tracks {@code (owner, offset)} lanes instead of a boxed
   * {@code Addr}. The offset arithmetic itself stays wrapping (matching
   * {@code plusAddr#}); overflow is refused exactly once at use, same as
   * the unfused composition.
   */
  public static void validatePlusLane(Object owner) {
    if (owner instanceof Addr a) {
      owner = a.owner;
    }
    if (profileOf(owner) == Profile.MANAGED && !(owner instanceof Anchor)) {
      throw new IllegalStateException("REFUSED: plusAddr# on a MANAGED Addr without an opaque anchor");
    }
    if (profileOf(owner) == Profile.NATIVE) {
      requireOpenOwnerStatic(owner);
    }
  }

}
