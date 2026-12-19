// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.nio.charset.StandardCharsets;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * Focused pins for the first faithful {@code unpackClosure#} slice ({@link
 * UnpackClosureOps}) bound to the REAL Goal 0028 heap seam: the {@code P
 * Int# Word# Double#} positive leg (exact bytes including a negative
 * {@code Int#} and a payload {@code NaN}, length 32, empty frozen array,
 * struct bytes {@code ptrs=0/nptrs=3/type=7 (CONSTR_NOCAF)/tag=0}, key at
 * {@code struct + 16}, header ordinal stable across two unpacks),
 * single-field ({@code CONSTR_0_1}) and two-field ({@code CONSTR_0_2})
 * legs, distinct-constructor ordinal distinctness, the full refusal
 * battery (pointer field, {@code Addr#} field, every narrow lane width,
 * nullary, legacy descriptors, non-constructor carriers, unknown lanes,
 * shape/extent mismatches — all with both banks and the explicit stack
 * preserved), frozen-ness, and null-fiber NPE.
 *
 * <p>Heap-seam conformance (this rebase): {@code heapInfo} goldens on
 * exact-constructed descriptors (nullary {@code => CONSTR_0_1} with 1
 * payload word, 4xInt8 {@code =>} 1 non-pointer word, two mixed shapes)
 * and on REAL {@link Linker}-built descriptors harvested from one
 * linked jar, struct/key byte pins ({@code ptrs/nptrs/type/tag} at
 * {@code 0/4/8/12}, key at {@code struct + 16}), the {@link
 * StackDecodeItbl#lookupImageByKey} roundtrip on every image (plus a
 * struct-token miss), ordinal stability across repeated unpacks and
 * distinctness across constructors, and loud named refusals for
 * heap-less manifest descriptors and disagreeing heap records.
 *
 * <p>Descriptor provenance: positive and golden legs use
 * exact-constructed descriptors ({@link #linkExact} runs the SAME seam
 * functions the {@link Linker} runs — never hand-faked counts); the
 * linker leg uses REAL {@link Linker}-built {@link Info}s harvested
 * from {@link Linker#staticsSnapshot}. Refusal legs stay hand-built
 * where the slice names the refusal from the descriptor/carrier alone
 * (those gates precede the heap gate, so their needles are unchanged).
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.UnpackClosureCheck}. Prints one deterministic summary line.
 */
public final class UnpackClosureCheck {
  private UnpackClosureCheck() {}

  private static int checks;
  private static final long SENTINEL_W = 0x123456789abcdef0L;

  /** Negative Int# bits (high bit set). */
  private static final long INT_BITS = 0xEDCBA9876543210FL;
  private static final long WORD_BITS = 0x0123456789ABCDEFL;
  /** Quiet NaN with a nonzero payload bit: exactness must preserve it. */
  private static final long DBL_BITS = 0x7FF8000000000001L;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("UnpackClosureCheck: " + name);
    }
    checks++;
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  /**
   * Thunk code that fails loud if the probe is ever entered or its
   * descriptor lookup ever invoked. Under trust-before-lookup the gate
   * refuses unmarked code before calling {@code info()}, so both throws
   * are zero-invocation tripwires (any call is an uncaught test error,
   * never hidden: the gate catches only {@code RuntimeException}).
   */
  private static final class NeverEntered extends Code {
    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("UnpackClosureCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("UnpackClosureCheck: thunk info read");
    }
  }

  /** One admitted unpack result, unpacked for assertions. */
  private static final class Unpacked {
    final Addr structAddr;
    final long ordinal;
    final ByteArray bytes;
    final HsArray array;

    Unpacked(Addr structAddr, long ordinal, ByteArray bytes, HsArray array) {
      this.structAddr = structAddr;
      this.ordinal = ordinal;
      this.bytes = bytes;
      this.array = array;
    }
  }

  private static long u32(Addr structAddr, long offset) {
    return structAddr.readInt32OffAt(offset) & 0xFFFF_FFFFL;
  }

  /**
   * Expected derived con_desc bytes for one descriptor: only a
   * trailing {@code #<digits>} ord suffix is stripped (mirroring
   * {@code StackDecodeItbl.deriveConDesc}); a legitimate {@code #} in
   * the name ({@code I#}, {@code (,##)}) survives verbatim.
   */
  private static byte[] expectedConDesc(Info info) {
    String name = info.name == null ? "" : info.name;
    int hash = name.lastIndexOf('#');
    if (hash >= 0 && hash < name.length() - 1) {
      boolean ord = true;
      for (int i = hash + 1; i < name.length(); i++) {
        char c = name.charAt(i);
        if (c < '0' || c > '9') {
          ord = false;
          break;
        }
      }
      if (ord) {
        name = name.substring(0, hash);
      }
    }
    return name.getBytes(StandardCharsets.UTF_8);
  }

  /** Exact TNTC descriptor bytes at {@code struct + 16}: offset word 0, bytes, NUL. */
  private static boolean descriptorEquals(Addr structAddr, String want) {
    byte[] bytes = want.getBytes(StandardCharsets.UTF_8);
    boolean ok = (structAddr.readInt32OffAt(-8) & 0xFFFF_FFFFL) == 0;
    for (int i = 0; i < bytes.length; i++) {
      ok &= structAddr.readInt8Off(16 + i) == bytes[i];
    }
    ok &= structAddr.readInt8Off(16 + bytes.length) == 0;
    return ok;
  }

  private static Unpacked expectUnpack(String name, Con value, long ptrs, long nptrs, long type,
      long tag0, long[] words) {
    Fiber f = fiber();
    f.w[0] = SENTINEL_W;
    Object sentinel = new Object();
    f.r[3] = sentinel;
    int status = UnpackClosureOps.unpack(f, value);
    check(name + " status", status == Abi.RETURN);
    check(name + " r0 is Addr", f.r[0] instanceof Addr);
    check(name + " r1 is ByteArray", f.r[1] instanceof ByteArray);
    check(name + " r2 is HsArray", f.r[2] instanceof HsArray);
    Addr structAddr = (Addr) f.r[0];
    ByteArray bytes = (ByteArray) f.r[1];
    HsArray array = (HsArray) f.r[2];
    check(name + " struct native", structAddr.profile() == Addr.Profile.NATIVE);
    check(name + " struct token",
        structAddr.token == StackDecodeItbl.TNTC_PREFIX_BYTES);
    check(name + " struct ptrs", u32(structAddr, 0) == ptrs);
    check(name + " struct nptrs", u32(structAddr, 4) == nptrs);
    check(name + " struct type", u32(structAddr, 8) == type);
    check(name + " struct tag", u32(structAddr, 12) == tag0);
    // TNTC surroundings: prefix word + struct + con_desc bytes + NUL
    // (exact descriptor length is linker-supplied; the trailing NUL and
    // the content are pinned byte-exactly in tnbcSurroundings()).
    check(name + " struct owner open",
        structAddr.owner instanceof NativeSegment seg && !seg.isClosed()
            && seg.byteSize() > StackDecodeItbl.TNTC_PREFIX_BYTES + 16
            && structAddr.readInt8Off(seg.byteSize() - 1 - structAddr.token) == 0);
    check(name + " bytes length", bytes.length() == 8 + 8 * words.length);
    check(name + " bytes frozen", bytes.isFrozen());
    long ordinal = bytes.readInt64(0);
    check(name + " header ordinal nonzero", ordinal != 0);
    for (int i = 0; i < words.length; i++) {
      check(name + " word " + i, bytes.readInt64(8 + 8 * i) == words[i]);
    }
    check(name + " array length", array.length() == 0);
    check(name + " array frozen", array.isFrozen());
    check(name + " clears stale refs", f.r[3] == null && f.r[63] == null);
    check(name + " word bank untouched", f.w[0] == SENTINEL_W);
    check(name + " stack untouched",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    return new Unpacked(structAddr, ordinal, bytes, array);
  }

  private static void expectRefused(String name, Object value, String needle) {
    Fiber f = fiber();
    f.w[0] = SENTINEL_W;
    Object sentinel = new Object();
    f.r[0] = sentinel;
    int status = UnpackClosureOps.unpack(f, value);
    check(name + " status", status == Abi.FAULT);
    check(name + " needle",
        f.faultMessage() != null && f.faultMessage().contains("REFUSED")
            && f.faultMessage().contains("unpackClosure#")
            && f.faultMessage().contains(needle));
    check(name + " banks preserved", f.w[0] == SENTINEL_W && f.r[0] == sentinel);
    check(name + " stack untouched",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
  }

  /**
   * Attach the heap record to one manifest descriptor EXACTLY as the
   * {@link Linker} does: pointer/payload counts and field offsets from
   * the pinned size rule, the pinned native constructor type, the
   * canonical info-table image from the shared registry, and the
   * zero-based tag. Every member is a REAL seam output — never
   * hand-faked counts. Fails loud when the shape cannot carry a record.
   */
  private static void linkExact(Info info) {
    int ptrs = 0;
    int fields = info.fieldCount();
    for (int i = 0; i < fields; i++) {
      if (info.fieldIsClosure(i)) {
        ptrs++;
      }
    }
    int payloadWords = HeapClosureOps.constructorSizeWords(info) - HeapClosureOps.HEADER_WORDS;
    int nonptrWords = payloadWords - ptrs;
    int[] offsets = HeapClosureOps.fieldOffsets(info);
    int nativeType = Info.constrNativeType(ptrs, nonptrWords);
    int zeroTag = info.tag - 1;
    StackDecodeItbl.ImagePair image;
    try {
      image = StackDecodeItbl.imageForConstructor(info, ptrs, nonptrWords, zeroTag, nativeType);
    } catch (StackClone.CloneFailedException e) {
      throw new AssertionError("UnpackClosureCheck: exact heap image refused: " + e.getMessage());
    }
    info.attachHeapInfo(new Info.HeapInfo(
        image.structAddr, image.keyAddr, nativeType, zeroTag, ptrs, nonptrWords, offsets));
  }

  /** The {@code P} descriptor with its exact heap record attached. */
  private static Info hpInfo(String name, int tag) {
    Info info = pInfo(name, tag);
    linkExact(info);
    return info;
  }

  /** Five-word descriptor for the past-the-cliff ConN word-path block. */
  private static Info hpInfo5(String name, int tag) {
    Info info = Info.constructor(name, tag,
        new byte[] {Abi.REP_INT, Abi.REP_WORD, Abi.REP_DOUBLE, Abi.REP_WORD, Abi.REP_WORD},
        new String[] {"int", "word", "double", "word2", "word3"});
    linkExact(info);
    return info;
  }

  /**
   * The registry roundtrip for one struct image: {@code struct + 16}
   * resolves to the registered pair carrying this struct and the pinned
   * native tag, while the struct token itself misses.
   */
  private static void expectRoundtrip(String name, Addr structAddr, int type) {
    Addr key = structAddr.plus(16);
    StackDecodeItbl.ImagePair pair = StackDecodeItbl.lookupImageByKey(key);
    check(name + " roundtrip hits", pair != null);
    check(name + " roundtrip struct", pair.structAddr == structAddr);
    check(name + " roundtrip key",
        pair.keyAddr.token == structAddr.token + 16
            && pair.keyAddr.owner == structAddr.owner
            && pair.keyAddr.eq(key));
    check(name + " roundtrip tag", pair.nativeTag == type);
    check(name + " struct-token misses", StackDecodeItbl.lookupImageByKey(structAddr) == null);
  }

  /**
   * The full heap-record golden for one descriptor: record members,
   * struct bytes at {@code 0/4/8/12}, the key relationship, and the
   * registry roundtrip.
   */
  private static void expectHeap(String name, Info info, int ptrs, int nonptrs, int type, int tag0,
      int[] offsets) {
    Info.HeapInfo heap = info.heapInfo();
    check(name + " heap present", heap != null);
    check(name + " heap ptrs", heap.ptrCount() == ptrs);
    check(name + " heap nonptrs", heap.nonptrCount() == nonptrs);
    check(name + " heap type", heap.nativeType() == type);
    check(name + " heap tag", heap.constrTag() == tag0);
    int[] got = heap.fieldOffsets();
    check(name + " heap offsets length", got.length == offsets.length);
    for (int i = 0; i < offsets.length; i++) {
      check(name + " heap offset " + i, got[i] == offsets[i]);
    }
    check(name + " struct ptrs", u32(heap.structAddr(), 0) == ptrs);
    check(name + " struct nptrs", u32(heap.structAddr(), 4) == nonptrs);
    check(name + " struct type", u32(heap.structAddr(), 8) == type);
    check(name + " struct tag", u32(heap.structAddr(), 12) == tag0);
    check(name + " key token",
        heap.keyAddr().token == heap.structAddr().token + 16);
    check(name + " key owner", heap.keyAddr().owner == heap.structAddr().owner);
    check(name + " key minus", heap.keyAddr().minus(heap.structAddr()) == 16);
    expectRoundtrip(name, heap.structAddr(), type);
  }

  private static Info pInfo(String name, int tag) {
    return Info.constructor(name, tag,
        new byte[] {Abi.REP_INT, Abi.REP_WORD, Abi.REP_DOUBLE},
        new String[] {"int", "word", "double"});
  }

  private static void positives() {
    long[] pWords = new long[] {INT_BITS, WORD_BITS, DBL_BITS};
    Info p = hpInfo("UC.P", 1);
    Con pCon = Con.make(p, pWords, new Object[0]);
    // W21-1: three words allocate as the flat W3 (was ConN); the ConN
    // word path below is pinned by the five-word block instead.
    check("p is W3", pCon instanceof Con.W3);
    Unpacked first = expectUnpack("p", pCon, 0, 3, 7, 0, pWords);
    expectRoundtrip("p", first.structAddr, 7);
    // Second unpack: canonical struct identity, stable ordinal, fresh
    // frozen bytes and array, byte-stable first result (no buffer reuse).
    Unpacked second = expectUnpack("p-again", pCon, 0, 3, 7, 0, pWords);
    check("p canonical struct", second.structAddr == first.structAddr);
    check("p stable ordinal", second.ordinal == first.ordinal);
    check("p fresh bytes", second.bytes != first.bytes);
    check("p fresh array", second.array != first.array);
    check("p first bytes stable", first.bytes.readInt64(8) == INT_BITS
        && first.bytes.readInt64(16) == WORD_BITS
        && first.bytes.readInt64(24) == DBL_BITS);
    // Single full-word field: CONSTR_0_1, W1 shape, 16 bytes.
    Info s1 = Info.constructor("UC.S1", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
    linkExact(s1);
    Con s1Con = Con.make(s1, new long[] {INT_BITS}, new Object[0]);
    check("s1 is W1", s1Con instanceof Con.W1);
    Unpacked s1u = expectUnpack("s1", s1Con, 0, 1, 3, 0, new long[] {INT_BITS});
    expectRoundtrip("s1", s1u.structAddr, 3);
    check("s1 distinct ordinal", s1u.ordinal != first.ordinal);
    Unpacked s1again = expectUnpack("s1-again", s1Con, 0, 1, 3, 0, new long[] {INT_BITS});
    check("s1 stable ordinal", s1again.ordinal == s1u.ordinal);
    check("s1 canonical struct", s1again.structAddr == s1u.structAddr);
    // Two full-word fields: CONSTR_0_2, W2 shape, 24 bytes.
    Info s2 = Info.constructor("UC.S2", 1,
        new byte[] {Abi.REP_WORD, Abi.REP_DOUBLE}, new String[] {"word", "double"});
    linkExact(s2);
    Con s2Con = Con.make(s2, new long[] {WORD_BITS, DBL_BITS}, new Object[0]);
    check("s2 is W2", s2Con instanceof Con.W2);
    Unpacked s2u =
        expectUnpack("s2", s2Con, 0, 2, 6, 0, new long[] {WORD_BITS, DBL_BITS});
    expectRoundtrip("s2", s2u.structAddr, 6);
    check("s2 distinct ordinal", s2u.ordinal != first.ordinal && s2u.ordinal != s1u.ordinal);
    // Second constructor tag: zero-based tag field reads 1, ordinal distinct.
    Info q = hpInfo("UC.Q", 2);
    Unpacked qu = expectUnpack("q-tag2", Con.make(q, pWords, new Object[0]), 0, 3, 7, 1, pWords);
    expectRoundtrip("q-tag2", qu.structAddr, 7);
    check("q distinct struct", qu.structAddr != first.structAddr);
    check("q distinct ordinal", qu.ordinal != first.ordinal);
    // Five full-word fields stay ConN (past the W4 cliff): the generic
    // word-lane path keeps working with zero descriptor disagreement.
    // Pointer-free, so the native type stays CONSTR_NOCAF (7).
    Info p5 = hpInfo5("UC.P5", 1);
    long[] p5Words = new long[] {INT_BITS, WORD_BITS, DBL_BITS, 11L, 13L};
    Con p5Con = Con.make(p5, p5Words, new Object[0]);
    check("p5 is ConN", p5Con instanceof Con.ConN);
    Unpacked p5u = expectUnpack("p5", p5Con, 0, 5, 7, 0, p5Words);
    expectRoundtrip("p5", p5u.structAddr, 7);
    check("p5 distinct struct", p5u.structAddr != first.structAddr);
    check("p5 distinct ordinal", p5u.ordinal != first.ordinal);
    // Same lanes and tag, distinct Info identity: distinct image + ordinal
    // (canonicalization is by identity, never by content).
    Info p2 = hpInfo("UC.P", 1);
    Unpacked p2u = expectUnpack("p-clone", Con.make(p2, pWords, new Object[0]), 0, 3, 7, 0, pWords);
    expectRoundtrip("p-clone", p2u.structAddr, 7);
    check("p-clone distinct struct", p2u.structAddr != first.structAddr);
    check("p-clone distinct ordinal", p2u.ordinal != first.ordinal);
    // Key relationship through the check seam: key == struct + 16 over
    // the same open owner. No heap record => null (no side effect).
    Addr pKey = UnpackClosureOps.canonicalKey(p);
    check("p key present", pKey != null);
    check("p key token", pKey.token == first.structAddr.token + 16);
    check("p key owner", pKey.owner == first.structAddr.owner);
    check("p key minus", pKey.minus(first.structAddr) == 16);
    Addr qKey = UnpackClosureOps.canonicalKey(q);
    check("q key present", qKey != null && qKey.token == qu.structAddr.token + 16
        && qKey.owner == qu.structAddr.owner);
    check("fresh key null",
        UnpackClosureOps.canonicalKey(pInfo("UC.Fresh", 1)) == null);
  }

  private static void refusals() {
    // A lifted pointer field refuses (named, before any shape read).
    Info just = Info.constructor("UC.Just", 2,
        new byte[] {Abi.REP_REF}, new String[] {"lifted"});
    expectRefused("pointer-field",
        Con.make(just, new long[0], new Object[] {new Object()}), "pointer field");
    // An Addr# field is payload natively but out of the first slice.
    Info addr = Info.constructor("UC.Addr", 1,
        new byte[] {Abi.REP_REF}, new String[] {"addr"});
    expectRefused("addr-field",
        Con.make(addr, new long[0], new Object[] {Addr.nullAddr()}), "Addr# field");
    // Every narrow lane width refuses.
    byte[] narrows = new byte[] {Abi.REP_INT8, Abi.REP_INT16, Abi.REP_INT32,
        Abi.REP_WORD8, Abi.REP_WORD16, Abi.REP_WORD32, Abi.REP_FLOAT};
    String[] narrowNames = new String[] {"int8", "int16", "int32",
        "word8", "word16", "word32", "float"};
    for (int i = 0; i < narrows.length; i++) {
      Info narrow = Info.constructor("UC.Narrow", 1,
          new byte[] {narrows[i]}, new String[] {narrowNames[i]});
      expectRefused("narrow-" + narrowNames[i],
          Con.make(narrow, new long[] {0}, new Object[0]), "narrow lane");
    }
    // Empty (nullary) shapes refuse even when explicit.
    Info nothing = Info.constructor("UC.Nothing", 1, new byte[0], new String[0]);
    expectRefused("nullary", Con.make(nothing, new long[0], new Object[0]), "empty");
    // Legacy descriptors (no manifest tags) refuse, empty or not.
    expectRefused("legacy-empty",
        Con.make(Info.constructor("UC.Old", 1, new byte[0]), new long[0], new Object[0]),
        "legacy");
    expectRefused("legacy-nonempty",
        Con.make(Info.constructor("UC.Old", 1, new byte[] {Abi.REP_INT}),
            new long[] {1}, new Object[0]),
        "legacy");
    // Non-constructor carriers refuse without entering.
    expectRefused("null", null, "non-constructor");
    expectRefused("plain-object", new Object(), "non-constructor");
    expectRefused("string", "UC", "non-constructor");
    Info thunkInfo = Info.thunk(new NeverEntered(), 0, "unpackclosure-probe");
    Thunk thunk = new Thunk(thunkInfo);
    check("thunk starts unevaluated", thunk.stateAcquire() == Thunk.UNEVALUATED);
    // THUNK/PAP seam: dynamic thunks are a gated carrier now, so the
    // hand-built unmarked probe refuses at the trust gate (never at the
    // old non-constructor arm), still unevaluated, still unentered, and
    // with its throwing info() never invoked (trust-before-lookup).
    expectRefused("thunk", thunk, "unmarked");
    check("thunk still unevaluated", thunk.stateAcquire() == Thunk.UNEVALUATED);
    // A Con carrying a non-CONSTRUCTOR descriptor refuses.
    Info fun = Info.block(null, 0, Abi.FUNCTION, "unpackclosure-fun", 0, 0, 0, 0);
    expectRefused("non-constructor-con", new Con.C0(fun), "non-CONSTRUCTOR");
    // An unknown lane byte refuses instead of guessing a width.
    Info badLane = Info.constructor("UC.Bad", 1, new byte[] {(byte) 99}, new String[] {"word"});
    expectRefused("unknown-lane", Con.make(badLane, new long[] {0}, new Object[0]),
        "unknown lane");
    // A non-positive constructor tag refuses (zero-based tag undefined).
    Info tag0 = Info.constructor("UC.Tag0", 0,
        new byte[] {Abi.REP_INT}, new String[] {"int"});
    expectRefused("tag-zero", Con.make(tag0, new long[] {1}, new Object[0]), "non-positive tag");
    // Shape/extent mismatches refuse: hand-built W1 against 3 fields.
    expectRefused("mismatch-w1", new Con.W1(pInfo("UC.P", 1), 7), "mismatch");
    // Shape carrying refs against an all-word descriptor.
    Info word1 = Info.constructor("UC.W1", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
    expectRefused("mismatch-shape-refs", new Con.R1(word1, new Object()), "reference field");
    // ConN probing: three words plus one hidden ref still refuses.
    expectRefused("mismatch-conn-refs",
        Con.make(pInfo("UC.P", 1), new long[] {1, 2, 3}, new Object[] {new Object()}),
        "reference field");
  }

  /**
   * Tables-next-to-code surroundings triad (T19156): ghc-heap's
   * {@code dataConNames} TNTC arm peeks an Int32 at {@code ptr - 8} and
   * reads the con_desc string at {@code ptr + 16 + offset}. Regression:
   * that exact read on a constructor struct (pre-fix:
   * IndexOutOfBoundsException, offset -8 len 4 on a 16-byte segment).
   * Positive: offset 0, descriptor bytes are the descriptor's own
   * identity (name-derived, or the explicit linker pkg:Module.Name),
   * peekItbl fields unchanged, canonical across unpacks. Negative:
   * reads before the prefix word still fault, prefix/struct/other-
   * layout addresses miss the key registry, and an unencodable
   * descriptor refuses materialization.
   */
  private static void tntcSurroundings() {
    Info info = hpInfo("UC.T19156", 1);
    Con con = Con.make(info, new long[] {INT_BITS, WORD_BITS, DBL_BITS}, new Object[0]);
    Fiber f = fiber();
    check("tntc status", UnpackClosureOps.unpack(f, con) == Abi.RETURN);
    Addr structAddr = (Addr) f.r[0];
    // Regression: the exact T19156 guest read (Int32 at ptr - 8).
    long offset = structAddr.readInt32OffAt(-8) & 0xFFFF_FFFFL;
    check("tntc descriptor offset zero", offset == 0);
    byte[] want = expectedConDesc(info);
    for (int i = 0; i < want.length; i++) {
      check("tntc descriptor byte " + i, structAddr.readInt8Off(16 + offset + i) == want[i]);
    }
    check("tntc descriptor nul", structAddr.readInt8Off(16 + offset + want.length) == 0);
    // Positive: peekItbl struct fields are untouched by the prefix.
    check("tntc ptrs", u32(structAddr, 0) == 0);
    check("tntc nptrs", u32(structAddr, 4) == 3);
    check("tntc type", u32(structAddr, 8) == 7);
    check("tntc tag", u32(structAddr, 12) == 0);
    // Positive: explicit linker descriptor (pkg:Module.Name form).
    Info explicit = Info.constructor("UC.Explicit", 1,
        new byte[] {Abi.REP_INT}, new String[] {"int"});
    StackDecodeItbl.ImagePair pair;
    try {
      pair = StackDecodeItbl.imageForConstructor(
          explicit, 0, 1, 0, 3, "pkg-9.14:UC.Explicit");
    } catch (StackClone.CloneFailedException e) {
      throw new AssertionError("UnpackClosureCheck: explicit image refused: " + e.getMessage());
    }
    check("tntc explicit offset",
        (pair.structAddr.readInt32OffAt(-8) & 0xFFFF_FFFFL) == 0);
    byte[] explicitWant = "pkg-9.14:UC.Explicit".getBytes(StandardCharsets.UTF_8);
    boolean explicitOk = true;
    for (int i = 0; i < explicitWant.length; i++) {
      explicitOk &= pair.structAddr.readInt8Off(16 + i) == explicitWant[i];
    }
    explicitOk &= pair.structAddr.readInt8Off(16 + explicitWant.length) == 0;
    check("tntc explicit descriptor", explicitOk);
    check("tntc explicit roundtrip",
        StackDecodeItbl.lookupImageByKey(pair.keyAddr) == pair);
    // Positive: a {@code #ord} suffix is RETAINED in the Info name but
    // stripped from the pinned native con_desc (pkg:Module.Name form;
    // see StackDecodeItbl.deriveConDesc), never leaked into the bytes.
    Info hash = hpInfo("UC.Hash#7", 1);
    check("tntc hash name retained", "UC.Hash#7".equals(hash.name));
    Fiber hf = fiber();
    check("tntc hash status", UnpackClosureOps.unpack(hf,
        Con.make(hash, new long[] {INT_BITS, WORD_BITS, DBL_BITS}, new Object[0]))
        == Abi.RETURN);
    Addr hashStruct = (Addr) hf.r[0];
    long hashOffset = hashStruct.readInt32OffAt(-8) & 0xFFFF_FFFFL;
    check("tntc hash offset zero", hashOffset == 0);
    byte[] hashWant = "UC.Hash".getBytes(StandardCharsets.UTF_8);
    boolean hashOk = true;
    for (int i = 0; i < hashWant.length; i++) {
      hashOk &= hashStruct.readInt8Off(16 + hashOffset + i) == hashWant[i];
    }
    hashOk &= hashStruct.readInt8Off(16 + hashOffset + hashWant.length) == 0;
    check("tntc hash descriptor stripped", hashOk);
    // Regression: same Info under two descriptors, BOTH call orders.
    // Canonicality is per (Info, shape, descriptor): explicit-first
    // and derived-first must each keep both images distinct, cached,
    // and registry-round-trippable — a descriptor-blind cache would
    // silently discard the second descriptor in whichever order.
    // The derived (direct synthetic caller) image stays colon-less by
    // derivation; only the Linker path refuses to publish that form.
    Info bothA = Info.constructor("UC.BothA", 1,
        new byte[] {Abi.REP_INT}, new String[] {"int"});
    StackDecodeItbl.ImagePair explicitA;
    StackDecodeItbl.ImagePair derivedA;
    try {
      explicitA = StackDecodeItbl.imageForConstructor(
          bothA, 0, 1, 0, 3, "pkg-9.14:UC.BothA");
      derivedA = StackDecodeItbl.imageForConstructor(bothA, 0, 1, 0, 3);
      check("tntc both explicit-first distinct", explicitA != derivedA);
      check("tntc both explicit-first explicit desc",
          descriptorEquals(explicitA.structAddr, "pkg-9.14:UC.BothA"));
      check("tntc both explicit-first derived desc",
          descriptorEquals(derivedA.structAddr, "UC.BothA"));
      check("tntc both explicit-first explicit roundtrip",
          StackDecodeItbl.lookupImageByKey(explicitA.keyAddr) == explicitA);
      check("tntc both explicit-first derived roundtrip",
          StackDecodeItbl.lookupImageByKey(derivedA.keyAddr) == derivedA);
      check("tntc both explicit-first explicit cached",
          StackDecodeItbl.imageForConstructor(
              bothA, 0, 1, 0, 3, "pkg-9.14:UC.BothA") == explicitA);
      check("tntc both explicit-first derived cached",
          StackDecodeItbl.imageForConstructor(bothA, 0, 1, 0, 3) == derivedA);
    } catch (StackClone.CloneFailedException e) {
      throw new AssertionError(
          "UnpackClosureCheck: same-Info explicit-first refused: " + e.getMessage());
    }
    Info bothB = Info.constructor("UC.BothB", 1,
        new byte[] {Abi.REP_INT}, new String[] {"int"});
    StackDecodeItbl.ImagePair explicitB;
    StackDecodeItbl.ImagePair derivedB;
    try {
      derivedB = StackDecodeItbl.imageForConstructor(bothB, 0, 1, 0, 3);
      explicitB = StackDecodeItbl.imageForConstructor(
          bothB, 0, 1, 0, 3, "pkg-9.14:UC.BothB");
      check("tntc both derived-first distinct", explicitB != derivedB);
      check("tntc both derived-first derived desc",
          descriptorEquals(derivedB.structAddr, "UC.BothB"));
      check("tntc both derived-first explicit desc",
          descriptorEquals(explicitB.structAddr, "pkg-9.14:UC.BothB"));
      check("tntc both derived-first derived roundtrip",
          StackDecodeItbl.lookupImageByKey(derivedB.keyAddr) == derivedB);
      check("tntc both derived-first explicit roundtrip",
          StackDecodeItbl.lookupImageByKey(explicitB.keyAddr) == explicitB);
      check("tntc both derived-first derived cached",
          StackDecodeItbl.imageForConstructor(bothB, 0, 1, 0, 3) == derivedB);
      check("tntc both derived-first explicit cached",
          StackDecodeItbl.imageForConstructor(
              bothB, 0, 1, 0, 3, "pkg-9.14:UC.BothB") == explicitB);
    } catch (StackClone.CloneFailedException e) {
      throw new AssertionError(
          "UnpackClosureCheck: same-Info derived-first refused: " + e.getMessage());
    }
    // Negative: before the prefix word the span still faults closed.
    try {
      structAddr.readInt32OffAt(-16);
      throw new AssertionError("UnpackClosureCheck: tntc pre-prefix read admitted");
    } catch (IndexOutOfBoundsException expected) {
      checks++;
    }
    // Negative: prefix address, struct token, and the bare-layout key
    // offset (struct token + 8) all miss the exact-key registry.
    check("tntc prefix misses",
        StackDecodeItbl.lookupImageByKey(structAddr.plus(-8)) == null);
    check("tntc struct misses", StackDecodeItbl.lookupImageByKey(structAddr) == null);
    check("tntc wrong-offset misses",
        StackDecodeItbl.lookupImageByKey(structAddr.plus(8)) == null);
    // Negative: an unencodable descriptor refuses, never substitutes.
    Info bad = Info.constructor("UC.BadDesc", 1,
        new byte[] {Abi.REP_INT}, new String[] {"int"});
    try {
      StackDecodeItbl.imageForConstructor(bad, 0, 1, 0, 3, "UC.\uD800");
      throw new AssertionError("UnpackClosureCheck: unencodable descriptor admitted");
    } catch (StackClone.CloneFailedException expected) {
      checks++;
    }
  }

  private static void frozenness() {
    Info p = hpInfo("UC.Frozen", 1);
    Fiber f = fiber();
    int status = UnpackClosureOps.unpack(f,
        Con.make(p, new long[] {INT_BITS, WORD_BITS, DBL_BITS}, new Object[0]));
    check("frozen status", status == Abi.RETURN);
    ByteArray bytes = (ByteArray) f.r[1];
    try {
      bytes.writeInt64(0, 0);
      throw new AssertionError("UnpackClosureCheck: frozen bytes writable");
    } catch (IllegalStateException expected) {
      checks++;
    }
    check("frozen bytes intact", bytes.readInt64(8) == INT_BITS);
  }

  /**
   * Heap-record goldens on exact-constructed descriptors: an ordinary
   * nullary (one payload word, {@code CONSTR_0_1}), four packed {@code
   * Int8} fields (one non-pointer word), and two mixed pointer/payload
   * shapes with pointers-first offsets.
   */
  private static void heapGoldens() {
    Info nul = Info.constructor("UC.GNul", 1, new byte[0], new String[0]);
    linkExact(nul);
    expectHeap("golden-nul", nul, 0, 1, 3, 0, new int[0]);
    Info i8 = Info.constructor("UC.GI8", 1,
        new byte[] {Abi.REP_INT8, Abi.REP_INT8, Abi.REP_INT8, Abi.REP_INT8},
        new String[] {"int8", "int8", "int8", "int8"});
    linkExact(i8);
    expectHeap("golden-i8", i8, 0, 1, 3, 0, new int[] {0, 1, 2, 3});
    Info mix = Info.constructor("UC.GMix", 2,
        new byte[] {Abi.REP_REF, Abi.REP_INT, Abi.REP_WORD},
        new String[] {"lifted", "int", "word"});
    linkExact(mix);
    expectHeap("golden-mix", mix, 1, 2, 1, 1, new int[] {0, 8, 16});
    Info mix2 = Info.constructor("UC.GMix2", 3,
        new byte[] {Abi.REP_DOUBLE, Abi.REP_REF, Abi.REP_INT8},
        new String[] {"double", "boxed", "int8"});
    linkExact(mix2);
    expectHeap("golden-mix2", mix2, 1, 2, 1, 2, new int[] {8, 0, 16});
  }

  /**
   * Loud named refusals for heap-less and disagreeing records: a
   * manifest descriptor with admitted lanes but no heap record is never
   * inferred, and a heap record paired with the wrong shape refuses
   * instead of silently mis-unpacking (the wrong record below is
   * assembled from REAL seam outputs for a different shape — only the
   * pairing is wrong, which is exactly what the gate must catch).
   */
  private static void unavailable() {
    Info bare = pInfo("UC.Bare", 1);
    check("bare has no heap", bare.heapInfo() == null);
    expectRefused("no-heap", Con.make(bare, new long[] {1, 2, 3}, new Object[0]),
        "without heap metadata");
    Info three = Info.constructor("UC.Dis", 1,
        new byte[] {Abi.REP_INT, Abi.REP_INT, Abi.REP_INT},
        new String[] {"int", "int", "int"});
    Info two = Info.constructor("UC.DisTwo", 1,
        new byte[] {Abi.REP_INT, Abi.REP_INT}, new String[] {"int", "int"});
    StackDecodeItbl.ImagePair wrong;
    try {
      wrong = StackDecodeItbl.imageForConstructor(
          three, 0, 2, 0, Info.constrNativeType(0, 2));
    } catch (StackClone.CloneFailedException e) {
      throw new AssertionError(
          "UnpackClosureCheck: disagreement image refused: " + e.getMessage());
    }
    three.attachHeapInfo(new Info.HeapInfo(wrong.structAddr, wrong.keyAddr,
        Info.constrNativeType(0, 2), 0, 0, 2, HeapClosureOps.fieldOffsets(two)));
    expectRefused("disagree", Con.make(three, new long[] {1, 2, 3}, new Object[0]), "disagrees");
  }

  private static Map<String, Object> conId(String module, String name) {
    return Map.of("entity", "constructor", "module", module, "name", name, "ns", "d", "unit",
        "main");
  }

  private static Map<String, Object> bindId(String module, String name) {
    return Map.of("entity", "binding", "module", module, "name", name, "ns", "v", "unit", "main");
  }

  /** {@code Info.blockWithFormal} descriptor, mirroring production codegen. */
  private static final MethodTypeDesc MT_STUB_INFO_BLOCK_WITH_FORMAL =
      MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Info"),
          ClassDesc.of("ghcjvm.rts.Code"), ConstantDescs.CD_int, ConstantDescs.CD_int,
          ConstantDescs.CD_String, ConstantDescs.CD_int, ConstantDescs.CD_int,
          ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int);

  /** A generated class with the linker's constructor shape (mirrors SelfCheck.module). */
  private static byte[] module(String name) {
    ClassDesc self = ClassDesc.ofInternalName(name);
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
        ConstantDescs.CD_Object.arrayType(), info.arrayType());
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(ClassDesc.of("ghcjvm.rts.Code"));
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(ClassDesc.of("ghcjvm.rts.Code"), "<init>",
            MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.return_();
      });
      clb.withMethodBody("run",
          MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int,
              ClassDesc.of("ghcjvm.rts.Fiber")),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.ldc(Abi.DONE);
            cb.ireturn();
          });
      clb.withMethodBody("info", MethodTypeDesc.of(info, ConstantDescs.CD_int),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.aload(0);
            cb.iload(1);
            cb.ldc(Abi.FUNCTION);
            cb.ldc(name);
            cb.iconst_0();
            cb.iconst_0();
            cb.iconst_1();
            cb.iconst_0();
            cb.iconst_0();
            cb.invokestatic(ClassDesc.of("ghcjvm.rts.Info"), "blockWithFormal",
                MT_STUB_INFO_BLOCK_WITH_FORMAL);
            cb.areturn();
          });
    });
  }

  /**
   * REAL {@link Linker}-built descriptors: one jar links four static
   * constructors (full-word triple, nullary, 4xInt8, one-pointer mixed);
   * the built values are harvested from {@link Linker#staticsSnapshot}
   * and their attached heap records pinned exactly like the goldens.
   * The triple unpacks (stable ordinal, fresh frozen results); the
   * nullary and narrow legs prove the named refusal needles on
   * Linker-built descriptors, while the mixed leg proves both arms on
   * the same linked Info: a guest-valued pointer field unpacks (exact
   * reference identity in the frozen payload array, zero pointer slot
   * and words {@code [0, 11, 22]} in the frozen bytes) and a non-guest
   * pointer refuses with the exact {@code pointer field} needle.
   */
  private static void linkerBuilt() {
    Map<String, byte[]> jar = new HashMap<>();
    jar.put("hs/main/A.class", module("hs/main/A"));
    List<Object> bindings = List.of(
        Map.of("id", bindId("A", "entry"),
            "refs", List.of(bindId("A", "sP"), bindId("A", "sNul"), bindId("A", "sI8"),
                bindId("A", "sMix")),
            "kind", "function", "label", 0, "arity", 1,
            "arg_reps", List.of("int"), "result_reps", List.of("int")),
        Map.of("id", bindId("A", "sP"), "refs", List.of(), "kind", "static", "label", 0),
        Map.of("id", bindId("A", "sNul"), "refs", List.of(), "kind", "static", "label", 0),
        Map.of("id", bindId("A", "sI8"), "refs", List.of(), "kind", "static", "label", 0),
        Map.of("id", bindId("A", "sMix"), "refs", List.of(), "kind", "static", "label", 0));
    List<Object> statics = List.of(
        Map.of("id", bindId("A", "sP"), "kind", "binding"),
        Map.of("id", bindId("A", "sNul"), "kind", "binding"),
        Map.of("id", bindId("A", "sI8"), "kind", "binding"),
        Map.of("id", bindId("A", "sMix"), "kind", "binding"));
    List<Object> cons = List.of(
        Map.of("id", conId("A", "P"), "tag", 1, "field_reps", List.of("int", "word", "double")),
        Map.of("id", conId("A", "Nul"), "tag", 1, "field_reps", List.of()),
        Map.of("id", conId("A", "I8x4"), "tag", 1,
            "field_reps", List.of("int8", "int8", "int8", "int8")),
        Map.of("id", conId("A", "Mix"), "tag", 2,
            "field_reps", List.of("lifted", "int", "word")));
    List<Object> defs = List.of(
        Map.of("id", bindId("A", "sP"), "con", conId("A", "P"), "args", List.of(
            Map.of("word", Long.toString(INT_BITS)),
            Map.of("word", Long.toString(WORD_BITS)),
            Map.of("word", Long.toString(DBL_BITS)))),
        Map.of("id", bindId("A", "sNul"), "con", conId("A", "Nul"), "args", List.of()),
        Map.of("id", bindId("A", "sI8"), "con", conId("A", "I8x4"), "args", List.of(
            Map.of("word", "1"), Map.of("word", "2"), Map.of("word", "3"), Map.of("word", "4"))),
        Map.of("id", bindId("A", "sMix"), "con", conId("A", "Mix"), "args", List.of(
            Map.of("static", conId("A", "Nul"), "kind", "constructor"),
            Map.of("word", "11"), Map.of("word", "22"))));
    byte[] manifest = Json.render(Map.ofEntries(
        Map.entry("format", "ghc-jvm-link"), Map.entry("version", 3),
        Map.entry("rts_abi", Abi.RTS_ABI), Map.entry("unit", "main"), Map.entry("module", "A"),
        Map.entry("class", "hs/main/A"), Map.entry("bindings", bindings),
        Map.entry("imports", List.of()), Map.entry("statics", statics),
        Map.entry("constructors", cons), Map.entry("static_defs", defs)))
        .getBytes(StandardCharsets.UTF_8);
    jar.put("hs/main/A.link.json", manifest);
    Linker linker;
    try {
      linker = new Linker(jar);
      linker.link("A", "entry", 1, List.of("int"), List.of("int"));
    } catch (Linker.Refused | Loader.Rejected | Json.Refused e) {
      throw new AssertionError("UnpackClosureCheck: linker leg refused: " + e.getMessage());
    }
    Map<String, Con> found = new HashMap<>();
    for (Object o : linker.staticsSnapshot()) {
      if (o instanceof Con c) {
        found.put(c.info.name, c);
      }
    }
    check("linker has P", found.containsKey("A.P"));
    check("linker has Nul", found.containsKey("A.Nul"));
    check("linker has I8x4", found.containsKey("A.I8x4"));
    check("linker has Mix", found.containsKey("A.Mix"));
    Con pCon = found.get("A.P");
    Con nulCon = found.get("A.Nul");
    Con i8Con = found.get("A.I8x4");
    Con mixCon = found.get("A.Mix");
    expectHeap("linker-P", pCon.info, 0, 3, 7, 0, new int[] {0, 8, 16});
    expectHeap("linker-Nul", nulCon.info, 0, 1, 3, 0, new int[0]);
    expectHeap("linker-I8x4", i8Con.info, 0, 1, 3, 0, new int[] {0, 1, 2, 3});
    expectHeap("linker-Mix", mixCon.info, 1, 2, 1, 1, new int[] {0, 8, 16});
    long[] pWords = new long[] {INT_BITS, WORD_BITS, DBL_BITS};
    Unpacked first = expectUnpack("linker-p", pCon, 0, 3, 7, 0, pWords);
    Unpacked again = expectUnpack("linker-p-again", pCon, 0, 3, 7, 0, pWords);
    check("linker-p canonical struct", again.structAddr == first.structAddr);
    check("linker-p stable ordinal", again.ordinal == first.ordinal);
    check("linker-p fresh bytes", again.bytes != first.bytes);
    check("linker-p fresh array", again.array != first.array);
    check("linker-p first bytes stable", first.bytes.readInt64(8) == INT_BITS
        && first.bytes.readInt64(16) == WORD_BITS
        && first.bytes.readInt64(24) == DBL_BITS);
    // Genuine Linker con_desc bytes: the linked P image carries the
    // pinned native pkg:Module.Name descriptor (unit main, module A)
    // at struct + 16, offset word 0 at struct - 8, NUL-terminated.
    check("linker-p info name", "A.P".equals(pCon.info.name));
    long pOffset = first.structAddr.readInt32OffAt(-8) & 0xFFFF_FFFFL;
    check("linker-p descriptor offset zero", pOffset == 0);
    byte[] pDesc = "main:A.P".getBytes(StandardCharsets.UTF_8);
    boolean pDescOk = true;
    for (int i = 0; i < pDesc.length; i++) {
      pDescOk &= first.structAddr.readInt8Off(16 + pOffset + i) == pDesc[i];
    }
    pDescOk &= first.structAddr.readInt8Off(16 + pOffset + pDesc.length) == 0;
    check("linker-p descriptor main:A.P", pDescOk);
    expectRefused("linker-nul", nulCon, "empty");
    expectRefused("linker-i8", i8Con, "narrow lane");
    // Guest-valued pointer field under the SAME linked Mix Info: the
    // Linker-built static (its lifted arg is the guest Nul constructor)
    // unpacks — regression for the old expectation that every pointer
    // field refuses. Exact layout, frozen results, words [0, 11, 22]
    // after the header ordinal, one payload ref of the guest Con kind.
    Fiber mixFiber = fiber();
    check("linker-mix guest status",
        UnpackClosureOps.unpack(mixFiber, mixCon) == Abi.RETURN);
    check("linker-mix guest r0 is Addr", mixFiber.r[0] instanceof Addr);
    check("linker-mix guest r1 is ByteArray", mixFiber.r[1] instanceof ByteArray);
    check("linker-mix guest r2 is HsArray", mixFiber.r[2] instanceof HsArray);
    Addr mixStruct = (Addr) mixFiber.r[0];
    check("linker-mix guest canonical struct",
        mixStruct == mixCon.info.heapInfo().structAddr());
    check("linker-mix guest layout", u32(mixStruct, 0) == 1 && u32(mixStruct, 4) == 2
        && u32(mixStruct, 8) == 1 && u32(mixStruct, 12) == 1);
    expectRoundtrip("linker-mix guest", mixStruct, 1);
    ByteArray mixBytes = (ByteArray) mixFiber.r[1];
    HsArray mixArray = (HsArray) mixFiber.r[2];
    check("linker-mix guest bytes length", mixBytes.length() == 32);
    check("linker-mix guest bytes frozen", mixBytes.isFrozen());
    check("linker-mix guest header ordinal nonzero", mixBytes.readInt64(0) != 0);
    check("linker-mix guest words", mixBytes.readInt64(8) == 0
        && mixBytes.readInt64(16) == 11 && mixBytes.readInt64(24) == 22);
    check("linker-mix guest array length", mixArray.length() == 1);
    check("linker-mix guest array frozen", mixArray.isFrozen());
    check("linker-mix guest array guest Con",
        mixArray.read(0) instanceof Con guest && guest.info == nulCon.info);
    // Exact reference identity: the very guest instance carried in the
    // field comes back as the sole payload-array element (==, not equals).
    Con guestMix = Con.make(mixCon.info, new long[] {11, 22}, new Object[] {nulCon});
    Fiber guestFiber = fiber();
    check("linker-mix identity status",
        UnpackClosureOps.unpack(guestFiber, guestMix) == Abi.RETURN);
    HsArray guestArray = (HsArray) guestFiber.r[2];
    ByteArray guestBytes = (ByteArray) guestFiber.r[1];
    check("linker-mix identity array", guestArray.length() == 1
        && guestArray.read(0) == nulCon && guestArray.isFrozen());
    check("linker-mix identity words", guestBytes.readInt64(8) == 0
        && guestBytes.readInt64(16) == 11 && guestBytes.readInt64(24) == 22
        && guestBytes.isFrozen() && guestBytes.length() == 32);
    check("linker-mix identity canonical struct",
        ((Addr) guestFiber.r[0]) == mixStruct);
    // Preserved exact refusal: a NON-guest pointer (plain Object) under
    // the same linked Mix Info still refuses with the pointer needle.
    expectRefused("linker-mix",
        Con.make(mixCon.info, new long[] {11, 22}, new Object[] {new Object()}),
        "pointer field");
  }

  private static Map<String, Object> conIdFull(String unit, String module, String name) {
    return Map.of("entity", "constructor", "module", module, "name", name, "ns", "d",
        "unit", unit);
  }

  /**
   * Link ONE static one-INT constructor carrying the given manifest
   * constructor id at the REAL {@link Linker} and harvest its linked
   * {@link Info} from {@link Linker#staticsSnapshot} (matched by the
   * exact pretty Info name). The link itself must stand in every leg;
   * only descriptor publication may be refused.
   */
  private static Info linkOneConstructor(Map<String, Object> conId, String infoName) {
    Map<String, byte[]> jar = new HashMap<>();
    jar.put("hs/main/A.class", module("hs/main/A"));
    List<Object> bindings = List.of(
        Map.of("id", bindId("A", "entry"), "refs", List.of(bindId("A", "sX")),
            "kind", "function", "label", 0, "arity", 1,
            "arg_reps", List.of("int"), "result_reps", List.of("int")),
        Map.of("id", bindId("A", "sX"), "refs", List.of(), "kind", "static", "label", 0));
    List<Object> statics = List.of(
        Map.of("id", bindId("A", "sX"), "kind", "binding"));
    List<Object> cons = List.of(
        Map.of("id", conId, "tag", 1, "field_reps", List.of("int")));
    List<Object> defs = List.of(
        Map.of("id", bindId("A", "sX"), "con", conId, "args", List.of(
            Map.of("word", Long.toString(INT_BITS)))));
    byte[] manifest = Json.render(Map.ofEntries(
        Map.entry("format", "ghc-jvm-link"), Map.entry("version", 3),
        Map.entry("rts_abi", Abi.RTS_ABI), Map.entry("unit", "main"), Map.entry("module", "A"),
        Map.entry("class", "hs/main/A"), Map.entry("bindings", bindings),
        Map.entry("imports", List.of()), Map.entry("statics", statics),
        Map.entry("constructors", cons), Map.entry("static_defs", defs)))
        .getBytes(StandardCharsets.UTF_8);
    jar.put("hs/main/A.link.json", manifest);
    Linker linker;
    try {
      linker = new Linker(jar);
      linker.link("A", "entry", 1, List.of("int"), List.of("int"));
    } catch (Linker.Refused | Loader.Rejected | Json.Refused e) {
      throw new AssertionError("UnpackClosureCheck: con-desc linker leg refused: "
          + e.getMessage());
    }
    for (Object o : linker.staticsSnapshot()) {
      if (o instanceof Con c && infoName.equals(c.info.name)) {
        return c.info;
      }
    }
    throw new AssertionError(
        "UnpackClosureCheck: con-desc linker leg harvested no constructor " + infoName);
  }

  /** Positive: a linked descriptor is present and carries the exact bytes. */
  private static void expectLinkedDesc(String name, Info info, String desc) {
    Info.HeapInfo heap = info.heapInfo();
    check(name + " heap present", heap != null);
    check(name + " descriptor", descriptorEquals(heap.structAddr(), desc));
    check(name + " roundtrip",
        StackDecodeItbl.lookupImageByKey(heap.keyAddr()) != null
            && StackDecodeItbl.lookupImageByKey(heap.keyAddr()).structAddr
                == heap.structAddr());
  }

  /** Negative: link stands, but heapInfo() is unavailable and unpack refuses. */
  private static void expectNoLinkedDesc(String name, Info info) {
    check(name + " heap unavailable", info.heapInfo() == null);
    expectRefused(name + "-unpack", Con.make(info, new long[] {1}, new Object[0]),
        "without heap metadata");
  }

  /**
   * Real-linker con_desc publication triad: positive operator,
   * legitimate-{@code #} and titlecase-module identities publish the
   * exact pinned bytes; incomplete (empty unit/module) and corrupt
   * (colon-bearing unit, lowercase-initial module, dotted uppercase
   * name) identities refuse the descriptor only — the link stands,
   * {@code heapInfo()} stays unavailable, no derived fallback and no
   * fake unit is published. Regression: pre-fix the incomplete legs
   * derived a colon-less descriptor and the corrupt legs published
   * their encodable-but-unparseable descriptors verbatim.
   */
  private static void linkerConDesc() {
    expectLinkedDesc("linker-desc-operator",
        linkOneConstructor(conIdFull("main", "A", ":->.+"), "A.:->.+"), "main:A.:->.+");
    expectLinkedDesc("linker-desc-hash-tuple",
        linkOneConstructor(conIdFull("main", "A", "(,#)"), "A.(,#)"), "main:A.(,#)");
    expectLinkedDesc("linker-desc-hash-i",
        linkOneConstructor(conIdFull("main", "A", "I#"), "A.I#"), "main:A.I#");
    expectLinkedDesc("linker-desc-titlecase-module",
        linkOneConstructor(conIdFull("main", "\u01C5bc", "Pt"), "\u01C5bc.Pt"),
        "main:\u01C5bc.Pt");
    expectLinkedDesc("linker-desc-deep-module",
        linkOneConstructor(conIdFull("main", "A.B", "Deep"), "A.B.Deep"), "main:A.B.Deep");
    expectNoLinkedDesc("linker-desc-incomplete-unit",
        linkOneConstructor(conIdFull("", "A", "NoUnit"), "A.NoUnit"));
    expectNoLinkedDesc("linker-desc-incomplete-module",
        linkOneConstructor(conIdFull("main", "", "NoMod"), ".NoMod"));
    expectNoLinkedDesc("linker-desc-unit-colon",
        linkOneConstructor(conIdFull("ma:in", "A", "BadUnit"), "A.BadUnit"));
    expectNoLinkedDesc("linker-desc-module-lower",
        linkOneConstructor(conIdFull("main", "a", "BadMod"), "a.BadMod"));
    expectNoLinkedDesc("linker-desc-dotted-upper-name",
        linkOneConstructor(conIdFull("main", "A", "Foo.Bar"), "A.Foo.Bar"));
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: UnpackClosureCheck");
    }
    positives();
    tntcSurroundings();
    refusals();
    frozenness();
    heapGoldens();
    linkerBuilt();
    linkerConDesc();
    unavailable();
    try {
      UnpackClosureOps.unpack(null, new Object());
      throw new AssertionError("UnpackClosureCheck: null fiber admitted");
    } catch (NullPointerException expected) {
      checks++;
    }
    System.out.println("unpackclosure-cases " + checks);
  }
}
