// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * An evaluated constructor (ADR 0012 section 7).
 *
 * <p>Fields are final. The shape classes below cover up to two word fields and
 * up to four reference fields ({@code R3}, {@code R4}, {@code W1R2}, {@code
 * W2R1}, {@code W2R2}, {@code W2R3} alongside the older shapes); {@link ConN}
 * covers the rest. Word fields and reference fields are numbered separately,
 * each in declaration order.
 */
public abstract class Con {
  public final Info info;

  /**
   * True for linker-built static constructors (Goal 0028 compact seam).
   * Written once by the linker before publication, never mutated after;
   * copied (compacted or freshly allocated) constructors stay dynamic
   * ({@code false}) and share the same canonical {@link Info}. Only a
   * static constructor with zero GC pointers may elide copying
   * (pinned {@code Compact.cmm:271-280}, adopted by the graph writer).
   */
  public boolean guestStatic;

  /**
   * Owning compact region carrier once this constructor is copied into
   * one (Goal 0028 compact seam), else null. Written once at copy time
   * under the copy session, read by region-membership tracing
   * ({@code Con -> region -> members}); the edge points region-ward
   * only and creates no global roots. Volatile for safe publication of
   * the completed copy.
   */
  public volatile Object compactOwner;

  /**
   * Canonical empty reference payload, shared by every fieldless or
   * word-only constructor instead of a fresh zero-length array per
   * allocation (mirrors {@code Pap}/{@code Thunk}). Never mutated.
   */
  public static final Object[] EMPTY_REFS = new Object[0];

  /**
   * Canonical empty word payload, shared by every fieldless or
   * reference-only constructor. Never mutated.
   */
  public static final long[] EMPTY_WORDS = new long[0];

  /**
   * Anonymous nullary-constructor singletons, one per tag for
   * {@code 0 <= tag < 64}. Each entry is a {@link C0} whose descriptor
   * is anonymous ({@code name == null}, no heap descriptor) with
   * {@link #EMPTY_REFS}/{@link #EMPTY_WORDS} payloads, so {@link #of0}
   * allocates nothing on the hot tag-only paths (unboxed tuples and
   * tag-keyed fast paths in {@code rb-tree-map}/{@code nqueens}/
   * {@code thunk-sieve}/{@code json-parse-render}). The table is filled
   * once at class initialization and never mutated afterwards.
   */
  private static final Con[] OF0_CACHE;

  static {
    Con[] cache = new Con[64];
    for (int tag = 0; tag < cache.length; tag++) {
      cache[tag] = new C0(Info.constructor(null, tag, new byte[0]));
    }
    OF0_CACHE = cache;
  }

  protected Con(Info info) {
    this.info = info;
  }

  public final int tag() {
    return info.tag;
  }

  /** Number of reference (pointer) fields on this constructor. */
  public abstract int refCount();

  /** Number of word (non-pointer) fields on this constructor. */
  public abstract int wordCount();

  /**
   * Reference field {@code i}. Throws {@link IndexOutOfBoundsException}
   * when this shape carries no {@code i}-th reference.
   */
  public abstract Object ref(int i);

  /**
   * Word field {@code i}. Throws {@link IndexOutOfBoundsException} when
   * this shape carries no {@code i}-th word.
   */
  public abstract long word(int i);

  /** First reference field; throws when this shape carries none. */
  public Object ref0() {
    return ref(0);
  }

  /** Second reference field; throws when this shape carries fewer than two. */
  public Object ref1() {
    return ref(1);
  }

  /** First word field; throws when this shape carries none. */
  public long word0() {
    return word(0);
  }

  /** The shape classes, chosen by word and reference field counts. */
  public enum Shape { C0, W1, W2, R1, R2, R3, R4, W1R1, W1R2, W2R1, W2R2, W2R3, N }

  /** The one rule both the compiler and the linker use to pick a shape. */
  public static Shape shape(int words, int refs) {
    if (words == 0 && refs == 0) {
      return Shape.C0;
    }
    if (words == 1 && refs == 0) {
      return Shape.W1;
    }
    if (words == 2 && refs == 0) {
      return Shape.W2;
    }
    if (words == 0 && refs == 1) {
      return Shape.R1;
    }
    if (words == 0 && refs == 2) {
      return Shape.R2;
    }
    if (words == 0 && refs == 3) {
      return Shape.R3;
    }
    if (words == 0 && refs == 4) {
      return Shape.R4;
    }
    if (words == 1 && refs == 1) {
      return Shape.W1R1;
    }
    if (words == 1 && refs == 2) {
      return Shape.W1R2;
    }
    if (words == 2 && refs == 1) {
      return Shape.W2R1;
    }
    if (words == 2 && refs == 2) {
      return Shape.W2R2;
    }
    if (words == 2 && refs == 3) {
      return Shape.W2R3;
    }
    return Shape.N;
  }

  /**
   * Static-pointer hook: a {@code StaticPtr} closure carries its 16-byte
   * fingerprint in its first two word fields. Registration is idempotent
   * ({@code putIfAbsent}); the table owns no GC roots beyond the closures
   * themselves (INV-HEAP-002: the registered {@code Con} is already live).
   * The unit-qualified form ({@code ghc-internal:...}) matches too.
   */
  static void noteConstructed(Con c, long w0, long w1) {
    Info i = c.info;
    if (i != null && i.isStaticPtrCon) {
      MallocOps.registerStaticPtr(w0, w1, c);
    }
  }

  /**
   * Build a constructor of the shape its field counts select. An anonymous
   * nullary request (no name, no heap descriptor, no payload) aliases the
   * {@link #of0} singleton instead of minting a fresh {@link C0}, so
   * production {@code make} callers on tag-only paths allocate nothing;
   * named or heap-described nullaries keep their own carrier.
   */
  public static Con make(Info info, long[] w, Object[] r) {
    long[] words = (w == null || w.length == 0) ? EMPTY_WORDS : w;
    Object[] refs = (r == null || r.length == 0) ? EMPTY_REFS : r;
    if (words.length == 0
        && refs.length == 0
        && info != null
        && info.name == null
        && info.heapInfo() == null) {
      return of0(info.tag);
    }
    return switch (shape(words.length, refs.length)) {
      case C0 -> new C0(info);
      case W1 -> new W1(info, words[0]);
      case W2 -> new W2(info, words[0], words[1]);
      case R1 -> new R1(info, refs[0]);
      case R2 -> new R2(info, refs[0], refs[1]);
      case R3 -> new R3(info, refs[0], refs[1], refs[2]);
      case R4 -> new R4(info, refs[0], refs[1], refs[2], refs[3]);
      case W1R1 -> new W1R1(info, words[0], refs[0]);
      case W1R2 -> new W1R2(info, words[0], refs[0], refs[1]);
      case W2R1 -> new W2R1(info, words[0], words[1], refs[0]);
      case W2R2 -> new W2R2(info, words[0], words[1], refs[0], refs[1]);
      case W2R3 -> new W2R3(info, words[0], words[1], refs[0], refs[1], refs[2]);
      case N -> new ConN(info, words, refs);
    };
  }

  /**
   * Anonymous descriptor for the tag-keyed factories below: constructor
   * kind, the given tag, pointer lanes first (one {@link Abi#REP_REF}
   * per reference field) then word lanes (one {@link Abi#REP_WORD} per
   * word field), no semantic tags, no heap descriptor. Anonymous values
   * never replace linked constructors with canonical descriptors; they
   * serve tag-keyed fast paths that carry no static identity.
   */
  private static Info anonInfo(int tag, int refs, int words) {
    byte[] reps = new byte[refs + words];
    for (int i = 0; i < refs; i++) {
      reps[i] = Abi.REP_REF;
    }
    for (int i = 0; i < words; i++) {
      reps[refs + i] = Abi.REP_WORD;
    }
    return Info.constructor(null, tag, reps);
  }

  /**
   * Zero-allocation anonymous nullary constructor for
   * {@code 0 <= tag < 64} (the {@link #OF0_CACHE} singleton); a fresh
   * anonymous {@link C0} for tags outside the cache range.
   */
  public static Con of0(int tag) {
    if (tag >= 0 && tag < OF0_CACHE.length) {
      return OF0_CACHE[tag];
    }
    return new C0(anonInfo(tag, 0, 0));
  }

  /**
   * Anonymous constructor of the shape the field counts select. A
   * fieldless call routes to {@link #of0}, so
   * {@code of(tag, EMPTY_REFS, EMPTY_WORDS) == of0(tag)}. Null or
   * zero-length payloads canonicalize to {@link #EMPTY_REFS}/
   * {@link #EMPTY_WORDS}; non-empty payloads are referenced as given
   * for the specialized shapes and cloned for {@link ConN}.
   */
  public static Con of(int tag, Object[] refs, long[] words) {
    Object[] r = (refs == null || refs.length == 0) ? EMPTY_REFS : refs;
    long[] w = (words == null || words.length == 0) ? EMPTY_WORDS : words;
    if (r.length == 0 && w.length == 0) {
      return of0(tag);
    }
    return make(anonInfo(tag, r.length, w.length), w, r);
  }

  /** Anonymous one-reference constructor. */
  public static Con ofRef1(int tag, Object r0) {
    return new R1(anonInfo(tag, 1, 0), r0);
  }

  /** Anonymous two-reference constructor. */
  public static Con ofRef2(int tag, Object r0, Object r1) {
    return new R2(anonInfo(tag, 2, 0), r0, r1);
  }

  /** Anonymous three-reference constructor. */
  public static Con ofRef3(int tag, Object r0, Object r1, Object r2) {
    return new R3(anonInfo(tag, 3, 0), r0, r1, r2);
  }

  /** Anonymous four-reference constructor. */
  public static Con ofRef4(int tag, Object r0, Object r1, Object r2, Object r3) {
    return new R4(anonInfo(tag, 4, 0), r0, r1, r2, r3);
  }

  /** Anonymous one-word constructor. */
  public static Con ofWord1(int tag, long w0) {
    return new W1(anonInfo(tag, 0, 1), w0);
  }

  /** Anonymous two-word constructor. */
  public static Con ofWord2(int tag, long w0, long w1) {
    return new W2(anonInfo(tag, 0, 2), w0, w1);
  }

  /** Anonymous one-word plus one-reference constructor. */
  public static Con ofRef1Word1(int tag, Object r0, long w0) {
    return new W1R1(anonInfo(tag, 1, 1), w0, r0);
  }

  /** Anonymous one-word plus two-reference constructor. */
  public static Con ofRef2Word1(int tag, Object r0, Object r1, long w0) {
    return new W1R2(anonInfo(tag, 2, 1), w0, r0, r1);
  }

  /** Anonymous one-word plus two-reference constructor (word-first spelling). */
  public static Con ofWord1Ref2(int tag, long w0, Object r0, Object r1) {
    return new W1R2(anonInfo(tag, 2, 1), w0, r0, r1);
  }

  /** Anonymous two-word plus one-reference constructor. */
  public static Con ofWord2Ref1(int tag, long w0, long w1, Object r0) {
    return new W2R1(anonInfo(tag, 1, 2), w0, w1, r0);
  }

  /** Anonymous two-word plus two-reference constructor. */
  public static Con ofWord2Ref2(int tag, long w0, long w1, Object r0, Object r1) {
    return new W2R2(anonInfo(tag, 2, 2), w0, w1, r0, r1);
  }

  /** Anonymous two-word plus three-reference constructor. */
  public static Con ofWord2Ref3(
      int tag, long w0, long w1, Object r0, Object r1, Object r2) {
    return new W2R3(anonInfo(tag, 3, 2), w0, w1, r0, r1, r2);
  }

  /** No fields. */
  public static final class C0 extends Con {
    public C0(Info info) {
      super(info);
    }

    @Override
    public int refCount() {
      return 0;
    }

    @Override
    public int wordCount() {
      return 0;
    }

    @Override
    public Object ref(int i) {
      throw new IndexOutOfBoundsException("C0 carries no reference field " + i);
    }

    @Override
    public long word(int i) {
      throw new IndexOutOfBoundsException("C0 carries no word field " + i);
    }
  }

  /** One word field. */
  public static final class W1 extends Con {
    public final long w0;

    public W1(Info info, long w0) {
      super(info);
      this.w0 = w0;
    }

    @Override
    public int refCount() {
      return 0;
    }

    @Override
    public int wordCount() {
      return 1;
    }

    @Override
    public Object ref(int i) {
      throw new IndexOutOfBoundsException("W1 carries no reference field " + i);
    }

    @Override
    public long word(int i) {
      if (i == 0) {
        return w0;
      }
      throw new IndexOutOfBoundsException("W1 carries no word field " + i);
    }
  }

  /** Two word fields. */
  public static final class W2 extends Con {
    public final long w0;
    public final long w1;

    public W2(Info info, long w0, long w1) {
      super(info);
      this.w0 = w0;
      this.w1 = w1;
      noteConstructed(this, w0, w1);
    }

    @Override
    public int refCount() {
      return 0;
    }

    @Override
    public int wordCount() {
      return 2;
    }

    @Override
    public Object ref(int i) {
      throw new IndexOutOfBoundsException("W2 carries no reference field " + i);
    }

    @Override
    public long word(int i) {
      return switch (i) {
        case 0 -> w0;
        case 1 -> w1;
        default -> throw new IndexOutOfBoundsException("W2 carries no word field " + i);
      };
    }
  }

  /** One reference field. */
  public static final class R1 extends Con {
    public final Object r0;

    public R1(Info info, Object r0) {
      super(info);
      this.r0 = r0;
    }

    @Override
    public int refCount() {
      return 1;
    }

    @Override
    public int wordCount() {
      return 0;
    }

    @Override
    public Object ref(int i) {
      if (i == 0) {
        return r0;
      }
      throw new IndexOutOfBoundsException("R1 carries no reference field " + i);
    }

    @Override
    public long word(int i) {
      throw new IndexOutOfBoundsException("R1 carries no word field " + i);
    }
  }

  /** Two reference fields. */
  public static final class R2 extends Con {
    public final Object r0;
    public final Object r1;

    public R2(Info info, Object r0, Object r1) {
      super(info);
      this.r0 = r0;
      this.r1 = r1;
    }

    @Override
    public int refCount() {
      return 2;
    }

    @Override
    public int wordCount() {
      return 0;
    }

    @Override
    public Object ref(int i) {
      return switch (i) {
        case 0 -> r0;
        case 1 -> r1;
        default -> throw new IndexOutOfBoundsException("R2 carries no reference field " + i);
      };
    }

    @Override
    public long word(int i) {
      throw new IndexOutOfBoundsException("R2 carries no word field " + i);
    }
  }

  /** One word field and one reference field. */
  public static final class W1R1 extends Con {
    public final long w0;
    public final Object r0;

    public W1R1(Info info, long w0, Object r0) {
      super(info);
      this.w0 = w0;
      this.r0 = r0;
    }

    @Override
    public int refCount() {
      return 1;
    }

    @Override
    public int wordCount() {
      return 1;
    }

    @Override
    public Object ref(int i) {
      if (i == 0) {
        return r0;
      }
      throw new IndexOutOfBoundsException("W1R1 carries no reference field " + i);
    }

    @Override
    public long word(int i) {
      if (i == 0) {
        return w0;
      }
      throw new IndexOutOfBoundsException("W1R1 carries no word field " + i);
    }
  }

  /** Three reference fields. */
  public static final class R3 extends Con {
    public final Object r0;
    public final Object r1;
    public final Object r2;

    public R3(Info info, Object r0, Object r1, Object r2) {
      super(info);
      this.r0 = r0;
      this.r1 = r1;
      this.r2 = r2;
    }

    @Override
    public int refCount() {
      return 3;
    }

    @Override
    public int wordCount() {
      return 0;
    }

    @Override
    public Object ref(int i) {
      return switch (i) {
        case 0 -> r0;
        case 1 -> r1;
        case 2 -> r2;
        default -> throw new IndexOutOfBoundsException("R3 carries no reference field " + i);
      };
    }

    @Override
    public long word(int i) {
      throw new IndexOutOfBoundsException("R3 carries no word field " + i);
    }
  }

  /** Four reference fields. */
  public static final class R4 extends Con {
    public final Object r0;
    public final Object r1;
    public final Object r2;
    public final Object r3;

    public R4(Info info, Object r0, Object r1, Object r2, Object r3) {
      super(info);
      this.r0 = r0;
      this.r1 = r1;
      this.r2 = r2;
      this.r3 = r3;
    }

    @Override
    public int refCount() {
      return 4;
    }

    @Override
    public int wordCount() {
      return 0;
    }

    @Override
    public Object ref(int i) {
      return switch (i) {
        case 0 -> r0;
        case 1 -> r1;
        case 2 -> r2;
        case 3 -> r3;
        default -> throw new IndexOutOfBoundsException("R4 carries no reference field " + i);
      };
    }

    @Override
    public long word(int i) {
      throw new IndexOutOfBoundsException("R4 carries no word field " + i);
    }
  }

  /** One word field and two reference fields. */
  public static final class W1R2 extends Con {
    public final long w0;
    public final Object r0;
    public final Object r1;

    public W1R2(Info info, long w0, Object r0, Object r1) {
      super(info);
      this.w0 = w0;
      this.r0 = r0;
      this.r1 = r1;
    }

    @Override
    public int refCount() {
      return 2;
    }

    @Override
    public int wordCount() {
      return 1;
    }

    @Override
    public Object ref(int i) {
      return switch (i) {
        case 0 -> r0;
        case 1 -> r1;
        default -> throw new IndexOutOfBoundsException("W1R2 carries no reference field " + i);
      };
    }

    @Override
    public long word(int i) {
      if (i == 0) {
        return w0;
      }
      throw new IndexOutOfBoundsException("W1R2 carries no word field " + i);
    }
  }

  /** Two word fields and one reference field. */
  public static final class W2R1 extends Con {
    public final long w0;
    public final long w1;
    public final Object r0;

    public W2R1(Info info, long w0, long w1, Object r0) {
      super(info);
      this.w0 = w0;
      this.w1 = w1;
      this.r0 = r0;
      noteConstructed(this, w0, w1);
    }

    @Override
    public int refCount() {
      return 1;
    }

    @Override
    public int wordCount() {
      return 2;
    }

    @Override
    public Object ref(int i) {
      if (i == 0) {
        return r0;
      }
      throw new IndexOutOfBoundsException("W2R1 carries no reference field " + i);
    }

    @Override
    public long word(int i) {
      return switch (i) {
        case 0 -> w0;
        case 1 -> w1;
        default -> throw new IndexOutOfBoundsException("W2R1 carries no word field " + i);
      };
    }
  }

  /** Two word fields and two reference fields. */
  public static final class W2R2 extends Con {
    public final long w0;
    public final long w1;
    public final Object r0;
    public final Object r1;

    public W2R2(Info info, long w0, long w1, Object r0, Object r1) {
      super(info);
      this.w0 = w0;
      this.w1 = w1;
      this.r0 = r0;
      this.r1 = r1;
      noteConstructed(this, w0, w1);
    }

    @Override
    public int refCount() {
      return 2;
    }

    @Override
    public int wordCount() {
      return 2;
    }

    @Override
    public Object ref(int i) {
      return switch (i) {
        case 0 -> r0;
        case 1 -> r1;
        default -> throw new IndexOutOfBoundsException("W2R2 carries no reference field " + i);
      };
    }

    @Override
    public long word(int i) {
      return switch (i) {
        case 0 -> w0;
        case 1 -> w1;
        default -> throw new IndexOutOfBoundsException("W2R2 carries no word field " + i);
      };
    }
  }

  /** Two word fields and three reference fields. */
  public static final class W2R3 extends Con {
    public final long w0;
    public final long w1;
    public final Object r0;
    public final Object r1;
    public final Object r2;

    public W2R3(Info info, long w0, long w1, Object r0, Object r1, Object r2) {
      super(info);
      this.w0 = w0;
      this.w1 = w1;
      this.r0 = r0;
      this.r1 = r1;
      this.r2 = r2;
      noteConstructed(this, w0, w1);
    }

    @Override
    public int refCount() {
      return 3;
    }

    @Override
    public int wordCount() {
      return 2;
    }

    @Override
    public Object ref(int i) {
      return switch (i) {
        case 0 -> r0;
        case 1 -> r1;
        case 2 -> r2;
        default -> throw new IndexOutOfBoundsException("W2R3 carries no reference field " + i);
      };
    }

    @Override
    public long word(int i) {
      return switch (i) {
        case 0 -> w0;
        case 1 -> w1;
        default -> throw new IndexOutOfBoundsException("W2R3 carries no word field " + i);
      };
    }
  }

  /** Any other shape. The arrays are never written after construction. */
  public static final class ConN extends Con {
    private final long[] w;
    private final Object[] r;

    public ConN(Info info, long[] w, Object[] r) {
      super(info);
      this.w = (w == null || w.length == 0) ? EMPTY_WORDS : w.clone();
      this.r = (r == null || r.length == 0) ? EMPTY_REFS : r.clone();
      if (this.w.length >= 2) {
        noteConstructed(this, this.w[0], this.w[1]);
      }
    }

    public long w(int i) {
      return w[i];
    }

    public Object r(int i) {
      return r[i];
    }

    @Override
    public int refCount() {
      return r.length;
    }

    @Override
    public int wordCount() {
      return w.length;
    }

    @Override
    public Object ref(int i) {
      return r[i];
    }

    @Override
    public long word(int i) {
      return w[i];
    }
  }

  /**
   * W12-0/W12-5 canonical {@code GHC.Internal.Types.I#} boxing seam; W12-5 wires
   * the {@code INTLIKE} ({@code -128..255}) per-descriptor static table.
   */
  public static Con boxInt(Info info, long w0) {
    return new W1(info, w0);
  }

  /**
   * W12-0/W12-5 canonical {@code GHC.Internal.Types.C#} boxing seam; W12-5 wires
   * the {@code CHARLIKE} ({@code 0..255}) per-descriptor static table.
   */
  public static Con boxChar(Info info, long w0) {
    return new W1(info, w0);
  }
}
