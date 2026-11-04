// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * An evaluated constructor (ADR 0012 section 7).
 *
 * <p>Fields are final. The shape classes below cover up to two word fields and
 * two reference fields; {@link ConN} covers the rest. Word fields and
 * reference fields are numbered separately, each in declaration order.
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

  protected Con(Info info) {
    this.info = info;
  }

  public final int tag() {
    return info.tag;
  }

  /** The shape classes, chosen by word and reference field counts. */
  public enum Shape { C0, W1, W2, R1, R2, W1R1, N }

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
    if (words == 1 && refs == 1) {
      return Shape.W1R1;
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
    if (i == null) {
      return;
    }
    String n = i.name;
    if ("GHC.Internal.StaticPtr.StaticPtr".equals(n)
        || (n != null && n.endsWith(":GHC.Internal.StaticPtr.StaticPtr"))) {
      MallocOps.registerStaticPtr(w0, w1, c);
    }
  }

  /** Build a constructor of the shape its field counts select. */
  public static Con make(Info info, long[] w, Object[] r) {
    return switch (shape(w.length, r.length)) {
      case C0 -> new C0(info);
      case W1 -> new W1(info, w[0]);
      case W2 -> new W2(info, w[0], w[1]);
      case R1 -> new R1(info, r[0]);
      case R2 -> new R2(info, r[0], r[1]);
      case W1R1 -> new W1R1(info, w[0], r[0]);
      case N -> new ConN(info, w, r);
    };
  }

  /** No fields. */
  public static final class C0 extends Con {
    public C0(Info info) {
      super(info);
    }
  }

  /** One word field. */
  public static final class W1 extends Con {
    public final long w0;

    public W1(Info info, long w0) {
      super(info);
      this.w0 = w0;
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
  }

  /** One reference field. */
  public static final class R1 extends Con {
    public final Object r0;

    public R1(Info info, Object r0) {
      super(info);
      this.r0 = r0;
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
  }

  /** Any other shape. The arrays are never written after construction. */
  public static final class ConN extends Con {
    private final long[] w;
    private final Object[] r;

    public ConN(Info info, long[] w, Object[] r) {
      super(info);
      this.w = w.clone();
      this.r = r.clone();
      if (w.length >= 2) {
        noteConstructed(this, w[0], w[1]);
      }
    }

    public long w(int i) {
      return w[i];
    }

    public Object r(int i) {
      return r[i];
    }
  }
}
