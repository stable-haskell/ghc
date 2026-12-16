// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Strong per-member compact-region owners (Goal 0028 compact seam, W12 fix).
 *
 * <p>Each nested class extends exactly one {@link Con} shape ({@link Con.C0}
 * through {@link Con.ConN}) with a single additional field, a {@code
 * volatile} strong reference to the owning region carrier. The copy session
 * ({@link CompactCopySession}) builds every region copy through {@link
 * Con#makeOwned}, so each copied member retains {@code CompactRegion ->
 * CompactGraphStorage -> all sibling members} across arbitrary {@code
 * System.gc()} cycles for as long as ANY member (or the region) is
 * reachable, and the whole {@code {region, storage, members}} cycle is
 * collected in one pass once nothing roots it.
 *
 * <p>Zero overhead for ordinary programs: {@link Con} itself keeps exactly
 * one instance field ({@code info}), and normal allocation paths ({@link
 * Con#make}, {@link Con#boxInt}, {@link Con#boxChar}, {@link Con#of0}) never
 * load or instantiate this class, so HotSpot CHA keeps the base shapes
 * monomorphic leaf classes with their 16-24B layout.
 */
final class CompactOwned {
  private CompactOwned() {}

  /*
   * See Note [B3 Compact-Frame Hot-Path Budget] in {@link
   * AnnotateStackFrame}: the shared-box fresh carrier below is the one
   * hoisted builder shared by {@link Con#makeOwned} and {@link
   * CompactGraphStorage#addMember}, so no per-member path repeats the
   * payload copy inline.
   */

  /**
   * Fresh region carrier for a shared {@code INTLIKE}/{@code CHARLIKE} cache
   * entry: the same payload as {@code box} with the given owner edge, so
   * shared boxes stay pristine (never owned, never marked) while every
   * copied member is a distinct owned carrier.
   */
  static Con freshBoxFor(Con.W1 box, Object owner) {
    if (box == null) {
      throw new NullPointerException("freshBoxFor box");
    }
    // A plain Con.W1 would park the owner edge in Con's weak side table, so
    // the member would not retain its region (the W12 strong-owner rule
    // above); mint the strong CompactOwned.W1 carrier instead.
    return new CompactOwned.W1(box.info, box.w0, owner);
  }

  /**
   * Whether {@code candidate} is a region copy: a constructor whose {@link
   * Con#compactOwner()} edge is set. Null-safe; originals read null.
   */
  static boolean isOwned(Object candidate) {
    return candidate instanceof Con con && con.compactOwner() != null;
  }

  /** Nullary region copy; the 16B {@link Con.C0} shape plus one owner edge. */
  static final class C0 extends Con.C0 {
    private volatile Object owner;

    C0(Info info, Object owner) {
      super(info);
      this.owner = owner;
    }

    @Override
    public Object compactOwner() {
      return owner;
    }

    @Override
    public void setCompactOwner(Object region) {
      owner = region;
    }
  }

  /** One-word region copy; the 24B {@link Con.W1} shape plus one owner edge. */
  static final class W1 extends Con.W1 {
    private volatile Object owner;

    W1(Info info, long w0, Object owner) {
      super(info, w0);
      this.owner = owner;
    }

    @Override
    public Object compactOwner() {
      return owner;
    }

    @Override
    public void setCompactOwner(Object region) {
      owner = region;
    }
  }

  /** Two-word region copy. */
  static final class W2 extends Con.W2 {
    private volatile Object owner;

    W2(Info info, long w0, long w1, Object owner) {
      super(info, w0, w1);
      this.owner = owner;
    }

    @Override
    public Object compactOwner() {
      return owner;
    }

    @Override
    public void setCompactOwner(Object region) {
      owner = region;
    }
  }

  /** One-reference region copy; the 16B {@link Con.R1} shape plus one owner edge. */
  static final class R1 extends Con.R1 {
    private volatile Object owner;

    R1(Info info, Object r0, Object owner) {
      super(info, r0);
      this.owner = owner;
    }

    @Override
    public Object compactOwner() {
      return owner;
    }

    @Override
    public void setCompactOwner(Object region) {
      owner = region;
    }
  }

  /** Two-reference region copy; the 24B {@link Con.R2} shape plus one owner edge. */
  static final class R2 extends Con.R2 {
    private volatile Object owner;

    R2(Info info, Object r0, Object r1, Object owner) {
      super(info, r0, r1);
      this.owner = owner;
    }

    @Override
    public Object compactOwner() {
      return owner;
    }

    @Override
    public void setCompactOwner(Object region) {
      owner = region;
    }
  }

  /** Three-reference region copy. */
  static final class R3 extends Con.R3 {
    private volatile Object owner;

    R3(Info info, Object r0, Object r1, Object r2, Object owner) {
      super(info, r0, r1, r2);
      this.owner = owner;
    }

    @Override
    public Object compactOwner() {
      return owner;
    }

    @Override
    public void setCompactOwner(Object region) {
      owner = region;
    }
  }

  /** Four-reference region copy. */
  static final class R4 extends Con.R4 {
    private volatile Object owner;

    R4(Info info, Object r0, Object r1, Object r2, Object r3, Object owner) {
      super(info, r0, r1, r2, r3);
      this.owner = owner;
    }

    @Override
    public Object compactOwner() {
      return owner;
    }

    @Override
    public void setCompactOwner(Object region) {
      owner = region;
    }
  }

  /** One-word plus one-reference region copy. */
  static final class W1R1 extends Con.W1R1 {
    private volatile Object owner;

    W1R1(Info info, long w0, Object r0, Object owner) {
      super(info, w0, r0);
      this.owner = owner;
    }

    @Override
    public Object compactOwner() {
      return owner;
    }

    @Override
    public void setCompactOwner(Object region) {
      owner = region;
    }
  }

  /** One-word plus two-reference region copy. */
  static final class W1R2 extends Con.W1R2 {
    private volatile Object owner;

    W1R2(Info info, long w0, Object r0, Object r1, Object owner) {
      super(info, w0, r0, r1);
      this.owner = owner;
    }

    @Override
    public Object compactOwner() {
      return owner;
    }

    @Override
    public void setCompactOwner(Object region) {
      owner = region;
    }
  }

  /** Two-word plus one-reference region copy. */
  static final class W2R1 extends Con.W2R1 {
    private volatile Object owner;

    W2R1(Info info, long w0, long w1, Object r0, Object owner) {
      super(info, w0, w1, r0);
      this.owner = owner;
    }

    @Override
    public Object compactOwner() {
      return owner;
    }

    @Override
    public void setCompactOwner(Object region) {
      owner = region;
    }
  }

  /** Two-word plus two-reference region copy. */
  static final class W2R2 extends Con.W2R2 {
    private volatile Object owner;

    W2R2(Info info, long w0, long w1, Object r0, Object r1, Object owner) {
      super(info, w0, w1, r0, r1);
      this.owner = owner;
    }

    @Override
    public Object compactOwner() {
      return owner;
    }

    @Override
    public void setCompactOwner(Object region) {
      owner = region;
    }
  }

  /** Two-word plus three-reference region copy. */
  static final class W2R3 extends Con.W2R3 {
    private volatile Object owner;

    W2R3(Info info, long w0, long w1, Object r0, Object r1, Object r2, Object owner) {
      super(info, w0, w1, r0, r1, r2);
      this.owner = owner;
    }

    @Override
    public Object compactOwner() {
      return owner;
    }

    @Override
    public void setCompactOwner(Object region) {
      owner = region;
    }
  }

  /** Three-word plus one-reference region copy (W25). */
  static final class W3R1 extends Con.W3R1 {
    private volatile Object owner;

    W3R1(Info info, long w0, long w1, long w2, Object r0, Object owner) {
      super(info, w0, w1, w2, r0);
      this.owner = owner;
    }

    @Override
    public Object compactOwner() {
      return owner;
    }

    @Override
    public void setCompactOwner(Object region) {
      owner = region;
    }
  }

  /** Five-reference region copy (W25). */
  static final class R5 extends Con.R5 {
    private volatile Object owner;

    R5(Info info, Object r0, Object r1, Object r2, Object r3, Object r4, Object owner) {
      super(info, r0, r1, r2, r3, r4);
      this.owner = owner;
    }

    @Override
    public Object compactOwner() {
      return owner;
    }

    @Override
    public void setCompactOwner(Object region) {
      owner = region;
    }
  }

  /** Six-reference region copy (W25). */
  static final class R6 extends Con.R6 {
    private volatile Object owner;

    R6(Info info, Object r0, Object r1, Object r2, Object r3, Object r4, Object r5,
        Object owner) {
      super(info, r0, r1, r2, r3, r4, r5);
      this.owner = owner;
    }

    @Override
    public Object compactOwner() {
      return owner;
    }

    @Override
    public void setCompactOwner(Object region) {
      owner = region;
    }
  }

  /** Seven-reference region copy (W25). */
  static final class R7 extends Con.R7 {
    private volatile Object owner;

    R7(Info info, Object r0, Object r1, Object r2, Object r3, Object r4, Object r5,
        Object r6, Object owner) {
      super(info, r0, r1, r2, r3, r4, r5, r6);
      this.owner = owner;
    }

    @Override
    public Object compactOwner() {
      return owner;
    }

    @Override
    public void setCompactOwner(Object region) {
      owner = region;
    }
  }

  /** Eight-reference region copy (W25). */
  static final class R8 extends Con.R8 {
    private volatile Object owner;

    R8(Info info, Object r0, Object r1, Object r2, Object r3, Object r4, Object r5,
        Object r6, Object r7, Object owner) {
      super(info, r0, r1, r2, r3, r4, r5, r6, r7);
      this.owner = owner;
    }

    @Override
    public Object compactOwner() {
      return owner;
    }

    @Override
    public void setCompactOwner(Object region) {
      owner = region;
    }
  }

  /** General-shape region copy. */
  static final class ConN extends Con.ConN {
    private volatile Object owner;

    ConN(Info info, long[] w, Object[] r, Object owner) {
      super(info, w, r);
      this.owner = owner;
    }

    @Override
    public Object compactOwner() {
      return owner;
    }

    @Override
    public void setCompactOwner(Object region) {
      owner = region;
    }
  }
}
