// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * An immutable descriptor of an entry point, return point, join-point block,
 * constructor or stop frame (ADR 0012 section 1).
 *
 * <p>Every field is final and set in the constructor, so an Info is safely
 * published once constructed.
 */
public final class Info {
  /** The Code instance holding the block; null for a constructor. */
  public final Code code;
  /** The block label within {@link #code}. */
  public final int label;
  /** One of the Abi kind constants. */
  public final int kind;
  /** A diagnostic name: the JSTG identity rendered for people. */
  public final String name;
  /** Word-lane registers the block reads on entry. */
  public final int wordArgs;
  /** Reference-lane registers the block reads on entry. */
  public final int refArgs;
  /** Word slots of the frame, for a return point. */
  public final int wordSlots;
  /** Reference slots of the frame, excluding the Info itself. */
  public final int refSlots;
  /** The constructor tag, from 1; 0 for other kinds. */
  public final int tag;
  /** A constructor's field representations, in field order; empty otherwise. */
  private final byte[] fieldReps;

  public Info(
      Code code,
      int label,
      int kind,
      String name,
      int wordArgs,
      int refArgs,
      int wordSlots,
      int refSlots,
      int tag,
      byte[] fieldReps) {
    this.code = code;
    this.label = label;
    this.kind = kind;
    this.name = name;
    this.wordArgs = wordArgs;
    this.refArgs = refArgs;
    this.wordSlots = wordSlots;
    this.refSlots = refSlots;
    this.tag = tag;
    this.fieldReps = fieldReps.clone();
  }

  /** A block descriptor. */
  public static Info block(Code code, int label, int kind, String name, int wordArgs, int refArgs, int wordSlots, int refSlots) {
    return new Info(code, label, kind, name, wordArgs, refArgs, wordSlots, refSlots, 0, new byte[0]);
  }

  /** A constructor descriptor. */
  public static Info constructor(String name, int tag, byte[] fieldReps) {
    return new Info(null, 0, Abi.CONSTRUCTOR, name, 0, 0, 0, 0, tag, fieldReps);
  }

  /** A thunk entry descriptor (Goal 0006). */
  public static Info thunk(Code code, int label, String name) {
    return new Info(code, label, Abi.THUNK, name, 0, 0, 0, 0, 0, new byte[0]);
  }

  /**
   * Runtime re-enter descriptor for RC-2 option A (W0.7). Install into
   * {@link Fiber#next} before {@link Fiber#park}.
   */
  public static Info reEnter() {
    return ReEnter.frame();
  }

  public int fieldCount() {
    return fieldReps.length;
  }

  public byte fieldRep(int i) {
    return fieldReps[i];
  }

  @Override
  public String toString() {
    return name;
  }
}
