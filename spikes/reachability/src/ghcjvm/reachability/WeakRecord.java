// SPDX-License-Identifier: Apache-2.0
package ghcjvm.reachability;

/**
 * Weak/ephemeron record held as an administrative physical root.
 * Ordinary Java fields retain key/value/finalizer so host GC cannot
 * drop them before the semantic pass (HRP-007). They are not
 * {@link java.lang.ref.WeakReference}; that would be INADMISSIBLE as
 * ephemeron proof.
 */
public final class WeakRecord {
  public enum State {
    ACTIVE,
    CLEARED
  }

  private final String id;
  private final HeapObject key;
  private final HeapObject value;
  private final HeapObject finalizer;
  private State state = State.ACTIVE;
  private int clearCount = 0;
  private int finalizerScheduleCount = 0;

  public WeakRecord(String id, HeapObject key, HeapObject value, HeapObject finalizer) {
    this.id = id;
    this.key = key;
    this.value = value;
    this.finalizer = finalizer;
  }

  public String id() {
    return id;
  }

  public HeapObject key() {
    return key;
  }

  public HeapObject value() {
    return value;
  }

  public HeapObject finalizer() {
    return finalizer;
  }

  public State state() {
    return state;
  }

  public int clearCount() {
    return clearCount;
  }

  public int finalizerScheduleCount() {
    return finalizerScheduleCount;
  }

  public boolean semanticallyRetrievable() {
    return state == State.ACTIVE;
  }

  /** Exactly-once clear of an inactive-key record (HRP-005). */
  public void clearOnce() {
    if (state == State.CLEARED) {
      return;
    }
    state = State.CLEARED;
    clearCount++;
    if (finalizer != null) {
      finalizerScheduleCount++;
    }
  }

  /**
   * R7 defect for HRP-005: clear and schedule the finalizer AGAIN, with no
   * exactly-once guard. Exists only so the exactly-once assertion can be seen
   * to fail.
   *
   * <p>Note for reviewers: exactly-once is protected by TWO redundant guards --
   * this early return, and the caller's {@code state() == ACTIVE} test. Removing
   * either ALONE changes no behaviour, so neither is killable as a single-point
   * mutation. That is why this method, which removes both at once, exists.
   */
  public void clearRepeatForR7() {
    state = State.CLEARED;
    clearCount++;
    if (finalizer != null) {
      finalizerScheduleCount++;
    }
  }

  /**
   * R7 defect for S-1 / HRP-006: re-activate a cleared record. Clearing is
   * terminal in the correct configuration; this method exists only so the
   * remaining-cleared assertion can be seen to fail.
   */
  public void reactivateForR7() {
    state = State.ACTIVE;
  }
}
