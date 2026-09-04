// SPDX-License-Identifier: Apache-2.0
package ghcjvm.reachability;

/**
 * R7 defect switches. {@code FREEZE-CRITERIA} R7: "Every new assertion must be
 * shown to FAIL when the defect it guards is deliberately reintroduced, then
 * restored. An assertion never observed failing is not yet a test."
 *
 * <p>Each constant names one deliberate defect of the shipped tracer. Every one
 * of them is exercised by {@code HrpMain --reintroduce-admin-roots}, which
 * asserts that the row it targets FAILS and reports {@code r7_unseen}. A switch
 * that stops making its row fail is itself a suite failure.
 *
 * <p>These are injected as data, never by editing the shipped path: the shipped
 * path is the empty set.
 */
public enum Defect {
  /**
   * Blunt R7 control retained from the original spike: seed the whole of
   * {@link Heap#adminRetained()} (the entire registry plus every weak field)
   * into the initial mark set. Targets HRP-004. Kept because it is the control
   * the frozen evidence cites; {@link #ADMIN_ROOTS_IN_MARK_SET} is the sharp
   * version.
   */
  ADMIN_ROOTS_SEMANTIC,

  /**
   * Seed only {@link Heap#adminRoots()} -- the declared administrative physical
   * roots of REACHABILITY-AND-GC.md section 3 -- into the initial mark set.
   * Targets HRP-004(a): the administrative object becomes semantically live.
   */
  ADMIN_ROOTS_IN_MARK_SET,

  /**
   * {@code traceStrong} follows {@link EdgeKind#ADMIN_ONLY} edges as if they
   * were {@link EdgeKind#STRONG}. Targets HRP-004(b): a live continuation's
   * administrative reference to its resource wrongly keeps the resource alive.
   */
  FOLLOW_ADMIN_EDGES_AS_STRONG,

  /**
   * Weak-record key/value/finalizer fields are seeded as semantic roots.
   * Targets HRP-002: the record's own physical fields make its cycle live.
   */
  WEAK_FIELDS_ARE_SEMANTIC_ROOTS,

  /** The weak value is never traced. Targets HRP-001. */
  DROP_VALUE_ACTIVATION,

  /**
   * The finalizer is never traced. Targets HRP-A09. Survived the HRP-001..010
   * suite as shipped only by accident (it drove the pass past the round cap);
   * with the fixed-point progress test corrected it is invisible without an
   * assertion that the finalizer was activated.
   */
  DROP_FINALIZER_ACTIVATION,

  /**
   * Revert of commit dc46016: the pre-A-09 literal reading of section 5,
   * {@code key marked && value not marked}, with the finalizer activation
   * inside that anti-monotone guard. Targets HRP-A09.
   */
  LITERAL_VALUE_ONLY_GUARD,

  /**
   * Enumerate the weak list back to front. Not a defect of the specification --
   * section 5 fixes no enumeration order, so this is a CONFORMING order, which
   * is exactly why HRP-A09 uses it to test confluence. It is also a genuine R7
   * control for HRP-003, whose one-pass falsifier depends on the list order.
   */
  REVERSE_WEAK_ORDER,

  /** One weak-list scan only: the "one-pass algorithm". Targets HRP-003. */
  SINGLE_WEAK_SCAN,

  /** Inactive-key records are never cleared. Targets HRP-002 and HRP-005. */
  NEVER_CLEAR,

  /**
   * Clearing an inactive-key record schedules its finalizer again on every
   * pass. Targets HRP-005 ("stale mark or repeated finalization").
   */
  REPEAT_FINALIZATION,

  /**
   * The weak loop stops skipping CLEARED records, so a cleared record whose key
   * becomes live again still activates its value. Section 5 quantifies over
   * {@code allActiveWeakRecords}; this drops "active". Targets HRP-006.
   */
  PROCESS_CLEARED_RECORDS,

  /**
   * A cleared record whose key is later marked becomes retrievable again.
   * Targets HRP-006 against S-1 ("clearing is terminal").
   */
  REACTIVATE_CLEARED_IF_KEY_MARKED,

  /** The UNCLASSIFIED edge check is skipped. Targets HRP-010. */
  IGNORE_UNCLASSIFIED,

  /** The fixed-point round cap is not enforced. Targets HRP-009. */
  NO_ROUND_CAP,

  /** The object cap is not enforced. Targets HRP-009. */
  NO_OBJECT_CAP,

  /**
   * The heap stops administratively retaining its objects and weak records.
   * Targets HRP-007 and HRP-008.
   *
   * <p>HONEST BOUND. This models the ABSENCE of administrative retention; it
   * does not and cannot exhibit the host collector reclaiming a strongly held
   * object. Under the FREEZE-CRITERIA prohibition on {@code
   * java.lang.ref.WeakReference} the tracer has no admissible way to observe a
   * real host-GC loss, so HRP-007 and HRP-008 remain STRUCTURAL arguments on the
   * tracer side. See README.md and the HRP-007/HRP-008 javadoc in HrpCases.
   */
  DROP_ADMIN_RETENTION
}
