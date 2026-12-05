// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.classfile.CodeBuilder;
import java.util.List;

/**
 * Eager nulling of dead reference JVM locals at loop backedges (Alpha.1 perf
 * lever 1: reference-slot last-use nulling).
 *
 * <p>Note [Eager ref-slot nulling]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A self-tail backedge parallel-copies the next-iteration arguments into the
 * loop parameters through fresh temporaries ({@code m.alloc} hands out
 * append-only slots, so a temporary is never aliased by any other local).
 * After the writeback the temporaries are dead in Haskell semantics, but
 * they stay live in the JVM local variable table until the method returns
 * or the slot is reused — so HotSpot OopMaps keep the (often large: thunks,
 * list spines, CAFs) values reachable across every later GC safepoint of a
 * long loop. Emitting {@code ACONST_NULL; ASTORE} for each reference
 * temporary right after its last read drops the duplicate reference at the
 * last use, with no semantic effect.
 *
 * <p>Soundness (why no live value is ever nulled):
 * <ul>
 *   <li>Only anonymous backedge temporaries are passed in: they are
 *       allocated after every loop parameter, bound to no binder key, and
 *       therefore unreadable by any later code (no scope map names them).</li>
 *   <li>Nulling runs after the temporary's last read (the writeback load)
 *       in straight-line code immediately before an unconditional
 *       {@code goto}: no branch merge and no exception handler can observe
 *       the slot between its last read and the null store ({@code aload} /
 *       {@code astore} / {@code aconst_null} never throw).</li>
 *   <li>Identity moves (no temporary: the value already lives in its
 *       destination) and word-lane temporaries (no heap reference) are
 *       skipped: the former keep their value in place, the latter carry no
 *       reference.</li>
 *   <li>On the fuel-exhaustion yield arm the method returns, so its whole
 *       frame (temporaries included) dies with it; nulling runs only on the
 *       continue path past the yield split.</li>
 * </ul>
 *
 * <p>Verification: {@code ACONST_NULL} + {@code ASTORE} verify under
 * {@code -Xverify:all} like any other reference store (the slot's LVT type
 * is unchanged), and every touched method still passes {@link
 * ghcjvm.rts.Loader#check}.
 */
public final class RefSlotNulling {
  private RefSlotNulling() {}

  /**
   * True when {@code temp} names a reference slot that must be nulled after
   * its last use. Null entries (identity moves: the value already lives in
   * its destination) and word-lane temporaries (no heap reference) are
   * never eligible, so callers can pass parallel-copy temporaries
   * verbatim.
   */
  public static boolean isNullEligible(Codegen.Local temp) {
    return temp != null && temp.ref();
  }

  /**
   * Emit {@code ACONST_NULL; ASTORE} for {@code temp}'s slot; a no-op for
   * ineligible entries (null or word lane). See Note [Eager ref-slot
   * nulling] for why the store is sound at backedge writeback points.
   */
  public static void nullOut(CodeBuilder cb, Codegen.Local temp) {
    if (!isNullEligible(temp)) {
      return;
    }
    cb.aconst_null();
    cb.astore(temp.slot());
  }

  /**
   * Null every eligible temporary in {@code temps} (parallel-copy
   * temporaries after their writeback loads). Null entries and word-lane
   * slots are skipped. A null or empty list emits nothing.
   */
  /*
   * Note [B3 bridge admission allocation]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The indexed walk below avoids the iterator a for-each loop would
   * allocate per backedge; nulling semantics are unchanged (see Note
   * [Eager ref-slot nulling]). Batch 129 re-verified this loop as the
   * allocation floor for the backedge path (see Note [B3 Compiler Lowering Perf]
   * in {@link ColdArmOutlining}): no collection, no descriptor, and no
   * iterator is built here.
   */
  public static void nullTemps(CodeBuilder cb, List<Codegen.Local> temps) {
    if (temps == null || temps.isEmpty()) {
      return;
    }
    for (int i = 0, n = temps.size(); i < n; i++) {
      nullOut(cb, temps.get(i));
    }
  }
}
