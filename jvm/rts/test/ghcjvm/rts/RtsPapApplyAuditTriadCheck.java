// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * RTS PAP/apply audit triad (lane {@code rts-pap-apply-audit}).
 *
 * <p>Pins two audit repairs in the owned PAP/constructor surface:
 *
 * <ul>
 *   <li>Fail-closed descriptor safety: the anonymous tag-keyed {@link Con}
 *       factories ({@link Con#of0}, {@link Con#of}, {@code ofRef*} / {@code
 *       ofWord*}) refused no tag, so {@code of0(-1)} silently minted a
 *       constructor whose {@code tag()} violates the documented {@code >= 0}
 *       domain ({@link Info#tag}, {@code of0} requires {@code 0 <= tag}).
 *       The single choke point ({@code Con.anonInfo}) now refuses {@code tag
 *       < 0} with {@link IllegalArgumentException}. The regression legs below
 *       fail on the pre-fix code (a corrupt {@code tag() == -1} value is
 *       minted) and pass after.
 *   <li>Canonical {@code Note} anchor hygiene: the {@code Note [W42 Pap
 *       Saturation Fast Path]} reference in {@code Pap.enterFromStack} used a
 *       lowercase {@code see Note}, which the quality linter parses as a
 *       second definition ({@code note-duplicate} for {@code Pap.java}); it
 *       now uses the canonical {@code See Note} form. The lint leg lives in
 *       the Python triad ({@code
 *       tests/foundation/test_rts_pap_apply_audit_triad.py}), which asserts
 *       zero {@code note-duplicate} findings for the owned files.
 * </ul>
 *
 * <p>INV-QUAL-007 mapping (all legs live in this module):
 *
 * <ul>
 *   <li>regression: negative tags are refused by every anonymous factory
 *       (pre-fix code mints {@code tag() == -1} instead of throwing);
 *   <li>positive (+): valid boundary tags and shapes keep exact behavior
 *       (cache identity for {@code 0..63}, fresh carriers above, shape
 *       selection, payloads, tags, plus an end-to-end flat-PAP saturate);
 *   <li>negative (-): malformed inputs refuse deterministically (negative
 *       tags, null lanes, mismatched reps, formal-0 function values,
 *       zero-arity PAP construction).
 * </ul>
 */
public final class RtsPapApplyAuditTriadCheck {
  private RtsPapApplyAuditTriadCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    } else {
      passed++;
    }
  }

  private static void checkRefused(String name, Runnable r) {
    try {
      r.run();
      check(name, false, "expected IllegalArgumentException, nothing thrown");
    } catch (IllegalArgumentException e) {
      check(name, true, "");
    } catch (Throwable t) {
      check(name, false, "wrong refusal: " + t);
    }
  }

  private static final class Done extends Code {
    final Info self;

    Done(String name, int wordArgs, int refArgs, int formalArity) {
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, wordArgs, refArgs, formalArity, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  public static void main(String[] args) {
    // Regression: negative tags refuse (pre-fix: silently minted tag -1).
    checkRefused("pap-apply-audit-neg-of0", () -> Con.of0(-1));
    checkRefused("pap-apply-audit-neg-of-fieldless",
        () -> Con.of(-1, new Object[0], new long[0]));
    checkRefused("pap-apply-audit-neg-of-shaped",
        () -> Con.of(-1, new Object[] {new Object()}, new long[] {7L}));
    checkRefused("pap-apply-audit-neg-ofRef1", () -> Con.ofRef1(-3, new Object()));
    checkRefused("pap-apply-audit-neg-ofWord1", () -> Con.ofWord1(-128, 1L));
    checkRefused("pap-apply-audit-neg-ofWord2", () -> Con.ofWord2(-9, 1L, 2L));
    checkRefused("pap-apply-audit-neg-ofRef2",
        () -> Con.ofRef2(-2, new Object(), new Object()));

    // Positive: valid boundary tags keep exact behavior.
    Con z0a = Con.of0(0);
    Con z0b = Con.of0(0);
    check("pap-apply-audit-of0-singleton", z0a == z0b && z0a.tag() == 0,
        "identity=" + (z0a == z0b) + " tag=" + z0a.tag());
    Con z63a = Con.of0(63);
    Con z63b = Con.of0(63);
    check("pap-apply-audit-of0-cache-top", z63a == z63b && z63a.tag() == 63,
        "identity=" + (z63a == z63b) + " tag=" + z63a.tag());
    Con z64a = Con.of0(64);
    Con z64b = Con.of0(64);
    check("pap-apply-audit-of0-above-cache-fresh",
        z64a != z64b && z64a.tag() == 64 && z64b.tag() == 64,
        "fresh carriers with tag 64");
    Object r0 = new Object();
    Con r1 = Con.of(5, new Object[] {r0}, new long[0]);
    check("pap-apply-audit-of-shaped-r1",
        r1 instanceof Con.R1 && r1.tag() == 5 && r1.refCount() == 1 && r1.ref(0) == r0,
        r1.getClass().getSimpleName() + " tag=" + r1.tag());
    Con w1 = Con.of(7, new Object[0], new long[] {42L});
    check("pap-apply-audit-of-shaped-w1",
        w1 instanceof Con.W1 && w1.tag() == 7 && w1.wordCount() == 1 && w1.word(0) == 42L,
        w1.getClass().getSimpleName() + " tag=" + w1.tag());
    Info ctorInfo = Info.constructor("audit:T", 9, new byte[] {Abi.REP_REF, Abi.REP_INT});
    Con made = Con.make(ctorInfo, new long[] {3L}, new Object[] {r0});
    check("pap-apply-audit-make-named",
        made.tag() == 9 && made.info == ctorInfo && made.word(0) == 3L && made.ref(0) == r0,
        "tag=" + made.tag());

    // Positive: flat-PAP end-to-end saturation is unaffected by the audit.
    Done done = new Done("audit:id", 1, 0, 1);
    Pap fn = Pap.ofFunction(done.self);
    Object sat = fn.applyWord(11L);
    check("pap-apply-audit-flat-saturate",
        sat instanceof Pap.Saturated s
            && s.fun() == done.self
            && s.words().length == 1
            && s.words()[0] == 11L,
        String.valueOf(sat));
    byte[] repsA = Pap.canonicalReps(0, 1);
    byte[] repsB = Pap.canonicalReps(0, 1);
    check("pap-apply-audit-canonical-reps-shared", repsA == repsB, "shared instance");

    // Negative: malformed inputs refuse deterministically.
    checkRefused("pap-apply-audit-ofN-null-words",
        () -> Pap.ofN(Pap.descriptor("audit/pap"), done.self, null, new Object[0],
            new byte[0], 1));
    checkRefused("pap-apply-audit-ofN-reps-mismatch",
        () -> Pap.ofN(Pap.descriptor("audit/pap"), done.self, new long[] {1L},
            new Object[0], new byte[0], 1));
    Done formal0 = new Done("audit:entered", 0, 0, 0);
    checkRefused("pap-apply-audit-offunction-formal0", () -> Pap.ofFunction(formal0.self));
    checkRefused("pap-apply-audit-unsafeSharing-arity0",
        () -> Pap.unsafeSharingEnv(Pap.descriptor("audit/pap"), done.self,
            new long[0], new Object[0], new byte[0], 0));

    if (FAILURES.isEmpty()) {
      System.out.println("ok rts-pap-apply-audit-triad (" + passed + " checks)");
    } else {
      System.out.println("FAIL rts-pap-apply-audit-triad: " + FAILURES.size() + " failed");
      System.exit(1);
    }
  }
}
