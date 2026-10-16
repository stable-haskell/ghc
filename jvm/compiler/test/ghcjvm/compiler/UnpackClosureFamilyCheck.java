// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Rep;
import java.util.List;
import java.util.Set;

/**
 * The {@code unpackclosure} family-shape check: identity, handler /
 * emitter / codegen-owned maps, control effects, plain-emitter
 * refusal, map immutability, and the exact Spec row for the
 * integrator.
 *
 * <p>The family stays pre-registration: {@code Primops},
 * {@code Admission}, and {@code Loader} rows are coordinator-owned.
 * The integrator registers exactly {@code new Spec(1, 3,
 * List.of(Rep.LIFTED), List.of(Rep.ADDR, Rep.UNLIFTED,
 * Rep.UNLIFTED), need(e, "unpackClosure#"))} — one lev-polymorphic
 * reference operand, three reference results ({@code Addr#},
 * {@code ByteArray#}, {@code Array#}), no word lanes, no control
 * effect. This check pins that row against a local Spec mirror; the
 * live {@code Primops.spec} leg is the {@code registered} mode of
 * {@code UnpackClosureEmitCheck} (red until registration lands).
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp
 * <compiler>:<rts>:<compiler-test>
 * ghcjvm.compiler.UnpackClosureFamilyCheck}.
 */
public final class UnpackClosureFamilyCheck {
  private UnpackClosureFamilyCheck() {}

  private static final UnpackClosureFamily FAMILY = new UnpackClosureFamily();
  private static final String OP = "unpackClosure#";
  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("UnpackClosureFamilyCheck: " + name);
    }
    checks++;
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: UnpackClosureFamilyCheck");
    }
    check("family id", FAMILY.id().equals("unpackclosure"));
    check("handler keys", FAMILY.handlers().keySet().equals(Set.of(OP)));
    check("emitter keys", FAMILY.emitters().keySet().equals(Set.of(OP)));
    check("codegen owned", FAMILY.codegenOwned().equals(Set.of(OP)));
    check("codegenOwned matches handlers",
        FAMILY.codegenOwned().equals(FAMILY.handlers().keySet()));
    check("no control effects", FAMILY.controlEffects().isEmpty());
    check("handler present", FAMILY.handlers().get(OP) != null);
    // The exact Spec row for the integrator, pinned as a local mirror:
    // unpackClosure# :: a -> (# Addr#, ByteArray#, Array# b #).
    Primops.Emitter emitter = FAMILY.emitters().get(OP);
    check("emitter present", emitter != null);
    Primops.Spec spec = new Primops.Spec(1, 3,
        List.of(Rep.LIFTED), List.of(Rep.ADDR, Rep.UNLIFTED, Rep.UNLIFTED), emitter);
    check("spec arity/results", spec.arity() == 1 && spec.results() == 3);
    check("spec slots", spec.argSlots() == 1 && spec.resultSlots() == 3);
    check("spec arg rep",
        spec.argReps().equals(List.of(Rep.LIFTED)) && spec.argIsRef(0));
    check("spec result reps", spec.resultReps().equals(
        List.of(Rep.ADDR, Rep.UNLIFTED, Rep.UNLIFTED)));
    check("spec results all ref, no word lanes",
        spec.resultIsRef(0) && spec.resultIsRef(1) && spec.resultIsRef(2));
    check("spec emitter identity", spec.emitter() == emitter);
    try {
      emitter.emit(null, new int[] {4}, new int[] {5, 6, 7});
      throw new AssertionError("plain unpackClosure emitter accepted");
    } catch (IllegalStateException expected) {
      check("plain emitter refuses",
          expected.getMessage().contains("must be emitted by Codegen"));
    }
    try {
      FAMILY.handlers().put(OP, FAMILY.handlers().get(OP));
      throw new AssertionError("mutable handler map");
    } catch (UnsupportedOperationException immutable) {
      checks++;
    }
    try {
      FAMILY.emitters().put(OP, emitter);
      throw new AssertionError("mutable emitter map");
    } catch (UnsupportedOperationException immutable) {
      checks++;
    }
    System.out.println("unpackclosure-family-checks " + checks);
  }
}
