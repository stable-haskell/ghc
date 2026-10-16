// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Rep;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Focused shape checks for the eight remaining compact primops on {@link
 * CompactRegionFamily}: handler/emitter key sets (the three plain emitters stay, eight
 * codegen-owned rows add), the throwing-emitter guard on all eight, map immutability, and
 * local Spec mirrors of the expected coordinator-owned registration shapes (the {@code
 * Compact#} carrier as an opaque reference-lane value per the {@code StablePtrFamily}
 * precedent, {@code State#} erased as {@code VOID}).
 *
 * <p>Spec plus registration in {@code Primops} are coordinator-owned: nothing here
 * asserts against the live registry (the {@code registered} mode of {@link
 * CompactBlockEmitCheck} is the failing-first leg for that). Run: {@code timeout 120 java
 * -Xmx1g -cp <compiler>:<rts>:<compiler-test> ghcjvm.compiler.CompactBlockFamilyCheck}.
 */
public final class CompactBlockFamilyCheck {
  private CompactBlockFamilyCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("CompactBlockFamilyCheck: " + name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  /** The eight codegen-owned compact primops added by the compact-remaining slice. */
  private static final Set<String> OWNED = Set.of("compactContains#", "compactContainsAny#",
      "compactGetFirstBlock#", "compactGetNextBlock#", "compactAllocateBlock#",
      "compactFixupPointers#", "compactAdd#", "compactAddWithSharing#");

  /** The three pre-existing plain emitters, unchanged by this slice. */
  private static final Set<String> PLAIN =
      Set.of("compactNew#", "compactResize#", "compactSize#");

  private record Shape(int arity, int results, List<Rep> args, List<Rep> res) {}

  /**
   * Expected registration shapes (names + reps for the Spec-row request). {@code
   * Compact#} mirrors as {@code UNLIFTED} (pinned unlifted {@code Compact#}, never {@code
   * Addr#}); only true {@code Addr#} positions use {@code ADDR}.
   */
  private static final Map<String, Shape> SHAPES = Map.ofEntries(
      Map.entry("compactContains#", new Shape(3, 2,
          List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.INT))),
      Map.entry("compactContainsAny#", new Shape(2, 2,
          List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.INT))),
      Map.entry("compactGetFirstBlock#", new Shape(2, 3,
          List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.ADDR, Rep.WORD))),
      Map.entry("compactGetNextBlock#", new Shape(3, 3,
          List.of(Rep.UNLIFTED, Rep.ADDR, Rep.VOID), List.of(Rep.VOID, Rep.ADDR, Rep.WORD))),
      Map.entry("compactAllocateBlock#", new Shape(3, 2,
          List.of(Rep.WORD, Rep.ADDR, Rep.VOID), List.of(Rep.VOID, Rep.ADDR))),
      Map.entry("compactFixupPointers#", new Shape(3, 3,
          List.of(Rep.ADDR, Rep.ADDR, Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED, Rep.ADDR))),
      Map.entry("compactAdd#", new Shape(3, 2,
          List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED))),
      Map.entry("compactAddWithSharing#", new Shape(3, 2,
          List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED))));

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("no modes: runs shape checks");
    }
    CompactRegionFamily family = new CompactRegionFamily();
    check("family-identity", family.id().equals("compactregion"));
    check("handler-keys", family.handlers().keySet().equals(OWNED));
    check("codegen-owned", family.codegenOwned().equals(OWNED));
    check("no-control-effects", family.controlEffects().isEmpty());
    check("emitter-keys", family.emitters().keySet().equals(
        java.util.stream.Stream.concat(PLAIN.stream(), OWNED.stream())
            .collect(java.util.stream.Collectors.toUnmodifiableSet())));
    check("emitter-count", family.emitters().size() == 11);

    for (String name : OWNED) {
      check("handler-present-" + name, family.handlers().get(name) != null);
      Primops.Emitter emitter = family.emitters().get(name);
      check("emitter-present-" + name, emitter != null);
      try {
        emitter.emit(null, new int[] {4}, new int[] {5});
        throw new AssertionError("plain " + name + " emitter accepted");
      } catch (IllegalStateException expected) {
        check("plain-emitter-refuses-" + name,
            expected.getMessage() != null
                && expected.getMessage().contains("must be emitted by Codegen"));
      }
    }
    for (String name : PLAIN) {
      check("plain-retained-" + name, family.emitters().get(name) != null
          && !family.handlers().containsKey(name)
          && !family.codegenOwned().contains(name));
    }

    try {
      family.handlers().put("compactContains#", null);
      throw new AssertionError("mutable handler map");
    } catch (UnsupportedOperationException immutable) {
      check("handler-map-immutable", true);
    }
    try {
      family.emitters().put("compactContains#", null);
      throw new AssertionError("mutable emitter map");
    } catch (UnsupportedOperationException immutable) {
      check("emitter-map-immutable", true);
    }

    for (Map.Entry<String, Shape> row : SHAPES.entrySet()) {
      String name = row.getKey();
      Shape shape = row.getValue();
      Primops.Spec spec = new Primops.Spec(shape.arity(), shape.results(), shape.args(),
          shape.res(), family.emitters().get(name));
      check("spec-arity-" + name, spec.arity() == shape.arity());
      check("spec-results-" + name, spec.results() == shape.results());
      check("spec-reps-" + name, spec.argReps().equals(shape.args())
          && spec.resultReps().equals(shape.res()));
      int argSlots = 0;
      for (Rep rep : shape.args()) {
        if (!rep.isVoid()) {
          argSlots++;
        }
      }
      int resSlots = 0;
      for (Rep rep : shape.res()) {
        if (!rep.isVoid()) {
          resSlots++;
        }
      }
      check("spec-slots-" + name,
          spec.argSlots() == argSlots && spec.resultSlots() == resSlots);
      boolean lanes = true;
      for (int i = 0; i < shape.args().size(); i++) {
        lanes &= spec.argIsRef(i) == shape.args().get(i).isRef();
      }
      for (int i = 0; i < shape.res().size(); i++) {
        lanes &= spec.resultIsRef(i) == shape.res().get(i).isRef();
      }
      check("spec-lanes-" + name, lanes);
    }

    System.out.println("ok CompactBlockFamilyCheck " + checks);
  }
}
