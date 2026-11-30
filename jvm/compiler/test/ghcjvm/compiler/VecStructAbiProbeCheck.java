// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * Real-path entry-cap probe for the SIMD struct slice (Goal 0024 SIMD-S1
 * STRUCT lane, Lane B): admits wide entry banks through the actual {@link
 * Admission} and records the frozen refusal. This is the entry side of the
 * STRUCT wide-shape story that {@code VecStructEmitCheck} pins only as
 * shape facts: a 64-parameter word bank fills lanes 0..lane63 and passes
 * the entry gate and the Spec gate (STRUCT150 registered: exact scalar
 * reps INT8/FLOAT/DOUBLE/INT) and dies at the post-entry arity/rep check
 * instead, proving 64 is admitted at capacity, while a 65-parameter bank
 * refuses with {@code more arguments than registers (64 per lane)} before
 * the primop body is ever reached (the probe names are registered, so the
 * Spec gate passes and the arity gate would fire next). The result
 * dimension mirrors the argument gate: a 65-result entry refuses with
 * {@code more results than registers (64 per lane)} before the
 * result-count check, while 64 results pass entry and die later. The
 * vector bank additionally proves VEC parameters count the reference
 * lane (F-VEC-REF-001), and the mixed result banks prove word and
 * reference result lanes are counted separately (64+64 passes entry;
 * 65 in either lane refuses).
 *
 * <p>Gate order is pinned order-exact (entry precedes Spec precedes
 * arity/result-count/arg-lane), and every refusal is pinned by exact text,
 * no checksum-alone. Executable 64-result transport stays a
 * coordinator-owned Codegen/Loader decision. Run: {@code timeout 60 java
 * -cp <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.VecStructAbiProbeCheck} from the repository root.
 */
public final class VecStructAbiProbeCheck {
  private VecStructAbiProbeCheck() {}

  private static int probes;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    probes++;
    System.out.println("ok " + name);
  }

  /**
   * Admits a synthetic top function with an all-variable parameter bank
   * (every entry counts against the register cap, unlike the literalized
   * inline battery) calling {@code op} and returning the refusal text, or
   * null when admitted.
   */
  private static String admitWide(String op, List<Rep> params, List<Rep> docRes) {
    List<Binder> args = new ArrayList<>();
    List<Arg> actuals = new ArrayList<>();
    for (int i = 0; i < params.size(); i++) {
      Ident id = new Ident("p" + i, "binding", null, null, "v", "x" + i, null, 0);
      args.add(new Binder(id, List.of(params.get(i)), false));
      actuals.add(new VarArg(id));
    }
    Ident top = new Ident("top", "binding", "u", "MVs", "v", "f", null, -1);
    OpE body = new OpE(new Op("primop", op, null, null, null, null, null),
        actuals, docRes, null);
    Bind bind = new Bind(new Binder(top, List.of(Rep.LIFTED), true),
        new Closure("reentrant", "none", List.of(), args, body, docRes, false));
    Doc doc = new Doc("u", "MVs", List.of("vec"), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("MVs", doc)).admitBind(doc, bind).refusal();
  }

  public static void main(String[] args) {
    String cap = "more arguments than registers (64 per lane)";
    String resCap = "more results than registers (64 per lane)";
    List<Rep> vec64 = List.of(Rep.vec(64, "int8"));

    // 64-word bank calling the 64-wide pack: admitted at capacity, so it
    // passes the entry gate and the Spec gate (STRUCT150 registered) and
    // dies at the arg-lane check instead.
    List<Rep> words64 = new ArrayList<>();
    for (int i = 0; i < 64; i++) {
      words64.add(Rep.INT);
    }
    check("pack64-wide-entry-admitted",
        "primop packInt8X64# argument 0 expects INT8, got [INT]"
            .equals(admitWide("packInt8X64#", words64, vec64)));

    // 65-word bank (over by one): the frozen 65 refusal bound.
    List<Rep> words65 = new ArrayList<>();
    for (int i = 0; i < 65; i++) {
      words65.add(Rep.INT);
    }
    check("broadcast65-entry-refused",
        cap.equals(admitWide("broadcastInt8X16#", words65, List.of(Rep.vec(16, "int8")))));

    // 64-word bank (exactly at capacity): passes the entry gate and the
    // Spec gate (STRUCT150 registered) and dies at the arity gate instead,
    // proving 64 is the boundary and entry+Spec passed.
    check("broadcast64-reaches-spec-gate",
        "primop broadcastInt8X16# with 64 arguments, arity 1"
            .equals(admitWide("broadcastInt8X16#", words64, List.of(Rep.vec(16, "int8")))));

    // 65-vector bank: VEC parameters count the reference lane, so the same
    // frozen refusal fires (the body arity is irrelevant: the cap precedes it).
    List<Rep> vecs65 = new ArrayList<>();
    for (int i = 0; i < 65; i++) {
      vecs65.add(Rep.vec(16, "int8"));
    }
    check("shuffle65-vec-entry-refused",
        cap.equals(admitWide("shuffleInt8X16#", vecs65, List.of(Rep.vec(16, "int8")))));

    // 64-result bank (exactly at capacity): passes the entry gate and the
    // Spec gate (STRUCT150 registered: unpackInt8X64# has 64 results) and
    // dies at the per-result rep check instead (INT8 lanes, INT offered).
    List<Rep> results64 = new ArrayList<>();
    for (int i = 0; i < 64; i++) {
      results64.add(Rep.INT);
    }
    check("unpack64-result-entry-admitted",
        "primop unpackInt8X64# result 0 expects INT8, got INT"
            .equals(admitWide("unpackInt8X64#", List.of(Rep.INT), results64)));

    // 65-result bank (over by one on the result dimension): the result
    // entry gate fires before the post-entry result-count check.
    List<Rep> results65 = new ArrayList<>();
    for (int i = 0; i < 65; i++) {
      results65.add(Rep.INT);
    }
    check("unpack65-result-entry-refused",
        resCap.equals(admitWide("unpackInt8X64#", List.of(Rep.INT), results65)));

    // Mixed 64-word + 64-vector result bank: each lane is exactly at
    // capacity, so entry passes (a guessed total-result limit of 64 would
    // refuse 128 here) and the result-count check fires instead.
    List<Rep> mixed128 = new ArrayList<>();
    for (int i = 0; i < 64; i++) {
      mixed128.add(Rep.INT);
    }
    for (int i = 0; i < 64; i++) {
      mixed128.add(Rep.vec(16, "int8"));
    }
    check("mixed64w64v-result-entry-admitted",
        "primop unpackInt8X64# with 128 results, expected 64 non-void"
            .equals(admitWide("unpackInt8X64#", List.of(Rep.INT), mixed128)));

    // Mixed 64-word + 65-vector result bank: the reference lane is over
    // by one, so the result entry gate fires.
    List<Rep> mixed65v = new ArrayList<>(mixed128);
    mixed65v.add(Rep.vec(16, "int8"));
    check("mixed64w65v-result-entry-refused",
        resCap.equals(admitWide("unpackInt8X64#", List.of(Rep.INT), mixed65v)));

    // Mixed 65-word + 64-vector result bank: the word lane is over by
    // one, so the result entry gate fires.
    List<Rep> mixed65w = new ArrayList<>();
    for (int i = 0; i < 65; i++) {
      mixed65w.add(Rep.INT);
    }
    for (int i = 0; i < 64; i++) {
      mixed65w.add(Rep.vec(16, "int8"));
    }
    check("mixed65w64v-result-entry-refused",
        resCap.equals(admitWide("unpackInt8X64#", List.of(Rep.INT), mixed65w)));

    // The frozen constant behind the refusal text (see Note [Frozen
    // admitted-lane capacity] in Abi: the physical file is 256, the
    // admitted lane ABI stays 64).
    check("register-capacity-64", Abi.ADMITTED_LANE_CAPACITY == 64);

    System.out.println("vecstruct-abi-probes " + probes);
  }
}
