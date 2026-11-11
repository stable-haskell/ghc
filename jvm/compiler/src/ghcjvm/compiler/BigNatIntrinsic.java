// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_boolean;
import static java.lang.constant.ConstantDescs.CD_long;

import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Abi;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.List;
import java.util.Map;

/**
 * JVM-native fast path for {@code ghc-internal:GHC.Internal.Bignum.BigNat}
 * workers (PERF-WAVE W4-2 arithmetic core, W5-2 comparison/bitwise/shift
 * and word helpers; every W5-2 entry verified against the pinned frontend
 * JSTG in {@code .build/boot-archive/docs/GHC.Internal.Bignum.BigNat.jstg.json}).
 *
 * <p>The integration owner wires one call into {@code Codegen.entryBlock}
 * right after parameter intake: when this method returns {@code true} it has
 * emitted the {@code BigNatOps} call plus {@code ifeq fallback; ldc RETURN;
 * ireturn; fallback:}, and the caller still unconditionally emits the normal
 * STG body right after so a {@code false} return from the RTS op itself
 * (division by zero, {@code Unsafe} underflow) falls through {@code fallback}
 * into that normal body and raises exactly as before.
 */
final class BigNatIntrinsic {
  private BigNatIntrinsic() {}

  static final ClassDesc CD_BIGNATOPS = ClassDesc.of("ghcjvm.rts.BigNatOps");
  static final ClassDesc CD_BYTEARRAY = ClassDesc.of("ghcjvm.rts.ByteArray");

  /**
   * Parameter lane of one BigNat worker argument. {@code INT} is an exact
   * {@code Int#} lane (verified JSTG {@code "int"} reps such as
   * {@code bigNatEq#}: {@code 1#}/{@code 0#} answers); it never matches a
   * {@code Word#} lane and vice versa.
   */
  private enum Lane {
    REF,
    WORD,
    INT
  }

  /** One supported worker: RTS method plus expected parameter/result lanes. */
  private record OpSpec(String method, Lane[] params, Lane[] results) {}

  private static final Lane R = Lane.REF;
  private static final Lane W = Lane.WORD;
  private static final Lane I = Lane.INT;

  private static final Map<String, OpSpec> OPS = Map.ofEntries(
      Map.entry("bigNatAdd", new OpSpec("bigNatAdd", new Lane[]{R, R}, new Lane[]{R})),
      Map.entry("bigNatAddWord", new OpSpec("bigNatAddWord", new Lane[]{R, W}, new Lane[]{R})),
      Map.entry("bigNatSub", new OpSpec("bigNatSub", new Lane[]{R, R}, new Lane[]{W, R})),
      Map.entry("bigNatSubWord",
          new OpSpec("bigNatSubWord", new Lane[]{R, W}, new Lane[]{W, R})),
      Map.entry("bigNatSubUnsafe", new OpSpec("bigNatSubUnsafe", new Lane[]{R, R}, new Lane[]{R})),
      Map.entry("bigNatSubWordUnsafe",
          new OpSpec("bigNatSubWordUnsafe", new Lane[]{R, W}, new Lane[]{R})),
      Map.entry("bigNatMul", new OpSpec("bigNatMul", new Lane[]{R, R}, new Lane[]{R})),
      Map.entry("bigNatSqr", new OpSpec("bigNatSqr", new Lane[]{R}, new Lane[]{R})),
      Map.entry("bigNatMulWord", new OpSpec("bigNatMulWord", new Lane[]{R, W}, new Lane[]{R})),
      Map.entry("bigNatRemWord", new OpSpec("bigNatRemWord", new Lane[]{R, W}, new Lane[]{W})),
      Map.entry("bigNatQuotWord", new OpSpec("bigNatQuotWord", new Lane[]{R, W}, new Lane[]{R})),
      Map.entry("bigNatQuotRemWord",
          new OpSpec("bigNatQuotRemWord", new Lane[]{R, W}, new Lane[]{R, W})),
      Map.entry("bigNatQuot", new OpSpec("bigNatQuot", new Lane[]{R, R}, new Lane[]{R})),
      Map.entry("bigNatRem", new OpSpec("bigNatRem", new Lane[]{R, R}, new Lane[]{R})),
      Map.entry("bigNatQuotRem", new OpSpec("bigNatQuotRem", new Lane[]{R, R}, new Lane[]{R, R})),
      Map.entry("bigNatGcd", new OpSpec("bigNatGcd", new Lane[]{R, R}, new Lane[]{R})),
      Map.entry("bigNatPowMod",
          new OpSpec("bigNatPowMod", new Lane[]{R, R, R}, new Lane[]{R})),
      // W5-2: comparison/predicate workers (verified JSTG Int# answers).
      Map.entry("bigNatEq", new OpSpec("bigNatEq", new Lane[]{R, R}, new Lane[]{I})),
      Map.entry("bigNatNe", new OpSpec("bigNatNe", new Lane[]{R, R}, new Lane[]{I})),
      Map.entry("bigNatGe", new OpSpec("bigNatGe", new Lane[]{R, R}, new Lane[]{I})),
      Map.entry("bigNatGt", new OpSpec("bigNatGt", new Lane[]{R, R}, new Lane[]{I})),
      Map.entry("bigNatLe", new OpSpec("bigNatLe", new Lane[]{R, R}, new Lane[]{I})),
      Map.entry("bigNatEqWord", new OpSpec("bigNatEqWord", new Lane[]{R, W}, new Lane[]{I})),
      Map.entry("bigNatGtWord", new OpSpec("bigNatGtWord", new Lane[]{R, W}, new Lane[]{I})),
      Map.entry("bigNatLeWord", new OpSpec("bigNatLeWord", new Lane[]{R, W}, new Lane[]{I})),
      Map.entry("bigNatIsZero", new OpSpec("bigNatIsZero", new Lane[]{R}, new Lane[]{I})),
      Map.entry("bigNatSize", new OpSpec("bigNatSize", new Lane[]{R}, new Lane[]{I})),
      // W5-2: index (Int# lane), shifts, bitwise, bit inspection, word helpers.
      Map.entry("bigNatIndex", new OpSpec("bigNatIndex", new Lane[]{R, I}, new Lane[]{W})),
      Map.entry("bigNatShiftL", new OpSpec("bigNatShiftL", new Lane[]{R, W}, new Lane[]{R})),
      Map.entry("bigNatShiftR", new OpSpec("bigNatShiftR", new Lane[]{R, W}, new Lane[]{R})),
      Map.entry("bigNatOr", new OpSpec("bigNatOr", new Lane[]{R, R}, new Lane[]{R})),
      Map.entry("bigNatAnd", new OpSpec("bigNatAnd", new Lane[]{R, R}, new Lane[]{R})),
      Map.entry("bigNatXor", new OpSpec("bigNatXor", new Lane[]{R, R}, new Lane[]{R})),
      Map.entry("bigNatAndNot", new OpSpec("bigNatAndNot", new Lane[]{R, R}, new Lane[]{R})),
      Map.entry("bigNatAndWord", new OpSpec("bigNatAndWord", new Lane[]{R, W}, new Lane[]{R})),
      Map.entry("bigNatAndNotWord",
          new OpSpec("bigNatAndNotWord", new Lane[]{R, W}, new Lane[]{R})),
      Map.entry("bigNatXorWord", new OpSpec("bigNatXorWord", new Lane[]{R, W}, new Lane[]{R})),
      Map.entry("bigNatTestBit", new OpSpec("bigNatTestBit", new Lane[]{R, W}, new Lane[]{I})),
      Map.entry("bigNatPopCount", new OpSpec("bigNatPopCount", new Lane[]{R}, new Lane[]{W})),
      Map.entry("bigNatCtz", new OpSpec("bigNatCtz", new Lane[]{R}, new Lane[]{W})),
      Map.entry("bigNatLog2", new OpSpec("bigNatLog2", new Lane[]{R}, new Lane[]{W})),
      Map.entry("bigNatFromWord2",
          new OpSpec("bigNatFromWord2", new Lane[]{W, W}, new Lane[]{R})),
      Map.entry("bigNatGcdWord", new OpSpec("bigNatGcdWord", new Lane[]{R, W}, new Lane[]{W})),
      Map.entry("bigNatPowModWord",
          new OpSpec("bigNatPowModWord", new Lane[]{R, R, W}, new Lane[]{W})));

  /**
   * Emit the native fast path when {@code fn} is a supported BigNat worker.
   *
   * @return {@code true} when the fast-path preamble was emitted (caller
   *     still emits the normal STG body right after as the {@code fallback}
   *     target); {@code false} otherwise.
   */
  static boolean emitFastPathIfApplicable(
      String unit, String module, Ident fn, Closure cl, Codegen.Method m)
      throws Codegen.Failure {
    if (!"ghc-internal".equals(unit)
        || !"GHC.Internal.Bignum.BigNat".equals(module)) {
      return false;
    }
    String name = fn.name();
    while (name.endsWith("#")) {
      name = name.substring(0, name.length() - 1);
    }
    OpSpec spec = OPS.get(name);
    if (spec == null || !cl.free().isEmpty()) {
      return false;
    }
    // Binders carry exactly one representation each on this path; void
    // (State#) formals take no lane and are skipped like the intake does.
    List<Binder> args = cl.args().stream()
        .filter(b -> !m.zeroWidth.contains(b.id().key()))
        .toList();
    if (args.size() != spec.params().length) {
      return false;
    }
    for (int i = 0; i < args.size(); i++) {
      List<Rep> reps = args.get(i).reps();
      if (reps.size() != 1) {
        return false;
      }
      Rep rep = reps.get(0);
      if (spec.params()[i] == Lane.REF) {
        if (!rep.isRef()) {
          return false;
        }
      } else if (spec.params()[i] == Lane.WORD) {
        if (rep.kind() != Rep.Kind.WORD) {
          return false;
        }
      } else if (rep.kind() != Rep.Kind.INT) {
        return false;
      }
    }
    if (!resultsMatch(cl.typeReps(), spec.results())) {
      return false;
    }
    CodeBuilder cb = m.cb;
    cb.aload(1);
    for (int i = 0; i < args.size(); i++) {
      Codegen.Local l = m.local(args.get(i).id());
      if (spec.params()[i] == Lane.REF) {
        cb.aload(l.slot());
        cb.checkcast(CD_BYTEARRAY);
      } else {
        cb.lload(l.slot());
      }
    }
    cb.invokestatic(CD_BIGNATOPS, spec.method(), descriptor(spec.params()));
    Label fallback = cb.newLabel();
    cb.ifeq(fallback);
    cb.ldc(Abi.RETURN);
    cb.ireturn();
    cb.labelBinding(fallback);
    return true;
  }

  /** Fail closed on unexpected result shapes; absent claims impose nothing. */
  private static boolean resultsMatch(List<Rep> typeReps, Lane[] want) {
    if (typeReps == null) {
      return true;
    }
    List<Rep> reps = typeReps.stream().filter(r -> !r.isVoid()).toList();
    if (reps.size() != want.length) {
      return false;
    }
    for (int i = 0; i < reps.size(); i++) {
      if (want[i] == Lane.REF) {
        if (!reps.get(i).isRef()) {
          return false;
        }
      } else if (want[i] == Lane.WORD) {
        if (reps.get(i).kind() != Rep.Kind.WORD) {
          return false;
        }
      } else if (reps.get(i).kind() != Rep.Kind.INT) {
        return false;
      }
    }
    return true;
  }

  private static MethodTypeDesc descriptor(Lane[] params) {
    ClassDesc[] argv = new ClassDesc[params.length + 1];
    argv[0] = Codegen.CD_FIBER;
    for (int i = 0; i < params.length; i++) {
      argv[i + 1] = params[i] == Lane.REF ? CD_BYTEARRAY : CD_long;
    }
    return MethodTypeDesc.of(CD_boolean, argv);
  }
}
