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
 * workers (PERF-WAVE W4-2).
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

  /** Parameter lane of one BigNat worker argument. */
  private enum Lane {
    REF,
    WORD
  }

  /** One supported worker: RTS method plus expected parameter/result lanes. */
  private record OpSpec(String method, Lane[] params, Lane[] results) {}

  private static final Lane R = Lane.REF;
  private static final Lane W = Lane.WORD;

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
          new OpSpec("bigNatPowMod", new Lane[]{R, R, R}, new Lane[]{R})));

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
      } else if (rep.kind() != Rep.Kind.WORD) {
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
      } else if (reps.get(i).kind() != Rep.Kind.WORD) {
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
