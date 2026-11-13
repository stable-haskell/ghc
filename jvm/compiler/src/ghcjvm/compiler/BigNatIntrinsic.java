// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_boolean;
import static java.lang.constant.ConstantDescs.CD_long;

import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Json;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.util.LinkedHashMap;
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
    LREF,
    WORD,
    INT
  }

  /**
   * Extra constructor loads appended after the JSTG arguments: constructor
   * {@code Info} cells ({@code IS}..{@code CHAR}) load from {@code cons[]},
   * shared nullary constructors ({@code FALSE}..{@code GT}) from
   * {@code statics[]}.
   */
  private enum Extr {
    IS,
    IP,
    IN,
    NS,
    NB,
    CONS,
    CHAR,
    FALSE,
    TRUE,
    LT,
    EQ,
    GT
  }

  /** One supported worker: RTS method plus expected parameter/result lanes. */
  private record OpSpec(String method, Lane[] params, Lane[] results, Extr[] extras) {
    OpSpec(String method, Lane[] params, Lane[] results) {
      this(method, params, results, new Extr[0]);
    }
  }

  private static final Lane R = Lane.REF;
  private static final Lane L = Lane.LREF;
  private static final Lane W = Lane.WORD;
  private static final Lane I = Lane.INT;

  private static final Extr[] INT_INFOS = {Extr.IS, Extr.IP, Extr.IN};
  private static final Extr[] NAT_INFOS = {Extr.NS, Extr.NB};
  private static final Extr[] BOOL_STATICS = {Extr.FALSE, Extr.TRUE};
  private static final Extr[] ORD_STATICS = {Extr.LT, Extr.EQ, Extr.GT};
  private static final Extr[] SHOW_INFOS = {Extr.CONS, Extr.CHAR};
  private static final Extr[] INT_FROMWORD = {Extr.IS, Extr.IP};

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
   * W6-1: boxed-{@code Ordering} BigNat workers matched by exact JSTG name
   * (no {@code #} stripping). The result lane is lifted ({@code Ordering}),
   * so it uses {@link Lane#LREF}.
   */
  private static final Map<String, OpSpec> BIGNAT_EXTRA = Map.ofEntries(
      Map.entry("bigNatCompare",
          new OpSpec("bigNatCompare", new Lane[]{R, R}, new Lane[]{L}, ORD_STATICS)),
      Map.entry("bigNatCompareWord#",
          new OpSpec("bigNatCompareWord", new Lane[]{R, W}, new Lane[]{L}, ORD_STATICS)));

  /**
   * W6-1: lifted {@code Integer} workers matched by exact JSTG name (the
   * {@code #} primops and the boxed lookalikes are distinct entries). RTS
   * method names drop a trailing {@code #} where valid Java allows it; the
   * six boxed-{@code Bool} workers that collide with their primop keep the
   * exact JSTG name with a {@code Boxed} suffix.
   */
  private static final Map<String, OpSpec> INT_OPS = Map.ofEntries(
      Map.entry("integerAdd",
          new OpSpec("integerAdd", new Lane[]{L, L}, new Lane[]{L}, INT_INFOS)),
      Map.entry("integerSub",
          new OpSpec("integerSub", new Lane[]{L, L}, new Lane[]{L}, INT_INFOS)),
      Map.entry("integerMul",
          new OpSpec("integerMul", new Lane[]{L, L}, new Lane[]{L}, INT_INFOS)),
      Map.entry("integerQuot",
          new OpSpec("integerQuot", new Lane[]{L, L}, new Lane[]{L}, INT_INFOS)),
      Map.entry("integerRem",
          new OpSpec("integerRem", new Lane[]{L, L}, new Lane[]{L}, INT_INFOS)),
      Map.entry("integerDiv",
          new OpSpec("integerDiv", new Lane[]{L, L}, new Lane[]{L}, INT_INFOS)),
      Map.entry("integerMod",
          new OpSpec("integerMod", new Lane[]{L, L}, new Lane[]{L}, INT_INFOS)),
      Map.entry("integerGcd",
          new OpSpec("integerGcd", new Lane[]{L, L}, new Lane[]{L}, INT_INFOS)),
      Map.entry("integerLcm",
          new OpSpec("integerLcm", new Lane[]{L, L}, new Lane[]{L}, INT_INFOS)),
      Map.entry("integerAnd",
          new OpSpec("integerAnd", new Lane[]{L, L}, new Lane[]{L}, INT_INFOS)),
      Map.entry("integerOr",
          new OpSpec("integerOr", new Lane[]{L, L}, new Lane[]{L}, INT_INFOS)),
      Map.entry("integerXor",
          new OpSpec("integerXor", new Lane[]{L, L}, new Lane[]{L}, INT_INFOS)),
      Map.entry("integerQuotRem#",
          new OpSpec("integerQuotRem", new Lane[]{L, L}, new Lane[]{L, L}, INT_INFOS)),
      Map.entry("integerDivMod#",
          new OpSpec("integerDivMod", new Lane[]{L, L}, new Lane[]{L, L}, INT_INFOS)),
      Map.entry("integerNegate",
          new OpSpec("integerNegate", new Lane[]{L}, new Lane[]{L}, INT_INFOS)),
      Map.entry("integerAbs",
          new OpSpec("integerAbs", new Lane[]{L}, new Lane[]{L}, INT_INFOS)),
      Map.entry("integerSignum",
          new OpSpec("integerSignum", new Lane[]{L}, new Lane[]{L}, INT_INFOS)),
      Map.entry("integerComplement",
          new OpSpec("integerComplement", new Lane[]{L}, new Lane[]{L}, INT_INFOS)),
      Map.entry("integerSqr",
          new OpSpec("integerSqr", new Lane[]{L}, new Lane[]{L}, INT_INFOS)),
      Map.entry("integerShiftL#",
          new OpSpec("integerShiftL", new Lane[]{L, W}, new Lane[]{L}, INT_INFOS)),
      Map.entry("integerShiftR#",
          new OpSpec("integerShiftR", new Lane[]{L, W}, new Lane[]{L}, INT_INFOS)),
      Map.entry("integerEq#",
          new OpSpec("integerEq", new Lane[]{L, L}, new Lane[]{I})),
      Map.entry("integerNe#",
          new OpSpec("integerNe", new Lane[]{L, L}, new Lane[]{I})),
      Map.entry("integerLt#",
          new OpSpec("integerLt", new Lane[]{L, L}, new Lane[]{I})),
      Map.entry("integerLe#",
          new OpSpec("integerLe", new Lane[]{L, L}, new Lane[]{I})),
      Map.entry("integerGt#",
          new OpSpec("integerGt", new Lane[]{L, L}, new Lane[]{I})),
      Map.entry("integerGe#",
          new OpSpec("integerGe", new Lane[]{L, L}, new Lane[]{I})),
      Map.entry("integerEq",
          new OpSpec("integerEqBoxed", new Lane[]{L, L}, new Lane[]{L}, BOOL_STATICS)),
      Map.entry("integerNe",
          new OpSpec("integerNeBoxed", new Lane[]{L, L}, new Lane[]{L}, BOOL_STATICS)),
      Map.entry("integerLt",
          new OpSpec("integerLtBoxed", new Lane[]{L, L}, new Lane[]{L}, BOOL_STATICS)),
      Map.entry("integerLe",
          new OpSpec("integerLeBoxed", new Lane[]{L, L}, new Lane[]{L}, BOOL_STATICS)),
      Map.entry("integerGt",
          new OpSpec("integerGtBoxed", new Lane[]{L, L}, new Lane[]{L}, BOOL_STATICS)),
      Map.entry("integerGe",
          new OpSpec("integerGeBoxed", new Lane[]{L, L}, new Lane[]{L}, BOOL_STATICS)),
      Map.entry("integerCompare",
          new OpSpec("integerCompare", new Lane[]{L, L}, new Lane[]{L}, ORD_STATICS)),
      Map.entry("integerToInt#",
          new OpSpec("integerToInt", new Lane[]{L}, new Lane[]{I})),
      Map.entry("integerToWord#",
          new OpSpec("integerToWord", new Lane[]{L}, new Lane[]{W})),
      Map.entry("integerFromWord#",
          new OpSpec("integerFromWord", new Lane[]{W}, new Lane[]{L}, INT_FROMWORD)));

  /** W6-1: lifted {@code Natural} workers matched by exact JSTG name. */
  private static final Map<String, OpSpec> NAT_OPS = Map.ofEntries(
      Map.entry("naturalAdd",
          new OpSpec("naturalAdd", new Lane[]{L, L}, new Lane[]{L}, NAT_INFOS)),
      Map.entry("naturalSubUnsafe",
          new OpSpec("naturalSubUnsafe", new Lane[]{L, L}, new Lane[]{L}, NAT_INFOS)),
      Map.entry("naturalSubThrow",
          new OpSpec("naturalSubThrow", new Lane[]{L, L}, new Lane[]{L}, NAT_INFOS)),
      Map.entry("naturalMul",
          new OpSpec("naturalMul", new Lane[]{L, L}, new Lane[]{L}, NAT_INFOS)),
      Map.entry("naturalQuot",
          new OpSpec("naturalQuot", new Lane[]{L, L}, new Lane[]{L}, NAT_INFOS)),
      Map.entry("naturalRem",
          new OpSpec("naturalRem", new Lane[]{L, L}, new Lane[]{L}, NAT_INFOS)),
      Map.entry("naturalGcd",
          new OpSpec("naturalGcd", new Lane[]{L, L}, new Lane[]{L}, NAT_INFOS)),
      Map.entry("naturalLcm",
          new OpSpec("naturalLcm", new Lane[]{L, L}, new Lane[]{L}, NAT_INFOS)),
      Map.entry("naturalAnd",
          new OpSpec("naturalAnd", new Lane[]{L, L}, new Lane[]{L}, NAT_INFOS)),
      Map.entry("naturalOr",
          new OpSpec("naturalOr", new Lane[]{L, L}, new Lane[]{L}, NAT_INFOS)),
      Map.entry("naturalXor",
          new OpSpec("naturalXor", new Lane[]{L, L}, new Lane[]{L}, NAT_INFOS)),
      Map.entry("naturalQuotRem#",
          new OpSpec("naturalQuotRem", new Lane[]{L, L}, new Lane[]{L, L}, NAT_INFOS)),
      Map.entry("naturalSqr",
          new OpSpec("naturalSqr", new Lane[]{L}, new Lane[]{L}, NAT_INFOS)),
      Map.entry("naturalSignum",
          new OpSpec("naturalSignum", new Lane[]{L}, new Lane[]{L}, NAT_INFOS)),
      Map.entry("naturalShiftL#",
          new OpSpec("naturalShiftL", new Lane[]{L, W}, new Lane[]{L}, NAT_INFOS)),
      Map.entry("naturalShiftR#",
          new OpSpec("naturalShiftR", new Lane[]{L, W}, new Lane[]{L}, NAT_INFOS)),
      Map.entry("naturalEq#",
          new OpSpec("naturalEq", new Lane[]{L, L}, new Lane[]{I})),
      Map.entry("naturalNe#",
          new OpSpec("naturalNe", new Lane[]{L, L}, new Lane[]{I})),
      Map.entry("naturalLt#",
          new OpSpec("naturalLt", new Lane[]{L, L}, new Lane[]{I})),
      Map.entry("naturalLe#",
          new OpSpec("naturalLe", new Lane[]{L, L}, new Lane[]{I})),
      Map.entry("naturalGt#",
          new OpSpec("naturalGt", new Lane[]{L, L}, new Lane[]{I})),
      Map.entry("naturalGe#",
          new OpSpec("naturalGe", new Lane[]{L, L}, new Lane[]{I})),
      Map.entry("naturalEq",
          new OpSpec("naturalEqBoxed", new Lane[]{L, L}, new Lane[]{L}, BOOL_STATICS)),
      Map.entry("naturalNe",
          new OpSpec("naturalNeBoxed", new Lane[]{L, L}, new Lane[]{L}, BOOL_STATICS)),
      Map.entry("naturalLt",
          new OpSpec("naturalLtBoxed", new Lane[]{L, L}, new Lane[]{L}, BOOL_STATICS)),
      Map.entry("naturalLe",
          new OpSpec("naturalLeBoxed", new Lane[]{L, L}, new Lane[]{L}, BOOL_STATICS)),
      Map.entry("naturalGt",
          new OpSpec("naturalGtBoxed", new Lane[]{L, L}, new Lane[]{L}, BOOL_STATICS)),
      Map.entry("naturalGe",
          new OpSpec("naturalGeBoxed", new Lane[]{L, L}, new Lane[]{L}, BOOL_STATICS)),
      Map.entry("naturalToWord#",
          new OpSpec("naturalToWord", new Lane[]{L}, new Lane[]{W})),
      Map.entry("naturalFromWord#",
          new OpSpec("naturalFromWord", new Lane[]{W}, new Lane[]{L},
              new Extr[]{Extr.NS})),
      Map.entry("naturalPowMod",
          new OpSpec("naturalPowMod", new Lane[]{L, L, L}, new Lane[]{L}, NAT_INFOS)));

  /** W6-1: Show workers matched by exact JSTG name. */
  private static final Map<String, OpSpec> SHOW_OPS = Map.ofEntries(
      Map.entry("$fShowInteger_integerToString'",
          new OpSpec("integerToString", new Lane[]{L, L}, new Lane[]{L}, SHOW_INFOS)),
      Map.entry("$w$cshowsPrec2",
          new OpSpec("cshowsPrec2", new Lane[]{I, L, L}, new Lane[]{L}, SHOW_INFOS)));

  /**
   * Production entry point wired from {@code Codegen.entryBlock}: the
   * enclosing {@link Codegen} is passed explicitly (its inner {@code Method}
   * class carries no synthetic {@code this$0}; javac elides it). Reads the
   * admitted {@link Doc} from {@code cg} and delegates directly to
   * {@link #emitWith}. When the internals are unreachable the fast path fails
   * closed to the legacy lane below.
   */
  static boolean emitFastPathIfApplicable(
      Codegen cg, String unit, String module, Ident fn, Closure cl, Codegen.Method m)
      throws Codegen.Failure {
    Doc doc = docOf(cg);
    if (doc != null) {
      return emitWith(cg, doc, unit, module, fn, cl, m);
    }
    return emitFastPathIfApplicable(unit, module, fn, cl, m);
  }

  /**
   * Entry point wired from {@code Codegen.entryBlock}: emits the native fast
   * path when {@code fn} is a supported worker. Resolves the enclosing
   * {@link Codegen} and its {@link Doc} from {@code m} and delegates to
   * {@link #emitWith}. When the internals are unreachable the fast path fails
   * closed ({@code false}: the normal STG body runs unchanged).
   *
   * <p>Implementation note: {@code Codegen.Method} carries no outer reference
   * (javac elides {@code this$0} because the inner class never uses the
   * enclosing instance; verified against both locally built and repository
   * prebuilt {@code Codegen$Method} classes, whose constructors take no outer
   * parameter either). The {@code privateLookupIn} lane below is implemented
   * exactly as reviewed, with reflective fallback; both lanes fail closed
   * here. The production path passes the enclosing instance explicitly (see
   * the {@link Codegen} overload above), so it never depends on this lookup.
   */
  static boolean emitFastPathIfApplicable(
      String unit, String module, Ident fn, Closure cl, Codegen.Method m)
      throws Codegen.Failure {
    Ctx ctx;
    try {
      ctx = ctxOf(m);
    } catch (Codegen.Failure unreachable) {
      ctx = null;
    }
    if (ctx != null) {
      return emitWith(ctx.cg(), ctx.doc(), unit, module, fn, cl, m);
    }
    // Fail-closed lane: the legacy BigNat workers need no Codegen internals,
    // so they keep firing exactly as before; everything else declines.
    if (!"ghc-internal".equals(unit)
        || !"GHC.Internal.Bignum.BigNat".equals(module)) {
      return false;
    }
    return emitLegacy(m, cl, fn);
  }

  /**
   * The emission core over an explicitly supplied {@link Codegen} and
   * {@link Doc}: directly unit-testable without going through
   * {@code Codegen.entryBlock}.
   */
  static boolean emitWith(Codegen cg, Doc doc, String unit, String module, Ident fn, Closure cl,
      Codegen.Method m) throws Codegen.Failure {
    if (!"ghc-internal".equals(unit)) {
      return false;
    }
    if ("GHC.Internal.Bignum.BigNat".equals(module)) {
      OpSpec extra = BIGNAT_EXTRA.get(fn.name());
      if (extra != null) {
        if (!cl.free().isEmpty()) {
          return false;
        }
        return emitLifted(cg, doc, m, cl, extra);
      }
    } else {
      OpSpec spec = switch (module) {
        case "GHC.Internal.Bignum.Integer" -> INT_OPS.get(fn.name());
        case "GHC.Internal.Bignum.Natural" -> NAT_OPS.get(fn.name());
        case "GHC.Internal.Show" -> SHOW_OPS.get(fn.name());
        default -> null;
      };
      if (spec != null) {
        if (!cl.free().isEmpty()) {
          return false;
        }
        return emitLifted(cg, doc, m, cl, spec);
      }
      return false;
    }
    return emitLegacy(m, cl, fn);
  }

  /**
   * The legacy BigNat lane: {@code #}-stripped lookup in {@link #OPS}. Needs
   * no {@link Codegen} internals, so the entry point uses it even when the
   * enclosing instance is unreachable.
   */
  private static boolean emitLegacy(Codegen.Method m, Closure cl, Ident fn)
      throws Codegen.Failure {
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

  // ------------------------------------------------------- W6-1 emission

  /** Enclosing {@link Codegen} plus its admitted {@link Doc}. */
  private record Ctx(Codegen cg, Doc doc) {}

  private static volatile VarHandle vhThis;
  private static volatile VarHandle vhDoc;
  private static volatile java.lang.reflect.Field fThis;
  private static volatile java.lang.reflect.Field fDoc;
  private static volatile boolean handlesReady;

  /**
   * Reach the enclosing {@link Codegen} and its {@link Doc} from
   * {@code Codegen.Method m} via {@code MethodHandles.privateLookupIn}.
   * Falls back to reflective access when private lookup is unavailable; both
   * lanes read the same fields without mutating anything.
   */
  private static synchronized void ensureHandles() throws Codegen.Failure {
    if (handlesReady) {
      return;
    }
    try {
      MethodHandles.Lookup l =
          MethodHandles.privateLookupIn(Codegen.class, MethodHandles.lookup());
      vhThis = l.findVarHandle(Codegen.Method.class, "this$0", Codegen.class);
      vhDoc = l.findVarHandle(Codegen.class, "doc", Doc.class);
    } catch (Throwable t) {
      try {
        java.lang.reflect.Field thisField =
            Codegen.Method.class.getDeclaredField("this$0");
        thisField.setAccessible(true);
        java.lang.reflect.Field docField = Codegen.class.getDeclaredField("doc");
        docField.setAccessible(true);
        fThis = thisField;
        fDoc = docField;
      } catch (ReflectiveOperationException e) {
        throw new Codegen.Failure("BigNatIntrinsic cannot reach Codegen internals");
      }
    }
    handlesReady = true;
  }

  /**
   * Cached getter for {@code Codegen.doc}, resolved once via
   * {@code MethodHandles.privateLookupIn} with a reflective fallback. A null
   * result means the internals are unreachable; callers fail closed.
   */
  private static final MethodHandle MH_DOC_GETTER = resolveDocGetter();

  private static volatile java.lang.reflect.Field fDocDirect;

  private static MethodHandle resolveDocGetter() {
    try {
      return MethodHandles.privateLookupIn(Codegen.class, MethodHandles.lookup())
          .findGetter(Codegen.class, "doc", Doc.class);
    } catch (Throwable t) {
      try {
        java.lang.reflect.Field docField = Codegen.class.getDeclaredField("doc");
        docField.setAccessible(true);
        fDocDirect = docField;
      } catch (ReflectiveOperationException e) {
        fDocDirect = null;
      }
      return null;
    }
  }

  /** Reads the admitted {@link Doc} from an explicitly passed {@link Codegen}. */
  private static Doc docOf(Codegen cg) {
    if (cg == null) {
      return null;
    }
    try {
      if (MH_DOC_GETTER != null) {
        return (Doc) MH_DOC_GETTER.invoke(cg);
      }
      java.lang.reflect.Field f = fDocDirect;
      if (f != null) {
        return (Doc) f.get(cg);
      }
    } catch (Throwable t) {
      // Fail closed below.
    }
    return null;
  }

  private static Ctx ctxOf(Codegen.Method m) throws Codegen.Failure {
    ensureHandles();
    try {
      Codegen cg = vhThis != null
          ? (Codegen) vhThis.get(m)
          : (Codegen) fThis.get(m);
      Doc doc = vhDoc != null
          ? (Doc) vhDoc.get(cg)
          : (Doc) fDoc.get(cg);
      return new Ctx(cg, doc);
    } catch (Throwable t) {
      throw new Codegen.Failure("BigNatIntrinsic cannot reach Codegen internals");
    }
  }

  /** Canonical constructor identity key for one extra load. */
  private static String keyOf(Extr e) {
    Map<String, Object> id = new LinkedHashMap<>();
    id.put("entity", "constructor");
    id.put("module", switch (e) {
      case IS, IP, IN -> "GHC.Internal.Bignum.Integer";
      case NS, NB -> "GHC.Internal.Bignum.Natural";
      default -> "GHC.Internal.Types";
    });
    id.put("name", switch (e) {
      case IS -> "IS";
      case IP -> "IP";
      case IN -> "IN";
      case NS -> "NS";
      case NB -> "NB";
      case CONS -> ":";
      case CHAR -> "C#";
      case FALSE -> "False";
      case TRUE -> "True";
      case LT -> "LT";
      case EQ -> "EQ";
      case GT -> "GT";
    });
    id.put("ns", "d");
    id.put("unit", "ghc-internal");
    return Json.render(id);
  }

  private static boolean isInfo(Extr e) {
    return switch (e) {
      case IS, IP, IN, NS, NB, CONS, CHAR -> true;
      default -> false;
    };
  }

  /**
   * Emit the lifted fast path: the fiber, the bound JSTG arguments (lifted
   * lanes pass through as {@code Object}, unlifted {@code BigNat} lanes keep
   * their {@code ByteArray} checkcast), then the constructor {@code Info} and
   * shared nullary loads. Every required constructor key must already exist in
   * {@code doc.constructors()}; otherwise return {@code false} without
   * touching {@code cg.cons} (the manifest requires every {@code cons} entry
   * to have a descriptor).
   */
  private static boolean emitLifted(Codegen cg, Doc doc, Codegen.Method m, Closure cl,
      OpSpec spec) throws Codegen.Failure {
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
      Lane lane = spec.params()[i];
      if (lane == Lane.LREF) {
        if (rep.kind() != Rep.Kind.LIFTED) {
          return false;
        }
      } else if (lane == Lane.REF) {
        if (!rep.isRef()) {
          return false;
        }
      } else if (lane == Lane.WORD) {
        if (rep.kind() != Rep.Kind.WORD) {
          return false;
        }
      } else if (rep.kind() != Rep.Kind.INT) {
        return false;
      }
    }
    if (!resultsMatchLifted(cl.typeReps(), spec.results())) {
      return false;
    }
    for (Extr e : spec.extras()) {
      if (!doc.constructors().containsKey(keyOf(e))) {
        return false;
      }
    }
    CodeBuilder cb = m.cb;
    cb.aload(1);
    for (int i = 0; i < args.size(); i++) {
      Codegen.Local l = m.local(args.get(i).id());
      if (spec.params()[i] == Lane.REF) {
        cb.aload(l.slot());
        cb.checkcast(CD_BYTEARRAY);
      } else if (spec.params()[i] == Lane.LREF) {
        cb.aload(l.slot());
      } else {
        cb.lload(l.slot());
      }
    }
    ClassDesc thisClass = ClassDesc.ofInternalName(cg.className);
    for (Extr e : spec.extras()) {
      String key = keyOf(e);
      if (isInfo(e)) {
        int ci = cg.cons.computeIfAbsent(key, k -> cg.cons.size());
        cb.aload(0);
        cb.getfield(thisClass, "cons", Codegen.CD_INFO_ARR);
        cb.ldc(ci);
        cb.aaload();
      } else {
        cg.cons.computeIfAbsent(key, k -> cg.cons.size());
        int si = cg.statics.computeIfAbsent(key, k -> cg.statics.size());
        cg.staticKinds.put(key, "constructor");
        cb.aload(0);
        cb.getfield(thisClass, "statics", Codegen.CD_OBJECT_ARR);
        cb.ldc(si);
        cb.aaload();
      }
    }
    cb.invokestatic(CD_BIGNATOPS, spec.method(), descriptorLifted(spec));
    Label fallback = cb.newLabel();
    cb.ifeq(fallback);
    cb.ldc(Abi.RETURN);
    cb.ireturn();
    cb.labelBinding(fallback);
    return true;
  }

  /** Fail closed on unexpected result shapes; absent claims impose nothing. */
  private static boolean resultsMatchLifted(List<Rep> typeReps, Lane[] want) {
    if (typeReps == null) {
      return true;
    }
    List<Rep> reps = typeReps.stream().filter(r -> !r.isVoid()).toList();
    if (reps.size() != want.length) {
      return false;
    }
    for (int i = 0; i < reps.size(); i++) {
      if (want[i] == Lane.LREF) {
        if (reps.get(i).kind() != Rep.Kind.LIFTED) {
          return false;
        }
      } else if (want[i] == Lane.REF) {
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

  private static MethodTypeDesc descriptorLifted(OpSpec spec) {
    ClassDesc[] argv = new ClassDesc[1 + spec.params().length + spec.extras().length];
    argv[0] = Codegen.CD_FIBER;
    int i = 1;
    for (Lane lane : spec.params()) {
      argv[i++] = switch (lane) {
        case WORD, INT -> CD_long;
        case REF -> CD_BYTEARRAY;
        case LREF -> CD_Object;
      };
    }
    for (Extr e : spec.extras()) {
      argv[i++] = isInfo(e) ? Codegen.CD_INFO : CD_Object;
    }
    return MethodTypeDesc.of(CD_boolean, argv);
  }
}
