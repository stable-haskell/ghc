// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_boolean;
import static java.lang.constant.ConstantDescs.CD_long;

import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Json;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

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
    GT,
    /** W16-4: {@code GHC.Internal.Real.(:%)} (the {@code Ratio} constructor). */
    RATIO
  }

  /**
   * One supported worker: RTS method plus expected parameter/result lanes.
   *
   * <p>B3: a final class (not a record) so the two JVM descriptors derived
   * from the lanes are computed once per spec at class-load instead of
   * rebuilt (a {@code ClassDesc[]} plus a {@code MethodTypeDesc}) on every
   * emission. The cached values are identical to the per-emission builds.
   */
  private static final class OpSpec {
    private final String method;
    private final Lane[] params;
    private final Lane[] results;
    private final Extr[] extras;
    private final MethodTypeDesc mtLegacy;
    private final MethodTypeDesc mtLifted;

    OpSpec(String method, Lane[] params, Lane[] results, Extr[] extras) {
      this.method = method;
      this.params = params;
      this.results = results;
      this.extras = extras;
      this.mtLegacy = descriptor(params);
      this.mtLifted = descriptorLifted(params, extras);
    }

    OpSpec(String method, Lane[] params, Lane[] results) {
      this(method, params, results, new Extr[0]);
    }

    public String method() {
      return method;
    }

    public Lane[] params() {
      return params;
    }

    public Lane[] results() {
      return results;
    }

    public Extr[] extras() {
      return extras;
    }

    public MethodTypeDesc mtLegacy() {
      return mtLegacy;
    }

    public MethodTypeDesc mtLifted() {
      return mtLifted;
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
  /**
   * W16-4: {@code GHC.Internal.Real} ratio workers. {@code reduce} and
   * {@code %} answer the {@code :%} application (one lifted result);
   * {@code $wreduce} and {@code $w%} are the workers answering the
   * unboxed reduced pair (two lifted results). All take the
   * {@code Integral} dictionary positionally plus numerator and
   * denominator (verified JSTG lanes: three lifted params; see
   * {@code .build/boot-archive/docs/GHC.Internal.Real.jstg.json}).
   */
  private static final Extr[] RATIO_INFOS = {Extr.IS, Extr.IP, Extr.IN, Extr.RATIO};
  /**
   * W28F: {@code GHC.Internal.Real} power workers
   * ({@code $w$spowImpl1}/{@code $w$spowImpl}: {@code (Integer, Int#) ->
   * Integer}): one native {@code integerPowInt} call with zero STG
   * recursive frames (the O(1) {@code pow2} fast path for {@code IS(2)}
   * bases, {@link BigInteger#pow} otherwise; {@code exp < 0} falls through
   * to the exact GHC error path).
   */
  private static final Map<String, OpSpec> POW_OPS = Map.ofEntries(
      Map.entry("$w$spowImpl1",
          new OpSpec("integerPowInt", new Lane[]{L, I}, new Lane[]{L}, INT_INFOS)),
      Map.entry("$w$spowImpl",
          new OpSpec("integerPowInt", new Lane[]{L, I}, new Lane[]{L}, INT_INFOS)));

  private static final Map<String, OpSpec> RATIO_OPS = Map.ofEntries(
      Map.entry("reduce",
          new OpSpec("rationalReduce", new Lane[]{L, L, L}, new Lane[]{L}, RATIO_INFOS)),
      Map.entry("%",
          new OpSpec("rationalReduce", new Lane[]{L, L, L}, new Lane[]{L}, RATIO_INFOS)),
      Map.entry("$wreduce",
          new OpSpec("rationalReducePair", new Lane[]{L, L, L}, new Lane[]{L, L}, INT_INFOS)),
      Map.entry("$w%",
          new OpSpec("rationalReducePair", new Lane[]{L, L, L}, new Lane[]{L, L}, INT_INFOS)));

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
          new OpSpec("integerFromWord", new Lane[]{W}, new Lane[]{L}, INT_FROMWORD)),
      // No "integerFromInt" entry: the pinned frontend binds it as
      // [lifted]->[lifted] (a boxed-Int wrapper casing on I#; see
      // .build/boot-archive/docs/GHC.Internal.Bignum.Integer.jstg.json),
      // so an [int]-lane spec could never validate and fail-closed
      // refused every real call. The unboxed worker is "integerFromInt#"
      // below; the boxed wrapper runs its trivial STG body.
      Map.entry("integerFromInt#",
          new OpSpec("integerFromInt", new Lane[]{I}, new Lane[]{L}, INT_FROMWORD)));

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

  /*
   * Note [W194-01 BigNat Intrinsic Entry Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Every entry point below is a speculation: callers (Codegen.entryBlock)
   * always emit the ordinary STG body right after, so any doubt must fail
   * closed by declining (answering false/null) rather than throwing a raw
   * NullPointerException or emitting a corrupt preamble. Precedence is
   * null carriers, shape mismatch, emit: a null fn/closure/method (or a
   * null Codegen/Doc where one is dereferenced) declines before any lane
   * or constructor-key lookup, and only fully validated shapes reach the
   * CodeBuilder. Null lanes inside validated shapes (a null Binder rep or
   * a null result rep) likewise decline; Codegen.isVoidFormal already
   * treats a null binder as void, so boundArgs keeps that convention.
   * Limb-count edges are runtime values, never structurally visible here,
   * except the pow2 literal exponent: a negative literal exponent always
   * binds slow (the RTS pow2 answers null for it), so tryEmitPow2 declines
   * up front and emits no dead prelude; the legacy body is the exact
   * reference either way. Negative runtime indexes and empty operands
   * stay refused inside BigNatOps (bigNatIndex answers false past either
   * end, nLimbs answers 0 for null/empty), which the triad pins as the
   * oracle contract this file relies on.
   */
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
    if (fn == null || cl == null || m == null) {
      return false;
    }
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
    if (fn == null || cl == null || m == null) {
      return false;
    }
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
    if (cg == null || doc == null || fn == null || cl == null || m == null
        || cl.free() == null || cl.args() == null) {
      return false;
    }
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
        case "GHC.Internal.Real" -> {
          OpSpec pow = POW_OPS.get(fn.name());
          yield pow != null ? pow : RATIO_OPS.get(fn.name());
        }
        default -> null;
      };
      if (spec != null) {
        if (!cl.free().isEmpty()) {
          return false;
        }
        if ("GHC.Internal.Bignum.Integer".equals(module) && ISSpec.of(fn.name()) != null) {
          return emitIntegerWithISSpec(cg, doc, m, cl, spec, ISSpec.of(fn.name()));
        }
        if ("GHC.Internal.Bignum.Integer".equals(module)
            && "integerFromWord".equals(spec.method())) {
          return emitFromWordSpec(cg, doc, m, cl, spec);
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
    if (m == null || cl == null || fn == null) {
      return false;
    }
    String name = fn.name();
    if (name == null) {
      return false;
    }
    while (name.endsWith("#")) {
      name = name.substring(0, name.length() - 1);
    }
    OpSpec spec = OPS.get(name);
    if (spec == null || cl.free() == null || !cl.free().isEmpty()) {
      return false;
    }
    // Binders carry exactly one representation each on this path; void
    // (State#) formals take no lane and are skipped like the intake does.
    List<Binder> args = boundArgs(m, cl);
    if (args == null || args.size() != spec.params().length) {
      return false;
    }
    for (int i = 0; i < args.size(); i++) {
      List<Rep> reps = args.get(i).reps();
      if (reps == null || reps.size() != 1) {
        return false;
      }
      Rep rep = reps.get(0);
      if (rep == null) {
        return false;
      }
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
    cb.invokestatic(CD_BIGNATOPS, spec.method(), spec.mtLegacy());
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
    List<Rep> reps = liveReps(typeReps);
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

  /**
   * B3: bound non-void formals without the per-attempt {@code Stream} pipeline
   * ({@code Spliterator} plus {@code toList} copy) the legacy and lifted
   * lanes used to allocate on every miss.
   */
  private static List<Binder> boundArgs(Codegen.Method m, Closure cl) {
    List<Binder> args = new ArrayList<>(cl.args().size());
    for (Binder b : cl.args()) {
      if (!m.zeroWidth.contains(b.id().key())) {
        args.add(b);
      }
    }
    return args;
  }

  /**
   * B3: live result reps without the per-attempt {@code Stream} pipeline.
   */
  private static List<Rep> liveReps(List<Rep> typeReps) {
    List<Rep> reps = new ArrayList<>(typeReps.size());
    for (Rep r : typeReps) {
      if (!r.isVoid()) {
        reps.add(r);
      }
    }
    return reps;
  }

  /** B3: cold refusal construction, out of the hot speculation emitters. */
  private static Codegen.Failure failISSpec(ISSpec kind) {
    return new Codegen.Failure("IS speculation: unexpected kind " + kind);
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

  /*
   * Note [B3 Compiler Intrinsics Perf]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Every hot intrinsic dispatcher in this file must recognize-and-refuse
   * without allocating: constructor identity keys are interned once per
   * class-load (see EXTRA_KEYS), per-spec JVM descriptors are computed once
   * in OpSpec, live formal/rep filters use one pre-sized pass (no streams),
   * and refusal/failure text is built only in cold helpers. The emitting
   * class descriptor is likewise never rebuilt: Codegen caches
   * ClassDesc.ofInternalName(className) in its final thisClass field, so
   * thisClassOf reads that field through the same private-lookup plus
   * reflective fallback as docOf, and the ofInternalName parse survives
   * only as the cold fallback. All values are identical to the rebuilt
   * ones, so emission is byte-identical.
   */

  /**
   * Cached getter for {@code Codegen.thisClass}, resolved once via
   * {@code MethodHandles.privateLookupIn} with a reflective fallback (same
   * pattern as {@link #docOf}). See Note [B3 Compiler Intrinsics Perf].
   */
  private static final MethodHandle MH_THIS_CLASS_GETTER = resolveThisClassGetter();

  private static volatile java.lang.reflect.Field fThisClassDirect;

  private static MethodHandle resolveThisClassGetter() {
    try {
      return MethodHandles.privateLookupIn(Codegen.class, MethodHandles.lookup())
          .findGetter(Codegen.class, "thisClass", ClassDesc.class);
    } catch (Throwable t) {
      try {
        java.lang.reflect.Field thisClassField = Codegen.class.getDeclaredField("thisClass");
        thisClassField.setAccessible(true);
        fThisClassDirect = thisClassField;
      } catch (ReflectiveOperationException e) {
        fThisClassDirect = null;
      }
      return null;
    }
  }

  /**
   * The emitting class descriptor for {@code cg}, without rebuilding it.
   * See Note [B3 Compiler Intrinsics Perf].
   */
  private static ClassDesc thisClassOf(Codegen cg) {
    try {
      if (MH_THIS_CLASS_GETTER != null) {
        return (ClassDesc) MH_THIS_CLASS_GETTER.invoke(cg);
      }
      java.lang.reflect.Field f = fThisClassDirect;
      if (f != null) {
        return (ClassDesc) f.get(cg);
      }
    } catch (Throwable t) {
      // Fall through to the cold rebuild below.
    }
    return coldThisClass(cg);
  }

  /** Cold rebuild of the emitting class descriptor, out of the hot emitters. */
  private static ClassDesc coldThisClass(Codegen cg) {
    return ClassDesc.ofInternalName(cg.className);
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

  /**
   * B3: hoisted constructor identity keys. {@link #keyOf} renders a fresh
   * {@link LinkedHashMap} through {@link Json#render} per call, but its
   * result is a pure function of the {@link Extr} lane, so every lane is
   * interned once in an {@link java.util.EnumMap} at class-load. Values are
   * byte-identical to per-call {@code keyOf} results.
   */
  private static final Map<Extr, String> EXTRA_KEYS = extraKeys();

  private static Map<Extr, String> extraKeys() {
    Map<Extr, String> out = new java.util.EnumMap<>(Extr.class);
    for (Extr e : Extr.values()) {
      out.put(e, renderKeyOf(e));
    }
    return Map.copyOf(out);
  }

  /** Canonical constructor identity key for one extra load. */
  private static String keyOf(Extr e) {
    return EXTRA_KEYS.get(e);
  }

  private static String renderKeyOf(Extr e) {
    Map<String, Object> id = new LinkedHashMap<>();
    id.put("entity", "constructor");
    id.put("module", switch (e) {
      case IS, IP, IN -> "GHC.Internal.Bignum.Integer";
      case NS, NB -> "GHC.Internal.Bignum.Natural";
      case RATIO -> "GHC.Internal.Real";
      default -> "GHC.Internal.Types";
    });
    id.put("name", switch (e) {
      case IS -> "IS";
      case IP -> "IP";
      case IN -> "IN";
      case NS -> "NS";
      case NB -> "NB";
      case RATIO -> ":%";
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
      case IS, IP, IN, NS, NB, CONS, CHAR, RATIO -> true;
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
    List<Binder> args = validatedArgs(m, cl, spec, doc);
    if (args == null) {
      return false;
    }
    emitSlowCall(cg, m, args, spec);
    return true;
  }

  /**
   * Validate lanes, results, and constructor-key availability for a lifted
   * spec. Answers the bound non-void formals, or {@code null} on any
   * mismatch (without touching {@code cg.cons}, so the manifest
   * invariant stays intact).
   */
  private static List<Binder> validatedArgs(
      Codegen.Method m, Closure cl, OpSpec spec, Doc doc) {
    List<Binder> args = boundArgs(m, cl);
    if (args.size() != spec.params().length) {
      return null;
    }
    for (int i = 0; i < args.size(); i++) {
      List<Rep> reps = args.get(i).reps();
      if (reps == null || reps.size() != 1) {
        return null;
      }
      Rep rep = reps.get(0);
      if (rep == null) {
        return null;
      }
      Lane lane = spec.params()[i];
      if (lane == Lane.LREF) {
        if (rep.kind() != Rep.Kind.LIFTED) {
          return null;
        }
      } else if (lane == Lane.REF) {
        if (!rep.isRef()) {
          return null;
        }
      } else if (lane == Lane.WORD) {
        if (rep.kind() != Rep.Kind.WORD) {
          return null;
        }
      } else if (rep.kind() != Rep.Kind.INT) {
        return null;
      }
    }
    if (!resultsMatchLifted(cl.typeReps(), spec.results())) {
      return null;
    }
    for (Extr e : spec.extras()) {
      if (!doc.constructors().containsKey(keyOf(e))) {
        return null;
      }
    }
    return args;
  }

  /** Index of a constructor {@code Info} load, registering the cons entry. */
  private static int consIdx(Codegen cg, Extr e) {
    return cg.cons.computeIfAbsent(keyOf(e), k -> cg.cons.size());
  }

  /** Index of a shared-nullary static load, registering cons + statics entries. */
  private static int staticIdx(Codegen cg, Extr e) {
    String key = keyOf(e);
    cg.cons.computeIfAbsent(key, k -> cg.cons.size());
    int si = cg.statics.computeIfAbsent(key, k -> cg.statics.size());
    cg.staticKinds.put(key, "constructor");
    return si;
  }

  /**
   * Emit the RTS cold path shared by {@link #emitLifted} and the W16-4
   * inline speculation: the {@code BigNatOps} call plus
   * {@code ifeq fallback; RETURN; fallback:} so a {@code false} return
   * from the RTS op falls through into the normal STG body the caller
   * still emits right after.
   */
  private static void emitSlowCall(Codegen cg, Codegen.Method m, List<Binder> args, OpSpec spec)
      throws Codegen.Failure {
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
    ClassDesc thisClass = thisClassOf(cg);
    for (Extr e : spec.extras()) {
      String key = keyOf(e);
      if (isInfo(e)) {
        int ci = consIdx(cg, e);
        cb.aload(0);
        cb.getfield(thisClass, "cons", Codegen.CD_INFO_ARR);
        cb.ldc(ci);
        cb.aaload();
      } else {
        int si = staticIdx(cg, e);
        cb.aload(0);
        cb.getfield(thisClass, "statics", Codegen.CD_OBJECT_ARR);
        cb.ldc(si);
        cb.aaload();
      }
    }
    cb.invokestatic(CD_BIGNATOPS, spec.method(), spec.mtLifted());
    Label fallback = cb.newLabel();
    cb.ifeq(fallback);
    cb.ldc(Abi.RETURN);
    cb.ireturn();
    cb.labelBinding(fallback);
  }

  /** Fail closed on unexpected result shapes; absent claims impose nothing. */
  private static boolean resultsMatchLifted(List<Rep> typeReps, Lane[] want) {
    if (typeReps == null) {
      return true;
    }
    List<Rep> reps = liveReps(typeReps);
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

  private static MethodTypeDesc descriptorLifted(Lane[] params, Extr[] extras) {
    ClassDesc[] argv = new ClassDesc[1 + params.length + extras.length];
    argv[0] = Codegen.CD_FIBER;
    int i = 1;
    for (Lane lane : params) {
      argv[i++] = switch (lane) {
        case WORD, INT -> CD_long;
        case REF -> CD_BYTEARRAY;
        case LREF -> CD_Object;
      };
    }
    for (Extr e : extras) {
      argv[i++] = isInfo(e) ? Codegen.CD_INFO : CD_Object;
    }
    return MethodTypeDesc.of(CD_boolean, argv);
  }

  // ------------------------- W16-4 inline IS Math.addExact speculation
  //
  // For the hot Integer workers the entry block first speculates that the
  // lifted argument(s) are already-evaluated IS cells carrying the exact
  // Integer IS Info (>95% of dynamic Integer operations in bernoulli,
  // symalg, pidigits, ...): unbox the w0 payload(s) directly in bytecode
  // (guarded by an instanceof plus an Info identity check), compare with
  // lcmp or compute with overflow-checked long arithmetic, and deliver
  // with zero RTS method call and zero allocation. IP/IN inputs, thunks,
  // and 64-bit overflow fall through to the shared BigNatOps cold path
  // emitted right after, which itself routes IS results through the
  // inlineable boxIS seam (INTLIKE -128..255 shared-box hit plus the
  // exact allocCounter charge, so allocLimitEnabled fibers still trip
  // promptly with no bypass).
  //
  // The speculation lives in the shared function tail
  // (Codegen.emitFunctionTail), so both the b<N> entry and any
  // b<N>$direct scalar entry execute the identical prelude and cold
  // path (BigNatOps already handles every shape the prelude declines,
  // so no separate $direct handling exists or is needed). The prelude
  // adds only tens of bytecodes per worker method, well under every
  // ClassLimits method bound.

  static final ClassDesc CD_CON_W1 = ClassDesc.of("ghcjvm.rts.Con$W1");
  static final ClassDesc CD_MATH = ClassDesc.of("java.lang.Math");
  static final MethodTypeDesc MT_MULTIPLY_HIGH =
      MethodTypeDesc.of(CD_long, CD_long, CD_long);
  static final MethodTypeDesc MT_BOXIS =
      MethodTypeDesc.of(Codegen.CD_CON, Codegen.CD_FIBER, CD_long, Codegen.CD_INFO);
  static final MethodTypeDesc MT_FLOOR_MOD =
      MethodTypeDesc.of(CD_long, CD_long, CD_long);

  /**
   * W16-4: the Integer ops carrying an inline IS speculation prelude.
   * Every name here has an INT_OPS entry with LREF lanes; the prelude
   * speculates evaluated IS cells with the exact IS Info. W29B adds the
   * truncating/flooring single divisions ({@code QUOT}/{@code DIV}) and
   * the two-result pairs ({@code QREM}/{@code DMOD}): the only IS-exact
   * shapes are divisor nonzero and not {@code Long.MIN_VALUE / -1}
   * (whose quotient {@code 2^63} packs as {@code IP}); everything else
   * falls through to the shared cold path.
   */
  private enum ISSpec {
    ADD,
    SUB,
    MUL,
    XOR,
    AND,
    OR,
    MOD,
    REM,
    QUOT,
    DIV,
    QREM,
    DMOD,
    NEG,
    ABS,
    EQ_I,
    NE_I,
    LT_I,
    LE_I,
    GT_I,
    GE_I,
    EQ_B,
    NE_B,
    LT_B,
    LE_B,
    GT_B,
    GE_B,
    CMP_ORD;

    static ISSpec of(String name) {
      return switch (name) {
        case "integerAdd" -> ADD;
        case "integerSub" -> SUB;
        case "integerMul" -> MUL;
        case "integerXor" -> XOR;
        case "integerAnd" -> AND;
        case "integerOr" -> OR;
        case "integerMod" -> MOD;
        case "integerRem" -> REM;
        case "integerQuot" -> QUOT;
        case "integerDiv" -> DIV;
        case "integerQuotRem#" -> QREM;
        case "integerDivMod#" -> DMOD;
        case "integerNegate" -> NEG;
        case "integerAbs" -> ABS;
        case "integerEq#" -> EQ_I;
        case "integerNe#" -> NE_I;
        case "integerLt#" -> LT_I;
        case "integerLe#" -> LE_I;
        case "integerGt#" -> GT_I;
        case "integerGe#" -> GE_I;
        case "integerEq" -> EQ_B;
        case "integerNe" -> NE_B;
        case "integerLt" -> LT_B;
        case "integerLe" -> LE_B;
        case "integerGt" -> GT_B;
        case "integerGe" -> GE_B;
        case "integerCompare" -> CMP_ORD;
        default -> null;
      };
    }
  }

  /**
   * Emit the IS speculation prelude followed by the shared cold path.
   * The prelude needs the IS constructor key even for the primop
   * comparisons (whose specs carry no extras), so it is validated
   * explicitly; everything else reuses the lifted validation.
   */
  private static boolean emitIntegerWithISSpec(Codegen cg, Doc doc, Codegen.Method m, Closure cl,
      OpSpec spec, ISSpec kind) throws Codegen.Failure {
    if (cg == null || doc == null || cl == null || m == null) {
      return false;
    }
    List<Binder> args = validatedArgs(m, cl, spec, doc);
    if (args == null) {
      return false;
    }
    if (!doc.constructors().containsKey(keyOf(Extr.IS))) {
      return false;
    }
    CodeBuilder cb = m.cb;
    ClassDesc thisClass = thisClassOf(cg);
    int isCi = consIdx(cg, Extr.IS);
    Label slow = cb.newLabel();
    switch (kind) {
      case ADD, SUB, MUL, XOR, AND, OR, MOD, REM, NEG, ABS ->
          emitArithSpec(cb, cg, thisClass, m, args, kind, isCi, slow);
      case QUOT, DIV ->
          emitQuotDivSpec(cb, cg, thisClass, m, args, kind, isCi, slow);
      case QREM, DMOD ->
          emitQuotRemPairSpec(cb, cg, thisClass, m, args, kind, isCi, slow);
      case EQ_I, NE_I, LT_I, LE_I, GT_I, GE_I ->
          emitCmpISpec(cb, cg, thisClass, m, args, kind, isCi, slow);
      case EQ_B, NE_B, LT_B, LE_B, GT_B, GE_B ->
          emitCmpBoxedSpec(cb, cg, thisClass, m, args, kind, isCi, slow);
      case CMP_ORD -> emitCmpOrdSpec(cb, cg, thisClass, m, args, isCi, slow);
    }
    cb.labelBinding(slow);
    emitSlowCall(cg, m, args, spec);
    return true;
  }

  /**
   * W29B: inline {@code integerFromInt#}/{@code integerFromWord#} (IS
   * construction). Every signed 64-bit payload fits {@code IS}, so the
   * fast path is one {@code boxIS} call (shared-box hit plus exact
   * charge, no allocLimitEnabled bypass) with no RTS worker call;
   * negative words pack as {@code IP} and fall through to the shared
   * cold path, exactly like {@code BigNatOps.integerFromWord}.
   */
  private static boolean emitFromWordSpec(Codegen cg, Doc doc, Codegen.Method m, Closure cl,
      OpSpec spec) throws Codegen.Failure {
    if (cg == null || doc == null || cl == null || m == null) {
      return false;
    }
    List<Binder> args = validatedArgs(m, cl, spec, doc);
    if (args == null || args.size() != 1) {
      return false;
    }
    if (!doc.constructors().containsKey(keyOf(Extr.IS))) {
      return false;
    }
    CodeBuilder cb = m.cb;
    ClassDesc thisClass = thisClassOf(cg);
    int isCi = consIdx(cg, Extr.IS);
    Label slow = cb.newLabel();
    int vSlot = m.local(args.get(0).id()).slot();
    cb.lload(vSlot);
    cb.lconst_0();
    cb.lcmp();
    cb.iflt(slow);
    cb.aload(1);
    cb.getfield(Codegen.CD_FIBER, "r", Codegen.CD_OBJECT_ARR);
    cb.iconst_0();
    cb.aload(1);
    cb.lload(vSlot);
    emitInfoLoad(cb, thisClass, isCi);
    cb.invokestatic(CD_BIGNATOPS, "boxIS", MT_BOXIS);
    cb.aastore();
    cb.ldc(Abi.RETURN);
    cb.ireturn();
    cb.labelBinding(slow);
    emitSlowCall(cg, m, args, spec);
    return true;
  }

  /** Load the constructor {@code Info} at cons index {@code ci}. */
  private static void emitInfoLoad(CodeBuilder cb, ClassDesc thisClass, int ci) {
    cb.aload(0);
    cb.getfield(thisClass, "cons", Codegen.CD_INFO_ARR);
    cb.ldc(ci);
    cb.aaload();
  }

  /** Load the shared nullary static at statics index {@code si}. */
  private static void emitStaticLoad(CodeBuilder cb, ClassDesc thisClass, int si) {
    cb.aload(0);
    cb.getfield(thisClass, "statics", Codegen.CD_OBJECT_ARR);
    cb.ldc(si);
    cb.aaload();
  }

  /**
   * Guard that the lifted local in {@code argSlot} is an evaluated
   * {@code Con.W1} with reference-equal IS {@code Info}; unbox its
   * {@code w0} into the long temp and fall through, else jump to
   * {@code slow}. Every jump to {@code slow} leaves an empty stack so
   * the join verifies (the checked reference is spilled to a temp
   * local instead of lingering under the comparison).
   */
  private static void emitISCheck(CodeBuilder cb, ClassDesc thisClass, Codegen.Method m,
      int argSlot, int isCi, int tempLong, Label slow) {
    Codegen.Local tmpRef = m.alloc(true);
    cb.aload(argSlot);
    cb.instanceOf(CD_CON_W1);
    cb.ifeq(slow);
    cb.aload(argSlot);
    cb.checkcast(CD_CON_W1);
    cb.astore(tmpRef.slot());
    cb.aload(tmpRef.slot());
    cb.getfield(Codegen.CD_CON, "info", Codegen.CD_INFO);
    emitInfoLoad(cb, thisClass, isCi);
    cb.if_acmpne(slow);
    cb.aload(tmpRef.slot());
    cb.getfield(CD_CON_W1, "w0", CD_long);
    cb.lstore(tempLong);
  }

  /** Store {@code 0L}/{@code 1L} into {@code f.w[0]}. */
  private static void emitStoreW(CodeBuilder cb, boolean one) {
    cb.aload(1);
    cb.getfield(Codegen.CD_FIBER, "w", CD_long.arrayType());
    cb.iconst_0();
    if (one) {
      cb.lconst_1();
    } else {
      cb.lconst_0();
    }
    cb.lastore();
  }

  /** Store the static at {@code si} into {@code f.r[0]}. */
  private static void emitStoreStatic(CodeBuilder cb, ClassDesc thisClass, int si) {
    cb.aload(1);
    cb.getfield(Codegen.CD_FIBER, "r", Codegen.CD_OBJECT_ARR);
    cb.iconst_0();
    emitStaticLoad(cb, thisClass, si);
    cb.aastore();
  }

  /**
   * Inline {@code IS} arithmetic: overflow-checked long computation in
   * bytecode, then one {@code boxIS} call (shared-box hit plus exact
   * charge, no allocLimitEnabled bypass) into {@code f.r[0]}.
   * Overflow or a failed guard jumps to {@code slow}.
   */
  private static void emitArithSpec(CodeBuilder cb, Codegen cg, ClassDesc thisClass,
      Codegen.Method m, List<Binder> args, ISSpec kind, int isCi, Label slow)
      throws Codegen.Failure {
    Codegen.Local tA = m.alloc(false);
    Codegen.Local tR = m.alloc(false);
    int aSlot = m.local(args.get(0).id()).slot();
    emitISCheck(cb, thisClass, m, aSlot, isCi, tA.slot(), slow);
    if (kind == ISSpec.NEG || kind == ISSpec.ABS) {
      // Unary: only Long.MIN_VALUE overflows (its negation is IP).
      cb.lload(tA.slot());
      cb.ldc(Long.MIN_VALUE);
      cb.lcmp();
      cb.ifeq(slow);
      if (kind == ISSpec.NEG) {
        cb.lload(tA.slot());
        cb.lneg();
        cb.lstore(tR.slot());
      } else {
        Label nonNeg = cb.newLabel();
        cb.lload(tA.slot());
        cb.lstore(tR.slot());
        cb.lload(tR.slot());
        cb.lconst_0();
        cb.lcmp();
        cb.ifge(nonNeg);
        cb.lload(tR.slot());
        cb.lneg();
        cb.lstore(tR.slot());
        cb.labelBinding(nonNeg);
      }
    } else {
      Codegen.Local tB = m.alloc(false);
      int bSlot = m.local(args.get(1).id()).slot();
      emitISCheck(cb, thisClass, m, bSlot, isCi, tB.slot(), slow);
      switch (kind) {
        case ADD -> {
          cb.lload(tA.slot());
          cb.lload(tB.slot());
          cb.ladd();
          cb.lstore(tR.slot());
          // Overflow iff ((a ^ r) & (b ^ r)) < 0.
          cb.lload(tA.slot());
          cb.lload(tR.slot());
          cb.lxor();
          cb.lload(tB.slot());
          cb.lload(tR.slot());
          cb.lxor();
          cb.land();
          cb.lconst_0();
          cb.lcmp();
          cb.iflt(slow);
        }
        case SUB -> {
          cb.lload(tA.slot());
          cb.lload(tB.slot());
          cb.lsub();
          cb.lstore(tR.slot());
          // Overflow iff ((a ^ b) & (a ^ r)) < 0.
          cb.lload(tA.slot());
          cb.lload(tB.slot());
          cb.lxor();
          cb.lload(tA.slot());
          cb.lload(tR.slot());
          cb.lxor();
          cb.land();
          cb.lconst_0();
          cb.lcmp();
          cb.iflt(slow);
        }
        case MUL -> {
          Codegen.Local tH = m.alloc(false);
          cb.lload(tA.slot());
          cb.lload(tB.slot());
          cb.lmul();
          cb.lstore(tR.slot());
          cb.lload(tA.slot());
          cb.lload(tB.slot());
          cb.invokestatic(CD_MATH, "multiplyHigh", MT_MULTIPLY_HIGH);
          cb.lstore(tH.slot());
          // Overflow iff hi != (r >> 63).
          cb.lload(tH.slot());
          cb.lload(tR.slot());
          cb.bipush(63);
          cb.lshr();
          cb.lcmp();
          cb.ifne(slow);
        }
        case XOR -> {
          // W20-1: bitwise ops never overflow; pure long register op.
          cb.lload(tA.slot());
          cb.lload(tB.slot());
          cb.lxor();
          cb.lstore(tR.slot());
        }
        case AND -> {
          cb.lload(tA.slot());
          cb.lload(tB.slot());
          cb.land();
          cb.lstore(tR.slot());
        }
        case OR -> {
          cb.lload(tA.slot());
          cb.lload(tB.slot());
          cb.lor();
          cb.lstore(tR.slot());
        }
        case REM -> {
          // W20-1: IS rem (truncation); divisor 0 deopts to heap Integer.
          cb.lload(tB.slot());
          cb.lconst_0();
          cb.lcmp();
          cb.ifeq(slow);
          cb.lload(tA.slot());
          cb.lload(tB.slot());
          cb.lrem();
          cb.lstore(tR.slot());
        }
        case MOD -> {
          // W20-1: IS mod (floor); divisor 0 deopts; power-of-2 divisors
          // still route here (C2 folds the mask after inlining floorMod).
          cb.lload(tB.slot());
          cb.lconst_0();
          cb.lcmp();
          cb.ifeq(slow);
          cb.lload(tA.slot());
          cb.lload(tB.slot());
          cb.invokestatic(CD_MATH, "floorMod", MT_FLOOR_MOD);
          cb.lstore(tR.slot());
        }
        default -> throw failISSpec(kind);
      }
    }
    cb.aload(1);
    cb.getfield(Codegen.CD_FIBER, "r", Codegen.CD_OBJECT_ARR);
    cb.iconst_0();
    cb.aload(1);
    cb.lload(tR.slot());
    emitInfoLoad(cb, thisClass, isCi);
    cb.invokestatic(CD_BIGNATOPS, "boxIS", MT_BOXIS);
    cb.aastore();
    cb.ldc(Abi.RETURN);
    cb.ireturn();
  }

  /**
   * W29B: inline {@code IS} truncating/flooring division answering one
   * lifted {@code Integer}. Divisor zero and {@code Long.MIN_VALUE / -1}
   * (whose true quotient {@code 2^63} packs as {@code IP}) jump to {@code
   * slow} so the cold path raises or packs canonically; every other
   * IS/IS shape answers via one {@code boxIS} call with zero RTS method
   * call and zero {@code BigInteger} work, exactly like the {@code
   * BigNatOps.integerQuot}/{@code integerDiv} small legs.
   */
  private static void emitQuotDivSpec(CodeBuilder cb, Codegen cg, ClassDesc thisClass,
      Codegen.Method m, List<Binder> args, ISSpec kind, int isCi, Label slow)
      throws Codegen.Failure {
    Codegen.Local tA = m.alloc(false);
    Codegen.Local tB = m.alloc(false);
    Codegen.Local tR = m.alloc(false);
    int aSlot = m.local(args.get(0).id()).slot();
    int bSlot = m.local(args.get(1).id()).slot();
    emitISCheck(cb, thisClass, m, aSlot, isCi, tA.slot(), slow);
    emitISCheck(cb, thisClass, m, bSlot, isCi, tB.slot(), slow);
    // Divisor zero raises on the slow STG path (divide-by-zero).
    cb.lload(tB.slot());
    cb.lconst_0();
    cb.lcmp();
    cb.ifeq(slow);
    // Long.MIN_VALUE / -1 overflows 64 bits: deopt to the canonical IP leg.
    Label noOverflow = cb.newLabel();
    cb.lload(tA.slot());
    cb.ldc(Long.MIN_VALUE);
    cb.lcmp();
    cb.ifne(noOverflow);
    cb.lload(tB.slot());
    cb.ldc(-1L);
    cb.lcmp();
    cb.ifne(noOverflow);
    cb.goto_(slow);
    cb.labelBinding(noOverflow);
    cb.lload(tA.slot());
    cb.lload(tB.slot());
    if (kind == ISSpec.QUOT) {
      cb.ldiv();
    } else if (kind == ISSpec.DIV) {
      cb.invokestatic(CD_MATH, "floorDiv", MT_FLOOR_MOD);
    } else {
      throw failISSpec(kind);
    }
    cb.lstore(tR.slot());
    cb.aload(1);
    cb.getfield(Codegen.CD_FIBER, "r", Codegen.CD_OBJECT_ARR);
    cb.iconst_0();
    cb.aload(1);
    cb.lload(tR.slot());
    emitInfoLoad(cb, thisClass, isCi);
    cb.invokestatic(CD_BIGNATOPS, "boxIS", MT_BOXIS);
    cb.aastore();
    cb.ldc(Abi.RETURN);
    cb.ireturn();
  }

  /**
   * W29B: inline {@code IS} two-result division answering {@code (q, r)}
   * in {@code f.r[0]}/{@code f.r[1]} via two {@code boxIS} calls (one
   * exact charge each, matching the cold legs). Guards mirror {@link
   * #emitQuotDivSpec}: divisor zero and {@code Long.MIN_VALUE / -1}
   * fall through to the shared cold path.
   */
  private static void emitQuotRemPairSpec(CodeBuilder cb, Codegen cg, ClassDesc thisClass,
      Codegen.Method m, List<Binder> args, ISSpec kind, int isCi, Label slow)
      throws Codegen.Failure {
    Codegen.Local tA = m.alloc(false);
    Codegen.Local tB = m.alloc(false);
    Codegen.Local tQ = m.alloc(false);
    Codegen.Local tR = m.alloc(false);
    int aSlot = m.local(args.get(0).id()).slot();
    int bSlot = m.local(args.get(1).id()).slot();
    emitISCheck(cb, thisClass, m, aSlot, isCi, tA.slot(), slow);
    emitISCheck(cb, thisClass, m, bSlot, isCi, tB.slot(), slow);
    cb.lload(tB.slot());
    cb.lconst_0();
    cb.lcmp();
    cb.ifeq(slow);
    Label noOverflow = cb.newLabel();
    cb.lload(tA.slot());
    cb.ldc(Long.MIN_VALUE);
    cb.lcmp();
    cb.ifne(noOverflow);
    cb.lload(tB.slot());
    cb.ldc(-1L);
    cb.lcmp();
    cb.ifne(noOverflow);
    cb.goto_(slow);
    cb.labelBinding(noOverflow);
    if (kind != ISSpec.QREM && kind != ISSpec.DMOD) {
      throw failISSpec(kind);
    }
    // Both pairs divide once: QREM answers the truncating ldiv/lrem
    // directly, while DMOD adds the O(1) truncating-to-flooring correction
    // below (Math.floorDiv/floorMod semantics). The previous two-call form
    // paid two hardware divisions (floorMod re-runs floorDiv's division).
    // Guards above already exclude divisor zero and Long.MIN_VALUE / -1,
    // so q - 1 and r + y below cannot overflow.
    cb.lload(tA.slot());
    cb.lload(tB.slot());
    cb.ldiv();
    cb.lstore(tQ.slot());
    cb.lload(tA.slot());
    cb.lload(tB.slot());
    cb.lrem();
    cb.lstore(tR.slot());
    if (kind == ISSpec.DMOD) {
      Label divModDone = cb.newLabel();
      cb.lload(tR.slot());
      cb.lconst_0();
      cb.lcmp();
      cb.ifeq(divModDone);
      cb.lload(tR.slot());
      cb.lload(tB.slot());
      cb.lxor();
      cb.lconst_0();
      cb.lcmp();
      cb.ifge(divModDone);
      cb.lload(tQ.slot());
      cb.lconst_1();
      cb.lsub();
      cb.lstore(tQ.slot());
      cb.lload(tR.slot());
      cb.lload(tB.slot());
      cb.ladd();
      cb.lstore(tR.slot());
      cb.labelBinding(divModDone);
    }
    cb.aload(1);
    cb.getfield(Codegen.CD_FIBER, "r", Codegen.CD_OBJECT_ARR);
    cb.iconst_0();
    cb.aload(1);
    cb.lload(tQ.slot());
    emitInfoLoad(cb, thisClass, isCi);
    cb.invokestatic(CD_BIGNATOPS, "boxIS", MT_BOXIS);
    cb.aastore();
    cb.aload(1);
    cb.getfield(Codegen.CD_FIBER, "r", Codegen.CD_OBJECT_ARR);
    cb.iconst_1();
    cb.aload(1);
    cb.lload(tR.slot());
    emitInfoLoad(cb, thisClass, isCi);
    cb.invokestatic(CD_BIGNATOPS, "boxIS", MT_BOXIS);
    cb.aastore();
    cb.ldc(Abi.RETURN);
    cb.ireturn();
  }

  /**
   * Inline {@code IS} comparison answering {@code Int#} {@code 1}/{@code 0}
   * in {@code f.w[0]} with zero RTS call and zero allocation.
   */
  private static void emitCmpISpec(CodeBuilder cb, Codegen cg, ClassDesc thisClass,
      Codegen.Method m, List<Binder> args, ISSpec kind, int isCi, Label slow)
      throws Codegen.Failure {
    Codegen.Local tA = m.alloc(false);
    Codegen.Local tB = m.alloc(false);
    int aSlot = m.local(args.get(0).id()).slot();
    int bSlot = m.local(args.get(1).id()).slot();
    emitISCheck(cb, thisClass, m, aSlot, isCi, tA.slot(), slow);
    emitISCheck(cb, thisClass, m, bSlot, isCi, tB.slot(), slow);
    cb.lload(tA.slot());
    cb.lload(tB.slot());
    cb.lcmp();
    Label isTrue = cb.newLabel();
    Label done = cb.newLabel();
    switch (kind) {
      case EQ_I -> cb.ifeq(isTrue);
      case NE_I -> cb.ifne(isTrue);
      case LT_I -> cb.iflt(isTrue);
      case LE_I -> cb.ifle(isTrue);
      case GT_I -> cb.ifgt(isTrue);
      case GE_I -> cb.ifge(isTrue);
      default -> throw failISSpec(kind);
    }
    emitStoreW(cb, false);
    cb.goto_(done);
    cb.labelBinding(isTrue);
    emitStoreW(cb, true);
    cb.labelBinding(done);
    cb.ldc(Abi.RETURN);
    cb.ireturn();
  }

  /**
   * Inline {@code IS} comparison answering boxed {@code Bool} in
   * {@code f.r[0]} (shared {@code FALSE}/{@code TRUE}, no allocation).
   */
  private static void emitCmpBoxedSpec(CodeBuilder cb, Codegen cg, ClassDesc thisClass,
      Codegen.Method m, List<Binder> args, ISSpec kind, int isCi, Label slow)
      throws Codegen.Failure {
    int siFalse = staticIdx(cg, Extr.FALSE);
    int siTrue = staticIdx(cg, Extr.TRUE);
    Codegen.Local tA = m.alloc(false);
    Codegen.Local tB = m.alloc(false);
    int aSlot = m.local(args.get(0).id()).slot();
    int bSlot = m.local(args.get(1).id()).slot();
    emitISCheck(cb, thisClass, m, aSlot, isCi, tA.slot(), slow);
    emitISCheck(cb, thisClass, m, bSlot, isCi, tB.slot(), slow);
    cb.lload(tA.slot());
    cb.lload(tB.slot());
    cb.lcmp();
    Label isTrue = cb.newLabel();
    Label done = cb.newLabel();
    switch (kind) {
      case EQ_B -> cb.ifeq(isTrue);
      case NE_B -> cb.ifne(isTrue);
      case LT_B -> cb.iflt(isTrue);
      case LE_B -> cb.ifle(isTrue);
      case GT_B -> cb.ifgt(isTrue);
      case GE_B -> cb.ifge(isTrue);
      default -> throw failISSpec(kind);
    }
    emitStoreStatic(cb, thisClass, siFalse);
    cb.goto_(done);
    cb.labelBinding(isTrue);
    emitStoreStatic(cb, thisClass, siTrue);
    cb.labelBinding(done);
    cb.ldc(Abi.RETURN);
    cb.ireturn();
  }

  /**
   * Inline {@code IS} comparison answering boxed {@code Ordering} in
   * {@code f.r[0]} (shared {@code LT}/{@code EQ}/{@code GT}).
   */
  private static void emitCmpOrdSpec(CodeBuilder cb, Codegen cg, ClassDesc thisClass,
      Codegen.Method m, List<Binder> args, int isCi, Label slow)
      throws Codegen.Failure {
    int siLt = staticIdx(cg, Extr.LT);
    int siEq = staticIdx(cg, Extr.EQ);
    int siGt = staticIdx(cg, Extr.GT);
    Codegen.Local tA = m.alloc(false);
    Codegen.Local tB = m.alloc(false);
    Codegen.Local tC = m.alloc(true);
    int aSlot = m.local(args.get(0).id()).slot();
    int bSlot = m.local(args.get(1).id()).slot();
    emitISCheck(cb, thisClass, m, aSlot, isCi, tA.slot(), slow);
    emitISCheck(cb, thisClass, m, bSlot, isCi, tB.slot(), slow);
    cb.lload(tA.slot());
    cb.lload(tB.slot());
    cb.lcmp();
    cb.istore(tC.slot());
    Label isLt = cb.newLabel();
    Label isEq = cb.newLabel();
    Label done = cb.newLabel();
    cb.iload(tC.slot());
    cb.iflt(isLt);
    cb.iload(tC.slot());
    cb.ifeq(isEq);
    emitStoreStatic(cb, thisClass, siGt);
    cb.goto_(done);
    cb.labelBinding(isLt);
    emitStoreStatic(cb, thisClass, siLt);
    cb.goto_(done);
    cb.labelBinding(isEq);
    emitStoreStatic(cb, thisClass, siEq);
    cb.labelBinding(done);
    cb.ldc(Abi.RETURN);
    cb.ireturn();
  }

  /**
   * W20-1: speculative unboxed {@code IS} loop accumulator pattern.
   *
   * <p>Strict {@code IS}-closed {@code Integer} tail loops
   * ({@code loop acc i} where {@code acc} is updated via IS-speculatable
   * {@code add}/{@code sub}/{@code xor}/{@code and}/{@code or} and
   * {@code integerFromInt}) lower to an unboxed {@code long} JVM register
   * loop with overflow deopt to heap {@code Integer}: the fast path keeps
   * {@code acc} in a {@code long} local, checks overflow per step with the
   * same predicate as {@link #emitArithSpec} (bitwise ops never overflow),
   * and jumps to the slow STG body on the first deopt (failed IS guard,
   * {@code add}/{@code sub}/{@code mul} overflow, or {@code mod}/{@code rem}
   * divisor zero). The slow path reconstructs the heap {@code Integer} via
   * {@link ghcjvm.rts.BigNatOps#boxIS} and resumes the generic loop.
   *
   * <p>Compiler hook: {@code Codegen} matches tail-recursive
   * {@code Integer} workers whose body is a single strict case on
   * IS-guarded arithmetic and calls this predicate to validate the
   * accumulator shape; codegen itself stays in {@code Codegen} so this
   * class only owns the IS-speculation predicates and the overflow
   * semantics (identical to the per-op fast paths above).
   */
  static boolean isSpeculativeLoopAccum(String fnName) {
    if (fnName == null) {
      return false;
    }
    return switch (fnName) {
      case "integerAdd", "integerSub", "integerMul",
          "integerXor", "integerAnd", "integerOr",
          "integerMod", "integerRem", "integerFromInt" -> true;
      default -> false;
    };
  }

  /**
   * W20-1: ASCII {@code byte[]} show consumer fusion hook.
   *
   * <p>{@code length (show n)} folds to
   * {@code BigNatOps.integerShowLength(n)} and strict {@code foldl' f z}
   * char-folds over {@code show (n :: Integer)} scan the
   * {@code integerToStringBytes#} primop box (W21-5 {@link FoldShowLowering}
   * consumer-loop rewrite; the {@code BigNatOps.foldShowBytes} entry serves
   * the same scan to direct Java callers), without materializing
   * {@code Con.R2} {@code (:)} cells. The slow path
   * (invalid/non-canonical/oversized inputs) falls back to the ordinary
   * {@code [Char]} spine exactly as {@code integerToString} does.
   */
  static boolean isShowFusionOp(String fnName) {
    return "integerToStringBytes".equals(fnName)
        || "integerShowLength".equals(fnName)
        || "foldShowBytes".equals(fnName)
        || "$fShowInteger_integerToString'".equals(fnName)
        || "$w$cshowsPrec2".equals(fnName);
  }

  // ---------------- W21-5: whole-function fast-path preludes ----------------
  //
  // Each tryEmit* matches a whole top-level function body, emits a fast
  // path that RETURNs on success, binds a slow label, and returns true so
  // the caller falls through to the legacy body (the emitSlowCall
  // protocol). Every path returns false without emitting anything on any
  // mismatch (fail-closed). The fast path only ever reads already-bound
  // formals (no effect duplication, no forcing): anything else falls
  // through to the legacy body.

  private static final Set<String> POW_MODULES =
      // W34S: `(^)` is defined in `GHC.Real` (the JSTG records the defining
      // module `GHC.Internal.Real`); the `Num` entries cover re-export
      // qualification. Without the `Real` entries `isPow2Shape` can never
      // match real GHC output.
      Set.of("GHC.Internal.Num", "GHC.Num", "GHC.Internal.Real", "GHC.Real");
  private static final Set<String> LENGTH_MODULES =
      Set.of("GHC.Internal.List", "GHC.List", "GHC.Internal.Data.Foldable", "Data.Foldable");

  static final MethodTypeDesc MT_POW2 =
      MethodTypeDesc.of(Codegen.CD_CON, Codegen.CD_FIBER, CD_long,
          Codegen.CD_INFO, Codegen.CD_INFO);
  // w279-s1b: MT_SHOWLEN lives in BigNatFastArithShow (the emitted
  // integerShowLength descriptor for the <=4-limb register show lanes).

  /**
   * W21-5: whether the whole body is {@code length (show n)} with a
   * recognized show producer (the W6-1 exact JSTG worker names, gated
   * through {@link Codegen#isShowFusionOp}).
   */
  static boolean isShowLengthShape(Closure cl) {
    if (cl == null) {
      return false;
    }
    return showLengthArg(cl) != null;
  }

  /**
   * W21-5: whether the whole body is {@code (2 :: Integer) ^ k} with a
   * statically literal {@code 2} base.
   */
  static boolean isPow2Shape(Closure cl) {
    if (cl == null) {
      return false;
    }
    return pow2Exp(cl) != null;
  }

  /** The {@code show} argument of a fused {@code length (show n)} body. */
  private record ShowArg(VarArg n) {}

  /** The exponent argument of a {@code 2 ^ k} body. */
  private record PowExp(Arg exp, Long lit) {}

  private static ShowArg showLengthArg(Closure cl) {
    if (cl == null) {
      return null;
    }
    Map<String, Rhs> env = new LinkedHashMap<>();
    Expr cur = cl.body();
    for (int depth = 0; depth < 8; depth++) {
      cur = stripTick(cur);
      if (cur instanceof LetE l) {
        if (l.rec()) {
          return null;
        }
        for (Bind b : l.binds()) {
          env.put(b.binder().id().key(), b.rhs());
        }
        cur = l.body();
        continue;
      }
      if (cur instanceof App app && app.args().size() == 1
          && "length".equals(app.fun().name()) && app.fun().module() != null
          && LENGTH_MODULES.contains(app.fun().module())
          && app.args().get(0) instanceof VarArg list) {
        VarArg n = showProducerArg(env, list.id().key());
        if (n == null) {
          return null;
        }
        Binder nb = formalBinder(cl, n.id().key());
        // The prelude reads the already-bound formal: it must be a lifted
        // reference local (an Integer), never void, never a word lane.
        if (nb == null || nb.reps() == null || nb.reps().size() != 1
            || nb.reps().get(0) == null
            || nb.reps().get(0).kind() != Rep.Kind.LIFTED) {
          return null;
        }
        return new ShowArg(n);
      }
      return null;
    }
    return null;
  }

  /**
   * The show producer behind a list variable: an {@code integerToString} /
   * {@code cshowsPrec2} worker application (W6-1 exact names, gated through
   * {@link Codegen#isShowFusionOp} so the hook has a production caller)
   * with a provably nil tail, returning the rendered {@code Integer}.
   *
   * <p>W21-5: package-visible for {@code FoldShowLowering}, which reuses
   * this exact gate for the {@code foldl'}-over-{@code show} consumer loop.
   */
  static VarArg showProducerArg(Map<String, Rhs> env, String key) {
    if (env == null || key == null) {
      return null;
    }
    Expr e = rhsExpr(env.get(key));
    if (e == null) {
      return null;
    }
    if (!(e instanceof App show)) {
      return null;
    }
    if (!Codegen.isShowFusionOp(show.fun().name())) {
      return null;
    }
    return switch (show.fun().name()) {
      case "$fShowInteger_integerToString'" -> {
        if (show.args().size() != 2 || !(show.args().get(0) instanceof VarArg n)
            || !isNilTail(env, show.args().get(1))) {
          yield null;
        }
        yield n;
      }
      case "$w$cshowsPrec2" -> {
        if (show.args().size() != 3 || !isZeroLit(show.args().get(0))
            || !(show.args().get(1) instanceof VarArg n)
            || !isNilTail(env, show.args().get(2))) {
          yield null;
        }
        yield n;
      }
      default -> null;
    };
  }

  /** Provably empty {@code [Char]} tail: a nil constructor or nil static. */
  private static boolean isNilTail(Map<String, Rhs> env, Arg tail) {
    if (!(tail instanceof VarArg v)) {
      return false;
    }
    Rhs r = env.get(v.id().key());
    if (r instanceof ConRhs c) {
      return "[]".equals(c.con().name()) && c.args().isEmpty();
    }
    // A shared nil static (module-qualified, never a local).
    return r == null && v.id().module() != null && "[]".equals(v.id().name());
  }

  private static boolean isZeroLit(Arg a) {
    return a instanceof LitArg l && "number".equals(l.lit().kind())
        && "0".equals(l.lit().value());
  }

  private static PowExp pow2Exp(Closure cl) {
    if (cl == null || cl.args() == null) {
      return null;
    }
    Map<String, Rhs> env = new LinkedHashMap<>();
    Map<String, Binder> binders = new LinkedHashMap<>();
    for (Binder b : cl.args()) {
      binders.put(b.id().key(), b);
    }
    Expr cur = cl.body();
    for (int depth = 0; depth < 8; depth++) {
      cur = stripTick(cur);
      if (cur instanceof LetE l) {
        if (l.rec()) {
          return null;
        }
        for (Bind b : l.binds()) {
          env.put(b.binder().id().key(), b.rhs());
          binders.put(b.binder().id().key(), b.binder());
        }
        cur = l.body();
        continue;
      }
      if (cur instanceof App app && app.args().size() == 2
          && "^".equals(app.fun().name()) && app.fun().module() != null
          && POW_MODULES.contains(app.fun().module())
          && isLiteralTwo(env, app.args().get(0))) {
        Arg exp = app.args().get(1);
        if (exp instanceof LitArg lit && "number".equals(lit.lit().kind())) {
          try {
            return new PowExp(exp, Long.parseLong(lit.lit().value()));
          } catch (NumberFormatException e) {
            return null;
          }
        }
        if (exp instanceof VarArg v) {
          Binder b = binders.get(v.id().key());
          // Only already-bound formals: reading a local is pure, while
          // evaluating anything else could duplicate effects. Let-bound
          // temporaries are not allocated yet at prelude point, so only
          // formals qualify.
          if (b != null && cl.args().contains(b) && isUnboxedIntRep(b)) {
            return new PowExp(exp, null);
          }
        }
        return null;
      }
      return null;
    }
    return null;
  }

  /** Whether an argument is a statically literal {@code 2} base. */
  private static boolean isLiteralTwo(Map<String, Rhs> env, Arg base) {
    if (!(base instanceof VarArg v)) {
      return false;
    }
    Expr e = rhsExpr(env.get(v.id().key()));
    if (e == null) {
      return false;
    }
    if (!(e instanceof App from)) {
      return false;
    }
    if (!("integerFromInt".equals(from.fun().name())
            || "integerFromInt#".equals(from.fun().name()))
        || !"GHC.Internal.Bignum.Integer".equals(from.fun().module())
        || from.args().size() != 1 || !(from.args().get(0) instanceof LitArg lit)
        || !"number".equals(lit.lit().kind()) || !"2".equals(lit.lit().value())) {
      return false;
    }
    return true;
  }

  private static Binder formalBinder(Closure cl, String key) {
    if (cl == null || cl.args() == null || key == null) {
      return null;
    }
    for (Binder b : cl.args()) {
      if (b.id().key().equals(key)) {
        return b;
      }
    }
    return null;
  }

  private static boolean isUnboxedIntRep(Binder b) {
    if (b == null || b.reps() == null || b.reps().size() != 1) {
      return false;
    }
    Rep r = b.reps().get(0);
    return !r.isRef() && !r.isVoid()
        && (r.kind() == Rep.Kind.INT || r.kind() == Rep.Kind.WORD);
  }

  private static boolean isSingleLiftedResult(Closure cl) {
    return cl.typeReps() != null && cl.typeReps().size() == 1
        && cl.typeReps().get(0) != null
        && cl.typeReps().get(0).kind() == Rep.Kind.LIFTED;
  }

  private static boolean isSingleUnboxedIntResult(Closure cl) {
    return cl.typeReps() != null && cl.typeReps().size() == 1
        && cl.typeReps().get(0) != null
        && cl.typeReps().get(0).kind() == Rep.Kind.INT;
  }

  private static Expr stripTick(Expr e) {
    while (e instanceof TickE t) {
      e = t.body();
    }
    return e;
  }

  /** The tick-stripped body of a closure right-hand side, else null. */
  private static Expr rhsExpr(Rhs r) {
    if (r instanceof Closure c) {
      return stripTick(c.body());
    }
    return null;
  }

  /**
   * W21-5: {@code (2 :: Integer) ^ k} prelude. The exponent is an
   * already-bound unboxed formal (or literal), so the fast path reads one
   * local and calls the single-allocation {@code BigNatOps.pow2}: {@code
   * IS(1L << k)} for {@code 0 <= k < 62}, one {@code IP} limb above. A
   * negative exponent (or any shape doubt) binds slow and runs the legacy
   * generic squaring loop.
   */
  static boolean tryEmitPow2(Codegen cg, Doc doc, Ident fn, Closure cl, Codegen.Method m)
      throws Codegen.Failure {
    if (cg == null || doc == null || fn == null || cl == null || m == null) {
      return false;
    }
    PowExp p = pow2Exp(cl);
    if (p == null || !isSingleLiftedResult(cl)) {
      return false;
    }
    if (p.lit() != null && p.lit() < 0) {
      // A negative literal exponent always binds slow (the RTS pow2 answers
      // null for it), so decline up front and emit no dead prelude; the
      // legacy body the caller emits next is the exact reference either way.
      return false;
    }
    if (!doc.constructors().containsKey(keyOf(Extr.IS))
        || !doc.constructors().containsKey(keyOf(Extr.IP))) {
      return false;
    }
    CodeBuilder cb = m.cb;
    if (p.lit() != null) {
      cb.ldc(p.lit());
    } else {
      VarArg v = (VarArg) p.exp();
      Codegen.Local e = m.local(v.id());
      if (e.ref()) {
        return false;
      }
      cb.lload(e.slot());
    }
    ClassDesc thisClass = thisClassOf(cg);
    int isCi = consIdx(cg, Extr.IS);
    int ipCi = consIdx(cg, Extr.IP);
    // The long exponent is on top of the stack: spill it to a temp BEFORE
    // loading the fiber, so the emitted order matches emitSlowCall (fiber
    // first, then the long payload). Loading the fiber first put a
    // reference under lstore, which the verifier rejects (the long second
    // slot is not assignable from the fiber type).
    Codegen.Local kTmp = m.alloc(false);
    cb.lstore(kTmp.slot());
    cb.aload(1);
    cb.lload(kTmp.slot());
    emitInfoLoad(cb, thisClass, isCi);
    emitInfoLoad(cb, thisClass, ipCi);
    cb.invokestatic(CD_BIGNATOPS, "pow2", MT_POW2);
    Codegen.Local tR = m.alloc(true);
    Label slow = cb.newLabel();
    cb.dup();
    cb.ifnull(slow);
    cb.astore(tR.slot());
    cb.aload(1);
    cb.getfield(Codegen.CD_FIBER, "r", Codegen.CD_OBJECT_ARR);
    cb.iconst_0();
    cb.aload(tR.slot());
    cb.aastore();
    cb.ldc(Abi.RETURN);
    cb.ireturn();
    cb.labelBinding(slow);
    return true;
  }

  /**
   * W21-5: {@code length (show n)} prelude. The rendered {@code Integer} is
   * an already-bound formal, so the fast path calls {@code
   * BigNatOps.integerShowLength} with zero {@code Con.R2} spine cells. An
   * invalid input ({@code -1}) binds slow and runs the legacy spine.
   * w279-s1b: <=4-limb magnitudes answer from the register-only RTS lane
   * (see {@link BigNatFastArithShow}) with no byte[] materialization.
   */
  static boolean tryEmitShowLength(Codegen cg, Doc doc, Ident fn, Closure cl, Codegen.Method m)
      throws Codegen.Failure {
    if (cg == null || doc == null || fn == null || cl == null || m == null) {
      return false;
    }
    ShowArg s = showLengthArg(cl);
    if (s == null || !isSingleUnboxedIntResult(cl)) {
      return false;
    }
    Codegen.Local nLocal = m.local(s.n().id());
    if (!nLocal.ref()) {
      return false;
    }
    CodeBuilder cb = m.cb;
    cb.aload(nLocal.slot());
    cb.invokestatic(CD_BIGNATOPS, "integerShowLength", BigNatFastArithShow.MT_SHOWLEN);
    Codegen.Local tR = m.alloc(false);
    cb.lstore(tR.slot());
    cb.lload(tR.slot());
    cb.ldc(-1L);
    cb.lcmp();
    Label slow = cb.newLabel();
    cb.ifeq(slow);
    cb.aload(1);
    cb.getfield(Codegen.CD_FIBER, "w", CD_long.arrayType());
    cb.iconst_0();
    cb.lload(tR.slot());
    cb.lastore();
    cb.ldc(Abi.RETURN);
    cb.ireturn();
    cb.labelBinding(slow);
    return true;
  }
}
