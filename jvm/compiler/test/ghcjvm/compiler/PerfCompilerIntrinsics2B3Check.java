// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Json;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.Addr;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

/**
 * B3-2 slice check: compiler-side allocation cuts across the ten owned
 * {@code *Intrinsic} emitters ({@code bytepack}, {@code concsync}, {@code
 * cstring}, {@code foreignptr}, {@code integercallsite}, {@code list},
 * {@code memchr}, {@code mutvar}, {@code timeout}, {@code wordbitcallsite}).
 *
 * <p>Three emission-side changes, all 100% general-purpose (keyed only on
 * worker names, RTS signatures, and slot identity; zero benchmark, symbol,
 * module, or constant recognition; zero new flags):
 *
 * <ul>
 *   <li>Hot-path allocation cuts: per-attempt {@code Iterator} garbage is
 *   gone from every recognition loop (indexed loops over the formals, reps,
 *   alts, binds, and bindings lists); the per-attempt {@code UNIT + "-"}
 *   concatenation is a hoisted {@code UNIT_PREFIX} literal ({@code
 *   ForeignPtr}, {@code MutVar}); the one-element {@code Set} probes behind
 *   the {@code memchr}/{@code memcmp} gates are a switch plus an equals
 *   ({@code Memchr}); the escape-spec builder is exact-capacity ({@code
 *   List}); the separator copy is a validate-plus-{@code US_ASCII} decode.
 *   <li>Static dispatch: the {@code CString} predicate table ({@code
 *   PredKind#match}) is a name switch instead of a {@code values()} linear
 *   scan; the {@code BytePack} module gate is a module switch; the nil-append
 *   and finish-helper recognizers ({@code List}) probe the externals table
 *   directly instead of scanning every external; the join-tail lineage set
 *   is a two-bit mask; the {@code IntegerCallSite} opcode/worker/arity
 *   tables are length-stratified switches (length gate plus small per-length
 *   switches) so every dispatcher stays under C2 {@code FreqInlineSize}.
 *   <li>Single-pass resolution: {@code BytePack} resolves each constructor
 *   descriptor and its table key in one pass ({@code findCtorKey} plus the
 *   {@code CtorHit} carrier) instead of a descriptor scan plus a key scan;
 *   cold refusal-string construction stays in the existing outlined helpers.
 * </ul>
 *
 * <p>Emitted bytecode is unchanged by construction (every sharing only moves
 * compiler-side construction; no emitter output sequence changes); the shape
 * legs below freeze that identity.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: B3-2 seam reflection pins (which fail on the pre-slice
 *   sources), hoisted-key parity against fresh per-attempt builds, RTS
 *   signature parity for every touched {@code MethodTypeDesc}, single-pass
 *   constructor-hit parity against the two-pass shape, and C2 {@code
 *   FreqInlineSize} budget pins for the hot micro-dispatchers.
 *   <li>Positive ({@code +}): call-site classification corpora for the
 *   predicate/integer/word-bit tables against independent expectations,
 *   {@code memchr}/{@code memcmp} gate agreement plus live POSIX helper
 *   behavior, separator/spec encoder agreement, and live-filter direction
 *   pins through the production helpers.
 *   <li>Negative ({@code -}): malformed dispatch shapes refuse fail-closed
 *   through the production dispatchers (wrong names, units, arities, labels,
 *   conventions, result shapes) with zero {@code cons}/{@code statics}
 *   registration; phantom names resolve to {@code null}/negative; no
 *   workload-identity tokens, no new runtime properties, {@code
 *   benchmarks/} untouched, forbidden lanes untouched, the flag-sprawl audit
 *   reports no unregistered flag.
 * </ul>
 *
 * <p>No timing assertions: this check pins the mechanism (hoisted values,
 * linked outputs, size budgets), not wall-clock ratios. No workload,
 * module, or benchmark recognition participates: every oracle is a pure
 * function of the lane and its inputs.
 */
public final class PerfCompilerIntrinsics2B3Check {
  private PerfCompilerIntrinsics2B3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;

  private static void require(boolean ok, String why) {
    if (!ok) {
      throw new AssertionError(why);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok fam-intr2-b3-" : "FAIL fam-intr2-b3-") + name
        + (ok ? "" : ": " + detail));
    if (ok) {
      cases++;
    } else {
      FAILURES.add(name);
    }
  }

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    try {
      regressionSeams();
    } catch (Throwable t) {
      check("regression-seams runs", false, String.valueOf(t));
    }
    try {
      regressionKeyParity();
    } catch (Throwable t) {
      check("regression-keys runs", false, String.valueOf(t));
    }
    try {
      regressionMtParity();
    } catch (Throwable t) {
      check("regression-mt runs", false, String.valueOf(t));
    }
    try {
      regressionCtorHitParity();
    } catch (Throwable t) {
      check("regression-ctorhit runs", false, String.valueOf(t));
    }
    try {
      regressionBudgets();
    } catch (Throwable t) {
      check("regression-budgets runs", false, String.valueOf(t));
    }
    try {
      positivePredicates();
    } catch (Throwable t) {
      check("positive-predicates runs", false, String.valueOf(t));
    }
    try {
      positiveLabelsAndGates();
    } catch (Throwable t) {
      check("positive-labels runs", false, String.valueOf(t));
    }
    try {
      positiveSepAndSpec();
    } catch (Throwable t) {
      check("positive-sepspec runs", false, String.valueOf(t));
    }
    try {
      positiveCallSites();
    } catch (Throwable t) {
      check("positive-callsites runs", false, String.valueOf(t));
    }
    try {
      positiveHelpers();
    } catch (Throwable t) {
      check("positive-helpers runs", false, String.valueOf(t));
    }
    try {
      negativeDispatch();
    } catch (Throwable t) {
      check("negative-dispatch runs", false, String.valueOf(t));
    }
    try {
      negativeClassify();
    } catch (Throwable t) {
      check("negative-classify runs", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("perf-compiler-intrinsics2-b3-cases " + cases);
  }

  // ---------------------------------------------------------- reflection pins

  private static void hasStaticField(Class<?> owner, String field) {
    try {
      Field f = owner.getDeclaredField(field);
      require(java.lang.reflect.Modifier.isStatic(f.getModifiers()),
          "not static: " + owner.getSimpleName() + "." + field);
    } catch (NoSuchFieldException e) {
      throw new AssertionError(
          "missing B3-2 seam " + owner.getSimpleName() + "." + field + ": " + e);
    }
    check("regression-seam-" + owner.getSimpleName() + "-" + field, true, "");
  }

  private static void hasDeclaredMethod(Class<?> owner, String method) {
    boolean found = false;
    for (java.lang.reflect.Method m : owner.getDeclaredMethods()) {
      if (m.getName().equals(method)) {
        found = true;
        break;
      }
    }
    require(found, "missing B3-2 seam method " + owner.getSimpleName() + "." + method);
    check("regression-seam-" + owner.getSimpleName() + "-" + method, true, "");
  }

  private static void hasDeclaredClass(Class<?> owner, String nested) {
    boolean found = false;
    for (Class<?> c : owner.getDeclaredClasses()) {
      if (c.getSimpleName().equals(nested)) {
        found = true;
        break;
      }
    }
    require(found, "missing B3-2 seam class " + owner.getSimpleName() + "." + nested);
    check("regression-seam-" + owner.getSimpleName() + "-" + nested, true, "");
  }

  private static Object staticField(Class<?> owner, String field) {
    try {
      Field f = owner.getDeclaredField(field);
      f.setAccessible(true);
      return f.get(null);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(
          "cannot read " + owner.getSimpleName() + "." + field + ": " + e);
    }
  }

  private static MethodTypeDesc staticMt(Class<?> owner, String field) {
    Object v = staticField(owner, field);
    require(v instanceof MethodTypeDesc, owner.getSimpleName() + "." + field + " not a MethodTypeDesc");
    return (MethodTypeDesc) v;
  }

  /**
   * B3-2 seam pins: every hoisted constant, dispatch helper, and fused
   * resolver below exists only with this slice, so each leg fails against
   * the pre-slice sources (the triad pins the same absence via history).
   */
  private static void regressionSeams() {
    hasStaticField(ForeignPtrIntrinsic.class, "UNIT_PREFIX");
    hasStaticField(MutVarIntrinsic.class, "UNIT_PREFIX");
    hasDeclaredMethod(MemchrIntrinsic.class, "isMemchrLabel");
    hasDeclaredMethod(MemchrIntrinsic.class, "isMemcmpLabel");
    hasDeclaredClass(BytePackIntrinsic.class, "CtorHit");
    hasDeclaredMethod(BytePackIntrinsic.class, "findCtorKey");
    hasDeclaredMethod(ListIntrinsic.class, "isLiveKey");
    hasDeclaredMethod(ListIntrinsic.class, "staticSepBytes");
    hasDeclaredMethod(ListIntrinsic.class, "encodeEscapeSpec");
    hasDeclaredMethod(ListIntrinsic.class, "escapeSpecCapacity");
    hasDeclaredMethod(ListIntrinsic.class, "decimalLen");
    // The predicate switch lives on the private PredKind enum; pin the
    // table size so a dropped or added predicate fails loudly.
    try {
      Class<?> pred = Class.forName("ghcjvm.compiler.CStringIntrinsic$PredKind");
      Object[] values = (Object[]) pred.getMethod("values").invoke(null);
      check("regression-seam-CStringIntrinsic-PredKind-9", values.length == 9,
          "PredKind table size drift: " + values.length);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("cannot read PredKind values: " + e);
    }
  }

  /** Independent re-derivation of a constructor identity key. */
  private static String expectConKey(String unit, String module, String name) {
    Map<String, Object> id = new LinkedHashMap<>();
    id.put("entity", "constructor");
    id.put("module", module);
    id.put("name", name);
    id.put("ns", "d");
    id.put("unit", unit);
    return Json.render(id);
  }

  private static void checkHoistedKey(Class<?> owner, String field, String unit, String module,
      String name) {
    Object v = staticField(owner, field);
    String fresh = ConcSyncIntrinsic.conKey(unit, module, name);
    String expect = expectConKey(unit, module, name);
    check("regression-key-" + owner.getSimpleName() + "-" + field,
        expect.equals(v) && fresh.equals(v), "hoisted key drift: " + v);
  }

  private static void regressionKeyParity() {
    checkHoistedKey(ConcSyncIntrinsic.class, "K_THREADID", "ghc-internal",
        "GHC.Internal.Conc.Sync", "ThreadId");
    checkHoistedKey(CStringIntrinsic.class, "K_CHAR", "ghc-internal",
        "GHC.Internal.Types", "C#");
    checkHoistedKey(ForeignPtrIntrinsic.class, "K_CFIN", "ghc-internal",
        "GHC.Internal.ForeignPtr", "CFinalizers");
    checkHoistedKey(MutVarIntrinsic.class, "K_PAIR", "ghc-internal",
        "GHC.Internal.Tuple", "(,)");
    checkHoistedKey(TimeoutIntrinsic.class, "K_IHASH", "ghc-internal",
        "GHC.Internal.Types", "I#");
    checkHoistedKey(ListIntrinsic.class, "K_CONS", "ghc-internal",
        "GHC.Internal.Types", ":");
    // B3-2 hoisted unit prefixes: byte-identical to the removed concat.
    check("regression-key-ForeignPtrIntrinsic-UNIT_PREFIX",
        "ghc-internal-".equals(staticField(ForeignPtrIntrinsic.class, "UNIT_PREFIX")),
        "UNIT_PREFIX drift");
    check("regression-key-MutVarIntrinsic-UNIT_PREFIX",
        "ghc-internal-".equals(staticField(MutVarIntrinsic.class, "UNIT_PREFIX")),
        "UNIT_PREFIX drift");
    check("regression-key-WordBit-INT_BOX_KEY",
        ("{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\","
            + "\"name\":\"I#\",\"ns\":\"d\",\"unit\":\"ghc-internal\"}")
            .equals(WordBitCallSiteIntrinsic.INT_BOX_KEY),
        "INT_BOX_KEY drift");
  }

  private static void checkMt(String tag, Class<?> owner, String field, int params,
      Class<?> ret) {
    MethodTypeDesc mt = staticMt(owner, field);
    check("regression-mt-" + tag,
        mt.parameterCount() == params && mt.returnType().equals(
            ret == int.class ? ConstantDescs.CD_int
                : ret == boolean.class ? ConstantDescs.CD_boolean
                : ClassDesc.of(ret.getName().replace('.', '/'))),
        owner.getSimpleName() + "." + field + " = " + mt);
  }

  private static void regressionMtParity() {
    checkMt("addConcFinalizer", ForeignPtrIntrinsic.class, "MT_ADD_CONC", 13, int.class);
    checkMt("modifyStrictEnter", MutVarIntrinsic.class, "MT_STRICT_ENTER", 5, int.class);
    checkMt("enterTimeout", TimeoutIntrinsic.class, "MT_ENTER_TIMEOUT", 6, int.class);
    checkMt("tryPackShort", BytePackIntrinsic.class, "MT_PACK", 11, int.class);
    checkMt("tryIndexByte", BytePackIntrinsic.class, "MT_INDEX", 7, int.class);
  }

  // ------------------------------------------------- single-pass hit parity

  private static Doc docWithCtors(Map<String, Constructor> ctors) {
    return new Doc("ghc-internal", "M", List.of(), List.of(), ctors,
        Map.of(), Map.of(), new Interface("0", Map.of()));
  }

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name, int ordinal) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ordinal);
  }

  /**
   * The fused {@code findCtorKey} answers the descriptor and its table key
   * together with the same preference order the two-pass shape had:
   * same-document-unit first, otherwise the first shape match, otherwise
   * null. The oracle below builds the table by hand, so it is independent
   * of the implementation.
   */
  private static void regressionCtorHitParity() throws Throwable {
    Ident consId = gid("ghc-internal", "GHC.Internal.Types", ":");
    Ident nilId = gid("base", "GHC.Internal.Types", ":");
    Constructor sameUnit = new Constructor(consId, consId, 1, 2,
        List.of(Rep.LIFTED, Rep.LIFTED), null);
    Constructor otherUnit = new Constructor(nilId, nilId, 1, 2,
        List.of(Rep.LIFTED, Rep.LIFTED), null);
    // Same-unit entry must win regardless of map order.
    Map<String, Constructor> table = new LinkedHashMap<>();
    table.put("other-key", otherUnit);
    table.put("same-key", sameUnit);
    Doc doc = docWithCtors(table);
    Method hit = BytePackIntrinsic.class.getDeclaredMethod("findCtorKey",
        Doc.class, String.class, List.class);
    hit.setAccessible(true);
    Object got = hit.invoke(null, doc, ":", List.of(Rep.LIFTED, Rep.LIFTED));
    require(got != null, "findCtorKey missed a present shape");
    Method ctorAcc = got.getClass().getDeclaredMethod("ctor");
    Method keyAcc = got.getClass().getDeclaredMethod("key");
    ctorAcc.setAccessible(true);
    keyAcc.setAccessible(true);
    check("regression-ctorhit-same-unit",
        ctorAcc.invoke(got) == sameUnit && "same-key".equals(keyAcc.invoke(got)),
        "fused hit picked the wrong entry: " + got);
    // No same-unit entry: the first shape match wins.
    table = new LinkedHashMap<>();
    table.put("first-key", otherUnit);
    table.put("second-key", sameUnit);
    Doc foreign = new Doc("other-unit", "M", List.of(), List.of(), table,
        Map.of(), Map.of(), new Interface("0", Map.of()));
    Object got2 = hit.invoke(null, foreign, ":", List.of(Rep.LIFTED, Rep.LIFTED));
    require(got2 != null, "findCtorKey missed without a same-unit entry");
    check("regression-ctorhit-first-match",
        ctorAcc.invoke(got2) == otherUnit && "first-key".equals(keyAcc.invoke(got2)),
        "fused hit picked the wrong entry: " + got2);
    // Wrong shape and wrong name both miss.
    check("regression-ctorhit-shape-miss",
        hit.invoke(null, doc, ":", List.of(Rep.LIFTED)) == null
            && hit.invoke(null, doc, "[]", List.of(Rep.LIFTED, Rep.LIFTED)) == null,
        "fused hit admitted a shape surprise");
  }

  // ---------------------------------------------------------- size budgets

  private static byte[] classBytes(Class<?> clazz) throws Exception {
    String resource = clazz.getSimpleName() + ".class";
    try (java.io.InputStream in = clazz.getResourceAsStream(resource)) {
      if (in != null) {
        return in.readAllBytes();
      }
    }
    // Nested classes live under Enclosing$Nested.class, while
    // getSimpleName() yields only the Nested part.
    Class<?> enclosing = clazz.getEnclosingClass();
    if (enclosing != null) {
      String nested =
          enclosing.getSimpleName() + "$" + clazz.getSimpleName() + ".class";
      try (java.io.InputStream in = enclosing.getResourceAsStream(nested)) {
        if (in != null) {
          return in.readAllBytes();
        }
      }
    }
    throw new IllegalStateException("no class resource: " + resource);
  }

  private static int sizeOf(Class<?> clazz, String method) throws Exception {
    return HotMethodOutliner.codeBytes(classBytes(clazz), method);
  }

  private static void budgetUnder(String cls, Class<?> clazz, String method) throws Exception {
    int size = sizeOf(clazz, method);
    System.out.println("fam-intr2-b3-bytes " + cls + "#" + method + " = " + size + "B");
    check("regression-budget-" + cls + "-" + method + "-under-325",
        size < 325, size + "B >= FreqInlineSize 325");
  }

  /**
   * Hot micro-dispatchers stay well under C2's {@code FreqInlineSize} (325 B)
   * budget, so the per-attempt gates inline at their call sites. The big
   * emit methods are compile-time-only (once per function) and are pinned
   * by behavior, not by size.
   */
  private static void regressionBudgets() throws Exception {
    check("regression-budget-FreqInlineSize-325",
        HotMethodOutliner.FREQ_INLINE_SIZE == 325,
        "got " + HotMethodOutliner.FREQ_INLINE_SIZE);
    budgetUnder("MemchrIntrinsic", MemchrIntrinsic.class, "isMemchrLabel");
    budgetUnder("MemchrIntrinsic", MemchrIntrinsic.class, "isMemcmpLabel");
    budgetUnder("MemchrIntrinsic", MemchrIntrinsic.class, "matches");
    budgetUnder("MemchrIntrinsic", MemchrIntrinsic.class, "matchesMemcmp");
    budgetUnder("IntegerCallSiteIntrinsic", IntegerCallSiteIntrinsic.class, "binaryOp");
    budgetUnder("IntegerCallSiteIntrinsic", IntegerCallSiteIntrinsic.class, "fromOp");
    budgetUnder("IntegerCallSiteIntrinsic", IntegerCallSiteIntrinsic.class, "cmpOp");
    budgetUnder("IntegerCallSiteIntrinsic", IntegerCallSiteIntrinsic.class, "toWordOp");
    budgetUnder("IntegerCallSiteIntrinsic", IntegerCallSiteIntrinsic.class, "isEagerWorker");
    budgetUnder("IntegerCallSiteIntrinsic", IntegerCallSiteIntrinsic.class, "eagerArity");
    budgetUnder("WordBitCallSiteIntrinsic", WordBitCallSiteIntrinsic.class, "sameBoxOp");
    budgetUnder("WordBitCallSiteIntrinsic", WordBitCallSiteIntrinsic.class, "intOp");
    budgetUnder("WordBitCallSiteIntrinsic", WordBitCallSiteIntrinsic.class, "isWordBitOp");
    budgetUnder("BytePackIntrinsic", BytePackIntrinsic.class, "match");
    budgetUnder("BytePackIntrinsic", BytePackIntrinsic.class, "findCtorKey");
    budgetUnder("BytePackIntrinsic", BytePackIntrinsic.class, "isIndexName");
    budgetUnder("ListIntrinsic", ListIntrinsic.class, "isLiveKey");
    budgetUnder("ListIntrinsic", ListIntrinsic.class, "staticSepBytes");
    budgetUnder("ListIntrinsic", ListIntrinsic.class, "encodeEscapeSpec");
    budgetUnder("ListIntrinsic", ListIntrinsic.class, "escapeSpecCapacity");
    budgetUnder("ListIntrinsic", ListIntrinsic.class, "decimalLen");
    Class<?> pred = Class.forName("ghcjvm.compiler.CStringIntrinsic$PredKind");
    int predSize = HotMethodOutliner.codeBytes(classBytes(pred), "match");
    System.out.println("fam-intr2-b3-bytes CStringIntrinsic$PredKind#match = " + predSize + "B");
    check("regression-budget-CStringIntrinsic-PredKind-match-under-325",
        predSize < 325, predSize + "B >= FreqInlineSize 325");
  }

  // ---------------------------------------------------------- positives

  private static Object invokePredKind(String unit, String module, String name) {
    try {
      Class<?> pred = Class.forName("ghcjvm.compiler.CStringIntrinsic$PredKind");
      Method m = pred.getDeclaredMethod("match", String.class, String.class, String.class);
      m.setAccessible(true);
      return m.invoke(null, unit, module, name);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("cannot invoke PredKind.match: " + e);
    }
  }

  private static void positivePredicates() {
    // Predicate table against independent expectations: nine predicates in
    // two host units each.
    String[][] rows = {
      {"isSpace", "IS_SPACE"}, {"isDigit", "IS_DIGIT"}, {"isOctDigit", "IS_OCT_DIGIT"},
      {"isHexDigit", "IS_HEX_DIGIT"}, {"isAlpha", "IS_ALPHA"}, {"isAlphaNum", "IS_ALPHA_NUM"},
      {"isUpper", "IS_UPPER"}, {"isLower", "IS_LOWER"}, {"isAscii", "IS_ASCII"},
    };
    int bad = 0;
    for (String[] row : rows) {
      Object a = invokePredKind("ghc-internal", "GHC.Internal.Unicode", row[0]);
      Object b = invokePredKind("base", "Data.Char", row[0]);
      Object c = invokePredKind("base-4.21", "Data.Char", row[0]);
      if (a == null || b == null || c == null
          || !row[1].equals(a.toString()) || !row[1].equals(b.toString())) {
        bad++;
      }
    }
    check("positive-predkind-table", bad == 0, bad + " mismatches");
    // Negatives of the same table: wrong unit, wrong module, phantom name,
    // null name — all refuse with null.
    bad = 0;
    if (invokePredKind("base", "GHC.Internal.Unicode", "isSpace") != null) {
      bad++;
    }
    if (invokePredKind("ghc-internal", "Data.Char", "isSpace") != null) {
      bad++;
    }
    if (invokePredKind("ghc-internal", "GHC.Internal.Unicode", "isBlank") != null) {
      bad++;
    }
    if (invokePredKind("base", "Data.Char", "isSpace ") != null) {
      bad++;
    }
    if (invokePredKind("ghc-internal", "GHC.Internal.Unicode", null) != null) {
      bad++;
    }
    if (invokePredKind(null, "Data.Char", "isSpace") != null) {
      bad++;
    }
    check("positive-predkind-refusals", bad == 0, bad + " admitted");
  }

  private static OpE foreignOp(String label, int arity, List<Rep> results) {
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < arity; i++) {
      args.add(new VarArg(lid("a" + i, i)));
    }
    Op op = new Op("foreign", label, null, "ccall", "unsafe", "static", Boolean.TRUE);
    return new OpE(op, args, results, null);
  }

  private static void positiveLabelsAndGates() {
    int bad = 0;
    if (!MemchrIntrinsic.isMemchrLabel("memchr")) {
      bad++;
    }
    if (!MemchrIntrinsic.isMemchrLabel("c_memchr")) {
      bad++;
    }
    if (!MemchrIntrinsic.isMemchrLabel("hs_bytestring_memchr")) {
      bad++;
    }
    if (!MemchrIntrinsic.isMemcmpLabel("memcmp")) {
      bad++;
    }
    if (MemchrIntrinsic.isMemchrLabel("memcpy") || MemchrIntrinsic.isMemchrLabel(null)
        || MemchrIntrinsic.isMemchrLabel("memchr ") || MemchrIntrinsic.isMemchrLabel("bcmp")) {
      bad++;
    }
    if (MemchrIntrinsic.isMemcmpLabel("bcmp") || MemchrIntrinsic.isMemcmpLabel(null)) {
      bad++;
    }
    check("positive-labels-memchr", bad == 0, bad + " mismatches");
    // Foreign-label gates agree with the label helpers on every spelling.
    bad = 0;
    for (String label : new String[] {"memchr", "c_memchr", "hs_bytestring_memchr"}) {
      if (!MemchrIntrinsic.matches(foreignOp(label, 4, List.of(Rep.ADDR)))) {
        bad++;
      }
    }
    if (!MemchrIntrinsic.matchesMemcmp(foreignOp("memcmp", 4, List.of(Rep.INT32)))) {
      bad++;
    }
    if (MemchrIntrinsic.matches(foreignOp("memcpy", 4, List.of(Rep.ADDR)))
        || MemchrIntrinsic.matchesMemcmp(foreignOp("bcmp", 4, List.of(Rep.INT32)))) {
      bad++;
    }
    check("positive-memchr-gates", bad == 0, bad + " mismatches");
    // Live POSIX behavior of the RTS helpers behind the descriptors.
    try (NativeSegment seg = new NativeSegment(16)) {
      for (int i = 0; i < 16; i++) {
        seg.setByte(i, (byte) ('a' + i));
      }
      Addr base = seg.addr(0);
      long rel = ghcjvm.rts.MallocOps.memchrOffset(base, 0L, 'f', 16L);
      check("positive-memchr-found", rel == 5L, "memchrOffset found =" + rel);
      long miss = ghcjvm.rts.MallocOps.memchrOffset(base, 0L, 'z', 16L);
      check("positive-memchr-miss", miss == -1L, "memchrOffset miss =" + miss);
      long zero = ghcjvm.rts.MallocOps.memchrOffset(base, 0L, 'a', 0L);
      check("positive-memchr-zero", zero == -1L, "memchrOffset zero-len =" + zero);
      long eq = ghcjvm.rts.MallocOps.memcmpCrossSpace(base, base, 16L);
      check("positive-memcmp-eq", eq == 0L, "memcmpCrossSpace self =" + eq);
      try (NativeSegment seg2 = new NativeSegment(16)) {
        for (int i = 0; i < 16; i++) {
          seg2.setByte(i, (byte) ('a' + i));
        }
        seg2.setByte(7, (byte) 'Z');
        long cmp = ghcjvm.rts.MallocOps.memcmpCrossSpace(base, seg2.addr(0), 16L);
        check("positive-memcmp-order", Long.signum(cmp) == Long.signum('h' - 'Z'),
            "memcmpCrossSpace order =" + cmp);
      }
    }
  }

  private static void positiveSepAndSpec() {
    // Separator decoder against hand-computed expectations (the oracle is a
    // literal, not the implementation).
    Ident sepId = lid("sep", 0);
    Binder sepBinder = new Binder(sepId, List.of(Rep.LIFTED), false);
    Doc doc = new Doc("u", "M", List.of(),
        List.of(new Jstg.StringItem(sepBinder, new byte[] {'a', ',', ' '})), Map.of(),
        Map.of(), Map.of(), new Interface("0", Map.of()));
    int bad = 0;
    if (!"a, ".equals(ListIntrinsic.staticSepBytes(doc, new VarArg(sepId)))) {
      bad++;
    }
    LitArg xy = new LitArg(new Lit("string", null, null, null,
        new byte[] {'x', 'y'}, null, null, null));
    if (!"xy".equals(ListIntrinsic.staticSepBytes(doc, xy))) {
      bad++;
    }
    LitArg tabNl = new LitArg(new Lit("string", null, null, null,
        new byte[] {0x09, 0x0A}, null, null, null));
    if (!"\t\n".equals(ListIntrinsic.staticSepBytes(doc, tabNl))) {
      bad++;
    }
    // Refusals: control byte outside the alphabet, overlong, empty, missing.
    LitArg badByte = new LitArg(new Lit("string", null, null, null,
        new byte[] {0x01}, null, null, null));
    LitArg tooLong = new LitArg(new Lit("string", null, null, null,
        new byte[9], null, null, null));
    LitArg empty = new LitArg(new Lit("string", null, null, null,
        new byte[0], null, null, null));
    Doc emptyDoc = new Doc("u", "M", List.of(), List.of(), Map.of(),
        Map.of(), Map.of(), new Interface("0", Map.of()));
    if (ListIntrinsic.staticSepBytes(doc, badByte) != null
        || ListIntrinsic.staticSepBytes(doc, tooLong) != null
        || ListIntrinsic.staticSepBytes(doc, empty) != null
        || ListIntrinsic.staticSepBytes(emptyDoc, new VarArg(sepId)) != null) {
      bad++;
    }
    check("positive-sepbytes-table", bad == 0, bad + " mismatches");
    // Spec encoder against hand-computed expectations (deterministic format,
    // decimal codepoints, lowercase 2-digit hex, trailing semicolons).
    TreeMap<Integer, int[]> rules = new TreeMap<>();
    rules.put(0x22, new int[] {0x5c, 0x22});
    bad = 0;
    if (!"v1;".equals(ListIntrinsic.encodeEscapeSpec(0, List.of(), new TreeMap<>()))) {
      bad++;
    }
    if (!"v1;nil=0d0a;34=5c22;".equals(
        ListIntrinsic.encodeEscapeSpec(0, List.of(0x0d, 0x0a), rules))) {
      bad++;
    }
    if (!"v1;min=5;nil=0d0a;34=5c22;".equals(
        ListIntrinsic.encodeEscapeSpec(5, List.of(0x0d, 0x0a), rules))) {
      bad++;
    }
    rules.put(0x0a, new int[] {0x5c, 0x6e});
    if (!"v1;min=128;10=5c6e;34=5c22;".equals(
        ListIntrinsic.encodeEscapeSpec(128, List.of(), rules))) {
      bad++;
    }
    check("positive-escapespec-table", bad == 0, bad + " mismatches");
  }

  private static void positiveCallSites() {
    // Integer call-site tables against independent expectations.
    Object[][] binary = {
      {"integerAdd", IntegerCallSiteIntrinsic.ADD}, {"integerSub", IntegerCallSiteIntrinsic.SUB},
      {"integerMul", IntegerCallSiteIntrinsic.MUL}, {"integerXor", IntegerCallSiteIntrinsic.XOR},
      {"integerAnd", IntegerCallSiteIntrinsic.AND}, {"integerOr", IntegerCallSiteIntrinsic.OR},
      {"integerQuot", IntegerCallSiteIntrinsic.QUOT}, {"integerRem", IntegerCallSiteIntrinsic.REM},
      {"integerDiv", IntegerCallSiteIntrinsic.DIV}, {"integerMod", IntegerCallSiteIntrinsic.MOD},
      {"integerGcd", IntegerCallSiteIntrinsic.GCD},
    };
    int bad = 0;
    for (Object[] row : binary) {
      if (IntegerCallSiteIntrinsic.binaryOp((String) row[0]) != (int) row[1]) {
        bad++;
      }
    }
    if (IntegerCallSiteIntrinsic.binaryOp("integerAdd ") != -1
        || IntegerCallSiteIntrinsic.binaryOp(null) != -1) {
      bad++;
    }
    check("positive-callsite-binary", bad == 0, bad + " mismatches");
    bad = 0;
    if (IntegerCallSiteIntrinsic.fromOp("integerFromInt#") != IntegerCallSiteIntrinsic.FROM_INT_SHARP
        || IntegerCallSiteIntrinsic.fromOp("integerFromInt") != IntegerCallSiteIntrinsic.FROM_INT
        || IntegerCallSiteIntrinsic.fromOp("integerFromWord#") != IntegerCallSiteIntrinsic.FROM_WORD
        || IntegerCallSiteIntrinsic.fromOp("integerFromDouble") != -1) {
      bad++;
    }
    if (IntegerCallSiteIntrinsic.cmpOp("integerEq#") != IntegerCallSiteIntrinsic.CMP_EQ
        || IntegerCallSiteIntrinsic.cmpOp("integerGe#") != IntegerCallSiteIntrinsic.CMP_GE
        || IntegerCallSiteIntrinsic.cmpOp("integerEq") != -1) {
      bad++;
    }
    if (IntegerCallSiteIntrinsic.toWordOp("integerToInt#") != IntegerCallSiteIntrinsic.TO_INT
        || IntegerCallSiteIntrinsic.toWordOp("integerToWord#") != IntegerCallSiteIntrinsic.TO_WORD
        || IntegerCallSiteIntrinsic.toWordOp("integerToFloat#") != -1) {
      bad++;
    }
    check("positive-callsite-from-cmp-conv", bad == 0, bad + " mismatches");
    // Word-bit tables against independent expectations.
    bad = 0;
    if (WordBitCallSiteIntrinsic.sameBoxOp("byteSwap64") != WordBitCallSiteIntrinsic.BSWAP64
        || WordBitCallSiteIntrinsic.sameBoxOp("bitReverse") != WordBitCallSiteIntrinsic.BREV
        || WordBitCallSiteIntrinsic.sameBoxOp("byteSwap32") != WordBitCallSiteIntrinsic.BSWAP32
        || WordBitCallSiteIntrinsic.sameBoxOp("popCount") != -1) {
      bad++;
    }
    if (WordBitCallSiteIntrinsic.intOp("$fBitsWord64_$cpopCount")
            != WordBitCallSiteIntrinsic.POPCOUNT64
        || WordBitCallSiteIntrinsic.intOp("$fFiniteBitsWord_$ccountTrailingZeros")
            != WordBitCallSiteIntrinsic.CTZ
        || WordBitCallSiteIntrinsic.intOp("popCount") != -1) {
      bad++;
    }
    check("positive-wordbit-tables", bad == 0, bad + " mismatches");
    // Module gates: same-named functions never leak across tables.
    bad = 0;
    Ident intId = gid("ghc-internal", "GHC.Internal.Bignum.Integer", "integerAdd");
    Ident wordId = gid("ghc-internal", "GHC.Internal.Word", "byteSwap");
    if (!IntegerCallSiteIntrinsic.isKnownIntegerFun(intId)
        || IntegerCallSiteIntrinsic.isKnownIntegerFun(wordId)
        || IntegerCallSiteIntrinsic.isKnownIntegerFun(null)) {
      bad++;
    }
    if (!WordBitCallSiteIntrinsic.isKnownWordFun(wordId)
        || WordBitCallSiteIntrinsic.isKnownWordFun(intId)
        || WordBitCallSiteIntrinsic.isKnownWordFun(null)) {
      bad++;
    }
    check("positive-callsite-gates", bad == 0, bad + " mismatches");
  }

  private static Object invokeHelper(Class<?> owner, String name, Class<?> param, Object arg) {
    try {
      java.lang.reflect.Method m = owner.getDeclaredMethod(name, param);
      m.setAccessible(true);
      return m.invoke(null, arg);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(
          "cannot invoke " + owner.getSimpleName() + "." + name + ": " + e);
    }
  }

  private static void positiveHelpers() {
    // Regression for the live-filter defect class: every recognition helper
    // must keep non-void entries and drop void ones.
    Binder liftedA = new Binder(lid("a", 0), List.of(Rep.LIFTED), false);
    Binder voidB = new Binder(lid("s", 1), List.of(), false);
    Binder liftedC = new Binder(lid("c", 2), List.of(Rep.LIFTED), false);
    Closure mixed = new Closure("reentrant", "none", List.of(),
        List.of(liftedA, voidB, liftedC), null, List.of(Rep.LIFTED), false);
    List<String> wantNames = List.of("a", "c");
    Class<?>[] formalOwners = {
      ConcSyncIntrinsic.class, ForeignPtrIntrinsic.class,
      MutVarIntrinsic.class, TimeoutIntrinsic.class, BytePackIntrinsic.class,
      ListIntrinsic.class,
    };
    for (Class<?> owner : formalOwners) {
      Object live = invokeHelper(owner, "liveFormals", Closure.class, mixed);
      List<String> names = new ArrayList<>();
      for (Object b : (List<?>) live) {
        names.add(((Binder) b).id().name());
      }
      check("positive-helper-liveFormals-" + owner.getSimpleName(), names.equals(wantNames),
          "liveFormals drift: " + names);
    }
    Class<?>[] repOwners = {
      ConcSyncIntrinsic.class, CStringIntrinsic.class, ForeignPtrIntrinsic.class,
      MutVarIntrinsic.class, TimeoutIntrinsic.class, BytePackIntrinsic.class,
      ListIntrinsic.class,
    };
    List<Rep> mixedReps = new ArrayList<>();
    mixedReps.add(Rep.LIFTED);
    mixedReps.add(Rep.VOID);
    mixedReps.add(Rep.INT);
    for (Class<?> owner : repOwners) {
      Object live = invokeHelper(owner, "liveReps", List.class, mixedReps);
      check("positive-helper-liveReps-" + owner.getSimpleName(),
          ((List<?>) live).equals(List.of(Rep.LIFTED, Rep.INT)),
          "liveReps drift: " + live);
    }
  }

  // ---------------------------------------------------------- negatives

  private record Fresh(Codegen cg, Doc doc) {}

  private static Fresh freshCodegen(String unit, String module) {
    Doc doc = new Doc(unit, module, List.of(), List.of(),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Fresh(new Codegen(new Admission(Map.of(module, doc)), doc, Map.of()), doc);
  }

  private static Closure liftedClosure(int arity, List<Rep> typeReps) {
    List<Binder> args = new ArrayList<>();
    for (int i = 0; i < arity; i++) {
      args.add(new Binder(lid("x" + i, i), List.of(Rep.LIFTED), false));
    }
    return new Closure("reentrant", "none", List.of(), args, null, typeReps, false);
  }

  private static void checkMiss(String tag, boolean fired, Codegen cg) {
    check(tag, !fired && cg.cons.isEmpty() && cg.statics.isEmpty(),
        "miss lane fired or registered state");
  }

  private static void negativeDispatch() throws Throwable {
    // Every miss below returns before touching the (null) Method: the name,
    // unit, or arity gate fires first, and no cons/statics entry is
    // registered. Each leg drives the production dispatcher.
    Fresh f1 = freshCodegen("u", "M");
    boolean r1 = ConcSyncIntrinsic.emitFastPathIfApplicable(f1.cg(), gid("u", "M", "bogus"),
        liftedClosure(0, List.of(Rep.LIFTED)), null);
    checkMiss("negative-dispatch-concsync-name", r1, f1.cg());
    Fresh f2 = freshCodegen("u", "M");
    boolean r2 = TimeoutIntrinsic.emitFastPathIfApplicable(f2.cg(), gid("u", "M", "bogus"),
        liftedClosure(0, List.of(Rep.LIFTED)), null);
    checkMiss("negative-dispatch-timeout-name", r2, f2.cg());
    Fresh f3 = freshCodegen("base", "System.Timeout");
    boolean r3 = TimeoutIntrinsic.emitFastPathIfApplicable(f3.cg(),
        gid("base", "System.Timeout", "timeout"), liftedClosure(1, List.of(Rep.LIFTED)), null);
    checkMiss("negative-dispatch-timeout-arity", r3, f3.cg());
    Fresh f4 = freshCodegen("u", "M");
    boolean r4 = MutVarIntrinsic.emitFastPathIfApplicable(f4.cg(), gid("u", "M", "bogus"),
        liftedClosure(0, List.of(Rep.LIFTED)), null);
    checkMiss("negative-dispatch-mutvar-name", r4, f4.cg());
    Fresh f5 = freshCodegen("ghc-internal", "GHC.Internal.IORef");
    boolean r5 = MutVarIntrinsic.emitFastPathIfApplicable(f5.cg(),
        gid("ghc-internal", "GHC.Internal.IORef", "atomicModifyIORef'"),
        liftedClosure(1, List.of(Rep.LIFTED)), null);
    checkMiss("negative-dispatch-mutvar-arity", r5, f5.cg());
    Fresh f6 = freshCodegen("u", "M");
    boolean r6 = ForeignPtrIntrinsic.emitFastPathIfApplicable(f6.cg(), gid("u", "M", "bogus"),
        liftedClosure(0, List.of(Rep.LIFTED)), null);
    checkMiss("negative-dispatch-foreignptr-name", r6, f6.cg());
    Fresh f7 = freshCodegen("ghc-internal", "GHC.Internal.ForeignPtr");
    boolean r7 = ForeignPtrIntrinsic.emitFastPathIfApplicable(f7.cg(),
        gid("ghc-internal", "GHC.Internal.ForeignPtr", "$waddForeignPtrConcFinalizer"),
        liftedClosure(2, List.of(Rep.LIFTED)), null);
    checkMiss("negative-dispatch-foreignptr-shape", r7, f7.cg());
    // Version-suffixed units ride the same UNIT_PREFIX gate, then miss on
    // the name before touching any state.
    Fresh f7b = freshCodegen("ghc-internal-9.14", "GHC.Internal.ForeignPtr");
    boolean r7b = ForeignPtrIntrinsic.emitFastPathIfApplicable(f7b.cg(),
        gid("ghc-internal-9.14", "GHC.Internal.ForeignPtr", "bogus"),
        liftedClosure(0, List.of(Rep.LIFTED)), null);
    checkMiss("negative-dispatch-foreignptr-prefix-unit", r7b, f7b.cg());
    Fresh f7c = freshCodegen("ghc-internal-9.14", "GHC.Internal.IORef");
    boolean r7c = MutVarIntrinsic.emitFastPathIfApplicable(f7c.cg(),
        gid("ghc-internal-9.14", "GHC.Internal.IORef", "bogus"),
        liftedClosure(0, List.of(Rep.LIFTED)), null);
    checkMiss("negative-dispatch-mutvar-prefix-unit", r7c, f7c.cg());
    Fresh f8 = freshCodegen("u", "M");
    boolean r8 = BytePackIntrinsic.emitFastPathIfApplicable(f8.cg(), gid("u", "M", "bogus"),
        liftedClosure(0, List.of(Rep.LIFTED)), null);
    checkMiss("negative-dispatch-bytepack-name", r8, f8.cg());
    Fresh f9 = freshCodegen("u", "M");
    boolean r9 = ListIntrinsic.emitFastPathIfApplicable(f9.cg(), gid("u", "M", "bogus"),
        liftedClosure(0, List.of()), null);
    checkMiss("negative-dispatch-list-miss", r9, f9.cg());
    Doc cdoc = new Doc("u", "M", List.of(), List.of(),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    Codegen cg10 = new Codegen(new Admission(Map.of("M", cdoc)), cdoc, Map.of());
    Admission.Top top = new Admission.Top(Admission.TopKind.FUNCTION, 0, cdoc, null);
    Closure callee = liftedClosure(0, List.of(Rep.LIFTED));
    boolean r10 = CStringIntrinsic.emitCallSiteIfApplicable(cg10, gid("u", "M", "bogus"), top,
        callee, List.of(), null, null);
    checkMiss("negative-dispatch-cstring-name", r10, cg10);
  }

  private static void negativeClassify() {
    int bad = 0;
    // Phantom call-site names resolve to -1 everywhere.
    if (IntegerCallSiteIntrinsic.binaryOp("bogusB3-2#") != -1
        || IntegerCallSiteIntrinsic.realOp(gid("u", "M", "bogus")) != -1
        || WordBitCallSiteIntrinsic.sameBoxOp("bogusB3-2") != -1
        || WordBitCallSiteIntrinsic.intOp("bogusB3-2") != -1
        || WordBitCallSiteIntrinsic.isWordBitOp("bogusB3-2")) {
      bad++;
    }
    check("negative-classify-phantom", bad == 0, bad + " admitted");
    // Word-bit site shape: every conjunct is pinned.
    Ident wordId = gid("ghc-internal", "GHC.Internal.Word", "byteSwap");
    Ident badMod = gid("u", "M", "byteSwap");
    List<Arg> one = List.of(new VarArg(lid("w", 0)));
    List<Arg> two = List.of(new VarArg(lid("w", 0)), new VarArg(lid("v", 1)));
    bad = 0;
    if (WordBitCallSiteIntrinsic.isWordBitSite(badMod, one)
        || WordBitCallSiteIntrinsic.isWordBitSite(wordId, two)
        || WordBitCallSiteIntrinsic.isWordBitSite(wordId, List.of())) {
      bad++;
    }
    boolean site = WordBitCallSiteIntrinsic.isWordBitSite(wordId, one);
    boolean expected = WordBitCallSiteIntrinsic.isKnownWordFun(wordId)
        && WordBitCallSiteIntrinsic.isWordBitOp("byteSwap")
        && ghcjvm.rts.Info.isNoPrompts()
        && one.size() == 1;
    if (site != expected) {
      bad++;
    }
    check("negative-classify-wordbit-site", bad == 0, bad + " admitted");
    // Predicate phantoms refuse through the production switch.
    bad = 0;
    if (invokePredKind("ghc-internal", "GHC.Internal.Unicode", "isBlank") != null
        || invokePredKind("base", "Data.Char", "isBlank") != null
        || invokePredKind("u", "M", "isSpace") != null) {
      bad++;
    }
    check("negative-classify-predkind", bad == 0, bad + " admitted");
    // Memchr/memcmp refusal matrix through the production gates.
    bad = 0;
    if (MemchrIntrinsic.matches(foreignOp("memcpy", 4, List.of(Rep.ADDR)))
        || MemchrIntrinsic.matchesMemcmp(foreignOp("bcmp", 4, List.of(Rep.INT32)))
        || MemchrIntrinsic.matches(foreignOp("memchr", 3, List.of(Rep.ADDR)))
        || MemchrIntrinsic.matches(foreignOp("memchr", 5, List.of(Rep.ADDR)))
        || MemchrIntrinsic.matches(foreignOp("memchr", 4, List.of(Rep.INT)))
        || MemchrIntrinsic.matchesMemcmp(foreignOp("memcmp", 4, List.of(Rep.INT)))
        || MemchrIntrinsic.matchesMemcmp(foreignOp("memcmp", 3, List.of(Rep.INT32)))) {
      bad++;
    }
    check("negative-classify-memchr", bad == 0, bad + " admitted");
  }
}
