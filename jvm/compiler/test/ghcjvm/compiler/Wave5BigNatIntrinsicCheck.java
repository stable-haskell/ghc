// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 5-2 checks for the {@code BigNat} comparison/bitwise/shift/word-helper
 * fast paths ({@code WT-W5-BIGNAT-FAST}).
 *
 * <p>Every intrinsified worker below was verified against the pinned frontend
 * JSTG ({@code .build/boot-archive/docs/GHC.Internal.Bignum.BigNat.jstg.json}):
 * exact function name (after trailing-{@code #} stripping), exact argument
 * lanes ({@code unlifted}/{@code word}/{@code int}), exact return convention
 * ({@code unlifted} in {@code f.r[0]}, {@code word}/{@code int} in
 * {@code f.w[0]}), and edge-case semantics from the JSTG body.
 *
 * <p>Positive ({@code +}) tests compile one JSTG function per worker with the
 * verified signature, pin the emitted {@code invokestatic
 * ghcjvm/rts/BigNatOps.*} in bytecode, and execute it through the production
 * {@link Linker} against independently computed values. Negative
 * ({@code -}) tests prove wrong unit/module/arity/lanes, non-empty free
 * sets, unknown workers, and boxed lookalikes (lifted results or lifted
 * trailing arguments) emit no fast path, and that register-preserving
 * {@code false} returns (out-of-bounds index, zero word modulus, oversized
 * shift) fall through to the STG fallback body.
 *
 * <p>Deliberately not intrinsified (verified, fail closed): boxed
 * {@code Ordering}/{@code Bool}/{@code Word}/{@code Int} wrappers
 * ({@code bigNatCompare}, {@code bigNatEq}, {@code bigNatNe},
 * {@code bigNatIsZero}, {@code bigNatSize}, {@code bigNatIndex},
 * {@code bigNatTestBit}, {@code bigNatPopCount}, {@code bigNatCtz},
 * {@code bigNatLog2}, {@code bigNatCompareWord#},
 * {@code bigNatShiftL}/{@code bigNatShiftR} with a boxed size argument),
 * {@code bigNatShiftRNeg#} (complex multi-branch body, left to STG), and
 * {@code bigNatEncodeDouble#} (needs a double lane the fast path has no
 * encoding for).
 */
public final class Wave5BigNatIntrinsicCheck {
  private Wave5BigNatIntrinsicCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    checks = 0;
    positiveComparisons();
    positiveWordPredicates();
    positiveIsZeroSizeIndex();
    positiveShifts();
    positiveBitwise();
    positiveWordBitwise();
    positiveBitInspect();
    positiveFromWord2();
    positiveGcdPowModWord();
    positiveUntrimmedComposition();
    pinnedJstgCoverage();
    negativeSignatureRejection();
    negativeBoxedLookalikes();
    fallbackTriggerRuns();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("Wave5BigNatIntrinsicCheck: " + checks + " checks passed");
  }

  private static void check(String name, boolean ok, String detail) {
    if (!ok) {
      System.out.println("FAIL " + name + ": " + detail);
      FAILURES.add(name);
    } else {
      checks++;
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  // ---------------------------------------------------------------- harness

  private static final String UNIT = "ghc-internal";
  private static final String MODULE = "GHC.Internal.Bignum.BigNat";

  private static final BigInteger A_VAL =
      BigInteger.ONE.shiftLeft(130).add(BigInteger.valueOf(12345));

  private static Ident gid(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "binding", UNIT, module, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "binding", UNIT, null, "v", name, null, 0);
  }

  private static Lit wordLit(String value) {
    return new Lit("number", "word", value, null, null, null, null, null);
  }

  private static Lit nullAddrLit() {
    return new Lit("null-addr", null, null, null, null, null, null, null);
  }

  private static final Lit FALLBACK_WORD = wordLit("999999");

  private static ByteArray bn(BigInteger v) {
    return BigNatOps.fromBigInteger(v);
  }

  private static BigInteger unsigned(long w) {
    if (w >= 0L) {
      return BigInteger.valueOf(w);
    }
    byte[] be = new byte[8];
    for (int k = 0; k < 8; k++) {
      be[k] = (byte) (w >>> (56 - 8 * k));
    }
    return new BigInteger(1, be);
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Verdict> order) {}

  private static Compiled compileDoc(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException(
                "refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  private static List<CodeElement> codeOf(MethodModel m) {
    if (m.code().isEmpty()) {
      return List.of();
    }
    return new ArrayList<>(m.code().get().elementList());
  }

  /** Counts fast-path emissions of one BigNatOps method in a class. */
  private static long countBigNatInvoke(ClassModel cm, String method) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction inv
            && inv.opcode() == Opcode.INVOKESTATIC
            && inv.owner().asInternalName().equals("ghcjvm/rts/BigNatOps")
            && inv.name().stringValue().equals(method)) {
          n++;
        }
      }
    }
    return n;
  }

  /** Counts any BigNatOps fast-path emission in a class. */
  private static long countAnyBigNatInvoke(ClassModel cm) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction inv
            && inv.opcode() == Opcode.INVOKESTATIC
            && inv.owner().asInternalName().equals("ghcjvm/rts/BigNatOps")) {
          n++;
        }
      }
    }
    return n;
  }

  private static Info linkEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  private static int runToDone(Fiber f) {
    int yields = 0;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      yields++;
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return yields;
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  /**
   * Builds a one-function {@code BigNat} worker document: entry-block
   * parameters per {@code argReps}, the given fallback body, and the
   * verified result lanes.
   */
  private static Doc workerDoc(String unit, String module, String jstgName, List<Rep> argReps,
      List<Rep> resReps, List<Ident> free, Expr fallback) {
    Ident fn = new Ident(
        Json.render(Map.of("entity", "binding", "module", module, "name", jstgName,
            "ns", "v", "unit", unit)),
        "binding", unit, module, "v", jstgName, null, -1);
    List<Binder> formals = new ArrayList<>();
    for (int i = 0; i < argReps.size(); i++) {
      formals.add(new Binder(lid("a" + i), List.of(argReps.get(i)), false));
    }
    Bind b = new Bind(new Binder(fn, List.of(Rep.LIFTED), true),
        new Closure("reentrant", "none", free, formals, fallback, resReps, false));
    return new Doc(unit, module, List.of(), List.of(new BindGroup(false, List.of(b))),
        Map.of(), Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static Doc workerDoc(String jstgName, List<Rep> argReps, List<Rep> resReps,
      java.util.function.Function<List<Binder>, Expr> fallbackOf) {
    Ident fn = new Ident(
        Json.render(Map.of("entity", "binding", "module", MODULE, "name", jstgName,
            "ns", "v", "unit", UNIT)),
        "binding", UNIT, MODULE, "v", jstgName, null, -1);
    List<Binder> formals = new ArrayList<>();
    for (int i = 0; i < argReps.size(); i++) {
      formals.add(new Binder(lid("a" + i), List.of(argReps.get(i)), false));
    }
    Bind b = new Bind(new Binder(fn, List.of(Rep.LIFTED), true),
        new Closure("reentrant", "none", List.of(), formals, fallbackOf.apply(formals), resReps,
            false));
    return new Doc(UNIT, MODULE, List.of(), List.of(new BindGroup(false, List.of(b))),
        Map.of(), Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static Expr wordFallback() {
    return new LitE(FALLBACK_WORD);
  }

  /**
   * Fallback that returns the first reference parameter: admitted (a bound
   * variable of the claimed rep) and observably different from every
   * exercised fast-path result, so a missing emission fails the run.
   */
  private static Expr identityFallback(List<Binder> formals) {
    return new App(formals.get(0).id(), List.of());
  }

  private static String repName(Rep r) {
    if (r == Rep.UNLIFTED) {
      return "unlifted";
    }
    if (r == Rep.WORD) {
      return "word";
    }
    if (r == Rep.INT) {
      return "int";
    }
    throw new IllegalArgumentException("no lane: " + r);
  }

  private static List<String> repNames(List<Rep> reps) {
    List<String> out = new ArrayList<>();
    for (Rep r : reps) {
      out.add(repName(r));
    }
    return out;
  }

  /**
   * Runs one linked worker entry: reference args into {@code f.r}, word/int
   * args into {@code f.w}, then reads the single result lane.
   */
  private static Fiber runWorker(Compiled c, String module, String jstgName, List<Rep> argReps,
      List<Rep> resReps, ByteArray[] refs, long[] words) throws Exception {
    List<String> argNames = repNames(argReps);
    List<String> resNames = repNames(resReps);
    Info info = linkEntry(c, module, jstgName, argReps.size(), argNames, resNames);
    Fiber f = freshFiber();
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    boolean wordResult = resReps.size() == 1 && resReps.get(0) != Rep.UNLIFTED;
    f.pushInfo(Stop.frame(wordResult ? 1 : 0, wordResult ? 0 : 1));
    int wi = 0;
    int ri = 0;
    for (Rep r : argReps) {
      if (r == Rep.UNLIFTED) {
        f.r[ri++] = refs[ri - 1];
      } else {
        f.w[wi++] = words[wi - 1];
      }
    }
    f.next = info;
    runToDone(f);
    return f;
  }

  // ---------------------------------------------------------- + comparisons

  private static void positiveComparisons() {
    record C(String jstg, BigInteger a, BigInteger b, long want) {}
    List<C> cases = List.of(
        new C("bigNatEq#", A_VAL, A_VAL, 1L),
        new C("bigNatEq#", A_VAL, A_VAL.add(BigInteger.ONE), 0L),
        new C("bigNatNe#", A_VAL, A_VAL.add(BigInteger.ONE), 1L),
        new C("bigNatNe#", A_VAL, A_VAL, 0L),
        new C("bigNatGe#", A_VAL.add(BigInteger.ONE), A_VAL, 1L),
        new C("bigNatGe#", A_VAL, A_VAL.add(BigInteger.ONE), 0L),
        new C("bigNatGt#", A_VAL.add(BigInteger.ONE), A_VAL, 1L),
        new C("bigNatGt#", A_VAL, A_VAL, 0L),
        new C("bigNatLe#", A_VAL, A_VAL.add(BigInteger.ONE), 1L),
        new C("bigNatLe#", A_VAL.add(BigInteger.ONE), A_VAL, 0L),
        new C("bigNatEq#", BigInteger.ZERO, BigInteger.ZERO, 1L),
        new C("bigNatGe#", BigInteger.ZERO, BigInteger.ZERO, 1L));
    for (C c : cases) {
      String method = c.jstg().substring(0, c.jstg().length() - 1);
      List<Rep> args = List.of(Rep.UNLIFTED, Rep.UNLIFTED);
      List<Rep> res = List.of(Rep.INT);
      try {
        Compiled cc = compileDoc(workerDoc(c.jstg(), args, res, f -> wordFallback()));
        ClassModel cm = ClassFile.of().parse(cc.bytes());
        check("w52: " + c.jstg() + " emits " + method, countBigNatInvoke(cm, method) >= 1,
            "no invokestatic");
        Fiber f = runWorker(cc, MODULE, c.jstg(), args, res,
            new ByteArray[]{bn(c.a()), bn(c.b())}, new long[0]);
        check("w52: " + c.jstg() + " runs exactly",
            f.w[0] == c.want() && f.w[0] != 999999L,
            "w0=" + f.w[0] + " want=" + c.want());
      } catch (Throwable t) {
        check("w52: " + c.jstg() + " compiles and runs", false, String.valueOf(t));
      }
    }
  }

  // ------------------------------------------------------ + word predicates

  private static void positiveWordPredicates() {
    record C(String jstg, BigInteger a, long w, long want) {}
    BigInteger two64 = BigInteger.ONE.shiftLeft(64);
    List<C> cases = List.of(
        new C("bigNatEqWord#", BigInteger.valueOf(5), 5L, 1L),
        new C("bigNatEqWord#", BigInteger.valueOf(5), 0L, 0L),
        new C("bigNatEqWord#", BigInteger.ZERO, 0L, 1L),
        new C("bigNatEqWord#", BigInteger.ZERO, 5L, 0L),
        new C("bigNatEqWord#", two64, 0L, 0L),
        new C("bigNatEqWord#", two64.subtract(BigInteger.ONE), -1L, 1L),
        new C("bigNatGtWord#", two64, 5L, 1L),
        new C("bigNatGtWord#", BigInteger.valueOf(5), 5L, 0L),
        new C("bigNatGtWord#", BigInteger.ZERO, 0L, 0L),
        new C("bigNatGtWord#", BigInteger.valueOf(5), 6L, 0L),
        new C("bigNatLeWord#", BigInteger.valueOf(5), 5L, 1L),
        new C("bigNatLeWord#", two64, 5L, 0L),
        new C("bigNatLeWord#", BigInteger.ZERO, 0L, 1L),
        new C("bigNatLeWord#", BigInteger.valueOf(6), 5L, 0L));
    for (C c : cases) {
      String method = c.jstg().substring(0, c.jstg().length() - 1);
      List<Rep> args = List.of(Rep.UNLIFTED, Rep.WORD);
      List<Rep> res = List.of(Rep.INT);
      try {
        Compiled cc = compileDoc(workerDoc(c.jstg(), args, res, f -> wordFallback()));
        ClassModel cm = ClassFile.of().parse(cc.bytes());
        check("w52: " + c.jstg() + " emits " + method, countBigNatInvoke(cm, method) >= 1,
            "no invokestatic");
        Fiber f = runWorker(cc, MODULE, c.jstg(), args, res,
            new ByteArray[]{bn(c.a())}, new long[]{c.w()});
        check("w52: " + c.jstg() + " runs exactly",
            f.w[0] == c.want() && f.w[0] != 999999L,
            "w0=" + f.w[0] + " want=" + c.want() + " a=" + c.a() + " w=" + c.w());
      } catch (Throwable t) {
        check("w52: " + c.jstg() + " compiles and runs", false, String.valueOf(t));
      }
    }
  }

  // -------------------------------------------------- + isZero/size/index

  private static void positiveIsZeroSizeIndex() {
    BigInteger wide = BigInteger.ONE.shiftLeft(130).add(BigInteger.valueOf(7));
    try {
      // bigNatIsZero#: 1 on empty, 0 on live.
      Compiled z = compileDoc(workerDoc("bigNatIsZero#", List.of(Rep.UNLIFTED),
          List.of(Rep.INT), f -> wordFallback()));
      check("w52: bigNatIsZero# emits", countBigNatInvoke(
          ClassFile.of().parse(z.bytes()), "bigNatIsZero") >= 1, "no invokestatic");
      Fiber fz = runWorker(z, MODULE, "bigNatIsZero#", List.of(Rep.UNLIFTED), List.of(Rep.INT),
          new ByteArray[]{bn(BigInteger.ZERO)}, new long[0]);
      check("w52: bigNatIsZero# zero is 1", fz.w[0] == 1L, "w0=" + fz.w[0]);
      fz = runWorker(z, MODULE, "bigNatIsZero#", List.of(Rep.UNLIFTED), List.of(Rep.INT),
          new ByteArray[]{bn(wide)}, new long[0]);
      check("w52: bigNatIsZero# live is 0", fz.w[0] == 0L, "w0=" + fz.w[0]);

      // bigNatSize#: limb count.
      Compiled s = compileDoc(workerDoc("bigNatSize#", List.of(Rep.UNLIFTED),
          List.of(Rep.INT), f -> wordFallback()));
      check("w52: bigNatSize# emits", countBigNatInvoke(
          ClassFile.of().parse(s.bytes()), "bigNatSize") >= 1, "no invokestatic");
      Fiber fs = runWorker(s, MODULE, "bigNatSize#", List.of(Rep.UNLIFTED), List.of(Rep.INT),
          new ByteArray[]{bn(wide)}, new long[0]);
      check("w52: bigNatSize# wide is 3", fs.w[0] == 3L, "w0=" + fs.w[0]);
      fs = runWorker(s, MODULE, "bigNatSize#", List.of(Rep.UNLIFTED), List.of(Rep.INT),
          new ByteArray[]{bn(BigInteger.ZERO)}, new long[0]);
      check("w52: bigNatSize# zero is 0", fs.w[0] == 0L, "w0=" + fs.w[0]);

      // bigNatIndex#: limb at index (Int# lane).
      Compiled x = compileDoc(workerDoc("bigNatIndex#",
          List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD), f -> wordFallback()));
      check("w52: bigNatIndex# emits", countBigNatInvoke(
          ClassFile.of().parse(x.bytes()), "bigNatIndex") >= 1, "no invokestatic");
      for (int i = 0; i < 3; i++) {
        Fiber fi = runWorker(x, MODULE, "bigNatIndex#",
            List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD),
            new ByteArray[]{bn(wide)}, new long[]{i});
        long want = wide.shiftRight(i * 64).longValue();
        check("w52: bigNatIndex# limb " + i, fi.w[0] == want,
            "w0=" + fi.w[0] + " want=" + want);
      }
    } catch (Throwable t) {
      check("w52: isZero/size/index compile and run", false, String.valueOf(t));
    }
  }

  // ---------------------------------------------------------------- + shifts

  private static void positiveShifts() {
    record C(String jstg, BigInteger a, long n, BigInteger want) {}
    List<C> cases = List.of(
        new C("bigNatShiftL#", BigInteger.valueOf(5), 3L, BigInteger.valueOf(40)),
        new C("bigNatShiftL#", BigInteger.valueOf(5), 0L, BigInteger.valueOf(5)),
        new C("bigNatShiftL#", A_VAL, 65L, A_VAL.shiftLeft(65)),
        new C("bigNatShiftR#", A_VAL, 6L, A_VAL.shiftRight(6)),
        new C("bigNatShiftR#", BigInteger.valueOf(5), 0L, BigInteger.valueOf(5)),
        new C("bigNatShiftR#", BigInteger.valueOf(5), 100L, BigInteger.ZERO));
    for (C c : cases) {
      String method = c.jstg().substring(0, c.jstg().length() - 1);
      List<Rep> args = List.of(Rep.UNLIFTED, Rep.WORD);
      List<Rep> res = List.of(Rep.UNLIFTED);
      try {
        Compiled cc =
            compileDoc(workerDoc(c.jstg(), args, res, Wave5BigNatIntrinsicCheck::identityFallback));
        ClassModel cm = ClassFile.of().parse(cc.bytes());
        check("w52: " + c.jstg() + " emits " + method, countBigNatInvoke(cm, method) >= 1,
            "no invokestatic");
        Fiber f = runWorker(cc, MODULE, c.jstg(), args, res,
            new ByteArray[]{bn(c.a())}, new long[]{c.n()});
        Object r = f.r[0];
        check("w52: " + c.jstg() + " runs exactly",
            r instanceof ByteArray && BigNatOps.toBigInteger((ByteArray) r).equals(c.want()),
            "r0=" + r + " want=" + c.want());
      } catch (Throwable t) {
        check("w52: " + c.jstg() + " compiles and runs", false, String.valueOf(t));
      }
    }
  }

  // --------------------------------------------------------------- + bitwise

  private static void positiveBitwise() {
    BigInteger a = new BigInteger("F0F0F0F0F0F0F0F0FF00FF00FF00FF00", 16);
    BigInteger b = new BigInteger("0F0F0F0F0F0F0F0F00FF00FF00FF00FF", 16);
    record C(String jstg, BigInteger want) {}
    List<C> cases = List.of(
        new C("bigNatOr", a.or(b)),
        new C("bigNatAnd", a.and(b)),
        new C("bigNatXor", a.xor(b)),
        new C("bigNatAndNot", a.andNot(b)));
    for (C c : cases) {
      List<Rep> args = List.of(Rep.UNLIFTED, Rep.UNLIFTED);
      List<Rep> res = List.of(Rep.UNLIFTED);
      try {
        Compiled cc =
            compileDoc(workerDoc(c.jstg(), args, res, Wave5BigNatIntrinsicCheck::identityFallback));
        ClassModel cm = ClassFile.of().parse(cc.bytes());
        check("w52: " + c.jstg() + " emits", countBigNatInvoke(cm, c.jstg()) >= 1,
            "no invokestatic");
        Fiber f = runWorker(cc, MODULE, c.jstg(), args, res,
            new ByteArray[]{bn(a), bn(b)}, new long[0]);
        Object r = f.r[0];
        check("w52: " + c.jstg() + " runs exactly",
            r instanceof ByteArray && BigNatOps.toBigInteger((ByteArray) r).equals(c.want()),
            "r0=" + r + " want=" + c.want());
      } catch (Throwable t) {
        check("w52: " + c.jstg() + " compiles and runs", false, String.valueOf(t));
      }
    }
    // Zero/empty blends stay canonical through the bitwise lanes.
    try {
      Compiled cc = compileDoc(workerDoc("bigNatOr",
          List.of(Rep.UNLIFTED, Rep.UNLIFTED), List.of(Rep.UNLIFTED),
          Wave5BigNatIntrinsicCheck::identityFallback));
      Fiber f = runWorker(cc, MODULE, "bigNatOr",
          List.of(Rep.UNLIFTED, Rep.UNLIFTED), List.of(Rep.UNLIFTED),
          new ByteArray[]{bn(BigInteger.ZERO), bn(BigInteger.ZERO)}, new long[0]);
      check("w52: bigNatOr zero blend is empty",
          f.r[0] instanceof ByteArray && ((ByteArray) f.r[0]).length() == 0,
          "r0=" + f.r[0]);
    } catch (Throwable t) {
      check("w52: bigNatOr zero blend runs", false, String.valueOf(t));
    }
  }

  // ---------------------------------------------------------- + word bitwise

  private static boolean sameRaw(ByteArray x, ByteArray y) {
    if (x.length() != y.length()) {
      return false;
    }
    int n = x.length() >>> 3;
    for (int i = 0; i < n; i++) {
      if (x.readInt64(i << 3) != y.readInt64(i << 3)) {
        return false;
      }
    }
    return true;
  }

  private static ByteArray rawWithLimb0(ByteArray av, long limb0) {
    int n = av.length() >>> 3;
    ByteArray out = new ByteArray(n << 3);
    out.writeInt64(0, limb0);
    for (int i = 1; i < n; i++) {
      out.writeInt64(i << 3, av.readInt64(i << 3));
    }
    return out;
  }

  private static void positiveWordBitwise() {
    BigInteger a = new BigInteger("F0F0F0F0F0F0F0F0FF00FF00FF00FF00", 16);
    long w = 0x0F0F0F0F0F0F0F0FL;
    try {
      // bigNatAndWord#: single trimmed fromWord#(a0 & w).
      Compiled aw = compileDoc(workerDoc("bigNatAndWord#",
          List.of(Rep.UNLIFTED, Rep.WORD), List.of(Rep.UNLIFTED),
          Wave5BigNatIntrinsicCheck::identityFallback));
      check("w52: bigNatAndWord# emits", countBigNatInvoke(
          ClassFile.of().parse(aw.bytes()), "bigNatAndWord") >= 1, "no invokestatic");
      Fiber f = runWorker(aw, MODULE, "bigNatAndWord#",
          List.of(Rep.UNLIFTED, Rep.WORD), List.of(Rep.UNLIFTED),
          new ByteArray[]{bn(a)}, new long[]{w});
      check("w52: bigNatAndWord# runs exactly",
          f.r[0] instanceof ByteArray
              && BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(
                  unsigned(a.longValue() & w)),
          "r0=" + f.r[0]);

      // bigNatAndNotWord#: untrimmed copy (zeroed limb 0 is kept).
      Compiled an = compileDoc(workerDoc("bigNatAndNotWord#",
          List.of(Rep.UNLIFTED, Rep.WORD), List.of(Rep.UNLIFTED),
          Wave5BigNatIntrinsicCheck::identityFallback));
      check("w52: bigNatAndNotWord# emits", countBigNatInvoke(
          ClassFile.of().parse(an.bytes()), "bigNatAndNotWord") >= 1, "no invokestatic");
      ByteArray av = bn(a);
      f = runWorker(an, MODULE, "bigNatAndNotWord#",
          List.of(Rep.UNLIFTED, Rep.WORD), List.of(Rep.UNLIFTED),
          new ByteArray[]{av}, new long[]{w});
      check("w52: bigNatAndNotWord# runs exactly",
          f.r[0] instanceof ByteArray
              && sameRaw((ByteArray) f.r[0], rawWithLimb0(av, av.readInt64(0) & ~w)),
          "r0=" + f.r[0]);
      // Wart: single limb cleared by the word stays [0].
      f = runWorker(an, MODULE, "bigNatAndNotWord#",
          List.of(Rep.UNLIFTED, Rep.WORD), List.of(Rep.UNLIFTED),
          new ByteArray[]{bn(BigInteger.valueOf(5))}, new long[]{-1L});
      check("w52: bigNatAndNotWord# wart stays [0]",
          f.r[0] instanceof ByteArray && ((ByteArray) f.r[0]).length() == 8
              && ((ByteArray) f.r[0]).readInt64(0) == 0L,
          "r0=" + f.r[0]);

      // bigNatXorWord#: untrimmed copy (zeroed limb 0 is kept).
      Compiled xw = compileDoc(workerDoc("bigNatXorWord#",
          List.of(Rep.UNLIFTED, Rep.WORD), List.of(Rep.UNLIFTED),
          Wave5BigNatIntrinsicCheck::identityFallback));
      check("w52: bigNatXorWord# emits", countBigNatInvoke(
          ClassFile.of().parse(xw.bytes()), "bigNatXorWord") >= 1, "no invokestatic");
      f = runWorker(xw, MODULE, "bigNatXorWord#",
          List.of(Rep.UNLIFTED, Rep.WORD), List.of(Rep.UNLIFTED),
          new ByteArray[]{av}, new long[]{w});
      check("w52: bigNatXorWord# runs exactly",
          f.r[0] instanceof ByteArray
              && sameRaw((ByteArray) f.r[0], rawWithLimb0(av, av.readInt64(0) ^ w)),
          "r0=" + f.r[0]);
      f = runWorker(xw, MODULE, "bigNatXorWord#",
          List.of(Rep.UNLIFTED, Rep.WORD), List.of(Rep.UNLIFTED),
          new ByteArray[]{bn(BigInteger.valueOf(5))}, new long[]{5L});
      check("w52: bigNatXorWord# wart stays [0]",
          f.r[0] instanceof ByteArray && ((ByteArray) f.r[0]).length() == 8
              && ((ByteArray) f.r[0]).readInt64(0) == 0L,
          "r0=" + f.r[0]);
      // Zero word returns the input itself.
      f = runWorker(xw, MODULE, "bigNatXorWord#",
          List.of(Rep.UNLIFTED, Rep.WORD), List.of(Rep.UNLIFTED),
          new ByteArray[]{av}, new long[]{0L});
      check("w52: bigNatXorWord# zero word returns input", f.r[0] == av,
          "r0=" + f.r[0]);
    } catch (Throwable t) {
      check("w52: word-bitwise workers compile and run", false, String.valueOf(t));
    }
  }

  // ---------------------------------------------------------- + bit inspect

  private static void positiveBitInspect() {
    BigInteger v = new BigInteger("B4D5E6F789ABCDEF0123456789ABCDEF", 16);
    try {
      Compiled t = compileDoc(workerDoc("bigNatTestBit#",
          List.of(Rep.UNLIFTED, Rep.WORD), List.of(Rep.INT), f -> wordFallback()));
      check("w52: bigNatTestBit# emits", countBigNatInvoke(
          ClassFile.of().parse(t.bytes()), "bigNatTestBit") >= 1, "no invokestatic");
      for (long n : new long[]{0L, 1L, 64L, 127L, 128L, 10000L}) {
        Fiber f = runWorker(t, MODULE, "bigNatTestBit#",
            List.of(Rep.UNLIFTED, Rep.WORD), List.of(Rep.INT),
            new ByteArray[]{bn(v)}, new long[]{n});
        check("w52: bigNatTestBit# bit " + n, (f.w[0] == 1L) == v.testBit((int) n),
            "w0=" + f.w[0]);
      }

      Compiled p = compileDoc(workerDoc("bigNatPopCount#", List.of(Rep.UNLIFTED),
          List.of(Rep.WORD), f -> wordFallback()));
      check("w52: bigNatPopCount# emits", countBigNatInvoke(
          ClassFile.of().parse(p.bytes()), "bigNatPopCount") >= 1, "no invokestatic");
      Fiber fp = runWorker(p, MODULE, "bigNatPopCount#", List.of(Rep.UNLIFTED), List.of(Rep.WORD),
          new ByteArray[]{bn(v)}, new long[0]);
      check("w52: bigNatPopCount# exact", fp.w[0] == v.bitCount(), "w0=" + fp.w[0]);
      fp = runWorker(p, MODULE, "bigNatPopCount#", List.of(Rep.UNLIFTED), List.of(Rep.WORD),
          new ByteArray[]{bn(BigInteger.ZERO)}, new long[0]);
      check("w52: bigNatPopCount# zero is 0", fp.w[0] == 0L, "w0=" + fp.w[0]);

      Compiled c = compileDoc(workerDoc("bigNatCtz#", List.of(Rep.UNLIFTED),
          List.of(Rep.WORD), f -> wordFallback()));
      check("w52: bigNatCtz# emits", countBigNatInvoke(
          ClassFile.of().parse(c.bytes()), "bigNatCtz") >= 1, "no invokestatic");
      BigInteger tz = BigInteger.ONE.shiftLeft(100);
      Fiber fc = runWorker(c, MODULE, "bigNatCtz#", List.of(Rep.UNLIFTED), List.of(Rep.WORD),
          new ByteArray[]{bn(tz)}, new long[0]);
      check("w52: bigNatCtz# 2^100 is 100", fc.w[0] == 100L, "w0=" + fc.w[0]);
      fc = runWorker(c, MODULE, "bigNatCtz#", List.of(Rep.UNLIFTED), List.of(Rep.WORD),
          new ByteArray[]{bn(BigInteger.ZERO)}, new long[0]);
      check("w52: bigNatCtz# zero is 0", fc.w[0] == 0L, "w0=" + fc.w[0]);

      Compiled l = compileDoc(workerDoc("bigNatLog2#", List.of(Rep.UNLIFTED),
          List.of(Rep.WORD), f -> wordFallback()));
      check("w52: bigNatLog2# emits", countBigNatInvoke(
          ClassFile.of().parse(l.bytes()), "bigNatLog2") >= 1, "no invokestatic");
      Fiber fl = runWorker(l, MODULE, "bigNatLog2#", List.of(Rep.UNLIFTED), List.of(Rep.WORD),
          new ByteArray[]{bn(v)}, new long[0]);
      check("w52: bigNatLog2# exact", fl.w[0] == v.bitLength() - 1, "w0=" + fl.w[0]);
      fl = runWorker(l, MODULE, "bigNatLog2#", List.of(Rep.UNLIFTED), List.of(Rep.WORD),
          new ByteArray[]{bn(BigInteger.ZERO)}, new long[0]);
      check("w52: bigNatLog2# zero is 0", fl.w[0] == 0L, "w0=" + fl.w[0]);
    } catch (Throwable t) {
      check("w52: bit-inspect workers compile and run", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------------ + fromWord2

  private static void positiveFromWord2() {
    record C(long hi, long lo, BigInteger want) {}
    List<C> cases = List.of(
        new C(0L, 0L, BigInteger.ZERO),
        new C(0L, 7L, BigInteger.valueOf(7)),
        new C(0L, -1L, BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE)),
        new C(1L, 2L, BigInteger.ONE.shiftLeft(64).add(BigInteger.valueOf(2))),
        new C(-1L, -1L, BigInteger.ONE.shiftLeft(128).subtract(BigInteger.ONE)));
    for (C c : cases) {
      List<Rep> args = List.of(Rep.WORD, Rep.WORD);
      List<Rep> res = List.of(Rep.UNLIFTED);
      try {
        Compiled cc = compileDoc(workerDoc("bigNatFromWord2#", args, res,
            f -> new LitE(nullAddrLit())));
        ClassModel cm = ClassFile.of().parse(cc.bytes());
        check("w52: bigNatFromWord2# emits", countBigNatInvoke(cm, "bigNatFromWord2") >= 1,
            "no invokestatic");
        Fiber f = runWorker(cc, MODULE, "bigNatFromWord2#", args, res,
            new ByteArray[0], new long[]{c.hi(), c.lo()});
        Object r = f.r[0];
        check("w52: bigNatFromWord2# runs exactly",
            r instanceof ByteArray && BigNatOps.toBigInteger((ByteArray) r).equals(c.want()),
            "r0=" + r + " want=" + c.want());
      } catch (Throwable t) {
        check("w52: bigNatFromWord2# compiles and runs", false, String.valueOf(t));
      }
    }
  }

  // -------------------------------------------------------- + gcd/powmod word

  private static void positiveGcdPowModWord() {
    try {
      // bigNatGcdWord#: a Word# result; GHC answers 0 when either side is 0.
      Compiled g = compileDoc(workerDoc("bigNatGcdWord#",
          List.of(Rep.UNLIFTED, Rep.WORD), List.of(Rep.WORD), f -> wordFallback()));
      check("w52: bigNatGcdWord# emits", countBigNatInvoke(
          ClassFile.of().parse(g.bytes()), "bigNatGcdWord") >= 1, "no invokestatic");
      record G(BigInteger a, long w, long want) {}
      for (G c : List.of(
          new G(BigInteger.valueOf(12), 8L, 4L),
          new G(BigInteger.ZERO, 7L, 0L),
          new G(BigInteger.valueOf(12), 0L, 0L),
          new G(BigInteger.ONE, 7L, 1L),
          new G(BigInteger.valueOf(7), 1L, 1L),
          new G(BigInteger.valueOf(7), 7L, 7L))) {
        Fiber fg = runWorker(g, MODULE, "bigNatGcdWord#",
            List.of(Rep.UNLIFTED, Rep.WORD), List.of(Rep.WORD),
            new ByteArray[]{bn(c.a())}, new long[]{c.w()});
        check("w52: bigNatGcdWord# runs exactly", fg.w[0] == c.want(),
            "w0=" + fg.w[0] + " want=" + c.want());
      }

      // bigNatPowModWord#: a Word# result with GHC's leg order.
      Compiled m = compileDoc(workerDoc("bigNatPowModWord#",
          List.of(Rep.UNLIFTED, Rep.UNLIFTED, Rep.WORD), List.of(Rep.WORD),
          f -> wordFallback()));
      check("w52: bigNatPowModWord# emits", countBigNatInvoke(
          ClassFile.of().parse(m.bytes()), "bigNatPowModWord") >= 1, "no invokestatic");
      record P(BigInteger b, BigInteger e, long mod, long want) {}
      for (P c : List.of(
          new P(BigInteger.valueOf(2), BigInteger.valueOf(10), 1000L, 24L),
          new P(BigInteger.valueOf(2), BigInteger.ZERO, 1000L, 1L),
          new P(BigInteger.ZERO, BigInteger.valueOf(10), 1000L, 0L),
          new P(BigInteger.ONE, BigInteger.valueOf(10), 1000L, 1L),
          new P(BigInteger.valueOf(2), BigInteger.valueOf(10), 1L, 0L))) {
        Fiber fm = runWorker(m, MODULE, "bigNatPowModWord#",
            List.of(Rep.UNLIFTED, Rep.UNLIFTED, Rep.WORD), List.of(Rep.WORD),
            new ByteArray[]{bn(c.b()), bn(c.e())},
            new long[]{c.mod()});
        check("w52: bigNatPowModWord# runs exactly", fm.w[0] == c.want(),
            "w0=" + fm.w[0] + " want=" + c.want());
      }
    } catch (Throwable t) {
      check("w52: gcd/powmod-word workers compile and run", false, String.valueOf(t));
    }
  }

  // --------------------------------- + untrimmed composition (P1/P2)

  /**
   * End-to-end compiled composition over the untrimmed {@code [0]} wart:
   * the pinned STG compares raw limb counts (no trimming) and preserves
   * limbs on the {@code Or}/{@code Xor}/{@code AndNot} empty-operand legs.
   */
  private static void positiveUntrimmedComposition() {
    try {
      ByteArray five = bn(BigInteger.valueOf(5));
      ByteArray empty = bn(BigInteger.ZERO);
      check("w52: untrimmed empty is empty", empty.length() == 0,
          "len=" + empty.length());

      // x = compiled bigNatXorWord#([5], 5) must stay the raw [0] limb, and
      // y = compiled bigNatAndNotWord#([5], 5) likewise.
      Fiber fx = runRW("bigNatXorWord#", five, 5L, List.of(Rep.UNLIFTED));
      check("w52: untrimmed XorWord# yields [0]",
          fx.r[0] instanceof ByteArray
              && ((ByteArray) fx.r[0]).length() == 8
              && ((ByteArray) fx.r[0]).readInt64(0) == 0L,
          "r0=" + fx.r[0]);
      if (!(fx.r[0] instanceof ByteArray)) {
        return;
      }
      ByteArray x = (ByteArray) fx.r[0];
      Fiber fy = runRW("bigNatAndNotWord#", five, 5L, List.of(Rep.UNLIFTED));
      check("w52: untrimmed AndNotWord# yields [0]",
          fy.r[0] instanceof ByteArray
              && ((ByteArray) fy.r[0]).length() == 8
              && ((ByteArray) fy.r[0]).readInt64(0) == 0L,
          "r0=" + fy.r[0]);

      // Raw comparisons: [0] (1 limb) vs [] (0 limbs), both directions.
      record C(String jstg, ByteArray a, ByteArray b, long want) {}
      for (C c : List.of(
          new C("bigNatEq#", x, empty, 0L),
          new C("bigNatNe#", x, empty, 1L),
          new C("bigNatGe#", x, empty, 1L),
          new C("bigNatGt#", x, empty, 1L),
          new C("bigNatLe#", x, empty, 0L),
          new C("bigNatEq#", empty, x, 0L),
          new C("bigNatNe#", empty, x, 1L),
          new C("bigNatGe#", empty, x, 0L),
          new C("bigNatGt#", empty, x, 0L),
          new C("bigNatLe#", empty, x, 1L),
          new C("bigNatEq#", x, x, 1L),
          new C("bigNatGt#", five, x, 1L),
          new C("bigNatLe#", x, five, 1L))) {
        Fiber f = runRI(c.jstg(), c.a(), c.b());
        check("w52: untrimmed " + c.jstg() + " runs exactly",
            f.w[0] == c.want() && f.w[0] != 999999L,
            "w0=" + f.w[0] + " want=" + c.want());
      }

      // Word lanes on the untrimmed [0].
      record W(String jstg, ByteArray a, long w, long want) {}
      for (W c : List.of(
          new W("bigNatEqWord#", x, 0L, 0L),
          new W("bigNatEqWord#", x, 5L, 0L),
          new W("bigNatEqWord#", empty, 0L, 1L),
          new W("bigNatGtWord#", x, 0L, 0L),
          new W("bigNatGtWord#", x, 5L, 0L),
          new W("bigNatLeWord#", x, 0L, 1L),
          new W("bigNatLeWord#", x, 5L, 1L))) {
        Fiber f = runRW(c.jstg(), c.a(), c.w(), List.of(Rep.INT));
        check("w52: untrimmed " + c.jstg() + " runs exactly",
            f.w[0] == c.want() && f.w[0] != 999999L,
            "w0=" + f.w[0] + " want=" + c.want());
      }

      // Bitwise lanes: raw shape preserved on the empty-operand legs, trim
      // only where the pinned STG trims. sameRaw compares byte length and
      // every limb, so a trimming regression fails.
      record B(String jstg, ByteArray a, ByteArray b, int limbs, long limb0) {}
      for (B c : List.of(
          new B("bigNatOr", x, empty, 1, 0L),
          new B("bigNatOr", empty, x, 1, 0L),
          new B("bigNatOr", x, x, 1, 0L),
          new B("bigNatXor", x, empty, 1, 0L),
          new B("bigNatXor", empty, x, 1, 0L),
          new B("bigNatXor", x, x, 0, 0L),
          new B("bigNatAnd", x, empty, 0, 0L),
          new B("bigNatAnd", empty, x, 0, 0L),
          new B("bigNatAnd", x, x, 0, 0L),
          new B("bigNatAndNot", x, empty, 1, 0L),
          new B("bigNatAndNot", empty, x, 0, 0L),
          new B("bigNatAndNot", x, x, 0, 0L))) {
        Fiber f = runRR(c.jstg(), c.a(), c.b());
        check("w52: untrimmed " + c.jstg() + " raw shape",
            f.r[0] instanceof ByteArray
                && ((ByteArray) f.r[0]).length() == (c.limbs() << 3)
                && (c.limbs() == 0
                    || ((ByteArray) f.r[0]).readInt64(0) == c.limb0()),
            "r0=" + f.r[0]);
      }
      // Xor([0], [5]) trims nothing (result is live): exact [5] limb.
      Fiber fxx = runRR("bigNatXor", x, five);
      check("w52: untrimmed bigNatXor live limb",
          fxx.r[0] instanceof ByteArray && sameRaw((ByteArray) fxx.r[0], five),
          "r0=" + fxx.r[0]);

      // Predicates observe the raw shape through the compiled lanes.
      Fiber fs = runR("bigNatSize#", x);
      check("w52: untrimmed bigNatSize# is 1",
          fs.w[0] == 1L && fs.w[0] != 999999L, "w0=" + fs.w[0]);
      Fiber fz = runR("bigNatIsZero#", x);
      check("w52: untrimmed bigNatIsZero# is 0",
          fz.w[0] == 0L && fz.w[0] != 999999L, "w0=" + fz.w[0]);
    } catch (Throwable t) {
      check("w52: untrimmed composition compiles and runs", false, String.valueOf(t));
    }
  }

  /** Runs one compiled {@code (ref, ref) -> ref} worker. */
  private static Fiber runRR(String jstg, ByteArray a, ByteArray b) throws Exception {
    List<Rep> args = List.of(Rep.UNLIFTED, Rep.UNLIFTED);
    List<Rep> res = List.of(Rep.UNLIFTED);
    Compiled cc = compileDoc(workerDoc(jstg, args, res,
        Wave5BigNatIntrinsicCheck::identityFallback));
    check("w52: untrimmed " + jstg + " emits",
        countBigNatInvoke(ClassFile.of().parse(cc.bytes()), jstg) >= 1, "no invokestatic");
    return runWorker(cc, MODULE, jstg, args, res, new ByteArray[]{a, b}, new long[0]);
  }

  /** Runs one compiled {@code (ref, ref) -> int} worker. */
  private static Fiber runRI(String jstg, ByteArray a, ByteArray b) throws Exception {
    List<Rep> args = List.of(Rep.UNLIFTED, Rep.UNLIFTED);
    List<Rep> res = List.of(Rep.INT);
    Compiled cc = compileDoc(workerDoc(jstg, args, res, f -> wordFallback()));
    String method = jstg.endsWith("#") ? jstg.substring(0, jstg.length() - 1) : jstg;
    check("w52: untrimmed " + jstg + " emits " + method,
        countBigNatInvoke(ClassFile.of().parse(cc.bytes()), method) >= 1, "no invokestatic");
    return runWorker(cc, MODULE, jstg, args, res, new ByteArray[]{a, b}, new long[0]);
  }

  /** Runs one compiled {@code (ref, word) -> res} worker. */
  private static Fiber runRW(String jstg, ByteArray a, long w, List<Rep> res) throws Exception {
    List<Rep> args = List.of(Rep.UNLIFTED, Rep.WORD);
    Compiled cc = compileDoc(workerDoc(jstg, args, res,
        res.get(0) == Rep.UNLIFTED
            ? Wave5BigNatIntrinsicCheck::identityFallback
            : f -> wordFallback()));
    String method = jstg.endsWith("#") ? jstg.substring(0, jstg.length() - 1) : jstg;
    check("w52: untrimmed " + jstg + " emits " + method,
        countBigNatInvoke(ClassFile.of().parse(cc.bytes()), method) >= 1, "no invokestatic");
    return runWorker(cc, MODULE, jstg, args, res, new ByteArray[]{a}, new long[]{w});
  }

  /** Runs one compiled {@code (ref) -> int} worker. */
  private static Fiber runR(String jstg, ByteArray a) throws Exception {
    List<Rep> args = List.of(Rep.UNLIFTED);
    List<Rep> res = List.of(Rep.INT);
    Compiled cc = compileDoc(workerDoc(jstg, args, res, f -> wordFallback()));
    String method = jstg.endsWith("#") ? jstg.substring(0, jstg.length() - 1) : jstg;
    check("w52: untrimmed " + jstg + " emits " + method,
        countBigNatInvoke(ClassFile.of().parse(cc.bytes()), method) >= 1, "no invokestatic");
    return runWorker(cc, MODULE, jstg, args, res, new ByteArray[]{a}, new long[0]);
  }

  // --------------------------------- + pinned JSTG coverage (P2)

  /**
   * Verifies every intrinsified function in {@link BigNatIntrinsic} against
   * the real pinned frontend JSTG
   * ({@code .build/boot-archive/docs/GHC.Internal.Bignum.BigNat.jstg.json}):
   * the stripped worker name must name a binding whose parameter and result
   * lanes exactly match the intrinsic's lanes. Skips with a note when the
   * document is absent.
   */
  private static void pinnedJstgCoverage() {
    java.nio.file.Path doc = locatePinnedBigNatJstg();
    if (doc == null) {
      System.out.println("SKIP w52: pinned JSTG coverage (doc absent)");
      return;
    }
    try {
      Object parsed = Json.parse(java.nio.file.Files.readAllBytes(doc));
      if (!(parsed instanceof Map<?, ?> root)) {
        check("w52: pinned JSTG is a document", false, "top=" + parsed);
        return;
      }
      Object bindingsObj = root.get("bindings");
      if (!(bindingsObj instanceof List<?> bindings)) {
        check("w52: pinned JSTG has bindings", false, "doc=" + doc);
        return;
      }
      record Sig(List<String> args, List<String> res) {}
      Map<String, List<Sig>> byStripped = new LinkedHashMap<>();
      for (Object item : bindings) {
        if (!(item instanceof Map<?, ?> m) || !"bind".equals(m.get("kind"))) {
          continue;
        }
        if (!(m.get("binds") instanceof List<?> binds)) {
          continue;
        }
        for (Object bindObj : binds) {
          if (!(bindObj instanceof Map<?, ?> b)) {
            continue;
          }
          if (!(b.get("binder") instanceof Map<?, ?> binder)
              || !(binder.get("id") instanceof Map<?, ?> id)
              || !(id.get("name") instanceof String name)
              || !(b.get("rhs") instanceof Map<?, ?> rhs)
              || !(rhs.get("args") instanceof List<?> formals)
              || !(rhs.get("type_reps") instanceof List<?> resReps)) {
            continue;
          }
          List<String> argReps = new ArrayList<>();
          boolean bad = false;
          for (Object formal : formals) {
            if (!(formal instanceof Map<?, ?> fm)
                || !(fm.get("reps") instanceof List<?> reps)
                || reps.size() != 1
                || !(reps.get(0) instanceof String r)) {
              bad = true;
              break;
            }
            argReps.add(r);
          }
          List<String> resList = new ArrayList<>();
          for (Object r : resReps) {
            if (!(r instanceof String s)) {
              bad = true;
              break;
            }
            resList.add(s);
          }
          if (bad) {
            continue;
          }
          String stripped = name;
          while (stripped.endsWith("#")) {
            stripped = stripped.substring(0, stripped.length() - 1);
          }
          byStripped.computeIfAbsent(stripped, k -> new ArrayList<>())
              .add(new Sig(List.copyOf(argReps), List.copyOf(resList)));
        }
      }
      check("w52: pinned JSTG parses with bindings", !byStripped.isEmpty(), "doc=" + doc);

      java.lang.reflect.Field opsField =
          BigNatIntrinsic.class.getDeclaredField("OPS");
      opsField.setAccessible(true);
      if (!(opsField.get(null) instanceof Map<?, ?> ops)) {
        check("w52: pinned JSTG reads intrinsic table", false, "OPS");
        return;
      }
      check("w52: intrinsified worker count is 27+", ops.size() >= 27,
          "size=" + ops.size());
      java.lang.reflect.Method mMethod = null;
      java.lang.reflect.Method mParams = null;
      java.lang.reflect.Method mResults = null;
      for (Map.Entry<?, ?> e : ops.entrySet()) {
        if (!(e.getKey() instanceof String method)) {
          check("w52: pinned JSTG OPS key is a name", false, String.valueOf(e.getKey()));
          continue;
        }
        Object spec = e.getValue();
        if (mMethod == null) {
          mMethod = spec.getClass().getMethod("method");
          mMethod.setAccessible(true);
          mParams = spec.getClass().getMethod("params");
          mParams.setAccessible(true);
          mResults = spec.getClass().getMethod("results");
          mResults.setAccessible(true);
        }
        if (!method.equals(mMethod.invoke(spec))) {
          check("w52: pinned JSTG OPS key matches method", false, method);
          continue;
        }
        List<String> wantArgs = new ArrayList<>();
        for (Object lane : (Object[]) mParams.invoke(spec)) {
          wantArgs.add(laneName(String.valueOf(lane)));
        }
        List<String> wantRes = new ArrayList<>();
        for (Object lane : (Object[]) mResults.invoke(spec)) {
          wantRes.add(laneName(String.valueOf(lane)));
        }
        List<Sig> cands = byStripped.getOrDefault(method, List.of());
        boolean match = false;
        for (Sig s : cands) {
          if (s.args().equals(wantArgs) && s.res().equals(wantRes)) {
            match = true;
            break;
          }
        }
        check("w52: pinned JSTG has " + method + " " + wantArgs + "->" + wantRes,
            match, "candidates=" + cands);
      }
    } catch (Throwable t) {
      check("w52: pinned JSTG coverage loads and matches", false, String.valueOf(t));
    }
  }

  /** Maps an intrinsic lane name to the pinned JSTG representation name. */
  private static String laneName(String lane) {
    return switch (lane) {
      case "REF" -> "unlifted";
      case "WORD" -> "word";
      case "INT" -> "int";
      default -> throw new IllegalArgumentException("no JSTG rep: " + lane);
    };
  }

  /** Locates the real pinned BigNat JSTG document, or {@code null}. */
  private static java.nio.file.Path locatePinnedBigNatJstg() {
    String prop = System.getProperty("ghcjvm.pinnedBignatJstg");
    if (prop != null && !prop.isEmpty()) {
      java.nio.file.Path p = java.nio.file.Paths.get(prop);
      if (java.nio.file.Files.isRegularFile(p)) {
        return p;
      }
    }
    String env = System.getenv("PINNED_BIGNAT_JSTG");
    if (env != null && !env.isEmpty()) {
      java.nio.file.Path p = java.nio.file.Paths.get(env);
      if (java.nio.file.Files.isRegularFile(p)) {
        return p;
      }
    }
    java.nio.file.Path rel = java.nio.file.Paths.get(
        ".build/boot-archive/docs/GHC.Internal.Bignum.BigNat.jstg.json");
    if (java.nio.file.Files.isRegularFile(rel)) {
      return rel;
    }
    return null;
  }

  // -------------------------------------------- - signature rejection

  private static void negativeSignatureRejection() {
    // Each case must compile (fallback admitted) but emit no fast path.
    record C(String label, String unit, String module, String jstg, List<Rep> args,
        List<Rep> res, List<Ident> free) {}
    Ident freeVar = lid("freeVar");
    List<C> cases = List.of(
        new C("wrong-unit", "ghc-prim", MODULE, "bigNatEq#",
            List.of(Rep.UNLIFTED, Rep.UNLIFTED), List.of(Rep.INT), List.of()),
        new C("wrong-module", UNIT, "GHC.Internal.Bignum.Backend", "bigNatEq#",
            List.of(Rep.UNLIFTED, Rep.UNLIFTED), List.of(Rep.INT), List.of()),
        new C("unknown-worker", UNIT, MODULE, "bigNatFrobnicator#",
            List.of(Rep.UNLIFTED, Rep.UNLIFTED), List.of(Rep.INT), List.of()),
        new C("wrong-arity", UNIT, MODULE, "bigNatEq#",
            List.of(Rep.UNLIFTED), List.of(Rep.INT), List.of()),
        new C("wrong-lane-word-for-ref", UNIT, MODULE, "bigNatEq#",
            List.of(Rep.WORD, Rep.UNLIFTED), List.of(Rep.INT), List.of()),
        new C("wrong-lane-word-for-int-result", UNIT, MODULE, "bigNatEq#",
            List.of(Rep.UNLIFTED, Rep.UNLIFTED), List.of(Rep.WORD), List.of()),
        new C("word-where-int-param", UNIT, MODULE, "bigNatIndex#",
            List.of(Rep.UNLIFTED, Rep.WORD), List.of(Rep.WORD), List.of()),
        new C("int-where-word-param", UNIT, MODULE, "bigNatEqWord#",
            List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.INT), List.of()),
        new C("nonempty-free", UNIT, MODULE, "bigNatEq#",
            List.of(Rep.UNLIFTED, Rep.UNLIFTED), List.of(Rep.INT), List.of(freeVar)),
        new C("fromword2-wrong-arity", UNIT, MODULE, "bigNatFromWord2#",
            List.of(Rep.WORD), List.of(Rep.UNLIFTED), List.of()));
    for (C c : cases) {
      try {
        Compiled cc = compileDoc(workerDoc(c.unit(), c.module(), c.jstg(), c.args(), c.res(),
            c.free(), wordFallback()));
        ClassModel cm = ClassFile.of().parse(cc.bytes());
        check("w52: -" + c.label() + " emits nothing",
            countAnyBigNatInvoke(cm) == 0, "fast path emitted");
        // The admitted fallback still runs.
        Fiber f = runWorker(cc, c.module(), c.jstg(), c.args(), c.res(),
            new ByteArray[]{bn(A_VAL), bn(A_VAL)}, new long[]{1L, 2L});
        check("w52: -" + c.label() + " fallback runs", f.w[0] == 999999L,
            "w0=" + f.w[0]);
      } catch (Throwable t) {
        check("w52: -" + c.label() + " compiles and falls back", false, String.valueOf(t));
      }
    }
  }

  // -------------------------------------------- - boxed lookalikes refused

  private static void negativeBoxedLookalikes() {
    // Boxed wrappers share the stripped name but carry lifted results or a
    // lifted trailing argument; the exact lane checks must refuse them.
    record C(String label, String jstg, List<Rep> args, List<Rep> res) {}
    List<C> cases = List.of(
        new C("eq-boxed-bool", "bigNatEq",
            List.of(Rep.UNLIFTED, Rep.UNLIFTED), List.of(Rep.LIFTED)),
        new C("testbit-boxed-word", "bigNatTestBit",
            List.of(Rep.UNLIFTED, Rep.LIFTED), List.of(Rep.LIFTED)),
        new C("size-boxed-int", "bigNatSize",
            List.of(Rep.UNLIFTED), List.of(Rep.LIFTED)),
        new C("shiftl-boxed-size", "bigNatShiftL",
            List.of(Rep.UNLIFTED, Rep.LIFTED), List.of(Rep.UNLIFTED)),
        new C("compare-boxed-ordering", "bigNatCompareWord#",
            List.of(Rep.UNLIFTED, Rep.WORD), List.of(Rep.LIFTED)));
    for (C c : cases) {
      try {
        Compiled cc = compileDoc(
            workerDoc(c.jstg(), c.args(), c.res(), f -> wordFallback()));
        ClassModel cm = ClassFile.of().parse(cc.bytes());
        check("w52: -" + c.label() + " emits nothing",
            countAnyBigNatInvoke(cm) == 0, "fast path emitted");
      } catch (Throwable t) {
        check("w52: -" + c.label() + " compiles", false, String.valueOf(t));
      }
    }
  }

  // ------------------------------------- - register-preserving fallbacks

  private static void fallbackTriggerRuns() {
    try {
      // bigNatIndex# out of bounds: op returns false, STG fallback answers.
      Compiled x = compileDoc(workerDoc("bigNatIndex#",
          List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD), f -> wordFallback()));
      check("w52: fallback index emits", countBigNatInvoke(
          ClassFile.of().parse(x.bytes()), "bigNatIndex") >= 1, "no invokestatic");
      Fiber fi = runWorker(x, MODULE, "bigNatIndex#",
          List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD),
          new ByteArray[]{bn(BigInteger.valueOf(7))}, new long[]{1L});
      check("w52: fallback index OOB answers 999999", fi.w[0] == 999999L,
          "w0=" + fi.w[0]);

      // bigNatPowModWord# zero modulus: op returns false, STG fallback answers.
      Compiled m = compileDoc(workerDoc("bigNatPowModWord#",
          List.of(Rep.UNLIFTED, Rep.UNLIFTED, Rep.WORD), List.of(Rep.WORD),
          f -> wordFallback()));
      check("w52: fallback powmod emits", countBigNatInvoke(
          ClassFile.of().parse(m.bytes()), "bigNatPowModWord") >= 1, "no invokestatic");
      Fiber fm = runWorker(m, MODULE, "bigNatPowModWord#",
          List.of(Rep.UNLIFTED, Rep.UNLIFTED, Rep.WORD), List.of(Rep.WORD),
          new ByteArray[]{bn(BigInteger.valueOf(2)), bn(BigInteger.valueOf(10))},
          new long[]{0L});
      check("w52: fallback powmod zero-modulus answers 999999", fm.w[0] == 999999L,
          "w0=" + fm.w[0]);

      // bigNatShiftL#/R# past Integer.MAX_VALUE bits: identity fallback.
      Compiled s = compileDoc(workerDoc("bigNatShiftL#",
          List.of(Rep.UNLIFTED, Rep.WORD), List.of(Rep.UNLIFTED),
          Wave5BigNatIntrinsicCheck::identityFallback));
      ByteArray input = bn(A_VAL);
      Fiber fs = runWorker(s, MODULE, "bigNatShiftL#",
          List.of(Rep.UNLIFTED, Rep.WORD), List.of(Rep.UNLIFTED),
          new ByteArray[]{input}, new long[]{0x1_0000_0000L});
      check("w52: fallback shiftL huge returns input", fs.r[0] == input,
          "r0=" + fs.r[0]);

      Compiled r = compileDoc(workerDoc("bigNatShiftR#",
          List.of(Rep.UNLIFTED, Rep.WORD), List.of(Rep.UNLIFTED),
          Wave5BigNatIntrinsicCheck::identityFallback));
      Fiber fr = runWorker(r, MODULE, "bigNatShiftR#",
          List.of(Rep.UNLIFTED, Rep.WORD), List.of(Rep.UNLIFTED),
          new ByteArray[]{input}, new long[]{-1L});
      check("w52: fallback shiftR maxword returns input", fr.r[0] == input,
          "r0=" + fr.r[0]);
    } catch (Throwable t) {
      check("w52: fallback triggers compile and run", false, String.valueOf(t));
    }
  }
}
