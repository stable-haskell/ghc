// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.AllocationCharge;
import ghcjvm.rts.ApplyFrame;
import ghcjvm.rts.AsyncHarness;
import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.CatchFrame;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.FiberState;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.IntegerFastOps;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.MVar;
import ghcjvm.rts.Pap;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.math.BigInteger;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 33F Gate-1 check: {@code IntegerFastOps} evaluated-{@code
 * IS}/{@code IP}/{@code IN} helpers plus the {@code emitIntegerCallSite}
 * medium path (Pillar 1), and direct {@code $direct} action/handler
 * lowering with single-use {@code [VOID]} {@code Pap} elision (Pillar 2).
 */
public final class Wave33FIntegerFastOpsAndDirectCatchCheck {
  private Wave33FIntegerFastOpsAndDirectCatchCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    integerFastOpsUnit();
    integerCallSitePipeline();
    integerLazyAndDivZero();
    directCatchMaskEmission();
    directCatchDeepFallback();
    directCatchBlockThrowTo();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave33f-integer-fastops-and-direct-catch-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------ JSTG builders

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, 0);
  }

  private static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static Ident excConIdent(String unit, String module, String name) {
    return conIdent(unit, module, name);
  }

  private static Ident tyconId(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", unit);
    return new Ident(Json.render(m), "tycon", unit, module, "t", name, null, -1);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder voidBinder(Ident id) {
    return new Binder(id, List.of(), false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Lit wordLit(String value) {
    return new Lit("number", "word", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> WORD = List.of(Rep.WORD);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> LIFTED2 = List.of(Rep.LIFTED, Rep.LIFTED);

  private static Ident integerFun(String name) {
    return gid("ghc-internal", "GHC.Internal.Bignum.Integer", name);
  }

  private static Constructor integerISConstructor() {
    Ident id = conIdent("ghc-internal", "GHC.Internal.Bignum.Integer", "IS");
    return new Constructor(id, null, 1, 1, List.of(Rep.INT), null);
  }

  private static Constructor integerIPConstructor() {
    Ident id = conIdent("ghc-internal", "GHC.Internal.Bignum.Integer", "IP");
    return new Constructor(id, null, 2, 1, List.of(Rep.UNLIFTED), null);
  }

  private static Constructor integerINConstructor() {
    Ident id = conIdent("ghc-internal", "GHC.Internal.Bignum.Integer", "IN");
    return new Constructor(id, null, 3, 1, List.of(Rep.UNLIFTED), null);
  }

  private static Constructor typesIBoxConstructor() {
    Ident id = conIdent("ghc-internal", "GHC.Internal.Types", "I#");
    return new Constructor(id, null, 1, 1, List.of(Rep.INT), null);
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static External integerExternal(String name, int arity, List<Rep> reps) {
    return new External(integerFun(name), arity, "function", "", reps, false);
  }

  private static void withBootstrapForce(ThrowingRunnable body) {
    String key = "ghcjvm.codegen.importBootstrapForce";
    String before = System.getProperty(key);
    System.setProperty(key, "true");
    try {
      body.run();
    } catch (RuntimeException | Error e) {
      throw e;
    } catch (Exception e) {
      throw new IllegalStateException(e);
    } finally {
      if (before == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, before);
      }
    }
  }

  @FunctionalInterface
  private interface ThrowingRunnable {
    void run() throws Exception;
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc, Map<String, Doc> extraModules) throws Exception {
    Map<String, Doc> all = new LinkedHashMap<>();
    all.put(doc.module(), doc);
    if (extraModules != null) {
      all.putAll(extraModules);
    }
    Admission admission = new Admission(all);
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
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

  private static Doc docOf(String module, List<BindGroup> groups, Map<String, Constructor> ctors,
      Map<String, External> externals) {
    return new Doc("u", module, List.of(), new ArrayList<Item>(groups), ctors,
        Map.of(), externals,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static Map<String, byte[]> filesOf(String className, byte[] bytes, Codegen cg,
      List<Admission.Verdict> order) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(className + ".class", bytes);
    files.put(className + ".link.json",
        cg.manifest(order).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return files;
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w33f: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w33f: " + what + " passes Loader.check", false, String.valueOf(rej));
    }
  }

  private static boolean hasInvoke(byte[] bytes, String owner, String name) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(owner)
            && inv.method().name().stringValue().equals(name)) {
          return true;
        }
      }
    }
    return false;
  }

  private static int countInvokes(byte[] bytes, String ownerPrefix, String namePrefix)
      throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().startsWith(ownerPrefix)
            && inv.method().name().stringValue().startsWith(namePrefix)) {
          n++;
        }
      }
    }
    return n;
  }

  private static int countDirectInvokes(byte[] bytes) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof InvokeInstruction inv
            && inv.method().name().stringValue().endsWith("$direct")) {
          n++;
        }
      }
    }
    return n;
  }

  /**
   * Wave 33F Pillar 2: every {@code tryEnterDirect} hot arm must reach its
   * {@code b<N>$direct} worker without constructing a heap {@code Pap} in
   * between. Elided actions materialize their {@code Pap} only in the cold
   * fallback arm (after the failed-grant branch), so a {@code Pap} owner
   * between the grant and the direct invoke would prove the hot path still
   * allocates. Returns the number of verified hot windows.
   */
  private static int countPapFreeDirectWindows(byte[] bytes) throws Exception {
    int windows = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      boolean armed = false;
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (!(el instanceof InvokeInstruction inv)) {
          continue;
        }
        String name = inv.method().name().stringValue();
        if (name.equals("tryEnterDirect") || name.equals("tryEnterApplyDirect")) {
          armed = true;
        } else if (armed && name.endsWith("$direct")) {
          windows++;
          armed = false;
        } else if (armed && inv.method().owner().asInternalName().equals("ghcjvm/rts/Pap")) {
          throw new IllegalStateException(
              "Pap construction on direct hot path in " + m.methodName().stringValue());
        }
      }
    }
    return windows;
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  private static int pump(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  private static Fiber runWith(Info info, List<String> resultReps, long[] words, Object[] refs,
      long fuel, int stackLimit) throws Exception {
    Fiber f = new Fiber(fuel, stackLimit, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    int refResults = 0;
    for (String rep : resultReps) {
      if (!rep.equals("int")) {
        refResults++;
      }
    }
    f.pushInfo(refResults == 0 ? Stop.frame(1, 0) : Stop.frame(0, refResults));
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.next = info;
    int status = pump(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException("expected DONE, got " + status + " fault="
          + f.faultMessage() + " next=" + f.next + " depth=" + f.directDepth);
    }
    return f;
  }

  // ------------------------------------------------------------ Pillar 1 RTS unit

  private static Info testIS() {
    return Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  }

  private static Info testIP() {
    return Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  }

  private static Info testIN() {
    return Info.constructor("IN", 3, new byte[] {Abi.REP_REF});
  }

  private static String conShape(Object c) {
    if (c instanceof Con.W1 w) {
      return "IS(" + w.w0 + ")";
    }
    if (c instanceof Con.R1 r && r.r0 instanceof ByteArray ba) {
      return "R(" + BigNatOps.toBigInteger(ba) + ")";
    }
    return String.valueOf(c);
  }

  private static BigInteger integerOf(Object c, Info isInfo, Info ipInfo, Info inInfo) {
    if (c instanceof Con.W1 w && ((Con) c).info == isInfo) {
      return BigInteger.valueOf(w.w0);
    }
    if (c instanceof Con.R1 r && r.r0 instanceof ByteArray ba) {
      BigInteger mag = BigNatOps.toBigInteger(ba);
      if (((Con) c).info == ipInfo) {
        return mag;
      }
      if (((Con) c).info == inInfo) {
        return mag.negate();
      }
    }
    throw new IllegalStateException("not a test Integer: " + conShape(c));
  }

  /**
   * Pillar 1: direct unit coverage of every {@code IntegerFastOps} helper
   * against a {@link BigInteger} oracle, including overflow-to-{@code
   * IP}/{@code IN}, flooring division, zero divisors, thunks, and foreign
   * constructors.
   */
  private static void integerFastOpsUnit() {
    try {
      Fiber f = freshFiber();
      Info isInfo = testIS();
      Info ipInfo = testIP();
      Info inInfo = testIN();
      BigInteger two64 = BigInteger.ONE.shiftLeft(64);

      // Binary operators over IS/IS, IS/IP, IP/IN mixes.
      Object[][] cases = {
        {5L, 7L}, {Long.MAX_VALUE, 1L}, {Long.MIN_VALUE, 1L}, {-5L, -8L}, {0L, 0L},
      };
      int[] ops = {IntegerFastOps.ADD, IntegerFastOps.SUB, IntegerFastOps.MUL,
        IntegerFastOps.QUOT, IntegerFastOps.REM, IntegerFastOps.DIV, IntegerFastOps.MOD,
        IntegerFastOps.XOR, IntegerFastOps.AND, IntegerFastOps.OR};
      for (Object[] cs : cases) {
        long av = (Long) cs[0];
        long bv = (Long) cs[1];
        Con a = BigNatOps.boxIS(f, av, isInfo);
        Con b = BigNatOps.boxIS(f, bv, isInfo);
        BigInteger ba = BigInteger.valueOf(av);
        BigInteger bb = BigInteger.valueOf(bv);
        for (int op : ops) {
          boolean partial = op >= IntegerFastOps.QUOT && op <= IntegerFastOps.MOD;
          Con got = IntegerFastOps.evalBinaryOrNull(f, op, a, b, isInfo, ipInfo, inInfo);
          if (partial && bv == 0L) {
            check("w33f: binary op " + op + " declines zero divisor", got == null,
                "got " + conShape(got));
            continue;
          }
          BigInteger want;
          switch (op) {
            case 0 -> want = ba.add(bb);
            case 1 -> want = ba.subtract(bb);
            case 2 -> want = ba.multiply(bb);
            case 6 -> want = ba.divide(bb);
            case 7 -> want = ba.remainder(bb);
            case 8, 9 -> {
              BigInteger[] qr = ba.divideAndRemainder(bb);
              BigInteger q = qr[0];
              BigInteger r = qr[1];
              if (r.signum() != 0 && ((r.signum() < 0) != (bb.signum() < 0))) {
                q = q.subtract(BigInteger.ONE);
                r = r.add(bb);
              }
              want = op == 8 ? q : r;
            }
            case 3 -> want = ba.xor(bb);
            case 4 -> want = ba.and(bb);
            default -> want = ba.or(bb);
          }
          check("w33f: binary op " + op + " on " + av + "," + bv, got != null
              && integerOf(got, isInfo, ipInfo, inInfo).equals(want),
              "got " + conShape(got) + " want " + want);
        }
      }

      // Carry-overflow shapes: IS under/over IP/IN operands.
      Con ip = BigNatOps.packInteger(f, two64, isInfo, ipInfo, inInfo);
      check("w33f: 2^64 packs to IP", ip.info == ipInfo, conShape(ip));
      Con in = BigNatOps.packInteger(f, two64.negate(), isInfo, ipInfo, inInfo);
      check("w33f: -2^64 packs to IN", in.info == inInfo, conShape(in));
      Con seven = BigNatOps.boxIS(f, 7L, isInfo);
      Con q0 = IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.QUOT, seven, ip, isInfo,
          ipInfo, inInfo);
      check("w33f: IS(7) quot IP fast zero",
          q0 != null && integerOf(q0, isInfo, ipInfo, inInfo).equals(BigInteger.ZERO),
          conShape(q0));
      Con r0 = IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.REM, seven, ip, isInfo,
          ipInfo, inInfo);
      check("w33f: IS(7) rem IP is identity", r0 == seven, conShape(r0));
      Con big = BigNatOps.packInteger(f, two64.add(BigInteger.valueOf(6)), isInfo, ipInfo,
          inInfo);
      Con sum = IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.ADD, big, seven, isInfo,
          ipInfo, inInfo);
      check("w33f: IP+IS packs exactly",
          sum != null
              && integerOf(sum, isInfo, ipInfo, inInfo).equals(two64.add(BigInteger.valueOf(13))),
          conShape(sum));
      Con neg = IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.SUB, seven, big, isInfo,
          ipInfo, inInfo);
      check("w33f: IS-IP packs to IN",
          neg != null && neg.info == inInfo
              && integerOf(neg, isInfo, ipInfo, inInfo).equals(BigInteger.valueOf(7)
                  .subtract(two64.add(BigInteger.valueOf(6)))),
          conShape(neg));

      // MIN_VALUE overflow legs pack to IP.
      Con min = BigNatOps.boxIS(f, Long.MIN_VALUE, isInfo);
      Con negMin = IntegerFastOps.evalUnaryOrNull(f, IntegerFastOps.NEGATE, min, isInfo,
          ipInfo, inInfo);
      check("w33f: negate(IS min) packs 2^63",
          negMin != null
              && integerOf(negMin, isInfo, ipInfo, inInfo).equals(BigInteger.ONE.shiftLeft(63)),
          conShape(negMin));
      Con absMin = IntegerFastOps.evalUnaryOrNull(f, IntegerFastOps.ABS, min, isInfo, ipInfo,
          inInfo);
      check("w33f: abs(IS min) packs 2^63",
          absMin != null
              && integerOf(absMin, isInfo, ipInfo, inInfo).equals(BigInteger.ONE.shiftLeft(63)),
          conShape(absMin));

      // Limb-backed unary shortcuts.
      Con negIp = IntegerFastOps.evalUnaryOrNull(f, IntegerFastOps.NEGATE, ip, isInfo, ipInfo,
          inInfo);
      check("w33f: negate(IP) flips to IN",
          negIp != null && negIp.info == inInfo
              && integerOf(negIp, isInfo, ipInfo, inInfo).equals(two64.negate()),
          conShape(negIp));
      Con ip63 = BigNatOps.packInteger(f, BigInteger.ONE.shiftLeft(63), isInfo, ipInfo, inInfo);
      Con neg63 = IntegerFastOps.evalUnaryOrNull(f, IntegerFastOps.NEGATE, ip63, isInfo,
          ipInfo, inInfo);
      check("w33f: negate(IP(2^63)) stays canonical IS(minBound)",
          neg63 != null && neg63 instanceof Con.W1 w63 && w63.w0 == Long.MIN_VALUE,
          conShape(neg63));
      Con absIn = IntegerFastOps.evalUnaryOrNull(f, IntegerFastOps.ABS, in, isInfo, ipInfo,
          inInfo);
      check("w33f: abs(IN) flips to IP",
          absIn != null && absIn.info == ipInfo
              && integerOf(absIn, isInfo, ipInfo, inInfo).equals(two64), conShape(absIn));
      Con absIp = IntegerFastOps.evalUnaryOrNull(f, IntegerFastOps.ABS, ip, isInfo, ipInfo,
          inInfo);
      check("w33f: abs(IP) returns the input", absIp == ip, conShape(absIp));
      Con signIp = IntegerFastOps.evalUnaryOrNull(f, IntegerFastOps.SIGNUM, ip, isInfo, ipInfo,
          inInfo);
      check("w33f: signum(IP) is 1",
          signIp != null && integerOf(signIp, isInfo, ipInfo, inInfo).equals(BigInteger.ONE),
          conShape(signIp));
      Con signIn = IntegerFastOps.evalUnaryOrNull(f, IntegerFastOps.SIGNUM, in, isInfo, ipInfo,
          inInfo);
      check("w33f: signum(IN) is -1",
          signIn != null
              && integerOf(signIn, isInfo, ipInfo, inInfo).equals(BigInteger.ONE.negate()),
          conShape(signIn));

      // Pairs, flooring and truncation.
      Object[][] pairs = {{-49L, 8L}, {49L, -8L}, {-49L, -8L}, {49L, 8L}};
      for (Object[] pr : pairs) {
        Con pa = BigNatOps.boxIS(f, (Long) pr[0], isInfo);
        Con pb = BigNatOps.boxIS(f, (Long) pr[1], isInfo);
        BigInteger ea = BigInteger.valueOf((Long) pr[0]);
        BigInteger eb = BigInteger.valueOf((Long) pr[1]);
        for (int pop = 0; pop <= 1; pop++) {
          boolean ok = IntegerFastOps.evalPairToScratch(f, pop, pa, pb, isInfo, ipInfo, inInfo);
          BigInteger[] qr = ea.divideAndRemainder(eb);
          BigInteger q = qr[0];
          BigInteger r = qr[1];
          if (pop == 1 && r.signum() != 0 && ((r.signum() < 0) != (eb.signum() < 0))) {
            q = q.subtract(BigInteger.ONE);
            r = r.add(eb);
          }
          Con gq = (Con) f.r[0];
          Con gr = (Con) f.r[1];
          check("w33f: pair op " + pop + " on " + pr[0] + "," + pr[1], ok
              && integerOf(gq, isInfo, ipInfo, inInfo).equals(q)
              && integerOf(gr, isInfo, ipInfo, inInfo).equals(r),
              (ok ? conShape(gq) + "," + conShape(gr) : "declined") + " want " + q + "," + r);
        }
      }
      Con zero = BigNatOps.boxIS(f, 0L, isInfo);
      check("w33f: pair declines zero divisor",
          !IntegerFastOps.evalPairToScratch(f, 0, seven, zero, isInfo, ipInfo, inInfo),
          "accepted");
      check("w33f: divMod declines zero divisor",
          !IntegerFastOps.evalPairToScratch(f, 1, seven, zero, isInfo, ipInfo, inInfo),
          "accepted");

      // Comparisons including cross-class O(1) legs.
      Con neg5 = BigNatOps.boxIS(f, -5L, isInfo);
      Con pos5 = BigNatOps.boxIS(f, 5L, isInfo);
      check("w33f: IN < IS(neg)",
          IntegerFastOps.evalCompare(in, neg5, isInfo, ipInfo, inInfo) < 0, "not less");
      check("w33f: IS(neg) > IN",
          IntegerFastOps.evalCompare(neg5, in, isInfo, ipInfo, inInfo) > 0, "not greater");
      check("w33f: IS(pos) < IP",
          IntegerFastOps.evalCompare(pos5, ip, isInfo, ipInfo, inInfo) < 0, "not less");
      check("w33f: IP > IS(pos)",
          IntegerFastOps.evalCompare(ip, pos5, isInfo, ipInfo, inInfo) > 0, "not greater");
      check("w33f: IP == IP",
          IntegerFastOps.evalCompare(ip, ip, isInfo, ipInfo, inInfo) == 0, "not equal");
      Con ip2 = BigNatOps.packInteger(f, two64.add(BigInteger.ONE), isInfo, ipInfo, inInfo);
      check("w33f: IP < IP+1",
          IntegerFastOps.evalCompare(ip, ip2, isInfo, ipInfo, inInfo) < 0, "not less");
      check("w33f: IN > IN-1 (magnitude reversed)",
          IntegerFastOps.evalCompare(in,
              BigNatOps.packInteger(f, two64.negate().subtract(BigInteger.ONE), isInfo, ipInfo,
                  inInfo),
              isInfo, ipInfo, inInfo) > 0,
          "not greater");
      check("w33f: IS == IS",
          IntegerFastOps.evalCompare(seven, seven, isInfo, ipInfo, inInfo) == 0, "not equal");
      check("w33f: IS < IS",
          IntegerFastOps.evalCompare(neg5, seven, isInfo, ipInfo, inInfo) < 0, "not less");

      // Conversions: low-64-bit truncation for both spellings.
      Con inNeg = BigNatOps.packInteger(f, BigInteger.valueOf(-1L), isInfo, ipInfo, inInfo);
      for (int cnv : new int[] {IntegerFastOps.TO_INT, IntegerFastOps.TO_WORD}) {
        check("w33f: toWord/toInt IS(7)",
            IntegerFastOps.evalToWord(f, cnv, seven, isInfo, ipInfo, inInfo) && f.w[0] == 7L,
            "w=" + f.w[0]);
        check("w33f: toWord/toInt IP(2^64)",
            IntegerFastOps.evalToWord(f, cnv, ip, isInfo, ipInfo, inInfo) && f.w[0] == 0L,
            "w=" + f.w[0]);
        check("w33f: toWord/toInt IN(-1)",
            IntegerFastOps.evalToWord(f, cnv, inNeg, isInfo, ipInfo, inInfo) && f.w[0] == -1L,
            "w=" + f.w[0]);
        Con inBig = BigNatOps.packInteger(f, two64.negate().add(BigInteger.valueOf(5)),
            isInfo, ipInfo, inInfo);
        check("w33f: toWord/toInt IN negates low limb",
            IntegerFastOps.evalToWord(f, cnv, inBig, isInfo, ipInfo, inInfo) && f.w[0] == 5L,
            "w=" + f.w[0]);
      }
      check("w33f: toWord refuses bad opcode",
          !IntegerFastOps.evalToWord(f, 99, seven, isInfo, ipInfo, inInfo), "accepted");

      // fromWord both spellings.
      Con fwPos = IntegerFastOps.evalFromWord(f, 42L, isInfo, ipInfo);
      check("w33f: evalFromWord(42) boxes IS",
          fwPos != null && integerOf(fwPos, isInfo, ipInfo, inInfo).equals(BigInteger.valueOf(42)),
          conShape(fwPos));
      Con fwNeg = IntegerFastOps.evalFromWord(f, -1L, isInfo, ipInfo);
      check("w33f: evalFromWord(-1) packs IP(2^64-1)",
          fwNeg != null && fwNeg.info == ipInfo
              && integerOf(fwNeg, isInfo, ipInfo, inInfo).equals(two64.subtract(BigInteger.ONE)),
          conShape(fwNeg));

      // Decline legs: thunks and foreign constructors never force.
      Code dummyCode = new Code() {
        @Override
        public int run(int label, Fiber fiber) {
          throw new UnsupportedOperationException("dummy");
        }

        @Override
        public Info info(int label) {
          throw new UnsupportedOperationException("dummy");
        }
      };
      ghcjvm.rts.Thunk thunk =
          ghcjvm.rts.Thunk.of0(Info.thunk(dummyCode, 0, "w33f-thunk"));
      check("w33f: binary declines thunk",
          IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.ADD, thunk, seven, isInfo, ipInfo,
              inInfo) == null,
          "accepted");
      check("w33f: pair declines thunk",
          !IntegerFastOps.evalPairToScratch(f, 0, thunk, seven, isInfo, ipInfo, inInfo),
          "accepted");
      check("w33f: compare declines thunk",
          IntegerFastOps.evalCompare(thunk, seven, isInfo, ipInfo, inInfo)
              == Integer.MIN_VALUE,
          "accepted");
      check("w33f: toWord declines thunk",
          !IntegerFastOps.evalToWord(f, IntegerFastOps.TO_WORD, thunk, isInfo, ipInfo, inInfo),
          "accepted");
      check("w33f: unary declines thunk",
          IntegerFastOps.evalUnaryOrNull(f, IntegerFastOps.NEGATE, thunk, isInfo, ipInfo,
              inInfo) == null,
          "accepted");
      Con foreign = Con.make(Info.constructor("IS", 1, new byte[] {Abi.REP_INT}),
          new long[] {3L}, new Object[0]);
      check("w33f: binary declines foreign info",
          IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.ADD, foreign, seven, isInfo, ipInfo,
              inInfo) == null,
          "accepted");
    } catch (Throwable t) {
      check("w33f: integer fastops unit", false, String.valueOf(t));
    }
  }

  private static BigInteger[] floorDivMod(BigInteger a, BigInteger b) {
    BigInteger[] qr = a.divideAndRemainder(b);
    if (qr[1].signum() != 0 && ((qr[1].signum() < 0) != (b.signum() < 0))) {
      return new BigInteger[] {qr[0].subtract(BigInteger.ONE), qr[1].add(b)};
    }
    return qr;
  }

  private static BigInteger toBig(Object c) {
    if (c instanceof Con.W1 w) {
      return BigInteger.valueOf(w.w0);
    }
    if (c instanceof Con.R1 r && r.r0 instanceof ByteArray ba) {
      BigInteger mag = BigNatOps.toBigInteger(ba);
      return ((Con) c).info.tag == 2 ? mag : mag.negate();
    }
    throw new IllegalStateException("not an Integer: " + c);
  }

  private static boolean metruth(Object got, BigInteger want) {
    try {
      return toBig(got).equals(want);
    } catch (IllegalStateException e) {
      return false;
    }
  }

  private static Doc integerModuleB(Map<String, Constructor> ctors, List<String> names) {
    List<Bind> binds = new ArrayList<>();
    Ident a = lid("w33fB-a");
    Ident b = lid("w33fB-b");
    Ident w = lid("w33fB-w");
    Constructor is = ctors.get(conIdent("ghc-internal", "GHC.Internal.Bignum.Integer", "IS")
        .key());
    for (String name : names) {
      Ident fid = integerFun(name);
      ConE sentinel = new ConE(is.id(), List.of(new LitArg(intLit("999"))), List.of(INT));
      if (name.equals("integerFromWord#")) {
        binds.add(fun(fid, List.of(localBinder(w, WORD)), LIFTED, sentinel));
      } else if (name.equals("integerNegate") || name.equals("integerAbs")) {
        binds.add(fun(fid, List.of(localBinder(a, LIFTED)), LIFTED, sentinel));
      } else if (name.equals("integerQuotRem#") || name.equals("integerDivMod#")) {
        binds.add(fun(fid, List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)), LIFTED2,
            sentinel));
      } else {
        binds.add(fun(fid, List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)), LIFTED,
            sentinel));
      }
    }
    return docOfUnit("ghc-internal", "GHC.Internal.Bignum.Integer",
        List.of(new BindGroup(false, binds)), ctors, Map.of());
  }

  private static Doc docOfUnit(String unit, String module, List<BindGroup> groups,
      Map<String, Constructor> ctors, Map<String, External> externals) {
    return new Doc(unit, module, List.of(), new ArrayList<Item>(groups), ctors,
        Map.of(), externals,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static Map<String, Constructor> integerCtors() {
    Constructor is = integerISConstructor();
    Constructor ip = integerIPConstructor();
    Constructor in = integerINConstructor();
    Constructor ibox = typesIBoxConstructor();
    Map<String, Constructor> out = new LinkedHashMap<>();
    out.put(is.id().key(), is);
    out.put(ip.id().key(), ip);
    out.put(in.id().key(), in);
    out.put(ibox.id().key(), ibox);
    return out;
  }

  /**
   * Pillar 1: a 14-call chained {@code Integer} pipeline in case-scrutinee
   * position (continuations past 64 nodes, over 44 live locals) mixing
   * {@code IS}, {@code IP}, and {@code IN}. Every call must take the inline
   * or medium path (never the module-B sentinel): exact {@link BigInteger}
   * results plus an {@code IntegerFastOps} call in the bytecode prove the
   * widened fork/slot budgets and the medium wiring.
   */
  private static void integerCallSitePipeline() {
    withBootstrapForce(() -> {
      try {
        Map<String, Constructor> ctorsA = integerCtors();
        Map<String, External> externals = new LinkedHashMap<>();
        for (String n : List.of("integerAdd", "integerSub", "integerMul", "integerQuot",
            "integerRem", "integerDiv", "integerMod")) {
          externals.put(integerFun(n).key(), integerExternal(n, 2, LIFTED2));
        }
        externals.put(integerFun("integerNegate").key(),
            integerExternal("integerNegate", 1, LIFTED));
        externals.put(integerFun("integerAbs").key(), integerExternal("integerAbs", 1, LIFTED));
        externals.put(integerFun("integerFromWord#").key(),
            integerExternal("integerFromWord#", 1, WORD));
        externals.put(integerFun("integerQuotRem#").key(),
            integerExternal("integerQuotRem#", 2, LIFTED2));
        externals.put(integerFun("integerDivMod#").key(),
            integerExternal("integerDivMod#", 2, LIFTED2));

        Ident s = lid("w33f-p-s");
        Ident t = lid("w33f-p-t");
        // Zero-arg top-level closures are refused, so the bootstrap builders
        // take a dummy void parameter (arity 1, no lanes).
        Ident mkS = gid("u", "W33F", "mkS");
        Ident mkT = gid("u", "W33F", "mkT");
        Ident mkMin = gid("u", "W33F", "mkMin");
        Ident dummy = lid("w33f-p-d");
        Bind mkSBind = fun(mkS, List.of(voidBinder(dummy)), LIFTED,
            new App(integerFun("integerFromWord#"),
                List.of(new LitArg(wordLit("18446744073709551615")))));
        // mkT = negate(5) via a local box (top-level zero-arg ConE closures
        // are refused; locals may box directly).
        Ident fiveLocal = lid("w33f-p-five");
        Bind mkTBind = fun(mkT, List.of(voidBinder(dummy)), LIFTED,
            new LetE(false, false,
                List.of(new Bind(localBinder(fiveLocal, LIFTED),
                    new ConRhs("none", integerISConstructor().id(),
                        List.of(new LitArg(intLit("5"))), List.of()))),
                new App(integerFun("integerNegate"), List.of(new VarArg(fiveLocal)))));
        // mkIP8 = fromWord# 0x8000000000000000 (IP); mkMin negates it to IS(minBound).
        Ident mkIP8 = gid("u", "W33F", "mkIP8");
        Ident minArg = lid("w33f-m-x");
        Bind mkIP8Bind = fun(mkIP8, List.of(voidBinder(dummy)), LIFTED,
            new App(integerFun("integerFromWord#"),
                List.of(new LitArg(wordLit("9223372036854775808")))));
        Bind mkMinBind = fun(mkMin, List.of(localBinder(minArg, LIFTED)), LIFTED,
            new App(integerFun("integerNegate"), List.of(new VarArg(minArg))));

        String[] chainOps = {"integerAdd", "integerSub", "integerMul", "integerNegate",
          "integerSub", "integerAbs", "integerRem", "integerMod", "integerQuot", "integerDiv",
          "integerNegate", "integerAbs", "integerAdd", "integerSub"};
        Expr body = new App(lid("w33f-p-r14"), List.of());
        for (int i = 14; i >= 1; i--) {
          String rn = "w33f-p-r" + i;
          String op = chainOps[i - 1];
          App call;
          if (op.equals("integerNegate") || op.equals("integerAbs")) {
            Ident arg;
            if (i == 4) {
              arg = lid("w33f-p-r3");
            } else if (i == 6) {
              arg = lid("w33f-p-r5");
            } else if (i == 11) {
              arg = lid("w33f-p-r10");
            } else {
              arg = lid("w33f-p-r11");
            }
            call = new App(integerFun(op), List.of(new VarArg(arg)));
          } else {
            Ident lhs;
            Ident rhs;
            switch (i) {
              case 1 -> { lhs = s; rhs = t; }
              case 2 -> { lhs = lid("w33f-p-r1"); rhs = s; }
              case 3 -> { lhs = lid("w33f-p-r2"); rhs = t; }
              case 5 -> { lhs = lid("w33f-p-r4"); rhs = s; }
              case 7, 8, 9, 10 -> { lhs = lid("w33f-p-r5"); rhs = t; }
              case 13 -> { lhs = lid("w33f-p-r12"); rhs = s; }
              default -> { lhs = lid("w33f-p-r13"); rhs = lid("w33f-p-r1"); }
            }
            call = new App(integerFun(op), List.of(new VarArg(lhs), new VarArg(rhs)));
          }
          body = new CaseE(call, localBinder(lid(rn), LIFTED), new AltType("alg", 0, null, null),
              List.of(new Alt("default", null, null, List.of(), body)));
        }
        Bind pipeBind = fun(gid("u", "W33F", "pipe"),
            List.of(localBinder(s, LIFTED), localBinder(t, LIFTED)), LIFTED, body);

        Bind goQR = fun(gid("u", "W33F", "goQR"),
            List.of(localBinder(lid("w33f-q-a"), LIFTED), localBinder(lid("w33f-q-b"), LIFTED)),
            LIFTED2, new App(integerFun("integerQuotRem#"),
                List.of(new VarArg(lid("w33f-q-a")), new VarArg(lid("w33f-q-b")))));
        Bind goDM = fun(gid("u", "W33F", "goDM"),
            List.of(localBinder(lid("w33f-d-a"), LIFTED), localBinder(lid("w33f-d-b"), LIFTED)),
            LIFTED2, new App(integerFun("integerDivMod#"),
                List.of(new VarArg(lid("w33f-d-a")), new VarArg(lid("w33f-d-b")))));

        Doc docA = docOf("W33F",
            List.of(new BindGroup(false,
                List.of(mkSBind, mkTBind, mkIP8Bind, mkMinBind, pipeBind, goQR, goDM))),
            ctorsA, externals);
        Doc docB = integerModuleB(integerCtors(),
            List.of("integerAdd", "integerSub", "integerMul", "integerQuot", "integerRem",
                "integerDiv", "integerMod", "integerNegate", "integerAbs", "integerFromWord#",
                "integerQuotRem#", "integerDivMod#"));
        Compiled c = compileDoc(docA, Map.of(docB.module(), docB));
        checkLoader(c, "33f pipeline module");
        Compiled cb = compileDoc(docB, Map.of(docA.module(), docA));
        checkLoader(cb, "33f integer stub module");
        if (System.getProperty("w33f.dump") != null) {
          Files.write(Path.of("/tmp/w33f-pipe",
              c.cg().className.replace('/', '_') + ".class"), c.bytes());
        }
        check("w33f: pipeline emits IntegerFastOps medium path",
            hasInvoke(c.bytes(), "ghcjvm/rts/IntegerFastOps", "evalBinaryOrNull")
                || hasInvoke(c.bytes(), "ghcjvm/rts/IntegerFastOps", "evalUnaryOrNull"),
            "no IntegerFastOps invoke");
        check("w33f: pipeline still emits boxIS for IS legs",
            hasInvoke(c.bytes(), "ghcjvm/rts/BigNatOps", "boxIS"), "no boxIS");

        Map<String, byte[]> files = new LinkedHashMap<>();
        files.putAll(filesOf(c.cg().className, c.bytes(), c.cg(), c.order()));
        files.putAll(filesOf(cb.cg().className, cb.bytes(), cb.cg(), cb.order()));

        BigInteger two64 = BigInteger.ONE.shiftLeft(64);
        BigInteger sv = two64.subtract(BigInteger.ONE);
        BigInteger tv = BigInteger.valueOf(-5);
        BigInteger r1 = sv.add(tv);
        BigInteger r2 = r1.subtract(sv);
        BigInteger r3 = r2.multiply(tv);
        BigInteger r4 = r3.negate();
        BigInteger r5 = r4.subtract(sv);
        BigInteger[] q7 = r5.divideAndRemainder(tv);
        BigInteger[] dm8 = floorDivMod(r5, tv);
        BigInteger r11 = dm8[0].negate();
        BigInteger r12 = r11.abs();
        BigInteger r13 = r12.add(sv);
        BigInteger r14 = r13.subtract(r1);

        Linker linker = new Linker(files);
        Info[] boot = linker.linkUnion("W33F", "mkS", 1, List.of(), List.of("lifted"), "W33F",
            "mkT", 1, List.of(), List.of("lifted"));
        Fiber fs = runWith(boot[0], List.of("lifted"), new long[0], new Object[0],
            Abi.DEFAULT_FUEL, 1 << 20);
        Fiber ft = runWith(boot[1], List.of("lifted"), new long[0], new Object[0],
            Abi.DEFAULT_FUEL, 1 << 20);
        check("w33f: mkS builds IP(2^64-1)", metruth(fs.r[0], sv), String.valueOf(fs.r[0]));
        check("w33f: mkT builds IS(-5)",
            ft.r[0] instanceof Con.W1 w && w.w0 == -5L, String.valueOf(ft.r[0]));

        Info[] trio = linker.linkUnion("W33F", "pipe", 2, List.of("lifted", "lifted"),
            List.of("lifted"), "W33F", "mkS", 1, List.of(), List.of("lifted"));
        Fiber fp = runWith(trio[0], List.of("lifted"), new long[0],
            new Object[] {fs.r[0], ft.r[0]}, Abi.DEFAULT_FUEL, 1 << 20);
        check("w33f: 14-call pipeline is exact", metruth(fp.r[0], r14),
            String.valueOf(fp.r[0]) + " want " + r14);
        check("w33f: pipeline leaves no depth", fp.directDepth == 0,
            "depth=" + fp.directDepth);

        Info[] pq = linker.linkUnion("W33F", "goQR", 2, List.of("lifted", "lifted"),
            List.of("lifted", "lifted"), "W33F", "mkIP8", 1, List.of(), List.of("lifted"));
        Fiber f8 = runWith(pq[1], List.of("lifted"), new long[0], new Object[0],
            Abi.DEFAULT_FUEL, 1 << 20);
        check("w33f: mkIP8 builds IP(2^63)", metruth(f8.r[0], BigInteger.ONE.shiftLeft(63)),
            String.valueOf(f8.r[0]));
        // NOTE: must reuse the same Linker: each linkUnion mints fresh Info
        // objects, and Integer boxes compare Info by identity.
        Info[] pmin = linker.linkUnion("W33F", "mkMin", 1, List.of("lifted"),
            List.of("lifted"), "W33F", "mkIP8", 1, List.of(), List.of("lifted"));
        Fiber fmin = runWith(pmin[0], List.of("lifted"), new long[0],
            new Object[] {f8.r[0]}, Abi.DEFAULT_FUEL, 1 << 20);
        Object fminVal = fmin.r[0];
        check("w33f: mkMin builds IS(minBound)",
            fminVal instanceof Con.W1 wm && wm.w0 == Long.MIN_VALUE,
            String.valueOf(fminVal));
        Fiber fsmall = runWith(pq[0], List.of("lifted", "lifted"), new long[0],
            new Object[] {ft.r[0], ft.r[0]}, Abi.DEFAULT_FUEL, 1 << 20);
        check("w33f: quotRem(-5,-5) sanity",
            toBig(fsmall.r[0]).equals(BigInteger.ONE)
                && toBig(fsmall.r[1]).equals(BigInteger.ZERO),
            fsmall.r[0] + "," + fsmall.r[1]);
        Fiber fpair = runWith(pq[0], List.of("lifted", "lifted"), new long[0],
            new Object[] {fmin.r[0], ft.r[0]}, Abi.DEFAULT_FUEL, 1 << 20);
        BigInteger[] wantQR = BigInteger.valueOf(Long.MIN_VALUE).divideAndRemainder(tv);
        check("w33f: quotRem(MIN,-5) truncates",
            toBig(fpair.r[0]).equals(wantQR[0]) && toBig(fpair.r[1]).equals(wantQR[1]),
            fpair.r[0] + "," + fpair.r[1]);
        Info[] pd = linker.linkUnion("W33F", "goDM", 2, List.of("lifted", "lifted"),
            List.of("lifted", "lifted"), "W33F", "mkS", 1, List.of(), List.of("lifted"));
        Fiber fdm = runWith(pd[0], List.of("lifted", "lifted"), new long[0],
            new Object[] {fs.r[0], ft.r[0]}, Abi.DEFAULT_FUEL, 1 << 20);
        BigInteger[] wantDM = floorDivMod(sv, tv);
        check("w33f: divMod(2^64-1,-5) floors",
            toBig(fdm.r[0]).equals(wantDM[0]) && toBig(fdm.r[1]).equals(wantDM[1]),
            fdm.r[0] + "," + fdm.r[1]);
      } catch (Throwable t) {
        check("w33f: integer call-site pipeline", false, String.valueOf(t));
      }
    });
  }

  /**
   * Pillar 1: laziness and divide-by-zero fall back to the imported function
   * exactly. An unevaluated-thunk argument and a zero divisor both decline
   * the medium path (module B sentinel 999 runs); a thunk whose body would
   * raise is never forced.
   */
  private static void integerLazyAndDivZero() {
    withBootstrapForce(() -> {
      try {
        Map<String, Constructor> ctorsA = integerCtors();
        Map<String, External> externals = new LinkedHashMap<>();
        externals.put(integerFun("integerAdd").key(), integerExternal("integerAdd", 2, LIFTED2));
        externals.put(integerFun("integerQuot").key(),
            integerExternal("integerQuot", 2, LIFTED2));

        Ident one = lid("w33f-l-one");
        Ident zero = lid("w33f-l-zero");
        Ident lazyT = lid("w33f-l-thunk");
        Ident raiseBox = lid("w33f-l-rb");
        Ident st = lid("w33f-l-s");
        Bind thunkBind = new Bind(localBinder(lazyT, LIFTED),
            new Closure("updatable", "none", List.of(), List.of(),
                new OpE(primop("raiseIO#"),
                    List.of(new VarArg(raiseBox), new VarArg(st)), LIFTED, null),
                LIFTED, false));
        // State token: raiseIO# takes void State#, so st carries no reps.
        Bind addLazy = fun(gid("u", "W33F", "addLazy"),
            List.of(localBinder(one, LIFTED), voidBinder(st), localBinder(raiseBox, LIFTED)),
            LIFTED,
            new LetE(false, false, List.of(thunkBind),
                new App(integerFun("integerAdd"),
                    List.of(new VarArg(lazyT), new VarArg(one)))));
        Bind quotZero = fun(gid("u", "W33F", "quotZero"),
            List.of(localBinder(one, LIFTED), localBinder(zero, LIFTED),
                localBinder(lid("w33f-l-s2"), LIFTED)),
            LIFTED,
            new App(integerFun("integerQuot"),
                List.of(new VarArg(one), new VarArg(zero))));

        Doc docA = docOf("W33F", List.of(new BindGroup(false, List.of(addLazy, quotZero))),
            ctorsA, externals);
        Doc docB = integerModuleB(integerCtors(), List.of("integerAdd", "integerQuot"));
        Compiled c = compileDoc(docA, Map.of(docB.module(), docB));
        checkLoader(c, "33f lazy/divzero module");
        Compiled cb = compileDoc(docB, Map.of(docA.module(), docA));
        checkLoader(cb, "33f lazy stub module");

        Map<String, byte[]> files = new LinkedHashMap<>();
        files.putAll(filesOf(c.cg().className, c.bytes(), c.cg(), c.order()));
        files.putAll(filesOf(cb.cg().className, cb.bytes(), cb.cg(), cb.order()));

        Linker linker = new Linker(files);
        Info[] trio = linker.linkUnion("W33F", "addLazy", 3,
            List.of("lifted", "lifted"), List.of("lifted"), "W33F", "quotZero", 3,
            List.of("lifted", "lifted", "lifted"), List.of("lifted"));
        Fiber fone = freshFiber();
        Info isInfo = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
        Con oneBox = BigNatOps.boxIS(fone, 1L, isInfo);
        Fiber fa = runWith(trio[0], List.of("lifted"), new long[0],
            new Object[] {oneBox, oneBox, oneBox}, Abi.DEFAULT_FUEL, 1 << 20);
        check("w33f: thunk argument is never forced (slow sentinel)",
            fa.r[0] instanceof Con.W1 w && w.w0 == 999L, String.valueOf(fa.r[0]));
        Con zeroBox = BigNatOps.boxIS(fone, 0L, isInfo);
        Fiber fq = runWith(trio[1], List.of("lifted"), new long[0],
            new Object[] {oneBox, zeroBox, oneBox}, Abi.DEFAULT_FUEL, 1 << 20);
        check("w33f: zero divisor falls back to slow sentinel",
            fq.r[0] instanceof Con.W1 w2 && w2.w0 == 999L, String.valueOf(fq.r[0]));
      } catch (Throwable t) {
        check("w33f: integer lazy and divzero", false, String.valueOf(t));
      }
    });
  }

  // ------------------------------------------------------------ Pillar 2 shared

  private static final String EXC_UNIT = "u";
  private static final String EXC_MOD = "W33FExc";

  private static Ident excId(String name) {
    return gid(EXC_UNIT, EXC_MOD, name);
  }

  private static Ident excLocal(String name) {
    return lid("w33f-x-" + name);
  }

  private static Ident excBoxCon() {
    return conIdent(EXC_UNIT, EXC_MOD, "LBox");
  }

  private static Ident excBoxTy() {
    return tyconId(EXC_UNIT, EXC_MOD, "LBoxT");
  }

  private static Ident excMkSoloCon() {
    return conIdent("ghc-internal", "GHC.Internal.Types", "MkSolo#");
  }

  private static ConE excBox(int value) {
    return new ConE(excBoxCon(), List.of(new LitArg(intLit(Integer.toString(value)))), List.of());
  }

  private static Map<String, Constructor> excCtors() {
    Map<String, Constructor> out = new LinkedHashMap<>();
    Constructor box = new Constructor(excBoxCon(), excBoxTy(), 1, 1, List.of(Rep.INT), null);
    out.put(box.id().key(), box);
    Constructor solo = new Constructor(excMkSoloCon(), excBoxTy(), 1, 1, List.of(Rep.LIFTED), "tuple");
    out.put(solo.id().key(), solo);
    return out;
  }

  private static Map<String, TyConEntry> excTycons(Map<String, Constructor> ctors) {
    Map<String, TyConEntry> out = new LinkedHashMap<>();
    out.put(excBoxTy().key(),
        new TyConEntry(excBoxTy(), List.of(excBoxCon()), List.of(1)));
    return out;
  }

  private record ExcProgram(Doc doc, Map<String, byte[]> files, String entryClass) {}

  private static ExcProgram compileExc(String tag, List<Bind> binds) throws Exception {
    Map<String, Constructor> ctors = excCtors();
    Doc doc = new Doc(EXC_UNIT, EXC_MOD, List.of(), new ArrayList<Item>(List.of(new BindGroup(false, binds))), ctors,
        excTycons(ctors), Map.of(),
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
    String json = Writer.write(doc);
    Path dir = Files.createTempDirectory("w33f-" + tag);
    Path path = dir.resolve(EXC_MOD + ".jstg.json");
    Files.writeString(path, json);
    Map<String, byte[]> files = Main.compile(List.of(path));
    return new ExcProgram(doc, files, null);
  }

  private static byte[] excClassBytes(ExcProgram prog) {
    byte[][] found = new byte[1][];
    String[] name = new String[1];
    for (Map.Entry<String, byte[]> e : prog.files().entrySet()) {
      if (e.getKey().endsWith(".class") && e.getKey().contains("W33FExc")) {
        if (found[0] == null || e.getValue().length > found[0].length) {
          found[0] = e.getValue();
          name[0] = e.getKey();
        }
      }
    }
    if (found[0] == null) {
      throw new IllegalStateException("no W33FExc class in " + prog.files().keySet());
    }
    String className = name[0].substring(0, name[0].length() - ".class".length());
    try {
      Loader.check(className, className, found[0]);
      check("w33f: " + "exc class passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w33f: " + "exc class passes Loader.check", false, String.valueOf(rej));
    }
    return found[0];
  }

  private static int countPapFlat(byte[] bytes) throws Exception {
    return countInvokes(bytes, "ghcjvm/rts/Pap", "of")
        - countInvokes(bytes, "ghcjvm/rts/Pap", "ofFunction");
  }

  private static int countPapShared(byte[] bytes) throws Exception {
    return countInvokes(bytes, "ghcjvm/rts/Pap", "unsafeSharingEnv")
        + countInvokes(bytes, "ghcjvm/rts/Pap", "seal");
  }

  private static Fiber runExcEntry(Linker linker, String name, int arity, List<String> argReps,
      List<String> resultReps, Object[] args) throws Exception {
    Info entry = linker.link(EXC_MOD, name, arity, argReps, resultReps);
    Fiber f = new Fiber(50_000, 1 << 18, true);
    f.pushInfo(Stop.frame(0, 1));
    for (int i = 0; i < args.length; i++) {
      f.r[i] = args[i];
    }
    f.next = entry;
    f.asyncHarness = new AsyncHarness();
    int st = pump(f);
    if (st != Abi.DONE) {
      throw new IllegalStateException(
          name + ": expected DONE, got " + st + " fault=" + f.faultMessage());
    }
    if (f.directDepth != 0) {
      throw new IllegalStateException(name + ": directDepth=" + f.directDepth);
    }
    if (f.mask != Abi.UNMASKED) {
      throw new IllegalStateException(name + ": mask=" + f.mask);
    }
    return f;
  }

  /**
   * Wave 33F Pillar 2: one bracket level.
   *
   * <pre>
   * lvlK = \sK -&gt; let mK = \saK -&gt; let uK = \sbK -&gt; case unmask# INNER sbK of LBox v -&gt; LBox v
   *                                   in let hK = \eK scK -&gt; HBODY
   *                                      in case catch# uK hK saK of LBox v -&gt; LBox v
   *                in case mask# mK sK of LBox v -&gt; LBox v
   * </pre>
   *
   * <p>{@code mK} and {@code uK} are single-use on-spine {@code [VOID]}
   * actions (heap {@code Pap} elided); {@code hK} is the materialized
   * {@code [REF, VOID]} handler.
   */
  private static Bind bracketLevel(int k, Ident innerAction, boolean raising) {
    Ident sK = excLocal("s" + k);
    Ident saK = excLocal("sa" + k);
    Ident sbK = excLocal("sb" + k);
    Ident eK = excLocal("e" + k);
    Ident scK = excLocal("sc" + k);
    Ident mK = excLocal("m" + k);
    Ident uK = excLocal("u" + k);
    Ident hK = excLocal("h" + k);
    Closure uCl = new Closure("reentrant", "none", List.of(), List.of(voidBinder(sbK)),
        boxCase(new OpE(primop("unmaskAsyncExceptions#"),
            List.of(new VarArg(innerAction), new VarArg(sbK)), LIFTED, null), "u" + k, k),
        LIFTED, false);
    Expr handlerBody = raising ? incrReraise(eK, scK, k) : excBox(-1);
    Closure hCl = new Closure("reentrant", "none", List.of(),
        List.of(localBinder(eK, LIFTED), voidBinder(scK)), handlerBody, LIFTED, false);
    Expr catches = boxCase(new OpE(primop("catch#"),
        List.of(new VarArg(uK), new VarArg(hK), new VarArg(saK)), LIFTED, null), "c" + k, k);
    Expr mBody = new LetE(false, false, List.of(new Bind(localBinder(uK, LIFTED), uCl)),
        new LetE(false, false, List.of(new Bind(localBinder(hK, LIFTED), hCl)), catches));
    Closure mCl =
        new Closure("reentrant", "none", List.of(), List.of(voidBinder(saK)), mBody, LIFTED,
            false);
    Expr lvlBody = new LetE(false, false, List.of(new Bind(localBinder(mK, LIFTED), mCl)),
        boxCase(new OpE(primop("maskAsyncExceptions#"),
            List.of(new VarArg(mK), new VarArg(sK)), LIFTED, null), "m" + k, k));
    return fun(excId("lvl" + k), List.of(voidBinder(sK)), LIFTED, lvlBody);
  }

  /**
   * Wave 33F Pillar 2: scrutinize a single-{@code LBox} primop result and
   * rebox the payload, preserving the exact value. Mirrors the Wave30G
   * {@code mask#}/{@code catch#} case template ({@code alg} case on the box
   * constructor with a single unboxed-{@code INT} field).
   */
  private static Expr boxCase(Expr scrut, String tag, int ord) {
    Ident ds = excLocal(tag + "Ds" + ord);
    Ident v = excLocal(tag + "V" + ord);
    return new CaseE(scrut, localBinder(ds, LIFTED),
        new AltType("alg", 0, excBoxTy(), null),
        List.of(new Alt("data", excBoxCon(), null, List.of(localBinder(v, INT)),
            new ConE(excBoxCon(), List.of(new VarArg(v)), List.of()))));
  }

  /** Handler body that re-raises the boxed payload incremented by one. */
  private static Expr incrReraise(Ident eK, Ident scK, int ord) {
    Ident vK = excLocal("v" + ord);
    Ident wK = excLocal("w" + ord);
    Ident bwK = excLocal("bw" + ord);
    Expr raise = new LetE(false, false,
        List.of(new Bind(localBinder(bwK, LIFTED),
            new ConRhs("none", excBoxCon(), List.of(new VarArg(wK)), List.of()))),
        new OpE(primop("raiseIO#"), List.of(new VarArg(bwK), new VarArg(scK)), LIFTED, null));
    Expr add = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(vK), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        localBinder(wK, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), raise)));
    return new CaseE(new App(eK, List.of()), localBinder(excLocal("scr" + ord), LIFTED),
        new AltType("alg", 0, excBoxTy(), null),
        List.of(new Alt("data", excBoxCon(), null, List.of(localBinder(vK, INT)), add)));
  }

  private static List<Bind> bracketBinds(int levels, boolean raising, Ident termAction) {
    List<Bind> binds = new ArrayList<>();
    for (int k = levels - 1; k >= 0; k--) {
      Ident inner = k == levels - 1 ? termAction : excId("lvl" + (k + 1));
      binds.add(bracketLevel(k, inner, raising));
    }
    return binds;
  }

  private static Bind terminalBox(String name, int value) {
    Ident s = excLocal(name + "S");
    return fun(excId(name), List.of(voidBinder(s)), LIFTED, excBox(value));
  }

  private static Bind terminalRaise(String name, int value) {
    Ident s = excLocal(name + "S");
    Ident b = excLocal(name + "B");
    return fun(excId(name), List.of(voidBinder(s)), LIFTED,
        new LetE(false, false,
            List.of(new Bind(localBinder(b, LIFTED),
                new ConRhs("none", excBoxCon(), List.of(new LitArg(intLit(Integer.toString(value)))),
                    List.of()))),
            new OpE(primop("raiseIO#"), List.of(new VarArg(b), new VarArg(s)), LIFTED, null)));
  }

  /**
   * Pillar 2: a 3-level {@code bracket_} nest with local {@code [VOID]}
   * mask/unmask actions and {@code [REF, VOID]} handlers. The enclosing
   * methods must allocate exactly one heap {@code Pap} per level (the
   * handler) and invoke {@code b<N>$direct} workers; normal return and
   * synchronous unwinding (with per-level increments) are exact with clean
   * depth and mask.
   */
  private static void directCatchMaskEmission() {
    try {
      // Normal-return nest.
      List<Bind> bindsN = new ArrayList<>(bracketBinds(3, false, excId("termN")));
      bindsN.add(terminalBox("termN", 7));
      Ident runNS = excLocal("runNS");
      bindsN.add(fun(excId("runN"), List.of(voidBinder(runNS)), LIFTED,
          new App(excId("lvl0"), List.of(new VarArg(runNS)))));
      ExcProgram progN = compileExc("emitN", bindsN);
      byte[] classN = excClassBytes(progN);
      check("w33f: normal nest emits direct calls",
          countDirectInvokes(classN) >= 9, "direct=" + countDirectInvokes(classN));
      // Three hot handler Pap.of0 plus six cold-arm Pap.of0 (one per elided
      // mask/catch action, only built when the direct grant is declined).
      check("w33f: normal nest Pap count matches 3 hot + 6 cold",
          countPapFlat(classN) == 9, "flat Pap count=" + countPapFlat(classN));
      check("w33f: normal nest uses no shared Pap envs", countPapShared(classN) == 0,
          "shared=" + countPapShared(classN));
      check("w33f: normal nest direct hot path is Pap-free",
          countPapFreeDirectWindows(classN) >= 9,
          "windows=" + countPapFreeDirectWindows(classN));
      Linker linkerN = new Linker(progN.files());
      Fiber fN = runExcEntry(linkerN, "runN", 1, List.of(), List.of("lifted"), new Object[0]);
      check("w33f: 3-level normal return is exact",
          fN.r[0] instanceof Con.W1 w && w.w0 == 7L, String.valueOf(fN.r[0]));

      // Raising nest: terminal raises 100, each handler adds one, the outer
      // boundary handler returns the final box.
      List<Bind> bindsR = new ArrayList<>(bracketBinds(3, true, excId("raiseN")));
      bindsR.add(terminalRaise("raiseN", 100));
      Ident topE = excLocal("topE");
      Ident topS = excLocal("topS");
      bindsR.add(fun(excId("topH"), List.of(localBinder(topE, LIFTED), voidBinder(topS)), LIFTED,
          new App(topE, List.of())));
      Ident runRS = excLocal("runRS");
      bindsR.add(fun(excId("runR"), List.of(voidBinder(runRS)), LIFTED,
          new OpE(primop("catch#"), List.of(new VarArg(excId("lvl0")), new VarArg(excId("topH")),
              new VarArg(runRS)), LIFTED, null)));
      ExcProgram progR = compileExc("emitR", bindsR);
      byte[] classR = excClassBytes(progR);
      check("w33f: raising nest emits direct calls",
          countDirectInvokes(classR) >= 9, "direct=" + countDirectInvokes(classR));
      check("w33f: raising nest Pap count matches 3 hot + 6 cold",
          countPapFlat(classR) == 9, "flat Pap count=" + countPapFlat(classR));
      check("w33f: raising nest uses no shared Pap envs", countPapShared(classR) == 0,
          "shared=" + countPapShared(classR));
      check("w33f: raising nest direct hot path is Pap-free",
          countPapFreeDirectWindows(classR) >= 9,
          "windows=" + countPapFreeDirectWindows(classR));
      Linker linkerR = new Linker(progR.files());
      Fiber fR = runExcEntry(linkerR, "runR", 1, List.of(), List.of("lifted"), new Object[0]);
      check("w33f: 3-level sync unwind increments to 103",
          fR.r[0] instanceof Con.W1 w2 && w2.w0 == 103L, String.valueOf(fR.r[0]));
    } catch (Throwable t) {
      check("w33f: direct catch/mask emission", false, String.valueOf(t));
    }
  }

  /**
   * Pillar 2: {@code MAX_DIRECT_DEPTH} fallback. Thirty nested single-use
   * {@code mask#} actions in one method force the direct-depth budget (24)
   * to decline: the cold arm lazily materializes each {@code Pap} and
   * applies it, with exact results and zero depth on exit. A 64-deep
   * bracket nest exercises the same path across methods, for normal return
   * and synchronous unwinding.
   */
  private static void directCatchDeepFallback() {
    try {
      // Thirty nested masks in a single method: each action elides its Pap.
      // Each use site threads the state formal of the action whose body
      // holds it (its own formal for the outermost site), so no closure
      // captures a void token across a worker boundary.
      Ident deepS = excLocal("deepS");
      Expr deep = excBox(30);
      for (int k = 29; k >= 0; k--) {
        Ident aK = excLocal("da" + k);
        Ident sK = excLocal("ds" + k);
        Ident useS = k == 0 ? deepS : excLocal("ds" + (k - 1));
        Closure aCl = new Closure("reentrant", "none", List.of(),
            List.of(voidBinder(sK)), deep, LIFTED, false);
        Expr use = boxCase(
            new OpE(primop("maskAsyncExceptions#"),
                List.of(new VarArg(aK), new VarArg(useS)), LIFTED, null),
            "d" + k, k);
        deep = new LetE(false, false, List.of(new Bind(localBinder(aK, LIFTED), aCl)), use);
      }
      List<Bind> binds30 = List.of(
          fun(excId("deep30"), List.of(voidBinder(deepS)), LIFTED, deep));
      ExcProgram prog30 = compileExc("deep30", binds30);
      byte[] class30 = excClassBytes(prog30);
      check("w33f: 30-deep nest emits direct calls",
          countDirectInvokes(class30) >= 30, "direct=" + countDirectInvokes(class30));
      // Thirty cold-arm Pap.of0, one per elided action; the hot path holds
      // no Pap construction at all (verified by the window scan below).
      check("w33f: 30-deep nest Pap count matches 30 cold",
          countPapFlat(class30) == 30, "flat Pap count=" + countPapFlat(class30));
      check("w33f: 30-deep nest uses no shared Pap envs",
          countPapShared(class30) == 0, "shared=" + countPapShared(class30));
      check("w33f: 30-deep direct hot path is Pap-free",
          countPapFreeDirectWindows(class30) >= 30,
          "windows=" + countPapFreeDirectWindows(class30));
      Linker linker30 = new Linker(prog30.files());
      Fiber f30 =
          runExcEntry(linker30, "deep30", 1, List.of(), List.of("lifted"), new Object[0]);
      check("w33f: 30-deep fallback returns exact",
          f30.r[0] instanceof Con.W1 w && w.w0 == 30L, String.valueOf(f30.r[0]));

      // Sixty-four-deep bracket nests across methods.
      List<Bind> binds64N = new ArrayList<>(bracketBinds(64, false, excId("term64")));
      binds64N.add(terminalBox("term64", 7));
      Ident run64S = excLocal("run64S");
      binds64N.add(fun(excId("run64"), List.of(voidBinder(run64S)), LIFTED,
          new App(excId("lvl0"), List.of(new VarArg(run64S)))));
      ExcProgram prog64N = compileExc("deep64N", binds64N);
      byte[] class64N = excClassBytes(prog64N);
      check("w33f: 64-deep nest emits direct calls",
          countDirectInvokes(class64N) >= 192, "direct=" + countDirectInvokes(class64N));
      check("w33f: 64-deep nest Pap count matches 64 hot + 128 cold",
          countPapFlat(class64N) == 192, "flat Pap count=" + countPapFlat(class64N));
      check("w33f: 64-deep direct hot path is Pap-free",
          countPapFreeDirectWindows(class64N) >= 192,
          "windows=" + countPapFreeDirectWindows(class64N));
      Linker linker64N = new Linker(prog64N.files());
      Fiber f64N =
          runExcEntry(linker64N, "run64", 1, List.of(), List.of("lifted"), new Object[0]);
      check("w33f: 64-deep normal return is exact",
          f64N.r[0] instanceof Con.W1 w64 && w64.w0 == 7L, String.valueOf(f64N.r[0]));

      List<Bind> binds64R = new ArrayList<>(bracketBinds(64, true, excId("raise64")));
      binds64R.add(terminalRaise("raise64", 100));
      Ident top64E = excLocal("top64E");
      Ident top64S = excLocal("top64S");
      binds64R.add(fun(excId("topH64"),
          List.of(localBinder(top64E, LIFTED), voidBinder(top64S)), LIFTED,
          new App(top64E, List.of())));
      Ident run64RS = excLocal("run64RS");
      binds64R.add(fun(excId("run64R"), List.of(voidBinder(run64RS)), LIFTED,
          new OpE(primop("catch#"), List.of(new VarArg(excId("lvl0")),
              new VarArg(excId("topH64")), new VarArg(run64RS)), LIFTED, null)));
      ExcProgram prog64R = compileExc("deep64R", binds64R);
      byte[] class64R = excClassBytes(prog64R);
      check("w33f: 64-deep nest emits direct calls",
          countDirectInvokes(class64R) >= 192, "direct=" + countDirectInvokes(class64R));
      check("w33f: 64-deep nest Pap count matches 64 hot + 128 cold",
          countPapFlat(class64R) == 192, "flat Pap count=" + countPapFlat(class64R));
      check("w33f: 64-deep direct hot path is Pap-free",
          countPapFreeDirectWindows(class64R) >= 192,
          "windows=" + countPapFreeDirectWindows(class64R));
      Linker linker64R = new Linker(prog64R.files());
      Fiber f64R =
          runExcEntry(linker64R, "run64R", 1, List.of(), List.of("lifted"), new Object[0]);
      check("w33f: 64-deep sync unwind increments to 164",
          f64R.r[0] instanceof Con.W1 w164 && w164.w0 == 164L, String.valueOf(f64R.r[0]));
    } catch (Throwable t) {
      check("w33f: direct catch deep fallback", false, String.valueOf(t));
    }
  }

  /**
   * Pillar 2: blocking inside {@code catch#}. A single-use {@code [VOID]}
   * take-action capturing the {@code MVar} blocks with {@code Abi.BLOCK};
   * the direct grant is not released on the block path (the park zeroes the
   * depth), the pushed {@code CatchFrame} still holds the materialized
   * handler {@code Pap}, and an async {@code throwTo} delivered while
   * blocked unwinds to that handler.
   */
  private static void directCatchBlockThrowTo() {
    try {
      Ident mv = excLocal("mv");
      Ident s = excLocal("takeS");
      Ident sa = excLocal("takeSa");
      Ident sc = excLocal("takeSc");
      Ident ex = excLocal("takeE");
      Ident tk = excLocal("takeA");
      Ident hk = excLocal("takeH");
      Ident v = excLocal("takeV");
      Ident ds = excLocal("takeDs");
      // takeAct = \sa -> case takeMVar# mv sa of ds { MkSolo# v -> LBox(-1) }.
      // The take never succeeds here; the body only satisfies the case shape
      // (real BcTake fixture shape: LIFTED scrutinee, multi alt on MkSolo#).
      Expr takeBody = new CaseE(
          new OpE(primop("takeMVar#"), List.of(new VarArg(mv), new VarArg(sa)),
              List.of(Rep.LIFTED), null),
          localBinder(ds, LIFTED), new AltType("multi", 1, null, null),
          List.of(new Alt("data", excMkSoloCon(), null, List.of(localBinder(v, LIFTED)),
              excBox(-1))));
      Closure takeCl = new Closure("reentrant", "none", List.of(mv),
          List.of(voidBinder(sa)), takeBody, LIFTED, false);
      // handler = \e sc -> e (returns the delivered exception).
      Closure hCl = new Closure("reentrant", "none", List.of(),
          List.of(localBinder(ex, LIFTED), voidBinder(sc)), new App(ex, List.of()), LIFTED,
          false);
      Expr entryBody = new LetE(false, false, List.of(new Bind(localBinder(tk, LIFTED), takeCl)),
          new LetE(false, false, List.of(new Bind(localBinder(hk, LIFTED), hCl)),
              boxCase(new OpE(primop("catch#"),
                  List.of(new VarArg(tk), new VarArg(hk), new VarArg(s)), LIFTED, null),
                  "takeC", 0)));
      List<Bind> binds = List.of(fun(excId("takeEntry"),
          List.of(localBinder(mv, List.of(Rep.UNLIFTED)), voidBinder(s)), LIFTED, entryBody));
      ExcProgram prog = compileExc("block", binds);
      byte[] classBytes = excClassBytes(prog);
      check("w33f: blocking action uses a direct call",
          countDirectInvokes(classBytes) >= 2, "no $direct invokes");
      // One hot handler Pap.of0 plus one cold-arm Pap.ofR1 for the elided
      // take action (only built when the direct grant is declined).
      check("w33f: blocking nest Pap count matches 1 hot + 1 cold",
          countPapFlat(classBytes) == 2, "flat Pap count=" + countPapFlat(classBytes));
      check("w33f: blocking nest direct hot path is Pap-free",
          countPapFreeDirectWindows(classBytes) >= 2,
          "windows=" + countPapFreeDirectWindows(classBytes));

      Linker linker = new Linker(prog.files());
      Info entry = linker.link(EXC_MOD, "takeEntry", 2, List.of("unlifted"), List.of("lifted"));
      MVar cell = new MVar();
      Fiber f = new Fiber(50_000, 1 << 18, true);
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = cell;
      f.next = entry;
      f.asyncHarness = new AsyncHarness();
      int blocked = pump(f);
      check("w33f: takeMVar# inside catch# blocks",
          blocked == Abi.BLOCK && f.blockedOn == cell,
          "status=" + blocked + " blockedOn=" + f.blockedOn);
      check("w33f: park leaves direct depth clean", f.directDepth == 0,
          "depth=" + f.directDepth);
      check("w33f: mask restored while blocked", f.mask == Abi.UNMASKED, "mask=" + f.mask);

      // Deliver an async exception while blocked; it must unwind to the
      // materialized handler, which returns the payload.
      Fiber fw = freshFiber();
      Con payload = BigNatOps.boxIS(fw, 555L,
          Info.constructor("IS", 1, new byte[] {Abi.REP_INT}));
      f.asyncHarness.throwTo(f, new HsException(HsException.USER, payload), "w33f-block");
      int raised = f.asyncHarness.tryDeliver(f, "w33f-block");
      check("w33f: throwTo interrupts the blocked take", raised == Abi.RAISE,
          "tryDeliver=" + raised);
      int done = pump(f);
      check("w33f: handler runs to DONE", done == Abi.DONE && f.faultMessage() == null,
          "status=" + done + " fault=" + f.faultMessage());
      check("w33f: handler returns the thrown payload",
          f.r[0] instanceof Con.W1 w && w.w0 == 555L, String.valueOf(f.r[0]));
      check("w33f: depth and mask clean after unwind",
          f.directDepth == 0 && f.mask == Abi.UNMASKED,
          "depth=" + f.directDepth + " mask=" + f.mask);
    } catch (Throwable t) {
      check("w33f: direct catch block throwTo", false, String.valueOf(t));
    }
  }
}