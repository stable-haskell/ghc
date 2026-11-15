// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Constructor;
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
import ghcjvm.rts.AsyncHarness;
import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.TableSwitchInstruction;
import java.lang.classfile.instruction.LookupSwitchInstruction;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Random;

/**
 * Wave 26B check ({@code TODO.md} Wave 26B): allocation-free 1-2 limb
 * {@code BigNat} {@code div}/{@code mod}/{@code quot}/{@code rem} plus
 * mega-switch cold-arm outlining plus {@code run_nofib.py} warmup forks.
 *
 * <p>Leg 1 (BigNat scalar division): exhaustive edge plus randomized
 * {@link BigInteger} differential equivalence across 1x1, 2x1, and 2x2
 * limb shapes for {@code integerQuot}/{@code Rem}/{@code Div}/{@code Mod}/
 * {@code QuotRem}/{@code DivMod}, {@code naturalQuot}/{@code Rem}/
 * {@code QuotRem}, and {@code bigNatQuot}/{@code Rem}/{@code QuotRem}
 * (including the {@code 2^63} {@code IS}/{@code IP} boundary, negative
 * floor {@code div}/{@code mod} vs truncating {@code quot}/{@code rem},
 * and zero-divisor refusal with registers untouched).
 *
 * <p>Leg 2 (method splitting): a multi-arm ADT case and a literal
 * mega-{@code case} compile with cold-arm outlining (helpers on the same
 * {@code Code} class, compact entry dispatch, {@link Loader} clean) and
 * answer exactly under normal execution, low-fuel suspend/resume, and
 * async-unwind {@code throwTo} delivery, identically with outlining on
 * and off.
 *
 * <p>Leg 3 (harness): covered by {@code tests/bench/test_nofib_warmup.py}
 * ({@code --warmup-forks} argument/summary behavior and {@code --speed
 * norm} metadata); this check pins the compiler and RTS legs in-process.
 */
public final class Wave26BBigNatDivAndMethodSplitCheck {
  private Wave26BBigNatDivAndMethodSplitCheck() {}

  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok) {
    if (!ok) {
      FAILURES.add(name);
      System.out.println("FAIL " + name);
    } else {
      checks++;
    }
  }

  private static void check(String name, boolean ok, String detail) {
    if (!ok) {
      FAILURES.add(name + " :: " + detail);
      System.out.println("FAIL " + name + " :: " + detail);
    } else {
      checks++;
    }
  }

  // ------------------------------------------------------------ JSTG builders

  private static Ident gid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "M");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", "M", "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Ident conIdent(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "M");
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "u");
    return new Ident(Json.render(m), "constructor", "u", "M", "d", name, null, -1);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Doc docOf(String module, List<Bind> binds, boolean rec,
      Map<String, Constructor> ctors) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(rec, binds)), ctors,
        Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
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

  private static boolean loaderClean(String className, byte[] bytes) {
    try {
      Loader.check(className, className, bytes);
      return true;
    } catch (Loader.Rejected rej) {
      System.out.println("FAIL loader: " + rej);
      return false;
    }
  }

  private static Info linkEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  /** Code length of every method whose name starts with {@code prefix}. */
  private static Map<String, Integer> methodBytes(byte[] classBytes, String prefix) {
    Map<String, Integer> out = new LinkedHashMap<>();
    ClassModel cm = ClassFile.of().parse(classBytes);
    for (MethodModel m : cm.methods()) {
      String name = m.methodName().stringValue();
      if (!name.startsWith(prefix)) {
        continue;
      }
      if (m.code().isPresent() && m.code().get() instanceof CodeAttribute attr) {
        out.put(name, attr.codeLength());
      }
    }
    return out;
  }

  /** Largest switch case count in the method ({@code -1} when switch-free). */
  private static int maxSwitchCases(byte[] classBytes, String method) {
    ClassModel cm = ClassFile.of().parse(classBytes);
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(method)) {
        continue;
      }
      if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
        return -1;
      }
      int best = -1;
      for (CodeElement el : attr.elementList()) {
        if (el instanceof TableSwitchInstruction t) {
          best = Math.max(best, t.cases().size());
        } else if (el instanceof LookupSwitchInstruction l) {
          best = Math.max(best, l.cases().size());
        }
      }
      return best;
    }
    return -1;
  }

  /** Entry dispatch method: the {@code b<N>} method with the widest switch. */
  private static String dispatchMethod(byte[] classBytes) {
    String best = null;
    int bestCases = -1;
    for (String name : methodBytes(classBytes, "b").keySet()) {
      int cases = maxSwitchCases(classBytes, name);
      if (cases > bestCases) {
        bestCases = cases;
        best = name;
      }
    }
    return best;
  }

  // ------------------------------------------------- leg 1: RTS scaffolding

  private static final Info INFO_IS =
      Info.constructor("IS", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
  private static final Info INFO_IP =
      Info.constructor("IP", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
  private static final Info INFO_IN =
      Info.constructor("IN", 3, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
  private static final Info INFO_NS =
      Info.constructor("NS", 1, new byte[] {Abi.REP_WORD}, new String[] {"word"});
  private static final Info INFO_NB =
      Info.constructor("NB", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});

  private static final Object SENTINEL_R = new Object();
  private static final long SENTINEL_W = 0x123456789abcdef0L;

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static void armSentinels(Fiber f) {
    f.r[0] = SENTINEL_R;
    f.r[1] = SENTINEL_R;
    f.w[0] = SENTINEL_W;
  }

  private static boolean sentinelsIntact(Fiber f) {
    return f.r[0] == SENTINEL_R && f.r[1] == SENTINEL_R && f.w[0] == SENTINEL_W;
  }

  /** Canonical {@code Integer} {@link Con} for a value (any magnitude). */
  private static Con conInteger(BigInteger v) {
    if (v.bitLength() <= 63) {
      return new Con.W1(INFO_IS, v.longValue());
    }
    ByteArray mag = BigNatOps.fromBigInteger(v.signum() >= 0 ? v : v.negate());
    return new Con.R1(v.signum() >= 0 ? INFO_IP : INFO_IN, mag);
  }

  /** Canonical {@code Natural} {@link Con} for a non-negative value. */
  private static Con conNatural(BigInteger v) {
    if (v.signum() < 0) {
      throw new IllegalArgumentException("negative natural");
    }
    if (v.bitLength() <= 64) {
      return new Con.W1(INFO_NS, v.longValue());
    }
    return new Con.R1(INFO_NB, BigNatOps.fromBigInteger(v));
  }

  private static BigInteger intValue(Con c) {
    if (c instanceof Con.W1 w) {
      return BigInteger.valueOf(w.w0);
    }
    ByteArray ba = (ByteArray) ((Con.R1) c).r0;
    BigInteger mag = BigNatOps.toBigInteger(ba);
    return c.info.tag == 2 ? mag : mag.negate();
  }

  private static BigInteger natValue(Con c) {
    if (c instanceof Con.W1 w) {
      return new BigInteger(Long.toUnsignedString(w.w0));
    }
    return BigNatOps.toBigInteger((ByteArray) ((Con.R1) c).r0);
  }

  /** 0 = IS/NS box, 1 = single-limb heap, 2 = two-limb heap. */
  private static int shapeClass(BigInteger v, boolean natural) {
    if (natural) {
      if (v.bitLength() <= 64) {
        return 0;
      }
      // Canonical NB is always at least two limbs: a single live limb
      // belongs in NS (see BigNatOps.isCanonicalNat), and 64-bit limbs
      // need two of them past 64 bits. The div leg caps at 128 bits, so
      // every heap natural here is exactly shape 2.
      return 2;
    }
    if (v.bitLength() <= 63) {
      return 0;
    }
    int magBits = v.signum() >= 0 ? v.bitLength()
        : v.negate().bitLength();
    return magBits <= 64 ? 1 : 2;
  }

  private static int conShape(Con c) {
    if (c instanceof Con.W1) {
      return 0;
    }
    ByteArray ba = (ByteArray) ((Con.R1) c).r0;
    return (ba.length() >>> 3) <= 1 ? 1 : 2;
  }

  private static BigInteger[] floorPair(BigInteger a, BigInteger b) {
    BigInteger q = a.divide(b);
    BigInteger r = a.remainder(b);
    if (r.signum() != 0 && (r.signum() < 0) != (b.signum() < 0)) {
      q = q.subtract(BigInteger.ONE);
      r = r.add(b);
    }
    return new BigInteger[] {q, r};
  }

  // ------------------------------------------------- leg 1: differential

  private static final BigInteger TWO_POW_63 = BigInteger.ONE.shiftLeft(63);
  private static final BigInteger TWO_POW_64 = BigInteger.ONE.shiftLeft(64);
  private static final BigInteger TWO_POW_128 = BigInteger.ONE.shiftLeft(128);

  private static List<BigInteger> edgeMagnitudes() {
    return List.of(
        BigInteger.ZERO, BigInteger.ONE, BigInteger.TWO,
        BigInteger.valueOf(3), BigInteger.valueOf(7),
        BigInteger.valueOf(0x7fffffffL), BigInteger.valueOf(0x80000000L),
        BigInteger.valueOf(0xffffffffL), BigInteger.valueOf(0x100000000L),
        TWO_POW_63.subtract(BigInteger.ONE), TWO_POW_63, TWO_POW_63.add(BigInteger.ONE),
        TWO_POW_64.subtract(BigInteger.ONE), TWO_POW_64, TWO_POW_64.add(BigInteger.ONE),
        TWO_POW_64.shiftLeft(1).add(BigInteger.valueOf(5)),
        BigInteger.ONE.shiftLeft(100).add(BigInteger.valueOf(0x12345)),
        BigInteger.ONE.shiftLeft(127).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(127), TWO_POW_128.subtract(BigInteger.ONE));
  }

  private static int expectedLimbs(BigInteger v) {
    if (v.signum() == 0) {
      return 0;
    }
    return (v.bitLength() + 63) / 64;
  }

  private static void checkIntegerPair(Fiber f, BigInteger a, BigInteger b, String tag) {
    boolean zero = b.signum() == 0;
    Con ca = conInteger(a);
    Con cb = conInteger(b);
    if (zero) {
      armSentinels(f);
      check("w26b.div.zero.quot." + tag, !BigNatOps.integerQuot(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
      check("w26b.div.zero.quot.reg." + tag, sentinelsIntact(f));
      armSentinels(f);
      check("w26b.div.zero.rem." + tag, !BigNatOps.integerRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
      check("w26b.div.zero.rem.reg." + tag, sentinelsIntact(f));
      armSentinels(f);
      check("w26b.div.zero.div." + tag, !BigNatOps.integerDiv(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
      check("w26b.div.zero.div.reg." + tag, sentinelsIntact(f));
      armSentinels(f);
      check("w26b.div.zero.mod." + tag, !BigNatOps.integerMod(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
      check("w26b.div.zero.mod.reg." + tag, sentinelsIntact(f));
      armSentinels(f);
      check("w26b.div.zero.quotrem." + tag,
          !BigNatOps.integerQuotRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
      check("w26b.div.zero.quotrem.reg." + tag, sentinelsIntact(f));
      armSentinels(f);
      check("w26b.div.zero.divmod." + tag,
          !BigNatOps.integerDivMod(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
      check("w26b.div.zero.divmod.reg." + tag, sentinelsIntact(f));
      return;
    }
    BigInteger tq = a.divide(b);
    BigInteger tr = a.remainder(b);
    BigInteger[] fl = floorPair(a, b);
    armSentinels(f);
    check("w26b.div.quot." + tag, BigNatOps.integerQuot(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    check("w26b.div.quot.v." + tag, intValue((Con) f.r[0]).equals(tq));
    check("w26b.div.quot.shape." + tag, conShape((Con) f.r[0]) == shapeClass(tq, false));
    armSentinels(f);
    check("w26b.div.rem." + tag, BigNatOps.integerRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    check("w26b.div.rem.v." + tag, intValue((Con) f.r[0]).equals(tr));
    check("w26b.div.rem.shape." + tag, conShape((Con) f.r[0]) == shapeClass(tr, false));
    armSentinels(f);
    check("w26b.div.div." + tag, BigNatOps.integerDiv(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    check("w26b.div.div.v." + tag, intValue((Con) f.r[0]).equals(fl[0]));
    check("w26b.div.div.shape." + tag, conShape((Con) f.r[0]) == shapeClass(fl[0], false));
    armSentinels(f);
    check("w26b.div.mod." + tag, BigNatOps.integerMod(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    check("w26b.div.mod.v." + tag, intValue((Con) f.r[0]).equals(fl[1]));
    check("w26b.div.mod.shape." + tag, conShape((Con) f.r[0]) == shapeClass(fl[1], false));
    armSentinels(f);
    check("w26b.div.quotrem." + tag,
        BigNatOps.integerQuotRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    check("w26b.div.quotrem.v." + tag,
        intValue((Con) f.r[0]).equals(tq) && intValue((Con) f.r[1]).equals(tr));
    armSentinels(f);
    check("w26b.div.divmod." + tag,
        BigNatOps.integerDivMod(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    check("w26b.div.divmod.v." + tag,
        intValue((Con) f.r[0]).equals(fl[0]) && intValue((Con) f.r[1]).equals(fl[1]));
  }

  private static void checkNaturalPair(Fiber f, BigInteger a, BigInteger b, String tag) {
    Con ca = conNatural(a);
    Con cb = conNatural(b);
    if (b.signum() == 0) {
      armSentinels(f);
      check("w26b.div.nat.zero." + tag, !BigNatOps.naturalQuot(f, ca, cb, INFO_NS, INFO_NB));
      check("w26b.div.nat.zero.reg." + tag, sentinelsIntact(f));
      armSentinels(f);
      check("w26b.div.nat.zero.rem." + tag, !BigNatOps.naturalRem(f, ca, cb, INFO_NS, INFO_NB));
      check("w26b.div.nat.zero.rem.reg." + tag, sentinelsIntact(f));
      armSentinels(f);
      check("w26b.div.nat.zero.qr." + tag, !BigNatOps.naturalQuotRem(f, ca, cb, INFO_NS, INFO_NB));
      check("w26b.div.nat.zero.qr.reg." + tag, sentinelsIntact(f));
      return;
    }
    BigInteger q = a.divide(b);
    BigInteger r = a.remainder(b);
    armSentinels(f);
    check("w26b.div.nat.quot." + tag, BigNatOps.naturalQuot(f, ca, cb, INFO_NS, INFO_NB));
    check("w26b.div.nat.quot.v." + tag, natValue((Con) f.r[0]).equals(q));
    check("w26b.div.nat.quot.shape." + tag, conShape((Con) f.r[0]) == shapeClass(q, true));
    armSentinels(f);
    check("w26b.div.nat.rem." + tag, BigNatOps.naturalRem(f, ca, cb, INFO_NS, INFO_NB));
    check("w26b.div.nat.rem.v." + tag, natValue((Con) f.r[0]).equals(r));
    check("w26b.div.nat.rem.shape." + tag, conShape((Con) f.r[0]) == shapeClass(r, true));
    armSentinels(f);
    check("w26b.div.nat.quotrem." + tag, BigNatOps.naturalQuotRem(f, ca, cb, INFO_NS, INFO_NB));
    check("w26b.div.nat.quotrem.v." + tag,
        natValue((Con) f.r[0]).equals(q) && natValue((Con) f.r[1]).equals(r));
  }

  private static void checkBigNatPair(Fiber f, ByteArray av, ByteArray bv, String tag) {
    BigInteger a = BigNatOps.toBigInteger(av);
    BigInteger b = BigNatOps.toBigInteger(bv);
    boolean zero = b.signum() == 0;
    if (zero) {
      armSentinels(f);
      check("w26b.div.bn.zero.q." + tag, !BigNatOps.bigNatQuot(f, av, bv));
      check("w26b.div.bn.zero.q.reg." + tag, sentinelsIntact(f));
      armSentinels(f);
      check("w26b.div.bn.zero.r." + tag, !BigNatOps.bigNatRem(f, av, bv));
      check("w26b.div.bn.zero.r.reg." + tag, sentinelsIntact(f));
      armSentinels(f);
      check("w26b.div.bn.zero.qr." + tag, !BigNatOps.bigNatQuotRem(f, av, bv));
      check("w26b.div.bn.zero.qr.reg." + tag, sentinelsIntact(f));
      return;
    }
    BigInteger q = a.divide(b);
    BigInteger r = a.remainder(b);
    armSentinels(f);
    check("w26b.div.bn.quot." + tag, BigNatOps.bigNatQuot(f, av, bv));
    check("w26b.div.bn.quot.v." + tag, BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(q));
    check("w26b.div.bn.quot.limbs." + tag,
        ((ByteArray) f.r[0]).length() >>> 3 == expectedLimbs(q));
    armSentinels(f);
    check("w26b.div.bn.rem." + tag, BigNatOps.bigNatRem(f, av, bv));
    check("w26b.div.bn.rem.v." + tag, BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(r));
    check("w26b.div.bn.rem.limbs." + tag,
        ((ByteArray) f.r[0]).length() >>> 3 == expectedLimbs(r));
    armSentinels(f);
    check("w26b.div.bn.quotrem." + tag, BigNatOps.bigNatQuotRem(f, av, bv));
    check("w26b.div.bn.quotrem.v." + tag,
        BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(q)
            && BigNatOps.toBigInteger((ByteArray) f.r[1]).equals(r));
  }

  private static BigInteger randMag(Random rng, int maxLimbs) {
    int limbs = 1 + rng.nextInt(maxLimbs);
    BigInteger v = BigInteger.ZERO;
    for (int i = 0; i < limbs; i++) {
      v = v.or(BigInteger.valueOf(rng.nextLong()).and(TWO_POW_64.subtract(BigInteger.ONE))
          .shiftLeft(64 * i));
    }
    return v;
  }

  private static void divLeg() {
    Fiber f = fiber();
    List<BigInteger> edges = edgeMagnitudes();
    int n = 0;
    for (BigInteger ma : edges) {
      for (BigInteger mb : edges) {
        String tag = "e" + (n++);
        for (int s = 0; s < 4; s++) {
          BigInteger a = (s & 1) == 0 ? ma : ma.negate();
          BigInteger b = (s & 2) == 0 ? mb : mb.negate();
          if (a.abs().bitLength() > 128 || b.abs().bitLength() > 128) {
            continue;
          }
          checkIntegerPair(f, a, b, tag + "s" + s);
        }
        checkNaturalPair(f, ma, mb, tag);
        checkBigNatPair(f, BigNatOps.fromBigInteger(ma), BigNatOps.fromBigInteger(mb), tag);
      }
    }
    // Untrimmed (non-canonical zero top limb) BigNat# shapes divide identically.
    ByteArray untrimmed = new ByteArray(16);
    untrimmed.writeInt64(0, 7L);
    untrimmed.writeInt64(8, 0L);
    checkBigNatPair(f, untrimmed, BigNatOps.fromBigInteger(BigInteger.valueOf(3)), "untrimmed");
    checkBigNatPair(f, BigNatOps.fromBigInteger(TWO_POW_128.subtract(BigInteger.ONE)),
        BigNatOps.fromBigInteger(TWO_POW_64.add(BigInteger.ONE)), "fixup128");
    checkBigNatPair(f, BigNatOps.fromBigInteger(BigInteger.ONE.shiftLeft(127)),
        BigNatOps.fromBigInteger(TWO_POW_64.add(BigInteger.ONE)), "fixup127");
    // Adversarial trial-quotient vectors: the normalized estimate needs one
    // product-compare decrement (verified against an independent model).
    String[][] fixups = {
        {"faf20ac0292322dbe0dbbdef06bc064c", "88d76d7a17b50079e"},
        {"c974732b8fae62737c2db4987b3d7c11", "14c9b4bc967d83c1df"},
        {"a18943f60e8dea3eaab5273e17c114e4", "7b2743314b1d3a2005"},
    };
    for (int i = 0; i < fixups.length; i++) {
      BigInteger fu = new BigInteger(fixups[i][0], 16);
      BigInteger fv = new BigInteger(fixups[i][1], 16);
      checkBigNatPair(f, BigNatOps.fromBigInteger(fu), BigNatOps.fromBigInteger(fv), "fixup" + i);
      checkIntegerPair(f, fu, fv, "fixup" + i);
      checkIntegerPair(f, fu.negate(), fv, "fixupn" + i);
      checkIntegerPair(f, fu, fv.negate(), "fixupd" + i);
    }
    Random rng = new Random(0x26b1L);
    for (int i = 0; i < 3000; i++) {
      BigInteger ma = randMag(rng, 2);
      BigInteger mb = randMag(rng, 2);
      if (mb.signum() == 0) {
        mb = BigInteger.ONE;
      }
      String tag = "r" + i;
      BigInteger a = rng.nextBoolean() ? ma : ma.negate();
      BigInteger b = rng.nextBoolean() ? mb : mb.negate();
      checkIntegerPair(f, a, b, tag);
      checkNaturalPair(f, ma, mb, tag);
      checkBigNatPair(f, BigNatOps.fromBigInteger(ma), BigNatOps.fromBigInteger(mb), tag);
    }
    // 3-4 limb fallback shapes keep the legacy Knuth path identical.
    for (int i = 0; i < 300; i++) {
      BigInteger ma = randMag(rng, 4);
      BigInteger mb = randMag(rng, 4);
      if (mb.signum() == 0 || ma.bitLength() <= 128 && mb.bitLength() <= 128) {
        continue;
      }
      String tag = "fb" + i;
      BigInteger a = rng.nextBoolean() ? ma : ma.negate();
      BigInteger b = rng.nextBoolean() ? mb : mb.negate();
      checkIntegerPair(f, a, b, tag);
      checkBigNatPair(f, BigNatOps.fromBigInteger(ma), BigNatOps.fromBigInteger(mb), tag);
    }
    System.out.println("w26b: div differential ok (" + checks + " checks)");
  }

  // ------------------------------------------------- leg 2: mega-switch

  /**
   * Heavy chain arm: 20 nested {@code +#} prim cases over {@code base}
   * plus an arm-specific tail (a {@code +# k}Epilogue, or a call to the
   * non-terminating {@code spin} loop for arm 5). Each arm is ~120 AST
   * nodes, so a 10-arm case is a multi-KB inline method.
   */
  private static Expr heavyChain(Ident base, int k, long[] consts, boolean spinTail, Ident spin) {
    Ident t20 = lid("t20_" + k);
    Expr e = spinTail ? new App(spin, List.of(new VarArg(t20)))
        : new OpE(primop("+#"),
            List.of(new VarArg(t20), new LitArg(intLit(String.valueOf(k)))), INT, null);
    for (int i = 20; i >= 1; i--) {
      Ident prev = i == 1 ? base : lid("t" + (i - 1) + "_" + k);
      Ident cur = lid("t" + i + "_" + k);
      e = new CaseE(
          new OpE(primop("+#"),
              List.of(new VarArg(prev), new LitArg(intLit(String.valueOf(consts[i - 1])))),
              INT, null),
          localBinder(cur, INT),
          new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), e)));
    }
    return e;
  }

  private static long[] armConsts(int k) {
    long[] consts = new long[20];
    for (int i = 0; i < 20; i++) {
      consts[i] = 100L * (k + 1) + i;
    }
    return consts;
  }

  private static long armConstSum(int k) {
    long sum = 0;
    for (long c : armConsts(k)) {
      sum += c;
    }
    return sum;
  }

  private static Bind spinBind() {
    Ident spin = gid("spin");
    Ident x = lid("x");
    CaseE loop = new CaseE(new App(x, List.of()), localBinder(lid("xs"), INT),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new App(spin, List.of(new VarArg(x))))));
    return fun(spin, List.of(localBinder(x, INT)), INT, loop);
  }

  /** Mega literal case: 10 heavy arms over {@code Int#} plus a tiny default. */
  private static Doc megaPrimDoc() {
    Ident s = lid("s");
    Ident spin = gid("spin");
    List<Alt> alts = new ArrayList<>();
    for (int k = 0; k < 10; k++) {
      alts.add(new Alt("lit", null, intLit(String.valueOf(k)), List.of(),
          heavyChain(s, k, armConsts(k), k == 5, spin)));
    }
    alts.add(new Alt("default", null, null, List.of(), new App(s, List.of())));
    CaseE dispatch = new CaseE(new App(s, List.of()), localBinder(lid("ds"), INT),
        new AltType("prim", 0, null, Rep.INT), List.copyOf(alts));
    return docOf("M", List.of(spinBind(),
        fun(gid("dispatch"), List.of(localBinder(s, INT)), INT, dispatch)), false, Map.of());
  }

  private static long expectedPrim(int k, long input) {
    if (k < 0 || k > 9) {
      return input;
    }
    return input + armConstSum(k) + k;
  }

  /** Mega ADT case: 10 single-field constructors with heavy arms. */
  private static Doc megaAlgDoc() {
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    List<Ident> kids = new ArrayList<>();
    for (int k = 0; k < 10; k++) {
      Ident kid = conIdent("K" + k);
      kids.add(kid);
      ctors.put(kid.key(), new Constructor(kid, null, k, 1, List.of(Rep.INT), null));
    }
    Ident t = lid("t");
    List<Alt> alts = new ArrayList<>();
    for (int k = 0; k < 10; k++) {
      Ident f = lid("f_" + k);
      alts.add(new Alt("data", kids.get(k), null, List.of(localBinder(f, INT)),
          heavyChain(f, 100 + k, armConsts(k), false, null)));
    }
    alts.add(new Alt("default", null, null, List.of(), new LitE(intLit("0"))));
    CaseE dispatch = new CaseE(new App(t, List.of()), localBinder(lid("dt"), LIFTED),
        new AltType("alg", 0, null, null), List.copyOf(alts));
    return docOf("M", List.of(
        fun(gid("dispatch"), List.of(localBinder(t, LIFTED)), INT, dispatch)), false, ctors);
  }

  private static long expectedAlg(int k, long field) {
    return field + armConstSum(k) + 100 + k;
  }

  private static long runIntDispatch(Compiled c, String entry, long input) throws Exception {
    Info info = linkEntry(c, "M", entry, 1, List.of("int"), List.of("int"));
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    if (!f.reserve(8, 2)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = input;
    f.next = info;
    int status = Dispatcher.run(f);
    int yields = 0;
    while (status == Abi.YIELD) {
      yields++;
      if (yields > 1000) {
        throw new IllegalStateException("no DONE for input " + input);
      }
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  private static long runAlgDispatch(Compiled c, int tag, long field) throws Exception {
    Info info = linkEntry(c, "M", "dispatch", 1, List.of("lifted"), List.of("int"));
    Info ctor = Info.constructor("K" + tag, tag, new byte[] {Abi.REP_INT}, new String[] {"int"});
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    if (!f.reserve(8, 2)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.r[0] = new Con.W1(ctor, field);
    f.next = info;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  private static void methodSplitLeg() throws Exception {
    String prop = Codegen.OUTLINE_COLD_ARMS_PROPERTY;
    System.setProperty(prop, "true");
    Compiled onPrim;
    Compiled onAlg;
    try {
      onPrim = compileDoc(megaPrimDoc());
      onAlg = compileDoc(megaAlgDoc());
    } finally {
      System.clearProperty(prop);
    }
    System.setProperty(prop, "false");
    Compiled offPrim;
    Compiled offAlg;
    try {
      offPrim = compileDoc(megaPrimDoc());
      offAlg = compileDoc(megaAlgDoc());
    } finally {
      System.clearProperty(prop);
    }

    // Loader accepts the outlined shape (private static helpers included).
    check("w26b.split.on.prim.loader", loaderClean(onPrim.cg().className, onPrim.bytes()));
    check("w26b.split.off.prim.loader", loaderClean(offPrim.cg().className, offPrim.bytes()));
    check("w26b.split.on.alg.loader", loaderClean(onAlg.cg().className, onAlg.bytes()));
    check("w26b.split.off.alg.loader", loaderClean(offAlg.cg().className, offAlg.bytes()));

    // Manifest signal: lifted $arm bindings exist only with outlining on.
    String onManifest = onPrim.cg().manifest(onPrim.order());
    String offManifest = offPrim.cg().manifest(offPrim.order());
    check("w26b.split.on.prim.arm", onManifest.contains("$arm"));
    check("w26b.split.off.prim.noarm", !offManifest.contains("$arm"));
    String onAlgManifest = onAlg.cg().manifest(onAlg.order());
    check("w26b.split.on.alg.arm", onAlgManifest.contains("$arm"));

    // Dispatch stays compact with outlining; the inline baseline is large.
    String onDispatch = dispatchMethod(onPrim.bytes());
    String offDispatch = dispatchMethod(offPrim.bytes());
    check("w26b.split.on.prim.dispatch.found", onDispatch != null);
    check("w26b.split.off.prim.dispatch.found", offDispatch != null);
    int onBytes = onDispatch == null ? -1 : methodBytes(onPrim.bytes(), "b").get(onDispatch);
    int offBytes = offDispatch == null ? -1 : methodBytes(offPrim.bytes(), "b").get(offDispatch);
    check("w26b.split.on.prim.cases", maxSwitchCases(onPrim.bytes(), onDispatch) == 10);
    check("w26b.split.on.prim.compact", onBytes >= 0 && onBytes < 800,
        onDispatch + "=" + onBytes);
    check("w26b.split.off.prim.bloated", offBytes > onBytes,
        "off=" + offBytes + " on=" + onBytes);
    int onBlocks = methodBytes(onPrim.bytes(), "b").size();
    int offBlocks = methodBytes(offPrim.bytes(), "b").size();
    check("w26b.split.on.prim.outlined", onBlocks >= offBlocks + 8,
        "on=" + onBlocks + " off=" + offBlocks);

    String onAlgDispatch = dispatchMethod(onAlg.bytes());
    check("w26b.split.on.alg.dispatch.found", onAlgDispatch != null);
    int onAlgBytes =
        onAlgDispatch == null ? -1 : methodBytes(onAlg.bytes(), "b").get(onAlgDispatch);
    check("w26b.split.on.alg.compact", onAlgBytes >= 0 && onAlgBytes < 800,
        onAlgDispatch + "=" + onAlgBytes);

    // Exact runtime under normal execution, identically on and off. The
    // scrutinee value selects the arm, so arm k runs with input k; any
    // other tag falls to the passthrough default.
    for (int k = 0; k < 10; k++) {
      if (k == 5) {
        continue; // Non-terminating spin arm: covered by the suspend leg.
      }
      check("w26b.split.on.prim.exact." + k,
          runIntDispatch(onPrim, "dispatch", k) == expectedPrim(k, k));
    }
    for (long def : new long[] {10L, 99L, -1L}) {
      check("w26b.split.on.prim.default." + def,
          runIntDispatch(onPrim, "dispatch", def) == def);
    }
    for (int k = 0; k < 10; k++) {
      long field = 1000L + k;
      check("w26b.split.on.alg.exact." + k, runAlgDispatch(onAlg, k, field) == expectedAlg(k, field));
      check("w26b.split.off.alg.exact." + k,
          runAlgDispatch(offAlg, k, field) == expectedAlg(k, field));
    }
    for (int k = 0; k < 10; k++) {
      if (k == 5) {
        continue;
      }
      check("w26b.split.off.prim.exact." + k,
          runIntDispatch(offPrim, "dispatch", k) == expectedPrim(k, k));
    }
    System.out.println("w26b: method split ok (" + checks + " checks)");
  }

  // ------------------------------------------------- leg 2b: suspend/unwind

  private static void suspendLeg(Compiled c, String tag) throws Exception {
    Info entry = linkEntry(c, "M", "dispatch", 1, List.of("int"), List.of("int"));
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    if (!f.reserve(8, 2)) {
      check("w26b.split." + tag + ".unwind.reserve", false);
      return;
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = 5L; // The non-terminating spin arm.
    AsyncHarness harness = new AsyncHarness();
    f.asyncHarness = harness;
    f.next = entry;
    int spins = 0;
    int status = -1;
    while (spins < 3) {
      f.fuel = 100L;
      status = Dispatcher.run(f);
      if (status != Abi.YIELD) {
        break;
      }
      spins++;
    }
    check("w26b.split." + tag + ".suspend.yields", status == Abi.YIELD && spins == 3,
        "status=" + status + " spins=" + spins + " fault=" + f.faultMessage());
    if (status != Abi.YIELD) {
      return;
    }
    HsException kill = new HsException(HsException.USER, "w26b-cancel");
    harness.throwTo(f, kill, "w26b-spin");
    status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    check("w26b.split." + tag + ".unwind.fault",
        status == Abi.FAULT && f.faultMessage() != null
            && f.faultMessage().contains("uncaught"),
        "status=" + status + " fault=" + f.faultMessage());
    check("w26b.split." + tag + ".unwind.identity", f.raised == kill, "raised=" + f.raised);
    check("w26b.split." + tag + ".unwind.stacks",
        f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
        "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
  }

  // ------------------------------------------------- driver

  private static int run() {
    try {
      divLeg();
    } catch (Exception e) {
      FAILURES.add("w26b.div threw: " + e);
      e.printStackTrace(System.out);
    }
    try {
      methodSplitLeg();
    } catch (Exception e) {
      FAILURES.add("w26b.split threw: " + e);
      e.printStackTrace(System.out);
    }
    try {
      String prop = Codegen.OUTLINE_COLD_ARMS_PROPERTY;
      System.setProperty(prop, "true");
      Compiled on;
      try {
        on = compileDoc(megaPrimDoc());
      } finally {
        System.clearProperty(prop);
      }
      System.setProperty(prop, "false");
      Compiled off;
      try {
        off = compileDoc(megaPrimDoc());
      } finally {
        System.clearProperty(prop);
      }
      suspendLeg(on, "on");
      suspendLeg(off, "off");
    } catch (Exception e) {
      FAILURES.add("w26b.suspend threw: " + e);
      e.printStackTrace(System.out);
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
