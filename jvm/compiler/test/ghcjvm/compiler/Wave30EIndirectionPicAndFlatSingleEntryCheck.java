// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Apply;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Pap;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.invoke.MethodType;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 30E: settled {@code Thunk -> Pap} indirection PIC unwrap in
 * {@code ApplyBootstrap} plus flat {@code Thunk.SingleEntry} shapes.
 *
 * <p>Mode-aware (default and {@code -Dghcjvm.fastRuntime=true}): the PIC
 * legs assert settled-indirection recording and direct dispatch only when
 * the fast runtime is armed; otherwise they assert the exact legacy
 * {@code ENTER} behavior with a clean PIC. The flat-shape legs run
 * identically in both modes.
 */
public final class Wave30EIndirectionPicAndFlatSingleEntryCheck {
  private Wave30EIndirectionPicAndFlatSingleEntryCheck() {}

  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

  static final boolean FAST =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  private static final long FUEL = 1_000_000L;
  private static final int LIMIT = 1 << 20;

  public static int run() {
    FAILURES.clear();
    checks = 0;
    try {
      System.setProperty("ghcjvm.codegen.singleEntryThunk", "true");
      picVoid();
      picRef();
      picWord();
      picRR();
      picRW();
      picWR();
      picWW();
      picMultiEntry();
      picChecking();
      flatRts();
      flatCompiled();
    } catch (Exception e) {
      FAILURES.add("unexpected exception: " + e);
      e.printStackTrace(System.out);
    }
    if (FAILURES.isEmpty()) {
      System.out.println("WAVE30E-INDIRECTION-PIC-FLAT-SINGLEENTRY-CHECK: PASS (" + checks + " checks)");
    }
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    if (run() != 0) {
      System.out.println("WAVE30E-INDIRECTION-PIC-FLAT-SINGLEENTRY-CHECK: FAILURES=" + FAILURES.size());
      for (String f : FAILURES) {
        System.out.println("FAIL " + f);
      }
      System.exit(1);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    checks++;
    if (!ok) {
      FAILURES.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    } else {
      System.out.println("ok " + name);
    }
  }

  // ------------------------------------------------------------ scaffolding

  private static final class DoneBody extends Code {
    private final Info self;

    DoneBody(String name, int wordArgs, int refArgs, int formalArity) {
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name,
          wordArgs, refArgs, formalArity, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Info funInfo(String name, int wordArgs, int refArgs, int formalArity) {
    return new DoneBody(name, wordArgs, refArgs, formalArity).entry();
  }

  private static Fiber fiber() {
    return new Fiber(FUEL, LIMIT, false);
  }

  private static Fiber checkingFiber() {
    return new Fiber(FUEL, LIMIT, true);
  }

  private static Info thunkInfo(String name) {
    return Info.thunk(new DoneBody(name + "-body", 0, 0, 0), 0, name);
  }

  // ------------------------------------------------------------ reflection

  private static Class<?> bootClass() throws Exception {
    return Class.forName("ghcjvm.rts.ApplyBootstrap");
  }

  private static Class<?> applyClass() {
    return Apply.class;
  }

  private static Class<?> picClass(String simple) throws Exception {
    for (Class<?> c : bootClass().getDeclaredClasses()) {
      if (c.getSimpleName().equals(simple)) {
        return c;
      }
    }
    throw new IllegalStateException("missing ApplyBootstrap." + simple);
  }

  private static Object newPic(String simple, MethodType type) throws Exception {
    String siteFactory = "new" + simple.substring(0, simple.length() - 3) + "Site";
    java.lang.reflect.Method m = bootClass().getDeclaredMethod(siteFactory, MethodType.class);
    m.setAccessible(true);
    java.lang.invoke.CallSite cs = (java.lang.invoke.CallSite) m.invoke(null, type);
    java.lang.reflect.Field sitesField = bootClass().getDeclaredField("SITES");
    sitesField.setAccessible(true);
    return ((java.util.Map<?, ?>) sitesField.get(null)).get(cs);
  }

  private static java.util.List<?> picEntries(Object pic) throws Exception {
    java.lang.reflect.Field f = pic.getClass().getSuperclass().getDeclaredField("entries");
    f.setAccessible(true);
    return (java.util.List<?>) f.get(pic);
  }

  private static int invokeFallback(
      String name, Class<?> picCls, Object pic, Fiber f, Object target, Object... extra)
      throws Exception {
    Class<?>[] params = new Class<?>[3 + extra.length];
    params[0] = picCls;
    params[1] = Fiber.class;
    params[2] = Object.class;
    Object[] args = new Object[3 + extra.length];
    args[0] = pic;
    args[1] = f;
    args[2] = target;
    for (int i = 0; i < extra.length; i++) {
      params[3 + i] = extra[i] instanceof Long ? long.class : Object.class;
      args[3 + i] = extra[i];
    }
    java.lang.reflect.Method m = bootClass().getDeclaredMethod(name, params);
    m.setAccessible(true);
    return (int) m.invoke(null, args);
  }

  private static int invokeFast(
      String name, Fiber f, Object target, Info fun, Object... extra) throws Exception {
    Class<?>[] params = new Class<?>[3 + extra.length];
    params[0] = Fiber.class;
    params[1] = Object.class;
    Object[] args = new Object[3 + extra.length];
    args[0] = f;
    args[1] = target;
    for (int i = 0; i < extra.length; i++) {
      params[2 + i] = extra[i] instanceof Long ? long.class : Object.class;
      args[2 + i] = extra[i];
    }
    params[params.length - 1] = Info.class;
    args[args.length - 1] = fun;
    java.lang.reflect.Method m = bootClass().getDeclaredMethod(name, params);
    m.setAccessible(true);
    return (int) m.invoke(null, args);
  }

  private static boolean invokeTest(
      Fiber f, String name, Object target, Info fun, int cw, int cr, Object... extra)
      throws Exception {
    Class<?>[] params;
    Object[] args;
    if (extra.length == 0) {
      params = new Class<?>[] {Fiber.class, Object.class, Info.class, int.class, int.class};
      args = new Object[] {f, target, fun, cw, cr};
    } else if (extra.length == 1) {
      Class<?> e = extra[0] instanceof Long ? long.class : Object.class;
      params = new Class<?>[] {Fiber.class, Object.class, e, Info.class, int.class, int.class};
      args = new Object[] {f, target, extra[0], fun, cw, cr};
    } else {
      Class<?> e0 = extra[0] instanceof Long ? long.class : Object.class;
      Class<?> e1 = extra[1] instanceof Long ? long.class : Object.class;
      params = new Class<?>[] {
          Fiber.class, Object.class, e0, e1, Info.class, int.class, int.class};
      args = new Object[] {f, target, extra[0], extra[1], fun, cw, cr};
    }
    java.lang.reflect.Method m = bootClass().getDeclaredMethod(name, params);
    m.setAccessible(true);
    return (boolean) m.invoke(null, args);
  }

  private static Pap peekThunk(Fiber f, Thunk t, int wNeed, int rNeed) throws Exception {
    java.lang.reflect.Method m =
        applyClass().getDeclaredMethod("peekIndirectionPap", Fiber.class, Thunk.class,
            int.class, int.class);
    m.setAccessible(true);
    return (Pap) m.invoke(null, f, t, wNeed, rNeed);
  }

  private static String shapeOfEntry(Object entry) throws Exception {
    StringBuilder sb = new StringBuilder();
    for (String acc : new String[] {"fun", "cw", "cr", "arityLeft"}) {
      java.lang.reflect.Method m = entry.getClass().getMethod(acc);
      m.setAccessible(true);
      sb.append(acc).append('=');
      Object v = m.invoke(entry);
      sb.append(v instanceof Info i ? i.name : String.valueOf(v)).append(';');
    }
    return sb.toString();
  }

  // ------------------------------------------------------------ PIC legs

  /**
   * Build a settled chain of exactly {@code hops} indirections ending in
   * {@code pap}: each link is published while its value is still an
   * unevaluated thunk, so no publish collapses the chain.
   */
  private static Thunk settledChain(Pap pap, int hops, String tag) {
    if (hops < 1) {
      throw new IllegalArgumentException("hops must be >= 1");
    }
    Thunk[] links = new Thunk[hops];
    for (int i = 0; i < hops; i++) {
      links[i] = new Thunk(thunkInfo("w30e-chain-" + tag + "-" + i));
    }
    for (int i = hops - 1; i >= 1; i--) {
      links[i].publish(links[i - 1]);
    }
    links[0].publish(pap);
    return links[hops - 1];
  }

  /** One site's PIC contract: guard, fast path, fallback and fuel. */
  private record SiteCase(String tag, String pic, String fallback, String fast, String test,
      int wNeed, int rNeed, MethodType picType, Info fun, Pap pap, int cw, int cr,
      Object[] callArgs, long[] expWords, Object[] expRefs) {}

  private static MethodType picType(int nExtra, boolean word0, boolean word1) {
    List<Class<?>> params = new ArrayList<>();
    params.add(Fiber.class);
    params.add(Object.class);
    if (nExtra > 0) {
      params.add(word0 ? long.class : Object.class);
    }
    if (nExtra > 1) {
      params.add(word1 ? long.class : Object.class);
    }
    return MethodType.methodType(int.class, params);
  }

  private static void checkLanes(String tag, Fiber f, Info fun, long[] expW, Object[] expR) {
    check(tag + "-next", f.next == fun, "next=" + f.next);
    for (int i = 0; i < expW.length; i++) {
      check(tag + "-w" + i, f.w[i] == expW[i], "w" + i + "=" + f.w[i]);
    }
    for (int i = 0; i < expR.length; i++) {
      check(tag + "-r" + i, f.r[i] == expR[i], "r" + i + "=" + f.r[i]);
    }
  }

  private static void siteCase(SiteCase s) {
    try {
      Class<?> picCls = picClass(s.pic());
      // 1. Unevaluated thunk: ENTER with no PIC growth (both modes).
      Object pic = newPic(s.pic(), s.picType());
      Thunk thunk = new Thunk(thunkInfo("w30e-thunk-" + s.tag()));
      Fiber f1 = fiber();
      int st1 = invokeFallback(s.fallback(), picCls, pic, f1, thunk, s.callArgs());
      check("w30e-pic-" + s.tag() + "-uneval-status", st1 == Abi.ENTER,
          "expected ENTER, got " + st1);
      check("w30e-pic-" + s.tag() + "-uneval-pic-clean", picEntries(pic).isEmpty(),
          "entries=" + picEntries(pic).size());
      if (!FAST) {
        // Legacy mode: settled thunks take the slow enter path too.
        Thunk settled = settledChain(s.pap(), 1, s.tag() + "-slow");
        Fiber fs = fiber();
        int sts = invokeFallback(s.fallback(), picCls, pic, fs, settled, s.callArgs());
        check("w30e-pic-" + s.tag() + "-slow-status", sts == Abi.ENTER,
            "expected ENTER, got " + sts);
        check("w30e-pic-" + s.tag() + "-slow-pic-clean", picEntries(pic).isEmpty(),
            "entries=" + picEntries(pic).size());
        Fiber ft = fiber();
        boolean hit = invokeTest(ft, s.test(), settled, s.fun(), s.cw(), s.cr(), s.callArgs());
        check("w30e-pic-" + s.tag() + "-slow-guard-miss", !hit, "guard must miss in legacy mode");
        return;
      }
      // 2. Settled 1-hop chain: first fallback records (fun, cw, cr).
      Thunk oneHop = settledChain(s.pap(), 1, s.tag() + "-1hop");
      Fiber f2 = fiber();
      int st2 = invokeFallback(s.fallback(), picCls, pic, f2, oneHop, s.callArgs());
      check("w30e-pic-" + s.tag() + "-settled-status",
          st2 == Abi.CONTINUE || st2 == Abi.YIELD, "expected CONTINUE/YIELD, got " + st2);
      checkLanes("w30e-pic-" + s.tag() + "-settled", f2, s.fun(), s.expWords(), s.expRefs());
      java.util.List<?> entries = picEntries(pic);
      check("w30e-pic-" + s.tag() + "-pic-size", entries.size() == 1,
          "entries=" + entries.size());
      if (!entries.isEmpty()) {
        String shape = shapeOfEntry(entries.get(0));
        check("w30e-pic-" + s.tag() + "-pic-shape",
            shape.contains("fun=" + s.fun().name) && shape.contains("cw=" + s.cw() + ";")
                && shape.contains("cr=" + s.cr() + ";"),
            "shape=" + shape);
      }
      // 3. Guard hit on the settled target; the peek mutates no fuel.
      Fiber f3 = fiber();
      long fuelBefore = f3.fuel;
      boolean hit = invokeTest(f3, s.test(), oneHop, s.fun(), s.cw(), s.cr(), s.callArgs());
      check("w30e-pic-" + s.tag() + "-guard-hit", hit, "guard must hit the settled shape");
      check("w30e-pic-" + s.tag() + "-guard-no-fuel", f3.fuel == fuelBefore,
          "guard mutated fuel");
      // 4. Fast path on the settled target: exact lanes, hop fuel debited once.
      Fiber base = fiber();
      int stBase = invokeFast(s.fast(), base, s.pap(), s.fun(), s.callArgs());
      check("w30e-pic-" + s.tag() + "-base-status",
          stBase == Abi.CONTINUE || stBase == Abi.YIELD, "base status=" + stBase);
      long enterCost = FUEL - base.fuel;
      Fiber f4 = fiber();
      int st4 = invokeFast(s.fast(), f4, oneHop, s.fun(), s.callArgs());
      check("w30e-pic-" + s.tag() + "-fast-status",
          st4 == Abi.CONTINUE || st4 == Abi.YIELD, "fast status=" + st4);
      checkLanes("w30e-pic-" + s.tag() + "-fast", f4, s.fun(), s.expWords(), s.expRefs());
      check("w30e-pic-" + s.tag() + "-fast-fuel", FUEL - f4.fuel - enterCost == 1,
          "hop fuel=" + (FUEL - f4.fuel - enterCost));
      // 5. Chained 3-hop indirection: one fallback records once, fast debits 3.
      Thunk threeHop = settledChain(s.pap(), 3, s.tag() + "-3hop");
      Fiber f5 = fiber();
      Pap peeked = peekThunk(f5, threeHop, s.wNeed(), s.rNeed());
      check("w30e-pic-" + s.tag() + "-3hop-peek", peeked == s.pap(), "peek=" + peeked);
      int st5 = invokeFallback(s.fallback(), picCls, pic, f5, threeHop, s.callArgs());
      check("w30e-pic-" + s.tag() + "-3hop-status",
          st5 == Abi.CONTINUE || st5 == Abi.YIELD, "status=" + st5);
      check("w30e-pic-" + s.tag() + "-3hop-no-dup", picEntries(pic).size() == 1,
          "entries=" + picEntries(pic).size());
      Fiber f6 = fiber();
      int st6 = invokeFast(s.fast(), f6, threeHop, s.fun(), s.callArgs());
      check("w30e-pic-" + s.tag() + "-3hop-fast-status",
          st6 == Abi.CONTINUE || st6 == Abi.YIELD, "status=" + st6);
      checkLanes("w30e-pic-" + s.tag() + "-3hop-fast", f6, s.fun(), s.expWords(), s.expRefs());
      check("w30e-pic-" + s.tag() + "-3hop-fast-fuel", FUEL - f6.fuel - enterCost == 3,
          "hop fuel=" + (FUEL - f6.fuel - enterCost));
    } catch (Throwable t) {
      check("w30e-pic-" + s.tag() + "-no-throw", false, String.valueOf(t));
    }
  }

  private static void picVoid() {
    Info fun = funInfo("w30e-void", 1, 0, 2);
    Pap pap = new Pap.W1(fun, 11L, 1);
    siteCase(new SiteCase("void", "VoidPic", "fallbackVoid", "fastVoid", "testVoid",
        0, 1, picType(0, false, false), fun, pap, 1, 0,
        new Object[] {}, new long[] {11L}, new Object[] {}));
  }

  private static void picRef() {
    Info fun = funInfo("w30e-ref", 0, 2, 2);
    Object d0 = new Object();
    Object arg = new Object();
    Pap pap = new Pap.R1(fun, d0, 1);
    siteCase(new SiteCase("ref", "RefPic", "fallbackRef", "fastRef", "testRef",
        0, 3, picType(1, false, false), fun, pap, 0, 1,
        new Object[] {arg}, new long[] {}, new Object[] {d0, arg}));
  }

  private static void picWord() {
    Info fun = funInfo("w30e-word", 2, 1, 3);
    Object e0 = new Object();
    Pap pap = new Pap.W1R1(
        fun, 31L, e0, new byte[] {Abi.REP_INT, Abi.REP_REF}, 1);
    siteCase(new SiteCase("word", "WordPic", "fallbackWord", "fastWord", "testWord",
        1, 2, picType(1, true, false), fun, pap, 1, 1,
        new Object[] {32L}, new long[] {31L, 32L}, new Object[] {e0}));
  }

  private static void picRR() {
    Info fun = funInfo("w30e-rr", 0, 3, 3);
    Object d0 = new Object();
    Object a0 = new Object();
    Object a1 = new Object();
    Pap pap = new Pap.R1(fun, d0, 2);
    siteCase(new SiteCase("rr", "RRPic", "fallbackRR", "fastRR", "testRR",
        0, 5, picType(2, false, false), fun, pap, 0, 1,
        new Object[] {a0, a1}, new long[] {}, new Object[] {d0, a0, a1}));
  }

  private static void picRW() {
    Info fun = funInfo("w30e-rw", 1, 2, 3);
    Object d0 = new Object();
    Object a0 = new Object();
    Pap pap = new Pap.R1(fun, d0, 2);
    siteCase(new SiteCase("rw", "RWPic", "fallbackRW", "fastRW", "testRW",
        1, 4, picType(2, false, true), fun, pap, 0, 1,
        new Object[] {a0, 77L}, new long[] {77L}, new Object[] {d0, a0}));
  }

  private static void picWR() {
    Info fun = funInfo("w30e-wr", 2, 1, 3);
    Object a1 = new Object();
    Pap pap = new Pap.W1(fun, 11L, 2);
    siteCase(new SiteCase("wr", "WRPic", "fallbackWR", "fastWR", "testWR",
        1, 4, picType(2, true, false), fun, pap, 1, 0,
        new Object[] {22L, a1}, new long[] {11L, 22L}, new Object[] {a1}));
  }

  private static void picWW() {
    Info fun = funInfo("w30e-ww", 3, 0, 3);
    Pap pap = new Pap.W1(fun, 11L, 2);
    siteCase(new SiteCase("ww", "WWPic", "fallbackWW", "fastWW", "testWW",
        2, 3, picType(2, true, true), fun, pap, 1, 0,
        new Object[] {22L, 33L}, new long[] {11L, 22L, 33L}, new Object[] {}));
  }

  private static void picMultiEntry() {
    try {
      Class<?> picCls = picClass("VoidPic");
      Object pic = newPic("VoidPic", picType(0, false, false));
      Info fun0 = funInfo("w30e-multi0", 1, 0, 2);
      Info fun1 = funInfo("w30e-multi1", 1, 0, 2);
      Pap pap0 = new Pap.W1(fun0, 101L, 1);
      Pap pap1 = new Pap.W1(fun1, 202L, 1);
      Thunk t0 = settledChain(pap0, 1, "multi0");
      Thunk t1 = settledChain(pap1, 1, "multi1");
      // Two settled shapes through the fallback: two PIC entries.
      invokeFallback("fallbackVoid", picCls, pic, fiber(), t0, new Object[] {});
      invokeFallback("fallbackVoid", picCls, pic, fiber(), t1, new Object[] {});
      check("w30e-pic-multi-size", picEntries(pic).size() == (FAST ? 2 : 0),
          "entries=" + picEntries(pic).size());
      if (!FAST) {
        return;
      }
      // Entry 0 misses on t1 without touching fuel; entry 1 hits and
      // debits exactly one hop on top of the plain enter cost.
      Fiber base = fiber();
      invokeFast("fastVoid", base, pap1, fun1, new Object[] {});
      long enterCost = FUEL - base.fuel;
      Fiber f = fiber();
      boolean miss = invokeTest(f, "testVoid", t1, fun0, 1, 0, new Object[] {});
      check("w30e-pic-multi-miss", !miss, "entry 0 must miss");
      check("w30e-pic-multi-miss-no-fuel", f.fuel == FUEL, "miss mutated fuel");
      int st = invokeFast("fastVoid", f, t1, fun1, new Object[] {});
      check("w30e-pic-multi-status", st == Abi.CONTINUE || st == Abi.YIELD, "status=" + st);
      check("w30e-pic-multi-lanes", f.next == fun1 && f.w[0] == 202L,
          "next=" + f.next + " w0=" + f.w[0]);
      check("w30e-pic-multi-fuel", FUEL - f.fuel - enterCost == 1,
          "hop fuel=" + (FUEL - f.fuel - enterCost));
    } catch (Throwable t) {
      check("w30e-pic-multi-no-throw", false, String.valueOf(t));
    }
  }

  private static void picChecking() {
    try {
      Info fun = funInfo("w30e-checking", 1, 0, 2);
      Pap pap = new Pap.W1(fun, 11L, 1);
      Thunk settled = settledChain(pap, 1, "checking");
      Class<?> picCls = picClass("VoidPic");
      Object pic = newPic("VoidPic", picType(0, false, false));
      // The checking fiber bypasses the shortcut cleanly in both modes.
      Fiber fc = checkingFiber();
      check("w30e-pic-checking-peek", peekThunk(fc, settled, 0, 1) == null,
          "peek must be null while checking");
      Fiber ff = checkingFiber();
      boolean hit = invokeTest(ff, "testVoid", settled, fun, 1, 0, new Object[] {});
      check("w30e-pic-checking-guard-miss", !hit, "guard must miss while checking");
      Fiber fb = checkingFiber();
      int st = invokeFallback("fallbackVoid", picCls, pic, fb, settled, new Object[] {});
      check("w30e-pic-checking-status", st == Abi.ENTER, "expected ENTER, got " + st);
      check("w30e-pic-checking-pic-clean", picEntries(pic).isEmpty(),
          "entries=" + picEntries(pic).size());
      Fiber fFast = checkingFiber();
      int stFast = invokeFast("fastVoid", fFast, settled, fun, new Object[] {});
      check("w30e-pic-checking-fast-status", stFast == Abi.ENTER,
          "expected ENTER, got " + stFast);
    } catch (Throwable t) {
      check("w30e-pic-checking-no-throw", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------------ flat shapes

  /** Body validating the loaded lanes, then returning the marker. */
  private static final class LaneCheckBody extends Code {
    final long[] expW;
    final Object[] expR;
    final Con marker;
    final Info self;
    boolean ran;

    LaneCheckBody(String name, long[] expW, Object[] expR, Con marker) {
      this.expW = expW;
      this.expR = expR;
      this.marker = marker;
      this.self = Info.thunk(this, 0, name);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      ran = true;
      for (int i = 0; i < expW.length; i++) {
        if (f.w[i] != expW[i]) {
          return f.fault("w" + i + " mismatch: " + f.w[i] + " != " + expW[i]);
        }
      }
      for (int i = 0; i < expR.length; i++) {
        if (f.r[i] != expR[i]) {
          return f.fault("r" + i + " mismatch");
        }
      }
      f.r[0] = marker;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class EnterThunk extends Code {
    final Thunk thunk;
    final Info self;

    EnterThunk(Thunk thunk, String name) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = thunk;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private record FlatShape(String tag, int nw, int nr, String flatClass) {}

  private static final List<FlatShape> FLAT_SHAPES = List.of(
      new FlatShape("00", 0, 0, null),
      new FlatShape("01", 0, 1, null),
      new FlatShape("02", 0, 2, "R2"),
      new FlatShape("03", 0, 3, "R3"),
      new FlatShape("10", 1, 0, "W1"),
      new FlatShape("20", 2, 0, "W2"),
      new FlatShape("11", 1, 1, "W1R1"),
      new FlatShape("12", 1, 2, "W1R2"),
      new FlatShape("21", 2, 1, "W2R1"),
      new FlatShape("22", 2, 2, "W2R2"));

  private static long[] shapeWords(int nw, long base) {
    long[] out = new long[nw];
    for (int i = 0; i < nw; i++) {
      out[i] = base + i;
    }
    return out;
  }

  private static Thunk makeFlat(Info info, FlatShape s, long[] words, Object[] refs) {
    return switch (s.tag()) {
      case "00" -> Thunk.singleEntryOf0(info);
      case "01" -> Thunk.singleEntryOfRef1(info, refs[0]);
      case "02" -> Thunk.singleEntryOfRef2(info, refs[0], refs[1]);
      case "03" -> Thunk.singleEntryOfRef3(info, refs[0], refs[1], refs[2]);
      case "10" -> Thunk.singleEntryOfWord1(info, words[0]);
      case "20" -> Thunk.singleEntryOfWord2(info, words[0], words[1]);
      case "11" -> Thunk.singleEntryOfWord1Ref1(info, words[0], refs[0]);
      case "12" -> Thunk.singleEntryOfWord1Ref2(info, words[0], refs[0], refs[1]);
      case "21" -> Thunk.singleEntryOfWord2Ref1(info, words[0], words[1], refs[0]);
      case "22" -> Thunk.singleEntryOfWord2Ref2(info, words[0], words[1], refs[0], refs[1]);
      default -> throw new IllegalArgumentException("unknown flat shape " + s.tag());
    };
  }

  private static void flatRts() {
    // RTS-level: every flat factory plus the wide general fallback.
    List<FlatShape> all = new ArrayList<>(FLAT_SHAPES);
    all.add(new FlatShape("31", 3, 1, null));
    for (FlatShape s : all) {
      try {
        long[] words = shapeWords(s.nw(), 100L);
        Object[] refs = new Object[s.nr()];
        for (int i = 0; i < refs.length; i++) {
          refs[i] = new Object();
        }
        Con marker = Con.of0(4242);
        LaneCheckBody body = new LaneCheckBody("w30e-se-" + s.tag(), words, refs, marker);
        Thunk se = s.tag().equals("31")
            ? Thunk.singleEntry(body.entry(), words, refs)
            : makeFlat(body.entry(), s, words, refs);
        check("w30e-se-" + s.tag() + "-instance", se instanceof Thunk.SingleEntry,
            "must be a SingleEntry, got " + se.getClass().getName());
        boolean general = s.flatClass() == null;
        if (general) {
          check("w30e-se-" + s.tag() + "-general-class",
              se.getClass() == Thunk.SingleEntry.class,
              "general shape must be the base class, got " + se.getClass().getName());
        } else {
          check("w30e-se-" + s.tag() + "-flat-class",
              se.getClass().getSimpleName().equals(s.flatClass())
                  && se.getClass().getEnclosingClass() == Thunk.SingleEntry.class,
              "expected SingleEntry." + s.flatClass() + ", got " + se.getClass().getName());
        }
        // No array lanes on any SingleEntry shape.
        for (Class<?> k = se.getClass(); k != Thunk.class; k = k.getSuperclass()) {
          for (java.lang.reflect.Field f : k.getDeclaredFields()) {
            if (java.lang.reflect.Modifier.isStatic(f.getModifiers())) {
              continue;
            }
            check("w30e-se-" + s.tag() + "-noarray-" + f.getName(),
                !f.getType().getName().endsWith("[]"), "array lane " + f.getType().getName());
          }
        }
        // Live accessors pre-enter.
        check("w30e-se-" + s.tag() + "-refcount", se.refCount() == s.nr(),
            "refCount=" + se.refCount());
        check("w30e-se-" + s.tag() + "-wordcount", se.wordCount() == s.nw(),
            "wordCount=" + se.wordCount());
        for (int i = 0; i < s.nr(); i++) {
          check("w30e-se-" + s.tag() + "-ref" + i, se.refAt(i) == refs[i], "ref mismatch");
        }
        for (int i = 0; i < s.nw(); i++) {
          check("w30e-se-" + s.tag() + "-word" + i, se.wordAt(i) == words[i], "word mismatch");
        }
        // Execute on the Dispatcher: the body validates every lane.
        Fiber f = fiber();
        if (!f.reserve(2, 4)) {
          check("w30e-se-" + s.tag() + "-reserve", false, f.faultMessage());
          continue;
        }
        f.pushInfo(Stop.frame(0, 1));
        EnterThunk boot = new EnterThunk(se, "w30e-se-boot-" + s.tag());
        f.next = boot.entry();
        int status = Dispatcher.run(f);
        while (status == Abi.YIELD) {
          status = Dispatcher.run(f);
        }
        check("w30e-se-" + s.tag() + "-done", status == Abi.DONE && body.ran && f.r[0] == marker,
            "status=" + status + " fault=" + f.faultMessage());
        // Entering cleared every captured lane.
        check("w30e-se-" + s.tag() + "-cleared-refs",
            se.refCount() == 0 && se.refs().length == 0,
            "refCount=" + se.refCount());
        check("w30e-se-" + s.tag() + "-cleared-words",
            se.wordCount() == 0 && se.words().length == 0,
            "wordCount=" + se.wordCount());
        if (s.nw() > 0) {
          boolean threw = false;
          try {
            se.wordAt(0);
          } catch (IndexOutOfBoundsException expected) {
            threw = true;
          }
          check("w30e-se-" + s.tag() + "-word-cleared-throws", threw, "wordAt(0) must throw");
        }
        if (s.nr() > 0) {
          boolean threw = false;
          try {
            se.refAt(0);
          } catch (IndexOutOfBoundsException expected) {
            threw = true;
          }
          check("w30e-se-" + s.tag() + "-ref-cleared-throws", threw, "refAt(0) must throw");
        }
      } catch (Throwable t) {
        check("w30e-se-" + s.tag() + "-no-throw", false, String.valueOf(t));
      }
    }
  }

  // ------------------------------------------------------------ compiled leg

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
    return new Ident(name, "e", "u", null, "l", name, null, -1);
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

  private static Binder refBinder(String name) {
    return new Binder(lid(name), List.of(Rep.LIFTED), false);
  }

  private static Binder wordBinder(String name) {
    return new Binder(lid(name), List.of(Rep.INT), false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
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
            throw new IllegalStateException("refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  private static Doc seProbeDoc() {
    List<Bind> binds = new ArrayList<>();
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    List<FlatShape> all = new ArrayList<>(FLAT_SHAPES);
    all.add(new FlatShape("31", 3, 1, null));
    int tag = 1;
    for (FlatShape s : all) {
      // The (0,0) shape captures nothing, so the entry takes an uncaptured
      // pad formal (top-level zero-arg closures are refused) and the helper
      // takes one word fed by a literal call arg.
      boolean is00 = s.tag().equals("00");
      List<String> words = new ArrayList<>();
      List<String> refs = new ArrayList<>();
      for (int i = 0; i < s.nw(); i++) {
        words.add("w" + s.tag() + "_" + i);
      }
      for (int i = 0; i < s.nr(); i++) {
        refs.add("r" + s.tag() + "_" + i);
      }
      Ident boxId = conIdent("Box" + s.tag());
      List<Rep> fieldReps = new ArrayList<>();
      for (int i = 0; i < s.nw(); i++) {
        fieldReps.add(Rep.INT);
      }
      for (int i = 0; i < s.nr(); i++) {
        fieldReps.add(Rep.LIFTED);
      }
      if (is00) {
        fieldReps.add(Rep.INT);
      }
      ctors.put(boxId.key(),
          new Constructor(boxId, null, tag++, fieldReps.size(), fieldReps, null));
      // Helper packs every capture into the constructor.
      List<Binder> hFormals = new ArrayList<>();
      List<Arg> hArgs = new ArrayList<>();
      for (String w : words) {
        hFormals.add(wordBinder(w));
        hArgs.add(new VarArg(lid(w)));
      }
      for (String r : refs) {
        hFormals.add(refBinder(r));
        hArgs.add(new VarArg(lid(r)));
      }
      if (is00) {
        hFormals.add(wordBinder("q00"));
        hArgs.add(new VarArg(lid("q00")));
      }
      Ident hId = gid("h" + s.tag());
      binds.add(new Bind(new Binder(hId, List.of(Rep.LIFTED), true),
          new Closure("reentrant", "", List.of(), hFormals,
              new ConE(boxId, hArgs, List.of()), List.of(Rep.LIFTED), false)));
      // Forwarding helper: Tier-2 speculation inlines one call level, so the
      // thunk calls through this forwarder (the inlined tree stays a call
      // and the thunk keeps its allocation); the packer below still builds
      // the exact expected constructor at runtime.
      Ident gId = gid("g" + s.tag());
      List<Arg> fwdArgs = new ArrayList<>(hArgs);
      binds.add(new Bind(new Binder(gId, List.of(Rep.LIFTED), true),
          new Closure("reentrant", "", List.of(), hFormals,
              new App(hId, fwdArgs), List.of(Rep.LIFTED), false)));
      // Probe entry: single-entry let over the helper call, forced once.
      String tName = "t" + s.tag();
      List<Ident> free = new ArrayList<>();
      for (String w : words) {
        free.add(lid(w));
      }
      for (String r : refs) {
        free.add(lid(r));
      }
      List<Arg> callArgs = new ArrayList<>();
      for (Ident v : free) {
        callArgs.add(new VarArg(v));
      }
      if (is00) {
        callArgs.add(new LitArg(intLit("7")));
      }
      Bind thunk = new Bind(new Binder(lid(tName), List.of(Rep.LIFTED), false),
          new Closure("single-entry", "", free, List.of(),
              new App(gId, callArgs), null, false));
      Ident xB = lid("x" + s.tag());
      List<Binder> eFormals = new ArrayList<>();
      for (String w : words) {
        eFormals.add(wordBinder(w));
      }
      for (String r : refs) {
        eFormals.add(refBinder(r));
      }
      if (is00) {
        eFormals.add(wordBinder("pad00"));
      }
      Expr use = new CaseE(new App(lid(tName), List.of()),
          new Binder(xB, List.of(Rep.LIFTED), false),
          new AltType("alg", 1, null, Rep.LIFTED),
          List.of(new Alt("default", null, null, List.of(), new App(xB, List.of()))));
      binds.add(new Bind(new Binder(gid("runSe" + s.tag()), List.of(Rep.LIFTED), true),
          new Closure("reentrant", "", List.of(), eFormals,
              new LetE(false, false, List.of(thunk), use), List.of(Rep.LIFTED), false)));
    }
    return new Doc("u", "M", List.of(), List.of(new BindGroup(true, binds)), ctors,
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private record MethodScan(String name, java.util.Set<String> thunkFactories,
      long newarrays, long anewarrays) {}

  private static List<MethodScan> scanMethods(byte[] bytes) throws Exception {
    List<MethodScan> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      java.util.Set<String> factories = new java.util.HashSet<>();
      long na = 0;
      long ana = 0;
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals("ghcjvm/rts/Thunk")
            && inv.method().name().stringValue().startsWith("singleEntry")) {
          factories.add(inv.method().name().stringValue());
        }
        if (el instanceof Instruction i && i.opcode() == Opcode.NEWARRAY) {
          na++;
        }
        if (el instanceof Instruction i && i.opcode() == Opcode.ANEWARRAY) {
          ana++;
        }
      }
      if (!factories.isEmpty() || na > 0 || ana > 0) {
        out.add(new MethodScan(m.methodName().stringValue(), factories, na, ana));
      }
    }
    return out;
  }

  private static void flatCompiled() {
    // One module, eleven probes: ten flat shapes plus the wide (3,1) shape.
    List<FlatShape> all = new ArrayList<>(FLAT_SHAPES);
    all.add(new FlatShape("31", 3, 1, null));
    Map<String, String> flatFactory = Map.of(
        "00", "singleEntryOf0",
        "01", "singleEntryOfRef1",
        "02", "singleEntryOfRef2",
        "03", "singleEntryOfRef3",
        "10", "singleEntryOfWord1",
        "20", "singleEntryOfWord2",
        "11", "singleEntryOfWord1Ref1",
        "12", "singleEntryOfWord1Ref2",
        "21", "singleEntryOfWord2Ref1",
        "22", "singleEntryOfWord2Ref2");
    Compiled c;
    try {
      c = compileDoc(seProbeDoc());
    } catch (Throwable t) {
      check("w30e-se-compiled-compiles", false, String.valueOf(t));
      return;
    }
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w30e-se-compiled-loader", true, "");
    } catch (Loader.Rejected rej) {
      check("w30e-se-compiled-loader", false, String.valueOf(rej));
    }
    List<MethodScan> scans;
    try {
      scans = scanMethods(c.bytes());
    } catch (Throwable t) {
      check("w30e-se-compiled-scan", false, String.valueOf(t));
      return;
    }
    for (FlatShape s : FLAT_SHAPES) {
      String factory = flatFactory.get(s.tag());
      List<MethodScan> hits = new ArrayList<>();
      for (MethodScan ms : scans) {
        if (ms.thunkFactories().contains(factory)) {
          hits.add(ms);
        }
      }
      check("w30e-se-" + s.tag() + "-emits-" + factory, hits.size() == 1,
          "emitted in " + hits.size() + " methods");
      for (MethodScan ms : hits) {
        check("w30e-se-" + s.tag() + "-no-newarray",
            ms.newarrays() == 0 && ms.anewarrays() == 0,
            "newarray=" + ms.newarrays() + " anewarray=" + ms.anewarrays() + " in " + ms.name());
      }
    }
    // The wide (3,1) shape keeps the general array-building factory.
    List<MethodScan> wide = new ArrayList<>();
    for (MethodScan ms : scans) {
      if (ms.thunkFactories().contains("singleEntry")) {
        wide.add(ms);
      }
    }
    check("w30e-se-31-general", wide.size() == 1, "general factory in " + wide.size());
    // Link every probe and run it on the Dispatcher with exact lanes.
    Linker linker;
    try {
      Map<String, byte[]> files = new LinkedHashMap<>();
      files.put(c.cg().className + ".class", c.bytes());
      files.put(c.cg().className + ".link.json",
          c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
      linker = new Linker(files);
    } catch (Throwable t) {
      check("w30e-se-compiled-linker", false, String.valueOf(t));
      return;
    }
    for (FlatShape s : all) {
      try {
        // The (0,0) probe takes an uncaptured pad word; its helper packs the
        // literal 7, so the expected value differs from the captures.
        boolean is00 = s.tag().equals("00");
        List<String> argReps = new ArrayList<>();
        for (int i = 0; i < s.nw(); i++) {
          argReps.add("int");
        }
        for (int i = 0; i < s.nr(); i++) {
          argReps.add("lifted");
        }
        if (is00) {
          argReps.add("int");
        }
        Info entry = linker.link("M", "runSe" + s.tag(), argReps.size(), argReps,
            List.of("lifted"));
        long[] words = shapeWords(s.nw(), 500L);
        Object[] refs = new Object[s.nr()];
        for (int i = 0; i < refs.length; i++) {
          refs[i] = Con.of0(700 + i);
        }
        long[] inWords = is00 ? new long[] {999L} : words;
        long[] expWords = is00 ? new long[] {7L} : words;
        Scheduler sched = new Scheduler(1);
        Fiber f = sched.newFiber(0);
        if (!f.reserve(inWords.length + 2, refs.length + 2)) {
          check("w30e-se-" + s.tag() + "-exec-reserve", false, f.faultMessage());
          continue;
        }
        f.pushInfo(Stop.frame(0, 1));
        for (int i = 0; i < inWords.length; i++) {
          f.w[i] = inWords[i];
        }
        for (int i = 0; i < refs.length; i++) {
          f.r[i] = refs[i];
        }
        f.next = entry;
        int status = Abi.YIELD;
        int yields = 0;
        while (status == Abi.YIELD) {
          status = Dispatcher.run(f);
          if (status == Abi.YIELD && ++yields > 10) {
            break;
          }
        }
        boolean lanesOk = false;
        String detail = "status=" + status + " fault=" + f.faultMessage() + " r0=" + f.r[0];
        if (status == Abi.DONE && f.r[0] instanceof Con got) {
          lanesOk = got.wordCount() == expWords.length && got.refCount() == refs.length;
          for (int i = 0; lanesOk && i < expWords.length; i++) {
            lanesOk = got.word(i) == expWords[i];
          }
          for (int i = 0; lanesOk && i < refs.length; i++) {
            lanesOk = got.ref(i) == refs[i];
          }
        }
        check("w30e-se-" + s.tag() + "-exec", status == Abi.DONE && lanesOk, detail);
      } catch (Throwable t) {
        check("w30e-se-" + s.tag() + "-exec", false, String.valueOf(t));
      }
    }
  }
}
