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
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.StreamFoldFusionPass;
import ghcjvm.rts.Abi;
import ghcjvm.rts.AotWarmupMain;
import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.JvmDirectSupport;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.MallocOps;
import ghcjvm.rts.Json;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 29G acceptance: FFI/show fast paths plus ThreadId# atomics.
 *
 * <p>Covers the four Wave 29G slices end to end: (1) the Slice 1
 * {@code $jvmDirect} thunk-peek recovery for {@code integerMod} and
 * {@code integerPowInt} (lazy operand on call 0 forces cleanly with no
 * cooldown; genuine div-by-zero / negative-exponent bailouts arm the
 * cooldown only after the 8-strike thunk streak); (2) the Slice 2
 * {@code BigNatOps} decimal fast path plus the trained show tile
 * ({@code integerToStringBytes} differential, {@code trainBigNatOps},
 * {@code sff_show_loop} + {@code sff_show_tile} {@code $jvmDirect}
 * emission and digit-sum parity); (3) the Slice 3 foreign join tile
 * ({@code outline-join-foreign-tile} on the real downcall fixture,
 * {@code sff_jtile} emission, no tiling of non-foreign
 * {@code $jvmDirect} loops, and synthetic stepped execution proving
 * exact call counts); (4) the Slice 4 {@code ThreadId#} legs (generic
 * {@code elem} over {@code $fEqThreadId} on the real enumerate fixture —
 * the overfit {@code elem-threadid} rule committed off and deleted — plus
 * {@code $jvmDirect} {@code cmp_thread} / {@code rts_getThreadId}
 * parity with lazy-thunk recovery on real RTS fibers).
 */
public final class Wave29GFfiShowAndThreadCheck {
  static int passed;
  static int total;

  static void ok(String name) {
    total++;
    passed++;
    System.out.println("ok - " + name);
  }

  static void check(boolean cond, String name, String detail) {
    total++;
    if (!cond) {
      throw new AssertionError("FAILED: " + name + " :: " + detail);
    }
    passed++;
    System.out.println("ok - " + name);
  }

  static void fail(String name, String detail) {
    total++;
    throw new AssertionError("FAILED: " + name + " :: " + detail);
  }

  static Path firstExisting(String... candidates) throws Exception {
    for (String c : candidates) {
      Path p = Paths.get(c);
      if (Files.exists(p)) {
        return p;
      }
    }
    fail("inputs", "missing candidate " + String.join(" / ", candidates));
    throw new AssertionError("unreachable");
  }

  static Path workDir(String tag) throws Exception {
    Path w = Files.createTempDirectory(tag);
    w.toFile().deleteOnExit();
    return w;
  }

  static String BOOT_DOCS;
  static String CLOSURE_DOCS;
  static String BOOT_JAR;

  // Shared synth-doc and runtime builders.

  static final Info INFO_IS = Info.constructor("W29G" + ":IS", 1, new byte[] {Abi.REP_INT});
  static final Info INFO_IP = Info.constructor("W29G" + ":IP", 2, new byte[] {Abi.REP_REF});
  static final Info INFO_IN = Info.constructor("W29G" + ":IN", 3, new byte[] {Abi.REP_REF});
  static final Info INFO_TRUE = Info.constructor("W29G" + ":True", 2, new byte[0]);
  static final Info INFO_FALSE = Info.constructor("W29G" + ":False", 1, new byte[0]);
  static final Info INFO_CONS =
      Info.constructor("W29G" + ":Cons", 2, new byte[] {Abi.REP_REF, Abi.REP_REF});
  static final Info INFO_NIL = Info.constructor("W29G" + ":Nil", 1, new byte[0]);
  static final Info INFO_TID = Info.constructor("W29G" + ":ThreadId", 1, new byte[] {Abi.REP_REF});

  static Fiber intFiber() {
    return new Fiber(1000, 1000, false);
  }

  static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 63) {
      return new Con.W1(INFO_IS, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(INFO_IP, BigNatOps.fromBigInteger(v));
    }
    return new Con.R1(INFO_IN, BigNatOps.fromBigInteger(v.negate()));
  }

  static BigInteger decodeInteger(Object o) {
    if (o instanceof Con.W1 w) {
      return BigInteger.valueOf(w.w0);
    }
    if (o instanceof Con.R1 rc && rc.r0 instanceof ghcjvm.rts.ByteArray ba) {
      BigInteger mag = BigNatOps.toBigInteger(ba);
      return rc.info.tag == 2 ? mag : mag.negate();
    }
    throw new IllegalArgumentException("not an Integer con: " + o);
  }

  static BigInteger floorMod(BigInteger a, BigInteger b) {
    BigInteger[] qr = a.divideAndRemainder(b);
    if (qr[1].signum() != 0 && ((qr[1].signum() < 0) != (b.signum() < 0))) {
      qr[1] = qr[1].add(b);
    }
    return qr[1];
  }

  /** Unevaluated-thunk carrier: never run by a refusing helper. */
  static final class LazyIntThunk extends ghcjvm.rts.Code {
    final Info self;
    final Object payload;
    LazyIntThunk(Object payload) {
      this.self = Info.thunk(this, 0, "w29gLazy");
      this.payload = payload;
    }

    @Override
    public Info info(int label) {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = payload;
      return Abi.RETURN;
    }
  }

  /** Bottom carrier: forcing it fails the run, so DONE proves no forcing. */
  static final class ThrowThunk extends ghcjvm.rts.Code {
    final Info self;
    ThrowThunk() {
      this.self = Info.thunk(this, 0, "w29gThrow");
    }

    @Override
    public Info info(int label) {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("w29g: bottom thunk forced");
    }
  }

  static Ident sloId(String mod, String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", mod);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "w29g");
    return new Ident(Json.render(m), "binding", "w29g", mod, "v", name, null, -1);
  }

  static Binder sloBinder(String mod, String name, int ord, List<Rep> reps) {
    return new Binder(sloId(mod, name, ord), reps, false);
  }

  static Ident locId(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  static Binder locBinder(String name, int ord, Rep rep) {
    return new Binder(locId(name, ord), List.of(rep), false);
  }

  static Ident extFunId(String mod, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", mod);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "binding", "ghc-internal", mod, "v", name, null, -1);
  }

  static Ident wCon(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "GHC.Internal.Types");
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "constructor", "ghc-internal", "GHC.Internal.Types",
        "d", name, null, -1);
  }

  static Ident wTy(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", "GHC.Internal.Types");
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "tycon", "ghc-internal", "GHC.Internal.Types",
        "t", name, null, -1);
  }

  static External extFun(String mod, String name, int arity, List<Rep> reps) {
    return new External(extFunId(mod, name), arity, "function", "other", reps, false);
  }

  static Lit intL(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  static AltType primAlt(Rep rep) {
    return new AltType("prim", 0, null, rep);
  }

  static void withProperty(String key, String value, RunnableWithException body)
      throws Exception {
    String prev = System.getProperty(key);
    if (value == null) {
      System.clearProperty(key);
    } else {
      System.setProperty(key, value);
    }
    try {
      body.run();
    } finally {
      if (prev == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, prev);
      }
    }
  }

  interface RunnableWithException {
    void run() throws Exception;
  }

  static Map<String, byte[]> cachedBootEntries;

  static Map<String, byte[]> jarEntries(Path jar) throws Exception {
    Map<String, byte[]> entries = new LinkedHashMap<>();
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
      var en = jf.entries();
      while (en.hasMoreElements()) {
        var e = en.nextElement();
        if (!e.isDirectory()
            && (e.getName().endsWith(".class") || e.getName().endsWith(".link.json"))) {
          try (var in = jf.getInputStream(e)) {
            entries.put(e.getName(), in.readAllBytes());
          }
        }
      }
    }
    return entries;
  }

  static Map<String, byte[]> withBoot(Map<String, byte[]> app, String bootJar) throws Exception {
    if (cachedBootEntries == null) {
      Map<String, byte[]> boot = new LinkedHashMap<>();
      try (java.util.jar.JarFile jf = new java.util.jar.JarFile(Path.of(bootJar).toFile())) {
        var en = jf.entries();
        while (en.hasMoreElements()) {
          var e = en.nextElement();
          if (!e.isDirectory() && !e.getName().startsWith("META-INF/")) {
            try (var in = jf.getInputStream(e)) {
              boot.putIfAbsent(e.getName(), in.readAllBytes());
            }
          }
        }
      }
      cachedBootEntries = boot;
    }
    Map<String, byte[]> merged = new LinkedHashMap<>(cachedBootEntries);
    merged.putAll(app);
    return merged;
  }

  static String latin(Map<String, byte[]> entries, String entry) {
    return new String(entries.get(entry), StandardCharsets.ISO_8859_1);
  }

  static List<String> directMethods(Map<String, byte[]> entries, String entry) throws Exception {
    List<String> out = new ArrayList<>();
    var cf = ClassFile.of().parse(entries.get(entry));
    for (var m : cf.methods()) {
      String name = m.methodName().stringValue();
      if (name.contains("$jvmDirect")) {
        out.add(name);
      }
    }
    return out;
  }

  static List<String> sdirectMethods(Map<String, byte[]> entries, String entry) throws Exception {
    List<String> out = new ArrayList<>();
    var cf = ClassFile.of().parse(entries.get(entry));
    for (var m : cf.methods()) {
      String name = m.methodName().stringValue();
      if (name.contains("$sdirect")) {
        out.add(name);
      }
    }
    return out;
  }

  @SuppressWarnings("unchecked")
  static Map<String, Object> linkManifest(Map<String, byte[]> entries, String entry)
      throws Exception {
    String linkEntry = entry.substring(0, entry.length() - ".class".length()) + ".link.json";
    byte[] raw = entries.get(linkEntry);
    if (raw == null) {
      return Map.of();
    }
    return (Map<String, Object>) (Map<String, ?>) ghcjvm.rts.Json.parse(raw);
  }

  static Map<String, String> manifestDirects(Map<String, Object> manifest) {
    Map<String, String> out = new LinkedHashMap<>();
    Object workers = manifest.get("workers");
    if (!(workers instanceof Map<?, ?> wm)) {
      return out;
    }
    for (var e : wm.entrySet()) {
      if (e.getValue() instanceof Map<?, ?> rec) {
        Object direct = rec.get("direct");
        if (direct != null) {
          out.put(String.valueOf(e.getKey()), String.valueOf(direct));
        }
      }
    }
    return out;
  }

  // Slice 1: $jvmDirect thunk-peek recovery for integerMod / integerPowInt.

  static final List<BigInteger> MOD_VEC = List.of(
      BigInteger.ZERO, BigInteger.ONE, BigInteger.TWO,
      BigInteger.valueOf(-1), BigInteger.valueOf(-7),
      BigInteger.valueOf(100), BigInteger.valueOf(-100),
      BigInteger.TWO.pow(64), BigInteger.TWO.pow(64).add(BigInteger.ONE),
      BigInteger.TWO.pow(128).subtract(BigInteger.ONE),
      BigInteger.TWO.pow(256).add(BigInteger.valueOf(12345)),
      BigInteger.TWO.pow(4096).add(BigInteger.valueOf(7)),
      BigInteger.TWO.pow(4096).add(BigInteger.valueOf(7)).negate());

  static void slice1ThunkRecovery() throws Exception {
    BigNatOps.cacheIntegerInfos(INFO_IS, INFO_IP, INFO_IN);
    Fiber f = intFiber();
    for (BigInteger a : MOD_VEC) {
      for (BigInteger b : MOD_VEC) {
        if (b.signum() == 0) {
          check(BigNatOps.integerModDirect(f, conInteger(a), conInteger(b)) == null,
              "s1-moddiv0-refuses", "a=" + a + " b=" + b);
          continue;
        }
        Con got = BigNatOps.integerModDirect(f, conInteger(a), conInteger(b));
        check(got != null && decodeInteger(got).equals(floorMod(a, b)),
            "s1-mod-parity", "a=" + a + " b=" + b);
      }
      for (int e : new int[] {0, 1, 2, 3, 31, 64}) {
        Con got = BigNatOps.integerPowIntDirect(f, conInteger(a), e);
        check(got != null && decodeInteger(got).equals(a.pow(e)),
            "s1-pow-parity", "a=" + a + " e=" + e);
      }
      check(BigNatOps.integerPowIntDirect(f, conInteger(a), -1) == null,
          "s1-powneg-refuses", "a=" + a);
    }
    Object lazyMod = new Thunk(new LazyIntThunk(conInteger(BigInteger.valueOf(100))).self);
    check(BigNatOps.integerModDirect(f, lazyMod, conInteger(BigInteger.valueOf(7))) == null,
        "s1-modlazy-refuses", "thunk operand must refuse cleanly");
    Object lazyPow = new Thunk(new LazyIntThunk(conInteger(BigInteger.TWO)).self);
    check(BigNatOps.integerPowIntDirect(f, lazyPow, 10) == null,
        "s1-powlazy-refuses", "thunk base must refuse cleanly");
    check(f.jvmDirectCooldown == 0, "s1-helper-nocooldown",
        "cooldown=" + f.jvmDirectCooldown);
    Fiber g = intFiber();
    for (int i = 0; i < 7; i++) {
      JvmDirectSupport.abortThunkPeek(g);
    }
    check(g.jvmDirectCooldown == 0, "s1-streak7-nocooldown",
        "cooldown=" + g.jvmDirectCooldown);
    JvmDirectSupport.abortThunkPeek(g);
    check(g.jvmDirectCooldown == JvmDirectSupport.ABORT_COOLDOWN, "s1-streak8-arms",
        "cooldown=" + g.jvmDirectCooldown);
    ok("s1-thunk-recovery");
  }

  static Doc modPowDoc() {
    String mod = "W29GM";
    Ident modFun = extFunId("GHC.Internal.Bignum.Integer", "integerMod");
    Ident addFun = extFunId("GHC.Internal.Bignum.Integer", "integerAdd");
    Ident powFun = extFunId("GHC.Internal.Real", "$w$spowImpl1");
    Ident nilCon = wCon("[]");
    Ident consCon = wCon(":");
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(nilCon.key(), new Constructor(nilCon, wTy("List"), 1, 0, List.of(), null));
    ctors.put(consCon.key(), new Constructor(consCon, wTy("List"), 2, 2,
        List.of(Rep.LIFTED, Rep.LIFTED), null));
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(wTy("List").key(),
        new TyConEntry(wTy("List"), List.of(nilCon, consCon), List.of(1, 2)));
    Map<String, External> exts = new LinkedHashMap<>();
    exts.put(modFun.key(), extFun("GHC.Internal.Bignum.Integer", "integerMod", 2,
        List.of(Rep.LIFTED)));
    exts.put(addFun.key(), extFun("GHC.Internal.Bignum.Integer", "integerAdd", 2,
        List.of(Rep.LIFTED)));
    exts.put(powFun.key(), extFun("GHC.Internal.Real", "$w$spowImpl1", 2,
        List.of(Rep.LIFTED)));
    Ident loopModId = sloId(mod, "loopMod", 20);
    Ident loopPowId = sloId(mod, "loopPow", 21);
    Ident mn = locId("mn", 22);
    Ident ma = locId("ma", 23);
    Ident mb = locId("mb", 24);
    Ident mn1 = locId("mn1", 26);
    Ident mtst = locId("mtst", 27);
    Expr loopModStep = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(mn), new LitArg(intL("1"))),
            List.of(Rep.INT), null),
        new Binder(mn1, List.of(Rep.INT), false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new App(loopModId,
                List.of(new VarArg(mn1), new VarArg(ma), new VarArg(mb))))));
    Expr loopModBody = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(mn), new LitArg(intL("0"))),
            List.of(Rep.INT), null),
        new Binder(mtst, List.of(Rep.INT), false), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intL("1"), List.of(),
                new App(modFun, List.of(new VarArg(ma), new VarArg(mb)))),
            new Alt("default", null, null, List.of(), loopModStep)));
    Closure loopModCl = new Closure("reentrant", "none", List.of(),
        List.of(locBinder("mn", 22, Rep.INT), locBinder("ma", 23, Rep.LIFTED),
            locBinder("mb", 24, Rep.LIFTED)),
        loopModBody, List.of(Rep.LIFTED), false);

    Ident pn = locId("pn", 28);
    Ident pbase = locId("pbase", 29);
    Ident pexp = locId("pexp", 30);
    Ident pn1 = locId("pn1", 32);
    Ident ptst = locId("ptst", 33);
    Expr loopPowStep = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(pn), new LitArg(intL("1"))),
            List.of(Rep.INT), null),
        new Binder(pn1, List.of(Rep.INT), false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new App(loopPowId,
                List.of(new VarArg(pn1), new VarArg(pbase), new VarArg(pexp))))));
    Expr loopPowBody = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(pn), new LitArg(intL("0"))),
            List.of(Rep.INT), null),
        new Binder(ptst, List.of(Rep.INT), false), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intL("1"), List.of(),
                new App(powFun, List.of(new VarArg(pbase), new VarArg(pexp)))),
            new Alt("default", null, null, List.of(), loopPowStep)));
    Closure loopPowCl = new Closure("reentrant", "none", List.of(),
        List.of(locBinder("pn", 28, Rep.INT), locBinder("pbase", 29, Rep.LIFTED),
            locBinder("pexp", 30, Rep.INT)),
        loopPowBody, List.of(Rep.LIFTED), false);

    Ident a = locId("a", 0);
    Ident b = locId("b", 1);
    Expr modBody = new App(loopModId,
        List.of(new LitArg(intL("1")), new VarArg(a), new VarArg(b)));
    Closure modCl = new Closure("reentrant", "current", List.of(),
        List.of(locBinder("a", 0, Rep.LIFTED), locBinder("b", 1, Rep.LIFTED)),
        modBody, List.of(Rep.LIFTED), false);
    Ident base = locId("base", 2);
    Ident exp = locId("exp", 3);
    Expr powBody = new App(loopPowId,
        List.of(new LitArg(intL("1")), new VarArg(base), new VarArg(exp)));
    Closure powCl = new Closure("reentrant", "current", List.of(),
        List.of(locBinder("base", 2, Rep.LIFTED), locBinder("exp", 3, Rep.INT)),
        powBody, List.of(Rep.LIFTED), false);
    Ident lx = locId("lx", 6);
    Ident ly = locId("ly", 7);
    Ident lt = locId("lt", 8);
    Bind ltBind = new Bind(new Binder(lt, List.of(Rep.LIFTED), false),
        new Closure("updatable", "current", List.of(lx, ly), List.of(),
            new App(addFun, List.of(new VarArg(lx), new VarArg(ly))),
            List.of(Rep.LIFTED), false));
    Closure boxLazyCl = new Closure("reentrant", "current", List.of(),
        List.of(locBinder("lx", 6, Rep.LIFTED), locBinder("ly", 7, Rep.LIFTED)),
        new LetE(false, false, List.of(ltBind),
            new ConE(consCon, List.of(new VarArg(lt), new VarArg(lt)), List.of())),
        List.of(Rep.LIFTED), false);
    List<Item> binds = List.of(
        new BindGroup(true, List.of(
            new Bind(new Binder(loopModId, List.of(Rep.LIFTED), false), loopModCl),
            new Bind(new Binder(loopPowId, List.of(Rep.LIFTED), false), loopPowCl))),
        new BindGroup(false, List.of(
            new Bind(new Binder(sloId(mod, "runMod", 4), List.of(Rep.LIFTED), true), modCl),
            new Bind(new Binder(sloId(mod, "runPow", 5), List.of(Rep.LIFTED), true), powCl),
            new Bind(new Binder(sloId(mod, "boxLazySum", 9), List.of(Rep.LIFTED), true), boxLazyCl))));
    return new Doc("w29g", mod, List.of(), binds, ctors, tycons, exts,
        new Interface("29a10000000000000000000000000001", Map.of()));
  }

  static final class CallOut {
    int status;
    Object value;
    long cooldown;
    long streak;
    Throwable thrown;
  }

  static CallOut execEntry(Info info, Fiber f) {
    CallOut out = new CallOut();
    try {
      f.next = info;
      f.reserve(64, 64);
      f.pushInfo(Stop.frame(1, 0));
      int st = Abi.YIELD;
      int guard = 0;
      while (st == Abi.YIELD && guard++ < 100000) {
        st = Dispatcher.run(f);
      }
      out.status = st;
      out.value = st == Abi.DONE ? f.r[0] : null;
    } catch (Throwable t) {
      out.thrown = t;
      out.status = -1;
    }
    out.cooldown = f.jvmDirectCooldown;
    out.streak = f.jvmDirectThunkStreak;
    return out;
  }

  static Path compileDoc(Doc doc, String opt, Path work, String tag) throws Exception {
    Path json = work.resolve(tag + ".jstg.json");
    Files.writeString(json, Writer.write(doc));
    Path jar = work.resolve(tag + ".jar");
    List<String> argv = new ArrayList<>(List.of(
        "--opt-jstg=" + opt,
        "--jar", jar.toString(),
        "--boot-docs", BOOT_DOCS,
        "--boot-docs", CLOSURE_DOCS,
        json.toString()));
    int status = Main.run(argv.toArray(new String[0]));
    check(status == 0, tag + "-compile", "status=" + status);
    return jar;
  }

  static void slice1DirectRuntime() throws Exception {
    Path work = workDir("w29g-s1-");
    Doc doc = modPowDoc();
    JstgVerify.verify(doc);
    OptCtx ctx = new OptCtx(true, 4);
    JstgOpt.run(doc, "default", ctx);
    Path postJar = compileDoc(doc, "default", work, "post");
    final Path[] preJar = new Path[1];
    withProperty("ghcjvm.codegen.jvmDirect", "false",
        () -> preJar[0] = compileDoc(doc, "default", work, "pre"));
    Map<String, byte[]> post = withBoot(jarEntries(postJar), BOOT_JAR);
    Map<String, byte[]> pre = withBoot(jarEntries(preJar[0]), BOOT_JAR);
    String postEntry = post.keySet().stream()
        .filter(k -> k.endsWith("W29GM.class")).findFirst().orElseThrow();
    String preEntry = pre.keySet().stream()
        .filter(k -> k.endsWith("W29GM.class")).findFirst().orElseThrow();
    for (String e : new String[] {postEntry, preEntry}) {
      Map<String, byte[]> m = e.equals(postEntry) ? post : pre;
      new Loader(Map.of(e.substring(0, e.length() - ".class".length()), m.get(e)))
          .verify(e.substring(0, e.length() - ".class".length()),
              e.substring(0, e.length() - ".class".length()));
    }
    check(latin(post, postEntry).contains("$jvmDirect"), "s1-post-direct",
        "no $jvmDirect in post build");
    Linker postLinker = new Linker(post);
    Info runMod = postLinker.link("W29GM", "runMod", 2,
        List.of("lifted", "lifted"), List.of("lifted"));
    Info runPow = postLinker.link("W29GM", "runPow", 2,
        List.of("lifted", "int"), List.of("lifted"));
    Info boxLazySum = postLinker.link("W29GM", "boxLazySum", 2,
        List.of("lifted", "lifted"), List.of("lifted"));
    Linker preLinker = new Linker(pre);
    Info preMod = preLinker.link("W29GM", "runMod", 2,
        List.of("lifted", "lifted"), List.of("lifted"));
    postLinker = null;
    preLinker = null;
    List<BigInteger> vals = List.of(BigInteger.valueOf(100), BigInteger.valueOf(-100),
        BigInteger.valueOf(7), BigInteger.valueOf(-7), BigInteger.valueOf(3),
        BigInteger.TWO.pow(130).add(BigInteger.valueOf(11)));
    Fiber fb = intFiber();
    fb.r[0] = conInteger(BigInteger.valueOf(99));
    fb.r[1] = conInteger(BigInteger.ONE);
    CallOut boxed = execEntry(boxLazySum, fb);
    check(boxed.status == Abi.DONE && boxed.value instanceof Con.R2,
        "s1-boxlazy", "status=" + boxed.status + " val=" + boxed.value);
    Object lazy = ((Con.R2) boxed.value).r0;
    check(lazy instanceof Thunk, "s1-lazy-is-thunk", "got " + lazy);
    Fiber fc = intFiber();
    fc.r[0] = lazy;
    fc.r[1] = conInteger(BigInteger.valueOf(7));
    CallOut first = execEntry(runMod, fc);
    check(first.status == Abi.DONE && first.thrown == null
        && decodeInteger(first.value).equals(BigInteger.valueOf(2)),
        "s1-call0-lazy", "status=" + first.status + " thrown=" + first.thrown);
    check(first.cooldown == 0, "s1-call0-nocooldown", "cooldown=" + first.cooldown);
    for (int i = 0; i < 19; i++) {
      BigInteger a = vals.get(i % vals.size());
      BigInteger b = vals.get((i + 1) % vals.size());
      Fiber f = intFiber();
      f.r[0] = conInteger(a);
      f.r[1] = conInteger(b);
      CallOut c = execEntry(runMod, f);
      check(c.status == Abi.DONE && decodeInteger(c.value).equals(floorMod(a, b)),
          "s1-modparity-" + i, "a=" + a + " b=" + b);
      check(c.cooldown == 0, "s1-modnocool-" + i, "cooldown=" + c.cooldown);
      check(c.streak <= 1, "s1-modnostreak-" + i, "streak=" + c.streak);
      Fiber fp = intFiber();
      fp.r[0] = conInteger(a);
      fp.r[1] = conInteger(b);
      CallOut p = execEntry(preMod, fp);
      check(p.status == Abi.DONE && decodeInteger(p.value).equals(floorMod(a, b)),
          "s1-preparity-" + i, "a=" + a + " b=" + b);
    }
    for (int e : new int[] {0, 1, 2, 10}) {
      Fiber f = intFiber();
      f.r[0] = conInteger(BigInteger.valueOf(3));
      f.w[0] = e;
      CallOut c = execEntry(runPow, f);
      check(c.status == Abi.DONE
          && decodeInteger(c.value).equals(BigInteger.valueOf(3).pow(e)),
          "s1-powparity-" + e, "status=" + c.status);
      check(c.cooldown == 0, "s1-pownocool-" + e, "cooldown=" + c.cooldown);
    }
    Fiber single = intFiber();
    single.r[0] = conInteger(BigInteger.valueOf(5));
    single.r[1] = conInteger(BigInteger.ZERO);
    execEntry(runMod, single);
    check(single.jvmDirectCooldown == 0, "s1-div0single-nocool",
        "cooldown=" + single.jvmDirectCooldown);
    Fiber multi = intFiber();
    for (int i = 0; i < 8; i++) {
      multi.r[0] = conInteger(BigInteger.valueOf(5));
      multi.r[1] = conInteger(BigInteger.ZERO);
      execEntry(runMod, multi);
    }
    check(multi.jvmDirectCooldown > 0, "s1-div0x8-arms",
        "cooldown=" + multi.jvmDirectCooldown);
    Fiber negs = intFiber();
    for (int i = 0; i < 8; i++) {
      negs.r[0] = conInteger(BigInteger.valueOf(5));
      negs.w[0] = -3;
      execEntry(runPow, negs);
    }
    check(negs.jvmDirectCooldown > 0, "s1-negexpx8-arms",
        "cooldown=" + negs.jvmDirectCooldown);
    ok("s1-direct-runtime");
  }

  // Slice 2: BigNat decimal fast path + trained show tile.

  static List<BigInteger> showVec(int limbs, long seed) {
    List<BigInteger> out = new ArrayList<>();
    if (limbs == 0) {
      out.add(BigInteger.ZERO);
      return out;
    }
    BigInteger lo = BigInteger.TWO.pow(64 * (limbs - 1));
    BigInteger hi = BigInteger.TWO.pow(64 * limbs).subtract(BigInteger.ONE);
    out.add(lo);
    out.add(lo.add(BigInteger.ONE));
    out.add(hi);
    out.add(hi.subtract(BigInteger.valueOf(seed)));
    return out;
  }

  static void slice2DecimalBytesDifferential() throws Exception {
    BigNatOps.cacheIntegerInfos(INFO_IS, INFO_IP, INFO_IN);
    int[] limbs = {0, 1, 2, 3, 4, 31, 32, 64, 65, 127, 128, 256, 257};
    for (int l : limbs) {
      long seed = l == 65 ? 12345L : 7L;
      for (BigInteger v : showVec(l, seed)) {
        for (BigInteger w : new BigInteger[] {v, v.negate()}) {
          byte[] got = BigNatOps.integerToStringBytes(conInteger(w), 65536);
          byte[] want = w.toString().getBytes(StandardCharsets.US_ASCII);
          check(got != null && java.util.Arrays.equals(got, want),
              "s2-showbytes",
              "limbs=" + l + " v=" + (w.bitLength() > 70 ? w.bitLength() + "b" : w));
        }
      }
    }
    check(AotWarmupMain.trainBigNatOps(256) == 1, "s2-train256", "train must return 1");
    ok("s2-decimal-differential");
  }

  static Doc buildShow29Doc() {
    String sm = "W29GS";
    String su = "w29g";
    Ident charCon = wCon("C#");
    Ident nilCon = wCon("[]");
    Ident consCon = wCon(":");
    Ident listTy = wTy("List");
    Ident charTy = wTy("Char");
    Ident showFun = extFunId("GHC.Internal.Show", "$fShowInteger_integerToString'");
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(wCon("C#").key(),
        new Constructor(wCon("C#"), wTy("Char"), 1, 1, List.of(Rep.WORD), null));
    ctors.put(wCon("[]").key(),
        new Constructor(wCon("[]"), wTy("List"), 1, 0, List.of(), null));
    ctors.put(wCon(":").key(), new Constructor(wCon(":"), wTy("List"), 2, 2,
        List.of(Rep.LIFTED, Rep.LIFTED), null));
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(wTy("List").key(),
        new TyConEntry(wTy("List"), List.of(wCon("[]"), wCon(":")), List.of(1, 2)));
    tycons.put(wTy("Char").key(),
        new TyConEntry(wTy("Char"), List.of(wCon("C#")), List.of(1)));
    Map<String, External> externals = new LinkedHashMap<>();
    externals.put(showFun.key(),
        new External(showFun, 2, "function", "other", List.of(Rep.LIFTED), false));
    Ident goId = locId("go", 100);
    Ident nId = locId("sn", 111);
    Ident nilId = locId("nil", 113);
    Ident lstId = locId("lst", 115);
    Ident accId = locId("sacc", 101);
    Ident xsId = locId("sxs", 102);
    Ident yId = locId("sy", 104);
    Ident ysId = locId("sys", 105);
    Ident chId = locId("sch", 107);
    AltType listAlt = new AltType("alg", 0, listTy, null);
    AltType charAlt = new AltType("alg", 0, charTy, null);
    Expr tailCall = new App(goId, List.of(
        new VarArg(locId("sa", 110)), new VarArg(ysId)));
    Expr addAcc = new CaseE(
        new OpE(primop("+#"),
            List.of(new VarArg(accId), new VarArg(locId("sd", 109))),
            List.of(Rep.INT), null),
        locBinder("sa", 110, Rep.INT), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), tailCall)));
    Expr sub48 = new CaseE(
        new OpE(primop("-#"),
            List.of(new VarArg(locId("so", 108)), new LitArg(intL("48"))),
            List.of(Rep.INT), null),
        locBinder("sd", 109, Rep.INT), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), addAcc)));
    Expr ordCh = new CaseE(
        new OpE(primop("ord#"), List.of(new VarArg(chId)), List.of(Rep.INT), null),
        locBinder("so", 108, Rep.INT), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), sub48)));
    Expr charRhs = new CaseE(new App(yId, List.of()), locBinder("scw", 106, Rep.LIFTED),
        charAlt,
        List.of(new Alt("data", charCon, null, List.of(locBinder("sch", 107, Rep.WORD)),
            ordCh)));
    Expr goBody = new CaseE(new App(xsId, List.of()), locBinder("sw", 103, Rep.LIFTED),
        listAlt,
        List.of(
            new Alt("data", nilCon, null, List.of(), new App(accId, List.of())),
            new Alt("data", consCon, null,
                List.of(locBinder("sy", 104, Rep.LIFTED),
                    locBinder("sys", 105, Rep.LIFTED)),
                charRhs)));
    Bind goBind = new Bind(new Binder(goId, List.of(Rep.LIFTED), false),
        new Closure("reentrant", "none", List.of(goId),
            List.of(locBinder("sacc", 101, Rep.INT),
                locBinder("sxs", 102, Rep.LIFTED)),
            goBody, List.of(Rep.INT), false));
    Bind nilBind = new Bind(new Binder(nilId, List.of(Rep.LIFTED), false),
        new ConRhs("none", nilCon, List.of(), List.of()));
    Bind lstBind = new Bind(new Binder(lstId, List.of(Rep.LIFTED), false),
        new Closure("updatable", "none", List.of(nId, nilId), List.of(),
            new App(showFun, List.of(new VarArg(nId), new VarArg(nilId))),
            List.of(Rep.LIFTED), false));
    Expr call = new App(goId,
        List.of(new LitArg(intL("0")), new VarArg(lstId)));
    Expr body = new LetE(false, false, List.of(nilBind),
        new LetE(false, false, List.of(lstBind), call));
    Bind entry = new Bind(
        new Binder(sloId(sm, "runShowSum29", 200), List.of(Rep.LIFTED), true),
        new Closure("reentrant", "none", List.of(), List.of(locBinder("sn", 111, Rep.LIFTED)),
            new LetE(false, true, List.of(goBind), body), List.of(Rep.INT), false));
    return new Doc(su, sm, List.of(), List.of(new BindGroup(false, List.of(entry))),
        ctors, tycons, externals,
        new Interface("29a20000000000000000000000000002", Map.of()));
  }

  static long digitSum(BigInteger v) {
    long s = 0;
    for (byte ch : v.toString().getBytes(StandardCharsets.US_ASCII)) {
      s += ch - '0';
    }
    return s;
  }

  static void slice2ShowEmissionAndRuntime(Path bsMain, Path bsHarness) throws Exception {
    Jstg.Doc raw = Reader.read(Files.readAllBytes(bsMain));
    OptCtx ctx = new OptCtx(true, 4);
    Jstg.Doc opt = JstgOpt.run(raw, "default", ctx);
    JstgVerify.verify(opt);
    check(ctx.statsFor("stream-fold").counters()
        .getOrDefault("rewrote/show-affine", 0L) >= 1L,
        "s2-showfold", "no show-affine rewrite");
    String text = Writer.write(opt);
    check(text.contains("foldByteArrayLinear#"),
        "s2-showtile-emitted", "missing fused foldByteArrayLinear#");
    Path work = workDir("w29g-s2-");
    withProperty("ghcjvm.allowUserFfi", "true", () -> {
      List<String> argv = new ArrayList<>(List.of(
          "--opt-jstg=default",
          "--jar", work.resolve("bs.jar").toString(),
          "--boot-docs", BOOT_DOCS,
          "--boot-docs", CLOSURE_DOCS,
          bsMain.toString(), bsHarness.toString()));
      check(Main.run(argv.toArray(new String[0])) == 0, "s2-bs-compile", "compile failed");
    });
    Map<String, byte[]> entries = withBoot(jarEntries(work.resolve("bs.jar")), BOOT_JAR);
    String mainEntry = entries.keySet().stream()
        .filter(k -> k.endsWith("/Main.class")).findFirst().orElseThrow();
    String cls = mainEntry.substring(0, mainEntry.length() - ".class".length());
    new Loader(Map.of(cls, entries.get(mainEntry))).verify(cls, cls);
    ClassFile.of().parse(entries.get(mainEntry));
    Map<String, String> directs = manifestDirects(linkManifest(entries, mainEntry));
    // Wave 28F Stage-3F caller-link evolution: $wlimb keeps its $sdirect worker
    // (manifest record + emitted method) but earns no $jvmDirect twin — its only
    // callers are the impure benchmark runners (CLI lookup/IO), so the
    // NO_ADMITTED_CALLER verdict correctly declines it. Value semantics still
    // ride the $sdirect/eager path (digit-sum legs below); the $jvmDirect twins
    // that must fire on this fixture are the fused show loops.
    check(directs.containsKey("$wlimb"), "s2-manifest-$wlimb",
        "missing $wlimb direct worker record keys=" + directs.keySet());
    String wlimbDirect = directs.get("$wlimb");
    check(wlimbDirect != null && wlimbDirect.endsWith("$sdirect"),
        "s2-wlimb-sdirect", "direct=" + wlimbDirect);
    check(sdirectMethods(entries, mainEntry).contains(wlimbDirect),
        "s2-wlimb-sdirect-emitted",
        "missing method " + wlimbDirect + " in " + mainEntry);
    check(directMethods(entries, mainEntry).stream()
        .noneMatch(m -> m.equals(wlimbDirect.replace("$sdirect", "$jvmDirect"))),
        "s2-wlimb-no-jvmdirect-twin",
        "caller-link evolution must leave $wlimb without a $jvmDirect twin");
    assertWorkerDirect(entries, mainEntry, directs, "sff_jloop", "s2");
    assertWorkerDirect(entries, mainEntry, directs, "sff_jloop_1", "s2");
    Doc showDoc = buildShow29Doc();
    JstgVerify.verify(showDoc);
    OptCtx sctx = new OptCtx(true, 4);
    Doc showOpt = JstgOpt.run(showDoc, "default", sctx);
    String stext = Writer.write(showOpt);
    check(stext.contains("foldByteArrayLinear#"),
        "s2-synthshow-emitted", "missing fused foldByteArrayLinear# in synth doc");
    Path showJar = compileDoc(showDoc, "default", work, "show");
    Map<String, byte[]> showEntries = withBoot(jarEntries(showJar), BOOT_JAR);
    String showEntry = showEntries.keySet().stream()
        .filter(k -> k.endsWith("W29GS.class")).findFirst().orElseThrow();
    String showCls = showEntry.substring(0, showEntry.length() - ".class".length());
    new Loader(Map.of(showCls, showEntries.get(showEntry))).verify(showCls, showCls);
    ClassFile.of().parse(showEntries.get(showEntry));
    Linker linker = new Linker(showEntries);
    Info runShow = linker.link("W29GS", "runShowSum29", 1,
        List.of("lifted"), List.of("int"));
    linker = null;
    List<BigInteger> vec = List.of(BigInteger.valueOf(7),
        BigInteger.valueOf(-42),
        BigInteger.TWO.pow(64).add(BigInteger.ONE),
        BigInteger.TWO.pow(128).subtract(BigInteger.ONE),
        BigInteger.TWO.pow(300).add(BigInteger.valueOf(999)));
    for (BigInteger v : vec) {
      Fiber f = intFiber();
      f.r[0] = conInteger(v);
      CallOut c = execEntry(runShow, f);
      check(c.status == Abi.DONE && f.w[0] == digitSum(v),
          "s2-digitsum", "v=" + (v.bitLength() > 70 ? v.bitLength() + "b" : v));
    }
    ok("s2-show-emission-and-runtime");
  }

  // Slice 3: foreign join tile + no tiling for pure $jvmDirect loops.

  static Ident mksoloId() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "GHC.Internal.Types");
    m.put("name", "MkSolo#");
    m.put("ns", "d");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "constructor", "ghc-internal", "GHC.Internal.Types",
        "d", "MkSolo#", null, -1);
  }

  static Ident voidTokId() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "GHC.Internal.Prim");
    m.put("name", "void#");
    m.put("ns", "v");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "binding", "ghc-internal", "GHC.Internal.Prim",
        "v", "void#", null, -1);
  }

  /**
   * Synthetic counted loop in the exact frontend join shape: a
   * {@code let-no-escape} join exit plus a self-recursive counter worker
   * whose step sequences one {@code getNumberOfProcessors} foreign call
   * (pure Java intercept, no native library) through a {@code multi} case
   * over {@code MkSolo#}. With {@code foreignStep} the pass must outline
   * the loop and tile it; without it the pure loop stays untiled.
   */
  static Doc buildJoinLoopDoc(String entry, boolean foreignStep) {
    String sm = "W29GJ";
    String su = "w29g";
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(mksoloId().key(),
        new Constructor(mksoloId(), wTy("Solo#"), 1, 1, null, "tuple"));
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(wTy("Solo#").key(),
        new TyConEntry(wTy("Solo#"), List.of(mksoloId()), List.of(1)));
    Map<String, External> exts = new LinkedHashMap<>();
    Ident voidTok = voidTokId();
    exts.put(voidTok.key(),
        new External(voidTok, 0, "absent", "other", List.of(), false));
    Ident jId = locId("j", 300);
    Ident goId = locId("go", 301);
    Ident pId = locId("r", 310);
    Ident idxId = locId("idx", 311);
    Ident accId = locId("acc", 312);
    Ident bndId = locId("bound", 313);
    Ident stepsId = locId("steps", 314);
    Ident wH = locId("wh", 315);
    Ident wF = locId("wf", 316);
    Ident w32 = locId("w32", 317);
    Ident wW = locId("w1", 318);
    Ident vV = locId("v", 319);
    Ident accP = locId("accp", 320);
    Ident idxP = locId("idxp", 321);
    Expr stepTail = new App(goId,
        List.of(new VarArg(idxP), new VarArg(accP), new VarArg(bndId)));
    Expr bumpIdx = new CaseE(
        new OpE(primop("+#"),
            List.of(new VarArg(idxId), new LitArg(intL("1"))),
            List.of(Rep.INT), null),
        new Binder(idxP, List.of(Rep.INT), false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), stepTail)));
    Expr bumpAcc = new CaseE(
        new OpE(primop("+#"),
            List.of(new VarArg(accId), new VarArg(vV)),
            List.of(Rep.INT), null),
        new Binder(accP, List.of(Rep.INT), false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), bumpIdx)));
    Expr getV = new CaseE(
        new OpE(primop("word2Int#"), List.of(new VarArg(wW)),
            List.of(Rep.INT), null),
        new Binder(vV, List.of(Rep.INT), false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), bumpAcc)));
    Expr getW = new CaseE(
        new OpE(primop("word32ToWord#"), List.of(new VarArg(w32)),
            List.of(Rep.WORD), null),
        new Binder(wW, List.of(Rep.WORD), false), primAlt(Rep.WORD),
        List.of(new Alt("default", null, null, List.of(), getV)));
    Expr stepInner;
    if (foreignStep) {
      Op gnp = new Op("foreign", "getNumberOfProcessors", null,
          "ccall", "unsafe", "static", true);
      stepInner = new CaseE(
          new OpE(gnp, List.of(new VarArg(voidTok)), List.of(Rep.WORD32), null),
          new Binder(wF, List.of(Rep.WORD32), false),
          new AltType("multi", 1, null, null),
          List.of(new Alt("data", mksoloId(), null,
              List.of(new Binder(w32, List.of(Rep.WORD32), false)), getW)));
    } else {
      // Pure step: acc + idx, so the oracle sum is n(n-1)/2 exactly.
      stepInner = new CaseE(
          new OpE(primop("+#"),
              List.of(new VarArg(accId), new VarArg(idxId)),
              List.of(Rep.INT), null),
          new Binder(accP, List.of(Rep.INT), false), primAlt(Rep.INT),
          List.of(new Alt("default", null, null, List.of(), bumpIdx)));
    }
    Expr header = new CaseE(
        new OpE(primop(">=#"),
            List.of(new VarArg(idxId), new VarArg(bndId)),
            List.of(Rep.INT), null),
        new Binder(wH, List.of(Rep.INT), false), primAlt(Rep.INT),
        List.of(
            new Alt("default", null, null, List.of(), stepInner),
            new Alt("lit", null, intL("1"), List.of(),
                new App(jId, List.of(new VarArg(accId))))));
    Closure jCl = new Closure("jumped-to", "none", List.of(),
        List.of(new Binder(pId, List.of(Rep.INT), false)),
        new App(pId, List.of()), List.of(Rep.INT), false);
    Closure goCl = new Closure("jumped-to", "none", List.of(goId, jId),
        List.of(new Binder(idxId, List.of(Rep.INT), false),
            new Binder(accId, List.of(Rep.INT), false),
            new Binder(bndId, List.of(Rep.INT), false)),
        header, List.of(Rep.INT), false);
    Expr callGo = new App(goId, List.of(new LitArg(intL("0")),
        new LitArg(intL("0")), new VarArg(stepsId)));
    Expr runBody = new LetE(true, false,
        List.of(new Bind(new Binder(jId, List.of(Rep.LIFTED), false), jCl)),
        new LetE(true, true,
            List.of(new Bind(new Binder(goId, List.of(Rep.LIFTED), false), goCl)),
            callGo));
    Bind runBind = new Bind(
        new Binder(sloId(sm, entry, 330), List.of(Rep.LIFTED), true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(stepsId, List.of(Rep.INT), false)),
            runBody, List.of(Rep.INT), false));
    return new Doc(su, sm, List.of(), List.of(new BindGroup(false, List.of(runBind))),
        ctors, tycons, exts,
        new Interface("29a30000000000000000000000000003", Map.of()));
  }

  static void slice3ForeignTile(Path ffiMain, Path ffiHarness, Path teMain) throws Exception {
    Jstg.Doc raw = Reader.read(Files.readAllBytes(ffiMain));
    OptCtx ctx = new OptCtx(true, 4);
    Jstg.Doc opt = JstgOpt.run(raw, "default", ctx);
    JstgVerify.verify(opt);
    check(ctx.statsFor("stream-fold").counters()
        .getOrDefault("rewrote/outline-join-foreign-tile", 0L) >= 2L,
        "s3-tile-count", "tile rewrites="
            + ctx.statsFor("stream-fold").counters()
                .getOrDefault("rewrote/outline-join-foreign-tile", 0L));
    String text = Writer.write(opt);
    check(text.contains("sff_jloop") && text.contains("sff_jtile"),
        "s3-tile-emitted", "missing sff_jloop/sff_jtile");
    Path work = workDir("w29g-s3-");
    withProperty("ghcjvm.allowUserFfi", "true", () -> {
      List<String> argv = new ArrayList<>(List.of(
          "--opt-jstg=default",
          "--jar", work.resolve("ffi.jar").toString(),
          "--boot-docs", BOOT_DOCS,
          "--boot-docs", CLOSURE_DOCS,
          ffiMain.toString(), ffiHarness.toString()));
      check(Main.run(argv.toArray(new String[0])) == 0, "s3-ffi-compile", "compile failed");
    });
    Map<String, byte[]> entries = withBoot(jarEntries(work.resolve("ffi.jar")), BOOT_JAR);
    String mainEntry = entries.keySet().stream()
        .filter(k -> k.endsWith("/Main.class")).findFirst().orElseThrow();
    String cls = mainEntry.substring(0, mainEntry.length() - ".class".length());
    new Loader(Map.of(cls, entries.get(mainEntry))).verify(cls, cls);
    ClassFile.of().parse(entries.get(mainEntry));
    Map<String, String> directs = manifestDirects(linkManifest(entries, mainEntry));
    check(directs.containsKey("sff_jloop"), "s3-jloop-direct",
        "sff_jloop missing from workers manifest");
    check(text.contains("sff_jtile"), "s3-jtile-binding", "sff_jtile missing from opt doc");
    Jstg.Doc teRaw = Reader.read(Files.readAllBytes(teMain));
    OptCtx teCtx = new OptCtx(true, 4);
    Jstg.Doc teOpt = JstgOpt.run(teRaw, "default", teCtx);
    String teText = Writer.write(teOpt);
    check(teText.contains("sff_jloop") && !teText.contains("sff_jtile"),
        "s3-pureloop-untiled", "non-foreign loop must not tile");
    ok("s3-foreign-tile");
  }

  static Info linkIntEntry(Map<String, byte[]> merged, String mod, String name) throws Exception {
    Linker linker = new Linker(merged);
    Info info = linker.link(mod, name, 1, List.of("int"), List.of("int"));
    linker = null;
    return info;
  }

  static void slice3SyntheticSteppedTile() throws Exception {
    Path work = workDir("w29g-s3t-");
    Doc doc = buildJoinLoopDoc("runTile", true);
    JstgVerify.verify(doc);
    OptCtx ctx = new OptCtx(true, 4);
    Doc opt = JstgOpt.run(doc, "default", ctx);
    JstgVerify.verify(opt);
    check(ctx.statsFor("stream-fold").counters()
        .getOrDefault("rewrote/outline-join-loop", 0L) >= 1L,
        "s3syn-outline", "no outline-join-loop");
    check(ctx.statsFor("stream-fold").counters()
        .getOrDefault("rewrote/outline-join-foreign-tile", 0L) >= 1L,
        "s3syn-tile", "no outline-join-foreign-tile");
    String text = Writer.write(opt);
    check(text.contains("sff_jloop") && text.contains("sff_jtile"),
        "s3syn-emitted", "missing sff_jloop/sff_jtile");
    final Path[] postJar = new Path[1];
    final Path[] preJar = new Path[1];
    withProperty("ghcjvm.allowUserFfi", "true", () -> {
      postJar[0] = compileDoc(doc, "default", work, "tilepost");
      withProperty("ghcjvm.codegen.jvmDirect", "false",
          () -> preJar[0] = compileDoc(doc, "none", work, "tilepre"));
    });
    Map<String, byte[]> post = withBoot(jarEntries(postJar[0]), BOOT_JAR);
    Map<String, byte[]> pre = withBoot(jarEntries(preJar[0]), BOOT_JAR);
    String postEntry = post.keySet().stream()
        .filter(k -> k.endsWith("W29GJ.class")).findFirst().orElseThrow();
    String cls = postEntry.substring(0, postEntry.length() - ".class".length());
    new Loader(Map.of(cls, post.get(postEntry))).verify(cls, cls);
    ClassFile.of().parse(post.get(postEntry));
    Linker postLinker = new Linker(post);
    Info runPost = postLinker.link("W29GJ", "runTile", 1, List.of("int"), List.of("int"));
    postLinker = null;
    Linker preLinker = new Linker(pre);
    Info runPre = preLinker.link("W29GJ", "runTile", 1, List.of("int"), List.of("int"));
    preLinker = null;
    for (int steps : new int[] {0, 1, 31, 32, 33, 100}) {
      Fiber f = intFiber();
      f.w[0] = steps;
      CallOut c = execEntry(runPost, f);
      Fiber fp = intFiber();
      fp.w[0] = steps;
      CallOut p = execEntry(runPre, fp);
      check(c.status == Abi.DONE && p.status == Abi.DONE && f.w[0] == fp.w[0]
          && f.w[0] >= steps,
          "s3syn-steps-" + steps, "post=" + f.w[0] + " pre=" + fp.w[0]);
    }
    System.gc();
    ok("s3-synthetic-stepped-tile");
  }

  static void slice3PureLoopNotTiled() throws Exception {
    Path work = workDir("w29g-s3p-");
    Doc doc = buildJoinLoopDoc("runPure", false);
    JstgVerify.verify(doc);
    OptCtx ctx = new OptCtx(true, 4);
    Doc opt = JstgOpt.run(doc, "default", ctx);
    JstgVerify.verify(opt);
    check(ctx.statsFor("stream-fold").counters()
        .getOrDefault("rewrote/outline-join-loop", 0L) >= 1L,
        "s3pure-outline", "no outline-join-loop");
    check(ctx.statsFor("stream-fold").counters()
            .getOrDefault("rewrote/outline-join-foreign-tile", 0L) == 0L,
        "s3pure-notile", "pure loop must not tile");
    String text = Writer.write(opt);
    check(text.contains("sff_jloop") && !text.contains("sff_jtile"),
        "s3pure-untiled", "sff_jtile must be absent");
    Path postJar = compileDoc(doc, "default", work, "purepost");
    Map<String, byte[]> post = withBoot(jarEntries(postJar), BOOT_JAR);
    String postEntry = post.keySet().stream()
        .filter(k -> k.endsWith("W29GJ.class")).findFirst().orElseThrow();
    String cls = postEntry.substring(0, postEntry.length() - ".class".length());
    new Loader(Map.of(cls, post.get(postEntry))).verify(cls, cls);
    Map<String, String> directs = manifestDirects(linkManifest(post, postEntry));
    String jloopDirect = directs.get("sff_jloop");
    String postLatin = latin(post, postEntry);
    check(jloopDirect != null
        && (postLatin.contains(jloopDirect.replace("$sdirect", "$pureRec"))
            || postLatin.contains(jloopDirect.replace("$sdirect", "$jvmDirect"))),
        "s3pure-fastworker-sff_jloop", "missing $pureRec/$jvmDirect for " + jloopDirect);
    for (int steps : new int[] {0, 1, 31, 32, 33, 100}) {
      long want = (long) steps * (steps - 1) / 2;
      Fiber f = intFiber();
      f.w[0] = steps;
      CallOut c = execEntry(linkIntEntry(post, "W29GJ", "runPure"), f);
      check(c.status == Abi.DONE && f.w[0] == want,
          "s3pure-steps-" + steps, "status=" + c.status + " acc=" + f.w[0]);
    }
    System.gc();
    ok("s3-pure-loop-not-tiled");
  }

  static List<VerifyError> verifyClassBytes(Map<String, byte[]> entries, byte[] classBytes) {
    var base = java.lang.classfile.ClassHierarchyResolver.defaultResolver();
    var mem = java.lang.classfile.ClassHierarchyResolver.ofResourceParsing(cd -> {
      String internal = cd.packageName().isEmpty()
          ? cd.displayName()
          : cd.packageName().replace('.', '/') + "/" + cd.displayName();
      byte[] b = entries.get(internal + ".class");
      return b == null ? null : new java.io.ByteArrayInputStream(b);
    });
    return ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(mem.orElse(base)))
        .verify(classBytes);
  }

  static void slice4Enumerate(Path teMain, Path teHarness) throws Exception {
    Jstg.Doc raw = Reader.read(Files.readAllBytes(teMain));
    // The elem-threadid rule was deleted (overfit): the default pipeline AND
    // the pure profile (allowUserFfi=false) must both leave thread-enumerate
    // without cbs_elemThreadId workers, so multi-fiber loops do not replay
    // under scheduler fuel preemption.
    OptCtx defCtx = new OptCtx(true, 4);
    final Jstg.Doc[] defOpt = new Jstg.Doc[1];
    withProperty("ghcjvm.allowUserFfi", "true",
        () -> defOpt[0] = JstgOpt.run(raw, "default", defCtx));
    check(!Writer.write(defOpt[0]).contains("cbs_elemThreadId"),
        "s4-default-optin-off", "deleted rule must not fire");

    OptCtx pureCtx = new OptCtx(true, 4);
    final Jstg.Doc[] pureOpt = new Jstg.Doc[1];
    withProperty("ghcjvm.allowUserFfi", "false",
        () -> pureOpt[0] = JstgOpt.run(raw, "default", pureCtx));
    check(!Writer.write(pureOpt[0]).contains("cbs_elemThreadId"),
        "s4-pure-profile-untouched", "deleted rule must not fire without allowUserFfi");

    OptCtx ctx = new OptCtx(true, 4);
    final Jstg.Doc[] optHolder = new Jstg.Doc[1];
    withProperty("ghcjvm.allowUserFfi", "true",
        () -> optHolder[0] = JstgOpt.run(raw, "default", ctx));
    Jstg.Doc opt = optHolder[0];
    JstgVerify.verify(opt);
    String optText = Writer.write(opt);
    check(!optText.contains("cbs_elemThreadId") && !optText.contains("cbs_elemThreadIdLoop"),
        "s4-elem-threadid-removed", "deleted rule still fires");
    Path work = workDir("w29g-s4-");
    withProperty("ghcjvm.allowUserFfi", "true", () -> {
      List<String> argv = new ArrayList<>(List.of(
          "--opt-jstg=default",
          "--jar", work.resolve("te.jar").toString(),
          "--boot-docs", BOOT_DOCS,
          "--boot-docs", CLOSURE_DOCS,
          teMain.toString(), teHarness.toString()));
      check(Main.run(argv.toArray(new String[0])) == 0, "s4-te-compile", "compile failed");
    });
    Map<String, byte[]> entries = withBoot(jarEntries(work.resolve("te.jar")), BOOT_JAR);
    String mainEntry = entries.keySet().stream()
        .filter(k -> k.endsWith("/Main.class")).findFirst().orElseThrow();
    String cls = mainEntry.substring(0, mainEntry.length() - ".class".length());
    new Loader(Map.of(cls, entries.get(mainEntry))).verify(cls, cls);
    var teErrs = verifyClassBytes(entries, entries.get(mainEntry));
    check(teErrs.isEmpty(), "s4-te-cf-verify", "errors=" + teErrs);
    Map<String, String> directs = manifestDirects(linkManifest(entries, mainEntry));
    // The cbs_elemThreadId workers were deleted with the rule; sff_jloop
    // (stream-fold fusion on the same fixture) still applies.
    // Same Wave 28F Stage-3F caller-link evolution as s2 $wlimb: sff_jloop
    // keeps its $sdirect worker (manifest record + emitted method) but earns
    // no $jvmDirect twin — its only external caller is the impure benchmark
    // entry point Main.main2 (it is mutually recursive with $wenumerate),
    // so NO_ADMITTED_CALLER correctly declines it.
    check(directs.containsKey("sff_jloop"), "s4te-manifest-sff_jloop",
        "missing sff_jloop direct worker record keys=" + directs.keySet());
    String sffTeDirect = directs.get("sff_jloop");
    check(sffTeDirect != null && sffTeDirect.endsWith("$sdirect"),
        "s4te-sff_jloop-sdirect", "direct=" + sffTeDirect);
    check(sdirectMethods(entries, mainEntry).contains(sffTeDirect),
        "s4te-sff_jloop-sdirect-emitted",
        "missing method " + sffTeDirect + " in " + mainEntry);
    check(directMethods(entries, mainEntry).stream()
        .noneMatch(m -> m.equals(sffTeDirect.replace("$sdirect", "$jvmDirect"))),
        "s4te-sff_jloop-no-jvmdirect-twin",
        "caller-link evolution must leave sff_jloop without a $jvmDirect twin");
    System.gc();
    ok("s4-thread-enumerate-real");
  }

  static void slice4SyntheticThreadOps() throws Exception {
    Path teMain = firstExisting(
        "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/thread-enumerate/Main.jstg.json");
    Doc teDoc = Reader.read(Files.readAllBytes(teMain));
    String mod = "W29GT";
    Ident tidCon = teDoc.constructors().values().stream()
        .filter(c -> "ThreadId".equals(c.id().name())).findFirst().orElseThrow().id();
    Ident tidTy = teDoc.tycons().values().stream()
        .filter(t -> "ThreadId".equals(t.id().name())).findFirst().orElseThrow().id();
    Ident consCon = wCon(":");
    Ident nilCon = wCon("[]");
    Ident voidTok = voidTokId();
    Ident elemFun = extFunId("GHC.Internal.List", "elem");
    Ident eqDict = extFunId("GHC.Internal.Conc.Sync", "$fEqThreadId");

    Map<String, Constructor> ctors = new LinkedHashMap<>(teDoc.constructors());
    Map<String, TyConEntry> tycons = new LinkedHashMap<>(teDoc.tycons());
    Map<String, External> exts = new LinkedHashMap<>(teDoc.externals());
    exts.putIfAbsent(voidTok.key(), new External(voidTok, 0, "absent", "other", List.of(), false));

    // runElem(x, xs) = elem $fEqThreadId x xs
    Closure runElemCl = new Closure("reentrant", "current", List.of(),
        List.of(locBinder("ex", 401, Rep.LIFTED), locBinder("exs", 402, Rep.LIFTED)),
        new App(elemFun, List.of(new VarArg(eqDict),
            new VarArg(locId("ex", 401)), new VarArg(locId("exs", 402)))),
        List.of(Rep.LIFTED), false);

    // loopCmp(n, x, y) & loopGetId(n, x) are cyclic roots so $jvmDirect lowers them directly.
    Ident loopCmpId = sloId(mod, "loopCmp", 448);
    Ident loopGetId = sloId(mod, "loopGetId", 449);
    Op cmpOp = new Op("foreign", "cmp_thread", null, "ccall", "unsafe", "static", true);
    Expr cmpInner = new CaseE(
        new OpE(cmpOp, List.of(new VarArg(locId("ct1", 412)),
            new VarArg(locId("ct2", 414)), new VarArg(voidTok)),
            List.of(Rep.INT32), null),
        locBinder("cmw", 415, Rep.INT32),
        new AltType("multi", 1, null, null),
        List.of(new Alt("data", mksoloId(), null,
            List.of(locBinder("cr32", 416, Rep.INT32)),
            new OpE(primop("int32ToInt#"), List.of(new VarArg(locId("cr32", 416))),
                List.of(Rep.INT), null))));
    Expr cmpY = new CaseE(new App(locId("cy", 411), List.of()),
        locBinder("cwy", 413, Rep.LIFTED), new AltType("alg", 0, tidTy, null),
        List.of(new Alt("data", tidCon, null,
            List.of(locBinder("ct2", 414, Rep.UNLIFTED)), cmpInner)));
    Expr cmpX = new CaseE(new App(locId("cx", 410), List.of()),
        locBinder("cwx", 417, Rep.LIFTED), new AltType("alg", 0, tidTy, null),
        List.of(new Alt("data", tidCon, null,
            List.of(locBinder("ct1", 412, Rep.UNLIFTED)), cmpY)));
    Expr loopCmpBody = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(locId("cn", 408)), new LitArg(intL("0"))),
            List.of(Rep.INT), null),
        locBinder("ctst", 409, Rep.INT), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intL("1"), List.of(), cmpX),
            new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("-#"), List.of(new VarArg(locId("cn", 408)), new LitArg(intL("1"))),
                        List.of(Rep.INT), null),
                    locBinder("cn1", 407, Rep.INT), primAlt(Rep.INT),
                    List.of(new Alt("default", null, null, List.of(),
                        new App(loopCmpId, List.of(new VarArg(locId("cn1", 407)),
                            new VarArg(locId("cx", 410)), new VarArg(locId("cy", 411))))))))));
    Closure loopCmpCl = new Closure("reentrant", "none", List.of(),
        List.of(locBinder("cn", 408, Rep.INT), locBinder("cx", 410, Rep.LIFTED),
            locBinder("cy", 411, Rep.LIFTED)),
        loopCmpBody, List.of(Rep.INT), false);
    Closure runCmpCl = new Closure("reentrant", "none", List.of(),
        List.of(locBinder("rcx", 460, Rep.LIFTED), locBinder("rcy", 461, Rep.LIFTED)),
        new App(loopCmpId, List.of(new LitArg(intL("1")),
            new VarArg(locId("rcx", 460)), new VarArg(locId("rcy", 461)))),
        List.of(Rep.INT), false);

    Op getOp = new Op("foreign", "rts_getThreadId", null, "ccall", "unsafe", "static", true);
    Expr getInner = new CaseE(
        new OpE(getOp, List.of(new VarArg(locId("gt1", 422)), new VarArg(voidTok)),
            List.of(Rep.WORD64), null),
        locBinder("gmw", 423, Rep.WORD64),
        new AltType("multi", 1, null, null),
        List.of(new Alt("data", mksoloId(), null,
            List.of(locBinder("gr64", 424, Rep.WORD64)),
            new OpE(primop("word64ToWord#"), List.of(new VarArg(locId("gr64", 424))),
                List.of(Rep.WORD), null))));
    Expr getX = new CaseE(new App(locId("gx", 420), List.of()),
        locBinder("gwx", 421, Rep.LIFTED), new AltType("alg", 0, tidTy, null),
        List.of(new Alt("data", tidCon, null,
            List.of(locBinder("gt1", 422, Rep.UNLIFTED)), getInner)));
    Expr loopGetBody = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(locId("gn", 418)), new LitArg(intL("0"))),
            List.of(Rep.INT), null),
        locBinder("gtst", 419, Rep.INT), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intL("1"), List.of(), getX),
            new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("-#"), List.of(new VarArg(locId("gn", 418)), new LitArg(intL("1"))),
                        List.of(Rep.INT), null),
                    locBinder("gn1", 425, Rep.INT), primAlt(Rep.INT),
                    List.of(new Alt("default", null, null, List.of(),
                        new App(loopGetId, List.of(new VarArg(locId("gn1", 425)),
                            new VarArg(locId("gx", 420))))))))));
    Closure loopGetCl = new Closure("reentrant", "none", List.of(),
        List.of(locBinder("gn", 418, Rep.INT), locBinder("gx", 420, Rep.LIFTED)),
        loopGetBody, List.of(Rep.WORD), false);
    Closure runGetCl = new Closure("reentrant", "none", List.of(),
        List.of(locBinder("rgx", 462, Rep.LIFTED)),
        new App(loopGetId, List.of(new LitArg(intL("1")), new VarArg(locId("rgx", 462)))),
        List.of(Rep.WORD), false);

    // mkTid(t) = ThreadId t; mkCons(h, tl) = h : tl; mkNil(_) = []
    Closure mkTidCl = new Closure("reentrant", "current", List.of(),
        List.of(locBinder("mt", 430, Rep.UNLIFTED)),
        new ConE(tidCon, List.of(new VarArg(locId("mt", 430))), List.of()),
        List.of(Rep.LIFTED), false);
    Closure mkConsCl = new Closure("reentrant", "current", List.of(),
        List.of(locBinder("mh", 431, Rep.LIFTED), locBinder("mtl", 432, Rep.LIFTED)),
        new ConE(consCon, List.of(new VarArg(locId("mh", 431)), new VarArg(locId("mtl", 432))),
            List.of()),
        List.of(Rep.LIFTED), false);
    Closure mkNilCl = new Closure("reentrant", "current", List.of(),
        List.of(locBinder("md", 433, Rep.INT)),
        new ConE(nilCon, List.of(), List.of()), List.of(Rep.LIFTED), false);

    // boxLazyTid(t) = let th = updatable [t] [] (ThreadId t) in th : th
    Ident lth = locId("lth", 435);
    Bind lthBind = new Bind(new Binder(lth, List.of(Rep.LIFTED), false),
        new Closure("updatable", "current", List.of(locId("lt", 434)), List.of(),
            new ConE(tidCon, List.of(new VarArg(locId("lt", 434))), List.of()),
            List.of(Rep.LIFTED), false));
    Closure boxLazyTidCl = new Closure("reentrant", "current", List.of(),
        List.of(locBinder("lt", 434, Rep.UNLIFTED)),
        new LetE(false, false, List.of(lthBind),
            new ConE(consCon, List.of(new VarArg(lth), new VarArg(lth)), List.of())),
        List.of(Rep.LIFTED), false);

    // boxBottom(d) = let b = updatable [d] [] (case quotInt# 1 d of q -> []) in b : b
    Ident bth = locId("bth", 437);
    Bind bthBind = new Bind(new Binder(bth, List.of(Rep.LIFTED), false),
        new Closure("updatable", "current", List.of(locId("bd", 436)), List.of(),
            new CaseE(
                new OpE(primop("quotInt#"),
                    List.of(new LitArg(intL("1")), new VarArg(locId("bd", 436))),
                    List.of(Rep.INT), null),
                locBinder("bq", 438, Rep.INT), primAlt(Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new ConE(nilCon, List.of(), List.of())))),
            List.of(Rep.LIFTED), false));
    Closure boxBottomCl = new Closure("reentrant", "current", List.of(),
        List.of(locBinder("bd", 436, Rep.INT)),
        new LetE(false, false, List.of(bthBind),
            new ConE(consCon, List.of(new VarArg(bth), new VarArg(bth)), List.of())),
        List.of(Rep.LIFTED), false);

    Doc doc = new Doc("w29g", mod, List.of(),
        List.of(
            new BindGroup(true, List.of(
                new Bind(new Binder(loopCmpId, List.of(Rep.LIFTED), false), loopCmpCl),
                new Bind(new Binder(loopGetId, List.of(Rep.LIFTED), false), loopGetCl))),
            new BindGroup(false, List.of(
                new Bind(new Binder(sloId(mod, "runElem", 450), List.of(Rep.LIFTED), true), runElemCl),
                new Bind(new Binder(sloId(mod, "runCmp", 451), List.of(Rep.LIFTED), true), runCmpCl),
                new Bind(new Binder(sloId(mod, "runGetId", 452), List.of(Rep.LIFTED), true), runGetCl),
                new Bind(new Binder(sloId(mod, "mkTid", 453), List.of(Rep.LIFTED), true), mkTidCl),
                new Bind(new Binder(sloId(mod, "mkCons", 454), List.of(Rep.LIFTED), true), mkConsCl),
                new Bind(new Binder(sloId(mod, "mkNil", 455), List.of(Rep.LIFTED), true), mkNilCl),
                new Bind(new Binder(sloId(mod, "boxLazyTid", 456), List.of(Rep.LIFTED), true), boxLazyTidCl),
                new Bind(new Binder(sloId(mod, "boxBottom", 457), List.of(Rep.LIFTED), true), boxBottomCl)))),
        ctors, tycons, exts,
        new Interface("29a40000000000000000000000000004", Map.of()));
    JstgVerify.verify(doc);
    OptCtx ctx = new OptCtx(true, 4);
    final Doc[] optH = new Doc[1];
    final Path[] jarH = new Path[1];
    Path work = workDir("w29g-s4s-");
    // The elem-threadid rule was deleted (overfit): runElem now lowers through
    // the generic elem path, which reaches the Eq ThreadId instance method
    // GHC.Internal.Conc.Sync.$fEqThreadId_$c== — refused in the boot manifest
    // because foreign operation eq_thread is not an admitted shape. Linking
    // runElem must therefore fail closed; the admitted cmp_thread /
    // rts_getThreadId $jvmDirect legs below are unaffected.
    withProperty("ghcjvm.allowUserFfi", "true", () -> {
      optH[0] = JstgOpt.run(doc, "default", ctx);
      jarH[0] = compileDoc(doc, "default", work, "tpost");
    });
    Doc opt = optH[0];
    JstgVerify.verify(opt);
    Path jar = jarH[0];
    Map<String, byte[]> merged = withBoot(jarEntries(jar), BOOT_JAR);
    String entry = merged.keySet().stream()
        .filter(k -> k.endsWith("W29GT.class")).findFirst().orElseThrow();
    String cls = entry.substring(0, entry.length() - ".class".length());
    new Loader(Map.of(cls, merged.get(entry))).verify(cls, cls);
    var synErrs = verifyClassBytes(merged, merged.get(entry));
    check(synErrs.isEmpty(), "s4syn-cf-verify", "errors=" + synErrs);
    Map<String, String> directs = manifestDirects(linkManifest(merged, entry));
    assertWorkerDirect(merged, entry, directs, "loopCmp", "s4syn");
    assertWorkerDirect(merged, entry, directs, "loopGetId", "s4syn");

    Linker probe = new Linker(merged);
    try {
      probe.link(mod, "runElem", 2, List.of("lifted", "lifted"), List.of("lifted"));
      check(false, "s4syn-elem-refused",
          "generic elem over ThreadId linked despite unadmitted eq_thread");
    } catch (Linker.Refused refused) {
      String refusal = String.valueOf(refused.getMessage());
      check(refusal.contains("$fEqThreadId") && refusal.contains("eq_thread"),
          "s4syn-elem-refused", "unexpected refusal: " + refusal);
    }

    Linker linker = new Linker(merged);
    Info runCmp = linker.link(mod, "runCmp", 2, List.of("lifted", "lifted"), List.of("int"));
    Info runGetId = linker.link(mod, "runGetId", 1, List.of("lifted"), List.of("word"));
    Info mkTid = linker.link(mod, "mkTid", 1, List.of("unlifted"), List.of("lifted"));
    Info boxLazyTid = linker.link(mod, "boxLazyTid", 1, List.of("unlifted"), List.of("lifted"));
    Info boxBottom = linker.link(mod, "boxBottom", 1, List.of("int"), List.of("lifted"));
    linker = null;

    Fiber f1 = intFiber(); f1.id = 101;
    Fiber f2 = intFiber(); f2.id = 202;
    Fiber f3 = intFiber(); f3.id = 303;

    Fiber fx = intFiber(); fx.r[0] = f1; Object tid1 = execEntry(mkTid, fx).value;
    fx = intFiber(); fx.r[0] = f2; Object tid2 = execEntry(mkTid, fx).value;
    fx = intFiber(); fx.w[0] = 0; Object bottom = ((Con.R2) execEntry(boxBottom, fx).value).r0;
    check(bottom instanceof Thunk, "s4syn-bottom-thunk", "got " + bottom);

    // Generic elem over ThreadId fails closed at link (s4syn-elem-refused
    // above), so no runElem behavioral legs remain: the admitted
    // cmp_thread / rts_getThreadId comparisons below are the supported path.

    // 4. cmp_thread & rts_getThreadId parity + lazy-thunk operand recovery (1st & 2nd arg)
    fx = intFiber(); fx.r[0] = tid1; fx.r[1] = tid2;
    CallOut c12 = execEntry(runCmp, fx);
    check(c12.status == Abi.DONE && fx.w[0] == MallocOps.cmpThreadFast(f1, f2),
        "s4syn-cmp-12", "got=" + fx.w[0]);

    fx = intFiber(); fx.r[0] = tid2; fx.r[1] = tid1;
    CallOut c21 = execEntry(runCmp, fx);
    check(c21.status == Abi.DONE && fx.w[0] == MallocOps.cmpThreadFast(f2, f1),
        "s4syn-cmp-21", "got=" + fx.w[0]);

    fx = intFiber(); fx.r[0] = f2;
    Object lazyTid2 = ((Con.R2) execEntry(boxLazyTid, fx).value).r0;
    fx = intFiber(); fx.r[0] = tid1; fx.r[1] = lazyTid2;
    CallOut cLazy2 = execEntry(runCmp, fx);
    check(cLazy2.status == Abi.DONE && fx.w[0] == MallocOps.cmpThreadFast(f1, f2)
        && cLazy2.cooldown == 0,
        "s4syn-cmp-lazy2", "status=" + cLazy2.status + " cool=" + cLazy2.cooldown);

    fx = intFiber(); fx.r[0] = f1;
    Object lazyTid1 = ((Con.R2) execEntry(boxLazyTid, fx).value).r0;
    fx = intFiber(); fx.r[0] = lazyTid1; fx.r[1] = tid2;
    CallOut cLazy1 = execEntry(runCmp, fx);
    check(cLazy1.status == Abi.DONE && fx.w[0] == MallocOps.cmpThreadFast(f1, f2)
        && cLazy1.cooldown == 0,
        "s4syn-cmp-lazy1", "status=" + cLazy1.status + " cool=" + cLazy1.cooldown);

    fx = intFiber(); fx.r[0] = f3;
    Object lazyTid3 = ((Con.R2) execEntry(boxLazyTid, fx).value).r0;
    fx = intFiber(); fx.r[0] = lazyTid3;
    CallOut gLazy = execEntry(runGetId, fx);
    check(gLazy.status == Abi.DONE && fx.w[0] == MallocOps.rtsGetThreadIdFast(f3)
        && gLazy.cooldown == 0,
        "s4syn-getid-lazy", "status=" + gLazy.status + " got=" + fx.w[0]);

    fx = intFiber(); fx.r[0] = tid1;
    CallOut g1 = execEntry(runGetId, fx);
    check(g1.status == Abi.DONE && fx.w[0] == MallocOps.rtsGetThreadIdFast(f1),
        "s4syn-getid-direct", "got=" + fx.w[0]);

    System.gc();
    ok("s4-synthetic-thread-ops");
  }

  static void assertWorkerDirect(Map<String, byte[]> entries, String entry,
      Map<String, String> directs, String worker, String tag) throws Exception {
    String direct = directs.get(worker);
    if (direct == null) {
      for (var kv : directs.entrySet()) {
        if (kv.getKey().startsWith(worker + "_")) {
          direct = kv.getValue();
          break;
        }
      }
    }
    check(direct != null, tag + "-manifest-" + worker,
        "no direct worker record for " + worker + " in " + entry + " keys=" + directs.keySet());
    String jvmDirect = direct.replace("$sdirect", "$jvmDirect");
    check(directMethods(entries, entry).contains(jvmDirect), tag + "-jvmdirect-" + worker,
        "missing method " + jvmDirect + " in " + entry);
  }

  public static void main(String[] args) throws Exception {
    Path teMain = firstExisting(
        "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/thread-enumerate/Main.jstg.json");
    Path teHarness = firstExisting(
        "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/thread-enumerate/BenchmarkHarness.jstg.json");
    Path ffiMain = firstExisting(
        "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/ffi-downcall-upcall/Main.jstg.json");
    Path ffiHarness = firstExisting(
        "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/ffi-downcall-upcall/BenchmarkHarness.jstg.json");
    Path bsMain = firstExisting(
        "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bignum-arith-show/Main.jstg.json");
    Path bsHarness = firstExisting(
        "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bignum-arith-show/BenchmarkHarness.jstg.json");
    BOOT_DOCS = firstExisting(
        ".build/boot-archive/docs",
        "../../.build/boot-archive/docs").toString();
    CLOSURE_DOCS = firstExisting(
        ".build/testsuite-closure",
        "../../.build/testsuite-closure").toString();
    BOOT_JAR = firstExisting(
        ".build/boot-archive/boot-archive.jar",
        "../../.build/boot-archive/boot-archive.jar").toString();

    slice1ThunkRecovery();
    slice1DirectRuntime();
    slice2DecimalBytesDifferential();
    slice2ShowEmissionAndRuntime(bsMain, bsHarness);
    slice3ForeignTile(ffiMain, ffiHarness, teMain);
    slice3SyntheticSteppedTile();
    slice3PureLoopNotTiled();
    slice4Enumerate(teMain, teHarness);
    slice4SyntheticThreadOps();
    System.out.println("wave29g: " + passed + "/" + total + " checks passed");
    if (passed != total) {
      throw new AssertionError("wave29g: " + passed + "/" + total);
    }
  }
}
