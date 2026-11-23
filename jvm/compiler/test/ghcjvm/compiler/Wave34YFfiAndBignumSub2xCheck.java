// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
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
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.KnownHofSpecializePass;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Abi;
import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.MallocOps;
import ghcjvm.rts.Weak;
import java.lang.invoke.CallSite;
import java.lang.invoke.ConstantCallSite;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodType;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Random;

/**
 * Wave 34Y gate: FFI {@code downcalls} unboxed loop shape, {@code BigNat}
 * {@code arith}/{@code show}/{@code divmod} sub-2.0x fast paths.
 *
 * <p>Covers the WO-W34Y slices against independent oracles (every oracle
 * lives only inside this test): (1) a compiled C {@code word32 -> word32}
 * 1-arg leaf links a direct downcall site with bit-identical
 * signed/unsigned boundary values through the bootstrap and the boxed
 * oracle; (2) the real {@code ffi-downcall-upcall} fixture optimizes to
 * zero-box unboxed tile loops (no {@code ConE}, no lifted binders on any
 * path to a {@code bench_transform} site); (3) a synthetic higher-order
 * loop shares one {@code $hofspec} clone across both call sites with the
 * known function fully inlined (no higher-order {@code App} remains);
 * (4) {@code integerQuotRem#}/{@code integerDivMod#} parity across
 * positive/negative small and 1..260-bit wide pairs against {@link
 * BigInteger} (reconstruction plus quotRem/divMod sign and bound laws),
 * with the derived divMod bit-identical to a fresh division; (5) decimal
 * rendering parity for 1..65-limb magnitudes plus the single 1048576-bit
 * (16385-limb) crossover case; (6) the 64-limb arithKernel round shape
 * (equal-top-limb below, above-by-one, equal) against {@link BigInteger};
 * (7) the {@code Weak} mk/deref/finalize lifecycle semantics.
 *
 * <p>Micro-timings print as {@code info} lines only (never hard-fail on
 * noisy host clocks); banked WO-W34Y session numbers are quoted beside
 * each probe for before/after comparison.
 *
 * <p>Run: {@code java -cp <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.Wave34YFfiAndBignumSub2xCheck}. Prints one deterministic
 * summary line; any failure throws.
 */
public final class Wave34YFfiAndBignumSub2xCheck {
  private Wave34YFfiAndBignumSub2xCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave34YFfiAndBignumSub2xCheck: " + name);
    }
    checks++;
  }

  private static void info(String line) {
    System.out.println("info w34y " + line);
  }

  public static void main(String[] args) throws Throwable {
    exactOneArgLeafDowncall();
    fixtureDowncallsUnboxedLoop();
    hofSpecializeBothSites();
    pairParityAndLaws();
    showParity();
    arithRoundParity();
    weakLifecycle();
    reportTimings();
    System.out.println("wave34y-ffi-and-bignum-sub2x-cases " + checks);
  }

  // ---------------------------------------------------------- synthetic JSTG

  private static Ident id(String key, String unit, String module, String name) {
    return new Ident(key, "id", unit, module, "value", name, null, 0);
  }

  private static Ident localId(String name) {
    return new Ident(name, "id", null, null, "value", name, null, 0);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Closure thunk(Expr body) {
    return new Closure("reentrant", "none", List.of(), List.of(), body, null, false);
  }

  // --------------------------------------------- (1) exact 1-arg u32 leaf

  private static final String LEAF_C = """
      #include <stdint.h>
      uint32_t w34y_id_u32(uint32_t x) { return x * 3 + 7; }
      """;

  private static String compileLeafLib() throws Exception {
    String cc = null;
    for (String cand : new String[] {"cc", "clang", "gcc"}) {
      for (String dir : System.getenv("PATH").split(java.io.File.pathSeparator)) {
        java.nio.file.Path p = java.nio.file.Path.of(dir, cand);
        if (java.nio.file.Files.isExecutable(p)) {
          cc = p.toString();
          break;
        }
      }
      if (cc != null) {
        break;
      }
    }
    check("w34y: C compiler on PATH", cc != null);
    boolean darwin =
        System.getProperty("os.name", "").toLowerCase(java.util.Locale.ROOT).contains("mac");
    java.nio.file.Path dir = java.nio.file.Files.createTempDirectory("w34yleaf-");
    java.nio.file.Path src = dir.resolve("w34yleaf.c");
    java.nio.file.Files.writeString(src, LEAF_C);
    java.nio.file.Path lib =
        dir.resolve(darwin ? "libw34yleaf.dylib" : "libw34yleaf.so");
    List<String> cmd = new ArrayList<>();
    cmd.add(cc);
    if (darwin) {
      cmd.addAll(List.of("-dynamiclib", "-O2", "-o", lib.toString(), src.toString()));
    } else {
      cmd.addAll(List.of("-shared", "-fPIC", "-O2", "-o", lib.toString(), src.toString()));
    }
    Process p = new ProcessBuilder(cmd).redirectErrorStream(true).start();
    String out = new String(p.getInputStream().readAllBytes());
    check("w34y: leaf lib compiled rc=0 out=" + out, p.waitFor() == 0);
    return lib.toString();
  }

  private static void exactOneArgLeafDowncall() throws Throwable {
    String lib = compileLeafLib();
    System.setProperty("ghcjvm.user.libs", lib);
    String sym = "w34y_id_u32";
    String sig = "word32->word32";
    Object plan = MallocOps.resolveDowncallPlan(sym, sig);
    check("w34y: 1-arg leaf plan resolves verified",
        plan != null && MallocOps.planIsVerifiedLeaf(plan));

    // The pristine handle already has the (int)int call-site type.
    MethodType int1 = MethodType.methodType(int.class, int.class);
    MethodHandle exact = MallocOps.planExactLeafHandle(plan, int1);
    check("w34y: pristine exact (int)int 1-arg handle",
        exact != null && exact.type().equals(int1));

    // Codegen emits (long)long sites: the bootstrap binds a direct site.
    MethodType long1 = MethodType.methodType(long.class, long.class);
    CallSite site = ghcjvm.rts.FfiDowncallBootstrap.bootstrapPlan1(
        java.lang.invoke.MethodHandles.lookup(), sym, long1, sig);
    check("w34y: 1-arg bootstrap constant site", site instanceof ConstantCallSite);
    check("w34y: 1-arg bootstrap long type", site.getTarget().type().equals(long1));

    // Bit-identical values through the direct site and the boxed oracle.
    long[] boundary = {0L, 1L, 7L, 0xFFFFFFFEL, 0xFFFFFFFFL, 0x80000000L, 123456789L};
    for (long v : boundary) {
      long got = (long) site.getTarget().invokeExact(v);
      long want = (v * 3 + 7) & 0xFFFFFFFFL;
      check("w34y: 1-arg direct value " + v, got == want);
      Object boxed = MallocOps.invokeForeign(sym, sig, new Object[] {v});
      check("w34y: 1-arg boxed oracle " + v,
          boxed instanceof Number && (((Number) boxed).longValue() & 0xFFFFFFFFL) == want);
    }
    info("ffi-1arg-leaf direct-(long)long verified over " + boundary.length + " boundaries");
  }

  // ---------------------------------- (2) fixture downcalls unboxed loop

  private static Path firstExisting(String... candidates) {
    for (String c : candidates) {
      Path p = Paths.get(c);
      if (Files.exists(p)) {
        return p;
      }
    }
    throw new AssertionError("missing candidate " + String.join(" / ", candidates));
  }

  private static Doc loadFixture(String name) throws Exception {
    Path p = firstExisting(
        "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/" + name,
        "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/" + name);
    return Reader.read(Files.readAllBytes(p));
  }

  private static Expr peelTicks(Expr e) {
    while (e instanceof TickE t) {
      e = t.body();
    }
    return e;
  }

  /** Every {@code bench_transform} scrutinee path from the enclosing top binding. */
  private static void collectFfiPaths(Expr e, List<Expr> hits) {
    Expr cur = peelTicks(e);
    if (cur instanceof OpE o) {
      if (o.op() != null && "bench_transform".equals(o.op().name())) {
        hits.add(cur);
      }
      return;
    }
    if (cur instanceof App || cur instanceof ConE || cur instanceof LitE) {
      return;
    }
    if (cur instanceof CaseE c) {
      collectFfiPaths(c.scrut(), hits);
      for (Alt a : c.alts()) {
        collectFfiPaths(a.rhs(), hits);
      }
      return;
    }
    if (cur instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          collectFfiPaths(cl.body(), hits);
        }
      }
      collectFfiPaths(l.body(), hits);
    }
  }

  private static int countConE(Expr e) {
    Expr cur = peelTicks(e);
    if (cur instanceof ConE) {
      return 1;
    }
    if (cur instanceof App || cur instanceof OpE || cur instanceof LitE) {
      return 0;
    }
    if (cur instanceof CaseE c) {
      int n = countConE(c.scrut());
      for (Alt a : c.alts()) {
        n += countConE(a.rhs());
      }
      return n;
    }
    if (cur instanceof LetE l) {
      int n = 0;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          n += countConE(cl.body());
        }
      }
      return n + countConE(l.body());
    }
    return 0;
  }

  private static boolean hasLiftedBinder(Expr e) {
    Expr cur = peelTicks(e);
    if (cur instanceof App || cur instanceof OpE || cur instanceof ConE || cur instanceof LitE) {
      return false;
    }
    if (cur instanceof CaseE c) {
      if (c.binder() != null && c.binder().reps() != null
          && c.binder().reps().contains(Rep.LIFTED)) {
        return true;
      }
      if (hasLiftedBinder(c.scrut())) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (a.binders() != null) {
          for (Binder b : a.binders()) {
            if (b.reps() != null && b.reps().contains(Rep.LIFTED)) {
              return true;
            }
          }
        }
        if (hasLiftedBinder(a.rhs())) {
          return true;
        }
      }
      return false;
    }
    if (cur instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.binder().reps() != null && b.binder().reps().contains(Rep.LIFTED)) {
          return true;
        }
        if (b.rhs() instanceof Closure cl) {
          if (cl.args() != null) {
            for (Binder a : cl.args()) {
              if (a.reps() != null && a.reps().contains(Rep.LIFTED)) {
                return true;
              }
            }
          }
          if (cl.body() != null && hasLiftedBinder(cl.body())) {
            return true;
          }
        }
      }
      return hasLiftedBinder(l.body());
    }
    return false;
  }

  private static void fixtureDowncallsUnboxedLoop() throws Exception {
    Doc pre = loadFixture("ffi-downcall-upcall/Main.jstg.json");
    OptCtx ctx = new OptCtx(true, 4);
    Doc opt = JstgOpt.run(pre, "default", ctx);
    int sites = 0;
    int checkedBodies = 0;
    for (Item item : opt.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c && c.body() != null) {
            List<Expr> hits = new ArrayList<>();
            collectFfiPaths(c.body(), hits);
            if (!hits.isEmpty()) {
              sites += hits.size();
              // Every enclosing loop body renders with zero constructor
              // allocation and zero lifted (boxed) binders: the W32# boxes
              // are gone and the loop is a pure unboxed tile.
              check("w34y: no ConE in FFI loop " + b.binder().id().name(),
                  countConE(c.body()) == 0);
              check("w34y: no lifted binder in FFI loop " + b.binder().id().name(),
                  !hasLiftedBinder(c.body()));
              checkedBodies++;
            }
          }
        }
      }
    }
    // unsafe-downcall + foreignptr-finalize (which reuses downcalls).
    check("w34y: bench_transform sites survive opt", sites >= 2);
    check("w34y: FFI loop bodies checked", checkedBodies >= 2);
    info("ffi-downcall sites=" + sites + " zero-box loop bodies=" + checkedBodies);
  }

  // --------------------------------- (3) HOF specialize both call sites

  private static int countAppsOn(Expr e, String key) {
    Expr cur = peelTicks(e);
    if (cur instanceof App a) {
      return (a.fun() != null && key.equals(a.fun().key())) ? 1 : 0;
    }
    if (cur instanceof ConE || cur instanceof OpE || cur instanceof LitE) {
      return 0;
    }
    if (cur instanceof CaseE c) {
      int n = countAppsOn(c.scrut(), key);
      for (Alt a : c.alts()) {
        n += countAppsOn(a.rhs(), key);
      }
      return n;
    }
    if (cur instanceof LetE l) {
      int n = 0;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          n += countAppsOn(cl.body(), key);
        }
      }
      return n + countAppsOn(l.body(), key);
    }
    return 0;
  }

  private static void hofSpecializeBothSites() {
    // HOF `hof f n = f (n + 1)` with a small known wrapper `k x = x + 1`;
    // two saturated sites share one clone with the wrapper inlined.
    Ident fId = localId("f");
    Ident nId = localId("n");
    Ident xId = localId("x");
    Ident kId = id("k", "u", "Main", "k");
    Ident hofId = id("hof", "u", "Main", "hof");
    Ident callId = id("calls", "u", "Main", "calls");

    Binder xB = new Binder(xId, List.of(Rep.INT), false);
    Closure known = new Closure("reentrant", "none", List.of(), List.of(xB),
        new OpE(primop("+#"), List.of(new VarArg(xId), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        List.of(Rep.INT), false);

    // hof f n = let t = n + 1 in f t
    Binder fB = new Binder(fId, List.of(Rep.LIFTED), false);
    Binder nB = new Binder(nId, List.of(Rep.INT), false);
    Ident tId = localId("t");
    Closure hof = new Closure("reentrant", "none", List.of(), List.of(fB, nB),
        new LetE(false, false,
            List.of(new Bind(new Binder(tId, List.of(Rep.INT), false),
                new Closure("updatable", "none", List.of(nId), List.of(),
                    new OpE(primop("+#"), List.of(new VarArg(nId), new LitArg(intLit("1"))),
                        List.of(Rep.INT), null),
                    null, false))),
            new App(fId, List.of(new VarArg(tId)))),
        List.of(Rep.INT), false);

    App site1 = new App(hofId, List.of(new VarArg(kId), new LitArg(intLit("3"))));
    App site2 = new App(hofId, List.of(new VarArg(kId), new LitArg(intLit("4"))));

    Doc doc = new Doc("u", "Main", List.of(),
        List.of(
            new BindGroup(false, List.of(new Bind(new Binder(kId, List.of(Rep.LIFTED), false), known))),
            new BindGroup(false, List.of(new Bind(new Binder(hofId, List.of(Rep.LIFTED), false), hof))),
            new BindGroup(false, List.of(new Bind(
                new Binder(callId, List.of(Rep.LIFTED), false),
                new Closure("reentrant", "none", List.of(), List.of(),
                    new LitE(intLit("0")), null, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
    // Patch the two call sites into the calls body via a let.
    List<Bind> callBinds = List.of(
        new Bind(new Binder(localId("s1"), List.of(Rep.INT), false),
            new Closure("updatable", "none", List.of(), List.of(), site1, null, false)),
        new Bind(new Binder(localId("s2"), List.of(Rep.INT), false),
            new Closure("updatable", "none", List.of(), List.of(), site2, null, false)));
    Closure calls2 = new Closure("reentrant", "none", List.of(), List.of(),
        new LetE(false, false, callBinds,
            new OpE(primop("+#"), List.of(new VarArg(localId("s1")), new VarArg(localId("s2"))),
                List.of(Rep.INT), null)),
        List.of(Rep.INT), false);
    List<Item> items = new ArrayList<>(doc.bindings());
    items.set(2, new BindGroup(false,
        List.of(new Bind(new Binder(callId, List.of(Rep.LIFTED), false), calls2))));
    doc = new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());

    OptCtx ctx = new OptCtx(true, 4);
    Doc out = JstgOpt.runPasses(doc, List.of(new KnownHofSpecializePass()), ctx);
    Map<String, Long> stats = ctx.statsFor(KnownHofSpecializePass.NAME).counters();
    check("w34y: one hof clone", stats.getOrDefault("rewrote/specialize-clone", 0L) == 1L);
    check("w34y: both sites rewritten", stats.getOrDefault("rewrote/apply-clone", 0L) == 2L);

    String cloneKey = null;
    int hofRefs = 0;
    int kRefsInClone = 0;
    for (Item item : out.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          String n = b.binder().id().name();
          if (n.startsWith("hof$hofspec")) {
            cloneKey = b.binder().id().key();
            if (b.rhs() instanceof Closure c && c.body() != null) {
              kRefsInClone = countAppsOn(c.body(), kId.key());
            }
          }
          if (b.rhs() instanceof Closure c && c.body() != null) {
            hofRefs += countAppsOn(c.body(), hofId.key());
          }
        }
      }
    }
    check("w34y: clone exists", cloneKey != null);
    check("w34y: clone inlines known fun", kRefsInClone == 0);
    check("w34y: no residual generic HOF call", hofRefs == 0);
    info("hof-specialize clone=" + cloneKey);
  }

  // ------------------------------------------------- (4) pair parity

  private static final Info INFO_IS =
      Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP =
      Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN =
      Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  private static BigInteger conValue(Object c) {
    Con con = (Con) c;
    if (con instanceof Con.W1 w) {
      return BigInteger.valueOf(w.w0);
    }
    if (con instanceof Con.R1 r && r.r0 instanceof ByteArray ba) {
      BigInteger mag = BigNatOps.toBigInteger(ba);
      return con.info.tag == 3 ? mag.negate() : mag;
    }
    throw new AssertionError("w34y: bad con " + c);
  }

  private static int checkOnePair(Fiber f, BigInteger n, BigInteger d) {
    Con cn = BigNatOps.packInteger(f, n, INFO_IS, INFO_IP, INFO_IN);
    Con cd = BigNatOps.packInteger(f, d, INFO_IS, INFO_IP, INFO_IN);
    if (!BigNatOps.integerQuotRem(f, cn, cd, INFO_IS, INFO_IP, INFO_IN)) {
      System.out.println("FAIL w34y: quotRem refused n=" + n + " d=" + d);
      return 1;
    }
    Con q = (Con) f.r[0];
    Con r = (Con) f.r[1];
    BigInteger[] wantQR = n.divideAndRemainder(d);
    if (!wantQR[0].equals(conValue(q)) || !wantQR[1].equals(conValue(r))) {
      System.out.println("FAIL w34y: quotRem mismatch n=" + n + " d=" + d);
      return 1;
    }
    // The derived divMod must be bit-identical to a fresh floor division.
    if (!BigNatOps.integerDivMod(f, cn, cd, INFO_IS, INFO_IP, INFO_IN)) {
      System.out.println("FAIL w34y: divMod refused n=" + n + " d=" + d);
      return 1;
    }
    Con q2 = (Con) f.r[0];
    Con m = (Con) f.r[1];
    BigInteger wq = wantQR[0];
    BigInteger wr = wantQR[1];
    if (wr.signum() != 0 && ((wr.signum() < 0) != (d.signum() < 0))) {
      wq = wq.subtract(BigInteger.ONE);
      wr = wr.add(d);
    }
    if (!wq.equals(conValue(q2)) || !wr.equals(conValue(m))) {
      System.out.println("FAIL w34y: divMod mismatch n=" + n + " d=" + d
          + " got=" + conValue(q2) + "," + conValue(m));
      return 1;
    }
    // checkPair laws: reconstruction, remainder bounds and signs.
    if (!conValue(q).multiply(conValue(cd)).add(conValue(r)).equals(n)) {
      System.out.println("FAIL w34y: quotRem reconstruction n=" + n + " d=" + d);
      return 1;
    }
    if (!conValue(q2).multiply(conValue(cd)).add(conValue(m)).equals(n)) {
      System.out.println("FAIL w34y: divMod reconstruction n=" + n + " d=" + d);
      return 1;
    }
    BigInteger ad = d.abs();
    if (conValue(m).abs().compareTo(ad) >= 0
        || (!conValue(m).equals(BigInteger.ZERO) && conValue(m).signum() != d.signum())) {
      System.out.println("FAIL w34y: divMod sign/bound n=" + n + " d=" + d);
      return 1;
    }
    if (conValue(r).abs().compareTo(ad) >= 0
        || (!conValue(r).equals(BigInteger.ZERO) && conValue(r).signum() != n.signum())) {
      System.out.println("FAIL w34y: quotRem sign/bound n=" + n + " d=" + d);
      return 1;
    }
    return 0;
  }

  private static void pairParityAndLaws() {
    Fiber f = new Fiber(10000000, 10000000, false);
    int fails = 0;
    long[] smalls = {0, 1, -1, 2, -2, 127, -128, 255, 256,
        Long.MAX_VALUE, Long.MIN_VALUE, 104729, -104729,
        0xFFFFFFFFL, 0x100000000L, -0x100000000L};
    for (long xn : smalls) {
      for (long xd : smalls) {
        if (xd == 0L) {
          continue;
        }
        fails += checkOnePair(f, BigInteger.valueOf(xn), BigInteger.valueOf(xd));
      }
    }
    check("w34y: small pair parity", fails == 0);
    // 1..260-bit wide pairs, all sign combos (covers integer-divmod shapes).
    Random rnd = new Random(34821);
    fails = 0;
    for (int i = 0; i < 400; i++) {
      int bn = 1 + rnd.nextInt(260);
      int bd = 1 + rnd.nextInt(260);
      BigInteger n = new BigInteger(bn, rnd);
      if (rnd.nextBoolean()) {
        n = n.negate();
      }
      BigInteger d = new BigInteger(bd, rnd);
      if (d.signum() == 0) {
        d = BigInteger.ONE;
      }
      if (rnd.nextBoolean()) {
        d = d.negate();
      }
      fails += checkOnePair(f, n, d);
    }
    check("w34y: wide pair parity", fails == 0);
    info("pair-parity small=" + (smalls.length * (smalls.length - 1)) + " wide=400");
  }

  // ------------------------------------------------- (5) show parity

  private static String showViaPublic(Fiber f, BigInteger v) {
    Con c = BigNatOps.packInteger(f, v, INFO_IS, INFO_IP, INFO_IN);
    byte[] bytes = BigNatOps.integerToStringBytes(c, Integer.MAX_VALUE);
    if (bytes == null) {
      throw new AssertionError("w34y: show refused " + v.bitLength() + "b");
    }
    return new String(bytes, StandardCharsets.ISO_8859_1);
  }

  private static void showParity() {
    Fiber f = new Fiber(10000000, 10000000, false);
    // 1..65-limb serial leg: random dense values plus 2^k +/- 1 edges,
    // through the public integerToStringBytes entry (covers unwrap, the
    // serial engine, caps and sign handling).
    Random rnd = new Random(1337);
    int[] limbSizes = {1, 2, 3, 4, 5, 8, 9, 12, 16, 17, 24, 32, 33, 48, 64, 65};
    int fails = 0;
    for (int n : limbSizes) {
      for (int t = 0; t < 3; t++) {
        long[] mag = new long[n];
        for (int i = 0; i < n; i++) {
          mag[i] = rnd.nextLong();
        }
        mag[n - 1] |= 0x0100000000000000L;
        if (mag[n - 1] == 0L) {
          mag[n - 1] = 1L;
        }
        byte[] be = new byte[n * 8];
        for (int i = 0; i < n; i++) {
          for (int k = 0; k < 8; k++) {
            be[(n - 1 - i) * 8 + k] = (byte) (mag[i] >>> (56 - 8 * k));
          }
        }
        BigInteger ref = new BigInteger(1, be);
        if (!ref.toString().equals(showViaPublic(f, ref))) {
          System.out.println("FAIL w34y: show limbs=" + n);
          fails++;
        }
      }
    }
    for (int k : new int[] {63, 64, 65, 127, 128, 129, 1000, 4095, 4096, 4097}) {
      for (BigInteger v : new BigInteger[] {
          BigInteger.TWO.pow(k), BigInteger.TWO.pow(k).subtract(BigInteger.ONE),
          BigInteger.TWO.pow(k).add(BigInteger.valueOf(12345))}) {
        if (!v.toString().equals(showViaPublic(f, v))) {
          System.out.println("FAIL w34y: show edge 2^" + k);
          fails++;
        }
      }
    }
    check("w34y: show serial-leg parity", fails == 0);
    // The 1048576-bit crossover leg (single shot, BigInteger oracle).
    BigInteger big = BigInteger.TWO.pow(1048576).add(BigInteger.valueOf(12345));
    String got = showViaPublic(f, big);
    check("w34y: show 1048576-bit parity",
        big.toString().equals(got) && got.length() == 315653);
    info("show-parity limbs=" + limbSizes.length + "x3 edges=30 big1M=" + got.length() + "digits");
  }

  // --------------------------------------------- (6) arith round parity

  private static void arithRoundParity() {
    Fiber f = new Fiber(10000000, 10000000, false);
    BigInteger mod = BigInteger.TWO.pow(4096).subtract(BigInteger.valueOf(159));
    Con m = BigNatOps.packInteger(f, mod, INFO_IS, INFO_IP, INFO_IN);
    BigInteger[] nums = {
        BigInteger.valueOf(6364136223846793005L).multiply(BigInteger.valueOf(3)),
        mod.subtract(BigInteger.ONE),
        mod.subtract(BigInteger.valueOf(159)),
        mod,
        mod.add(BigInteger.ONE),
        mod.add(BigInteger.TWO.pow(100)),
        mod.multiply(BigInteger.valueOf(3)).add(BigInteger.valueOf(7)),
        BigInteger.ZERO,
        BigInteger.valueOf(42),
    };
    int fails = 0;
    for (BigInteger nv : nums) {
      Con a = BigNatOps.packInteger(f, nv, INFO_IS, INFO_IP, INFO_IN);
      if (!BigNatOps.integerMod(f, a, m, INFO_IS, INFO_IP, INFO_IN)) {
        System.out.println("FAIL w34y: arith mod refused " + nv.bitLength() + "b");
        fails++;
        continue;
      }
      if (!nv.mod(mod).equals(conValue(f.r[0]))) {
        System.out.println("FAIL w34y: arith mod mismatch");
        fails++;
      }
    }
    // One full arithKernel-shaped round: acc + x*y mod m.
    BigInteger acc = mod.subtract(BigInteger.valueOf(987654321));
    BigInteger x = BigInteger.valueOf(6364136223846793005L).multiply(BigInteger.valueOf(11));
    BigInteger y = BigInteger.valueOf(1442695040888963407L).multiply(BigInteger.valueOf(13));
    Con cAcc = BigNatOps.packInteger(f, acc, INFO_IS, INFO_IP, INFO_IN);
    Con cx = BigNatOps.packInteger(f, x, INFO_IS, INFO_IP, INFO_IN);
    Con cy = BigNatOps.packInteger(f, y, INFO_IS, INFO_IP, INFO_IN);
    boolean ok = BigNatOps.integerMul(f, cx, cy, INFO_IS, INFO_IP, INFO_IN);
    Con p = ok ? (Con) f.r[0] : null;
    ok = ok && BigNatOps.integerAdd(f, cAcc, p, INFO_IS, INFO_IP, INFO_IN);
    Con s = ok ? (Con) f.r[0] : null;
    ok = ok && BigNatOps.integerMod(f, s, m, INFO_IS, INFO_IP, INFO_IN);
    check("w34y: arith round runs", ok);
    if (ok && !acc.add(x.multiply(y)).mod(mod).equals(conValue(f.r[0]))) {
      System.out.println("FAIL w34y: arith round mismatch");
      fails++;
    }
    check("w34y: arith parity", fails == 0);
    info("arith-parity shapes=" + nums.length + "+round");
  }

  // ------------------------------------------------- (7) weak lifecycle

  private static final Info BOX_INFO =
      Info.constructor("W34Y.Box", 1, new byte[] {Abi.REP_REF});

  // --------------------------------------- (8) report-only micro-timings

  private static long timeOp(Runnable r, int warmup, int reps) {
    for (int i = 0; i < warmup; i++) {
      r.run();
    }
    long t0 = System.nanoTime();
    for (int i = 0; i < reps; i++) {
      r.run();
    }
    return (System.nanoTime() - t0) / reps;
  }

  private static void reportTimings() {
    Fiber f = new Fiber(10000000, 10000000, false);
    // show kernel, 65 limbs (banked WO-W34Y session: ~34us before and after;
    // the serial engine stands — D&C splits lost — so no delta is expected).
    BigInteger showIn = BigInteger.TWO.pow(4096).add(BigInteger.valueOf(12345));
    Con showCon = BigNatOps.packInteger(f, showIn, INFO_IS, INFO_IP, INFO_IN);
    long showNs = timeOp(
        () -> BigNatOps.integerToStringBytes(showCon, Integer.MAX_VALUE), 10, 30);
    info("timing show-65limb ns/op=" + showNs + " (banked before ~34000)");

    // Equal-top-limb below-modulus (banked: 35ns before -> ~14ns after).
    BigInteger mod = BigInteger.TWO.pow(4096).subtract(BigInteger.valueOf(159));
    Con m = BigNatOps.packInteger(f, mod, INFO_IS, INFO_IP, INFO_IN);
    Con below = BigNatOps.packInteger(f, mod.subtract(BigInteger.ONE),
        INFO_IS, INFO_IP, INFO_IN);
    long modNs = timeOp(() -> BigNatOps.integerMod(f, below, m,
        INFO_IS, INFO_IP, INFO_IN), 5000, 60000);
    info("timing mod-equal-top ns/op=" + modNs + " (banked before 35)");

    // Primed quotRem+divMod on 200-bit pairs (banked: ~507ns before).
    Random rnd = new Random(777);
    Con[] ns = new Con[16];
    Con[] ds = new Con[16];
    for (int i = 0; i < 16; i++) {
      BigInteger n = new BigInteger(200, rnd);
      if (rnd.nextBoolean()) {
        n = n.negate();
      }
      BigInteger d = new BigInteger(200, rnd);
      if (rnd.nextBoolean()) {
        d = d.negate();
      }
      ns[i] = BigNatOps.packInteger(f, n, INFO_IS, INFO_IP, INFO_IN);
      ds[i] = BigNatOps.packInteger(f, d, INFO_IS, INFO_IP, INFO_IN);
    }
    long pairNs = timeOp(() -> {
      for (int i = 0; i < 16; i++) {
        BigNatOps.integerQuotRem(f, ns[i], ds[i], INFO_IS, INFO_IP, INFO_IN);
        BigNatOps.integerDivMod(f, ns[i], ds[i], INFO_IS, INFO_IP, INFO_IN);
      }
    }, 500, 500) / 16;
    info("timing primed-pair ns/op=" + pairNs + " (banked before ~507)");

    // Weak mkNoFinalizer + explicit-finalize lifecycle (banked: ~418ns).
    Con key = new Con.R1(BOX_INFO, "k");
    long weakNs = timeOp(() -> {
      Weak.mkNoFinalizer(f, key, key);
      Weak.finalizeExplicit(f, f.r[0]);
    }, 2000, 20000);
    info("timing weak-lifecycle ns/op=" + weakNs + " (banked before ~418)");
  }

  private static void weakLifecycle() {
    Fiber f = new Fiber(100000, 100000, false);
    Con key = new Con.R1(BOX_INFO, "k");
    Con val = new Con.R1(BOX_INFO, "v");
    check("w34y: weak mkNoFinalizer", Weak.mkNoFinalizer(f, key, key) == Abi.RETURN);
    Object w = f.r[0];
    check("w34y: weak wrapper published", w instanceof Weak);
    check("w34y: weak deref live",
        Weak.deRef(f, w) == Abi.RETURN && f.w[0] == 1 && f.r[0] == key);
    check("w34y: weak explicit finalize",
        Weak.finalizeExplicit(f, w) == Abi.RETURN && f.w[0] == 0 && f.r[0] == Weak.DUMMY);
    check("w34y: weak deref dead",
        Weak.deRef(f, w) == Abi.RETURN && f.w[0] == 0 && f.r[0] == Weak.DUMMY);
    check("w34y: weak double finalize loses",
        Weak.finalizeExplicit(f, w) == Abi.RETURN && f.w[0] == 0);
    info("weak-lifecycle ok");
  }
}
