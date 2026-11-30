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
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.PeepholeLicmPass;
import ghcjvm.rts.Abi;
import ghcjvm.rts.AotWarmupMain;
import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Random;
import java.util.Set;

/**
 * Wave 28F Stage-3E Gate-1: bignum {@code arith} under {@code 8.0x}.
 *
 * <p>Covers the four Stage-3E slices in one focused check:
 *
 * <ul>
 *   <li>Test 1: exhaustive edge plus randomized {@link BigInteger}
 *   differential fuzz (3,000+ cases) across the six new {@code $jvmDirect}
 *   helpers ({@code integerMulWordDirect}, {@code integerMul2WordsDirect},
 *   {@code integerAddWordDirect}, {@code integerAdd2WordsDirect},
 *   {@code integerMulWordAddDirect}, {@code integerMulAddDirect}) plus
 *   {@code integerAdd/Sub/MulDirect}, {@code isSmallVsWide}, and {@link
 *   ByteArray#canonicalBigNatWordsOrNull} (including pinned backings and
 *   evaluated/unevaluated {@link Thunk}s).</li>
 *   <li>Test 2: {@code PeepholeLicmPass} {@code inline-loop-worker}: two
 *   {@code $wlimb} call sites inside one {@code $wgo} loop inline cleanly
 *   with no binder collision, while recursive or huge functions stay out
 *   of line.</li>
 *   <li>Test 3: end-to-end compile and execution of the
 *   {@code bignum-arith-show} {@code arithKernel} + {@code $wlimb} module
 *   ({@code --opt-jstg}): {@link Loader#check} passes, the fused helpers
 *   appear in the constant pool, one fused {@code jd*$jvmDirect} loop
 *   worker carries zero {@code b*$jvmDirect} calls, and execution matches
 *   the {@link BigInteger} reference (including zero-modulus laziness and
 *   the {@code divZeroError} arm).</li>
 *   <li>Test 4: {@link AotWarmupMain#trainBigNatOps} runs cleanly.</li>
 * </ul>
 */
public final class Wave28FS3EBignumArithSub8xCheck {
  private static Path fixturePath;
  private static Path harnessPath;
  private static Path bootDocsDir;
  private static Path bootJarPath;

  private static int checks;
  private static final List<String> failures = new ArrayList<>();

  private static void check(boolean cond, String name) {
    checks++;
    if (!cond) {
      failures.add(name);
      System.out.println("FAIL " + name);
    }
  }

  private static void ok(String name) {
    checks++;
  }

  private static void fail(String name, String detail) {
    checks++;
    failures.add(name + " :: " + detail);
    System.out.println("FAIL " + name + " :: " + detail);
  }

  public static void main(String[] args) throws Exception {
    resolveInputs();
    fusedHelperFuzz();
    if (!failures.isEmpty()) {
      throw report();
    }
    inlineLoopWorker();
    if (!failures.isEmpty()) {
      throw report();
    }
    cliCodegenLoader();
    if (!failures.isEmpty()) {
      throw report();
    }
    arithKernelParity();
    if (!failures.isEmpty()) {
      throw report();
    }
    countedLoopFuzzAndSpeed();
    if (!failures.isEmpty()) {
      throw report();
    }
    warmupTrain();
    if (!failures.isEmpty()) {
      throw report();
    }
    System.out.println("ok wave28f-s3e-checks=" + checks);
  }

  private static AssertionError report() {
    return new AssertionError("wave28f-s3e failures=" + failures.size()
        + " checks=" + checks + " :: " + String.join("; ", failures));
  }

  private static Path firstExisting(String... names) {
    for (String n : names) {
      Path p = Paths.get(n);
      if (Files.exists(p)) {
        return p;
      }
    }
    return null;
  }

  private static void resolveInputs() {
    fixturePath = firstExisting(
        "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bignum-arith-show/Main.jstg.json",
        "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bignum-arith-show/Main.jstg.json");
    harnessPath = firstExisting(
        "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bignum-arith-show/BenchmarkHarness.jstg.json",
        "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bignum-arith-show/BenchmarkHarness.jstg.json");
    check(fixturePath != null, "w28f-s3e.fixture-present");
    check(harnessPath != null, "w28f-s3e.harness-present");
    bootDocsDir = firstExisting(".build/boot-archive/docs", "../../.build/boot-archive/docs");
    check(bootDocsDir != null && Files.isDirectory(bootDocsDir),
        "w28f-s3e.boot-docs-present");
    bootJarPath = firstExisting(
        ".build/boot-archive/boot-archive.jar", "../../.build/boot-archive/boot-archive.jar");
    check(bootJarPath != null && Files.isRegularFile(bootJarPath),
        "w28f-s3e.boot-archive-present");
    if (fixturePath == null || bootDocsDir == null || bootJarPath == null) {
      throw new IllegalStateException("missing check inputs beside the worktree");
    }
  }

  // ------------------------------------------------- Integer carrier helpers

  private static final Info INFO_IS =
      Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP =
      Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN =
      Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  private static Fiber intFiber() {
    return new Fiber(1000, 1000, false);
  }

  private static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 63) {
      return new Con.W1(INFO_IS, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(INFO_IP, BigNatOps.fromBigInteger(v));
    }
    return new Con.R1(INFO_IN, BigNatOps.fromBigInteger(v.negate()));
  }

  private static BigInteger decodeInteger(Object o) {
    if (o instanceof Con.W1 w) {
      return BigInteger.valueOf(w.w0);
    }
    if (o instanceof Con.R1 rc && rc.r0 instanceof ByteArray ba) {
      BigInteger mag = BigNatOps.toBigInteger(ba);
      return rc.info.tag == 2 ? mag : mag.negate();
    }
    throw new IllegalArgumentException("not an Integer con: " + o);
  }

  // --------------------------------- Test 2: inline-loop-worker

  private static int ordSeq = 100;

  private static Ident wId(String name, String module, String unit) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident wLocal(String name) {
    int ord = ordSeq++;
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  private static final List<Rep> INT1 = List.of(Rep.INT);

  private static Op wPrimop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit wIntLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static AltType wPrimAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  /**
   * Tiny worker {@code w(a, b) = case a +# b of t { default -> t }}:
   * reentrant, two formals, seven nodes, no lets, non-recursive.
   */
  private static Closure wWorker(Ident a, Ident b, Ident t) {
    Expr body = new CaseE(
        new OpE(wPrimop("+#"), List.of(new VarArg(a), new VarArg(b)), INT1, null),
        new Binder(t, INT1, false), wPrimAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(t, List.of()))));
    return new Closure("reentrant", "none", List.of(),
        List.of(new Binder(a, INT1, false), new Binder(b, INT1, false)),
        body, INT1, false);
  }

  /**
   * Loop {@code loop(i, a)} with three saturated worker sites (two
   * scrutinee, one standalone) plus a self-call, all under 120 nodes.
   */
  private static Closure wLoop(Ident w, Ident loop, Ident i, Ident a, Ident t1,
      Ident t2, Ident wt) {
    Expr selfTail = new CaseE(
        new App(w, List.of(new VarArg(t1), new VarArg(a))),
        new Binder(t2, INT1, false), wPrimAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(loop, List.of(new VarArg(t1), new VarArg(t2))))));
    Expr standalone = new CaseE(
        new App(i, List.of()),
        new Binder(wLocal("wtIn"), INT1, false), wPrimAlt(),
        List.of(
            new Alt("lit", null, wIntLit("1"), List.of(),
                new App(w, List.of(new VarArg(t1), new VarArg(a)))),
            new Alt("default", null, null, List.of(), selfTail)));
    Expr inner = new CaseE(
        new App(w, List.of(new VarArg(i), new VarArg(a))),
        new Binder(t1, INT1, false), wPrimAlt(),
        List.of(new Alt("default", null, null, List.of(), standalone)));
    Expr body = new CaseE(
        new App(i, List.of()),
        new Binder(wt, INT1, false), wPrimAlt(),
        List.of(
            new Alt("lit", null, wIntLit("0"), List.of(),
                new App(a, List.of())),
            new Alt("default", null, null, List.of(), inner)));
    return new Closure("reentrant", "none", List.of(loop),
        List.of(new Binder(i, INT1, false), new Binder(a, INT1, false)),
        body, INT1, false);
  }

  /**
   * Huge worker body: a 30-deep default-case spine (well over the 64-node
   * loop-worker gate).
   *
   * <p>rem-p2-perf-sub2x-bignum-alloc: every default arm binds its
   * scrutinee and the next layer scrutinizes that binder, so no layer
   * folds ({@code case-var-alias-fold} requires binder-free arms) and
   * no binder is dead. The previous binder-free spine folded away in
   * phase 1 (each layer was {@code case v of _ {default -> ...}} over a
   * bare variable), leaving a 1-node worker that inlined everywhere and
   * exercising none of the huge-stays-out gate this leg pins.
   */
  private static Closure bigWorker(Ident a, Ident b) {
    Ident[] vs = new Ident[30];
    for (int k = 0; k < 30; k++) {
      vs[k] = wLocal("bigv" + k);
    }
    Expr e = new App(vs[29], List.of());
    for (int k = 29; k >= 0; k--) {
      Ident c = wLocal("bigc" + k);
      Ident scrut = k == 0 ? a : vs[k - 1];
      e = new CaseE(new App(scrut, List.of()), new Binder(c, INT1, false), wPrimAlt(),
          List.of(new Alt("default", null, null,
              List.of(new Binder(vs[k], INT1, false)), e)));
    }
    return new Closure("reentrant", "none", List.of(),
        List.of(new Binder(a, INT1, false), new Binder(b, INT1, false)),
        e, INT1, false);
  }

  /** Recursive worker: calls itself, so it must never inline. */
  private static Closure recWorker(Ident self, Ident a, Ident b, Ident t) {
    Expr body = new CaseE(
        new App(a, List.of()),
        new Binder(t, INT1, false), wPrimAlt(),
        List.of(
            new Alt("lit", null, wIntLit("0"), List.of(), new App(b, List.of())),
            new Alt("default", null, null, List.of(),
                new App(self, List.of(new VarArg(a), new VarArg(b))))));
    return new Closure("reentrant", "none", List.of(),
        List.of(new Binder(a, INT1, false), new Binder(b, INT1, false)),
        body, INT1, false);
  }

  private static Doc wSyntheticDoc() {
    String unit = "w3e";
    String module = "W3ELoop";
    Ident w = wId("w", module, unit);
    Ident big = wId("big", module, unit);
    Ident rec = wId("rec", module, unit);
    Ident loop = wLocal("loop");
    Ident loop2 = wLocal("loop2");
    Ident entry = wId("entry", module, unit);
    Ident entry2 = wId("entry2", module, unit);
    Ident entry3 = wId("entry3", module, unit);
    Ident i = wLocal("i");
    Ident a = wLocal("a");
    Ident t1 = wLocal("t1");
    Ident t2 = wLocal("t2");
    Ident wt = wLocal("wt");
    Ident ba = wLocal("ba");
    Ident bb = wLocal("bb");
    Ident bt = wLocal("bt");
    Ident ra = wLocal("ra");
    Ident rb = wLocal("rb");
    Ident rt = wLocal("rt");
    // loop over w: three saturated sites + self-call.
    Closure loopCl = wLoop(w, loop, i, a, t1, t2, wt);
    Ident ei = wLocal("ei");
    Ident ea = wLocal("ea");
    Bind entryB = new Bind(new Binder(entry, INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(ei, INT1, false), new Binder(ea, INT1, false)),
            new LetE(false, true,
                List.of(new Bind(new Binder(loop, INT1, false), loopCl)),
                new App(loop, List.of(new VarArg(ei), new VarArg(ea)))),
            INT1, false));
    // loop over big: huge callee must stay out of line (two sites).
    Closure bigLoopCl = wLoop(big, loop2, ba, bb, bt, wLocal("bt2"), wLocal("wt2"));
    Ident eba = wLocal("eba");
    Ident ebb = wLocal("ebb");
    Bind entry2B = new Bind(new Binder(entry2, INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(eba, INT1, false), new Binder(ebb, INT1, false)),
            new LetE(false, true,
                List.of(new Bind(new Binder(loop2, INT1, false), bigLoopCl)),
                new App(loop2, List.of(new VarArg(eba), new VarArg(ebb)))),
            INT1, false));
    // loop over rec: recursive callee must stay out of line.
    Ident rl = wLocal("rloop");
    Ident ri = wLocal("ri");
    Ident rj = wLocal("rj");
    Ident rk = wLocal("rk");
    Ident rw = wLocal("rw");
    Closure recLoopCl = wLoop(rec, rl, ri, rj, rk, wLocal("rk2"), rw);
    Ident eri = wLocal("eri");
    Ident erj = wLocal("erj");
    Bind entry3B = new Bind(new Binder(entry3, INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(eri, INT1, false), new Binder(erj, INT1, false)),
            new LetE(false, true,
                List.of(new Bind(new Binder(rl, INT1, false), recLoopCl)),
                new App(rl, List.of(new VarArg(eri), new VarArg(erj)))),
            INT1, false));
    Bind wB = new Bind(new Binder(w, INT1, true),
        wWorker(wLocal("wa"), wLocal("wb"), wLocal("wtw")));
    // 2-arg join-point worker inlined into a top-level Rec binding (reproducer
    // for NoFib real/anna & real/infer: flattenSingleArgTailJoin leaves 2-arg
    // joins intact, and inlineInTopBind must sync the cloned join's free list
    // against the caller's outer locals).
    Ident wj2 = wId("wj2", module, unit);
    Ident topRec = wId("topRec", module, unit);
    Ident ja = wLocal("ja");
    Ident jb = wLocal("jb");
    Ident j2 = wLocal("j2");
    Ident ju = wLocal("ju");
    Ident jv = wLocal("jv");
    Ident jsum = wLocal("jsum");
    Closure j2Cl = new Closure("jumped-to", "none", List.of(jb),
        List.of(new Binder(ju, INT1, false), new Binder(jv, INT1, false)),
        new CaseE(
            new OpE(wPrimop("+#"), List.of(new VarArg(ju), new VarArg(jb)), INT1, null),
            new Binder(jsum, INT1, false), wPrimAlt(),
            List.of(new Alt("default", null, null, List.of(), new App(jsum, List.of())))),
        INT1, false);
    Bind wj2B = new Bind(new Binder(wj2, INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(ja, INT1, false), new Binder(jb, INT1, false)),
            new LetE(true, false, List.of(new Bind(new Binder(j2, INT1, false), j2Cl)),
                new App(j2, List.of(new VarArg(ja), new VarArg(ja)))),
            INT1, false));
    Ident tx = wLocal("tx");
    Ident ty = wLocal("ty");
    Ident tt = wLocal("tt");
    Bind topRecB = new Bind(new Binder(topRec, INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(tx, INT1, false), new Binder(ty, INT1, false)),
            new CaseE(
                new App(tx, List.of()),
                new Binder(tt, INT1, false), wPrimAlt(),
                List.of(
                    new Alt("lit", null, wIntLit("0"), List.of(),
                        new App(wj2, List.of(new VarArg(tx), new VarArg(ty)))),
                    new Alt("default", null, null, List.of(),
                        new App(topRec, List.of(new VarArg(ty), new VarArg(tx)))))),
            INT1, false));
    Bind bigB = new Bind(new Binder(big, INT1, true),
        bigWorker(wLocal("bwa"), wLocal("bwb")));
    Bind recB = new Bind(new Binder(rec, INT1, true), recWorker(rec, ra, rb, rt));
    List<Item> items = List.of(
        new BindGroup(false, List.of(wB)),
        new BindGroup(false, List.of(wj2B)),
        new BindGroup(false, List.of(bigB)),
        new BindGroup(true, List.of(recB)),
        new BindGroup(true, List.of(topRecB)),
        new BindGroup(false, List.of(entryB)),
        new BindGroup(false, List.of(entry2B)),
        new BindGroup(false, List.of(entry3B)));
    return new Doc(unit, module, List.of(), items, Map.of(), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static long countApps(Expr e, String funName) {
    long n = 0;
    if (e instanceof App a) {
      if (a.fun().name().equals(funName)) {
        n++;
      }
    } else if (e instanceof CaseE c) {
      n += countApps(c.scrut(), funName);
      for (Alt al : c.alts()) {
        n += countApps(al.rhs(), funName);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          n += countApps(c.body(), funName);
        }
      }
      n += countApps(l.body(), funName);
    } else if (e instanceof TickE t) {
      n += countApps(t.body(), funName);
    }
    return n;
  }

  private static void collectBinderKeys(Expr e, List<String> out) {
    if (e instanceof App) {
      return;
    } else if (e instanceof ConE) {
      return;
    } else if (e instanceof OpE) {
      return;
    } else if (e instanceof CaseE c) {
      out.add(c.binder().id().key());
      collectBinderKeys(c.scrut(), out);
      for (Alt al : c.alts()) {
        for (Binder b : al.binders()) {
          out.add(b.id().key());
        }
        collectBinderKeys(al.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        out.add(b.binder().id().key());
        if (b.rhs() instanceof Closure c) {
          for (Binder ab : c.args()) {
            out.add(ab.id().key());
          }
          collectBinderKeys(c.body(), out);
        }
      }
      collectBinderKeys(l.body(), out);
    } else if (e instanceof TickE t) {
      collectBinderKeys(t.body(), out);
    }
  }

  private static List<String> docBinderKeys(Doc doc) {
    List<String> out = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          out.add(b.binder().id().key());
          if (b.rhs() instanceof Closure c) {
            for (Binder ab : c.args()) {
              out.add(ab.id().key());
            }
            collectBinderKeys(c.body(), out);
          }
        }
      }
    }
    return out;
  }

  private static long countAppsInDoc(Doc doc, String funName) {
    long n = 0;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c) {
            n += countApps(c.body(), funName);
          }
        }
      }
    }
    return n;
  }

  private static void inlineLoopWorker() throws Exception {
    Doc doc = wSyntheticDoc();
    try {
      JstgVerify.verify(doc);
      ok("w28f-s3e.synthetic-verify-pre");
    } catch (Exception e) {
      fail("w28f-s3e.synthetic-verify-pre", String.valueOf(e));
      return;
    }
    OptCtx ctx = new OptCtx(true, 4);
    Doc opt = JstgOpt.run(doc, "default", ctx);
    try {
      JstgVerify.verify(opt);
      ok("w28f-s3e.synthetic-verify-post");
    } catch (Exception e) {
      fail("w28f-s3e.synthetic-verify-post", String.valueOf(e));
      return;
    }
    long inl = ctx.statsFor(PeepholeLicmPass.NAME).counters()
        .getOrDefault("rewrote/inline-loop-worker", 0L);
    System.out.println("info w28f-s3e.synthetic-inline-loop-worker=" + inl);
    check(inl >= 3, "w28f-s3e.synthetic-inline-fires");
    check(countAppsInDoc(opt, "w") == 0, "w28f-s3e.synthetic-w-fully-inlined");
    check(countAppsInDoc(opt, "big") >= 3, "w28f-s3e.synthetic-big-stays-out");
    check(countAppsInDoc(opt, "rec") >= 4, "w28f-s3e.synthetic-rec-stays-out");
    List<String> keys = docBinderKeys(opt);
    check(new HashSet<>(keys).size() == keys.size(),
        "w28f-s3e.synthetic-no-binder-collision");
    // The real fixture: $wlimb inlines twice into the $wgo loop.
    Doc fixture = Reader.read(Files.readAllBytes(fixturePath));
    OptCtx fctx = new OptCtx(true, 4);
    Doc fopt = JstgOpt.run(fixture, "default", fctx);
    try {
      JstgVerify.verify(fopt);
      ok("w28f-s3e.fixture-verify-post-opt");
    } catch (Exception e) {
      fail("w28f-s3e.fixture-verify-post-opt", String.valueOf(e));
      return;
    }
    long finl = fctx.statsFor(PeepholeLicmPass.NAME).counters()
        .getOrDefault("rewrote/inline-loop-worker", 0L);
    System.out.println("info w28f-s3e.fixture-inline-loop-worker=" + finl);
    check(finl >= 2, "w28f-s3e.fixture-inline-fires");
    long wlimbPre = countAppsInDoc(fixture, "$wlimb");
    Closure nzLoop = findClosureContainingName(fopt, "_nz");
    if (nzLoop == null) {
      // Zero-peel licm-nonzero-int + dead $wlimb elision allows join-loop-lift
      // (StreamFoldFusionPass) to hoist $wgo_nz all the way to a top-level
      // static 5-arg worker sff_jloop(acc, r, modulus, seed, rounds)!
      for (Item item : fopt.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            if (b.rhs() instanceof Closure c
                && b.binder().id().name() != null
                && b.binder().id().name().startsWith("sff_jloop")
                && c.args().size() == 5) {
              nzLoop = c;
              break;
            }
          }
        }
      }
    }
    check(nzLoop != null, "w28f-s3e.fixture-nz-loop-present");
    if (nzLoop != null) {
      long wlimbNzPost = countApps(nzLoop.body(), "$wlimb");
      Closure main2Post = findClosureContainingName(fopt, "main2");
      long wlimbMain2Post = main2Post != null ? countApps(main2Post.body(), "$wlimb") : -1L;
      System.out.println("info w28f-s3e.wlimb-apps pre=" + wlimbPre
          + " nzPost=" + wlimbNzPost + " main2Post=" + wlimbMain2Post);
      check(wlimbPre >= 2 && wlimbNzPost == 0 && wlimbMain2Post == 0,
          "w28f-s3e.fixture-wlimb-inlined-away");
      List<String> nzKeys = new ArrayList<>();
      for (Binder b : nzLoop.args()) {
        nzKeys.add(b.id().key());
      }
      collectBinderKeys(nzLoop.body(), nzKeys);
      check(new HashSet<>(nzKeys).size() == nzKeys.size(),
          "w28f-s3e.fixture-no-binder-collision");
    }
  }

  private static Closure findClosureContainingName(Doc doc, String substr) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c) {
            if (b.binder().id().name() != null && b.binder().id().name().contains(substr)) {
              return c;
            }
            Closure hit = findClosureInExpr(c.body(), substr);
            if (hit != null) {
              return hit;
            }
          }
        }
      }
    }
    return null;
  }

  private static Closure findClosureInExpr(Expr e, String substr) {
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          if (b.binder().id().name() != null && b.binder().id().name().contains(substr)) {
            return c;
          }
          Closure hit = findClosureInExpr(c.body(), substr);
          if (hit != null) {
            return hit;
          }
        }
      }
      return findClosureInExpr(l.body(), substr);
    }
    if (e instanceof CaseE c) {
      Closure hs = findClosureInExpr(c.scrut(), substr);
      if (hs != null) {
        return hs;
      }
      for (Alt a : c.alts()) {
        Closure ha = findClosureInExpr(a.rhs(), substr);
        if (ha != null) {
          return ha;
        }
      }
    }
    if (e instanceof TickE t) {
      return findClosureInExpr(t.body(), substr);
    }
    return null;
  }

  // ----------------- Test 3: end-to-end compile, loader, pool, execute

  private static Map<String, byte[]> jarEntries(Path jar) throws Exception {
    Map<String, byte[]> out = new LinkedHashMap<>();
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
      var en = jf.entries();
      while (en.hasMoreElements()) {
        var e = en.nextElement();
        if (e.isDirectory()) {
          continue;
        }
        String n = e.getName();
        if (n.endsWith(".class") || n.endsWith(".link.json")) {
          try (var in = jf.getInputStream(e)) {
            out.put(n, in.readAllBytes());
          }
        }
      }
    }
    return out;
  }

  private static boolean bytesContain(byte[] haystack, String needle) {
    byte[] n = needle.getBytes(StandardCharsets.US_ASCII);
    outer:
    for (int i = 0; i + n.length <= haystack.length; i++) {
      for (int j = 0; j < n.length; j++) {
        if (haystack[i + j] != n[j]) {
          continue outer;
        }
      }
      return true;
    }
    return false;
  }

  private static void cliCodegenLoader() throws Exception {
    Path work = Files.createTempDirectory("w28f-s3e-");
    Path jar = work.resolve("s3e.jar");
    Path statsJson = work.resolve("stats.json");
    List<String> argv = new ArrayList<>(List.of("--opt-jstg=default", "--jar",
        jar.toString(), "--boot-docs", bootDocsDir.toString(),
        "--stats-json", statsJson.toString(),
        fixturePath.toString()));
    if (harnessPath != null && Files.isRegularFile(harnessPath)) {
      argv.add(harnessPath.toString());
    }
    int status = Main.run(argv.toArray(new String[0]));
    check(status == 0, "w28f-s3e.real-compile");
    if (status != 0) {
      return;
    }
    Map<String, byte[]> app;
    try {
      app = jarEntries(jar);
    } catch (Exception e) {
      fail("w28f-s3e.real-jar", String.valueOf(e));
      return;
    }
    byte[] mainClass = null;
    for (Map.Entry<String, byte[]> e : app.entrySet()) {
      if (e.getKey().endsWith("hs/main/Main.class")
          || e.getKey().endsWith("hs_main_Main.class")
          || e.getKey().equals("hs/main/Main.class")) {
        mainClass = e.getValue();
        String name = e.getKey().substring(0, e.getKey().length() - ".class".length());
        try {
          Loader.check(name, name, e.getValue());
          ok("w28f-s3e.loader-check-main");
        } catch (Loader.Rejected ex) {
          fail("w28f-s3e.loader-check-main", name + ": " + ex.getMessage());
          return;
        }
        break;
      }
    }
    if (mainClass == null) {
      for (Map.Entry<String, byte[]> e : app.entrySet()) {
        if (e.getKey().endsWith("Main.class")) {
          mainClass = e.getValue();
          String name = e.getKey().substring(0, e.getKey().length() - ".class".length());
          try {
            Loader.check(name, name, e.getValue());
            ok("w28f-s3e.loader-check-main");
          } catch (Loader.Rejected ex) {
            fail("w28f-s3e.loader-check-main", name + ": " + ex.getMessage());
            return;
          }
          break;
        }
      }
    }
    check(mainClass != null, "w28f-s3e.main-class-present");
    if (mainClass == null) {
      return;
    }
    check(bytesContain(mainClass, "runCountedIntegerLoop"),
        "w28f-s3f.pool-counted-loop");
    fusedLoopHasNoFellowCalls(mainClass);
    Object root;
    try {
      root = Json.parse(Files.readAllBytes(statsJson));
    } catch (Exception e) {
      fail("w28f-s3e.stats-json", String.valueOf(e));
      return;
    }
    long inl = statsJsonCounter(root, PeepholeLicmPass.NAME, "rewrote/inline-loop-worker");
    System.out.println("info w28f-s3e.cli-inline-loop-worker=" + inl);
    check(inl >= 2, "w28f-s3e.cli-inline-fires");
  }

  private static long statsJsonCounter(Object root, String pass, String counter) throws Exception {
    Map<String, Object> top = Json.obj(root, "stats");
    Map<String, Object> agg = Json.obj(top.get("aggregate"), "stats.aggregate");
    Map<String, Object> passes = Json.obj(agg.get("passes"), "stats.passes");
    Object p = passes.get(pass);
    if (p == null) {
      return 0L;
    }
    Map<String, Object> pm = Json.obj(p, "stats.pass");
    Object counters = pm.get("counters");
    if (counters == null) {
      return 0L;
    }
    Object v = Json.obj(counters, "stats.counters").get(counter);
    if (v instanceof Number n) {
      return n.longValue();
    }
    return 0L;
  }

  /**
   * The inlined loop stays admitted as a {@code $jvmDirect} worker (either
   * hoisted top-level {@code b*$jvmDirect} via {@code join-loop-lift} or
   * lifted {@code jd*$jvmDirect}) with zero {@code b*$jvmDirect} fellow calls.
   */
  private static void fusedLoopHasNoFellowCalls(byte[] mainClass) throws Exception {
    List<MethodModel> methods = ClassFile.of().parse(mainClass).methods();
    int directWorkers = 0;
    int fusedWorkers = 0;
    for (MethodModel m : methods) {
      String name = m.methodName().stringValue();
      if (!name.matches("(?:b|jd)\\d+\\$jvmDirect")) {
        continue;
      }
      directWorkers++;
      if (m.code().isEmpty()) {
        continue;
      }
      boolean countedRunner = false;
      boolean fellow = false;
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof InvokeInstruction inv) {
          String owner = inv.method().owner().asInternalName();
          String callee = inv.method().name().stringValue();
          if (owner.equals("ghcjvm/rts/BigNatOps")
              && callee.equals("runCountedIntegerLoop")) {
            countedRunner = true;
          }
          if (callee.matches("b\\d+\\$jvmDirect") && !callee.equals(name)) {
            fellow = true;
          }
        }
      }
      if (countedRunner) {
        fusedWorkers++;
        check(!fellow, "w28f-s3f.counted-worker-no-fellow");
      }
    }
    check(directWorkers >= 1, "w28f-s3e.jd-worker-admitted");
    check(fusedWorkers == 1, "w28f-s3f.counted-loop-admitted");
    verifyCompiledMainCountedWorkerExec(mainClass);
  }

  /**
   * Load the real compiled {@code hs.main.Main} class, wire its {@code statics}
   * slots for {@code lvl5/lvl4/lvl6}, and invoke the compiled counted-loop
   * {@code $jvmDirect} worker directly across 5 seeds to prove zero aborts and
   * exact 4096-bit {@code arithKernelRef(4096, 32, seed)} parity!
   */
  private static void verifyCompiledMainCountedWorkerExec(byte[] mainClass) throws Exception {
    Loader loader = new Loader(Map.of("hs/main/Main", mainClass));
    Class<?> cls = loader.load("hs/main/Main", "hs/main/Main");
    java.lang.reflect.Constructor<?> ctor = cls.getDeclaredConstructors()[0];
    ctor.setAccessible(true);
    Class<?>[] pts = ctor.getParameterTypes();
    Object[] initArgs = new Object[pts.length];
    for (int i = 0; i < pts.length; i++) {
      if (pts[i].isArray()) {
        initArgs[i] = java.lang.reflect.Array.newInstance(pts[i].getComponentType(), 64);
      }
    }
    Code inst = (Code) ctor.newInstance(initArgs);
    Object[] statics = new Object[64];
    BigNatOps.cacheIntegerInfos(INFO_IS, INFO_IP, INFO_IN);
    ClassModel cm = ClassFile.of().parse(mainClass);
    String countedMethodName = null;
    for (MethodModel mm : cm.methods()) {
      String mn = mm.methodName().stringValue();
      if (mn.matches("(?:b|jd)\\d+\\$jvmDirect") && mm.code().isPresent()) {
        for (CodeElement el : mm.code().get().elementList()) {
          if (el instanceof InvokeInstruction inv
              && inv.method().name().stringValue().equals("runCountedIntegerLoop")) {
            countedMethodName = mn;
            break;
          }
        }
        if (countedMethodName != null) {
          break;
        }
      }
    }
    check(countedMethodName != null,
        "w28f-s3f.counted-method-found:" + countedMethodName);
    if (countedMethodName == null) {
      return;
    }
    List<Integer> countedStatics = new ArrayList<>();
    for (MethodModel mm : cm.methods()) {
      if (mm.methodName().stringValue().equals(countedMethodName) && mm.code().isPresent()) {
        List<CodeElement> els = mm.code().get().elementList();
        for (int i = 0; i + 2 < els.size(); i++) {
          if (els.get(i) instanceof java.lang.classfile.instruction.FieldInstruction fi
              && fi.field().name().stringValue().equals("statics")
              && els.get(i + 1) instanceof java.lang.classfile.instruction.ConstantInstruction ci
              && ci.constantValue() instanceof Integer sIdx) {
            countedStatics.add(sIdx);
          }
        }
      }
    }
    // Deduplicated invRefs in countedMethod: [lvl5, lvl4, lvl6] in AST appearance order!
    check(countedStatics.size() == 3, "w28f-s3f.counted-deduped-3-statics:" + countedStatics.size());
    if (countedStatics.size() == 3) {
      statics[countedStatics.get(0)] = conInteger(BigInteger.valueOf(1442695040888963407L));
      statics[countedStatics.get(1)] = conInteger(BigInteger.valueOf(6364136223846793005L));
      statics[countedStatics.get(2)] = conInteger(new BigInteger("9E3779B97F4A7C15", 16));
      java.lang.reflect.Field sf = cls.getDeclaredField("statics");
      sf.setAccessible(true);
      sf.set(inst, statics);
      // sff_jloop(acc, r, modulus, seed, rounds) -> (Fiber, Object, long, Object, long, long, int)
      java.lang.reflect.Method cmeth = cls.getDeclaredMethod(
          countedMethodName,
          Fiber.class, Object.class, long.class, Object.class, long.class, long.class, int.class);
      cmeth.setAccessible(true);
      Object modCon = conInteger(BigInteger.TWO.pow(4096).subtract(BigInteger.valueOf(159)));
      for (int seed : new int[] {0, 1, -1, 607263, -999999}) {
        Fiber f = intFiber();
        Object res = cmeth.invoke(
            inst, f, conInteger(BigInteger.ZERO), 0L, modCon, (long) seed, 32L, 64);
        BigInteger expected = arithKernelRef(4096, 32, seed);
        boolean exact = res instanceof Con && !f.jvmDirectAbort
            && decodeInteger(res).equals(expected);
        check(exact, "w28f-s3f.compiled-counted-exec-seed-" + seed + ":abort=" + f.jvmDirectAbort);
      }
    }
  }

  /** {@code limb} from {@code benchmarks/suite/tier2/bignum-arith-show/Main.hs}. */
  private static BigInteger limbValue(int seed, int r) {
    return BigInteger.valueOf(Math.abs((long) seed) + 1)
        .multiply(BigInteger.valueOf(6364136223846793005L))
        .add(BigInteger.valueOf(r).multiply(BigInteger.valueOf(1442695040888963407L)))
        .add(new BigInteger("9E3779B97F4A7C15", 16));
  }

  /** Reference {@code arithKernel} (floor {@code mod}, matching GHC). */
  private static BigInteger arithKernelRef(int bits, int rounds, int seed) {
    BigInteger modulus = BigInteger.TWO.pow(bits).subtract(BigInteger.valueOf(159));
    BigInteger acc = BigInteger.ZERO;
    for (int r = 0; r < rounds; r++) {
      BigInteger x = limbValue(seed, r).mod(modulus);
      BigInteger y = limbValue(seed + 104729, r + 1).mod(modulus);
      acc = acc.add(x.multiply(y)).mod(modulus);
    }
    return acc;
  }

  /**
   * Replay of {@code arithKernel} through the eager {@link BigNatOps} API
   * (one add/mul/mod chain per round, exactly like the STG loop body, and
   * exactly the helpers the fused artifact calls). Returns {@code null}
   * when a divisor refuses (STG takes the {@code divZeroError} arm), so the
   * caller observes laziness directly: zero rounds never touch the guard.
   */
  private static BigInteger arithKernelRun(int bits, int rounds, int seed, BigInteger modulus) {
    Object m = conInteger(modulus);
    Object acc = conInteger(BigInteger.ZERO);
    for (int r = 0; r < rounds; r++) {
      Object x = conInteger(limbValue(seed, r));
      Object y = conInteger(limbValue(seed + 104729, r + 1));
      Fiber f = intFiber();
      if (!BigNatOps.integerMod(f, x, m, INFO_IS, INFO_IP, INFO_IN)) {
        return null;
      }
      Object xm = f.r[0];
      f = intFiber();
      if (!BigNatOps.integerMod(f, y, m, INFO_IS, INFO_IP, INFO_IN)) {
        return null;
      }
      Object ym = f.r[0];
      f = intFiber();
      if (!BigNatOps.integerMul(f, xm, ym, INFO_IS, INFO_IP, INFO_IN)) {
        return null;
      }
      Object prod = f.r[0];
      f = intFiber();
      if (!BigNatOps.integerAdd(f, acc, prod, INFO_IS, INFO_IP, INFO_IN)) {
        return null;
      }
      Object sum = f.r[0];
      f = intFiber();
      if (!BigNatOps.integerMod(f, sum, m, INFO_IS, INFO_IP, INFO_IN)) {
        return null;
      }
      acc = f.r[0];
    }
    return decodeInteger(acc);
  }

  private static void arithKernelParity() {
    int bits = 4096;
    BigInteger modulus = BigInteger.TWO.pow(bits).subtract(BigInteger.valueOf(159));
    for (int rounds : new int[] {0, 1, 5, 32}) {
      for (int seed : new int[] {-100, -1, 0, 1, 42, 607263}) {
        BigInteger want = arithKernelRef(bits, rounds, seed);
        BigInteger got = arithKernelRun(bits, rounds, seed, modulus);
        if (got == null) {
          fail("w28f-s3e.kernel-answered", "rounds=" + rounds + " seed=" + seed);
          return;
        }
        if (!got.equals(want)) {
          fail("w28f-s3e.kernel-value",
              "rounds=" + rounds + " seed=" + seed + " want=" + want + " got=" + got);
          return;
        }
        ok("w28f-s3e.kernel-rounds-seed");
      }
    }
    // 0-iteration laziness: rounds = 0 with a zero modulus never evaluates
    // the mod guard, so the kernel answers 0 without raising.
    BigInteger gotZero = arithKernelRun(bits, 0, 7, BigInteger.ZERO);
    check(gotZero != null && gotZero.equals(BigInteger.ZERO),
        "w28f-s3e.kernel-zero-rounds-zero-modulus");
    // One iteration with a zero modulus refuses in the mod guard, which is
    // exactly the STG arm that raises divZeroError.
    Fiber f = intFiber();
    Object x = conInteger(limbValue(7, 0));
    Object zeroMod = conInteger(BigInteger.ZERO);
    check(!BigNatOps.integerMod(f, x, zeroMod, INFO_IS, INFO_IP, INFO_IN),
        "w28f-s3e.kernel-divZero-mod-refuses");
    check(BigNatOps.integerModDirect(intFiber(), x, zeroMod) == null,
        "w28f-s3e.kernel-divZero-direct-refuses");
    check(arithKernelRun(bits, 1, 7, BigInteger.ZERO) == null,
        "w28f-s3e.kernel-one-round-zero-modulus-refuses");
  }

  // -------------------------------------------------------- Test 4: warmup

  private static void warmupTrain() {
    int rc = AotWarmupMain.trainBigNatOps(200);
    check(rc == 1, "w28f-s3e.aot-warmup-train-passes");
  }

  /** Never-running code for unevaluated-thunk carriers. */
  private static final class NeverInt extends Code {
    final Info self = Info.thunk(this, 0, "w28fS3ENever");

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("w28fS3E: thunk forced");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Thunk unevaluatedThunk() {
    return new Thunk(new NeverInt().self, new long[0], new Object[0]);
  }

  private static Thunk evaluatedThunk(Object v) {
    Thunk t = new Thunk(new NeverInt().self, new long[0], new Object[0]);
    t.publish(v);
    return t;
  }

  private static BigInteger floorMod(BigInteger a, BigInteger b) {
    BigInteger[] qr = a.divideAndRemainder(b);
    if (qr[1].signum() != 0 && ((qr[1].signum() < 0) != (b.signum() < 0))) {
      qr[1] = qr[1].add(b);
    }
    return qr[1];
  }

  // --------------------------------------------- Test 1: fused helper fuzz

  private static List<BigInteger> s3eShapes() {
    BigInteger u64max = BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE);
    List<BigInteger> shapes = new ArrayList<>(List.of(
        BigInteger.ZERO,
        BigInteger.ONE,
        BigInteger.ONE.negate(),
        BigInteger.valueOf(Long.MAX_VALUE),
        BigInteger.valueOf(Long.MIN_VALUE),
        BigInteger.ONE.shiftLeft(63),
        BigInteger.ONE.shiftLeft(63).negate(),
        u64max,
        u64max.negate(),
        BigInteger.ONE.shiftLeft(64),
        BigInteger.ONE.shiftLeft(64).negate(),
        BigInteger.ONE.shiftLeft(64).add(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(100).add(BigInteger.valueOf(987654321L)),
        BigInteger.ONE.shiftLeft(100).add(BigInteger.valueOf(987654321L)).negate(),
        BigInteger.ONE.shiftLeft(127).subtract(BigInteger.ONE)));
    // 1..6-limb IP/IN neighborhoods (max, max+1 limb, shifted).
    for (int k = 1; k <= 6; k++) {
      BigInteger maxk = BigInteger.ONE.shiftLeft(64 * k).subtract(BigInteger.ONE);
      shapes.add(maxk);
      shapes.add(maxk.negate());
      shapes.add(BigInteger.ONE.shiftLeft(64 * k));
      shapes.add(BigInteger.ONE.shiftLeft(64 * k).negate());
      shapes.add(BigInteger.ONE.shiftLeft(64 * k - 1).add(BigInteger.valueOf(7)));
      shapes.add(BigInteger.ONE.shiftLeft(64 * k - 1).add(BigInteger.valueOf(7)).negate());
    }
    // bignum-arith-show shapes (64-limb modulus neighborhood).
    BigInteger mod64 = BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159));
    shapes.add(mod64);
    shapes.add(mod64.negate());
    shapes.add(mod64.subtract(BigInteger.ONE));
    shapes.add(BigInteger.ONE.shiftLeft(4096).add(BigInteger.valueOf(104729)));
    return shapes;
  }

  private static final long[] S3E_WORDS = {
      0L, 1L, -1L, 2L, 42L, -42L, 104729L,
      Long.MAX_VALUE, Long.MIN_VALUE,
      6364136223846793005L, 1442695040888963407L, -6364136223846793005L,
  };

  private static void checkValue(String op, String detail, BigInteger want, Con got) {
    if (got == null) {
      fail("w28f-s3e.fuzz-" + op + "-answered", detail);
      return;
    }
    BigInteger decoded;
    try {
      decoded = decodeInteger(got);
    } catch (Exception e) {
      fail("w28f-s3e.fuzz-" + op + "-decode", detail + " :: " + e);
      return;
    }
    if (!decoded.equals(want)) {
      fail("w28f-s3e.fuzz-" + op + "-value",
          detail + " want " + want + " got " + decoded);
      return;
    }
    ok("w28f-s3e.fuzz-" + op);
  }

  private static boolean smallVsWide(Con ca, Con cb) throws Exception {
    return (boolean) callSmallVsWide(ca, cb);
  }

  private static void fusedHelperFuzz() throws Exception {
    BigNatOps.cacheIntegerInfos(INFO_IS, INFO_IP, INFO_IN);
    List<BigInteger> shapes = s3eShapes();
    Fiber f = intFiber();
    int cases = 0;
    // Targeted Long.MIN_VALUE edges: -MIN_VALUE == MIN_VALUE (2^63 unsigned).
    BigInteger min = BigInteger.valueOf(Long.MIN_VALUE);
    BigInteger max = BigInteger.valueOf(Long.MAX_VALUE);
    long[] minWords = {Long.MIN_VALUE, Long.MIN_VALUE, -1L, 0L, 1L, Long.MAX_VALUE};
    for (long x : minWords) {
      for (long y : minWords) {
        BigInteger bx = BigInteger.valueOf(x);
        if (x == Long.MIN_VALUE) {
          bx = min;
        }
        checkValue("mul2words-edge", x + "*" + y, bx.multiply(BigInteger.valueOf(y)),
            BigNatOps.integerMul2WordsDirect(f, x, y));
        cases++;
        checkValue("add2words-edge", x + "+" + y, bx.add(BigInteger.valueOf(y)),
            BigNatOps.integerAdd2WordsDirect(f, x, y));
        cases++;
        if (!failures.isEmpty()) {
          return;
        }
      }
    }
    BigInteger u64max = BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE);
    BigInteger[][] minPairs = {
        {min, min}, {min, max}, {min, BigInteger.ONE}, {min, BigInteger.ONE.negate()},
        {u64max, min}, {u64max.negate(), min},
        {BigInteger.ZERO, min}, {min, BigInteger.ZERO},
    };
    for (BigInteger[] pair : minPairs) {
      BigInteger a = pair[0];
      BigInteger b = pair[1];
      Object ca = conInteger(a);
      Object cb = conInteger(b);
      checkValue("add-min", a + "+" + b, a.add(b),
          BigNatOps.integerAddDirect(f, ca, cb));
      cases++;
      checkValue("sub-min", a + "-" + b, a.subtract(b),
          BigNatOps.integerSubDirect(f, ca, cb));
      cases++;
      checkValue("mul-min", a + "*" + b, a.multiply(b),
          BigNatOps.integerMulDirect(f, ca, cb));
      cases++;
      checkValue("mulword-min", Long.MIN_VALUE + "*" + b,
          min.multiply(b), BigNatOps.integerMulWordDirect(f, Long.MIN_VALUE, cb));
      cases++;
      checkValue("addword-min", Long.MIN_VALUE + "+" + b,
          min.add(b), BigNatOps.integerAddWordDirect(f, Long.MIN_VALUE, cb));
      cases++;
      checkValue("mulwordadd-min", "(" + Long.MIN_VALUE + "*" + b + ")+" + a,
          min.multiply(b).add(a),
          BigNatOps.integerMulWordAddDirect(f, Long.MIN_VALUE, cb, ca));
      cases++;
      checkValue("muladd-min", "(" + a + "*" + b + ")+" + a,
          a.multiply(b).add(a), BigNatOps.integerMulAddDirect(f, ca, cb, ca));
      cases++;
      if (b.signum() != 0) {
        checkValue("mod-min", a + "%" + b, floorMod(a, b),
            BigNatOps.integerModDirect(f, ca, cb));
        cases++;
      }
      if (!failures.isEmpty()) {
        return;
      }
    }
    Random rng = new Random(0x28F3E1L);
    while (cases < 3000) {
      BigInteger a = shapes.get(rng.nextInt(shapes.size()));
      BigInteger b = shapes.get(rng.nextInt(shapes.size()));
      BigInteger c = shapes.get(rng.nextInt(shapes.size()));
      long x = S3E_WORDS[rng.nextInt(S3E_WORDS.length)];
      long y = S3E_WORDS[rng.nextInt(S3E_WORDS.length)];
      Object ca = conInteger(a);
      Object cb = conInteger(b);
      Object cc = conInteger(c);
      checkValue("add", a + "+" + b, a.add(b),
          BigNatOps.integerAddDirect(f, ca, cb));
      cases++;
      checkValue("sub", a + "-" + b, a.subtract(b),
          BigNatOps.integerSubDirect(f, ca, cb));
      cases++;
      checkValue("mul", a + "*" + b, a.multiply(b),
          BigNatOps.integerMulDirect(f, ca, cb));
      cases++;
      checkValue("mulword", x + "*" + b, BigInteger.valueOf(x).multiply(b),
          BigNatOps.integerMulWordDirect(f, x, cb));
      cases++;
      checkValue("addword", x + "+" + b, BigInteger.valueOf(x).add(b),
          BigNatOps.integerAddWordDirect(f, x, cb));
      cases++;
      checkValue("mul2words", x + "*" + y,
          BigInteger.valueOf(x).multiply(BigInteger.valueOf(y)),
          BigNatOps.integerMul2WordsDirect(f, x, y));
      cases++;
      checkValue("add2words", x + "+" + y,
          BigInteger.valueOf(x).add(BigInteger.valueOf(y)),
          BigNatOps.integerAdd2WordsDirect(f, x, y));
      cases++;
      checkValue("mulwordadd", "(" + x + "*" + b + ")+" + c,
          BigInteger.valueOf(x).multiply(b).add(c),
          BigNatOps.integerMulWordAddDirect(f, x, cb, cc));
      cases++;
      checkValue("muladd", "(" + a + "*" + b + ")+" + c,
          a.multiply(b).add(c), BigNatOps.integerMulAddDirect(f, ca, cb, cc));
      cases++;
      if (b.signum() != 0) {
        checkValue("mod", a + "%" + b, floorMod(a, b),
            BigNatOps.integerModDirect(f, ca, cb));
        cases++;
      }
      // isSmallVsWide contract: true requires a positive IP modulus
      // (m >= 2^63) and a non-negative dividend (IS >= 0 or IP); fewer
      // limbs than m or equal limbs with a strictly smaller top 64-bit
      // limb is always sufficient for 0 <= a < m. W34Y additionally
      // answers true for equal-top a < m (e.g. a = m - 1) via the full
      // down-limb walk, so the oracle pins soundness (true implies
      // 0 <= a < m) plus completeness on the sufficient condition --
      // not equality with the sufficient condition.
      Object cm = b.signum() > 0 ? conInteger(b) : conInteger(b.abs().add(BigInteger.ONE));
      BigInteger m = decodeInteger(cm);
      boolean gotSmall = smallVsWide((Con) ca, (Con) cm);
      int aLimbs = (a.abs().bitLength() + 63) / 64;
      int mLimbs = (m.bitLength() + 63) / 64;
      boolean wantSmall = ((Con) cm).info.tag == 2
          && a.signum() >= 0
          && (aLimbs < mLimbs
              || (aLimbs == mLimbs
                  && aLimbs > 0
                  && Long.compareUnsigned(
                          a.shiftRight((aLimbs - 1) * 64).longValue(),
                          m.shiftRight((mLimbs - 1) * 64).longValue())
                      < 0));
      check((gotSmall || !wantSmall) && (!gotSmall || (a.signum() >= 0 && a.compareTo(m) < 0)),
          "w28f-s3e.fuzz-issmallwide");
      cases++;
      if (!failures.isEmpty()) {
        return;
      }
    }
    System.out.println("info w28f-s3e.fuzz-cases=" + cases);
    check(failures.isEmpty(), "w28f-s3e.fused-differential-fuzz");
    thunkAndNullLegs();
    canonicalWordsLegs();
  }

  private static Object callSmallVsWide(Con ca, Con cb) throws Exception {
    var m = BigNatOps.class.getDeclaredMethod("isSmallVsWide", Con.class, Con.class);
    m.setAccessible(true);
    return m.invoke(null, ca, cb);
  }

  private static Object callCanonicalWords(ByteArray ba) throws Exception {
    var m = ByteArray.class.getDeclaredMethod("canonicalBigNatWordsOrNull");
    m.setAccessible(true);
    return m.invoke(ba);
  }

  /** Thunk carriers, null refusals, and charge deltas for every helper. */
  private static void thunkAndNullLegs() {
    Fiber f = intFiber();
    Object x = conInteger(BigInteger.valueOf(104729));
    Object y = conInteger(BigInteger.valueOf(-42));
    Object wide = conInteger(BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(7)));
    // Evaluated thunks answer exactly like bare cons.
    checkValue("mulword-evalthunk", "104729*-42", BigInteger.valueOf(104729 * -42L),
        BigNatOps.integerMulWordDirect(f, 104729L, evaluatedThunk(y)));
    checkValue("addword-evalthunk", "104729+-42", BigInteger.valueOf(104729 - 42L),
        BigNatOps.integerAddWordDirect(f, 104729L, evaluatedThunk(y)));
    checkValue("mulwordadd-evalthunk", "(104729*-42)+wide",
        BigInteger.valueOf(104729L).multiply(BigInteger.valueOf(-42L))
            .add(decodeInteger(wide)),
        BigNatOps.integerMulWordAddDirect(f, 104729L, evaluatedThunk(y), evaluatedThunk(wide)));
    checkValue("muladd-evalthunk", "(104729*-42)+wide",
        BigInteger.valueOf(104729L).multiply(BigInteger.valueOf(-42L))
            .add(decodeInteger(wide)),
        BigNatOps.integerMulAddDirect(f, evaluatedThunk(x), evaluatedThunk(y),
            evaluatedThunk(wide)));
    // Unevaluated thunks refuse with the charge untouched.
    Thunk lazy = unevaluatedThunk();
    check(unevaluatedThunkRefuses(f, lazy, x, y, wide),
        "w28f-s3e.unevaluated-thunk-refuses");
    // Null operands refuse with the charge untouched.
    long before = f.jvmDirectCharge;
    check(BigNatOps.integerMulWordDirect(f, 5L, null) == null
        && BigNatOps.integerAddWordDirect(f, 5L, null) == null
        && BigNatOps.integerMulWordAddDirect(f, 5L, x, null) == null
        && BigNatOps.integerMulWordAddDirect(f, 5L, null, x) == null
        && BigNatOps.integerMulAddDirect(f, null, x, y) == null
        && BigNatOps.integerMulAddDirect(f, x, null, y) == null
        && BigNatOps.integerMulAddDirect(f, x, y, null) == null
        && f.jvmDirectCharge == before,
        "w28f-s3e.null-operand-refuses-uncharged");
    // Non-Integer cons refuse: IS-shaped box with a bogus tag is invalid.
    Object bogus =
        new Con.W1(Info.constructor("IS", 99, new byte[] {Abi.REP_INT}), 3L);
    check(BigNatOps.integerMulWordDirect(f, 5L, bogus) == null
        && BigNatOps.integerAddWordDirect(f, 5L, bogus) == null
        && f.jvmDirectCharge == before,
        "w28f-s3e.invalid-con-refuses-uncharged");
    // Charge deltas: fused inputs plus the result (result charge is zero
    // for these semantic-free test Infos; the fused 16L/32L is literal).
    check(chargeDelta(f, () -> BigNatOps.integerMulWordDirect(f, 5L, x)) == 16L,
        "w28f-s3e.charge-mulword");
    check(chargeDelta(f, () -> BigNatOps.integerMul2WordsDirect(f, 5L, 7L)) == 32L,
        "w28f-s3e.charge-mul2words");
    check(chargeDelta(f, () -> BigNatOps.integerAddWordDirect(f, 5L, x)) == 16L,
        "w28f-s3e.charge-addword");
    check(chargeDelta(f, () -> BigNatOps.integerAdd2WordsDirect(f, 5L, 7L)) == 32L,
        "w28f-s3e.charge-add2words");
    check(chargeDelta(f, () -> BigNatOps.integerMulWordAddDirect(f, 5L, x, y)) == 16L + 16L,
        "w28f-s3e.charge-mulwordadd");
    check(chargeDelta(f, () -> BigNatOps.integerMulAddDirect(f, x, x, y)) == 16L,
        "w28f-s3e.charge-muladd");
  }

  private static boolean unevaluatedThunkRefuses(Fiber f, Thunk lazy, Object x,
      Object y, Object wide) {
    long before = f.jvmDirectCharge;
    boolean ok = BigNatOps.integerMulWordDirect(f, 5L, lazy) == null
        && BigNatOps.integerAddWordDirect(f, 5L, lazy) == null
        && BigNatOps.integerMulWordAddDirect(f, 5L, lazy, y) == null
        && BigNatOps.integerMulWordAddDirect(f, 5L, x, lazy) == null
        && BigNatOps.integerMulAddDirect(f, lazy, x, y) == null
        && BigNatOps.integerMulAddDirect(f, x, lazy, y) == null
        && BigNatOps.integerMulAddDirect(f, x, y, lazy) == null
        && BigNatOps.integerAddDirect(f, lazy, x) == null
        && BigNatOps.integerSubDirect(f, lazy, x) == null
        && BigNatOps.integerMulDirect(f, lazy, x) == null
        && BigNatOps.integerModDirect(f, x, lazy) == null;
    return ok && f.jvmDirectCharge == before;
  }

  private interface ChargeThunk {
    Object run();
  }

  private static long chargeDelta(Fiber f, ChargeThunk t) {
    long before = f.jvmDirectCharge;
    Object r = t.run();
    if (r == null) {
      fail("w28f-s3e.charge-answered", String.valueOf(t));
      return -1L;
    }
    return f.jvmDirectCharge - before;
  }

  /** Canonical limb views: unpinned answers, pinned takes the exact fallback. */
  private static void canonicalWordsLegs() throws Exception {
    // Canonical BigNatOps-backed arrays expose their words zero-volatile.
    Object ip = conInteger(BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(7)));
    Object inm = conInteger(BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(7)).negate());
    Object canon = callCanonicalWords((ByteArray) ((Con.R1) ip).r0);
    check(canon instanceof long[] && ((long[]) canon).length > 0,
        "w28f-s3e.canonical-ip-nonnull");
    Object canonN = callCanonicalWords((ByteArray) ((Con.R1) inm).r0);
    check(canonN instanceof long[] && ((long[]) canonN).length > 0,
        "w28f-s3e.canonical-in-nonnull");
    // A pinned backing never exposes words, yet every answer stays exact.
    ByteArray pinned = new ByteArray(32, true);
    long[] limbs = {0x9E3779B97F4A7C15L, 6364136223846793005L,
        1442695040888963407L, 0x0000000000000001L};
    for (int i = 0; i < 4; i++) {
      pinned.writeInt64(i * 8, limbs[i]);
    }
    check(callCanonicalWords(pinned) == null, "w28f-s3e.pinned-words-null");
    Object pinMod = new Con.R1(INFO_IP, pinned);
    Object pinNeg = new Con.R1(INFO_IN, pinned);
    BigInteger pmod = decodeInteger(pinMod);
    BigInteger pneg = decodeInteger(pinNeg);
    Fiber f = intFiber();
    Object a = conInteger(BigInteger.valueOf(104729));
    checkValue("mod-pinned", "104729%pin",
        floorMod(BigInteger.valueOf(104729), pmod),
        BigNatOps.integerModDirect(f, a, pinMod));
    checkValue("mul-pinned", "104729*pinNeg",
        BigInteger.valueOf(104729).multiply(pneg),
        BigNatOps.integerMulDirect(f, a, pinNeg));
    checkValue("mulword-pinned", "104729*pin",
        BigInteger.valueOf(104729).multiply(pmod),
        BigNatOps.integerMulWordDirect(f, 104729L, pinMod));
    checkValue("muladd-pinned", "(104729*pin)+a",
        BigInteger.valueOf(104729).multiply(pmod).add(BigInteger.valueOf(104729)),
        BigNatOps.integerMulAddDirect(f, a, pinMod, a));
    try {
      boolean small = (boolean) callSmallVsWide((Con) a, (Con) pinMod);
      check(small == BigInteger.valueOf(104729).compareTo(pmod) < 0,
          "w28f-s3e.pinned-issmallwide-exact");
      boolean smallWide = (boolean) callSmallVsWide((Con) pinMod, (Con) a);
      check(!smallWide, "w28f-s3e.pinned-issmallwide-wide-false");
      check(!(boolean) callSmallVsWide(null, (Con) a),
          "w28f-s3e.issmallwide-null-false");
      check(!(boolean) callSmallVsWide((Con) a, null),
          "w28f-s3e.issmallwide-null-modulus-false");
    } catch (Exception e) {
      fail("w28f-s3e.issmallwide-reflect", String.valueOf(e));
    }
  }

  // -------------------- Test 5: Stage-3F runCountedIntegerLoop fuzz & speed

  private static final String ARITH_PRE_PROG = BigNatOps.encodeCountedProg(
      BigNatOps.COUNTED_OP_W_CMP_GE, 6, 2, 3,
      BigNatOps.COUNTED_OP_W_NEG, 7, 2, 0,
      BigNatOps.COUNTED_OP_W_SEL, 8, 6, (2 << 6) | 7,
      BigNatOps.COUNTED_OP_W_ADD, 9, 8, 4,
      BigNatOps.COUNTED_OP_INT_FROM_W, 5, 9, 0,
      BigNatOps.COUNTED_OP_INT_MUL, 6, 5, 2,
      BigNatOps.COUNTED_OP_INT_ADD, 7, 6, 4,
      BigNatOps.COUNTED_OP_W_ADD, 10, 2, 5,
      BigNatOps.COUNTED_OP_W_CMP_GE, 11, 10, 3,
      BigNatOps.COUNTED_OP_W_NEG, 12, 10, 0,
      BigNatOps.COUNTED_OP_W_SEL, 13, 11, (10 << 6) | 12,
      BigNatOps.COUNTED_OP_W_ADD, 14, 13, 4,
      BigNatOps.COUNTED_OP_INT_FROM_W, 8, 14, 0,
      BigNatOps.COUNTED_OP_INT_MUL, 9, 8, 2,
      BigNatOps.COUNTED_OP_INT_ADD, 10, 9, 4);

  private static final String ARITH_BODY_PROG = BigNatOps.encodeCountedProg(
      BigNatOps.COUNTED_OP_INT_FROM_W, 11, 0, 0,
      BigNatOps.COUNTED_OP_INT_MUL, 12, 11, 3,
      BigNatOps.COUNTED_OP_INT_ADD, 13, 7, 12,
      BigNatOps.COUNTED_OP_INT_MOD, 14, 13, 1,
      BigNatOps.COUNTED_OP_W_ADD, 15, 0, 4,
      BigNatOps.COUNTED_OP_INT_FROM_W, 15, 15, 0,
      BigNatOps.COUNTED_OP_INT_MUL, 16, 15, 3,
      BigNatOps.COUNTED_OP_INT_ADD, 17, 10, 16,
      BigNatOps.COUNTED_OP_INT_MOD, 18, 17, 1,
      BigNatOps.COUNTED_OP_INT_MUL, 19, 14, 18,
      BigNatOps.COUNTED_OP_INT_ADD, 20, 0, 19,
      BigNatOps.COUNTED_OP_INT_MOD, 0, 20, 1,
      BigNatOps.COUNTED_OP_W_MOV, 0, 15, 0);

  private static final Object ARITH_LVL4 =
      conInteger(BigInteger.valueOf(6364136223846793005L));
  private static final Object ARITH_LVL5 =
      conInteger(BigInteger.valueOf(1442695040888963407L));
  private static final Object ARITH_LVL6 =
      conInteger(new BigInteger("9E3779B97F4A7C15", 16));

  private static Con runArithCountedRunner(
      Fiber f, int rounds, int seed, Object modObj) {
    BigNatOps.cacheIntegerInfos(INFO_IS, INFO_IP, INFO_IN);
    Object[] invRefs = {modObj, ARITH_LVL4, ARITH_LVL5, ARITH_LVL6};
    long[] invWords = {0L, rounds, seed, 0L, 1L, 104729L};
    return BigNatOps.runCountedIntegerLoop(
        f, BigNatOps.COUNTED_CMP_GE, conInteger(BigInteger.ZERO),
        invRefs, invWords, ARITH_PRE_PROG, ARITH_BODY_PROG);
  }

  private static void countedLoopFuzzAndSpeed() {
    BigNatOps.cacheIntegerInfos(INFO_IS, INFO_IP, INFO_IN);
    // 1. Zero-trip laziness: modulus = 0 and modulus = unevaluated Thunk
    Fiber f0 = intFiber();
    Con z0 = runArithCountedRunner(f0, 0, 42, conInteger(BigInteger.ZERO));
    check(z0 != null && !f0.jvmDirectAbort && decodeInteger(z0).signum() == 0,
        "w28f-s3f.zero-trip-zero-modulus-lazy");
    Thunk lazy = unevaluatedThunk();
    Fiber fLazy0 = intFiber();
    Con zLazy = runArithCountedRunner(fLazy0, 0, -7, lazy);
    check(zLazy != null && !fLazy0.jvmDirectAbort && decodeInteger(zLazy).signum() == 0,
        "w28f-s3f.zero-trip-thunk-modulus-lazy");
    // 2. Non-zero-trip deopts: zero divisor -> cooldown abort; thunk -> zero-cooldown peek abort
    Fiber fDiv0 = intFiber();
    Con div0 = runArithCountedRunner(fDiv0, 1, 42, conInteger(BigInteger.ZERO));
    check(div0 == null && fDiv0.jvmDirectAbort && fDiv0.jvmDirectCooldown > 0
        && fDiv0.jvmDirectCharge == 0L,
        "w28f-s3f.divzero-deopts-cleanly");
    Fiber fPeek = intFiber();
    Con peek = runArithCountedRunner(fPeek, 1, 42, lazy);
    check(peek == null && fPeek.jvmDirectAbort && fPeek.jvmDirectCooldown == 0
        && fPeek.jvmDirectCharge == 0L,
        "w28f-s3f.thunk-peek-zero-cooldown");
    // 3. Same-magnitude add/sub, negative signs, quot/rem edge cases
    String signProg = BigNatOps.encodeCountedProg(
        BigNatOps.COUNTED_OP_INT_ADD, 2, 0, 0,       // acc + acc (equal-magnitude add!)
        BigNatOps.COUNTED_OP_INT_SUB, 3, 2, 1,       // (2*acc) - k
        BigNatOps.COUNTED_OP_INT_SUB, 4, 3, 3,       // x - x == 0
        BigNatOps.COUNTED_OP_INT_ADD, 0, 3, 4,       // (2*acc - k) + 0
        BigNatOps.COUNTED_OP_W_ADD, 0, 0, 2);        // r + 1
    for (BigInteger init : new BigInteger[] {
        BigInteger.valueOf(5), BigInteger.valueOf(-5),
        BigInteger.ONE.shiftLeft(130).add(BigInteger.valueOf(99)),
        BigInteger.ONE.shiftLeft(130).negate()}) {
      BigInteger k = BigInteger.ONE.shiftLeft(129).subtract(BigInteger.valueOf(7));
      long[] ws = {0L, 6L, 1L};
      Fiber fs = intFiber();
      Con got = BigNatOps.runCountedIntegerLoop(fs, BigNatOps.COUNTED_CMP_GE,
          conInteger(init), new Object[] {conInteger(k)}, ws, "", signProg);
      BigInteger exp = init;
      for (int r = 0; r < 6; r++) {
        exp = exp.add(exp).subtract(k);
      }
      check(got != null && ws[0] == 6L && decodeInteger(got).equals(exp),
          "w28f-s3f.sign-addsub-exact:" + init);
    }
    // 4. 500-case randomized differential fuzz vs BigInteger arithKernelRef
    Random rng = new Random(0x28F3F5EEDL);
    int[] bitChoices = {64, 128, 255, 512, 4096};
    int[] roundChoices = {0, 1, 2, 7, 32};
    int[] edgeSeeds = {0, 1, -1, Integer.MAX_VALUE, Integer.MIN_VALUE, -104729, -104730};
    for (int i = 0; i < 500; i++) {
      int bits = bitChoices[i % bitChoices.length];
      int rounds = roundChoices[(i / bitChoices.length) % roundChoices.length];
      int seed = i < edgeSeeds.length ? edgeSeeds[i] : rng.nextInt();
      BigInteger mod = BigInteger.TWO.pow(bits).subtract(BigInteger.valueOf(159));
      BigInteger exp = arithKernelRef(bits, rounds, seed);
      Fiber ff = intFiber();
      Con got = runArithCountedRunner(ff, rounds, seed, conInteger(mod));
      check(got != null && !ff.jvmDirectAbort && decodeInteger(got).equals(exp),
          "w28f-s3f.arith-fuzz-" + i);
    }
    // 5. Warmed timing sanity check on canonical (bits=4096, rounds=32)
    Object mod4096 = conInteger(BigInteger.TWO.pow(4096).subtract(BigInteger.valueOf(159)));
    Fiber fw = intFiber();
    for (int w = 0; w < 200; w++) {
      runArithCountedRunner(fw, 32, w, mod4096);
    }
    long t0 = System.nanoTime();
    int reps = 100;
    for (int w = 0; w < reps; w++) {
      Con c = runArithCountedRunner(fw, 32, 1000 + w, mod4096);
      if (c == null) {
        fail("w28f-s3f.speed-nonnull", "null at " + w);
        break;
      }
    }
    double avgUs = (System.nanoTime() - t0) / 1000.0 / reps;
    System.out.printf("info w28f-s3f.loop-us=%.2f%n", avgUs);
  }
}

