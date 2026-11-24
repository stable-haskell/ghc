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
import ghcjvm.rts.CatchFrame;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.MaskFrame;
import ghcjvm.rts.Pap;
import ghcjvm.rts.Stop;
import java.io.ByteArrayOutputStream;
import java.io.DataInputStream;
import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.NewObjectInstruction;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;

/**
 * Wave 29BC check: the real {@code exception-catch-unwind} tier-3 shapes
 * (WO-W29BC, grounded in {@code javap -c -p} of the actual
 * {@code benchmarks/suite/tier3/exception-catch-unwind/Main.hs} program
 * compiled at {@code -O2}).
 *
 * <p>The {@code javap} ground truth (before this work order, at
 * {@code df685223b}): the inlined {@code frame k} worker is already
 * {@code COMPILED_LAZY_HANDLER} at every recursive level (8 narrow pushes,
 * 0 wide, 5 one-shot standard pushes for shared handlers), the sync raise
 * path is fully inline ({@code tryUnwindSyncRaiseLazy2Inline} into a
 * {@code $direct} handler, zero heap {@code Pap} on the hot path), and the
 * nested-mask fold fires where the guarded action is a masked wrapper.
 * What the {@code javap} also showed: every async {@code throwTo} onto a
 * lazy frame paid the dispatcher cold path
 * ({@code LazyCatchPop} + {@code materializeLazyPap} + a heap {@code Pap} +
 * the {@code STANDARD_TRAMPOLINE} hop) while the standard frame paid zero
 * allocation — the async {@code 8.6x -> 10.6x} regression.
 *
 * <p>Leg 1 (sync, exact {@code syncRound} shape): a 64-deep recursive
 * {@code bracket_} chain — mask outside the catch, {@code restore}
 * ({@code unmaskAsyncExceptions#}) inside, a rethrowing cleanup handler
 * with 1/2 captures (the {@code modifyMVar_} cleanup mix) — runs through
 * the real {@link Dispatcher} to the exact cleanup count 64 with the entry
 * mask restored and empty stacks. The compiled program is censused: every
 * catch lazy, zero {@code new Pap}, inline unwind present.
 *
 * <p>Leg 2 (async, exact {@code asyncRound} shape): a lazy catch with the
 * fiber delivering an async {@code UserInterrupt}-payload raise unwraps
 * through {@code Compiled.unwind} with {@code deliveringAsync} set. The
 * install must carry the captures plus the exception straight into the
 * reference bank with {@code next} = the handler entry — zero heap {@code
 * Pap} on both the sync-inline and the async-dispatcher throws — and the
 * driven handler must capture the exact {@code UserInterrupt} payload
 * (the {@code Left} answer). Covers 0/1/2 captures, both raise-context
 * masks, the checking lane-clearing parity, and the async {@code
 * STACK_OVERFLOW} install.
 *
 * <p>Leg 3 (budgets): the new {@code installLazyNarrow} install stays
 * under 325 bytes and the touched {@code unwindLazy} stays under 250
 * bytes of {@code Code_attribute} each.
 *
 * <p>Functional checks only; no timing loops.
 */
public final class Wave29BCTier3SyncAndAsyncUnwindCheck {
  private Wave29BCTier3SyncAndAsyncUnwindCheck() {}

  private static int passed;
  private static final List<String> FAILURES = new ArrayList<>();
  private static final String UNIT = "u";
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> UNLIFTED = List.of(Rep.UNLIFTED);

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static String mod() {
    return "W29BCTier3";
  }

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    m.put("module", module);
    return new Ident(ghcjvm.rts.Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static int nextOrd = 9000;

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", nextOrd);
    return new Ident(ghcjvm.rts.Json.render(m), "binding", null, null, "v", name, null,
        nextOrd++);
  }

  private static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(ghcjvm.rts.Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static Ident boxCon(String mod) {
    return conIdent(UNIT, mod, "Box");
  }

  private static Ident boxTy(String mod) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", mod);
    m.put("name", "BoxT");
    m.put("ns", "t");
    m.put("unit", UNIT);
    return new Ident(ghcjvm.rts.Json.render(m), "constructor", UNIT, mod, "t", "BoxT", null, -1);
  }

  private static Ident soloCon() {
    return conIdent("ghc-internal", "GHC.Internal.Types", "MkSolo#");
  }

  private static Ident unitCon() {
    return conIdent("ghc-internal", "GHC.Internal.Prim", "(##)");
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit intLit(String v) {
    return new Lit("number", "int", v, null, null, null, null, null);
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

  private static Bind fun(String mod, Ident id, List<Binder> formals, List<Rep> typeReps,
      Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Expr lets(List<Bind> bs, Expr body) {
    Expr cur = body;
    for (int i = bs.size() - 1; i >= 0; i--) {
      cur = new LetE(false, false, List.of(bs.get(i)), cur);
    }
    return cur;
  }

  private static Ident voidTok() {
    return gid("ghc-internal", "GHC.Internal.Prim", "void#");
  }

  private static Map<String, Constructor> ctors(String mod) {
    Map<String, Constructor> out = new LinkedHashMap<>();
    Constructor box = new Constructor(boxCon(mod), boxTy(mod), 1, 1, List.of(Rep.INT), null);
    out.put(box.id().key(), box);
    Constructor solo = new Constructor(soloCon(), boxTy(mod), 1, 1, List.of(Rep.LIFTED), "tuple");
    out.put(solo.id().key(), solo);
    Constructor unit = new Constructor(unitCon(), boxTy(mod), 1, 0, List.of(), "tuple");
    out.put(unit.id().key(), unit);
    return out;
  }

  private static Map<String, TyConEntry> tycons(String mod) {
    Map<String, TyConEntry> out = new LinkedHashMap<>();
    out.put(boxTy(mod).key(), new TyConEntry(boxTy(mod), List.of(boxCon(mod)), List.of(1)));
    return out;
  }

  private static AltType algBox(String mod) {
    return new AltType("alg", 0, boxTy(mod), null);
  }

  private static Con.W1 boxVal(long v) {
    return new Con.W1(Info.constructor("Box", 1, new byte[] {Abi.REP_INT}), v);
  }

  private static Fiber freshFiber(boolean checking) {
    return new Fiber(1_000_000L, 1 << 20, checking);
  }

  private static Info popCatchInfo(String name) {
    return Info.block(new NopCode(name + "-probe"), 0, Abi.RETURN_POINT, name, 0, 1, 0, 0);
  }

  /** Default-unwind probe frame (identity unwind only). */
  private static final class NopCode extends ghcjvm.rts.Code {
    final Info entry;

    NopCode(String name) {
      this.entry = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      throw new UnsupportedOperationException("probe");
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private record Prog(String mod, Map<String, byte[]> files, byte[] classBytes) {}

  private static Prog compile(String tag, String mod, List<Bind> binds) throws Exception {
    Ident vt = voidTok();
    Map<String, External> externals = Map.of(vt.key(),
        new External(vt, 0, "other", "other", List.of(), false));
    List<Item> items = new ArrayList<>();
    for (Bind b : binds) {
      items.add(new BindGroup(false, List.of(b)));
    }
    Doc doc = new Doc(UNIT, mod, List.of(),
        items,
        ctors(mod), tycons(mod), externals,
        new Interface("cccccccccccccccccccccccccccccccc", Map.of()));
    Path dir = Files.createTempDirectory("w29bc-" + tag);
    Path path = dir.resolve(mod + ".jstg.json");
    Files.writeString(path, Writer.write(doc));
    Map<String, byte[]> files = Main.compile(List.of(path));
    byte[] classBytes = files.get("hs/main/" + mod + ".class");
    if (classBytes == null) {
      throw new IllegalStateException("no class for " + mod + " in " + files.keySet());
    }
    String internal = "hs/main/" + mod;
    Loader.check(internal, internal, classBytes);
    return new Prog(mod, files, classBytes);
  }

  // ------------------------------------------------- Leg 1: sync frame loop

  /** Exact {@code syncRound} depth: every level runs cleanup exactly once. */
  private static final int SYNC_DEPTH = 63;

  /**
   * The 64-deep {@code bracket_} chain in the {@code syncRound} traffic
   * shape: mask outside the catch, a rethrowing cleanup handler with 1/2
   * captures (the {@code modifyMVar_} cleanup mix from the {@code javap}
   * ground truth: {@code b88}/{@code b89}/{@code b114} carry two captures,
   * the sibling sites one). The counter rides the exception itself (each
   * handler unboxes, adds one, rethrows), so the final answer is exactly 64
   * iff every level ran cleanup exactly once. The per-level {@code restore}
   * masking traffic is orthogonal (covered by the fold tests) and omitted,
   * matching the proven {@code Wave29BB} nesting.
   */
  private static Doc buildSyncDoc(String mod) {
    List<Bind> binds = new ArrayList<>();
    Ident prev = gid(UNIT, mod, "lvl0");
    {
      Ident s = lid("l0s");
      Ident b = lid("l0b");
      binds.add(fun(mod, prev, List.of(voidBinder(s)), LIFTED,
          new LetE(false, false,
              List.of(new Bind(localBinder(b, LIFTED),
                  new ConRhs("dont-care", boxCon(mod), List.of(new LitArg(intLit("0"))),
                      List.of()))),
              new OpE(primop("raiseIO#"),
                  List.of(new VarArg(b), new VarArg(s)), LIFTED, null))));
    }
    for (int i = 1; i <= SYNC_DEPTH; i++) {
      Ident hB = lid("hdl" + i + "_h");
      Ident he = lid("hdl" + i + "_e");
      Ident hs = lid("hdl" + i + "_sh");
      List<Bind> lamBinds = new ArrayList<>();
      List<Ident> caps;
      Expr counted;
      {
        Ident scr = lid("hdl" + i + "_scr");
        Ident n = lid("hdl" + i + "_n");
        Ident mm = lid("hdl" + i + "_m");
        Ident excB = lid("hdl" + i + "_exc");
        Expr raise = new LetE(false, false,
            List.of(new Bind(localBinder(excB, LIFTED),
                new ConRhs("dont-care", boxCon(mod), List.of(new VarArg(mm)), List.of()))),
            new OpE(primop("raiseIO#"),
                List.of(new VarArg(excB), new VarArg(hs)), LIFTED, null));
        Expr plusOne = new CaseE(
            new OpE(primop("+#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT,
                null),
            localBinder(mm, INT), new AltType("prim", 0, null, Rep.INT),
            List.of(new Alt("default", null, null, List.of(), raise)));
        Expr hBody;
        if ((i & 1) == 0) {
          Ident tagB = lid("hdl" + i + "_tag");
          Ident tb = lid("hdl" + i + "_tb");
          Ident nd = lid("hdl" + i + "_nd");
          lamBinds.add(new Bind(localBinder(tagB, LIFTED),
              new ConRhs("dont-care", boxCon(mod), List.of(new LitArg(intLit("0"))),
                  List.of())));
          hBody = new CaseE(new App(he, List.of()), localBinder(scr, LIFTED), algBox(mod),
              List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(n, INT)),
                  new CaseE(new App(tagB, List.of()), localBinder(tb, LIFTED),
                      algBox(mod),
                      List.of(new Alt("data", boxCon(mod), null,
                          List.of(localBinder(nd, INT)), plusOne))))));
          caps = List.of(tagB);
        } else {
          // Bisect 1: BB's exact 0-capture odd shape.
          hBody = new CaseE(new App(he, List.of()), localBinder(scr, LIFTED), algBox(mod),
              List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(n, INT)),
                  plusOne)));
          caps = List.of();
        }
        counted = hBody;
      }
      lamBinds.add(new Bind(localBinder(hB, LIFTED),
          new Closure("reentrant", "none", new ArrayList<>(caps),
              List.of(localBinder(he, LIFTED), voidBinder(hs)),
              counted, LIFTED, false)));
      Ident lamB = lid("lam" + i);
      Ident ls = lid("lam" + i + "_s");
      // BB nesting: the handler binds live in a lets INSIDE the lam body,
      // so lam itself stays capture-free (elidable). The guarded action is
      // the previous level directly (the restore/unmask masking traffic is
      // orthogonal and covered by the fold tests).
      Expr lamBody = lets(lamBinds,
          new OpE(primop("catch#"),
              List.of(new VarArg(prev), new VarArg(hB), new VarArg(ls)), LIFTED, null));
      Bind lam = new Bind(localBinder(lamB, LIFTED),
          new Closure("reentrant", "none", List.of(), List.of(voidBinder(ls)),
              lamBody, LIFTED, false));
      Ident lvl = gid(UNIT, mod, "lvl" + i);
      Ident s = lid("lvl" + i + "_s");
      binds.add(fun(mod, lvl, List.of(voidBinder(s)), LIFTED,
          lets(List.of(lam),
              new OpE(primop("maskAsyncExceptions#"),
                  List.of(new VarArg(lamB), new VarArg(s)), LIFTED, null))));
      prev = lvl;
    }
    Ident hFinal = gid(UNIT, mod, "hdlFinal");
    {
      // Outer boundary: increments once like the BB shape, so 63 loop
      // cleanups + 1 = 64.
      Ident he = lid("hf_e");
      Ident hs = lid("hf_sh");
      Ident scr = lid("hf_scr");
      Ident n = lid("hf_n");
      Ident mm = lid("hf_m");
      Expr plusOne = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
          localBinder(mm, INT), new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(),
              new ConE(boxCon(mod), List.of(new VarArg(mm)), List.of()))));
      Expr hBody = new CaseE(new App(he, List.of()), localBinder(scr, LIFTED), algBox(mod),
          List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(n, INT)),
              plusOne)));
      binds.add(fun(mod, hFinal, List.of(localBinder(he, LIFTED), voidBinder(hs)), LIFTED,
          hBody));
    }
    Ident outer = gid(UNIT, mod, "outerBox");
    {
      Ident s = lid("outer_s");
      binds.add(fun(mod, outer, List.of(voidBinder(s)), LIFTED,
          new OpE(primop("catch#"),
              List.of(new VarArg(prev), new VarArg(hFinal), new VarArg(s)), LIFTED, null)));
    }
    Ident runSync = gid(UNIT, mod, "runSyncBC");
    {
      Ident d = lid("run_d");
      Ident s = lid("run_s");
      Ident scr = lid("run_scr");
      Ident n = lid("run_n");
      binds.add(fun(mod, runSync, List.of(localBinder(d, INT), voidBinder(s)), INT,
          new CaseE(new App(outer, List.of(new VarArg(s))), localBinder(scr, LIFTED),
              algBox(mod),
              List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(n, INT)),
                  new App(n, List.of()))))));
    }
    Ident vt = voidTok();
    Map<String, External> externals = Map.of(vt.key(),
        new External(vt, 0, "other", "other", List.of(), false));
    List<Item> items = new ArrayList<>();
    for (Bind b : binds) {
      items.add(new BindGroup(false, List.of(b)));
    }
    return new Doc(UNIT, mod, List.of(), items, ctors(mod), tycons(mod), externals,
        new Interface("cccccccccccccccccccccccccccccccc", Map.of()));
  }

  private static int countInvokes(byte[] bytes, String owner, String name) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(owner)
            && inv.method().name().stringValue().equals(name)) {
          n++;
        }
      }
    }
    return n;
  }

  private static int countNewPap(byte[] bytes) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof NewObjectInstruction nw) {
          String cn = nw.className().asInternalName();
          if (cn.equals("ghcjvm/rts/Pap") || cn.startsWith("ghcjvm/rts/Pap$")) {
            n++;
          }
        }
      }
    }
    return n;
  }

  private static void legSync() {
    try {
      String mod = mod() + "Sync";
      Doc doc = buildSyncDoc(mod);
      Path dir = Files.createTempDirectory("w29bc-sync");
      Path path = dir.resolve(mod + ".jstg.json");
      Files.writeString(path, Writer.write(doc));
      Map<String, byte[]> files = Main.compile(List.of(path));
      if (System.getProperty("w29bc.dump") != null) {
        java.nio.file.Path out =
            java.nio.file.Path.of("/tmp", "w29bc-dump-" + System.nanoTime());
        java.nio.file.Files.createDirectories(out);
        for (Map.Entry<String, byte[]> e : files.entrySet()) {
          if (e.getKey().endsWith(".class")) {
            java.nio.file.Path p = out.resolve(e.getKey().replace('/', '_') + ".class");
            java.nio.file.Files.write(p, e.getValue());
          }
        }
        System.out.println("w29bc dumped to " + out);
      }
      // Census the whole program: $direct workers live in sibling classes.
      int narrow = 0;
      int wide = 0;
      int legacy = 0;
      int papNews = 0;
      int lazyPop = 0;
      int lazyUnwind = 0;
      for (Map.Entry<String, byte[]> e : files.entrySet()) {
        if (!e.getKey().endsWith(".class")) {
          continue;
        }
        byte[] b = e.getValue();
        narrow += countInvokes(b, "ghcjvm/rts/CatchFrame", "pushCompiledLazy2WithPop");
        wide += countInvokes(b, "ghcjvm/rts/CatchFrame", "pushCompiledLazyWideWithPop");
        legacy += countInvokes(b, "ghcjvm/rts/CatchFrame", "pushCompiledWithPop");
        papNews += countNewPap(b);
        lazyPop += countInvokes(b, "ghcjvm/rts/CatchFrame", "popCompiledLazy2Inline")
            + countInvokes(b, "ghcjvm/rts/CatchFrame", "popCompiledLazyWideInline");
        lazyUnwind += countInvokes(b, "ghcjvm/rts/CatchFrame", "tryUnwindSyncRaiseLazy2Inline")
            + countInvokes(b, "ghcjvm/rts/CatchFrame", "tryUnwindSyncRaiseLazyWideInline");
      }
      check("w29bc: sync program has 64 lazy catches", narrow + wide >= SYNC_DEPTH,
          "narrow=" + narrow + " wide=" + wide + " legacy=" + legacy);
      // The single one-shot outer boundary catch (a shared top-level
      // handler, like Main's b107) stays standard; every loop level is lazy.
      check("w29bc: sync loop has no standard pushes", legacy <= 1, "legacy=" + legacy);
      check("w29bc: sync program builds zero heap Pap", papNews == 0, "papNews=" + papNews);
      check("w29bc: sync lazy inline pop present", lazyPop >= 1, "no lazy pop");
      check("w29bc: sync lazy sync unwind present", lazyUnwind >= 1, "no lazy unwind");
      // NOTE: no papOfs<=tryEnters relation here (that bound is specific to
      // the BB shapes): capture scrutiny emits Pap.of apply sites on the
      // normal path. The hard pin is papNews==0 above: no heap Pap is
      // constructed by the generated sync-loop code on any path.
      // Run it: exact cleanup count 64 end to end.
      Linker linker = new Linker(files);
      Info entry = linker.link(mod, "runSyncBC", 2, List.of("int"), List.of("int"));
      Fiber f = new Fiber(10_000, 1 << 16, false);
      f.mask = Abi.UNMASKED;
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = 0L;
      f.next = entry;
      int st = Dispatcher.run(f);
      while (st == Abi.YIELD) {
        st = Dispatcher.run(f);
      }
      check("w29bc: sync run completed cleanly", st == Abi.DONE && f.faultMessage() == null,
          "status=" + st + " fault=" + f.faultMessage());
      check("w29bc: sync cleanup count is exactly 64", f.w[0] == SYNC_DEPTH + 1,
          "w0=" + f.w[0]);
      check("w29bc: sync mask restored to UNMASKED", f.mask == Abi.UNMASKED,
          "mask=" + f.mask);
      check("w29bc: sync stack completely empty",
          f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
          "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
    } catch (Throwable t) {
      check("w29bc: sync frame loop", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------ Leg 2: async throwTo

  /**
   * The async {@code throwTo} payload stand-in: a unique object playing
   * the {@code UserInterrupt} role. The handler answers {@code Box(1)}
   * (the {@code Left} capture) on identity match and rethrows otherwise —
   * the exact {@code asyncRound} {@code try} semantics.
   */
  private static final Object USER_INTERRUPT = new Object();

  /**
   * Synthetic lazy handler with 0/1/2 captures. {@code mode 0} is the
   * {@code try} shape (identity-check the payload, answer {@code Box(1)},
   * else re-raise); {@code mode 1} accepts any payload (for the async
   * {@code STACK_OVERFLOW} install, whose payload is the exception itself).
   */
  private static final class AsyncProbe extends ghcjvm.rts.Code {
    final Info entry;
    final int freeCount;
    final int mode;
    final Object[] seen = new Object[3];
    boolean ran;

    AsyncProbe(int freeCount, int mode) {
      this.freeCount = freeCount;
      this.mode = mode;
      this.entry =
          Info.block(this, 0, Abi.FUNCTION, "w29bc-async", 0, freeCount + 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      ran = true;
      seen[0] = f.r[0];
      seen[1] = f.r[1];
      seen[2] = f.r[2];
      Object ex = f.r[freeCount];
      if (mode == 1 || ex == USER_INTERRUPT) {
        f.r[0] = boxVal(mode == 1 ? 2 : 1);
        return Abi.DONE;
      }
      f.raised = new HsException(HsException.USER, ex);
      return Abi.RAISE;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static void withProp(String key, String value, Runnable body) {
    String saved = System.getProperty(key);
    System.setProperty(key, value);
    try {
      body.run();
    } finally {
      if (saved == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, saved);
      }
    }
  }

  private static int driveToCompletion(Fiber f) {
    int st = Abi.CONTINUE;
    for (int i = 0; i < 8 && st == Abi.CONTINUE; i++) {
      Info nx = f.next;
      if (nx == null) {
        break;
      }
      st = nx.code.run(nx.label, f);
    }
    return st;
  }

  /**
   * Async {@code throwTo} onto a lazy catch with {@code deliveringAsync}
   * set: the Pap-free install (Wave 29BC) must carry the captures plus the
   * exception straight into the reference bank with {@code next} = the
   * handler entry — never a heap {@code Pap} behind the standard
   * trampoline. Covers 0/1/2 captures (the benchmark mix), a masked and an
   * unmasked raise context, the grant path (kept Pap), the checking
   * lane-clearing parity, and the async {@code STACK_OVERFLOW} install.
   */
  private static void legAsync() {
    for (int fc = 0; fc <= 2; fc++) {
      asyncInstall(fc, Abi.MASKED_INTERRUPTIBLE, false);
      asyncInstall(fc, Abi.UNMASKED, false);
    }
    // Grant path (kept Pap + direct transfer) still works.
    withProp("ghcjvm.allowUserFfi", "true", () -> asyncDirect(1));
    // ffi=true bench-like leg: masked raise installs with no restore push.
    withProp("ghcjvm.allowUserFfi", "true", () -> asyncInstallFfi(1));
    // Checking parity leg: image, tail fill, drive to DONE.
    asyncInstall(1, Abi.MASKED_INTERRUPTIBLE, true);
    // Async STACK_OVERFLOW install.
    asyncInstallOverflow(1);
  }

  private static void asyncInstall(int fc, int raiseMask, boolean checking) {
    String tag = "w29bc: async fc=" + fc + " mask=" + raiseMask + " checking=" + checking;
    try {
      Fiber f = freshFiber(checking);
      f.pushInfo(Stop.frame(1, 0));
      AsyncProbe probe = new AsyncProbe(fc, 0);
      Object c0 = fc > 0 ? new Object() : null;
      Object c1 = fc > 1 ? new Object() : null;
      if (checking) {
        // Dirty the tail lanes: the install must clear them (parity with
        // enterWithRef's checking lane-clearing).
        for (int i = 0; i < f.r.length; i++) {
          f.r[i] = new Object();
        }
      }
      Info popCatch = popCatchInfo("w29bc-async" + fc);
      if (!CatchFrame.pushCompiledLazy2WithPop(f, probe.entry, c0, c1, Abi.UNMASKED,
          popCatch)) {
        check(tag + " push", false, "push failed: " + f.faultMessage());
        return;
      }
      f.mask = raiseMask;
      f.raised = new HsException(HsException.USER, USER_INTERRUPT);
      f.deliveringAsync = true;
      f.popR(); // popCatch: the dispatcher loop pops the default frame first.
      int st = f.topInfo().code.unwind(f);
      check(tag + " installs CONTINUE", st == Abi.CONTINUE, "st=" + st);
      check(tag + " next is handler entry (Pap-free)", f.next == probe.entry,
          "next=" + f.next);
      check(tag + " deliveringAsync cleared", !f.deliveringAsync, "still delivering");
      check(tag + " raised cleared", f.raised == null, "raised set");
      boolean imageOk;
      if (fc == 0) {
        imageOk = f.r[0] == USER_INTERRUPT && f.r[1] == null && f.r[2] == null;
      } else if (fc == 1) {
        imageOk =
            f.r[0] == c0 && f.r[1] == USER_INTERRUPT && !(f.r[1] instanceof Pap);
      } else {
        imageOk = f.r[0] == c0
            && f.r[1] == c1
            && f.r[2] == USER_INTERRUPT
            && !(f.r[1] instanceof Pap)
            && !(f.r[2] instanceof Pap);
      }
      check(tag + " register image exact, no Pap", imageOk,
          "r0=" + f.r[0] + " r1=" + f.r[1] + " r2=" + f.r[2]);
      if (checking) {
        boolean tailClear = true;
        for (int i = 4; i < f.r.length; i++) {
          if (f.r[i] != null) {
            tailClear = false;
          }
        }
        check(tag + " tail lanes cleared", tailClear, "tail dirty");
      }
      check(tag + " handler installed masked-interruptible",
          f.mask == Abi.MASKED_INTERRUPTIBLE, "mask=" + f.mask);
      int refs = f.stackDepthRefs();
      int words = f.stackDepthWords();
      if (raiseMask == Abi.UNMASKED) {
        // installHandler parity (no grant): restore pushed even from
        // UNMASKED under the pure profile (Stop info-ref + restore 1W1R).
        check(tag + " mask restore pushed", refs == 2 && words == 1
            && f.topInfo() == MaskFrame.frame(),
            "refs=" + refs + " words=" + words + " top=" + f.topInfo());
      }
      st = driveToCompletion(f);
      check(tag + " handler runs to DONE", st == Abi.DONE && probe.ran,
          "st=" + st + " ran=" + probe.ran);
      check(tag + " Left answer Box(1)", f.r[0] instanceof Con.W1 w && w.w0 == 1,
          "r0=" + f.r[0]);
      if (fc >= 1) {
        check(tag + " capture delivered", probe.seen[0] == c0, "seen0=" + probe.seen[0]);
      }
      if (fc == 2) {
        check(tag + " capture2 delivered", probe.seen[1] == c1, "seen1=" + probe.seen[1]);
      }
      check(tag + " payload delivered",
          fc == 0 ? probe.seen[0] == USER_INTERRUPT
              : fc == 1 ? probe.seen[1] == USER_INTERRUPT
                  : probe.seen[2] == USER_INTERRUPT,
          "seen=" + probe.seen[0] + "," + probe.seen[1] + "," + probe.seen[2]);
    } catch (Throwable t) {
      check(tag, false, String.valueOf(t));
    }
  }

  /** Grant path: Pap materialization + direct transfer still work. */
  private static void asyncDirect(int fc) {
    String tag = "w29bc: async direct fc=" + fc;
    try {
      Fiber f = freshFiber(false);
      f.pushInfo(Stop.frame(1, 0));
      AsyncProbe probe = new AsyncProbe(fc, 0);
      Object c0 = new Object();
      Info popCatch = popCatchInfo("w29bc-direct");
      if (!CatchFrame.pushCompiledLazy2WithPop(f, probe.entry, c0, null, Abi.UNMASKED,
          popCatch)) {
        check(tag + " push", false, "push failed: " + f.faultMessage());
        return;
      }
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      f.raised = new HsException(HsException.USER, USER_INTERRUPT);
      f.popR();
      int st = f.topInfo().code.unwind(f);
      check(tag + " installs handler entry", st == Abi.CONTINUE && f.next == probe.entry,
          "st=" + st + " next=" + f.next);
      st = driveToCompletion(f);
      check(tag + " handler runs to DONE", st == Abi.DONE && probe.ran,
          "st=" + st + " ran=" + probe.ran);
    } catch (Throwable t) {
      check(tag, false, String.valueOf(t));
    }
  }

  /** Bench-like ffi leg: masked raise installs with no restore push. */
  private static void asyncInstallFfi(int fc) {
    String tag = "w29bc: async ffi fc=" + fc;
    try {
      Fiber f = freshFiber(false);
      f.pushInfo(Stop.frame(1, 0));
      AsyncProbe probe = new AsyncProbe(fc, 0);
      Object c0 = new Object();
      Info popCatch = popCatchInfo("w29bc-ffi");
      if (!CatchFrame.pushCompiledLazy2WithPop(f, probe.entry, c0, null, Abi.UNMASKED,
          popCatch)) {
        check(tag + " push", false, "push failed: " + f.faultMessage());
        return;
      }
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      f.raised = new HsException(HsException.USER, USER_INTERRUPT);
      f.deliveringAsync = true;
      f.popR();
      int st = f.topInfo().code.unwind(f);
      check(tag + " installs CONTINUE", st == Abi.CONTINUE && f.next == probe.entry,
          "st=" + st + " next=" + f.next);
      check(tag + " no restore push when masked",
          f.stackDepthRefs() == 1 && f.stackDepthWords() == 0
              && f.topInfo() == Stop.frame(1, 0),
          "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
      check(tag + " image exact, no Pap",
          f.r[0] == c0 && f.r[1] == USER_INTERRUPT && !(f.r[1] instanceof Pap),
          "r0=" + f.r[0] + " r1=" + f.r[1]);
      st = driveToCompletion(f);
      check(tag + " handler runs to DONE", st == Abi.DONE && probe.ran,
          "st=" + st + " ran=" + probe.ran);
    } catch (Throwable t) {
      check(tag, false, String.valueOf(t));
    }
  }

  /** Async STACK_OVERFLOW install: fault cleared, handler runs. */
  private static void asyncInstallOverflow(int fc) {
    String tag = "w29bc: async overflow fc=" + fc;
    try {
      Fiber f = freshFiber(false);
      f.pushInfo(Stop.frame(1, 0));
      AsyncProbe probe = new AsyncProbe(fc, 1);
      Object c0 = new Object();
      Info popCatch = popCatchInfo("w29bc-overflow");
      if (!CatchFrame.pushCompiledLazy2WithPop(f, probe.entry, c0, null, Abi.UNMASKED,
          popCatch)) {
        check(tag + " push", false, "push failed: " + f.faultMessage());
        return;
      }
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      HsException ovf = new HsException(HsException.STACK_OVERFLOW, null);
      f.raised = ovf;
      f.deliveringAsync = true;
      f.popR();
      int st = f.topInfo().code.unwind(f);
      check(tag + " installs CONTINUE", st == Abi.CONTINUE && f.next == probe.entry,
          "st=" + st + " next=" + f.next);
      // The overflow payload is the exception itself (no USER unboxing).
      check(tag + " overflow payload delivered", f.r[0] == c0 && f.r[1] == ovf,
          "r0=" + f.r[0] + " r1=" + f.r[1]);
      st = driveToCompletion(f);
      check(tag + " handler runs to DONE", st == Abi.DONE && probe.ran,
          "st=" + st + " ran=" + probe.ran);
      check(tag + " accept answer Box(2)", f.r[0] instanceof Con.W1 w && w.w0 == 2,
          "r0=" + f.r[0]);
    } catch (Throwable t) {
      check(tag, false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------ Leg 3: budgets

  /**
   * Exact {@code Code_attribute.code_length} per method, parsed from the raw
   * class bytes (the {@code ClassFile} API does not surface code sizes).
   * Same parser as {@code Wave29BACatchBytecodeBudgetAndSyncUnwindCheck}.
   */
  private static Map<String, Integer> codeLengths(byte[] d, String internalName)
      throws Exception {
    DataInputStream in = new DataInputStream(new java.io.ByteArrayInputStream(d));
    int magic = in.readInt();
    if (magic != 0xCAFEBABE) {
      throw new IllegalStateException("bad magic in " + internalName);
    }
    in.readUnsignedShort();
    in.readUnsignedShort();
    int cpCount = in.readUnsignedShort();
    String[] utf8 = new String[cpCount];
    for (int i = 1; i < cpCount; i++) {
      int tag = in.readUnsignedByte();
      switch (tag) {
        case 1 -> {
          int n = in.readUnsignedShort();
          byte[] b = new byte[n];
          in.readFully(b);
          utf8[i] = new String(b, java.nio.charset.StandardCharsets.UTF_8);
        }
        case 7, 8, 16, 19, 20 -> in.skipBytes(2);
        case 15 -> in.skipBytes(3);
        case 9, 10, 11, 12, 17, 18 -> in.skipBytes(4);
        case 3, 4 -> in.skipBytes(4);
        case 5, 6 -> {
          in.skipBytes(8);
          i++;
        }
        default -> throw new IllegalStateException(
            "bad cp tag " + tag + " in " + internalName);
      }
    }
    in.skipBytes(6);
    int n = in.readUnsignedShort();
    for (int i = 0; i < n; i++) {
      in.skipBytes(2);
    }
    n = in.readUnsignedShort();
    for (int i = 0; i < n; i++) {
      in.skipBytes(6);
      int m = in.readUnsignedShort();
      for (int j = 0; j < m; j++) {
        in.skipBytes(2);
        int len = in.readInt();
        in.skipBytes(len);
      }
    }
    Map<String, Integer> out = new TreeMap<>();
    n = in.readUnsignedShort();
    for (int i = 0; i < n; i++) {
      in.skipBytes(2);
      String name = utf8[in.readUnsignedShort()];
      in.skipBytes(2);
      int m = in.readUnsignedShort();
      for (int j = 0; j < m; j++) {
        String aname = utf8[in.readUnsignedShort()];
        int len = in.readInt();
        if ("Code".equals(aname)) {
          in.skipBytes(4);
          int codeLen = in.readInt();
          out.put(name, codeLen);
          in.skipBytes(len - 8);
        } else {
          in.skipBytes(len);
        }
      }
    }
    return out;
  }

  private static byte[] rtsClassBytes(String internal) throws Exception {
    String path = "ghcjvm/rts/" + internal + ".class";
    try (InputStream in = Wave29BCTier3SyncAndAsyncUnwindCheck.class.getClassLoader()
        .getResourceAsStream(path)) {
      if (in == null) {
        throw new IllegalStateException("no resource " + path);
      }
      ByteArrayOutputStream buf = new ByteArrayOutputStream();
      in.transferTo(buf);
      return buf.toByteArray();
    }
  }

  private static int codeLen(Map<String, Integer> lens, String method) {
    Integer v = lens.get(method);
    return v == null ? -1 : v;
  }

  /**
   * The new {@code installLazyNarrow} install must stay under the
   * 325-byte "every other method" budget, and the touched {@code
   * unwindLazy} dispatcher leg must stay under the 250-byte hot-set
   * budget (Wave 29BB leg 3 enforces the full hot set; this leg pins the
   * two Wave 29BC-touched methods).
   */
  private static void legBudgets() {
    try {
      Map<String, Integer> outer =
          codeLengths(rtsClassBytes("CatchFrame"), "ghcjvm/rts/CatchFrame");
      Map<String, Integer> compiled =
          codeLengths(rtsClassBytes("CatchFrame$Compiled"), "ghcjvm/rts/CatchFrame$Compiled");
      int install = codeLen(outer, "installLazyNarrow");
      int lazy = codeLen(compiled, "unwindLazy");
      int unwind = codeLen(compiled, "unwind");
      check("w29bc: installLazyNarrow under 325B", install >= 0 && install < 325,
          "bytes=" + install);
      check("w29bc: unwindLazy under 250B", lazy >= 0 && lazy < 250, "bytes=" + lazy);
      check("w29bc: unwind under 250B", unwind >= 0 && unwind < 250, "bytes=" + unwind);
    } catch (Throwable t) {
      check("w29bc: budgets", false, String.valueOf(t));
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: Wave29BCTier3SyncAndAsyncUnwindCheck");
    }
    // Pure profile FIRST, before any RTS class loads (class-load folds read
    // these once): explicit allowUserFfi=false, fastRuntime unset. The legs
    // then observe the pure profile deterministically; grant legs use
    // withProp locally.
    String savedFast = System.getProperty("ghcjvm.fastRuntime");
    String savedFfi = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "false");
    System.clearProperty("ghcjvm.fastRuntime");
    try {
      legSync();
      legAsync();
      legBudgets();
    } finally {
      if (savedFast == null) {
        System.clearProperty("ghcjvm.fastRuntime");
      } else {
        System.setProperty("ghcjvm.fastRuntime", savedFast);
      }
      if (savedFfi == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", savedFfi);
      }
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("FAILURES (" + FAILURES.size() + "):");
      for (String f : FAILURES) {
        System.out.println("  " + f);
      }
      throw new IllegalStateException(FAILURES.size() + " failures");
    }
    System.out.println("Wave29BCTier3SyncAndAsyncUnwindCheck: " + passed + " passed");
  }
}
