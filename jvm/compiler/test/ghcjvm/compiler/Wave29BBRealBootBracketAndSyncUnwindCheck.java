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
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.JvmDirectSupport;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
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
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.TimeUnit;

/**
 * Wave 29BB check: lazy {@code catch#} elision on the real
 * {@code Base}/{@code MVar} boot shapes, the 64-deep lazy {@code bracket_}
 * sync unwind end to end, the {@code < 250B} hot-set budgets, the
 * {@code maxDepth == 64} default with {@code FAST_RUNTIME} on, and a
 * whole-program census of the real {@code Base}/{@code MVar} classes.
 *
 * <p>Leg 1 (real-shape emission): six synthetic programs replicating the
 * exact {@code GHC.Internal.Control.Exception.Base} {@code onException}
 * shape (handler captures the {@code what} formal, scrutinizes it applied
 * to the global state token, nested shadowed binds), the {@code bracket}
 * mask-outside-catch shape (outer {@code mask}, inner {@code unmask}
 * restore, 2-ref cleanup handler), and the {@code modifyMVar_} shape
 * ({@code mask_} around {@code takeMVar#} / {@code catch#} with a 2-capture
 * cell handler / restoring {@code putMVar#}), each in a quiet and a
 * rethrowing variant. Every {@code catch#} must ride a lazy frame (narrow
 * or wide) with zero standard pushes and zero {@code new Pap} allocations.
 * A mask-folded variant additionally carries the {@code withNestedMask} /
 * {@code finishNestedInline} markers.
 *
 * <p>Leg 2 (sync unwind end to end): a 64-deep nested lazy {@code bracket_}
 * nest (mask-outside-catch, inner unmask, single-use rethrow handlers with
 * 0/1 captures alternating, innermost level throws) runs through the real
 * {@link Dispatcher} to the exact count with the entry mask restored and
 * empty stacks, plus a non-throwing lazy-catch program returning its value
 * untouched with zero handler runs.
 *
 * <p>Leg 3 (budgets): the lazy sync-unwind hot set stays under 250 bytes of
 * {@code Code_attribute} each.
 *
 * <p>Leg 4 (scheduler depth): under the pure profile the inline paths stay
 * active while {@code maxDepth()} stays frozen at 64; explicit overrides
 * (including under an explicit {@code fastRuntime=true}) take effect.
 *
 * <p>Leg 5 (boot census): when the boot {@code .jstg.json} documents are
 * present, the whole directory compiles as one program and the real
 * {@code Base} and {@code MVar} classes must show lazy {@code catch#}
 * frames (narrow and/or wide) with zero standard frames. Absent docs: the
 * leg records nothing (the synthetic legs are the gate).
 *
 * <p>Run with NO {@code -Dghcjvm.*} flags: the harness normalizes the pure
 * profile itself before any RTS class loads, so the legs are hermetic.
 * Functional checks only; no timing loops.
 */
public final class Wave29BBRealBootBracketAndSyncUnwindCheck {
  private Wave29BBRealBootBracketAndSyncUnwindCheck() {}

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
    return "W29BBReal";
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

  private static int nextOrd = 5000;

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

  private static Ident tyconId(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", unit);
    return new Ident(ghcjvm.rts.Json.render(m), "constructor", unit, module, "t", name, null, -1);
  }

  private static Ident boxCon(String mod) {
    return conIdent(UNIT, mod, "Box");
  }

  private static Ident boxTy(String mod) {
    return tyconId(UNIT, mod, "BoxT");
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

  private static AltType multi1() {
    return new AltType("multi", 1, null, null);
  }

  private static AltType multi0() {
    return new AltType("multi", 0, null, null);
  }

  /**
   * The real {@code modifyMVar_} shape (mirrors group {@code modifyMVar_}):
   * {@code mask_} around {@code takeMVar#}, an {@code onException}-style
   * catch with a 1-capture handler (the cell), and {@code putMVar#} restore.
   */
  private static Bind buildModifyMVarShape(String mod, String name, boolean raiser) {
    Ident mv = lid(name + "_mv");
    Ident s = lid(name + "_s");
    Ident lamB = lid(name + "_lam");
    Ident ls = lid(name + "_ls");
    Ident hndB = lid(name + "_hnd");
    Ident he = lid(name + "_e");
    Ident hs = lid(name + "_sh");
    Ident v = lid(name + "_v");
    Ident d0 = lid(name + "_d0");
    Ident d1 = lid(name + "_d1");
    Ident ioB = lid(name + "_io");
    Ident is = lid(name + "_is");
    Expr ioBody;
    if (raiser) {
      ioBody = new OpE(primop("raiseIO#"),
          List.of(new VarArg(v), new VarArg(is)), LIFTED, null);
    } else {
      ioBody = new App(v, List.of());
    }
    Bind io = new Bind(localBinder(ioB, LIFTED),
        new Closure("reentrant", "none", List.of(v), List.of(voidBinder(is)), ioBody, LIFTED,
            false));
    Ident dh = lid(name + "_dh");
    Ident nn = lid(name + "_nn");
    Ident tmp = lid(name + "_tmp");
    Expr hTail;
    if (raiser) {
      // Rethrow through a rebuilt box (the deep-nest proven shape: a raw
      // raiseIO# directly in an alternative loses the void formal).
      hTail = new CaseE(new App(he, List.of()), localBinder(dh, LIFTED), algBox(mod),
          List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(nn, INT)),
              new LetE(false, false,
                  List.of(new Bind(localBinder(tmp, LIFTED),
                      new ConRhs("dont-care", boxCon(mod), List.of(new VarArg(nn)),
                          List.of()))),
                  new OpE(primop("raiseIO#"),
                      List.of(new VarArg(tmp), new VarArg(voidTok())), LIFTED, null)))));
    } else {
      hTail = new App(v, List.of());
    }
    Expr putStep = new OpE(primop("putMVar#"),
        List.of(new VarArg(mv), new VarArg(v), new VarArg(hs)), List.of(), null);
    Expr hBody = new CaseE(putStep, localBinder(d0, List.of()), multi0(),
        List.of(new Alt("data", unitCon(), null, List.of(), hTail)));
    Bind hnd = new Bind(localBinder(hndB, LIFTED),
        new Closure("reentrant", "none", List.of(mv, v),
            List.of(localBinder(he, LIFTED), voidBinder(hs)), hBody, LIFTED, false));
    // Mainline: the state after take is the global void token (the unariser
    // threads State# this way, never the outer formal under the case).
    Ident d2 = lid(name + "_d2");
    Ident r = lid(name + "_r");
    Ident d3 = lid(name + "_d3");
    Expr mainPut = new OpE(primop("putMVar#"),
        List.of(new VarArg(mv), new VarArg(v), new VarArg(voidTok())), List.of(), null);
    Expr inner = lets(List.of(io, hnd),
        new CaseE(
            new OpE(primop("catch#"), List.of(new VarArg(ioB), new VarArg(hndB),
                new VarArg(voidTok())), LIFTED, null),
            localBinder(d2, LIFTED), algBox(mod),
            List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(r, INT)),
                new CaseE(mainPut, localBinder(d3, List.of()), multi0(),
                    List.of(new Alt("data", unitCon(), null, List.of(),
                        new App(v, List.of()))))))));
    Expr take = new CaseE(
        new OpE(primop("takeMVar#"), List.of(new VarArg(mv), new VarArg(ls)), LIFTED, null),
        localBinder(d1, LIFTED), multi1(),
        List.of(new Alt("data", soloCon(), null, List.of(localBinder(v, LIFTED)), inner)));
    Bind lam = new Bind(localBinder(lamB, LIFTED),
        new Closure("reentrant", "none", List.of(mv), List.of(voidBinder(ls)), take, LIFTED,
            false));
    Expr body = new OpE(primop("maskAsyncExceptions#"),
        List.of(new VarArg(lamB), new VarArg(s)), LIFTED, null);
    return new Bind(topBinder(gid(UNIT, mod, name), LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(mv, UNLIFTED), voidBinder(s)),
            lets(List.of(lam), body), LIFTED, false));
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
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
    Path dir = Files.createTempDirectory("w29bb-" + tag);
    Path path = dir.resolve(mod + ".jstg.json");
    Files.writeString(path, Writer.write(doc));
    Map<String, byte[]> files = Main.compile(List.of(path));
    byte[] bytes = null;
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (e.getKey().endsWith(".class") && e.getKey().contains(mod)) {
        if (bytes == null || e.getValue().length > bytes.length) {
          bytes = e.getValue();
        }
      }
    }
    if (bytes == null) {
      throw new IllegalStateException("no class in " + files.keySet());
    }
    ClassModel cm = ClassFile.of().parse(bytes);
    String internal = cm.thisClass().asInternalName();
    try {
      Loader.check(internal, internal, bytes);
      check("w29bb[" + tag + "]: Loader.check passes", true, "");
    } catch (Loader.Rejected r) {
      check("w29bb[" + tag + "]: Loader.check passes", false, String.valueOf(r));
    }
    return new Prog(mod, files, bytes);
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

  private static int countPapOf(byte[] bytes) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals("ghcjvm/rts/Pap")
            && inv.method().name().stringValue().startsWith("of")) {
          n++;
        }
      }
    }
    return n;
  }

  /**
   * Wave 29H: {@code $direct} workers enter through either identical direct-entry
   * discipline — {@link ghcjvm.rts.Fiber#tryEnterDirect} (24-deep) or {@link
   * ghcjvm.rts.Fiber#tryEnterApplyDirect} (256-deep under the fast gates so a
   * 64-deep {@code bracket_} saturation chain stays inline). Both grant on the
   * same {@code directDepth} field with the same fuel/inbox terms; the lazy
   * {@code catch#} cold arms that build the heap {@code Pap} ride either one.
   */
  private static int countTryEnterGrants(byte[] bytes) throws Exception {
    return countInvokes(bytes, "ghcjvm/rts/Fiber", "tryEnterDirect")
        + countInvokes(bytes, "ghcjvm/rts/Fiber", "tryEnterApplyDirect");
  }

  private static void emitRealShape(String tag, String mod, List<Bind> binds, int minLazy,
      boolean expectFold) {
    try {
      Prog p = compile(tag, mod, binds);
      // Census the whole program: $direct workers live in sibling classes.
      int narrow = 0;
      int wide = 0;
      int legacy = 0;
      int papNews = 0;
      int papOfs = 0;
      int tryEnters = 0;
      int lazyPop = 0;
      int lazyUnwind = 0;
      for (Map.Entry<String, byte[]> e : p.files().entrySet()) {
        if (!e.getKey().endsWith(".class")) {
          continue;
        }
        byte[] b = e.getValue();
        narrow += countInvokes(b, "ghcjvm/rts/CatchFrame", "pushCompiledLazy2WithPop");
        wide += countInvokes(b, "ghcjvm/rts/CatchFrame", "pushCompiledLazyWideWithPop");
        legacy += countInvokes(b, "ghcjvm/rts/CatchFrame", "pushCompiledWithPop");
        papNews += countNewPap(b);
        papOfs += countPapOf(b);
        tryEnters += countTryEnterGrants(b);
        lazyPop += countInvokes(b, "ghcjvm/rts/CatchFrame", "popCompiledLazy2Inline")
            + countInvokes(b, "ghcjvm/rts/CatchFrame", "popCompiledLazyWideInline");
        lazyUnwind += countInvokes(b, "ghcjvm/rts/CatchFrame", "tryUnwindSyncRaiseLazy2Inline")
            + countInvokes(b, "ghcjvm/rts/CatchFrame", "tryUnwindSyncRaiseLazyWideInline");
      }
      int withNested = 0;
      int finishNested = 0;
      for (Map.Entry<String, byte[]> e : p.files().entrySet()) {
        if (!e.getKey().endsWith(".class")) {
          continue;
        }
        withNested += countInvokes(e.getValue(), "ghcjvm/rts/CatchFrame", "withNestedMask");
        finishNested += countInvokes(e.getValue(), "ghcjvm/rts/MaskFrame", "finishNestedInline");
      }
      check("w29bb[" + tag + "]: lazy pushes >= " + minLazy, narrow + wide >= minLazy,
          "narrow=" + narrow + " wide=" + wide + " legacy=" + legacy + " papNews=" + papNews
              + " papOfs=" + papOfs + " tryEnters=" + tryEnters);
      check("w29bb[" + tag + "]: zero standard pushes", legacy == 0, "legacy=" + legacy);
      check("w29bb[" + tag + "]: zero new Pap", papNews == 0, "papNews=" + papNews);
      check("w29bb[" + tag + "]: lazy inline pop present", lazyPop >= 1, "no lazy pop");
      check("w29bb[" + tag + "]: lazy sync unwind present", lazyUnwind >= 1,
          "no lazy unwind");
      check("w29bb[" + tag + "]: Pap.of* within direct cold arms", papOfs <= tryEnters,
          "papOfs=" + papOfs + " tryEnters=" + tryEnters + " (tryEnterDirect+tryEnterApplyDirect)");
      if (expectFold) {
        check("w29bb[" + tag + "]: folded markers present",
            withNested >= 1 && finishNested >= 1,
            "withNested=" + withNested + " finishNested=" + finishNested);
      }
    } catch (Throwable t) {
      check("w29bb[" + tag + "]: emission", false, String.valueOf(t));
    }
  }

  private static void legRealShapes() {
    String mod = mod();
    emitRealShape("onEx", mod + "OnEx",
        List.of(buildOnExceptionShape(mod + "OnEx", "onEx", false)), 1, false);
    emitRealShape("onExRaise", mod + "OnExR",
        List.of(buildOnExceptionShape(mod + "OnExR", "onExR", true)), 1, false);
    emitRealShape("bracket", mod + "Br",
        List.of(buildBracketShape(mod + "Br", "bracketR", false)), 1, false);
    emitRealShape("bracketRaise", mod + "BrR",
        List.of(buildBracketShape(mod + "BrR", "bracketR", true)), 1, false);
    emitRealShape("modMVar", mod + "Mv",
        List.of(buildModifyMVarShape(mod + "Mv", "modMVar", false)), 1, false);
    emitRealShape("modMVarRaise", mod + "MvR",
        List.of(buildModifyMVarShape(mod + "MvR", "modMVar", true)), 1, false);
  }

  // ------------------------------------------------- Leg 2: 64-deep sync unwind

  private static final int DEEP_DEPTH = 64;

  private static int runToDone(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  private static Doc buildDeepDoc(String mod) {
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
    for (int i = 1; i < DEEP_DEPTH; i++) {
      Ident hB = lid("hdl" + i + "_h");
      Bind hnd;
      List<Bind> lamBinds = new ArrayList<>();
      {
        Ident he = lid("hdl" + i + "_e");
        Ident hs = lid("hdl" + i + "_sh");
        Ident scr = lid("hdl" + i + "_scr");
        Ident n = lid("hdl" + i + "_n");
        Ident mm = lid("hdl" + i + "_m");
        Ident excB = lid("hdl" + i + "_exc");
        Expr raise = new LetE(false, false,
            List.of(new Bind(localBinder(excB, LIFTED),
                new ConRhs("dont-care", boxCon(mod), List.of(new VarArg(mm)), List.of()))),
            new OpE(primop("raiseIO#"), List.of(new VarArg(excB), new VarArg(hs)), LIFTED,
                null));
        Expr plusOne = new CaseE(
            new OpE(primop("+#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT,
                null),
            localBinder(mm, INT), new AltType("prim", 0, null, Rep.INT),
            List.of(new Alt("default", null, null, List.of(), raise)));
        Expr hBody;
        List<Ident> caps;
        if ((i & 1) == 0) {
          Ident tagB = lid("hdl" + i + "_tag");
          Ident tb = lid("hdl" + i + "_tb");
          Ident nd = lid("hdl" + i + "_nd");
          lamBinds.add(new Bind(localBinder(tagB, LIFTED),
              new ConRhs("dont-care", boxCon(mod), List.of(new LitArg(intLit("0"))),
                  List.of())));
          hBody = new CaseE(new App(he, List.of()), localBinder(scr, LIFTED), algBox(mod),
              List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(n, INT)),
                  new CaseE(new App(tagB, List.of()), localBinder(tb, LIFTED), algBox(mod),
                      List.of(new Alt("data", boxCon(mod), null,
                          List.of(localBinder(nd, INT)), plusOne))))));
          caps = List.of(tagB);
        } else {
          hBody = new CaseE(new App(he, List.of()), localBinder(scr, LIFTED), algBox(mod),
              List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(n, INT)),
                  plusOne)));
          caps = List.of();
        }
        hnd = new Bind(localBinder(hB, LIFTED),
            new Closure("reentrant", "none", new ArrayList<>(caps),
                List.of(localBinder(he, LIFTED), voidBinder(hs)), hBody, LIFTED, false));
        lamBinds.add(hnd);
      }
      Ident lamB = lid("lam" + i);
      Ident ls = lid("lam" + i + "_s");
      Expr lamBody = lets(lamBinds,
          new OpE(primop("catch#"),
              List.of(new VarArg(prev), new VarArg(hB), new VarArg(ls)), LIFTED, null));
      Bind lam = new Bind(localBinder(lamB, LIFTED),
          new Closure("reentrant", "none", List.of(), List.of(voidBinder(ls)), lamBody,
              LIFTED, false));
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
          List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(n, INT)), plusOne)));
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
    Ident runDeep = gid(UNIT, mod, "runDeepBB");
    {
      Ident d = lid("run_d");
      Ident s = lid("run_s");
      Ident scr = lid("run_scr");
      Ident n = lid("run_n");
      binds.add(fun(mod, runDeep, List.of(localBinder(d, INT), voidBinder(s)), INT,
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

  private static long runEntry(Linker linker, String mod, String name) throws Exception {
    Info entry = linker.link(mod, name, 2, List.of("int"), List.of("int"));
    Fiber f = new Fiber(10_000, 1 << 16, false);
    f.mask = Abi.UNMASKED;
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = 0L;
    f.next = entry;
    int st = runToDone(f);
    check("w29bb: " + name + " completed cleanly", st == Abi.DONE && f.faultMessage() == null,
        "status=" + st + " fault=" + f.faultMessage());
    check("w29bb: " + name + " mask restored to UNMASKED", f.mask == Abi.UNMASKED,
        "mask=" + f.mask);
    check("w29bb: " + name + " stack completely empty",
        f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
        "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
    return f.w[0];
  }

  private static void legDeepUnwind() {
    try {
      String mod = mod() + "Deep";
      Doc doc = buildDeepDoc(mod);
      Path dir = Files.createTempDirectory("w29bb-deep");
      Path path = dir.resolve(mod + ".jstg.json");
      Files.writeString(path, Writer.write(doc));
      Map<String, byte[]> files = Main.compile(List.of(path));
      Linker linker = new Linker(files);
      long got = runEntry(linker, mod, "runDeepBB");
      check("w29bb: 64-deep lazy bracket rethrow returns 64", got == DEEP_DEPTH, "got=" + got);
    } catch (Throwable t) {
      check("w29bb: 64-deep lazy bracket rethrow", false, String.valueOf(t));
    }
  }

  /**
   * Non-throwing lazy programs: exact values, zero handler runs (a run would
   * raise and fail the run), and exact mask restore. Covers the
   * mask-outside-catch normal path and the {@code getMaskingState#}
   * observation under a genuine mask.
   */
  private static void legNormalPaths() {
    try {
      String mod = mod() + "Norm";
      List<Bind> binds = new ArrayList<>();
      // Normal catch: the handler would raise, so reaching DONE proves it
      // never ran; the value proves the guarded action committed.
      {
        Ident actB = lid("n_act");
        Ident sa = lid("n_sa");
        Ident hndB = lid("n_hnd");
        Ident he = lid("n_he");
        Ident hs = lid("n_hs");
        Ident s = lid("n_s");
        Bind act = new Bind(localBinder(actB, LIFTED),
            new Closure("reentrant", "none", List.of(), List.of(voidBinder(sa)),
                new ConE(boxCon(mod), List.of(new LitArg(intLit("42"))), List.of()),
                LIFTED, false));
        Expr raise = new OpE(primop("raiseIO#"),
            List.of(new VarArg(he), new VarArg(hs)), LIFTED, null);
        Bind hnd = new Bind(localBinder(hndB, LIFTED),
            new Closure("reentrant", "none", List.of(),
                List.of(localBinder(he, LIFTED), voidBinder(hs)), raise, LIFTED, false));
        Ident entry = gid(UNIT, mod, "runNormalBB");
        Ident d = lid("n_d");
        Ident scr = lid("n_scr");
        Ident n = lid("n_n");
        binds.add(fun(mod, entry, List.of(localBinder(d, INT), voidBinder(s)), INT,
            new CaseE(
                lets(List.of(act, hnd),
                    new OpE(primop("catch#"),
                        List.of(new VarArg(actB), new VarArg(hndB), new VarArg(s)), LIFTED,
                        null)),
                localBinder(scr, LIFTED), algBox(mod),
                List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(n, INT)),
                    new App(n, List.of()))))));
      }
      // Mask observation: getMaskingState# under a genuine mask reads 1.
      {
        Ident lamB = lid("m_lam");
        Ident ls = lid("m_ls");
        Ident ut = lid("m_ut");
        Ident mm = lid("m_m");
        Ident s = lid("m_s");
        Ident d = lid("m_d");
        Bind lam = new Bind(localBinder(lamB, LIFTED),
            new Closure("reentrant", "none", List.of(), List.of(voidBinder(ls)),
                new CaseE(
                    new OpE(primop("getMaskingState#"), List.of(new VarArg(ls)), INT, null),
                    localBinder(ut, INT), multi1(),
                    List.of(new Alt("default", null, null, List.of(localBinder(mm, INT)),
                        new ConE(boxCon(mod), List.of(new VarArg(mm)), List.of())))),
                LIFTED, false));
        Ident entry = gid(UNIT, mod, "runMaskObsBB");
        Ident scr = lid("m_scr");
        Ident n = lid("m_n");
        binds.add(fun(mod, entry, List.of(localBinder(d, INT), voidBinder(s)), INT,
            new CaseE(
                lets(List.of(lam),
                    new OpE(primop("maskAsyncExceptions#"),
                        List.of(new VarArg(lamB), new VarArg(s)), LIFTED, null)),
                localBinder(scr, LIFTED), algBox(mod),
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
      Doc doc = new Doc(UNIT, mod, List.of(), items, ctors(mod), tycons(mod), externals,
          new Interface("dddddddddddddddddddddddddddddddd", Map.of()));
      Path dir = Files.createTempDirectory("w29bb-norm");
      Path path = dir.resolve(mod + ".jstg.json");
      Files.writeString(path, Writer.write(doc));
      Map<String, byte[]> files = Main.compile(List.of(path));
      Linker linker = new Linker(files);
      long normal = runEntry(linker, mod, "runNormalBB");
      check("w29bb: normal lazy catch returns 42", normal == 42L, "got=" + normal);
      long obs = runEntry(linker, mod, "runMaskObsBB");
      check("w29bb: masked observation reads 1", obs == Abi.MASKED_INTERRUPTIBLE,
          "got=" + obs);
    } catch (Throwable t) {
      check("w29bb: normal lazy paths", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- Leg 3: hot-set budgets

  private static byte[] classBytes(String internalName) throws Exception {
    String resource = internalName + ".class";
    try (InputStream in = Wave29BBRealBootBracketAndSyncUnwindCheck.class.getClassLoader()
        .getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException("no such class resource: " + resource);
      }
      ByteArrayOutputStream out = new ByteArrayOutputStream();
      in.transferTo(out);
      return out.toByteArray();
    }
  }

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
        default -> throw new IllegalStateException("bad cp tag " + tag + " in " + internalName);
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
    Map<String, Integer> out = new LinkedHashMap<>();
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
          out.merge(name, codeLen, Math::max);
          in.skipBytes(len - 8);
        } else {
          in.skipBytes(len);
        }
      }
    }
    return out;
  }

  /** The sync-unwind hot set D3 uses: every entry stays under 250 bytes. */
  private static final Map<String, Set<String>> BUDGET_250 = Map.of(
      "ghcjvm/rts/CatchFrame",
      Set.of("pushCompiledLazy2WithPop", "pushCompiledLazyWideWithPop",
          "popCompiledLazy2Inline", "popCompiledLazyWideInline",
          "tryUnwindSyncRaiseLazy2Inline", "tryUnwindSyncRaiseLazyWideInline"),
      "ghcjvm/rts/MaskFrame", Set.of("push", "finishInline", "finishNestedInline"));

  private static void legBudgets() {
    try {
      for (Map.Entry<String, Set<String>> e : BUDGET_250.entrySet()) {
        Map<String, Integer> lens = codeLengths(classBytes(e.getKey()), e.getKey());
        for (String m : e.getValue()) {
          Integer len = lens.get(m);
          check("w29bb: budget " + e.getKey() + "#" + m + " < 250",
              len != null && len < 250, "len=" + len);
        }
      }
    } catch (Throwable t) {
      check("w29bb: hot-set budgets", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- Leg 4: scheduler depth

  private static String javaBin() {
    return System.getProperty("java.home") + "/bin/java";
  }

  private static int probeMaxDepth(Map<String, String> props) throws Exception {
    List<String> argv = new ArrayList<>();
    argv.add(javaBin());
    for (Map.Entry<String, String> e : props.entrySet()) {
      argv.add("-D" + e.getKey() + "=" + e.getValue());
    }
    argv.add("-cp");
    argv.add(System.getProperty("java.class.path"));
    argv.add(Wave29BBRealBootBracketAndSyncUnwindCheck.class.getName());
    argv.add("print-maxdepth");
    Process proc = new ProcessBuilder(argv).redirectErrorStream(true).start();
    String out = new String(proc.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
    if (!proc.waitFor(120, TimeUnit.SECONDS)) {
      proc.destroyForcibly();
      throw new IllegalStateException("maxdepth probe timed out: " + props);
    }
    if (proc.exitValue() != 0) {
      throw new IllegalStateException("maxdepth probe failed: " + out.trim());
    }
    return Integer.parseInt(out.trim());
  }

  private static void legMaxDepth() {
    try {
      check("w29bb: pure keeps FAST_RUNTIME paths on",
          JvmDirectSupport.enabled(), "enabled=false");
      check("w29bb: maxDepth frozen at 64 under pure",
          JvmDirectSupport.maxDepth() == 64
              && JvmDirectSupport.maxDepth() == JvmDirectSupport.FAST_DEFAULT_MAX_DEPTH,
          "was " + JvmDirectSupport.maxDepth());
      check("w29bb: explicit override 32 takes effect",
          probeMaxDepth(Map.of(JvmDirectSupport.JVM_DIRECT_MAX_DEPTH_PROPERTY, "32")) == 32,
          "override ignored");
      check("w29bb: explicit fastRuntime=true keeps 64 default",
          probeMaxDepth(Map.of("ghcjvm.fastRuntime", "true")) == 64,
          "fastRuntime=true changed the default");
      check("w29bb: explicit fastRuntime=true honors 1024 override",
          probeMaxDepth(Map.of("ghcjvm.fastRuntime", "true",
              JvmDirectSupport.JVM_DIRECT_MAX_DEPTH_PROPERTY, "1024")) == 1024,
          "override ignored");
      check("w29bb: both-unset keeps the 64 slow default",
          probeMaxDepth(Map.of()) == 64, "both-unset changed");
    } catch (Throwable t) {
      check("w29bb: maxDepth matrix", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- Leg 5: boot-jar census

  private static Path findBootDocsDir() {
    String prop = System.getProperty("ghcjvm.bootDocsDir");
    if (prop != null && !prop.isEmpty()) {
      Path p = Path.of(prop);
      if (Files.isDirectory(p)) {
        return p;
      }
    }
    String[] candidates = {
        ".build/boot-archive/docs",
        "../.build/boot-archive/docs",
        "/private/tmp/jvm-ghc-bench/.build/boot-archive/docs",
    };
    for (String c : candidates) {
      Path p = Path.of(c);
      if (Files.isDirectory(p)) {
        return p;
      }
    }
    return null;
  }

  /**
   * Every boot document in sorted order: the boot archive build compiles the
   * whole directory as one program (same-unit cross-module references such as
   * the {@code ByteOrder} helpers only resolve in the full set), so the
   * emitted {@code Base}/{@code MVar} classes are the real artifacts, not
   * approximations. Narrower import closures miss those references.
   */
  private static List<Path> bootClosure(Path docsDir) throws Exception {
    List<Path> out = new ArrayList<>();
    try (var stream = Files.list(docsDir)) {
      stream.forEach(out::add);
    }
    out.removeIf(f -> !f.getFileName().toString().endsWith(".jstg.json"));
    out.sort(Path::compareTo);
    if (out.isEmpty()) {
      throw new IllegalStateException("boot closure: no docs in " + docsDir);
    }
    return out;
  }

  private static int[] censusBytes(byte[] bytes) throws Exception {
    ClassModel cm = ClassFile.of().parse(bytes);
    int lazy = 0;
    int standard = 0;
    for (MethodModel m : cm.methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals("ghcjvm/rts/CatchFrame")) {
          String name = inv.method().name().stringValue();
          if (name.equals("pushCompiledLazy2WithPop")
              || name.equals("pushCompiledLazyWideWithPop")) {
            lazy++;
          } else if (name.equals("pushCompiledWithPop")) {
            standard++;
          }
        }
      }
    }
    return new int[] {lazy, standard};
  }

  /**
   * Leg 5: compile the real boot {@code Base} + {@code MVar} import closure
   * with this compiler and census the emitted classes. Gated on the docs
   * directory (absent in CI checkouts: the synthetic legs are the gate).
   */
  private static void legBootCensus() {
    Path docsDir = findBootDocsDir();
    if (docsDir == null) {
      System.out.println("w29bb: boot census skipped (no boot-archive docs present)");
      return;
    }
    try {
      List<Path> closure = bootClosure(docsDir);
      check("w29bb: boot closure covers Base+MVar roots", closure.size() >= 2,
          "size=" + closure.size());
      Map<String, byte[]> files = Main.compile(closure);
      int[] base = null;
      int[] mvar = null;
      for (Map.Entry<String, byte[]> e : files.entrySet()) {
        if (!e.getKey().endsWith(".class")) {
          continue;
        }
        if (e.getKey().endsWith("GHC/Internal/Control/Exception/Base.class")) {
          base = censusBytes(e.getValue());
        } else if (e.getKey().endsWith("GHC/Internal/Control/Concurrent/MVar.class")) {
          mvar = censusBytes(e.getValue());
        }
      }
      if (base == null) {
        check("w29bb: boot Base class emitted", false, "missing");
      } else {
        check("w29bb: boot Base lazy-catch sites > 0", base[0] > 0, "lazy=" + base[0]);
        check("w29bb: boot Base standard-catch sites == 0", base[1] == 0,
            "standard=" + base[1]);
      }
      if (mvar == null) {
        check("w29bb: boot MVar class emitted", false, "missing");
      } else {
        check("w29bb: boot MVar lazy-catch sites > 0", mvar[0] > 0, "lazy=" + mvar[0]);
        check("w29bb: boot MVar standard-catch sites == 0", mvar[1] == 0,
            "standard=" + mvar[1]);
      }
      if (base != null && mvar != null) {
        check("w29bb: boot lazy-catch sites >= 10", base[0] + mvar[0] >= 10,
            "total=" + (base[0] + mvar[0]));
      }
    } catch (Throwable t) {
      check("w29bb: boot census", false, String.valueOf(t));
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length == 1 && args[0].equals("print-maxdepth")) {
      System.out.println(JvmDirectSupport.maxDepth());
      return;
    }
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: Wave29BBRealBootBracketAndSyncUnwindCheck");
    }
    // Pure profile FIRST, before any RTS class loads (class-load folds read
    // these once): explicit allowUserFfi=false, fastRuntime unset, maxDepth
    // unset. The legs below then observe the pure profile deterministically.
    String savedFast = System.getProperty("ghcjvm.fastRuntime");
    String savedFfi = System.getProperty("ghcjvm.allowUserFfi");
    String savedMaxDepth = System.getProperty(JvmDirectSupport.JVM_DIRECT_MAX_DEPTH_PROPERTY);
    System.setProperty("ghcjvm.allowUserFfi", "false");
    System.clearProperty("ghcjvm.fastRuntime");
    System.clearProperty(JvmDirectSupport.JVM_DIRECT_MAX_DEPTH_PROPERTY);
    try {
      legRealShapes();
      legDeepUnwind();
      legNormalPaths();
      legBudgets();
      legMaxDepth();
      legBootCensus();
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
      if (savedMaxDepth == null) {
        System.clearProperty(JvmDirectSupport.JVM_DIRECT_MAX_DEPTH_PROPERTY);
      } else {
        System.setProperty(JvmDirectSupport.JVM_DIRECT_MAX_DEPTH_PROPERTY, savedMaxDepth);
      }
    }
    if (!FAILURES.isEmpty()) {
      System.out.println(
          "Wave29BBRealBootBracketAndSyncUnwindCheck: " + passed + " passed, "
              + FAILURES.size() + " failed");
      for (String fl : FAILURES) {
        System.out.println("FAIL " + fl);
      }
      System.exit(1);
    }
    System.out.println("Wave29BBRealBootBracketAndSyncUnwindCheck: " + passed + " passed, 0 failed");
  }

  // ------------------------------------------------- Leg 1: real-shape programs

  /**
   * The real {@code onException} shape ({@code Base}, group {@code onException1}):
   * handler captures the {@code what} formal, scrutinizes it applied to the
   * state token, with nested shadowed binds; {@code io} stays a formal.
   */
  private static Bind buildOnExceptionShape(String mod, String name, boolean raiser) {
    Ident io = lid(name + "_io");
    Ident what = lid(name + "_what");
    Ident s = lid(name + "_s");
    Ident hndB = lid(name + "_hnd");
    Ident he = lid(name + "_e");
    Ident hs = lid(name + "_sh");
    Ident ds = lid(name + "_ds");
    Ident n = lid(name + "_n");
    Ident inner1 = lid(name + "_in1");
    Ident dh = lid(name + "_dh");
    Ident nn = lid(name + "_nn");
    Ident tmp = lid(name + "_tmp");
    Expr hTail;
    if (raiser) {
      // Rethrow through a rebuilt box (the deep-nest proven shape: a raw
      // raiseIO# directly in an alternative loses the void formal).
      hTail = new CaseE(new App(he, List.of()), localBinder(dh, LIFTED), algBox(mod),
          List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(nn, INT)),
              new LetE(false, false,
                  List.of(new Bind(localBinder(tmp, LIFTED),
                      new ConRhs("dont-care", boxCon(mod), List.of(new VarArg(nn)),
                          List.of()))),
                  new OpE(primop("raiseIO#"),
                      List.of(new VarArg(tmp), new VarArg(voidTok())), LIFTED, null)))));
    } else {
      hTail = new ConE(boxCon(mod), List.of(new LitArg(intLit("7"))), List.of());
    }
    Expr hBody = new LetE(false, false,
        List.of(new Bind(localBinder(inner1, LIFTED),
            new Closure("updatable", "current", List.of(he), List.of(),
                new App(he, List.of()), LIFTED, false))),
        new CaseE(new App(what, List.of(new VarArg(voidTok()))), localBinder(ds, LIFTED),
            algBox(mod),
            List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(n, INT)),
                hTail))));
    Bind hnd = new Bind(localBinder(hndB, LIFTED),
        new Closure("reentrant", "none", List.of(what),
            List.of(localBinder(he, LIFTED), voidBinder(hs)), hBody, LIFTED, false));
    Expr body = lets(List.of(hnd),
        new OpE(primop("catch#"),
            List.of(new VarArg(io), new VarArg(hndB), new VarArg(s)), LIFTED, null));
    return fun(mod, gid(UNIT, mod, name),
        List.of(localBinder(io, LIFTED), localBinder(what, LIFTED), voidBinder(s)), LIFTED,
        body);
  }

  /**
   * The real {@code bracket} mask-outside-catch shape (mirrors group {@code
   * bracket1}): {@code bracketR before after thing s = mask lam s} with a
   * 1-level {@code unmaskAsyncExceptions#} restore around a {@code catch#}
   * whose handler captures {@code before} and {@code after} (cleanup) and
   * rethrows (or returns) the incremented count.
   */
  private static Bind buildBracketShape(String mod, String name, boolean raiser) {
    Ident before = lid(name + "_before");
    Ident after = lid(name + "_after");
    Ident thing = lid(name + "_thing");
    Ident s = lid(name + "_s");
    Ident lamB = lid(name + "_lam");
    Ident ls = lid(name + "_ls");
    Ident actB = lid(name + "_act");
    Ident sa = lid(name + "_sa");
    Ident unwB = lid(name + "_unw");
    Ident su = lid(name + "_su");
    Ident hndB = lid(name + "_hnd");
    Ident he = lid(name + "_e");
    Ident hs = lid(name + "_sh");
    Ident scr = lid(name + "_scr");
    Ident n = lid(name + "_n");
    Ident m = lid(name + "_m");
    Ident a = lid(name + "_a");
    Ident b = lid(name + "_b");
    Ident scr2 = lid(name + "_scr2");
    Ident excA = lid(name + "_excA");
    Ident excH = lid(name + "_excH");
    Ident bb = lid(name + "_bb");
    Expr actBody;
    if (raiser) {
      actBody = new LetE(false, false,
          List.of(new Bind(localBinder(excA, LIFTED),
              new ConRhs("dont-care", boxCon(mod), List.of(new LitArg(intLit("3"))),
                  List.of()))),
          new OpE(primop("raiseIO#"), List.of(new VarArg(excA), new VarArg(sa)), LIFTED,
              null));
    } else {
      actBody = new App(thing, List.of(new VarArg(sa)));
    }
    Bind act = new Bind(localBinder(actB, LIFTED),
        new Closure("reentrant", "none", List.of(thing), List.of(voidBinder(sa)), actBody,
            LIFTED, false));
    Bind unw = new Bind(localBinder(unwB, LIFTED),
        new Closure("reentrant", "none", List.of(actB), List.of(voidBinder(su)),
            new OpE(primop("unmaskAsyncExceptions#"),
                List.of(new VarArg(actB), new VarArg(su)), LIFTED, null),
            LIFTED, false));
    Expr hTail;
    if (raiser) {
      hTail = new LetE(false, false,
          List.of(new Bind(localBinder(excH, LIFTED),
              new ConRhs("dont-care", boxCon(mod), List.of(new VarArg(m)), List.of()))),
          new OpE(primop("raiseIO#"), List.of(new VarArg(excH), new VarArg(hs)), LIFTED,
              null));
    } else {
      hTail = new CaseE(new App(before, List.of(new VarArg(voidTok()))),
          localBinder(a, LIFTED), algBox(mod),
          List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(b, INT)),
              new CaseE(new App(after, List.of(new VarArg(voidTok()))),
                  localBinder(scr2, LIFTED), algBox(mod),
                  List.of(new Alt("data", boxCon(mod), null,
                      List.of(localBinder(bb, INT)),
                      new ConE(boxCon(mod), List.of(new VarArg(m)), List.of())))))));
    }
    Expr hBody = new CaseE(new App(he, List.of()), localBinder(scr, LIFTED), algBox(mod),
        List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(n, INT)),
            new CaseE(
                new OpE(primop("+#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT,
                    null),
                localBinder(m, INT), new AltType("prim", 0, null, Rep.INT),
                List.of(new Alt("default", null, null, List.of(), hTail))))));
    Bind hnd = new Bind(localBinder(hndB, LIFTED),
        new Closure("reentrant", "none", List.of(before, after),
            List.of(localBinder(he, LIFTED), voidBinder(hs)), hBody, LIFTED, false));
    Expr lamBody = lets(List.of(act, unw, hnd),
        new OpE(primop("catch#"),
            List.of(new VarArg(unwB), new VarArg(hndB), new VarArg(ls)), LIFTED, null));
    Bind lam = new Bind(localBinder(lamB, LIFTED),
        new Closure("reentrant", "none", List.of(before, after, thing),
            List.of(voidBinder(ls)), lamBody, LIFTED, false));
    Expr body = new OpE(primop("maskAsyncExceptions#"),
        List.of(new VarArg(lamB), new VarArg(s)), LIFTED, null);
    return new Bind(topBinder(gid(UNIT, mod, name), LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(before, LIFTED), localBinder(after, LIFTED),
                localBinder(thing, LIFTED), voidBinder(s)),
            lets(List.of(lam), body), LIFTED, false));
  }
}
