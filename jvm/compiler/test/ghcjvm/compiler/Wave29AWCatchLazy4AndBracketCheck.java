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
import ghcjvm.rts.Apply;
import ghcjvm.rts.CatchFrame;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.MVar;
import ghcjvm.rts.MaskFrame;
import ghcjvm.rts.StackClone;
import ghcjvm.rts.Stop;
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
import java.util.function.Consumer;

/**
 * Wave 29AW check: generalize the lazy {@code Pap} elision to catch handlers
 * capturing up to 4 reference lanes plus up to 2 word lanes.
 *
 * <p>Wave 29AU covers 0-2 all-reference captures on the narrow {@code
 * COMPILED_LAZY_HANDLER} frame; the {@code Base.bracket} 3-ref handler and
 * the {@code exception-catch-unwind} mixed {@code (Int#, ref, ref)} handler
 * miss that budget and fall back to the materialized push. This check pins
 * the wide sibling frame: admitted local non-recursive {@code [REF, VOID]}
 * closures with 3 references and/or 1-2 words (4 references only
 * alongside a word lane) push {@code COMPILED_LAZY_WIDE} (packed
 * mask+counts+laneMask word; word lanes plus reference lanes in free order
 * plus the handler entry, no heap {@code Pap}) via one atomic {@code
 * reserve(3, 7)}. The pure-4-ref shape stays on the materialized push:
 * Wave 29AU pins it to the legacy path (h4 census).
 *
 * <p>Legs: (1) {@code Codegen} + {@link Loader} verification of compiled
 * JSTG programs — 3- and 4-ref shapes, 1-word+2-ref and 2-word+2-ref shapes
 * use {@code pushCompiledLazyWideWithPop} with zero {@code new
 * ghcjvm/rts/Pap} in bytecode, 2-ref shapes keep the narrow push (regression
 * pin), and 5-ref / 3-word shapes fall back cleanly to {@code
 * pushCompiledWithPop}; (2) end-to-end {@link Linker} + {@link Dispatcher}
 * runs (fast and checking fibers): bracket-like MVar cleanup with a 3-ref
 * handler, handler-raises-new through a word capture, mask-inside-io cold
 * materialization with word lanes; (3) direct RTS legs: inline return pop,
 * inline sync-raise commit (above 0 and post-fast above -1) plus decline
 * parity (checking, retry, overflow, async, frames-above), cold dispatcher
 * {@code unwind} materialization on USER and STACK_OVERFLOW (proving word
 * lanes reach the handler entry in order), STM_RETRY bypass with packed mask
 * restore, the bounced-{@code RETURN} {@code popFromReturnPoint} pop over
 * both narrow and wide frames, fail-closed wide pushes, and {@link
 * StackClone} agreement across 250+ mixed narrow/wide frames.
 */
public final class Wave29AWCatchLazy4AndBracketCheck {
  private Wave29AWCatchLazy4AndBracketCheck() {}

  private static int passed;
  private static final List<String> FAILURES = new ArrayList<>();
  private static final String UNIT = "u";
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> UNLIFTED = List.of(Rep.UNLIFTED);
  private static final List<Rep> INT = List.of(Rep.INT);

  private static final long FUEL = 1_000_000L;
  private static final int LIMIT = 1 << 20;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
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

  private static Ident lid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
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

  private static Ident tyconId(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", unit);
    return new Ident(Json.render(m), "constructor", unit, module, "t", name, null, -1);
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

  /**
   * Nested single-bind non-recursive lets (JSTG V6.5 admits exactly one bind
   * per non-recursive let).
   */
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

  private static AltType multi1() {
    return new AltType("multi", 1, null, null);
  }

  private static AltType multi0() {
    return new AltType("multi", 0, null, null);
  }

  private static AltType algBox(String mod) {
    return new AltType("alg", 0, boxTy(mod), null);
  }

  private static AltType primInt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  /**
   * {@code catch#} over a normally-returning action with a local handler
   * capturing {@code n} LIFTED entry variables. The handler is dead on this
   * path; 3- and 4-capture shapes must still elide the heap {@code Pap} via
   * the wide frame, while 5 captures fall back to the materialized push.
   */
  private static Bind buildW(String mod, String name, int n, int base) {
    List<Binder> formals = new ArrayList<>();
    List<Ident> caps = new ArrayList<>();
    for (int i = 0; i < n; i++) {
      Ident c = lid(name + "_c" + i, base + i);
      caps.add(c);
      formals.add(localBinder(c, LIFTED));
    }
    Ident s = lid(name + "_s", base + 90);
    formals.add(voidBinder(s));
    Ident actB = lid(name + "_act", base + 91);
    Ident sa = lid(name + "_sa", base + 92);
    Ident hndB = lid(name + "_hnd", base + 93);
    Ident he = lid(name + "_e", base + 94);
    Ident hs = lid(name + "_sh", base + 95);
    Bind act = new Bind(localBinder(actB, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(voidBinder(sa)),
            new ConE(boxCon(mod), List.of(new LitArg(intLit("7"))), List.of()), LIFTED, false));
    // Handler result folds every capture (exact free list, no dead env slots).
    Expr hBody = new App(caps.get(0), List.of());
    for (int i = n - 1; i >= 1; i--) {
      Ident scr = lid(name + "_scr" + i, base + 60 + i);
      Ident fld = lid(name + "_fld" + i, base + 70 + i);
      hBody = new CaseE(new App(caps.get(i), List.of()), localBinder(scr, LIFTED),
          algBox(mod),
          List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(fld, INT)), hBody)));
    }
    Bind hnd = new Bind(localBinder(hndB, LIFTED),
        new Closure("reentrant", "none", new ArrayList<>(caps),
            List.of(localBinder(he, LIFTED), voidBinder(hs)), hBody, LIFTED, false));
    Expr body = lets(List.of(act, hnd),
        new OpE(primop("catch#"),
            List.of(new VarArg(actB), new VarArg(hndB), new VarArg(s)), LIFTED, null));
    return fun(mod, gid(UNIT, mod, name), formals, LIFTED, body);
  }

  /**
   * Mixed-shape handler: one {@code Int#} word plus two references. The body
   * unboxes both boxes and answers {@code Box(n +# m +# w)} so every capture
   * is live.
   */
  private static Bind buildMixed(String mod, String name, int base) {
    Ident w = lid(name + "_w", base);
    Ident c0 = lid(name + "_c0", base + 1);
    Ident c1 = lid(name + "_c1", base + 2);
    Ident s = lid(name + "_s", base + 90);
    Ident actB = lid(name + "_act", base + 91);
    Ident sa = lid(name + "_sa", base + 92);
    Ident hndB = lid(name + "_hnd", base + 93);
    Ident he = lid(name + "_e", base + 94);
    Ident hs = lid(name + "_sh", base + 95);
    Ident scr0 = lid(name + "_scr0", base + 96);
    Ident scr1 = lid(name + "_scr1", base + 97);
    Ident n = lid(name + "_n", base + 98);
    Ident m = lid(name + "_m", base + 99);
    Ident t1 = lid(name + "_t1", base + 100);
    Ident t2 = lid(name + "_t2", base + 101);
    Bind act = new Bind(localBinder(actB, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(voidBinder(sa)),
            new ConE(boxCon(mod), List.of(new LitArg(intLit("7"))), List.of()), LIFTED, false));
    Expr sum = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(t1), new VarArg(w)), INT, null),
        localBinder(t2, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(boxCon(mod), List.of(new VarArg(t2)), List.of()))));
    sum = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(n), new VarArg(m)), INT, null),
        localBinder(t1, INT), primInt(), List.of(new Alt("default", null, null, List.of(), sum)));
    Expr hBody = new CaseE(new App(c0, List.of()), localBinder(scr0, LIFTED), algBox(mod),
        List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(n, INT)),
            new CaseE(new App(c1, List.of()), localBinder(scr1, LIFTED), algBox(mod),
                List.of(new Alt("data", boxCon(mod), null,
                    List.of(localBinder(m, INT)), sum))))));
    Bind hnd = new Bind(localBinder(hndB, LIFTED),
        new Closure("reentrant", "none", List.of(w, c0, c1),
            List.of(localBinder(he, LIFTED), voidBinder(hs)), hBody, LIFTED, false));
    Expr body = lets(List.of(act, hnd),
        new OpE(primop("catch#"),
            List.of(new VarArg(actB), new VarArg(hndB), new VarArg(s)), LIFTED, null));
    return fun(mod, gid(UNIT, mod, name),
        List.of(localBinder(w, INT), localBinder(c0, LIFTED), localBinder(c1, LIFTED),
            voidBinder(s)),
        LIFTED, body);
  }

  /**
   * Max-envelope mixed handler: two {@code Int#} words plus two references.
   * The body answers {@code Box(n +# m +# w0 +# w1)}.
   */
  private static Bind buildMixed2(String mod, String name, int base) {
    Ident w0 = lid(name + "_w0", base);
    Ident w1 = lid(name + "_w1", base + 1);
    Ident c0 = lid(name + "_c0", base + 2);
    Ident c1 = lid(name + "_c1", base + 3);
    Ident s = lid(name + "_s", base + 90);
    Ident actB = lid(name + "_act", base + 91);
    Ident sa = lid(name + "_sa", base + 92);
    Ident hndB = lid(name + "_hnd", base + 93);
    Ident he = lid(name + "_e", base + 94);
    Ident hs = lid(name + "_sh", base + 95);
    Ident scr0 = lid(name + "_scr0", base + 96);
    Ident scr1 = lid(name + "_scr1", base + 97);
    Ident n = lid(name + "_n", base + 98);
    Ident m = lid(name + "_m", base + 99);
    Ident t1 = lid(name + "_t1", base + 100);
    Ident t2 = lid(name + "_t2", base + 101);
    Ident t3 = lid(name + "_t3", base + 102);
    Bind act = new Bind(localBinder(actB, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(voidBinder(sa)),
            new ConE(boxCon(mod), List.of(new LitArg(intLit("7"))), List.of()), LIFTED, false));
    Expr sum = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(t2), new VarArg(w1)), INT, null),
        localBinder(t3, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(boxCon(mod), List.of(new VarArg(t3)), List.of()))));
    sum = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(t1), new VarArg(w0)), INT, null),
        localBinder(t2, INT), primInt(), List.of(new Alt("default", null, null, List.of(), sum)));
    sum = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(n), new VarArg(m)), INT, null),
        localBinder(t1, INT), primInt(), List.of(new Alt("default", null, null, List.of(), sum)));
    Expr hBody = new CaseE(new App(c0, List.of()), localBinder(scr0, LIFTED), algBox(mod),
        List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(n, INT)),
            new CaseE(new App(c1, List.of()), localBinder(scr1, LIFTED), algBox(mod),
                List.of(new Alt("data", boxCon(mod), null,
                    List.of(localBinder(m, INT)), sum))))));
    Bind hnd = new Bind(localBinder(hndB, LIFTED),
        new Closure("reentrant", "none", List.of(w0, w1, c0, c1),
            List.of(localBinder(he, LIFTED), voidBinder(hs)), hBody, LIFTED, false));
    Expr body = lets(List.of(act, hnd),
        new OpE(primop("catch#"),
            List.of(new VarArg(actB), new VarArg(hndB), new VarArg(s)), LIFTED, null));
    return fun(mod, gid(UNIT, mod, name),
        List.of(localBinder(w0, INT), localBinder(w1, INT), localBinder(c0, LIFTED),
            localBinder(c1, LIFTED), voidBinder(s)),
        LIFTED, body);
  }

  /**
   * 3-word fallback shape: three {@code Int#} captures exceed the 2-word
   * budget and must keep the materialized push.
   */
  private static Bind buildWord3(String mod, String name, int base) {
    Ident w0 = lid(name + "_w0", base);
    Ident w1 = lid(name + "_w1", base + 1);
    Ident w2 = lid(name + "_w2", base + 2);
    Ident s = lid(name + "_s", base + 90);
    Ident actB = lid(name + "_act", base + 91);
    Ident sa = lid(name + "_sa", base + 92);
    Ident hndB = lid(name + "_hnd", base + 93);
    Ident he = lid(name + "_e", base + 94);
    Ident hs = lid(name + "_sh", base + 95);
    Ident t1 = lid(name + "_t1", base + 100);
    Ident t2 = lid(name + "_t2", base + 101);
    Bind act = new Bind(localBinder(actB, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(voidBinder(sa)),
            new ConE(boxCon(mod), List.of(new LitArg(intLit("7"))), List.of()), LIFTED, false));
    Expr hBody = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(w0), new VarArg(w1)), INT, null),
        localBinder(t1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(primop("+#"), List.of(new VarArg(t1), new VarArg(w2)), INT, null),
                localBinder(t2, INT), primInt(),
                List.of(new Alt("default", null, null, List.of(),
                    new ConE(boxCon(mod), List.of(new VarArg(t2)), List.of())))))));
    Bind hnd = new Bind(localBinder(hndB, LIFTED),
        new Closure("reentrant", "none", List.of(w0, w1, w2),
            List.of(localBinder(he, LIFTED), voidBinder(hs)), hBody, LIFTED, false));
    Expr body = lets(List.of(act, hnd),
        new OpE(primop("catch#"),
            List.of(new VarArg(actB), new VarArg(hndB), new VarArg(s)), LIFTED, null));
    return fun(mod, gid(UNIT, mod, name),
        List.of(localBinder(w0, INT), localBinder(w1, INT), localBinder(w2, INT), voidBinder(s)),
        LIFTED, body);
  }

  // ------------------------------------------------------- compile + inspect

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
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
    Path dir = Files.createTempDirectory("w29aw-" + tag);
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
      check("w29aw[" + tag + "]: Loader.check passes", true, "");
    } catch (Loader.Rejected r) {
      check("w29aw[" + tag + "]: Loader.check passes", false, String.valueOf(r));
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

  /** Heap {@code Pap} materializations in generated bytecode (any Pap shape). */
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

  // ------------------------------------------------------- emission + execution

  private static final Map<String, Linker> LINKERS = new LinkedHashMap<>();

  private static Prog emit(String tag, String mod, List<Bind> binds, boolean expectWide,
      boolean expectNarrow, boolean expectLegacy, boolean expectZeroPap) {
    try {
      Prog p = compile(tag, mod, binds);
      byte[] b = p.classBytes();
      int widePush = countInvokes(b, "ghcjvm/rts/CatchFrame", "pushCompiledLazyWideWithPop");
      int narrowPush = countInvokes(b, "ghcjvm/rts/CatchFrame", "pushCompiledLazy2WithPop");
      int legPush = countInvokes(b, "ghcjvm/rts/CatchFrame", "pushCompiledWithPop");
      int widePop = countInvokes(b, "ghcjvm/rts/CatchFrame", "popCompiledLazyWideInline");
      int wideUnwind =
          countInvokes(b, "ghcjvm/rts/CatchFrame", "tryUnwindSyncRaiseLazyWideInline");
      int papNews = countNewPap(b);
      check("w29aw[" + tag + "]: wide push " + (expectWide ? "present" : "absent"),
          expectWide ? widePush >= 1 : widePush == 0, "widePush=" + widePush);
      check("w29aw[" + tag + "]: narrow push " + (expectNarrow ? "present" : "absent"),
          expectNarrow ? narrowPush >= 1 : narrowPush == 0, "narrowPush=" + narrowPush);
      check("w29aw[" + tag + "]: legacy push " + (expectLegacy ? "present" : "absent"),
          expectLegacy ? legPush >= 1 : legPush == 0, "legacyPush=" + legPush);
      if (expectZeroPap) {
        check("w29aw[" + tag + "]: zero heap Pap news", papNews == 0, "papNews=" + papNews);
      }
      if (expectWide) {
        check("w29aw[" + tag + "]: wide inline pop", widePop >= 1, "widePop=" + widePop);
        check("w29aw[" + tag + "]: wide sync unwind", wideUnwind >= 1,
            "wideUnwind=" + wideUnwind);
      }
      LINKERS.put(mod, new Linker(p.files()));
      return p;
    } catch (Throwable t) {
      check("w29aw[" + tag + "]: emission", false, String.valueOf(t));
      return null;
    }
  }

  private static int pump(Fiber f) {
    int st = Dispatcher.run(f);
    while (st == Abi.YIELD) {
      st = Dispatcher.run(f);
    }
    return st;
  }

  private static Object runBoxed(Prog prog, String name, int arity, List<String> lanes,
      Consumer<Fiber> setup, boolean checking) {
    try {
      Info entry = LINKERS.get(prog.mod()).link(prog.mod(), name, arity, lanes, List.of("lifted"));
      Fiber f = new Fiber(FUEL, LIMIT, checking);
      f.pushInfo(Stop.frame(0, 1));
      f.next = entry;
      setup.accept(f);
      int st = pump(f);
      check("w29aw: " + name + "/c" + checking + " done",
          st == Abi.DONE && f.faultMessage() == null,
          "st=" + st + " fault=" + f.faultMessage());
      check("w29aw: " + name + "/c" + checking + " mask clean", f.mask == Abi.UNMASKED,
          "mask=" + f.mask);
      check("w29aw: " + name + "/c" + checking + " stack empty",
          f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
          "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
      return f.r[0];
    } catch (Throwable t) {
      check("w29aw: " + name + "/c" + checking + " runs", false, String.valueOf(t));
      return null;
    }
  }

  private static void expectBox(String name, Object got, long want, boolean checking) {
    check("w29aw: " + name + "/c" + checking + " returns Box(" + want + ")",
        got instanceof Con.W1 w && w.w0 == want, "got=" + got);
  }

  private static Con.W1 boxVal(long v) {
    return new Con.W1(Info.constructor("Box", 1, new byte[] {Abi.REP_INT}), v);
  }

  private static Object drainMVar(MVar mv) {
    Fiber probe = new Fiber(10_000, 1 << 16, false);
    mv.tryTake(probe);
    return probe.w[0] == 1L ? probe.r[0] : null;
  }

  // ------------------------------------------------------------- driver legs

  private static Prog pW3;
  private static Prog pW4;
  private static Prog pMixed;
  private static Prog pMixed2;
  private static Prog pNarrow2;
  private static Prog pBracket;
  private static Prog pNewWide;
  private static Prog pMaskWide;
  private static Prog pFallback5;
  private static Prog pFallbackWord3;

  private static void emission() {
    pW3 = emit("w3", "W29AWW3", List.of(buildW("W29AWW3", "w", 3, 100)), true, false, false, true);
    // Pure-4-ref keeps the materialized push (pinned Wave 29AU h4 behavior);
    // 4 references ride wide only alongside a word lane (wMixed2 and RTS legs).
    pW4 = emit("w4", "W29AWW4", List.of(buildW("W29AWW4", "w", 4, 100)), false, false, true, true);
    pMixed = emit("wMixed", "W29AWM", List.of(buildMixed("W29AWM", "w", 100)), true, false, false,
        true);
    pMixed2 = emit("wMixed2", "W29AWM2", List.of(buildMixed2("W29AWM2", "w", 100)), true, false,
        false, true);
    // 2 all-reference captures keep the narrow frame (regression pin).
    pNarrow2 = emit("wNarrow2", "W29AWN2", List.of(buildW("W29AWN2", "w", 2, 100)), false, true,
        false, true);
    pBracket = emit("wBracket", "W29AWB",
        List.of(buildBracketInner("W29AWB", "inner", 400),
            buildBracketOuter("W29AWB", "r", gid(UNIT, "W29AWB", "inner"), 500)),
        true, true, false, true);
    pNewWide = emit("wNewWide", "W29AWN",
        List.of(buildNewWideInner("W29AWN", "inner", 500),
            buildNewWideOuter("W29AWN", "r", gid(UNIT, "W29AWN", "inner"), 600)),
        true, true, false, true);
    pMaskWide = emit("wMaskWide", "W29AWA", List.of(buildMaskWide("W29AWA", "r", 600)), true,
        false, false, false);
    // 5 references exceed the 4-ref budget: clean fallback to the materialized push.
    pFallback5 = emit("wFallback5", "W29AWF5", List.of(buildW("W29AWF5", "w", 5, 100)), false,
        false, true, true);
    // 3 words exceed the 2-word budget: clean fallback to the materialized push.
    pFallbackWord3 = emit("wFallbackWord3", "W29AWFW", List.of(buildWord3("W29AWFW", "w", 100)),
        false, false, true, true);
  }

  private static void execution() {
    for (boolean checking : new boolean[] {false, true}) {
      expectBox("w", runBoxed(pW3, "w", 4, List.of("lifted", "lifted", "lifted"), f -> {
        f.r[0] = boxVal(11);
        f.r[1] = boxVal(22);
        f.r[2] = boxVal(33);
      }, checking), 7, checking);
      expectBox("w", runBoxed(pW4, "w", 5,
          List.of("lifted", "lifted", "lifted", "lifted"), f -> {
            f.r[0] = boxVal(1);
            f.r[1] = boxVal(2);
            f.r[2] = boxVal(3);
            f.r[3] = boxVal(4);
          }, checking), 7, checking);
      expectBox("w", runBoxed(pMixed, "w", 4, List.of("int", "lifted", "lifted"), f -> {
        f.w[0] = 5L;
        f.r[0] = boxVal(11);
        f.r[1] = boxVal(22);
      }, checking), 7, checking);
      expectBox("w", runBoxed(pMixed2, "w", 5, List.of("int", "int", "lifted", "lifted"), f -> {
        f.w[0] = 5L;
        f.w[1] = 6L;
        f.r[0] = boxVal(11);
        f.r[1] = boxVal(22);
      }, checking), 7, checking);
      expectBox("w", runBoxed(pNarrow2, "w", 3, List.of("lifted", "lifted"), f -> {
        f.r[0] = boxVal(11);
        f.r[1] = boxVal(22);
      }, checking), 7, checking);
      expectBox("w", runBoxed(pFallback5, "w", 6,
          List.of("lifted", "lifted", "lifted", "lifted", "lifted"), f -> {
            f.r[0] = boxVal(1);
            f.r[1] = boxVal(2);
            f.r[2] = boxVal(3);
            f.r[3] = boxVal(4);
            f.r[4] = boxVal(5);
          }, checking), 7, checking);
      expectBox("w", runBoxed(pFallbackWord3, "w", 4, List.of("int", "int", "int"), f -> {
        f.w[0] = 1L;
        f.w[1] = 2L;
        f.w[2] = 3L;
      }, checking), 7, checking);
      MVar dirty = new MVar();
      expectBox("r", runBoxed(pBracket, "r", 4, List.of("unlifted", "lifted", "lifted"), f -> {
        f.r[0] = dirty;
        f.r[1] = boxVal(3);
        f.r[2] = boxVal(4);
      }, checking), 78, checking);
      check("w29aw: r/c" + checking + " cleanup wrote back 9",
          drainMVar(dirty) instanceof Con.W1 w9 && w9.w0 == 9L, "cleanup missing");
      expectBox("r", runBoxed(pNewWide, "r", 3, List.of("int", "lifted"), f -> {
        f.w[0] = 1L;
        f.r[0] = boxVal(0);
      }, checking), 202, checking);
      expectBox("r", runBoxed(pMaskWide, "r", 4, List.of("int", "lifted", "lifted"), f -> {
        f.w[0] = 0L;
        f.r[0] = boxVal(3);
        f.r[1] = boxVal(3);
      }, checking), 66, checking);
    }
  }

  /**
   * Bracket-like 3-ref cleanup shape, flat on the spine like the real
   * {@code Base.bracket} expansion: the action raises 77, the handler
   * capturing the {@code MVar} plus two boxes writes back {@code Box(a +#
   * b +# 2)} (9 for the 3/4 probe inputs) then rethrows 77. The catch itself
   * rides the wide frame with zero heap {@code Pap}.
   */
  private static Bind buildBracketInner(String mod, String name, int base) {
    Ident mv = lid(name + "_mv", base);
    Ident a = lid(name + "_a", base + 1);
    Ident b = lid(name + "_b", base + 2);
    Ident s = lid(name + "_s", base + 3);
    Ident raiseB = lid(name + "_raise", base + 4);
    Ident sa = lid(name + "_sa", base + 5);
    Ident excB = lid(name + "_exc", base + 6);
    Ident cleanB = lid(name + "_clean", base + 7);
    Ident he = lid(name + "_e", base + 8);
    Ident hs = lid(name + "_sh", base + 9);
    Ident cb = lid(name + "_cb", base + 10);
    Ident d0 = lid(name + "_d0", base + 11);
    Ident scra = lid(name + "_scra", base + 12);
    Ident scrb = lid(name + "_scrb", base + 13);
    Ident xa = lid(name + "_xa", base + 14);
    Ident xb = lid(name + "_xb", base + 15);
    Ident t1 = lid(name + "_t1", base + 16);
    Ident t2 = lid(name + "_t2", base + 17);
    Bind raiseAct = new Bind(localBinder(raiseB, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(voidBinder(sa)),
            new LetE(false, false,
                List.of(new Bind(localBinder(excB, LIFTED),
                    new ConRhs("dont-care", boxCon(mod), List.of(new LitArg(intLit("77"))),
                        List.of()))),
                new OpE(primop("raiseIO#"),
                    List.of(new VarArg(excB), new VarArg(sa)), LIFTED, null)),
            LIFTED, false));
    Expr rethrow = new OpE(primop("raiseIO#"),
        List.of(new VarArg(he), new VarArg(voidTok())), LIFTED, null);
    Expr writeBack = new CaseE(
        new OpE(primop("putMVar#"),
            List.of(new VarArg(mv), new VarArg(cb), new VarArg(hs)), List.of(), null),
        localBinder(d0, List.of()), multi0(),
        List.of(new Alt("data", unitCon(), null, List.of(), rethrow)));
    Expr sum = new CaseE(
        new OpE(primop("+#"),
            List.of(new VarArg(t1), new LitArg(intLit("2"))), INT, null),
        localBinder(t2, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new LetE(false, false,
                List.of(new Bind(localBinder(cb, LIFTED),
                    new ConRhs("dont-care", boxCon(mod), List.of(new VarArg(t2)),
                        List.of()))),
                writeBack))));
    sum = new CaseE(
        new OpE(primop("+#"),
            List.of(new VarArg(xa), new VarArg(xb)), INT, null),
        localBinder(t1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), sum)));
    Expr hBody = new CaseE(new App(a, List.of()), localBinder(scra, LIFTED), algBox(mod),
        List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(xa, INT)),
            new CaseE(new App(b, List.of()), localBinder(scrb, LIFTED), algBox(mod),
                List.of(new Alt("data", boxCon(mod), null,
                    List.of(localBinder(xb, INT)), sum))))));
    Bind clean = new Bind(localBinder(cleanB, LIFTED),
        new Closure("reentrant", "none", List.of(mv, a, b),
            List.of(localBinder(he, LIFTED), voidBinder(hs)), hBody, LIFTED, false));
    Expr body = lets(List.of(raiseAct, clean),
        new OpE(primop("catch#"),
            List.of(new VarArg(raiseB), new VarArg(cleanB), new VarArg(s)), LIFTED, null));
    return fun(mod, gid(UNIT, mod, name),
        List.of(localBinder(mv, UNLIFTED), localBinder(a, LIFTED), localBinder(b, LIFTED),
            voidBinder(s)),
        LIFTED, body);
  }

  /**
   * Outer observer for the bracket pair: applies the inner function inside
   * its own {@code catch#} with a 0-capture (narrow-eligible) handler that
   * unboxes the rethrown 77 and answers 78 — proving the original payload
   * survived the wide cleanup and the cross-apply unwind.
   */
  private static Bind buildBracketOuter(String mod, String name, Ident inner, int base) {
    Ident mv = lid(name + "_mv", base);
    Ident a = lid(name + "_a", base + 1);
    Ident b = lid(name + "_b", base + 2);
    Ident s = lid(name + "_s", base + 3);
    Ident actB = lid(name + "_act", base + 4);
    Ident sa = lid(name + "_sa", base + 5);
    Ident hB = lid(name + "_h", base + 6);
    Ident he = lid(name + "_e", base + 7);
    Ident hs = lid(name + "_sh", base + 8);
    Ident scr = lid(name + "_scr", base + 9);
    Ident n = lid(name + "_n", base + 10);
    Ident nPlus = lid(name + "_np", base + 11);
    Bind act = new Bind(localBinder(actB, LIFTED),
        new Closure("reentrant", "none", List.of(mv, a, b), List.of(voidBinder(sa)),
            new App(inner,
                List.of(new VarArg(mv), new VarArg(a), new VarArg(b), new VarArg(sa))),
            LIFTED, false));
    Expr hadd = new CaseE(new App(he, List.of()), localBinder(scr, LIFTED), algBox(mod),
        List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(n, INT)),
            new CaseE(
                new OpE(primop("+#"),
                    List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
                localBinder(nPlus, INT), primInt(),
                List.of(new Alt("default", null, null, List.of(),
                    new ConE(boxCon(mod), List.of(new VarArg(nPlus)), List.of())))))));
    Bind h = new Bind(localBinder(hB, LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(he, LIFTED), voidBinder(hs)), hadd, LIFTED, false));
    Expr body = lets(List.of(act, h),
        new OpE(primop("catch#"),
            List.of(new VarArg(actB), new VarArg(hB), new VarArg(s)), LIFTED, null));
    return fun(mod, gid(UNIT, mod, name),
        List.of(localBinder(mv, UNLIFTED), localBinder(a, LIFTED), localBinder(b, LIFTED),
            voidBinder(s)),
        LIFTED, body);
  }

  /**
   * Handler-itself-raising shape with a word capture, flat on the spine: the
   * action raises, the wide handler (one {@code Int#} plus one box) discards
   * it and raises {@code Box(200 +# w +# k)} (201 for the 1/0 probe inputs).
   * Proves the inline sync-raise path delivers word lanes to the {@code
   * $direct} worker.
   */
  private static Bind buildNewWideInner(String mod, String name, int base) {
    Ident w = lid(name + "_w", base);
    Ident c = lid(name + "_c", base + 1);
    Ident s = lid(name + "_s", base + 2);
    Ident raiseB = lid(name + "_raise", base + 3);
    Ident sa = lid(name + "_sa", base + 4);
    Ident excB = lid(name + "_exc", base + 5);
    Ident newB = lid(name + "_new", base + 6);
    Ident he = lid(name + "_e", base + 7);
    Ident hs = lid(name + "_sh", base + 8);
    Ident ne = lid(name + "_ne", base + 9);
    Ident scr = lid(name + "_scr", base + 10);
    Ident k = lid(name + "_k", base + 11);
    Ident t1 = lid(name + "_t1", base + 12);
    Ident t2 = lid(name + "_t2", base + 13);
    Bind raiseAct = new Bind(localBinder(raiseB, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(voidBinder(sa)),
            new LetE(false, false,
                List.of(new Bind(localBinder(excB, LIFTED),
                    new ConRhs("dont-care", boxCon(mod), List.of(new LitArg(intLit("77"))),
                        List.of()))),
                new OpE(primop("raiseIO#"),
                    List.of(new VarArg(excB), new VarArg(sa)), LIFTED, null)),
            LIFTED, false));
    Expr newPayload = new CaseE(
        new OpE(primop("+#"),
            List.of(new LitArg(intLit("200")), new VarArg(t1)), INT, null),
        localBinder(t2, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new LetE(false, false,
                List.of(new Bind(localBinder(ne, LIFTED),
                    new ConRhs("dont-care", boxCon(mod), List.of(new VarArg(t2)),
                        List.of()))),
                new OpE(primop("raiseIO#"),
                    List.of(new VarArg(ne), new VarArg(hs)), LIFTED, null)))));
    newPayload = new CaseE(
        new OpE(primop("+#"),
            List.of(new VarArg(w), new VarArg(k)), INT, null),
        localBinder(t1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), newPayload)));
    Expr newBody = new CaseE(new App(c, List.of()), localBinder(scr, LIFTED), algBox(mod),
        List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(k, INT)), newPayload)));
    Bind newH = new Bind(localBinder(newB, LIFTED),
        new Closure("reentrant", "none", List.of(w, c),
            List.of(localBinder(he, LIFTED), voidBinder(hs)), newBody, LIFTED, false));
    Expr body = lets(List.of(raiseAct, newH),
        new OpE(primop("catch#"),
            List.of(new VarArg(raiseB), new VarArg(newB), new VarArg(s)), LIFTED, null));
    return fun(mod, gid(UNIT, mod, name),
        List.of(localBinder(w, INT), localBinder(c, LIFTED), voidBinder(s)), LIFTED, body);
  }

  /**
   * Outer observer for the handler-raises-new pair: applies the inner
   * function inside its own {@code catch#} with a 0-capture
   * (narrow-eligible) handler that answers the 201 payload plus one (202).
   */
  private static Bind buildNewWideOuter(String mod, String name, Ident inner, int base) {
    Ident w = lid(name + "_w", base);
    Ident c = lid(name + "_c", base + 1);
    Ident s = lid(name + "_s", base + 2);
    Ident actB = lid(name + "_act", base + 3);
    Ident sa = lid(name + "_sa", base + 4);
    Ident hB = lid(name + "_h", base + 5);
    Ident he = lid(name + "_e", base + 6);
    Ident hs = lid(name + "_sh", base + 7);
    Ident scr = lid(name + "_scr", base + 8);
    Ident n = lid(name + "_n", base + 9);
    Ident nPlus = lid(name + "_np", base + 10);
    Bind act = new Bind(localBinder(actB, LIFTED),
        new Closure("reentrant", "none", List.of(w, c), List.of(voidBinder(sa)),
            new App(inner, List.of(new VarArg(w), new VarArg(c), new VarArg(sa))),
            LIFTED, false));
    Expr hadd = new CaseE(new App(he, List.of()), localBinder(scr, LIFTED), algBox(mod),
        List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(n, INT)),
            new CaseE(
                new OpE(primop("+#"),
                    List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
                localBinder(nPlus, INT), primInt(),
                List.of(new Alt("default", null, null, List.of(),
                    new ConE(boxCon(mod), List.of(new VarArg(nPlus)), List.of())))))));
    Bind h = new Bind(localBinder(hB, LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(he, LIFTED), voidBinder(hs)), hadd, LIFTED, false));
    Expr body = lets(List.of(act, h),
        new OpE(primop("catch#"),
            List.of(new VarArg(actB), new VarArg(hB), new VarArg(s)), LIFTED, null));
    return fun(mod, gid(UNIT, mod, name),
        List.of(localBinder(w, INT), localBinder(c, LIFTED), voidBinder(s)), LIFTED, body);
  }

  /**
   * Mask-inside-io shape with a wide handler: the guarded action masks
   * (pushing a {@code MaskFrame} above the wide catch) and then raises, so
   * the inline sync-raise path declines and the cold dispatcher path
   * materializes the {@code (Int#, ref, ref)} handler. The handler observes
   * 77 and answers {@code Box(60 +# n +# m +# w)} (66 for the 3/3/0 probe
   * inputs).
   */
  private static Bind buildMaskWide(String mod, String name, int base) {
    Ident w = lid(name + "_w", base);
    Ident c0 = lid(name + "_c0", base + 1);
    Ident c1 = lid(name + "_c1", base + 2);
    Ident s = lid(name + "_s", base + 3);
    Ident raiseB = lid(name + "_raise", base + 4);
    Ident sa = lid(name + "_sa", base + 5);
    Ident excB = lid(name + "_exc", base + 6);
    Ident innerB = lid(name + "_inner", base + 7);
    Ident si = lid(name + "_si", base + 8);
    Ident hB = lid(name + "_h", base + 9);
    Ident he = lid(name + "_e", base + 10);
    Ident hs = lid(name + "_sh", base + 11);
    Ident scr = lid(name + "_scr", base + 12);
    Ident scr1 = lid(name + "_scr1", base + 13);
    Ident n = lid(name + "_n", base + 14);
    Ident m = lid(name + "_m", base + 15);
    Ident t1 = lid(name + "_t1", base + 16);
    Ident t2 = lid(name + "_t2", base + 17);
    Ident t3 = lid(name + "_t3", base + 18);
    Bind raiseAct = new Bind(localBinder(raiseB, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(voidBinder(sa)),
            new LetE(false, false,
                List.of(new Bind(localBinder(excB, LIFTED),
                    new ConRhs("dont-care", boxCon(mod), List.of(new LitArg(intLit("77"))),
                        List.of()))),
                new OpE(primop("raiseIO#"),
                    List.of(new VarArg(excB), new VarArg(sa)), LIFTED, null)),
            LIFTED, false));
    Bind inner = new Bind(localBinder(innerB, LIFTED),
        new Closure("reentrant", "none", List.of(raiseB), List.of(voidBinder(si)),
            new OpE(primop("maskAsyncExceptions#"),
                List.of(new VarArg(raiseB), new VarArg(si)), LIFTED, null),
            LIFTED, false));
    Expr answer = new CaseE(
        new OpE(primop("+#"),
            List.of(new VarArg(t2), new VarArg(w)), INT, null),
        localBinder(t3, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(boxCon(mod), List.of(new VarArg(t3)), List.of()))));
    answer = new CaseE(
        new OpE(primop("+#"),
            List.of(new LitArg(intLit("60")), new VarArg(t1)), INT, null),
        localBinder(t2, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), answer)));
    answer = new CaseE(
        new OpE(primop("+#"),
            List.of(new VarArg(n), new VarArg(m)), INT, null),
        localBinder(t1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), answer)));
    Expr hBody = new CaseE(new App(c0, List.of()), localBinder(scr, LIFTED), algBox(mod),
        List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(n, INT)),
            new CaseE(new App(c1, List.of()), localBinder(scr1, LIFTED), algBox(mod),
                List.of(new Alt("data", boxCon(mod), null,
                    List.of(localBinder(m, INT)), answer))))));
    // The handler ignores the caught exception payload itself (like the AU
    // mask leg it answers from its captures); the exception argument use is
    // implied by the [REF, VOID] shape, not by a free occurrence.
    Bind h = new Bind(localBinder(hB, LIFTED),
        new Closure("reentrant", "none", List.of(w, c0, c1),
            List.of(localBinder(he, LIFTED), voidBinder(hs)), hBody, LIFTED, false));
    Expr body = lets(List.of(raiseAct, inner, h),
        new OpE(primop("catch#"),
            List.of(new VarArg(innerB), new VarArg(hB), new VarArg(s)), LIFTED, null));
    return fun(mod, gid(UNIT, mod, name),
        List.of(localBinder(w, INT), localBinder(c0, LIFTED), localBinder(c1, LIFTED),
            voidBinder(s)),
        LIFTED, body);
  }

  // ------------------------------------------------------------ RTS wide legs

  private interface ThrowingRunnable {
    void run() throws Exception;
  }

  private static void withProp(String key, String value, ThrowingRunnable body) throws Exception {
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

  /** Default-unwind probe frame (identity and default unwind only). */
  private static final class NopCode extends ghcjvm.rts.Code {
    final Info entry;

    NopCode(String name) {
      this.entry = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static Info popCatchInfo(String name) {
    return Info.block(new NopCode(name + "-probe"), 0, Abi.RETURN_POINT, name, 0, 1, 0, 0);
  }

  private static int pack(int mask, int refs, int words, int laneMask) {
    return (mask & 0xFF) | (refs << 8) | (words << 16) | (laneMask << 24);
  }

  /**
   * Probe handler entry: records the delivered word lanes, reference lanes,
   * and the exception (captures in free-relative order, exception last),
   * answers Box(4242), and ends the fiber. Proves the cold-path
   * materialized {@code Pap} delivers every capture plus the exception to
   * the handler entry exactly like a phase-1 {@code Pap}.
   */
  private static final class ProbeHandler extends ghcjvm.rts.Code {
    final Info entry;
    final int words;
    final int refs;
    final long[] seenW = new long[2];
    final Object[] seenR = new Object[5];
    boolean ran;

    ProbeHandler(int words, int refs) {
      this.words = words;
      this.refs = refs;
      this.entry = Info.block(this, 0, Abi.FUNCTION, "w29aw-probe", words, refs + 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      ran = true;
      for (int i = 0; i < words; i++) {
        seenW[i] = f.w[i];
      }
      for (int i = 0; i < refs + 1; i++) {
        seenR[i] = f.r[i];
      }
      f.r[0] = boxVal(4242);
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static Fiber freshFiber(boolean checking) {
    return new Fiber(FUEL, LIMIT, checking);
  }

  /** (refs, words, free-order lane mask) shapes exercised on every RTS leg. */
  private static final int[][] SHAPES = {
    {3, 0, 0b111}, {4, 0, 0b1111}, {0, 1, 0b0}, {1, 1, 0b01}, {2, 1, 0b011},
    {1, 2, 0b100}, {2, 2, 0b1100}, {4, 2, 0b110011}, {0, 2, 0b0}, {3, 1, 0b00111},
  };

  private static String shapeTag(int refs, int words, int mask) {
    return "r" + refs + "w" + words + "-" + Integer.toBinaryString(mask);
  }

  /**
   * Pushes one wide frame (plus its {@code popCatch}) with explicit counts.
   * Reference captures are fresh objects, word captures are distinct
   * small longs; both are returned for identity assertions. Lanes beyond the
   * counts are padded exactly like codegen (null refs, zero words).
   */
  private static final class Pushed {
    ProbeHandler probe;
    Object[] caps;
    long[] words;
    Info popCatch;
    int depth;
  }

  private static Pushed pushWide(Fiber f, int refs, int words, int mask, int savedMask,
      String tag) {
    ProbeHandler probe = new ProbeHandler(words, refs);
    Object[] caps = new Object[4];
    for (int i = 0; i < refs; i++) {
      caps[i] = new Object();
    }
    long[] wordVals = new long[2];
    for (int i = 0; i < words; i++) {
      wordVals[i] = 101L + i;
    }
    Info popCatch = popCatchInfo("w29aw-" + tag);
    if (!CatchFrame.pushCompiledLazyWideWithPop(f, probe.entry, caps[0], caps[1], caps[2],
        caps[3], wordVals[0], wordVals[1], pack(savedMask, refs, words, mask), popCatch)) {
      throw new IllegalStateException("push " + tag + ": " + f.faultMessage());
    }
    Pushed p = new Pushed();
    p.probe = probe;
    p.caps = caps;
    p.words = wordVals;
    p.popCatch = popCatch;
    p.depth = f.stackDepthRefs();
    return p;
  }

  /** Inline return pop over every wide shape. */
  private static void wideReturnInline() {
    for (int[] shape : SHAPES) {
      int refs = shape[0];
      int words = shape[1];
      int mask = shape[2];
      String tag = shapeTag(refs, words, mask);
      try {
        Fiber f = freshFiber(false);
        Pushed p = pushWide(f, refs, words, mask, Abi.UNMASKED, "ret-" + tag);
        check("w29aw: wide frame is wide " + tag,
            f.topInfo() == p.popCatch
                && CatchFrame.isFrame(CatchFrame.compiledLazyWideFrame())
                && f.stackDepthRefs() == p.depth && f.stackDepthWords() == 3,
            "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
        boolean ok = CatchFrame.popCompiledLazyWideInline(f, p.popCatch, p.depth);
        check("w29aw: return pop " + tag,
            ok && f.stackDepthRefs() == 0 && f.stackDepthWords() == 0
                && f.mask == Abi.UNMASKED,
            "ok=" + ok + " refs=" + f.stackDepthRefs());
        // A wrong depth declines with zero mutation.
        Pushed q = pushWide(f, refs, words, mask, Abi.UNMASKED, "ret2-" + tag);
        boolean declined =
            !CatchFrame.popCompiledLazyWideInline(f, q.popCatch, q.depth + 99);
        check("w29aw: return pop mismatch " + tag,
            declined && f.stackDepthRefs() == q.depth && f.topInfo() == q.popCatch,
            "declined=" + declined);
      } catch (Throwable t) {
        check("w29aw: return inline " + tag, false, String.valueOf(t));
      }
    }
  }

  /** Inline sync-raise commit over every wide shape (above == 0). */
  private static void wideRaiseAboveZero() {
    for (int[] shape : SHAPES) {
      int refs = shape[0];
      int words = shape[1];
      int mask = shape[2];
      String tag = shapeTag(refs, words, mask);
      try {
        Fiber f = freshFiber(false);
        Pushed p = pushWide(f, refs, words, mask, Abi.UNMASKED, "r0-" + tag);
        f.raised = new HsException(HsException.USER, boxVal(70));
        int sd = CatchFrame.tryUnwindSyncRaiseLazyWideInline(f, p.popCatch, p.depth);
        boolean committed = sd != Integer.MIN_VALUE;
        boolean finished = false;
        if (committed) {
          finished = MaskFrame.finishInline(f, sd, null);
        }
        check("w29aw: sync raise " + tag,
            committed && finished && f.raised == null
                && f.r[0] instanceof Con.W1 w && w.w0 == 70
                && f.stackDepthRefs() == 0 && f.stackDepthWords() == 0
                && f.mask == Abi.UNMASKED,
            "sd=" + sd + " finished=" + finished + " r0=" + f.r[0]);
      } catch (Throwable t) {
        check("w29aw: sync raise " + tag, false, String.valueOf(t));
      }
    }
  }

  /**
   * Post-{@code unwindRangeFast} commit over a 4-ref and a mixed shape: the
   * range pre-pass already stripped everything above the wide frame
   * (including {@code popCatch}); the {@code above == -1} leg pops the wide
   * frame and delivers the exception.
   */
  private static void widePostFast() {
    int[][] legs = {{4, 0, 0b1111}, {2, 2, 0b1100}, {4, 2, 0b110011}};
    for (int[] shape : legs) {
      int refs = shape[0];
      int words = shape[1];
      int mask = shape[2];
      String tag = shapeTag(refs, words, mask);
      try {
        Fiber f = freshFiber(false);
        Pushed p = pushWide(f, refs, words, mask, Abi.UNMASKED, "postfast-" + tag);
        f.popR(); // simulated pre-pass strip of popCatch; the wide frame is on top.
        f.raised = new HsException(HsException.USER, boxVal(5));
        int sd = CatchFrame.tryUnwindSyncRaiseLazyWideInline(f, p.popCatch, p.depth);
        boolean finished = sd != Integer.MIN_VALUE && MaskFrame.finishInline(f, sd, null);
        check("w29aw: post-fast commit " + tag,
            finished && f.raised == null && f.r[0] instanceof Con.W1 w && w.w0 == 5
                && f.stackDepthRefs() == 0 && f.stackDepthWords() == 0
                && f.mask == Abi.UNMASKED,
            "sd=" + sd + " r0=" + f.r[0]);
      } catch (Throwable t) {
        check("w29aw: post-fast commit " + tag, false, String.valueOf(t));
      }
    }
  }

  /** Fail-closed parity: every disallowed shape declines with zero mutation. */
  private static void wideRaiseDeclines() {
    // Checking fibers never take the inline path.
    try {
      Fiber f = freshFiber(true);
      Pushed p = pushWide(f, 3, 1, 0b0111, Abi.UNMASKED, "decline-checking");
      f.raised = new HsException(HsException.USER, boxVal(1));
      int sd = CatchFrame.tryUnwindSyncRaiseLazyWideInline(f, p.popCatch, p.depth);
      check("w29aw: checking declines",
          sd == Integer.MIN_VALUE && f.stackDepthRefs() == p.depth && f.raised != null,
          "sd=" + sd);
    } catch (Throwable t) {
      check("w29aw: checking decline", false, String.valueOf(t));
    }
    // Disallowed raise tags decline untouched (the push stores the saved
    // mask in the frame word; the live fiber mask is unchanged).
    for (String tag : new String[] {HsException.STM_RETRY, HsException.STACK_OVERFLOW}) {
      try {
        Fiber f = freshFiber(false);
        Pushed p = pushWide(f, 4, 0, 0b1111, Abi.UNMASKED, "decline-" + tag);
        int refs = f.stackDepthRefs();
        int words = f.stackDepthWords();
        f.raised = new HsException(tag, tag.equals(HsException.USER) ? boxVal(1) : null);
        int sd = CatchFrame.tryUnwindSyncRaiseLazyWideInline(f, p.popCatch, refs);
        check("w29aw: " + tag + " declines",
            sd == Integer.MIN_VALUE && f.stackDepthRefs() == refs
                && f.stackDepthWords() == words && f.raised != null
                && f.mask == Abi.UNMASKED,
            "sd=" + sd);
      } catch (Throwable t) {
        check("w29aw: " + tag + " decline", false, String.valueOf(t));
      }
    }
    // W29AY (P2): <=64 MaskFrame/ThunkUpdate/default-unwind refs above the
    // wide catch now unwind inline via ScanSlow; >64 refs still decline
    // fail-closed so the dispatcher unwinds them.
    try {
      Fiber f = freshFiber(false);
      Pushed p = pushWide(f, 2, 2, 0b1100, Abi.UNMASKED, "scanslow-above1");
      if (!MaskFrame.push(f, Abi.UNMASKED)) {
        throw new IllegalStateException("mask push: " + f.faultMessage());
      }
      f.raised = new HsException(HsException.USER, boxVal(2));
      int sd = CatchFrame.tryUnwindSyncRaiseLazyWideInline(f, p.popCatch, p.depth);
      check("w29aw: 1-mask above unwinds inline (P2 ScanSlow)",
          sd != Integer.MIN_VALUE && f.raised == null, "sd=" + sd);
    } catch (Throwable t) {
      check("w29aw: 1-mask above unwinds inline (P2 ScanSlow)", false, String.valueOf(t));
    }
    try {
      Fiber f = freshFiber(false);
      Pushed p = pushWide(f, 2, 2, 0b1100, Abi.UNMASKED, "decline-above65");
      for (int i = 0; i < 65; i++) {
        if (!MaskFrame.push(f, Abi.UNMASKED)) {
          throw new IllegalStateException("mask push " + i + ": " + f.faultMessage());
        }
      }
      f.raised = new HsException(HsException.USER, boxVal(2));
      int sd = CatchFrame.tryUnwindSyncRaiseLazyWideInline(f, p.popCatch, p.depth);
      check("w29aw: >64 above-frames decline", sd == Integer.MIN_VALUE && f.raised != null,
          "sd=" + sd);
    } catch (Throwable t) {
      check("w29aw: >64 above-frames decline", false, String.valueOf(t));
    }
  }

  /** Out-of-envelope pushes fail closed with zero mutation. */
  private static void widePushRejects() {
    // 5 references do not fit the 4-ref budget.
    try {
      Fiber f = freshFiber(false);
      ProbeHandler probe = new ProbeHandler(0, 4);
      Info popCatch = popCatchInfo("w29aw-reject-refs");
      int refsBefore = f.stackDepthRefs();
      int wordsBefore = f.stackDepthWords();
      boolean ok = CatchFrame.pushCompiledLazyWideWithPop(f, probe.entry, new Object(),
          new Object(), new Object(), new Object(), 0L, 0L, pack(0, 5, 0, 0b11111), popCatch);
      check("w29aw: 5-ref push rejected",
          !ok && f.stackDepthRefs() == refsBefore && f.stackDepthWords() == wordsBefore,
          "ok=" + ok);
    } catch (Throwable t) {
      check("w29aw: 5-ref push reject", false, String.valueOf(t));
    }
    // 3 words do not fit the 2-word budget.
    try {
      Fiber f = freshFiber(false);
      ProbeHandler probe = new ProbeHandler(2, 0);
      Info popCatch = popCatchInfo("w29aw-reject-words");
      int refsBefore = f.stackDepthRefs();
      int wordsBefore = f.stackDepthWords();
      boolean ok = CatchFrame.pushCompiledLazyWideWithPop(f, probe.entry, null, null, null,
          null, 1L, 2L, pack(0, 0, 3, 0b0), popCatch);
      check("w29aw: 3-word push rejected",
          !ok && f.stackDepthRefs() == refsBefore && f.stackDepthWords() == wordsBefore,
          "ok=" + ok);
    } catch (Throwable t) {
      check("w29aw: 3-word push reject", false, String.valueOf(t));
    }
    // A null handler entry never pushes.
    try {
      Fiber f = freshFiber(false);
      Info popCatch = popCatchInfo("w29aw-reject-entry");
      int refsBefore = f.stackDepthRefs();
      int wordsBefore = f.stackDepthWords();
      boolean ok = CatchFrame.pushCompiledLazyWideWithPop(f, null, null, null, null, null,
          0L, 0L, pack(0, 0, 0, 0), popCatch);
      check("w29aw: null-entry push rejected",
          !ok && f.stackDepthRefs() == refsBefore && f.stackDepthWords() == wordsBefore,
          "ok=" + ok);
    } catch (Throwable t) {
      check("w29aw: null-entry push reject", false, String.valueOf(t));
    }
  }

  /**
   * Drives one wide {@code unwind} plus its installed entries to completion
   * without the dispatcher loop (standalone fibers carry no initial {@code
   * next}): pops the default {@code popCatch} first, runs the wide leg,
   * then drives each installed entry until it stops continuing.
   */
  private static int driveUnwind(Fiber f) {
    f.popR(); // popCatch: the dispatcher loop pops the default frame first.
    int st = f.topInfo().code.unwind(f);
    for (int i = 0; i < 4 && st == Abi.CONTINUE; i++) {
      Info nx = f.next;
      if (nx == null) {
        break;
      }
      st = nx.code.run(nx.label, f);
    }
    return st;
  }

  /**
   * Cold dispatcher unwind over every wide shape: materializes the handler
   * {@code Pap} from the frame and delivers every capture plus the
   * exception. With the FFI grant the direct transfer runs; without it the
   * shared legacy install runs — the probe proves both.
   */
  private static void wideDispatcherUnwind(boolean grantFfi) {
    for (int[] shape : SHAPES) {
      int refs = shape[0];
      int words = shape[1];
      int mask = shape[2];
      String tag = shapeTag(refs, words, mask) + "/g" + grantFfi;
      try {
        withProp("ghcjvm.allowUserFfi", grantFfi ? "true" : "false", () -> {
          Fiber f = freshFiber(false);
          f.pushInfo(Stop.frame(0, 1));
          Pushed p = pushWide(f, refs, words, mask, Abi.UNMASKED, "disp-" + tag);
          // Stop sits below the fused catch; popCatch + wide frame unwind first.
          Con.W1 payload = boxVal(300);
          f.raised = new HsException(HsException.USER, payload);
          int st = driveUnwind(f);
          // Drive the Stop frame the probe leaves behind to completion.
          while (st == Abi.CONTINUE) {
            Info nx = f.next;
            if (nx == null) {
              break;
            }
            st = nx.code.run(nx.label, f);
          }
          check("w29aw: dispatcher " + tag + " runs probe",
              p.probe.ran, "st=" + st + " fault=" + f.faultMessage());
          check("w29aw: dispatcher " + tag + " answers",
              f.r[0] instanceof Con.W1 w && w.w0 == 4242, "r0=" + f.r[0]);
          boolean capsOk = true;
          for (int i = 0; i < words; i++) {
            capsOk &= p.probe.seenW[i] == p.words[i];
          }
          for (int i = 0; i < refs; i++) {
            capsOk &= p.probe.seenR[i] == p.caps[i];
          }
          capsOk &= p.probe.seenR[refs] == payload;
          check("w29aw: dispatcher " + tag + " delivers captures", capsOk,
              "words=" + java.util.Arrays.toString(p.probe.seenW));
        });
      } catch (Throwable t) {
        check("w29aw: dispatcher " + tag, false, String.valueOf(t));
      }
    }
  }

  /** STACK_OVERFLOW through the wide leg still runs the handler. */
  private static void wideStackOverflow() {
    try {
      withProp("ghcjvm.allowUserFfi", "true", () -> {
        Fiber f = freshFiber(false);
        f.pushInfo(Stop.frame(0, 1));
        Pushed p = pushWide(f, 2, 1, 0b011, Abi.UNMASKED, "overflow");
        HsException ovf = new HsException(HsException.STACK_OVERFLOW, null);
        f.raised = ovf;
        int st = driveUnwind(f);
        while (st == Abi.CONTINUE) {
          Info nx = f.next;
          if (nx == null) {
            break;
          }
          st = nx.code.run(nx.label, f);
        }
        check("w29aw: overflow runs probe", p.probe.ran,
            "st=" + st + " fault=" + f.faultMessage());
        check("w29aw: overflow delivers captures",
            p.probe.seenW[0] == p.words[0] && p.probe.seenR[0] == p.caps[0]
                && p.probe.seenR[1] == p.caps[1] && p.probe.seenR[2] == ovf,
            "seenR2=" + p.probe.seenR[2]);
      });
    } catch (Throwable t) {
      check("w29aw: overflow", false, String.valueOf(t));
    }
  }

  /** STM_RETRY bypasses the wide catch, restoring the packed saved mask. */
  private static void wideRetryBypass() {
    try {
      Fiber f = freshFiber(false);
      Pushed p = pushWide(f, 4, 2, 0b110011, Abi.MASKED_INTERRUPTIBLE, "retry");
      int refsBefore = f.stackDepthRefs();
      int wordsBefore = f.stackDepthWords();
      f.raised = new HsException(HsException.STM_RETRY, null);
      int sd = CatchFrame.tryUnwindSyncRaiseLazyWideInline(f, p.popCatch, p.depth);
      check("w29aw: retry bypasses inline", sd == Integer.MIN_VALUE, "sd=" + sd);
      // The dispatcher retry leg pops the wide frame and restores the mask.
      f.popR(); // popCatch: the dispatcher loop pops the default frame first.
      int st = f.topInfo().code.unwind(f);
      check("w29aw: retry unwinds past",
          st == Abi.RAISE && f.mask == Abi.MASKED_INTERRUPTIBLE
              && f.stackDepthRefs() == 0 && f.stackDepthWords() == 0
              && f.raised != null,
          "st=" + st + " mask=" + f.mask);
      check("w29aw: retry mutates only the frame",
          refsBefore == 7 && wordsBefore == 3,
          "refs=" + refsBefore + " words=" + wordsBefore);
    } catch (Throwable t) {
      check("w29aw: retry bypass", false, String.valueOf(t));
    }
  }

  /**
   * Bounced {@code Abi#RETURN} through {@code <catch-pop>}: the guarded
   * action returns via the dispatcher (yield, checking, or any inner frame)
   * into the {@code <catch-pop>} return point, which pops the fused catch
   * with {@code popFromReturnPoint} over both the narrow and the wide frame.
   */
  private static void bouncedReturnPop() {
    // Wide frame: the pop drains the fused catch and leaves the live mask
    // (here distinct from the saved mask) untouched.
    try {
      Fiber f = freshFiber(false);
      f.mask = Abi.MASKED_UNINTERRUPTIBLE;
      pushWide(f, 3, 2, 0b00111, Abi.MASKED_INTERRUPTIBLE, "bounce-wide");
      CatchFrame.popFromReturnPoint(f);
      check("w29aw: bounced pop drains wide frame",
          f.stackDepthRefs() == 0 && f.stackDepthWords() == 0
              && f.mask == Abi.MASKED_UNINTERRUPTIBLE,
          "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords()
              + " mask=" + f.mask);
    } catch (Throwable t) {
      check("w29aw: bounced pop wide", false, String.valueOf(t));
    }
    // Narrow frame through the same shared pop (regression pin).
    try {
      Fiber f = freshFiber(false);
      Info popCatch = popCatchInfo("w29aw-bounce-narrow");
      ProbeHandler probe = new ProbeHandler(0, 1);
      Object c0 = new Object();
      if (!CatchFrame.pushCompiledLazy2WithPop(f, probe.entry, c0, null, Abi.UNMASKED,
          popCatch)) {
        throw new IllegalStateException("push: " + f.faultMessage());
      }
      CatchFrame.popFromReturnPoint(f);
      check("w29aw: bounced pop drains narrow frame",
          f.stackDepthRefs() == 0 && f.stackDepthWords() == 0 && f.mask == Abi.UNMASKED,
          "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
    } catch (Throwable t) {
      check("w29aw: bounced pop narrow", false, String.valueOf(t));
    }
  }

  /**
   * 260 mixed narrow/wide frames on one fiber (past the spill point): {@link
   * StackClone} still clones every live slot across the underflow link, and
   * every frame decodes with its fixed payload.
   */
  private static void wideSnapshotSpill() {
    try {
      Fiber f = freshFiber(false);
      Info popCatch = popCatchInfo("w29aw-spill-pop");
      ProbeHandler narrowProbe = new ProbeHandler(0, 1);
      Object narrowCap = new Object();
      int pushes = 260;
      int wideRefs = 0;
      for (int i = 0; i < pushes; i++) {
        int[] shape = SHAPES[i % SHAPES.length];
        Pushed p = pushWide(f, shape[0], shape[1], shape[2], Abi.UNMASKED, "spill-" + i);
        wideRefs += 7;
        if (i % 10 == 9) {
          // Interleave a narrow frame: the snapshot must decode both
          // geometries on one stack.
          if (!CatchFrame.pushCompiledLazy2WithPop(f, narrowProbe.entry, narrowCap, null,
              Abi.UNMASKED, popCatch)) {
            throw new IllegalStateException("narrow push " + i + ": " + f.faultMessage());
          }
          wideRefs += 5;
        }
      }
      StackClone.Snapshot snap = StackClone.snapshot(f);
      check("w29aw: spill snapshot needs 2+ segments", snap.segmentCount() >= 2,
          "segments=" + snap.segmentCount());
      check("w29aw: spill snapshot clones every wide+lazy slot",
          snap.totalRefs() >= (long) wideRefs, "refs=" + snap.totalRefs());
      check("w29aw: spill snapshot decodes frames", !snap.framesBottomFirst().isEmpty(),
          "no frames");
    } catch (Throwable t) {
      check("w29aw: snapshot spill", false, String.valueOf(t));
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: Wave29AWCatchLazy4AndBracketCheck");
    }
    // The sync inline paths gate on the FFI grant (exactly like their
    // narrow-frame counterparts); enable it for the whole check. The
    // no-grant legacy-install leg is covered separately below.
    System.setProperty("ghcjvm.allowUserFfi", "true");
    emission();
    if (pW3 == null || pW4 == null || pMixed == null || pMixed2 == null || pNarrow2 == null
        || pBracket == null || pNewWide == null || pMaskWide == null || pFallback5 == null
        || pFallbackWord3 == null) {
      check("w29aw: all modules emitted", false, "missing module");
    } else {
      execution();
    }
    wideReturnInline();
    wideRaiseAboveZero();
    widePostFast();
    wideRaiseDeclines();
    widePushRejects();
    wideDispatcherUnwind(true);
    wideDispatcherUnwind(false);
    wideStackOverflow();
    wideRetryBypass();
    bouncedReturnPop();
    wideSnapshotSpill();
    if (!FAILURES.isEmpty()) {
      System.out.println(
          "Wave29AWCatchLazy4AndBracketCheck: " + passed + " passed, " + FAILURES.size()
              + " failed");
      for (String fl : FAILURES) {
        System.out.println("FAIL " + fl);
      }
      System.exit(1);
    }
    System.out.println("Wave29AWCatchLazy4AndBracketCheck: " + passed + " passed, 0 failed");
  }
}
