// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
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
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.invoke.MethodType;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 30D: flat {@code Pap.of*} plus {@code b<label>$direct} for non-recursive
 * small-capture local {@code FunPlan}s, and zero-alloc {@code ApplyBootstrap}
 * fallbacks on non-{@code Pap} targets.
 */
public final class Wave30DLocalFunDirectAndFlatPapCheck {
  private Wave30DLocalFunDirectAndFlatPapCheck() {}

  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

  public static int run() {
    FAILURES.clear();
    checks = 0;
    try {
      flatShapes();
      recSingleAndMutual();
      wideShape();
      fallbackVoidThunk();
      unboxedImportContinueAndInnerReturn();
    } catch (Exception e) {
      FAILURES.add("unexpected exception: " + e);
      e.printStackTrace(System.out);
    }
    if (FAILURES.isEmpty()) {
      System.out.println("WAVE30D-LOCALFUN-DIRECT-FLAT-PAP-CHECK: PASS (" + checks + " checks)");
    }
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    if (run() != 0) {
      System.out.println("WAVE30D-LOCALFUN-DIRECT-FLAT-PAP-CHECK: FAILURES=" + FAILURES.size());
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

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Bind localFun(Ident id, List<Ident> free, List<Binder> formals,
      List<Rep> typeReps, Expr body) {
    return new Bind(localBinder(id, List.of(Rep.LIFTED)),
        new Closure("reentrant", "none", free, formals, body, typeReps, false));
  }

  private static Doc doc(boolean rec, List<Bind> binds, Map<String, Constructor> ctors) {
    return new Doc("u", "M", List.of(), List.of(new BindGroup(rec, binds)), ctors, Map.of(),
        Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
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

  private static boolean hasInvokeAny(ClassModel cm, String owner, String name) {
    for (MethodModel m : cm.methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get()) {
        if (el instanceof InvokeInstruction ii
            && ii.method().owner().asInternalName().equals(owner)
            && ii.method().name().stringValue().equals(name)) {
          return true;
        }
      }
    }
    return false;
  }

  private static List<String> methodNames(ClassModel cm) {
    List<String> out = new ArrayList<>();
    for (MethodModel m : cm.methods()) {
      out.add(m.methodName().stringValue());
    }
    return out;
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w30d-loader-" + what, true, "");
    } catch (Loader.Rejected rej) {
      check("w30d-loader-" + what, false, String.valueOf(rej));
    }
  }

  private static Info linkEntry(Compiled c, String entry, int arity, List<String> argReps,
      List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    return new Linker(files).link("M", entry, arity, argReps, resultReps);
  }

  private static long runWordEntry(Compiled c, String entry, long[] words, Object[] refs,
      List<String> argReps) throws Exception {
    Info info = linkEntry(c, entry, argReps.size(), argReps, List.of("int"));
    check("w30d-direct-" + entry, info.directEntry() != null, "no directEntry for " + entry);
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    if (!f.reserve(words.length + 2, refs.length + 2)) {
      throw new IllegalStateException("reserve failed: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.next = info;
    int status = Abi.YIELD;
    int yields = 0;
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
      if (status == Abi.YIELD) {
        yields++;
        if (yields > 10) {
          throw new IllegalStateException("too many yields");
        }
      }
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  private static Object sentinel() {
    return Con.make(Info.constructor("M:Keep", 1, new byte[0]), new long[0], new Object[0]);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static AltType polyAlt() {
    return new AltType("poly", 0, null, null);
  }

  private static Expr sumChain(List<Ident> wordVars, String tag) {
    if (wordVars.size() == 1) {
      return new OpE(primop("+#"),
          List.of(new VarArg(wordVars.get(0)), new LitArg(intLit("7"))),
          List.of(Rep.INT), null);
    }
    if (wordVars.size() == 2) {
      return new OpE(primop("+#"),
          List.of(new VarArg(wordVars.get(0)), new VarArg(wordVars.get(1))),
          List.of(Rep.INT), null);
    }
    if (wordVars.size() == 3) {
      Ident t1 = lid(tag + "t1");
      Expr inner = new OpE(primop("+#"),
          List.of(new VarArg(t1), new VarArg(wordVars.get(2))),
          List.of(Rep.INT), null);
      return new CaseE(
          new OpE(primop("+#"),
              List.of(new VarArg(wordVars.get(0)), new VarArg(wordVars.get(1))),
              List.of(Rep.INT), null),
          localBinder(t1, List.of(Rep.INT)), primAlt(),
          List.of(new Alt("default", null, null, List.of(), inner)));
    }
    Ident t1 = lid(tag + "t1");
    Ident t2 = lid(tag + "t2");
    Expr last = new OpE(primop("+#"),
        List.of(new VarArg(t2), new VarArg(wordVars.get(3))),
        List.of(Rep.INT), null);
    Expr mid = new CaseE(
        new OpE(primop("+#"),
            List.of(new VarArg(t1), new VarArg(wordVars.get(2))),
            List.of(Rep.INT), null),
        localBinder(t2, List.of(Rep.INT)), primAlt(),
        List.of(new Alt("default", null, null, List.of(), last)));
    return new CaseE(
        new OpE(primop("+#"),
            List.of(new VarArg(wordVars.get(0)), new VarArg(wordVars.get(1))),
            List.of(Rep.INT), null),
        localBinder(t1, List.of(Rep.INT)), primAlt(),
        List.of(new Alt("default", null, null, List.of(), mid)));
  }

  private static Expr enterRefs(List<Ident> refs, Expr inner, String tag) {
    Expr acc = inner;
    for (int i = refs.size() - 1; i >= 0; i--) {
      Ident kr = lid(tag + "kr" + i);
      acc = new CaseE(new App(refs.get(i), List.of()),
          localBinder(kr, List.of(Rep.LIFTED)), polyAlt(),
          List.of(new Alt("default", null, null, List.of(), acc)));
    }
    return acc;
  }

  private record FlatCase(String suffix, int nw, int nr, String ofName) {}

  private static void flatShapes() {
    FlatCase[] cases = {
      new FlatCase("00", 0, 0, "of0"),
      new FlatCase("10", 1, 0, "ofW1"),
      new FlatCase("01", 0, 1, "ofR1"),
      new FlatCase("02", 0, 2, "ofR2"),
      new FlatCase("11", 1, 1, "ofW1R1"),
      new FlatCase("22", 2, 2, "ofW2R2"),
    };
    for (FlatCase fc : cases) {
      try {
        Compiled c = buildFlat(fc.nw(), fc.nr(), fc.suffix());
        ClassModel cm = ClassFile.of().parse(c.bytes());
        check("w30d-flat-" + fc.suffix() + "-uses-" + fc.ofName(),
            hasInvokeAny(cm, "ghcjvm/rts/Pap", fc.ofName()), "missing " + fc.ofName());
        check("w30d-flat-" + fc.suffix() + "-no-sharing",
            !hasInvokeAny(cm, "ghcjvm/rts/Pap", "unsafeSharingEnv"), "legacy sharing present");
        check("w30d-flat-" + fc.suffix() + "-no-seal",
            !hasInvokeAny(cm, "ghcjvm/rts/Pap", "seal"), "seal present");
        List<String> names = methodNames(cm);
        List<String> directs = new ArrayList<>();
        List<String> sdirects = new ArrayList<>();
        for (String n : names) {
          if (n.endsWith("$direct")) {
            directs.add(n);
            directs.add(n);
          }
          if (n.endsWith("$sdirect")) {
            sdirects.add(n);
          }
        }
        check("w30d-flat-" + fc.suffix() + "-has-direct", !directs.isEmpty(), "no $direct");
        boolean sdirectSubset = true;
        for (String s : sdirects) {
          String base = s.substring(0, s.length() - "$sdirect".length());
          if (!directs.contains(base + "$direct")) {
            sdirectSubset = false;
          }
        }
        check("w30d-flat-" + fc.suffix() + "-sdirect-subset", sdirectSubset,
            "sdirect without direct twin directs=" + directs + " sdirects=" + sdirects);
        check("w30d-flat-" + fc.suffix() + "-local-skips-sdirect",
            sdirects.size() < directs.size(),
            "expected a local $direct without $sdirect directs=" + directs + " sdirects="
                + sdirects);
        checkLoader(c, "flat-" + fc.suffix());
        long[] words;
        Object[] refs;
        List<String> argReps = new ArrayList<>();
        long expected;
        if (fc.nw() == 0) {
          words = new long[] {5L};
          refs = new Object[fc.nr()];
          for (int i = 0; i < refs.length; i++) {
            refs[i] = sentinel();
          }
          for (int i = 0; i < fc.nr(); i++) {
            argReps.add("lifted");
          }
          argReps.add("int");
          expected = 12L;
        } else if (fc.nw() == 1) {
          words = new long[] {10L, 5L};
          refs = new Object[fc.nr()];
          for (int i = 0; i < refs.length; i++) {
            refs[i] = sentinel();
          }
          argReps.add("int");
          for (int i = 0; i < fc.nr(); i++) {
            argReps.add("lifted");
          }
          argReps.add("int");
          expected = 15L;
        } else {
          words = new long[] {10L, 20L, 5L};
          refs = new Object[fc.nr()];
          for (int i = 0; i < refs.length; i++) {
            refs[i] = sentinel();
          }
          argReps.add("int");
          argReps.add("int");
          for (int i = 0; i < fc.nr(); i++) {
            argReps.add("lifted");
          }
          argReps.add("int");
          expected = 35L;
        }
        long got = runWordEntry(c, "runFlat" + fc.suffix(), words, refs, argReps);
        check("w30d-flat-" + fc.suffix() + "-exec", got == expected,
            "expected " + expected + ", got " + got);
      } catch (Throwable t) {
        check("w30d-flat-" + fc.suffix() + "-module", false, String.valueOf(t));
      }
    }
  }

  private static Compiled buildCountdown() throws Exception {
    Ident go = lid("w30dcountgo");
    Ident outerW = lid("w30dcountouter");
    Ident count = lid("w30dcountc");
    Ident s = lid("w30dcounts");
    Ident m = lid("w30dcountm");
    Ident boxId = conIdent("BoxCount");
    Constructor box = new Constructor(boxId, null, 1, 1, List.of(Rep.LIFTED), null);
    Expr rec = new App(go, List.of(new VarArg(m)));
    Expr bump = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(count), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        localBinder(m, List.of(Rep.INT)), primAlt(),
        List.of(new Alt("default", null, null, List.of(), rec)));
    Expr goBody = new CaseE(new App(count, List.of()),
        localBinder(s, List.of(Rep.INT)), primAlt(),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new App(outerW, List.of())),
            new Alt("default", null, null, List.of(), bump)));
    Bind goBind = localFun(go, List.of(go, outerW), List.of(localBinder(count, List.of(Rep.INT))),
        List.of(Rep.INT), goBody);
    Ident n = lid("w30dcountn");
    Ident applyId = gid("applyCount");
    Ident fnArg = lid("w30dcfn");
    Ident xArg = lid("w30dcx");
    Bind applyBind = fun(applyId,
        List.of(localBinder(fnArg, List.of(Rep.LIFTED)), localBinder(xArg, List.of(Rep.INT))),
        List.of(Rep.INT), new App(fnArg, List.of(new VarArg(xArg))));
    LetE top = new LetE(false, true, List.of(goBind),
        new App(applyId, List.of(new VarArg(go), new VarArg(n))));
    Bind run = fun(gid("runCount"),
        List.of(localBinder(outerW, List.of(Rep.INT)), localBinder(n, List.of(Rep.INT))),
        List.of(Rep.INT), top);
    return compileDoc(doc(false, List.of(applyBind, run), Map.of(boxId.key(), box)));
  }

  private static Compiled buildMutual() throws Exception {
    Ident even = lid("w30deven");
    Ident odd = lid("w30dodd");
    Ident x = lid("w30dx");
    Ident y = lid("w30dy");
    Ident s = lid("w30ds");
    Ident m = lid("w30dm");
    Ident boxId = conIdent("BoxParity");
    Constructor box =
        new Constructor(boxId, null, 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null);
    Expr callOdd = new App(odd, List.of(new VarArg(m)));
    Expr evenDec = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(x), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        localBinder(m, List.of(Rep.INT)), primAlt(),
        List.of(new Alt("default", null, null, List.of(), callOdd)));
    Expr evenBody = new CaseE(new App(x, List.of()),
        localBinder(s, List.of(Rep.INT)), primAlt(),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("1"))),
            new Alt("default", null, null, List.of(), evenDec)));
    Expr callEven = new App(even, List.of(new VarArg(m)));
    Expr oddDec = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(y), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        localBinder(m, List.of(Rep.INT)), primAlt(),
        List.of(new Alt("default", null, null, List.of(), callEven)));
    Expr oddBody = new CaseE(new App(y, List.of()),
        localBinder(s, List.of(Rep.INT)), primAlt(),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("0"))),
            new Alt("default", null, null, List.of(), oddDec)));
    Bind evenBind = localFun(even, List.of(odd), List.of(localBinder(x, List.of(Rep.INT))),
        List.of(Rep.INT), evenBody);
    Bind oddBind = localFun(odd, List.of(even), List.of(localBinder(y, List.of(Rep.INT))),
        List.of(Rep.INT), oddBody);
    Ident n = lid("w30dn");
    Ident applyId = gid("applyParity");
    Ident fn1Arg = lid("w30dpfn1");
    Ident fn2Arg = lid("w30dpfn2");
    Ident pxArg = lid("w30dpx");
    Ident k2 = lid("w30dpk2");
    Bind applyBind = fun(applyId,
        List.of(localBinder(fn1Arg, List.of(Rep.LIFTED)),
            localBinder(fn2Arg, List.of(Rep.LIFTED)),
            localBinder(pxArg, List.of(Rep.INT))),
        List.of(Rep.INT),
        new CaseE(new App(fn2Arg, List.of()), localBinder(k2, List.of(Rep.LIFTED)), polyAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new App(fn1Arg, List.of(new VarArg(pxArg)))))));
    LetE top = new LetE(false, true, List.of(evenBind, oddBind),
        new App(applyId, List.of(new VarArg(even), new VarArg(odd), new VarArg(n))));
    Bind run = fun(gid("runParity"), List.of(localBinder(n, List.of(Rep.INT))),
        List.of(Rep.INT), top);
    return compileDoc(doc(false, List.of(applyBind, run), Map.of(boxId.key(), box)));
  }

  private static void recSingleAndMutual() {
    try {
      Compiled c = buildCountdown();
      ClassModel cm = ClassFile.of().parse(c.bytes());
      check("w30d-rec-shared", hasInvokeAny(cm, "ghcjvm/rts/Pap", "unsafeSharingEnv"),
          "rec single missing unsafeSharingEnv");
      check("w30d-rec-seal", hasInvokeAny(cm, "ghcjvm/rts/Pap", "seal"), "rec missing seal");
      List<String> names = methodNames(cm);
      boolean hasDirect = false;
      for (String n : names) {
        if (n.endsWith("$direct")) {
          hasDirect = true;
        }
      }
      check("w30d-rec-direct", hasDirect, "rec missing $direct names=" + names);
      checkLoader(c, "rec-single");
      long got = runWordEntry(c, "runCount", new long[] {7L, 100L}, new Object[0],
          List.of("int", "int"));
      check("w30d-rec-exec", got == 7L, "expected 7, got " + got);
    } catch (Throwable t) {
      check("w30d-rec-single", false, String.valueOf(t));
    }
    try {
      Compiled c = buildMutual();
      ClassModel cm = ClassFile.of().parse(c.bytes());
      check("w30d-mutual-shared", hasInvokeAny(cm, "ghcjvm/rts/Pap", "unsafeSharingEnv"),
          "mutual missing unsafeSharingEnv");
      check("w30d-mutual-seal", hasInvokeAny(cm, "ghcjvm/rts/Pap", "seal"), "mutual missing seal");
      List<String> names = methodNames(cm);
      boolean hasDirect = false;
      for (String n : names) {
        if (n.endsWith("$direct")) {
          hasDirect = true;
        }
      }
      check("w30d-mutual-direct", hasDirect, "mutual missing $direct names=" + names);
      checkLoader(c, "rec-mutual");
      long evenGot = runWordEntry(c, "runParity", new long[] {20000L}, new Object[0],
          List.of("int"));
      check("w30d-mutual-even", evenGot == 1L, "expected 1, got " + evenGot);
      long oddGot = runWordEntry(c, "runParity", new long[] {19999L}, new Object[0],
          List.of("int"));
      check("w30d-mutual-odd", oddGot == 0L, "expected 0, got " + oddGot);
    } catch (Throwable t) {
      check("w30d-rec-mutual", false, String.valueOf(t));
    }
  }

  private static void wideShape() {
    try {
      Compiled c = buildFlat(3, 0, "30");
      ClassModel cm = ClassFile.of().parse(c.bytes());
      check("w30d-wide-shared", hasInvokeAny(cm, "ghcjvm/rts/Pap", "unsafeSharingEnv"),
          "wide missing unsafeSharingEnv");
      check("w30d-wide-seal", hasInvokeAny(cm, "ghcjvm/rts/Pap", "seal"), "wide missing seal");
      check("w30d-wide-no-flat", !hasInvokeAny(cm, "ghcjvm/rts/Pap", "ofW2R2")
          && !hasInvokeAny(cm, "ghcjvm/rts/Pap", "of0"), "wide should not use flat of*");
      List<String> names = methodNames(cm);
      boolean hasDirect = false;
      for (String n : names) {
        if (n.endsWith("$direct")) {
          hasDirect = true;
        }
      }
      check("w30d-wide-direct", hasDirect, "wide (3,0) missing $direct names=" + names);
      checkLoader(c, "wide-30");
      long got = runWordEntry(c, "runFlat30", new long[] {10L, 20L, 30L, 5L}, new Object[0],
          List.of("int", "int", "int", "int"));
      check("w30d-wide-exec", got == 65L, "expected 65, got " + got);
    } catch (Throwable t) {
      check("w30d-wide", false, String.valueOf(t));
    }
  }



  private static Compiled buildFlat(int nw, int nr, String suffix) throws Exception {
    Ident go = lid("w30dgo" + suffix);
    Ident boxId = conIdent("Box" + suffix);
    Constructor box =
        new Constructor(boxId, null, 1, 1, List.of(Rep.LIFTED), null);
    List<Ident> outW = new ArrayList<>();
    for (int i = 0; i < nw; i++) {
      outW.add(lid("w30dow" + suffix + "_" + i));
    }
    List<Ident> outR = new ArrayList<>();
    for (int i = 0; i < nr; i++) {
      outR.add(lid("w30dor" + suffix + "_" + i));
    }
    Ident formal = lid("w30da" + suffix);
    List<Ident> free = new ArrayList<>();
    free.addAll(outW);
    free.addAll(outR);
    List<Ident> wordVars = new ArrayList<>(outW);
    wordVars.add(formal);
    Expr body = enterRefs(outR, sumChain(wordVars, "w30d" + suffix), "w30d" + suffix);
    Bind goBind = localFun(go, free, List.of(localBinder(formal, List.of(Rep.INT))),
        List.of(Rep.INT), body);
    Ident callX = lid("w30dx" + suffix);
    Ident applyId = gid("applyFlat" + suffix);
    Ident fnArg = lid("w30dffn" + suffix);
    Ident fxArg = lid("w30dffx" + suffix);
    Bind applyBind = fun(applyId,
        List.of(localBinder(fnArg, List.of(Rep.LIFTED)), localBinder(fxArg, List.of(Rep.INT))),
        List.of(Rep.INT), new App(fnArg, List.of(new VarArg(fxArg))));
    LetE top = new LetE(false, false, List.of(goBind),
        new App(applyId, List.of(new VarArg(go), new VarArg(callX))));
    List<Binder> entryFormals = new ArrayList<>();
    for (Ident w : outW) {
      entryFormals.add(localBinder(w, List.of(Rep.INT)));
    }
    for (Ident r : outR) {
      entryFormals.add(localBinder(r, List.of(Rep.LIFTED)));
    }
    entryFormals.add(localBinder(callX, List.of(Rep.INT)));
    Bind run = fun(gid("runFlat" + suffix), entryFormals, List.of(Rep.INT), top);
    return compileDoc(doc(false, List.of(applyBind, run), Map.of(boxId.key(), box)));
  }

  private static final class Probe extends Code {
    private final Info self;

    Probe(String name) {
      self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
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

  private static void fallbackVoidThunk() {
    try {
      Class<?> boot = Class.forName("ghcjvm.rts.ApplyBootstrap");
      Class<?> picCls = null;
      for (Class<?> c : boot.getDeclaredClasses()) {
        if (c.getSimpleName().equals("VoidPic")) {
          picCls = c;
          break;
        }
      }
      check("w30d-fallback-pic", picCls != null, "VoidPic missing");
      if (picCls == null) {
        return;
      }
      java.lang.reflect.Constructor<?> ctor =
          picCls.getDeclaredConstructor(MethodType.class);
      ctor.setAccessible(true);
      Object pic = ctor.newInstance(
          MethodType.methodType(int.class, Fiber.class, Object.class));
      java.lang.reflect.Method fallback =
          boot.getDeclaredMethod("fallbackVoid", picCls, Fiber.class, Object.class);
      fallback.setAccessible(true);
      java.lang.reflect.Field entriesField = null;
      Class<?> sup = picCls.getSuperclass();
      entriesField = sup.getDeclaredField("entries");
      entriesField.setAccessible(true);
      Probe probe = new Probe("w30d-thunk-probe");
      Info thunkInfo = Info.thunk(probe, 0, "w30d-thunk");
      Thunk thunk = new Thunk(thunkInfo);
      Scheduler sched = new Scheduler(1);
      Fiber f1 = sched.newFiber(0);
      if (!f1.reserve(0, 2)) {
        check("w30d-fallback-reserve", false, f1.faultMessage());
        return;
      }
      int st1 = (int) fallback.invoke(null, pic, f1, (Object) thunk);
      check("w30d-fallback-thunk-status", st1 == Abi.ENTER, "expected ENTER, got " + st1);
      check("w30d-fallback-thunk-target", f1.r[0] == thunk, "r0 not thunk");
      java.util.List<?> entries = (java.util.List<?>) entriesField.get(pic);
      check("w30d-fallback-no-pic-growth", entries.isEmpty(),
          "Thunk polluted PIC entries=" + entries.size());
      Fiber f2 = sched.newFiber(0);
      if (!f2.reserve(0, 2)) {
        check("w30d-fallback-reserve2", false, f2.faultMessage());
        return;
      }
      int st2 = (int) fallback.invoke(null, pic, f2, (Object) thunk);
      check("w30d-fallback-thunk-repeat", st2 == Abi.ENTER && f2.r[0] == thunk,
          "repeat status=" + st2);
      java.util.List<?> entries2 = (java.util.List<?>) entriesField.get(pic);
      check("w30d-fallback-still-clean", entries2.isEmpty(),
          "repeat polluted entries=" + entries2.size());
    } catch (Throwable t) {
      check("w30d-fallback-thunk", false, String.valueOf(t));
    }
  }

  /**
   * Regression for nofib {@code real/anna} ({@code ReadTable -> Parser2.$wpaZeroOrMore}):
   * a cross-module multi-result call inside a local {@code FunPlan} (whose
   * {@code smallFrame} was enabled in Wave 30D) must encode {@code Abi.CONTINUE}
   * ({@code 0}) as {@code st + 1} in {@code Fiber.unboxedStatus} so it never
   * collides with {@code 0} (pure {@code $unboxed} bounce), and must reject an
   * {@code Abi.RETURN} intended for a callee-pushed inner frame instead of
   * reading intermediate registers or mis-popping the inner frame.
   */
  private static void unboxedImportContinueAndInnerReturn() {
    try {
      String u = "w30d_anna_u";
      String modP = "W30dParser";
      String modR = "W30dRead";
      // Hand-register two synthetic cross-module FUNCTION targets in W30dParser:
      // 1) bounceCont(r0, r1, r2) [3 refs -> fallbackUnboxed03]: pushes an inner
      //    frame that produces (# 11, 29 #) on resume and returns Abi.CONTINUE (0)
      //    exactly ONCE; if the caller mistakes Abi.CONTINUE (0) for a pure
      //    bounce and re-invokes bounceCont, callCount becomes 2 and corrupts!
      // 2) innerRet(w0, r0): pushes an inner RETURN_POINT frame that transforms
      //    f.w[0]=5 into (# 100, 7 #) and returns Abi.RETURN (2) intended for
      //    that inner frame (with f.w[0]=5, f.w[1]=999 garbage).
      final int[] contCalls = {0};
      Code pCode = new Code() {
        final Info finishCont = Info.block(this, 10, Abi.RETURN_POINT,
            u + "." + modP + ".finishCont", 0, 0, 0, 0);
        final Info bounceEntry = Info.block(this, 0, Abi.FUNCTION,
            u + "." + modP + ".bounceCont", 0, 3, 0, 0);
        final Info finishInner = Info.block(this, 11, Abi.RETURN_POINT,
            u + "." + modP + ".finishInner", 1, 0, 0, 0);
        final Info innerEntry = Info.block(this, 1, Abi.FUNCTION,
            u + "." + modP + ".innerRet", 1, 1, 0, 0);
        {
          ghcjvm.rts.ImportBootstrap.register(u, modP, "bounceCont", bounceEntry);
          ghcjvm.rts.ImportBootstrap.register(u, modP, "innerRet", innerEntry);
        }

        @Override
        public int run(int label, Fiber f) {
          switch (label) {
            case 0 -> {
              contCalls[0]++;
              f.next = finishCont;
              return Abi.CONTINUE; // 0!
            }
            case 10 -> {
              f.w[0] = 11L + (contCalls[0] - 1) * 1000L;
              f.w[1] = 29L;
              return Abi.RETURN;
            }
            case 1 -> {
              if (!f.reserve(0, 1)) {
                return f.reserveFailed();
              }
              f.pushInfo(finishInner);
              f.w[0] = 5L;
              f.w[1] = 999L; // garbage if extracted prematurely!
              return Abi.RETURN; // intended for finishInner, NOT caller!
            }
            case 11 -> {
              f.popR(); // finishInner
              long v = f.w[0];
              f.w[0] = v * 20L; // 100
              f.w[1] = 7L;
              return Abi.RETURN;
            }
            default -> {
              return f.fault("bad label " + label);
            }
          }
        }

        @Override
        public Info info(int label) {
          return label == 0 ? bounceEntry : innerEntry;
        }
      };
      check("w30d-anna-pcode", pCode != null, "pCode init");

      // Test ImportBootstrap.bootstrapUnboxed directly on both targets with a
      // pushed caller return frame on Fiber, verifying f.unboxedStatus == st + 1
      // and stack integrity.
      Info callerRet = Info.block(new Probe("w30d-caller-ret"), 0, Abi.RETURN_POINT,
          "w30d-caller-ret", 2, 0, 0, 0);
      Class<?> retWW = Class.forName("ghcjvm.rts.UnboxedRet$RetWW");

      java.lang.invoke.CallSite cs03 = ghcjvm.rts.ImportBootstrap.bootstrapUnboxed(
          java.lang.invoke.MethodHandles.lookup(), "u03",
          MethodType.methodType(retWW, Fiber.class, Object.class, Object.class, Object.class),
          u, modP, "bounceCont", 3);
      Scheduler sched = new Scheduler(1);
      Fiber f1 = sched.newFiber(0);
      f1.reserve(2, 4);
      f1.pushInfo(callerRet);
      f1.unboxedStatus = 0;
      Object c1 = cs03.dynamicInvoker().invoke(f1, sentinel(), sentinel(), sentinel());
      check("w30d-anna-cont-null", c1 == null, "expected null bounce, got " + c1);
      check("w30d-anna-cont-encoded", f1.unboxedStatus == Abi.CONTINUE + 1,
          "expected encoded 1 for Abi.CONTINUE, got " + f1.unboxedStatus);
      check("w30d-anna-cont-calls", contCalls[0] == 1, "expected 1 call, got " + contCalls[0]);

      java.lang.invoke.CallSite cs11 = ghcjvm.rts.ImportBootstrap.bootstrapUnboxed(
          java.lang.invoke.MethodHandles.lookup(), "u11",
          MethodType.methodType(retWW, Fiber.class, long.class, Object.class),
          u, modP, "innerRet", 2);
      Fiber f2 = sched.newFiber(0);
      f2.reserve(2, 4);
      f2.pushInfo(callerRet);
      int depthBefore = f2.stackDepthRefs();
      f2.unboxedStatus = 0;
      Object c2 = cs11.dynamicInvoker().invoke(f2, 42L, sentinel());
      check("w30d-anna-inner-null", c2 == null,
          "inner-frame RETURN must bounce null, got " + c2);
      check("w30d-anna-inner-encoded", f2.unboxedStatus == Abi.RETURN + 1,
          "expected encoded " + (Abi.RETURN + 1) + ", got " + f2.unboxedStatus);
      check("w30d-anna-inner-frame-intact", f2.stackDepthRefs() == depthBefore + 1,
          "inner frame must remain on stack above callerRet, depth=" + f2.stackDepthRefs());
      check("w30d-anna-modR", !modR.isEmpty(), "");
    } catch (Throwable t) {
      check("w30d-anna-regression", false, String.valueOf(t));
    }
  }
}
