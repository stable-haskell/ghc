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
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.StreamFoldFusionPass;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.MethodModel;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.Stream;

/**
 * Wave 34D Gate-1: bounded co-inductive stream self-filter
 * ({@code sieve}) fusion in {@link StreamFoldFusionPass}.
 *
 * <p>An {@code enumFrom}-style generator piped through a recursive
 * {@code sieve} ( {@code remInt#}-based filter) and consumed by a strict
 * {@code foldGo} loop rewrites to one 6-argument top-level
 * self-recursive {@code sff_sieve} worker (later {@code $jvmDirect}-lowered)
 * backed by a fresh {@code newByteArray#} buffer plus
 * {@code readIntArray#} / {@code writeIntArray#}. Runtime guards
 * ({@code lo# >= 1}, {@code 1 <= count# <= 65536}) fail closed to the
 * verbatim original call.
 *
 * <p>Standalone: {@code main} throws {@link AssertionError} on any failure.
 */
public final class Wave34DBoundedSieveFusionCheck {
  private Wave34DBoundedSieveFusionCheck() {}

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> UNLIFTED = List.of(Rep.UNLIFTED);

  private static int passed = 0;

  private static void check(String name, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + name + ": " + detail);
    }
    passed++;
    System.out.println("ok " + name);
  }

  public static void main(String[] args) throws Exception {
    syntheticSieveExecEquivalence();
    negativeDoubleSieveUseBlocksFold();
    realThunksieveFixture();
    System.out.println("Wave34DBoundedSieveFusionCheck PASSED (" + passed + " checks)");
  }

  // ---------------------------------------------------------- Check 1 (real)

  /**
   * Real {@code thunk-sieve} fixture under the default pipeline: the rule
   * fires, and the full-program JAR (boot archive + both sieve fixtures)
   * keeps every class {@link Loader}-clean with an {@code sff_sieve}
   * {@code $jvmDirect} method in {@code hs/main/Main.class}.
   */
  private static void realThunksieveFixture() throws Exception {
    Path dir = fixtureDir();
    Doc doc = Reader.read(Files.readAllBytes(dir.resolve("Main.jstg.json")));
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(doc, "default", ctx);
    long rewrites = ctx.statsFor(StreamFoldFusionPass.NAME).counters()
        .getOrDefault("rewrote/bounded-coinductive-sieve", 0L);
    check("w34d-sieve-fold-fired", rewrites >= 1, "expected >= 1 rewrite, got " + rewrites);
    Path work = Files.createTempDirectory("w34d-sieve-");
    Path out = work.resolve("sieve.jar");
    List<String> argv = new ArrayList<>();
    argv.add("--opt-jstg=default");
    argv.add("--jar");
    argv.add(out.toString());
    try (Stream<Path> s = Files.list(bootDocsDir())) {
      s.filter(p -> p.getFileName().toString().endsWith(".jstg.json")).sorted()
          .forEach(p -> argv.add(p.toString()));
    }
    argv.add(dir.resolve("Main.jstg.json").toString());
    argv.add(dir.resolve("BenchmarkHarness.jstg.json").toString());
    String prevLint = System.getProperty("ghcjvm.opt.lint");
    String prevFfi = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.opt.lint", "true");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    int status;
    try {
      status = Main.run(argv.toArray(new String[0]));
    } finally {
      restoreProp("ghcjvm.opt.lint", prevLint);
      restoreProp("ghcjvm.allowUserFfi", prevFfi);
    }
    check("w34d-sieve-jar-exit-0", status == 0, "status=" + status);
    int classes = 0;
    boolean sffDirect = false;
    List<String> failures = new ArrayList<>();
    try (var jf = new java.util.jar.JarFile(out.toFile())) {
      var entries = jf.entries();
      while (entries.hasMoreElements()) {
        var e = entries.nextElement();
        if (!e.getName().endsWith(".class")) {
          continue;
        }
        byte[] bytes = jf.getInputStream(e).readAllBytes();
        String internal = ClassFile.of().parse(bytes).thisClass().asInternalName();
        try {
          Loader.check(internal, internal, bytes);
          classes++;
        } catch (Loader.Rejected rej) {
          if (failures.size() < 10) {
            failures.add(e.getName() + ": " + rej);
          }
        }
        if (e.getName().equals("hs/main/Main.class")) {
          for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
            String n = m.methodName().stringValue();
            String desc = m.methodType().stringValue();
            if (n.endsWith("$jvmDirect")
                && "(Lghcjvm/rts/Fiber;Ljava/lang/Object;JJJJJI)J".equals(desc)) {
              sffDirect = true;
            }
          }
        }
      }
    }
    if (!failures.isEmpty()) {
      throw new AssertionError("FAIL w34d-sieve-loader: " + String.join(" || ", failures));
    }
    check("w34d-sieve-loader-clean", classes >= 209, "classes=" + classes);
    check("w34d-sieve-sff-direct", sffDirect,
        "sff_sieve $jvmDirect method missing in hs/main/Main.class");
  }

  private static void restoreProp(String key, String prev) {
    if (prev == null) {
      System.clearProperty(key);
    } else {
      System.setProperty(key, prev);
    }
  }

  private static Path fixtureDir() {
    Path rel = Paths.get(
        "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/thunk-sieve");
    if (Files.isDirectory(rel)) {
      return rel;
    }
    Path abs = Paths.get(
        "/Users/angerman/Projects/zw3rk/jvm-ghc/.worktrees/wt-w28f-finish")
        .resolve(rel);
    if (Files.isDirectory(abs)) {
      return abs;
    }
    throw new AssertionError("FAIL w34d-sieve-fixture: missing fixture dir " + rel);
  }

  private static Path bootDocsDir() {
    Path dir = Wave28BJstgOptFoundationCheck.bootDocsDir();
    if (!Files.isDirectory(dir)) {
      throw new AssertionError("FAIL w34d-sieve-boot-docs: no boot-archive docs at " + dir);
    }
    return dir;
  }

  // ------------------------------------------------------- synthetic kernel

  private static int ordSeq;

  private static Ident lid(String name) {
    int o = ordSeq++;
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", o);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, o);
  }

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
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

  private static Ident tyconIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", unit);
    return new Ident(Json.render(m), "tycon", unit, module, "t", name, null, -1);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static AltType algAlt() {
    return new AltType("alg", 0, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static CaseE singleDefault(Expr scrut, Binder binder, AltType t, Expr rhs) {
    return new CaseE(scrut, binder, t,
        List.of(new Alt("default", null, null, List.of(), rhs)));
  }

  private static final String U = "w34d";
  private static final String MOD = "SieveTest";

  private record KernelIds(Ident iCon, Ident cons, Ident nil, Ident mkSolo,
      Ident unit, Ident realWorld, Ident voidId) {}

  private static KernelIds kids() {
    Ident iCon = conIdent("ghc-internal", "GHC.Internal.Types", "I#");
    Ident cons = conIdent("ghc-internal", "GHC.Internal.Types", ":");
    Ident nil = conIdent("ghc-internal", "GHC.Internal.Types", "[]");
    Ident mkSolo = conIdent("ghc-internal", "GHC.Internal.Types", "MkSolo#");
    Ident unit = conIdent("ghc-internal", "GHC.Internal.Types", "(##)");
    Ident realWorld = gid("ghc-internal", "GHC.Internal.Prim", "realWorld#");
    Ident voidId = gid("ghc-internal", "GHC.Internal.Prim", "void#");
    return new KernelIds(iCon, cons, nil, mkSolo, unit, realWorld, voidId);
  }

  private static Map<String, Constructor> kernelCtors(KernelIds k) {
    Map<String, Constructor> t = new LinkedHashMap<>();
    t.put(k.iCon().key(), new Constructor(k.iCon(),
        tyconIdent("ghc-internal", "GHC.Internal.Types", "Int"), 1, 1,
        List.of(Rep.INT), null));
    t.put(k.cons().key(), new Constructor(k.cons(),
        tyconIdent("ghc-internal", "GHC.Internal.Types", "List"), 2, 2,
        List.of(Rep.LIFTED, Rep.LIFTED), null));
    t.put(k.nil().key(), new Constructor(k.nil(),
        tyconIdent("ghc-internal", "GHC.Internal.Types", "List"), 1, 0,
        List.of(), null));
    t.put(k.mkSolo().key(), new Constructor(k.mkSolo(),
        tyconIdent("ghc-internal", "GHC.Internal.Types", "Solo#"), 1, 1,
        null, "tuple"));
    t.put(k.unit().key(), new Constructor(k.unit(),
        tyconIdent("ghc-internal", "GHC.Internal.Types", "Unit#"), 1, 0,
        null, "tuple"));
    return t;
  }

  private static Map<String, External> kernelExts(KernelIds k) {
    Map<String, External> t = new LinkedHashMap<>();
    t.put(k.realWorld().key(),
        new External(k.realWorld(), 0, "absent", "other", List.of(), false));
    t.put(k.voidId().key(),
        new External(k.voidId(), 0, "absent", "other", List.of(), false));
    return t;
  }

  /**
   * Build the standalone {@code sieve + enumFrom + take + foldl' (+)}
   * kernel. Entry {@code entry(count#, lo#)} sums the first {@code count#}
   * sieved values from {@code lo#}; non-positive counts return {@code 0}
   * without forcing the stream. When {@code doubleUse} holds, the exit
   * join also forces the sieve list, so {@code s4} is referenced twice
   * and the rule must refuse.
   */
  private static Doc buildSieveDoc(String module, boolean doubleUse) {
    ordSeq = 0;
    KernelIds k = kids();
    Ident genTop = gid(U, module, "gen");
    Ident sieveTop = gid(U, module, "sieve");
    Ident entryTop = gid(U, module, "entry");

    // gen(x#) = let sat = case x# of { MAX -> []; DEFAULT -> case +#(x#, 1) of n -> gen(n) }
    //           in let h = I#(x#) in h : sat
    Ident xB = lid("x");
    Ident satB = lid("gen_sat");
    Ident headB = lid("gen_hd");
    Ident wildG = lid("wild");
    Ident nextB = lid("next");
    Expr genTail = new App(genTop, List.of(new VarArg(nextB)));
    CaseE plusCase = singleDefault(
        new OpE(primop("+#"), List.of(new VarArg(wildG), new LitArg(intLit("1"))),
            INT, null),
        new Binder(nextB, INT, false), primAlt(), genTail);
    CaseE satBody = new CaseE(new App(xB, List.of()),
        new Binder(wildG, INT, false), primAlt(),
        List.of(
            new Alt("lit", null, intLit("9223372036854775807"), List.of(),
                new ConE(k.nil(), List.of(), List.of())),
            new Alt("default", null, null, List.of(), plusCase)));
    Closure satCl = new Closure("updatable", "current", List.of(xB), List.of(),
        satBody, LIFTED, false);
    Bind satBind = new Bind(new Binder(satB, LIFTED, false), satCl);
    Bind headBind = new Bind(new Binder(headB, LIFTED, false),
        new ConRhs("current", k.iCon(), List.of(new VarArg(xB)), List.of()));
    ConE genCons = new ConE(k.cons(), List.of(new VarArg(headB), new VarArg(satB)),
        List.of(LIFTED, LIFTED));
    Closure genCl = new Closure("reentrant", "dont-care", List.of(),
        List.of(new Binder(xB, INT, false)),
        new LetE(false, false, List.of(satBind, headBind), genCons),
        LIFTED, false);

    // sieve(ds) = case ds of { [] -> []; (:) p xs ->
    //   let sat = (let rec go1(ds1) = ... in case go1(xs) of f -> sieve(f)) in p : sat }
    Ident dsB = lid("ds");
    Ident pB = lid("p");
    Ident xsB = lid("xs");
    Ident sat2B = lid("sieve_sat");
    Ident go1B = lid("go1");
    Ident ds1B = lid("ds1");
    Ident yB = lid("y");
    Ident ysB = lid("ys");
    Ident yhB = lid("yh");
    Ident phB = lid("ph");
    Ident remB = lid("rem");
    Ident thkB = lid("flt_thunk");
    Ident fltB = lid("flt");
    // keep arm: let thk = go1(ys) in y : thk
    Closure thkCl = new Closure("updatable", "current", List.of(go1B, ysB), List.of(),
        new App(go1B, List.of(new VarArg(ysB))), LIFTED, false);
    ConE keepCons = new ConE(k.cons(), List.of(new VarArg(yB), new VarArg(thkB)),
        List.of(LIFTED, LIFTED));
    Expr keepArm = new LetE(false, false,
        List.of(new Bind(new Binder(thkB, LIFTED, false), thkCl)), keepCons);
    // reject arm: go1(ys)
    Expr rejectArm = new App(go1B, List.of(new VarArg(ysB)));
    CaseE remCase = new CaseE(
        new OpE(primop("remInt#"),
            List.of(new VarArg(yhB), new VarArg(phB)), INT, null),
        new Binder(remB, INT, false), primAlt(),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), rejectArm),
            new Alt("default", null, null, List.of(), keepArm)));
    // Unbox p as I# before the remInt# test.
    CaseE pUnbox = new CaseE(new App(pB, List.of()),
        new Binder(lid("wp"), LIFTED, false), algAlt(),
        List.of(new Alt("data", k.iCon(), null, List.of(new Binder(phB, INT, false)),
            remCase)));
    CaseE yUnbox = new CaseE(new App(yB, List.of()),
        new Binder(lid("wy"), LIFTED, false), algAlt(),
        List.of(new Alt("data", k.iCon(), null, List.of(new Binder(yhB, INT, false)),
            pUnbox)));
    Closure go1Cl = new Closure("reentrant", "current", List.of(go1B, pB),
        List.of(new Binder(ds1B, LIFTED, false)),
        new CaseE(new App(ds1B, List.of()),
            new Binder(lid("wgo"), LIFTED, false), algAlt(),
            List.of(
                new Alt("data", k.nil(), null, List.of(),
                    new ConE(k.nil(), List.of(), List.of())),
                new Alt("data", k.cons(), null,
                    List.of(new Binder(yB, LIFTED, false),
                        new Binder(ysB, LIFTED, false)),
                    yUnbox))),
        LIFTED, false);
    CaseE fltCase = singleDefault(new App(go1B, List.of(new VarArg(xsB))),
        new Binder(fltB, LIFTED, false), algAlt(),
        new App(sieveTop, List.of(new VarArg(fltB))));
    // NOTE: non-escaping=false: go1 is captured by the heap-allocated
    // filter thunk, so it must be a heap closure, not a join point.
    Expr sat2Body = new LetE(false, true,
        List.of(new Bind(new Binder(go1B, LIFTED, false), go1Cl)), fltCase);
    Closure sat2Cl = new Closure("updatable", "current", List.of(pB, xsB),
        List.of(), sat2Body, LIFTED, false);
    ConE sieveCons = new ConE(k.cons(), List.of(new VarArg(pB), new VarArg(sat2B)),
        List.of(LIFTED, LIFTED));
    Closure sieveCl = new Closure("reentrant", "dont-care", List.of(),
        List.of(new Binder(dsB, LIFTED, false)),
        new CaseE(new App(dsB, List.of()),
            new Binder(lid("ws"), LIFTED, false), algAlt(),
            List.of(
                new Alt("data", k.nil(), null, List.of(),
                    new ConE(k.nil(), List.of(), List.of())),
                new Alt("data", k.cons(), null,
                    List.of(new Binder(pB, LIFTED, false),
                        new Binder(xsB, LIFTED, false)),
                    new LetE(false, false,
                        List.of(new Bind(new Binder(sat2B, LIFTED, false), sat2Cl)),
                        sieveCons)))),
        LIFTED, false);

    // foldGo(acc, rem, lst): [] -> exit(box); (:) y ys -> case rem of
    //   1 -> sexit(y, acc); DEFAULT -> unbox/accOp/dec/force/tail-call
    Ident accB = lid("acc");
    Ident remArgB = lid("rem");
    Ident lstB = lid("lst");
    Ident y2B = lid("fy");
    Ident ys2B = lid("fys");
    Ident boxB = lid("fold_box");
    Ident exitB = lid("exit");
    Ident etaB = lid("eta");
    Ident sexitB = lid("sexit");
    Ident seY = lid("sey");
    Ident seA = lid("sea");
    Ident seW = lid("sew");
    Ident seR = lid("ser");
    Ident seBox = lid("sexit_box");
    Ident foldB = lid("foldGo");
    Ident remValB = lid("remVal");
    Ident y1B = lid("y1");
    Ident naB = lid("na");
    Ident nrB = lid("nr");
    // sexit(y, a) = case y of I# w -> case +#(a, w) of r -> let b = I#(r) in exit(b)
    Expr sexitTail = new LetE(false, false,
        List.of(new Bind(new Binder(seBox, LIFTED, false),
            new ConRhs("current", k.iCon(), List.of(new VarArg(seR)), List.of()))),
        new App(exitB, List.of(new VarArg(seBox))));
    CaseE sexitPlus = singleDefault(
        new OpE(primop("+#"), List.of(new VarArg(seA), new VarArg(seW)), INT, null),
        new Binder(seR, INT, false), primAlt(), sexitTail);
    CaseE sexitBody = new CaseE(new App(seY, List.of()),
        new Binder(lid("sewy"), LIFTED, false), algAlt(),
        List.of(new Alt("data", k.iCon(), null, List.of(new Binder(seW, INT, false)),
            sexitPlus)));
    Closure sexitCl = new Closure("jumped-to", "current", List.of(exitB),
        List.of(new Binder(seY, LIFTED, false), new Binder(seA, INT, false)),
        sexitBody, LIFTED, false);
    // exit(eta): identity, or (doubleUse) forces s4 once more. s4 is bound
    // by the enclosing case, so it stays in scope for the join body.
    // (s3/s4 are declared here so the exit join can see them.)
    Ident s3B = lid("s3");
    Ident s4B = lid("s4");
    Expr exitBody = doubleUse
        ? singleDefault(new App(s4B, List.of()),
            new Binder(lid("duw"), LIFTED, false), algAlt(),
            new App(etaB, List.of()))
        : new App(etaB, List.of());
    List<Ident> exitFree = doubleUse ? List.of(s4B) : List.of();
    Closure exitCl = new Closure("jumped-to", "current", exitFree,
        List.of(new Binder(etaB, LIFTED, false)), exitBody, LIFTED, false);
    // fold body
    Expr nilExit = new LetE(false, false,
        List.of(new Bind(new Binder(boxB, LIFTED, false),
            new ConRhs("current", k.iCon(), List.of(new VarArg(accB)), List.of()))),
        new App(exitB, List.of(new VarArg(boxB))));
    Expr lit1Arm = singleDefault(new App(y2B, List.of()),
        new Binder(lid("fy2"), LIFTED, false), algAlt(),
        new App(sexitB, List.of(new VarArg(y2B), new VarArg(accB))));
    Expr forceTail = new App(foldB,
        List.of(new VarArg(naB), new VarArg(nrB), new VarArg(ys2B)));
    CaseE forceCase = singleDefault(new App(ys2B, List.of()),
        new Binder(lid("fw"), LIFTED, false), algAlt(), forceTail);
    CaseE decCase = singleDefault(
        new OpE(primop("-#"),
            List.of(new VarArg(remValB), new LitArg(intLit("1"))), INT, null),
        new Binder(nrB, INT, false), primAlt(), forceCase);
    CaseE accCase = singleDefault(
        new OpE(primop("+#"), List.of(new VarArg(accB), new VarArg(y1B)), INT, null),
        new Binder(naB, INT, false), primAlt(), decCase);
    CaseE yUnbox2 = new CaseE(new App(y2B, List.of()),
        new Binder(lid("fwu"), LIFTED, false), algAlt(),
        List.of(new Alt("data", k.iCon(), null, List.of(new Binder(y1B, INT, false)),
            accCase)));
    CaseE remCaseF = new CaseE(new App(remArgB, List.of()),
        new Binder(remValB, INT, false), primAlt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), lit1Arm),
            new Alt("default", null, null, List.of(), yUnbox2)));
    Closure foldCl = new Closure("jumped-to", "current",
        List.of(foldB, sexitB, exitB),
        List.of(new Binder(accB, INT, false), new Binder(remArgB, INT, false),
            new Binder(lstB, LIFTED, false)),
        new CaseE(new App(lstB, List.of()),
            new Binder(lid("fwl"), LIFTED, false), algAlt(),
            List.of(
                new Alt("data", k.nil(), null, List.of(), nilExit),
                new Alt("data", k.cons(), null,
                    List.of(new Binder(y2B, LIFTED, false),
                        new Binder(ys2B, LIFTED, false)),
                    remCaseF))),
        LIFTED, false);

    // entry(count#, lo#): count <= 0 -> 0;
    //   otherwise unbox( foldGo(0, count, sieve(gen(lo))) )
    Ident countB = lid("count");
    Ident loB = lid("lo");
    Ident ubB = lid("ub");
    Ident rB = lid("r");
    Expr tailCall = new App(foldB,
        List.of(new LitArg(intLit("0")), new VarArg(countB), new VarArg(s4B)));
    // Joins nest in separate lets (like real frontend output) so each
    // join body sees the earlier joins as enclosing binders.
    Expr inner = singleDefault(new App(sieveTop, List.of(new VarArg(s3B))),
        new Binder(s4B, LIFTED, false), algAlt(),
        new LetE(true, false,
            List.of(new Bind(new Binder(exitB, LIFTED, false), exitCl)),
            new LetE(true, false,
                List.of(new Bind(new Binder(sexitB, LIFTED, false), sexitCl)),
                new LetE(true, true,
                    List.of(new Bind(new Binder(foldB, LIFTED, false), foldCl)),
                    tailCall))));
    Expr genCase = singleDefault(new App(genTop, List.of(new VarArg(loB))),
        new Binder(s3B, LIFTED, false), algAlt(), inner);
    CaseE unboxFinal = new CaseE(genCase,
        new Binder(ubB, LIFTED, false), algAlt(),
        List.of(new Alt("data", k.iCon(), null, List.of(new Binder(rB, INT, false)),
            new App(rB, List.of()))));
    Expr entryBody = new CaseE(
        new OpE(primop("<=#"),
            List.of(new VarArg(countB), new LitArg(intLit("0"))), INT, null),
        new Binder(lid("gz"), INT, false), primAlt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new LitE(intLit("0"))),
            new Alt("default", null, null, List.of(), unboxFinal)));
    Closure entryCl = new Closure("reentrant", "dont-care", List.of(),
        List.of(new Binder(countB, INT, false), new Binder(loB, INT, false)),
        entryBody, INT, false);
    List<Bind> binds = List.of(
        new Bind(new Binder(genTop, LIFTED, true), genCl),
        new Bind(new Binder(sieveTop, LIFTED, true), sieveCl),
        new Bind(new Binder(entryTop, LIFTED, true), entryCl));
    return new Doc(U, module, List.of(), List.of(new BindGroup(false, binds)),
        kernelCtors(k), Map.of(), kernelExts(k),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  // ---------------------------------------------------------- Check 2 (exec)

  /**
   * Standalone kernel execution: pre/post {@code default} pipeline results
   * agree with the Java reference sieve on boundary counts, large counts,
   * near-{@code MAX} lows (no overflow), and the {@code lo < 1} fallback.
   */
  private static void syntheticSieveExecEquivalence() throws Exception {
    Doc pre = buildSieveDoc("W34DSieve", false);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, "default", ctx);
    JstgVerify.verify(post);
    long rewrites = ctx.statsFor(StreamFoldFusionPass.NAME).counters()
        .getOrDefault("rewrote/bounded-coinductive-sieve", 0L);
    check("w34d-synthetic-fold-fired", rewrites >= 1,
        "expected >= 1 rewrite, got " + rewrites);
    Compiled preC = compileDoc(pre);
    Compiled postC = compileDoc(post);
    checkLoader(preC, "synthetic-pre");
    checkLoader(postC, "synthetic-post");
    long[][] cases = {
        {0L, 2L}, {1L, 2L}, {10L, 2L}, {600L, 2L}, {600L, 3L},
        {10L, Long.MAX_VALUE - 2}, {1L, 0L},
    };
    for (long[] c : cases) {
      long expect = refSieveSum(c[0], c[1]);
      long gotPre = runEntry2(preC, pre.module(), "entry", c[0], c[1]).value();
      long gotPost = runEntry2(postC, post.module(), "entry", c[0], c[1]).value();
      if (gotPre != expect || gotPost != expect) {
        throw new AssertionError("FAIL w34d-synthetic-exec: count=" + c[0]
            + " lo=" + c[1] + " expect=" + expect
            + " pre=" + gotPre + " post=" + gotPost);
      }
    }
    check("w34d-synthetic-exec-agrees", true, cases.length + " (count, lo) pairs");
    check("w34d-synthetic-spot-129", runEntry2(postC, post.module(), "entry", 10, 2)
        .value() == 129, "sum of first 10 primes from 2");
    check("w34d-synthetic-lo0-lazy", runEntry2(postC, post.module(), "entry", 1, 0)
        .value() == 0, "lo < 1 fallback preserves laziness (no divZero)");
  }

  /**
   * Negative guard: when the sieved list is referenced twice, the rule
   * must not fire. Execution still agrees with the reference.
   */
  private static void negativeDoubleSieveUseBlocksFold() throws Exception {
    Doc pre = buildSieveDoc("W34DSieveNeg", true);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, "default", ctx);
    JstgVerify.verify(post);
    long rewrites = ctx.statsFor(StreamFoldFusionPass.NAME).counters()
        .getOrDefault("rewrote/bounded-coinductive-sieve", 0L);
    check("w34d-negative-no-fold", rewrites == 0,
        "rule fired while s4 is used twice, rewrites=" + rewrites);
    Compiled preC = compileDoc(pre);
    Compiled postC = compileDoc(post);
    checkLoader(preC, "negative-pre");
    checkLoader(postC, "negative-post");
    long[][] cases = {{10L, 2L}, {1L, 2L}, {0L, 2L}};
    for (long[] c : cases) {
      long expect = refSieveSum(c[0], c[1]);
      long gotPre = runEntry2(preC, pre.module(), "entry", c[0], c[1]).value();
      long gotPost = runEntry2(postC, post.module(), "entry", c[0], c[1]).value();
      if (gotPre != expect || gotPost != expect) {
        throw new AssertionError("FAIL w34d-negative-exec: count=" + c[0]
            + " lo=" + c[1] + " expect=" + expect
            + " pre=" + gotPre + " post=" + gotPost);
      }
    }
    check("w34d-negative-exec-agrees", true, cases.length + " pairs");
  }

  /**
   * Java reference: sum of the first {@code count} elements of
   * {@code sieve [lo..]} (head always kept; multiples of kept primes
   * dropped), mirroring the kernel's laziness exactly.
   */
  private static long refSieveSum(long count, long lo) {
    if (count <= 0) {
      return 0;
    }
    List<Long> kept = new ArrayList<>();
    long sum = 0;
    long c = lo;
    while (kept.size() < count) {
      boolean ok = true;
      for (long p : kept) {
        if (c % p == 0) {
          ok = false;
          break;
        }
      }
      if (ok) {
        kept.add(c);
        sum += c;
      }
      if (c == Long.MAX_VALUE) {
        break;
      }
      c++;
    }
    return sum;
  }

  // -------------------------------------------------------------- harness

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

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("loader-" + what, true, "");
    } catch (Loader.Rejected rej) {
      check("loader-" + what, false, String.valueOf(rej));
    }
  }

  private record RunResult(long value) {}

  private static RunResult runEntry2(
      Compiled c, String module, String entry, long arg0, long arg1) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    Info info = new Linker(files).link(module, entry, 2, List.of("int", "int"), List.of("int"));
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = arg0;
    f.w[1] = arg1;
    f.next = info;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return new RunResult(f.w[0]);
  }
}
