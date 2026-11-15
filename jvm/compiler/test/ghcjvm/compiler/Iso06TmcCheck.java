// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * ISO-06 Tail Modulo Cons compiler checks (ADR 0013 §1, isolated
 * experiment).
 *
 * <p>Legs:
 *
 * <ol>
 *   <li>Gate: {@code -Dghcjvm.codegen.tmc} defaults to {@code false} and is
 *       read dynamically, so harnesses can A/B both modes in one JVM.
 *   <li>Real GHC shapes: the actual {@code filter} closure from
 *       {@code .build/boot-archive/docs/GHC.Internal.List.jstg.json} (whose
 *       recursive call sits in a lazy {@code let}-bound thunk) is refused,
 *       so lazy termination semantics are untouched.
 *   <li>Synthetic strict shapes (evaluated {@code case self(..) of} under a
 *       fresh cons) are claimed; a battery of near-miss shapes is refused
 *       with machine-readable reasons.
 *   <li>End to end: a synthetic strict-{@code append} module compiled with
 *       the gate on emits TMC blocks, verifies in {@link Loader}, links,
 *       and runs to the exact list under {@link Dispatcher}; the gate-off
 *       compilation of the same module returns the identical list.
 *   <li>Deep O(1) stack: a 100,000-element strict append completes on a
 *       512-slot fiber with the gate on (plus an exact-output small-fuel
 *       run proving yield/resume preserves the loop state), while the
 *       legacy lowering faults on the same small fiber and agrees on a big
 *       one.
 * </ol>
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.Iso06TmcCheck} from the repository root (the real-shape
 * leg reads the boot-archive document relatively). Exits nonzero on any
 * failure.
 */
public final class Iso06TmcCheck {
  private Iso06TmcCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Iso06TmcCheck: " + name);
    }
    checks++;
    System.out.println("ok iso06 " + name);
  }

  private static void check(String name, boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError("Iso06TmcCheck: " + name + ": " + detail);
    }
    checks++;
    System.out.println("ok iso06 " + name);
  }

  private static void require(boolean ok, String message) {
    if (!ok) {
      throw new AssertionError(message);
    }
  }

  // ---------------------------------------------------------- JSTG builders

  private static Ident topId(String module, String name) {
    return new Ident("main:" + module + "." + name + ":v", "binding", "main", module, "v",
        name, null, -1);
  }

  private static Ident localId(String name, int ord) {
    return new Ident("v:" + name + "#" + ord, "binding", null, null, "v", name, null, ord);
  }

  private static Binder lb(Ident id) {
    return new Binder(id, List.of(Rep.LIFTED), false);
  }

  private static App v(Ident id) {
    return new App(id, List.of());
  }

  private static final Ident LIST_TYCON =
      new Ident("ghc-internal:GHC.Internal.Types.List:t", "tycon", "ghc-internal",
          "GHC.Internal.Types", "t", "List", null, -1);
  private static final Ident CONS_ID = new Ident(
      "ghc-internal:GHC.Internal.Types.:d", "constructor", "ghc-internal", "GHC.Internal.Types",
      "d", ":", null, -1);
  private static final Ident NIL_ID = new Ident(
      "ghc-internal:GHC.Internal.Types.[]d", "constructor", "ghc-internal", "GHC.Internal.Types",
      "d", "[]", null, -1);

  private static Map<String, Constructor> listCtors() {
    Constructor cons = new Constructor(CONS_ID, LIST_TYCON, 2, 2,
        List.of(Rep.LIFTED, Rep.LIFTED), null);
    Constructor nil = new Constructor(NIL_ID, LIST_TYCON, 1, 0, List.of(), null);
    return Map.of(cons.id().key(), cons, nil.id().key(), nil);
  }

  private record StrictAppend(Ident self, Closure closure) {}

  /** Canonical evaluated tail-modulo-cons: {@code append xs ys}. */
  private static StrictAppend strictAppend() {
    Ident self = topId("TmcAppend", "tmcAppend");
    Ident xs = localId("xs", 0);
    Ident ys = localId("ys", 1);
    Ident wild = localId("wild", 2);
    Ident x = localId("x", 3);
    Ident xsTail = localId("xsTail", 4);
    Ident t = localId("t", 5);
    AltType algList = new AltType("alg", 0, LIST_TYCON, null);
    AltType poly = new AltType("poly", 0, null, null);
    Expr innerTail = new ConE(CONS_ID, List.of(new VarArg(x), new VarArg(t)), List.of());
    CaseE inner = new CaseE(new App(self, List.of(new VarArg(xsTail), new VarArg(ys))),
        new Binder(t, List.of(Rep.LIFTED), false), poly,
        List.of(new Alt("default", null, null, List.of(), innerTail)));
    Alt nilAlt = new Alt("data", NIL_ID, null, List.of(), v(ys));
    Alt consAlt =
        new Alt("data", CONS_ID, null, List.of(lb(x), lb(xsTail)), inner);
    CaseE body = new CaseE(v(xs), new Binder(wild, List.of(Rep.LIFTED), false), algList,
        List.of(nilAlt, consAlt));
    Closure cl = new Closure("reentrant", "current", List.of(), List.of(lb(xs), lb(ys)), body,
        null, false);
    return new StrictAppend(self, cl);
  }

  private static TmcLowering.Decision decideAppend() {
    StrictAppend sa = strictAppend();
    return TmcLowering.decide(sa.self(), sa.closure(), listCtors());
  }

  private static void gateLegs() {
    String saved = System.getProperty("ghcjvm.codegen.tmc");
    try {
      // Wave 26A: TMC is on by default and on for "true"; any other
      // value (including "false" and junk) disables it.
      System.clearProperty("ghcjvm.codegen.tmc");
      check("gate-default-on", TmcLowering.isEnabled());
      System.setProperty("ghcjvm.codegen.tmc", "true");
      check("gate-toggle-on", TmcLowering.isEnabled());
      System.setProperty("ghcjvm.codegen.tmc", "false");
      check("gate-toggle-off", !TmcLowering.isEnabled());
      System.setProperty("ghcjvm.codegen.tmc", "banana");
      check("gate-junk-stays-off", !TmcLowering.isEnabled());
    } finally {
      if (saved == null) {
        System.clearProperty("ghcjvm.codegen.tmc");
      } else {
        System.setProperty("ghcjvm.codegen.tmc", saved);
      }
    }
    check("gate-restored-on", TmcLowering.isEnabled());
  }

  private static void analyzerLegs() {
    TmcLowering.Decision append = decideAppend();
    check("strict-append-claimed", append.claimed(), append.reason());
    check("strict-append-no-slots", append.plan().slotVars().size() == 1,
        String.valueOf(append.plan().slotVars()));
    check("strict-append-next",
        append.plan().nextArgs().size() == 2, String.valueOf(append.plan().nextArgs()));
    // Strict map with a computed head: head bound before the call (inside
    // the cons arm), still claimed.
    StrictAppend base = strictAppend();
    Ident f = localId("f", 10);
    Ident h = localId("h", 11);
    CaseE baseOuter = (CaseE) base.closure().body();
    Alt baseCons = baseOuter.alts().get(1);
    CaseE baseInner = (CaseE) baseCons.rhs();
    CaseE mapInner = new CaseE(
        new App(base.self(), List.of(new VarArg(f),
            new VarArg(baseCons.binders().get(1).id()))),
        baseInner.binder(), baseInner.altType(), baseInner.alts());
    Expr mapConsRhs = new LetE(false, false,
        List.of(new Bind(lb(h),
            new Closure("updatable", "current",
                List.of(f, baseCons.binders().get(0).id()), List.of(),
                new App(f, List.of(new VarArg(baseCons.binders().get(0).id()))), null, false))),
        mapInner);
    Alt mapConsAlt = new Alt("data", CONS_ID, null, baseCons.binders(), mapConsRhs);
    Alt mapNilAlt = new Alt("data", NIL_ID, null, List.of(),
        new ConE(NIL_ID, List.of(), List.of()));
    CaseE mapOuter = new CaseE(baseOuter.scrut(), baseOuter.binder(), baseOuter.altType(),
        List.of(mapNilAlt, mapConsAlt));
    Closure mapHead = new Closure("reentrant", "current", List.of(),
        List.of(lb(f), lb(base.closure().args().get(0).id())), mapOuter, null, false);
    TmcLowering.Decision mapClaim = TmcLowering.decide(base.self(), mapHead, listCtors());
    check("strict-map-head-claimed", mapClaim.claimed(), mapClaim.reason());
    check("strict-map-head-binds", mapClaim.plan().headBinds().size() == 1,
        String.valueOf(mapClaim.plan().headBinds().size()));
    // Lazy tail: the recursive call sits in a let-bound thunk (real GHC map/filter shape).
    Ident ys = localId("ys", 12);
    Ident y = localId("y", 13);
    CaseE lazyBody = (CaseE) base.closure().body();
    Alt lazyCons = lazyBody.alts().get(1);
    Expr lazyRhs = new LetE(false, false,
        List.of(new Bind(lb(ys),
            new Closure("updatable", "current", List.of(), List.of(),
                new App(base.self(), List.of(new VarArg(lazyCons.binders().get(1).id()))), null,
                false))),
        new ConE(CONS_ID, List.of(new VarArg(y), new VarArg(ys)), List.of()));
    Alt lazyConsAlt =
        new Alt("data", CONS_ID, null, List.of(lb(y), lazyCons.binders().get(1)), lazyRhs);
    CaseE lazyOuter = new CaseE(lazyBody.scrut(), lazyBody.binder(), lazyBody.altType(),
        List.of(lazyBody.alts().get(0), lazyConsAlt));
    Closure lazyCl = new Closure("reentrant", "current", List.of(),
        List.of(lb(f), lb(base.closure().args().get(0).id())), lazyOuter, null, false);
    TmcLowering.Decision lazy = TmcLowering.decide(base.self(), lazyCl, listCtors());
    check("lazy-tail-refused", !lazy.claimed(), lazy.reason());
    // Recursive call in the base alternative: refused.
    Alt recBase = new Alt("data", NIL_ID, null, List.of(),
        new App(base.self(), List.of(new VarArg(base.closure().args().get(0).id()))));
    CaseE recBaseOuter = new CaseE(lazyBody.scrut(), lazyBody.binder(), lazyBody.altType(),
        List.of(recBase, lazyBody.alts().get(1)));
    Closure recBaseCl = new Closure("reentrant", "current", List.of(),
        List.of(lb(base.closure().args().get(0).id()), lb(ys)), recBaseOuter, null, false);
    TmcLowering.Decision recBaseD = TmcLowering.decide(base.self(), recBaseCl, listCtors());
    check("base-recursion-refused", !recBaseD.claimed(), recBaseD.reason());
    // Literal next argument: refused (V1 carries variables only).
    CaseE appBody = (CaseE) base.closure().body();
    Alt appCons = appBody.alts().get(1);
    CaseE appInner = (CaseE) appCons.rhs();
    App appScrut = (App) appInner.scrut();
    App litScrut = new App(appScrut.fun(),
        List.of(appScrut.args().get(0),
            new LitArg(new Lit("number", "int", "1", null, null, null, null, null))));
    CaseE litInner = new CaseE(litScrut, appInner.binder(), appInner.altType(), appInner.alts());
    Alt litConsAlt =
        new Alt("data", CONS_ID, null, appCons.binders(), litInner);
    CaseE litOuter = new CaseE(appBody.scrut(), appBody.binder(), appBody.altType(),
        List.of(appBody.alts().get(0), litConsAlt));
    Closure litCl = new Closure("reentrant", "current", List.of(),
        List.of(lb(base.closure().args().get(0).id()), lb(ys)), litOuter, null, false);
    TmcLowering.Decision litD = TmcLowering.decide(base.self(), litCl, listCtors());
    check("litarg-next-refused", !litD.claimed(), litD.reason());
    // A second self-call hiding in a head binding: refused.
    CaseE dblBody = (CaseE) base.closure().body();
    Alt dblCons = dblBody.alts().get(1);
    Bind extraCall = new Bind(lb(h),
        new Closure("updatable", "current", List.of(), List.of(),
            new App(base.self(), List.of(new VarArg(dblCons.binders().get(1).id()))), null,
            false));
    CaseE dblInner = (CaseE) dblCons.rhs();
    Expr dblRhs =
        new LetE(false, false, List.of(extraCall), dblInner);
    Alt dblConsAlt = new Alt("data", CONS_ID, null, dblCons.binders(), dblRhs);
    CaseE dblOuter = new CaseE(dblBody.scrut(), dblBody.binder(), dblBody.altType(),
        List.of(dblBody.alts().get(0), dblConsAlt));
    Closure dblCl = new Closure("reentrant", "current", List.of(),
        List.of(lb(base.closure().args().get(0).id()), lb(ys)), dblOuter, null, false);
    TmcLowering.Decision dblD = TmcLowering.decide(base.self(), dblCl, listCtors());
    check("double-recursion-refused", !dblD.claimed(), dblD.reason());
  }

  private static void realShapeLegs() throws Exception {
    Path doc = Path.of(".build/boot-archive/docs/GHC.Internal.List.jstg.json");
    require(Files.isRegularFile(doc), "boot-archive List doc missing: " + doc);
    byte[] bytes = Files.readAllBytes(doc);
    Doc program = Reader.read(bytes);
    Closure filter = null;
    Ident self = null;
    for (Item item : program.bindings()) {
      if (!(item instanceof Jstg.BindGroup g)) {
        continue;
      }
      for (Bind b : g.binds()) {
        if (b.rhs() instanceof Closure cl
            && "filter".equals(b.binder().id().name())
            && "GHC.Internal.List".equals(b.binder().id().module())) {
          filter = cl;
          self = b.binder().id();
        }
      }
    }
    require(filter != null && self != null, "real filter closure not found");
    // The real filter recurses through a let-bound updatable thunk
    // (filter_sat), never through an evaluated case: the analyzer must
    // refuse it so lazy termination semantics are preserved.
    TmcLowering.Decision d = TmcLowering.decide(self, filter, program.constructors());
    check("real-filter-refused", !d.claimed(), d.reason());
    boolean lazyTail = d.reason() != null
        && (d.reason().contains("no evaluated self-call") || d.reason().contains("cons arm"));
    check("real-filter-lazy-reason", lazyTail, d.reason());
  }

  // ------------------------------------------------- synthetic module JSON

  private static String q(String s) {
    return "\"" + s + "\"";
  }

  private static String topIdent(String name) {
    return "{\"entity\":\"binding\",\"module\":\"Iso06TmcEntry\",\"name\":" + q(name)
        + ",\"ns\":\"v\",\"unit\":\"main\"}";
  }

  private static String localIdent(String name, int ord) {
    return "{\"entity\":\"binding\",\"name\":" + q(name) + ",\"ns\":\"v\",\"ord\":" + ord + "}";
  }

  private static String binder(String id, boolean exported) {
    return (exported ? "{\"exported\":true," : "{") + "\"id\":" + id + ",\"reps\":[\"lifted\"]}";
  }

  private static String varApp(String id) {
    return "{\"args\":[],\"e\":\"app\",\"fun\":" + id + "}";
  }

  private static String consIdJson() {
    return "{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\",\"name\":\":\",\"ns\":\"d\","
        + "\"unit\":\"ghc-internal\"}";
  }

  private static String nilIdJson() {
    return "{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\",\"name\":\"[]\",\"ns\":\"d\","
        + "\"unit\":\"ghc-internal\"}";
  }

  private static String listTyconJson() {
    return "{\"entity\":\"tycon\",\"module\":\"GHC.Internal.Types\",\"name\":\"List\",\"ns\":\"t\","
        + "\"unit\":\"ghc-internal\"}";
  }

  /** Strict {@code tmcAppend} module: the canonical evaluated tail-modulo-cons shape. */
  private static String syntheticDoc() {
    String self = topIdent("tmcAppend");
    String xs = localIdent("xs", 0);
    String ys = localIdent("ys", 1);
    String wild = localIdent("wild", 2);
    String x = localIdent("x", 3);
    String xsTail = localIdent("xsTail", 4);
    String t = localIdent("t", 5);
    String consCall = "{\"args\":[{\"var\":" + xsTail + "},{\"var\":" + ys
        + "}],\"e\":\"app\",\"fun\":" + self + "}";
    String consCell = "{\"arg_reps\":[],\"args\":[{\"var\":" + x + "},{\"var\":" + t
        + "}],\"con\":" + consIdJson() + ",\"e\":\"con\"}";
    String inner = "{\"alt_type\":{\"t\":\"alg\",\"tycon\":" + listTyconJson() + "},\"alts\":[{"
        + "\"binders\":[],\"con\":{\"c\":\"default\"},\"rhs\":" + consCell + "}],\"binder\":"
        + binder(t, false) + ",\"e\":\"case\",\"scrut\":" + consCall + "}";
    String nilAlt = "{\"binders\":[],\"con\":{\"c\":\"data\",\"con\":" + nilIdJson() + "},\"rhs\":"
        + varApp(ys) + "}";
    String consAlt = "{\"binders\":[" + binder(x, false) + "," + binder(xsTail, false) + "],"
        + "\"con\":{\"c\":\"data\",\"con\":" + consIdJson() + "},\"rhs\":" + inner + "}";
    String body = "{\"alt_type\":{\"t\":\"alg\",\"tycon\":" + listTyconJson() + "},\"alts\":["
        + nilAlt + "," + consAlt + "],\"binder\":" + binder(wild, false) + ",\"e\":\"case\","
        + "\"scrut\":" + varApp(xs) + "}";
    String rhs = "{\"args\":[" + binder(xs, false) + "," + binder(ys, false) + "],\"body\":"
        + body + ",\"ccs\":\"dont-care\",\"free\":[],\"kind\":\"closure\",\"type_reps\":[\"lifted\"],"
        + "\"update\":\"reentrant\"}";
    String bind = "{\"binder\":" + binder(self, true) + ",\"rhs\":" + rhs + "}";
    String consCtor = "{\"field_reps\":[\"lifted\",\"lifted\"],\"id\":" + consIdJson() + ","
        + "\"rep_arity\":2,\"tag\":2,\"tycon\":" + listTyconJson() + "}";
    String nilCtor = "{\"field_reps\":[],\"id\":" + nilIdJson() + ",\"rep_arity\":0,\"tag\":1,"
        + "\"tycon\":" + listTyconJson() + "}";
    return "{\"bindings\":[{\"binds\":[" + bind + "],\"kind\":\"bind\",\"rec\":true}],"
        + "\"constructors\":[" + consCtor + "," + nilCtor + "],"
        + "\"externals\":[{\"arity\":0,\"details\":\"other\",\"id\":{\"entity\":\"binding\","
        + "\"module\":\"GHC.Internal.Prim\",\"name\":\"realWorld#\",\"ns\":\"v\","
        + "\"unit\":\"ghc-internal\"},\"lf\":\"absent\",\"reps\":[]}],"
        + "\"format\":\"jstg\",\"interface\":{\"hash\":\"00000000000000000000000000000000\","
        + "\"imports\":[]},\"module\":{\"name\":\"Iso06TmcEntry\",\"unit\":\"main\"},"
        + "\"opt\":\"-O0\",\"opt_flags\":[\"Opt_ForceRecomp\"],"
        + "\"producer\":{\"frontend\":\"iso06-tmc-check\",\"ghc\":\"9.14\"},"
        + "\"profile\":{\"jstg_abi\":\"jstg-2.2-draft\",\"machine_model\":\"jvm64\","
        + "\"profile_id\":\"stable-ghc-9.14\",\"source_profile\":\"stable-ghc-9.14\","
        + "\"word_bits\":64},\"requires\":[],\"tycons\":[],\"version\":\"2.2-draft\"}";
  }

  // ------------------------------------------------------- end-to-end legs

  private static final Info TMC_CONS = Info.constructor("Iso06Tmc.Cons", 2,
      new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"head", "tail"});
  private static final Info TMC_NIL_INFO =
      Info.constructor("Iso06Tmc.Nil", 1, new byte[0], new String[0]);
  private static final Info TMC_INT =
      Info.constructor("Iso06Tmc.I#", 1, new byte[] {Abi.REP_WORD}, new String[] {"word"});
  private static final Con TMC_NIL = new Con.C0(TMC_NIL_INFO);

  private record Compiled(Map<String, byte[]> entries, String internal) {}

  private static Compiled compileModule(boolean tmc) throws Throwable {
    String saved = System.getProperty("ghcjvm.codegen.tmc");
    try {
      if (tmc) {
        System.clearProperty("ghcjvm.codegen.tmc");
      } else {
        System.setProperty("ghcjvm.codegen.tmc", "false");
      }
      TmcLowering.drainStatsFull();
      Path work = Files.createTempDirectory("iso06-tmc");
      Path jstg = work.resolve("Iso06TmcEntry.jstg.json");
      Files.writeString(jstg, syntheticDoc(), StandardCharsets.UTF_8);
      Map<String, byte[]> entries;
      try {
        entries = Main.compile(List.of(jstg));
      } catch (Exception e) {
        throw new AssertionError("synthetic module refused at compile (tmc=" + tmc + ")", e);
      }
      return new Compiled(entries, "hs/main/Iso06TmcEntry");
    } finally {
      if (saved == null) {
        System.clearProperty("ghcjvm.codegen.tmc");
      } else {
        System.setProperty("ghcjvm.codegen.tmc", saved);
      }
    }
  }

  private static long[] emittedTmcCalls(Compiled compiled) throws Exception {
    byte[] code = compiled.entries().get(compiled.internal() + ".class");
    require(code != null && code.length > 0, "entry class missing");
    List<CodeElement> els = ClassFile.of().parse(code).methods().stream()
        .flatMap(m -> m.code().stream()).flatMap(b -> b.elementStream()).toList();
    long tmc = els.stream()
        .filter(e -> e instanceof InvokeInstruction i
            && i.opcode() == Opcode.INVOKESTATIC
            && i.method().owner().asInternalName().equals("ghcjvm/rts/Con")
            && i.method().name().stringValue().startsWith("tmc"))
        .count();
    long seals = els.stream()
        .filter(e -> e instanceof InvokeInstruction i
            && i.opcode() == Opcode.INVOKESTATIC
            && i.method().owner().asInternalName().equals("ghcjvm/rts/Con")
            && i.method().name().stringValue().equals("tmcSeal"))
        .count();
    return new long[] {tmc, seals};
  }

  private record RunResult(int status, Object value, long yields, String fault) {}

  private static Object buildInput(long[] values) {
    Object tail = TMC_NIL;
    for (int i = values.length - 1; i >= 0; i--) {
      tail = new Con.R2(TMC_CONS, new Con.W1(TMC_INT, values[i]), tail);
    }
    return tail;
  }

  /** True for either sealed-spine cell shape (ordinary or TMC-built). */
  private static boolean isConsCell(Object o) {
    return o instanceof Con.R2 || o instanceof Con.TmcR2;
  }

  private static Object cellHead(Object o) {
    return ((Con) o).ref(0);
  }

  private static Object cellTail(Object o) {
    return ((Con) o).ref(1);
  }

  private static long listSum(Object list) {
    long sum = 0;
    Object cur = list;
    while (isConsCell(cur)) {
      sum += ((Con.W1) cellHead(cur)).w0;
      cur = cellTail(cur);
    }
    require(cur == TMC_NIL, "result spine does not end at NIL");
    return sum;
  }

  private static long listLength(Object list) {
    long n = 0;
    Object cur = list;
    while (isConsCell(cur)) {
      cur = cellTail(cur);
      n++;
    }
    require(cur == TMC_NIL, "result spine does not end at NIL");
    return n;
  }

  private static RunResult runAppend(Compiled compiled, Object xs, Object ys, long fuel,
      int stackLimit) throws Exception {
    Map<String, byte[]> byInternal = new HashMap<>();
    for (Map.Entry<String, byte[]> e : compiled.entries().entrySet()) {
      if (e.getKey().endsWith(".class")) {
        String key = e.getKey();
        byInternal.put(key.substring(0, key.length() - ".class".length()), e.getValue());
      }
    }
    Loader loader = new Loader(byInternal);
    try {
      loader.verify(compiled.internal(), compiled.internal());
    } catch (Loader.Rejected e) {
      throw new AssertionError("loader rejected TMC output", e);
    }
    Info entry;
    try {
      entry = new Linker(compiled.entries()).link("Iso06TmcEntry", "tmcAppend", 2,
          List.of("lifted", "lifted"), List.of("lifted"));
    } catch (Exception e) {
      throw new AssertionError("entry refused at link", e);
    }
    Fiber fiber = new Fiber(fuel, stackLimit, true);
    require(fiber.reserve(0, 1), "cannot reserve STOP frame");
    fiber.pushInfo(Stop.frame(0, 1));
    fiber.r[0] = xs;
    fiber.r[1] = ys;
    fiber.next = entry;
    int status = Dispatcher.run(fiber);
    return new RunResult(status, fiber.r[0], fiber.yields, fiber.faultMessage());
  }

  private static void endToEndLegs() throws Throwable {
    Compiled on = compileModule(true);
    long[] statsOn = TmcLowering.drainStatsFull();
    check("tmc-emitted", statsOn[2] >= 1, "emissions=" + statsOn[2]);
    long[] calls = emittedTmcCalls(on);
    check("tmc-protocol-present", calls[0] >= 3, "tmc calls=" + calls[0]);
    check("tmc-seal-present", calls[1] >= 1, "seals=" + calls[1]);
    Object single = buildInput(new long[] {7});
    RunResult small = runAppend(on, buildInput(new long[] {1, 2, 3, 4, 5}), single,
        100_000, 10_000);
    check("tmc-small-done", small.status() == Abi.DONE,
        "status=" + small.status() + " fault=" + small.fault());
    check("tmc-small-length", listLength(small.value()) == 6,
        "length=" + listLength(small.value()));
    check("tmc-small-sum", listSum(small.value()) == 22, "sum=" + listSum(small.value()));
    Object cur = small.value();
    long expect = 1;
    while (isConsCell(cur)) {
      long got = ((Con.W1) cellHead(cur)).w0;
      long want = expect <= 5 ? expect : 7;
      require(got == want, "element drift at position " + expect + ": " + got);
      cur = cellTail(cur);
      expect++;
    }
    check("tmc-small-exact", expect == 7, "walked=" + expect);
    Compiled off = compileModule(false);
    long[] statsOff = TmcLowering.drainStatsFull();
    check("legacy-no-emissions", statsOff[2] == 0, "emissions=" + statsOff[2]);
    long[] offCalls = emittedTmcCalls(off);
    check("legacy-no-tmc-calls", offCalls[0] == 0, "tmc calls=" + offCalls[0]);
    RunResult smallOff = runAppend(off, buildInput(new long[] {1, 2, 3, 4, 5}), single,
        100_000, 10_000);
    check("legacy-small-done", smallOff.status() == Abi.DONE,
        "status=" + smallOff.status() + " fault=" + smallOff.fault());
    check("parity-small", listSum(smallOff.value()) == listSum(small.value())
        && listLength(smallOff.value()) == listLength(small.value()), "legacy output drift");
  }

  private static void deepStackLegs() throws Throwable {
    int n = 100_000;
    long[] values = new long[n];
    for (int i = 0; i < n; i++) {
      values[i] = i;
    }
    long wantSum = 0;
    for (long v : values) {
      wantSum += v;
    }
    wantSum += 7;
    Object ys = buildInput(new long[] {7});
    Compiled on = compileModule(true);
    RunResult deep = runAppend(on, buildInput(values), ys, 10_000_000L, 512);
    check("tmc-deep-done", deep.status() == Abi.DONE,
        "status=" + deep.status() + " fault=" + deep.fault());
    check("tmc-deep-length", listLength(deep.value()) == n + 1,
        "length=" + listLength(deep.value()));
    check("tmc-deep-sum", listSum(deep.value()) == wantSum, "payload drift");
    RunResult bounced = runAppend(on, buildInput(values), ys, 1_000L, 100_000);
    check("tmc-bounce-done", bounced.status() == Abi.DONE,
        "status=" + bounced.status() + " fault=" + bounced.fault());
    check("tmc-bounce-yielded", bounced.yields() > 0, "yields=" + bounced.yields());
    check("tmc-bounce-sum", listSum(bounced.value()) == wantSum, "payload drift");
    Compiled off = compileModule(false);
    RunResult parity = runAppend(off, buildInput(values), ys, 10_000_000L, 10_000_000);
    check("legacy-deep-done", parity.status() == Abi.DONE,
        "status=" + parity.status() + " fault=" + parity.fault());
    check("parity-deep", listSum(parity.value()) == wantSum
        && listLength(parity.value()) == n + 1, "legacy output drift");
    RunResult legacySmall = runAppend(off, buildInput(values), ys, 10_000_000L, 512);
    check("legacy-small-stack-faults", legacySmall.status() != Abi.DONE,
        "legacy unexpectedly O(1): status=" + legacySmall.status());
  }

  public static void main(String[] args) throws Throwable {
    gateLegs();
    analyzerLegs();
    realShapeLegs();
    endToEndLegs();
    deepStackLegs();
    System.out.println("iso06-tmc-cases " + checks);
  }
}
