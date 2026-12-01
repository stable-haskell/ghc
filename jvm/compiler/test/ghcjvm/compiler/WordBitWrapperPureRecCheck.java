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
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.NewObjectInstruction;
import java.lang.classfile.instruction.TypeCheckInstruction;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Slot-3 slice-C check: the recursive word-bit wrapper loop ({@code sfw_go})
 * reaches a {@code $pureRec} worker with zero heap traffic on its hot path.
 *
 * <p>What is proven here, and how:
 *
 * <ul>
 *   <li>Regression: a recursive worker that reboxes one word ({@code let bw
 *   = W64# x}), scrutinizes two saturated word-bit call sites over that box
 *   with single-alternative unboxed cases and dead case binders, and loops
 *   back on the unboxed payloads is admitted to {@code $pureRec} (data
 *   alternatives thread their binders into the arm scope, including through
 *   frontend-shaped {@code alg} cases that carry no declared rep). The hot
 *   worker emits no {@code NEW Con$W1}, no {@code Thunk.unwrapIfCon}, no
 *   {@code checkcast}, no {@code getfield w0}, and no allocation charge,
 *   while keeping the {@code Long.bitCount}/{@code reverseBytes} fast path;
 *   the driver invokes the worker and {@code Loader.check} stays green.</li>
 *   <li>Positive: linked execution through the verifying loader is exact
 *   against independent Java oracles over word edges (0, 1, -1, min/max,
 *   alternating-bit constants) and countdown edges (0, 1, many).</li>
 *   <li>Negative (fail-closed): an aliased box (site actual plus case
 *   scrutinee) materializes with its legacy unwrap; a box returned to the
 *   caller materializes; a default arm keeps the result box; a live case
 *   binder keeps the call-site box; a site over a never-evaluated formal and
 *   a site over a shadowed lazy reference field both keep the guard edge
 *   ({@code unwrapIfCon} plus {@code instanceof}). Every negative stays
 *   exact.</li>
 * </ul>
 *
 * <p>Every gate keys on constructor shapes, alternative counts, binder lanes,
 * and evaluated-ness: no workload, benchmark, module, or symbol recognition.
 */
public final class WordBitWrapperPureRecCheck {
  private WordBitWrapperPureRecCheck() {}

  static final List<String> FAILURES = new ArrayList<>();
  static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  static final List<Rep> INTS = List.of(Rep.INT);
  static final List<Rep> WORD64S = List.of(Rep.WORD64);
  static final List<Rep> WORDS = List.of(Rep.WORD);

  static int ord = 0;

  static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok said: " : "FAIL said: ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, ord++);
  }

  static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  static Binder lb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  static Binder tb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  static Lit intLit(String v) {
    return new Lit("number", "int", v, null, null, null, null, null);
  }

  static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(tb(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  /** Frontend-shaped data case: {@code alg} carries no declared rep. */
  static AltType algAlt() {
    return new AltType("alg", 0, null, null);
  }

  static AltType primAlt(Rep r) {
    return new AltType("prim", 0, null, r);
  }

  static Expr primBind(OpE op, Ident b, Expr body) {
    return new CaseE(op, lb(b, INTS), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), body)));
  }

  static Doc docOfUnit(String unit, String module, List<BindGroup> groups,
      Map<String, Constructor> ctors, Map<String, External> externals) {
    return new Doc(unit, module, List.of(), new ArrayList<Item>(groups), ctors,
        Map.of(), externals,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  static final String POP = "$fBitsWord64_$cpopCount";
  static final String SWP = "byteSwap64";

  static final Ident W64 = conIdent("ghc-internal", "GHC.Internal.Word", "W64#");
  static final Ident IHASH = conIdent("ghc-internal", "GHC.Internal.Types", "I#");
  static final Ident PAIR = conIdent("u", "MW", "P");

  static Map<String, Constructor> boxCtors() {
    Map<String, Constructor> c = new LinkedHashMap<>();
    c.put(W64.key(), new Constructor(W64, null, 1, 1, WORD64S, null));
    c.put(IHASH.key(), new Constructor(IHASH, null, 1, 1, INTS, null));
    return c;
  }

  static Map<String, Constructor> pairCtors() {
    Map<String, Constructor> c = boxCtors();
    c.put(PAIR.key(), new Constructor(PAIR, null, 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    return c;
  }

  static void addWordExternals(Map<String, External> ext, String unit, String module,
      String pop, String swap) {
    for (String n : List.of(pop, swap)) {
      Ident f = gid(unit, module, n);
      ext.put(f.key(), new External(f, 1, "function", "", LIFTED, false));
    }
  }

  // Stub definitions for linking: exact primop reference implementations.
  static Bind mkPopStub(Ident f) {
    Ident a = lid("psa");
    Ident w = lid("psw");
    Ident r = lid("psr");
    Ident ri = lid("psri");
    Ident b = lid("psb");
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", IHASH, List.of(new VarArg(ri)), List.of()))),
        new App(b, List.of()));
    body = primBind(new OpE(primop("word2Int#"), List.of(new VarArg(r)), INTS, null), ri, body);
    body = new CaseE(new OpE(primop("popCnt64#"), List.of(new VarArg(w)), WORDS, null),
        lb(r, WORDS), primAlt(Rep.WORD),
        List.of(new Alt("default", null, null, List.of(), body)));
    body = new CaseE(new App(a, List.of()), lb(lid("pscb"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(w, WORD64S)), body)));
    return fun(f, List.of(lb(a, LIFTED)), LIFTED, body);
  }

  static Bind mkSwapStub(Ident f) {
    Ident a = lid("xsa");
    Ident w = lid("xsw");
    Ident s = lid("xss");
    Ident b = lid("xsb");
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", W64, List.of(new VarArg(s)), List.of()))),
        new App(b, List.of()));
    body = new CaseE(new OpE(primop("byteSwap64#"), List.of(new VarArg(w)), WORD64S, null),
        lb(s, WORD64S), primAlt(Rep.WORD64),
        List.of(new Alt("default", null, null, List.of(), body)));
    body = new CaseE(new App(a, List.of()), lb(lid("xscb"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(w, WORD64S)), body)));
    return fun(f, List.of(lb(a, LIFTED)), LIFTED, body);
  }

  static Doc stubModule(String unit, String module, String pop, String swap) {
    List<Bind> binds = new ArrayList<>();
    binds.add(mkPopStub(gid(unit, module, pop)));
    binds.add(mkSwapStub(gid(unit, module, swap)));
    return docOfUnit(unit, module, List.of(new BindGroup(false, binds)), boxCtors(), Map.of());
  }

  record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  static void debugVerdicts(String tag, Doc doc) {
    Map<String, Closure> fns = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure cl) {
            fns.put(b.binder().id().key(), cl);
          }
        }
      }
    }
    Map<String, List<Rep>> fields = new LinkedHashMap<>();
    for (Constructor kc : doc.constructors().values()) {
      fields.put(kc.id().key(), kc.fieldReps());
    }
    Map<String, PureWorkerLowering.Verdict> vs = PureWorkerLowering.analyze(
        fns, fns, fields::get, k -> false);
    for (Map.Entry<String, PureWorkerLowering.Verdict> e : vs.entrySet()) {
      System.err.println("DEBUG verdict " + tag + " " + e.getKey() + " -> " + e.getValue());
    }
    System.err.println("DEBUG called " + tag + " -> "
        + PureWorkerLowering.calledKeys(fns, fns));
  }

  static Compiled compileDoc(Doc doc, Map<String, Doc> extra) throws Exception {
    Map<String, Doc> all = new LinkedHashMap<>();
    all.put(doc.module(), doc);
    if (extra != null) {
      all.putAll(extra);
    }
    Admission admission = new Admission(all);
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

  static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("regression " + what + " passes the verifying loader", true, "");
    } catch (Loader.Rejected rej) {
      check("regression " + what + " passes the verifying loader", false, String.valueOf(rej));
    }
  }

  static Map<String, byte[]> filesOf(String className, byte[] bytes, Codegen cg,
      List<Admission.Verdict> order) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(className + ".class", bytes);
    files.put(className + ".link.json", cg.manifest(order).getBytes(StandardCharsets.UTF_8));
    return files;
  }

  static int pump(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  static long runWords(Info entry, long... words) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.fuel = 1L << 55;
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    f.pushInfo(Stop.frame(1, 0));
    f.next = entry;
    int status = pump(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  static Object runRefs(Info entry, Object... refs) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.fuel = 1L << 55;
    if (!f.reserve(4, 64)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.pushInfo(Stop.frame(0, 1));
    f.next = entry;
    int status = pump(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE got " + status + " fault=" + f.faultMessage());
    }
    return f.r[0];
  }

  static long runMixed(Info entry, long n, long acc, Object box) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.fuel = 1L << 55;
    if (!f.reserve(4, 64)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.w[0] = n;
    f.w[1] = acc;
    f.r[0] = box;
    f.pushInfo(Stop.frame(1, 0));
    f.next = entry;
    int status = pump(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  static long unboxW(Object box) {
    if (box instanceof Con.W1 w) {
      return w.w0;
    }
    throw new IllegalStateException("not a W1: " + box);
  }

  static Object boxW64(long w) {
    return Con.make(Info.constructor("T:W64#", 1, new byte[] {Abi.REP_WORD}), new long[] {w},
        new Object[0]);
  }

  record MethodFeatures(String name, long newW1, long unwrap, long checkcastW1,
      long instanceOfW1, long getfieldW0, long charge, long bitCount) {}

  static MethodFeatures scanMethod(MethodModel m) {
    long nw = 0;
    long uw = 0;
    long cc = 0;
    long io = 0;
    long gf = 0;
    long ch = 0;
    long bc = 0;
    if (m.code().isPresent()) {
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof NewObjectInstruction ni) {
          if (ni.className().asInternalName().equals("ghcjvm/rts/Con$W1")) {
            nw++;
          }
        } else if (el instanceof InvokeInstruction iv) {
          String o = iv.owner().asInternalName();
          String n = iv.name().stringValue();
          if (o.equals("ghcjvm/rts/Thunk") && n.equals("unwrapIfCon")) {
            uw++;
          } else if (o.equals("ghcjvm/rts/AllocationCharge") && n.equals("chargeAfterSuccess")) {
            ch++;
          } else if (o.equals("java/lang/Long")
              && (n.equals("bitCount") || n.equals("numberOfLeadingZeros")
                  || n.equals("numberOfTrailingZeros") || n.equals("reverseBytes")
                  || n.equals("reverse"))) {
            bc++;
          }
        } else if (el instanceof TypeCheckInstruction tc) {
          if (tc.type().asInternalName().equals("ghcjvm/rts/Con$W1")) {
            if (tc.opcode() == Opcode.CHECKCAST) {
              cc++;
            } else if (tc.opcode() == Opcode.INSTANCEOF) {
              io++;
            }
          }
        } else if (el instanceof FieldInstruction fi) {
          if (fi.field().owner().asInternalName().equals("ghcjvm/rts/Con$W1")
              && fi.field().name().stringValue().equals("w0")) {
            gf++;
          }
        }
      }
    }
    return new MethodFeatures(m.methodName().stringValue(), nw, uw, cc, io, gf, ch, bc);
  }

  static List<MethodFeatures> scanPureRec(byte[] bytes) throws Exception {
    ClassModel cm = ClassFile.of().parse(bytes);
    List<MethodFeatures> out = new ArrayList<>();
    for (MethodModel m : cm.methods()) {
      if (m.methodName().stringValue().contains("$pureRec")) {
        out.add(scanMethod(m));
      }
    }
    return out;
  }

  static List<MethodFeatures> scanPure(byte[] bytes) throws Exception {
    ClassModel cm = ClassFile.of().parse(bytes);
    List<MethodFeatures> out = new ArrayList<>();
    for (MethodModel m : cm.methods()) {
      if (m.methodName().stringValue().contains("$pure")
          && !m.methodName().stringValue().contains("$pureRec")) {
        out.add(scanMethod(m));
      }
    }
    return out;
  }

  // Eager driver that boxes its argument, calls the target leaf, and returns
  // the result box: the call puts the leaf in pureCalled so its $pure worker
  // is emitted, while the driver itself stays eager ($direct) and never
  // pollutes the $pure bytecode counts.
  static Bind mkBoxDriver(String module, String goName, String tgtName,
      Ident resCon, List<Rep> fieldRep) {
    Ident go = gid("u", module, goName);
    Ident tgt = gid("u", module, tgtName);
    Ident w = lid("dr" + goName + "w");
    Ident x = lid("dr" + goName + "x");
    Ident b = lid("dr" + goName + "b");
    Ident q = lid("dr" + goName + "q");
    Expr inner = new CaseE(new App(tgt, List.of(new VarArg(x))), lb(b, LIFTED), algAlt(),
        List.of(new Alt("data", resCon, null, List.of(lb(q, fieldRep)),
            new App(b, List.of()))));
    Expr body = new CaseE(new App(w, List.of()), lb(lid("dr" + goName + "cb"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(x, WORD64S)), inner)));
    return fun(go, List.of(lb(w, LIFTED)), LIFTED, body);
  }

  static boolean hasPureRecInvoke(byte[] bytes, String internal) throws Exception {
    ClassModel cm = ClassFile.of().parse(bytes);
    for (MethodModel m : cm.methods()) {
      if (m.methodName().stringValue().contains("$pureRec")) {
        continue;
      }
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(internal)
            && inv.method().name().stringValue().contains("$pureRec")) {
          return true;
        }
      }
    }
    return false;
  }

  static final long[] WEDGES = {0L, 1L, -1L, 7L, 0x8000000000000000L, Long.MAX_VALUE,
      Long.MIN_VALUE, 0x0123456789ABCDEFL, 0xFEDCBA9876543210L};

  static long wantSfw(long n, long acc, long w) {
    for (long i = 0; i < n; i++) {
      acc += (long) Long.bitCount(w);
      w = Long.reverseBytes(w);
    }
    return acc;
  }

  // sfw_go n acc x = case n of { 0# -> acc; _ ->
  //   let bw = W64# x in
  //   case POP bw of I# p ->
  //   case SWP bw of W64# s ->
  //   case n -# 1# of n1 ->
  //   case acc +# p of a1 ->
  //   sfw_go n1 a1 s }
  static Bind mkSfwGo() {
    Ident go = gid("u", "MW", "sfw_go");
    Ident pop = gid("ghc-internal", "GHC.Internal.Word", POP);
    Ident swp = gid("ghc-internal", "GHC.Internal.Word", SWP);
    Ident n = lid("swn");
    Ident acc = lid("swa");
    Ident x = lid("swx");
    Ident t = lid("swt");
    Ident bw = lid("swbw");
    Ident p = lid("swp");
    Ident s = lid("sws");
    Ident n1 = lid("swn1");
    Ident a1 = lid("swa1");
    Expr tailCall = new App(go, List.of(new VarArg(n1), new VarArg(a1), new VarArg(s)));
    Expr addAcc = primBind(new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(p)), INTS,
        null), a1, tailCall);
    Expr decN = primBind(new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))),
        INTS, null), n1, addAcc);
    Expr swapCase = new CaseE(new App(swp, List.of(new VarArg(bw))), lb(lid("swcb"), LIFTED),
        algAlt(), List.of(new Alt("data", W64, null, List.of(lb(s, WORD64S)), decN)));
    Expr popCase = new CaseE(new App(pop, List.of(new VarArg(bw))), lb(lid("swpb"), LIFTED),
        algAlt(), List.of(new Alt("data", IHASH, null, List.of(lb(p, INTS)), swapCase)));
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(bw, LIFTED),
            new ConRhs("none", W64, List.of(new VarArg(x)), List.of()))),
        popCase);
    body = new CaseE(new App(n, List.of()), lb(t, INTS), primAlt(Rep.INT),
        List.of(new Alt("lit", null, intLit("0"), List.of(), new App(acc, List.of())),
            new Alt("default", null, null, List.of(), body)));
    return fun(go, List.of(lb(n, INTS), lb(acc, INTS), lb(x, WORD64S)), INTS, body);
  }

  static Bind mkSfwDriver() {
    Ident go = gid("u", "MW", "goSfw");
    Ident tgt = gid("u", "MW", "sfw_go");
    Ident n = lid("sgn");
    Ident acc = lid("sga");
    Ident x = lid("sgx");
    Ident r = lid("sgr");
    Expr body = new CaseE(
        new App(tgt, List.of(new VarArg(n), new VarArg(acc), new VarArg(x))),
        lb(r, INTS), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))));
    return fun(go, List.of(lb(n, INTS), lb(acc, INTS), lb(x, WORD64S)), INTS, body);
  }

  static void hotSfwGo() throws Exception {
    System.setProperty("ghcjvm.codegen.importBootstrapForce", "true");
    Doc stubs = stubModule("ghc-internal", "GHC.Internal.Word", POP, SWP);
    Map<String, External> ext = new LinkedHashMap<>();
    addWordExternals(ext, "ghc-internal", "GHC.Internal.Word", POP, SWP);
    Bind go = mkSfwGo();
    Bind driver = mkSfwDriver();
    Doc doc = docOfUnit("u", "MW", List.of(new BindGroup(true, List.of(go, driver))), boxCtors(),
        ext);
    Compiled c = compileDoc(doc, Map.of(stubs.module(), stubs));
    Compiled cStubs = compileDoc(stubs, Map.of(doc.module(), doc));
    checkLoader(c, "sfw_go module");
    List<MethodFeatures> recs = scanPureRec(c.bytes());
    check("regression sfw_go admits one $pureRec worker", recs.size() == 1,
        "n=" + recs.size());
    if (!recs.isEmpty()) {
      MethodFeatures hot = recs.get(0);
      check("regression sfw_go hot path needs no boxes", hot.newW1() == 0,
          "NEW Con$W1=" + hot.newW1());
      check("regression sfw_go hot path needs no unwrap", hot.unwrap() == 0,
          "unwrapIfCon=" + hot.unwrap());
      check("regression sfw_go hot path needs no checkcast", hot.checkcastW1() == 0,
          "checkcast=" + hot.checkcastW1());
      check("regression sfw_go hot path needs no getfield", hot.getfieldW0() == 0,
          "getfield w0=" + hot.getfieldW0());
      check("regression sfw_go hot path needs no heap charge", hot.charge() == 0,
          "chargeAfterSuccess=" + hot.charge());
      check("regression sfw_go hot path keeps the Long fast path", hot.bitCount() >= 2,
          "bitCount-family=" + hot.bitCount());
    }
    check("regression driver invokes $pureRec", hasPureRecInvoke(c.bytes(), c.cg().className),
        "no $pureRec call");
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.putAll(filesOf(c.cg().className, c.bytes(), c.cg(), c.order()));
    files.putAll(filesOf(cStubs.cg().className, cStubs.bytes(), cStubs.cg(), cStubs.order()));
    Info entry = new Linker(files).link("MW", "goSfw", 3,
        List.of("int", "int", "word64"), List.of("int"));
    boolean exact = true;
    for (long n : new long[] {0L, 1L, 2L, 5L, 40L}) {
      for (long w : WEDGES) {
        long acc = 0x12345L;
        long got = runWords(entry, n, acc, w);
        long want = wantSfw(n, acc, w);
        if (got != want) {
          exact = false;
        }
        check("positive sfw_go edge n=" + n + " w=" + w + " exact", got == want,
            "got=" + got + " want=" + want);
      }
    }
    if (exact) {
      System.out.println("ok said: positive sfw_go corpus exact");
    }
  }

  // aliasPop x = let bw = W64# x in case POP bw of I# p ->
  //   case bw of W64# q -> I# (p +# word2Int# (word64ToWord# q)).
  // The box escapes as a case scrutinee, so it materializes with the legacy
  // unwrap; the dead-binder result still scalarizes.
  static void aliasingBox() throws Exception {
    System.setProperty("ghcjvm.codegen.importBootstrapForce", "true");
    Doc stubs = stubModule("ghc-internal", "GHC.Internal.Word", POP, SWP);
    Map<String, External> ext = new LinkedHashMap<>();
    addWordExternals(ext, "ghc-internal", "GHC.Internal.Word", POP, SWP);
    Ident pop = gid("ghc-internal", "GHC.Internal.Word", POP);
    Ident x = lid("alx");
    Ident bw = lid("albw");
    Ident p = lid("alp");
    Ident q = lid("alq");
    Ident qw = lid("alqw");
    Ident qi = lid("alqi");
    Ident s = lid("als");
    Ident b = lid("alb");
    Expr tail = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", IHASH, List.of(new VarArg(s)), List.of()))),
        new App(b, List.of()));
    tail = primBind(new OpE(primop("+#"), List.of(new VarArg(p), new VarArg(qi)), INTS, null),
        s, tail);
    tail = primBind(new OpE(primop("word2Int#"), List.of(new VarArg(qw)), INTS, null), qi, tail);
    tail = new CaseE(new OpE(primop("word64ToWord#"), List.of(new VarArg(q)), WORDS, null),
        lb(qw, WORDS), primAlt(Rep.WORD),
        List.of(new Alt("default", null, null, List.of(), tail)));
    Expr inner = new CaseE(new App(bw, List.of()), lb(lid("alcb"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(q, WORD64S)), tail)));
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(bw, LIFTED),
            new ConRhs("none", W64, List.of(new VarArg(x)), List.of()))),
        new CaseE(new App(pop, List.of(new VarArg(bw))), lb(lid("alpb"), LIFTED), algAlt(),
            List.of(new Alt("data", IHASH, null, List.of(lb(p, INTS)), inner))));
    Bind f = fun(gid("u", "MN1", "aliasPop"), List.of(lb(x, WORD64S)), LIFTED, body);
    Bind driver = mkBoxDriver("MN1", "goAlias", "aliasPop", IHASH, INTS);
    Doc doc = docOfUnit("u", "MN1", List.of(new BindGroup(false, List.of(f, driver))),
        boxCtors(), ext);
    Compiled c = compileDoc(doc, Map.of(stubs.module(), stubs));
    Compiled cStubs = compileDoc(stubs, Map.of(doc.module(), doc));
    debugVerdicts("MN1", doc);
    checkLoader(c, "aliasing module");
    List<MethodFeatures> pures = scanPure(c.bytes());
    long nw = 0;
    long uw = 0;
    for (MethodFeatures mf : pures) {
      nw += mf.newW1();
      uw += mf.unwrap();
    }
    check("negative aliasing keeps two boxes and one unwrap", nw == 2 && uw == 1,
        "NEW Con$W1=" + nw + " unwrapIfCon=" + uw);
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.putAll(filesOf(c.cg().className, c.bytes(), c.cg(), c.order()));
    files.putAll(filesOf(cStubs.cg().className, cStubs.bytes(), cStubs.cg(), cStubs.order()));
    Info entry = new Linker(files).link("MN1", "goAlias", 1, List.of("lifted"),
        List.of("lifted"));
    boolean exact = true;
    for (long w : WEDGES) {
      long got = unboxW(runRefs(entry, boxW64(w)));
      long want = (long) Long.bitCount(w) + w;
      if (got != want) {
        exact = false;
      }
      check("positive aliasing edge " + w + " exact", got == want,
          "got=" + got + " want=" + want);
    }
    if (exact) {
      System.out.println("ok said: positive aliasing corpus exact");
    }
  }

  // escBox x = let bw = W64# x in bw. The returned box escapes, so it
  // materializes normally.
  static void escapingLet() throws Exception {
    System.setProperty("ghcjvm.codegen.importBootstrapForce", "true");
    Ident x = lid("esx");
    Ident bw = lid("esbw");
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(bw, LIFTED),
            new ConRhs("none", W64, List.of(new VarArg(x)), List.of()))),
        new App(bw, List.of()));
    Bind f = fun(gid("u", "MN2", "escBox"), List.of(lb(x, WORD64S)), LIFTED, body);
    Bind driver = mkBoxDriver("MN2", "goEsc", "escBox", W64, WORD64S);
    Doc doc = docOfUnit("u", "MN2", List.of(new BindGroup(false, List.of(f, driver))),
        boxCtors(), Map.of());
    Compiled c = compileDoc(doc, Map.of());
    checkLoader(c, "escaping module");
    List<MethodFeatures> pures = scanPure(c.bytes());
    long nw = 0;
    long uw = 0;
    for (MethodFeatures mf : pures) {
      nw += mf.newW1();
      uw += mf.unwrap();
    }
    check("negative escaping let keeps one box", nw == 1 && uw == 0,
        "NEW Con$W1=" + nw + " unwrapIfCon=" + uw);
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.putAll(filesOf(c.cg().className, c.bytes(), c.cg(), c.order()));
    Info entry = new Linker(files).link("MN2", "goEsc", 1, List.of("lifted"),
        List.of("lifted"));
    boolean exact = true;
    for (long w : WEDGES) {
      long got = unboxW(runRefs(entry, boxW64(w)));
      if (got != w) {
        exact = false;
      }
      check("positive escaping edge " + w + " exact", got == w, "got=" + got + " want=" + w);
    }
    if (exact) {
      System.out.println("ok said: positive escaping corpus exact");
    }
  }

  // multiPop x = let bw = W64# x in case POP bw of
  //   { I# p -> I# (p +# 1#); default -> I# 0# }.
  // The default arm refuses scalarization, so the result box stays; the
  // non-escaping input still forwards, so no unwrap remains.
  static void multiAltBox() throws Exception {
    System.setProperty("ghcjvm.codegen.importBootstrapForce", "true");
    Doc stubs = stubModule("ghc-internal", "GHC.Internal.Word", POP, SWP);
    Map<String, External> ext = new LinkedHashMap<>();
    addWordExternals(ext, "ghc-internal", "GHC.Internal.Word", POP, SWP);
    Ident pop = gid("ghc-internal", "GHC.Internal.Word", POP);
    Ident x = lid("mux");
    Ident bw = lid("mubw");
    Ident p = lid("mup");
    Ident s = lid("mus");
    Ident b = lid("mub");
    Ident b0 = lid("mub0");
    Expr arm = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", IHASH, List.of(new VarArg(s)), List.of()))),
        new App(b, List.of()));
    arm = primBind(new OpE(primop("+#"), List.of(new VarArg(p), new LitArg(intLit("1"))), INTS,
        null), s, arm);
    Expr dflt = new LetE(false, false,
        List.of(new Bind(lb(b0, LIFTED),
            new ConRhs("none", IHASH, List.of(new LitArg(intLit("0"))), List.of()))),
        new App(b0, List.of()));
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(bw, LIFTED),
            new ConRhs("none", W64, List.of(new VarArg(x)), List.of()))),
        new CaseE(new App(pop, List.of(new VarArg(bw))), lb(lid("mucb"), LIFTED), algAlt(),
            List.of(new Alt("data", IHASH, null, List.of(lb(p, INTS)), arm),
                new Alt("default", null, null, List.of(), dflt))));
    Bind f = fun(gid("u", "MN3", "multiPop"), List.of(lb(x, WORD64S)), LIFTED, body);
    Bind driver = mkBoxDriver("MN3", "goMulti", "multiPop", IHASH, INTS);
    Doc doc = docOfUnit("u", "MN3", List.of(new BindGroup(false, List.of(f, driver))),
        boxCtors(), ext);
    Compiled c = compileDoc(doc, Map.of(stubs.module(), stubs));
    Compiled cStubs = compileDoc(stubs, Map.of(doc.module(), doc));
    checkLoader(c, "multi-alt module");
    List<MethodFeatures> pures = scanPure(c.bytes());
    long nw = 0;
    long uw = 0;
    for (MethodFeatures mf : pures) {
      nw += mf.newW1();
      uw += mf.unwrap();
    }
    check("negative multi-alt keeps three boxes and no unwrap", nw == 3 && uw == 0,
        "NEW Con$W1=" + nw + " unwrapIfCon=" + uw);
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.putAll(filesOf(c.cg().className, c.bytes(), c.cg(), c.order()));
    files.putAll(filesOf(cStubs.cg().className, cStubs.bytes(), cStubs.cg(), cStubs.order()));
    Info entry = new Linker(files).link("MN3", "goMulti", 1, List.of("lifted"),
        List.of("lifted"));
    boolean exact = true;
    for (long w : WEDGES) {
      long got = unboxW(runRefs(entry, boxW64(w)));
      long want = (long) Long.bitCount(w) + 1;
      if (got != want) {
        exact = false;
      }
      check("positive multi-alt edge " + w + " exact", got == want,
          "got=" + got + " want=" + want);
    }
    if (exact) {
      System.out.println("ok said: positive multi-alt corpus exact");
    }
  }

  // livePop x = let bw = W64# x in case POP bw of b { I# p -> b }.
  // The live case binder keeps exactly the call-site box.
  static void liveBinderBox() throws Exception {
    System.setProperty("ghcjvm.codegen.importBootstrapForce", "true");
    Doc stubs = stubModule("ghc-internal", "GHC.Internal.Word", POP, SWP);
    Map<String, External> ext = new LinkedHashMap<>();
    addWordExternals(ext, "ghc-internal", "GHC.Internal.Word", POP, SWP);
    Ident pop = gid("ghc-internal", "GHC.Internal.Word", POP);
    Ident x = lid("lbx");
    Ident bw = lid("lbbw");
    Ident cb = lid("lbcb");
    Ident p = lid("lbp");
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(bw, LIFTED),
            new ConRhs("none", W64, List.of(new VarArg(x)), List.of()))),
        new CaseE(new App(pop, List.of(new VarArg(bw))), lb(cb, LIFTED), algAlt(),
            List.of(new Alt("data", IHASH, null, List.of(lb(p, INTS)), new App(cb, List.of())))));
    Bind f = fun(gid("u", "MN4", "livePop"), List.of(lb(x, WORD64S)), LIFTED, body);
    Bind driver = mkBoxDriver("MN4", "goLive", "livePop", IHASH, INTS);
    Doc doc = docOfUnit("u", "MN4", List.of(new BindGroup(false, List.of(f, driver))),
        boxCtors(), ext);
    Compiled c = compileDoc(doc, Map.of(stubs.module(), stubs));
    Compiled cStubs = compileDoc(stubs, Map.of(doc.module(), doc));
    checkLoader(c, "live-binder module");
    List<MethodFeatures> pures = scanPure(c.bytes());
    long nw = 0;
    long uw = 0;
    for (MethodFeatures mf : pures) {
      nw += mf.newW1();
      uw += mf.unwrap();
    }
    check("negative live binder keeps one box", nw == 1 && uw == 0,
        "NEW Con$W1=" + nw + " unwrapIfCon=" + uw);
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.putAll(filesOf(c.cg().className, c.bytes(), c.cg(), c.order()));
    files.putAll(filesOf(cStubs.cg().className, cStubs.bytes(), cStubs.cg(), cStubs.order()));
    Info entry = new Linker(files).link("MN4", "goLive", 1, List.of("lifted"),
        List.of("lifted"));
    boolean exact = true;
    for (long w : WEDGES) {
      long got = unboxW(runRefs(entry, boxW64(w)));
      long want = (long) Long.bitCount(w);
      if (got != want) {
        exact = false;
      }
      check("positive live-binder edge " + w + " exact", got == want,
          "got=" + got + " want=" + want);
    }
    if (exact) {
      System.out.println("ok said: positive live-binder corpus exact");
    }
  }

  // grdGo n acc w = case n of { 0# -> acc; _ -> case POP w of I# p ->
  //   case n -# 1# of n1 -> case acc +# p of a1 -> grdGo n1 a1 w }
  // over a never-evaluated formal box: the guard edge stays.
  static void guardedFormal() throws Exception {
    System.setProperty("ghcjvm.codegen.importBootstrapForce", "true");
    Doc stubs = stubModule("ghc-internal", "GHC.Internal.Word", POP, SWP);
    Map<String, External> ext = new LinkedHashMap<>();
    addWordExternals(ext, "ghc-internal", "GHC.Internal.Word", POP, SWP);
    Ident go = gid("u", "MN5", "grdGo");
    Ident pop = gid("ghc-internal", "GHC.Internal.Word", POP);
    Ident n = lid("gfn");
    Ident acc = lid("gfa");
    Ident w = lid("gfw");
    Ident t = lid("gft");
    Ident p = lid("gfp");
    Ident n1 = lid("gfn1");
    Ident a1 = lid("gfa1");
    Expr tailCall = new App(go, List.of(new VarArg(n1), new VarArg(a1), new VarArg(w)));
    Expr addAcc = primBind(new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(p)), INTS,
        null), a1, tailCall);
    Expr decN = primBind(new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))),
        INTS, null), n1, addAcc);
    Expr popCase = new CaseE(new App(pop, List.of(new VarArg(w))), lb(lid("gfpb"), LIFTED),
        algAlt(), List.of(new Alt("data", IHASH, null, List.of(lb(p, INTS)), decN)));
    Expr body = new CaseE(new App(n, List.of()), lb(t, INTS), primAlt(Rep.INT),
        List.of(new Alt("lit", null, intLit("0"), List.of(), new App(acc, List.of())),
            new Alt("default", null, null, List.of(), popCase)));
    Bind rec = fun(go, List.of(lb(n, INTS), lb(acc, INTS), lb(w, LIFTED)), INTS, body);
    Ident dn = lid("gdn");
    Ident dacc = lid("gda");
    Ident dw = lid("gdw");
    Ident dr = lid("gdr");
    Expr dbody = new CaseE(
        new App(go, List.of(new VarArg(dn), new VarArg(dacc), new VarArg(dw))),
        lb(dr, INTS), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(dr, List.of()))));
    Bind driver = fun(gid("u", "MN5", "goGrd"),
        List.of(lb(dn, INTS), lb(dacc, INTS), lb(dw, LIFTED)), INTS, dbody);
    Doc doc = docOfUnit("u", "MN5", List.of(new BindGroup(true, List.of(rec, driver))),
        boxCtors(), ext);
    Compiled c = compileDoc(doc, Map.of(stubs.module(), stubs));
    Compiled cStubs = compileDoc(stubs, Map.of(doc.module(), doc));
    checkLoader(c, "guarded-formal module");
    List<MethodFeatures> recs = scanPureRec(c.bytes());
    check("regression guarded formal admits one $pureRec worker", recs.size() == 1,
        "n=" + recs.size());
    if (!recs.isEmpty()) {
      MethodFeatures hot = recs.get(0);
      check("negative lazy formal keeps the guard", hot.unwrap() >= 1 && hot.instanceOfW1() >= 1,
          "unwrapIfCon=" + hot.unwrap() + " instanceof=" + hot.instanceOfW1());
    }
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.putAll(filesOf(c.cg().className, c.bytes(), c.cg(), c.order()));
    files.putAll(filesOf(cStubs.cg().className, cStubs.bytes(), cStubs.cg(), cStubs.order()));
    Info entry = new Linker(files).link("MN5", "goGrd", 3,
        List.of("int", "int", "lifted"), List.of("int"));
    boolean exact = true;
    for (long nn : new long[] {0L, 1L, 3L, 10L}) {
      for (long x : WEDGES) {
        long aa = 7L;
        long got = runMixed(entry, nn, aa, boxW64(x));
        long want = aa + nn * (long) Long.bitCount(x);
        if (got != want) {
          exact = false;
        }
        check("positive guarded-formal edge n=" + nn + " x=" + x + " exact", got == want,
            "got=" + got + " want=" + want);
      }
    }
    if (exact) {
      System.out.println("ok said: positive guarded-formal corpus exact");
    }
  }

  // shdGo n acc x = case n of { 0# -> acc; _ ->
  //   let bw = W64# x in let pr = P bw bw in case pr of (a, bw) ->
  //   case POP bw of I# q -> case n -# 1# of n1 ->
  //   case acc +# q of a1 -> shdGo n1 a1 x }.
  // The inner bw is a lazy reference field shadowing the evaluated outer
  // box: it must stay out of the evaluated set, so the guard edge stays.
  static long runWordsBox(Info entry, long n, long acc, long x, Object box) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.fuel = 1L << 55;
    if (!f.reserve(4, 64)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.w[0] = n;
    f.w[1] = acc;
    f.w[2] = x;
    f.r[0] = box;
    f.pushInfo(Stop.frame(1, 0));
    f.next = entry;
    int status = pump(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  static void guardedShadow() throws Exception {
    System.setProperty("ghcjvm.codegen.importBootstrapForce", "true");
    Doc stubs = stubModule("ghc-internal", "GHC.Internal.Word", POP, SWP);
    Map<String, External> ext = new LinkedHashMap<>();
    addWordExternals(ext, "ghc-internal", "GHC.Internal.Word", POP, SWP);
    Ident go = gid("u", "MN6", "shdGo");
    Ident pop = gid("ghc-internal", "GHC.Internal.Word", POP);
    Ident n = lid("shn");
    Ident acc = lid("sha");
    Ident x = lid("shx");
    // W34AE (slot3 slice C): the shadowed field is a lazy lifted formal,
    // not a second copy of the outer box. Both pair fields would be
    // let-bound evaluated boxes, so Admission inlines the pair case and the
    // shadowing vanishes before PureWorkerLowering sees it (the inlined POP
    // over the evaluated outer box correctly needs no guard). Threading a
    // lifted formal through the pair keeps the shadowing live: the inner
    // binder shadows the outer evaluated box by key but names the lazy
    // formal, so the POP site must keep its guard edge while staying exact.
    Ident w = lid("shw");
    Ident t = lid("sht");
    Ident bw = lid("shbw");
    Ident pr = lid("shpr");
    Ident a = lid("sha2");
    Ident q = lid("shq");
    Ident n1 = lid("shn1");
    Ident a1 = lid("sha1");
    Expr tailCall = new App(go,
        List.of(new VarArg(n1), new VarArg(a1), new VarArg(x), new VarArg(w)));
    Expr addAcc = primBind(new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(q)), INTS,
        null), a1, tailCall);
    Expr decN = primBind(new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))),
        INTS, null), n1, addAcc);
    Expr popCase = new CaseE(new App(pop, List.of(new VarArg(bw))), lb(lid("shpb"), LIFTED),
        algAlt(), List.of(new Alt("data", IHASH, null, List.of(lb(q, INTS)), decN)));
    Expr pairCase = new CaseE(new App(pr, List.of()), lb(lid("shcb"), LIFTED), algAlt(),
        List.of(new Alt("data", PAIR, null, List.of(lb(a, LIFTED), lb(bw, LIFTED)), popCase)));
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(bw, LIFTED),
            new ConRhs("none", W64, List.of(new VarArg(x)), List.of()))),
        new LetE(false, false,
            List.of(new Bind(lb(pr, LIFTED),
                new ConRhs("none", PAIR, List.of(new VarArg(bw), new VarArg(w)),
                    List.of()))),
            pairCase));
    body = new CaseE(new App(n, List.of()), lb(t, INTS), primAlt(Rep.INT),
        List.of(new Alt("lit", null, intLit("0"), List.of(), new App(acc, List.of())),
            new Alt("default", null, null, List.of(), body)));
    Bind rec = fun(go, List.of(lb(n, INTS), lb(acc, INTS), lb(x, WORD64S), lb(w, LIFTED)), INTS,
        body);
    Ident dn = lid("sdhn");
    Ident dacc = lid("sdha");
    Ident dx = lid("sdhx");
    Ident dw = lid("sdhw");
    Ident dr = lid("sdhr");
    Expr dbody = new CaseE(
        new App(go, List.of(new VarArg(dn), new VarArg(dacc), new VarArg(dx), new VarArg(dw))),
        lb(dr, INTS), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(dr, List.of()))));
    Bind driver = fun(gid("u", "MN6", "goShd"),
        List.of(lb(dn, INTS), lb(dacc, INTS), lb(dx, WORD64S), lb(dw, LIFTED)), INTS, dbody);
    Doc doc = docOfUnit("u", "MN6", List.of(new BindGroup(true, List.of(rec, driver))),
        pairCtors(), ext);
    Compiled c = compileDoc(doc, Map.of(stubs.module(), stubs));
    Compiled cStubs = compileDoc(stubs, Map.of(doc.module(), doc));
    checkLoader(c, "guarded-shadow module");
    List<MethodFeatures> recs = scanPureRec(c.bytes());
    check("regression shadowed field admits one $pureRec worker", recs.size() == 1,
        "n=" + recs.size());
    if (!recs.isEmpty()) {
      MethodFeatures hot = recs.get(0);
      check("negative shadowed field keeps the guard", hot.unwrap() >= 1
          && hot.instanceOfW1() >= 1,
          "unwrapIfCon=" + hot.unwrap() + " instanceof=" + hot.instanceOfW1());
    }
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.putAll(filesOf(c.cg().className, c.bytes(), c.cg(), c.order()));
    files.putAll(filesOf(cStubs.cg().className, cStubs.bytes(), cStubs.cg(), cStubs.order()));
    Info entry = new Linker(files).link("MN6", "goShd", 4,
        List.of("int", "int", "word64", "lifted"), List.of("int"));
    boolean exact = true;
    for (long nn : new long[] {0L, 1L, 3L, 10L}) {
      for (long xx : WEDGES) {
        long aa = 7L;
        long got = runWordsBox(entry, nn, aa, xx, boxW64(xx));
        long want = aa + nn * (long) Long.bitCount(xx);
        if (got != want) {
          exact = false;
        }
        check("positive guarded-shadow edge n=" + nn + " x=" + xx + " exact", got == want,
            "got=" + got + " want=" + want);
      }
    }
    if (exact) {
      System.out.println("ok said: positive guarded-shadow corpus exact");
    }
  }

  public static int run() throws Exception {
    hotSfwGo();
    aliasingBox();
    escapingLet();
    multiAltBox();
    liveBinderBox();
    guardedFormal();
    guardedShadow();
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("word-bit-wrapper-pure-rec-cases ok");
  }
}
