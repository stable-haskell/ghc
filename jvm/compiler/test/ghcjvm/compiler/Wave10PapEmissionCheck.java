// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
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
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.FiberState;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.MVar;
import ghcjvm.rts.Pap;
import ghcjvm.rts.ReEnter;
import ghcjvm.rts.RootSnapshot;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Weak;
import ghcjvm.rts.WeakTrace;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;

/**
 * Wave 10-4 Stage 1: hoisted PAP site descriptors and {@code argReps}
 * templates on the module instance.
 *
 * <p>Every compiled PAP site (local fun closures and known
 * undersaturated calls) must load its {@code Info} descriptor and its
 * immutable {@code argReps} template from {@code this} instead of
 * executing {@code Pap.descriptor(String)} and a {@code newarray BYTE} +
 * {@code bastore} fill per allocation. The module must still have no
 * {@code <clinit>}, pass {@code Loader.check}, verify, and run
 * identically — including recursive local fun groups, empty vs
 * non-empty captures, descriptor/template dedup, and sharding for many
 * PAP sites.
 */
public final class Wave10PapEmissionCheck {
  private Wave10PapEmissionCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    checks++;
    if (ok) {
      System.out.println("ok " + name);
    } else {
      FAILURES.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  public static int run() {
    FAILURES.clear();
    checks = 0;
    try {
      hoistedUndersat();
    } catch (Throwable t) {
      check("w10p: undersat runs", false, String.valueOf(t));
    }
    try {
      hoistedLocalFunRec();
    } catch (Throwable t) {
      check("w10p: local fun runs", false, String.valueOf(t));
    }
    try {
      shardManyPapSites();
    } catch (Throwable t) {
      check("w10p: sharding runs", false, String.valueOf(t));
    }
    try {
      shardWideRepLayouts();
    } catch (Throwable t) {
      check("w10p: wide layouts runs", false, String.valueOf(t));
    }
    try {
      papShardSplitTriad();
    } catch (Throwable t) {
      check("w10p: triad runs", false, String.valueOf(t));
    }
    try {
      weakPassAdmitsHoistedPapMetadata();
    } catch (Throwable t) {
      check("w10p: weak pass hoisted PAP runs", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println("wave10-pap-emission-checks " + checks);
    if (n != 0) {
      System.exit(1);
    }
  }

  // ---------------------------------------------------------- JSTG builders

  private static Ident gid(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", module, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Ident conId(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "u");
    return new Ident(Json.render(m), "constructor", "u", module, "d", name, null, -1);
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

  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> INT = List.of(Rep.INT);

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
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

  /** Child-first defining loader so verification can resolve the module class itself. */
  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() {
      super(Wave10PapEmissionCheck.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  private static void verifyBytes(Compiled c, String tag) {
    byte[] bytes = c.bytes();
    String self = c.cg().className;
    try {
      // Full module classes are this-typed (instance blocks and fields),
      // which the default verifier cannot resolve without the class
      // definition: define first, then verify against a resolver that
      // loads it (AllocationCounterFamilyCheck precedent). The returned
      // error list is asserted empty, never ignored.
      ProbeLoader loader = new ProbeLoader();
      loader.define(bytes);
      java.util.List<VerifyError> errors = ClassFile.of(
          ClassFile.ClassHierarchyResolverOption.of(
              ClassHierarchyResolver.ofClassLoading(loader)))
          .verify(bytes);
      check(tag + ": ClassFile.verify passes", errors.isEmpty(), "errors=" + errors);
    } catch (Throwable t) {
      check(tag + ": ClassFile.verify passes", false, String.valueOf(t));
    }
    try {
      Loader.check(self, self, bytes);
      check(tag + ": Loader.check passes (no <clinit>)", true, "");
    } catch (Loader.Rejected rej) {
      check(tag + ": Loader.check passes (no <clinit>)", false, String.valueOf(rej));
    }
  }

  private static long countPapDescriptorCalls(ClassModel cm, String method) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(method)) {
        continue;
      }
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get()) {
        if (el instanceof InvokeInstruction ii
            && ii.method().owner().asInternalName().equals("ghcjvm/rts/Pap")
            && ii.method().name().stringValue().equals("descriptor")) {
          n++;
        }
      }
    }
    return n;
  }

  private static long countGetfield(ClassModel cm, String method, String field) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(method)) {
        continue;
      }
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get()) {
        if (el instanceof FieldInstruction fi && fi.opcode() == Opcode.GETFIELD
            && fi.field().name().stringValue().equals(field)) {
          n++;
        }
      }
    }
    return n;
  }

  private static long countOpcode(ClassModel cm, String method, Opcode op) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(method)) {
        continue;
      }
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get()) {
        if (el instanceof Instruction ins && ins.opcode() == op) {
          n++;
        }
      }
    }
    return n;
  }

  private static long countAastore(ClassModel cm, String method) {
    return countOpcode(cm, method, Opcode.AASTORE);
  }

  private static boolean declaresField(ClassModel cm, String field) {
    for (var f : cm.fields()) {
      if (f.fieldName().stringValue().equals(field)) {
        return true;
      }
    }
    return false;
  }

  private static boolean hasMethod(ClassModel cm, String name) {
    for (MethodModel m : cm.methods()) {
      if (m.methodName().stringValue().equals(name)) {
        return true;
      }
    }
    return false;
  }

  /**
   * W11-1 split: a direct-capable block's body lives in
   * {@code b<N>$direct} while {@code b<N>} is a thin register-reading
   * wrapper. Bytecode-shape assertions must inspect the body method: the
   * {@code $direct} twin when present, else {@code b<N>} itself.
   */
  private static String bodyMethod(ClassModel cm, String method) {
    if (hasMethod(cm, method + "$direct")) {
      return method + "$direct";
    }
    return method;
  }

  private static int methodCodeLength(ClassModel cm, String name) {
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(name)) {
        continue;
      }
      if (m.code().isPresent()) {
        return m.code().get().elementList().size();
      }
    }
    return -1;
  }

  private static Info linkEntry(Compiled c, String entry, int arity, List<String> argReps,
      List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link("W10P", entry, arity, argReps, resultReps);
  }

  private record RunOutcome(Fiber fiber, int status, int yields) {}

  private static RunOutcome runToDone(Info entry, Object[] refs, long[] words, long fuel) {
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    if (!f.reserve(8, 2)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    if (refs != null) {
      System.arraycopy(refs, 0, f.r, 0, refs.length);
    }
    if (words != null) {
      System.arraycopy(words, 0, f.w, 0, words.length);
    }
    f.fuel = fuel;
    f.next = entry;
    int status = Dispatcher.run(f);
    int yields = 0;
    while (status == Abi.YIELD) {
      yields++;
      status = Dispatcher.run(f);
    }
    return new RunOutcome(f, status, yields);
  }

  private static final String MODULE = "W10P";

  private static Doc doc(boolean rec, List<Bind> binds, Map<String, Constructor> ctors) {
    return new Doc("u", MODULE, List.of(), List.of(new BindGroup(rec, binds)), ctors,
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  // ---------------------------------------------------------- undersat call

  /**
   * {@code f(a, b, c) = 0#; g(d) = f 1# 2#}: the known undersaturated call
   * in {@code g} must load its descriptor and template from the instance.
   */
  private static void hoistedUndersat() throws Exception {
    Bind f = fun(gid(MODULE, "f"),
        List.of(localBinder(lid("a"), INT), localBinder(lid("b"), INT),
            localBinder(lid("c"), INT)),
        List.of(Rep.INT), new LitE(intLit("0")));
    Bind g = fun(gid(MODULE, "g"), List.of(localBinder(lid("d"), INT)),
        List.of(Rep.LIFTED),
        new App(gid(MODULE, "f"),
            List.of(new LitArg(intLit("1")), new LitArg(intLit("2")))));
    Compiled c = compileDoc(doc(false, List.of(f, g), Map.of()));
    verifyBytes(c, "w10p: undersat");
    ClassModel cm = ClassFile.of().parse(c.bytes());
    check("w10p: undersat declares hoisted PAP fields",
        declaresField(cm, "papDescriptors") && declaresField(cm, "papRepTemplates"),
        "fields missing");
    int label = c.cg().targetLabels().get(gid(MODULE, "g").key());
    String block = bodyMethod(cm, "b" + label);
    check("w10p: undersat has no per-call Pap.descriptor",
        countPapDescriptorCalls(cm, block) == 0,
        "calls=" + countPapDescriptorCalls(cm, block));
    check("w10p: undersat loads the descriptor from the instance",
        countGetfield(cm, block, "papDescriptors") >= 1,
        "loads=" + countGetfield(cm, block, "papDescriptors"));
    check("w10p: undersat loads the template from the instance",
        countGetfield(cm, block, "papRepTemplates") >= 1,
        "loads=" + countGetfield(cm, block, "papRepTemplates"));
    check("w10p: undersat emits no per-call bastore",
        countOpcode(cm, block, Opcode.BASTORE) == 0,
        "bastore=" + countOpcode(cm, block, Opcode.BASTORE));
    Info entry = linkEntry(c, "g", 1, List.of("int"), List.of("lifted"));
    RunOutcome out = runToDone(entry, new Object[] {}, new long[] {0L}, 1_000_000L);
    check("w10p: undersat runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    check("w10p: undersat result is a Pap", out.fiber().r[0] instanceof Pap,
        "r0=" + out.fiber().r[0]);
    if (out.fiber().r[0] instanceof Pap p) {
      check("w10p: undersat captures [1, 2]",
          p.wordCount() == 2 && p.wordAt(0) == 1L && p.wordAt(1) == 2L,
          "count=" + p.wordCount());
      check("w10p: undersat template is [INT, INT]",
          p.argReps().length == 2 && p.argReps()[0] == Abi.REP_INT && p.argReps()[1] == Abi.REP_INT,
          "reps=" + java.util.Arrays.toString(p.argReps()));
      check("w10p: undersat arityLeft is 1", p.arityLeft == 1, "left=" + p.arityLeft);
    }
  }

  // ---------------------------------------------------------- recursive local fun

  private static Constructor pairCtor() {
    return new Constructor(conId(MODULE, "Pair"), null, 2, 2,
        List.of(Rep.INT, Rep.LIFTED), null);
  }

  /**
   * {@code main s n = let f x = case x <=# 0 of { 1# -> s; _ -> f (x -# 1) }
   * in MkPair (f n) f}: a recursive local fun value with a word capture.
   * The self-call loops in the Pap block, the descriptor/template come
   * from the instance, and the captured Pap still carries {@code s}.
   */
  private static Doc localFunRecDoc() {
    Ident s = lid("s");
    Ident n = lid("n");
    Ident x = lid("x");
    Ident r = lid("r");
    Ident xm = lid("xm");
    Ident c0 = lid("c0");
    App back = new App(lid("f"), List.of(new VarArg(xm)));
    CaseE dec = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(x), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        localBinder(xm, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), back)));
    CaseE cond = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(x), new LitArg(intLit("0"))),
            List.of(Rep.INT), null),
        localBinder(c0, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(s, List.of())),
            new Alt("default", null, null, List.of(), dec)));
    // The fun-value binder carries LIFTED: the bound value is the Pap itself.
    Bind fBind = new Bind(localBinder(lid("f"), List.of(Rep.LIFTED)),
        new Closure("reentrant", "none", List.of(s), List.of(localBinder(x, INT)), cond,
            List.of(Rep.INT), false));
    ConE pair = new ConE(conId(MODULE, "Pair"),
        List.of(new VarArg(r), new VarArg(lid("f"))), List.of());
    CaseE call = new CaseE(new App(lid("f"), List.of(new VarArg(n))),
        localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), pair)));
    LetE driver = new LetE(false, true, List.of(fBind), call);
    Bind entry = fun(gid(MODULE, "main"),
        List.of(localBinder(s, INT), localBinder(n, INT)), List.of(Rep.LIFTED), driver);
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(pairCtor().id().key(), pairCtor());
    return new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(entry))), ctors,
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static void hoistedLocalFunRec() throws Exception {
    Compiled c;
    try {
      c = compileDoc(localFunRecDoc());
    } catch (IllegalStateException t) {
      check("w10p: local fun compiles", false, String.valueOf(t));
      return;
    }
    check("w10p: local fun compiles", true, "");
    verifyBytes(c, "w10p: local fun");
    ClassModel cm = ClassFile.of().parse(c.bytes());
    check("w10p: local fun declares hoisted PAP fields",
        declaresField(cm, "papDescriptors") && declaresField(cm, "papRepTemplates"),
        "fields missing");
    long descCalls = 0;
    long templateLoads = 0;
    long bastores = 0;
    for (MethodModel m : cm.methods()) {
      String name = m.methodName().stringValue();
      if (name.length() > 1 && name.charAt(0) == 'b' && Character.isDigit(name.charAt(1))) {
        descCalls += countPapDescriptorCalls(cm, name);
        bastores += countOpcode(cm, name, Opcode.BASTORE);
        templateLoads += countGetfield(cm, name, "papRepTemplates");
      }
    }
    check("w10p: local fun has no per-call Pap.descriptor", descCalls == 0,
        "calls=" + descCalls);
    check("w10p: local fun emits no per-call bastore", bastores == 0, "bastore=" + bastores);
    check("w10p: local fun loads templates from the instance", templateLoads >= 1,
        "loads=" + templateLoads);
    Info entry = linkEntry(c, "main", 2, List.of("int", "int"), List.of("lifted"));
    // f loops (100 -# 1 ...) down to 0 and returns s = 7; MkPair packs (7, pap).
    RunOutcome out = runToDone(entry, new Object[] {}, new long[] {7L, 100L}, 1_000_000L);
    check("w10p: local fun runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    check("w10p: local fun returns the pair", out.fiber().r[0] instanceof ghcjvm.rts.Con,
        "r0=" + out.fiber().r[0]);
    if (out.fiber().r[0] instanceof ghcjvm.rts.Con con) {
      check("w10p: local fun loop answers s", con.word(0) == 7L, "w0=" + con.word(0));
      check("w10p: local fun captures its Pap", con.ref(0) instanceof Pap,
          "ref=" + con.ref(0));
      if (con.ref(0) instanceof Pap p) {
        check("w10p: local fun Pap captures [7]",
            p.arrayWordsOrNull().length == 1 && p.arrayWordsOrNull()[0] == 7L,
            "words=" + java.util.Arrays.toString(p.arrayWordsOrNull()));
      }
    }
  }

  // ---------------------------------------------------------- many PAP sites

  /**
   * 300 distinct undersaturated calls: descriptors shard across
   * {@code initPapDescs$0/1} while the single shared {@code [INT, INT]}
   * template deduplicates to one entry in {@code initPapReps$0}.
   */
  private static void shardManyPapSites() throws Exception {
    int count = 300;
    List<Bind> binds = new ArrayList<>();
    for (int i = 0; i < count; i++) {
      Ident fi = gid(MODULE, "f" + i);
      Ident gi = gid(MODULE, "g" + i);
      binds.add(fun(fi,
          List.of(localBinder(lid("a" + i), INT), localBinder(lid("b" + i), INT),
              localBinder(lid("c" + i), INT)),
          List.of(Rep.INT), new LitE(intLit("0"))));
      binds.add(fun(gi, List.of(localBinder(lid("d" + i), INT)), List.of(Rep.LIFTED),
          new App(fi, List.of(new LitArg(intLit("1")), new LitArg(intLit("2"))))));
    }
    Compiled c = compileDoc(doc(false, binds, Map.of()));
    verifyBytes(c, "w10p: sharded");
    ClassModel cm = ClassFile.of().parse(c.bytes());
    check("w10p: sharded declares hoisted PAP fields",
        declaresField(cm, "papDescriptors") && declaresField(cm, "papRepTemplates"),
        "fields missing");
    check("w10p: sharded splits descriptors across helpers",
        hasMethod(cm, "initPapDescs$0") && hasMethod(cm, "initPapDescs$1"),
        "helpers missing");
    check("w10p: sharded keeps one rep helper (deduped template)",
        hasMethod(cm, "initPapReps$0") && !hasMethod(cm, "initPapReps$1"),
        "rep helpers wrong");
    // The single shared template fills exactly one entry.
    check("w10p: sharded deduplicates the template to one entry",
        countAastore(cm, "initPapReps$0") == 1,
        "aastore=" + countAastore(cm, "initPapReps$0"));
    long descCalls = 0;
    for (MethodModel m : cm.methods()) {
      String name = m.methodName().stringValue();
      if (name.length() > 1 && name.charAt(0) == 'b' && Character.isDigit(name.charAt(1))) {
        descCalls += countPapDescriptorCalls(cm, name);
      }
    }
    check("w10p: sharded has no per-call Pap.descriptor", descCalls == 0,
        "calls=" + descCalls);
    // PAP init is fully delegated to helpers: <init> performs no descriptor
    // lookups and no template fills itself (the tables arrive via helpers).
    check("w10p: sharded <init> performs no Pap.descriptor lookup",
        countPapDescriptorCalls(cm, "<init>") == 0,
        "calls=" + countPapDescriptorCalls(cm, "<init>"));
    check("w10p: sharded <init> performs no template bastore",
        countOpcode(cm, "<init>", Opcode.BASTORE) == 0,
        "bastore=" + countOpcode(cm, "<init>", Opcode.BASTORE));
    Info entry = linkEntry(c, "g0", 1, List.of("int"), List.of("lifted"));
    RunOutcome out = runToDone(entry, new Object[] {}, new long[] {0L}, 1_000_000L);
    check("w10p: sharded runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    check("w10p: sharded result is a Pap", out.fiber().r[0] instanceof Pap,
        "r0=" + out.fiber().r[0]);
  }

  // ---------------------------------------------------------- wide rep layouts

  /**
   * 256 distinct 32-argument PAP layouts (arity 33 applied to 32, one
   * template per 32-bit lane pattern): the fixed 256-entry chunk would
   * estimate {@code 256 * (16 + 8*32) = 69,632} worst-case bytes in a
   * single {@code initPapReps$} helper (over the method cap), while the
   * cumulative byte budget shards them across small helpers that still
   * verify, load, and run.
   */
  private static void shardWideRepLayouts() throws Exception {
    int sites = 256;
    int captured = 32;
    List<Bind> binds = new ArrayList<>();
    for (int k = 0; k < sites; k++) {
      Ident wk = gid(MODULE, "w" + k);
      List<Binder> formals = new ArrayList<>();
      for (int j = 0; j < captured; j++) {
        boolean ref = ((k >> (j % 8)) & 1) == 1;
        formals.add(localBinder(lid("a" + k + "_" + j), ref ? LIFTED : INT));
      }
      formals.add(localBinder(lid("z" + k), INT));
      binds.add(fun(wk, formals, List.of(Rep.INT), new LitE(intLit("0"))));
      List<Arg> args = new ArrayList<>();
      for (int j = 0; j < captured; j++) {
        boolean ref = ((k >> (j % 8)) & 1) == 1;
        args.add(ref ? new VarArg(lid("d" + k)) : new LitArg(intLit(String.valueOf(j + 1))));
      }
      binds.add(fun(gid(MODULE, "g" + k), List.of(localBinder(lid("d" + k), LIFTED)),
          List.of(Rep.LIFTED), new App(wk, args)));
    }
    binds.add(fun(gid(MODULE, "run"), List.of(localBinder(lid("dummy"), INT)),
        List.of(Rep.INT), new LitE(intLit("0"))));
    Compiled c = compileDoc(doc(false, binds, Map.of()));
    check("w10p: wide layouts compile under the byte budget", true, "");
    verifyBytes(c, "w10p: wide layouts");
    ClassModel cm = ClassFile.of().parse(c.bytes());
    check("w10p: wide layouts declares hoisted PAP fields",
        declaresField(cm, "papDescriptors") && declaresField(cm, "papRepTemplates"),
        "fields missing");
    // 256 * (16 + 8*32) = 69,632 worst-case bytes shard into three helpers
    // (~120 + ~120 + ~16 entries at 272 bytes each); every helper stays far
    // under the exact 60 KiB backstop the build enforces.
    check("w10p: wide layouts split rep templates across helpers",
        hasMethod(cm, "initPapReps$0") && hasMethod(cm, "initPapReps$1")
            && hasMethod(cm, "initPapReps$2") && !hasMethod(cm, "initPapReps$3"),
        "rep helpers wrong");
    long repEntries = 0;
    for (int k = 0; k <= 2; k++) {
      repEntries += countAastore(cm, "initPapReps$" + k);
    }
    check("w10p: wide layouts fill all 256 templates", repEntries == 256,
        "aastore=" + repEntries);
    Info entry = linkEntry(c, "run", 1, List.of("int"), List.of("int"));
    RunOutcome out = runToDone(entry, new Object[] {}, new long[] {0L}, 1_000_000L);
    check("w10p: wide layouts run to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    check("w10p: wide layouts answer 0", out.fiber().w[0] == 0L, "w0=" + out.fiber().w[0]);
    // One site still builds its PAP with the exact template: k = 0 captures
    // 32 INT lanes (all low bits clear).
    Info g0 = linkEntry(c, "g0", 1, List.of("lifted"), List.of("lifted"));
    RunOutcome p0 = runToDone(g0, new Object[] {new Object()}, new long[] {}, 1_000_000L);
    check("w10p: wide layouts site builds a Pap", p0.status() == Abi.DONE
        && p0.fiber().r[0] instanceof Pap,
        "status=" + p0.status() + " r0=" + p0.fiber().r[0]);
    if (p0.fiber().r[0] instanceof Pap p) {
      check("w10p: wide layouts site captures 32 words",
          p.arrayWordsOrNull().length == 32 && p.arrayWordsOrNull()[0] == 1L && p.arrayWordsOrNull()[31] == 32L,
          "words=" + java.util.Arrays.toString(p.arrayWordsOrNull()));
      boolean allInt = p.argReps().length == 32;
      for (byte rep : p.argReps()) {
        allInt &= rep == Abi.REP_INT;
      }
      check("w10p: wide layouts site template is all INT", allInt,
          "reps=" + java.util.Arrays.toString(p.argReps()));
      check("w10p: wide layouts site arityLeft is 1", p.arityLeft == 1, "left=" + p.arityLeft);
    }
  }

  // ---------------------------------------------------------- sharding triad

  /**
   * INV-QUAL-007 triad for the Wave 33E packed-PAP regression (sharded
   * helpers missing, rep helpers wrong, {@code aastore=0}): PAP descriptor
   * sharding and rep-template {@code aastore} deduplication are exact and
   * deterministic across repeated builds, exact at the 256-entry shard
   * boundary, and fail closed (absent, never degenerate) when the module
   * has no PAP sites or when layouts differ by a single lane.
   */
  private static void papShardSplitTriad() throws Exception {
    // Regression: 257 distinct descriptors cross the 256-entry cap into
    // exactly two desc shards, while the 257 identical [INT, INT] templates
    // deduplicate to one rep entry. The packed regression emitted no
    // initPapDescs$ helper at all, so the shape legs fail first there;
    // identical shapes across two builds prove deterministic emission order.
    List<Compiled> rounds = new ArrayList<>();
    for (int round = 0; round < 2; round++) {
      List<Bind> binds = new ArrayList<>();
      for (int i = 0; i < 257; i++) {
        Ident fi = gid(MODULE, "t" + i);
        binds.add(fun(fi,
            List.of(localBinder(lid("a" + i), INT), localBinder(lid("b" + i), INT),
                localBinder(lid("c" + i), INT)),
            List.of(Rep.INT), new LitE(intLit("0"))));
        binds.add(fun(gid(MODULE, "u" + i), List.of(localBinder(lid("e" + i), INT)),
            List.of(Rep.LIFTED),
            new App(fi, List.of(new LitArg(intLit("1")), new LitArg(intLit("2"))))));
      }
      rounds.add(compileDoc(doc(false, binds, Map.of())));
    }
    verifyBytes(rounds.get(0), "w10p: triad 257");
    ClassModel cmA = ClassFile.of().parse(rounds.get(0).bytes());
    ClassModel cmB = ClassFile.of().parse(rounds.get(1).bytes());
    check("w10p: triad 257 descs split into two helpers",
        hasMethod(cmA, "initPapDescs$0") && hasMethod(cmA, "initPapDescs$1")
            && !hasMethod(cmA, "initPapDescs$2"),
        "helpers wrong");
    check("w10p: triad split is deterministic across builds",
        hasMethod(cmB, "initPapDescs$0") && hasMethod(cmB, "initPapDescs$1")
            && !hasMethod(cmB, "initPapDescs$2")
            && countAastore(cmB, "initPapReps$0") == countAastore(cmA, "initPapReps$0"),
        "builds differ");
    check("w10p: triad dedup holds across the desc boundary",
        hasMethod(cmA, "initPapReps$0") && !hasMethod(cmA, "initPapReps$1")
            && countAastore(cmA, "initPapReps$0") == 1,
        "aastore=" + countAastore(cmA, "initPapReps$0"));
    Info entry257 = linkEntry(rounds.get(0), "u0", 1, List.of("int"), List.of("lifted"));
    RunOutcome out257 = runToDone(entry257, new Object[] {}, new long[] {0L}, 1_000_000L);
    check("w10p: triad 257 runs to DONE", out257.status() == Abi.DONE
        && out257.fiber().r[0] instanceof Pap,
        "status=" + out257.status() + " r0=" + out257.fiber().r[0]);

    // Positive (+): exactly 256 descriptors fit the entry cap in ONE shard,
    // and two layouts differing in one lane stay two entries end to end.
    List<Bind> edge = new ArrayList<>();
    for (int i = 0; i < 256; i++) {
      Ident fi = gid(MODULE, "q" + i);
      edge.add(fun(fi,
          List.of(localBinder(lid("p" + i), INT), localBinder(lid("r" + i), INT),
              localBinder(lid("s" + i), INT)),
          List.of(Rep.INT), new LitE(intLit("0"))));
      edge.add(fun(gid(MODULE, "v" + i), List.of(localBinder(lid("w" + i), INT)),
          List.of(Rep.LIFTED),
          new App(fi, List.of(new LitArg(intLit("1")), new LitArg(intLit("2"))))));
    }
    Compiled ce = compileDoc(doc(false, edge, Map.of()));
    verifyBytes(ce, "w10p: triad 256");
    ClassModel cmE = ClassFile.of().parse(ce.bytes());
    check("w10p: triad 256 descs fit one helper",
        hasMethod(cmE, "initPapDescs$0") && !hasMethod(cmE, "initPapDescs$1"),
        "helpers wrong");

    Bind fa = fun(gid(MODULE, "fa"),
        List.of(localBinder(lid("a1"), INT), localBinder(lid("b1"), INT),
            localBinder(lid("c1"), INT)),
        List.of(Rep.INT), new LitE(intLit("0")));
    Bind fb = fun(gid(MODULE, "fb"),
        List.of(localBinder(lid("p1"), LIFTED), localBinder(lid("q1"), INT),
            localBinder(lid("r1"), INT)),
        List.of(Rep.INT), new LitE(intLit("0")));
    Bind ga = fun(gid(MODULE, "ga"), List.of(localBinder(lid("d1"), INT)), List.of(Rep.LIFTED),
        new App(gid(MODULE, "fa"), List.of(new LitArg(intLit("1")), new LitArg(intLit("2")))));
    Bind gb = fun(gid(MODULE, "gb"), List.of(localBinder(lid("d2"), LIFTED)), List.of(Rep.LIFTED),
        new App(gid(MODULE, "fb"),
            List.of(new VarArg(lid("d2")), new LitArg(intLit("3")))));
    Compiled cm2 = compileDoc(doc(false, List.of(fa, fb, ga, gb), Map.of()));
    verifyBytes(cm2, "w10p: triad mixed");
    ClassModel cmM = ClassFile.of().parse(cm2.bytes());
    check("w10p: triad distinct layouts stay two entries",
        countAastore(cmM, "initPapReps$0") == 2,
        "aastore=" + countAastore(cmM, "initPapReps$0"));
    Info ea = linkEntry(cm2, "ga", 1, List.of("int"), List.of("lifted"));
    RunOutcome oa = runToDone(ea, new Object[] {}, new long[] {0L}, 1_000_000L);
    check("w10p: triad [INT, INT] site runs to DONE", oa.status() == Abi.DONE
        && oa.fiber().r[0] instanceof Pap p && p.wordAt(0) == 1L && p.wordAt(1) == 2L
        && p.arityLeft == 1 && p.argReps().length == 2,
        "status=" + oa.status() + " r0=" + oa.fiber().r[0]);
    Info eb = linkEntry(cm2, "gb", 1, List.of("lifted"), List.of("lifted"));
    RunOutcome ob = runToDone(eb, new Object[] {new Object()}, new long[] {}, 1_000_000L);
    check("w10p: triad [REF, INT] site runs to DONE", ob.status() == Abi.DONE
        && ob.fiber().r[0] instanceof Pap q && q.wordAt(0) == 3L && q.arityLeft == 1
        && q.argReps().length == 2 && q.argReps()[0] == Abi.REP_REF
        && q.argReps()[1] == Abi.REP_INT,
        "status=" + ob.status() + " r0=" + ob.fiber().r[0]);

    // Negative (-): a PAP-free module declares no PAP fields and emits no
    // PAP helpers (deterministic absence, never a degenerate shard).
    Bind plain = fun(gid(MODULE, "plain"), List.of(localBinder(lid("z"), INT)),
        List.of(Rep.INT), new LitE(intLit("42")));
    Compiled cp = compileDoc(doc(false, List.of(plain), Map.of()));
    verifyBytes(cp, "w10p: triad plain");
    ClassModel cmP = ClassFile.of().parse(cp.bytes());
    check("w10p: triad PAP-free module declares no PAP fields",
        !declaresField(cmP, "papDescriptors") && !declaresField(cmP, "papRepTemplates"),
        "fields present");
    check("w10p: triad PAP-free module emits no PAP helpers",
        !hasMethod(cmP, "initPapDescs$0") && !hasMethod(cmP, "initPapReps$0"),
        "helpers present");
    Info ep = linkEntry(cp, "plain", 1, List.of("int"), List.of("int"));
    RunOutcome op = runToDone(ep, new Object[] {}, new long[] {5L}, 1_000_000L);
    check("w10p: triad PAP-free module runs to DONE", op.status() == Abi.DONE && op.fiber().w[0] == 42L,
        "status=" + op.status() + " w0=" + op.fiber().w[0]);
  }

  // ---------------------------------------------------------- WeakTrace R3-R3

  /**
   * Regression for {@code real/maillist}: a compiled module declaring hoisted
   * {@code papDescriptors} and {@code papRepTemplates} must pass {@link
   * WeakTrace#runPass} leaf validation so dead {@link Weak} entries are swept
   * instead of aborting the pass.
   */
  private static void weakPassAdmitsHoistedPapMetadata() throws Exception {
    Bind f = fun(gid(MODULE, "wf"),
        List.of(localBinder(lid("a"), INT), localBinder(lid("b"), INT),
            localBinder(lid("c"), INT)),
        List.of(Rep.INT), new LitE(intLit("0")));
    Bind g = fun(gid(MODULE, "wg"), List.of(localBinder(lid("d"), INT)),
        List.of(Rep.LIFTED),
        new App(gid(MODULE, "wf"),
            List.of(new LitArg(intLit("1")), new LitArg(intLit("2")))));
    Compiled c = compileDoc(doc(false, List.of(f, g), Map.of()));
    Info entry = linkEntry(c, "wg", 1, List.of("int"), List.of("lifted"));

    Scheduler sched = new Scheduler(1);
    MVar gate = new MVar();
    Fiber parked = sched.newFiber(0);
    parked.pushInfo(Stop.frame(0, 1));
    parked.next = ReEnter.frame();
    int parkSt = gate.take(parked);
    check("w10p: weak pass setup parks fiber",
        parkSt == Abi.BLOCK && parked.state == FiberState.BLOCKED,
        "status=" + parkSt + " state=" + parked.state);

    Fiber mut = sched.newFiber(0);
    mut.pushInfo(Stop.frame(0, 1));
    Info boxInfo = Info.constructor("W10P.Box", 1, new byte[] {Abi.REP_REF});
    Object deadKey = new Con.R1(boxInfo, "dead-key");
    Object val = new Con.R1(boxInfo, "val");
    int mkSt = Weak.mkNoFinalizer(mut, deadKey, val);
    check("w10p: weak pass mkNoFinalizer succeeds",
        (mkSt == Abi.RETURN || mkSt == Abi.YIELD) && mut.r[0] instanceof Weak,
        "status=" + mkSt + " r0=" + mut.r[0]);
    Weak w = (Weak) mut.r[0];
    mut.r[0] = null;

    Fiber prog = sched.newFiber(0);
    if (!prog.reserve(0, 2)) {
      throw new IllegalStateException("reserve");
    }
    prog.pushInfo(Stop.frame(0, 1));
    prog.pushInfo(entry);

    RootSnapshot snap =
        new RootSnapshot.Builder().addFiber(parked).addFiber(prog).build();
    WeakTrace.PassResult pr = WeakTrace.runPass(parked, snap);
    check("w10p: weak pass over hoisted PAP module succeeds",
        !pr.aborted && pr.deaths >= 1,
        "aborted=" + pr.aborted + " deaths=" + pr.deaths + " reason=" + pr.abortReason);

    Fiber probe = sched.newFiber(0);
    int derefSt = Weak.deRef(probe, w);
    check("w10p: weak pass sweeps dead weak under hoisted PAP module",
        derefSt == Abi.RETURN && probe.w[0] == 0,
        "status=" + derefSt + " w0=" + probe.w[0]);
  }
}
