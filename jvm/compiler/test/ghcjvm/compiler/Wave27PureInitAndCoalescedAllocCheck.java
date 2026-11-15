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
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.AllocationCounterOps;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Reexec;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.ConstantInstruction;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 27 check: nursery-competitive memory (pure {@code <init>}, coalesced
 * block charges, compact headers, generational ZGC profile).
 *
 * <ol>
 *   <li>Pure constructors for C2 escape analysis and Graal PEA: every
 *   {@code Con} constructor (base plus all flat subclasses and
 *   {@code ConN}), every {@code Pap} constructor, and every {@code Thunk}
 *   constructor performs only {@code final}/instance field stores — no
 *   {@code invokestatic}, no {@code putstatic}, no {@code VarHandle} fence,
 *   no {@code MallocOps}/registration call, and no virtual call other than
 *   the array-clone intrinsic on caller-owned parameter arrays. The
 *   static-pointer fingerprint registers post-construction (factories and
 *   the compile-time-gated generated-code call), proved by the positive
 *   {@code noteConstructed} references in {@code make}/{@code makeOwned}/
 *   {@code ofTrustedArrays} and their absence from every {@code <init>}.</li>
 *   <li>Basic-block coalesced allocation charging: one straight-line run of
 *   static-size constructor allocations pays a single combined
 *   {@code chargeAfterSuccess} debit (native GHC's single {@code Hp +=
 *   block_bytes} check per basic block); a case split keeps one charge per
 *   side; and a compiled run lands the exact summed bytes on the fiber
 *   counter (safe-point parity).</li>
 *   <li>Compact headers and GC profiles: {@code Reexec.withJitDefaults}
 *   still carries {@code -XX:+UseCompactObjectHeaders} with the opt-out
 *   honored; JDK 25 accepts {@code -XX:+UseZGC} and
 *   {@code -XX:+UseParallelGC}; both bench harnesses expose {@code --gc} and
 *   map it to the exact collector flags.</li>
 * </ol>
 *
 * <p>SelfCheck (0 failures) runs as the second recipe line of the
 * {@code compiler-wave27-check} Makefile target, not embedded here: it is a
 * separate RTS gate with its own timing budget.
 */
public final class Wave27PureInitAndCoalescedAllocCheck {
  private Wave27PureInitAndCoalescedAllocCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    pureInit();
    coalescedBlocks();
    gcProfiles();
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    int n = run();
    System.out.println("wave27-pure-init-coalesced-alloc-cases " + n);
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------- 1: pure <init> shapes

  private static byte[] classBytes(String resource) throws Exception {
    try (var in = Wave27PureInitAndCoalescedAllocCheck.class.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(resource + " not on classpath");
      }
      return in.readAllBytes();
    }
  }

  /** All <init> methods of the parsed class. */
  private static List<MethodModel> inits(ClassModel cm) {
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel mm : cm.methods()) {
      if (mm.methodName().stringValue().equals("<init>")) {
        out.add(mm);
      }
    }
    return out;
  }

  /**
   * True when an {@code <init>} body is pure: only field stores, branches,
   * validation throws, the array-clone intrinsic, and nested
   * {@code invokespecial} construction. Any static call, static store,
   * {@code VarHandle}/registration call, or non-clone virtual/interface
   * call fails (it would block C2 escape analysis / Graal PEA
   * scalar replacement of the fresh object).
   */
  private static String initImpurity(MethodModel mm) {
    if (mm.code().isEmpty()) {
      return "missing code";
    }
    for (CodeElement el : mm.code().get().elementList()) {
      if (el instanceof InvokeInstruction inv) {
        String owner = inv.method().owner().asInternalName();
        String name = inv.method().name().stringValue();
        if (inv.opcode() == Opcode.INVOKESTATIC) {
          return "invokestatic " + owner + "." + name;
        }
        if (owner.equals("java/lang/invoke/VarHandle")) {
          return "VarHandle call " + name;
        }
        if (owner.equals("ghcjvm/rts/MallocOps") || name.equals("noteConstructed")
            || name.equals("canonicalEnv")) {
          return "registration/helper call " + owner + "." + name;
        }
        if (inv.opcode() == Opcode.INVOKEVIRTUAL && !name.equals("clone")) {
          return "virtual call " + owner + "." + name;
        }
        if (inv.opcode() == Opcode.INVOKEINTERFACE) {
          return "interface call " + owner + "." + name;
        }
        if (inv.opcode() == Opcode.INVOKEDYNAMIC) {
          return "invokedynamic " + name;
        }
      }
      if (el instanceof FieldInstruction fi && fi.opcode() == Opcode.PUTSTATIC) {
        return "putstatic " + fi.field().owner().asInternalName() + "."
            + fi.field().name().stringValue();
      }
    }
    return null;
  }

  /** Whether any <init> of the class references the named method. */
  private static boolean initReferences(ClassModel cm, String name) throws Exception {
    for (MethodModel mm : inits(cm)) {
      if (mm.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : mm.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.method().name().stringValue().equals(name)) {
          return true;
        }
      }
    }
    return false;
  }

  /** Whether the named (non-init) method references the named callee. */
  private static boolean methodReferences(ClassModel cm, String method, String callee)
      throws Exception {
    for (MethodModel mm : cm.methods()) {
      if (!mm.methodName().stringValue().equals(method)) {
        continue;
      }
      if (mm.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : mm.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.method().name().stringValue().equals(callee)) {
          return true;
        }
      }
    }
    return false;
  }

  private static void pureInit() {
    try {
      List<String> conShapes = List.of("C0", "W1", "W2", "W3", "W4", "R1", "R2",
          "R3", "R4", "R5", "R6", "R7", "R8", "W1R1", "W1R2", "W1R3", "W1R4",
          "W2R1", "W2R2", "W2R3", "W3R1", "ConN");
      ClassModel base = ClassFile.of().parse(classBytes("/ghcjvm/rts/Con.class"));
      List<MethodModel> baseInits = inits(base);
      check("w27: Con base has exactly one <init>", baseInits.size() == 1,
          "inits=" + baseInits.size());
      for (MethodModel mm : baseInits) {
        String impurity = initImpurity(mm);
        check("w27: Con.<init> pure", impurity == null, String.valueOf(impurity));
      }
      for (String shape : conShapes) {
        ClassModel cm =
            ClassFile.of().parse(classBytes("/ghcjvm/rts/Con$" + shape + ".class"));
        List<MethodModel> ms = inits(cm);
        check("w27: Con$" + shape + " has <init>", !ms.isEmpty(), "none");
        for (MethodModel mm : ms) {
          String impurity = initImpurity(mm);
          check("w27: Con$" + shape + ".<init> pure", impurity == null,
              String.valueOf(impurity));
        }
        check("w27: Con$" + shape + ".<init> never registers",
            !initReferences(cm, "noteConstructed"), "still calls noteConstructed");
      }
      // The registration lives post-construction in the factories.
      check("w27: Con.make registers post-construction",
          methodReferences(base, "make", "noteConstructed"), "no noteConstructed in make");
      check("w27: Con.makeOwned registers post-construction",
          methodReferences(base, "makeOwned", "noteConstructed"),
          "no noteConstructed in makeOwned");
      check("w27: Con.ofTrustedArrays registers post-construction",
          methodReferences(base, "ofTrustedArrays", "noteConstructed"),
          "no noteConstructed in ofTrustedArrays");

      ClassModel pap = ClassFile.of().parse(classBytes("/ghcjvm/rts/Pap.class"));
      List<MethodModel> papInits = inits(pap);
      check("w27: Pap has <init>", !papInits.isEmpty(), "none");
      for (MethodModel mm : papInits) {
        String impurity = initImpurity(mm);
        check("w27: Pap.<init> pure", impurity == null, String.valueOf(impurity));
      }

      ClassModel thunk = ClassFile.of().parse(classBytes("/ghcjvm/rts/Thunk.class"));
      List<MethodModel> thunkInits = inits(thunk);
      check("w27: Thunk has <init>", !thunkInits.isEmpty(), "none");
      for (MethodModel mm : thunkInits) {
        String impurity = initImpurity(mm);
        check("w27: Thunk.<init> pure", impurity == null, String.valueOf(impurity));
      }
      check("w27: Thunk.<init> inlines its env (no canonicalEnv call)",
          !initReferences(thunk, "canonicalEnv"), "still calls canonicalEnv");
      // The setEnv* knot-tying path may keep sharing the helper (not <init>).
      check("w27: Thunk.setEnv still shares canonicalEnv",
          methodReferences(thunk, "setEnv", "canonicalEnv"), "helper lost");
      for (String shape : List.of("R1", "R2", "W1", "W1R1", "N")) {
        ClassModel cm =
            ClassFile.of().parse(classBytes("/ghcjvm/rts/Thunk$" + shape + ".class"));
        List<MethodModel> ms = inits(cm);
        check("w27: Thunk$" + shape + " has <init>", !ms.isEmpty(), "none");
        for (MethodModel mm : ms) {
          String impurity = initImpurity(mm);
          check("w27: Thunk$" + shape + ".<init> pure", impurity == null,
              String.valueOf(impurity));
        }
      }
    } catch (Throwable t) {
      check("w27: pure <init> shapes", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- 2: coalesced blocks

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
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

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(new Binder(id, typeReps, true),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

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

  private static Doc docOf(String module, List<Bind> binds, Map<String, Constructor> ctors,
      Map<String, External> externals) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(false, binds)), ctors,
        Map.of(), externals,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static List<CodeElement> codeOf(MethodModel m) {
    if (m.code().isEmpty()) {
      return List.of();
    }
    return new ArrayList<>(m.code().get().elementList());
  }

  private static long countChargeAfterSuccess(byte[] bytes) throws Exception {
    long n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction inv
            && inv.opcode() == Opcode.INVOKESTATIC
            && inv.method().name().stringValue().equals("chargeAfterSuccess")) {
          n++;
        }
      }
    }
    return n;
  }

  private static List<Long> chargeTotals(byte[] bytes) throws Exception {
    List<Long> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      List<CodeElement> els = codeOf(m);
      for (int i = 0; i < els.size(); i++) {
        if (els.get(i) instanceof InvokeInstruction inv
            && inv.opcode() == Opcode.INVOKESTATIC
            && inv.method().name().stringValue().equals("chargeAfterSuccess")
            && i > 0 && els.get(i - 1) instanceof ConstantInstruction.LoadConstantInstruction lc) {
          Object c = lc.constantValue();
          if (c instanceof Long l) {
            out.add(l);
          } else if (c instanceof Integer k) {
            out.add((long) k);
          }
        }
      }
    }
    return out;
  }

  /** Link one compiled module through the production {@link Linker}. */
  private static Info linkEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  /** Run to completion across scheduler-quantum yields. */
  private static void runToDone(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
  }

  /**
   * Run a linked entry on a fresh fiber with the nursery buffer draining
   * into a zeroed counter, so the final raw counter is exactly the sum of
   * the block charges the run executed.
   */
  private static Fiber runCounted(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps, long[] words) throws Exception {
    Info info = linkEntry(c, module, entry, arity, argReps, resultReps);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    boolean wordResult = resultReps.size() == 1 && resultReps.get(0).equals("int");
    f.pushInfo(wordResult ? Stop.frame(1, 0) : Stop.frame(0, 1));
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    f.next = info;
    runToDone(f);
    return f;
  }

  // One INT field: no pointers, 8 payload bytes -> 2 words -> 16 bytes.
  private static final long K16 = 16L;
  // Two reference fields: 2 pointer words -> 3 words -> 24 bytes.
  private static final long KP24 = 24L;

  private static Constructor k1Ctor(String module, String name, int tag) {
    return new Constructor(conIdent("u", module, name), null, tag, 1,
        List.of(Rep.INT), null);
  }

  private static Constructor kpCtor(String module, String name, int tag) {
    return new Constructor(conIdent("u", module, name), null, tag, 2,
        List.of(Rep.LIFTED, Rep.LIFTED), null);
  }

  private static Bind conBind(String var, Ident con, String lit) {
    return new Bind(localBinder(lid(var), List.of(Rep.LIFTED)),
        new ConRhs("none", con, List.of(new LitArg(intLit(lit))), List.of()));
  }

  /**
   * Fixture A: two sequential single-constructor lets feeding a pair
   * scrutinee, all one straight-line block. The two 16-byte boxes plus the
   * 24-byte pair must pay one combined 56-byte debit.
   */
  private static Doc straightDoc() {
    String module = "W27A";
    Ident k1 = conIdent("u", module, "K1");
    Ident kp = conIdent("u", module, "KP");
    Ident a = lid("w27a");
    Ident b = lid("w27b");
    Ident seed = lid("w27seed");
    Expr tail = new ConE(kp, List.of(new VarArg(a), new VarArg(b)), List.of());
    Expr body = new LetE(false, false, List.of(conBind("w27a", k1, "1")),
        new LetE(false, false, List.of(conBind("w27b", k1, "2")), tail));
    Bind entry = fun(gid("u", module, "ko"),
        List.of(localBinder(seed, List.of(Rep.INT))), List.of(Rep.LIFTED), body);
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(k1.key(), k1Ctor(module, "K1", 1));
    ctors.put(kp.key(), kpCtor(module, "KP", 2));
    return docOf(module, List.of(entry), ctors, Map.of());
  }

  /**
   * Fixture B: a constructor scrutinee split whose taken arm allocates a
   * second constructor. The two 16-byte boxes live in different blocks, so
   * the module must carry exactly two 16-byte debits (no merge across the
   * split) and the run must land exactly 32 bytes.
   */
  private static Doc splitDoc() {
    String module = "W27B";
    Ident k1 = conIdent("u", module, "K1");
    Ident k2 = conIdent("u", module, "K2");
    Ident t = lid("w27t");
    Ident seed = lid("w27seed");
    Expr arm = new ConE(k2, List.of(new VarArg(t)), List.of());
    Expr body = new CaseE(new ConE(k1, List.of(new LitArg(intLit("7"))), List.of()),
        localBinder(lid("w27s"), List.of(Rep.LIFTED)), new AltType("alg", 0, null, null),
        List.of(new Alt("data", k1, null, List.of(localBinder(t, List.of(Rep.INT))), arm)));
    Bind entry = fun(gid("u", module, "ko2"),
        List.of(localBinder(seed, List.of(Rep.INT))), List.of(Rep.LIFTED), body);
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(k1.key(), k1Ctor(module, "K1", 1));
    ctors.put(k2.key(), k1Ctor(module, "K2", 2));
    return docOf(module, List.of(entry), ctors, Map.of());
  }

  /** Fixture C: a lone constructor keeps the exact legacy single debit. */
  private static Doc singleDoc() {
    String module = "W27C";
    Ident k1 = conIdent("u", module, "K1");
    Ident seed = lid("w27seed");
    Expr body = new ConE(k1, List.of(new LitArg(intLit("7"))), List.of());
    Bind entry = fun(gid("u", module, "ko3"),
        List.of(localBinder(seed, List.of(Rep.INT))), List.of(Rep.LIFTED), body);
    Map<String, Constructor> ctors = Map.of(k1.key(), k1Ctor(module, "K1", 1));
    return docOf(module, List.of(entry), ctors, Map.of());
  }

  private static void coalescedBlocks() {
    try {
      Compiled straight = compileDoc(straightDoc());
      long straightSites = countChargeAfterSuccess(straight.bytes());
      List<Long> straightTotals = chargeTotals(straight.bytes());
      check("w27: straight-line multi-alloc block pays one charge", straightSites == 1,
          "sites=" + straightSites);
      check("w27: straight-line charge sums exact block bytes",
          straightTotals.size() == 1 && straightTotals.get(0) == 2 * K16 + KP24,
          "totals=" + straightTotals);
      Fiber sf = runCounted(straight, "W27A", "ko", 1, List.of("int"),
          List.of("lifted"), new long[] {0L});
      check("w27: straight-line run returns the pair",
          sf.r[0] instanceof Con c && c.refCount() == 2, "r0=" + sf.r[0]);
      check("w27: straight-line run lands exact bytes on the counter",
          sf.allocCounter.get() == -(2 * K16 + KP24)
              && AllocationCounterOps.readCurrent(sf) == -(2 * K16 + KP24),
          "raw=" + sf.allocCounter.get());

      Compiled split = compileDoc(splitDoc());
      long splitSites = countChargeAfterSuccess(split.bytes());
      List<Long> splitTotals = chargeTotals(split.bytes());
      check("w27: split blocks keep one charge per side", splitSites == 2,
          "sites=" + splitSites);
      check("w27: split charges sum exact per-side bytes",
          splitTotals.equals(List.of(K16, K16)), "totals=" + splitTotals);
      Fiber bf = runCounted(split, "W27B", "ko2", 1, List.of("int"),
          List.of("lifted"), new long[] {0L});
      check("w27: split run returns the arm box",
          bf.r[0] instanceof Con c && c.wordCount() == 1 && c.word(0) == 7L,
          "r0=" + bf.r[0]);
      check("w27: split run lands exact bytes on the counter",
          bf.allocCounter.get() == -(2 * K16)
              && AllocationCounterOps.readCurrent(bf) == -(2 * K16),
          "raw=" + bf.allocCounter.get());

      Compiled single = compileDoc(singleDoc());
      check("w27: lone constructor keeps one per-site shaped charge",
          countChargeAfterSuccess(single.bytes()) == 1,
          "sites=" + countChargeAfterSuccess(single.bytes()));
      check("w27: lone charge is the exact 16-byte box",
          chargeTotals(single.bytes()).equals(List.of(K16)),
          "totals=" + chargeTotals(single.bytes()));
    } catch (Throwable t) {
      check("w27: coalesced block charges", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- 3: headers and GC

  private static void gcProfiles() {
    try {
      // The packaged launcher default still carries compact headers, and an
      // explicit opt-out is honored (never overridden). withJitDefaults is
      // package-private in ghcjvm.rts (same as the RTS-side Wave11 check),
      // so this cross-package compiler check reaches it reflectively.
      List<String> defaults = jitDefaults(List.of());
      check("w27: jit defaults carry compact headers",
          defaults.contains("-XX:+UseCompactObjectHeaders"), String.valueOf(defaults));
      List<String> opted = jitDefaults(List.of("-XX:-UseCompactObjectHeaders"));
      check("w27: compact-headers opt-out honored",
          opted.contains("-XX:-UseCompactObjectHeaders")
              && !opted.contains("-XX:+UseCompactObjectHeaders"),
          String.valueOf(opted));

      // JDK 25 accepts the --gc collector flags (generational ZGC is the
      // sole ZGC mode, so no ZGenerational flag exists to probe).
      String javaBin = System.getProperty("java.home") + "/bin/java";
      check("w27: JDK 25 accepts -XX:+UseZGC", probesFlag(javaBin, "-XX:+UseZGC"),
          javaBin);
      check("w27: JDK 25 accepts -XX:+UseParallelGC",
          probesFlag(javaBin, "-XX:+UseParallelGC"), javaBin);

      // Both harnesses expose --gc and map it to the exact collector flags.
      String python = System.getenv("PYTHON");
      if (python == null || python.isBlank()) {
        python = "python3";
      }
      String root = System.getProperty("user.dir");
      check("w27: nofib harness exposes --gc",
          scriptHelpHas(python, root + "/scripts/run_nofib.py", "--gc"), python);
      check("w27: bench harness exposes --gc",
          scriptHelpHas(python, root + "/scripts/run_native_vs_jvm_bench.py", "--gc"),
          python);
      check("w27: nofib --gc maps collectors exactly",
          scriptGcMaps(python, root + "/scripts/run_nofib.py"), python);
      check("w27: bench --gc maps collectors exactly",
          scriptGcMaps(python, root + "/scripts/run_native_vs_jvm_bench.py"), python);
    } catch (Throwable t) {
      check("w27: compact headers and GC profiles", false, String.valueOf(t));
    }
  }

  /** Reflective bridge to package-private {@code Reexec.withJitDefaults}. */
  @SuppressWarnings("unchecked")
  private static List<String> jitDefaults(List<String> flags) throws Exception {
    java.lang.reflect.Method m =
        Reexec.class.getDeclaredMethod("withJitDefaults", List.class);
    m.setAccessible(true);
    return (List<String>) m.invoke(null, flags);
  }

  private static boolean probesFlag(String javaBin, String flag) {
    try {
      Process p = new ProcessBuilder(javaBin, flag, "-version")
          .redirectErrorStream(true).start();
      String out = new String(p.getInputStream().readAllBytes(),
          java.nio.charset.StandardCharsets.UTF_8);
      boolean done = p.waitFor(60, java.util.concurrent.TimeUnit.SECONDS);
      if (!done) {
        p.destroyForcibly();
        return false;
      }
      return p.exitValue() == 0 && !out.contains("Unrecognized VM option");
    } catch (Throwable t) {
      return false;
    }
  }

  private static boolean scriptHelpHas(String python, String script, String token) {
    try {
      Process p = new ProcessBuilder(python, script, "--help")
          .redirectErrorStream(true).start();
      String out = new String(p.getInputStream().readAllBytes(),
          java.nio.charset.StandardCharsets.UTF_8);
      boolean done = p.waitFor(120, java.util.concurrent.TimeUnit.SECONDS);
      if (!done) {
        p.destroyForcibly();
        return false;
      }
      return p.exitValue() == 0 && out.contains(token);
    } catch (Throwable t) {
      return false;
    }
  }

  /**
   * Import the harness module and exercise its pure mapping: default is
   * empty (baselines unchanged), zgc/g1/parallel yield exactly one flag
   * each, unknown collectors and collector conflicts refuse.
   */
  private static boolean scriptGcMaps(String python, String script) {
    // Newlines (never ';') separate statements: 'try:' is compound and may
    // not follow a semicolon on the same logical line.
    String snippet = "import runpy, sys\n"
        + "n = runpy.run_path(sys.argv[1])\n"
        + "assert n['gc_flags']('default') == [], n['gc_flags']('default')\n"
        + "assert n['gc_flags']('zgc') == ['-XX:+UseZGC'], n['gc_flags']('zgc')\n"
        + "assert n['gc_flags']('g1') == ['-XX:+UseG1GC'], n['gc_flags']('g1')\n"
        + "assert n['gc_flags']('parallel') == ['-XX:+UseParallelGC'], n['gc_flags']('parallel')\n"
        + "assert n['with_gc_flags']('zgc', ['-Xmx2g']) == ['-XX:+UseZGC', '-Xmx2g']\n"
        + "assert n['with_gc_flags']('default', ['-Xmx2g']) == ['-Xmx2g']\n"
        + "bad = 0\n"
        + "try:\n n['gc_flags']('shenandoah')\n"
        + "except ValueError:\n bad += 1\n"
        + "try:\n n['with_gc_flags']('zgc', ['-XX:+UseG1GC'])\n"
        + "except ValueError:\n bad += 1\n"
        + "assert bad == 2, bad\n"
        + "print('gc-map-ok')";
    try {
      Process p = new ProcessBuilder(python, "-c", snippet, script)
          .redirectErrorStream(true).start();
      String out = new String(p.getInputStream().readAllBytes(),
          java.nio.charset.StandardCharsets.UTF_8);
      boolean done = p.waitFor(180, java.util.concurrent.TimeUnit.SECONDS);
      if (!done) {
        p.destroyForcibly();
        return false;
      }
      return p.exitValue() == 0 && out.contains("gc-map-ok");
    } catch (Throwable t) {
      return false;
    }
  }
}
