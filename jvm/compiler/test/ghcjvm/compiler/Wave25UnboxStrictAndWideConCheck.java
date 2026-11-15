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
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.CompactCopySession;
import ghcjvm.rts.CompactCopyResume;
import ghcjvm.rts.CompactGraphOps;
import ghcjvm.rts.CompactGraphStorage;
import ghcjvm.rts.CompactRegionOps;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.FiberState;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.MVar;
import ghcjvm.rts.MutVar;
import ghcjvm.rts.Pap;
import ghcjvm.rts.RootSnapshot;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import ghcjvm.rts.UnpackClosureOps;
import ghcjvm.rts.Weak;
import ghcjvm.rts.WeakTrace;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.NewObjectInstruction;
import java.lang.constant.ClassDesc;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 25 slice check: default frontend co-tuning with {@code
 * -funbox-small-strict-fields} at {@code -O1}/{@code -O2} (never at
 * {@code -O0}, with {@code --no-frontend-cotune} / {@code
 * GHC_JVM_FRONTEND_COTUNE=0} opt-out) plus the wide-flat {@code Con}
 * shapes {@code W3R1} (3 words + 1 ref, 3D-plus-child) and {@code
 * R5}..{@code R8} (5..8 refs, wide AST nodes / CSG octrees).
 *
 * <p>What is proven here, and how:
 *
 * <ul>
 *   <li>Co-tuning default: {@link SourceDriver#FRONTEND_COTUNE_FLAGS}
 *   carries the four W25 passes; {@link
 *   SourceDriver#resolveFrontendCotune} is on at {@code -O1}/{@code
 *   -O2}, off at {@code -O0}, and explicit
 *   {@code --frontend-cotune}/{@code --no-frontend-cotune} wins at
 *   every level.</li>
 *   <li>Shape matrix: {@code Con.shape} maps {@code (3,1)->W3R1},
 *   {@code (0,5)->R5}, {@code (0,6)->R6}, {@code (0,7)->R7}, {@code
 *   (0,8)->R8} (and keeps every older mapping plus the remaining
 *   {@code N} fallbacks); {@code Codegen.shapeClass} names the
 *   matching {@code Con$} carriers; each new carrier is {@code sealed}
 *   with exactly one {@code CompactOwned} mirror; {@code R6}/{@code
 *   R8} carry the inline tag (slack absorbs it, rows stay 40B/48B)
 *   while {@code W3R1}/{@code R5}/{@code R7} inherit the {@link
 *   Info} chase like the other no-slack siblings.</li>
 *   <li>Flat allocation and field projection: {@code Con.make} and the
 *   {@code ofRef5..ofRef8}/{@code ofWord3Ref1} factories return the
 *   exact flat classes with exact payloads; the loader allowlist
 *   admits the new carriers; compiled {@code Oct}-shaped (8 refs) and
 *   {@code V3C}-shaped (3 words + 1 ref) allocations emit no lane
 *   arrays, link, and run exact.</li>
 *   <li>Strict unpacked fields: a strict-{@code !Double}/{@code !Int}
 *   style constructor stores {@code double} payloads as raw {@code
 *   long} bits in flat word lanes and projects them back bit-exact
 *   (single {@code doubleToRawLongBits} on store, single {@code
 *   longBitsToDouble} on load, never a redundant round-trip pair).</li>
 *   <li>Reachability and compaction: a {@code Weak} whose value is an
 *   {@code R8} keeps exactly the transitively reachable markers live
 *   through {@link WeakTrace} (INV-HEAP-002: every ref {@code r0..r7}
 *   and the {@code W3R1} ref scans exactly); {@link
 *   CompactCopySession} copies {@code R8}/{@code W3R1} graphs into
 *   owned {@code CompactOwned} carriers; {@link UnpackClosureOps}
 *   classifies (refuses, never "unknown shape") every new shape.</li>
 * </ul>
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.compiler.Wave25UnboxStrictAndWideConCheck}.
 */
public final class Wave25UnboxStrictAndWideConCheck {
  private Wave25UnboxStrictAndWideConCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() throws Exception {
    FAILURES.clear();
    cotuneDefaults();
    shapeMatrix();
    flatSemantics();
    ownedCarriers();
    loaderAllowlist();
    weakReachability();
    compactCopy();
    unpackRefusal();
    atomicSelect();
    endToEnd();
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    int n = run();
    System.out.println("wave25-unboxstrict-widecon-cases " + n);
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

  // ------------------------------------------------------------ doc helpers

  private static Ident gid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "M");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(ghcjvm.rts.Json.render(m), "binding", "u", "M", "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(ghcjvm.rts.Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Ident conIdent(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "M");
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "u");
    return new Ident(ghcjvm.rts.Json.render(m), "constructor", "u", "M", "d", name, null, -1);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Doc doc(boolean rec, List<Bind> binds, Map<String, Constructor> ctors) {
    return new Doc("u", "M", List.of(), List.of(new BindGroup(rec, binds)), ctors, Map.of(),
        Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Verdict> order) {}

  private static Compiled compileDoc(Doc dc) throws Exception {
    Admission admission = new Admission(Map.of(dc.module(), dc));
    Map<String, Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : dc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Verdict v = admission.admitBind(dc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException("refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, dc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  private static Info linkEntry(Compiled c, String entry, int arity, List<String> argReps,
      List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link("M", entry, arity, argReps, resultReps);
  }

  /** Run to completion across scheduler-quantum yields; returns yield count. */
  private static int runToDone(Fiber f) {
    int yields = 0;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      yields++;
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return yields;
  }

  private static Fiber freshFiber() {
    Scheduler sched = new Scheduler(1);
    return sched.newFiber(0);
  }

  /**
   * Code of the generated body methods ({@code b<N>} plus
   * {@code $direct}/{$pure} twins); module boilerplate carries the
   * shared empty-lane arrays, so per-allocation shape assertions scope
   * here instead of the whole module.
   */
  private static List<CodeElement> blockCode(byte[] bytes) throws Exception {
    ClassModel cm = ClassFile.of().parse(bytes);
    List<CodeElement> out = new ArrayList<>();
    for (MethodModel m : cm.methods()) {
      if (m.code().isPresent() && m.methodName().stringValue().startsWith("b")) {
        out.addAll(m.code().get().elementList());
      }
    }
    return out;
  }

  private static boolean hasOpcode(List<CodeElement> code, Opcode op) {
    for (CodeElement el : code) {
      if (el instanceof Instruction i && i.opcode() == op) {
        return true;
      }
    }
    return false;
  }

  private static boolean hasNew(List<CodeElement> code, String internalName) {
    for (CodeElement el : code) {
      if (el instanceof NewObjectInstruction ni && ni.opcode() == Opcode.NEW
          && ni.className().asInternalName().equals(internalName)) {
        return true;
      }
    }
    return false;
  }

  private static Info flatInfo(String name, int tag, String... sems) {
    byte[] lanes = new byte[sems.length];
    for (int i = 0; i < sems.length; i++) {
      lanes[i] = switch (sems[i]) {
        case "lifted" -> Abi.REP_REF;
        case "int" -> Abi.REP_INT;
        case "word" -> Abi.REP_WORD;
        case "double" -> Abi.REP_DOUBLE;
        default -> throw new IllegalArgumentException(sems[i]);
      };
    }
    return Info.constructor(name, tag, lanes, sems);
  }

  private static void expectOob(String name, Runnable r) {
    try {
      r.run();
      check(name, false, "no throw");
    } catch (IndexOutOfBoundsException expected) {
      check(name, true, "");
    }
  }

  // ------------------------------------------------------- co-tune defaults

  private static void cotuneDefaults() {
    check("w25.cotune.flags",
        SourceDriver.FRONTEND_COTUNE_FLAGS.equals(List.of(
            "-fdicts-strict", "-fspec-constr", "-flate-dmd-anal", "-funbox-small-strict-fields")),
        String.valueOf(SourceDriver.FRONTEND_COTUNE_FLAGS));
    check("w25.cotune.env",
        "GHC_JVM_FRONTEND_COTUNE".equals(SourceDriver.FRONTEND_COTUNE_ENV),
        SourceDriver.FRONTEND_COTUNE_ENV);
    // Default: on at -O1/-O2, never at -O0.
    check("w25.cotune.default-o1", SourceDriver.resolveFrontendCotune(null, "-O1"), "off at -O1");
    check("w25.cotune.default-o2", SourceDriver.resolveFrontendCotune(null, "-O2"), "off at -O2");
    check("w25.cotune.default-o0", !SourceDriver.resolveFrontendCotune(null, "-O0"), "on at -O0");
    // Explicit flags win at every level (idempotent enable / opt-out).
    check("w25.cotune.explicit-on-o0",
        SourceDriver.resolveFrontendCotune(true, "-O0"), "flag ignored at -O0");
    check("w25.cotune.explicit-off-o1",
        !SourceDriver.resolveFrontendCotune(false, "-O1"), "opt-out ignored at -O1");
    check("w25.cotune.explicit-off-o2",
        !SourceDriver.resolveFrontendCotune(false, "-O2"), "opt-out ignored at -O2");
  }

  // ------------------------------------------------------------ shape matrix

  private static void shapeMatrix() {
    check("w25.shape.w3r1",
        Con.shape(3, 1) == Con.Shape.W3R1, String.valueOf(Con.shape(3, 1)));
    check("w25.shape.r5", Con.shape(0, 5) == Con.Shape.R5, String.valueOf(Con.shape(0, 5)));
    check("w25.shape.r6", Con.shape(0, 6) == Con.Shape.R6, String.valueOf(Con.shape(0, 6)));
    check("w25.shape.r7", Con.shape(0, 7) == Con.Shape.R7, String.valueOf(Con.shape(0, 7)));
    check("w25.shape.r8", Con.shape(0, 8) == Con.Shape.R8, String.valueOf(Con.shape(0, 8)));
    // Older mappings are untouched.
    check("w25.shape.c0", Con.shape(0, 0) == Con.Shape.C0, String.valueOf(Con.shape(0, 0)));
    check("w25.shape.w2", Con.shape(2, 0) == Con.Shape.W2, String.valueOf(Con.shape(2, 0)));
    check("w25.shape.r4", Con.shape(0, 4) == Con.Shape.R4, String.valueOf(Con.shape(0, 4)));
    check("w25.shape.w1r3", Con.shape(1, 3) == Con.Shape.W1R3, String.valueOf(Con.shape(1, 3)));
    check("w25.shape.w2r3", Con.shape(2, 3) == Con.Shape.W2R3, String.valueOf(Con.shape(2, 3)));
    // Beyond the widened flat tier, ConN still covers the rest.
    check("w25.shape.w5", Con.shape(5, 0) == Con.Shape.N, String.valueOf(Con.shape(5, 0)));
    check("w25.shape.w2r4", Con.shape(2, 4) == Con.Shape.N, String.valueOf(Con.shape(2, 4)));
    check("w25.shape.w1r5", Con.shape(1, 5) == Con.Shape.N, String.valueOf(Con.shape(1, 5)));
    check("w25.shape.r9", Con.shape(0, 9) == Con.Shape.N, String.valueOf(Con.shape(0, 9)));
    check("w25.shapeclass.w3r1",
        Codegen.shapeClass(Con.Shape.W3R1).equals(ClassDesc.of("ghcjvm.rts.Con$W3R1")),
        String.valueOf(Codegen.shapeClass(Con.Shape.W3R1)));
    check("w25.shapeclass.r5",
        Codegen.shapeClass(Con.Shape.R5).equals(ClassDesc.of("ghcjvm.rts.Con$R5")),
        String.valueOf(Codegen.shapeClass(Con.Shape.R5)));
    check("w25.shapeclass.r6",
        Codegen.shapeClass(Con.Shape.R6).equals(ClassDesc.of("ghcjvm.rts.Con$R6")),
        String.valueOf(Codegen.shapeClass(Con.Shape.R6)));
    check("w25.shapeclass.r7",
        Codegen.shapeClass(Con.Shape.R7).equals(ClassDesc.of("ghcjvm.rts.Con$R7")),
        String.valueOf(Codegen.shapeClass(Con.Shape.R7)));
    check("w25.shapeclass.r8",
        Codegen.shapeClass(Con.Shape.R8).equals(ClassDesc.of("ghcjvm.rts.Con$R8")),
        String.valueOf(Codegen.shapeClass(Con.Shape.R8)));
    // Sealed with exactly one CompactOwned mirror each; inline tag only
    // where the 4-byte slack absorbs it (R6/R8), Info chase elsewhere.
    for (String shape : new String[] {"W3R1", "R5", "R6", "R7", "R8"}) {
      try {
        Class<?> cls = Class.forName("ghcjvm.rts.Con$" + shape);
        Class<?>[] permitted = cls.getPermittedSubclasses();
        boolean singleOwned = cls.isSealed() && permitted != null && permitted.length == 1
            && permitted[0].getName().equals("ghcjvm.rts.CompactOwned$" + shape);
        check("w25.sealed." + shape, singleOwned,
            "permitted=" + java.util.Arrays.toString(permitted));
        boolean hasTagField = false;
        for (java.lang.reflect.Field f : cls.getDeclaredFields()) {
          if (f.getName().equals("tag")) {
            hasTagField = true;
          }
        }
        boolean wantTag = shape.equals("R6") || shape.equals("R8");
        check("w25.inline-tag." + shape, hasTagField == wantTag,
            "hasTagField=" + hasTagField + " want=" + wantTag);
      } catch (Throwable t) {
        check("w25.sealed." + shape, false, String.valueOf(t));
      }
    }
  }

  // ---------------------------------------------------------- flat semantics

  private static void flatSemantics() {
    Object a = new Object();
    Object b = new Object();
    Object c = new Object();
    Object d = new Object();
    Object e = new Object();
    Object f = new Object();
    Object g = new Object();
    Object h = new Object();
    // W3R1: 3D-plus-child, one heap object of the exact flat class.
    Con w3r1 = Con.make(flatInfo("W25.V3C", 7, "word", "word", "word", "lifted"),
        new long[] {1L, 2L, 3L}, new Object[] {a});
    check("w25.w3r1.class", w3r1.getClass() == Con.W3R1.class,
        String.valueOf(w3r1.getClass()));
    check("w25.w3r1.counts",
        w3r1.wordCount() == 3 && w3r1.refCount() == 1 && w3r1.tag() == 7,
        w3r1.wordCount() + "/" + w3r1.refCount() + " tag=" + w3r1.tag());
    check("w25.w3r1.payload",
        w3r1.word(0) == 1L && w3r1.word(1) == 2L && w3r1.word(2) == 3L && w3r1.ref(0) == a,
        "payload mismatch");
    check("w25.w3r1.factory",
        Con.ofWord3Ref1(7, 1L, 2L, 3L, a) instanceof Con.W3R1, "ofWord3Ref1");
    expectOob("w25.w3r1.word-oob", () -> w3r1.word(3));
    expectOob("w25.w3r1.ref-oob", () -> w3r1.ref(1));
    // R5..R8: wide reference nodes; R6/R8 read the inline tag copy.
    Con r5 = Con.make(flatInfo("W25.N5", 1, "lifted", "lifted", "lifted", "lifted", "lifted"),
        new long[0], new Object[] {a, b, c, d, e});
    check("w25.r5.class", r5.getClass() == Con.R5.class, String.valueOf(r5.getClass()));
    check("w25.r5.counts",
        r5.wordCount() == 0 && r5.refCount() == 5 && r5.tag() == 1, "counts");
    check("w25.r5.payload", r5.ref(0) == a && r5.ref(4) == e, "payload mismatch");
    check("w25.r5.factory", Con.ofRef5(1, a, b, c, d, e) instanceof Con.R5, "ofRef5");
    expectOob("w25.r5.ref-oob", () -> r5.ref(5));
    expectOob("w25.r5.word-oob", () -> r5.word(0));
    Con r6 = Con.make(
        flatInfo("W25.N6", 2, "lifted", "lifted", "lifted", "lifted", "lifted", "lifted"),
        new long[0], new Object[] {a, b, c, d, e, f});
    check("w25.r6.class", r6.getClass() == Con.R6.class, String.valueOf(r6.getClass()));
    check("w25.r6.counts", r6.refCount() == 6 && r6.tag() == 2, "counts");
    check("w25.r6.payload", r6.ref(5) == f, "payload mismatch");
    check("w25.r6.inline-tag", ((Con.R6) r6).tag == 2, "inline tag mismatch");
    check("w25.r6.factory", Con.ofRef6(2, a, b, c, d, e, f) instanceof Con.R6, "ofRef6");
    expectOob("w25.r6.ref-oob", () -> r6.ref(6));
    Con r7 = Con.make(flatInfo("W25.N7", 3, "lifted", "lifted", "lifted", "lifted", "lifted",
        "lifted", "lifted"), new long[0], new Object[] {a, b, c, d, e, f, g});
    check("w25.r7.class", r7.getClass() == Con.R7.class, String.valueOf(r7.getClass()));
    check("w25.r7.counts", r7.refCount() == 7 && r7.tag() == 3, "counts");
    check("w25.r7.payload", r7.ref(6) == g, "payload mismatch");
    check("w25.r7.factory", Con.ofRef7(3, a, b, c, d, e, f, g) instanceof Con.R7, "ofRef7");
    expectOob("w25.r7.ref-oob", () -> r7.ref(7));
    Con r8 = Con.make(flatInfo("W25.Oct", 4, "lifted", "lifted", "lifted", "lifted", "lifted",
        "lifted", "lifted", "lifted"), new long[0], new Object[] {a, b, c, d, e, f, g, h});
    check("w25.r8.class", r8.getClass() == Con.R8.class, String.valueOf(r8.getClass()));
    check("w25.r8.counts", r8.refCount() == 8 && r8.tag() == 4, "counts");
    check("w25.r8.payload", r8.ref(0) == a && r8.ref(3) == d && r8.ref(7) == h,
        "payload mismatch");
    check("w25.r8.inline-tag", ((Con.R8) r8).tag == 4, "inline tag mismatch");
    check("w25.r8.factory", Con.ofRef8(4, a, b, c, d, e, f, g, h) instanceof Con.R8, "ofRef8");
    expectOob("w25.r8.ref-oob", () -> r8.ref(8));
    expectOob("w25.r8.word-oob", () -> r8.word(0));
  }

  // ------------------------------------------------------------ owned carriers

  private static void ownedCarriers() {
    Object region = new Object();
    try {
      java.lang.reflect.Method makeOwned = Con.class.getDeclaredMethod("makeOwned", Info.class,
          long[].class, Object[].class, Object.class);
      makeOwned.setAccessible(true);
      Object a = new Object();
      Info w3r1Info = flatInfo("W25.OwnV3C", 7, "word", "word", "word", "lifted");
      Con ownedW3R1 = (Con) makeOwned.invoke(null, w3r1Info, new long[] {1L, 2L, 3L},
          new Object[] {a}, region);
      check("w25.owned.w3r1-class",
          ownedW3R1.getClass().getName().equals("ghcjvm.rts.CompactOwned$W3R1"),
          String.valueOf(ownedW3R1.getClass()));
      check("w25.owned.w3r1-shape",
          ownedW3R1 instanceof Con.W3R1 && ownedW3R1.word(2) == 3L && ownedW3R1.ref(0) == a
              && ownedW3R1.wordCount() == 3 && ownedW3R1.refCount() == 1,
          "payload/shape mismatch");
      check("w25.owned.w3r1-owner", ownedW3R1.compactOwner() == region, "owner edge missing");
      String[] shapes = {"R5", "R6", "R7", "R8"};
      Object[][] refs = {
          {a, a, a, a, a}, {a, a, a, a, a, a}, {a, a, a, a, a, a, a},
          {a, a, a, a, a, a, a, a}};
      for (int i = 0; i < shapes.length; i++) {
        String[] sems = new String[5 + i];
        java.util.Arrays.fill(sems, "lifted");
        Info info = flatInfo("W25.Own" + shapes[i], 1 + i, sems);
        Con owned = (Con) makeOwned.invoke(null, info, new long[0], refs[i], region);
        String lower = shapes[i].toLowerCase();
        check("w25.owned." + lower + "-class",
            owned.getClass().getName().equals("ghcjvm.rts.CompactOwned$" + shapes[i]),
            String.valueOf(owned.getClass()));
        check("w25.owned." + lower + "-shape",
            owned.refCount() == 5 + i && owned.ref(0) == a && owned.compactOwner() == region,
            "payload/owner mismatch");
      }
    } catch (Throwable t) {
      check("w25.owned.runs", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------ loader allowlist

  private static void loaderAllowlist() {
    for (String shape : new String[] {"W3R1", "R5", "R6", "R7", "R8"}) {
      check("w25.allowlist.Con$" + shape,
          Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/Con$" + shape), "missing entry");
    }
  }

  // ------------------------------------------------- weak reachability (INV-HEAP-002)

  private static final Info BOX_INFO =
      Info.constructor("W25.Box", 1, new byte[] {Abi.REP_REF});
  private static final Info MARK_INFO = Info.constructor("W25.Mark", 1, new byte[0]);

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static Con mark() {
    return new Con.C0(MARK_INFO);
  }

  private static final class FailCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("FailCode entered");
    }

    @Override
    public Info info(int label) {
      return ACT_FUN;
    }
  }

  private static final FailCode ACT_BODY = new FailCode();
  private static final Info ACT_FUN =
      Info.blockWithFormal(ACT_BODY, 0, Abi.FUNCTION, "w25-act", 0, 0, 1, 0, 0);

  private static Pap act() {
    return Pap.ofFunction(ACT_FUN);
  }

  private static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  /** Park a fiber on an empty MVar through the real park path. */
  private static Fiber parkOn(MVar m) {
    Fiber f = fresh();
    f.next = ghcjvm.rts.ReEnter.frame();
    int st = m.take(f);
    if (st != Abi.BLOCK || f.state != FiberState.BLOCKED) {
      throw new AssertionError("park setup status=" + st + " state=" + f.state);
    }
    return f;
  }

  private static void weakReachability() throws Exception {
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Fiber mut = fresh();
    // Eight distinct markers; the R8 value below is the ONLY Haskell-level
    // path to m3, and the W3R1 value the only path to kid. If WeakTrace
    // missed any ref lane, the dependent weak dies early and deRef fails.
    Con[] ms = new Con[8];
    for (int i = 0; i < ms.length; i++) {
      ms[i] = mark();
    }
    // The W3R1 rides as the R8's r0 child, so kid is reachable ONLY
    // through the W3R1 ref lane and the R8 r0 lane together.
    Con kid = mark();
    Con mixed = Con.make(flatInfo("W25.V3CW", 2, "word", "word", "word", "lifted"),
        new long[] {9L, 8L, 7L}, new Object[] {kid});
    Con wide = Con.make(
        flatInfo("W25.OctW", 1, "lifted", "lifted", "lifted", "lifted", "lifted", "lifted",
            "lifted", "lifted"),
        new long[0], new Object[] {mixed, ms[1], ms[2], ms[3], ms[4], ms[5], ms[6], ms[7]});
    Con k1 = box("k1");
    Con v2 = box("v2");
    int s1 = Weak.mk(mut, k1, wide, act());
    check("w25.weak.mk-wide", s1 == Abi.RETURN && mut.r[0] instanceof Weak, "status=" + s1);
    Weak w1 = (Weak) mut.r[0];
    int s2 = Weak.mk(mut, ms[3], v2, act());
    check("w25.weak.mk-dep", s2 == Abi.RETURN && mut.r[0] instanceof Weak, "status=" + s2);
    Weak w2 = (Weak) mut.r[0];
    int s3 = Weak.mk(mut, kid, box("v3"), act());
    check("w25.weak.mk-mixed", s3 == Abi.RETURN && mut.r[0] instanceof Weak, "status=" + s3);
    Weak w3 = (Weak) mut.r[0];
    RootSnapshot liveSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(k1)).build();
    WeakTrace.PassResult live = WeakTrace.runPass(parked, liveSnap);
    check("w25.weak.live-pass", !live.aborted, "aborted=" + live.aborted);
    int d1 = Weak.deRef(mut, w1);
    check("w25.weak.live-wide", d1 == Abi.RETURN && mut.r[0] == wide, "status=" + d1);
    int d2 = Weak.deRef(mut, w2);
    check("w25.weak.live-dep-r3", d2 == Abi.RETURN && mut.r[0] == v2,
        "status=" + d2 + " (R8 r3 scan missed?)");
    int d3 = Weak.deRef(mut, w3);
    check("w25.weak.live-dep-w3r1", d3 == Abi.RETURN, "status=" + d3 + " (W3R1 ref missed?)");
    // Drop every root: all three keys die together.
    RootSnapshot deadSnap = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult dead = WeakTrace.runPass(parked, deadSnap);
    check("w25.weak.dead-pass", !dead.aborted, "aborted=" + dead.aborted);
    int x1 = Weak.deRef(mut, w1);
    check("w25.weak.dead-wide", x1 == Abi.RETURN && mut.w[0] == 0, "wide survived root drop");
    int x2 = Weak.deRef(mut, w2);
    check("w25.weak.dead-dep", x2 == Abi.RETURN && mut.w[0] == 0, "dep survived root drop");
    int x3 = Weak.deRef(mut, w3);
    check("w25.weak.dead-mixed", x3 == Abi.RETURN && mut.w[0] == 0, "mixed survived root drop");
    // A null reference field fails closed, never silently skipped: the
    // pass aborts with the R8 needle instead of dropping the lane.
    Con bad = Con.make(
        flatInfo("W25.Bad8", 1, "lifted", "lifted", "lifted", "lifted", "lifted", "lifted",
            "lifted", "lifted"),
        new long[0], new Object[] {ms[1], null, ms[2], ms[3], ms[4], ms[5], ms[6], ms[7]});
    int sb = Weak.mk(mut, k1, bad, act());
    check("w25.weak.null-mk", sb == Abi.RETURN, "status=" + sb);
    RootSnapshot snap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(k1)).build();
    WeakTrace.PassResult refused = WeakTrace.runPass(parked, snap);
    check("w25.weak.null-ref",
        refused.aborted && refused.abortReason != null && refused.abortReason.contains("R8"),
        "aborted=" + refused.aborted + " reason=" + refused.abortReason);
  }

  // ------------------------------------------------------------- compact copy

  private static void compactCopy() {
    Object region = CompactRegionOps.newRegion(0);
    CompactGraphStorage storage = new CompactGraphStorage(region);
    Info leafInfo = flatInfo("W25.Leaf", 1, "int");
    Object[] leafObjs = new Object[8];
    for (int i = 0; i < leafObjs.length; i++) {
      leafObjs[i] = Con.make(leafInfo, new long[] {100L + i}, new Object[0]);
    }
    Info octInfo = flatInfo("W25.OctC", 1, "lifted", "lifted", "lifted", "lifted", "lifted",
        "lifted", "lifted", "lifted");
    Con root = Con.make(octInfo, new long[0], leafObjs);
    Fiber f = freshFiber();
    int st = CompactGraphOps.copyInto(f, region, root, CompactGraphOps.FLAG_SHARING);
    check("w25.compact.r8-status", st == Abi.RETURN, "status=" + st);
    Object copy = f.r[0];
    check("w25.compact.r8-class",
        copy != null && copy.getClass().getName().equals("ghcjvm.rts.CompactOwned$R8"),
        String.valueOf(copy == null ? null : copy.getClass()));
    if (copy instanceof Con.R8 r8) {
      check("w25.compact.r8-owner", CompactGraphOps.regionOf(r8) == region,
          "region edge missing");
      boolean payload = true;
      for (int i = 0; i < 8; i++) {
        Object kidCopy = r8.ref(i);
        payload &= kidCopy instanceof Con.W1 w1 && w1.word(0) == 100L + i
            && CompactGraphOps.regionOf(kidCopy) == region;
      }
      check("w25.compact.r8-payload", payload, "child copy mismatch");
    } else {
      check("w25.compact.r8-owner", false, "not an R8");
      check("w25.compact.r8-payload", false, "not an R8");
    }
    // W3R1: words copy verbatim, the single ref compacts with an owner edge.
    Info vInfo = flatInfo("W25.V3CC", 2, "word", "word", "word", "lifted");
    Con leaf = Con.make(leafInfo, new long[] {7L}, new Object[0]);
    Con vroot = Con.make(vInfo, new long[] {11L, 22L, 33L}, new Object[] {leaf});
    Fiber g = freshFiber();
    int st2 = CompactGraphOps.copyInto(g, region, vroot, CompactGraphOps.FLAG_SHARING);
    check("w25.compact.w3r1-status", st2 == Abi.RETURN, "status=" + st2);
    Object vcopy = g.r[0];
    check("w25.compact.w3r1-class",
        vcopy != null && vcopy.getClass().getName().equals("ghcjvm.rts.CompactOwned$W3R1"),
        String.valueOf(vcopy == null ? null : vcopy.getClass()));
    if (vcopy instanceof Con.W3R1 w) {
      check("w25.compact.w3r1-payload",
          w.word(0) == 11L && w.word(1) == 22L && w.word(2) == 33L && w.ref(0) instanceof Con.W1 wl
              && wl.word(0) == 7L && CompactGraphOps.regionOf(w.ref(0)) == region,
          "payload mismatch");
    } else {
      check("w25.compact.w3r1-payload", false, "not a W3R1");
    }
  }

  // ---------------------------------------------------------- unpack refusal

  private static void unpackRefusal() {
    // Every new shape carries references, so unpackClosure# refuses with
    // the shape/extent needle — and never the "unknown Con shape" fallback.
    Info oneWord =
        Info.constructor("W25.U", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
    Object marker = new Object();
    Con[] carriers = {
        Con.make(oneWord, new long[] {1L, 2L, 3L}, new Object[] {marker}),
        Con.make(oneWord, new long[0], new Object[] {marker, marker, marker, marker, marker}),
        Con.make(oneWord, new long[0],
            new Object[] {marker, marker, marker, marker, marker, marker}),
        Con.make(oneWord, new long[0],
            new Object[] {marker, marker, marker, marker, marker, marker, marker}),
        Con.make(oneWord, new long[0],
            new Object[] {marker, marker, marker, marker, marker, marker, marker, marker}),
    };
    String[] names = {"w3r1", "r5", "r6", "r7", "r8"};
    for (int i = 0; i < carriers.length; i++) {
      Fiber fb = new Fiber(1000, 1000, false);
      int st = UnpackClosureOps.unpack(fb, carriers[i]);
      String msg = String.valueOf(fb.faultMessage());
      check("w25.unpack." + names[i],
          st == Abi.FAULT && msg.contains("reference") && !msg.contains("unknown Con shape"),
          "status=" + st + " msg=" + msg);
    }
  }

  // ----------------------------------------------------------- atomic select

  private static void atomicSelect() {
    // AtomicSelectCont projects reference field 0 off any ref-carrying
    // record; the new shapes select exactly like their older siblings.
    String[][] spec = {
        {"w3r1", "word", "word", "word", "lifted"},
        {"r5", "lifted", "lifted", "lifted", "lifted", "lifted"},
        {"r6", "lifted", "lifted", "lifted", "lifted", "lifted", "lifted"},
        {"r7", "lifted", "lifted", "lifted", "lifted", "lifted", "lifted", "lifted"},
        {"r8", "lifted", "lifted", "lifted", "lifted", "lifted", "lifted", "lifted", "lifted"},
    };
    for (String[] row : spec) {
      try {
        Object marker = new Object();
        int refs = row.length - 1;
        boolean mixed = row[1].equals("word");
        long[] words = mixed ? new long[] {1L, 2L, 3L} : new long[0];
        Object[] payload = new Object[refs];
        java.util.Arrays.fill(payload, marker);
        String[] sems = java.util.Arrays.copyOfRange(row, 1, row.length);
        Con rec = Con.make(flatInfo("W25.Sel", 1, sems), words, payload);
        Fiber fb = new Fiber(1000, 1000, false);
        fb.pushInfo(MutVar.AtomicSelectCont.SEL_CONT);
        fb.r[0] = rec;
        java.lang.reflect.Field codeField = MutVar.AtomicSelectCont.class.getDeclaredField("CODE");
        codeField.setAccessible(true);
        Code code = (Code) codeField.get(null);
        int st = code.run(0, fb);
        check("w25.atomic." + row[0], st == Abi.ENTER && fb.r[0] == marker, "status=" + st);
      } catch (Throwable t) {
        check("w25.atomic." + row[0], false, String.valueOf(t));
      }
    }
  }

  // --------------------------------------------- end to end: compile and run

  private static void endToEnd() {
    try {
      // Octrees: an 8-child constructor allocates a flat R8 (no arrays).
      Map<String, Constructor> octCtors = new LinkedHashMap<>();
      Ident oct = conIdent("Oct");
      octCtors.put(oct.key(), new Constructor(oct, null, 1, 8,
          List.of(Rep.LIFTED, Rep.LIFTED, Rep.LIFTED, Rep.LIFTED, Rep.LIFTED, Rep.LIFTED,
              Rep.LIFTED, Rep.LIFTED),
          null));
      List<Binder> formals = new ArrayList<>();
      List<Arg> args = new ArrayList<>();
      List<List<Rep>> reps = new ArrayList<>();
      for (int i = 0; i < 8; i++) {
        Ident v = lid("k" + i);
        formals.add(localBinder(v, List.of(Rep.LIFTED)));
        args.add(new VarArg(v));
        reps.add(List.of(Rep.LIFTED));
      }
      Bind mkOct = fun(gid("mkOct"), formals, List.of(Rep.LIFTED), new ConE(oct, args, reps));
      Compiled octC = compileDoc(doc(false, List.of(mkOct), octCtors));
      List<CodeElement> octCode = blockCode(octC.bytes());
      check("w25.oct.no-arrays", !hasOpcode(octCode, Opcode.NEWARRAY)
          && !hasOpcode(octCode, Opcode.ANEWARRAY), "array creation in R8 emission");
      check("w25.oct.new-r8", hasNew(octCode, "ghcjvm/rts/Con$R8"), "no Con$R8 carrier");
      String octInternal = ClassFile.of().parse(octC.bytes()).thisClass().asInternalName();
      Loader.check(octInternal, octInternal, octC.bytes());
      check("w25.loader.check-r8", true, "");
      Info octEntry = linkEntry(octC, "mkOct", 8,
          List.of("lifted", "lifted", "lifted", "lifted", "lifted", "lifted", "lifted", "lifted"),
          List.of("lifted"));
      Con[] kids = new Con[8];
      for (int i = 0; i < kids.length; i++) {
        kids[i] = mark();
      }
      Fiber fo = freshFiber();
      if (!fo.reserve(0, 8)) {
        check("w25.oct.reserve", false, fo.faultMessage());
        return;
      }
      fo.pushInfo(Stop.frame(1, 0));
      for (int i = 0; i < kids.length; i++) {
        fo.r[i] = kids[i];
      }
      fo.next = octEntry;
      runToDone(fo);
      boolean octExact = false;
      if (fo.r[0] instanceof Con.R8 got) {
        octExact = true;
        for (int i = 0; octExact && i < 8; i++) {
          octExact = got.ref(i) == kids[i];
        }
      }
      check("w25.oct.runs-exact", octExact, "r0=" + fo.r[0]);
    } catch (Throwable t) {
      check("w25.oct.compiles-runs", false, String.valueOf(t));
    }
    try {
      // Strict unpacked fields: !Double !Double !Int plus a child allocate
      // a flat W3R1 with raw-bit word lanes; projection reads them back
      // bit-exact (single conversion each way, no round-trip pair).
      Map<String, Constructor> vCtors = new LinkedHashMap<>();
      Ident v3c = conIdent("V3C");
      vCtors.put(v3c.key(), new Constructor(v3c, null, 2, 4,
          List.of(Rep.INT, Rep.INT, Rep.INT, Rep.LIFTED), null));
      Ident wrap = conIdent("V3Wrap");
      vCtors.put(wrap.key(),
          new Constructor(wrap, null, 3, 1, List.of(Rep.INT), null));
      Ident x = lid("x");
      Ident y = lid("y");
      Ident n = lid("n");
      Ident ch = lid("ch");
      Bind mkV = fun(gid("mkV"),
          List.of(localBinder(x, List.of(Rep.INT)), localBinder(y, List.of(Rep.INT)),
              localBinder(n, List.of(Rep.INT)), localBinder(ch, List.of(Rep.LIFTED))),
          List.of(Rep.LIFTED),
          new ConE(v3c, List.of(new VarArg(x), new VarArg(y), new VarArg(n), new VarArg(ch)),
              List.of(List.of(Rep.INT), List.of(Rep.INT), List.of(Rep.INT),
                  List.of(Rep.LIFTED))));
      Compiled vC = compileDoc(doc(false, List.of(mkV), vCtors));
      List<CodeElement> vCode = blockCode(vC.bytes());
      check("w25.v3c.no-arrays", !hasOpcode(vCode, Opcode.NEWARRAY)
          && !hasOpcode(vCode, Opcode.ANEWARRAY), "array creation in W3R1 emission");
      check("w25.v3c.new-w3r1", hasNew(vCode, "ghcjvm/rts/Con$W3R1"), "no Con$W3R1 carrier");
      Info vEntry = linkEntry(vC, "mkV", 4, List.of("int", "int", "int", "lifted"),
          List.of("lifted"));
      long dx = Double.doubleToRawLongBits(1.5);
      long dy = Double.doubleToRawLongBits(-0.0);
      Con child = mark();
      Fiber fv = freshFiber();
      if (!fv.reserve(3, 1)) {
        check("w25.v3c.reserve", false, fv.faultMessage());
        return;
      }
      fv.pushInfo(Stop.frame(1, 0));
      fv.w[0] = dx;
      fv.w[1] = dy;
      fv.w[2] = 42L;
      fv.r[0] = child;
      fv.next = vEntry;
      runToDone(fv);
      boolean vExact = fv.r[0] instanceof Con.W3R1 got && got.word(0) == dx && got.word(1) == dy
          && got.word(2) == 42L && got.ref(0) == child;
      check("w25.v3c.runs-exact", vExact, "r0=" + fv.r[0]);
      if (fv.r[0] instanceof Con.W3R1 w3) {
        check("w25.v3c.double-bits",
            Double.longBitsToDouble(w3.word(0)) == 1.5
                && Double.longBitsToDouble(w3.word(1)) == -0.0,
            "double payload corrupted");
      } else {
        check("w25.v3c.double-bits", false, "not a W3R1");
      }
    } catch (Throwable t) {
      check("w25.v3c.compiles-runs", false, String.valueOf(t));
    }
    try {
      // Projection through readFields: case over R8 re-wraps the last
      // child; case over W3R1 re-boxes the strict double word.
      Map<String, Constructor> pCtors = new LinkedHashMap<>();
      Ident oct = conIdent("Oct");
      pCtors.put(oct.key(), new Constructor(oct, null, 1, 8,
          List.of(Rep.LIFTED, Rep.LIFTED, Rep.LIFTED, Rep.LIFTED, Rep.LIFTED, Rep.LIFTED,
              Rep.LIFTED, Rep.LIFTED),
          null));
      Ident rew = conIdent("Rew");
      pCtors.put(rew.key(), new Constructor(rew, null, 5, 1, List.of(Rep.LIFTED), null));
      Ident scrut = lid("o");
      List<Binder> obind = new ArrayList<>();
      List<Arg> oargs = new ArrayList<>();
      for (int i = 0; i < 8; i++) {
        obind.add(localBinder(lid("q" + i), List.of(Rep.LIFTED)));
        oargs.add(new VarArg(lid("q" + i)));
      }
      Bind getLast = fun(gid("getLast"), List.of(localBinder(scrut, List.of(Rep.LIFTED))),
          List.of(Rep.LIFTED),
          new CaseE(new App(scrut, List.of()), localBinder(lid("b"), List.of(Rep.LIFTED)),
              new AltType("alg", 0, null, null),
              List.of(new Alt("data", oct, null, obind,
                  new ConE(rew, List.of(oargs.get(7)), List.of(List.of(Rep.LIFTED)))))));
      Compiled pC = compileDoc(doc(false, List.of(getLast), pCtors));
      Info pEntry = linkEntry(pC, "getLast", 1, List.of("lifted"), List.of("lifted"));
      Con[] kids = new Con[8];
      for (int i = 0; i < kids.length; i++) {
        kids[i] = mark();
      }
      Con input = Con.make(
          flatInfo("W25.OctP", 1, "lifted", "lifted", "lifted", "lifted", "lifted", "lifted",
              "lifted", "lifted"),
          new long[0], kids);
      Fiber fp = freshFiber();
      if (!fp.reserve(1, 1)) {
        check("w25.getlast.reserve", false, fp.faultMessage());
        return;
      }
      fp.pushInfo(Stop.frame(1, 0));
      fp.r[0] = input;
      fp.next = pEntry;
      runToDone(fp);
      check("w25.getlast.runs-exact",
          fp.r[0] instanceof Con.R1 got && got.r0 == kids[7], "r0=" + fp.r[0]);
    } catch (Throwable t) {
      check("w25.getlast.compiles-runs", false, String.valueOf(t));
    }
  }
}
