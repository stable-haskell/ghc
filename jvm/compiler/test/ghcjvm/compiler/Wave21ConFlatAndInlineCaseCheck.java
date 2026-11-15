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
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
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
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.RtsSwitchPoints;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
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
 * Wave 21 slice 1 check (TODO lines 122 &amp; 126-128): the flat-shape
 * cliff close ({@code W1R3}/{@code W1R4}/{@code W3}/{@code W4}), the
 * trusted {@code ConN} factory, escape-aware {@code I#}/{@code C#}
 * box routing, the depth-1 budgeted resume inline, and the 2-arm
 * direct tag compare.
 *
 * <p>What is proven here, and how:
 *
 * <ul>
 *   <li>Shape matrix: {@code Con.shape} maps {@code (1,3)->W1R3},
 *   {@code (1,4)->W1R4}, {@code (3,0)->W3}, {@code (4,0)->W4} (and keeps
 *   every older mapping plus the remaining {@code N} fallbacks); {@code
 *   Codegen.shapeClass} names the matching {@code Con$} carriers; the
 *   four carriers are {@code sealed} with exactly one permitted owned
 *   carrier each and carry no inline tag (tag reads through {@code
 *   Info}, like every sibling flat shape on this branch).</li>
 *   <li>Flat allocation: {@code Con.make} on the four shapes returns the
 *   exact flat class (one heap object, zero {@code long[]}/{@code
 *   Object[]}) with exact payloads, loader allowlist entries admit the
 *   generated references, and a compiled {@code Bin}-shaped allocation
 *   emits no array creation while a compiled {@code Shape.N} allocation
 *   creates each lane array once and takes ownership through {@code
 *   Con.ofTrustedArrays} (never the cloning {@code <init>}).</li>
 *   <li>Escape routing: a dynamic {@code I#}/{@code C#} returned across
 *   blocks compiles to {@code Con.boxIntW1}/{@code boxCharW1} (cached
 *   identity at runtime), while a local non-escaping binding keeps the
 *   direct {@code new Con.W1} (Wave 16 scalar-replacement shape).</li>
 *   <li>Resume inline + 2-arm dispatch: a budgeted depth-1 nested case
 *   inlines inside an {@code ENTER} resume, a 2-arm {@code alg} switch
 *   lowers to a single {@code int} tag compare (no {@code lcmp}/{@code
 *   i2l} chain), and both produce byte-exact outputs under fuel-1
 *   suspension and masked async {@code throwTo}.</li>
 * </ul>
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.compiler.Wave21ConFlatAndInlineCaseCheck}.
 */
public final class Wave21ConFlatAndInlineCaseCheck {
  private Wave21ConFlatAndInlineCaseCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    shapeMatrix();
    flatSemantics();
    trustedArrays();
    loaderAllowlist();
    ownedCarriers();
    escapeRoutingBytecode();
    escapeRoutingRuntime();
    nLegSingleAllocation();
    twoArmTagCompare();
    depth1ResumeInline();
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    int n = run();
    System.out.println("wave21-conflat-inlinecase-cases " + n);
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

  /** Canonical boxed-constructor identity for the W12-5 I#/C# seam. */
  private static Ident boxConIdent(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "GHC.Internal.Types");
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "ghc-internal");
    return new Ident(ghcjvm.rts.Json.render(m), "constructor", "ghc-internal",
        "GHC.Internal.Types", "d", name, null, -1);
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
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return yields;
  }

  private static Fiber freshFiber() {
    Scheduler sched = new Scheduler(1);
    return sched.newFiber(0);
  }

  /**
   * Code of the generated body methods ({@code b&lt;N&gt;} plus
   * {@code $direct}/{$pure} twins). Module boilerplate ({@code
   * &lt;init&gt;}, {@code info}, shard helpers) carries the shared
   * empty-lane arrays and block tables, so per-allocation shape
   * assertions must scope here instead of the whole module.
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

  private static boolean hasInvoke(List<CodeElement> code, Opcode op, String owner,
      String name) {
    for (CodeElement el : code) {
      if (el instanceof InvokeInstruction ii && ii.opcode() == op
          && ii.owner().asInternalName().equals(owner)
          && ii.name().stringValue().equals(name)) {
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

  private static boolean hasOpcode(List<CodeElement> code, Opcode op) {
    for (CodeElement el : code) {
      if (el instanceof Instruction i && i.opcode() == op) {
        return true;
      }
    }
    return false;
  }

  private static long countOpcode(List<CodeElement> code, Opcode op) {
    long n = 0;
    for (CodeElement el : code) {
      if (el instanceof Instruction i && i.opcode() == op) {
        n++;
      }
    }
    return n;
  }

  // ---------------------------------------------------------- shape matrix

  private static void shapeMatrix() {
    check("w21.shape.w1r3", Con.shape(1, 3) == Con.Shape.W1R3, String.valueOf(Con.shape(1, 3)));
    check("w21.shape.w1r4", Con.shape(1, 4) == Con.Shape.W1R4, String.valueOf(Con.shape(1, 4)));
    check("w21.shape.w3", Con.shape(3, 0) == Con.Shape.W3, String.valueOf(Con.shape(3, 0)));
    check("w21.shape.w4", Con.shape(4, 0) == Con.Shape.W4, String.valueOf(Con.shape(4, 0)));
    // Older mappings are untouched.
    check("w21.shape.c0", Con.shape(0, 0) == Con.Shape.C0, String.valueOf(Con.shape(0, 0)));
    check("w21.shape.w1", Con.shape(1, 0) == Con.Shape.W1, String.valueOf(Con.shape(1, 0)));
    check("w21.shape.w2", Con.shape(2, 0) == Con.Shape.W2, String.valueOf(Con.shape(2, 0)));
    check("w21.shape.r4", Con.shape(0, 4) == Con.Shape.R4, String.valueOf(Con.shape(0, 4)));
    check("w21.shape.w1r2", Con.shape(1, 2) == Con.Shape.W1R2, String.valueOf(Con.shape(1, 2)));
    check("w21.shape.w2r3", Con.shape(2, 3) == Con.Shape.W2R3, String.valueOf(Con.shape(2, 3)));
    // Beyond the extended flat tier, ConN still covers the rest. W25 closes
    // two more cliffs: (3,1)->W3R1 and (0,5..8)->R5..R8 (see
    // Wave25UnboxStrictAndWideConCheck for the full W25 matrix).
    check("w21.shape.r5", Con.shape(0, 5) == Con.Shape.R5, String.valueOf(Con.shape(0, 5)));
    check("w21.shape.w5", Con.shape(5, 0) == Con.Shape.N, String.valueOf(Con.shape(5, 0)));
    check("w21.shape.w3r1", Con.shape(3, 1) == Con.Shape.W3R1, String.valueOf(Con.shape(3, 1)));
    check("w21.shape.w2r4", Con.shape(2, 4) == Con.Shape.N, String.valueOf(Con.shape(2, 4)));
    check("w21.shape.w1r5", Con.shape(1, 5) == Con.Shape.N, String.valueOf(Con.shape(1, 5)));
    check("w21.shapeclass.w1r3",
        Codegen.shapeClass(Con.Shape.W1R3).equals(ClassDesc.of("ghcjvm.rts.Con$W1R3")),
        String.valueOf(Codegen.shapeClass(Con.Shape.W1R3)));
    check("w21.shapeclass.w1r4",
        Codegen.shapeClass(Con.Shape.W1R4).equals(ClassDesc.of("ghcjvm.rts.Con$W1R4")),
        String.valueOf(Codegen.shapeClass(Con.Shape.W1R4)));
    check("w21.shapeclass.w3",
        Codegen.shapeClass(Con.Shape.W3).equals(ClassDesc.of("ghcjvm.rts.Con$W3")),
        String.valueOf(Codegen.shapeClass(Con.Shape.W3)));
    check("w21.shapeclass.w4",
        Codegen.shapeClass(Con.Shape.W4).equals(ClassDesc.of("ghcjvm.rts.Con$W4")),
        String.valueOf(Codegen.shapeClass(Con.Shape.W4)));
    // Sealed with exactly one permitted owned carrier; no inline tag field
    // on this branch (the tag always reads through Info).
    for (String shape : new String[] {"W1R3", "W1R4", "W3", "W4"}) {
      try {
        Class<?> cls = Class.forName("ghcjvm.rts.Con$" + shape);
        Class<?>[] permitted = cls.getPermittedSubclasses();
        boolean singleOwned = cls.isSealed() && permitted != null && permitted.length == 1
            && permitted[0].getSimpleName().equals(shape + "Owned");
        check("w21.sealed." + shape, singleOwned,
            "permitted=" + java.util.Arrays.toString(permitted));
        boolean noTagField = true;
        for (java.lang.reflect.Field f : cls.getDeclaredFields()) {
          if (f.getName().equals("tag")) {
            noTagField = false;
          }
        }
        check("w21.no-inline-tag." + shape, noTagField, "inline tag present");
      } catch (Throwable t) {
        check("w21.sealed." + shape, false, String.valueOf(t));
      }
    }
  }

  // ------------------------------------------------------- flat semantics

  private static Info flatInfo(String name, int tag, String... sems) {
    byte[] lanes = new byte[sems.length];
    for (int i = 0; i < sems.length; i++) {
      lanes[i] = switch (sems[i]) {
        case "lifted" -> Abi.REP_REF;
        case "int" -> Abi.REP_INT;
        case "word" -> Abi.REP_WORD;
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

  private static void flatSemantics() {
    Object a = new Object();
    Object b = new Object();
    Object c = new Object();
    Object d = new Object();
    // W1R3: Set Bin shape, one heap object of the exact flat class.
    Con w1r3 = Con.make(flatInfo("W21.Bin", 1, "int", "lifted", "lifted", "lifted"),
        new long[] {3L}, new Object[] {a, b, c});
    check("w21.w1r3.class", w1r3.getClass() == Con.W1R3.class,
        String.valueOf(w1r3.getClass()));
    check("w21.w1r3.counts", w1r3.wordCount() == 1 && w1r3.refCount() == 3 && w1r3.tag() == 1,
        w1r3.wordCount() + "/" + w1r3.refCount() + " tag=" + w1r3.tag());
    check("w21.w1r3.payload", w1r3.word(0) == 3L && w1r3.ref(0) == a && w1r3.ref(1) == b
        && w1r3.ref(2) == c, "payload mismatch");
    check("w21.w1r3.factory",
        Con.ofWord1Ref3(1, 3L, a, b, c) instanceof Con.W1R3, "ofWord1Ref3");
    expectOob("w21.w1r3.word-oob", () -> w1r3.word(1));
    expectOob("w21.w1r3.ref-oob", () -> w1r3.ref(3));
    // W1R4: boxed-key Map Bin shape.
    Con w1r4 = Con.make(flatInfo("W21.MapBin", 2, "int", "lifted", "lifted", "lifted", "lifted"),
        new long[] {5L}, new Object[] {a, b, c, d});
    check("w21.w1r4.class", w1r4.getClass() == Con.W1R4.class,
        String.valueOf(w1r4.getClass()));
    check("w21.w1r4.counts", w1r4.wordCount() == 1 && w1r4.refCount() == 4 && w1r4.tag() == 2,
        w1r4.wordCount() + "/" + w1r4.refCount());
    check("w21.w1r4.payload", w1r4.word(0) == 5L && w1r4.ref(3) == d, "payload mismatch");
    check("w21.w1r4.factory",
        Con.ofWord1Ref4(2, 5L, a, b, c, d) instanceof Con.W1R4, "ofWord1Ref4");
    expectOob("w21.w1r4.word-oob", () -> w1r4.word(-1));
    expectOob("w21.w1r4.ref-oob", () -> w1r4.ref(4));
    // W3: unpacked 3D Double vector.
    Con w3 = Con.make(flatInfo("W21.V3", 3, "word", "word", "word"),
        new long[] {1L, 2L, 3L}, new Object[0]);
    check("w21.w3.class", w3.getClass() == Con.W3.class, String.valueOf(w3.getClass()));
    check("w21.w3.counts", w3.wordCount() == 3 && w3.refCount() == 0, "counts");
    check("w21.w3.payload", w3.word(0) == 1L && w3.word(1) == 2L && w3.word(2) == 3L,
        "payload mismatch");
    check("w21.w3.factory", Con.ofWord3(3, 1L, 2L, 3L) instanceof Con.W3, "ofWord3");
    expectOob("w21.w3.ref-oob", () -> w3.ref(0));
    expectOob("w21.w3.word-oob", () -> w3.word(3));
    // W4.
    Con w4 = Con.make(flatInfo("W21.V4", 4, "word", "word", "word", "word"),
        new long[] {1L, 2L, 3L, 4L}, new Object[0]);
    check("w21.w4.class", w4.getClass() == Con.W4.class, String.valueOf(w4.getClass()));
    check("w21.w4.counts", w4.wordCount() == 4 && w4.refCount() == 0, "counts");
    check("w21.w4.payload", w4.word(3) == 4L, "payload mismatch");
    check("w21.w4.factory", Con.ofWord4(4, 1L, 2L, 3L, 4L) instanceof Con.W4, "ofWord4");
    expectOob("w21.w4.ref-oob", () -> w4.ref(0));
  }

  // ----------------------------------------------- trusted ConN factory

  private static void trustedArrays() {
    Info info = flatInfo("W21.N", 9, "word", "word", "word", "lifted");
    long[] words = new long[] {1L, 2L, 3L};
    Object ref = new Object();
    Object[] refs = new Object[] {ref};
    // The trusted factory takes direct ownership: the exact arrays install.
    Con trusted = Con.ofTrustedArrays(info, words, refs);
    check("w21.trusted.class", trusted.getClass() == Con.ConN.class,
        String.valueOf(trusted.getClass()));
    boolean aliases = false;
    if (trusted instanceof Con.ConN n) {
      aliases = n.w(0) == 1L && n.w(2) == 3L && n.r(0) == ref;
    }
    check("w21.trusted.payload", aliases, "payload mismatch");
    words[0] = -1L;
    check("w21.trusted.no-clone", trusted.word(0) == -1L,
        "trusted factory cloned: word(0)=" + trusted.word(0));
    // The public constructor keeps its defensive clones for external/test callers.
    long[] words2 = new long[] {7L, 8L, 9L};
    Object[] refs2 = new Object[] {ref};
    Con defensive = new Con.ConN(info, words2, refs2);
    words2[0] = -2L;
    check("w21.defensive.clone", defensive.word(0) == 7L,
        "public ConN lost its clone: word(0)=" + defensive.word(0));
  }

  // ------------------------------------------------------ loader allowlist

  private static void loaderAllowlist() {
    for (String shape : new String[] {"W1R3", "W1R4", "W3", "W4", "ConN"}) {
      check("w21.allowlist.Con$" + shape,
          Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/Con$" + shape), "missing entry");
    }
    // The production Linker runs the full Loader verification upfront, so a
    // successful link of Bin-shaped generated code proves the new carrier
    // references pass the allowlist; one direct Loader.check pins it too.
    try {
      Map<String, Constructor> ctors = new LinkedHashMap<>();
      Ident bin = conIdent("Bin");
      ctors.put(bin.key(),
          new Constructor(bin, null, 1, 4,
              List.of(Rep.INT, Rep.LIFTED, Rep.LIFTED, Rep.LIFTED), null));
      Ident sz = lid("sz");
      Ident l = lid("l");
      Ident mm = lid("mm");
      Ident r = lid("r");
      Bind mkBin = fun(gid("mkBin"),
          List.of(localBinder(sz, List.of(Rep.INT)), localBinder(l, List.of(Rep.LIFTED)),
              localBinder(mm, List.of(Rep.LIFTED)), localBinder(r, List.of(Rep.LIFTED))),
          List.of(Rep.LIFTED),
          new ConE(bin, List.of(new VarArg(sz), new VarArg(l), new VarArg(mm), new VarArg(r)),
              List.of(List.of(Rep.INT), List.of(Rep.LIFTED), List.of(Rep.LIFTED),
                  List.of(Rep.LIFTED))));
      Compiled c = compileDoc(doc(false, List.of(mkBin), ctors));
      List<CodeElement> code = blockCode(c.bytes());
      check("w21.bin.no-arrays", !hasOpcode(code, Opcode.NEWARRAY)
          && !hasOpcode(code, Opcode.ANEWARRAY), "array creation in W1R3 emission");
      check("w21.bin.new-w1r3", hasNew(code, "ghcjvm/rts/Con$W1R3"), "no Con$W1R3 carrier");
      check("w21.bin.no-conn-init",
          !hasInvoke(code, Opcode.INVOKESPECIAL, "ghcjvm/rts/Con$ConN", "<init>"),
          "ConN init in flat emission");
      String internalName = ClassFile.of().parse(c.bytes()).thisClass().asInternalName();
      Loader.check(internalName, internalName, c.bytes());
      check("w21.loader.check-w1r3", true, "");
      Info leafInfo = Info.constructor("M:Leaf", 0, new byte[0]);
      Info entry = linkEntry(c, "mkBin", 4, List.of("int", "lifted", "lifted", "lifted"),
          List.of("lifted"));
      Con leaf = Con.make(leafInfo, new long[0], new Object[0]);
      Fiber f = freshFiber();
      if (!f.reserve(1, 3)) {
        check("w21.bin.reserve", false, f.faultMessage());
        return;
      }
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = 7L;
      f.r[0] = leaf;
      f.r[1] = leaf;
      f.r[2] = leaf;
      f.next = entry;
      int yields = runToDone(f);
      boolean exact = f.r[0] instanceof Con.W1R3 got
          && got.word(0) == 7L && got.ref(0) == leaf && got.ref(2) == leaf;
      check("w21.bin.runs-exact", exact, "r0=" + f.r[0] + " yields=" + yields);
    } catch (Throwable t) {
      check("w21.bin.compiles-runs", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------ owned carriers

  private static void ownedCarriers() {
    Object region = new Object();
    try {
      java.lang.reflect.Method makeOwned = Con.class.getDeclaredMethod("makeOwned", Info.class,
          long[].class, Object[].class, Object.class);
      makeOwned.setAccessible(true);
      // W1R3 owned copy: distinct carrier, same payload, region edge.
      Info binInfo = flatInfo("W21.OwnBin", 1, "int", "lifted", "lifted", "lifted");
      Object a = new Object();
      Con ownedBin = (Con) makeOwned.invoke(null, binInfo, new long[] {11L},
          new Object[] {a, a, a}, region);
      check("w21.owned.w1r3-class",
          ownedBin.getClass().getName().equals("ghcjvm.rts.Con$W1R3Owned"),
          String.valueOf(ownedBin.getClass()));
      check("w21.owned.w1r3-shape",
          ownedBin instanceof Con.W1R3 && ownedBin.word(0) == 11L && ownedBin.ref(2) == a
              && ownedBin.wordCount() == 1 && ownedBin.refCount() == 3,
          "payload/shape mismatch");
      check("w21.owned.w1r3-owner", ownedBin.compactOwner() == region, "owner edge missing");
      // W3 owned copy.
      Info vInfo = flatInfo("W21.OwnV3", 3, "word", "word", "word");
      Con ownedV = (Con) makeOwned.invoke(null, vInfo, new long[] {1L, 2L, 3L},
          new Object[0], region);
      check("w21.owned.w3-class",
          ownedV.getClass().getName().equals("ghcjvm.rts.Con$W3Owned")
              && ownedV.compactOwner() == region && ownedV.word(2) == 3L,
          String.valueOf(ownedV.getClass()));
      // Shared boxes stay pristine: an in-range I# still aliases the cache
      // and never gains an owner edge through the owned path.
      Info intInfo = Info.constructor("GHC.Internal.Types.I#", 1, new byte[] {Abi.REP_WORD},
          new String[] {"word"});
      Con cached = Con.boxInt(intInfo, 42L);
      check("w21.owned.cache-pristine", cached.compactOwner() == null
          && !cached.isGuestStatic(), "shared box gained an edge");
    } catch (Throwable t) {
      check("w21.owned.carriers", false, String.valueOf(t));
    }
    // Ordinary (non-region) allocations never trip the compact switchpoint.
    check("w21.sp-no-compact", RtsSwitchPoints.isNoCompactRegions(), "compact tripped?!");
  }

  // ------------------------------------------------- escape-aware boxing

  private static Ident intHashId() {
    return boxConIdent("I#");
  }

  private static Ident charHashId() {
    return boxConIdent("C#");
  }

  private static Map<String, Constructor> intHashCtors() {
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    Ident iHash = intHashId();
    ctors.put(iHash.key(), new Constructor(iHash, null, 1, 1, List.of(Rep.INT), null));
    return ctors;
  }

  private static Map<String, Constructor> charHashCtors() {
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    Ident cHash = charHashId();
    ctors.put(cHash.key(), new Constructor(cHash, null, 1, 1, List.of(Rep.WORD), null));
    return ctors;
  }

  /** Escape doc: a dynamic I# box returned across blocks (Tail). */
  private static Doc intEscapeDoc() {
    Ident w = lid("w");
    return doc(false,
        List.of(fun(gid("boxIntEscape"), List.of(localBinder(w, List.of(Rep.INT))),
            List.of(Rep.LIFTED),
            new ConE(intHashId(), List.of(new VarArg(w)), List.of(List.of(Rep.INT))))),
        intHashCtors());
  }

  /** Escape doc: a dynamic C# box returned across blocks (Tail). */
  private static Doc charEscapeDoc() {
    Ident w = lid("cw");
    return doc(false,
        List.of(fun(gid("boxCharEscape"), List.of(localBinder(w, List.of(Rep.WORD))),
            List.of(Rep.LIFTED),
            new ConE(charHashId(), List.of(new VarArg(w)), List.of(List.of(Rep.WORD))))),
        charHashCtors());
  }

  /**
   * Local doc: a dynamic I# box consumed by in-method dispatch (stays
   * local, keeps the direct W1). The outer case matches with a
   * default-with-binder arm, which the W17-2 known-constructor fold
   * refuses (the binder names the scrutinee, so the constructor cannot
   * dissolve); the box therefore materializes once through the
   * non-escaping conApp leg while every use stays in-method. A plain
   * single-use let-bound box would never reach allocation at all (folded
   * away), so this is the shape that pins the materialized-but-local
   * leg.
   */
  private static Doc intLocalDoc() {
    Ident w = lid("w");
    Ident x = lid("x");
    Ident b = lid("b");
    Ident w2 = lid("w2");
    Ident ihash = intHashId();
    CaseE inner = new CaseE(new App(x, List.of()), localBinder(b, List.of(Rep.LIFTED)),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", ihash, null, List.of(localBinder(w2, List.of(Rep.INT))),
            new OpE(primop("+#"),
                List.of(new VarArg(w2), new LitArg(intLit("1"))), List.of(Rep.INT), null))));
    CaseE outer = new CaseE(new ConE(ihash, List.of(new VarArg(w)), List.of(List.of(Rep.INT))),
        localBinder(x, List.of(Rep.LIFTED)), new AltType("alg", 0, null, null),
        List.of(new Alt("default", null, null, List.of(localBinder(x, List.of(Rep.LIFTED))),
            inner)));
    return doc(false,
        List.of(fun(gid("boxIntLocal"), List.of(localBinder(w, List.of(Rep.INT))),
            List.of(Rep.INT), outer)),
        intHashCtors());
  }

  private static void escapeRoutingBytecode() {
    try {
      List<CodeElement> escapeInt = blockCode(compileDoc(intEscapeDoc()).bytes());
      check("w21.escape.int-seam",
          hasInvoke(escapeInt, Opcode.INVOKESTATIC, "ghcjvm/rts/Con", "boxIntW1"),
          "no boxIntW1 seam for escaping dynamic I#");
      check("w21.escape.int-no-fresh",
          !hasNew(escapeInt, "ghcjvm/rts/Con$W1"), "fresh W1 for escaping I#");
      List<CodeElement> escapeChar = blockCode(compileDoc(charEscapeDoc()).bytes());
      check("w21.escape.char-seam",
          hasInvoke(escapeChar, Opcode.INVOKESTATIC, "ghcjvm/rts/Con", "boxCharW1"),
          "no boxCharW1 seam for escaping dynamic C#");
      check("w21.escape.char-no-fresh",
          !hasNew(escapeChar, "ghcjvm/rts/Con$W1"), "fresh W1 for escaping C#");
      Compiled localC = compileDoc(intLocalDoc());
      List<CodeElement> localInt = blockCode(localC.bytes());
      check("w21.local.int-fresh",
          hasNew(localInt, "ghcjvm/rts/Con$W1"), "no direct W1 for local I#");
      check("w21.local.int-no-seam",
          !hasInvoke(localInt, Opcode.INVOKESTATIC, "ghcjvm/rts/Con", "boxIntW1"),
          "seam for local I# kills scalar replacement");
      Info localEntry = linkEntry(localC, "boxIntLocal", 1, List.of("int"), List.of("int"));
      Fiber lf = freshFiber();
      if (!lf.reserve(1, 0)) {
        check("w21.local.reserve", false, lf.faultMessage());
        return;
      }
      lf.pushInfo(Stop.frame(1, 0));
      lf.w[0] = 21L;
      lf.next = localEntry;
      runToDone(lf);
      check("w21.local.runs-exact", lf.w[0] == 22L, "w0=" + lf.w[0]);
    } catch (Throwable t) {
      check("w21.escape.compiles", false, String.valueOf(t));
    }
  }

  private static void escapeRoutingRuntime() {
    Info intInfo = Info.constructor("GHC.Internal.Types.I#", 1, new byte[] {Abi.REP_WORD},
        new String[] {"word"});
    Info charInfo = Info.constructor("GHC.Internal.Types.C#", 1, new byte[] {Abi.REP_WORD},
        new String[] {"word"});
    // Escaping dynamic payloads share the per-descriptor cache.
    Con i1 = Con.boxIntW1(intInfo, 42L);
    Con i2 = Con.boxIntW1(intInfo, 42L);
    check("w21.escape.int-cached", i1 == i2, "dynamic I# 42 not shared");
    Con c1 = Con.boxCharW1(charInfo, 97L);
    Con c2 = Con.boxCharW1(charInfo, 97L);
    check("w21.escape.char-cached", c1 == c2, "dynamic C# 'a' not shared");
    check("w21.escape.int-payload", i1.word(0) == 42L, "payload=" + i1.word(0));
    check("w21.escape.char-payload", c1.word(0) == 97L, "payload=" + c1.word(0));
    // The local leg still mints a fresh carrier every time.
    Con f1 = new Con.W1(intInfo, 42L);
    Con f2 = new Con.W1(intInfo, 42L);
    check("w21.local.int-fresh-rt", f1 != f2 && f1.word(0) == 42L, "fresh W1 aliased?!");
    // Shared boxes stay pristine under the compact seam.
    check("w21.escape.cache-pristine", i1.compactOwner() == null && c1.compactOwner() == null,
        "cached box gained an owner");
  }

  // ------------------------------------------- Shape.N single allocation

  private static void nLegSingleAllocation() {
    try {
      // W25: (3,1) is the flat W3R1 shape now, so the N leg uses a (3,2)
      // constructor (still general-shape ConN through ofTrustedArrays).
      Map<String, Constructor> ctors = new LinkedHashMap<>();
      Ident big = conIdent("Big");
      ctors.put(big.key(), new Constructor(big, null, 5, 5,
          List.of(Rep.INT, Rep.INT, Rep.INT, Rep.LIFTED, Rep.LIFTED), null));
      Ident w1 = lid("w1");
      Ident w2 = lid("w2");
      Ident w3 = lid("w3");
      Ident r = lid("r");
      Ident r2 = lid("r2");
      Bind mkBig = fun(gid("mkBig"),
          List.of(localBinder(w1, List.of(Rep.INT)), localBinder(w2, List.of(Rep.INT)),
              localBinder(w3, List.of(Rep.INT)), localBinder(r, List.of(Rep.LIFTED)),
              localBinder(r2, List.of(Rep.LIFTED))),
          List.of(Rep.LIFTED),
          new ConE(big,
              List.of(new VarArg(w1), new VarArg(w2), new VarArg(w3), new VarArg(r),
                  new VarArg(r2)),
              List.of(List.of(Rep.INT), List.of(Rep.INT), List.of(Rep.INT),
                  List.of(Rep.LIFTED), List.of(Rep.LIFTED))));
      Compiled c = compileDoc(doc(false, List.of(mkBig), ctors));
      List<CodeElement> code = blockCode(c.bytes());
      check("w21.conn.one-newarray", countOpcode(code, Opcode.NEWARRAY) == 1,
          "newarray=" + countOpcode(code, Opcode.NEWARRAY));
      check("w21.conn.one-anewarray", countOpcode(code, Opcode.ANEWARRAY) == 1,
          "anewarray=" + countOpcode(code, Opcode.ANEWARRAY));
      check("w21.conn.trusted-seam",
          hasInvoke(code, Opcode.INVOKESTATIC, "ghcjvm/rts/Con", "ofTrustedArrays"),
          "no ofTrustedArrays seam");
      check("w21.conn.no-clone-init",
          !hasInvoke(code, Opcode.INVOKESPECIAL, "ghcjvm/rts/Con$ConN", "<init>"),
          "cloning ConN init still emitted");
      // End to end: the single-allocation path builds the exact ConN.
      Info entry = linkEntry(c, "mkBig", 5, List.of("int", "int", "int", "lifted", "lifted"),
          List.of("lifted"));
      Con marker = Con.make(flatInfo("W21.Marker", 0), new long[0], new Object[0]);
      Fiber f = freshFiber();
      if (!f.reserve(3, 2)) {
        check("w21.conn.reserve", false, f.faultMessage());
        return;
      }
      f.pushInfo(Stop.frame(3, 1));
      f.w[0] = 1L;
      f.w[1] = 2L;
      f.w[2] = 3L;
      f.r[0] = marker;
      f.r[1] = marker;
      f.next = entry;
      runToDone(f);
      boolean exact = f.r[0] instanceof Con.ConN n && n.wordCount() == 3 && n.refCount() == 2
          && n.word(2) == 3L && n.r(0) == marker && n.r(1) == marker;
      check("w21.conn.runs-exact", exact, "r0=" + f.r[0]);
    } catch (Throwable t) {
      check("w21.conn.compiles-runs", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- 2-arm tag compare

  private static Map<String, Constructor> boolCtors(Ident t, Ident f) {
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(t.key(), new Constructor(t, null, 1, 0, List.of(), null));
    ctors.put(f.key(), new Constructor(f, null, 0, 0, List.of(), null));
    return ctors;
  }

  /** 2-arm doc: boolean negation (first arm tag 1 -> if_icmpeq). */
  private static Doc notDoc() {
    Ident t = conIdent("T");
    Ident f = conIdent("F");
    Ident x = lid("x");
    Ident b = lid("b");
    CaseE body = new CaseE(new App(x, List.of()), localBinder(b, List.of(Rep.LIFTED)),
        new AltType("alg", 0, null, null),
        List.of(
            new Alt("data", t, null, List.of(),
                new ConE(f, List.of(), List.of())),
            new Alt("data", f, null, List.of(),
                new ConE(t, List.of(), List.of()))));
    return doc(false, List.of(fun(gid("notB"), List.of(localBinder(x, List.of(Rep.LIFTED))),
        List.of(Rep.LIFTED), body)), boolCtors(t, f));
  }

  /** 2-arm doc: identity with the tag-0 arm first (-> ifeq). */
  private static Doc idDoc() {
    Ident t = conIdent("T");
    Ident f = conIdent("F");
    Ident x = lid("xid");
    Ident b = lid("bid");
    CaseE body = new CaseE(new App(x, List.of()), localBinder(b, List.of(Rep.LIFTED)),
        new AltType("alg", 0, null, null),
        List.of(
            new Alt("data", f, null, List.of(),
                new ConE(f, List.of(), List.of())),
            new Alt("data", t, null, List.of(),
                new ConE(t, List.of(), List.of()))));
    return doc(false, List.of(fun(gid("idB"), List.of(localBinder(x, List.of(Rep.LIFTED))),
        List.of(Rep.LIFTED), body)), boolCtors(t, f));
  }

  private static void runBoolCase(String entryName, Doc doc, int scrutTag, int expectTag) {
    try {
      Compiled c = compileDoc(doc);
      List<CodeElement> code = blockCode(c.bytes());
      boolean intCmp = hasOpcode(code, Opcode.IF_ICMPEQ) || hasOpcode(code, Opcode.IFEQ);
      check("w21.2arm." + entryName + ".int-compare", intCmp, "no int tag compare");
      check("w21.2arm." + entryName + ".no-lcmp", !hasOpcode(code, Opcode.LCMP),
          "long lcmp chain still emitted");
      check("w21.2arm." + entryName + ".no-i2l", !hasOpcode(code, Opcode.I2L),
          "int tag still widened to long");
      Info entry = linkEntry(c, entryName, 1, List.of("lifted"), List.of("lifted"));
      Info tInfo = Info.constructor("M:T", 1, new byte[0]);
      Info fInfo = Info.constructor("M:F", 0, new byte[0]);
      Con scrut = scrutTag == 1 ? Con.make(tInfo, new long[0], new Object[0])
          : Con.make(fInfo, new long[0], new Object[0]);
      // Full-speed run.
      Fiber f = freshFiber();
      if (!f.reserve(0, 1)) {
        check("w21.2arm." + entryName + ".reserve", false, f.faultMessage());
        return;
      }
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = scrut;
      f.next = entry;
      runToDone(f);
      check("w21.2arm." + entryName + ".exact",
          f.r[0] instanceof Con got && got.tag() == expectTag, "r0=" + f.r[0]);
      // Fuel-1 suspension: same bytes, same verdict.
      Fiber g = freshFiber();
      if (!g.reserve(0, 1)) {
        check("w21.2arm." + entryName + ".reserve-fuel", false, g.faultMessage());
        return;
      }
      g.pushInfo(Stop.frame(0, 1));
      g.r[0] = scrut;
      g.next = entry;
      g.fuel = 1L;
      runToDone(g);
      check("w21.2arm." + entryName + ".fuel-exact",
          g.r[0] instanceof Con gotG && gotG.tag() == expectTag, "r0=" + g.r[0]);
      // Masked async throwTo held across the run: outputs stay byte-exact.
      Scheduler sched = new Scheduler(1);
      Fiber h = sched.newFiber(0);
      if (!h.reserve(0, 1)) {
        check("w21.2arm." + entryName + ".reserve-async", false, h.faultMessage());
        return;
      }
      h.pushInfo(Stop.frame(0, 1));
      h.r[0] = scrut;
      h.next = entry;
      h.mask = Abi.MASKED_UNINTERRUPTIBLE;
      h.asyncHarness.throwTo(h, new HsException(HsException.USER, "w21"), "w21-2arm");
      runToDone(h);
      check("w21.2arm." + entryName + ".async-exact",
          h.r[0] instanceof Con gotH && gotH.tag() == expectTag, "r0=" + h.r[0]);
    } catch (Throwable t) {
      check("w21.2arm." + entryName + ".compiles-runs", false, String.valueOf(t));
    }
  }

  private static void twoArmTagCompare() {
    // notB T -> F; notB F -> T.
    runBoolCase("notB", notDoc(), 1, 0);
    runBoolCase("notB", notDoc(), 0, 1);
    // idB with the tag-0 arm first (exercises the ifeq spelling).
    runBoolCase("idB", idDoc(), 0, 0);
    runBoolCase("idB", idDoc(), 1, 1);
  }

  // ------------------------------------------ depth-1 resume inline

  /**
   * Depth-1 doc: the outer case carries seven alternatives (over the
   * tier-1/tier-2 inline cap, so it takes the slow path), while the taken
   * arm binds a field and runs a small nested case on that local in tail
   * position. The budgeted resume admits exactly that nested split.
   */
  private static Doc depth1Doc() {
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    List<Ident> kids = new ArrayList<>();
    for (int i = 1; i <= 7; i++) {
      Ident ki = conIdent("K" + i);
      kids.add(ki);
      if (i == 1) {
        ctors.put(ki.key(), new Constructor(ki, null, 1, 1, List.of(Rep.LIFTED), null));
      } else {
        ctors.put(ki.key(), new Constructor(ki, null, i, 0, List.of(), null));
      }
    }
    Ident d = conIdent("D");
    Ident e = conIdent("E");
    ctors.put(d.key(), new Constructor(d, null, 8, 0, List.of(), null));
    ctors.put(e.key(), new Constructor(e, null, 9, 0, List.of(), null));
    Ident x = lid("dx");
    Ident b = lid("db");
    Ident a = lid("da");
    Ident nb = lid("dnb");
    CaseE nested = new CaseE(new App(a, List.of()), localBinder(nb, List.of(Rep.LIFTED)),
        new AltType("alg", 0, null, null),
        List.of(
            new Alt("data", d, null, List.of(), new LitE(intLit("1"))),
            new Alt("data", e, null, List.of(), new LitE(intLit("2")))));
    List<Alt> alts = new ArrayList<>();
    alts.add(new Alt("data", kids.get(0), null, List.of(localBinder(a, List.of(Rep.LIFTED))),
        nested));
    for (int i = 2; i <= 7; i++) {
      final int v = i * 10;
      alts.add(new Alt("data", kids.get(i - 1), null, List.of(),
          new LitE(intLit(String.valueOf(v)))));
    }
    CaseE outer = new CaseE(new App(x, List.of()), localBinder(b, List.of(Rep.LIFTED)),
        new AltType("alg", 0, null, null), alts);
    return doc(false,
        List.of(fun(gid("depth1"), List.of(localBinder(x, List.of(Rep.LIFTED))),
            List.of(Rep.INT), outer)),
        ctors);
  }

  private static long countInstanceofCon(List<CodeElement> code) {
    long n = 0;
    for (CodeElement el : code) {
      if (el instanceof java.lang.classfile.instruction.TypeCheckInstruction t
          && t.opcode() == Opcode.INSTANCEOF
          && t.type().asInternalName().equals("ghcjvm/rts/Con")) {
        n++;
      }
    }
    return n;
  }

  private static void depth1ResumeInline() {
    try {
      Compiled c = compileDoc(depth1Doc());
      List<CodeElement> code = blockCode(c.bytes());
      // The nested case on the restored local inlines inside the ENTER
      // resume: exactly one Con dispatch header in the whole module (the
      // slow-path outer case emits none), and the method never bloats.
      check("w21.resume.inline-split", countInstanceofCon(code) == 1,
          "instanceof-Con=" + countInstanceofCon(code));
      ClassModel cm = ClassFile.of().parse(c.bytes());
      for (MethodModel mm : cm.methods()) {
        if (mm.code().isPresent()) {
          long size = mm.code().get().elementList().stream()
              .filter(el -> el instanceof Instruction).count();
          if (size > 8000) {
            check("w21.resume.method-size", false, mm.methodName() + " size=" + size);
            return;
          }
        }
      }
      check("w21.resume.method-size", true, "");
      Info entry = linkEntry(c, "depth1", 1, List.of("lifted"), List.of("int"));
      Info k1Info = Info.constructor("M:K1", 1, new byte[] {Abi.REP_REF});
      Info dInfo = Info.constructor("M:D", 8, new byte[0]);
      Con payload = Con.make(dInfo, new long[0], new Object[0]);
      Con input = Con.make(k1Info, new long[0], new Object[] {payload});
      Fiber f = freshFiber();
      if (!f.reserve(1, 1)) {
        check("w21.resume.reserve", false, f.faultMessage());
        return;
      }
      f.pushInfo(Stop.frame(1, 0));
      f.r[0] = input;
      f.next = entry;
      runToDone(f);
      check("w21.resume.exact", f.w[0] == 1L, "w0=" + f.w[0]);
      // Fuel-1 suspension: the resume still answers exactly.
      Fiber g = freshFiber();
      if (!g.reserve(1, 1)) {
        check("w21.resume.reserve-fuel", false, g.faultMessage());
        return;
      }
      g.pushInfo(Stop.frame(1, 0));
      g.r[0] = input;
      g.next = entry;
      g.fuel = 1L;
      runToDone(g);
      check("w21.resume.fuel-exact", g.w[0] == 1L, "w0=" + g.w[0]);
    } catch (Throwable t) {
      check("w21.resume.compiles-runs", false, String.valueOf(t));
    }
  }
}
