// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Apply;
import ghcjvm.rts.ApplyFrame;
import ghcjvm.rts.Code;
import ghcjvm.rts.CompactGraphOps;
import ghcjvm.rts.CompactGraphStorage;
import ghcjvm.rts.CompactRegionOps;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.FiberState;
import ghcjvm.rts.HeapClosureOps;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.MVar;
import ghcjvm.rts.MutVar;
import ghcjvm.rts.Pap;
import ghcjvm.rts.ReEnter;
import ghcjvm.rts.RootSnapshot;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import ghcjvm.rts.UnpackClosureOps;
import ghcjvm.rts.WeakTrace;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.Instruction;
import java.lang.classfile.Label;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Field;
import java.lang.classfile.instruction.ConstantInstruction;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 7 ({@code WT-7-2-CODEGEN-CON-CHARGE}) check: flat {@code Con} shapes,
 * the {@code Info.isStaticPtrCon} fast path, compile-time constructor charges,
 * and two-argument generic apply.
 *
 * <ul>
 *   <li>Flat shapes {@code R3, R4, W1R2, W2R1, W2R2, W2R3}: direct
 *       construction, field access, {@link Con#shape}, {@link Con#make},
 *       anonymous factories, and {@link WeakTrace} reachability.</li>
 *   <li>Bytecode: constructor sites emit {@code Con$W2R3.&lt;init&gt;} (never
 *       {@code Con.make} / {@code HeapClosureOps.constructorSizeWords}) with
 *       the exact constant {@code allocCounter} charge.</li>
 *   <li>{@code StaticPtr} registration still fires exactly for static-pointer
 *       descriptors, via one precomputed boolean.</li>
 *   <li>{@code genericApply} routes exact two-argument calls through
 *       {@code Apply.applyRR/RW/WR/WW}; void-carrying calls keep the
 *       void-frame protocol and never misroute.</li>
 *   <li>Deliberately <em>not</em> lowered: direct unboxed
 *       {@code rts_getThreadId} / {@code cmp_thread} inlining. {@code
 *       MallocOps.invokeForeign} accepts {@code Fiber} carriers and
 *       non-{@code ThreadId} values (returning {@code 0}) and orders by
 *       signed {@code Long.compare}; a direct {@code ((ThreadId) a0).id}
 *       field read would throw on those inputs instead of returning the
 *       documented fallback, so foreign lowering stays untouched.</li>
 * </ul>
 */
public final class Wave7ConShapesAndCodegenCheck {
  private Wave7ConShapesAndCodegenCheck() {}

  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

  public static int run() {
    FAILURES.clear();
    checks = 0;
    try {
      shapeSelection();
      directConstruction();
      outOfRange();
      staticPtrFastPath();
      weakTraceNewShapes();
      chargeFormula();
      conCodegen();
      narrowChargeCodegen();
      applyTwoArgCodegen();
      applyTwoArgRuntime();
      voidApplyNoMisroute();
      quotaUnderConstantCharge();
      foreignLoweringUntouched();
      selectContNewShapes();
      compactCopyNewShapes();
      unpackNewShapes();
      linkerStaticNewShapes();
      regression();
    } catch (Exception e) {
      FAILURES.add("unexpected exception: " + e);
    }
    if (FAILURES.isEmpty()) {
      System.out.println("WAVE7-CON-SHAPES-AND-CODEGEN-CHECK: PASS (" + checks + " checks)");
    }
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    if (run() != 0) {
      System.out.println("WAVE7-CON-SHAPES-AND-CODEGEN-CHECK: FAILURES=" + FAILURES.size());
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

  // ------------------------------------------------------------ shape matrix

  private static void shapeSelection() {
    check("shape.c0", Con.shape(0, 0) == Con.Shape.C0, String.valueOf(Con.shape(0, 0)));
    check("shape.w1", Con.shape(1, 0) == Con.Shape.W1, String.valueOf(Con.shape(1, 0)));
    check("shape.w2", Con.shape(2, 0) == Con.Shape.W2, String.valueOf(Con.shape(2, 0)));
    check("shape.r1", Con.shape(0, 1) == Con.Shape.R1, String.valueOf(Con.shape(0, 1)));
    check("shape.r2", Con.shape(0, 2) == Con.Shape.R2, String.valueOf(Con.shape(0, 2)));
    check("shape.r3", Con.shape(0, 3) == Con.Shape.R3, String.valueOf(Con.shape(0, 3)));
    check("shape.r4", Con.shape(0, 4) == Con.Shape.R4, String.valueOf(Con.shape(0, 4)));
    check("shape.w1r1", Con.shape(1, 1) == Con.Shape.W1R1, String.valueOf(Con.shape(1, 1)));
    check("shape.w1r2", Con.shape(1, 2) == Con.Shape.W1R2, String.valueOf(Con.shape(1, 2)));
    check("shape.w2r1", Con.shape(2, 1) == Con.Shape.W2R1, String.valueOf(Con.shape(2, 1)));
    check("shape.w2r2", Con.shape(2, 2) == Con.Shape.W2R2, String.valueOf(Con.shape(2, 2)));
    check("shape.w2r3", Con.shape(2, 3) == Con.Shape.W2R3, String.valueOf(Con.shape(2, 3)));
    // Beyond the flat shapes: ConN covers the rest. W25 closes two more
    // cliffs: (3,1)->W3R1 and (0,5..8)->R5..R8.
    check("shape.r5", Con.shape(0, 5) == Con.Shape.R5, String.valueOf(Con.shape(0, 5)));
    check("shape.w3r1", Con.shape(3, 1) == Con.Shape.W3R1, String.valueOf(Con.shape(3, 1)));
    check("shape.w2r4", Con.shape(2, 4) == Con.Shape.N, String.valueOf(Con.shape(2, 4)));
    // W21-1 cliff shapes (were Shape.N before Wave 21): 3/4-word vectors
    // and 1-word/3-4-ref records allocate flat, zero arrays.
    check("shape.w3", Con.shape(3, 0) == Con.Shape.W3, String.valueOf(Con.shape(3, 0)));
    check("shape.w4", Con.shape(4, 0) == Con.Shape.W4, String.valueOf(Con.shape(4, 0)));
    check("shape.w1r3", Con.shape(1, 3) == Con.Shape.W1R3, String.valueOf(Con.shape(1, 3)));
    check("shape.w1r4", Con.shape(1, 4) == Con.Shape.W1R4, String.valueOf(Con.shape(1, 4)));
    check("shape.w5", Con.shape(5, 0) == Con.Shape.N, String.valueOf(Con.shape(5, 0)));
    // Codegen maps every flat shape to its Con$ class (Loader permits Con$*).
    check("shapeclass.r3",
        Codegen.shapeClass(Con.Shape.R3).equals(ClassDesc.of("ghcjvm.rts.Con$R3")),
        String.valueOf(Codegen.shapeClass(Con.Shape.R3)));
    check("shapeclass.r4",
        Codegen.shapeClass(Con.Shape.R4).equals(ClassDesc.of("ghcjvm.rts.Con$R4")),
        String.valueOf(Codegen.shapeClass(Con.Shape.R4)));
    check("shapeclass.w1r2",
        Codegen.shapeClass(Con.Shape.W1R2).equals(ClassDesc.of("ghcjvm.rts.Con$W1R2")),
        String.valueOf(Codegen.shapeClass(Con.Shape.W1R2)));
    check("shapeclass.w2r1",
        Codegen.shapeClass(Con.Shape.W2R1).equals(ClassDesc.of("ghcjvm.rts.Con$W2R1")),
        String.valueOf(Codegen.shapeClass(Con.Shape.W2R1)));
    check("shapeclass.w2r2",
        Codegen.shapeClass(Con.Shape.W2R2).equals(ClassDesc.of("ghcjvm.rts.Con$W2R2")),
        String.valueOf(Codegen.shapeClass(Con.Shape.W2R2)));
    check("shapeclass.w2r3",
        Codegen.shapeClass(Con.Shape.W2R3).equals(ClassDesc.of("ghcjvm.rts.Con$W2R3")),
        String.valueOf(Codegen.shapeClass(Con.Shape.W2R3)));
    check("shapeclass.w3",
        Codegen.shapeClass(Con.Shape.W3).equals(ClassDesc.of("ghcjvm.rts.Con$W3")),
        String.valueOf(Codegen.shapeClass(Con.Shape.W3)));
    check("shapeclass.w4",
        Codegen.shapeClass(Con.Shape.W4).equals(ClassDesc.of("ghcjvm.rts.Con$W4")),
        String.valueOf(Codegen.shapeClass(Con.Shape.W4)));
    check("shapeclass.w1r3",
        Codegen.shapeClass(Con.Shape.W1R3).equals(ClassDesc.of("ghcjvm.rts.Con$W1R3")),
        String.valueOf(Codegen.shapeClass(Con.Shape.W1R3)));
    check("shapeclass.w1r4",
        Codegen.shapeClass(Con.Shape.W1R4).equals(ClassDesc.of("ghcjvm.rts.Con$W1R4")),
        String.valueOf(Codegen.shapeClass(Con.Shape.W1R4)));
  }

  private static Info anonCon(int tag, int words, int refs) {
    byte[] reps = new byte[refs + words];
    for (int i = 0; i < refs; i++) {
      reps[i] = Abi.REP_REF;
    }
    for (int i = 0; i < words; i++) {
      reps[refs + i] = Abi.REP_WORD;
    }
    return Info.constructor(null, tag, reps);
  }

  private static void directConstruction() {
    Object a = new Object();
    Object b = new Object();
    Object c = new Object();
    Object d = new Object();
    // R3 via make and via the anonymous factory.
    Con r3 = Con.make(anonCon(1, 0, 3), new long[0], new Object[] {a, b, c});
    check("r3.make", r3 instanceof Con.R3 && r3.wordCount() == 0 && r3.refCount() == 3
        && r3.ref(0) == a && r3.ref(1) == b && r3.ref(2) == c, String.valueOf(r3.getClass()));
    Con r3f = Con.ofRef3(1, a, b, c);
    check("r3.factory", r3f instanceof Con.R3 && r3f.ref(2) == c, String.valueOf(r3f.getClass()));
    // R4.
    Con r4 = Con.make(anonCon(2, 0, 4), new long[0], new Object[] {a, b, c, d});
    check("r4.make", r4 instanceof Con.R4 && r4.refCount() == 4
        && r4.ref(0) == a && r4.ref(3) == d, String.valueOf(r4.getClass()));
    Con r4f = Con.ofRef4(2, a, b, c, d);
    check("r4.factory", r4f instanceof Con.R4 && r4f.ref(1) == b, String.valueOf(r4f.getClass()));
    // W1R2 via make and both factory spellings.
    Con w1r2 = Con.make(anonCon(3, 1, 2), new long[] {11L}, new Object[] {a, b});
    check("w1r2.make", w1r2 instanceof Con.W1R2 && w1r2.wordCount() == 1 && w1r2.refCount() == 2
        && w1r2.word(0) == 11L && w1r2.ref(0) == a && w1r2.ref(1) == b,
        String.valueOf(w1r2.getClass()));
    check("w1r2.factory", Con.ofRef2Word1(3, a, b, 11L) instanceof Con.W1R2, "ofRef2Word1");
    check("w1r2.factory-word-first", Con.ofWord1Ref2(3, 11L, a, b) instanceof Con.W1R2,
        "ofWord1Ref2");
    // W2R1.
    Con w2r1 = Con.make(anonCon(4, 2, 1), new long[] {1L, 2L}, new Object[] {a});
    check("w2r1.make", w2r1 instanceof Con.W2R1 && w2r1.wordCount() == 2 && w2r1.refCount() == 1
        && w2r1.word(0) == 1L && w2r1.word(1) == 2L && w2r1.ref(0) == a,
        String.valueOf(w2r1.getClass()));
    check("w2r1.factory", Con.ofWord2Ref1(4, 1L, 2L, a) instanceof Con.W2R1, "ofWord2Ref1");
    // W2R2.
    Con w2r2 = Con.make(anonCon(5, 2, 2), new long[] {3L, 4L}, new Object[] {a, b});
    check("w2r2.make", w2r2 instanceof Con.W2R2 && w2r2.wordCount() == 2 && w2r2.refCount() == 2
        && w2r2.word(1) == 4L && w2r2.ref(1) == b, String.valueOf(w2r2.getClass()));
    check("w2r2.factory", Con.ofWord2Ref2(5, 3L, 4L, a, b) instanceof Con.W2R2, "ofWord2Ref2");
    // W2R3: the rb-tree node shape [lifted, lifted, int, int, lifted].
    Con w2r3 = Con.make(anonCon(6, 2, 3), new long[] {5L, 6L}, new Object[] {a, b, c});
    check("w2r3.make", w2r3 instanceof Con.W2R3 && w2r3.wordCount() == 2 && w2r3.refCount() == 3
        && w2r3.word(0) == 5L && w2r3.word(1) == 6L
        && w2r3.ref(0) == a && w2r3.ref(1) == b && w2r3.ref(2) == c,
        String.valueOf(w2r3.getClass()));
    check("w2r3.factory", Con.ofWord2Ref3(6, 5L, 6L, a, b, c) instanceof Con.W2R3,
        "ofWord2Ref3");
    // W25 wide-flat shapes allocate flat (were ConN before Wave 25).
    Con r5 = Con.make(anonCon(7, 0, 5), new long[0], new Object[] {a, b, c, d, a});
    check("r5.conn",
        r5 instanceof Con.R5 && r5.refCount() == 5 && r5.ref(4) == a && r5.wordCount() == 0,
        String.valueOf(r5.getClass()));
    Con w3r1 = Con.make(anonCon(8, 3, 1), new long[] {1L, 2L, 3L}, new Object[] {a});
    check("w3r1.conn",
        w3r1 instanceof Con.W3R1 && w3r1.wordCount() == 3 && w3r1.refCount() == 1
            && w3r1.word(2) == 3L && w3r1.ref(0) == a,
        String.valueOf(w3r1.getClass()));
    // Beyond-flat fallbacks stay ConN.
    Con w2r4 = Con.make(anonCon(9, 2, 4), new long[] {1L, 2L}, new Object[] {a, b, c, d});
    check("w2r4.conn", w2r4 instanceof Con.ConN, String.valueOf(w2r4.getClass()));
  }

  private static void expectOob(String name, Runnable r) {
    try {
      r.run();
      check(name, false, "no throw");
    } catch (IndexOutOfBoundsException expected) {
      check(name, true, "");
    }
  }

  private static void outOfRange() {
    Object a = new Object();
    Object b = new Object();
    Object c = new Object();
    Con r3 = Con.ofRef3(1, a, b, c);
    expectOob("r3.word-oob", () -> r3.word(0));
    expectOob("r3.ref-neg", () -> r3.ref(-1));
    expectOob("r3.ref-oob", () -> r3.ref(3));
    Con r4 = Con.ofRef4(1, a, b, c, a);
    expectOob("r4.word-oob", () -> r4.word(0));
    expectOob("r4.ref-oob", () -> r4.ref(4));
    Con w1r2 = Con.ofWord1Ref2(1, 7L, a, b);
    expectOob("w1r2.word-oob", () -> w1r2.word(1));
    expectOob("w1r2.word-neg", () -> w1r2.word(-1));
    expectOob("w1r2.ref-oob", () -> w1r2.ref(2));
    Con w2r1 = Con.ofWord2Ref1(1, 1L, 2L, a);
    expectOob("w2r1.word-oob", () -> w2r1.word(2));
    expectOob("w2r1.ref-oob", () -> w2r1.ref(1));
    Con w2r2 = Con.ofWord2Ref2(1, 1L, 2L, a, b);
    expectOob("w2r2.word-oob", () -> w2r2.word(-1));
    expectOob("w2r2.ref-oob", () -> w2r2.ref(2));
    Con w2r3 = Con.ofWord2Ref3(1, 1L, 2L, a, b, c);
    expectOob("w2r3.word-oob", () -> w2r3.word(2));
    expectOob("w2r3.ref-oob", () -> w2r3.ref(3));
    expectOob("w2r3.ref-neg", () -> w2r3.ref(-1));
  }

  // ------------------------------------------------------- static-ptr fast path

  private static long sptKeyCount() {
    Object r = ghcjvm.rts.MallocOps.invokeForeign("hs_spt_key_count", "->int64", new Object[0]);
    return ((Number) r).longValue();
  }

  private static void staticPtrFastPath() {
    Info plain = Info.constructor("GHC.Internal.StaticPtr.StaticPtr", 1,
        new byte[] {Abi.REP_WORD, Abi.REP_WORD}, new String[] {"int", "int"});
    Info qualified = Info.constructor("ghc-internal:GHC.Internal.StaticPtr.StaticPtr", 1,
        new byte[] {Abi.REP_WORD, Abi.REP_WORD}, new String[] {"int", "int"});
    Info other = Info.constructor("Main.T", 1,
        new byte[] {Abi.REP_WORD, Abi.REP_WORD}, new String[] {"int", "int"});
    check("spt.plain-flag", plain.isStaticPtrCon, "false");
    check("spt.qualified-flag", qualified.isStaticPtrCon, "false");
    check("spt.other-flag", !other.isStaticPtrCon, "true");
    long w0 = 0x5EED_0007_0001L;
    long w1 = 0x5EED_0007_0002L;
    long before = sptKeyCount();
    // W27: raw Con constructors stay pure for C2/Graal escape analysis and
    // never register; only Con.make (and generated code's gated
    // registerStaticPtr call) registers via noteConstructed.
    new Con.W2(plain, w0 + 100, w1);
    check("spt.raw-ctor-pure", sptKeyCount() == before, "count=" + sptKeyCount());
    Con.make(plain, new long[] {w0, w1}, new Object[0]);
    check("spt.plain-registers", sptKeyCount() == before + 1, "count=" + sptKeyCount());
    Con.make(plain, new long[] {w0, w1}, new Object[0]);
    check("spt.idempotent", sptKeyCount() == before + 1, "count=" + sptKeyCount());
    Con.make(qualified, new long[] {w0 + 1, w1}, new Object[0]);
    check("spt.qualified-registers", sptKeyCount() == before + 2, "count=" + sptKeyCount());
    new Con.W2(other, w0 + 2, w1);
    check("spt.other-silent", sptKeyCount() == before + 2, "count=" + sptKeyCount());
    Object payload = new Object();
    Con.make(plain, new long[] {w0 + 3, w1}, new Object[] {payload});
    check("spt.w2r1-registers", sptKeyCount() == before + 3, "count=" + sptKeyCount());
    Con.make(plain, new long[] {w0 + 4, w1}, new Object[] {payload, payload});
    check("spt.w2r2-registers", sptKeyCount() == before + 4, "count=" + sptKeyCount());
    Info w2r3spt = Info.constructor("GHC.Internal.StaticPtr.StaticPtr", 1,
        new byte[] {Abi.REP_WORD, Abi.REP_WORD, Abi.REP_REF},
        new String[] {"int", "int", "lifted"});
    check("spt.w2r3-flag", w2r3spt.isStaticPtrCon, "false");
    Con.make(w2r3spt, new long[] {w0 + 5, w1}, new Object[] {payload, payload, payload});
    check("spt.w2r3-registers", sptKeyCount() == before + 5, "count=" + sptKeyCount());
    Info w2r3plain = Info.constructor("Main.T", 1,
        new byte[] {Abi.REP_WORD, Abi.REP_WORD, Abi.REP_REF, Abi.REP_REF, Abi.REP_REF},
        new String[] {"int", "int", "lifted", "lifted", "lifted"});
    check("spt.w2r3-plain-flag", !w2r3plain.isStaticPtrCon, "true");
    new Con.W2R3(w2r3plain, w0 + 6, w1, payload, payload, payload);
    check("spt.w2r3-plain-silent", sptKeyCount() == before + 5, "count=" + sptKeyCount());
    new Con.ConN(other, new long[] {w0 + 7, w1}, new Object[0]);
    check("spt.conn-silent", sptKeyCount() == before + 5, "count=" + sptKeyCount());
  }

  // ------------------------------------------------------- weak-trace traversal

  private static Fiber parkedFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    f.next = ReEnter.frame();
    int st = new MVar().take(f);
    if (st != Abi.BLOCK || f.state != FiberState.BLOCKED) {
      throw new IllegalStateException("park setup status=" + st + " state=" + f.state);
    }
    return f;
  }

  private static Info traceCon(String name, String[] sems) {
    byte[] lanes = new byte[sems.length];
    for (int i = 0; i < sems.length; i++) {
      lanes[i] = switch (sems[i]) {
        case "lifted", "unlifted", "boxed" -> Abi.REP_REF;
        case "int" -> Abi.REP_WORD;
        default -> throw new IllegalArgumentException(sems[i]);
      };
    }
    return Info.constructor(name, 1, lanes, sems);
  }

  private static void weakTraceNewShapes() throws Exception {
    String s1 = "leaf-one";
    String s2 = "leaf-two";
    String s3 = "leaf-three";
    String s4 = "leaf-four";
    Info rInfo = traceCon("W7.Trace", new String[] {"lifted", "lifted", "lifted"});
    Info r4Info = traceCon("W7.Trace4", new String[] {"lifted", "lifted", "lifted", "lifted"});
    Info wInfo =
        traceCon("W7.TraceW", new String[] {"int", "int", "lifted", "lifted", "lifted"});
    Con inner = new Con.R4(r4Info, s1, s2, s3, s4);
    Con root = new Con.W2R3(wInfo, 11L, 22L, s1, inner, s4);
    Con r3 = new Con.R3(rInfo, s1, s2, s3);
    Con w1r2 = new Con.W1R2(
        traceCon("W7.W1R2", new String[] {"int", "lifted", "lifted"}), 7L, s1, s2);
    Con w2r1 = new Con.W2R1(
        traceCon("W7.W2R1", new String[] {"int", "int", "lifted"}), 1L, 2L, s3);
    Con w2r2 = new Con.W2R2(
        traceCon("W7.W2R2", new String[] {"int", "int", "lifted", "lifted"}), 1L, 2L, s1, s2);
    Fiber parked = parkedFiber();
    RootSnapshot snap = new RootSnapshot.Builder().addFiber(parked)
        .statics(List.of(root, r3, w1r2, w2r1, w2r2)).build();
    WeakTrace.PassResult pass = WeakTrace.runPass(parked, snap);
    check("trace.nested-completes", !pass.aborted, String.valueOf(pass.abortReason));
    assertNullAborts("trace.r3-null", new Con.R3(rInfo, null, s2, s3));
    assertNullAborts("trace.r3-null2", new Con.R3(rInfo, s1, s2, null));
    assertNullAborts("trace.r4-null", new Con.R4(r4Info, s1, null, s3, s4));
    assertNullAborts("trace.w1r2-null",
        new Con.W1R2(traceCon("W7.W1R2", new String[] {"int", "lifted", "lifted"}), 7L, s1, null));
    assertNullAborts("trace.w2r1-null",
        new Con.W2R1(traceCon("W7.W2R1", new String[] {"int", "int", "lifted"}), 1L, 2L, null));
    assertNullAborts("trace.w2r2-null",
        new Con.W2R2(traceCon("W7.W2R2", new String[] {"int", "int", "lifted", "lifted"}),
            1L, 2L, null, s2));
    assertNullAborts("trace.w2r3-null", new Con.W2R3(wInfo, 1L, 2L, s1, null, s3));
  }

  private static void assertNullAborts(String name, Con bad) throws Exception {
    Fiber parked = parkedFiber();
    RootSnapshot snap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(bad)).build();
    WeakTrace.PassResult pass = WeakTrace.runPass(parked, snap);
    check(name, pass.aborted, "null reference unexpectedly traced");
  }

  // ------------------------------------------------------- charge formula

  private static byte[] laneBytes(String... sems) {
    byte[] lanes = new byte[sems.length];
    for (int i = 0; i < sems.length; i++) {
      lanes[i] = switch (sems[i]) {
        case "lifted", "unlifted", "boxed", "addr" -> Abi.REP_REF;
        case "int", "int64" -> Abi.REP_INT;
        case "word", "word64" -> Abi.REP_WORD;
        case "int32" -> Abi.REP_INT32;
        case "word32" -> Abi.REP_WORD32;
        case "float" -> Abi.REP_FLOAT;
        case "int16" -> Abi.REP_INT16;
        case "word16" -> Abi.REP_WORD16;
        case "int8" -> Abi.REP_INT8;
        case "word8" -> Abi.REP_WORD8;
        case "double" -> Abi.REP_DOUBLE;
        default -> throw new IllegalArgumentException(sems[i]);
      };
    }
    return lanes;
  }

  private static void assertCharge(String name, String... sems) throws Exception {
    List<Jstg.Rep> fields = new ArrayList<>();
    for (String s : sems) {
      fields.add(Jstg.Rep.scalarNamed(s));
    }
    long constant = Codegen.constructorChargeBytes(fields);
    Info info = Info.constructor("W7.Charge", 1, laneBytes(sems), sems);
    long runtime = 8L * HeapClosureOps.constructorSizeWords(info);
    check(name, constant == runtime, "constant=" + constant + " runtime=" + runtime);
  }

  private static void chargeFormula() throws Exception {
    assertCharge("charge.lifted", "lifted");
    assertCharge("charge.w2", "int", "int");
    assertCharge("charge.w2r3", "lifted", "lifted", "int", "int", "lifted");
    assertCharge("charge.r4", "lifted", "lifted", "lifted", "lifted");
    assertCharge("charge.mixed", "lifted", "double", "word", "boxed", "addr");
    assertCharge("charge.int32-pair", "int32", "int32");
    assertCharge("charge.int32-quad", "int32", "int32", "int32", "int32");
    assertCharge("charge.int8-quad", "int8", "int8", "int8", "int8");
    assertCharge("charge.float-word16", "float", "word16", "int8");
    assertCharge("charge.word32-double", "word32", "double");
    assertCharge("charge.addr", "addr");
    assertCharge("charge.addr-lifted", "addr", "lifted");
    long pair = Codegen.constructorChargeBytes(
        List.of(Jstg.Rep.scalarNamed("int32"), Jstg.Rep.scalarNamed("int32")));
    check("charge.int32-pair-is-16", pair == 16L, "bytes=" + pair);
    check("charge.int32-not-naive", pair != 24L, "bytes=" + pair);
  }

  // ------------------------------------------------- codegen + doc harness

  private static Map<String, Object> lid(String name) {
    return Map.of("entity", "binding", "ns", "v", "name", name, "ord", 0);
  }

  private static Map<String, Object> gid(String module, String entity, String ns, String name) {
    return Map.of("entity", entity, "unit", "main", "module", module, "ns", ns, "name", name);
  }

  private static Map<String, Object> var(String name) {
    return Map.of("var", lid(name));
  }

  private static Map<String, Object> app(Object fun, List<?> args) {
    return Map.of("e", "app", "fun", fun, "args", args);
  }

  private static Map<String, Object> kone(String module, String name, List<?> args) {
    return Map.of("e", "con", "con", gid(module, "constructor", "d", name), "args", args,
        "arg_reps", List.of());
  }

  private static Map<String, Object> formal(String name, List<String> reps) {
    return Map.of("id", lid(name), "reps", reps);
  }

  private static Map<String, Object> closure(String update, List<?> formals, Object body,
      List<String> results) {
    Map<String, Object> rhs = new LinkedHashMap<>();
    rhs.put("kind", "closure");
    rhs.put("update", update);
    rhs.put("ccs", "dont-care");
    rhs.put("args", formals);
    rhs.put("free", List.of());
    rhs.put("body", body);
    rhs.put("type_reps", results);
    return rhs;
  }

  private static Map<String, Object> topBind(String module, String name, List<?> formals,
      Object body, List<String> results) {
    return Map.of("kind", "bind", "rec", false, "binds",
        List.of(Map.of("binder",
            Map.of("id", gid(module, "binding", "v", name), "reps", List.of("lifted"),
                "exported", true),
            "rhs", closure("reentrant", formals, body, results))));
  }

  private static Map<String, Object> constructor(String module, String name,
      List<String> fields) {
    Map<String, Object> con = new LinkedHashMap<>();
    con.put("id", gid(module, "constructor", "d", name));
    con.put("tycon", gid(module, "tycon", "t", name + "Type"));
    con.put("tag", 1);
    con.put("rep_arity", fields.size());
    con.put("field_reps", fields);
    return con;
  }

  private static Map<String, Object> document(String module, List<Object> bindings,
      List<Object> constructors) {
    List<Object> tycons = new ArrayList<>();
    for (Object c : constructors) {
      @SuppressWarnings("unchecked")
      Map<String, Object> con = (Map<String, Object>) c;
      tycons.add(Map.of("id", con.get("tycon"), "constructors",
          List.of(Map.of("id", con.get("id"), "tag", 1))));
    }
    return Map.ofEntries(Map.entry("format", "jstg"), Map.entry("version", "2.0-draft"),
        Map.entry("module", Map.of("unit", "main", "name", module)),
        Map.entry("producer", Map.of("ghc", "9.14", "frontend", "wave7-con-check")),
        Map.entry("profile",
            Map.of("profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14",
                "jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface",
            Map.of("hash", "cccccccccccccccccccccccccccccccc", "imports", List.of())),
        Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()),
        Map.entry("requires", List.of()), Map.entry("bindings", bindings),
        Map.entry("constructors", constructors), Map.entry("tycons", tycons),
        Map.entry("externals", List.of()));
  }

  private static Map<String, byte[]> compile(Path work, String module,
      Map<String, Object> doc) throws Exception {
    Path path = work.resolve(module + ".json");
    Files.writeString(path, Json.render(doc), StandardCharsets.UTF_8);
    return Main.compile(List.of(path));
  }

  private static byte[] classBytes(Map<String, byte[]> files, String module) {
    String prefix = "hs/main/" + module;
    byte[] bytes = files.get(prefix + ".class");
    if (bytes == null) {
      bytes = files.get(prefix);
    }
    if (bytes == null) {
      throw new IllegalStateException("no class bytes for " + module + ": " + files.keySet());
    }
    return bytes;
  }

  private static Map<String, byte[]> classesOnly(Map<String, byte[]> files) {
    Map<String, byte[]> out = new LinkedHashMap<>();
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (e.getKey().endsWith(".class")) {
        out.put(e.getKey().substring(0, e.getKey().length() - ".class".length()), e.getValue());
      }
    }
    return out;
  }

  private static void verifyClass(String tag, byte[] bytes) {
    ProbeLoader loader = new ProbeLoader();
    loader.define(bytes);
    var errors = ClassFile.of(ClassFile.ClassHierarchyResolverOption
        .of(ClassHierarchyResolver.ofClassLoading(loader))).verify(bytes);
    check(tag + ".verify", errors.isEmpty(), String.valueOf(errors));
  }

  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() {
      super(Wave7ConShapesAndCodegenCheck.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  private static List<Instruction> instructions(MethodModel method) {
    List<Instruction> out = new ArrayList<>();
    method.code().ifPresent(code -> code.elementStream()
        .filter(Instruction.class::isInstance).map(Instruction.class::cast)
        .forEach(out::add));
    return out;
  }

  private static List<String> applyCalls(byte[] bytes, String owner) throws Exception {
    List<String> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (Instruction ins : instructions(m)) {
        if (ins instanceof InvokeInstruction ii
            && owner.equals(ii.method().owner().asInternalName())) {
          out.add(ii.method().name().stringValue());
        }
      }
    }
    return out;
  }

  /**
   * W13-4: {@code invokedynamic} generic-apply call-site names bootstrapped by
   * {@code ghcjvm.rts.ApplyBootstrap} (ADR 0012 §1a). Codegen no longer emits
   * {@code invokestatic ghcjvm/rts/Apply.apply*}; it emits {@code invokedynamic
   * applyRR/RW/WR/WW/Ref/Word} bootstrapped by the matching {@code
   * bootstrapRR/RW/WR/WW/Ref/Word}. The returned names use the same
   * {@code apply*} vocabulary as {@link #applyCalls} so shape assertions stay
   * exact: only sites whose bootstrap owner is {@code
   * ghcjvm/rts/ApplyBootstrap} are listed.
   */
  private static List<String> indyApplyCalls(byte[] bytes) throws Exception {
    List<String> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (Instruction ins : instructions(m)) {
        if (ins instanceof InvokeDynamicInstruction indy) {
          java.lang.constant.DirectMethodHandleDesc bsm = indy.bootstrapMethod();
          if (bsm != null
              && bsm.owner().equals(ClassDesc.of("ghcjvm.rts.ApplyBootstrap"))) {
            out.add(indy.name().stringValue());
          }
        }
      }
    }
    return out;
  }

  /**
   * W13-4: bootstrap method names ({@code bootstrapRR} etc) behind the
   * {@link #indyApplyCalls} sites, in the same order. Lets each shape leg pin
   * the exact expected bootstrap ({@code applyRR <-> bootstrapRR}) instead of
   * accepting any {@code ApplyBootstrap} site.
   */
  private static List<String> indyBootstrapNames(byte[] bytes) throws Exception {
    List<String> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (Instruction ins : instructions(m)) {
        if (ins instanceof InvokeDynamicInstruction indy) {
          java.lang.constant.DirectMethodHandleDesc bsm = indy.bootstrapMethod();
          if (bsm != null
              && bsm.owner().equals(ClassDesc.of("ghcjvm.rts.ApplyBootstrap"))) {
            out.add(bsm.methodName());
          }
        }
      }
    }
    return out;
  }

  /**
   * W13-4: exact-shape assertion across both linkages. Passes only when the
   * expected {@code apply*} shape is present via the legacy {@code Apply}
   * static call or via the {@code ApplyBootstrap} {@code invokedynamic} site
   * with its exact matching bootstrap; never weaker than the pre-indy check.
   */
  private static boolean hasApplyShape(
      List<String> staticCalls, List<String> indyCalls, List<String> bootstraps,
      String applyName, String bootstrapName) {
    if (staticCalls.contains(applyName)) {
      return true;
    }
    for (int i = 0; i < indyCalls.size(); i++) {
      if (indyCalls.get(i).equals(applyName)
          && i < bootstraps.size()
          && bootstraps.get(i).equals(bootstrapName)) {
        return true;
      }
    }
    return false;
  }

  /** W13-4: neither linkage may carry any of the refused {@code apply*} shapes. */
  private static boolean hasNoApplyShapes(
      List<String> staticCalls, List<String> indyCalls, String... refused) {
    for (String r : refused) {
      if (staticCalls.contains(r) || indyCalls.contains(r)) {
        return false;
      }
    }
    return true;
  }

  private static List<Long> ldcLongs(byte[] bytes) throws Exception {
    List<Long> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (Instruction ins : instructions(m)) {
        if (ins.opcode() == Opcode.LDC2_W && ins instanceof ConstantInstruction ci
            && ci.constantValue() instanceof Long l) {
          out.add(l);
        }
      }
    }
    return out;
  }

  private static final class RunOutcome {
    final Object value;
    final Fiber fiber;
    final int status;

    RunOutcome(Object value, Fiber fiber, int status) {
      this.value = value;
      this.fiber = fiber;
      this.status = status;
    }
  }

  private static RunOutcome runEntry(Info entry, Object[] refs, long[] words) {
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    f.next = entry;
    int status = Dispatcher.run(f);
    return new RunOutcome(f.r[0], f, status);
  }

  // ------------------------------------------------- constructor codegen legs

  private static void conCodegen() throws Exception {
    String module = "W7TNode";
    List<String> fields = List.of("lifted", "lifted", "int", "int", "lifted");
    List<Object> formals = List.of(formal("r1", List.of("lifted")),
        formal("r2", List.of("lifted")), formal("w1", List.of("int")),
        formal("w2", List.of("int")), formal("r3", List.of("lifted")), formal("s", List.of()));
    Object body = kone(module, "T",
        List.of(var("r1"), var("r2"), var("w1"), var("w2"), var("r3")));
    Map<String, Object> doc = document(module,
        List.of(topBind(module, "entry", formals, body, List.of("lifted"))),
        List.of(constructor(module, "T", fields)));
    Path work = Files.createTempDirectory("w7-tnode-");
    Map<String, byte[]> files = compile(work, module, doc);
    byte[] bytes = classBytes(files, module);
    verifyClass("tnode", bytes);
    String internal = "hs/main/" + module;
    new Loader(classesOnly(files)).verify(internal, internal);

    List<String> conCalls = applyCalls(bytes, "ghcjvm/rts/Con");
    check("tnode.no-con-make", conCalls.stream().noneMatch("make"::equals), String.valueOf(conCalls));
    List<String> shapeCalls = applyCalls(bytes, "ghcjvm/rts/Con$W2R3");
    check("tnode.w2r3-init", shapeCalls.contains("<init>"), String.valueOf(shapeCalls));
    List<String> heapCalls = applyCalls(bytes, "ghcjvm/rts/HeapClosureOps");
    check("tnode.no-sizewords", heapCalls.stream().noneMatch("constructorSizeWords"::equals),
        String.valueOf(heapCalls));
    List<String> chargeCalls = applyCalls(bytes, "ghcjvm/rts/AllocationCharge");
    check("tnode.charge-after-success", chargeCalls.contains("chargeAfterSuccess"),
        String.valueOf(chargeCalls));
    // 3 lifted + 2 words = 5 payload words + 1 header = 6 words = 48 bytes.
    Info manifest =
        Info.constructor("W7T.Manifest", 1, laneBytes(fields.toArray(new String[0])),
            fields.toArray(new String[0]));
    long expected = 8L * HeapClosureOps.constructorSizeWords(manifest);
    check("tnode.expected-48", expected == 48L, "bytes=" + expected);
    List<Long> consts = ldcLongs(bytes);
    check("tnode.const-48", consts.contains(48L), String.valueOf(consts));

    Info entry = new Linker(files).link(module, "entry", formals.size(),
        List.of("lifted", "lifted", "int", "int", "lifted"), List.of("lifted"));
    Object o1 = new Object();
    Object o2 = new Object();
    Object o3 = new Object();
    RunOutcome out = runEntry(entry, new Object[] {o1, o2, o3}, new long[] {41L, 42L});
    check("tnode.eval-done", out.status == Abi.DONE, "status=" + out.status);
    boolean shape = out.value instanceof Con.W2R3 c && c.wordCount() == 2 && c.refCount() == 3
        && c.word(0) == 41L && c.word(1) == 42L && c.ref(0) == o1 && c.ref(1) == o2
        && c.ref(2) == o3;
    check("tnode.eval-shape", shape, String.valueOf(out.value));
    check("tnode.charge-exact", out.fiber.allocCounter.get() == -48L,
        "counter=" + out.fiber.allocCounter.get());
  }

  private static void narrowChargeCodegen() throws Exception {
    String module = "W7Narrow";
    List<String> fields = List.of("int32", "int32");
    List<Object> formals = List.of(
        formal("a", List.of("int32")), formal("b", List.of("int32")), formal("s", List.of()));
    Object body = kone(module, "P", List.of(var("a"), var("b")));
    Map<String, Object> doc = document(module,
        List.of(topBind(module, "entry", formals, body, List.of("lifted"))),
        List.of(constructor(module, "P", fields)));
    Path work = Files.createTempDirectory("w7-narrow-");
    Map<String, byte[]> files = compile(work, module, doc);
    byte[] bytes = classBytes(files, module);
    verifyClass("narrow", bytes);
    String internal = "hs/main/" + module;
    new Loader(classesOnly(files)).verify(internal, internal);
    List<String> heapCalls = applyCalls(bytes, "ghcjvm/rts/HeapClosureOps");
    check("narrow.no-sizewords", heapCalls.stream().noneMatch("constructorSizeWords"::equals),
        String.valueOf(heapCalls));
    List<Long> consts = ldcLongs(bytes);
    check("narrow.const-16", consts.contains(16L), String.valueOf(consts));
    Info entry = new Linker(files).link(module, "entry", formals.size(),
        List.of("int32", "int32"), List.of("lifted"));
    RunOutcome out = runEntry(entry, new Object[0], new long[] {3L, 4L});
    check("narrow.eval-done", out.status == Abi.DONE, "status=" + out.status);
    boolean shape = out.value instanceof Con c && c.wordCount() == 2 && c.refCount() == 0
        && c.word(0) == 3L && c.word(1) == 4L;
    check("narrow.eval-shape", shape, String.valueOf(out.value));
    check("narrow.charge-exact", out.fiber.allocCounter.get() == -16L,
        "counter=" + out.fiber.allocCounter.get());
  }

  // ------------------------------------------------- two-argument apply legs

  private static void applyTwoArgCodegen() throws Exception {
    // Tail unknown applies of each lane mix route through the dedicated entry.
    assertApplyEmission("W7AppRR", List.of("lifted", "lifted"), "applyRR");
    assertApplyEmission("W7AppRW", List.of("lifted", "int"), "applyRW");
    assertApplyEmission("W7AppWR", List.of("int", "lifted"), "applyWR");
    assertApplyEmission("W7AppWW", List.of("int", "int"), "applyWW");
    assertApplyNonTailEmission();
    // End to end through emitted applyRR: exact saturation enters the callee
    // with both lanes installed and no intermediate PAP or pending frame.
    String module = "W7AppRun";
    List<Object> formals = List.of(formal("f", List.of("lifted")),
        formal("a", List.of("lifted")), formal("b", List.of("lifted")), formal("s", List.of()));
    Object body = app(lid("f"), List.of(var("a"), var("b")));
    Map<String, Object> doc = document(module,
        List.of(topBind(module, "go", formals, body, List.of("lifted"))), List.of());
    Path work = Files.createTempDirectory("w7-apprun-");
    Map<String, byte[]> files = compile(work, module, doc);
    byte[] bytes = classBytes(files, module);
    verifyClass("apprun", bytes);
    new Loader(classesOnly(files)).verify("hs/main/" + module, "hs/main/" + module);
    List<String> calls = applyCalls(bytes, "ghcjvm/rts/Apply");
    List<String> indy = indyApplyCalls(bytes);
    List<String> bsms = indyBootstrapNames(bytes);
    check("apprun.emit-rr", hasApplyShape(calls, indy, bsms, "applyRR", "bootstrapRR"),
        String.valueOf(calls) + " indy=" + indy + " bsm=" + bsms);
    Info entry = new Linker(files).link(module, "go", formals.size(),
        List.of("lifted", "lifted", "lifted"), List.of("lifted"));
    CalleeProbe probe = new CalleeProbe();
    Info callee = Info.blockWithFormal(probe, 0, Abi.FUNCTION, "w7-callee",
        0, 2, 2, 0, 0);
    Pap pap = Pap.ofFunction(callee);
    Object a = new Object();
    Object b = new Object();
    RunOutcome out = runEntry(entry, new Object[] {pap, a, b}, new long[0]);
    check("apprun.done", out.status == Abi.DONE, "status=" + out.status);
    check("apprun.result", out.value == CalleeProbe.SENTINEL, String.valueOf(out.value));
    check("apprun.lanes", probe.seen0 == a && probe.seen1 == b, "lanes installed");
    check("apprun.no-frames", out.fiber.stackDepthRefs() == 0 && out.fiber.stackDepthWords() == 0,
        "refs=" + out.fiber.stackDepthRefs() + " words=" + out.fiber.stackDepthWords());
  }

  private static Map<String, Object> polyCase(Object scrut, String binder, Object rhs) {
    return Map.of("e", "case", "scrut", scrut,
        "binder", Map.of("id", lid(binder), "reps", List.of("lifted")),
        "alt_type", Map.of("t", "poly"), "alts",
        List.of(Map.of("con", Map.of("c", "default"), "binders", List.of(), "rhs", rhs)));
  }

  private static void assertApplyNonTailEmission() throws Exception {
    // Non-tail unknown pair through a case scrutinee: the return frame is
    // pushed first, then the dedicated entry applies both lanes at once.
    String module = "W7AppNT";
    List<Object> formals = List.of(formal("f", List.of("lifted")),
        formal("x", List.of("int")), formal("y", List.of("lifted")),
        formal("s", List.of()));
    Object body = polyCase(app(lid("f"), List.of(var("x"), var("y"))), "u",
        app(lid("u"), List.of()));
    Map<String, Object> doc = document(module,
        List.of(topBind(module, "go", formals, body, List.of("lifted"))), List.of());
    Path work = Files.createTempDirectory("w7-appnt-");
    Map<String, byte[]> files = compile(work, module, doc);
    byte[] bytes = classBytes(files, module);
    verifyClass("w7appnt", bytes);
    new Loader(classesOnly(files)).verify("hs/main/" + module, "hs/main/" + module);
    List<String> calls = applyCalls(bytes, "ghcjvm/rts/Apply");
    List<String> indy = indyApplyCalls(bytes);
    List<String> bsms = indyBootstrapNames(bytes);
    check("appnt.emit-wr", hasApplyShape(calls, indy, bsms, "applyWR", "bootstrapWR"),
        String.valueOf(calls) + " indy=" + indy + " bsm=" + bsms);
    check("appnt.no-1arg",
        hasNoApplyShapes(calls, indy, "applyRef", "applyWord"),
        String.valueOf(calls) + " indy=" + indy);
  }

  private static void assertApplyEmission(String module, List<String> lanes, String want)
      throws Exception {
    List<Object> formals = new ArrayList<>();
    formals.add(formal("f", List.of("lifted")));
    List<Object> args = new ArrayList<>();
    for (int i = 0; i < lanes.size(); i++) {
      String v = "x" + i;
      formals.add(formal(v, List.of(lanes.get(i))));
      args.add(var(v));
    }
    formals.add(formal("s", List.of()));
    Object body = app(lid("f"), args);
    Map<String, Object> doc = document(module,
        List.of(topBind(module, "go", formals, body, List.of("lifted"))), List.of());
    Path work = Files.createTempDirectory("w7-app-");
    Map<String, byte[]> files = compile(work, module, doc);
    byte[] bytes = classBytes(files, module);
    verifyClass(module.toLowerCase(), bytes);
    new Loader(classesOnly(files)).verify("hs/main/" + module, "hs/main/" + module);
    List<String> calls = applyCalls(bytes, "ghcjvm/rts/Apply");
    List<String> indy = indyApplyCalls(bytes);
    List<String> bsms = indyBootstrapNames(bytes);
    String wantBootstrap = "bootstrap" + want.substring("apply".length());
    check(module.toLowerCase() + ".emit-" + want.toLowerCase(),
        hasApplyShape(calls, indy, bsms, want, wantBootstrap),
        String.valueOf(calls) + " indy=" + indy + " bsm=" + bsms);
    check(module.toLowerCase() + ".no-1arg",
        hasNoApplyShapes(calls, indy, "applyRef", "applyWord"),
        String.valueOf(calls) + " indy=" + indy);
  }

  private static final class CalleeProbe extends Code {
    static final Object SENTINEL = new Object();
    Object seen0;
    Object seen1;

    @Override
    public int run(int label, Fiber f) {
      seen0 = f.r[0];
      seen1 = f.r[1];
      f.r[0] = SENTINEL;
      for (int i = 1; i < f.r.length; i++) {
        f.r[i] = null;
      }
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("probe");
    }
  }

  private static Fiber freshFiber() {
    return new Fiber(1000, 1 << 20, true);
  }

  private static Info applyFun(String name, int words, int refs, int arity) {
    return Info.blockWithFormal(new CalleeProbe(), 0, Abi.FUNCTION, name, words, refs, arity,
        0, 0);
  }

  private static void applyTwoArgRuntime() {
    // Exact saturation installs both lanes and enters (all four signatures).
    {
      Pap pap = Pap.ofFunction(applyFun("w7-rr-sat", 0, 2, 2));
      Fiber f = freshFiber();
      int st = Apply.applyRR(f, pap, "a", "b");
      check("apply.rr-sat", st == Abi.CONTINUE && f.next != null
          && "a".equals(f.r[0]) && "b".equals(f.r[1]), "status=" + st);
    }
    {
      Pap pap = Pap.ofFunction(applyFun("w7-rw-sat", 1, 1, 2));
      Fiber f = freshFiber();
      int st = Apply.applyRW(f, pap, "a", 7L);
      check("apply.rw-sat", st == Abi.CONTINUE && "a".equals(f.r[0]) && f.w[0] == 7L,
          "status=" + st);
    }
    {
      Pap pap = Pap.ofFunction(applyFun("w7-wr-sat", 1, 1, 2));
      Fiber f = freshFiber();
      int st = Apply.applyWR(f, pap, 7L, "b");
      check("apply.wr-sat", st == Abi.CONTINUE && f.w[0] == 7L && "b".equals(f.r[0]),
          "status=" + st);
    }
    {
      Pap pap = Pap.ofFunction(applyFun("w7-ww-sat", 2, 0, 2));
      Fiber f = freshFiber();
      int st = Apply.applyWW(f, pap, 7L, 9L);
      check("apply.ww-sat", st == Abi.CONTINUE && f.w[0] == 7L && f.w[1] == 9L,
          "status=" + st);
    }
    // Undersaturation (arity 3) folds both arguments into one PAP.
    {
      Pap pap = Pap.ofFunction(applyFun("w7-rw-under", 1, 2, 3));
      Fiber f = freshFiber();
      int st = Apply.applyRW(f, pap, "a", 7L);
      // Lane-polymorphic readers: Pap.adopt returns flat shapes (W1R1 here)
      // whose arrayRefsOrNull/arrayWordsOrNull are the shared EMPTY
      // singletons; refAt/wordAt observe captures on flat and N paps alike.
      boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap p && p.arityLeft == 1
          && p.refCount() == 1 && p.wordCount() == 1
          && "a".equals(p.refAt(0)) && p.wordAt(0) == 7L;
      check("apply.rw-under", ok, "status=" + st + " r0=" + f.r[0]);
    }
    // Oversaturation (arity 1) pushes the second argument's frame.
    {
      Pap pap = Pap.ofFunction(applyFun("w7-rr-over", 0, 2, 1));
      Fiber f = freshFiber();
      int st = Apply.applyRR(f, pap, "a", "b");
      check("apply.rr-over", st == Abi.CONTINUE && "a".equals(f.r[0])
          && f.topInfo() == ApplyFrame.ref(), "status=" + st);
    }
    // Thunk callees push both frames and ENTER.
    {
      Thunk t = new Thunk(Info.block(new CalleeProbe(), 0, Abi.THUNK, "w7-thunk", 0, 0, 0, 0));
      Fiber f = freshFiber();
      int st = Apply.applyRR(f, t, "a", "b");
      check("apply.rr-thunk", st == Abi.ENTER && f.r[0] == t
          && f.topInfo() == ApplyFrame.ref(), "status=" + st);
    }
  }

  // ------------------------------------------------- void apply discipline

  private static void voidApplyNoMisroute() throws Exception {
    // Wave32B: [REF, VOID] rides one head applyRefVoid indy (bootstrapRV);
    // the void step rides the transfer itself, so no marker-only void frame
    // is pushed, and the apply never routes through applyRR..WW.
    String module = "W7AppVoid";
    List<Object> formals = List.of(formal("f", List.of("lifted")),
        formal("x", List.of("lifted")), formal("s", List.of()));
    Object body = app(lid("f"), List.of(var("x"), var("s")));
    Map<String, Object> doc = document(module,
        List.of(topBind(module, "go", formals, body, List.of("lifted"))), List.of());
    Path work = Files.createTempDirectory("w7-appvoid-");
    Map<String, byte[]> files = compile(work, module, doc);
    byte[] bytes = classBytes(files, module);
    verifyClass("appvoid", bytes);
    new Loader(classesOnly(files)).verify("hs/main/" + module, "hs/main/" + module);
    List<String> calls = applyCalls(bytes, "ghcjvm/rts/Apply");
    List<String> indy = indyApplyCalls(bytes);
    List<String> bsms = indyBootstrapNames(bytes);
    check("appvoid.head-ref", hasApplyShape(calls, indy, bsms, "applyRefVoid", "bootstrapRV"),
        String.valueOf(calls) + " indy=" + indy + " bsm=" + bsms);
    check("appvoid.no-2arg",
        hasNoApplyShapes(calls, indy, "applyRR", "applyRW", "applyWR", "applyWW"),
        String.valueOf(calls) + " indy=" + indy);
    List<String> frames = applyCalls(bytes, "ghcjvm/rts/ApplyFrame");
    check("appvoid.void-frame", frames.isEmpty(), String.valueOf(frames));
  }

  // ------------------------------------------------- quota under constant charge

  private static void quotaUnderConstantCharge() throws Exception {
    String module = "W7Quota";
    List<String> fields = List.of("lifted", "lifted", "int", "int", "lifted");
    List<Object> formals = List.of(formal("r1", List.of("lifted")),
        formal("r2", List.of("lifted")), formal("w1", List.of("int")),
        formal("w2", List.of("int")), formal("r3", List.of("lifted")), formal("s", List.of()));
    Object body = kone(module, "T",
        List.of(var("r1"), var("r2"), var("w1"), var("w2"), var("r3")));
    Map<String, Object> doc = document(module,
        List.of(topBind(module, "entry", formals, body, List.of("lifted"))),
        List.of(constructor(module, "T", fields)));
    Path work = Files.createTempDirectory("w7-quota-");
    Map<String, byte[]> files = compile(work, module, doc);
    byte[] bytes = classBytes(files, module);
    verifyClass("quota", bytes);
    new Loader(classesOnly(files)).verify("hs/main/" + module, "hs/main/" + module);
    Info entry = new Linker(files).link(module, "entry", formals.size(),
        List.of("lifted", "lifted", "int", "int", "lifted"), List.of("lifted"));
    Object o1 = new Object();
    Object o2 = new Object();
    Object o3 = new Object();
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.allocLimitEnabled = true;
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = o1;
    f.r[1] = o2;
    f.r[2] = o3;
    f.w[0] = 41L;
    f.w[1] = 42L;
    f.next = entry;
    int status = Dispatcher.run(f);
    // The 48-byte charge drives the counter negative, so the limit path fires:
    // it resets the counter to the 300 KiB refill and raises the limit
    // exception, which is uncaught here and surfaces as FAULT.
    check("quota.raises", status == Abi.FAULT, "status=" + status);
    check("quota.refill", f.allocCounter.get() == 300L * 1024L,
        "counter=" + f.allocCounter.get());
    boolean limit = f.raised != null && HsException.USER.equals(f.raised.tag())
        && f.raised.payload() == ghcjvm.rts.RtsExceptions.allocationLimitExceeded();
    check("quota.limit-exception", limit, "raised=" + f.raised);
  }

  // ------------------------------------------------- foreign lowering decision

  private static void foreignLoweringUntouched() {
    // rts_getThreadId on a non-ThreadId value returns 0 instead of throwing:
    // a direct ((ThreadId) a0).id field read would not match.
    Object tidFallback = ghcjvm.rts.MallocOps.invokeForeign("rts_getThreadId",
        "unlifted->int64", new Object[] {new Object()});
    check("foreign.tid-fallback", Long.valueOf(0L).equals(tidFallback),
        String.valueOf(tidFallback));
    // cmp_thread on non-ThreadId values compares zeros instead of throwing.
    Object cmpFallback = ghcjvm.rts.MallocOps.invokeForeign("cmp_thread",
        "unlifted,unlifted->int64", new Object[] {new Object(), new Object()});
    check("foreign.cmp-fallback", Long.valueOf(0L).equals(cmpFallback),
        String.valueOf(cmpFallback));
    // Signed ordering (Long.compare, not Long.compareUnsigned) is the pinned
    // semantic a direct Integer.compareUnsigned emission would violate.
    check("foreign.signed", Long.compare(-1L, 1L) < 0 && Long.compareUnsigned(-1L, 1L) > 0,
        "compare semantics shifted");
    // Direct unboxed MallocOps fast helpers match invokeForeign across ThreadId, Fiber, and non-ThreadId.
    ghcjvm.rts.Scheduler s = new ghcjvm.rts.Scheduler(1);
    Fiber f0 = s.newFiber(0);
    Fiber f1 = s.newFiber(0);
    ghcjvm.rts.ThreadId t1 = ghcjvm.rts.ThreadId.forFiber(f0);
    ghcjvm.rts.ThreadId t2 = ghcjvm.rts.ThreadId.forFiber(f1);
    check("foreign.fast-tid-pos",
        ghcjvm.rts.MallocOps.rtsGetThreadIdFast(t1) == 1L
            && ghcjvm.rts.MallocOps.rtsGetThreadIdFast(t2) == 2L
            && ghcjvm.rts.MallocOps.rtsGetThreadIdFast(f1) == 2L
            && ghcjvm.rts.MallocOps.rtsGetThreadIdFast(new Object()) == 0L
            && ghcjvm.rts.MallocOps.rtsGetThreadIdFast(null) == 0L,
        "rtsGetThreadIdFast parity");
    check("foreign.fast-cmp-pos-neg",
        ghcjvm.rts.MallocOps.cmpThreadFast(t1, t2) == -1L
            && ghcjvm.rts.MallocOps.cmpThreadFast(t2, t1) == 1L
            && ghcjvm.rts.MallocOps.cmpThreadFast(t1, t1) == 0L
            && ghcjvm.rts.MallocOps.cmpThreadFast(new Object(), null) == 0L,
        "cmpThreadFast parity");
    check("foreign.fast-eq-pos-neg",
        ghcjvm.rts.MallocOps.eqThreadFast(t1, t1) == 1L
            && ghcjvm.rts.MallocOps.eqThreadFast(t1, t2) == 0L
            && ghcjvm.rts.MallocOps.eqThreadFast(new Object(), null) == 1L,
        "eqThreadFast parity");
  }

  // ------------------------------------------------- new-shape RTS seam legs

  /**
   * Drives {@link MVar.AtomicSelectCont} through the dispatcher exactly as
   * production does (continuation on the stack, evaluated record in
   * {@code r[0]}): every new flat shape selects reference field 0, and a
   * word-only value faults with the atomic-selector diagnostic.
   */
  private static RunOutcome runSelect(Con rec) {
    Fiber f = new Fiber(1000, 64, true);
    f.pushInfo(Stop.frame(0, 1));
    f.pushInfo(MutVar.AtomicSelectCont.SEL_CONT);
    f.r[0] = rec;
    f.next = MutVar.AtomicSelectCont.SEL_CONT;
    int status = Dispatcher.run(f);
    return new RunOutcome(f.r[0], f, status);
  }

  private static void selectContNewShapes() {
    // Tail-entered fields must be closures (production enters the selected
    // field under the update), so the lanes carry evaluated leaves.
    Info leafInfo = Info.constructor("W7.SelLeaf", 1, new byte[] {Abi.REP_INT});
    Con a = Con.make(leafInfo, new long[] {1L}, new Object[0]);
    Con b = Con.make(leafInfo, new long[] {2L}, new Object[0]);
    Con c = Con.make(leafInfo, new long[] {3L}, new Object[0]);
    Con d = Con.make(leafInfo, new long[] {4L}, new Object[0]);
    Con[] records = {
        Con.ofRef3(11, a, b, c),
        Con.ofRef4(12, a, b, c, d),
        Con.ofRef2Word1(13, a, b, 5L),
        Con.ofWord2Ref1(14, 1L, 2L, a),
        Con.ofWord2Ref2(15, 1L, 2L, a, b),
        Con.ofWord2Ref3(16, 1L, 2L, a, b, c),
        Con.ofRef2(17, a, b),
    };
    String[] names = {"r3", "r4", "w1r2", "w2r1", "w2r2", "w2r3", "r2-control"};
    for (int i = 0; i < records.length; i++) {
      RunOutcome out = runSelect(records[i]);
      check("select." + names[i],
          out.status == Abi.DONE && out.value == a,
          "status=" + out.status + " value=" + out.value);
    }
    Info wInfo = Info.constructor("W7.SelW", 1, new byte[] {Abi.REP_INT});
    RunOutcome worded = runSelect(new Con.W1(wInfo, 9L));
    check("select.word-refuses", worded.status == Abi.FAULT
        && worded.fiber.faultMessage() != null
        && worded.fiber.faultMessage().contains("atomic selector"),
        "status=" + worded.status + " fault=" + worded.fiber.faultMessage());
  }

  private static Info copyCon(String name, String[] sems) {
    byte[] lanes = new byte[sems.length];
    for (int i = 0; i < sems.length; i++) {
      lanes[i] = switch (sems[i]) {
        case "lifted" -> Abi.REP_REF;
        case "int" -> Abi.REP_INT;
        default -> throw new IllegalArgumentException(sems[i]);
      };
    }
    return Info.constructor(name, 1, lanes, sems);
  }

  /**
   * {@code compact#} round-trips through {@link CompactCopySession} on the
   * new flat shapes: each copy is fresh, keeps its shape class and payload,
   * and joins the region; a storage array that disagrees with its
   * descriptor refuses loudly.
   */
  private static void compactCopyNewShapes() {
    Object region = CompactRegionOps.newRegion(0);
    new CompactGraphStorage(region);
    Info leafInfo = copyCon("W7.CopyLeaf", new String[] {"int"});
    Con leaf = Con.make(leafInfo, new long[] {7L}, new Object[0]);
    record CopyCase(String name, Con root, Class<?> shape) {}
    CopyCase[] cases = {
        new CopyCase("r3",
            Con.make(copyCon("W7.CopyR3", new String[] {"lifted", "lifted", "lifted"}),
                new long[0], new Object[] {leaf, leaf, leaf}),
            Con.R3.class),
        new CopyCase("r4",
            Con.make(copyCon("W7.CopyR4",
                new String[] {"lifted", "lifted", "lifted", "lifted"}),
                new long[0], new Object[] {leaf, leaf, leaf, leaf}),
            Con.R4.class),
        new CopyCase("w1r2",
            Con.make(copyCon("W7.CopyW1R2", new String[] {"int", "lifted", "lifted"}),
                new long[] {5L}, new Object[] {leaf, leaf}),
            Con.W1R2.class),
        new CopyCase("w2r1",
            Con.make(copyCon("W7.CopyW2R1", new String[] {"int", "int", "lifted"}),
                new long[] {1L, 2L}, new Object[] {leaf}),
            Con.W2R1.class),
        new CopyCase("w2r2",
            Con.make(copyCon("W7.CopyW2R2",
                new String[] {"int", "int", "lifted", "lifted"}),
                new long[] {3L, 4L}, new Object[] {leaf, leaf}),
            Con.W2R2.class),
        new CopyCase("w2r3",
            Con.make(copyCon("W7.CopyW2R3",
                new String[] {"int", "int", "lifted", "lifted", "lifted"}),
                new long[] {6L, 7L}, new Object[] {leaf, leaf, leaf}),
            Con.W2R3.class),
    };
    for (CopyCase cc : cases) {
      Fiber f = new Fiber(1000, 1 << 20, true);
      int status =
          CompactGraphOps.copyInto(f, region, cc.root(), CompactGraphOps.FLAG_SHARING);
      boolean admitted = status == Abi.RETURN && cc.shape().isInstance(f.r[0]) && f.r[0] != cc.root();
      boolean payload = false;
      if (admitted) {
        Con copy = (Con) f.r[0];
        payload = copy.wordCount() == cc.root().wordCount()
            && copy.refCount() == cc.root().refCount();
        for (int i = 0; payload && i < copy.wordCount(); i++) {
          payload = copy.word(i) == cc.root().word(i);
        }
        for (int i = 0; payload && i < copy.refCount(); i++) {
          Object child = Thunk.derefLinkHolder(copy.ref(i));
          payload = child instanceof Con l && l.wordCount() == 1 && l.word(0) == 7L
              && CompactGraphOps.regionOf(child) == region;
        }
        payload = payload && CompactGraphOps.regionOf(copy) == region;
      }
      check("compact." + cc.name(), admitted && payload,
          "status=" + status + " value=" + f.r[0]);
    }
    // Storage disagreeing with the descriptor refuses (the readFields leg).
    Info threeRefs = copyCon("W7.CopyDisagree",
        new String[] {"lifted", "lifted", "lifted"});
    Con disagree = new Con.R2(threeRefs, leaf, leaf);
    Fiber g = new Fiber(1000, 1 << 20, true);
    int refused = CompactGraphOps.copyInto(g, region, disagree, CompactGraphOps.FLAG_SHARING);
    check("compact.descriptor-disagrees-refuses", refused == Abi.FAULT
        && g.faultMessage() != null
        && g.faultMessage().contains("descriptor disagrees with storage"),
        "status=" + refused + " fault=" + g.faultMessage());
  }

  private static void assertUnpackFault(String name, Con value, String needle) {
    Fiber f = new Fiber(1000, 64, true);
    int status = UnpackClosureOps.unpack(f, value);
    check(name + ".status", status == Abi.FAULT, "status=" + status);
    check(name + ".needle",
        f.faultMessage() != null && f.faultMessage().contains(needle),
        String.valueOf(f.faultMessage()));
  }

  /**
   * {@code unpackClosure#} on the new flat shapes: every one carries
   * reference fields, so each refuses with the ref-lane diagnostic (never
   * "unknown Con shape"); a word-shape/extent disagreement refuses too.
   */
  private static void unpackNewShapes() {
    Info oneWord = copyCon("W7.U1", new String[] {"int"});
    Info twoWord = copyCon("W7.U2", new String[] {"int", "int"});
    Object p = new Object();
    assertUnpackFault("unpack.r3", new Con.R3(oneWord, p, p, p),
        "shape carries reference field(s)");
    assertUnpackFault("unpack.r4", new Con.R4(oneWord, p, p, p, p),
        "shape carries reference field(s)");
    assertUnpackFault("unpack.w1r2", new Con.W1R2(oneWord, 1L, p, p),
        "shape carries reference field(s)");
    assertUnpackFault("unpack.w2r1", new Con.W2R1(twoWord, 1L, 2L, p),
        "shape carries reference field(s)");
    assertUnpackFault("unpack.w2r2", new Con.W2R2(twoWord, 1L, 2L, p, p),
        "shape carries reference field(s)");
    assertUnpackFault("unpack.w2r3", new Con.W2R3(twoWord, 1L, 2L, p, p, p),
        "shape carries reference field(s)");
    Info threeWord = copyCon("W7.U3", new String[] {"int", "int", "int"});
    assertUnpackFault("unpack.w2-extent", new Con.W2(threeWord, 1L, 2L),
        "shape/extent mismatch");
    assertUnpackFault("unpack.conn-short",
        new Con.ConN(threeWord, new long[] {1L, 2L}, new Object[0]),
        "carries fewer");
  }

  // ------------------------------------------------- linker static-shape legs

  private static Map<String, Object> xsId(String module, String name) {
    return Map.of("entity", "binding", "module", module, "name", name, "ns", "v", "unit", "main");
  }

  private static Map<String, Object> xsConId(String module, String name) {
    return Map.of("entity", "constructor", "module", module, "name", name, "ns", "d", "unit", "main");
  }

  private static Map<String, Object> xsFunction(String module, String name, List<Object> refs) {
    return Map.of("id", xsId(module, name), "refs", refs, "kind", "function", "label", 0,
        "arity", 1, "arg_reps", List.of("int"), "result_reps", List.of("int"));
  }

  private static byte[] xsManifest(String module, List<Object> bindings, List<Object> statics,
      List<Object> constructors, List<Object> staticDefs, String className) {
    return Json.render(Map.ofEntries(Map.entry("format", "ghc-jvm-link"), Map.entry("version", 2),
        Map.entry("rts_abi", Abi.RTS_ABI), Map.entry("unit", "main"), Map.entry("module", module),
        Map.entry("class", className), Map.entry("bindings", bindings), Map.entry("imports", List.of()),
        Map.entry("statics", statics), Map.entry("constructors", constructors),
        Map.entry("static_defs", staticDefs))).getBytes(StandardCharsets.UTF_8);
  }

  private static final MethodTypeDesc XS_STUB_INFO_BLOCK_WITH_FORMAL =
      MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Info"),
          ClassDesc.of("ghcjvm.rts.Code"), ConstantDescs.CD_int, ConstantDescs.CD_int,
          ConstantDescs.CD_String, ConstantDescs.CD_int, ConstantDescs.CD_int,
          ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int);

  /** A generated class with the linker's constructor shape, as in XsFillCheck. */
  private static byte[] xsModule(String name) {
    ClassDesc self = ClassDesc.ofInternalName(name);
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
        ConstantDescs.CD_Object.arrayType(), info.arrayType());
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.return_();
      });
      clb.withMethodBody("run",
          MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int,
              ClassDesc.of("ghcjvm.rts.Fiber")),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.ldc(Abi.DONE);
            cb.ireturn();
          });
      clb.withMethodBody("info", MethodTypeDesc.of(info, ConstantDescs.CD_int),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.aload(0);
            cb.iload(1);
            cb.ldc(Abi.FUNCTION);
            cb.ldc(name);
            cb.iconst_0();
            cb.iconst_0();
            cb.iconst_1();
            cb.iconst_0();
            cb.iconst_0();
            cb.invokestatic(ClassDesc.of("ghcjvm.rts.Info"), "blockWithFormal",
                XS_STUB_INFO_BLOCK_WITH_FORMAL);
            cb.areturn();
          });
    });
  }

  private static Map<String, Object> xsWordArg(long v) {
    return Map.of("word", String.valueOf(v));
  }

  private static Map<String, Object> xsStaticArg(String module, String name) {
    return Map.of("static", xsId(module, name), "kind", "binding");
  }

  private static Map<String, Object> xsCon(String module, String name, List<String> fieldReps) {
    return Map.of("id", xsConId(module, name), "tag", 1, "field_reps", fieldReps);
  }

  /** Reference fields of a constructor in field order, for every shape. */
  private static List<Object> xsRefs(Con c) {
    List<Object> out = new ArrayList<>();
    for (int i = 0; i < c.refCount(); i++) {
      out.add(c.ref(i));
    }
    return out;
  }

  /**
   * Static cyclic constructors on the new flat shapes: one admitted
   * two-cycle per shape in a single module. Every holder must publish to
   * its own member's {@code Con}, and every reference must resolve to its
   * cycle member.
   */
  private static void linkerStaticNewShapes() throws Exception {
    record Pair(String s, String t, String con, List<String> reps,
        List<Object> sArgs, List<Object> tArgs, Class<?> shape) {}
    List<Pair> pairs = List.of(
        new Pair("s3", "t3", "K3", List.of("lifted", "lifted", "lifted"),
            List.of(xsStaticArg("A", "t3"), xsStaticArg("A", "t3"), xsStaticArg("A", "t3")),
            List.of(xsStaticArg("A", "s3"), xsStaticArg("A", "s3"), xsStaticArg("A", "s3")),
            Con.R3.class),
        new Pair("s4", "t4", "K4", List.of("lifted", "lifted", "lifted", "lifted"),
            List.of(xsStaticArg("A", "t4"), xsStaticArg("A", "t4"), xsStaticArg("A", "t4"),
                xsStaticArg("A", "t4")),
            List.of(xsStaticArg("A", "s4"), xsStaticArg("A", "s4"), xsStaticArg("A", "s4"),
                xsStaticArg("A", "s4")),
            Con.R4.class),
        new Pair("s12", "t12", "K12", List.of("int", "lifted", "lifted"),
            List.of(xsWordArg(11), xsStaticArg("A", "t12"), xsStaticArg("A", "t12")),
            List.of(xsWordArg(22), xsStaticArg("A", "s12"), xsStaticArg("A", "s12")),
            Con.W1R2.class),
        new Pair("s21", "t21", "K21", List.of("int", "int", "lifted"),
            List.of(xsWordArg(1), xsWordArg(2), xsStaticArg("A", "t21")),
            List.of(xsWordArg(3), xsWordArg(4), xsStaticArg("A", "s21")),
            Con.W2R1.class),
        new Pair("s22", "t22", "K22", List.of("int", "int", "lifted", "lifted"),
            List.of(xsWordArg(1), xsWordArg(2), xsStaticArg("A", "t22"), xsStaticArg("A", "t22")),
            List.of(xsWordArg(3), xsWordArg(4), xsStaticArg("A", "s22"), xsStaticArg("A", "s22")),
            Con.W2R2.class),
        new Pair("s23", "t23", "K23",
            List.of("int", "int", "lifted", "lifted", "lifted"),
            List.of(xsWordArg(1), xsWordArg(2), xsStaticArg("A", "t23"), xsStaticArg("A", "t23"),
                xsStaticArg("A", "t23")),
            List.of(xsWordArg(3), xsWordArg(4), xsStaticArg("A", "s23"), xsStaticArg("A", "s23"),
                xsStaticArg("A", "s23")),
            Con.W2R3.class));
    List<Object> bindings = new ArrayList<>();
    List<Object> statics = new ArrayList<>();
    List<Object> constructors = new ArrayList<>();
    List<Object> defs = new ArrayList<>();
    List<Object> entryRefs = new ArrayList<>();
    for (Pair p : pairs) {
      bindings.add(Map.of("id", xsId("A", p.s()), "refs", List.of(xsId("A", p.t())),
          "kind", "static"));
      bindings.add(Map.of("id", xsId("A", p.t()), "refs", List.of(xsId("A", p.s())),
          "kind", "static"));
      statics.add(Map.of("id", xsId("A", p.s()), "kind", "binding"));
      statics.add(Map.of("id", xsId("A", p.t()), "kind", "binding"));
      constructors.add(xsCon("A", p.con(), p.reps()));
      defs.add(Map.of("id", xsId("A", p.s()), "con", xsConId("A", p.con()), "args", p.sArgs()));
      defs.add(Map.of("id", xsId("A", p.t()), "con", xsConId("A", p.con()), "args", p.tArgs()));
      entryRefs.add(xsId("A", p.s()));
    }
    bindings.add(0, xsFunction("A", "entry", entryRefs));
    Map<String, byte[]> jar = new LinkedHashMap<>();
    jar.put("hs/main/A.class", xsModule("hs/main/A"));
    jar.put("hs/main/A.link.json",
        xsManifest("A", bindings, statics, constructors, defs, "hs/main/A"));
    Linker linker = new Linker(jar);
    Info entry;
    try {
      entry = linker.link("A", "entry", 1, List.of("int"), List.of("int"));
    } catch (Linker.Refused | Loader.Rejected | Json.Refused | RuntimeException e) {
      check("xslink.new-shapes-link", false, String.valueOf(e));
      return;
    }
    check("xslink.new-shapes-link", entry != null, "null entry");
    Field valuesField = Linker.class.getDeclaredField("staticValues");
    valuesField.setAccessible(true);
    @SuppressWarnings("unchecked")
    Map<String, Object> values = (Map<String, Object>) valuesField.get(linker);
    boolean shapesOk = true;
    String shapeDetail = "";
    for (Pair p : pairs) {
      for (String member : List.of(p.s(), p.t())) {
        Object v = values.get(Json.render(xsId("A", member)));
        if (!p.shape().isInstance(v)) {
          shapesOk = false;
          shapeDetail = member + "=" + (v == null ? "null" : v.getClass().getName());
        }
      }
    }
    check("xslink.new-shapes-classes", shapesOk, shapeDetail);
    if (!shapesOk) {
      return;
    }
    boolean published = true;
    String publishedDetail = "";
    for (Pair p : pairs) {
      for (String member : List.of(p.s(), p.t())) {
        for (Object ref : xsRefs((Con) values.get(Json.render(xsId("A", member))))) {
          if (ref instanceof Thunk h && Thunk.isLinkHolder(h)
              && (h.stateAcquire() != Thunk.INDIRECTION || !(h.payload() instanceof Con))) {
            published = false;
            publishedDetail = "unpublished holder in " + member;
          }
        }
      }
    }
    check("xslink.new-shapes-published", published, publishedDetail);
    boolean members = true;
    String memberDetail = "";
    for (Pair p : pairs) {
      Object sVal = values.get(Json.render(xsId("A", p.s())));
      Object tVal = values.get(Json.render(xsId("A", p.t())));
      for (Object ref : xsRefs((Con) sVal)) {
        Object resolved = ref instanceof Thunk h && Thunk.isLinkHolder(h) ? h.payload() : ref;
        if (resolved != tVal) {
          members = false;
          memberDetail = p.s() + " strays";
        }
      }
      for (Object ref : xsRefs((Con) tVal)) {
        Object resolved = ref instanceof Thunk h && Thunk.isLinkHolder(h) ? h.payload() : ref;
        if (resolved != sVal) {
          members = false;
          memberDetail = p.t() + " strays";
        }
      }
    }
    check("xslink.new-shapes-members", members, memberDetail);
  }

  // ------------------------------------------------- regression

  private static void regression() {
    // The Wave 6 flat-thunk mechanism pins intentionally assert the pre-W15
    // lazy Thunk factory shapes that optimistic evaluation mandatorily
    // eliminates, so they compile with the feature off (assertions
    // untouched); every other suite here runs with the default on.
    String prev = System.getProperty("ghcjvm.optimisticEval");
    int wave6;
    try {
      System.setProperty("ghcjvm.optimisticEval", "false");
      wave6 = Wave6FlatThunkCodegenCheck.run();
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.optimisticEval");
      } else {
        System.setProperty("ghcjvm.optimisticEval", prev);
      }
    }
    check("regression.wave6", wave6 == 0, "failures=" + wave6);
    int direct = DirectCallAndLoopPerfCheck.run();
    check("regression.direct", direct == 0, "failures=" + direct);
  }
}
