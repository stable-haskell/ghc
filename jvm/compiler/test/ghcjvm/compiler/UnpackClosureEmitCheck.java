// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HeapClosureOps;
import ghcjvm.rts.HsArray;
import ghcjvm.rts.Info;
import ghcjvm.rts.StackDecodeItbl;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassBuilder;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Instruction;
import java.lang.classfile.Label;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * The {@code unpackclosure} emit check: frozen {@code unpackClosure#}
 * handler shape, the guard battery, emitted-classfile call-shape
 * pins, and live tail/non-tail/fault execution through the
 * dispatcher.
 *
 * <p>The 1REF-&gt;3REF call shape is pinned twice: statically (exactly
 * one {@code invokestatic ghcjvm/rts/UnpackClosureOps.unpack
 * (Fiber;Object)I} per generated entry) and live (the pinned triple
 * on {@code r[0..2]} after {@code DONE}). FAULT dispatch is proven
 * live: RTS refusals surface as {@code FAULT} with their named
 * {@code REFUSED} diagnostic and preserved banks — never entered,
 * never a Java exception.
 *
 * <p>Positive carriers are exact-seam descriptors: the heap record is
 * attached with REAL {@link Linker}-rule outputs (pointer/payload
 * counts, pinned native type, canonical info-table image, zero-based
 * tag), never hand-faked counts. The Haskell differential fixture
 * lives read-only at {@code
 * tests/primops/fixtures/unpackclosure} (typecheck-only in this
 * slice; execution qualifies later behind the single heavy lease).
 *
 * <p>Modes: default (no arguments) pins the production {@link
 * UnpackClosureFamily} handler through test-local shapes plus real
 * emission and execution (green before coordinator registration);
 * {@code registered} proves live {@code Primops.spec} shape and
 * emitter identity (red until the coordinator-owned registration
 * lands — the failing-first leg).
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp
 * <compiler>:<rts>:<compiler-test>[:<unpack-seed>]
 * ghcjvm.compiler.UnpackClosureEmitCheck [registered]}. Live legs
 * need {@code ghcjvm.rts.UnpackClosureOps} on the classpath (the
 * normative RTS entry; at integration it ships in the RTS module).
 */
public final class UnpackClosureEmitCheck {
  private UnpackClosureEmitCheck() {}

  private static final UnpackClosureFamily FAMILY = new UnpackClosureFamily();
  private static final Handler HANDLER = FAMILY.handlers().get("unpackClosure#");
  private static final String OP = "unpackClosure#";
  private static final Ident CLOSURE = ident("closure");
  private static final Ident EXTRA = ident("extra");
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_BYTEARRAY = ClassDesc.of("ghcjvm.rts.ByteArray");
  private static final ClassDesc CD_HSARRAY = ClassDesc.of("ghcjvm.rts.HsArray");
  private static final ClassDesc CD_REFS = ConstantDescs.CD_Object.arrayType();
  private static final ClassDesc CD_WORDS = ConstantDescs.CD_long.arrayType();
  private static final List<Rep> TRIPLE =
      List.of(Rep.ADDR, Rep.UNLIFTED, Rep.UNLIFTED);
  private static final long SENTINEL_W = 0x5A5A5A5A5A5A5A5AL;
  private static final long WORD_INT = 7L;
  private static final long WORD_WORD = 0x0102030405060708L;
  private static final long WORD_DBL = Double.doubleToLongBits(-2.5);
  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("UnpackClosureEmitCheck: " + name);
    }
    checks++;
  }

  private static Ident ident(String name) {
    return new Ident(name, "value", null, null, "var", name, null, 0);
  }

  private static OpE operation(List<Arg> args, List<Rep> results) {
    return new OpE(new Op("primop", OP, null, null, null, null, null), args, results, null);
  }

  private static OpE operation() {
    return operation(List.of(new VarArg(CLOSURE)), TRIPLE);
  }

  private static void guards() {
    check("family id", FAMILY.id().equals("unpackclosure"));
    check("handler keys", FAMILY.handlers().keySet().equals(Set.of(OP)));
    check("emitter keys", FAMILY.emitters().keySet().equals(Set.of(OP)));
    check("codegen owned", FAMILY.codegenOwned().equals(Set.of(OP)));
    check("no control effects", FAMILY.controlEffects().isEmpty());
    check("handler present", HANDLER != null);
    Primops.Emitter emitter = FAMILY.emitters().get(OP);
    // Local Spec mirror: the exact row the integrator registers.
    Primops.Spec spec = new Primops.Spec(1, 3,
        List.of(Rep.LIFTED), TRIPLE, emitter);
    check("spec shape", spec.arity() == 1 && spec.results() == 3
        && spec.argSlots() == 1 && spec.resultSlots() == 3
        && spec.argIsRef(0)
        && spec.resultIsRef(0) && spec.resultIsRef(1) && spec.resultIsRef(2)
        && spec.argReps().equals(List.of(Rep.LIFTED))
        && spec.resultReps().equals(TRIPLE));
    try {
      emitter.emit(null, new int[] {4}, new int[] {5, 6, 7});
      throw new AssertionError("plain unpackClosure emitter accepted");
    } catch (IllegalStateException expected) {
      check("plain emitter refuses",
          expected.getMessage().contains("must be emitted by Codegen"));
    }
    try {
      FAMILY.handlers().put(OP, HANDLER);
      throw new AssertionError("mutable handler map");
    } catch (UnsupportedOperationException immutable) {
      checks++;
    }
    try {
      FAMILY.emitters().put(OP, emitter);
      throw new AssertionError("mutable emitter map");
    } catch (UnsupportedOperationException immutable) {
      checks++;
    }
  }

  private static Codegen codegen(String name) throws Admission.Inconsistent {
    Doc doc = new Doc("unpackclosure-test", name, List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  private static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    java.lang.reflect.Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  private static Codegen.Method method(Codegen cg, CodeBuilder cb, boolean closureRef) {
    Codegen.Method m = cg.new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
    m.locals.put(CLOSURE.key(), new Codegen.Local(4, closureRef));
    m.next = 5;
    return m;
  }

  private static void handlerGuards() throws Exception {
    Codegen cg = codegen("Guard");
    CodegenCtx ctx = context(cg);
    Codegen.Method m = method(cg, null, true);
    for (List<Arg> bad : List.of(List.<Arg>of(),
        List.<Arg>of(new VarArg(CLOSURE), new VarArg(EXTRA)))) {
      try {
        HANDLER.lower(operation(bad, TRIPLE), new Codegen.Tail(), m, ctx);
        throw new AssertionError("arity admitted: " + bad.size());
      } catch (Codegen.Failure expected) {
        check("arity refusal " + bad.size(),
            expected.getMessage().contains("one argument"));
      }
    }
    try {
      HANDLER.lower(operation(), new Codegen.Tail(), method(cg, null, false), ctx);
      throw new AssertionError("word-lane closure admitted");
    } catch (Codegen.Failure expected) {
      check("reference-lane refusal",
          expected.getMessage().contains("reference local"));
    }
  }

  private static Codegen.BlockSpec block(Codegen cg, int kind, String name)
      throws ReflectiveOperationException {
    Method newBlock = Codegen.class.getDeclaredMethod("newBlock", int.class, String.class);
    newBlock.setAccessible(true);
    return (Codegen.BlockSpec) newBlock.invoke(cg, kind, name);
  }

  private static void loadRef(CodeBuilder cb, int register, int local) {
    cb.aload(1);
    cb.getfield(CD_FIBER, "r", CD_REFS);
    cb.ldc(register);
    cb.aaload();
    cb.astore(local);
  }

  /**
   * Non-tail join over the delivered triple: {@code w[0] = 10000 *
   * (r0 != null) + len(r1) + 100 * len(r2)} (10032 for the {@code P}
   * carrier), proving all three references arrived with their pinned
   * types. The triple stays live in {@code r[0..2]} for the caller.
   */
  private static void joinBody(CodeBuilder cb) {
    cb.aload(1);
    cb.getfield(CD_FIBER, "r", CD_REFS);
    cb.ldc(0);
    cb.aaload();
    Label r0null = cb.newLabel();
    Label r0done = cb.newLabel();
    cb.ifnull(r0null);
    cb.ldc(10000L);
    cb.goto_(r0done);
    cb.labelBinding(r0null);
    cb.ldc(0L);
    cb.labelBinding(r0done);
    cb.lstore(4);
    cb.aload(1);
    cb.getfield(CD_FIBER, "r", CD_REFS);
    cb.ldc(1);
    cb.aaload();
    cb.checkcast(CD_BYTEARRAY);
    cb.invokevirtual(CD_BYTEARRAY, "length",
        java.lang.constant.MethodTypeDesc.of(ConstantDescs.CD_int));
    cb.i2l();
    cb.lload(4);
    cb.ladd();
    cb.lstore(4);
    cb.aload(1);
    cb.getfield(CD_FIBER, "r", CD_REFS);
    cb.ldc(2);
    cb.aaload();
    cb.checkcast(CD_HSARRAY);
    cb.invokevirtual(CD_HSARRAY, "length",
        java.lang.constant.MethodTypeDesc.of(ConstantDescs.CD_int));
    cb.i2l();
    cb.ldc(100L);
    cb.lmul();
    cb.lload(4);
    cb.ladd();
    cb.lstore(4);
    cb.aload(1);
    cb.getfield(CD_FIBER, "w", CD_WORDS);
    cb.iconst_0();
    cb.lload(4);
    cb.lastore();
    cb.ldc(Abi.RETURN);
    cb.ireturn();
  }

  private record Generated(Code code) {}

  private static Generated emit(boolean tail) throws Exception {
    String module = tail ? "UnpackClosureTail" : "UnpackClosureNonTail";
    Codegen cg = codegen(module);
    CodegenCtx ctx = context(cg);
    Codegen.BlockSpec entry = block(cg, Abi.FUNCTION, "local " + module);
    entry.wordArgs = 0;
    entry.refArgs = 1;
    entry.formalArity = 1;
    Codegen.Cont continuation;
    if (tail) {
      continuation = new Codegen.Tail();
    } else {
      Codegen.BlockSpec outer = block(cg, Abi.JOIN, "post-unpack continuation");
      outer.wordArgs = 0;
      outer.refArgs = 3;
      outer.body = UnpackClosureEmitCheck::joinBody;
      continuation = new Codegen.ToBlock(outer.label, List.of(), TRIPLE);
    }
    entry.body = cb -> {
      loadRef(cb, 0, 4);
      try {
        HANDLER.lower(operation(), continuation, method(cg, cb, true), ctx);
      } catch (Codegen.Failure failure) {
        throw new IllegalStateException(failure);
      }
    };
    Method build = Codegen.class.getDeclaredMethod("buildClass", ClassBuilder.class);
    build.setAccessible(true);
    byte[] bytes = ClassFile.of()
        .build(ClassDesc.ofInternalName(Codegen.classNameOf("unpackclosure-test", module)), clb -> {
          try {
            build.invoke(cg, clb);
          } catch (IllegalAccessException | InvocationTargetException failed) {
            throw new IllegalStateException(failed);
          }
        });
    ProbeLoader loader = new ProbeLoader();
    Class<?> generated = loader.define(bytes);
    var errors = ClassFile.of(ClassFile.ClassHierarchyResolverOption
        .of(ClassHierarchyResolver.ofClassLoading(loader))).verify(bytes);
    check("generated classfile verifies " + tail, errors.isEmpty());
    List<InvokeInstruction> calls = ClassFile.of().parse(bytes).methods().stream()
        .flatMap(mm -> mm.code().stream()).flatMap(c -> c.elementStream())
        .filter(Instruction.class::isInstance).filter(InvokeInstruction.class::isInstance)
        .map(InvokeInstruction.class::cast)
        .filter(call -> call.method().owner().asInternalName().equals("ghcjvm/rts/UnpackClosureOps"))
        .toList();
    check("one exact helper invocation " + tail, calls.size() == 1
        && calls.getFirst().opcode() == Opcode.INVOKESTATIC
        && calls.getFirst().method().name().stringValue().equals("unpack")
        && calls.getFirst().method().type().stringValue()
            .equals("(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"));
    return new Generated((Code) generated.getConstructor(Info[].class, Object[].class, Info[].class)
        .newInstance(new Info[0], new Object[0], new Info[0]));
  }

  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() {
      super(UnpackClosureEmitCheck.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  /**
   * Attach the heap record to one manifest descriptor EXACTLY as the
   * {@link ghcjvm.rts.Linker} does: pointer/payload counts and field
   * offsets from the pinned size rule, the pinned native constructor
   * type, the canonical info-table image from the shared registry,
   * and the zero-based tag. Every member is a REAL seam output —
   * never hand-faked counts. Package-private seam members are
   * reached by reflection; fails loud when the shape cannot carry a
   * record.
   */
  private static void linkExact(Info info) throws Exception {
    int ptrs = 0;
    int fields = info.fieldCount();
    for (int i = 0; i < fields; i++) {
      if (info.fieldIsClosure(i)) {
        ptrs++;
      }
    }
    int payloadWords = HeapClosureOps.constructorSizeWords(info) - HeapClosureOps.HEADER_WORDS;
    int nonptrWords = payloadWords - ptrs;
    Method offsetsMethod =
        HeapClosureOps.class.getDeclaredMethod("fieldOffsets", Info.class);
    offsetsMethod.setAccessible(true);
    int[] offsets;
    try {
      offsets = (int[]) offsetsMethod.invoke(null, info);
    } catch (InvocationTargetException failed) {
      throw new AssertionError(
          "UnpackClosureEmitCheck: exact heap offsets refused: " + failed.getCause());
    }
    int nativeType = Info.constrNativeType(ptrs, nonptrWords);
    int zeroTag = info.tag - 1;
    Method imageMethod = StackDecodeItbl.class.getDeclaredMethod("imageForConstructor",
        Info.class, int.class, int.class, int.class, int.class);
    imageMethod.setAccessible(true);
    StackDecodeItbl.ImagePair image;
    try {
      image = (StackDecodeItbl.ImagePair) imageMethod.invoke(
          null, info, ptrs, nonptrWords, zeroTag, nativeType);
    } catch (InvocationTargetException failed) {
      throw new AssertionError(
          "UnpackClosureEmitCheck: exact heap image refused: " + failed.getCause());
    }
    Method attach =
        Info.class.getDeclaredMethod("attachHeapInfo", Info.HeapInfo.class);
    attach.setAccessible(true);
    try {
      attach.invoke(info, new Info.HeapInfo(
          image.structAddr, image.keyAddr, nativeType, zeroTag, ptrs, nonptrWords, offsets));
    } catch (InvocationTargetException failed) {
      throw new AssertionError(
          "UnpackClosureEmitCheck: heap attach refused: " + failed.getCause());
    }
  }

  /** The {@code P Int# Word# Double#} carrier with its exact heap record. */
  private record Carrier(Info info, Con con) {}

  private static final long[] P_WORDS = new long[] {WORD_INT, WORD_WORD, WORD_DBL};
  private static final long[] N_WORDS =
      new long[] {WORD_INT, WORD_WORD, WORD_DBL, WORD_INT, WORD_WORD};

  private static Carrier pCarrier() throws Exception {
    Info info = Info.constructor("UC.P", 1,
        new byte[] {Abi.REP_INT, Abi.REP_WORD, Abi.REP_DOUBLE},
        new String[] {"int", "word", "double"});
    linkExact(info);
    Con con = Con.make(info, P_WORDS.clone(), new Object[0]);
    // Regression (darwin-5 job-0085): the Wave 21/25 flat-shape cliff
    // selects the specialized W3 carrier for 3W/0R (ConN when this check
    // was written). Production UnpackClosureOps.shapeWords serves W3 on
    // its own branch, so this carrier exercises that real path; pin the
    // selection exactly so future shape drift fails loud.
    check("p selects the W3 production shape", con instanceof Con.W3);
    check("p word extent", con.wordCount() == 3 && con.refCount() == 0);
    check("p word payload",
        con.word(0) == WORD_INT && con.word(1) == WORD_WORD && con.word(2) == WORD_DBL);
    return new Carrier(info, con);
  }

  /**
   * Positive: a payload wider than every cliff shape (5W/0R) still
   * selects the generic {@code ConN}, so the {@code ConN} branch of
   * {@code UnpackClosureOps.shapeWords} stays covered now that the
   * 3-word carrier exercises {@code W3}.
   */
  private static Carrier nCarrier() throws Exception {
    Info info = Info.constructor("UC.N5", 1,
        new byte[] {Abi.REP_INT, Abi.REP_INT, Abi.REP_INT, Abi.REP_INT, Abi.REP_INT},
        new String[] {"w0", "w1", "w2", "w3", "w4"});
    linkExact(info);
    Con con = Con.make(info, N_WORDS.clone(), new Object[0]);
    check("n is ConN", con instanceof Con.ConN);
    check("n word extent", con.wordCount() == 5 && con.refCount() == 0);
    check("n word payload",
        con.word(0) == WORD_INT && con.word(1) == WORD_WORD && con.word(2) == WORD_DBL
            && con.word(3) == WORD_INT && con.word(4) == WORD_WORD);
    return new Carrier(info, con);
  }

  private static void expectTriple(String name, Fiber f, Info info, long[] words) {
    check(name + " struct addr", f.r[0] instanceof Addr
        && f.r[0] == info.heapInfo().structAddr());
    check(name + " bytes carrier", f.r[1] instanceof ByteArray);
    ByteArray bytes = (ByteArray) f.r[1];
    check(name + " bytes length", bytes.length() == 8 + 8 * words.length);
    check(name + " bytes frozen", bytes.isFrozen());
    check(name + " header ordinal nonzero", bytes.readInt64(0) != 0);
    for (int i = 0; i < words.length; i++) {
      check(name + " word " + i, bytes.readInt64(8 + 8 * i) == words[i]);
    }
    check(name + " array carrier", f.r[2] instanceof HsArray);
    HsArray array = (HsArray) f.r[2];
    check(name + " array length", array.length() == 0);
    check(name + " array frozen", array.isFrozen());
  }

  private static void execution(boolean tail) throws Exception {
    execution("p", tail, pCarrier(), P_WORDS, 10032L);
  }

  /**
   * Positive generic-path leg: the {@code ConN} carrier unpacks through
   * the same emitted helper with its wider byte image. Join marker:
   * {@code 10000 + (8 + 8 * 5) + 100 * 0 = 10048}.
   */
  private static void genericPath() throws Exception {
    Carrier carrier = nCarrier();
    execution("n", true, carrier, N_WORDS, 10048L);
    execution("n", false, carrier, N_WORDS, 10048L);
  }

  private static void execution(String tag, boolean tail, Carrier carrier, long[] words,
      long joinMarker) throws Exception {
    Generated generated = emit(tail);
    Fiber f = new Fiber(1000, 1000, true);
    f.pushInfo(tail ? Stop.frame(0, 3) : Stop.frame(1, 3));
    f.r[0] = carrier.con();
    if (tail) {
      f.w[0] = SENTINEL_W;
    }
    f.next = generated.code().info(0);
    check("generated unpack returns DONE " + tag + " " + tail, Dispatcher.run(f) == Abi.DONE
        && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    expectTriple("generated unpack " + tag + " " + tail, f, carrier.info(), words);
    if (tail) {
      check("generated unpack word bank untouched " + tag, f.w[0] == SENTINEL_W);
    } else {
      check("generated unpack join marker " + tag, f.w[0] == joinMarker);
    }
  }

  private static void expectFault(String name, Generated generated, Object value, String needle) {
    Fiber f = new Fiber(1000, 1000, true);
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = value;
    f.next = generated.code().info(0);
    check(name + " status", Dispatcher.run(f) == Abi.FAULT
        && f.faultMessage() != null && f.faultMessage().contains("unpackClosure#")
        && f.faultMessage().contains("REFUSED")
        && f.faultMessage().contains(needle));
    check(name + " banks preserved", f.r[0] == value);
    // FAULT returns without entering the Stop frame, so only our pushed
    // Stop Info remains: the handler and RTS pushed nothing.
    check(name + " stack holds only Stop",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 1);
  }

  private static void faultLegs() throws Exception {
    Generated generated = emit(true);
    Object foreign = new Object();
    expectFault("non-constructor faults", generated, foreign, "non-constructor");
    // A pointer carrier refuses loudly in the RTS (no checkcast, no
    // entry, no fake bytes); the handler propagates the FAULT.
    Info ptr = Info.constructor("UC.Ptr", 1,
        new byte[] {Abi.REP_REF}, new String[] {"lifted"});
    Con ptrCon = Con.make(ptr, new long[0], new Object[] {new Object()});
    expectFault("pointer carrier faults", generated, ptrCon, "pointer");
  }

  private static void registeredMode() {
    check("registered supported", Primops.supported(OP));
    Primops.Spec spec = Primops.spec(OP);
    check("registered shape", spec.arity() == 1 && spec.results() == 3
        && spec.argReps().equals(List.of(Rep.LIFTED))
        && spec.resultReps().equals(TRIPLE)
        && spec.emitter() == FAMILY.emitters().get(OP)
        && !Primops.isControlEffect(OP));
    System.out.println("unpackclosure-registered " + checks);
  }

  public static void main(String[] args) throws Throwable {
    checks = 0;
    if (args.length > 1 || (args.length == 1 && !args[0].equals("registered"))) {
      throw new IllegalArgumentException("usage: UnpackClosureEmitCheck [registered]");
    }
    guards();
    handlerGuards();
    execution(true);
    execution(false);
    genericPath();
    faultLegs();
    if (args.length == 1) {
      registeredMode();
      return;
    }
    System.out.println("unpackclosure-emit-checks " + checks);
  }
}
