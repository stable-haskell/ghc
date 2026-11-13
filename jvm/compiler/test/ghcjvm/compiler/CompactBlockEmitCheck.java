// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.Code;
import ghcjvm.rts.CompactBlockOps;
import ghcjvm.rts.CompactGraphOps;
import ghcjvm.rts.CompactRegionOps;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassBuilder;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Instruction;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.List;
import java.util.Map;

/**
 * The compact-remaining emission check: guard battery, emitted-classfile call-shape pins,
 * and live tail/non-tail/fault execution through the dispatcher for the eight
 * codegen-owned compact handlers on {@link CompactRegionFamily}.
 *
 * <p>Modes: default (no arguments) pins the production handlers through test-local shapes
 * plus real emission and execution (green before coordinator registration); {@code
 * registered} proves live {@code Primops.spec} shapes and emitter identity (red until the
 * coordinator-owned registration lands — the failing-first leg).
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp
 * <compiler>:<rts>:<compiler-test> ghcjvm.compiler.CompactBlockEmitCheck [registered]}.
 */
public final class CompactBlockEmitCheck {
  private CompactBlockEmitCheck() {}

  private static final CompactRegionFamily FAMILY = new CompactRegionFamily();
  private static final Ident A0 = ident("a0", 0);
  private static final Ident A1 = ident("a1", 1);
  private static final Ident W0 = ident("w0", 2);
  private static final Ident STATE = ident("state", 3);
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_REFS = ConstantDescs.CD_Object.arrayType();
  private static final ClassDesc CD_WORDS = ConstantDescs.CD_long.arrayType();
  private static final long MARK = 987654321L;
  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("CompactBlockEmitCheck: " + name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static Ident ident(String name, int ordinal) {
    return new Ident(name, "value", null, null, "var", name, null, ordinal);
  }

  private static OpE operation(String op, List<Arg> args) {
    return new OpE(new Op("primop", op, null, null, null, null, null), args, List.of(), null);
  }

  private static final Info LEAF = Info.constructor("Emit.Leaf", 1,
      new byte[] {Abi.REP_INT}, new String[] {"int"});
  private static final Info PAIR = Info.constructor("Emit.Pair", 1,
      new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});

  private static Con leaf(long v) {
    return Con.make(LEAF, new long[] {v}, new Object[0]);
  }

  private static final class NeverEntered extends Code {
    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("CompactBlockEmitCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("CompactBlockEmitCheck: thunk info read");
    }
  }

  private static Codegen codegen(String name) throws Admission.Inconsistent {
    Doc doc = new Doc("compactblock-test", name, List.of(), List.of(), Map.of(), Map.of(),
        Map.of(), new Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  private static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    java.lang.reflect.Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  /**
   * Skeletal method: A0/A1 are reference lanes (slots 4/5), W0 a word lane (slots 6-7),
   * STATE zero-width. Lane flips exercise the handler's lane guards.
   */
  private static Codegen.Method method(
      Codegen cg, CodeBuilder cb, boolean a0Ref, boolean a1Ref, boolean w0Ref) {
    Codegen.Method m = cg.new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
    m.locals.put(A0.key(), new Codegen.Local(4, a0Ref));
    m.locals.put(A1.key(), new Codegen.Local(5, a1Ref));
    m.locals.put(W0.key(), new Codegen.Local(6, w0Ref));
    m.zeroWidth.add(STATE.key());
    m.next = 8;
    return m;
  }

  private static void refused(String name, String op, OpE operation, boolean a0Ref,
      boolean a1Ref, boolean w0Ref, String diagnostic) throws Exception {
    Codegen cg = codegen("Guard");
    try {
      FAMILY.handlers().get(op).lower(
          operation, new Codegen.Tail(), method(cg, null, a0Ref, a1Ref, w0Ref), context(cg));
      throw new AssertionError(name + ": handler accepted invalid shape");
    } catch (Codegen.Failure expected) {
      check(name, diagnostic.equals(expected.getMessage()));
    }
  }

  private static OpE fullArgs(String op) {
    return switch (op) {
      case "compactContainsAny#", "compactGetFirstBlock#" -> operation(op,
          List.of(new VarArg(A0), new VarArg(STATE)));
      case "compactAllocateBlock#" -> operation(op,
          List.of(new VarArg(W0), new VarArg(A0), new VarArg(STATE)));
      default -> operation(op, List.of(new VarArg(A0), new VarArg(A1), new VarArg(STATE)));
    };
  }

  private static void handlerGuards() throws Exception {
    Map<String, String> arityDiagnostic = Map.ofEntries(
        Map.entry("compactContains#", "compactContains# expects Compact#, value, and State# arguments"),
        Map.entry("compactContainsAny#", "compactContainsAny# expects value and State# arguments"),
        Map.entry("compactGetFirstBlock#", "compactGetFirstBlock# expects Compact# and State# arguments"),
        Map.entry("compactGetNextBlock#", "compactGetNextBlock# expects Compact#, block, and State# arguments"),
        Map.entry("compactAllocateBlock#", "compactAllocateBlock# expects size, previous, and State# arguments"),
        Map.entry("compactFixupPointers#", "compactFixupPointers# expects first block, root, and State# arguments"),
        Map.entry("compactAdd#", "compactAdd# expects Compact#, root, and State# arguments"),
        Map.entry("compactAddWithSharing#", "compactAddWithSharing# expects Compact#, root, and State# arguments"));
    for (Map.Entry<String, String> row : arityDiagnostic.entrySet()) {
      String op = row.getKey();
      List<Arg> good = fullArgs(op).args();
      refused(op + " arity-short", op, operation(op, good.subList(0, 1)), true, true, false,
          row.getValue());
      refused(op + " arity-long", op,
          operation(op, List.of(good.get(0), good.get(0), good.get(0), new VarArg(STATE))),
          true, true, false, row.getValue());
    }
    refused("contains region lane", "compactContains#", fullArgs("compactContains#"), false,
        true, false, "compactContains# region expects a reference local");
    refused("contains value lane", "compactContains#", fullArgs("compactContains#"), true,
        false, false, "compactContains# value expects a reference local");
    refused("contains-any value lane", "compactContainsAny#", fullArgs("compactContainsAny#"),
        false, true, false, "compactContainsAny# value expects a reference local");
    refused("first region lane", "compactGetFirstBlock#", fullArgs("compactGetFirstBlock#"),
        false, true, false, "compactGetFirstBlock# region expects a reference local");
    refused("next region lane", "compactGetNextBlock#", fullArgs("compactGetNextBlock#"),
        false, true, false, "compactGetNextBlock# region expects a reference local");
    refused("next block lane", "compactGetNextBlock#", fullArgs("compactGetNextBlock#"), true,
        false, false, "compactGetNextBlock# block expects a reference local");
    refused("alloc size lane", "compactAllocateBlock#", fullArgs("compactAllocateBlock#"),
        true, true, true, "compactAllocateBlock# expects a Word# size");
    refused("alloc previous lane", "compactAllocateBlock#", fullArgs("compactAllocateBlock#"),
        false, true, false, "compactAllocateBlock# previous expects a reference local");
    refused("fixup first lane", "compactFixupPointers#", fullArgs("compactFixupPointers#"),
        false, true, false, "compactFixupPointers# first block expects a reference local");
    refused("fixup root lane", "compactFixupPointers#", fullArgs("compactFixupPointers#"), true,
        false, false, "compactFixupPointers# root expects a reference local");
    refused("add region lane", "compactAdd#", fullArgs("compactAdd#"), false, true, false,
        "compactAdd# region expects a reference local");
    refused("add root lane", "compactAdd#", fullArgs("compactAdd#"), true, false, false,
        "compactAdd# root expects a reference local");
    refused("sharing region lane", "compactAddWithSharing#", fullArgs("compactAddWithSharing#"),
        false, true, false, "compactAddWithSharing# region expects a reference local");
    refused("sharing root lane", "compactAddWithSharing#", fullArgs("compactAddWithSharing#"),
        true, false, false, "compactAddWithSharing# root expects a reference local");
    // The constant-size shape admits (skeletal: NPE past the guards proves admission).
    Codegen cg = codegen("Guard");
    try {
      FAMILY.handlers().get("compactAllocateBlock#").lower(
          operation("compactAllocateBlock#", List.of(
              new LitArg(new Lit("number", "int", "100", null, null, null, null, null)),
              new VarArg(A0), new VarArg(STATE))),
          new Codegen.Tail(), method(cg, null, true, true, false), context(cg));
    } catch (Codegen.Failure failure) {
      throw new AssertionError("alloc const size refused: " + failure.getMessage());
    } catch (NullPointerException | IllegalArgumentException pastGuards) {
      // Expected: reached emission with the skeletal method.
    }
    check("alloc const size admits", true);
  }

  private interface Prologue {
    void load(CodeBuilder cb);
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

  private static void loadWord(CodeBuilder cb, int register, int local) {
    cb.aload(1);
    cb.getfield(CD_FIBER, "w", CD_WORDS);
    cb.ldc(register);
    cb.laload();
    cb.lstore(local);
  }

  /** Non-tail join: double {@code f.w[0]} in place, proving the join ran delivered. */
  private static void doubleJoin(CodeBuilder cb) {
    cb.aload(1);
    cb.getfield(CD_FIBER, "w", CD_WORDS);
    cb.iconst_0();
    cb.laload();
    cb.dup2();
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

  /** Non-tail join for ref-carrying results: stamp {@code MARK} into {@code f.w[0]}. */
  private static void markJoin(CodeBuilder cb) {
    cb.aload(1);
    cb.getfield(CD_FIBER, "w", CD_WORDS);
    cb.iconst_0();
    cb.ldc(MARK);
    cb.lastore();
    cb.ldc(Abi.RETURN);
    cb.ireturn();
  }

  private record Generated(Code code) {}

  private static Generated emit(String tag, String op, OpE operation, Prologue prologue,
      boolean tail, int wordArgs, int refArgs, List<Rep> valueReps, String entry,
      String descriptor) throws Exception {
    String module = tag + (tail ? "Tail" : "NonTail");
    Codegen cg = codegen(module);
    CodegenCtx ctx = context(cg);
    Codegen.BlockSpec entrySpec = block(cg, Abi.FUNCTION, "local " + tag);
    entrySpec.wordArgs = wordArgs;
    entrySpec.refArgs = refArgs;
    entrySpec.formalArity = wordArgs + refArgs;
    Codegen.Cont continuation;
    if (tail) {
      continuation = new Codegen.Tail();
    } else {
      Codegen.BlockSpec outer = block(cg, Abi.JOIN, "post-" + tag + " continuation");
      int words = 0;
      int refs = 0;
      for (Rep rep : valueReps) {
        if (rep.isRef()) {
          refs++;
        } else {
          words++;
        }
      }
      outer.wordArgs = words;
      outer.refArgs = refs;
      outer.body = refs == 0 ? CompactBlockEmitCheck::doubleJoin
          : words == 0 ? CompactBlockEmitCheck::markJoin : CompactBlockEmitCheck::doubleJoin;
      continuation = new Codegen.ToBlock(outer.label, List.of(), valueReps);
    }
    entrySpec.body = cb -> {
      prologue.load(cb);
      try {
        FAMILY.handlers().get(op).lower(
            operation, continuation, method(cg, cb, true, true, false), ctx);
      } catch (Codegen.Failure failure) {
        throw new IllegalStateException(failure);
      }
    };
    Method build = Codegen.class.getDeclaredMethod("buildClass", ClassBuilder.class);
    build.setAccessible(true);
    byte[] bytes = ClassFile.of()
        .build(ClassDesc.ofInternalName(Codegen.classNameOf("compactblock-test", module)),
            clb -> {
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
    if (!errors.isEmpty()) {
      System.out.println("verify errors for " + tag + " " + tail + ":");
      errors.stream().limit(5).forEach(error -> System.out.println("  " + error));
    }
    check(tag + " verifies " + tail, errors.isEmpty());
    List<InvokeInstruction> calls = ClassFile.of().parse(bytes).methods().stream()
        .flatMap(mm -> mm.code().stream()).flatMap(c -> c.elementStream())
        .filter(Instruction.class::isInstance).filter(InvokeInstruction.class::isInstance)
        .map(InvokeInstruction.class::cast)
        .filter(call -> call.method().owner().asInternalName().equals("ghcjvm/rts/CompactBlockOps"))
        .toList();
    check(tag + " one exact helper invocation " + tail, calls.size() == 1
        && calls.getFirst().opcode() == Opcode.INVOKESTATIC
        && calls.getFirst().method().name().stringValue().equals(entry)
        && calls.getFirst().method().type().stringValue().equals(descriptor));
    return new Generated((Code) generated.getConstructor(Info[].class, Object[].class, Info[].class)
        .newInstance(new Info[0], new Object[0], new Info[0]));
  }

  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() {
      super(CompactBlockEmitCheck.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  private static Fiber running(Generated generated, int words, int refs) {
    Fiber f = new Fiber(1000, 1000, true);
    f.pushInfo(Stop.frame(words, refs));
    f.next = generated.code().info(0);
    return f;
  }

  /** Word-only result geometry (the two membership legs). */
  private static Fiber running(Generated generated) {
    return running(generated, 1, 0);
  }

  private static void expectDone(String name, Fiber f) {
    int status = Dispatcher.run(f);
    if (status != Abi.DONE || f.stackDepthWords() != 0 || f.stackDepthRefs() != 0) {
      System.out.println("run mismatch for " + name + ": status=" + status
          + " words=" + f.stackDepthWords() + " refs=" + f.stackDepthRefs()
          + " fault=" + f.faultMessage());
    }
    check(name + " done", status == Abi.DONE
        && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
  }

  private static void expectOpFault(String name, Fiber f, String needle) {
    check(name + " faults", Dispatcher.run(f) == Abi.FAULT
        && f.faultMessage() != null && f.faultMessage().contains(needle)
        && f.faultMessage().contains("REFUSED"));
  }

  private static void containsLegs() throws Exception {
    String op = "compactContains#";
    String desc = "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I";
    Prologue prologue = cb -> {
      loadRef(cb, 0, 4);
      loadRef(cb, 1, 5);
    };
    Object region = CompactRegionOps.newRegion(0);
    Con original = Con.make(PAIR, new long[0], new Object[] {leaf(1), leaf(2)});
    Fiber setup = new Fiber(1000, 1000, false);
    check("contains setup adds", CompactBlockOps.add(setup, region, original) == Abi.RETURN);
    Object copy = setup.r[0];

    Generated tail = emit("Contains", op, fullArgs(op), prologue, true, 0, 2,
        List.of(Rep.INT), "contains", desc);
    Fiber hit = running(tail);
    hit.r[0] = region;
    hit.r[1] = copy;
    expectDone("contains tail hit", hit);
    check("contains tail hit bit", hit.w[0] == 1 && hit.r[0] == null);
    Fiber miss = running(tail);
    miss.r[0] = region;
    miss.r[1] = original;
    expectDone("contains tail miss", miss);
    check("contains tail miss bit", miss.w[0] == 0);

    Generated nonTail = emit("Contains", op, fullArgs(op), prologue, false, 0, 2,
        List.of(Rep.INT), "contains", desc);
    Fiber joined = running(nonTail);
    joined.r[0] = region;
    joined.r[1] = copy;
    expectDone("contains nontail", joined);
    check("contains nontail doubled", joined.w[0] == 2);

    Fiber bad = running(tail);
    bad.r[0] = new Object();
    bad.r[1] = original;
    expectOpFault("contains foreign region", bad, "compactContains#");
  }

  private static void containsAnyLegs() throws Exception {
    String op = "compactContainsAny#";
    String desc = "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I";
    Prologue prologue = cb -> loadRef(cb, 0, 4);
    Object region = CompactRegionOps.newRegion(0);
    Fiber setup = new Fiber(1000, 1000, false);
    check("contains-any setup adds",
        CompactBlockOps.add(setup, region, leaf(3)) == Abi.RETURN);
    Object copy = setup.r[0];

    Generated tail = emit("ContainsAny", op, fullArgs(op), prologue, true, 0, 1,
        List.of(Rep.INT), "containsAny", desc);
    Fiber hit = running(tail);
    hit.r[0] = copy;
    expectDone("contains-any tail hit", hit);
    check("contains-any tail hit bit", hit.w[0] == 1 && hit.r[0] == null);
    Fiber miss = running(tail);
    miss.r[0] = leaf(4);
    expectDone("contains-any tail miss", miss);
    check("contains-any tail miss bit", miss.w[0] == 0);

    Generated nonTail = emit("ContainsAny", op, fullArgs(op), prologue, false, 0, 1,
        List.of(Rep.INT), "containsAny", desc);
    Fiber joined = running(nonTail);
    joined.r[0] = copy;
    expectDone("contains-any nontail", joined);
    check("contains-any nontail doubled", joined.w[0] == 2);
    // No fault leg: containsAny has no carrier and never faults.
  }

  private static void firstBlockLegs() throws Exception {
    String op = "compactGetFirstBlock#";
    String desc = "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I";
    Prologue prologue = cb -> loadRef(cb, 0, 4);
    Object region = CompactRegionOps.newRegion(0);

    Generated tail = emit("FirstBlock", op, fullArgs(op), prologue, true, 0, 1,
        List.of(Rep.ADDR, Rep.WORD), "firstBlock", desc);
    Fiber f = running(tail, 1, 1);
    f.r[0] = region;
    expectDone("first tail", f);
    check("first tail handle", f.r[0] instanceof Addr
        && ((Addr) f.r[0]).profile() == Addr.Profile.PURE && ((Addr) f.r[0]).token != 0L);
    check("first tail utilized", f.w[0] == 104L);

    Generated nonTail = emit("FirstBlock", op, fullArgs(op), prologue, false, 0, 1,
        List.of(Rep.ADDR, Rep.WORD), "firstBlock", desc);
    Fiber joined = running(nonTail, 1, 1);
    joined.r[0] = region;
    expectDone("first nontail", joined);
    check("first nontail doubled", joined.w[0] == 208L);
    check("first nontail handle", joined.r[0] instanceof Addr);

    Fiber bad = running(tail, 1, 1);
    bad.r[0] = "compact";
    expectOpFault("first foreign region", bad, "compactGetFirstBlock#");
  }

  private static void nextBlockLegs() throws Exception {
    String op = "compactGetNextBlock#";
    String desc = "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I";
    Prologue prologue = cb -> {
      loadRef(cb, 0, 4);
      loadRef(cb, 1, 5);
    };
    Object region = CompactRegionOps.newRegion(0);
    CompactRegionOps.resize(region, 0);
    Fiber setup = new Fiber(1000, 1000, false);
    check("next setup first", CompactBlockOps.firstBlock(setup, region) == Abi.RETURN);
    Object first = setup.r[0];
    Fiber setup2 = new Fiber(1000, 1000, false);
    check("next setup next", CompactBlockOps.nextBlock(setup2, region, first) == Abi.RETURN);
    Object second = setup2.r[0];

    Generated tail = emit("NextBlock", op, fullArgs(op), prologue, true, 0, 2,
        List.of(Rep.ADDR, Rep.WORD), "nextBlock", desc);
    Fiber step = running(tail, 1, 1);
    step.r[0] = region;
    step.r[1] = first;
    expectDone("next tail step", step);
    check("next tail utilized", step.w[0] == 24L && step.r[0] instanceof Addr);
    Fiber last = running(tail, 1, 1);
    last.r[0] = region;
    last.r[1] = second;
    expectDone("next tail last", last);
    check("next tail null", last.r[0] instanceof Addr
        && ((Addr) last.r[0]).token == 0L && last.w[0] == 0L);

    Generated nonTail = emit("NextBlock", op, fullArgs(op), prologue, false, 0, 2,
        List.of(Rep.ADDR, Rep.WORD), "nextBlock", desc);
    Fiber joined = running(nonTail, 1, 1);
    joined.r[0] = region;
    joined.r[1] = first;
    expectDone("next nontail", joined);
    check("next nontail doubled", joined.w[0] == 48L && joined.r[0] instanceof Addr);

    Fiber bad = running(tail, 1, 1);
    bad.r[0] = region;
    bad.r[1] = Addr.pure(999L);
    expectOpFault("next unknown token", bad, "unknown");
  }

  private static void allocateLegs() throws Exception {
    String op = "compactAllocateBlock#";
    String desc = "(Lghcjvm/rts/Fiber;JLjava/lang/Object;)I";
    Prologue prologue = cb -> {
      loadWord(cb, 0, 6);
      loadRef(cb, 0, 4);
    };
    Generated tail = emit("AllocBlock", op, fullArgs(op), prologue, true, 1, 1,
        List.of(Rep.ADDR), "allocateBlock", desc);
    Fiber f = running(tail, 0, 1);
    f.w[0] = 100L;
    f.r[0] = Addr.nullAddr();
    expectDone("alloc tail", f);
    check("alloc tail native", f.r[0] instanceof Addr
        && ((Addr) f.r[0]).profile() == Addr.Profile.NATIVE && ((Addr) f.r[0]).token == 0L
        && ((NativeSegment) ((Addr) f.r[0]).owner).byteSize() == 4096L);

    Prologue constPrologue = cb -> loadRef(cb, 0, 4);
    OpE constOp = operation(op, List.of(
        new LitArg(new Lit("number", "int", "100", null, null, null, null, null)),
        new VarArg(A0), new VarArg(STATE)));
    Generated constTail = emit("AllocConst", op, constOp, constPrologue, true, 0, 1,
        List.of(Rep.ADDR), "allocateBlock", desc);
    Fiber c = running(constTail, 0, 1);
    c.r[0] = Addr.nullAddr();
    expectDone("alloc const tail", c);
    check("alloc const bytes", c.r[0] instanceof Addr
        && ((NativeSegment) ((Addr) c.r[0]).owner).byteSize() == 4096L);

    Generated nonTail = emit("AllocBlock", op, fullArgs(op), prologue, false, 1, 1,
        List.of(Rep.ADDR), "allocateBlock", desc);
    Fiber joined = running(nonTail, 1, 1);
    joined.w[0] = 100L;
    joined.r[0] = Addr.nullAddr();
    expectDone("alloc nontail", joined);
    check("alloc nontail marked", joined.w[0] == MARK && joined.r[0] instanceof Addr);

    Fiber bad = running(tail, 0, 1);
    bad.w[0] = 0L;
    bad.r[0] = Addr.nullAddr();
    expectOpFault("alloc zero block", bad, "zero-block");
  }

  private static void fixupLegs() throws Exception {
    String op = "compactFixupPointers#";
    String desc = "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I";
    Prologue prologue = cb -> {
      loadRef(cb, 0, 4);
      loadRef(cb, 1, 5);
    };
    Fiber setup = new Fiber(1000, 1000, false);
    check("fixup setup alloc",
        CompactBlockOps.allocateBlock(setup, 64L, Addr.nullAddr()) == Abi.RETURN);
    Object base = setup.r[0];

    Generated tail = emit("FixupPtrs", op, fullArgs(op), prologue, true, 0, 2,
        List.of(Rep.UNLIFTED, Rep.ADDR), "fixupPointers", desc);
    Fiber live = running(tail, 0, 2);
    live.r[0] = base;
    live.r[1] = leaf(1);
    expectOpFault("fixup live base", live, "unimplemented");
    Fiber garbage = running(tail, 0, 2);
    garbage.r[0] = new Object();
    garbage.r[1] = leaf(1);
    expectOpFault("fixup non-base", garbage, "live import-block base");
    // No success leg: fixup always faults (serialized-CNF import unimplemented).
  }

  private static void addLegs() throws Exception {
    String op = "compactAdd#";
    String desc = "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I";
    Prologue prologue = cb -> {
      loadRef(cb, 0, 4);
      loadRef(cb, 1, 5);
    };
    Generated tail = emit("Add", op, fullArgs(op), prologue, true, 0, 2,
        List.of(Rep.LIFTED), "add", desc);
    Object region = CompactRegionOps.newRegion(0);
    Con original = leaf(21);
    Fiber f = running(tail, 0, 1);
    f.r[0] = region;
    f.r[1] = original;
    expectDone("add tail", f);
    check("add tail copy", f.r[0] instanceof Con && f.r[0] != original
        && CompactGraphOps.regionOf(f.r[0]) == region);

    Generated nonTail = emit("Add", op, fullArgs(op), prologue, false, 0, 2,
        List.of(Rep.LIFTED), "add", desc);
    Object region2 = CompactRegionOps.newRegion(0);
    Fiber joined = running(nonTail, 1, 1);
    joined.r[0] = region2;
    joined.r[1] = leaf(22);
    expectDone("add nontail", joined);
    check("add nontail marked", joined.w[0] == MARK
        && CompactGraphOps.regionOf(joined.r[0]) == region2);

    Fiber bad = running(tail, 0, 1);
    bad.r[0] = new Object();
    bad.r[1] = original;
    expectOpFault("add foreign region", bad, "compactAdd#");
  }

  private static void sharingLegs() throws Exception {
    String op = "compactAddWithSharing#";
    String desc = "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I";
    Prologue prologue = cb -> {
      loadRef(cb, 0, 4);
      loadRef(cb, 1, 5);
    };
    Generated tail = emit("AddSharing", op, fullArgs(op), prologue, true, 0, 2,
        List.of(Rep.LIFTED), "addWithSharing", desc);
    Object region = CompactRegionOps.newRegion(0);
    Con shared = leaf(23);
    Con dag = Con.make(PAIR, new long[0], new Object[] {shared, shared});
    Fiber f = running(tail, 0, 1);
    f.r[0] = region;
    f.r[1] = dag;
    expectDone("sharing tail", f);
    check("sharing tail identity", f.r[0] instanceof Con.R2
        && ((Con.R2) f.r[0]).r0 == ((Con.R2) f.r[0]).r1
        && CompactGraphOps.regionOf(f.r[0]) == region);

    Generated nonTail = emit("AddSharing", op, fullArgs(op), prologue, false, 0, 2,
        List.of(Rep.LIFTED), "addWithSharing", desc);
    Object region2 = CompactRegionOps.newRegion(0);
    Fiber joined = running(nonTail, 1, 1);
    joined.r[0] = region2;
    joined.r[1] = dag;
    expectDone("sharing nontail", joined);
    check("sharing nontail marked", joined.w[0] == MARK
        && CompactGraphOps.regionOf(joined.r[0]) == region2);

    Fiber bad = running(tail, 0, 1);
    bad.r[0] = CompactRegionOps.newRegion(0);
    bad.r[1] = new Thunk(Info.thunk(new NeverEntered(), 0, "unevaluated"),
        new long[0], new Object[0]);
    expectOpFault("sharing thunk root", bad, "unevaluated thunk");
  }

  private record Expected(int arity, int results, List<Rep> args, List<Rep> res) {}

  private static void registeredMode() {
    Map<String, Expected> expected = Map.ofEntries(
        Map.entry("compactContains#", new Expected(3, 2,
            List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.INT))),
        Map.entry("compactContainsAny#", new Expected(2, 2,
            List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.INT))),
        Map.entry("compactGetFirstBlock#", new Expected(2, 3,
            List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.ADDR, Rep.WORD))),
        Map.entry("compactGetNextBlock#", new Expected(3, 3,
            List.of(Rep.UNLIFTED, Rep.ADDR, Rep.VOID), List.of(Rep.VOID, Rep.ADDR, Rep.WORD))),
        Map.entry("compactAllocateBlock#", new Expected(3, 2,
            List.of(Rep.WORD, Rep.ADDR, Rep.VOID), List.of(Rep.VOID, Rep.ADDR))),
        Map.entry("compactFixupPointers#", new Expected(3, 3,
            List.of(Rep.ADDR, Rep.ADDR, Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED, Rep.ADDR))),
        Map.entry("compactAdd#", new Expected(3, 2,
            List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED))),
        Map.entry("compactAddWithSharing#", new Expected(3, 2,
            List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED))));
    for (Map.Entry<String, Expected> row : expected.entrySet()) {
      String op = row.getKey();
      Expected want = row.getValue();
      check("registered supported " + op, Primops.supported(op));
      Primops.Spec spec = Primops.spec(op);
      check("registered shape " + op, spec.arity() == want.arity()
          && spec.results() == want.results()
          && spec.argReps().equals(want.args())
          && spec.resultReps().equals(want.res())
          && spec.emitter() == FAMILY.emitters().get(op)
          && !Primops.isControlEffect(op));
    }
    System.out.println("compactblock-registered " + checks);
  }

  public static void main(String[] args) throws Throwable {
    if (args.length > 1 || (args.length == 1 && !args[0].equals("registered"))) {
      throw new IllegalArgumentException("usage: CompactBlockEmitCheck [registered]");
    }
    handlerGuards();
    containsLegs();
    containsAnyLegs();
    firstBlockLegs();
    nextBlockLegs();
    allocateLegs();
    fixupLegs();
    addLegs();
    sharingLegs();
    if (args.length == 1) {
      registeredMode();
      return;
    }
    System.out.println("compactblock-emit-checks " + checks);
  }
}
