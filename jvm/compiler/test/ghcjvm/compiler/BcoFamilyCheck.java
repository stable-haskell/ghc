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
import ghcjvm.rts.Bco;
import ghcjvm.rts.BcoOps;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsArray;
import ghcjvm.rts.Info;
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
import java.util.Set;

/**
 * The {@code bco} family check: frozen {@code newBCO#}/{@code mkApUpd0#}
 * handler shapes, the guard battery, emitted-classfile call-shape pins, and
 * live tail/non-tail/fault execution through the dispatcher.
 *
 * <p>PARTIAL DIALECT everywhere: exactly the two-op program ({@code PUSH_G
 * 0; ENTER}); no general-BCO claim.
 *
 * <p>Modes: default (no arguments) pins the production {@link BcoFamily}
 * handlers through test-local shapes plus real emission and execution
 * (green before coordinator registration); {@code registered} proves live
 * {@code Primops.spec} shapes, poly flags, and emitter identity (red until
 * the coordinator-owned registration lands — the failing-first leg).
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp
 * <compiler>:<rts>:<compiler-test> ghcjvm.compiler.BcoFamilyCheck
 * [registered]}.
 */
public final class BcoFamilyCheck {
  private BcoFamilyCheck() {}

  private static final BcoFamily FAMILY = new BcoFamily();
  private static final Handler NEW_BCO = FAMILY.handlers().get("newBCO#");
  private static final Handler MK_AP_UPD0 = FAMILY.handlers().get("mkApUpd0#");
  private static final String OP_NEW_BCO = "newBCO#";
  private static final String OP_MK_AP_UPD0 = "mkApUpd0#";
  private static final Ident INSTRS = ident("instrs");
  private static final Ident LITS = ident("lits");
  private static final Ident PTRS = ident("ptrs");
  private static final Ident ARITY = ident("arity");
  private static final Ident BITMAP = ident("bitmap");
  private static final Ident STATE = ident("state");
  private static final Ident BCO = ident("bco");
  private static final Ident EXTRA = ident("extra");
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_REFS = ConstantDescs.CD_Object.arrayType();
  private static final ClassDesc CD_WORDS = ConstantDescs.CD_long.arrayType();
  private static final ClassDesc CD_SELF = ClassDesc.of("ghcjvm.compiler.BcoFamilyCheck");
  private static int checks;

  /** The value the non-tail join observed (join-delivery proof). */
  private static Object joinObserved;

  /** Join hook: records the delivered value (invoked from generated code). */
  public static void noteJoin(Object o) {
    joinObserved = o;
  }

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("BcoFamilyCheck: " + name);
    }
    checks++;
  }

  private static Ident ident(String name) {
    return new Ident(name, "value", null, null, "var", name, null, 0);
  }

  private static OpE newBcoOp(List<Arg> args) {
    return new OpE(new Op("primop", OP_NEW_BCO, null, null, null, null, null),
        args, List.of(Rep.VOID, Rep.LIFTED), null);
  }

  private static OpE newBcoOp() {
    return newBcoOp(List.of(new VarArg(INSTRS), new VarArg(LITS), new VarArg(PTRS),
        new VarArg(ARITY), new VarArg(BITMAP), new VarArg(STATE)));
  }

  private static OpE mkApUpd0Op(List<Arg> args) {
    return new OpE(new Op("primop", OP_MK_AP_UPD0, null, null, null, null, null),
        args, List.of(Rep.LIFTED), null);
  }

  private static OpE mkApUpd0Op() {
    return mkApUpd0Op(List.of(new VarArg(BCO)));
  }

  private static ByteArray dialectInstrs() {
    ByteArray a = new ByteArray(6);
    byte[] program = new byte[] {11, 0, 0, 0, 58, 0};
    for (int i = 0; i < program.length; i++) {
      a.writeInt8(i, program[i]);
    }
    return a;
  }

  private static Con boxed42() {
    Info info = Info.constructor("ghc-bco-probe-I", 1, new byte[] {Abi.REP_INT});
    return Con.make(info, new long[] {42L}, new Object[0]);
  }

  private static HsArray ptrsOf(Object value) {
    HsArray t = new HsArray(1);
    t.write(0, value);
    return t;
  }

  private static Bco dialectBco() {
    Fiber f = new Fiber(1000, 1000, false);
    int status = BcoOps.newBCO(f, dialectInstrs(), new ByteArray(0), ptrsOf(boxed42()), 0L,
        new ByteArray(8));
    if (status != Abi.RETURN || !(f.r[0] instanceof Bco bco)) {
      throw new AssertionError("BcoFamilyCheck: cannot build the dialect BCO");
    }
    return bco;
  }

  private static void guards() {
    check("family id", FAMILY.id().equals("bco"));
    check("handler keys",
        FAMILY.handlers().keySet().equals(Set.of(OP_NEW_BCO, OP_MK_AP_UPD0)));
    check("emitter keys", FAMILY.emitters().keySet().equals(Set.of(OP_NEW_BCO, OP_MK_AP_UPD0)));
    check("codegen owned", FAMILY.codegenOwned().equals(Set.of(OP_NEW_BCO, OP_MK_AP_UPD0)));
    check("no control effects", FAMILY.controlEffects().isEmpty());
    check("handlers present", NEW_BCO != null && MK_AP_UPD0 != null);
    // Exact Spec shapes for the integrator-owned Primops registration.
    Primops.Spec newBcoSpec = new Primops.Spec(6, 2,
        List.of(Rep.UNLIFTED, Rep.UNLIFTED, Rep.UNLIFTED, Rep.INT, Rep.UNLIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.LIFTED), FAMILY.emitters().get(OP_NEW_BCO));
    check("newBCO spec shape", newBcoSpec.arity() == 6 && newBcoSpec.results() == 2
        && newBcoSpec.argSlots() == 5 && newBcoSpec.resultSlots() == 1
        && newBcoSpec.argIsRef(0) && newBcoSpec.argIsRef(1) && newBcoSpec.argIsRef(2)
        && !newBcoSpec.argIsRef(3) && newBcoSpec.argIsRef(4) && !newBcoSpec.argIsRef(5)
        && !newBcoSpec.resultIsRef(0) && newBcoSpec.resultIsRef(1)
        && newBcoSpec.argReps().get(5).isVoid() && newBcoSpec.resultReps().get(0).isVoid());
    Primops.Spec mkSpec = new Primops.Spec(1, 1,
        List.of(Rep.LIFTED), List.of(Rep.LIFTED), FAMILY.emitters().get(OP_MK_AP_UPD0));
    check("mkApUpd0 spec shape", mkSpec.arity() == 1 && mkSpec.results() == 1
        && mkSpec.argSlots() == 1 && mkSpec.resultSlots() == 1
        && mkSpec.argIsRef(0) && mkSpec.resultIsRef(0));
    for (String op : List.of(OP_NEW_BCO, OP_MK_AP_UPD0)) {
      try {
        FAMILY.emitters().get(op).emit(null, new int[] {4}, new int[] {5});
        throw new AssertionError("plain " + op + " emitter accepted");
      } catch (IllegalStateException expected) {
        check("plain emitter refuses " + op,
            expected.getMessage().contains("must be emitted by Codegen"));
      }
    }
    try {
      FAMILY.handlers().put(OP_NEW_BCO, NEW_BCO);
      throw new AssertionError("mutable handler map");
    } catch (UnsupportedOperationException immutable) {
      checks++;
    }
    try {
      FAMILY.emitters().put(OP_NEW_BCO, FAMILY.emitters().get(OP_NEW_BCO));
      throw new AssertionError("mutable emitter map");
    } catch (UnsupportedOperationException immutable) {
      checks++;
    }
  }

  private static Codegen codegen(String name) throws Admission.Inconsistent {
    Doc doc = new Doc("bco-test", name, List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  private static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    java.lang.reflect.Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  /**
   * Method skeleton for {@code newBCO#}: instrs/lits/ptrs/bitmap reference
   * locals, arity word local (or reference when {@code arityRef}, to prove
   * the lane refusal), instrs word local when {@code instrsWord}, and the
   * zero-width State#.
   */
  private static Codegen.Method newBcoMethod(
      Codegen cg, CodeBuilder cb, boolean arityRef, boolean instrsWord) {
    Codegen.Method m = cg.new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
    m.locals.put(INSTRS.key(), new Codegen.Local(4, !instrsWord));
    m.locals.put(LITS.key(), new Codegen.Local(5, true));
    m.locals.put(PTRS.key(), new Codegen.Local(6, true));
    m.locals.put(ARITY.key(), new Codegen.Local(7, arityRef));
    m.locals.put(BITMAP.key(), new Codegen.Local(arityRef ? 8 : 9, true));
    m.zeroWidth.add(STATE.key());
    m.next = 10;
    return m;
  }

  private static Codegen.Method mkApUpd0Method(Codegen cg, CodeBuilder cb, boolean bcoRef) {
    Codegen.Method m = cg.new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
    m.locals.put(BCO.key(), new Codegen.Local(4, bcoRef));
    m.next = 5;
    return m;
  }

  private static void handlerGuards() throws Exception {
    Codegen cg = codegen("Guard");
    CodegenCtx ctx = context(cg);
    List<Arg> full = newBcoOp().args();
    for (List<Arg> bad : List.of(List.<Arg>of(), full.subList(0, 5),
        List.of(full.get(0), full.get(1), full.get(2), full.get(3), full.get(4), full.get(5),
            new VarArg(EXTRA)))) {
      try {
        NEW_BCO.lower(newBcoOp(bad), new Codegen.Tail(),
            newBcoMethod(cg, null, false, false), ctx);
        throw new AssertionError("newBCO arity admitted: " + bad.size());
      } catch (Codegen.Failure expected) {
        check("newBCO arity refusal " + bad.size(),
            expected.getMessage().contains("instrs, literals, ptrs, arity, bitmap and State#"));
      }
    }
    try {
      NEW_BCO.lower(newBcoOp(), new Codegen.Tail(), newBcoMethod(cg, null, false, true), ctx);
      throw new AssertionError("newBCO word-lane instrs admitted");
    } catch (Codegen.Failure expected) {
      check("newBCO instrs lane refusal",
          expected.getMessage().contains("reference local"));
    }
    try {
      NEW_BCO.lower(newBcoOp(), new Codegen.Tail(), newBcoMethod(cg, null, true, false), ctx);
      throw new AssertionError("newBCO reference-lane arity admitted");
    } catch (Codegen.Failure expected) {
      check("newBCO arity lane refusal", expected.getMessage().contains("word local"));
    }
    // Arity as an Int# literal reaches emission (the delay# constant path).
    try {
      List<Arg> constArity = List.of(new VarArg(INSTRS), new VarArg(LITS), new VarArg(PTRS),
          new LitArg(new Lit("number", "int", "0", null, null, null, null, null)),
          new VarArg(BITMAP), new VarArg(STATE));
      NEW_BCO.lower(newBcoOp(constArity), new Codegen.Tail(),
          newBcoMethod(cg, null, false, false), ctx);
      throw new AssertionError("newBCO const arity emitted without a CodeBuilder");
    } catch (Codegen.Failure failure) {
      throw new AssertionError("newBCO const arity refused: " + failure.getMessage());
    } catch (NullPointerException pastGuards) {
      check("newBCO const arity admitted", true);
    }
    for (List<Arg> bad : List.of(List.<Arg>of(),
        List.<Arg>of(new VarArg(BCO), new VarArg(EXTRA)))) {
      try {
        MK_AP_UPD0.lower(mkApUpd0Op(bad), new Codegen.Tail(),
            mkApUpd0Method(cg, null, true), ctx);
        throw new AssertionError("mkApUpd0 arity admitted: " + bad.size());
      } catch (Codegen.Failure expected) {
        check("mkApUpd0 arity refusal " + bad.size(),
            expected.getMessage().contains("one argument"));
      }
    }
    try {
      MK_AP_UPD0.lower(mkApUpd0Op(), new Codegen.Tail(), mkApUpd0Method(cg, null, false), ctx);
      throw new AssertionError("mkApUpd0 word-lane bco admitted");
    } catch (Codegen.Failure expected) {
      check("mkApUpd0 lane refusal", expected.getMessage().contains("reference local"));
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

  private static void loadWord(CodeBuilder cb, int register, int local) {
    cb.aload(1);
    cb.getfield(CD_FIBER, "w", CD_WORDS);
    cb.ldc(register);
    cb.laload();
    cb.lstore(local);
  }

  /**
   * Non-tail join: record the delivered reference through the static hook
   * and return, proving the join ran with the delivered value.
   */
  private static void joinBody(CodeBuilder cb) {
    cb.aload(1);
    cb.getfield(CD_FIBER, "r", CD_REFS);
    cb.iconst_0();
    cb.aaload();
    cb.invokestatic(CD_SELF, "noteJoin",
        java.lang.constant.MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object));
    cb.ldc(Abi.RETURN);
    cb.ireturn();
  }

  private record Generated(Code code, byte[] bytes) {}

  private static Generated emitNewBco(boolean tail) throws Exception {
    String module = tail ? "BcoNewTail" : "BcoNewNonTail";
    Codegen cg = codegen(module);
    CodegenCtx ctx = context(cg);
    Codegen.BlockSpec entry = block(cg, Abi.FUNCTION, "local " + module);
    entry.wordArgs = 1;
    entry.refArgs = 4;
    entry.formalArity = 5;
    Codegen.Cont continuation;
    if (tail) {
      continuation = new Codegen.Tail();
    } else {
      Codegen.BlockSpec outer = block(cg, Abi.JOIN, "post-newBCO continuation");
      outer.wordArgs = 0;
      outer.refArgs = 1;
      outer.body = BcoFamilyCheck::joinBody;
      continuation = new Codegen.ToBlock(outer.label, List.of(), List.of(Rep.LIFTED));
    }
    entry.body = cb -> {
      loadRef(cb, 0, 4);
      loadRef(cb, 1, 5);
      loadRef(cb, 2, 6);
      loadWord(cb, 0, 7);
      loadRef(cb, 3, 9);
      try {
        NEW_BCO.lower(newBcoOp(), continuation, newBcoMethod(cg, cb, false, false), ctx);
      } catch (Codegen.Failure failure) {
        throw new IllegalStateException(failure);
      }
    };
    return build(cg, module);
  }

  private static Generated emitMkApUpd0(boolean tail) throws Exception {
    String module = tail ? "BcoMkTail" : "BcoMkNonTail";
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
      Codegen.BlockSpec outer = block(cg, Abi.JOIN, "post-mkApUpd0 continuation");
      outer.wordArgs = 0;
      outer.refArgs = 1;
      outer.body = BcoFamilyCheck::joinBody;
      continuation = new Codegen.ToBlock(outer.label, List.of(), List.of(Rep.LIFTED));
    }
    entry.body = cb -> {
      loadRef(cb, 0, 4);
      try {
        MK_AP_UPD0.lower(mkApUpd0Op(), continuation, mkApUpd0Method(cg, cb, true), ctx);
      } catch (Codegen.Failure failure) {
        throw new IllegalStateException(failure);
      }
    };
    return build(cg, module);
  }

  private static Generated build(Codegen cg, String module) throws Exception {
    Method build = Codegen.class.getDeclaredMethod("buildClass", ClassBuilder.class);
    build.setAccessible(true);
    byte[] bytes = ClassFile.of()
        .build(ClassDesc.ofInternalName(Codegen.classNameOf("bco-test", module)), clb -> {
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
    check("generated classfile verifies " + module, errors.isEmpty());
    return new Generated((Code) generated.getConstructor(Info[].class, Object[].class, Info[].class)
        .newInstance(new Info[0], new Object[0], new Info[0]), bytes);
  }

  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() {
      super(BcoFamilyCheck.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  private static void pinCall(Generated generated, String tag, String method, String descriptor) {
    List<InvokeInstruction> calls = ClassFile.of().parse(generated.bytes()).methods().stream()
        .flatMap(mm -> mm.code().stream()).flatMap(c -> c.elementStream())
        .filter(Instruction.class::isInstance).filter(InvokeInstruction.class::isInstance)
        .map(InvokeInstruction.class::cast)
        .filter(call -> call.method().owner().asInternalName().equals("ghcjvm/rts/BcoOps"))
        .toList();
    check("one exact helper invocation " + tag, calls.size() == 1
        && calls.getFirst().opcode() == Opcode.INVOKESTATIC
        && calls.getFirst().method().name().stringValue().equals(method)
        && calls.getFirst().method().type().stringValue().equals(descriptor));
  }

  private static void executionNewBco(boolean tail) throws Exception {
    String tag = "newBCO " + tail;
    Generated generated = emitNewBco(tail);
    pinCall(generated, tag, "newBCO",
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;Ljava/lang/Object;JLjava/lang/Object;)I");
    ByteArray instrs = dialectInstrs();
    ByteArray lits = new ByteArray(0);
    HsArray ptrs = ptrsOf(boxed42());
    ByteArray bitmap = new ByteArray(8);
    joinObserved = null;
    Fiber f = new Fiber(1000, 1000, true);
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = instrs;
    f.r[1] = lits;
    f.r[2] = ptrs;
    f.w[0] = 0L;
    f.r[3] = bitmap;
    f.next = generated.code().info(0);
    check("generated newBCO returns DONE " + tag, Dispatcher.run(f) == Abi.DONE
        && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    check("generated newBCO payload " + tag, f.r[0] instanceof Bco bco
        && bco.instrs() == instrs && bco.ptrs() == ptrs && bco.recheck() == null);
    if (!tail) {
      check("generated newBCO join observed " + tag, joinObserved == f.r[0]);
    }
  }

  private static void executionMkApUpd0(boolean tail) throws Exception {
    String tag = "mkApUpd0 " + tail;
    Generated generated = emitMkApUpd0(tail);
    pinCall(generated, tag, "mkApUpd0", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I");
    Bco bco = dialectBco();
    joinObserved = null;
    Fiber f = new Fiber(1000, 1000, true);
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = bco;
    f.next = generated.code().info(0);
    check("generated mkApUpd0 returns DONE " + tag, Dispatcher.run(f) == Abi.DONE
        && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    check("generated mkApUpd0 payload " + tag, f.r[0] instanceof Thunk ap
        && ap.info == BcoOps.ap0Info() && ap.refs()[0] == bco
        && ap.stateAcquire() == Thunk.UNEVALUATED);
    if (!tail) {
      check("generated mkApUpd0 join observed " + tag, joinObserved == f.r[0]);
    }
  }

  private static void faultLegs() throws Exception {
    Generated newBco = emitNewBco(true);
    Fiber f = new Fiber(1000, 1000, true);
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = dialectInstrs();
    f.r[1] = new ByteArray(0);
    f.r[2] = new HsArray(0);
    f.w[0] = 0L;
    f.r[3] = new ByteArray(8);
    f.next = newBco.code().info(0);
    check("empty ptrs faults", Dispatcher.run(f) == Abi.FAULT
        && f.faultMessage() != null && f.faultMessage().contains("newBCO#")
        && f.faultMessage().contains("REFUSED"));
    Generated mk = emitMkApUpd0(true);
    Fiber g = new Fiber(1000, 1000, true);
    g.pushInfo(Stop.frame(0, 1));
    g.r[0] = boxed42();
    g.next = mk.code().info(0);
    check("non-BCO faults", Dispatcher.run(g) == Abi.FAULT
        && g.faultMessage() != null && g.faultMessage().contains("mkApUpd0#")
        && g.faultMessage().contains("REFUSED"));
  }

  private static void registeredMode() {
    check("newBCO registered supported", Primops.supported(OP_NEW_BCO));
    Primops.Spec newBco = Primops.spec(OP_NEW_BCO);
    check("newBCO registered shape", newBco.arity() == 6 && newBco.results() == 2
        && newBco.argReps().equals(
            List.of(Rep.UNLIFTED, Rep.UNLIFTED, Rep.UNLIFTED, Rep.INT, Rep.UNLIFTED, Rep.VOID))
        && newBco.resultReps().equals(List.of(Rep.VOID, Rep.LIFTED))
        && newBco.emitter() == FAMILY.emitters().get(OP_NEW_BCO)
        && !Primops.isControlEffect(OP_NEW_BCO));
    check("newBCO registered poly", !Primops.argRepPoly(OP_NEW_BCO, 0)
        && !Primops.argRepPoly(OP_NEW_BCO, 1) && !Primops.argRepPoly(OP_NEW_BCO, 2)
        && !Primops.argRepPoly(OP_NEW_BCO, 3) && !Primops.argRepPoly(OP_NEW_BCO, 4)
        && !Primops.argRepPoly(OP_NEW_BCO, 5) && !Primops.resultRepPoly(OP_NEW_BCO, 0)
        && !Primops.resultRepPoly(OP_NEW_BCO, 1));
    check("mkApUpd0 registered supported", Primops.supported(OP_MK_AP_UPD0));
    Primops.Spec mk = Primops.spec(OP_MK_AP_UPD0);
    check("mkApUpd0 registered shape", mk.arity() == 1 && mk.results() == 1
        && mk.argReps().equals(List.of(Rep.LIFTED))
        && mk.resultReps().equals(List.of(Rep.LIFTED))
        && mk.emitter() == FAMILY.emitters().get(OP_MK_AP_UPD0)
        && !Primops.isControlEffect(OP_MK_AP_UPD0));
    // Bare `a` is lifted-kind (genprimopcode alphaTyVarSpec), not
    // lev-poly: the old A1 bare-var rule is explicitly not copied into
    // new rows, so NEITHER poly arm holds here.
    check("mkApUpd0 registered poly", !Primops.argRepPoly(OP_MK_AP_UPD0, 0)
        && !Primops.resultRepPoly(OP_MK_AP_UPD0, 0));
    System.out.println("bco-registered " + checks);
  }

  public static void main(String[] args) throws Throwable {
    checks = 0;
    if (args.length > 1 || (args.length == 1 && !args[0].equals("registered"))) {
      throw new IllegalArgumentException("usage: BcoFamilyCheck [registered]");
    }
    guards();
    handlerGuards();
    executionNewBco(true);
    executionNewBco(false);
    executionMkApUpd0(true);
    executionMkApUpd0(false);
    faultLegs();
    if (args.length == 1) {
      registeredMode();
      return;
    }
    System.out.println("bco-emit-checks " + checks);
  }
}
