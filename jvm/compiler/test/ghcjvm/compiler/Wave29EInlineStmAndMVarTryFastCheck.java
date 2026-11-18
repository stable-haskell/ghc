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
import ghcjvm.rts.AtomicallyFrame;
import ghcjvm.rts.CatchRetryFrame;
import ghcjvm.rts.Code;
import ghcjvm.rts.ContinueResume;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.FiberState;
import ghcjvm.rts.Info;
import ghcjvm.rts.Loader;
import ghcjvm.rts.MVar;
import ghcjvm.rts.Pap;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stm;
import ghcjvm.rts.StmTxn;
import ghcjvm.rts.Stop;
import ghcjvm.rts.TVar;
import java.lang.classfile.ClassBuilder;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Instruction;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;

/**
 * Wave 29E verification: inline {@link Abi#RETURN} fast paths for
 * {@code atomically#} / {@code catchRetry#} (RTS
 * {@code AtomicallyFrame.finishInline} /
 * {@code CatchRetryFrame.finishInline} plus the {@code StmFamily} emission),
 * the {@code MVar.put} redundant-monitor fix, and the zero-clear
 * {@code tryPutMVar#} direct path ({@code MVar.tryPutDirect}).
 *
 * <p>Covers tail and non-tail inline commit, the inner-{@code ApplyFrame}
 * guard (over-saturated STM actions stay exact), {@code retry#} into the
 * {@code orElse} right branch, the async {@code pollFlags} fuel-zero bounce
 * guard on commit, and the {@code MVar} put/take/tryPut/tryTake fast paths.
 * Passes identically with and without {@code -Dghcjvm.fastRuntime=true} (the
 * inline-commit fast path additionally returns {@link Integer#MIN_VALUE} and
 * consumes one fuel unit only when the fast runtime is armed).
 */
public final class Wave29EInlineStmAndMVarTryFastCheck {
  private static int checks;

  private static void check(String label, boolean ok, String detail) {
    checks++;
    if (!ok) {
      throw new AssertionError("Wave29EInlineStmAndMVarTryFastCheck failed: " + label
          + " (" + detail + ")");
    }
  }

  private static final boolean FAST = Boolean.getBoolean("ghcjvm.allowUserFfi")
      || Boolean.getBoolean("ghcjvm.fastRuntime");

  private static Ident localIdent(String name, int ordinal) {
    return new Ident(name, "value", null, null, "var", name, null, ordinal);
  }

  private static final Ident ACTION = localIdent("action", 0);
  private static final Ident LEFT = localIdent("left", 1);
  private static final Ident RIGHT = localIdent("right", 2);
  private static final Ident STATE = localIdent("state", 3);
  private static final StmFamily STM_FAMILY = new StmFamily();
  private static final MVarFamily MVAR_FAMILY = new MVarFamily();
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_MVAR = ClassDesc.of("ghcjvm.rts.MVar");

  private Wave29EInlineStmAndMVarTryFastCheck() {}

  /** STM action probe: optionally writes a TVar, delivers {@code result}, returns. */
  private static final class ProbeAction extends Code {
    final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "w29eProbe", 0, 0, 1, 0, 0);
    private final Object result;
    private final TVar tvar;
    private final Object write;

    ProbeAction(Object result) {
      this(result, null, null);
    }

    ProbeAction(Object result, TVar tvar, Object write) {
      this.result = result;
      this.tvar = tvar;
      this.write = write;
    }

    @Override
    public int run(int label, Fiber f) {
      if (tvar != null) {
        Stm.writeTVar(f, tvar, write);
      }
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** STM action probe that retries immediately. */
  private static final class RetryAction extends Code {
    final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "w29eRetry", 0, 0, 1, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return Stm.retry(f);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // ---------------------------------------------------------- RTS unit paths

  private static void atomicallyFinishInlineCommit() {
    TVar tv = Stm.newTVar("before");
    ProbeAction action = new ProbeAction("commit-value", tv, "after");
    Object actionPap = Pap.ofFunction(action.self);
    Fiber f = new Fiber(1024, 1 << 14, false);
    check("atomically push", AtomicallyFrame.push(f, actionPap), "push failed");
    int depth = f.stackDepthRefs();
    StmTxn child = f.currentTxn;
    check("atomically child installed", child != null, "no txn");
    // Simulate the compiled action having run: TVar write + result register.
    Stm.writeTVar(f, tv, "after");
    f.r[0] = "commit-value";
    long fuelBefore = f.fuel;
    int st = AtomicallyFrame.finishInline(f, depth);
    if (FAST) {
      check("atomically inline MIN_VALUE in fast mode", st == Integer.MIN_VALUE, "st=" + st);
      check("atomically fuel consumed", f.fuel == fuelBefore - 1,
          "fuel=" + f.fuel + " before=" + fuelBefore);
    } else {
      check("atomically bounce RETURN by default", st == Abi.RETURN, "st=" + st);
      check("atomically fuel kept by default", f.fuel == fuelBefore, "fuel=" + f.fuel);
    }
    check("atomically stack drained", f.stackDepthRefs() == 0,
        "refs=" + f.stackDepthRefs());
    check("atomically txn restored", f.currentTxn == null, "txn=" + f.currentTxn);
    check("atomically result kept", "commit-value".equals(f.r[0]), "r0=" + f.r[0]);
    check("atomically TVar committed", "after".equals(tv.readRaw()), "tv=" + tv.readRaw());
  }

  private static void atomicallyFinishInlineInnerGuard() {
    ProbeAction action = new ProbeAction("guarded");
    Object actionPap = Pap.ofFunction(action.self);
    Fiber f = new Fiber(1024, 1 << 14, false);
    check("guard push", AtomicallyFrame.push(f, actionPap), "push failed");
    int depth = f.stackDepthRefs();
    StmTxn child = f.currentTxn;
    // Over-saturated shape: an inner frame sits above FRAME when the action
    // completes synchronously (e.g. ApplyFrame.voidFrame from a curried call).
    Info innerFrame = Stop.frame(1, 0);
    f.pushInfo(innerFrame);
    long fuelBefore = f.fuel;
    int st = AtomicallyFrame.finishInline(f, depth);
    check("guard declines with inner frame", st == Abi.RETURN, "st=" + st);
    check("guard keeps inner frame + FRAME", f.stackDepthRefs() == depth + 1
        && f.topInfo() == innerFrame, "refs=" + f.stackDepthRefs());
    check("guard keeps child txn", f.currentTxn == child, "txn moved");
    check("guard consumes no fuel", f.fuel == fuelBefore, "fuel=" + f.fuel);
    f.popR();
    int st2 = AtomicallyFrame.finishInline(f, depth);
    if (FAST) {
      check("guard commits after inner pop", st2 == Integer.MIN_VALUE, "st=" + st2);
    } else {
      check("guard bounces after inner pop", st2 == Abi.RETURN, "st=" + st2);
    }
    check("guard stack drained", f.stackDepthRefs() == 0, "refs=" + f.stackDepthRefs());
    check("guard txn restored", f.currentTxn == null, "txn=" + f.currentTxn);
  }

  private static void atomicallyFinishInlineRetryGuard() {
    ProbeAction action = new ProbeAction("retry-guard");
    Object actionPap = Pap.ofFunction(action.self);
    Fiber f = new Fiber(1024, 1 << 14, false);
    check("retry-guard push", AtomicallyFrame.push(f, actionPap), "push failed");
    int depth = f.stackDepthRefs();
    StmTxn child = f.currentTxn;
    child.requestRetry();
    int st = AtomicallyFrame.finishInline(f, depth);
    check("retry-guard bounces", st == Abi.RETURN, "st=" + st);
    check("retry-guard keeps FRAME", f.topInfo() == AtomicallyFrame.frame(),
        "top=" + f.topInfo());
    check("retry-guard keeps depth", f.stackDepthRefs() == depth, "refs=" + f.stackDepthRefs());
    check("retry-guard keeps child txn", f.currentTxn == child, "txn moved");
  }

  private static void atomicallyFinishInlinePollGuard() {
    TVar tv = Stm.newTVar("p0");
    ProbeAction action = new ProbeAction("poll-value", tv, "p1");
    Object actionPap = Pap.ofFunction(action.self);
    Fiber f = new Fiber(1024, 1 << 14, false);
    check("poll push", AtomicallyFrame.push(f, actionPap), "push failed");
    int depth = f.stackDepthRefs();
    // Simulate the compiled action having run: TVar write + result register.
    Stm.writeTVar(f, tv, "p1");
    f.r[0] = "poll-value";
    f.pollFlags = 1;
    int st = AtomicallyFrame.finishInline(f, depth);
    check("poll bounces", st == Abi.RETURN, "st=" + st);
    check("poll zeroes fuel", f.fuel == 0L, "fuel=" + f.fuel);
    check("poll still commits", "p1".equals(tv.readRaw()), "tv=" + tv.readRaw());
    check("poll restores txn", f.currentTxn == null, "txn=" + f.currentTxn);
    check("poll drains stack", f.stackDepthRefs() == 0, "refs=" + f.stackDepthRefs());
  }

  private static void atomicallyFinishInlineChecking() {
    ProbeAction action = new ProbeAction("checking-value");
    Object actionPap = Pap.ofFunction(action.self);
    Fiber f = new Fiber(1024, 1 << 14, true);
    check("checking push", AtomicallyFrame.push(f, actionPap), "push failed");
    int depth = f.stackDepthRefs();
    long fuelBefore = f.fuel;
    int st = AtomicallyFrame.finishInline(f, depth);
    check("checking always bounces", st == Abi.RETURN, "st=" + st);
    check("checking consumes no fuel", f.fuel == fuelBefore, "fuel=" + f.fuel);
    check("checking commits", f.currentTxn == null && f.stackDepthRefs() == 0,
        "txn=" + f.currentTxn);
  }

  private static void catchRetryFinishInlineMerge() {
    TVar tv = Stm.newTVar("left-before");
    ProbeAction left = new ProbeAction("left-value", tv, "left-after");
    ProbeAction right = new ProbeAction("right-unused");
    Fiber f = new Fiber(1024, 1 << 14, false);
    StmTxn outer = new StmTxn(new ArrayList<>());
    f.currentTxn = outer;
    check("catchRetry push",
        CatchRetryFrame.push(f, Pap.ofFunction(left.self), Pap.ofFunction(right.self)),
        "push failed");
    int depth = f.stackDepthRefs();
    // Simulate the compiled left branch: it wrote the TVar into the child txn.
    Stm.writeTVar(f, tv, "left-after");
    f.r[0] = "left-value";
    long fuelBefore = f.fuel;
    int st = CatchRetryFrame.finishInline(f, depth);
    if (FAST) {
      check("catchRetry inline MIN_VALUE in fast mode", st == Integer.MIN_VALUE, "st=" + st);
      check("catchRetry fuel consumed", f.fuel == fuelBefore - 1,
          "fuel=" + f.fuel + " before=" + fuelBefore);
    } else {
      check("catchRetry bounce RETURN by default", st == Abi.RETURN, "st=" + st);
      check("catchRetry fuel kept by default", f.fuel == fuelBefore, "fuel=" + f.fuel);
    }
    check("catchRetry stack drained", f.stackDepthRefs() == 0, "refs=" + f.stackDepthRefs());
    check("catchRetry restores outer", f.currentTxn == outer, "txn=" + f.currentTxn);
    check("catchRetry result kept", "left-value".equals(f.r[0]), "r0=" + f.r[0]);
    StmTxn.Outcome out = outer.finish(f, false);
    check("catchRetry outer commits", out == StmTxn.Outcome.COMMITTED, "out=" + out);
    check("catchRetry TVar merged", "left-after".equals(tv.readRaw()), "tv=" + tv.readRaw());
  }

  private static void catchRetryFinishInlineGuards() {
    ProbeAction left = new ProbeAction("guard-left");
    ProbeAction right = new ProbeAction("guard-right");
    // Inner-frame guard.
    Fiber f = new Fiber(1024, 1 << 14, false);
    f.currentTxn = new StmTxn(new ArrayList<>());
    StmTxn outer = f.currentTxn;
    check("guard push",
        CatchRetryFrame.push(f, Pap.ofFunction(left.self), Pap.ofFunction(right.self)),
        "push failed");
    int depth = f.stackDepthRefs();
    StmTxn child = f.currentTxn;
    Info innerFrame = Stop.frame(1, 0);
    f.pushInfo(innerFrame);
    int st = CatchRetryFrame.finishInline(f, depth);
    check("guard declines with inner frame", st == Abi.RETURN, "st=" + st);
    check("guard keeps stack", f.stackDepthRefs() == depth + 1 && f.topInfo() == innerFrame,
        "refs=" + f.stackDepthRefs());
    check("guard keeps child", f.currentTxn == child, "txn moved");
    f.popR();
    // Poll guard: merge still happens, then fuel zeroes + bounce.
    f.pollFlags = 1;
    int st2 = CatchRetryFrame.finishInline(f, depth);
    check("poll bounces", st2 == Abi.RETURN, "st=" + st2);
    check("poll zeroes fuel", f.fuel == 0L, "fuel=" + f.fuel);
    check("poll restores outer", f.currentTxn == outer, "txn=" + f.currentTxn);
    check("poll drains stack", f.stackDepthRefs() == 0, "refs=" + f.stackDepthRefs());
    // Checking fiber: merge happens, always bounces.
    Fiber c = new Fiber(1024, 1 << 14, true);
    c.currentTxn = new StmTxn(new ArrayList<>());
    check("checking push",
        CatchRetryFrame.push(c, Pap.ofFunction(left.self), Pap.ofFunction(right.self)),
        "push failed");
    int cdepth = c.stackDepthRefs();
    long cfuel = c.fuel;
    int cst = CatchRetryFrame.finishInline(c, cdepth);
    check("checking always bounces", cst == Abi.RETURN, "st=" + cst);
    check("checking consumes no fuel", c.fuel == cfuel, "fuel=" + c.fuel);
  }

  private static void retryToOrElseRecovery() throws Exception {
    RetryAction left = new RetryAction();
    ProbeAction right = new ProbeAction("right-value");
    Object leftPap = Pap.ofFunction(left.self);
    Object rightPap = Pap.ofFunction(right.self);
    Fiber f = new Fiber(50_000, 1 << 16, false);
    f.pushInfo(Stop.frame(0, 1));
    StmTxn outer = new StmTxn(new ArrayList<>());
    f.currentTxn = outer;
    check("recovery push", CatchRetryFrame.push(f, leftPap, rightPap), "push failed");
    int st = Stm.enterNullaryAction(f, leftPap);
    check("recovery enters left", st == Abi.CONTINUE && f.next == left.self, "st=" + st);
    int done = Dispatcher.run(f);
    check("recovery completes", done == Abi.DONE && f.faultMessage() == null,
        "st=" + done + " fault=" + f.faultMessage());
    check("recovery took right branch", "right-value".equals(f.r[0]), "r0=" + f.r[0]);
    check("recovery restores outer", f.currentTxn == outer, "txn=" + f.currentTxn);
    check("recovery drains stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
        "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
  }

  // ------------------------------------------------------- emission bytecode

  private static Codegen codegen(String name) throws Admission.Inconsistent {
    Doc doc = new Doc("w29e-test", name, List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  private static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  private static Codegen.Method tailMethod(Codegen cg, CodeBuilder cb, Ident... refs) {
    Codegen.Method m = cg.new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
    int slot = 2;
    for (Ident id : refs) {
      m.locals.put(id.key(), new Codegen.Local(slot++, true));
    }
    m.zeroWidth.add(STATE.key());
    m.next = slot;
    return m;
  }

  private static OpE atomicallyOp() {
    return new OpE(new Op("primop", "atomically#", null, null, null, null, null),
        List.of(new VarArg(ACTION), new VarArg(STATE)), List.of(Rep.LIFTED), null);
  }

  private static OpE catchRetryOp() {
    return new OpE(new Op("primop", "catchRetry#", null, null, null, null, null),
        List.of(new VarArg(LEFT), new VarArg(RIGHT), new VarArg(STATE)),
        List.of(Rep.LIFTED), null);
  }

  private static List<Instruction> instructions(byte[] bytes) {
    return ClassFile.of().parse(bytes).methods().stream()
        .flatMap(method -> method.code().stream())
        .flatMap(code -> code.elementStream())
        .filter(Instruction.class::isInstance).map(Instruction.class::cast).toList();
  }

  private static List<InvokeInstruction> staticCalls(List<Instruction> code, String owner,
      String name) {
    return code.stream()
        .filter(InvokeInstruction.class::isInstance).map(InvokeInstruction.class::cast)
        .filter(call -> call.opcode() == Opcode.INVOKESTATIC
            && call.method().owner().asInternalName().equals(owner)
            && call.method().name().stringValue().equals(name))
        .toList();
  }

  private static List<InvokeInstruction> virtualCalls(List<Instruction> code, String owner,
      String name) {
    return code.stream()
        .filter(InvokeInstruction.class::isInstance).map(InvokeInstruction.class::cast)
        .filter(call -> call.opcode() == Opcode.INVOKEVIRTUAL
            && call.method().owner().asInternalName().equals(owner)
            && call.method().name().stringValue().equals(name))
        .toList();
  }

  private static byte[] emitAtomicallyTailBytes() throws Exception {
    Codegen cg = codegen("W29EAtomTail");
    CodegenCtx ctx = context(cg);
    MethodTypeDesc descriptor = MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_Object,
        CD_FIBER, ConstantDescs.CD_Object);
    return ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.W29EAtomTailProbe"),
        clb -> clb.withMethodBody("run", descriptor, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> {
              try {
                STM_FAMILY.handlers().get("atomically#").lower(atomicallyOp(),
                    new Codegen.Tail(), tailMethod(cg, cb, ACTION), ctx);
              } catch (Codegen.Failure failure) {
                throw new IllegalStateException(failure);
              }
            }));
  }

  private static byte[] emitCatchRetryTailBytes() throws Exception {
    Codegen cg = codegen("W29ECatchTail");
    CodegenCtx ctx = context(cg);
    MethodTypeDesc descriptor = MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_Object,
        CD_FIBER, ConstantDescs.CD_Object, ConstantDescs.CD_Object);
    return ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.W29ECatchTailProbe"),
        clb -> clb.withMethodBody("run", descriptor,
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> {
              try {
                STM_FAMILY.handlers().get("catchRetry#").lower(catchRetryOp(),
                    new Codegen.Tail(), tailMethod(cg, cb, LEFT, RIGHT), ctx);
              } catch (Codegen.Failure failure) {
                throw new IllegalStateException(failure);
              }
            }));
  }

  private static void stmEmissionBytecode() throws Exception {
    // atomically# tail emission.
    byte[] atomBytes = emitAtomicallyTailBytes();
    check("atomically tail verifies", ClassFile.of().verify(atomBytes).isEmpty(), "verify");
    List<Instruction> atomCode = instructions(atomBytes);
    check("atomically one push",
        staticCalls(atomCode, "ghcjvm/rts/AtomicallyFrame", "push").size() == 1, "push");
    List<InvokeInstruction> atomFinish =
        staticCalls(atomCode, "ghcjvm/rts/AtomicallyFrame", "finishInline");
    check("atomically one finishInline", atomFinish.size() == 1, "finishInline");
    check("atomically finishInline (Fiber,I)I", atomFinish.get(0).typeSymbol().equals(
        MethodTypeDesc.of(ConstantDescs.CD_int, CD_FIBER, ConstantDescs.CD_int)), "descriptor");
    check("atomically no Stm.enterNullaryAction",
        staticCalls(atomCode, "ghcjvm/rts/Stm", "enterNullaryAction").isEmpty(), "old path");
    // catchRetry# tail emission.
    byte[] catchBytes = emitCatchRetryTailBytes();
    check("catchRetry tail verifies", ClassFile.of().verify(catchBytes).isEmpty(), "verify");
    List<Instruction> catchCode = instructions(catchBytes);
    check("catchRetry one push",
        staticCalls(catchCode, "ghcjvm/rts/CatchRetryFrame", "push").size() == 1, "push");
    check("catchRetry one finishInline",
        staticCalls(catchCode, "ghcjvm/rts/CatchRetryFrame", "finishInline").size() == 1,
        "finishInline");
    check("catchRetry no Stm.enterNullaryAction",
        staticCalls(catchCode, "ghcjvm/rts/Stm", "enterNullaryAction").isEmpty(), "old path");
    // tryPutMVar# emitter: direct un-staged call, zero bank traffic.
    byte[] tryPutBytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.W29ETryPutProbe"),
        clb -> clb.withMethodBody("run",
            MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, CD_FIBER, CD_MVAR,
                ConstantDescs.CD_Object),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> {
              MVAR_FAMILY.emitters().get("tryPutMVar#").emit(cb, new int[] {2, 3},
                  new int[] {4});
              cb.lload(4);
              cb.lreturn();
            }));
    check("tryPutMVar# verifies", ClassFile.of().verify(tryPutBytes).isEmpty(), "verify");
    List<Instruction> tryPutCode = instructions(tryPutBytes);
    List<InvokeInstruction> direct = virtualCalls(tryPutCode, "ghcjvm/rts/MVar", "tryPutDirect");
    check("tryPutMVar# one tryPutDirect", direct.size() == 1, "count=" + direct.size());
    check("tryPutDirect (Fiber,Object)J", direct.get(0).typeSymbol().equals(
        MethodTypeDesc.of(ConstantDescs.CD_long, CD_FIBER, ConstantDescs.CD_Object)),
        "descriptor");
    check("tryPutMVar# no clearResultBank", tryPutCode.stream()
        .filter(InvokeInstruction.class::isInstance).map(InvokeInstruction.class::cast)
        .noneMatch(call -> call.method().name().stringValue().equals("clearResultBank")),
        "clearResultBank emitted");
    check("tryPutMVar# no bank traffic", tryPutCode.stream()
        .filter(FieldInstruction.class::isInstance).map(FieldInstruction.class::cast)
        .noneMatch(field -> field.field().owner().asInternalName().equals("ghcjvm/rts/Fiber")
            && (field.field().name().stringValue().equals("r")
                || field.field().name().stringValue().equals("w"))),
        "bank field emitted");
    check("tryTakeMVar# still staged tryTake",
        virtualCalls(instructions(emitTryTakeProbe()), "ghcjvm/rts/MVar", "tryTake").size() == 1,
        "tryTake");
    check("tryReadMVar# still staged tryRead",
        virtualCalls(instructions(emitTryReadProbe()), "ghcjvm/rts/MVar", "tryRead").size() == 1,
        "tryRead");
  }

  private static byte[] emitTryTakeProbe() {
    return ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.W29ETryTakeProbe"),
        clb -> clb.withMethodBody("run",
            MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, CD_FIBER, CD_MVAR),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> {
              MVAR_FAMILY.emitters().get("tryTakeMVar#").emit(cb, new int[] {2},
                  new int[] {4, 6});
              cb.return_();
            }));
  }

  private static byte[] emitTryReadProbe() {
    return ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.W29ETryReadProbe"),
        clb -> clb.withMethodBody("run",
            MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, CD_FIBER, CD_MVAR),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> {
              MVAR_FAMILY.emitters().get("tryReadMVar#").emit(cb, new int[] {2},
                  new int[] {4, 6});
              cb.return_();
            }));
  }

  // --------------------------------------------- compiled execution (Dispatcher)

  private static void executionTailAtomically() throws Throwable {
    byte[] bytes = emitAtomicallyTailBytes();
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    MethodHandle run = lookup.findStatic(lookup.lookupClass(), "run",
        MethodType.methodType(int.class, Object.class, Fiber.class, Object.class));
    TVar tv = Stm.newTVar("e0");
    ProbeAction action = new ProbeAction("tail-atom", tv, "e1");
    Object actionPap = Pap.ofFunction(action.self);
    Fiber f = new Fiber(50_000, 1 << 16, false);
    f.pushInfo(Stop.frame(0, 1));
    int st = (int) run.invokeExact(new Object(), f, actionPap);
    check("tail atomically enters", st == Abi.CONTINUE && f.next == action.self, "st=" + st);
    check("tail atomically frame installed", f.topInfo() == AtomicallyFrame.frame(), "top");
    int done = Dispatcher.run(f);
    check("tail atomically DONE", done == Abi.DONE && f.faultMessage() == null,
        "st=" + done + " fault=" + f.faultMessage());
    check("tail atomically result", "tail-atom".equals(f.r[0]), "r0=" + f.r[0]);
    check("tail atomically committed", "e1".equals(tv.readRaw()), "tv=" + tv.readRaw());
    check("tail atomically clean",
        f.currentTxn == null && f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
        "txn=" + f.currentTxn);
  }

  private static void executionTailCatchRetry() throws Throwable {
    byte[] bytes = emitCatchRetryTailBytes();
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    MethodHandle run = lookup.findStatic(lookup.lookupClass(), "run",
        MethodType.methodType(int.class, Object.class, Fiber.class, Object.class, Object.class));
    TVar tv = Stm.newTVar("c0");
    ProbeAction left = new ProbeAction("tail-left", tv, "c1");
    ProbeAction right = new ProbeAction("tail-right-unused");
    Object leftPap = Pap.ofFunction(left.self);
    Object rightPap = Pap.ofFunction(right.self);
    Fiber f = new Fiber(50_000, 1 << 16, false);
    f.pushInfo(Stop.frame(0, 1));
    StmTxn outer = new StmTxn(new ArrayList<>());
    f.currentTxn = outer;
    int st = (int) run.invokeExact(new Object(), f, leftPap, rightPap);
    check("tail catchRetry enters", st == Abi.CONTINUE && f.next == left.self, "st=" + st);
    check("tail catchRetry frame installed", f.topInfo() == CatchRetryFrame.frame(), "top");
    int done = Dispatcher.run(f);
    check("tail catchRetry DONE", done == Abi.DONE && f.faultMessage() == null,
        "st=" + done + " fault=" + f.faultMessage());
    check("tail catchRetry left won", "tail-left".equals(f.r[0]), "r0=" + f.r[0]);
    StmTxn.Outcome tailOut = outer.finish(f, false);
    check("tail catchRetry outer commits", tailOut == StmTxn.Outcome.COMMITTED, "out=" + tailOut);
    check("tail catchRetry merged", "c1".equals(tv.readRaw()), "tv=" + tv.readRaw());
    check("tail catchRetry clean",
        f.currentTxn == outer && f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
        "txn=" + f.currentTxn);
  }

  private static Codegen.BlockSpec block(Codegen cg, int kind, String name) throws Exception {
    Method method = Codegen.class.getDeclaredMethod("newBlock", int.class, String.class);
    method.setAccessible(true);
    return (Codegen.BlockSpec) method.invoke(cg, kind, name);
  }

  private static void takeReg(CodeBuilder cb, int register, int local) {
    cb.aload(1);
    cb.ldc(register);
    cb.invokevirtual(CD_FIBER, "takeR",
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_int));
    cb.astore(local);
  }

  private static Code runNonTail(boolean catchRetry) throws Exception {
    String module = "W29ENonTail" + (catchRetry ? "Catch" : "Atom");
    Doc doc = new Doc("w29e-test", module, List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("0", Map.of()));
    Codegen cg = new Codegen(new Admission(Map.of(module, doc)), doc, Map.of());
    Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    CodegenCtx ctx = (CodegenCtx) field.get(cg);
    Codegen.BlockSpec entry = block(cg, Abi.FUNCTION, "w29e-entry");
    entry.wordArgs = 0;
    entry.refArgs = catchRetry ? 2 : 1;
    entry.formalArity = catchRetry ? 2 : 1;
    Codegen.BlockSpec after = block(cg, Abi.JOIN, "w29e-after");
    after.wordArgs = 0;
    after.refArgs = 1;
    after.body = cb -> {
      takeReg(cb, 0, 8);
      cb.ldc(1);
      cb.anewarray(ConstantDescs.CD_Object);
      cb.astore(9);
      cb.aload(9);
      cb.iconst_0();
      cb.aload(8);
      cb.aastore();
      cb.aload(1);
      cb.getfield(CD_FIBER, "r", ConstantDescs.CD_Object.arrayType());
      cb.iconst_0();
      cb.aload(9);
      cb.aastore();
      cb.ldc(Abi.RETURN);
      cb.ireturn();
    };
    Codegen.Cont continuation = new Codegen.ToBlock(after.label, List.of(), List.of(Rep.LIFTED));
    entry.body = cb -> {
      takeReg(cb, 0, 4);
      if (catchRetry) {
        takeReg(cb, 1, 5);
      }
      Codegen.Method m = cg.new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
      if (catchRetry) {
        m.locals.put(LEFT.key(), new Codegen.Local(4, true));
        m.locals.put(RIGHT.key(), new Codegen.Local(5, true));
      } else {
        m.locals.put(ACTION.key(), new Codegen.Local(4, true));
      }
      m.zeroWidth.add(STATE.key());
      m.next = 10;
      try {
        if (catchRetry) {
          STM_FAMILY.handlers().get("catchRetry#").lower(catchRetryOp(), continuation, m, ctx);
        } else {
          STM_FAMILY.handlers().get("atomically#").lower(atomicallyOp(), continuation, m, ctx);
        }
      } catch (Codegen.Failure failed) {
        throw new IllegalStateException(failed);
      }
    };
    Method build = Codegen.class.getDeclaredMethod("buildClass", ClassBuilder.class);
    build.setAccessible(true);
    byte[] bytes = ClassFile.of().build(
        ClassDesc.ofInternalName(Codegen.classNameOf("w29e-test", module)), clb -> {
          try {
            build.invoke(cg, clb);
          } catch (IllegalAccessException | InvocationTargetException failed) {
            throw new IllegalStateException(failed);
          }
        });
    String internalName = Codegen.classNameOf("w29e-test", module);
    Loader loader = new Loader(Map.of(internalName, bytes));
    Class<?> generated = loader.load(internalName, internalName);
    check("non-tail class verifies",
        ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(
            ClassHierarchyResolver.ofClassLoading(loader))).verify(bytes).isEmpty(),
        "verify");
    return (Code) generated.getConstructor(Info[].class, Object[].class, Info[].class)
        .newInstance(new Info[0], new Object[0], new Info[0]);
  }

  private static void executionNonTail(boolean catchRetry) throws Exception {
    TVar tv = Stm.newTVar("n0");
    ProbeAction first =
        new ProbeAction(catchRetry ? "noncatch-left" : "nonatom", tv, "n1");
    ProbeAction second = new ProbeAction("noncatch-right-unused");
    Code code = runNonTail(catchRetry);
    Fiber f = new Fiber(50_000, 1 << 16, false);
    f.pushInfo(Stop.frame(0, 1));
    StmTxn outer = new StmTxn(new ArrayList<>());
    if (catchRetry) {
      f.currentTxn = outer;
    }
    f.r[0] = Pap.ofFunction(first.self);
    if (catchRetry) {
      f.r[1] = Pap.ofFunction(second.self);
    }
    f.next = code.info(0);
    int done = Dispatcher.run(f);
    check("non-tail DONE (" + catchRetry + ")", done == Abi.DONE && f.faultMessage() == null,
        "st=" + done + " fault=" + f.faultMessage());
    check("non-tail result (" + catchRetry + ")",
        f.r[0] instanceof Object[] boxed && boxed.length == 1
            && (catchRetry ? "noncatch-left" : "nonatom").equals(boxed[0]),
        "r0=" + f.r[0]);
    if (catchRetry) {
      StmTxn.Outcome nonTailOut = outer.finish(f, false);
      check("non-tail outer commits", nonTailOut == StmTxn.Outcome.COMMITTED,
          "out=" + nonTailOut);
    }
    check("non-tail committed (" + catchRetry + ")", "n1".equals(tv.readRaw()),
        "tv=" + tv.readRaw());
    if (catchRetry) {
      check("non-tail outer restored", f.currentTxn == outer, "txn=" + f.currentTxn);
    } else {
      check("non-tail txn restored", f.currentTxn == null, "txn=" + f.currentTxn);
    }
    check("non-tail clean (" + catchRetry + ")",
        f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
        "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
  }

  // ------------------------------------------------------------------ MVar paths

  private static void mvarFastPaths() {
    // Uncontended put/take roundtrip through the fixed MVar.put monitor shape.
    MVar m = new MVar();
    Fiber f = new Fiber(1024, 1024, false);
    f.r[1] = "v";
    check("put CONTINUE", m.put(f) == Abi.CONTINUE, "st");
    check("put full", m.isFull(), "empty");
    Fiber t = new Fiber(1024, 1024, false);
    check("take CONTINUE", m.take(t) == Abi.CONTINUE, "st");
    check("take value", "v".equals(t.r[0]) && t.r[1] == null, "r0=" + t.r[0]);
    check("take empty", m.isEmpty(), "full");
    // tryPutDirect fast path: flag + zero bank traffic.
    MVar m2 = new MVar();
    Fiber g = new Fiber(1024, 1024, false);
    Arrays.fill(g.r, "SENTINEL-R");
    Arrays.fill(g.w, 0x123456789abcdef0L);
    long flag = m2.tryPutDirect(g, "hello");
    check("tryPutDirect fast 1", flag == 1L, "flag=" + flag);
    check("tryPutDirect fast bank untouched",
        Arrays.stream(g.r).allMatch("SENTINEL-R"::equals)
            && Arrays.stream(g.w).allMatch(w -> w == 0x123456789abcdef0L),
        "bank clobbered");
    Fiber t2 = new Fiber(1024, 1024, false);
    check("direct put readable", m2.take(t2) == Abi.CONTINUE && "hello".equals(t2.r[0]),
        "r0=" + t2.r[0]);
    // tryPutDirect slow path (full cell): delegates, returns 0, keeps the old value.
    Fiber fill = new Fiber(1024, 1024, false);
    fill.r[1] = "old";
    check("slow setup put", m2.put(fill) == Abi.CONTINUE, "st");
    Fiber g2 = new Fiber(1024, 1024, false);
    g2.r[1] = "SCRATCH";
    long flag2 = m2.tryPutDirect(g2, "new");
    check("tryPutDirect slow 0", flag2 == 0L, "flag=" + flag2);
    Fiber t3 = new Fiber(1024, 1024, false);
    check("slow keeps old", m2.take(t3) == Abi.CONTINUE && "old".equals(t3.r[0]),
        "r0=" + t3.r[0]);
    // tryTake/tryRead fast paths: empty miss and full hit, zero parking.
    MVar m3 = new MVar();
    Fiber h = new Fiber(1024, 1024, false);
    h.w[0] = 0x123456789abcdef0L;
    check("tryTake empty CONTINUE", m3.tryTake(h) == Abi.CONTINUE, "st");
    check("tryTake empty flag 0", h.w[0] == 0L, "w0=" + h.w[0]);
    Fiber p3 = new Fiber(1024, 1024, false);
    p3.r[1] = "full-v";
    check("tryTake setup put", m3.put(p3) == Abi.CONTINUE, "st");
    Fiber h2 = new Fiber(1024, 1024, false);
    check("tryTake full CONTINUE", m3.tryTake(h2) == Abi.CONTINUE, "st");
    check("tryTake full flag+value", h2.w[0] == 1L && "full-v".equals(h2.r[0]),
        "w0=" + h2.w[0] + " r0=" + h2.r[0]);
    Fiber p4 = new Fiber(1024, 1024, false);
    p4.r[1] = "read-v";
    check("tryRead setup put", m3.put(p4) == Abi.CONTINUE, "st");
    Fiber h3 = new Fiber(1024, 1024, false);
    check("tryRead full CONTINUE", m3.tryRead(h3) == Abi.CONTINUE, "st");
    check("tryRead full flag+value", h3.w[0] == 1L && "read-v".equals(h3.r[0]),
        "w0=" + h3.w[0] + " r0=" + h3.r[0]);
    check("tryRead keeps full", m3.isFull(), "consumed");
    MVar m4 = new MVar();
    Fiber h4 = new Fiber(1024, 1024, false);
    check("tryRead empty CONTINUE", m4.tryRead(h4) == Abi.CONTINUE, "st");
    check("tryRead empty flag 0", h4.w[0] == 0L, "w0=" + h4.w[0]);
    // Traced cells keep the exact trace lines through every path.
    List<String> trace = new ArrayList<>();
    MVar mt = new MVar(trace);
    Fiber tf = new Fiber(1024, 1024, false);
    tf.r[1] = "tv";
    check("traced put CONTINUE", mt.put(tf) == Abi.CONTINUE, "st");
    check("traced put note", trace.contains("mvar-put"), trace.toString());
    Fiber tt = new Fiber(1024, 1024, false);
    check("traced take CONTINUE", mt.take(tt) == Abi.CONTINUE, "st");
    check("traced take value", "tv".equals(tt.r[0]), "r0=" + tt.r[0]);
    check("traced take note", trace.contains("mvar-take"), trace.toString());
    Fiber tp = new Fiber(1024, 1024, false);
    tp.r[1] = "tp";
    check("traced tryPut CONTINUE", mt.tryPut(tp) == Abi.CONTINUE && tp.w[0] == 1L, "st");
    check("traced tryPut note", trace.contains("mvar-try-put"), trace.toString());
    Fiber tk = new Fiber(1024, 1024, false);
    check("traced tryTake CONTINUE", mt.tryTake(tk) == Abi.CONTINUE && tk.w[0] == 1L
        && "tp".equals(tk.r[0]), "st");
    Fiber tr = new Fiber(1024, 1024, false);
    tr.r[1] = "tr";
    check("traced refill", mt.put(tr) == Abi.CONTINUE, "st");
    Fiber tkr = new Fiber(1024, 1024, false);
    check("traced tryRead CONTINUE", mt.tryRead(tkr) == Abi.CONTINUE && tkr.w[0] == 1L
        && "tr".equals(tkr.r[0]), "st");
  }

  private static void mvarContendedPut() {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber taker = s.newFiber(0);
    taker.next = ContinueResume.frame();
    check("contended take parks", m.take(taker) == Abi.BLOCK, "st");
    Fiber putter = s.newFiber(0);
    putter.r[1] = "H";
    putter.next = ContinueResume.frame();
    check("contended put hands off", m.put(putter) == Abi.CONTINUE, "st");
    check("contended cell EMPTY after taker", !m.isFull(), "still FULL");
    s.caps.get(0).drainInbox();
    check("contended taker READY", taker.state == FiberState.READY, "got " + taker.state);
    check("contended taker saw H", "H".equals(taker.r[0]), "got " + taker.r[0]);
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: Wave29EInlineStmAndMVarTryFastCheck");
    }
    atomicallyFinishInlineCommit();
    atomicallyFinishInlineInnerGuard();
    atomicallyFinishInlineRetryGuard();
    atomicallyFinishInlinePollGuard();
    atomicallyFinishInlineChecking();
    catchRetryFinishInlineMerge();
    catchRetryFinishInlineGuards();
    retryToOrElseRecovery();
    stmEmissionBytecode();
    executionTailAtomically();
    executionTailCatchRetry();
    executionNonTail(false);
    executionNonTail(true);
    mvarFastPaths();
    mvarContendedPut();
    System.out.println(
        "Wave29EInlineStmAndMVarTryFastCheck: " + checks + " checks passed (fast=" + FAST + ")");
  }
}
