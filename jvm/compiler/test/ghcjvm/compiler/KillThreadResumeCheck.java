// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Capability;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.FiberState;
import ghcjvm.rts.FiberState;
import ghcjvm.rts.Info;
import ghcjvm.rts.Loader;
import ghcjvm.rts.RtsLock;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import ghcjvm.rts.ThreadId;
import java.lang.classfile.ClassBuilder;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.List;
import java.util.Map;

/**
 * killThread# emitted-code resume proof (Goal 0024): the production {@code
 * ThreadFamily} handler runs through production Codegen and the real {@link
 * Loader}, and staged schedulers drive delayed-acknowledgement kills. A
 * stale reference sentinel plus distinct live word/ref values cross the
 * handshake; the continuation resumes exactly once with values intact and
 * a cleared VOID result bank. Fast, dead-target, tail, and self-RAISE
 * siblings included. This proves emitted continuation/root behavior, not
 * compiled-Haskell qualification (that leg stays outstanding).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -Xverify:all -cp <classes>
 * ghcjvm.compiler.KillThreadResumeCheck}. No GHC/native/heavy gates.
 */
public final class KillThreadResumeCheck {
  private static final Ident TID = localIdent("tid", 3);
  private static final Ident EXC = localIdent("exc", 4);
  private static final Ident LIVEW = localIdent("livew", 5);
  private static final Ident LIVER = localIdent("liver", 6);
  private static final Ident STATE = localIdent("state", 7);
  private static final Handler HANDLER =
      new ThreadFamily().handlers().get("killThread#");
  private static final long LIVE_WORD = 0x117EBEEFL;
  private static final long MARK = 987654321L;
  private static final long GARBAGE_W = 0xC10BBE5L;
  private static int checks;

  private KillThreadResumeCheck() {}

  private static void check(String name, boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError(detail.isEmpty() ? name : name + ": " + detail);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private static Ident localIdent(String name, int ordinal) {
    return new Ident(name, "value", null, null, "var", name, null, ordinal);
  }

  private static OpE operation() {
    return new OpE(new Op("primop", "killThread#", null, null, null, null, null),
        List.of(new VarArg(TID), new VarArg(EXC), new VarArg(STATE)),
        List.of(), null);
  }

  private static Codegen codegen(String module) throws Admission.Inconsistent {
    Jstg.Doc doc = new Jstg.Doc("u", module, List.of(), List.of(),
        Map.of(), Map.of(), Map.of(), new Jstg.Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  private static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  private static Codegen.Method method(Codegen cg, CodeBuilder cb) {
    Codegen.Method m = cg.new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
    m.locals.put(TID.key(), new Codegen.Local(9, true));
    m.locals.put(EXC.key(), new Codegen.Local(10, true));
    // Longs occupy two slots: liveW takes 11-12, liveR takes 13.
    m.locals.put(LIVEW.key(), new Codegen.Local(11, false));
    m.locals.put(LIVER.key(), new Codegen.Local(13, true));
    m.zeroWidth.add(STATE.key());
    m.next = 14;
    return m;
  }

  /** Prologue: preset fiber registers into the handler's method locals. */
  private static void loadRegs(CodeBuilder cb) {
    loadRefReg(cb, 1, 9);
    loadRefReg(cb, 2, 10);
    loadRefReg(cb, 3, 13);
    cb.aload(1);
    cb.getfield(EmitterSupport.CD_FIBER, "w", ClassDesc.ofDescriptor("[J"));
    cb.ldc(1);
    cb.laload();
    cb.lstore(11);
  }

  private static void loadRefReg(CodeBuilder cb, int reg, int slot) {
    cb.aload(1);
    cb.getfield(EmitterSupport.CD_FIBER, "r", ClassDesc.ofDescriptor("[Ljava/lang/Object;"));
    cb.ldc(reg);
    cb.aaload();
    cb.astore(slot);
  }

  /**
   * Non-tail continuation body: increment the execution counter and stamp
   * the marker, proving resume ran it exactly once across later re-drives.
   */
  private static void outerBody(CodeBuilder cb) {
    cb.aload(1);
    cb.getfield(EmitterSupport.CD_FIBER, "w", ClassDesc.ofDescriptor("[J"));
    cb.ldc(3);
    cb.aload(1);
    cb.getfield(EmitterSupport.CD_FIBER, "w", ClassDesc.ofDescriptor("[J"));
    cb.ldc(3);
    cb.laload();
    cb.ldc(1L);
    cb.ladd();
    cb.lastore();
    cb.aload(1);
    cb.getfield(EmitterSupport.CD_FIBER, "w", ClassDesc.ofDescriptor("[J"));
    cb.ldc(2);
    cb.ldc(MARK);
    cb.lastore();
    cb.ldc(Abi.RETURN);
    cb.ireturn();
  }

  private record Emitted(byte[] bytes, ghcjvm.rts.Code code, String internalName) {}

  private static Emitted emit(boolean tail) throws Exception {
    String module = tail ? "KtTail" : "KtNonTail";
    Codegen cg = codegen(module);
    CodegenCtx ctx = context(cg);
    Codegen.BlockSpec entry = block(cg, Abi.FUNCTION, "local kill " + module);
    entry.wordArgs = 2;
    entry.refArgs = 4;
    entry.formalArity = 6;
    Codegen.Cont continuation;
    if (tail) {
      continuation = new Codegen.Tail();
    } else {
      Codegen.BlockSpec outer = block(cg, Abi.JOIN, "outer continuation");
      outer.wordArgs = 1;
      outer.refArgs = 1;
      outer.body = KillThreadResumeCheck::outerBody;
      continuation = new Codegen.ToBlock(outer.label, List.of(LIVEW, LIVER), List.of());
    }
    entry.body = cb -> {
      loadRegs(cb);
      try {
        HANDLER.lower(operation(), continuation, method(cg, cb), ctx);
      } catch (Codegen.Failure failure) {
        throw new IllegalStateException(failure);
      }
    };
    Method build = Codegen.class.getDeclaredMethod("buildClass", ClassBuilder.class);
    build.setAccessible(true);
    String internalName = Codegen.classNameOf("u", module);
    ClassDesc cd = ClassDesc.ofInternalName(internalName);
    byte[] bytes = ClassFile.of().build(cd, clb -> {
      try {
        build.invoke(cg, clb);
      } catch (IllegalAccessException | java.lang.reflect.InvocationTargetException failure) {
        throw new IllegalStateException(failure);
      }
    });
    Loader loader = new Loader(Map.of(internalName, bytes));
    Class<?> generated = loader.load(internalName, internalName);
    var errors = ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(
        ClassHierarchyResolver.ofClassLoading(loader)))
        .verify(bytes);
    if (!errors.isEmpty()) {
      throw new AssertionError("killThread handler failed class verification: " + errors);
    }
    ghcjvm.rts.Code code = (ghcjvm.rts.Code) generated.getConstructor(Info[].class, Object[].class, Info[].class)
        .newInstance(new Info[0], new Object[0], new Info[0]);
    return new Emitted(bytes, code, internalName);
  }

  private static Codegen.BlockSpec block(Codegen cg, int kind, String name)
      throws ReflectiveOperationException {
    Method method = Codegen.class.getDeclaredMethod("newBlock", int.class, String.class);
    method.setAccessible(true);
    return (Codegen.BlockSpec) method.invoke(cg, kind, name);
  }

  private record Order(boolean frameSave, boolean clearCall, boolean killCall,
                       boolean blockConst, boolean raiseConst) {}

  /**
   * Static order proof: return-frame save, first bank clear, f.next store,
   * and handshake call in order, plus the second clear on CONTINUE and
   * BLOCK/RAISE dispatch. Tail has no frame save. Positions compare by
   * element index (the frame saver itself stores f.next).
   */
  private static Order order(String tag, byte[] bytes, boolean tail) {
    int frameAt = -1;
    int clearAt = -1;
    int clear2At = -1;
    int nextAt = -1;
    int killAt = -1;
    boolean blockConst = false;
    boolean raiseConst = false;
    // Positions compare within the single method that calls the handshake
    // (the frame saver itself stores f.next; other methods are skipped).
    outer:
    for (var method : ClassFile.of().parse(bytes).methods()) {
      var elements = method.code().stream().flatMap(c -> c.elementStream()).toList();
      boolean hasKill = elements.stream().anyMatch(el ->
          el instanceof java.lang.classfile.instruction.InvokeInstruction inv
              && inv.method().name().stringValue().equals("killThread"));
      if (!hasKill) {
        continue;
      }
      for (int idx = 0; idx < elements.size(); idx++) {
        var el = elements.get(idx);
        if (el instanceof java.lang.classfile.instruction.InvokeInstruction inv) {
          String name = inv.method().name().stringValue();
          if (name.equals("pushW") || name.equals("pushR") || name.equals("pushInfo")) {
            if (frameAt < 0) {
              frameAt = idx;
            }
          } else if (name.equals("clearResultBank")) {
            if (clearAt < 0) {
              clearAt = idx;
            } else {
              clear2At = idx;
            }
          } else if (name.equals("killThread")) {
            killAt = idx;
          }
        } else if (el instanceof java.lang.classfile.instruction.FieldInstruction f
            && f.opcode() == java.lang.classfile.Opcode.PUTFIELD
            && f.field().name().stringValue().equals("next")) {
          nextAt = idx;
        } else if (el instanceof java.lang.classfile.instruction.ConstantInstruction ci
            && ci.constantValue() instanceof Integer i) {
          if (i == Abi.BLOCK) {
            blockConst = true;
          } else if (i == Abi.RAISE) {
            raiseConst = true;
          }
        }
      }
      break outer;
    }
    if (!tail) {
      check(tag + ": return frame saved", frameAt >= 0);
    }
    check(tag + ": bank cleared pre-handshake", clearAt >= 0);
    check(tag + ": handshake called", killAt >= 0);
    boolean ordered = clearAt >= 0 && killAt >= 0 && nextAt >= 0
        && clearAt < nextAt && nextAt < killAt && clear2At > killAt
        && (tail || (frameAt >= 0 && frameAt < clearAt));
    check(tag + ": save/clear/install/call ordered", ordered,
        "frame=" + frameAt + " clear=" + clearAt + " next=" + nextAt + " kill=" + killAt
            + " clear2=" + clear2At);
    check(tag + ": second clear on CONTINUE", clear2At > killAt);
    check(tag + ": BLOCK dispatched", blockConst);
    check(tag + ": RAISE dispatched", raiseConst);
    return new Order(frameAt >= 0, clearAt >= 0, killAt >= 0, blockConst, raiseConst);
  }

  private static void bindCarrier(Scheduler s, int cap) {
    try {
      Method m = Scheduler.class.getDeclaredMethod("bindCarrier", int.class);
      m.setAccessible(true);
      m.invoke(s, cap);
    } catch (ReflectiveOperationException | RuntimeException e) {
      throw new IllegalStateException(e);
    }
  }

  private static void unbindCarrierQuietly(Scheduler s, int cap) {
    try {
      Method m = Scheduler.class.getDeclaredMethod("unbindCarrier", int.class);
      m.setAccessible(true);
      m.invoke(s, cap);
    } catch (ReflectiveOperationException | RuntimeException ignored) {
      // Already unbound on an early failure path.
    }
  }

  private static int nextTestId = 101;

  /**
   * Checking-enabled test fiber, registered on its capability runqueue.
   * Mirrors {@code newFiber} setup (scheduler/harness/Stop/id/enqueue) but
   * with checks on: the live-extent guard must be live for these proofs.
   * Runqueue insert uses the same test-only reflective access as
   * the carrier bind helpers below. No registry write: the scenarios
   * never enumerate fibers by id (acks match the sender id directly).
   * This supports a synthetic fixture only; it is not a claim that
   * production allocator ownership is qualified.
   */
  @SuppressWarnings("unchecked")
  private static Fiber checkedFiber(Scheduler s, int cap, Info entry) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, true);
    f.capId = cap;
    f.yieldToScheduler = true;
    f.asyncHarness = s.caps.get(cap).async;
    f.scheduler = s;
    f.state = FiberState.RUNNING;
    f.id = nextTestId++;
    if (!f.reserve(0, 1)) {
      throw new AssertionError("cannot reserve STOP");
    }
    f.pushInfo(Stop.frame(0, 1));
    f.next = entry;
    try {
      Field runq = Capability.class.getDeclaredField("runq");
      runq.setAccessible(true);
      synchronized (RtsLock.LOCK) {
        ((java.util.ArrayDeque<Fiber>) runq.get(s.caps.get(cap))).addLast(f);
      }
    } catch (ReflectiveOperationException | RuntimeException e) {
      throw new IllegalStateException(e);
    }
    return f;
  }

  private static boolean bankClear(Fiber f) {
    for (Object slot : f.r) {
      if (slot != null) {
        return false;
      }
    }
    return true;
  }

  private static int bankRefs(Fiber f, Object value) {
    int n = 0;
    for (Object slot : f.r) {
      if (slot == value) {
        n++;
      }
    }
    return n;
  }

  /** White-box read: is the value retained on the explicit ref stack? */
  private static boolean stackHasRef(Fiber f, Object value) {
    try {
      Field rsField = Fiber.class.getDeclaredField("rs");
      Field rspField = Fiber.class.getDeclaredField("rsp");
      rsField.setAccessible(true);
      rspField.setAccessible(true);
      Object[] rs = (Object[]) rsField.get(f);
      int rsp = (int) rspField.get(f);
      for (int i = 0; i < rsp && i < rs.length; i++) {
        if (rs[i] == value) {
          return true;
        }
      }
      return false;
    } catch (ReflectiveOperationException | RuntimeException e) {
      throw new IllegalStateException(e);
    }
  }

  private static int traceCount(Scheduler s, String line) {
    synchronized (RtsLock.LOCK) {
      int n = 0;
      for (String entry : s.trace) {
        if (entry.equals(line)) {
          n++;
        }
      }
      return n;
    }
  }

  private static int runCount(Scheduler s, int id) {
    String prefix = "run " + id + " ";
    synchronized (RtsLock.LOCK) {
      int n = 0;
      for (String entry : s.trace) {
        if (entry.startsWith(prefix)) {
          n++;
        }
      }
      return n;
    }
  }

  /**
   * Exact emitted entry statuses before any trampoline conversion: BLOCK
   * for a pending cross kill, RETURN for a dead target (CONTINUE consumed
   * inside), RAISE for self. Proves the branch/status contract, which
   * constant presence alone cannot (the dispatcher would convert a
   * mis-emitted CONTINUE).
   */
  private static void runDirect() throws Exception {
    Emitted emitted = emit(false);
    int label = emitted.code().info(0).label;
    Scheduler s = new Scheduler(2);
    try {
      // BLOCK: live target, owner idle.
      Fiber target = checkedFiber(s, 0, Stop.frame(0, 1));
      target.mask = Abi.UNMASKED;
      Fiber snd = checkedFiber(s, 1, emitted.code().info(0));
      snd.r[0] = new Object();
      snd.r[1] = ThreadId.forFiber(target);
      snd.r[2] = "kt-direct";
      snd.r[3] = new Object();
      snd.w[0] = 0L;
      snd.w[1] = LIVE_WORD;
      bindCarrier(s, 1);
      int blocked;
      try {
        blocked = emitted.code().run(label, snd);
      } finally {
        unbindCarrierQuietly(s, 1);
      }
      check("direct: pending kill returns BLOCK", blocked == Abi.BLOCK, "status=" + blocked);
      check("direct: parked", snd.state == FiberState.BLOCKED && snd.blockedOn != null,
          "state=" + snd.state);
      check("direct: bank cleared", bankClear(snd),
          "bank=" + java.util.Arrays.toString(snd.r));
      // RETURN: hand-completed target (death mechanics are helper-covered;
      // this pins the emitted status mapping only).
      Fiber dead = checkedFiber(s, 0, Stop.frame(0, 1));
      dead.state = FiberState.DONE;
      Fiber snd2 = checkedFiber(s, 1, emitted.code().info(0));
      snd2.r[0] = new Object();
      snd2.r[1] = ThreadId.forFiber(dead);
      snd2.r[2] = "kt-direct-dead";
      snd2.r[3] = new Object();
      snd2.w[0] = 0L;
      snd2.w[1] = LIVE_WORD;
      bindCarrier(s, 1);
      int cont;
      try {
        cont = emitted.code().run(label, snd2);
      } finally {
        unbindCarrierQuietly(s, 1);
      }
      check("direct: dead target returns RETURN", cont == Abi.RETURN, "status=" + cont);
      check("direct: bank cleared on CONTINUE", bankClear(snd2),
          "bank=" + java.util.Arrays.toString(snd2.r));
      // RAISE: self kill.
      Fiber self = checkedFiber(s, 1, emitted.code().info(0));
      self.r[0] = new Object();
      self.r[1] = ThreadId.forFiber(self);
      self.r[2] = "kt-direct-self";
      self.r[3] = new Object();
      self.w[0] = 0L;
      self.w[1] = LIVE_WORD;
      bindCarrier(s, 1);
      int raised;
      try {
        raised = emitted.code().run(label, self);
      } finally {
        unbindCarrierQuietly(s, 1);
      }
      check("direct: self kill returns RAISE", raised == Abi.RAISE, "status=" + raised);
    } finally {
      unbindCarrierQuietly(s, 0);
      unbindCarrierQuietly(s, 1);
      s.shutdown();
    }
  }

  private static void runBlock(boolean tail) throws Exception {
    String tag = tail ? "tail-block" : "block";
    Emitted emitted = emit(tail);
    order(tag, emitted.bytes(), tail);
    Scheduler s = new Scheduler(2);
    try {
      Fiber target = checkedFiber(s, 0, Stop.frame(0, 1));
      target.mask = Abi.UNMASKED;
      Fiber snd = checkedFiber(s, 1, emitted.code().info(0));
      Object stale = new Object();
      Object liveRef = new Object();
      ThreadId tid = ThreadId.forFiber(target);
      Object payload = "kt-resume";
      snd.r[0] = stale;
      snd.r[1] = tid;
      snd.r[2] = payload;
      snd.r[3] = liveRef;
      snd.w[0] = GARBAGE_W;
      snd.w[1] = LIVE_WORD;
      boolean progressed = s.stepCapability(1);
      check(tag + ": sender dispatched", progressed && runCount(s, snd.id) == 1,
          "trace=" + s.trace);
      check(tag + ": parks for delayed ack", snd.state == FiberState.BLOCKED,
          "state=" + snd.state);
      check(tag + ": parked on blocker", snd.blockedOn != null, "blockedOn=" + snd.blockedOn);
      check(tag + ": continuation not run while parked",
          snd.w[2] != MARK && snd.w[3] == 0, "w[2]=" + snd.w[2] + " w[3]=" + snd.w[3]);
      check(tag + ": bank cleared pre-handshake", bankClear(snd),
          "bank=" + java.util.Arrays.toString(snd.r));
      check(tag + ": stale sentinel gone", bankRefs(snd, stale) == 0, "");
      if (!tail) {
        check(tag + ": live ref on explicit stack while parked",
            stackHasRef(snd, liveRef), "liveRef not found on rs");
      }
      check(tag + ": no ack before delivery",
          traceCount(s, "throwto-ack " + snd.id + " delivered") == 0
              && traceCount(s, "throwto-ack " + snd.id + " dead") == 0,
          "trace=" + s.trace);
      bindCarrier(s, 0);
      try {
        s.caps.get(0).drainInbox();
      } finally {
        unbindCarrierQuietly(s, 0);
      }
      check(tag + ": raise installed on target",
          target.raised != null && target.raised.payload() == payload,
          "raised=" + target.raised);
      check(tag + ": delivered ack recorded",
          traceCount(s, "throwto-ack " + snd.id + " delivered") == 1, "trace=" + s.trace);
      bindCarrier(s, 1);
      try {
        s.caps.get(1).drainInbox();
      } finally {
        unbindCarrierQuietly(s, 1);
      }
      check(tag + ": sender released after owner drain", snd.blockedOn == null,
          "blockedOn=" + snd.blockedOn);
      int rounds = 0;
      while (snd.state != FiberState.DONE && rounds < 10) {
        s.stepCapability(1);
        rounds++;
      }
      check(tag + ": resumes to DONE", snd.state == FiberState.DONE,
          "state=" + snd.state + " rounds=" + rounds);
      check(tag + ": no fault on success", snd.faultMessage() == null,
          "fault=" + snd.faultMessage());
      if (!tail) {
        check(tag + ": continuation ran exactly once", snd.w[2] == MARK && snd.w[3] == 1,
            "w[2]=" + snd.w[2] + " w[3]=" + snd.w[3]);
        check(tag + ": live word restored", snd.w[0] == LIVE_WORD, "w[0]=" + snd.w[0]);
        check(tag + ": live ref restored exactly once", bankRefs(snd, liveRef) == 1,
            "bank=" + java.util.Arrays.toString(snd.r));
      } else {
        check(tag + ": tail bank clear", bankClear(snd),
            "bank=" + java.util.Arrays.toString(snd.r));
      }
      check(tag + ": stale never resurfaces", bankRefs(snd, stale) == 0, "");
      check(tag + ": one request acked",
          traceCount(s, "throwto-ack " + snd.id + " delivered") == 1, "trace=" + s.trace);
      check(tag + ": dispatched exactly twice", runCount(s, snd.id) == 2,
          "trace=" + s.trace);
      for (int i = 0; i < 5; i++) {
        s.stepCapability(1);
      }
      check(tag + ": no reissue after DONE", snd.state == FiberState.DONE
          && runCount(s, snd.id) == 2
          && traceCount(s, "throwto-ack " + snd.id + " delivered") == 1
          && (tail || snd.w[3] == 1),
          "state=" + snd.state + " trace=" + s.trace);
    } finally {
      unbindCarrierQuietly(s, 0);
      unbindCarrierQuietly(s, 1);
      s.shutdown();
    }
  }

  private static void runFast() throws Exception {
    Emitted emitted = emit(false);
    order("fast", emitted.bytes(), false);
    Scheduler s = new Scheduler(1);
    try {
      Fiber target = checkedFiber(s, 0, Stop.frame(0, 1));
      Fiber snd = checkedFiber(s, 0, emitted.code().info(0));
      Object stale = new Object();
      Object liveRef = new Object();
      snd.r[0] = stale;
      snd.r[1] = ThreadId.forFiber(target);
      snd.r[2] = "kt-fast";
      snd.r[3] = liveRef;
      snd.w[0] = GARBAGE_W;
      snd.w[1] = LIVE_WORD;
      int rounds = 0;
      while (target.state != FiberState.DONE && rounds < 10) {
        s.stepCapability(0);
        rounds++;
      }
      check("fast: target DONE upfront", target.state == FiberState.DONE,
          "state=" + target.state + " rounds=" + rounds);
      check("fast: target fault-free", target.faultMessage() == null,
          "fault=" + target.faultMessage());
      int before = runCount(s, snd.id);
      rounds = 0;
      while (snd.state != FiberState.DONE && rounds < 10) {
        s.stepCapability(0);
        rounds++;
      }
      check("fast: dead target completes", snd.state == FiberState.DONE,
          "state=" + snd.state + " rounds=" + rounds);
      check("fast: sender fault-free", snd.faultMessage() == null,
          "fault=" + snd.faultMessage());
      check("fast: single dispatch, never parked",
          runCount(s, snd.id) - before == 1, "trace=" + s.trace);
      check("fast: continuation ran exactly once", snd.w[2] == MARK && snd.w[3] == 1,
          "w[2]=" + snd.w[2] + " w[3]=" + snd.w[3]);
      check("fast: live word restored", snd.w[0] == LIVE_WORD, "w[0]=" + snd.w[0]);
      check("fast: live ref restored exactly once", bankRefs(snd, liveRef) == 1,
          "bank=" + java.util.Arrays.toString(snd.r));
      check("fast: stale gone", bankRefs(snd, stale) == 0, "");
      check("fast: dead ack, never delivered",
          traceCount(s, "throwto-ack " + snd.id + " dead") == 1
              && traceCount(s, "throwto-ack " + snd.id + " delivered") == 0,
          "trace=" + s.trace);
    } finally {
      unbindCarrierQuietly(s, 0);
      s.shutdown();
    }
  }

  private static void runSelf() throws Exception {
    Emitted emitted = emit(false);
    order("self", emitted.bytes(), false);
    Scheduler s = new Scheduler(1);
    try {
      Fiber snd = checkedFiber(s, 0, emitted.code().info(0));
      Object payload = "kt-self";
      snd.r[0] = new Object();
      snd.r[1] = ThreadId.forFiber(snd);
      snd.r[2] = payload;
      snd.r[3] = new Object();
      snd.w[0] = 0L;
      snd.w[1] = LIVE_WORD;
      int rounds = 0;
      while (snd.faultMessage() == null && snd.state != FiberState.DONE && rounds < 10) {
        s.stepCapability(0);
        rounds++;
      }
      System.out.println("self: state=" + snd.state + " fault=" + snd.faultMessage()
          + " raised=" + snd.raised + " w[2]=" + snd.w[2] + " w[3]=" + snd.w[3]
          + " rounds=" + rounds);
      check("self: uncaught USER fault",
          snd.faultMessage() != null && snd.faultMessage().contains("uncaught"),
          "fault=" + snd.faultMessage());
      check("self: payload identity",
          snd.raised != null && snd.raised.payload() == payload, "raised=" + snd.raised);
      check("self: scheduler completed", snd.state == FiberState.DONE,
          "state=" + snd.state);
      check("self: post-kill continuation never runs", snd.w[2] != MARK && snd.w[3] == 0,
          "w[2]=" + snd.w[2] + " w[3]=" + snd.w[3]);
      check("self: single dispatch, never parked", runCount(s, snd.id) == 1,
          "trace=" + s.trace);
      check("self: synchronous self-delivery receipt",
          traceCount(s, "throwto-ack " + snd.id + " delivered") == 1
              && traceCount(s, "throwto-ack " + snd.id + " dead") == 0,
          "trace=" + s.trace);
    } finally {
      unbindCarrierQuietly(s, 0);
      s.shutdown();
    }
  }

  public static void main(String[] args) throws Exception {
    if (HANDLER == null) {
      throw new AssertionError("killThread# handler not registered");
    }
    runDirect();
    runBlock(false);
    runBlock(true);
    runFast();
    runSelf();
    System.out.println("KillThreadResumeCheck: " + checks + " passed, 0 failed");
  }
}
