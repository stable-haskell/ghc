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
import ghcjvm.rts.Apply;
import ghcjvm.rts.CatchFrame;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.MaskFrame;
import ghcjvm.rts.Pap;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import ghcjvm.rts.ThunkUpdate;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.constant.ClassDesc;
import java.lang.invoke.MethodType;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 33D Gate-1 regression suite: sync/async exception unwind fast paths
 * (Pillar 1), the unevaluated-thunk PIC target (Pillar 2), and the integer
 * call-site carry-budget fixes (Pillar 3).
 *
 * <p>Run in both modes: {@code ... Wave33DCatchRangeUnwindAndCarryBudgetCheck}
 * with default flags and with {@code -Dghcjvm.fastRuntime=true
 * -Dghcjvm.allowUserFfi=true}. Pillar-1 accept legs arm {@code
 * ghcjvm.allowUserFfi} live (the catch gate reads it per unwind); the
 * Pillar-2 install leg needs the packaged fast runtime (frozen at class
 * load) and asserts exact legacy behavior otherwise.
 */
public final class Wave33DCatchRangeUnwindAndCarryBudgetCheck {
  private Wave33DCatchRangeUnwindAndCarryBudgetCheck() {}

  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

  static final boolean FAST =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  private static final long FUEL = 1_000_000L;
  private static final int LIMIT = 1 << 20;

  public static int run() {
    FAILURES.clear();
    checks = 0;
    try {
      catchRangeDirectRaise();
      catchRangeNestedReRaise();
      catchRangeThunkForcedRaise();
      catchRangeMaskedCatch();
      catchRangeDeclineParity();
      pushInfoBytecodeSize();
      asyncRangeSkipForty();
      thunkPicFiveCalls();
      integerFromIntSharp();
      integerFromWord();
      integerNegateAbsSignum();
      integerSlowPathDirectImport();
    } catch (Exception e) {
      FAILURES.add("unexpected exception: " + e);
      e.printStackTrace(System.out);
    }
    if (FAILURES.isEmpty()) {
      System.out.println("WAVE33D-CATCH-RANGE-UNWIND-CARRY-BUDGET-CHECK: PASS (" + checks
          + " checks)");
    }
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    if (run() != 0) {
      System.out.println("WAVE33D-CATCH-RANGE-UNWIND-CARRY-BUDGET-CHECK: FAILURES="
          + FAILURES.size());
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

  private interface ThrowingRunnable {
    void run() throws Exception;
  }

  private static void withProp(String key, String value, ThrowingRunnable body) throws Exception {
    String saved = System.getProperty(key);
    System.setProperty(key, value);
    try {
      body.run();
    } finally {
      if (saved == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, saved);
      }
    }
  }

  private static Fiber freshFiber() {
    return new Fiber(FUEL, LIMIT, false);
  }

  private static int pump(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  private static long unwindFastJumps(Fiber f) throws Exception {
    var fld = Fiber.class.getDeclaredField("unwindFastJumps");
    fld.setAccessible(true);
    return fld.getLong(f);
  }

  private static boolean needsCapture(Fiber f) throws Exception {
    var m = Class.forName("ghcjvm.rts.AsyncUnwind")
        .getDeclaredMethod("needsApStackCapture", Fiber.class);
    m.setAccessible(true);
    return (boolean) m.invoke(null, f);
  }

  private static boolean skipToSpecial(Fiber f) throws Exception {
    var m = Fiber.class.getDeclaredMethod("skipDefaultFramesToNextSpecial");
    m.setAccessible(true);
    return (boolean) m.invoke(f);
  }

  // ------------------------------------------------------------ scaffolding

  /** Default-unwind probe frame (counts pops only through depth changes). */
  private static final class NopCode extends Code {
    final Info entry;

    NopCode(String name) {
      this.entry = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static Info popCatchInfo(String name) {
    return Info.block(new NopCode(name + "-probe"), 0, Abi.RETURN_POINT, name, 0, 0, 0, 1);
  }

  private static Info catchTrampInfo() {
    return Info.block(new NopCode("w33d-tramp"), 0, Abi.FUNCTION, "<catch-handler>", 0, 2, 0, 0);
  }

  private static int pushInfoBytes() throws Exception {
    String res = "ghcjvm/rts/Fiber.class";
    try (var in = Fiber.class.getClassLoader().getResourceAsStream(res)) {
      if (in == null) {
        throw new IllegalStateException("no Fiber.class resource");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (m.methodName().stringValue().equals("pushInfo")
            && m.methodTypeSymbol().parameterCount() == 1) {
          int total = 0;
          var code = m.code();
          if (code.isEmpty()) {
            throw new IllegalStateException("pushInfo has no code");
          }
          for (CodeElement el : code.get().elementList()) {
            if (el instanceof Instruction ins) {
              total += ins.sizeInBytes();
            }
          }
          return total;
        }
      }
    }
    throw new IllegalStateException("pushInfo not found");
  }

  private static int pushInfoInvokes() throws Exception {
    String res = "ghcjvm/rts/Fiber.class";
    try (var in = Fiber.class.getClassLoader().getResourceAsStream(res)) {
      if (in == null) {
        throw new IllegalStateException("no Fiber.class resource");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (m.methodName().stringValue().equals("pushInfo")
            && m.methodTypeSymbol().parameterCount() == 1) {
          int n = 0;
          var code = m.code();
          if (code.isEmpty()) {
            throw new IllegalStateException("pushInfo has no code");
          }
          for (CodeElement el : code.get().elementList()) {
            if (el instanceof java.lang.classfile.instruction.InvokeInstruction) {
              n++;
            }
          }
          return n;
        }
      }
    }
    throw new IllegalStateException("pushInfo not found");
  }

  // ------------------------------------------------------------ Pillar 1

  /**
   * Direct raise through a fused compiled catch: {@code raise} runs the
   * range pre-pass (COMPILED left on top, {@code above == -1}), then the
   * inline path installs the handler with zero dispatcher frames.
   */
  private static void catchRangeDirectRaise() {
    try {
      withProp("ghcjvm.allowUserFfi", "true", () -> {
        Fiber f = freshFiber();
        f.mask = Abi.UNMASKED;
        Info popCatch = popCatchInfo("w33d-pop-direct");
        Info tramp = catchTrampInfo();
        Object handlerClosure = new Object();
        if (!CatchFrame.pushCompiledWithPop(f, tramp, handlerClosure, Abi.UNMASKED, popCatch)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
        int expectedDepth = f.stackDepthRefs();
        long jumpsBefore = unwindFastJumps(f);
        Object payload = new Object();
        f.raiseUser(payload);
        check("w33d: raise leaves COMPILED on top",
            f.stackDepthRefs() == expectedDepth - 1 && f.topInfo() == CatchFrame.compiledFrame(),
            "refs=" + f.stackDepthRefs() + " top=" + f.topInfo());
        int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, expectedDepth);
        check("w33d: direct raise takes the inline path", sd != Integer.MIN_VALUE, "sd=" + sd);
        check("w33d: direct raise installs payload", f.r[0] == payload, "r0=" + f.r[0]);
        check("w33d: direct raise clears raised", f.raised == null, "raised=" + f.raised);
        check("w33d: direct raise masks interruptibly", f.mask == Abi.MASKED_INTERRUPTIBLE,
            "mask=" + f.mask);
        check("w33d: direct raise engaged the pre-pass", unwindFastJumps(f) > jumpsBefore,
            "jumps=" + unwindFastJumps(f));
      });
    } catch (Throwable t) {
      check("w33d: direct raise", false, String.valueOf(t));
    }
  }

  /**
   * Nested catch re-raise: the inner inline install runs, the handler
   * re-raises, the pre-pass clears to the outer COMPILED, and the outer
   * inline path installs with the same {@code above == -1} geometry.
   */
  private static void catchRangeNestedReRaise() {
    try {
      withProp("ghcjvm.allowUserFfi", "true", () -> {
        Fiber f = freshFiber();
        f.mask = Abi.UNMASKED;
        Info popOuter = popCatchInfo("w33d-pop-outer");
        Info popInner = popCatchInfo("w33d-pop-inner");
        Info tramp = catchTrampInfo();
        Object handlerClosure = new Object();
        if (!CatchFrame.pushCompiledWithPop(f, tramp, handlerClosure, Abi.UNMASKED, popOuter)) {
          throw new IllegalStateException("outer push: " + f.faultMessage());
        }
        int outerDepth = f.stackDepthRefs();
        if (!CatchFrame.pushCompiledWithPop(f, tramp, handlerClosure, Abi.UNMASKED, popInner)) {
          throw new IllegalStateException("inner push: " + f.faultMessage());
        }
        int innerDepth = f.stackDepthRefs();
        Object payload1 = new Object();
        f.raiseUser(payload1);
        int sdInner = CatchFrame.tryUnwindSyncRaiseInline(f, popInner, innerDepth);
        check("w33d: inner re-raise installs inline", sdInner != Integer.MIN_VALUE
            && f.r[0] == payload1 && f.raised == null, "sd=" + sdInner + " r0=" + f.r[0]);
        Object payload2 = new Object();
        f.raiseUser(payload2);
        check("w33d: re-raise re-runs the pre-pass to outer",
            f.stackDepthRefs() == outerDepth - 1 && f.topInfo() == CatchFrame.compiledFrame(),
            "refs=" + f.stackDepthRefs() + " top=" + f.topInfo());
        int sdOuter = CatchFrame.tryUnwindSyncRaiseInline(f, popOuter, outerDepth);
        check("w33d: outer re-raise installs inline", sdOuter != Integer.MIN_VALUE
            && f.r[0] == payload2 && f.raised == null, "sd=" + sdOuter + " r0=" + f.r[0]);
      });
    } catch (Throwable t) {
      check("w33d: nested re-raise", false, String.valueOf(t));
    }
  }

  /**
   * Thunk-forced raise: a live {@code ThunkUpdate} above the fused catch
   * publishes the re-raise closure, the pre-pass still parks on COMPILED,
   * and the inline path installs.
   */
  private static void catchRangeThunkForcedRaise() {
    try {
      withProp("ghcjvm.allowUserFfi", "true", () -> {
        Fiber f = freshFiber();
        f.mask = Abi.UNMASKED;
        Info popCatch = popCatchInfo("w33d-pop-thunk");
        Info tramp = catchTrampInfo();
        Object handlerClosure = new Object();
        if (!CatchFrame.pushCompiledWithPop(f, tramp, handlerClosure, Abi.UNMASKED, popCatch)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
        int expectedDepth = f.stackDepthRefs();
        Info thunkInfo = Info.thunk(new NopCode("w33d-thunk-body"), 0, "w33d-thunk");
        Thunk target = new Thunk(thunkInfo);
        if (!f.reserve(0, 2)) {
          throw new IllegalStateException("reserve: " + f.faultMessage());
        }
        f.pushR(target);
        f.pushInfo(ThunkUpdate.frame());
        Object payload = new Object();
        f.raiseUser(payload);
        check("w33d: thunk unwind publishes the raise",
            target.stateAcquire() == Thunk.INDIRECTION, "state=" + target.stateAcquire());
        check("w33d: thunk raise parks on COMPILED",
            f.stackDepthRefs() == expectedDepth - 1 && f.topInfo() == CatchFrame.compiledFrame(),
            "refs=" + f.stackDepthRefs() + " top=" + f.topInfo());
        int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, expectedDepth);
        check("w33d: thunk-forced raise installs inline", sd != Integer.MIN_VALUE
            && f.r[0] == payload && f.raised == null, "sd=" + sd + " r0=" + f.r[0]);
      });
    } catch (Throwable t) {
      check("w33d: thunk-forced raise", false, String.valueOf(t));
    }
  }

  /**
   * Masked catch: a live {@code MaskFrame} above the fused catch restores
   * inline in the pre-pass, then the inline path installs under the
   * restored mask.
   */
  private static void catchRangeMaskedCatch() {
    try {
      withProp("ghcjvm.allowUserFfi", "true", () -> {
        Fiber f = freshFiber();
        f.mask = Abi.UNMASKED;
        Info popCatch = popCatchInfo("w33d-pop-masked");
        Info tramp = catchTrampInfo();
        Object handlerClosure = new Object();
        if (!CatchFrame.pushCompiledWithPop(f, tramp, handlerClosure, Abi.UNMASKED, popCatch)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
        int expectedDepth = f.stackDepthRefs();
        f.mask = Abi.MASKED_INTERRUPTIBLE;
        if (!MaskFrame.push(f, Abi.UNMASKED)) {
          throw new IllegalStateException("mask push: " + f.faultMessage());
        }
        Object payload = new Object();
        f.raiseUser(payload);
        check("w33d: masked raise restores the mask inline", f.mask == Abi.UNMASKED,
            "mask=" + f.mask);
        check("w33d: masked raise parks on COMPILED",
            f.stackDepthRefs() == expectedDepth - 1 && f.topInfo() == CatchFrame.compiledFrame(),
            "refs=" + f.stackDepthRefs() + " top=" + f.topInfo());
        int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, expectedDepth);
        check("w33d: masked raise installs inline", sd != Integer.MIN_VALUE
            && f.r[0] == payload && f.raised == null
            && f.mask == Abi.MASKED_INTERRUPTIBLE, "sd=" + sd + " r0=" + f.r[0]
                + " mask=" + f.mask);
      });
    } catch (Throwable t) {
      check("w33d: masked catch", false, String.valueOf(t));
    }
  }

  /**
   * Decline parity in both modes: a {@code STM_RETRY} tag and a foreign
   * pop-catch both decline with zero mutation, with or without the fast
   * runtime armed.
   */
  private static void catchRangeDeclineParity() {
    try {
      for (String mode : List.of("plain", "ffi")) {
        ThrowingRunnable body = () -> {
          Fiber f = freshFiber();
          f.mask = Abi.UNMASKED;
          Info popCatch = popCatchInfo("w33d-pop-decline");
          Info tramp = catchTrampInfo();
          Object handlerClosure = new Object();
          if (!CatchFrame.pushCompiledWithPop(f, tramp, handlerClosure, Abi.UNMASKED, popCatch)) {
            throw new IllegalStateException("push: " + f.faultMessage());
          }
          int refsBefore = f.stackDepthRefs();
          int wordsBefore = f.stackDepthWords();
          f.raised = new HsException(HsException.STM_RETRY, new Object());
          int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, refsBefore);
          check("w33d: retry declines (" + mode + ")", sd == Integer.MIN_VALUE, "sd=" + sd);
          check("w33d: retry mutates nothing (" + mode + ")",
              f.stackDepthRefs() == refsBefore && f.stackDepthWords() == wordsBefore
                  && f.raised != null,
              "refs=" + f.stackDepthRefs() + " raised=" + f.raised);
          f.raised = new HsException(HsException.USER, new Object());
          Info foreign = popCatchInfo("w33d-pop-foreign");
          int sd2 = CatchFrame.tryUnwindSyncRaiseInline(f, foreign, refsBefore);
          check("w33d: foreign pop declines (" + mode + ")", sd2 == Integer.MIN_VALUE,
              "sd=" + sd2);
          check("w33d: foreign mutates nothing (" + mode + ")",
              f.stackDepthRefs() == refsBefore && f.raised != null,
              "refs=" + f.stackDepthRefs() + " raised=" + f.raised);
        };
        if (mode.equals("ffi")) {
          withProp("ghcjvm.allowUserFfi", "true", body);
        } else {
          body.run();
        }
      }
    } catch (Throwable t) {
      check("w33d: decline parity", false, String.valueOf(t));
    }
  }

  /**
   * Zero-bloat proof: {@code Fiber.pushInfo} stays a C2-leaf-sized method
   * (byte-identical to master; the v1 regression inflated it past the
   * inlining budget and regressed {@code opaque-pap} and
   * {@code word-bitops}).
   */
  private static void pushInfoBytecodeSize() {
    try {
      int size = pushInfoBytes();
      // Master measures 57B under the pinned Temurin javac; the envelope
      // admits zero-bloat (byte-identical to master) while rejecting a
      // v1-style inflation (the stale prebuilt tree measured 74B).
      check("w33d: pushInfo stays C2-leaf-sized", size <= 64, "bytes=" + size);
      int invokes = pushInfoInvokes();
      check("w33d: pushInfo keeps one cold call", invokes == 1, "invokes=" + invokes);
    } catch (Throwable t) {
      check("w33d: pushInfo size", false, String.valueOf(t));
    }
  }

  /**
   * Async unwind with 40 default frames above a direct catch: the
   * side-stack index proves no capture is needed and the bulk skip clears
   * all 40 in one step with exact handler delivery.
   */
  private static void asyncRangeSkipForty() {
    try {
      Fiber f = freshFiber();
      f.pushInfo(Stop.frame(0, 1));
      final Object[] seen = new Object[1];
      final Object[] box = new Object[1];
      Code hc = new Code() {
        final Info self = Info.block(this, 0, Abi.RETURN_POINT, "w33d-ah", 0, 0, 1, 1);

        @Override
        public int run(int label, Fiber ff) {
          return Abi.CONTINUE;
        }

        @Override
        public Info info(int label) {
          return self;
        }

        @Override
        public int unwind(Fiber ff) {
          ff.popR();
          Object h = ff.popR();
          ff.popW();
          seen[0] = h;
          box[0] = ff.raised == null ? null : ff.raised.payload();
          ff.r[0] = box[0];
          ff.raised = null;
          ff.deliveringAsync = false;
          return Abi.CONTINUE;
        }
      };
      if (!CatchFrame.push(f, hc.info(0), Abi.UNMASKED)) {
        throw new IllegalStateException("push: " + f.faultMessage());
      }
      NopCode nop = new NopCode("w33d-skip-nop");
      for (int i = 0; i < 40; i++) {
        f.pushInfo(nop.entry);
      }
      check("w33d: 40-frame index needs no capture", !needsCapture(f), "must be false");
      int refsBefore = f.stackDepthRefs();
      check("w33d: bulk skip clears 40 in one step", skipToSpecial(f)
          && f.stackDepthRefs() == refsBefore - 40, "refs=" + f.stackDepthRefs());
      // Rebuild: the helper already dropped f to the catch, so a fresh fiber
      // drives the real async walk.
      Fiber g = freshFiber();
      g.pushInfo(Stop.frame(0, 1));
      if (!CatchFrame.push(g, hc.info(0), Abi.UNMASKED)) {
        throw new IllegalStateException("push: " + g.faultMessage());
      }
      for (int i = 0; i < 40; i++) {
        g.pushInfo(nop.entry);
      }
      Object payload = new Object();
      g.raised = new HsException(HsException.USER, payload);
      g.deliveringAsync = true;
      g.mask = Abi.MASKED_UNINTERRUPTIBLE;
      int st = ghcjvm.rts.AsyncUnwind.run(g);
      check("w33d: async skip installs handler", st == Abi.CONTINUE, "status=" + st);
      check("w33d: async skip delivers payload", g.r[0] == payload, "r0=" + g.r[0]);
      check("w33d: async skip clears delivery", !g.deliveringAsync, "still delivering");
    } catch (Throwable t) {
      check("w33d: async range skip", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------------ Pillar 2

  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> INTS = List.of(Rep.INT);

  private static Ident lid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name + "#" + ord);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, ord);
  }

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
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

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Bind localThunk(Binder binder, Expr body) {
    return new Bind(binder,
        new Closure("updatable", "none", List.of(), List.of(), body, LIFTED, false));
  }

  private static Doc docOf(String module, List<Bind> binds, boolean rec,
      Map<String, Constructor> ctors) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(rec, binds)), ctors,
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc, Map<String, Doc> extraModules) throws Exception {
    Map<String, Doc> all = new LinkedHashMap<>();
    all.put(doc.module(), doc);
    if (extraModules != null) {
      all.putAll(extraModules);
    }
    Admission admission = new Admission(all);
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

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w33d: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w33d: " + what + " passes Loader.check", false, String.valueOf(rej));
    }
  }

  private static Map<String, byte[]> filesOf(Compiled c) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    return files;
  }

  private static Info linkSingle(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    return new Linker(filesOf(c)).link(module, entry, arity, argReps, resultReps);
  }

  private static boolean indyApplyCallsContains(byte[] bytes, String name) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof java.lang.classfile.instruction.InvokeDynamicInstruction indy
            && indy.bootstrapMethod() != null
            && indy.bootstrapMethod().owner().equals(ClassDesc.of("ghcjvm.rts.ApplyBootstrap"))
            && indy.name().stringValue().equals(name)) {
          return true;
        }
      }
    }
    return false;
  }

  private static int methodFlagsMask(byte[] bytes, String name) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.methodName().stringValue().equals(name)) {
        return m.flags().flagsMask();
      }
    }
    throw new IllegalStateException("no method " + name);
  }

  @SuppressWarnings("unchecked")
  private static List<Object> picEntries(Object pic) throws Exception {
    java.lang.reflect.Field f = pic.getClass().getSuperclass().getDeclaredField("entries");
    f.setAccessible(true);
    return (List<Object>) f.get(pic);
  }

  private static Object thunkEntryOf(Object pic) throws Exception {
    java.lang.reflect.Field f = pic.getClass().getSuperclass().getDeclaredField("thunkEntry");
    f.setAccessible(true);
    return f.get(pic);
  }

  /** The linked site whose thunkEntry is set, or null when none is linked. */
  private static Object findThunkPic() throws Exception {
    Class<?> boot = Class.forName("ghcjvm.rts.ApplyBootstrap");
    java.lang.reflect.Field sitesField = boot.getDeclaredField("SITES");
    sitesField.setAccessible(true);
    Map<?, ?> sites = (Map<?, ?>) sitesField.get(null);
    Object[] pics;
    synchronized (sites) {
      pics = sites.values().toArray();
    }
    for (Object pic : pics) {
      if (thunkEntryOf(pic) != null) {
        return pic;
      }
    }
    return null;
  }

  private static Info thunkInfoOfEntry(Object thunkEntry) throws Exception {
    var acc = thunkEntry.getClass().getMethod("thunkInfo");
    acc.setAccessible(true);
    return (Info) acc.invoke(thunkEntry);
  }

  private static boolean packHolds(Object got, Object r0, Object r1) {
    return got instanceof Con c && c.wordCount() == 0 && c.refCount() == 2
        && c.ref(0) == r0 && c.ref(1) == r1;
  }

  /**
   * Pillar-2 module: {@code f = \a b -> Pair a b}, {@code applyPAP = \g x ->
   * g x} (unknown apply through the RefPic site), and {@code go = \s x ->
   * let t = <f s> in applyPAP t x} allocating a fresh updating thunk per
   * call.
   */
  private static Doc thunkPicModule() {
    String module = "W33D";
    Ident pair = conIdent("u", module, "Pair");
    Ident f = gid("u", module, "f");
    Ident a = lid("a", 0);
    Ident b = lid("b", 1);
    Bind fb = fun(f, List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)), LIFTED,
        new ConE(pair, List.of(new VarArg(a), new VarArg(b)), List.of(LIFTED, LIFTED)));
    Ident g = lid("g", 2);
    Ident x = lid("x", 3);
    Bind pap = fun(gid("u", module, "applyPAP"),
        List.of(localBinder(g, LIFTED), localBinder(x, LIFTED)), LIFTED,
        new App(g, List.of(new VarArg(x))));
    Ident s = lid("s", 4);
    Ident xx = lid("xx", 5);
    Ident t = lid("t", 6);
    Bind go = fun(gid("u", module, "go"), List.of(localBinder(s, LIFTED), localBinder(xx, LIFTED)),
        LIFTED,
        new LetE(false, false,
            List.of(localThunk(localBinder(t, LIFTED), new App(f, List.of(new VarArg(s))))),
            new App(gid("u", module, "applyPAP"),
                List.of(new VarArg(t), new VarArg(xx)))));
    Constructor pairCtor = new Constructor(pair, null, 1, 2,
        List.of(Rep.LIFTED, Rep.LIFTED), null);
    return docOf(module, List.of(fb, pap, go), false, Map.of(pair.key(), pairCtor));
  }

  private static Object runGoEntry(Info entry, Object s, Object x) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = s;
    f.r[1] = x;
    f.next = entry;
    int status = pump(f);
    if (status != Abi.DONE || f.faultMessage() != null) {
      throw new IllegalStateException(
          "go failed status=" + status + " fault=" + f.faultMessage());
    }
    return f.r[0];
  }

  /**
   * Five fresh unevaluated {@code mkPAP} thunks through one RefPic site:
   * exact results every time, the unevaluated-thunk specialization linked
   * into its own slot (fast mode) while {@code entries} stays empty
   * (Wave 30E compatibility), and the thunk block method public-final and
   * Loader-clean.
   */
  private static void thunkPicFiveCalls() {
    try {
      // Updating (never SingleEntry/Selector) thunk bodies: the documented
      // kill switch pins the shape this leg specifies.
      withProp("ghcjvm.codegen.singleEntryThunk", "false", () -> {
        Doc doc = thunkPicModule();
        Compiled c = compileDoc(doc, Map.of());
        checkLoader(c, "thunk-pic module");
        check("w33d: applyPAP emits the ref site", indyApplyCallsContains(c.bytes(), "applyRef"),
            "no applyRef indy");
        Info go = linkSingle(c, "W33D", "go", 2, List.of("lifted", "lifted"),
            List.of("lifted"));
        Object x = new Object();
        for (int i = 0; i < 5; i++) {
          Object s = new Object();
          Object got = runGoEntry(go, s, x);
          check("w33d: call " + i + " is exact", packHolds(got, s, x),
              "got=" + got);
        }
        Object pic = findThunkPic();
        if (FAST) {
          check("w33d: thunkEntry linked", pic != null, "no site has a thunkEntry");
          if (pic != null) {
            check("w33d: Pap entries stay empty", picEntries(pic).isEmpty(),
                "entries=" + picEntries(pic).size());
            Info thunkInfo = thunkInfoOfEntry(thunkEntryOf(pic));
            int mask = methodFlagsMask(c.bytes(), "b" + thunkInfo.label);
            int want =
                ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL;
            check("w33d: thunk block is public-final", (mask & want) == want,
                "flags=" + Integer.toHexString(mask));
          }
        } else {
          check("w33d: legacy keeps thunkEntry unset", pic == null, "thunkEntry linked");
        }
      });
    } catch (Throwable t) {
      check("w33d: thunk pic", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------------ Pillar 3

  private static Ident integerFun(String name) {
    return gid("ghc-internal", "GHC.Internal.Bignum.Integer", name);
  }

  private static Constructor integerISConstructor() {
    Ident id = conIdent("ghc-internal", "GHC.Internal.Bignum.Integer", "IS");
    return new Constructor(id, null, 1, 1, List.of(Rep.INT), null);
  }

  private static Constructor integerIBoxConstructor() {
    Ident id = conIdent("ghc-internal", "GHC.Internal.Types", "I#");
    return new Constructor(id, null, 1, 1, List.of(Rep.INT), null);
  }

  private static Map<String, Constructor> integerCtors() {
    Constructor is = integerISConstructor();
    Constructor ibox = integerIBoxConstructor();
    Map<String, Constructor> out = new LinkedHashMap<>();
    out.put(is.id().key(), is);
    out.put(ibox.id().key(), ibox);
    return out;
  }

  private static External integerExternal(String name, int arity, List<Rep> reps) {
    return new External(integerFun(name), arity, "function", "", reps, false);
  }

  private static void withBootstrapForce(ThrowingRunnable body) {
    String key = "ghcjvm.codegen.importBootstrapForce";
    String before = System.getProperty(key);
    System.setProperty(key, "true");
    try {
      body.run();
    } catch (RuntimeException | Error e) {
      throw e;
    } catch (Exception e) {
      throw new IllegalStateException(e);
    } finally {
      if (before == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, before);
      }
    }
  }

  /** Integer test module B: linkable but booby-trapped (const 999, never runs on fast paths). */
  private static Doc integerModuleB() {
    Constructor is = integerISConstructor();
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(is.id().key(), is);
    List<Bind> binds = new ArrayList<>();
    List<Rep> wordRep = List.of(Rep.WORD);
    binds.add(fun(integerFun("integerFromInt#"), List.of(localBinder(lid("w33dB-a", 0), INTS)),
        LIFTED,
        new ConE(is.id(), List.of(new LitArg(intLit("999"))), List.of(INTS))));
    binds.add(fun(integerFun("integerFromWord#"), List.of(localBinder(lid("w33dB-w", 1), wordRep)),
        LIFTED,
        new ConE(is.id(), List.of(new LitArg(intLit("999"))), List.of(INTS))));
    for (String name : List.of("integerNegate", "integerAbs", "integerSignum")) {
      binds.add(fun(integerFun(name), List.of(localBinder(lid("w33dB-u-" + name, 2), LIFTED)),
          LIFTED,
          new ConE(is.id(), List.of(new LitArg(intLit("999"))), List.of(INTS))));
    }
    return new Doc("ghc-internal", "GHC.Internal.Bignum.Integer", List.of(),
        List.of(new BindGroup(false, binds)), ctors, Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private record IntCompiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Doc integerModuleA() {
    Map<String, Constructor> ctors = integerCtors();
    List<Bind> binds = new ArrayList<>();
    Map<String, External> externals = new LinkedHashMap<>();
    // Box builder in the caller module (boxes carry docA's IS identity).
    Ident w = lid("w33d-w", 10);
    binds.add(fun(gid("u", "W33D3", "mkIS"), List.of(localBinder(w, INTS)), LIFTED,
        new ConE(integerISConstructor().id(), List.of(new VarArg(w)), List.of(INTS))));
    // Tail calls: unboxed constructions and unary family.
    Ident ww = lid("w33d-ww", 11);
    binds.add(fun(gid("u", "W33D3", "goFromIntSharp"), List.of(localBinder(ww, INTS)), LIFTED,
        new App(integerFun("integerFromInt#"), List.of(new VarArg(ww)))));
    externals.put(integerFun("integerFromInt#").key(),
        integerExternal("integerFromInt#", 1, INTS));
    Ident wv = lid("w33d-wv", 12);
    binds.add(fun(gid("u", "W33D3", "goFromWord"), List.of(localBinder(wv, List.of(Rep.WORD))),
        LIFTED, new App(integerFun("integerFromWord#"), List.of(new VarArg(wv)))));
    externals.put(integerFun("integerFromWord#").key(),
        integerExternal("integerFromWord#", 1, List.of(Rep.WORD)));
    for (String name : List.of("integerNegate", "integerAbs", "integerSignum")) {
      Ident ua = lid("w33d-" + name, 13);
      binds.add(fun(gid("u", "W33D3", "go-" + name), List.of(localBinder(ua, LIFTED)), LIFTED,
          new App(integerFun(name), List.of(new VarArg(ua)))));
      externals.put(integerFun(name).key(), integerExternal(name, 1, LIFTED));
    }
    // Non-tail call: the word construction feeds an IS case, so the slow
    // label runs with a live continuation (the directImportCallCold shape).
    Ident wc = lid("w33d-wc", 14);
    Ident u = lid("w33d-u", 15);
    Ident d = lid("w33d-d", 16);
    Ident mk = gid("u", "W33D3", "mkIS");
    binds.add(fun(gid("u", "W33D3", "goFromWordCase"), List.of(localBinder(wc, List.of(Rep.WORD))),
        LIFTED,
        new CaseE(new App(integerFun("integerFromWord#"), List.of(new VarArg(wc))),
            localBinder(u, LIFTED), new AltType("alg", 0, null, null),
            List.of(new Alt("data", integerISConstructor().id(), null,
                List.of(localBinder(d, INTS)), new App(mk, List.of(new VarArg(d)))),
                new Alt("default", null, null, List.of(),
                    new App(mk, List.of(new LitArg(intLit("999")))))))));
    return new Doc("u", "W33D3", List.of(), List.of(new BindGroup(false, binds)), ctors, Map.of(),
        externals, new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static IntCompiled compileIntDoc(Doc doc, Map<String, Doc> extra) throws Exception {
    Map<String, Doc> all = new LinkedHashMap<>();
    all.put(doc.module(), doc);
    if (extra != null) {
      all.putAll(extra);
    }
    Admission admission = new Admission(all);
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException("refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new IntCompiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  private static Map<String, byte[]> intFilesOf(String className, byte[] bytes, Codegen cg,
      List<Admission.Verdict> order) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(className + ".class", bytes);
    files.put(className + ".link.json", cg.manifest(order).getBytes(StandardCharsets.UTF_8));
    return files;
  }

  private static Fiber runIntEntry(Info info, long[] words, Object[] refs) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 1));
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.next = info;
    int status = pump(f);
    if (status != Abi.DONE || f.faultMessage() != null) {
      throw new IllegalStateException(
          "entry failed status=" + status + " fault=" + f.faultMessage());
    }
    return f;
  }

  private static long isPayload(Object got) {
    if (!(got instanceof Con.W1 w1)) {
      throw new IllegalStateException("not an IS box: " + got);
    }
    return w1.w0;
  }

  private static boolean methodHasImportBootstrapSlow(byte[] bytes) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      boolean indy = false;
      boolean direct = false;
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof java.lang.classfile.instruction.InvokeDynamicInstruction ind
            && ind.bootstrapMethod() != null
            && ind.bootstrapMethod().owner().equals(ClassDesc.of("ghcjvm.rts.ImportBootstrap"))) {
          indy = true;
        }
        if (el instanceof java.lang.classfile.instruction.InvokeInstruction inv
            && inv.method().owner().asInternalName().equals("ghcjvm/rts/Fiber")
            && inv.method().name().stringValue().equals("tryEnterDirect")) {
          direct = true;
        }
      }
      if (indy && direct) {
        return true;
      }
    }
    return false;
  }

  private static void integerFromIntSharp() {
    withBootstrapForce(() -> {
      try {
        Doc docA = integerModuleA();
        Doc docB = integerModuleB();
        IntCompiled c = compileIntDoc(docA, Map.of(docB.module(), docB));
        checkLoader(new Compiled(c.cg(), c.bytes(), c.order()), "int module");
        IntCompiled cb = compileIntDoc(docB, Map.of(docA.module(), docA));
        Map<String, byte[]> files = new LinkedHashMap<>();
        files.putAll(intFilesOf(c.cg().className, c.bytes(), c.cg(), c.order()));
        files.putAll(intFilesOf(cb.cg().className, cb.bytes(), cb.cg(), cb.order()));
        Linker linker = new Linker(files);
        Info[] pair = linker.linkUnion("W33D3", "mkIS", 1, List.of("int"), List.of("lifted"),
            "W33D3", "goFromIntSharp", 1, List.of("int"), List.of("lifted"));
        Info go = pair[1];
        Fiber f5 = runIntEntry(go, new long[] {5L}, new Object[] {});
        check("w33d: fromInt# 5", isPayload(f5.r[0]) == 5L, "r0=" + f5.r[0]);
        Fiber fneg = runIntEntry(go, new long[] {-7L}, new Object[] {});
        check("w33d: fromInt# -7", isPayload(fneg.r[0]) == -7L, "r0=" + fneg.r[0]);
      } catch (Throwable t) {
        t.printStackTrace(System.out);
        check("w33d: integerFromInt#", false, String.valueOf(t));
      }
    });
  }

  private static void integerFromWord() {
    withBootstrapForce(() -> {
      try {
        Doc docA = integerModuleA();
        Doc docB = integerModuleB();
        IntCompiled c = compileIntDoc(docA, Map.of(docB.module(), docB));
        checkLoader(new Compiled(c.cg(), c.bytes(), c.order()), "word module");
        IntCompiled cb = compileIntDoc(docB, Map.of(docA.module(), docA));
        Map<String, byte[]> files = new LinkedHashMap<>();
        files.putAll(intFilesOf(c.cg().className, c.bytes(), c.cg(), c.order()));
        files.putAll(intFilesOf(cb.cg().className, cb.bytes(), cb.cg(), cb.order()));
        Linker linker = new Linker(files);
        Info[] pair = linker.linkUnion("W33D3", "mkIS", 1, List.of("int"), List.of("lifted"),
            "W33D3", "goFromWord", 1, List.of("word"), List.of("lifted"));
        Info go = pair[1];
        Fiber f5 = runIntEntry(go, new long[] {5L}, new Object[] {});
        check("w33d: fromWord# 5", isPayload(f5.r[0]) == 5L, "r0=" + f5.r[0]);
        Fiber fmax = runIntEntry(go, new long[] {Long.MAX_VALUE}, new Object[] {});
        check("w33d: fromWord# max", isPayload(fmax.r[0]) == Long.MAX_VALUE, "r0=" + fmax.r[0]);
        Fiber fneg = runIntEntry(go, new long[] {Long.MIN_VALUE}, new Object[] {});
        check("w33d: fromWord# 2^63 falls back", isPayload(fneg.r[0]) == 999L, "r0=" + fneg.r[0]);
        Info[] pairCase = new Linker(files).linkUnion("W33D3", "mkIS", 1, List.of("int"),
            List.of("lifted"), "W33D3", "goFromWordCase", 1, List.of("word"), List.of("lifted"));
        Info goCase = pairCase[1];
        Fiber c5 = runIntEntry(goCase, new long[] {5L}, new Object[] {});
        check("w33d: fromWord# case 5", isPayload(c5.r[0]) == 5L, "r0=" + c5.r[0]);
        Fiber cneg = runIntEntry(goCase, new long[] {Long.MIN_VALUE}, new Object[] {});
        check("w33d: fromWord# case 2^63 falls back", isPayload(cneg.r[0]) == 999L,
            "r0=" + cneg.r[0]);
      } catch (Throwable t) {
        t.printStackTrace(System.out);
        check("w33d: integerFromWord#", false, String.valueOf(t));
      }
    });
  }

  private static void integerNegateAbsSignum() {
    withBootstrapForce(() -> {
      try {
        Doc docA = integerModuleA();
        Doc docB = integerModuleB();
        IntCompiled c = compileIntDoc(docA, Map.of(docB.module(), docB));
        checkLoader(new Compiled(c.cg(), c.bytes(), c.order()), "unary module");
        IntCompiled cb = compileIntDoc(docB, Map.of(docA.module(), docA));
        Map<String, byte[]> files = new LinkedHashMap<>();
        files.putAll(intFilesOf(c.cg().className, c.bytes(), c.cg(), c.order()));
        files.putAll(intFilesOf(cb.cg().className, cb.bytes(), cb.cg(), cb.order()));
        Linker linker = new Linker(files);
        Info[] mkPair = linker.linkUnion("W33D3", "mkIS", 1, List.of("int"), List.of("lifted"),
            "W33D3", "go-integerNegate", 1, List.of("lifted"), List.of("lifted"));
        Info mkIS = mkPair[0];
        Info goNeg = mkPair[1];
        Object is5 = runIntEntry(mkIS, new long[] {5L}, new Object[] {}).r[0];
        Object isMin = runIntEntry(mkIS, new long[] {Long.MIN_VALUE}, new Object[] {}).r[0];
        check("w33d: negate 5",
            isPayload(runIntEntry(goNeg, new long[0], new Object[] {is5}).r[0]) == -5L,
            "mismatch");
        check("w33d: negate MIN falls back",
            isPayload(runIntEntry(goNeg, new long[0], new Object[] {isMin}).r[0]) == 999L,
            "mismatch");
        Info[] absPair = new Linker(files).linkUnion("W33D3", "mkIS", 1, List.of("int"),
            List.of("lifted"), "W33D3", "go-integerAbs", 1, List.of("lifted"), List.of("lifted"));
        Info goAbs = absPair[1];
        Object absNeg7 = runIntEntry(absPair[0], new long[] {-7L}, new Object[] {}).r[0];
        Object absMin = runIntEntry(absPair[0], new long[] {Long.MIN_VALUE}, new Object[] {}).r[0];
        check("w33d: abs -7",
            isPayload(runIntEntry(goAbs, new long[0], new Object[] {absNeg7}).r[0]) == 7L,
            "mismatch");
        check("w33d: abs MIN falls back",
            isPayload(runIntEntry(goAbs, new long[0], new Object[] {absMin}).r[0]) == 999L,
            "mismatch");
        Info[] signPair = new Linker(files).linkUnion("W33D3", "mkIS", 1, List.of("int"),
            List.of("lifted"), "W33D3", "go-integerSignum", 1, List.of("lifted"),
            List.of("lifted"));
        Info goSignum = signPair[1];
        Object sign5 = runIntEntry(signPair[0], new long[] {5L}, new Object[] {}).r[0];
        Object signNeg7 = runIntEntry(signPair[0], new long[] {-7L}, new Object[] {}).r[0];
        Object is0 = runIntEntry(signPair[0], new long[] {0L}, new Object[] {}).r[0];
        check("w33d: signum 5",
            isPayload(runIntEntry(goSignum, new long[0], new Object[] {sign5}).r[0]) == 1L,
            "mismatch");
        check("w33d: signum -7",
            isPayload(runIntEntry(goSignum, new long[0], new Object[] {signNeg7}).r[0]) == -1L,
            "mismatch");
        check("w33d: signum 0",
            isPayload(runIntEntry(goSignum, new long[0], new Object[] {is0}).r[0]) == 0L,
            "mismatch");
      } catch (Throwable t) {
        t.printStackTrace(System.out);
        check("w33d: negate/abs/signum", false, String.valueOf(t));
      }
    });
  }

  private static void integerSlowPathDirectImport() {
    withBootstrapForce(() -> {
      try {
        Doc docA = integerModuleA();
        Doc docB = integerModuleB();
        IntCompiled c = compileIntDoc(docA, Map.of(docB.module(), docB));
        checkLoader(new Compiled(c.cg(), c.bytes(), c.order()), "slow-path module");
        check("w33d: slow path emits ImportBootstrap direct call",
            methodHasImportBootstrapSlow(c.bytes()), "no directImportCallCold shape");
      } catch (Throwable t) {
        t.printStackTrace(System.out);
        check("w33d: slow path direct import", false, String.valueOf(t));
      }
    });
  }
}
