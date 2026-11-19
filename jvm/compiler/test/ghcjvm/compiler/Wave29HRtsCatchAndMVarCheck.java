// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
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
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Capability;
import ghcjvm.rts.CatchFrame;
import ghcjvm.rts.Code;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.FiberState;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.MVar;
import ghcjvm.rts.MaskFrame;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.reflect.Field;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Wave 29H Gate-1 verification: deep inline {@code Apply}/{@code catch#}
 * unwind, {@code Fiber.pushContinuation}, and zero-boxing
 * {@code Capability.dispatchingFiber}.
 *
 * <ul>
 *   <li>Test 1: 64-deep nested {@code catch#} unwind (the
 *       {@code exception-catch-unwind:sync} shape: mask + catch + unmask +
 *       re-raise per level) across 200 rounds with exact cleanup counts and
 *       mask restoration, plus a {@code <= 280} byte budget on the hot
 *       {@code tryUnwindSyncRaiseInline} method.</li>
 *   <li>Test 1d: a real compiled JSTG module with 64-deep recursive
 *       {@code catch#} + {@code maskAsyncExceptions#} +
 *       {@code unmaskAsyncExceptions#} + {@code raiseIO#} (every level
 *       catches, increments, and re-raises; the outermost runner unmasks and
 *       returns the exact count 64) with inline-unwind bytecode wiring and a
 *       clean fiber on exit, in both fast and default mode.</li>
 *   <li>Test 2: {@code pushContinuation} leaves the unwind side stack
 *       untouched, faults loudly on special frames in checking mode, and is
 *       what generated {@code RETURN_POINT} methods call.</li>
 *   <li>Test 3: multi-fiber {@code MVar} ping-pong plus masked async cancel
 *       with exact values and {@code null} {@code dispatchingFiber} on every
 *       capability afterwards.</li>
 * </ul>
 */
public final class Wave29HRtsCatchAndMVarCheck {
  private Wave29HRtsCatchAndMVarCheck() {}

  private static final String UNIT = "main";
  private static final String MOD = "W29HRtsCatchMVar";
  private static final String MOD2 = "W29HApplyDirect";

  private static int checks;

  private static void check(String label, boolean cond, String detail) {
    checks++;
    if (!cond) {
      throw new AssertionError(
          "Wave29HRtsCatchAndMVarCheck failed: " + label + " (" + detail + ")");
    }
  }

  /** True when the fast runtime gates are open (direct paths may engage). */
  private static boolean isFast() {
    return Boolean.getBoolean("ghcjvm.fastRuntime")
        || Boolean.getBoolean("ghcjvm.allowUserFfi");
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  /** Minimal probe Code: only its identity and default unwind matter. */
  private static final class ProbeCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("probe");
    }
  }

  public static void main(String[] args) throws Exception {
    testInlineUnwindBytecode();
    testDeepBracketUnwind();
    testApplyDirectDepth();
    testDeepApplyDirectCatchRecursion();
    testPushContinuation();
    testCompiledReturnFrameUsesPushContinuation();
    testMVarPingPongAndCancel();
    check("total check count sane", checks >= 40, "checks=" + checks);
    System.out.println("Wave29HRtsCatchAndMVarCheck OK (" + checks + " checks)");
  }

  // ------------------------------------------------------------ Test 1a: size

  /** Hot {@code tryUnwindSyncRaiseInline} must stay under HotSpot's 325B limit. */
  private static void testInlineUnwindBytecode() throws Exception {
    byte[] bytes;
    try (var in = CatchFrame.class.getResourceAsStream("CatchFrame.class")) {
      if (in == null) {
        throw new IllegalStateException("CatchFrame.class bytes not found");
      }
      bytes = in.readAllBytes();
    }
    ClassModel cm = ClassFile.of().parse(bytes);
    MethodModel target = null;
    for (MethodModel m : cm.methods()) {
      if (m.methodName().stringValue().equals("tryUnwindSyncRaiseInline")) {
        target = m;
      }
    }
    check("tryUnwindSyncRaiseInline present", target != null, "missing method");
    check("tryUnwindSyncRaiseInline has code", target.code().isPresent(), "abstract?");
    int size = 0;
    for (CodeElement el : target.code().orElseThrow().elementList()) {
      if (el instanceof Instruction ins) {
        size += ins.sizeInBytes();
      }
    }
    check(
        "tryUnwindSyncRaiseInline bytecode <= 280B (FreqInlineSize 325B)",
        size <= 280,
        "bytes=" + size);
  }

  // ------------------------------------------------------- Test 1b: 64-deep

  /**
   * 64-deep nested {@code catch#} with re-raise per level (the
   * {@code exception-catch-unwind:sync} {@code bracket_} shape): 200 rounds,
   * exact cleanup count 64 per round, exact {@code Abi.UNMASKED} restore.
   * The raise leg runs through {@code raiseUser} + {@code raise} (so {@code
   * unwindRangeFast} delivers the post-range {@code above == -1} entry),
   * while a second loop covers the slow {@code above >= 0} scan. In default
   * mode the inline path fail-closes with zero mutation.
   */
  private static void testDeepBracketUnwind() {
    ProbeCode probe = new ProbeCode();
    Info popCatch = Info.block(probe, 0, Abi.RETURN_POINT, "w29h-pop", 0, 0, 0, 1);
    Info tramp = Info.block(probe, 0, Abi.FUNCTION, "<catch-handler>", 0, 2, 0, 0);
    Object handlerClosure = new Object();
    String payload = "w29h-cleanup";

    if (!isFast()) {
      Fiber f = freshFiber();
      if (!CatchFrame.pushCompiledWithPop(f, tramp, handlerClosure, Abi.UNMASKED, popCatch)) {
        throw new IllegalStateException("push: " + f.faultMessage());
      }
      int refsBefore = f.stackDepthRefs();
      int wordsBefore = f.stackDepthWords();
      f.raised = new HsException(HsException.USER, payload);
      int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, refsBefore);
      check("default mode declines inline unwind", sd == Integer.MIN_VALUE, "sd=" + sd);
      check(
          "decline mutates nothing",
          f.stackDepthRefs() == refsBefore
              && f.stackDepthWords() == wordsBefore
              && f.raised != null,
          "refs=" + f.stackDepthRefs());
      return;
    }

    int depth = 64;
    int rounds = 200;
    int totalCleanups = 0;
    for (int round = 0; round < rounds; round++) {
      Fiber f = freshFiber();
      f.mask = Abi.UNMASKED;
      int[] catchDepths = new int[depth];
      for (int level = 0; level < depth; level++) {
        if (!CatchFrame.pushCompiledWithPop(f, tramp, handlerClosure, Abi.UNMASKED, popCatch)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
        catchDepths[level] = f.stackDepthRefs();
      }
      int cleanups = 0;
      for (int level = 0; level < depth; level++) {
        int catchDepth = catchDepths[depth - 1 - level];
        if (level > 0) {
          f.mask = Abi.UNMASKED;
        }
        int rst = f.raiseUser(payload);
        check("raise arms RAISE", rst == Abi.RAISE, "round=" + round + " st=" + rst);
        int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, catchDepth);
        if (sd == Integer.MIN_VALUE) {
          throw new IllegalStateException(
              "declined at round " + round + " level " + level + " refs=" + f.stackDepthRefs());
        }
        cleanups++;
        totalCleanups++;
      }
      check("round cleanup count exact 64", cleanups == depth, "round=" + round);
      check(
          "handler ran under MASKED_INTERRUPTIBLE",
          f.mask == Abi.MASKED_INTERRUPTIBLE,
          "round=" + round + " mask=" + f.mask);
      check("raise cleared", f.raised == null, "round=" + round);
      boolean finished = MaskFrame.finishInline(f, f.stackDepthRefs(), null);
      check("final mask restore pops", finished, "round=" + round);
      check("mask restored to UNMASKED", f.mask == Abi.UNMASKED, "mask=" + f.mask);
      check(
          "stack + directDepth empty on exit",
          f.stackDepthRefs() == 0 && f.stackDepthWords() == 0 && f.directDepth == 0,
          "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
    }
    check(
        "200 rounds x 64 cleanups exact", totalCleanups == rounds * depth, "total=" + totalCleanups);

    // Slow path: direct inline unwind with frames above the catch, no raise leg.
    int slowRounds = 20;
    int slowTotal = 0;
    for (int round = 0; round < slowRounds; round++) {
      Fiber f = freshFiber();
      f.mask = Abi.UNMASKED;
      for (int level = 0; level < depth; level++) {
        if (!CatchFrame.pushCompiledWithPop(f, tramp, handlerClosure, Abi.UNMASKED, popCatch)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
      }
      boolean first = true;
      for (int level = 0; level < depth; level++) {
        int refs = f.stackDepthRefs();
        int catchDepth = first ? refs : refs - 1;
        if (!first) {
          check(
              "handler mask restore on top",
              f.topInfo() == MaskFrame.frame(),
              "round=" + round + " top=" + f.topInfo());
        }
        first = false;
        f.raised = new HsException(HsException.USER, payload);
        int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, catchDepth);
        if (sd == Integer.MIN_VALUE) {
          throw new IllegalStateException("slow declined at round " + round + " level " + level);
        }
        slowTotal++;
      }
      boolean finished = MaskFrame.finishInline(f, f.stackDepthRefs(), null);
      check("slow final mask restore pops", finished, "round=" + round);
      check("slow mask restored to UNMASKED", f.mask == Abi.UNMASKED, "mask=" + f.mask);
      check(
          "slow stack + directDepth empty on exit",
          f.stackDepthRefs() == 0 && f.stackDepthWords() == 0 && f.directDepth == 0,
          "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
    }
    check(
        "slow 20 rounds x 64 cleanups exact",
        slowTotal == slowRounds * depth,
        "total=" + slowTotal);
  }

  // ------------------------------------------------- Test 1c: apply depth

  /**
   * The {@code bracket_} saturation chain ({@code mask} + {@code catch#} +
   * {@code unmask} per level, applied via {@code Apply.applyVoid}) needs 64+
   * consecutive {@code tryEnterApplyDirect} grants. With the fast gates open
   * the cap is 256; closed it is exactly 24 (bit-for-bit {@code
   * tryEnterDirect}, keeping {@code Wave4DirectCallPerfCheck} and {@code
   * Wave33B} green). {@code MAX_DIRECT_DEPTH} itself never moves.
   */
  private static void testApplyDirectDepth() {
    check(
        "MAX_DIRECT_DEPTH stays 24", Fiber.MAX_DIRECT_DEPTH == 24, "depth=" + Fiber.MAX_DIRECT_DEPTH);
    check(
        "MAX_APPLY_DIRECT_DEPTH is 256",
        Fiber.MAX_APPLY_DIRECT_DEPTH == 256,
        "depth=" + Fiber.MAX_APPLY_DIRECT_DEPTH);
    check(
        "MAX_THUNK_DIRECT_DEPTH is 640",
        Fiber.MAX_THUNK_DIRECT_DEPTH == 640,
        "depth=" + Fiber.MAX_THUNK_DIRECT_DEPTH);

    Fiber pinned = freshFiber();
    pinned.directDepth = Fiber.MAX_DIRECT_DEPTH;
    check(
        "tryEnterDirect still bounces at 24",
        !pinned.tryEnterDirect() && pinned.directDepth == Fiber.MAX_DIRECT_DEPTH,
        "depth=" + pinned.directDepth);
    boolean applyGrant = pinned.tryEnterApplyDirect();
    check(
        "tryEnterApplyDirect at 24 follows the fast gate",
        applyGrant == isFast(),
        "fast=" + isFast() + " grant=" + applyGrant);
    if (applyGrant) {
      pinned.leaveDirect();
    }
    check("depth back to 24", pinned.directDepth == 24, "depth=" + pinned.directDepth);

    Fiber f = freshFiber();
    int cap = isFast() ? Fiber.MAX_APPLY_DIRECT_DEPTH : Fiber.MAX_DIRECT_DEPTH;
    int grants = 0;
    while (f.tryEnterApplyDirect()) {
      grants++;
      if (grants > Fiber.MAX_APPLY_DIRECT_DEPTH) {
        break;
      }
    }
    check("consecutive apply grants hit the cap", grants == cap, "grants=" + grants);
    check(
        "grant refused exactly at the cap",
        !f.tryEnterApplyDirect() && f.directDepth == cap,
        "depth=" + f.directDepth);
    for (int i = 0; i < grants; i++) {
      f.leaveDirect();
    }
    check("all grants released", f.directDepth == 0, "depth=" + f.directDepth);
  }

  // --------------------------------- Test 1d: 64-deep apply-direct catch

  /**
   * 64-deep recursive {@code catch#} + {@code maskAsyncExceptions#} +
   * {@code unmaskAsyncExceptions#} + {@code raiseIO#} chain (the {@code
   * exception-catch-unwind:sync} {@code bracket_} saturation shape that used
   * to bounce at depth 24): the base raises {@code Box 0#}, each of the 64
   * levels catches, increments, and re-raises to its parent, and the
   * outermost runner unmasks and returns the exact count 64. In fast mode the
   * nest stays inline through the 256-deep {@code tryEnterApplyDirect}
   * grants (Codegen {@code $direct}, {@code ApplyBootstrap}, {@code Pap} /
   * {@code Combinator} specializers); in default mode the identical bytecode
   * bounces at 24 and still returns exactly 64.
   */
  private static void testDeepApplyDirectCatchRecursion() throws Exception {
    Doc doc = buildApplyDirectDoc();
    Path tmpDir = Files.createTempDirectory("w29h-applydirect");
    try {
      Path jsonPath = tmpDir.resolve(MOD2 + ".jstg.json");
      Files.writeString(jsonPath, Writer.write(doc));
      Map<String, byte[]> files = Main.compile(List.of(jsonPath));
      byte[] bytes = files.get("hs/main/" + MOD2 + ".class");
      check("apply-direct module class emitted", bytes != null, String.valueOf(files.keySet()));

      ClassModel cm = ClassFile.of().parse(bytes);
      String internal = cm.thisClass().asInternalName();
      Loader.check(internal, internal, bytes);
      check("Loader.check accepted apply-direct class", true, internal);

      int applyDirect = 0;
      int cappedDirect = 0;
      int inlineUnwind = 0;
      for (MethodModel m : cm.methods()) {
        if (m.code().isEmpty()) {
          continue;
        }
        for (CodeElement el : m.code().orElseThrow().elementList()) {
          if (el instanceof InvokeInstruction inv) {
            String owner = inv.method().owner().asInternalName();
            String name = inv.method().name().stringValue();
            if ("ghcjvm/rts/Fiber".equals(owner) && "tryEnterApplyDirect".equals(name)) {
              applyDirect++;
            } else if ("ghcjvm/rts/Fiber".equals(owner) && "tryEnterDirect".equals(name)) {
              cappedDirect++;
            } else if ("ghcjvm/rts/CatchFrame".equals(owner)
                && "tryUnwindSyncRaiseInline".equals(name)) {
              inlineUnwind++;
            }
          }
        }
      }
      check(
          "recursive $direct chain uses fast-gated tryEnterDirect grants",
          (applyDirect + cappedDirect) >= 1,
          "tryEnterDirect=" + (applyDirect + cappedDirect));
      check(
          "catch# sites route through the inline unwind",
          inlineUnwind >= 1,
          "tryUnwindSyncRaiseInline=" + inlineUnwind);

      Linker linker = new Linker(files);
      Info entry = linker.link(MOD2, "runApplyDirect", 2, List.of("int"), List.of("int"));
      Fiber f = new Fiber(50_000, 1 << 18, true);
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = 0L;
      f.next = entry;
      int st = Dispatcher.run(f);
      check(
          "64-deep catch#/mask#/unmask#/raiseIO# chain completed cleanly",
          st == Abi.DONE && f.faultMessage() == null,
          "status=" + st + " fault=" + f.faultMessage());
      check("64 levels each caught, incremented, and re-raised", f.w[0] == 64L, "got=" + f.w[0]);
      check("mask restored to UNMASKED", f.mask == Abi.UNMASKED, "mask=" + f.mask);
      check(
          "stack + directDepth completely empty on exit",
          f.stackDepthRefs() == 0 && f.stackDepthWords() == 0 && f.directDepth == 0,
          "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords() + " dd=" + f.directDepth);
    } finally {
      try (var walk = Files.walk(tmpDir)) {
        walk.sorted(Comparator.reverseOrder()).forEach(p -> p.toFile().delete());
      }
    }
  }

  private static Ident gid2(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", MOD2);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", UNIT);
    return new Ident(jsonRender(m), "binding", UNIT, MOD2, "v", name, null, -1);
  }

  private static Ident conId2(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", MOD2);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", UNIT);
    return new Ident(jsonRender(m), "constructor", UNIT, MOD2, "d", name, null, -1);
  }

  private static Ident tyconId2(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", MOD2);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", UNIT);
    return new Ident(jsonRender(m), "tycon", UNIT, MOD2, "t", name, null, -1);
  }

  private static Ident realWorldId() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "GHC.Internal.Prim");
    m.put("name", "realWorld#");
    m.put("ns", "v");
    m.put("unit", "ghc-internal");
    return new Ident(
        jsonRender(m), "binding", "ghc-internal", "GHC.Internal.Prim", "v", "realWorld#", null, -1);
  }

  private static Bind topFun2(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(
        new Binder(id, List.of(Rep.LIFTED), true),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  /**
   * Builds the {@code W29HApplyDirect} module:
   * <ul>
   *   <li>{@code unpack = \e s -> case e of Box v -> Box v} (outermost catcher);</li>
   *   <li>{@code raiseInc = \v sv ->} increment and {@code raiseIO#} under the
   *       external token, and {@code reRaise = \e s ->} re-raise each caught
   *       level under a fresh {@code maskAsyncExceptions#} (Wave 29A shape);</li>
   *   <li>{@code down = \n s ->} base {@code raiseIO# (Box 0#)}, else mask the
   *       recursive call, {@code catch#} it with {@code reRaise}, and rebox;</li>
   *   <li>{@code runApplyDirect = \dummy s -> case catch# (mask d64) unpack s
   *       of Box r -> case unmask (\sR -> Box r) realWorld# of Box r2 -> r2}.</li>
   * </ul>
   */
  private static Doc buildApplyDirectDoc() {
    Ident boxTy = tyconId2("Box");
    Ident boxCon = conId2("Box");
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(boxCon.key(), new Constructor(boxCon, boxTy, 1, 1, List.of(Rep.INT), null));
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(boxTy.key(), new TyConEntry(boxTy, List.of(boxCon), List.of(1)));

    List<Rep> intRes = List.of(Rep.INT);
    List<Rep> liftedRes = List.of(Rep.LIFTED);
    Ident rwTok = realWorldId();

    // unpack = \e s -> case e of Box v -> Box v
    Ident unpackId = gid2("unpack");
    Binder ue = new Binder(lid("ue", 200), liftedRes, false);
    Binder us = new Binder(lid("us", 201), List.of(), false);
    Binder uv = new Binder(lid("uv", 202), intRes, false);
    Bind unpackBind =
        topFun2(
            unpackId,
            List.of(ue, us),
            liftedRes,
            new CaseE(
                new App(ue.id(), List.of()),
                new Binder(lid("scrU", 203), liftedRes, false),
                new AltType("alg", 0, boxTy, null),
                List.of(
                    new Alt(
                        "data",
                        boxCon,
                        null,
                        List.of(uv),
                        new ConE(boxCon, List.of(new VarArg(uv.id())), List.of())))));

    // raiseInc = \v sv -> case +# v 1 of v1 -> let b = Box v1 in raiseIO# b realWorld#
    // (state is phantom: nested positions use the external token, mirroring
    // innerMaskSeq/runBracketSavedLocals; sv stays as the unused arity slot).
    Ident raiseIncId = gid2("raiseInc");
    Binder iv = new Binder(lid("iv", 204), intRes, false);
    Binder isv = new Binder(lid("isv", 205), List.of(), false);
    Binder i1 = new Binder(lid("i1", 206), intRes, false);
    Binder ib = new Binder(lid("ib", 207), liftedRes, false);
    Expr raiseIncStep =
        new CaseE(
            new OpE(
                primop("+#"), List.of(new VarArg(iv.id()), new LitArg(intLit(1))), intRes, null),
            i1,
            new AltType("prim", 0, null, Rep.INT),
            List.of(
                new Alt(
                    "default",
                    null,
                    null,
                    List.of(),
                    new LetE(
                        false,
                        false,
                        List.of(
                            new Bind(
                                ib,
                                new Jstg.ConRhs(
                                    "dont-care", boxCon, List.of(new VarArg(i1.id())), List.of()))),
                        new OpE(
                            primop("raiseIO#"),
                            List.of(new VarArg(ib.id()), new VarArg(rwTok)),
                            liftedRes,
                            null)))));
    Bind raiseIncBind = topFun2(raiseIncId, List.of(iv, isv), liftedRes, raiseIncStep);

    // reRaise = \e s -> case e of Box v ->
    //   let rc = \sr2 -> raiseInc v sr2 in maskAsyncExceptions# rc realWorld#
    // (mirrors the proven rethrowHandler shape: state lives only at the top
    // level, the raise runs under a mask like Wave 29A's bracket rethrow).
    Ident reRaiseId = gid2("reRaise");
    Binder re = new Binder(lid("re", 208), liftedRes, false);
    Binder rsc = new Binder(lid("rsc", 209), List.of(), false);
    Binder rv = new Binder(lid("rv", 210), intRes, false);
    Binder rcB = new Binder(lid("rc", 211), liftedRes, false);
    Binder sr2 = new Binder(lid("sr2", 212), List.of(), false);
    Bind reRaiseBind =
        topFun2(
            reRaiseId,
            List.of(re, rsc),
            liftedRes,
            new CaseE(
                new App(re.id(), List.of()),
                new Binder(lid("scrR", 213), liftedRes, false),
                new AltType("alg", 0, boxTy, null),
                List.of(
                    new Alt(
                        "data",
                        boxCon,
                        null,
                        List.of(rv),
                        new LetE(
                            false,
                            false,
                            List.of(
                                new Bind(
                                    rcB,
                                    new Closure(
                                        "reentrant",
                                        "none",
                                        List.of(rv.id()),
                                        List.of(sr2),
                                        new App(
                                            raiseIncId,
                                            List.of(new VarArg(rv.id()), new VarArg(sr2.id()))),
                                        liftedRes,
                                        false))),
                            new OpE(
                                primop("maskAsyncExceptions#"),
                                List.of(new VarArg(rcB.id()), new VarArg(rwTok)),
                                liftedRes,
                                null))))));

    // down = \n s ->
    //   case ==# n 0 of
    //     1# -> let b0 = Box 0# in raiseIO# b0 realWorld#
    //     _  -> case -# n 1 of n1 ->
    //       let sub = \sSub -> down n1 sSub in
    //       let masked = \sM -> maskAsyncExceptions# sub sM in
    //       case catch# masked reRaise realWorld# of Box v -> Box v
    // (nested state positions use the external token; s stays the arity slot).
    Ident downId = gid2("down");
    Binder dn = new Binder(lid("dn", 214), intRes, false);
    Binder dsc = new Binder(lid("dsc", 215), List.of(), false);
    Binder dn1 = new Binder(lid("dn1", 216), intRes, false);
    Binder subB = new Binder(lid("sub", 217), liftedRes, false);
    Binder subS = new Binder(lid("subS", 218), List.of(), false);
    Binder mskB = new Binder(lid("msk", 219), liftedRes, false);
    Binder mskS = new Binder(lid("mskS", 220), List.of(), false);
    Binder dv = new Binder(lid("dv", 221), intRes, false);
    Binder b0 = new Binder(lid("b0", 222), liftedRes, false);
    Expr downStep =
        new CaseE(
            new OpE(
                primop("-#"), List.of(new VarArg(dn.id()), new LitArg(intLit(1))), intRes, null),
            dn1,
            new AltType("prim", 0, null, Rep.INT),
            List.of(
                new Alt(
                    "default",
                    null,
                    null,
                    List.of(),
                    new LetE(
                        false,
                        false,
                        List.of(
                            new Bind(
                                subB,
                                new Closure(
                                    "reentrant",
                                    "none",
                                    List.of(dn1.id()),
                                    List.of(subS),
                                    new App(
                                        downId,
                                        List.of(new VarArg(dn1.id()), new VarArg(subS.id()))),
                                    liftedRes,
                                    false))),
                        new LetE(
                            false,
                            false,
                            List.of(
                                new Bind(
                                    mskB,
                                    new Closure(
                                        "reentrant",
                                        "none",
                                        List.of(subB.id()),
                                        List.of(mskS),
                                        new OpE(
                                            primop("maskAsyncExceptions#"),
                                            List.of(
                                                new VarArg(subB.id()), new VarArg(mskS.id())),
                                            liftedRes,
                                            null),
                                        liftedRes,
                                        false))),
                            new CaseE(
                                new OpE(
                                    primop("catch#"),
                                    List.of(
                                        new VarArg(mskB.id()),
                                        new VarArg(reRaiseId),
                                        new VarArg(rwTok)),
                                    liftedRes,
                                    null),
                                new Binder(lid("scrD", 223), liftedRes, false),
                                new AltType("alg", 0, boxTy, null),
                                List.of(
                                    new Alt(
                                        "data",
                                        boxCon,
                                        null,
                                        List.of(dv),
                                        new ConE(
                                            boxCon,
                                            List.of(new VarArg(dv.id())),
                                            List.of())))))))));
    Expr downBase =
        new LetE(
            false,
            false,
            List.of(
                new Bind(
                    b0,
                    new Jstg.ConRhs(
                        "dont-care", boxCon, List.of(new LitArg(intLit(0))), List.of()))),
            new OpE(
                primop("raiseIO#"),
                List.of(new VarArg(b0.id()), new VarArg(rwTok)),
                liftedRes,
                null));
    Expr downBody =
        new CaseE(
            new OpE(
                primop("==#"), List.of(new VarArg(dn.id()), new LitArg(intLit(0))), intRes, null),
            new Binder(lid("utEq", 224), intRes, false),
            new AltType("prim", 0, null, Rep.INT),
            List.of(
                new Alt("default", null, null, List.of(), downStep),
                new Alt("lit", null, intLit(1), List.of(), downBase)));
    Bind downBind = topFun2(downId, List.of(dn, dsc), liftedRes, downBody);

    // d64 = \sD -> down 64# sD
    Ident d64Id = gid2("d64");
    Binder d64s = new Binder(lid("d64s", 225), List.of(), false);
    Bind d64Bind =
        topFun2(
            d64Id,
            List.of(d64s),
            liftedRes,
            new App(downId, List.of(new LitArg(intLit(64)), new VarArg(d64s.id()))));

    // topM = \sT -> maskAsyncExceptions# d64 sT
    Ident topMId = gid2("topM");
    Binder tmS = new Binder(lid("tmS", 226), List.of(), false);
    Bind topMBind =
        topFun2(
            topMId,
            List.of(tmS),
            liftedRes,
            new OpE(
                primop("maskAsyncExceptions#"),
                List.of(new VarArg(d64Id), new VarArg(tmS.id())),
                liftedRes,
                null));

    // runApplyDirect = \dummy s ->
    //   case catch# topM unpack s of Box r ->
    //     let ret = \sR -> Box r in
    //     case unmaskAsyncExceptions# ret realWorld# of Box r2 -> r2
    Ident runADId = gid2("runApplyDirect");
    Binder rdum = new Binder(lid("rdum", 227), intRes, false);
    Binder rads = new Binder(lid("rads", 228), List.of(), false);
    Binder rr = new Binder(lid("rr", 229), intRes, false);
    Binder retB = new Binder(lid("ret", 230), liftedRes, false);
    Binder retS = new Binder(lid("retS", 231), List.of(), false);
    Binder rr2 = new Binder(lid("rr2", 232), intRes, false);
    Bind runADBind =
        topFun2(
            runADId,
            List.of(rdum, rads),
            intRes,
            new CaseE(
                new OpE(
                    primop("catch#"),
                    List.of(new VarArg(topMId), new VarArg(unpackId), new VarArg(rads.id())),
                    liftedRes,
                    null),
                new Binder(lid("scrR1", 233), liftedRes, false),
                new AltType("alg", 0, boxTy, null),
                List.of(
                    new Alt(
                        "data",
                        boxCon,
                        null,
                        List.of(rr),
                        new LetE(
                            false,
                            false,
                            List.of(
                                new Bind(
                                    retB,
                                    new Closure(
                                        "reentrant",
                                        "none",
                                        List.of(rr.id()),
                                        List.of(retS),
                                        new ConE(
                                            boxCon, List.of(new VarArg(rr.id())), List.of()),
                                        liftedRes,
                                        false))),
                            new CaseE(
                                new OpE(
                                    primop("unmaskAsyncExceptions#"),
                                    List.of(new VarArg(retB.id()), new VarArg(rwTok)),
                                    liftedRes,
                                    null),
                                new Binder(lid("scrR2", 234), liftedRes, false),
                                new AltType("alg", 0, boxTy, null),
                                List.of(
                                    new Alt(
                                        "data",
                                        boxCon,
                                        null,
                                        List.of(rr2),
                                        new App(rr2.id(), List.of())))))))));

    return new Doc(
        UNIT,
        MOD2,
        List.of(),
        List.of(
            new BindGroup(
                true,
                List.of(
                    unpackBind, raiseIncBind, reRaiseBind, downBind, d64Bind, topMBind,
                    runADBind))),
        ctors,
        tycons,
        Map.of(rwTok.key(), new Jstg.External(rwTok, 0, "absent", "other", List.of(), false)),
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  // ------------------------------------------------- Test 2: pushContinuation

  /** Reads the package-private unwind side-stack height via reflection. */
  private static int specialTopOf(Fiber f) throws Exception {
    Field fld = Fiber.class.getDeclaredField("specialTop");
    fld.setAccessible(true);
    return fld.getInt(f);
  }

  /** Normal (non-special) return-point Info for continuation pushes. */
  private static Info normalReturnPoint() {
    return Info.block(new ProbeCode(), 0, Abi.RETURN_POINT, "w29h-ret", 0, 0, 0, 1);
  }

  private static void testPushContinuation() throws Exception {
    Fiber f = freshFiber();
    int before = specialTopOf(f);
    Info ret = normalReturnPoint();
    f.pushContinuation(ret);
    check(
        "pushContinuation leaves specialTop unchanged",
        specialTopOf(f) == before,
        "before=" + before);
    check("pushContinuation lands on top", f.topInfo() == ret, "top=" + f.topInfo());
    Object popped = f.popR();
    check("pushContinuation frame pops cleanly", popped == ret, "popped=" + popped);
    check(
        "stack empty after pop",
        f.stackDepthRefs() == 0 && f.directDepth == 0,
        "refs=" + f.stackDepthRefs());

    // A special frame pushed the classic way still records; the fast path
    // must never be used for it outside checking either (same top, but the
    // side stack records exactly one entry).
    Fiber g = freshFiber();
    int gBefore = specialTopOf(g);
    g.pushInfo(CatchFrame.frame());
    check(
        "pushInfo still records special frames", specialTopOf(g) == gBefore + 1, "before=" + gBefore);
    g.popR();

    Fiber checking = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, true);
    boolean rejected = false;
    try {
      checking.pushContinuation(CatchFrame.frame());
    } catch (IllegalStateException expected) {
      rejected = true;
    }
    check("checking mode rejects special pushContinuation", rejected, "no fault");
    checking.pushContinuation(normalReturnPoint());
    check(
        "checking mode accepts normal pushContinuation",
        checking.stackDepthRefs() == 1,
        "refs=" + checking.stackDepthRefs());
  }

  // --------------------------------------- Test 2b: generated call sites

  private static Ident gid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", MOD);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", UNIT);
    return new Ident(jsonRender(m), "binding", UNIT, MOD, "v", name, null, -1);
  }

  private static String jsonRender(Map<String, Object> m) {
    StringBuilder sb = new StringBuilder("{");
    boolean first = true;
    for (Map.Entry<String, Object> e : m.entrySet()) {
      if (!first) {
        sb.append(",");
      }
      first = false;
      sb.append("\"").append(e.getKey()).append("\":");
      Object v = e.getValue();
      if (v instanceof String s) {
        sb.append("\"").append(s).append("\"");
      } else {
        sb.append(v);
      }
    }
    return sb.append("}").toString();
  }

  private static Ident lid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(jsonRender(m), "binding", null, null, "v", name, null, ord);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Ident conId(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", MOD);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", UNIT);
    return new Ident(jsonRender(m), "constructor", UNIT, MOD, "d", name, null, -1);
  }

  private static Ident tyconId(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", MOD);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", UNIT);
    return new Ident(jsonRender(m), "tycon", UNIT, MOD, "t", name, null, -1);
  }

  private static Lit intLit(long v) {
    return new Lit("number", "int", Long.toString(v), null, null, null, null, null);
  }

  /**
   * Compiles a module with a genuine non-tail call and asserts the generated
   * return-frame sites invoke {@code Fiber.pushContinuation} (not {@code
   * pushInfo}), then runs it for exact results.
   */
  private static void testCompiledReturnFrameUsesPushContinuation() throws Exception {
    Ident boxTy = tyconId("Box");
    Ident boxCon = conId("Box");
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(boxCon.key(), new Constructor(boxCon, boxTy, 1, 1, List.of(Rep.INT), null));
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(boxTy.key(), new TyConEntry(boxTy, List.of(boxCon), List.of(1)));

    List<Rep> intRes = List.of(Rep.INT);

    // callee = \s -> case getMaskingState# s of m -> 7# (opaque: never inlined).
    Ident calleeId = gid("w29hCallee");
    Binder calleeS = new Binder(lid("cs", 1), List.of(), false);
    Binder calleeM = new Binder(lid("cm", 2), intRes, false);
    Bind calleeBind =
        new Bind(
            new Binder(calleeId, List.of(Rep.LIFTED), true),
            new Closure(
                "reentrant",
                "none",
                List.of(),
                List.of(calleeS),
                new CaseE(
                    new OpE(
                        primop("getMaskingState#"), List.of(new VarArg(calleeS.id())), intRes, null),
                    calleeM,
                    new AltType("multi", 1, null, null),
                    List.of(new Alt("default", null, null, List.of(calleeM), new LitE(intLit(7))))),
                intRes,
                false));

    // caller = \x s -> case callee s of r -> x +# r (non-tail: return frame).
    Ident callerId = gid("w29hCaller");
    Binder callerX = new Binder(lid("cx", 3), intRes, false);
    Binder callerS = new Binder(lid("cs2", 4), List.of(), false);
    Binder callerR = new Binder(lid("cr", 5), intRes, false);
    Binder callerSum = new Binder(lid("csum", 6), intRes, false);
    Expr addBody =
        new CaseE(
            new OpE(
                primop("+#"),
                List.of(new VarArg(callerX.id()), new VarArg(callerR.id())),
                intRes,
                null),
            callerSum,
            new AltType("prim", 0, null, Rep.INT),
            List.of(new Alt("default", null, null, List.of(), new App(callerSum.id(), List.of()))));
    Bind callerBind =
        new Bind(
            new Binder(callerId, List.of(Rep.LIFTED), true),
            new Closure(
                "reentrant",
                "none",
                List.of(),
                List.of(callerX, callerS),
                new CaseE(
                    new App(calleeId, List.of(new VarArg(callerS.id()))),
                    callerR,
                    new AltType("prim", 0, null, Rep.INT),
                    List.of(new Alt("default", null, null, List.of(callerR), addBody))),
                intRes,
                false));

    Doc doc =
        new Doc(
            UNIT,
            MOD,
            List.of(),
            List.of(new BindGroup(true, List.of(calleeBind, callerBind))),
            ctors,
            tycons,
            Map.of(),
            new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));

    Path tmpDir = Files.createTempDirectory("w29h-pushcont");
    try {
      Path jsonPath = tmpDir.resolve(MOD + ".jstg.json");
      Files.writeString(jsonPath, Writer.write(doc));
      Map<String, byte[]> files = Main.compile(List.of(jsonPath));
      byte[] bytes = files.get("hs/main/" + MOD + ".class");
      check("compiled class emitted", bytes != null, String.valueOf(files.keySet()));

      ClassModel cm = ClassFile.of().parse(bytes);
      String internal = cm.thisClass().asInternalName();
      Loader.check(internal, internal, bytes);

      int pushCont = 0;
      int pushInfo = 0;
      for (MethodModel m : cm.methods()) {
        if (m.code().isEmpty()) {
          continue;
        }
        for (CodeElement el : m.code().orElseThrow().elementList()) {
          if (el instanceof InvokeInstruction inv) {
            String owner = inv.method().owner().asInternalName();
            String name = inv.method().name().stringValue();
            if ("ghcjvm/rts/Fiber".equals(owner) && "pushContinuation".equals(name)) {
              pushCont++;
            } else if ("ghcjvm/rts/Fiber".equals(owner) && "pushInfo".equals(name)) {
              pushInfo++;
            }
          }
        }
      }
      check(
          "generated RETURN_POINT sites call pushContinuation",
          pushCont >= 1,
          "pushContinuation=" + pushCont + " pushInfo=" + pushInfo);

      Linker linker = new Linker(files);
      Info entry = linker.link(MOD, "w29hCaller", 2, List.of("int"), List.of("int"));
      Fiber f = new Fiber(50_000, 1 << 18, true);
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = 1000L;
      f.next = entry;
      int st = Dispatcher.run(f);
      check(
          "w29hCaller completed cleanly",
          st == Abi.DONE && f.faultMessage() == null,
          "status=" + st + " fault=" + f.faultMessage());
      check("w29hCaller returns 1007", f.w[0] == 1007L, "got=" + f.w[0]);
      check("w29hCaller mask restored", f.mask == Abi.UNMASKED, "mask=" + f.mask);
      check(
          "w29hCaller stack clean",
          f.stackDepthRefs() == 0 && f.stackDepthWords() == 0 && f.directDepth == 0,
          "refs=" + f.stackDepthRefs());
    } finally {
      try (var walk = Files.walk(tmpDir)) {
        walk.sorted(Comparator.reverseOrder()).forEach(p -> p.toFile().delete());
      }
    }
  }

  // ------------------------------------------------- Test 3: MVar + cancel

  /** One side of an MVar ping-pong pair: takes tokens, puts tokens + delta. */
  private static final class PingPong extends Code {
    final MVar in;
    final MVar out;
    final int rounds;
    final int putDelta;
    final Info self;
    final Info afterTake;
    final Info afterPut;
    int round;
    int token;
    boolean failed;

    PingPong(String name, MVar in, MVar out, int rounds, int putDelta) {
      this.in = in;
      this.out = out;
      this.rounds = rounds;
      this.putDelta = putDelta;
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
      this.afterTake = Info.block(this, 1, Abi.RETURN_POINT, name + "$afterTake", 0, 1, 0, 0);
      this.afterPut = Info.block(this, 2, Abi.RETURN_POINT, name + "$afterPut", 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      if (label == 0) {
        f.next = afterTake;
        int st = in.take(f);
        if (st == Abi.BLOCK) {
          return Abi.BLOCK;
        }
        if (st != Abi.CONTINUE) {
          failed = true;
          return Abi.DONE;
        }
        label = 1;
      }
      if (label == 1) {
        int got = ((Integer) f.r[0]).intValue();
        f.r[0] = null;
        if (got != round) {
          failed = true;
          return Abi.DONE;
        }
        token = got;
        f.r[1] = Integer.valueOf(token + putDelta);
        f.next = afterPut;
        int st = out.put(f);
        if (st == Abi.BLOCK) {
          return Abi.BLOCK;
        }
        if (st != Abi.CONTINUE) {
          failed = true;
          return Abi.DONE;
        }
      }
      round++;
      if (round == rounds) {
        return Abi.DONE;
      }
      f.next = self;
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return label == 1 ? afterTake : (label == 2 ? afterPut : self);
    }
  }

  /** Child for the async-cancel leg: blocks in {@code take} until killed. */
  private static final class CancelChild extends Code {
    final MVar gate;
    final Info self;
    boolean unexpectedWake;

    CancelChild(MVar gate) {
      this.gate = gate;
      this.self = Info.block(this, 0, Abi.RETURN_POINT, "w29h-cancel-child", 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      f.next = self;
      int st = gate.take(f);
      if (st == Abi.BLOCK) {
        return Abi.BLOCK;
      }
      // The gate is never filled: any synchronous take is a lost-wakeup bug.
      unexpectedWake = true;
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Records async-cancel delivery, then terminates the fiber. */
  private static final class CancelHandler extends Code {
    final AtomicInteger delivered;
    final Info self;

    CancelHandler(AtomicInteger delivered) {
      this.delivered = delivered;
      this.self = Info.block(this, 0, Abi.FUNCTION, "w29h-cancel-handler", 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      delivered.incrementAndGet();
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Drives one masked-cancel round from inside a dispatched parent: arm the
   * child (parked in {@code take}), yield, then {@code throwTo} synchronously
   * on the owner carrier.
   */
  private static final class CancelParent extends Code {
    final Scheduler sched;
    final int rounds;
    final Info self;
    final AtomicInteger throwResults = new AtomicInteger();
    final AtomicInteger handlersRan = new AtomicInteger();
    final java.util.ArrayList<Fiber> children = new java.util.ArrayList<>();
    int round;
    boolean armed;
    Fiber child;

    CancelParent(Scheduler sched, int rounds) {
      this.sched = sched;
      this.rounds = rounds;
      this.self = Info.block(this, 0, Abi.FUNCTION, "w29h-cancel-parent", 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      if (round == rounds) {
        return Abi.DONE;
      }
      if (!armed) {
        MVar gate = new MVar();
        CancelChild childCode = new CancelChild(gate);
        CancelHandler handler = new CancelHandler(handlersRan);
        child = sched.newFiber(0);
        children.add(child);
        child.mask = Abi.UNMASKED;
        if (!CatchFrame.push(child, handler.self, Abi.UNMASKED)) {
          throw new IllegalStateException("catch push: " + child.faultMessage());
        }
        child.next = childCode.self;
        armed = true;
        f.next = self;
        return Abi.YIELD;
      }
      String res =
          sched.throwTo(f, child, new HsException(HsException.USER, "w29h-cancel-" + round));
      if ("delivered".equals(res)) {
        throwResults.incrementAndGet();
      }
      armed = false;
      round++;
      f.next = self;
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Reads the package-private per-capability dispatch marker via reflection. */
  private static Object dispatchingFiberOf(Capability c) throws Exception {
    Field fld = Capability.class.getDeclaredField("dispatchingFiber");
    fld.setAccessible(true);
    return fld.get(c);
  }

  private static void testMVarPingPongAndCancel() throws Exception {
    // 4 fibers, 2000 rounds over 2 MVar pairs on 2 capabilities.
    int rounds = 2000;
    Scheduler s = new Scheduler(2);
    try {
      MVar m1 = new MVar();
      MVar m2 = new MVar();
      MVar m3 = new MVar();
      MVar m4 = new MVar();
      Fiber seed = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      seed.r[1] = Integer.valueOf(0);
      int seedSt1 = m1.put(seed);
      check("seed m1", seedSt1 == Abi.CONTINUE, "st=" + seedSt1);
      seed.r[1] = Integer.valueOf(0);
      int seedSt3 = m3.put(seed);
      check("seed m3", seedSt3 == Abi.CONTINUE, "st=" + seedSt3);

      PingPong a = new PingPong("w29h-pp-a", m1, m2, rounds, 0);
      PingPong b = new PingPong("w29h-pp-b", m2, m1, rounds, 1);
      PingPong c = new PingPong("w29h-pp-c", m3, m4, rounds, 0);
      PingPong d = new PingPong("w29h-pp-d", m4, m3, rounds, 1);
      Fiber fa = s.newFiber(0);
      fa.next = a.self;
      Fiber fb = s.newFiber(1);
      fb.next = b.self;
      Fiber fc = s.newFiber(0);
      fc.next = c.self;
      Fiber fd = s.newFiber(1);
      fd.next = d.self;
      List<Fiber> fibers = List.of(fa, fb, fc, fd);
      List<PingPong> sides = List.of(a, b, c, d);

      s.runUntilIdle();

      for (int i = 0; i < sides.size(); i++) {
        PingPong p = sides.get(i);
        check("ping-pong exact rounds", p.round == rounds, "side=" + i + " round=" + p.round);
        check("ping-pong no mismatch", !p.failed, "side=" + i);
        check(
            "ping-pong fiber done",
            fibers.get(i).state == FiberState.DONE,
            "side=" + i + " state=" + fibers.get(i).state);
      }
      // Final tokens: each pair's first MVar holds `rounds` (B/D's last put).
      Fiber drain = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      int t1 = m1.take(drain) == Abi.CONTINUE ? ((Integer) drain.r[0]).intValue() : -1;
      check("pair one final token exact", t1 == rounds, "token=" + t1);
      int t3 = m3.take(drain) == Abi.CONTINUE ? ((Integer) drain.r[0]).intValue() : -1;
      check("pair two final token exact", t3 == rounds, "token=" + t3);

      for (Capability cap : s.caps) {
        check(
            "dispatchingFiber cleaned on cap " + cap.id,
            dispatchingFiberOf(cap) == null,
            "marker=" + dispatchingFiberOf(cap));
      }
      check(
          "scheduler exit clean",
          s.exitStatus() != Abi.EXIT_FAULT,
          "exit=" + s.exitStatus());
    } finally {
      s.shutdown();
    }

    // Async cancel: 50 rounds of masked fork + throwTo + takeMVar.
    int cancelRounds = 50;
    Scheduler s2 = new Scheduler(1);
    CancelParent parentCode;
    try {
      parentCode = new CancelParent(s2, cancelRounds);
      Fiber parent = s2.newFiber(0);
      parent.mask = Abi.MASKED_UNINTERRUPTIBLE;
      parent.next = parentCode.self;
      s2.runUntilIdle();
      check("cancel parent done", parent.state == FiberState.DONE, "state=" + parent.state);
      check(
          "all 50 throwTo delivered synchronously",
          parentCode.throwResults.get() == cancelRounds,
          "delivered=" + parentCode.throwResults.get());
      check(
          "every cancel handler ran exactly once",
          parentCode.handlersRan.get() == cancelRounds,
          "runs=" + parentCode.handlersRan.get());
      boolean allChildrenDone = true;
      for (Fiber kid : parentCode.children) {
        allChildrenDone &= kid.state == FiberState.DONE;
      }
      check(
          "all cancel children settled DONE (no lost wakeup)",
          allChildrenDone && parentCode.children.size() == cancelRounds,
          "kids=" + parentCode.children.size());
      for (Capability cap : s2.caps) {
        check(
            "cancel dispatchingFiber cleaned on cap " + cap.id,
            dispatchingFiberOf(cap) == null,
            "marker=" + dispatchingFiberOf(cap));
      }
      check(
          "cancel scheduler exit clean",
          s2.exitStatus() != Abi.EXIT_FAULT,
          "exit=" + s2.exitStatus());
    } finally {
      s2.shutdown();
    }
  }
}
