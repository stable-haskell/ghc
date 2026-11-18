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
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.AsyncHarness;
import ghcjvm.rts.CatchFrame;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.KeepAlive;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.MaskFrame;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 30G compiler + RTS verification for inline {@code Abi.RETURN}
 * continuation fast paths on {@code catch#}, {@code maskAsyncExceptions#},
 * {@code maskUninterruptible#}, {@code unmaskAsyncExceptions#}, and
 * {@code keepAlive#}:
 * <ul>
 *   <li>Verifies emitted bytecode calls {@code CatchFrame.popCompiledInline},
 *       {@code MaskFrame.popInline}, {@code MaskFrame.canContinueSkippedInline},
 *       and {@code KeepAlive.apply}, passes {@link Loader#check}, and keeps
 *       {@code KeepAlive.class.getDeclaredFields().length == 2}.</li>
 *   <li>Verifies saved word/ref outer locals across both tiny single-alt
 *       inline continuations and multi-step {@code b<returnLabel>} continuations
 *       (including {@code bracket_}-style mask + catch + unmask + cleanup).</li>
 *   <li>Verifies synchronous {@code raiseIO#} unwind, nested mask-state
 *       transitions (pushed and identity-skipped), {@code keepAlive#} inline
 *       pop, bounded Java stack on deep non-tail recursive {@code catch#}
 *       ({@code INV-STACK-004/005}), and immediate async {@code throwTo}
 *       delivery at a {@code Tail} unmask boundary inside a {@code directCall}
 *       ({@code INV-RTS-002}).</li>
 * </ul>
 */
public final class Wave30GInlineCatchMaskKeepAliveCheck {
  private static final String UNIT = "main";
  private static final String MOD = "W30GInlineExc";
  private static int checks;

  private static void check(String label, boolean cond, String detail) {
    checks++;
    if (!cond) {
      throw new AssertionError(
          "Wave30GInlineCatchMaskKeepAliveCheck failed: " + label + " (" + detail + ")");
    }
  }

  private static Ident gid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", MOD);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "binding", UNIT, MOD, "v", name, null, -1);
  }

  private static Ident lid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  private static Ident conId(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", MOD);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "constructor", UNIT, MOD, "d", name, null, -1);
  }

  private static Ident tyconId(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", MOD);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "tycon", UNIT, MOD, "t", name, null, -1);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit intLit(long v) {
    return new Lit("number", "int", Long.toString(v), null, null, null, null, null);
  }

  private static Bind topFun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(
        new Binder(id, List.of(Rep.LIFTED), true),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  public static void main(String[] args) throws Exception {
    check(
        "KeepAlive declared field count stays 2",
        KeepAlive.class.getDeclaredFields().length == 2,
        "len=" + KeepAlive.class.getDeclaredFields().length);

    verifyUnitInlineHelpers();

    Doc doc = buildDoc();
    Path tmpDir = Files.createTempDirectory("w30g-inline-exc");
    try {
      Path jsonPath = tmpDir.resolve(MOD + ".jstg.json");
      Files.writeString(jsonPath, Writer.write(doc));
      Map<String, byte[]> files = Main.compile(List.of(jsonPath));

      byte[] bytes = files.get("hs/main/" + MOD + ".class");
      check("compiled class emitted", bytes != null, String.valueOf(files.keySet()));

      ClassModel cm = ClassFile.of().parse(bytes);
      String internal = cm.thisClass().asInternalName();
      Loader.check(internal, internal, bytes);
      check("Loader.check accepted compiled class", true, internal);

      int popCatchInlineCalls = 0;
      int finishMaskInlineCalls = 0;
      int keepAliveApplyCalls = 0;
      for (MethodModel m : cm.methods()) {
        if (m.code().isEmpty()) {
          continue;
        }
        for (CodeElement el : m.code().get().elementList()) {
          if (el instanceof InvokeInstruction inv) {
            String owner = inv.method().owner().asInternalName();
            String name = inv.method().name().stringValue();
            if ("ghcjvm/rts/CatchFrame".equals(owner) && "popCompiledInline".equals(name)) {
              popCatchInlineCalls++;
            } else if ("ghcjvm/rts/MaskFrame".equals(owner) && "finishInline".equals(name)) {
              finishMaskInlineCalls++;
            } else if ("ghcjvm/rts/KeepAlive".equals(owner) && "apply".equals(name)) {
              keepAliveApplyCalls++;
            }
          }
        }
      }
      check(
          "CatchFrame.popCompiledInline emitted",
          popCatchInlineCalls >= 4,
          "count=" + popCatchInlineCalls);
      check(
          "MaskFrame.finishInline emitted",
          finishMaskInlineCalls >= 5,
          "count=" + finishMaskInlineCalls);
      check(
          "KeepAlive.apply emitted",
          keepAliveApplyCalls >= 3,
          "count=" + keepAliveApplyCalls);

      Linker linker = new Linker(files);

      long savedRes = runIoInt(linker, "runBracketSavedLocals", 1000L);
      check("bracket saved word+ref locals returns 1242", savedRes == 1242L, "got=" + savedRes);

      long syncRaiseRes = runIoInt(linker, "runSyncRaiseRecover", 50L);
      check("sync raiseIO# recovery returns 127", syncRaiseRes == 127L, "got=" + syncRaiseRes);

      long expectedMaskEncoding =
          Abi.MASKED_INTERRUPTIBLE * 1000L
              + Abi.MASKED_INTERRUPTIBLE * 100L
              + Abi.MASKED_UNINTERRUPTIBLE * 10L
              + Abi.UNMASKED;
      long maskTransRes = runIoInt(linker, "runMaskTransitions", 0L);
      check(
          "mask transitions encode MI -> MI-skipped -> MU -> UNMASKED",
          maskTransRes == expectedMaskEncoding,
          "got=" + maskTransRes + " expected=" + expectedMaskEncoding);

      long keepAliveRes = runIoInt(linker, "runKeepAliveChain", 300L);
      check("keepAlive# tail + non-tail chain returns 355", keepAliveRes == 355L, "got=" + keepAliveRes);

      long deepRes = runIoInt(linker, "runDeepRecursiveCatch", 200L);
      check(
          "deep non-tail recursive catch# (depth 200 > 6x MAX_DIRECT_DEPTH) returns 20100",
          deepRes == 20100L,
          "got=" + deepRes);

      long overSatRes = runIoInt(linker, "runOversaturatedIoChain", 400L);
      check(
          "over-saturated IO action pushing ApplyFrame.voidFrame() inside catch#/mask*#/keepAlive# returns 434",
          overSatRes == 434L,
          "got=" + overSatRes);

      verifyAsyncUnmaskBoundary(linker);
    } finally {
      try (var walk = Files.walk(tmpDir)) {
        walk.sorted(Comparator.reverseOrder()).forEach(p -> p.toFile().delete());
      }
    }

    System.out.println("Wave30GInlineCatchMaskKeepAliveCheck OK (" + checks + " checks)");
  }

  /**
   * Direct unit verification of the RTS inline-pop helpers, including both the
   * inner-frame depth/topInfo guard (leaving frames intact when {@code io}
   * pushed an inner {@code ApplyFrame} above them) and the {@code f.fuel = 0L}
   * caller-bounce guard when {@code pollFlags != 0} or {@code hasPendingAsync()}
   * is armed.
   */
  private static void verifyUnitInlineHelpers() {
    Fiber f = new Fiber(1024, 1 << 14, true);
    f.asyncHarness = new AsyncHarness();
    Info dummyInfo = Stop.frame(0, 1);
    Info innerFrame = Stop.frame(1, 0);

    // 1. MaskFrame.finishInline leaves stack untouched if an inner frame sits above FRAME,
    //    then pops cleanly and zeroes fuel when pendingAsync is armed.
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    f.fuel = 500L;
    MaskFrame.push(f, Abi.UNMASKED);
    int maskDepth = f.stackDepthRefs();
    f.pushInfo(innerFrame);
    boolean maskInner = MaskFrame.finishInline(f, maskDepth, null);
    check("MaskFrame.finishInline leaves stack untouched under inner frame", !maskInner, "");
    check(
        "MaskFrame.finishInline kept mask + inner frame intact",
        f.mask == Abi.MASKED_INTERRUPTIBLE && f.stackDepthRefs() == maskDepth + 1,
        "mask=" + f.mask + " depth=" + f.stackDepthRefs());
    f.popR(); // pop innerFrame
    f.asyncHarness.throwTo(f, new HsException(HsException.USER, "async-1"), "w30g-unit");
    boolean maskCont = MaskFrame.finishInline(f, maskDepth, null);
    check("MaskFrame.finishInline declines when pendingAsync armed", !maskCont, "cont=" + maskCont);
    check("MaskFrame.finishInline restores f.mask to UNMASKED", f.mask == Abi.UNMASKED, "mask=" + f.mask);
    check("MaskFrame.finishInline zeroes fuel to force caller bounce", f.fuel == 0L, "fuel=" + f.fuel);

    // 2. MaskFrame.finishInline skipped-identity branch checks expectedSkipTop and zeroes fuel.
    Fiber f2 = new Fiber(1024, 1 << 14, true);
    f2.fuel = 500L;
    f2.pushInfo(dummyInfo);
    int skipDepth = f2.stackDepthRefs();
    f2.pushInfo(innerFrame);
    check(
        "MaskFrame.finishInline skipped-identity declines when inner frame sits above return frame",
        !MaskFrame.finishInline(f2, -skipDepth, dummyInfo),
        "");
    f2.popR();
    f2.pollFlags = 1;
    boolean skipCont = MaskFrame.finishInline(f2, -skipDepth, dummyInfo);
    check("MaskFrame.finishInline skipped declines on pollFlags != 0", !skipCont, "cont=" + skipCont);
    check("MaskFrame.finishInline skipped zeroes fuel on pollFlags != 0", f2.fuel == 0L, "fuel=" + f2.fuel);
    f2.popR();

    // 3. CatchFrame.popCompiledInline leaves stack untouched under inner frame, then pops all
    //    4 refs + 1 word and zeroes fuel when pollFlags != 0.
    Fiber f3 = new Fiber(1024, 1 << 14, true);
    f3.fuel = 500L;
    boolean pushed = CatchFrame.pushCompiledWithPop(f3, dummyInfo, "handler", Abi.UNMASKED, dummyInfo);
    check("pushCompiledWithPop succeeded", pushed, "");
    int catchDepth = f3.stackDepthRefs();
    f3.pushInfo(innerFrame);
    check(
        "CatchFrame.popCompiledInline leaves stack untouched under inner frame",
        !CatchFrame.popCompiledInline(f3, dummyInfo, catchDepth),
        "");
    check("inner frame + catch frames still intact", f3.stackDepthRefs() == catchDepth + 1, "");
    f3.popR();
    f3.pollFlags = 1;
    boolean catchCont = CatchFrame.popCompiledInline(f3, dummyInfo, catchDepth);
    check("CatchFrame.popCompiledInline declines on pollFlags != 0", !catchCont, "cont=" + catchCont);
    check("CatchFrame.popCompiledInline zeroes fuel on pollFlags != 0", f3.fuel == 0L, "fuel=" + f3.fuel);
    check(
        "CatchFrame.popCompiledInline popped 4 refs + 1 word cleanly",
        f3.stackDepthRefs() == 0 && f3.stackDepthWords() == 0,
        "refs=" + f3.stackDepthRefs() + " words=" + f3.stackDepthWords());
  }

  /**
   * End-to-end INV-RTS-002 check: an async {@code throwTo} queued while
   * {@code MASKED_INTERRUPTIBLE} MUST be delivered immediately when a
   * {@code directCall} callee executes a {@code Tail}
   * {@code unmaskAsyncExceptions#} and returns {@code Abi.RETURN} to its
   * caller, before the caller can observe the post-unmask normal path.
   */
  private static void verifyAsyncUnmaskBoundary(Linker linker) throws Exception {
    Info entry = linker.link(MOD, "runAsyncUnmaskProbe", 2, List.of("int"), List.of("int"));
    Fiber f = new Fiber(10_000, 1 << 16, true);
    f.asyncHarness = new AsyncHarness();
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    // Queue a boxed user exception (Con.W1 carrying 999#) while masked!
    // The compiled handler unpacks Box (1-word tag-1 Con.W1) and returns 999#.
    Info boxInfo = Info.constructor("Box", 1, new byte[] {Abi.REP_INT});
    Con.W1 asyncPayload = new Con.W1(boxInfo, 999L);
    f.asyncHarness.throwTo(
        f, new HsException(HsException.USER, asyncPayload), "w30g-unmask-boundary");

    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = 0L;
    f.next = entry;
    int st = Dispatcher.run(f);
    check(
        "runAsyncUnmaskProbe completed cleanly",
        st == Abi.DONE && f.faultMessage() == null,
        "status=" + st + " fault=" + f.faultMessage());
    check(
        "async throwTo delivered at Tail unmask boundary (caught 999, never fell through to 111)",
        f.w[0] == 999L,
        "got=" + f.w[0]);
    check(
        "runAsyncUnmaskProbe stack + directDepth clean",
        f.stackDepthRefs() == 0 && f.stackDepthWords() == 0 && f.directDepth == 0,
        "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords() + " dd=" + f.directDepth);
  }

  private static long runIoInt(Linker linker, String name, long arg) throws Exception {
    Info entry = linker.link(MOD, name, 2, List.of("int"), List.of("int"));
    Fiber f = new Fiber(50_000, 1 << 18, true);
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = arg;
    f.next = entry;
    int st = Dispatcher.run(f);
    check(
        name + " completed cleanly",
        st == Abi.DONE && f.faultMessage() == null,
        "status=" + st + " fault=" + f.faultMessage());
    check(name + " mask restored to UNMASKED", f.mask == Abi.UNMASKED, "mask=" + f.mask);
    check(
        name + " stack + directDepth completely empty on exit",
        f.stackDepthRefs() == 0 && f.stackDepthWords() == 0 && f.directDepth == 0,
        "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords() + " dd=" + f.directDepth);
    return f.w[0];
  }

  private static Ident realWorldId() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "GHC.Internal.Prim");
    m.put("name", "realWorld#");
    m.put("ns", "v");
    m.put("unit", "ghc-internal");
    return new Ident(
        Json.render(m), "binding", "ghc-internal", "GHC.Internal.Prim", "v", "realWorld#", null, -1);
  }

  private static CaseE addInt(Expr lhsOrVar, Ident a, Ident b, int ordBase, Expr bodyWithSum, Binder sumB) {
    return new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)), List.of(Rep.INT), null),
        sumB,
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), bodyWithSum)));
  }

  private static Doc buildDoc() {
    Ident boxTy = tyconId("Box");
    Ident boxCon = conId("Box");
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(boxCon.key(), new Constructor(boxCon, boxTy, 1, 1, List.of(Rep.INT), null));
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(boxTy.key(), new TyConEntry(boxTy, List.of(boxCon), List.of(1)));

    List<Rep> intRes = List.of(Rep.INT);
    List<Rep> liftedRes = List.of(Rep.LIFTED);

    // 1. pure34 = \s -> Box 34#
    Ident pure34Id = gid("pure34");
    Binder s1 = new Binder(lid("s1", 1), List.of(), false);
    Bind pure34Bind =
        topFun(
            pure34Id,
            List.of(s1),
            liftedRes,
            new ConE(boxCon, List.of(new LitArg(intLit(34))), List.of()));

    // 2. unmaskedThing = \s -> unmaskAsyncExceptions# pure34 s  (Tail unmask!)
    Ident unmaskedThingId = gid("unmaskedThing");
    Binder s2 = new Binder(lid("s2", 2), List.of(), false);
    Bind unmaskedThingBind =
        topFun(
            unmaskedThingId,
            List.of(s2),
            liftedRes,
            new OpE(
                primop("unmaskAsyncExceptions#"),
                List.of(new VarArg(pure34Id), new VarArg(s2.id())),
                liftedRes,
                null));

    // 3. afterStep = \s -> Box 8#
    Ident afterStepId = gid("afterStep");
    Binder s3 = new Binder(lid("s3", 3), List.of(), false);
    Bind afterStepBind =
        topFun(
            afterStepId,
            List.of(s3),
            liftedRes,
            new ConE(boxCon, List.of(new LitArg(intLit(8))), List.of()));

    // 4. unpackHandler = \e s -> case e of Box v -> Box v  (catches sync or async Box payload)
    Ident unpackHId = gid("unpackHandler");
    Binder he = new Binder(lid("he", 4), liftedRes, false);
    Binder hs = new Binder(lid("hs", 5), List.of(), false);
    Binder hv = new Binder(lid("hv", 6), intRes, false);
    Bind unpackHBind =
        topFun(
            unpackHId,
            List.of(he, hs),
            liftedRes,
            new CaseE(
                new App(he.id(), List.of()),
                new Binder(lid("scrH", 7), liftedRes, false),
                new AltType("alg", 0, boxTy, null),
                List.of(
                    new Alt(
                        "data",
                        boxCon,
                        null,
                        List.of(hv),
                        new ConE(boxCon, List.of(new VarArg(hv.id())), List.of())))));

    // 5. bracketBody = \wIn s ->
    //      let rSaved = Box 200# in
    //      case catch# unmaskedThing unpackHandler s of
    //        Box v1 -> case afterStep s of
    //          Box v2 -> case rSaved of
    //            Box vr -> Box (wIn +# v1 +# v2 +# vr)
    Ident bracketBodyId = gid("bracketBody");
    Binder bw = new Binder(lid("bw", 10), intRes, false);
    Binder bs = new Binder(lid("bs", 11), List.of(), false);
    Binder rSaved = new Binder(lid("rSaved", 12), liftedRes, false);
    Binder v1 = new Binder(lid("v1", 13), intRes, false);
    Binder v2 = new Binder(lid("v2", 14), intRes, false);
    Binder vr = new Binder(lid("vr", 15), intRes, false);
    Binder sum1 = new Binder(lid("sum1", 16), intRes, false);
    Binder sum2 = new Binder(lid("sum2", 17), intRes, false);
    Binder sum3 = new Binder(lid("sum3", 18), intRes, false);
    Expr addChain =
        addInt(
            null,
            bw.id(),
            v1.id(),
            19,
            addInt(
                null,
                sum1.id(),
                v2.id(),
                20,
                addInt(
                    null,
                    sum2.id(),
                    vr.id(),
                    21,
                    new ConE(boxCon, List.of(new VarArg(sum3.id())), List.of()),
                    sum3),
                sum2),
            sum1);
    Expr unpackSaved =
        new CaseE(
            new App(rSaved.id(), List.of()),
            new Binder(lid("scrSaved", 22), liftedRes, false),
            new AltType("alg", 0, boxTy, null),
            List.of(new Alt("data", boxCon, null, List.of(vr), addChain)));
    Ident rwTok = realWorldId();
    Expr afterCall =
        new CaseE(
            new App(afterStepId, List.of(new VarArg(rwTok))),
            new Binder(lid("scrAfter", 23), liftedRes, false),
            new AltType("alg", 0, boxTy, null),
            List.of(new Alt("data", boxCon, null, List.of(v2), unpackSaved)));
    Expr catchMultiStep =
        new LetE(
            false,
            false,
            List.of(
                new Bind(
                    rSaved,
                    new Jstg.ConRhs("dont-care", boxCon, List.of(new LitArg(intLit(200))), List.of()))),
            new CaseE(
                new OpE(
                    primop("catch#"),
                    List.of(new VarArg(unmaskedThingId), new VarArg(unpackHId), new VarArg(bs.id())),
                    liftedRes,
                    null),
                new Binder(lid("scrCatch1", 24), liftedRes, false),
                new AltType("alg", 0, boxTy, null),
                List.of(new Alt("data", boxCon, null, List.of(v1), afterCall))));
    Bind bracketBodyBind = topFun(bracketBodyId, List.of(bw, bs), liftedRes, catchMultiStep);

    // 6. runBracketSavedLocals = \wArg s ->
    //      let act = \sInner -> bracketBody wArg sInner in
    //      case maskAsyncExceptions# act s of Box out -> out   (tiny <=8-node immediateReturnEligible!)
    Ident runBracketId = gid("runBracketSavedLocals");
    Binder rw = new Binder(lid("rw", 30), intRes, false);
    Binder rs = new Binder(lid("rs", 31), List.of(), false);
    Binder actCl = new Binder(lid("actCl", 32), liftedRes, false);
    Binder sInner = new Binder(lid("sInner", 33), List.of(), false);
    Binder outV = new Binder(lid("outV", 34), intRes, false);
    Expr runBracketExpr =
        new LetE(
            false,
            false,
            List.of(
                new Bind(
                    actCl,
                    new Closure(
                        "reentrant",
                        "none",
                        List.of(rw.id()),
                        List.of(sInner),
                        new App(bracketBodyId, List.of(new VarArg(rw.id()), new VarArg(sInner.id()))),
                        liftedRes,
                        false))),
            new CaseE(
                new OpE(
                    primop("maskAsyncExceptions#"),
                    List.of(new VarArg(actCl.id()), new VarArg(rs.id())),
                    liftedRes,
                    null),
                new Binder(lid("scrMaskOut", 35), liftedRes, false),
                new AltType("alg", 0, boxTy, null),
                List.of(
                    new Alt(
                        "data",
                        boxCon,
                        null,
                        List.of(outV),
                        new App(outV.id(), List.of())))));
    Bind runBracketBind = topFun(runBracketId, List.of(rw, rs), intRes, runBracketExpr);

    // 7. raise77 = \s -> let exc = Box 77# in raiseIO# exc s
    Ident raise77Id = gid("raise77");
    Binder sr77 = new Binder(lid("sr77", 40), List.of(), false);
    Binder exc77 = new Binder(lid("exc77", 41), liftedRes, false);
    Bind raise77Bind =
        topFun(
            raise77Id,
            List.of(sr77),
            liftedRes,
            new LetE(
                false,
                false,
                List.of(
                    new Bind(
                        exc77,
                        new Jstg.ConRhs(
                            "dont-care", boxCon, List.of(new LitArg(intLit(77))), List.of()))),
                new OpE(
                    primop("raiseIO#"),
                    List.of(new VarArg(exc77.id()), new VarArg(sr77.id())),
                    liftedRes,
                    null)));

    // 8. runSyncRaiseRecover = \base s ->
    //      case catch# raise77 unpackHandler s of Box caught -> base +# caught
    Ident runSyncRaiseId = gid("runSyncRaiseRecover");
    Binder sBase = new Binder(lid("sBase", 42), intRes, false);
    Binder sRec = new Binder(lid("sRec", 43), List.of(), false);
    Binder caughtV = new Binder(lid("caughtV", 44), intRes, false);
    Binder recSum = new Binder(lid("recSum", 45), intRes, false);
    Bind runSyncRaiseBind =
        topFun(
            runSyncRaiseId,
            List.of(sBase, sRec),
            intRes,
            new CaseE(
                new OpE(
                    primop("catch#"),
                    List.of(new VarArg(raise77Id), new VarArg(unpackHId), new VarArg(sRec.id())),
                    liftedRes,
                    null),
                new Binder(lid("scrRec", 46), liftedRes, false),
                new AltType("alg", 0, boxTy, null),
                List.of(
                    new Alt(
                        "data",
                        boxCon,
                        null,
                        List.of(caughtV),
                        addInt(
                            null,
                            sBase.id(),
                            caughtV.id(),
                            47,
                            new App(recSum.id(), List.of()),
                            recSum)))));

    // 9. readMaskBox = \s -> case getMaskingState# s of m -> Box m
    Ident readMaskBoxId = gid("readMaskBox");
    Binder sm0 = new Binder(lid("sm0", 50), List.of(), false);
    Binder mv0 = new Binder(lid("mv0", 51), intRes, false);
    Bind readMaskBoxBind =
        topFun(
            readMaskBoxId,
            List.of(sm0),
            liftedRes,
            new CaseE(
                new OpE(primop("getMaskingState#"), List.of(new VarArg(sm0.id())), intRes, null),
                new Binder(lid("utMask", 52), intRes, false),
                new AltType("multi", 1, null, null),
                List.of(
                    new Alt(
                        "default",
                        null,
                        null,
                        List.of(mv0),
                        new ConE(boxCon, List.of(new VarArg(mv0.id())), List.of())))));

    // 10. innerMaskSeq = \s ->
    //       case getMaskingState# s of m1 ->                      (1: MI)
    //         case maskAsyncExceptions# readMaskBox s of Box m2 -> (1: skipped identity non-tail!)
    //           case maskUninterruptible# readMaskBox s of Box m3 -> (2: pushed MU non-tail!)
    //             case unmaskAsyncExceptions# readMaskBox s of Box m4 -> (0: pushed UNMASKED non-tail!)
    //               Box (m1 * 1000 + m2 * 100 + m3 * 10 + m4)
    Ident innerMaskSeqId = gid("innerMaskSeq");
    Binder sms = new Binder(lid("sms", 53), List.of(), false);
    Binder m1 = new Binder(lid("m1", 54), intRes, false);
    Binder m2 = new Binder(lid("m2", 55), intRes, false);
    Binder m3 = new Binder(lid("m3", 56), intRes, false);
    Binder m4 = new Binder(lid("m4", 57), intRes, false);
    Binder d1 = new Binder(lid("d1", 58), intRes, false);
    Binder d2 = new Binder(lid("d2", 59), intRes, false);
    Binder d3 = new Binder(lid("d3", 60), intRes, false);
    Binder acc1 = new Binder(lid("acc1", 61), intRes, false);
    Binder acc2 = new Binder(lid("acc2", 62), intRes, false);
    Binder acc3 = new Binder(lid("acc3", 63), intRes, false);
    Expr encodeDigits =
        new CaseE(
            new OpE(
                primop("*#"),
                List.of(new VarArg(m1.id()), new LitArg(intLit(1000))),
                intRes,
                null),
            d1,
            new AltType("prim", 0, null, Rep.INT),
            List.of(
                new Alt(
                    "default",
                    null,
                    null,
                    List.of(),
                    new CaseE(
                        new OpE(
                            primop("*#"),
                            List.of(new VarArg(m2.id()), new LitArg(intLit(100))),
                            intRes,
                            null),
                        d2,
                        new AltType("prim", 0, null, Rep.INT),
                        List.of(
                            new Alt(
                                "default",
                                null,
                                null,
                                List.of(),
                                new CaseE(
                                    new OpE(
                                        primop("*#"),
                                        List.of(new VarArg(m3.id()), new LitArg(intLit(10))),
                                        intRes,
                                        null),
                                    d3,
                                    new AltType("prim", 0, null, Rep.INT),
                                    List.of(
                                        new Alt(
                                            "default",
                                            null,
                                            null,
                                            List.of(),
                                            addInt(
                                                null,
                                                d1.id(),
                                                d2.id(),
                                                67,
                                                addInt(
                                                    null,
                                                    acc1.id(),
                                                    d3.id(),
                                                    68,
                                                    addInt(
                                                        null,
                                                        acc2.id(),
                                                        m4.id(),
                                                        69,
                                                        new ConE(
                                                            boxCon,
                                                            List.of(new VarArg(acc3.id())),
                                                            List.of()),
                                                        acc3),
                                                    acc2),
                                                acc1))))))))));
    Expr maskSeqBody =
        new CaseE(
            new OpE(primop("getMaskingState#"), List.of(new VarArg(sms.id())), intRes, null),
            new Binder(lid("utMs1", 70), intRes, false),
            new AltType("multi", 1, null, null),
            List.of(
                new Alt(
                    "default",
                    null,
                    null,
                    List.of(m1),
                    new CaseE(
                        new OpE(
                            primop("maskAsyncExceptions#"),
                            List.of(new VarArg(readMaskBoxId), new VarArg(rwTok)),
                            liftedRes,
                            null),
                        new Binder(lid("scrMs2", 71), liftedRes, false),
                        new AltType("alg", 0, boxTy, null),
                        List.of(
                            new Alt(
                                "data",
                                boxCon,
                                null,
                                List.of(m2),
                                new CaseE(
                                    new OpE(
                                        primop("maskUninterruptible#"),
                                        List.of(new VarArg(readMaskBoxId), new VarArg(rwTok)),
                                        liftedRes,
                                        null),
                                    new Binder(lid("scrMs3", 72), liftedRes, false),
                                    new AltType("alg", 0, boxTy, null),
                                    List.of(
                                        new Alt(
                                            "data",
                                            boxCon,
                                            null,
                                            List.of(m3),
                                            new CaseE(
                                                new OpE(
                                                    primop("unmaskAsyncExceptions#"),
                                                    List.of(
                                                        new VarArg(readMaskBoxId),
                                                        new VarArg(rwTok)),
                                                    liftedRes,
                                                    null),
                                                new Binder(lid("scrMs4", 73), liftedRes, false),
                                                new AltType("alg", 0, boxTy, null),
                                                List.of(
                                                    new Alt(
                                                        "data",
                                                        boxCon,
                                                        null,
                                                        List.of(m4),
                                                        encodeDigits))))))))))));
    Bind innerMaskSeqBind = topFun(innerMaskSeqId, List.of(sms), liftedRes, maskSeqBody);

    // 11. runMaskTransitions = \dummy s -> case maskAsyncExceptions# innerMaskSeq s of Box r -> r
    Ident runMaskTransId = gid("runMaskTransitions");
    Binder dmt = new Binder(lid("dmt", 74), intRes, false);
    Binder smt = new Binder(lid("smt", 75), List.of(), false);
    Binder rmt = new Binder(lid("rmt", 76), intRes, false);
    Bind runMaskTransBind =
        topFun(
            runMaskTransId,
            List.of(dmt, smt),
            intRes,
            new CaseE(
                new OpE(
                    primop("maskAsyncExceptions#"),
                    List.of(new VarArg(innerMaskSeqId), new VarArg(smt.id())),
                    liftedRes,
                    null),
                new Binder(lid("scrMt", 77), liftedRes, false),
                new AltType("alg", 0, boxTy, null),
                List.of(
                    new Alt(
                        "data",
                        boxCon,
                        null,
                        List.of(rmt),
                        new App(rmt.id(), List.of())))));

    // 12. keepTailBox = \kept s -> keepAlive# kept s pure34
    Ident keepTailId = gid("keepTailBox");
    Binder ktKept = new Binder(lid("ktKept", 80), liftedRes, false);
    Binder ktS = new Binder(lid("ktS", 81), List.of(), false);
    Bind keepTailBind =
        topFun(
            keepTailId,
            List.of(ktKept, ktS),
            liftedRes,
            new OpE(
                primop("keepAlive#"),
                List.of(new VarArg(ktKept.id()), new VarArg(ktS.id()), new VarArg(pure34Id)),
                liftedRes,
                null));

    // 13. runKeepAliveChain = \base s ->
    //       let kept = Box 21# in
    //       case keepAlive# kept s (\s2 -> keepTailBox kept s2) of
    //         Box v -> case kept of Box kv -> base +# v +# kv   (300 + 34 + 21 = 355)
    Ident runKeepId = gid("runKeepAliveChain");
    Binder kb = new Binder(lid("kb", 82), intRes, false);
    Binder ks = new Binder(lid("ks", 83), List.of(), false);
    Binder keptObj = new Binder(lid("keptObj", 84), liftedRes, false);
    Binder kAct = new Binder(lid("kAct", 85), liftedRes, false);
    Binder ks2 = new Binder(lid("ks2", 86), List.of(), false);
    Binder kv1 = new Binder(lid("kv1", 87), intRes, false);
    Binder kv2 = new Binder(lid("kv2", 88), intRes, false);
    Binder kSum1 = new Binder(lid("kSum1", 89), intRes, false);
    Binder kSum2 = new Binder(lid("kSum2", 90), intRes, false);
    Expr keepExpr =
        new LetE(
            false,
            false,
            List.of(
                new Bind(
                    keptObj,
                    new Jstg.ConRhs("dont-care", boxCon, List.of(new LitArg(intLit(21))), List.of()))),
            new LetE(
                false,
                false,
                List.of(
                    new Bind(
                        kAct,
                        new Closure(
                            "reentrant",
                            "none",
                            List.of(keptObj.id()),
                            List.of(ks2),
                            new App(
                                keepTailId, List.of(new VarArg(keptObj.id()), new VarArg(ks2.id()))),
                            liftedRes,
                            false))),
                new CaseE(
                    new OpE(
                        primop("keepAlive#"),
                        List.of(new VarArg(keptObj.id()), new VarArg(ks.id()), new VarArg(kAct.id())),
                        liftedRes,
                        null),
                    new Binder(lid("scrKeep", 91), liftedRes, false),
                    new AltType("alg", 0, boxTy, null),
                    List.of(
                        new Alt(
                            "data",
                            boxCon,
                            null,
                            List.of(kv1),
                            new CaseE(
                                new App(keptObj.id(), List.of()),
                                new Binder(lid("scrKept", 92), liftedRes, false),
                                new AltType("alg", 0, boxTy, null),
                                List.of(
                                    new Alt(
                                        "data",
                                        boxCon,
                                        null,
                                        List.of(kv2),
                                        addInt(
                                            null,
                                            kb.id(),
                                            kv1.id(),
                                            93,
                                            addInt(
                                                null,
                                                kSum1.id(),
                                                kv2.id(),
                                                94,
                                                new App(kSum2.id(), List.of()),
                                                kSum2),
                                            kSum1)))))))));
    Bind runKeepBind = topFun(runKeepId, List.of(kb, ks), intRes, keepExpr);

    // 14. deepCatchBox = \n s ->
    //       case <=# n 0# of
    //         1# -> Box 0#
    //         _  -> case -# n 1# of n1 ->
    //                 let sub = \sSub -> deepCatchBox n1 sSub in
    //                 case catch# sub unpackHandler s of Box subSum -> Box (n +# subSum)
    Ident deepCatchBoxId = gid("deepCatchBox");
    Binder dn = new Binder(lid("dn", 100), intRes, false);
    Binder ds = new Binder(lid("ds", 101), List.of(), false);
    Binder dn1 = new Binder(lid("dn1", 102), intRes, false);
    Binder dSub = new Binder(lid("dSub", 103), liftedRes, false);
    Binder dsSub = new Binder(lid("dsSub", 104), List.of(), false);
    Binder dSubSum = new Binder(lid("dSubSum", 105), intRes, false);
    Binder dTot = new Binder(lid("dTot", 106), intRes, false);
    Expr deepStep =
        new CaseE(
            new OpE(
                primop("-#"),
                List.of(new VarArg(dn.id()), new LitArg(intLit(1))),
                intRes,
                null),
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
                                dSub,
                                new Closure(
                                    "reentrant",
                                    "none",
                                    List.of(dn1.id()),
                                    List.of(dsSub),
                                    new App(
                                        deepCatchBoxId,
                                        List.of(new VarArg(dn1.id()), new VarArg(dsSub.id()))),
                                    liftedRes,
                                    false))),
                        new CaseE(
                            new OpE(
                                primop("catch#"),
                                List.of(
                                    new VarArg(dSub.id()),
                                    new VarArg(unpackHId),
                                    new VarArg(rwTok)),
                                liftedRes,
                                null),
                            new Binder(lid("scrDeep", 108), liftedRes, false),
                            new AltType("alg", 0, boxTy, null),
                            List.of(
                                new Alt(
                                    "data",
                                    boxCon,
                                    null,
                                    List.of(dSubSum),
                                    addInt(
                                        null,
                                        dn.id(),
                                        dSubSum.id(),
                                        109,
                                        new ConE(boxCon, List.of(new VarArg(dTot.id())), List.of()),
                                        dTot))))))));
    Expr deepBody =
        new CaseE(
            new OpE(
                primop("<=#"),
                List.of(new VarArg(dn.id()), new LitArg(intLit(0))),
                intRes,
                null),
            new Binder(lid("utLe", 110), intRes, false),
            new AltType("prim", 0, null, Rep.INT),
            List.of(
                new Alt("default", null, null, List.of(), deepStep),
                new Alt(
                    "lit",
                    null,
                    intLit(1),
                    List.of(),
                    new ConE(boxCon, List.of(new LitArg(intLit(0))), List.of()))));
    Bind deepCatchBoxBind = topFun(deepCatchBoxId, List.of(dn, ds), liftedRes, deepBody);

    // 15. runDeepRecursiveCatch = \n s -> case deepCatchBox n s of Box r -> r
    Ident runDeepId = gid("runDeepRecursiveCatch");
    Binder rdn = new Binder(lid("rdn", 111), intRes, false);
    Binder rds = new Binder(lid("rds", 112), List.of(), false);
    Binder rdr = new Binder(lid("rdr", 113), intRes, false);
    Bind runDeepBind =
        topFun(
            runDeepId,
            List.of(rdn, rds),
            intRes,
            new CaseE(
                new App(deepCatchBoxId, List.of(new VarArg(rdn.id()), new VarArg(rds.id()))),
                new Binder(lid("scrRunDeep", 114), liftedRes, false),
                new AltType("alg", 0, boxTy, null),
                List.of(
                    new Alt(
                        "data",
                        boxCon,
                        null,
                        List.of(rdr),
                        new App(rdr.id(), List.of())))));

    // 16. asyncCaller = \s ->
    //       case unmaskedThing s of Box _ -> Box 111#
    //     Calls Tail unmaskAsyncExceptions# (unmaskedThing) via non-tail directCall!
    //     If pendingAsync is armed on entry (while MASKED_INTERRUPTIBLE), unmasking inside
    //     unmaskedThing MUST force a Dispatcher bounce and deliver the async exception BEFORE
    //     returning 111#!
    Ident asyncCallerId = gid("asyncCaller");
    Binder sas = new Binder(lid("sas", 120), List.of(), false);
    Binder ignoredV = new Binder(lid("ignoredV", 121), intRes, false);
    Bind asyncCallerBind =
        topFun(
            asyncCallerId,
            List.of(sas),
            liftedRes,
            new CaseE(
                new App(unmaskedThingId, List.of(new VarArg(sas.id()))),
                new Binder(lid("scrAsyncCall", 122), liftedRes, false),
                new AltType("alg", 0, boxTy, null),
                List.of(
                    new Alt(
                        "data",
                        boxCon,
                        null,
                        List.of(ignoredV),
                        new ConE(boxCon, List.of(new LitArg(intLit(111))), List.of())))));

    // 17. runAsyncUnmaskProbe = \dummy s ->
    //       case catch# asyncCaller unpackHandler s of Box r -> r
    Ident runAsyncProbeId = gid("runAsyncUnmaskProbe");
    Binder adum = new Binder(lid("adum", 123), intRes, false);
    Binder as = new Binder(lid("as", 124), List.of(), false);
    Binder ar = new Binder(lid("ar", 125), intRes, false);
    Bind runAsyncProbeBind =
        topFun(
            runAsyncProbeId,
            List.of(adum, as),
            intRes,
            new CaseE(
                new OpE(
                    primop("catch#"),
                    List.of(new VarArg(asyncCallerId), new VarArg(unpackHId), new VarArg(as.id())),
                    liftedRes,
                    null),
                new Binder(lid("scrAsyncProbe", 126), liftedRes, false),
                new AltType("alg", 0, boxTy, null),
                List.of(
                    new Alt(
                        "data",
                        boxCon,
                        null,
                        List.of(ar),
                        new App(ar.id(), List.of())))));

    // 18. mkIoFun = \x -> pure34   (arity 1 returning a 1-void IO function!)
    //     overSatIo = \s -> mkIoFun 60# s   (over-saturated call inside io: pushes
    //       ApplyFrame.voidFrame() above popCatch/MaskFrame/KeepAlive and returns
    //       Abi.RETURN with r[0] = pure34 to ApplyFrame.voidFrame() — exact
    //       TopHandler.runMainIO reproducer!)
    Ident mkIoFunId = gid("mkIoFun");
    Binder mx = new Binder(lid("mx", 130), intRes, false);
    Bind mkIoFunBind =
        topFun(mkIoFunId, List.of(mx), liftedRes, new App(pure34Id, List.of()));

    Ident overSatIoId = gid("overSatIo");
    Binder sos = new Binder(lid("sos", 131), List.of(), false);
    Bind overSatIoBind =
        topFun(
            overSatIoId,
            List.of(sos),
            liftedRes,
            new App(mkIoFunId, List.of(new LitArg(intLit(60)), new VarArg(sos.id()))));

    // 19. overSatMaskKeep = \s ->
    //       let kept = Box 9# in
    //       case maskAsyncExceptions# overSatIo s of
    //         Box _ -> keepAlive# kept realWorld# overSatIo
    Ident overSatMkId = gid("overSatMaskKeep");
    Binder som = new Binder(lid("som", 132), List.of(), false);
    Binder omKept = new Binder(lid("omKept", 133), liftedRes, false);
    Binder omIgn = new Binder(lid("omIgn", 134), intRes, false);
    Bind overSatMkBind =
        topFun(
            overSatMkId,
            List.of(som),
            liftedRes,
            new LetE(
                false,
                false,
                List.of(
                    new Bind(
                        omKept,
                        new Jstg.ConRhs(
                            "dont-care", boxCon, List.of(new LitArg(intLit(9))), List.of()))),
                new CaseE(
                    new OpE(
                        primop("maskAsyncExceptions#"),
                        List.of(new VarArg(overSatIoId), new VarArg(som.id())),
                        liftedRes,
                        null),
                    new Binder(lid("scrOm", 135), liftedRes, false),
                    new AltType("alg", 0, boxTy, null),
                    List.of(
                        new Alt(
                            "data",
                            boxCon,
                            null,
                            List.of(omIgn),
                            new OpE(
                                primop("keepAlive#"),
                                List.of(
                                    new VarArg(omKept.id()),
                                    new VarArg(rwTok),
                                    new VarArg(overSatIoId)),
                                liftedRes,
                                null))))));

    // 20. runOversaturatedIoChain = \base s ->
    //       case catch# overSatIo unpackHandler s of
    //         Box _ -> case maskAsyncExceptions# overSatMaskKeep realWorld# of
    //                    Box v -> base +# v   (400 + 34 = 434)
    Ident runOverSatId = gid("runOversaturatedIoChain");
    Binder ob = new Binder(lid("ob", 136), intRes, false);
    Binder os = new Binder(lid("os", 137), List.of(), false);
    Binder oIgn = new Binder(lid("oIgn", 138), intRes, false);
    Binder ov = new Binder(lid("ov", 139), intRes, false);
    Binder oSum = new Binder(lid("oSum", 140), intRes, false);
    Bind runOverSatBind =
        topFun(
            runOverSatId,
            List.of(ob, os),
            intRes,
            new CaseE(
                new OpE(
                    primop("catch#"),
                    List.of(new VarArg(overSatIoId), new VarArg(unpackHId), new VarArg(os.id())),
                    liftedRes,
                    null),
                new Binder(lid("scrOc1", 141), liftedRes, false),
                new AltType("alg", 0, boxTy, null),
                List.of(
                    new Alt(
                        "data",
                        boxCon,
                        null,
                        List.of(oIgn),
                        new CaseE(
                            new OpE(
                                primop("maskAsyncExceptions#"),
                                List.of(new VarArg(overSatMkId), new VarArg(rwTok)),
                                liftedRes,
                                null),
                            new Binder(lid("scrOc2", 142), liftedRes, false),
                            new AltType("alg", 0, boxTy, null),
                            List.of(
                                new Alt(
                                    "data",
                                    boxCon,
                                    null,
                                    List.of(ov),
                                    addInt(
                                        null,
                                        ob.id(),
                                        ov.id(),
                                        143,
                                        new App(oSum.id(), List.of()),
                                        oSum))))))));

    return new Doc(
        UNIT,
        MOD,
        List.of(),
        List.of(
            new BindGroup(
                true,
                List.of(
                    pure34Bind,
                    unmaskedThingBind,
                    afterStepBind,
                    unpackHBind,
                    bracketBodyBind,
                    runBracketBind,
                    raise77Bind,
                    runSyncRaiseBind,
                    readMaskBoxBind,
                    innerMaskSeqBind,
                    runMaskTransBind,
                    keepTailBind,
                    runKeepBind,
                    deepCatchBoxBind,
                    runDeepBind,
                    asyncCallerBind,
                    runAsyncProbeBind,
                    mkIoFunBind,
                    overSatIoBind,
                    overSatMkBind,
                    runOverSatBind))),
        ctors,
        tycons,
        Map.of(rwTok.key(), new Jstg.External(rwTok, 0, "absent", "other", List.of(), false)),
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }
}
