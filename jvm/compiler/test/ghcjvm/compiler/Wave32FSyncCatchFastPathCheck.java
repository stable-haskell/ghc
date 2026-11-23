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
import ghcjvm.rts.RaiseOps;
import ghcjvm.rts.StackClone;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.NewObjectInstruction;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 32F check: synchronous {@code catch#} / {@code mask*#} /
 * {@code raiseIO#} fast path (WO-W32F, sync {@code exception-catch-unwind}).
 *
 * <ul>
 *   <li>Emission: compiled {@code catch#} / {@code mask*#} / {@code raiseIO#}
 *       sites pass {@link Loader#check}, emit the fused
 *       {@code CatchFrame.pushCompiledWithPop} (zero legacy
 *       {@code pushCompiled}), raise through {@code Fiber.raiseUser} (zero
 *       inline {@code new HsException}), and guard every {@code MaskFrame}
 *       install with the identity-mask branch.</li>
 *   <li>End to end: a 64-deep {@code mask}-around-{@code catch} nest whose
 *       handlers increment a payload counter and rethrow (the
 *       {@code bracket_} cleanup-rethrow shape at benchmark depth) returns
 *       the exact count with the entry mask restored and empty stacks.</li>
 *   <li>Normal path: non-throwing completions through {@code catch#},
 *       {@code maskAsyncExceptions#}, {@code unmaskAsyncExceptions#}, and
 *       {@code maskUninterruptible#} deliver exact values with no handler
 *       runs and exact mask restore.</li>
 *   <li>Async: in-flight async delivery, an armed poll word, and
 *       {@code STM_RETRY} / {@code STACK_OVERFLOW} decline the synchronous
 *       inline unwind with zero mutation, while the dispatcher path still
 *       delivers across {@code CatchFrame} with exact mask restore.</li>
 *   <li>Stack observers: {@link StackClone} sees every compiled catch frame
 *       (identity, order, saved masks, handler closures); a nested compiled
 *       catch above the target declines the joint inline unwind (level by
 *       level); a plain default-unwind frame above unwinds inline.</li>
 *   <li>Raise sharing: re-raising the identical payload reuses the
 *       fiber-private {@code USER} wrapper instead of allocating per frame
 *       (the 64-level rethrow loop allocates no wrappers).</li>
 * </ul>
 */
public final class Wave32FSyncCatchFastPathCheck {
  private static int passed;
  private static final List<String> FAILURES = new ArrayList<>();
  private static int nextOrd = 1000;

  /** Callable from a harness; returns failure count. */
  public static int run() {
    passed = 0;
    FAILURES.clear();
    emissionClean();
    raiseWrapperReuse();
    try {
      deepCatchRethrow64();
    } catch (Throwable t) {
      check("w32f: deep 64 catch/rethrow", false, String.valueOf(t));
    }
    try {
      normalReturn();
    } catch (Throwable t) {
      check("w32f: normal return", false, String.valueOf(t));
    }
    asyncAcrossCatch();
    stackObservers();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("Wave32FSyncCatchFastPathCheck: " + passed + " passed, 0 failed");
  }

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
    } else {
      System.out.println("FAIL " + name + ": " + detail);
      FAILURES.add(name);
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

  private static int runToDone(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  private static Info intBoxInfo() {
    return Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
  }

  private static Con intCon(long v) {
    return Con.make(intBoxInfo(), new long[] {v}, new Object[0]);
  }

  private static Ident v(String name) {
    return lid(name, nextOrd++);
  }

  private static Ident gid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", mod());
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "main");
    return new Ident(Json.render(m), "binding", "main", mod(), "v", name, null, -1);
  }

  private static String mod() {
    return "W32FSync";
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
    m.put("module", mod());
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "main");
    return new Ident(Json.render(m), "constructor", "main", mod(), "d", name, null, -1);
  }

  private static Ident tyconId(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", mod());
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", "main");
    return new Ident(Json.render(m), "tycon", "main", mod(), "t", name, null, -1);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Bind topFun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(
        new Binder(id, List.of(Rep.LIFTED), true),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  // ------------------------------------------------------- RTS probe helpers

  /** Never-run frame carrier (unwind keeps the {@link Code} default). */
  private static final class NeverRuns extends Code {
    final Info self;

    NeverRuns(String name, int wordSlots, int refSlots) {
      this.self = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, wordSlots, refSlots);
    }

    @Override
    public int run(int label, Fiber f) {
      throw new UnsupportedOperationException("probe");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Handler counting runs, recording the entry mask, re-raising on demand. */
  private static final class HandlerCode extends Code {
    final Object result;
    final HsException reRaise;
    final int raiseTimes;
    int runs;
    int maskSeen = -999;

    HandlerCode(Object result, HsException reRaise, int raiseTimes) {
      this.result = result;
      this.reRaise = reRaise;
      this.raiseTimes = raiseTimes;
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      maskSeen = f.mask;
      if (runs <= raiseTimes) {
        f.raised = reRaise;
        return Abi.RAISE;
      }
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("handler");
    }
  }

  private static Info funInfoCode(String name, int words, int refs, int arity, Code code) {
    return Info.blockWithFormal(code, 0, Abi.FUNCTION, name, words, refs, arity, 0, 0);
  }

  /** Zero-slot return point recording whatever the dispatcher delivers. */
  private static final class ReturnSink extends Code {
    final List<Object> delivered = new ArrayList<>();
    final Info frame;

    ReturnSink(String name) {
      this.frame = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      f.popFrame(frame);
      delivered.add(f.r[0]);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return frame;
    }
  }

  // ------------------------------------------------------- emission cleanliness

  private static final List<Rep> INT_RES = List.of(Rep.INT);
  private static final List<Rep> LIFTED_RES = List.of(Rep.LIFTED);

  private static void emissionClean() {
    try {
      Doc doc = buildEmissionDoc();
      Path tmpDir = Files.createTempDirectory("w32f-emit-check");
      Path jsonPath = tmpDir.resolve(mod() + ".jstg.json");
      Files.writeString(jsonPath, Writer.write(doc));
      Map<String, byte[]> files = Main.compile(List.of(jsonPath));
      byte[] bytes = files.get("hs/main/" + mod() + ".class");
      check("w32f: emission doc compiled", bytes != null, String.valueOf(files.keySet()));
      if (bytes == null) {
        return;
      }
      ClassModel cm = ClassFile.of().parse(bytes);
      String internal = cm.thisClass().asInternalName();
      Loader.check(internal, internal, bytes);
      check("w32f: Loader.check accepted emission", true, internal);

      int fusedCatch = 0;
      int legacyCatch = 0;
      int raiseUser = 0;
      int hsExceptionNews = 0;
      int maskPushes = 0;
      int maskEqBranches = 0;
      for (MethodModel m : cm.methods()) {
        if (m.code().isEmpty()) {
          continue;
        }
        for (CodeElement el : m.code().get().elementList()) {
          if (el instanceof InvokeInstruction inv) {
            String owner = inv.method().owner().asInternalName();
            String name = inv.method().name().stringValue();
            if ("ghcjvm/rts/CatchFrame".equals(owner) && "pushCompiledWithPop".equals(name)) {
              fusedCatch++;
            }
            if ("ghcjvm/rts/CatchFrame".equals(owner) && "pushCompiled".equals(name)) {
              legacyCatch++;
            }
            if ("ghcjvm/rts/Fiber".equals(owner) && "raiseUser".equals(name)) {
              raiseUser++;
            }
            if ("ghcjvm/rts/MaskFrame".equals(owner) && "push".equals(name)) {
              maskPushes++;
            }
          } else if (el instanceof NewObjectInstruction nw) {
            if ("ghcjvm/rts/HsException".equals(nw.className().asInternalName())) {
              hsExceptionNews++;
            }
          } else if (el instanceof BranchInstruction br) {
            if (br.opcode() == Opcode.IF_ICMPEQ) {
              maskEqBranches++;
            }
          }
        }
      }
      check("w32f: fused pushCompiledWithPop emitted", fusedCatch >= 1, "count=" + fusedCatch);
      check("w32f: legacy pushCompiled absent", legacyCatch == 0, "count=" + legacyCatch);
      check("w32f: Fiber.raiseUser emitted", raiseUser >= 1, "count=" + raiseUser);
      check("w32f: no inline new HsException", hsExceptionNews == 0, "count=" + hsExceptionNews);
      check(
          "w32f: MaskFrame.push emitted with IF_ICMPEQ guards",
          maskPushes >= 3 && maskEqBranches >= 3,
          "pushes=" + maskPushes + " branches=" + maskEqBranches);
    } catch (Throwable t) {
      check("w32f: emission cleanliness", false, String.valueOf(t));
    }
  }

  /** Read-mask probe: {@code \s -> case getMaskingState# s of m -> Box m}. */
  private static Bind readMaskBind(Ident id) {
    Binder s = new Binder(v("rms"), List.of(), false);
    Binder ut = new Binder(v("rmt"), INT_RES, false);
    Binder m = new Binder(v("rmm"), INT_RES, false);
    CaseE body =
        new CaseE(
            new OpE(primop("getMaskingState#"), List.of(new VarArg(s.id())), INT_RES, null),
            ut,
            new AltType("multi", 1, null, null),
            List.of(
                new Alt(
                    "default",
                    null,
                    null,
                    List.of(m),
                    new ConE(conId("Box"), List.of(new VarArg(m.id())), List.of()))));
    return topFun(id, List.of(s), LIFTED_RES, body);
  }

  private static Doc buildEmissionDoc() {
    Ident boxTy = tyconId("Box");
    Ident boxCon = conId("Box");
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(boxCon.key(), new Constructor(boxCon, boxTy, 1, 1, List.of(Rep.INT), null));
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(boxTy.key(), new TyConEntry(boxTy, List.of(boxCon), List.of(1)));

    Ident readId = gid("readMaskE");
    Ident midId = gid("midMaskE");
    Ident unmaskId = gid("unmaskE");
    Ident unintId = gid("unintE");
    Ident throwId = gid("throwE");
    Ident handleId = gid("handleE");
    Ident runCatchId = gid("runCatchE");

    List<Bind> binds = new ArrayList<>();
    binds.add(readMaskBind(readId));

    Binder sm = new Binder(v("mme"), List.of(), false);
    binds.add(
        topFun(
            midId,
            List.of(sm),
            LIFTED_RES,
            new OpE(
                primop("maskAsyncExceptions#"),
                List.of(new VarArg(readId), new VarArg(sm.id())),
                LIFTED_RES,
                null)));

    Binder su = new Binder(v("ume"), List.of(), false);
    binds.add(
        topFun(
            unmaskId,
            List.of(su),
            LIFTED_RES,
            new OpE(
                primop("unmaskAsyncExceptions#"),
                List.of(new VarArg(readId), new VarArg(su.id())),
                LIFTED_RES,
                null)));

    Binder sn = new Binder(v("mne"), List.of(), false);
    binds.add(
        topFun(
            unintId,
            List.of(sn),
            LIFTED_RES,
            new OpE(
                primop("maskUninterruptible#"),
                List.of(new VarArg(readId), new VarArg(sn.id())),
                LIFTED_RES,
                null)));

    // throwE = \s -> let b = Box 7 in raiseIO# b s
    Binder st = new Binder(v("the"), List.of(), false);
    Binder b = new Binder(v("bhe"), LIFTED_RES, false);
    binds.add(
        topFun(
            throwId,
            List.of(st),
            LIFTED_RES,
            new LetE(
                false,
                false,
                List.of(
                    new Bind(
                        b,
                        new Jstg.ConRhs(
                            "dont-care", boxCon, List.of(new LitArg(intLit("7"))), List.of()))),
                new OpE(
                    primop("raiseIO#"),
                    List.of(new VarArg(b.id()), new VarArg(st.id())),
                    LIFTED_RES,
                    null))));

    // handleE = \e s -> case e of Box n -> Box n (pure identity handler)
    Binder e = new Binder(v("hde"), LIFTED_RES, false);
    Binder sh = new Binder(v("hse"), List.of(), false);
    Binder eh = new Binder(v("heh"), LIFTED_RES, false);
    Binder nh = new Binder(v("hnh"), INT_RES, false);
    binds.add(
        topFun(
            handleId,
            List.of(e, sh),
            LIFTED_RES,
            new CaseE(
                new App(e.id(), List.of()),
                eh,
                new AltType("alg", 0, tyconId("Box"), null),
                List.of(
                    new Alt(
                        "data",
                        boxCon,
                        null,
                        List.of(nh),
                        new ConE(boxCon, List.of(new VarArg(nh.id())), List.of()))))));

    // runCatchE = \s -> catch# throwE handleE s
    Binder sc = new Binder(v("rce"), List.of(), false);
    binds.add(
        topFun(
            runCatchId,
            List.of(sc),
            LIFTED_RES,
            new OpE(
                primop("catch#"),
                List.of(new VarArg(throwId), new VarArg(handleId), new VarArg(sc.id())),
                LIFTED_RES,
                null)));

    return new Doc(
        "main",
        mod(),
        List.of(),
        List.of(new BindGroup(true, binds)),
        ctors,
        tycons,
        Map.of(),
        new Interface("ffffffffffffffffffffffffffffffff", Map.of()));
  }

  // ------------------------------------------------------- behavior document

  private static final int DEEP_DEPTH = 64;

  /** Handler incrementing the payload counter and rethrowing (cleanup + reraise). */
  private static Bind rethrowHandlerBind(Ident id, Ident boxCon) {
    Binder e = new Binder(v("rhe"), LIFTED_RES, false);
    Binder s = new Binder(v("rhs"), List.of(), false);
    Binder scr = new Binder(v("rsc"), LIFTED_RES, false);
    Binder n = new Binder(v("rhn"), INT_RES, false);
    Binder m = new Binder(v("rhm"), INT_RES, false);
    Binder b = new Binder(v("rhb"), LIFTED_RES, false);
    Expr raise =
        new LetE(
            false,
            false,
            List.of(
                new Bind(
                    b,
                    new Jstg.ConRhs(
                        "dont-care", boxCon, List.of(new VarArg(m.id())), List.of()))),
            new OpE(
                primop("raiseIO#"),
                List.of(new VarArg(b.id()), new VarArg(s.id())),
                LIFTED_RES,
                null));
    CaseE plusOne =
        new CaseE(
            new OpE(
                primop("+#"), List.of(new VarArg(n.id()), new LitArg(intLit("1"))), INT_RES, null),
            m,
            new AltType("prim", 0, null, Rep.INT),
            List.of(new Alt("default", null, null, List.of(), raise)));
    CaseE body =
        new CaseE(
            new App(e.id(), List.of()),
            scr,
            new AltType("alg", 0, tyconId("Box"), null),
            List.of(new Alt("data", boxCon, null, List.of(n), plusOne)));
    return topFun(id, List.of(e, s), LIFTED_RES, body);
  }

  /** Final handler: increment once, return (no rethrow). */
  private static Bind finalHandlerBind(Ident id, Ident boxCon) {
    Binder e = new Binder(v("fhe"), LIFTED_RES, false);
    Binder s = new Binder(v("fhs"), List.of(), false);
    Binder scr = new Binder(v("fsc"), LIFTED_RES, false);
    Binder n = new Binder(v("fhn"), INT_RES, false);
    Binder m = new Binder(v("fhm"), INT_RES, false);
    CaseE plusOne =
        new CaseE(
            new OpE(
                primop("+#"), List.of(new VarArg(n.id()), new LitArg(intLit("1"))), INT_RES, null),
            m,
            new AltType("prim", 0, null, Rep.INT),
            List.of(
                new Alt(
                    "default",
                    null,
                    null,
                    List.of(),
                    new ConE(boxCon, List.of(new VarArg(m.id())), List.of()))));
    CaseE body =
        new CaseE(
            new App(e.id(), List.of()),
            scr,
            new AltType("alg", 0, tyconId("Box"), null),
            List.of(new Alt("data", boxCon, null, List.of(n), plusOne)));
    return topFun(id, List.of(e, s), LIFTED_RES, body);
  }

  /** Unwrap entry: {@code \d s -> case (call s) of Box n -> n}. */
  private static Bind unwrapIntBind(Ident id, Ident target) {
    Binder d = new Binder(v("und"), INT_RES, false);
    Binder s = new Binder(v("uns"), List.of(), false);
    Binder scr = new Binder(v("usc"), LIFTED_RES, false);
    Binder n = new Binder(v("unn"), INT_RES, false);
    return topFun(
        id,
        List.of(d, s),
        INT_RES,
        new CaseE(
            new App(target, List.of(new VarArg(s.id()))),
            scr,
            new AltType("alg", 0, tyconId("Box"), null),
            List.of(new Alt("data", conId("Box"), null, List.of(n), new App(n.id(), List.of())))));
  }

  private static Doc buildBehaviorDoc() {
    Ident boxTy = tyconId("Box");
    Ident boxCon = conId("Box");
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(boxCon.key(), new Constructor(boxCon, boxTy, 1, 1, List.of(Rep.INT), null));
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(boxTy.key(), new TyConEntry(boxTy, List.of(boxCon), List.of(1)));
    List<Bind> binds = new ArrayList<>();

    // Level 0: throw Box 0.
    Ident prev = gid("lvl0");
    {
      Binder s = new Binder(v("l0s"), List.of(), false);
      Binder b = new Binder(v("l0b"), LIFTED_RES, false);
      binds.add(
          topFun(
              prev,
              List.of(s),
              LIFTED_RES,
              new LetE(
                  false,
                  false,
                  List.of(
                      new Bind(
                          b,
                          new Jstg.ConRhs(
                              "dont-care", boxCon, List.of(new LitArg(intLit("0"))), List.of()))),
                  new OpE(
                      primop("raiseIO#"),
                      List.of(new VarArg(b.id()), new VarArg(s.id())),
                      LIFTED_RES,
                      null))));
    }

    // Levels 1..63: lvl[i] = \s -> mask lam[i] s, lam[i] = \s2 -> catch lvl[i-1] h[i] s2.
    for (int i = 1; i < DEEP_DEPTH; i++) {
      Ident h = gid("hdl" + i);
      binds.add(rethrowHandlerBind(h, boxCon));
      Ident lam = gid("lam" + i);
      Binder s2 = new Binder(v("lm" + i + "s"), List.of(), false);
      Bind lamBind =
          new Bind(
              new Binder(lam, List.of(Rep.LIFTED), true),
              new Closure(
                  "reentrant",
                  "none",
                  List.of(),
                  List.of(s2),
                  new OpE(
                      primop("catch#"),
                      List.of(new VarArg(prev), new VarArg(h), new VarArg(s2.id())),
                      LIFTED_RES,
                      null),
                  LIFTED_RES,
                  false));
      binds.add(lamBind);
      Ident lvl = gid("lvl" + i);
      Binder s = new Binder(v("lv" + i + "s"), List.of(), false);
      binds.add(
          topFun(
              lvl,
              List.of(s),
              LIFTED_RES,
              new OpE(
                  primop("maskAsyncExceptions#"),
                  List.of(new VarArg(lam), new VarArg(s.id())),
                  LIFTED_RES,
                  null)));
      prev = lvl;
    }

    // Outer catch with the final (non-rethrowing) handler, unwrapped to Int#.
    Ident hFinal = gid("hdlFinal");
    binds.add(finalHandlerBind(hFinal, boxCon));
    Ident outer = gid("outerBox");
    {
      Binder s = new Binder(v("obs"), List.of(), false);
      binds.add(
          topFun(
              outer,
              List.of(s),
              LIFTED_RES,
              new OpE(
                  primop("catch#"),
                  List.of(new VarArg(prev), new VarArg(hFinal), new VarArg(s.id())),
                  LIFTED_RES,
                  null)));
    }
    Ident runDeep = gid("runDeep64");
    binds.add(unwrapIntBind(runDeep, outer));

    // Normal paths: catch over a normally-returning mask action, plus
    // mask/unmask/uninterruptible reads.
    Ident readId = gid("readMask");
    binds.add(readMaskBind(readId));
    Ident midId = gid("midMask");
    {
      Binder s = new Binder(v("mms"), List.of(), false);
      binds.add(
          topFun(
              midId,
              List.of(s),
              LIFTED_RES,
              new OpE(
                  primop("maskAsyncExceptions#"),
                  List.of(new VarArg(readId), new VarArg(s.id())),
                  LIFTED_RES,
                  null)));
    }
    Ident okHandler = gid("okHandler");
    {
      Binder e = new Binder(v("ohe"), LIFTED_RES, false);
      Binder s = new Binder(v("ohs"), List.of(), false);
      Binder scr = new Binder(v("ohc"), LIFTED_RES, false);
      Binder n = new Binder(v("ohn"), INT_RES, false);
      binds.add(
          topFun(
              okHandler,
              List.of(e, s),
              LIFTED_RES,
              new CaseE(
                  new App(e.id(), List.of()),
                  scr,
                  new AltType("alg", 0, tyconId("Box"), null),
                  List.of(
                      new Alt(
                          "data",
                          boxCon,
                          null,
                          List.of(n),
                          new ConE(boxCon, List.of(new VarArg(n.id())), List.of()))))));
    }
    Ident normalCatch = gid("normalCatchBox");
    {
      Binder s = new Binder(v("ncs"), List.of(), false);
      binds.add(
          topFun(
              normalCatch,
              List.of(s),
              LIFTED_RES,
              new OpE(
                  primop("catch#"),
                  List.of(new VarArg(midId), new VarArg(okHandler), new VarArg(s.id())),
                  LIFTED_RES,
                  null)));
    }
    Ident runNormalCatch = gid("runNormalCatch");
    binds.add(unwrapIntBind(runNormalCatch, normalCatch));

    Ident runNormalMask = gid("runNormalMask");
    binds.add(unwrapIntBind(runNormalMask, midId));

    Ident unmaskId = gid("unmaskAct");
    {
      Binder s = new Binder(v("ums"), List.of(), false);
      binds.add(
          topFun(
              unmaskId,
              List.of(s),
              LIFTED_RES,
              new OpE(
                  primop("unmaskAsyncExceptions#"),
                  List.of(new VarArg(readId), new VarArg(s.id())),
                  LIFTED_RES,
                  null)));
    }
    Ident runUnmask = gid("runUnmaskObs");
    binds.add(unwrapIntBind(runUnmask, unmaskId));

    Ident unintId = gid("unintAct");
    {
      Binder s = new Binder(v("uis"), List.of(), false);
      binds.add(
          topFun(
              unintId,
              List.of(s),
              LIFTED_RES,
              new OpE(
                  primop("maskUninterruptible#"),
                  List.of(new VarArg(readId), new VarArg(s.id())),
                  LIFTED_RES,
                  null)));
    }
    Ident runUnint = gid("runUnintObs");
    binds.add(unwrapIntBind(runUnint, unintId));

    return new Doc(
        "main",
        mod(),
        List.of(),
        List.of(new BindGroup(true, binds)),
        ctors,
        tycons,
        Map.of(),
        new Interface("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", Map.of()));
  }

  private static Linker compileBehavior() throws Exception {
    Doc doc = buildBehaviorDoc();
    Path tmpDir = Files.createTempDirectory("w32f-behavior-check");
    Path jsonPath = tmpDir.resolve(mod() + ".jstg.json");
    Files.writeString(jsonPath, Writer.write(doc));
    Map<String, byte[]> files = Main.compile(List.of(jsonPath));
    byte[] bytes = files.get("hs/main/" + mod() + ".class");
    check("w32f: behavior doc compiled", bytes != null, String.valueOf(files.keySet()));
    if (bytes == null) {
      return null;
    }
    ClassModel cm = ClassFile.of().parse(bytes);
    String internal = cm.thisClass().asInternalName();
    Loader.check(internal, internal, bytes);
    check("w32f: Loader.check accepted behavior", true, internal);
    return new Linker(files);
  }

  private static long runEntry(Linker linker, String name) throws Exception {
    Info entry = linker.link(mod(), name, 2, List.of("int"), List.of("int"));
    Fiber f = new Fiber(10_000, 1 << 16, false);
    f.mask = Abi.UNMASKED;
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = 0L;
    f.next = entry;
    int st = runToDone(f);
    check(name + " completed cleanly", st == Abi.DONE && f.faultMessage() == null,
        "status=" + st + " fault=" + f.faultMessage());
    check(name + " mask restored to UNMASKED", f.mask == Abi.UNMASKED, "mask=" + f.mask);
    check(
        name + " stack completely empty on exit",
        f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
        "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
    return f.w[0];
  }

  private static void deepCatchRethrow64() throws Exception {
    Linker linker = compileBehavior();
    if (linker == null) {
      return;
    }
    long result = runEntry(linker, "runDeep64");
    check("w32f: 64-deep catch-cleanup-rethrow returns 64", result == DEEP_DEPTH, "got=" + result);
  }

  private static void normalReturn() throws Exception {
    Linker linker = compileBehavior();
    if (linker == null) {
      return;
    }
    long caught = runEntry(linker, "runNormalCatch");
    check(
        "w32f: normal catch returns action value untouched",
        caught == Abi.MASKED_INTERRUPTIBLE,
        "got=" + caught);
    long masked = runEntry(linker, "runNormalMask");
    check(
        "w32f: maskAsync observes MASKED_INTERRUPTIBLE (1)", masked == Abi.MASKED_INTERRUPTIBLE,
        "got=" + masked);
    long unmasked = runEntry(linker, "runUnmaskObs");
    check("w32f: unmask observes UNMASKED (0)", unmasked == Abi.UNMASKED, "got=" + unmasked);
    long unint = runEntry(linker, "runUnintObs");
    check(
        "w32f: maskUninterruptible observes MASKED_UNINTERRUPTIBLE (2)",
        unint == Abi.MASKED_UNINTERRUPTIBLE,
        "got=" + unint);
  }

  // ------------------------------------------------------- raise wrapper reuse

  private static void raiseWrapperReuse() {
    try {
      Fiber f = freshFiber();
      f.mask = Abi.UNMASKED;
      NeverRuns pop = new NeverRuns("w32f-reuse-pop", 0, 1);
      if (!CatchFrame.pushCompiledWithPop(
          f, CatchFrame.standardTrampoline(), new Object(), Abi.UNMASKED, pop.self)) {
        check("w32f: reuse push", false, "reserve failed");
        return;
      }
      Object payload = new Object();
      RaiseOps.raise(f, payload);
      HsException first = f.raised;
      check(
          "w32f: raise wraps USER payload",
          first != null && first.tag() == HsException.USER && first.payload() == payload,
          "raised=" + first);
      // Simulate the handler consuming the exception, then rethrow the payload:
      // the fiber-private cache must reuse the identical wrapper (zero fresh
      // HsException allocations on the bracket_ rethrow loop).
      f.raised = null;
      RaiseOps.raise(f, payload);
      HsException second = f.raised;
      check("w32f: rethrow reuses cached wrapper", second == first, "reused=" + (second == first));
      Object other = new Object();
      f.raised = null;
      RaiseOps.raise(f, other);
      HsException third = f.raised;
      check(
          "w32f: new payload gets a fresh wrapper",
          third != null && third != first && third.payload() == other,
          "raised=" + third);
    } catch (Throwable t) {
      check("w32f: raise wrapper reuse", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------- async across catch

  private static void asyncAcrossCatch() {
    HsException ex = new HsException(HsException.USER, intCon(60));
    // In-flight async delivery declines the synchronous inline unwind.
    {
      Fiber f = freshFiber();
      f.mask = Abi.UNMASKED;
      NeverRuns pop = new NeverRuns("w32f-async-pop", 0, 1);
      Pap handler =
          Pap.ofFunction(
              funInfoCode("w32f-async-h", 0, 1, 2, new HandlerCode(intCon(61), null, 0)));
      if (!CatchFrame.pushCompiledWithPop(
          f, CatchFrame.standardTrampoline(), handler, Abi.UNMASKED, pop.self)) {
        check("w32f: async push", false, "reserve failed");
        return;
      }
      int refs = f.stackDepthRefs();
      int words = f.stackDepthWords();
      f.raised = ex;
      f.deliveringAsync = true;
      int sd = CatchFrame.tryUnwindSyncRaiseInline(f, pop.self, refs);
      check("w32f: deliveringAsync declines", sd == Integer.MIN_VALUE, "sd=" + sd);
      check(
          "w32f: deliveringAsync decline mutates nothing",
          f.stackDepthRefs() == refs && f.stackDepthWords() == words && f.raised == ex,
          "refs=" + f.stackDepthRefs());
      f.deliveringAsync = false;
    }
    // An armed poll word declines the synchronous inline unwind.
    {
      Fiber f = freshFiber();
      f.mask = Abi.UNMASKED;
      NeverRuns pop = new NeverRuns("w32f-poll-pop", 0, 1);
      Pap handler =
          Pap.ofFunction(funInfoCode("w32f-poll-h", 0, 1, 2, new HandlerCode(intCon(61), null, 0)));
      if (!CatchFrame.pushCompiledWithPop(
          f, CatchFrame.standardTrampoline(), handler, Abi.UNMASKED, pop.self)) {
        check("w32f: poll push", false, "reserve failed");
        return;
      }
      int refs = f.stackDepthRefs();
      int words = f.stackDepthWords();
      f.raised = ex;
      f.skipAsyncPoll = true;
      f.refreshPollFlags();
      boolean armed = f.pollFlags != 0;
      int sd = CatchFrame.tryUnwindSyncRaiseInline(f, pop.self, refs);
      check("w32f: armed poll declines", !armed || sd == Integer.MIN_VALUE,
          "armed=" + armed + " sd=" + sd);
      check(
          "w32f: armed poll decline mutates nothing",
          !armed || (f.stackDepthRefs() == refs && f.stackDepthWords() == words && f.raised == ex),
          "refs=" + f.stackDepthRefs());
      f.skipAsyncPoll = false;
      f.refreshPollFlags();
    }
    // STM_RETRY and STACK_OVERFLOW propagate past catch#.
    for (String tag : new String[] {HsException.STM_RETRY, HsException.STACK_OVERFLOW}) {
      Fiber f = freshFiber();
      f.mask = Abi.UNMASKED;
      NeverRuns pop = new NeverRuns("w32f-tag-pop", 0, 1);
      Pap handler =
          Pap.ofFunction(funInfoCode("w32f-tag-h", 0, 1, 2, new HandlerCode(intCon(61), null, 0)));
      if (!CatchFrame.pushCompiledWithPop(
          f, CatchFrame.standardTrampoline(), handler, Abi.UNMASKED, pop.self)) {
        check("w32f: tag push", false, "reserve failed");
        return;
      }
      int refs = f.stackDepthRefs();
      int words = f.stackDepthWords();
      f.raised = new HsException(tag, intCon(63));
      int sd = CatchFrame.tryUnwindSyncRaiseInline(f, pop.self, refs);
      check("w32f: " + tag + " declines", sd == Integer.MIN_VALUE, "sd=" + sd);
      check(
          "w32f: " + tag + " stays raised",
          f.raised != null && f.stackDepthRefs() == refs && f.stackDepthWords() == words,
          "raised=" + f.raised);
    }
    dispatcherCatch();
  }

  /** End-to-end catch through the dispatcher (RAISE fast arm). */
  private static void dispatcherCatch() {
    try {
      Con mapped = intCon(64);
      HandlerCode handlerCode = new HandlerCode(mapped, null, 0);
      Pap handler = Pap.ofFunction(funInfoCode("w32f-dispatch-h", 0, 1, 2, handlerCode));
      Info trampoline;
      {
        Code trampCode =
            new Code() {
              final Info self = Info.block(this, 0, Abi.FUNCTION, "<catch-handler>", 0, 2, 0, 0);

              @Override
              public int run(int label, Fiber f) {
                Object h = f.r[1];
                Object a = f.r[0];
                return Apply.applyRefVoid(f, h, a);
              }

              @Override
              public Info info(int label) {
                return self;
              }
            };
        trampoline = trampCode.info(0);
      }
      HsException ex = new HsException(HsException.USER, intCon(60));
      Code raiser =
          new Code() {
            final Info self = Info.block(this, 0, Abi.FUNCTION, "w32f-raiser", 0, 0, 0, 0);

            @Override
            public int run(int label, Fiber f) {
              f.raised = ex;
              return Abi.RAISE;
            }

            @Override
            public Info info(int label) {
              return self;
            }
          };
      ReturnSink sink = new ReturnSink("w32f-dispatch-ret");
      Fiber f = freshFiber();
      f.mask = Abi.UNMASKED;
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      if (!f.reserve(0, 1)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(sink.frame);
      int expectedDepth = f.stackDepthRefs() + 4;
      if (!CatchFrame.pushCompiledWithPop(f, trampoline, handler, Abi.UNMASKED, sink.frame)) {
        throw new IllegalStateException("push: " + f.faultMessage());
      }
      if (f.stackDepthRefs() != expectedDepth) {
        throw new IllegalStateException("geometry refs=" + f.stackDepthRefs());
      }
      f.next = raiser.info(0);
      int done = runToDone(f);
      check("w32f: dispatcher catch completes", done == Abi.DONE, "done=" + done);
      check(
          "w32f: dispatcher catch delivers",
          sink.delivered.size() == 1 && sink.delivered.get(0) == mapped,
          "delivered=" + sink.delivered);
      check("w32f: dispatcher handler ran once", handlerCode.runs == 1, "runs=" + handlerCode.runs);
      check(
          "w32f: dispatcher handler masked",
          handlerCode.maskSeen == Abi.MASKED_INTERRUPTIBLE,
          "mask=" + handlerCode.maskSeen);
      check("w32f: dispatcher mask restored", f.mask == Abi.UNMASKED, "mask=" + f.mask);
      check(
          "w32f: dispatcher stack empty",
          f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
          "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
    } catch (Throwable t) {
      check("w32f: dispatcher catch path", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------- stack observers

  private static void stackObservers() {
    snapshotSeesCatches();
    nestedCatchDeclines();
    defaultFrameUnwindsInline();
  }

  /** {@link StackClone} sees every compiled catch frame with exact payloads. */
  private static void snapshotSeesCatches() {
    try {
      Fiber f = freshFiber();
      f.mask = Abi.UNMASKED;
      NeverRuns[] pops = new NeverRuns[3];
      Object[] handlers = new Object[] {new Object(), new Object(), new Object()};
      int[] masks = new int[] {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE};
      for (int i = 0; i < 3; i++) {
        pops[i] = new NeverRuns("w32f-snap-pop" + i, 0, 0);
        if (!CatchFrame.pushCompiledWithPop(
            f, CatchFrame.standardTrampoline(), handlers[i], masks[i], pops[i].self)) {
          check("w32f: snapshot push", false, "reserve failed at " + i);
          return;
        }
      }
      StackClone.Snapshot snap = StackClone.snapshot(f);
      List<StackClone.Frame> catches = new ArrayList<>();
      for (StackClone.Frame fr : snap.framesBottomFirst()) {
        if (fr.info() == CatchFrame.compiledFrame()) {
          catches.add(fr);
        }
      }
      check("w32f: snapshot sees 3 compiled catches", catches.size() == 3,
          "seen=" + catches.size());
      if (catches.size() != 3) {
        return;
      }
      boolean masksOk = true;
      boolean handlersOk = true;
      boolean trampsOk = true;
      for (int i = 0; i < 3; i++) {
        long[] words = catches.get(i).words();
        if (words.length < 1 || words[0] != masks[i]) {
          masksOk = false;
        }
        boolean hasHandler = false;
        boolean hasTramp = false;
        for (Object r : catches.get(i).refs()) {
          if (r == handlers[i]) {
            hasHandler = true;
          }
          if (r == CatchFrame.standardTrampoline()) {
            hasTramp = true;
          }
        }
        if (!hasHandler) {
          handlersOk = false;
        }
        if (!hasTramp) {
          trampsOk = false;
        }
      }
      check("w32f: snapshot catch order is bottom-first", masksOk, "masks out of order");
      check("w32f: snapshot carries saved masks", masksOk, "mask words wrong");
      check("w32f: snapshot carries handler closures", handlersOk, "handler missing");
      check("w32f: snapshot carries trampolines", trampsOk, "trampoline missing");
    } catch (Throwable t) {
      check("w32f: stack snapshot", false, String.valueOf(t));
    }
  }

  /** A nested compiled catch above the target declines the joint inline unwind. */
  private static void nestedCatchDeclines() {
    try {
      Fiber f = freshFiber();
      f.mask = Abi.UNMASKED;
      NeverRuns pop1 = new NeverRuns("w32f-nest-pop1", 0, 1);
      NeverRuns pop2 = new NeverRuns("w32f-nest-pop2", 0, 1);
      if (!CatchFrame.pushCompiledWithPop(
          f, CatchFrame.standardTrampoline(), new Object(), Abi.UNMASKED, pop1.self)) {
        check("w32f: nested push1", false, "reserve failed");
        return;
      }
      int refsBefore = f.stackDepthRefs();
      int wordsBefore = f.stackDepthWords();
      if (!CatchFrame.pushCompiledWithPop(
          f, CatchFrame.standardTrampoline(), new Object(), Abi.UNMASKED, pop2.self)) {
        check("w32f: nested push2", false, "reserve failed");
        return;
      }
      HsException ex = new HsException(HsException.USER, intCon(60));
      f.raised = ex;
      int sd = CatchFrame.tryUnwindSyncRaiseInline(f, pop1.self, refsBefore);
      check("w32f: nested compiled catch declines joint unwind", sd == Integer.MIN_VALUE,
          "sd=" + sd);
      check(
          "w32f: nested decline mutates nothing",
          f.stackDepthRefs() == refsBefore + 4 && f.stackDepthWords() == wordsBefore + 1
              && f.raised == ex,
          "refs=" + f.stackDepthRefs());
    } catch (Throwable t) {
      check("w32f: nested catch decline", false, String.valueOf(t));
    }
  }

  /** A plain default-unwind frame above the catch unwinds inline. */
  private static void defaultFrameUnwindsInline() {
    try {
      Fiber f = freshFiber();
      f.mask = Abi.UNMASKED;
      NeverRuns pop = new NeverRuns("w32f-above-pop", 0, 1);
      if (!CatchFrame.pushCompiledWithPop(
          f, CatchFrame.standardTrampoline(), new Object(), Abi.UNMASKED, pop.self)) {
        check("w32f: above push", false, "reserve failed");
        return;
      }
      int refs = f.stackDepthRefs();
      int words = f.stackDepthWords();
      NeverRuns above = new NeverRuns("w32f-above-frame", 0, 0);
      f.pushInfo(above.self);
      Object payload = intCon(61);
      f.raised = new HsException(HsException.USER, payload);
      int sd = CatchFrame.tryUnwindSyncRaiseInline(f, pop.self, refs);
      if (!isFast()) {
        check("w32f: default mode declines inline unwind", sd == Integer.MIN_VALUE, "sd=" + sd);
        check(
            "w32f: decline mutates nothing",
            f.stackDepthRefs() == refs + 1 && f.stackDepthWords() == words && f.raised != null,
            "refs=" + f.stackDepthRefs());
        return;
      }
      check("w32f: default frame above unwinds inline", sd != Integer.MIN_VALUE, "sd=" + sd);
      check("w32f: inline consumed the raise", f.raised == null, "raised=" + f.raised);
      check("w32f: exception delivered in r0", f.r[0] == payload, String.valueOf(f.r[0]));
      check(
          "w32f: handler runs masked interruptible", f.mask == Abi.MASKED_INTERRUPTIBLE,
          "mask=" + f.mask);
      check("w32f: restore pushed for unmasked raise", sd > 0, "sd=" + sd);
      check("w32f: mask restore pops inline", MaskFrame.finishInline(f, sd, null), "sd=" + sd);
      check(
          "w32f: stack fully unwound",
          f.stackDepthRefs() == 0 && f.stackDepthWords() == 0 && f.mask == Abi.UNMASKED,
          "refs=" + f.stackDepthRefs() + " mask=" + f.mask);
    } catch (Throwable t) {
      check("w32f: default frame inline", false, String.valueOf(t));
    }
  }
}
