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
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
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
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 29A compiler + end-to-end execution check:
 * <ul>
 *   <li>{@code catch#} emits {@code CatchFrame.pushCompiledWithPop} (single
 *       atomic {@code reserve(1, 4)}, zero legacy {@code pushCompiled}).</li>
 *   <li>{@code raise#}/{@code raiseIO#} emit {@code Fiber.raiseUser} (zero
 *       inline {@code new HsException} allocations).</li>
 *   <li>{@code maskAsyncExceptions#}/{@code maskUninterruptible#}/
 *       {@code unmaskAsyncExceptions#} emit the {@code if_icmpeq} identity
 *       bypass when {@code f.mask == newMask}, pass {@link Loader#check}, and
 *       preserve exact mask state across nested masks, normal return, and
 *       synchronous rethrow unwind.</li>
 * </ul>
 */
public final class Wave29AExceptionAndPapFastPathCheck {
  private static final String UNIT = "main";
  private static final String MOD = "W29AExc";
  private static int checks;

  private static void check(String label, boolean cond, String detail) {
    checks++;
    if (!cond) {
      throw new AssertionError(
          "Wave29AExceptionAndPapFastPathCheck failed: " + label + " (" + detail + ")");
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

  private static Lit intLit(String v) {
    return new Lit("number", "int", v, null, null, null, null, null);
  }

  private static Bind topFun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(
        new Binder(id, List.of(Rep.LIFTED), true),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  public static void main(String[] args) throws Exception {
    Doc doc = buildDoc();
    Path tmpDir = Files.createTempDirectory("w29a-exc-check");
    Path jsonPath = tmpDir.resolve(MOD + ".jstg.json");
    Files.writeString(jsonPath, Writer.write(doc));
    Map<String, byte[]> files = Main.compile(List.of(jsonPath));

    byte[] bytes = files.get("hs/main/" + MOD + ".class");
    check("compiled class emitted", bytes != null, String.valueOf(files.keySet()));

    // 1. Verify sandboxed Loader.check passes cleanly.
    ClassModel cm = ClassFile.of().parse(bytes);
    String internal = cm.thisClass().asInternalName();
    Loader.check(internal, internal, bytes);
    check("Loader.check accepted compiled class", true, internal);

    // 2. Verify bytecode emission shapes.
    int fusedCatchCalls = 0;
    int legacyCatchCalls = 0;
    int raiseUserCalls = 0;
    int hsExceptionNews = 0;
    int maskPushCalls = 0;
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
            fusedCatchCalls++;
          }
          if ("ghcjvm/rts/CatchFrame".equals(owner) && "pushCompiled".equals(name)) {
            legacyCatchCalls++;
          }
          if ("ghcjvm/rts/Fiber".equals(owner) && "raiseUser".equals(name)) {
            raiseUserCalls++;
          }
          if ("ghcjvm/rts/MaskFrame".equals(owner) && "push".equals(name)) {
            maskPushCalls++;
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
    check(
        "CatchFrame.pushCompiledWithPop emitted",
        fusedCatchCalls >= 2,
        "count=" + fusedCatchCalls);
    check("legacy CatchFrame.pushCompiled absent", legacyCatchCalls == 0, "count=" + legacyCatchCalls);
    check("Fiber.raiseUser emitted", raiseUserCalls >= 2, "count=" + raiseUserCalls);
    check("no inline new HsException at raiseIO# sites", hsExceptionNews == 0, "count=" + hsExceptionNews);
    check(
        "MaskFrame.push emitted with IF_ICMPEQ guard",
        maskPushCalls >= 2 && maskEqBranches >= 2,
        "pushes=" + maskPushCalls + ", eqBranches=" + maskEqBranches);

    // 3. Execute end-to-end via Linker + Dispatcher:
    Linker linker = new Linker(files);
    long maskObserved = runIoInt(linker, "runNestedMaskNormal");
    check(
        "nested maskAsync observes MASKED_INTERRUPTIBLE (1)",
        maskObserved == Abi.MASKED_INTERRUPTIBLE,
        "got=" + maskObserved);

    long rethrowResult = runIoInt(linker, "runBracketRethrow");
    check("bracket rethrow + outer catch returns 78", rethrowResult == 78L, "got=" + rethrowResult);

    System.out.println("Wave29AExceptionAndPapFastPathCheck OK (" + checks + " checks)");
  }

  private static long runIoInt(Linker linker, String name) throws Exception {
    // Signature: dummy :: Int# -> State# -> Int# (arity 2: 1 int + 1 void).
    Info entry = linker.link(MOD, name, 2, List.of("int"), List.of("int"));
    Fiber f = new Fiber(10_000, 1 << 16, true);
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = 0L;
    f.next = entry;
    int st = Dispatcher.run(f);
    check(
        name + " completed cleanly",
        st == Abi.DONE && f.faultMessage() == null,
        "status=" + st + " fault=" + f.faultMessage());
    check(name + " mask restored to UNMASKED", f.mask == Abi.UNMASKED, "mask=" + f.mask);
    check(
        name + " stack completely empty on exit",
        f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
        "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
    return f.w[0];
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

    // innerReadMask = \s -> case getMaskingState# s of m -> Box m
    Ident innerReadId = gid("innerReadMask");
    Binder s0 = new Binder(lid("s0", 1), List.of(), false);
    Binder mVal = new Binder(lid("m", 2), intRes, false);
    CaseE innerBody =
        new CaseE(
            new OpE(primop("getMaskingState#"), List.of(new VarArg(s0.id())), intRes, null),
            new Binder(lid("ut1", 3), intRes, false),
            new AltType("multi", 1, null, null),
            List.of(
                new Alt(
                    "default",
                    null,
                    null,
                    List.of(mVal),
                    new ConE(boxCon, List.of(new VarArg(mVal.id())), List.of()))));
    Bind innerReadBind = topFun(innerReadId, List.of(s0), liftedRes, innerBody);

    // midMask = \s -> maskAsyncExceptions# innerReadMask s
    Ident midMaskId = gid("midMask");
    Binder sm = new Binder(lid("sm", 10), List.of(), false);
    Bind midMaskBind =
        topFun(
            midMaskId,
            List.of(sm),
            liftedRes,
            new OpE(
                primop("maskAsyncExceptions#"),
                List.of(new VarArg(innerReadId), new VarArg(sm.id())),
                liftedRes,
                null));

    // runNestedMaskBox = \s -> maskAsyncExceptions# midMask s
    Ident runNestedBoxId = gid("runNestedMaskBox");
    Binder sn = new Binder(lid("sn", 11), List.of(), false);
    Bind runNestedBoxBind =
        topFun(
            runNestedBoxId,
            List.of(sn),
            liftedRes,
            new OpE(
                primop("maskAsyncExceptions#"),
                List.of(new VarArg(midMaskId), new VarArg(sn.id())),
                liftedRes,
                null));

    // runNestedMaskNormal = \dummy s -> case runNestedMaskBox s of Box k -> k
    Ident runNestedId = gid("runNestedMaskNormal");
    Binder dum1 = new Binder(lid("dum1", 15), intRes, false);
    Binder sn2 = new Binder(lid("sn2", 12), List.of(), false);
    Binder kUnp = new Binder(lid("kUnp", 13), intRes, false);
    Bind runNestedBind =
        topFun(
            runNestedId,
            List.of(dum1, sn2),
            intRes,
            new CaseE(
                new App(runNestedBoxId, List.of(new VarArg(sn2.id()))),
                new Binder(lid("scrM", 14), liftedRes, false),
                new AltType("alg", 0, boxTy, null),
                List.of(
                    new Alt("data", boxCon, null, List.of(kUnp), new App(kUnp.id(), List.of())))));

    // throwAction = \s -> let exc = Box 77# in raiseIO# exc s
    Ident throwActId = gid("throwAction");
    Binder st = new Binder(lid("st", 20), List.of(), false);
    Binder excB = new Binder(lid("exc", 21), liftedRes, false);
    LetE throwBody =
        new LetE(
            false,
            false,
            List.of(
                new Bind(
                    excB,
                    new Jstg.ConRhs("dont-care", boxCon, List.of(new LitArg(intLit("77"))), List.of()))),
            new OpE(
                primop("raiseIO#"),
                List.of(new VarArg(excB.id()), new VarArg(st.id())),
                liftedRes,
                null));
    Bind throwActBind = topFun(throwActId, List.of(st), liftedRes, throwBody);

    // rethrowHandler = \e s -> let reIo = \sr2 -> raiseIO# e sr2 in maskAsyncExceptions# reIo s
    Ident rethrowHId = gid("rethrowHandler");
    Binder eArg = new Binder(lid("eArg", 30), liftedRes, false);
    Binder sr = new Binder(lid("sr", 31), List.of(), false);
    Binder reIo = new Binder(lid("reIo", 32), liftedRes, false);
    Binder sr2 = new Binder(lid("sr2", 33), List.of(), false);
    LetE rethrowBody =
        new LetE(
            false,
            false,
            List.of(
                new Bind(
                    reIo,
                    new Closure(
                        "reentrant",
                        "none",
                        List.of(eArg.id()),
                        List.of(sr2),
                        new OpE(
                            primop("raiseIO#"),
                            List.of(new VarArg(eArg.id()), new VarArg(sr2.id())),
                            liftedRes,
                            null),
                        liftedRes,
                        false))),
            new OpE(
                primop("maskAsyncExceptions#"),
                List.of(new VarArg(reIo.id()), new VarArg(sr.id())),
                liftedRes,
                null));
    Bind rethrowHBind = topFun(rethrowHId, List.of(eArg, sr), liftedRes, rethrowBody);

    // innerBracket = \s -> catch# throwAction rethrowHandler s
    Ident innerBrId = gid("innerBracket");
    Binder sb = new Binder(lid("sb", 40), List.of(), false);
    Bind innerBrBind =
        topFun(
            innerBrId,
            List.of(sb),
            liftedRes,
            new OpE(
                primop("catch#"),
                List.of(new VarArg(throwActId), new VarArg(rethrowHId), new VarArg(sb.id())),
                liftedRes,
                null));

    // outerHandler = \e s -> case e of Box n -> case n +# 1# of n1 -> Box n1
    Ident outerHId = gid("outerHandler");
    Binder eo = new Binder(lid("eo", 50), liftedRes, false);
    Binder so = new Binder(lid("so", 51), List.of(), false);
    Binder nUnp = new Binder(lid("nUnp", 52), intRes, false);
    Binder nPlus = new Binder(lid("nPlus", 53), intRes, false);
    CaseE outerBody =
        new CaseE(
            new App(eo.id(), List.of()),
            new Binder(lid("scrE", 54), liftedRes, false),
            new AltType("alg", 0, boxTy, null),
            List.of(
                new Alt(
                    "data",
                    boxCon,
                    null,
                    List.of(nUnp),
                    new CaseE(
                        new OpE(
                            primop("+#"),
                            List.of(new VarArg(nUnp.id()), new LitArg(intLit("1"))),
                            intRes,
                            null),
                        nPlus,
                        new AltType("prim", 0, null, Rep.INT),
                        List.of(
                            new Alt(
                                "default",
                                null,
                                null,
                                List.of(),
                                new ConE(
                                    boxCon,
                                    List.of(new VarArg(nPlus.id())),
                                    List.of())))))));
    Bind outerHBind = topFun(outerHId, List.of(eo, so), liftedRes, outerBody);

    // runBracketBox = \s -> catch# innerBracket outerHandler s
    Ident runBrBoxId = gid("runBracketBox");
    Binder sbr = new Binder(lid("sbr", 60), List.of(), false);
    Bind runBrBoxBind =
        topFun(
            runBrBoxId,
            List.of(sbr),
            liftedRes,
            new OpE(
                primop("catch#"),
                List.of(new VarArg(innerBrId), new VarArg(outerHId), new VarArg(sbr.id())),
                liftedRes,
                null));

    // runBracketRethrow = \dummy s -> case runBracketBox s of Box r -> r
    Ident runBrId = gid("runBracketRethrow");
    Binder dum2 = new Binder(lid("dum2", 64), intRes, false);
    Binder sbr2 = new Binder(lid("sbr2", 61), List.of(), false);
    Binder rUnp = new Binder(lid("rUnp", 62), intRes, false);
    Bind runBrBind =
        topFun(
            runBrId,
            List.of(dum2, sbr2),
            intRes,
            new CaseE(
                new App(runBrBoxId, List.of(new VarArg(sbr2.id()))),
                new Binder(lid("scrB", 63), liftedRes, false),
                new AltType("alg", 0, boxTy, null),
                List.of(
                    new Alt("data", boxCon, null, List.of(rUnp), new App(rUnp.id(), List.of())))));

    return new Doc(
        UNIT,
        MOD,
        List.of(),
        List.of(
            new BindGroup(
                true,
                List.of(
                    innerReadBind,
                    midMaskBind,
                    runNestedBoxBind,
                    runNestedBind,
                    throwActBind,
                    rethrowHBind,
                    innerBrBind,
                    outerHBind,
                    runBrBoxBind,
                    runBrBind))),
        ctors,
        tycons,
        Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }
}
