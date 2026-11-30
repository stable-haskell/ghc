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
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Capability;
import ghcjvm.rts.Con;
import ghcjvm.rts.ContinueResume;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.MVar;
import ghcjvm.rts.MVarPutResume;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 29AP check: non-blocking {@code takeMVar#} / {@code putMVar#} /
 * {@code readMVar#} / {@code tryTakeMVar#} inline continuation fast path.
 *
 * <p>Work-order finding (verified against {@code MVarFamily} emission and the
 * {@code MVar} RTS gates, both read-only here): the uncontended path is
 * already straight-line — the synchronous probes ({@code tryTakeSyncFast} /
 * {@code tryReadSyncFast} / {@code tryPutSyncFast}, plus the un-staged
 * {@code tryPutDirect} behind {@code tryPutMVar#}) run before any return
 * frame is pushed, stage nothing through the {@code f.r} / {@code f.w}
 * banks, install no resume, and deliver the continuation inline with no
 * dispatcher exit. A miss (empty take/read, full put, checking fiber,
 * pending async, or spent fuel) falls into the exact slow path, which parks
 * with {@link Abi#BLOCK} under the installed {@link ContinueResume} /
 * {@code MVarPutResume} frame and re-wakes exactly. There is no remaining
 * avoidable frame push, closure allocation, or dispatcher bounce on these
 * paths: the slow-path frame order (push before the RTS call) is load-bearing
 * because {@code MVar.take}/{@code read}/{@code put} park without
 * synthesising a resume point.
 *
 * <p>This check locks that contract in place:
 * <ul>
 *   <li>Tail direct emission of {@code takeMVar#} / {@code readMVar#} /
 *       {@code putMVar#} carries the sync probe plus the slow
 *       {@code MVar.take}/{@code read}/{@code put} arm with its
 *       {@code BLOCK} exit, verifies cleanly, and executes inline
 *       (single status return, no frame left on the explicit stack).</li>
 *   <li>Small-continuation {@code takeMVar#}-then-{@code putMVar#} programs
 *       (the GHC {@code -O1} inlined {@code modifyMVar_} core) and a
 *       {@code readMVar#} program emit both probes, stay {@link Loader}-clean,
 *       round-trip values, and park/wake with parity. The raw Tail probes
 *       additionally prove the small-continuation path carries no
 *       bounded-tail machinery.</li>
 *   <li>Fuel exhaustion stays safe: the sync gate refuses at zero fuel, the
 *       dispatcher converts the boundary to {@link Abi#YIELD}, and the
 *       program still reaches {@link Abi#DONE} with identical state.</li>
 *   <li>{@code tryTakeMVar#} / {@code tryReadMVar#} never park: a bounded
 *       empty-cell spin observes {@link Abi#CONTINUE} on every poll.</li>
 * </ul>
 */
public final class Wave29APMVarCodegenInlineCheck {
  private Wave29APMVarCodegenInlineCheck() {}

  private static int passed;
  private static final List<String> FAILURES = new ArrayList<>();
  private static final String UNIT = "u";
  private static final String MOD = "W29APMVar";
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> UNLIFTED = List.of(Rep.UNLIFTED);

  private static final boolean FAST = Boolean.getBoolean("ghcjvm.allowUserFfi")
      || Boolean.getBoolean("ghcjvm.fastRuntime");

  private static final MVarFamily MVAR_FAMILY = new MVarFamily();
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_MVAR = ClassDesc.of("ghcjvm.rts.MVar");

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------ JSTG builders

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident gId(String name) {
    return gid(UNIT, MOD, name);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, 0);
  }

  private static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    return new Ident(Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static Ident tyconId(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    return new Ident(Json.render(m), "tycon", unit, module, "t", name, null, -1);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder voidBinder(Ident id) {
    return new Binder(id, List.of(), false);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Ident mkSoloCon() {
    return conIdent("ghc-internal", "GHC.Internal.Types", "MkSolo#");
  }

  private static Ident unitTupleCon() {
    return conIdent("ghc-internal", "GHC.Internal.Prim", "(##)");
  }

  private static Map<String, Constructor> ctors() {
    Map<String, Constructor> out = new LinkedHashMap<>();
    Ident boxCon = conIdent(UNIT, MOD, "LBox");
    Ident boxTy = tyconId(UNIT, MOD, "LBoxT");
    Constructor box = new Constructor(boxCon, boxTy, 1, 1, List.of(Rep.INT), null);
    out.put(box.id().key(), box);
    Constructor solo = new Constructor(mkSoloCon(), boxTy, 1, 1, List.of(Rep.LIFTED), "tuple");
    out.put(solo.id().key(), solo);
    Constructor unit = new Constructor(unitTupleCon(), boxTy, 1, 0, List.of(), "tuple");
    out.put(unit.id().key(), unit);
    return out;
  }

  private static Map<String, TyConEntry> tycons() {
    Map<String, TyConEntry> out = new LinkedHashMap<>();
    Ident boxTy = tyconId(UNIT, MOD, "LBoxT");
    Ident boxCon = conIdent(UNIT, MOD, "LBox");
    out.put(boxTy.key(), new TyConEntry(boxTy, List.of(boxCon), List.of(1)));
    return out;
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Ident voidTok() {
    return gid("ghc-internal", "GHC.Internal.Prim", "void#");
  }

  private record Prog(Map<String, byte[]> files, byte[] classBytes) {}

  private static Prog compile(String tag, List<Bind> binds) throws Exception {
    Ident vt = voidTok();
    Map<String, External> externals = Map.of(vt.key(),
        new External(vt, 0, "other", "other", List.of(), false));
    Doc doc = new Doc(UNIT, MOD, List.of(),
        new ArrayList<Item>(List.of(new BindGroup(false, binds))),
        ctors(), tycons(), externals,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
    Path dir = Files.createTempDirectory("w29ap-" + tag);
    Path path = dir.resolve(MOD + ".jstg.json");
    Files.writeString(path, Writer.write(doc));
    Map<String, byte[]> files = Main.compile(List.of(path));
    byte[] bytes = null;
    String name = null;
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (e.getKey().endsWith(".class") && e.getKey().contains(MOD)) {
        if (bytes == null || e.getValue().length > bytes.length) {
          bytes = e.getValue();
          name = e.getKey();
        }
      }
    }
    if (bytes == null) {
      throw new IllegalStateException("no class in " + files.keySet());
    }
    String clsName = name.substring(0, name.length() - ".class".length());
    try {
      Loader.check(clsName, clsName, bytes);
      check("w29ap[" + tag + "]: Loader.check passes", true, "");
    } catch (Loader.Rejected r) {
      check("w29ap[" + tag + "]: Loader.check passes", false, String.valueOf(r));
    }
    return new Prog(files, bytes);
  }

  /**
   * Wave 44 verified-window miss entries: a probed miss enters the slow path
   * through {@code takeMiss}/{@code putMiss}/{@code readMiss} (the exact same
   * slow take/put/read legs, minus the redundant pre-lock claim the inline
   * probe already ruled out) instead of the full {@code take}/{@code put}/
   * {@code read} entry. Every site below is probed, so the slow arm may carry
   * either entry name; the pin is that the slow arm is kept, with park/wake
   * behavior proven by the round-trip legs.
   */
  private static int countSlowArm(byte[] bytes, String base) throws Exception {
    return countInvokes(bytes, "ghcjvm/rts/MVar", base)
        + countInvokes(bytes, "ghcjvm/rts/MVar", base + "Miss");
  }

  private static int countInvokes(byte[] bytes, String owner, String name) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(owner)
            && inv.method().name().stringValue().equals(name)) {
          n++;
        }
      }
    }
    return n;
  }

  /**
   * The GHC {@code -O1} inlined {@code modifyMVar_} core:
   * take, hand the value straight back to put, return it.
   * The take continuation is tiny (one nested blocking op), so the
   * small-continuation inline probe path applies: the probe duplicates the
   * small continuation inline with no frame, bank, or resume traffic.
   */
  private static Bind buildTakePut(String name) {
    Ident mv = lid(name + "_mv");
    Ident s = lid(name + "_s");
    Ident vt = voidTok();
    Ident v = lid(name + "_v");
    Expr putStep = new CaseE(
        new OpE(primop("putMVar#"), List.of(new VarArg(mv), new VarArg(v), new VarArg(vt)),
            List.of(), null),
        localBinder(lid(name + "_d0"), List.of()), new AltType("multi", 0, null, null),
        List.of(new Alt("data", unitTupleCon(), null, List.of(), new App(v, List.of()))));
    Expr body = new CaseE(
        new OpE(primop("takeMVar#"), List.of(new VarArg(mv), new VarArg(vt)), LIFTED, null),
        localBinder(lid(name + "_d1"), LIFTED), new AltType("multi", 1, null, null),
        List.of(new Alt("data", mkSoloCon(), null, List.of(localBinder(v, LIFTED)), putStep)));
    return fun(gId(name),
        List.of(localBinder(mv, UNLIFTED), voidBinder(s)),
        LIFTED, body);
  }

  /** Read-only peek: {@code readMVar#} then return the value. */
  private static Bind buildRead(String name) {
    Ident mv = lid(name + "_mv");
    Ident s = lid(name + "_s");
    Ident vt = voidTok();
    Ident v = lid(name + "_v");
    Expr body = new CaseE(
        new OpE(primop("readMVar#"), List.of(new VarArg(mv), new VarArg(vt)), LIFTED, null),
        localBinder(lid(name + "_d1"), LIFTED), new AltType("multi", 1, null, null),
        List.of(new Alt("data", mkSoloCon(), null, List.of(localBinder(v, LIFTED)),
            new App(v, List.of()))));
    return fun(gId(name),
        List.of(localBinder(mv, UNLIFTED), voidBinder(s)),
        LIFTED, body);
  }

  /**
   * Put-first shape: put the argument, then return it. Exercises the
   * empty-cell fast hit and the full-cell park from real code.
   */
  private static Bind buildPutFirst(String name) {
    Ident mv = lid(name + "_mv");
    Ident v = lid(name + "_v");
    Ident s = lid(name + "_s");
    Ident vt = voidTok();
    Expr body = new CaseE(
        new OpE(primop("putMVar#"), List.of(new VarArg(mv), new VarArg(v), new VarArg(vt)),
            List.of(), null),
        localBinder(lid(name + "_d0"), List.of()), new AltType("multi", 0, null, null),
        List.of(new Alt("data", unitTupleCon(), null, List.of(), new App(v, List.of()))));
    return fun(gId(name),
        List.of(localBinder(mv, UNLIFTED), localBinder(v, LIFTED), voidBinder(s)),
        LIFTED, body);
  }

  private static Con.W1 boxVal(long v) {
    return new Con.W1(Info.constructor("LBox", 1, new byte[] {Abi.REP_INT}), v);
  }

  private static MVar fullMVar(Object v) {
    MVar mv = new MVar();
    Fiber putter = new Fiber(10_000, 1 << 16, false);
    putter.r[1] = v;
    if (mv.put(putter) != Abi.CONTINUE) {
      throw new IllegalStateException("setup MVar.put failed");
    }
    return mv;
  }

  private static Object pollTake(MVar mv) {
    Fiber probe = new Fiber(10_000, 1 << 16, false);
    mv.tryTake(probe);
    return probe.w[0] == 1L ? probe.r[0] : null;
  }

  private static Fiber mountedFiber(Scheduler sched, Capability cap, boolean checking) {
    Fiber f = new Fiber(50_000, 1 << 18, checking);
    f.scheduler = sched;
    f.capId = 0;
    f.mountedCap = cap;
    return f;
  }

  private static int pump(Fiber f) {
    int st = Dispatcher.run(f);
    while (st == Abi.YIELD) {
      st = Dispatcher.run(f);
    }
    return st;
  }

  // ------------------------------------------------------- direct-Tail probes

  private static Ident directLocal(String name, int ordinal) {
    return new Ident(name, "value", null, null, "var", name, null, ordinal);
  }

  private static final Ident MV = directLocal("mv", 0);
  private static final Ident STATE = directLocal("state", 1);
  private static final Ident VAL = directLocal("val", 2);

  private static Codegen codegen(String name) throws Admission.Inconsistent {
    Doc doc = new Doc("w29ap-test", name, List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  private static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    java.lang.reflect.Field field = Codegen.class.getDeclaredField("ctx");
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

  private static OpE takeOp() {
    return new OpE(primop("takeMVar#"), List.of(new VarArg(MV), new VarArg(STATE)), LIFTED,
        null);
  }

  private static OpE readOp() {
    return new OpE(primop("readMVar#"), List.of(new VarArg(MV), new VarArg(STATE)), LIFTED,
        null);
  }

  private static OpE putOp() {
    return new OpE(primop("putMVar#"),
        List.of(new VarArg(MV), new VarArg(VAL), new VarArg(STATE)), List.of(), null);
  }

  /**
   * Emit one blocking primop with a Tail continuation into a standalone
   * static method {@code (int, Object, Fiber, Object, Object)} (slots 0..3;
   * the MVar arrives in slot 2, the put value in slot 3). Take/read ignore
   * slot 3.
   */
  private static byte[] emitDirectTail(String opName, OpE op, Ident... refs) throws Exception {
    String tag = opName.replace("#", "");
    Codegen cg = codegen("W29AP" + tag);
    CodegenCtx ctx = context(cg);
    MethodTypeDesc descriptor = MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_Object,
        CD_FIBER, ConstantDescs.CD_Object, ConstantDescs.CD_Object);
    return ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.W29AP" + tag + "Probe"),
        clb -> clb.withMethodBody("run", descriptor, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> {
              try {
                MVAR_FAMILY.handlers().get(opName).lower(op,
                    new Codegen.Tail(), tailMethod(cg, cb, refs), ctx);
              } catch (Codegen.Failure failure) {
                throw new IllegalStateException(failure);
              }
            }));
  }

  private static List<java.lang.classfile.Instruction> instructions(byte[] bytes) {
    return ClassFile.of().parse(bytes).methods().stream()
        .flatMap(method -> method.code().stream())
        .flatMap(code -> code.elementStream())
        .filter(java.lang.classfile.Instruction.class::isInstance)
        .map(java.lang.classfile.Instruction.class::cast).toList();
  }

  private static List<InvokeInstruction> virtualCalls(List<java.lang.classfile.Instruction> code,
      String owner, String name) {
    return code.stream()
        .filter(InvokeInstruction.class::isInstance).map(InvokeInstruction.class::cast)
        .filter(call -> call.opcode() == Opcode.INVOKEVIRTUAL
            && call.method().owner().asInternalName().equals(owner)
            && call.method().name().stringValue().equals(name))
        .toList();
  }

  private static int runDirect(byte[] bytes, Fiber f, Object mvar, Object value)
      throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    MethodHandle run = lookup.findStatic(lookup.lookupClass(), "run",
        MethodType.methodType(int.class, Object.class, Fiber.class, Object.class, Object.class));
    return (int) run.invokeExact(new Object(), f, mvar, value);
  }

  /**
   * Direct Tail emission + inline execution for take/read/put. The MVar
   * arrives in slot 2, the put value in slot 3 (ignored by take/read).
   * A non-blocking hit executes inline: one status return, explicit stack
   * depth unchanged, value delivered. The slow path (gate miss) installs
   * the ContinueResume frame in f.next; the fast hit leaves f.next alone.
   */
  private static void directTail(String opName, OpE op, String probe, String slow,
      boolean hasValue, Ident[] refs, MVar mv, Object value, Object payload) {
    try {
      byte[] bytes = emitDirectTail(opName, op, refs);
      check("w29ap: " + opName + " Tail emission verifies", ClassFile.of().verify(bytes).isEmpty(),
          "verify");
      List<java.lang.classfile.Instruction> code = instructions(bytes);
      check("w29ap: " + opName + " Tail emits " + probe,
          virtualCalls(code, "ghcjvm/rts/MVar", probe).size() == 1, probe);
      check("w29ap: " + opName + " Tail keeps slow " + slow,
          virtualCalls(code, "ghcjvm/rts/MVar", slow).size()
              + virtualCalls(code, "ghcjvm/rts/MVar", slow + "Miss").size() == 1,
          slow);
      check("w29ap: " + opName + " Tail uses no bounded-tail resume",
          virtualCalls(code, "ghcjvm/rts/Fiber", "tryEnterBoundedTail").isEmpty(),
          "bounded tail in Tail path");
      Fiber f = new Fiber(50_000, 1 << 16, false);
      Info beforeNext = Stop.frame(0, 1);
      f.next = beforeNext;
      int depthBefore = f.stackDepthRefs();
      int st = runDirect(bytes, f, mv, value);
      check("w29ap: " + opName + " Tail hit returns without blocking", st == Abi.RETURN,
          "st=" + st);
      if (hasValue) {
        check("w29ap: " + opName + " Tail hit delivers payload",
            payload.equals(f.r[0]), "r0=" + f.r[0]);
        if (opName.equals("takeMVar#")) {
          check("w29ap: takeMVar# Tail hit consumes the cell", mv.isEmpty(), "cell full");
        } else {
          check("w29ap: readMVar# Tail hit keeps the cell full", mv.isFull(), "cell empty");
        }
      } else {
        check("w29ap: " + opName + " Tail hit fills the cell",
            value.equals(pollTake(mv)), "cell");
      }
      check("w29ap: " + opName + " Tail hit pushes no frame",
          f.stackDepthRefs() == depthBefore, "depth=" + f.stackDepthRefs());
      if (FAST) {
        check("w29ap: " + opName + " Tail hit installs no resume (fast=" + FAST + ")",
            f.next == beforeNext, "next=" + f.next);
      } else if (opName.equals("putMVar#")) {
        // Put parks under the explicit pending MVar/value resume, never
        // ContinueResume (MVarFamily: the slow path installs
        // MVarPutResume.frame() for put, ContinueResume for take/read).
        check("w29ap: putMVar# Tail slow path installs MVarPutResume (fast=" + FAST + ")",
            f.next == MVarPutResume.frame(), "next=" + f.next);
      } else {
        check("w29ap: " + opName + " Tail slow path installs ContinueResume (fast=" + FAST
            + ")", ContinueResume.isContinueResume(f.next), "next=" + f.next);
      }
    } catch (Throwable t) {
      check("w29ap: directTail " + opName, false, String.valueOf(t));
    }
  }

  private static void directTails() {
    Object takePayload = "w29ap-take";
    directTail("takeMVar#", takeOp(), "tryTakeSyncFast", "take", true, new Ident[] {MV},
        fullMVar(takePayload), null, takePayload);
    Object readPayload = "w29ap-read";
    directTail("readMVar#", readOp(), "tryReadSyncFast", "read", true, new Ident[] {MV},
        fullMVar(readPayload), null, readPayload);
    directTail("putMVar#", putOp(), "tryPutSyncFast", "put", false, new Ident[] {MV, VAL},
        new MVar(), "w29ap-put", null);
  }

  // ------------------------------------------------------- Test 1: emission

  private static Prog chainProg;
  private static Prog readProg;
  private static Prog putProg;

  private static void emission() {
    try {
      chainProg = compile("takePut", List.of(buildTakePut("takePut")));
      byte[] chain = chainProg.classBytes();
      check("w29ap: takePut emits tryTakeSyncFast", countInvokes(chain, "ghcjvm/rts/MVar",
          "tryTakeSyncFast") >= 1, "probe");
      check("w29ap: takePut emits tryPutSyncFast", countInvokes(chain, "ghcjvm/rts/MVar",
          "tryPutSyncFast") >= 1, "probe");
      check("w29ap: takePut keeps slow take", countSlowArm(chain, "take") >= 1, "take");
      check("w29ap: takePut keeps slow put", countSlowArm(chain, "put") >= 1, "put");
      // The take and put probes both fire inline in the one small program:
      // the modifyMVar_ core never leaves the uncontended path to the
      // dispatcher on a hit. (Bounded-tail exclusion is asserted on the
      // raw Tail probes below, where the handler emission is exact.)
      readProg = compile("readOnly", List.of(buildRead("readOnly")));
      byte[] read = readProg.classBytes();
      check("w29ap: readOnly emits tryReadSyncFast", countInvokes(read, "ghcjvm/rts/MVar",
          "tryReadSyncFast") >= 1, "probe");
      check("w29ap: readOnly keeps slow read", countSlowArm(read, "read") >= 1, "read");
      putProg = compile("putFirst", List.of(buildPutFirst("putFirst")));
      byte[] put = putProg.classBytes();
      check("w29ap: putFirst emits tryPutSyncFast", countInvokes(put, "ghcjvm/rts/MVar",
          "tryPutSyncFast") >= 1, "probe");
      check("w29ap: putFirst keeps slow put", countSlowArm(put, "put") >= 1, "put");
    } catch (Throwable t) {
      check("w29ap: emission", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- Test 2: round-trips

  private static void takePutRoundTrip() {
    try {
      Linker linker = new Linker(chainProg.files());
      Info entry = linker.link(MOD, "takePut", 2, List.of("unlifted"), List.of("lifted"));
      for (boolean checking : new boolean[] {false, true}) {
        Scheduler sched = new Scheduler(1);
        Capability cap = sched.caps.get(0);
        cap.tailBudget = Capability.TAIL_BUDGET;
        MVar mv = fullMVar(boxVal(41));
        Fiber f = mountedFiber(sched, cap, checking);
        f.pushInfo(Stop.frame(0, 1));
        f.r[0] = mv;
        f.next = entry;
        int st = pump(f);
        check("w29ap: takePut hit checking=" + checking + " returns 41",
            st == Abi.DONE && f.r[0] instanceof Con.W1 w && w.w0 == 41L,
            "st=" + st + " r0=" + f.r[0] + " fault=" + f.faultMessage());
        check("w29ap: takePut checking=" + checking + " puts the value back",
            pollTake(mv) instanceof Con.W1 w3 && w3.w0 == 41L, "cell");
        check("w29ap: takePut checking=" + checking + " restores budget and stack",
            cap.tailBudget == Capability.TAIL_BUDGET
                && f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
            "tailBudget=" + cap.tailBudget);
      }
      // Read-only program: full cell reads without consuming.
      Linker readLinker = new Linker(readProg.files());
      Info readEntry = readLinker.link(MOD, "readOnly", 2, List.of("unlifted"),
          List.of("lifted"));
      Scheduler sched = new Scheduler(1);
      Capability cap = sched.caps.get(0);
      cap.tailBudget = Capability.TAIL_BUDGET;
      MVar mv = fullMVar(boxVal(77));
      Fiber f = mountedFiber(sched, cap, false);
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = mv;
      f.next = readEntry;
      int st = pump(f);
      check("w29ap: readOnly hit returns 77",
          st == Abi.DONE && f.r[0] instanceof Con.W1 w && w.w0 == 77L,
          "st=" + st + " r0=" + f.r[0]);
      check("w29ap: readOnly keeps the cell full",
          pollTake(mv) instanceof Con.W1 w3 && w3.w0 == 77L, "cell consumed");
      // Put-first program on an empty cell: fills it and returns the value.
      Linker putLinker = new Linker(putProg.files());
      Info putEntry = putLinker.link(MOD, "putFirst", 3, List.of("unlifted", "lifted"),
          List.of("lifted"));
      MVar empty = new MVar();
      Con.W1 payload = boxVal(9);
      Fiber g = mountedFiber(sched, cap, false);
      g.pushInfo(Stop.frame(0, 1));
      g.r[0] = empty;
      g.r[1] = payload;
      g.next = putEntry;
      int pst = pump(g);
      check("w29ap: putFirst hit returns 9",
          pst == Abi.DONE && g.r[0] instanceof Con.W1 w && w.w0 == 9L,
          "st=" + pst + " r0=" + g.r[0]);
      check("w29ap: putFirst fills the cell", pollTake(empty) == payload, "cell");
    } catch (Throwable t) {
      check("w29ap: takePutRoundTrip", false, String.valueOf(t));
    }
  }

  // ------------------------------------------ Test 3: park and wake parity

  private static void parkWake() {
    try {
      // Empty take blocks, then wakes with the put value and puts it back.
      Linker linker = new Linker(chainProg.files());
      Info entry = linker.link(MOD, "takePut", 2, List.of("unlifted"), List.of("lifted"));
      Scheduler sched = new Scheduler(1);
      Capability cap = sched.caps.get(0);
      cap.tailBudget = Capability.TAIL_BUDGET;
      MVar mv = new MVar();
      Fiber f = mountedFiber(sched, cap, false);
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = mv;
      f.next = entry;
      int blocked = pump(f);
      check("w29ap: empty takePut blocks on the cell",
          blocked == Abi.BLOCK && f.blockedOn == mv, "st=" + blocked);
      Fiber putter = new Fiber(10_000, 1 << 16, false);
      putter.r[1] = boxVal(123);
      putter.next = ContinueResume.frame();
      check("w29ap: wake put hands off", mv.put(putter) == Abi.CONTINUE, "put");
      int done = pump(f);
      check("w29ap: woken takePut returns 123",
          done == Abi.DONE && f.r[0] instanceof Con.W1 w && w.w0 == 123L,
          "st=" + done + " r0=" + f.r[0] + " fault=" + f.faultMessage());
      check("w29ap: woken takePut restores the cell to 123",
          pollTake(mv) instanceof Con.W1 w3 && w3.w0 == 123L, "cell");
      // Full put blocks, then completes after a drain.
      Linker putLinker = new Linker(putProg.files());
      Info putEntry = putLinker.link(MOD, "putFirst", 3, List.of("unlifted", "lifted"),
          List.of("lifted"));
      MVar full = fullMVar(boxVal(999));
      Fiber g = mountedFiber(sched, cap, false);
      Con.W1 payload = boxVal(7);
      g.pushInfo(Stop.frame(0, 1));
      g.r[0] = full;
      g.r[1] = payload;
      g.next = putEntry;
      int pblocked = pump(g);
      check("w29ap: full putFirst blocks on the cell",
          pblocked == Abi.BLOCK && g.blockedOn == full, "st=" + pblocked);
      check("w29ap: draining pops 999",
          pollTake(full) instanceof Con.W1 wp && wp.w0 == 999L, "drain");
      int pdone = pump(g);
      check("w29ap: unblocked putFirst returns 7",
          pdone == Abi.DONE && g.r[0] instanceof Con.W1 w && w.w0 == 7L,
          "st=" + pdone + " r0=" + g.r[0]);
      check("w29ap: unblocked putFirst fills the cell with 7",
          pollTake(full) == payload, "cell");
    } catch (Throwable t) {
      check("w29ap: parkWake", false, String.valueOf(t));
    }
  }

  // --------------------------------------------- Test 4: fuel-expiry safety

  private static void fuelExpiry() {
    try {
      Linker linker = new Linker(chainProg.files());
      Info entry = linker.link(MOD, "takePut", 2, List.of("unlifted"), List.of("lifted"));
      Scheduler sched = new Scheduler(1);
      Capability cap = sched.caps.get(0);
      cap.tailBudget = Capability.TAIL_BUDGET;
      MVar mv = fullMVar(boxVal(55));
      Fiber f = mountedFiber(sched, cap, false);
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = mv;
      f.next = entry;
      f.fuel = 0;
      long yieldsBefore = f.yields;
      int st = pump(f);
      check("w29ap: zero-fuel takePut still reaches DONE",
          st == Abi.DONE && f.r[0] instanceof Con.W1 w && w.w0 == 55L,
          "st=" + st + " r0=" + f.r[0] + " fault=" + f.faultMessage());
      check("w29ap: zero fuel yields at the boundary", f.yields > yieldsBefore,
          "yields=" + f.yields);
      check("w29ap: zero-fuel run restores cell and stack",
          pollTake(mv) instanceof Con.W1 w3 && w3.w0 == 55L
              && f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
          "cell/stack");
      // The sync gate refuses at zero fuel instead of consuming: the miss
      // leaves the fiber exactly as found (modulo fuel) for the slow path.
      MVar gate = fullMVar("gate-v");
      Fiber zf = new Fiber(50_000, 1 << 16, false);
      zf.fuel = 0;
      check("w29ap: zero-fuel tryTakeSyncFast misses", gate.tryTakeSyncFast(zf)
          == MVar.FAST_MISS && zf.fuel <= 0, "fuel=" + zf.fuel);
      Fiber zp = new Fiber(50_000, 1 << 16, false);
      zp.fuel = 0;
      check("w29ap: zero-fuel tryPutSyncFast misses",
          !gate.tryPutSyncFast(zp, "x") && zp.fuel <= 0, "fuel=" + zp.fuel);
    } catch (Throwable t) {
      check("w29ap: fuelExpiry", false, String.valueOf(t));
    }
  }

  // --------------------------------- Test 5: tryTake spin never parks

  /**
   * The {@code cancelRound} shape: a tight {@code tryTakeMVar} poll loop
   * observes {@link Abi#CONTINUE} on every poll of an empty cell (never
   * {@link Abi#BLOCK}) and exactly one hit once the cell fills.
   */
  private static void trySpin() {
    try {
      MVar m = new MVar();
      Fiber h = new Fiber(50_000, 1 << 16, false);
      boolean spunClean = true;
      for (int i = 0; i < 1000; i++) {
        int st = m.tryTake(h);
        if (st != Abi.CONTINUE || h.w[0] != 0L) {
          spunClean = false;
          break;
        }
      }
      check("w29ap: empty tryTake spins 1000x without parking", spunClean, "spin");
      Fiber fill = new Fiber(50_000, 1 << 16, false);
      fill.r[1] = "spin-v";
      check("w29ap: spin setup put", m.put(fill) == Abi.CONTINUE, "put");
      Fiber h2 = new Fiber(50_000, 1 << 16, false);
      check("w29ap: full tryTake hits CONTINUE", m.tryTake(h2) == Abi.CONTINUE, "st");
      check("w29ap: full tryTake flag+value", h2.w[0] == 1L && "spin-v".equals(h2.r[0]),
          "w0=" + h2.w[0] + " r0=" + h2.r[0]);
      // tryRead mirrors the contract and never consumes.
      MVar r = new MVar();
      Fiber rh = new Fiber(50_000, 1 << 16, false);
      boolean readClean = true;
      for (int i = 0; i < 200; i++) {
        int st = r.tryRead(rh);
        if (st != Abi.CONTINUE || rh.w[0] != 0L) {
          readClean = false;
          break;
        }
      }
      check("w29ap: empty tryRead spins 200x without parking", readClean, "spin");
      Fiber rfill = new Fiber(50_000, 1 << 16, false);
      rfill.r[1] = "read-v";
      check("w29ap: read setup put", r.put(rfill) == Abi.CONTINUE, "put");
      Fiber rh2 = new Fiber(50_000, 1 << 16, false);
      check("w29ap: full tryRead hits CONTINUE", r.tryRead(rh2) == Abi.CONTINUE, "st");
      check("w29ap: full tryRead flag+value", rh2.w[0] == 1L && "read-v".equals(rh2.r[0]),
          "w0=" + rh2.w[0] + " r0=" + rh2.r[0]);
      check("w29ap: tryRead keeps the cell full", r.isFull(), "consumed");
      // tryPutDirect: un-staged flag, no bank traffic either way.
      MVar p = new MVar();
      Fiber p0 = new Fiber(50_000, 1 << 16, false);
      check("w29ap: tryPutDirect on empty is 1", p.tryPutDirect(p0, "pv") == 1L, "flag");
      Fiber p1 = new Fiber(50_000, 1 << 16, false);
      check("w29ap: tryPutDirect on full is 0", p.tryPutDirect(p1, "other") == 0L, "flag");
      check("w29ap: tryPutDirect keeps the old value", "pv".equals(pollTake(p)), "cell");
    } catch (Throwable t) {
      check("w29ap: trySpin", false, String.valueOf(t));
    }
  }

  // ------------------------------- Test 6: sync-gate semantics, both modes

  private static void fastGate() {
    try {
      MVar full = fullMVar("gate-full");
      Fiber a = new Fiber(50_000, 1 << 16, false);
      Arrays.fill(a.r, "SENTINEL-R");
      Arrays.fill(a.w, 0x123456789abcdef0L);
      Object probe = full.tryTakeSyncFast(a);
      if (FAST) {
        check("w29ap: armed tryTakeSyncFast hits with the payload",
            "gate-full".equals(probe), String.valueOf(probe));
        check("w29ap: armed tryTakeSyncFast leaves the caller bank untouched",
            Arrays.stream(a.r).allMatch("SENTINEL-R"::equals)
                && Arrays.stream(a.w).allMatch(w -> w == 0x123456789abcdef0L),
            "bank clobbered");
      } else {
        check("w29ap: unarmed tryTakeSyncFast misses cleanly", probe == MVar.FAST_MISS,
            String.valueOf(probe));
      }
      MVar empty = new MVar();
      Fiber b = new Fiber(50_000, 1 << 16, false);
      check("w29ap: empty tryTakeSyncFast always misses",
          empty.tryTakeSyncFast(b) == MVar.FAST_MISS, "hit on empty");
      MVar pempty = new MVar();
      Fiber c = new Fiber(50_000, 1 << 16, false);
      Arrays.fill(c.r, "SENTINEL-R");
      Arrays.fill(c.w, 0x123456789abcdef0L);
      boolean putHit = pempty.tryPutSyncFast(c, "gate-put");
      if (FAST) {
        check("w29ap: armed tryPutSyncFast hits on empty", putHit, "miss");
        check("w29ap: armed tryPutSyncFast leaves the caller bank untouched",
            Arrays.stream(c.r).allMatch("SENTINEL-R"::equals)
                && Arrays.stream(c.w).allMatch(w -> w == 0x123456789abcdef0L),
            "bank clobbered");
        check("w29ap: armed tryPutSyncFast publishes", "gate-put".equals(pollTake(pempty)),
            "cell");
      } else {
        check("w29ap: unarmed tryPutSyncFast misses cleanly", !putHit, "hit unarmed");
      }
      MVar pfull = fullMVar("keep");
      Fiber d = new Fiber(50_000, 1 << 16, false);
      check("w29ap: full tryPutSyncFast always misses",
          !pfull.tryPutSyncFast(d, "other") && "keep".equals(pollTake(pfull)), "overwrite");
    } catch (Throwable t) {
      check("w29ap: fastGate", false, String.valueOf(t));
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: Wave29APMVarCodegenInlineCheck");
    }
    emission();
    directTails();
    takePutRoundTrip();
    parkWake();
    fuelExpiry();
    trySpin();
    fastGate();
    if (!FAILURES.isEmpty()) {
      System.out.println("Wave29APMVarCodegenInlineCheck: " + passed + " passed, "
          + FAILURES.size() + " failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("Wave29APMVarCodegenInlineCheck: " + passed + " passed, 0 failed");
  }
}
