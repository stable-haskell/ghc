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
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.AsyncHarness;
import ghcjvm.rts.Capability;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.MVar;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 33H Gate-1 check: zero-duplication large-continuation fast path for
 * blocking {@code takeMVar#}/{@code putMVar#}/{@code readMVar#}.
 *
 * <p>When a non-tail MVar continuation exceeds {@code fastProbeOk(k)} (more
 * than 24 AST nodes or more than 1 nested blocking MVar op — e.g.
 * {@code modifyMVar_}, {@code withMVar}, Handle locks, multi-MVar {@code do}
 * blocks), {@link MVarFamily} still emits the lock-free
 * {@code tryTakeSyncFast}/{@code tryPutSyncFast}/{@code tryReadSyncFast}
 * probe after pushing the shared return frame once, and directly resumes the
 * return block under {@code Fiber.tryEnterBoundedTail}/{@code leaveBoundedTail}
 * on a hit. On a miss (empty take, full put, checking fiber, pending async, or
 * low fuel), control falls straight into the exact existing slow path without
 * duplicating the continuation AST.
 */
public final class Wave33HMVarLargeContFastPathCheck {
  private Wave33HMVarLargeContFastPathCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static final String UNIT = "u";
  private static final String MOD = "W33HMVar";
  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> UNLIFTED = List.of(Rep.UNLIFTED);

  public static int run() {
    FAILURES.clear();
    largeTakePutReadEmissionAndHit();
    emptyTakeBlocksAndWakes();
    fullPutBlocksAndWakes();
    pendingAsyncFallsBackToSlowPath();
    zeroTailBudgetBouncesCleanly();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave33h-mvar-large-cont-fast-path-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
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
    m.put("unit", unit);
    return new Ident(Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static Ident tyconId(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", unit);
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

  private static Lit intLit(long value) {
    return new Lit("number", "int", Long.toString(value), null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Ident boxCon() {
    return conIdent(UNIT, MOD, "LBox");
  }

  private static Ident boxTy() {
    return tyconId(UNIT, MOD, "LBoxT");
  }

  private static Ident mkSoloCon() {
    return conIdent("ghc-internal", "GHC.Internal.Types", "MkSolo#");
  }

  private static Ident unitTupleCon() {
    return conIdent("ghc-internal", "GHC.Internal.Prim", "(##)");
  }

  private static Map<String, Constructor> ctors() {
    Map<String, Constructor> out = new LinkedHashMap<>();
    Constructor box = new Constructor(boxCon(), boxTy(), 1, 1, List.of(Rep.INT), null);
    out.put(box.id().key(), box);
    Constructor solo = new Constructor(mkSoloCon(), boxTy(), 1, 1, List.of(Rep.LIFTED), "tuple");
    out.put(solo.id().key(), solo);
    Constructor unit = new Constructor(unitTupleCon(), boxTy(), 1, 0, List.of(), "tuple");
    out.put(unit.id().key(), unit);
    return out;
  }

  private static Map<String, TyConEntry> tycons() {
    Map<String, TyConEntry> out = new LinkedHashMap<>();
    out.put(boxTy().key(), new TyConEntry(boxTy(), List.of(boxCon()), List.of(1)));
    return out;
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private record Prog(Map<String, byte[]> files, byte[] classBytes) {}

  private static Ident voidTok() {
    return gid("ghc-internal", "GHC.Internal.Prim", "void#");
  }

  private static Prog compile(String tag, List<Bind> binds) throws Exception {
    Ident vt = voidTok();
    Map<String, External> externals = Map.of(vt.key(),
        new External(vt, 0, "other", "other", List.of(), false));
    Doc doc = new Doc(UNIT, MOD, List.of(),
        new ArrayList<Item>(List.of(new BindGroup(false, binds))),
        ctors(), tycons(), externals,
        new Interface("dddddddddddddddddddddddddddddddd", Map.of()));
    Path dir = Files.createTempDirectory("w33h-" + tag);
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
      check("w33h[" + tag + "]: Loader.check passes", true, "");
    } catch (Loader.Rejected r) {
      check("w33h[" + tag + "]: Loader.check passes", false, String.valueOf(r));
    }
    return new Prog(files, bytes);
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
   * Build a chain of 3 nested blocking MVar ops (exceeding
   * {@code FAST_CONT_MVAR_OPS_MAX = 1} so the outer ops take Wave 33H's
   * large-continuation fast path with zero AST duplication):
   *
   * <pre>
   * run3 mv1 mv2 mv3 s =
   *   case readMVar# mv1 s of (# v1 #) ->
   *   case takeMVar# mv1 s of (# v2 #) ->
   *   case putMVar# mv2 v2 s of (##) ->
   *   case takeMVar# mv2 s of (# v3 #) ->
   *   case putMVar# mv3 v3 s of (##) ->
   *   v1
   * </pre>
   *
   * Here {@code readMVar#}, the first {@code takeMVar#}, and the first
   * {@code putMVar#} all have >= 2 nested blocking MVar ops in their
   * continuations ({@code !fastProbeOk(k)}).
   */
  private static Bind buildChain3(String name) {
    Ident mv1 = lid(name + "_mv1");
    Ident mv2 = lid(name + "_mv2");
    Ident mv3 = lid(name + "_mv3");
    Ident s = lid(name + "_s");
    Ident vt = voidTok();
    Ident v1 = lid(name + "_v1");
    Ident v2 = lid(name + "_v2");
    Ident v3 = lid(name + "_v3");
    Expr step5 = new CaseE(
        new OpE(primop("putMVar#"), List.of(new VarArg(mv3), new VarArg(v3), new VarArg(vt)),
            List.of(), null),
        localBinder(lid(name + "_d5"), List.of()), new AltType("multi", 0, null, null),
        List.of(new Alt("data", unitTupleCon(), null, List.of(), new App(v1, List.of()))));
    Expr step4 = new CaseE(
        new OpE(primop("takeMVar#"), List.of(new VarArg(mv2), new VarArg(vt)), LIFTED, null),
        localBinder(lid(name + "_d4"), LIFTED), new AltType("multi", 1, null, null),
        List.of(new Alt("data", mkSoloCon(), null, List.of(localBinder(v3, LIFTED)), step5)));
    Expr step3 = new CaseE(
        new OpE(primop("putMVar#"), List.of(new VarArg(mv2), new VarArg(v2), new VarArg(vt)),
            List.of(), null),
        localBinder(lid(name + "_d3"), List.of()), new AltType("multi", 0, null, null),
        List.of(new Alt("data", unitTupleCon(), null, List.of(), step4)));
    Expr step2 = new CaseE(
        new OpE(primop("takeMVar#"), List.of(new VarArg(mv1), new VarArg(vt)), LIFTED, null),
        localBinder(lid(name + "_d2"), LIFTED), new AltType("multi", 1, null, null),
        List.of(new Alt("data", mkSoloCon(), null, List.of(localBinder(v2, LIFTED)), step3)));
    Expr step1 = new CaseE(
        new OpE(primop("readMVar#"), List.of(new VarArg(mv1), new VarArg(vt)), LIFTED, null),
        localBinder(lid(name + "_d1"), LIFTED), new AltType("multi", 1, null, null),
        List.of(new Alt("data", mkSoloCon(), null, List.of(localBinder(v1, LIFTED)), step2)));
    return fun(gId(name),
        List.of(localBinder(mv1, UNLIFTED), localBinder(mv2, UNLIFTED),
            localBinder(mv3, UNLIFTED), voidBinder(s)),
        LIFTED, step1);
  }

  private static Con boxVal(long v) {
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

  // ------------------------------------------------------------ Test 1: hit + emission

  private static void largeTakePutReadEmissionAndHit() {
    try {
      Prog prog = compile("chain3", List.of(buildChain3("chain3")));
      byte[] bytes = prog.classBytes();
      int fastRead = countInvokes(bytes, "ghcjvm/rts/MVar", "tryReadSyncFast");
      int fastTake = countInvokes(bytes, "ghcjvm/rts/MVar", "tryTakeSyncFast");
      int fastPut = countInvokes(bytes, "ghcjvm/rts/MVar", "tryPutSyncFast");
      int btail = countInvokes(bytes, "ghcjvm/rts/Fiber", "tryEnterBoundedTail");
      int lbtail = countInvokes(bytes, "ghcjvm/rts/Fiber", "leaveBoundedTail");
      check("w33h: large-cont readMVar# emits tryReadSyncFast", fastRead >= 1,
          "fastRead=" + fastRead);
      check("w33h: large-cont takeMVar# emits tryTakeSyncFast (>=2)", fastTake >= 2,
          "fastTake=" + fastTake);
      check("w33h: large-cont putMVar# emits tryPutSyncFast (>=2)", fastPut >= 2,
          "fastPut=" + fastPut);
      check("w33h: large-cont fast hits emit tryEnterBoundedTail/leaveBoundedTail (>=3)",
          btail >= 3 && lbtail >= 3, "btail=" + btail + " lbtail=" + lbtail);

      Linker linker = new Linker(prog.files());
      Info entry = linker.link(MOD, "chain3", 4,
          List.of("unlifted", "unlifted", "unlifted"), List.of("lifted"));

      for (boolean checking : new boolean[] {false, true}) {
        Scheduler sched = new Scheduler(1);
        Capability cap = sched.caps.get(0);
        cap.tailBudget = Capability.TAIL_BUDGET;
        MVar mv1 = fullMVar(boxVal(77));
        MVar mv2 = new MVar();
        MVar mv3 = new MVar();
        Fiber f = mountedFiber(sched, cap, checking);
        f.pushInfo(Stop.frame(0, 1));
        f.r[0] = mv1;
        f.r[1] = mv2;
        f.r[2] = mv3;
        f.next = entry;
        int st = pump(f);
        check("w33h: chain3 hit checking=" + checking + " returns DONE 77",
            st == Abi.DONE && f.r[0] instanceof Con.W1 w && w.w0 == 77L,
            "st=" + st + " r0=" + f.r[0] + " fault=" + f.faultMessage());
        check("w33h: chain3 checking=" + checking + " leaves mv1/mv2 empty and mv3=77",
            pollTake(mv1) == null && pollTake(mv2) == null
                && pollTake(mv3) instanceof Con.W1 w3 && w3.w0 == 77L,
            "mv states");
        check("w33h: chain3 checking=" + checking + " restores tailBudget and empty stack",
            cap.tailBudget == Capability.TAIL_BUDGET
                && f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
            "tailBudget=" + cap.tailBudget + " depthR=" + f.stackDepthRefs());
      }
    } catch (Throwable t) {
      check("w33h: largeTakePutReadEmissionAndHit", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------------ Test 2: empty take blocks & wakes

  private static void emptyTakeBlocksAndWakes() {
    try {
      Prog prog = compile("emptyTake", List.of(buildChain3("chain3")));
      Linker linker = new Linker(prog.files());
      Info entry = linker.link(MOD, "chain3", 4,
          List.of("unlifted", "unlifted", "unlifted"), List.of("lifted"));
      Scheduler sched = new Scheduler(1);
      Capability cap = sched.caps.get(0);
      cap.tailBudget = Capability.TAIL_BUDGET;
      MVar mv1 = new MVar(); // empty -> readMVar# misses fast path and blocks
      MVar mv2 = new MVar();
      MVar mv3 = new MVar();
      Fiber f = mountedFiber(sched, cap, false);
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = mv1;
      f.r[1] = mv2;
      f.r[2] = mv3;
      f.next = entry;
      int blocked = pump(f);
      check("w33h: empty large-cont readMVar# blocks cleanly",
          blocked == Abi.BLOCK && f.blockedOn == mv1, "st=" + blocked);
      // Put value from another fiber to wake f.
      Fiber putter = new Fiber(10_000, 1 << 16, false);
      putter.r[1] = boxVal(123);
      mv1.put(putter);
      int done = pump(f);
      check("w33h: woken large-cont chain3 completes with 123",
          done == Abi.DONE && f.r[0] instanceof Con.W1 w && w.w0 == 123L,
          "st=" + done + " r0=" + f.r[0] + " fault=" + f.faultMessage());
      check("w33h: woken chain3 populates mv3=123 and restores tailBudget",
          pollTake(mv3) instanceof Con.W1 w3 && w3.w0 == 123L
              && cap.tailBudget == Capability.TAIL_BUDGET,
          "tailBudget=" + cap.tailBudget);
    } catch (Throwable t) {
      check("w33h: emptyTakeBlocksAndWakes", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------------ Test 3: full put blocks & wakes

  private static void fullPutBlocksAndWakes() {
    try {
      Prog prog = compile("fullPut", List.of(buildChain3("chain3")));
      Linker linker = new Linker(prog.files());
      Info entry = linker.link(MOD, "chain3", 4,
          List.of("unlifted", "unlifted", "unlifted"), List.of("lifted"));
      Scheduler sched = new Scheduler(1);
      Capability cap = sched.caps.get(0);
      cap.tailBudget = 64;
      MVar mv1 = fullMVar(boxVal(88));
      MVar mv2 = fullMVar(boxVal(999)); // full -> step3 putMVar# misses fast path and blocks!
      MVar mv3 = new MVar();
      Fiber f = mountedFiber(sched, cap, false);
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = mv1;
      f.r[1] = mv2;
      f.r[2] = mv3;
      f.next = entry;
      int blocked = pump(f);
      check("w33h: full large-cont putMVar# blocks cleanly after fast read+take",
          blocked == Abi.BLOCK && f.blockedOn == mv2, "st=" + blocked);
      // Take the blocking sentinel out of mv2 so f wakes and finishes.
      Object popped = pollTake(mv2);
      check("w33h: draining mv2 pops 999 and unblocks putter",
          popped instanceof Con.W1 wp && wp.w0 == 999L, String.valueOf(popped));
      int done = pump(f);
      check("w33h: unblocked large-cont putMVar# finishes with 88",
          done == Abi.DONE && f.r[0] instanceof Con.W1 w && w.w0 == 88L,
          "st=" + done + " r0=" + f.r[0] + " fault=" + f.faultMessage());
      check("w33h: mv3 receives 88",
          pollTake(mv3) instanceof Con.W1 w3 && w3.w0 == 88L, "mv3");
    } catch (Throwable t) {
      check("w33h: fullPutBlocksAndWakes", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------------ Test 4: pending async

  private static void pendingAsyncFallsBackToSlowPath() {
    try {
      Prog prog = compile("asyncPending", List.of(buildChain3("chain3")));
      Linker linker = new Linker(prog.files());
      Info entry = linker.link(MOD, "chain3", 4,
          List.of("unlifted", "unlifted", "unlifted"), List.of("lifted"));
      Scheduler sched = new Scheduler(1);
      Capability cap = sched.caps.get(0);
      cap.tailBudget = 64;
      MVar mv1 = fullMVar(boxVal(55));
      MVar mv2 = new MVar();
      MVar mv3 = new MVar();
      Fiber f = mountedFiber(sched, cap, false);
      f.asyncHarness = new AsyncHarness();
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = mv1;
      f.r[1] = mv2;
      f.r[2] = mv3;
      f.next = entry;
      // Arm a pending async exception before entering: fastSyncGate must miss
      // and yield to Dispatcher delivery rather than skipping it.
      f.asyncHarness.throwTo(f, new HsException(HsException.USER, boxVal(404)), "w33h-async");
      int st = pump(f);
      check("w33h: pending async exception is delivered (never skipped by large-cont fast path)",
          st == Abi.FAULT && f.raised != null
              && f.raised.payload() instanceof Con.W1 w && w.w0 == 404L,
          "st=" + st + " ex=" + f.raised);
    } catch (Throwable t) {
      check("w33h: pendingAsyncFallsBackToSlowPath", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------------ Test 5: zero tailBudget

  private static void zeroTailBudgetBouncesCleanly() {
    try {
      Prog prog = compile("zeroBudget", List.of(buildChain3("chain3")));
      Linker linker = new Linker(prog.files());
      Info entry = linker.link(MOD, "chain3", 4,
          List.of("unlifted", "unlifted", "unlifted"), List.of("lifted"));
      Scheduler sched = new Scheduler(1);
      Capability cap = sched.caps.get(0);
      cap.tailBudget = 0; // force tryEnterBoundedTail() == false on every fast hit!
      MVar mv1 = fullMVar(boxVal(314));
      MVar mv2 = new MVar();
      MVar mv3 = new MVar();
      Fiber f = mountedFiber(sched, cap, false);
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = mv1;
      f.r[1] = mv2;
      f.r[2] = mv3;
      f.next = entry;
      int st = pump(f);
      check("w33h: zero tailBudget bounces via Abi.RETURN and finishes with 314",
          st == Abi.DONE && f.r[0] instanceof Con.W1 w && w.w0 == 314L,
          "st=" + st + " r0=" + f.r[0]);
      check("w33h: zero tailBudget keeps mv3=314 and tailBudget=0",
          pollTake(mv3) instanceof Con.W1 w3 && w3.w0 == 314L && cap.tailBudget == 0,
          "tailBudget=" + cap.tailBudget);
    } catch (Throwable t) {
      check("w33h: zeroTailBudgetBouncesCleanly", false, String.valueOf(t));
    }
  }
}
