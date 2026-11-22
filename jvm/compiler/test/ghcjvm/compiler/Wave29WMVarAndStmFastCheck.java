// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Capability;
import ghcjvm.rts.Con;
import ghcjvm.rts.ContinueResume;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.FiberState;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.MessageBlockedIndefinitely;
import ghcjvm.rts.MVar;
import ghcjvm.rts.RtsExceptions;
import ghcjvm.rts.RtsSwitchPoints;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stm;
import ghcjvm.rts.StmTxn;
import ghcjvm.rts.Stop;
import ghcjvm.rts.TVar;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeUnit;

/**
 * Wave 29W Gate-1 check: {@code MVar} multi-cap park-hint fast path
 * ({@code putParkHinted}/{@code takeParkHinted}), {@code StmTxn} pooled-clean
 * acquire ({@code pooledClean}) and single-census single-cap commit, plus the
 * {@code TVar} watcher-census commit write.
 *
 * <p>Covers the Tier-3 kernel shapes the warm suite measures under the
 * default single-capability runtime ({@code mvar-pingpong},
 * {@code thread-ring}, {@code stm-contended-bank}) plus the
 * {@code atomic-primops-cas} control: hand-driven strict-alternation
 * ping-pong, token ring, 2-{@code TVar} bank transfers, a CAS-loop/fetch-add
 * control, async {@code throwTo} waiter cancellation, {@code orElse} +
 * {@code retry} wake, and {@code BlockedIndefinitelyOnMVar} /
 * {@code BlockedIndefinitelyOnSTM} preservation — each under both the
 * single-capability mode (default) and the multi-capability decision paths
 * (via {@code SP_SINGLE_CAPABILITY} invalidation, the same paths {@code -N4}
 * takes), plus one real compiled {@code atomically#} transfer kernel through
 * the backend with {@code Loader.check}.
 *
 * <p>Timing is report-only (never a gate): each kernel prints
 * {@code w29w-time key=<k> cap=<1|multi> mode=<on|off> probe=<fast|slow>
 * nsPerOp=<d>}. With {@code --ab} this process additionally spawns a child
 * with the opposite {@code -Dghcjvm.w29w.disable} value, matches timing
 * lines, and prints {@code w29w-speedup} ratios (off-ns / on-ns).
 *
 * <p>Run: {@code java --enable-native-access=ALL-UNNAMED
 * -Dghcjvm.fastRuntime=true -Xmx1g -cp
 * <rts>:<rts-test>:<compiler> ghcjvm.compiler.Wave29WMVarAndStmFastCheck [--ab]}.
 */
public final class Wave29WMVarAndStmFastCheck {
  private Wave29WMVarAndStmFastCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static final List<String> TIMINGS = new ArrayList<>();
  private static final String MOD = "W29WMVarStm";

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** True when the W29W fast paths are enabled in this JVM. */
  private static boolean w29wOn() {
    return !Boolean.getBoolean("ghcjvm.w29w.disable");
  }

  private static String modeTag() {
    return w29wOn() ? "on" : "off";
  }

  private static boolean fastProbes() {
    return Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");
  }

  @SuppressWarnings("unchecked")
  private static List<String> noTrace() throws Exception {
    java.lang.reflect.Field f = StmTxn.class.getDeclaredField("NO_TRACE");
    f.setAccessible(true);
    return (List<String>) f.get(null);
  }

  /** Carrier bind/unbind ({@code Scheduler#bindCarrier}/{@code #unbindCarrier}) via reflection. */
  private static void bindCarrier(Scheduler s, int cap) throws Exception {
    java.lang.reflect.Method m = Scheduler.class.getDeclaredMethod("bindCarrier", int.class);
    m.setAccessible(true);
    m.invoke(s, cap);
  }

  private static void unbindCarrier(Scheduler s, int cap) throws Exception {
    java.lang.reflect.Method m = Scheduler.class.getDeclaredMethod("unbindCarrier", int.class);
    m.setAccessible(true);
    m.invoke(s, cap);
  }

  /** Idle-service entry ({@code Scheduler#serviceIdleAllowUserFfi}) via reflection. */
  private static boolean serviceIdle(Scheduler s, Fiber root) throws Exception {
    java.lang.reflect.Method m =
        Scheduler.class.getDeclaredMethod("serviceIdleAllowUserFfi", Fiber.class);
    m.setAccessible(true);
    return (Boolean) m.invoke(s, root);
  }

  private static void weakReset() throws Exception {
    java.lang.reflect.Method m = Class.forName("ghcjvm.rts.Weak").getDeclaredMethod("resetForTest");
    m.setAccessible(true);
    m.invoke(null);
  }

  private static Fiber mounted(Scheduler sched, Capability cap) {
    Fiber f = new Fiber(50_000, 1 << 16, false);
    f.scheduler = sched;
    f.capId = 0;
    f.mountedCap = cap;
    return f;
  }

  private static void parkTakeFrame(Fiber f) {
    f.pushInfo(Stop.frame(0, 1));
    f.next = ContinueResume.frame();
  }

  private static void parkPutFrame(Fiber f) {
    f.pushInfo(Stop.frame(0, 0));
    f.next = ContinueResume.frame();
  }

  private static void drain(Scheduler s) {
    s.caps.get(0).drainInbox();
  }

  // ------------------------------------------------------------ op drivers

  /** Dispatcher entry transition: a woken (READY) fiber re-enters RUNNING. */
  private static void enterRunning(Fiber f) {
    if (f.state == FiberState.READY) {
      f.state = FiberState.RUNNING;
    }
  }

  /** Probe-first put (the compiled {@code putMVar#} shape): probe, then slow path. */
  private static int putOp(Scheduler s, Fiber f, MVar mv, Object v) {
    enterRunning(f);
    Capability cap = s.caps.get(0);
    if (fastProbes() && mv.tryPutSyncFast(f, v)) {
      drain(s);
      return Abi.CONTINUE;
    }
    f.r[1] = v;
    int st = mv.put(f);
    if (st == Abi.CONTINUE) {
      drain(s);
    }
    return st;
  }

  /**
   * Probe-first take (the compiled {@code takeMVar#} shape). Returns the
   * payload, or {@link MVar#FAST_MISS} when the fiber parked (value arrives
   * later via handoff into {@code r[0]}).
   */
  private static Object takeOp(Scheduler s, Fiber f, MVar mv) {
    enterRunning(f);
    if (fastProbes()) {
      Object o = mv.tryTakeSyncFast(f);
      if (o != MVar.FAST_MISS) {
        drain(s);
        return o;
      }
    }
    int st = mv.take(f);
    if (st == Abi.CONTINUE) {
      drain(s);
      return f.r[0];
    }
    return MVar.FAST_MISS;
  }

  // ------------------------------------------------------------ entry points

  // ------------------------------------------------------------ timing + A/B

  private static void timeOps(
      String key, String cap, String probe, int warm, int meas, Runnable op) {
    for (int i = 0; i < warm; i++) {
      op.run();
    }
    // Best-of-N with a settled heap: young-GC pauses strike samples at
    // random, so the minimum estimates steady-state cost; the median and
    // maximum are printed alongside for transparency.
    System.gc();
    try {
      Thread.sleep(100);
    } catch (InterruptedException ignored) {
    }
    int reps = 5;
    double[] samples = new double[reps];
    for (int r = 0; r < reps; r++) {
      long t0 = System.nanoTime();
      for (int i = 0; i < meas; i++) {
        op.run();
      }
      long t1 = System.nanoTime();
      samples[r] = (double) (t1 - t0) / (double) meas;
    }
    java.util.Arrays.sort(samples);
    String line =
        "w29w-time key=" + key + " cap=" + cap + " mode=" + modeTag() + " probe=" + probe
            + " nsPerOp=" + String.format("%.3f", samples[0])
            + " medNs=" + String.format("%.3f", samples[reps / 2])
            + " maxNs=" + String.format("%.3f", samples[reps - 1]);
    System.out.println(line);
    TIMINGS.add(line);
  }

  private static String timingVal(String line, String field) {
    for (String part : line.split(" ")) {
      if (part.startsWith(field + "=")) {
        return part.substring(field.length() + 1);
      }
    }
    return "";
  }

  /** Spawn the opposite-mode child and print off/on ratios for every timing key. */
  private static void abRatios() {
    boolean on = w29wOn();
    try {
      String javaBin = System.getProperty("java.home") + "/bin/java";
      String cp = System.getProperty("java.class.path");
      List<String> cmd = new ArrayList<>();
      cmd.add(javaBin);
      cmd.add("-Xmx1g");
      cmd.add("--enable-native-access=ALL-UNNAMED");
      cmd.add("-Dghcjvm.fastRuntime=" + Boolean.getBoolean("ghcjvm.fastRuntime"));
      cmd.add("-Dghcjvm.allowUserFfi=" + Boolean.getBoolean("ghcjvm.allowUserFfi"));
      cmd.add("-Dghcjvm.w29w.disable=" + (on ? "true" : "false"));
      cmd.add("-cp");
      cmd.add(cp);
      cmd.add(Wave29WMVarAndStmFastCheck.class.getName());
      cmd.add("--ab-child");
      Process p = new ProcessBuilder(cmd).redirectErrorStream(true).start();
      List<String> childLines = new ArrayList<>();
      try (java.io.BufferedReader br =
          new java.io.BufferedReader(new java.io.InputStreamReader(p.getInputStream()))) {
        String line;
        while ((line = br.readLine()) != null) {
          if (line.startsWith("w29w-time ")) {
            childLines.add(line);
          }
        }
      }
      boolean done = p.waitFor(300, TimeUnit.SECONDS);
      if (!done) {
        p.destroyForcibly();
        System.out.println("w29w-ab-unavailable: child timed out");
        return;
      }
      if (p.exitValue() != 0) {
        System.out.println("w29w-ab-unavailable: child exit=" + p.exitValue());
        return;
      }
      for (String mine : TIMINGS) {
        String key = timingVal(mine, "key");
        String cap = timingVal(mine, "cap");
        String match = null;
        for (String theirs : childLines) {
          if (timingVal(theirs, "key").equals(key) && timingVal(theirs, "cap").equals(cap)) {
            match = theirs;
            break;
          }
        }
        if (match == null) {
          System.out.println("w29w-ab-unavailable: no child line for " + key + "/" + cap);
          continue;
        }
        double myNs = Double.parseDouble(timingVal(mine, "nsPerOp"));
        double childNs = Double.parseDouble(timingVal(match, "nsPerOp"));
        double offNs = on ? childNs : myNs;
        double onNs = on ? myNs : childNs;
        double ratio = onNs > 0 ? offNs / onNs : Double.NaN;
        System.out.println(
            "w29w-speedup key=" + key + " cap=" + cap + " offNs="
                + String.format("%.3f", offNs) + " onNs=" + String.format("%.3f", onNs)
                + " ratio=" + String.format("%.3f", ratio));
      }
    } catch (Exception e) {
      System.out.println("w29w-ab-unavailable: " + e);
    }
  }

  // ------------------------------------------------------------ cap modes

  /** Fresh single- or multi-cap decision-mode scheduler. Caller must reset after. */
  private static Scheduler capScheduler(String capMode) {
    if (capMode.equals("multi")) {
      RtsSwitchPoints.invalidateSingleCapability();
    } else {
      RtsSwitchPoints.resetForTests();
    }
    return new Scheduler(1);
  }

  // ------------------------------------------------------------ compiled kernel

  private static Jstg.Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Jstg.Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Jstg.Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    return new Jstg.Ident(Json.render(m), "binding", null, null, "v", name, null, 0);
  }

  private static Jstg.Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    return new Jstg.Ident(Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static Jstg.Op primop(String name) {
    return new Jstg.Op("primop", name, null, null, null, null, null);
  }

  private static Jstg.Ident tyconId(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    return new Jstg.Ident(Json.render(m), "tycon", unit, module, "t", name, null, -1);
  }

  /** Compile and run one real {@code atomically#} transfer through the backend. */
  private static void compiledStmTransferKernel() {
    try {
      String unit = "u";
      Jstg.Ident vt = gid("ghc-internal", "GHC.Internal.Prim", "void#");
      Jstg.Ident tv1 = lid("tv1");
      Jstg.Ident tv2 = lid("tv2");
      Jstg.Ident s = lid("s");
      Jstg.Ident sa = lid("sa");
      Jstg.Ident v1 = lid("v1");
      Jstg.Ident v2 = lid("v2");
      Jstg.Ident solo = conIdent("ghc-internal", "GHC.Internal.Types", "MkSolo#");
      Jstg.Ident unitTup = conIdent("ghc-internal", "GHC.Internal.Prim", "(##)");
      List<Jstg.Rep> lifted = List.of(Jstg.Rep.LIFTED);
      List<Jstg.Rep> unlifted = List.of(Jstg.Rep.UNLIFTED);
      // runXfer = \tv1 tv2 s -> atomically# (\sa -> readTVar# tv1 >>= writeTVar# tv2 >> readTVar# tv2)
      Jstg.Expr tail =
          new Jstg.CaseE(
              new Jstg.OpE(primop("readTVar#"), List.of(new Jstg.VarArg(tv2), new Jstg.VarArg(vt)),
                  lifted, null),
              new Jstg.Binder(lid("rd2"), lifted, false), new Jstg.AltType("multi", 1, null, null),
              List.of(new Jstg.Alt("data", solo, null,
                  List.of(new Jstg.Binder(v2, lifted, false)), new Jstg.App(v2, List.of()))));
      Jstg.Expr writeThenRead =
          new Jstg.CaseE(
              new Jstg.OpE(primop("writeTVar#"),
                  List.of(new Jstg.VarArg(tv2), new Jstg.VarArg(v1), new Jstg.VarArg(vt)),
                  List.of(), null),
              new Jstg.Binder(lid("wd"), List.of(), false), new Jstg.AltType("multi", 0, null, null),
              List.of(new Jstg.Alt("data", unitTup, null, List.of(), tail)));
      Jstg.Expr actBody =
          new Jstg.CaseE(
              new Jstg.OpE(primop("readTVar#"), List.of(new Jstg.VarArg(tv1), new Jstg.VarArg(vt)),
                  lifted, null),
              new Jstg.Binder(lid("rd1"), lifted, false), new Jstg.AltType("multi", 1, null, null),
              List.of(new Jstg.Alt("data", solo, null,
                  List.of(new Jstg.Binder(v1, lifted, false)), writeThenRead)));
      Jstg.Closure actCl =
          new Jstg.Closure("reentrant", "none", List.of(tv1, tv2),
              List.of(new Jstg.Binder(sa, List.of(), false)), actBody, lifted, false);
      // Action is a let-bound closure passed to atomically# as a VarArg.
      Jstg.Ident act = lid("act");
      Jstg.Expr runBody =
          new Jstg.LetE(false, false,
              List.of(new Jstg.Bind(new Jstg.Binder(act, lifted, false), actCl)),
              new Jstg.OpE(primop("atomically#"),
                  List.of(new Jstg.VarArg(act), new Jstg.VarArg(vt)), lifted, null));
      Jstg.Ident runId = gid(unit, MOD, "runXfer");
      Jstg.Bind fun =
          new Jstg.Bind(new Jstg.Binder(runId, lifted, true),
              new Jstg.Closure("reentrant", "none", List.of(),
                  List.of(new Jstg.Binder(tv1, unlifted, false), new Jstg.Binder(tv2, unlifted, false),
                      new Jstg.Binder(s, List.of(), false)),
                  runBody, lifted, false));
      Map<String, Jstg.External> externals = Map.of(vt.key(),
          new Jstg.External(vt, 0, "other", "other", List.of(), false));
      Jstg.Ident boxCon = conIdent(unit, MOD, "LBox");
      Jstg.Ident boxTy = tyconId(unit, MOD, "LBoxT");
      Map<String, Jstg.Constructor> ctors = new LinkedHashMap<>();
      Jstg.Constructor boxC = new Jstg.Constructor(boxCon, boxTy, 1, 1, List.of(Jstg.Rep.INT), null);
      ctors.put(boxC.id().key(), boxC);
      Jstg.Constructor soloC = new Jstg.Constructor(solo, boxTy, 1, 1, List.of(Jstg.Rep.LIFTED), null);
      ctors.put(soloC.id().key(), soloC);
      Jstg.Constructor unitC = new Jstg.Constructor(unitTup, boxTy, 1, 0, List.of(), "tuple");
      ctors.put(unitC.id().key(), unitC);
      Map<String, Jstg.TyConEntry> tycons = new LinkedHashMap<>();
      tycons.put(boxTy.key(), new Jstg.TyConEntry(boxTy, List.of(boxCon), List.of(1)));
      Jstg.Doc doc =
          new Jstg.Doc(unit, MOD, List.of(),
              new ArrayList<Jstg.Item>(List.of(new Jstg.BindGroup(false, List.of(fun)))),
              ctors, tycons, externals,
              new Jstg.Interface("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", Map.of()));
      java.nio.file.Path dir = java.nio.file.Files.createTempDirectory("w29w-xfer");
      java.nio.file.Path path = dir.resolve(MOD + ".jstg.json");
      java.nio.file.Files.writeString(path, Writer.write(doc));
      Map<String, byte[]> files = Main.compile(List.of(path));
      byte[] bytes = null;
      String clsName = null;
      for (Map.Entry<String, byte[]> e : files.entrySet()) {
        if (e.getKey().endsWith(".class") && e.getKey().contains(MOD)) {
          if (bytes == null || e.getValue().length > bytes.length) {
            bytes = e.getValue();
            clsName = e.getKey().substring(0, e.getKey().length() - ".class".length());
          }
        }
      }
      boolean loaded = false;
      try {
        Loader.check(clsName, clsName, bytes);
        loaded = true;
      } catch (Loader.Rejected r) {
        check("w29w-compiled: Loader.check clean", false, String.valueOf(r));
      }
      check("w29w-compiled: Loader.check clean", loaded, "");
      if (!loaded) {
        return;
      }
      RtsSwitchPoints.resetForTests();
      try {
        Linker linker = new Linker(files);
        Info entry = linker.link(MOD, "runXfer", 3, List.of("unlifted", "unlifted"), List.of("lifted"));
        Scheduler sched = new Scheduler(1);
        Capability cap = sched.caps.get(0);
        TVar t1 = Stm.newTVar(box(41));
        TVar t2 = Stm.newTVar(box(0));
        Fiber f = new Fiber(50_000, 1 << 18, false);
        f.scheduler = sched;
        f.capId = 0;
        f.mountedCap = cap;
        f.pushInfo(Stop.frame(0, 1));
        f.r[0] = t1;
        f.r[1] = t2;
        f.next = entry;
        int st = Dispatcher.run(f);
        while (st == Abi.YIELD) {
          st = Dispatcher.run(f);
        }
        check("w29w-compiled: transfer commits 41",
            st == Abi.DONE && f.r[0] instanceof Con.W1 w && w.w0 == 41L
                && Stm.readTVarIO(t2) instanceof Con.W1 w2 && w2.w0 == 41L,
            "st=" + st + " r0=" + f.r[0] + " t2=" + Stm.readTVarIO(t2));
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    } catch (Throwable t) {
      check("w29w-compiled: transfer kernel", false, String.valueOf(t));
    }
  }

  private static Con.W1 box(long v) {
    return new Con.W1(Info.constructor("LBox", 1, new byte[] {Abi.REP_INT}), v);
  }

  // ------------------------------------------------------------ mvar-pingpong

  private static void assertTakePark(String tag, Scheduler s, Fiber f, MVar mv) {
    Object o = takeOp(s, f, mv);
    check(tag + ": take parks",
        o == MVar.FAST_MISS && f.state == FiberState.BLOCKED && f.blockedOn == mv,
        "st=" + f.state + " blockedOn=" + f.blockedOn);
  }

  private static void assertPutHandoff(
      String tag, Scheduler s, Fiber p, MVar mv, Object v, Fiber w) {
    int st = putOp(s, p, mv, v);
    check(tag + ": put hands off",
        st == Abi.CONTINUE && w.state == FiberState.READY && w.blockedOn == null
            && (w.r[0] == null ? v == null : w.r[0].equals(v)),
        "st=" + st + " wstate=" + w.state + " r0=" + w.r[0]);
  }

  /** Strict-alternation ping-pong: every transfer hands off to a parked waiter. */
  private static void mvarPingPong(String capMode) {
    Scheduler s = capScheduler(capMode);
    try {
      Capability cap = s.caps.get(0);
      MVar ma = new MVar();
      MVar mb = new MVar();
      Fiber a = mounted(s, cap);
      Fiber b = mounted(s, cap);
      Fiber seed = mounted(s, cap);
      parkTakeFrame(a);
      parkTakeFrame(b);
      String tag = "w29w-pingpong[" + capMode + "]";
      assertTakePark(tag + ":park-a", s, a, ma);
      assertTakePark(tag + ":park-b", s, b, mb);
      int v = 1000;
      check(tag + ": seed hands off",
          putOp(s, seed, ma, v) == Abi.CONTINUE && a.state == FiberState.READY
              && ((Integer) a.r[0]) == v,
          "a=" + a.state + " r0=" + a.r[0]);
      int rounds = 300;
      for (int k = 0; k < rounds; k++) {
        assertPutHandoff(tag + ":a-put", s, a, mb, v + 1, b);
        assertTakePark(tag + ":a-retake", s, a, ma);
        assertPutHandoff(tag + ":b-put", s, b, ma, v + 2, a);
        assertTakePark(tag + ":b-retake", s, b, mb);
        v += 2;
      }
      check(tag + ": exact final " + (1000 + 2 * rounds),
          v == 1000 + 2 * rounds && ((Integer) a.r[0]) == v, "v=" + v + " r0=" + a.r[0]);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------ thread-ring

  /** Token ring over K MVars: each hop hands off, each worker re-parks. */
  private static void threadRing(String capMode) {
    Scheduler s = capScheduler(capMode);
    try {
      int k = 4;
      int hops = 400;
      List<MVar> ring = new ArrayList<>();
      List<Fiber> workers = new ArrayList<>();
      for (int i = 0; i < k; i++) {
        ring.add(new MVar());
        Fiber w = mounted(s, cap0(s));
        parkTakeFrame(w);
        workers.add(w);
      }
      String tag = "w29w-ring[" + capMode + "]";
      for (int i = 0; i < k; i++) {
        assertTakePark(tag + ":park-" + i, s, workers.get(i), ring.get(i));
      }
      Fiber seed = mounted(s, cap0(s));
      int v = 500;
      check(tag + ": seed hands off",
          putOp(s, seed, ring.get(0), v) == Abi.CONTINUE
              && workers.get(0).state == FiberState.READY,
          "w0=" + workers.get(0).state);
      for (int h = 0; h < hops; h++) {
        int cur = h % k;
        int nxt = (h + 1) % k;
        assertPutHandoff(tag + ":hop-" + h, s, workers.get(cur), ring.get(nxt), v + 1,
            workers.get(nxt));
        assertTakePark(tag + ":repark-" + h, s, workers.get(cur), ring.get(cur));
        v += 1;
      }
      Fiber last = workers.get(hops % k);
      check(tag + ": exact final " + (500 + hops),
          v == 500 + hops && ((Integer) last.r[0]) == v, "v=" + v + " r0=" + last.r[0]);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static Capability cap0(Scheduler s) {
    return s.caps.get(0);
  }

  // ------------------------------------------------------------ stm-contended-bank

  /** Fixed 2-account transfers around a ring pair; funds conserved exactly. */
  private static void stmBank(String capMode) {
    Scheduler s = capScheduler(capMode);
    try {
      String tag = "w29w-bank[" + capMode + "]";
      List<String> nt = noTrace();
      Fiber f = mounted(s, cap0(s));
      TVar a = Stm.newTVar(2000);
      TVar b = Stm.newTVar(2000);
      int n = 2000;
      for (int i = 0; i < n; i++) {
        Stm.Result<?> r =
            Stm.atomicallyValue(f, nt, txn -> {
              int va = (Integer) txn.read(a);
              int vb = (Integer) txn.read(b);
              txn.write(a, va - 1);
              txn.write(b, vb + 1);
              return null;
            });
        if (r.outcome != StmTxn.Outcome.COMMITTED) {
          check(tag + ": transfer commits", false, "i=" + i + " out=" + r.outcome);
          return;
        }
      }
      check(tag + ": funds conserved",
          ((Integer) Stm.readTVarIO(a)) == 0 && ((Integer) Stm.readTVarIO(b)) == 4000,
          "a=" + Stm.readTVarIO(a) + " b=" + Stm.readTVarIO(b));
    } catch (Throwable t) {
      check("w29w-bank[" + capMode + "]: transfers", false, String.valueOf(t));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /**
   * Deterministic retry round mirroring the benchmark: a waiter parks on an
   * empty account until the funder commits; {@code orElse} picks the nonempty
   * account first.
   */
  private static void stmRetryRound(String capMode) {
    Scheduler s = capScheduler(capMode);
    List<String> t = new ArrayList<>();
    try {
      String tag = "w29w-retry[" + capMode + "]";
      TVar empty = Stm.newTVar(0, t);
      TVar full = Stm.newTVar(10, t);
      Fiber waiter = s.newFiber(0);
      waiter.mountedCap = cap0(s);
      Fiber funder = s.newFiber(0);
      funder.mountedCap = cap0(s);
      // orElse probe before funding: full wins deterministically.
      final int[] picked = new int[1];
      StmTxn.Outcome orElseOut =
          Stm.orElse(waiter, t,
              txn -> {
                int e = (Integer) txn.read(empty);
                if (e > 0) {
                  picked[0] = e;
                } else {
                  Stm.retry();
                }
              },
              txn -> picked[0] = (Integer) txn.read(full));
      check(tag + ": orElse picks full",
          orElseOut == StmTxn.Outcome.COMMITTED && picked[0] == 10,
          "out=" + orElseOut + " picked=" + picked[0]);
      // Waiter parks on the empty account.
      Stm.Result<Integer> parked =
          Stm.atomicallyValue(waiter, t, txn -> {
            int e = (Integer) txn.read(empty);
            if (e <= 0) {
              Stm.retry();
            }
            return e;
          });
      check(tag + ": waiter parks on retry",
          parked.outcome == StmTxn.Outcome.RETRY && waiter.state == FiberState.BLOCKED,
          "out=" + parked.outcome + " state=" + waiter.state);
      // Funder commits; waiter must wake and re-read the funded value.
      Stm.Result<?> fund =
          Stm.atomicallyValue(funder, t, txn -> {
            txn.write(empty, 7);
            return null;
          });
      check(tag + ": funder commits", fund.outcome == StmTxn.Outcome.COMMITTED,
          "out=" + fund.outcome);
      drain(s);
      check(tag + ": waiter woken",
          waiter.state == FiberState.READY && waiter.blockedOn == null,
          "state=" + waiter.state + " blockedOn=" + waiter.blockedOn);
      Stm.Result<Integer> funded =
          Stm.atomicallyValue(waiter, t, txn -> {
            int e = (Integer) txn.read(empty);
            if (e <= 0) {
              Stm.retry();
            }
            return e;
          });
      check(tag + ": retry wake value 7",
          funded.outcome == StmTxn.Outcome.COMMITTED && funded.value == 7,
          "out=" + funded.outcome + " value=" + funded.value);
    } catch (Throwable th) {
      check("w29w-retry[" + capMode + "]: round", false, String.valueOf(th));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /**
   * Single-cap commit to a watched TVar with a cold (null) drain list: the
   * waiter must wake with the committed value (no NPE, no lost wakeup). The
   * mid-commit invalidation race itself cannot interleave deterministically
   * on one thread, so this pins the fixed protocol's observable behavior:
   * post-release census, cold allocation, drain, wake.
   */
  private static void stmColdDrain() {
    Scheduler s = capScheduler("single");
    List<String> t = new ArrayList<>();
    try {
      String tag = "w29w-colddrain";
      TVar tv = Stm.newTVar(0, t);
      Fiber waiter = s.newFiber(0);
      waiter.mountedCap = cap0(s);
      StmTxn txn = new StmTxn(t);
      txn.read(tv);
      check(tag + ": waiter parks",
          txn.finish(waiter, true) == StmTxn.Outcome.RETRY
              && waiter.state == FiberState.BLOCKED,
          "state=" + waiter.state);
      Fiber committer = mounted(s, cap0(s));
      List<String> nt = noTrace();
      Stm.Result<?> r =
          Stm.atomicallyValue(committer, nt, wtxn -> {
            wtxn.write(tv, 1);
            return null;
          });
      check(tag + ": commit with cold drain", r.outcome == StmTxn.Outcome.COMMITTED,
          "out=" + r.outcome);
      drain(s);
      check(tag + ": waiter woken",
          waiter.state == FiberState.READY && waiter.blockedOn == null,
          "state=" + waiter.state + " blockedOn=" + waiter.blockedOn);
      Stm.Result<Integer> back =
          Stm.atomicallyValue(waiter, t, rtxn -> {
            int e = (Integer) rtxn.read(tv);
            if (e <= 0) {
              Stm.retry();
            }
            return e;
          });
      check(tag + ": waiter reads 1",
          back.outcome == StmTxn.Outcome.COMMITTED && back.value == 1,
          "out=" + back.outcome + " value=" + back.value);
    } catch (Throwable th) {
      check("w29w-colddrain: round", false, String.valueOf(th));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------ throwTo + blocked

  /** Async throwTo cancels a parked MVar waiter; the queue stays clean. */
  private static void asyncThrowToCancelsWaiter() {
    Scheduler s = capScheduler("single");
    try {
      String tag = "w29w-throwto";
      Capability cap = cap0(s);
      Fiber taker = mounted(s, cap);
      parkTakeFrame(taker);
      Fiber sender = mounted(s, cap);
      parkTakeFrame(sender);
      MVar mv = new MVar();
      check(tag + ": taker parks",
          mv.take(taker) == Abi.BLOCK && taker.state == FiberState.BLOCKED
              && taker.blockedOn == mv,
          "state=" + taker.state);
      HsException ex = new HsException(HsException.USER, "KABOOM");
      String ack = s.throwTo(sender, taker, ex);
      check(tag + ": sender parks on ThrowToBlocker",
          "blocked".equals(ack) && sender.blockedOn != null, "ack=" + ack);
      drain(s);
      check(tag + ": waiter cancelled with payload",
          taker.state == FiberState.READY && taker.deliveringAsync && taker.raised == ex,
          "state=" + taker.state + " raised=" + taker.raised);
      check(tag + ": sender released",
          sender.blockedOn == null, "blockedOn=" + sender.blockedOn);
      // Queue cleanliness: a fresh put must publish (no ghost waiter), take returns it.
      Fiber f = mounted(s, cap);
      f.r[1] = "after";
      check(tag + ": put publishes after cancel",
          mv.put(f) == Abi.CONTINUE && mv.isFull(), "full=" + mv.isFull());
      check(tag + ": take returns published",
          mv.take(f) == Abi.CONTINUE && "after".equals(f.r[0]), "r0=" + f.r[0]);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /** Unreachable waiters (MVar + STM retry) get BlockedIndefinitely. */
  private static void blockedIndefinitely() {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      weakReset();
    } catch (Exception e) {
      check("w29w-blocked: weak reset", false, String.valueOf(e));
      return;
    }
    Scheduler s = capScheduler("single");
    try {
      s.attachProgram(new Linker(Map.of()));
      bindCarrier(s, 0);
      // MVar variant: parked taker, no retainers.
      Fiber blocked = s.newFiber(0);
      blocked.mountedCap = cap0(s);
      blocked.next = ContinueResume.frame();
      MVar mvar = new MVar(s.trace);
      int st = mvar.take(blocked);
      check("w29w-blocked: mvar parks",
          st == Abi.BLOCK && blocked.state == FiberState.BLOCKED && blocked.blockedOn == mvar,
          "st=" + st + " state=" + blocked.state);
      boolean idle = serviceIdle(s, blocked);
      check("w29w-blocked: BlockedIndefinitelyOnMVar",
          idle && blocked.raised != null && blocked.raised.tag().equals(HsException.USER)
              && blocked.raised.payload() == RtsExceptions.blockedIndefinitelyOnMVar(),
          "idle=" + idle + " raised=" + blocked.raised);
      // STM variant: a retry-parked fiber receives the scheduler's
      // BlockedIndefinitelyOnSTM close and raises the exact placeholder.
      // (Idle-census detection is exercised by the MVar variant above; the
      // close/application path is shared and asserted here with identity.)
      List<String> t = new ArrayList<>();
      Fiber retrying = s.newFiber(0);
      retrying.mountedCap = cap0(s);
      retrying.next = ContinueResume.frame();
      retrying.mask = Abi.UNMASKED;
      TVar tv = Stm.newTVar(0, t);
      StmTxn txn = new StmTxn(t);
      txn.read(tv);
      StmTxn.Outcome out = txn.finish(retrying, true);
      check("w29w-blocked: stm parks",
          out == StmTxn.Outcome.RETRY && retrying.state == FiberState.BLOCKED,
          "out=" + out + " state=" + retrying.state);
      s.postToOwner(retrying, new MessageBlockedIndefinitely(retrying,
          new HsException(HsException.USER, RtsExceptions.blockedIndefinitelyOnSTM())));
      drain(s);
      check("w29w-blocked: stm close unparks",
          retrying.state == FiberState.READY && retrying.blockedOn == null,
          "state=" + retrying.state + " blockedOn=" + retrying.blockedOn);
      int delivered = retrying.asyncHarness.tryDeliver(retrying, "w29w-blocked-stm");
      check("w29w-blocked: BlockedIndefinitelyOnSTM",
          delivered == Abi.RAISE && retrying.raised != null
              && retrying.raised.tag().equals(HsException.USER)
              && retrying.raised.payload() == RtsExceptions.blockedIndefinitelyOnSTM(),
          "delivered=" + delivered + " raised=" + retrying.raised);
    } catch (Throwable th) {
      check("w29w-blocked: idle service", false, String.valueOf(th));
    } finally {
      try {
        unbindCarrier(s, 0);
      } catch (Exception ignored) {
      }
      RtsSwitchPoints.resetForTests();
      try {
        weakReset();
      } catch (Exception ignored) {
      }
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  // ------------------------------------------------------------ atomic-primops-cas control

  /**
   * CAS-loop increment plus fetch-add on one shared cell (the benchmark's
   * {@code casIncr} shape). Unaffected by Wave 29W; guards against collateral
   * change and anchors the control ratio at 1.00.
   */
  private static void casControl(String capMode) {
    Scheduler s = capScheduler(capMode);
    try {
      String tag = "w29w-cas[" + capMode + "]";
      ghcjvm.rts.ByteArray cell = ghcjvm.rts.ByteArrayOps.newByteArray(8);
      long seed = 7000L;
      ghcjvm.rts.ByteArrayOps.writeWord64(cell, 0, seed);
      int iters = 5000;
      for (int i = 0; i < iters; i++) {
        long old = ghcjvm.rts.ByteArrayOps.atomicReadWord(cell, 0);
        while (ghcjvm.rts.ByteArrayOps.casWord(cell, 0, old, old + 1) != old) {
          old = ghcjvm.rts.ByteArrayOps.atomicReadWord(cell, 0);
        }
        ghcjvm.rts.ByteArrayOps.fetchAddWord(cell, 0, 1);
      }
      check(tag + ": exact final " + (seed + 2L * iters),
          ghcjvm.rts.ByteArrayOps.atomicReadWord(cell, 0) == seed + 2L * iters,
          "cell=" + ghcjvm.rts.ByteArrayOps.atomicReadWord(cell, 0));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------ timings

  /** Warm wall-clock for every kernel shape, both cap modes. Report-only. */
  private static void timings(String capMode) {
    Scheduler s = capScheduler(capMode);
    try {
      String probe = fastProbes() ? "fast" : "slow";
      // 1. Contended park-miss probes (the W29W hint path on multi-cap).
      {
        Capability cap = cap0(s);
        MVar full = new MVar();
        Fiber putter = mounted(s, cap);
        parkPutFrame(putter);
        Fiber seeder = mounted(s, cap);
        putOp(s, seeder, full, "x");
        putter.r[1] = "y";
        int pst = full.put(putter);
        if (pst != Abi.BLOCK) {
          check("w29w-time[" + capMode + "]: park putter", false, "st=" + pst);
          return;
        }
        Fiber probeFiber = mounted(s, cap);
        probeFiber.fuel = 1_000_000L;
        timeOps("park-miss-put", capMode, probe, 20_000, 100_000,
            () -> full.tryPutSyncFast(probeFiber, "z"));
        drain(s);
        MVar emptyM = new MVar();
        Fiber taker = mounted(s, cap);
        parkTakeFrame(taker);
        if (emptyM.take(taker) != Abi.BLOCK) {
          check("w29w-time[" + capMode + "]: park taker", false, "no park");
          return;
        }
        timeOps("park-miss-take", capMode, probe, 20_000, 100_000,
            () -> emptyM.tryTakeSyncFast(probeFiber));
        drain(s);
      }
      // 2. Ping-pong round trips (probe-first ops + drains, driver-level).
      {
        MVar ma = new MVar();
        MVar mb = new MVar();
        Fiber a = mounted(s, cap0(s));
        Fiber b = mounted(s, cap0(s));
        Fiber seedF = mounted(s, cap0(s));
        parkTakeFrame(a);
        parkTakeFrame(b);
        a.fuel = 1_000_000L;
        b.fuel = 1_000_000L;
        seedF.fuel = 1_000_000L;
        takeOp(s, a, ma);
        takeOp(s, b, mb);
        putOp(s, seedF, ma, 0);
        final int[] vv = new int[1];
        Runnable roundTrip =
            () -> {
              putOp(s, a, mb, vv[0] + 1);
              takeOp(s, a, ma);
              putOp(s, b, ma, vv[0] + 2);
              takeOp(s, b, mb);
              vv[0] += 2;
            };
        timeOps("pingpong-roundtrip", capMode, probe, 12_000, 8_000, roundTrip);
        check("w29w-time[" + capMode + "]: pingpong value sane",
            vv[0] == 2 * (12_000 + 5 * 8_000), "v=" + vv[0]);
      }
      // 3. Bank 2-TVar commits (pooledClean acquire + census commit).
      {
        List<String> nt = noTrace();
        Fiber f = mounted(s, cap0(s));
        TVar a = Stm.newTVar(1_000_000);
        TVar b = Stm.newTVar(0);
        Runnable xfer =
            () -> Stm.atomicallyValue(f, nt, txn -> {
              int va = (Integer) txn.read(a);
              int vb = (Integer) txn.read(b);
              txn.write(a, va - 1);
              txn.write(b, vb + 1);
              return null;
            });
        timeOps("bank-commit", capMode, probe, 30_000, 20_000, xfer);
        check("w29w-time[" + capMode + "]: bank value sane",
            ((Integer) Stm.readTVarIO(a)) == 1_000_000 - 130_000
                && ((Integer) Stm.readTVarIO(b)) == 130_000,
            "a=" + Stm.readTVarIO(a));
      }
      // 4. Acquire/release micro (pooledClean path).
      {
        List<String> nt = noTrace();
        Fiber f = mounted(s, cap0(s));
        Runnable acq =
            () -> {
              StmTxn txn = StmTxn.acquire(f, nt);
              txn.finish(f, false);
            };
        timeOps("txn-acquire", capMode, probe, 20_000, 100_000, acq);
      }
    } catch (Throwable t) {
      check("w29w-time[" + capMode + "]: timings", false, String.valueOf(t));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /** Runs every section in-process; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    TIMINGS.clear();
    System.out.println("w29w-mode " + modeTag() + " probes=" + (fastProbes() ? "fast" : "slow"));
    compiledStmTransferKernel();
    mvarPingPong("single");
    threadRing("single");
    stmBank("single");
    stmRetryRound("single");
    stmColdDrain();
    asyncThrowToCancelsWaiter();
    blockedIndefinitely();
    casControl("single");
    mvarPingPong("multi");
    threadRing("multi");
    stmBank("multi");
    stmRetryRound("multi");
    casControl("multi");
    timings("single");
    timings("multi");
    return FAILURES.size();
  }

  public static void main(String[] args) {
    boolean ab = false;
    boolean abChild = false;
    for (String a : args) {
      if (a.equals("--ab")) {
        ab = true;
      }
      if (a.equals("--ab-child")) {
        abChild = true;
      }
    }
    int n = run();
    if (ab && !abChild) {
      abRatios();
    } else if (!abChild) {
      System.out.println("w29w-ab hint: re-run with --ab to print off/on speedup ratios");
    }
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave29w-mvar-and-stm-fast-cases ok");
  }
}
