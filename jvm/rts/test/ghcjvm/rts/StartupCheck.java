// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;

/**
 * Actual-{@code Main} observer for the synthetic single-capability {@code --io}
 * bootstrap (Goal 0024 R4/D6, R4F CAF bridge).
 *
 * <p>Each scenario links a generated owned-output jar whose entry publishes the
 * running fiber under {@link #OWNED_KEY} on every call, then behaves per
 * scenario. The host resets {@link CafRegistry#RUNTIME} before and after the
 * run, drives {@code Main.run --io}, retrieves the fiber, and asserts the owned
 * scheduler/cap0/config/trace/status/binding/exit/stdout contract. This file is
 * durable deliverable collateral: the minimal clean reproducer below must fail
 * on the parent (detached fiber, no scheduler) and pass with the slice.
 */
public final class StartupCheck {
  private StartupCheck() {}

  /** Owned CAF key the synthetic entries publish the running fiber under. */
  static final String OWNED_KEY = "StartupCheck.root";

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Synthetic entry behaviors. Minimal reproducer: CLEAN only. */
  enum Scenario {
    CLEAN,
    MESSAGE_FAULT,
    BARE_FAULT,
    USER_FAULT,
    HOST_ERROR,
    SOE_ERROR,
    BLOCK_IDLE,
    GUARD_CLEAN,
    GUARD_BREACH,
    LEGACY_DONE,
  }

  public static void main(String[] args) throws Exception {
    cleanBootstrap();
    messageFault();
    bareFault();
    userFault();
    hostError();
    soeError();
    blockIdle();
    guardClean();
    guardBreach();
    legacyDecimal();
    cliBoundaries();
    ioArgvCapture();
    linkOnlyIdles();
    atomicity();
    foreignStatus();
    statusSeries();
    mappingUnits();
    bindCas();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  // ------------------------------------------------------------ clean (RED)

  private static void cleanBootstrap() throws Exception {
    CafRegistry.RUNTIME.resetForTest();
    Path dir = null;
    Path jar = null;
    int exit;
    String out;
    String err;
    Fiber f;
    try {
      dir = Files.createTempDirectory("ghc-jvm-startupcheck-");
      jar = dir.resolve("prog.jar");
      writeJar(jar, ioJar("hs/main/Main", Scenario.CLEAN));
      ByteArrayOutputStream outBuf = new ByteArrayOutputStream();
      ByteArrayOutputStream errBuf = new ByteArrayOutputStream();
      PrintStream prevOut = System.out;
      PrintStream prevErr = System.err;
      System.setOut(new PrintStream(outBuf, true, StandardCharsets.UTF_8));
      System.setErr(new PrintStream(errBuf, true, StandardCharsets.UTF_8));
      try {
        exit = Main.run(new String[] {"--io", jar.toString(), "Main.main"});
      } finally {
        System.setOut(prevOut);
        System.setErr(prevErr);
      }
      out = outBuf.toString(StandardCharsets.UTF_8);
      err = errBuf.toString(StandardCharsets.UTF_8);
      f = (Fiber) CafRegistry.RUNTIME.get(OWNED_KEY);
    } finally {
      CafRegistry.RUNTIME.resetForTest();
      if (jar != null) {
        Files.deleteIfExists(jar);
      }
      if (dir != null) {
        Files.deleteIfExists(dir);
      }
    }
    check("startup: clean entry published its fiber", f != null, "no fiber under " + OWNED_KEY);
    check("startup: clean exits 0", exit == Abi.EXIT_OK, "exit " + exit + " err=" + trunc(err));
    check("startup: clean stdout is empty", out.isEmpty(), "stdout=" + trunc(out));
    check("startup: clean stderr is empty", err.isEmpty(), "stderr=" + trunc(err));
    boolean owned = f != null && f.scheduler != null;
    check("startup: owned fiber runs on a scheduler", owned,
        f == null ? "no fiber" : "detached fiber (scheduler null)");
    if (!owned) {
      Scheduler probe = f == null ? null : f.scheduler;
      check("startup: scheduler is single-capability", false, ownedDetail(f, probe));
      check("startup: root is owned by cap0", false, ownedDetail(f, probe));
      check("startup: root config matches CLI", false, ownedDetail(f, probe));
      check("startup: root stack limit matches CLI", false, ownedDetail(f, probe));
      check("startup: trace shows a cap0 dispatch", false, ownedDetail(f, probe));
      check("startup: raw root status is DONE", false, ownedDetail(f, probe));
      check("startup: cap0 carrier released", false, ownedDetail(f, probe));
    } else {
      Scheduler s = f.scheduler;
      check("startup: scheduler is single-capability", s.caps.size() == 1,
          "ncaps=" + s.caps.size());
      check("startup: root is owned by cap0",
          f.capId == 0 && f.asyncHarness == s.caps.get(0).async && s.caps.get(0).scheduler == s,
          "capId=" + f.capId);
      check("startup: root config matches CLI",
          !f.checking && f.fuel == Abi.DEFAULT_FUEL && f.yieldToScheduler,
          "checking=" + f.checking + " fuel=" + f.fuel + " yieldToScheduler=" + f.yieldToScheduler);
      check("startup: root stack limit matches CLI",
          stackLimitOf(f) == Abi.DEFAULT_STACK_LIMIT, "stackLimit=" + stackLimitOf(f));
      check("startup: trace shows a cap0 dispatch",
          s.trace.contains("run " + f.id + " cap=0"), "trace=" + s.trace);
      check("startup: raw root status is DONE", rootStatusIs(s, f, Abi.DONE), rootStatusDetail(s, f));
      check("startup: cap0 carrier released", s.caps.get(0).carrier == null,
          "carrier=" + s.caps.get(0).carrier);
    }
    if (f != null) {
      check("startup: entry yielded exactly once", f.yields == 1, "yields=" + f.yields);
      check("startup: entry left f.next installed",
          f.next != null && f.next.kind == Abi.FUNCTION,
          f.next == null ? "next=null" : "kind=" + f.next.kind);
    } else {
      check("startup: entry yielded exactly once", false, "no fiber");
      check("startup: entry left f.next installed", false, "no fiber");
    }
  }

  private static String ownedDetail(Fiber f, Scheduler s) {
    if (f == null) {
      return "no fiber";
    }
    return s == null ? "detached fiber (scheduler null)" : "unowned";
  }

  private static int stackLimitOf(Fiber f) {
    try {
      java.lang.reflect.Field fld = Fiber.class.getDeclaredField("stackLimit");
      fld.setAccessible(true);
      return fld.getInt(f);
    } catch (ReflectiveOperationException e) {
      return -1;
    }
  }

  /**
   * Raw root dispatch status via the frozen seam. Reflective so this reproducer
   * compiles and runs (RED) on the parent, which has no status map. A missing
   * method is a behavioral failure, never a compile-failure proof.
   */
  private static int rootStatusReflective(Scheduler s, Fiber f) throws Exception {
    java.lang.reflect.Method m = Scheduler.class.getDeclaredMethod("rootDispatchStatus", Fiber.class);
    m.setAccessible(true);
    return (Integer) m.invoke(s, f);
  }

  private static boolean rootStatusIs(Scheduler s, Fiber f, int want) {
    try {
      return rootStatusReflective(s, f) == want;
    } catch (Exception e) {
      return false;
    }
  }

  private static String rootStatusDetail(Scheduler s, Fiber f) {
    try {
      return "status=" + rootStatusReflective(s, f);
    } catch (Exception e) {
      return "rootDispatchStatus absent: " + e;
    }
  }

  private static String trunc(String s) {
    return s.length() > 200 ? s.substring(0, 200) + "..." : s.replace("\n", "\\n");
  }

  // --------------------------------------- additive matrix (CLEAN untouched)

  /** Captured outcome of one Main.run drive. */
  static final class IoRun {
    int exit;
    String out = "";
    String err = "";
    Fiber f;
  }

  /**
   * Drive Main.run with captured streams, then fetch the published fiber.
   * Registry reset before + finally. Additive helper; cleanBootstrap keeps
   * its own inline copy.
   */
  private static IoRun drive(String[] argv) {
    IoRun r = new IoRun();
    CafRegistry.RUNTIME.resetForTest();
    ByteArrayOutputStream outBuf = new ByteArrayOutputStream();
    ByteArrayOutputStream errBuf = new ByteArrayOutputStream();
    PrintStream prevOut = System.out;
    PrintStream prevErr = System.err;
    System.setOut(new PrintStream(outBuf, true, StandardCharsets.UTF_8));
    System.setErr(new PrintStream(errBuf, true, StandardCharsets.UTF_8));
    try {
      r.exit = Main.run(argv);
    } finally {
      System.setOut(prevOut);
      System.setErr(prevErr);
    }
    r.out = outBuf.toString(StandardCharsets.UTF_8);
    r.err = errBuf.toString(StandardCharsets.UTF_8);
    try {
      r.f = (Fiber) CafRegistry.RUNTIME.get(OWNED_KEY);
    } finally {
      CafRegistry.RUNTIME.resetForTest();
    }
    return r;
  }

  /** Build an owned scenario jar, drive Main --io, remove outputs. */
  private static IoRun runScenario(Scenario sc) throws Exception {
    Path dir = Files.createTempDirectory("ghc-jvm-startupcheck-");
    Path jar = dir.resolve("prog.jar");
    try {
      writeJar(jar, ioJar("hs/main/Main", sc));
      return drive(new String[] {"--io", jar.toString(), "Main.main"});
    } finally {
      Files.deleteIfExists(jar);
      Files.deleteIfExists(dir);
    }
  }

  private static boolean carrierReleased(IoRun r) {
    return r.f != null
        && r.f.scheduler != null
        && r.f.scheduler.caps.get(0).carrier == null;
  }

  private static void messageFault() throws Exception {
    IoRun r = runScenario(Scenario.MESSAGE_FAULT);
    check("matrix: message-fault exits 4", r.exit == Abi.EXIT_FAULT, "exit " + r.exit);
    check("matrix: message-fault reports the message",
        r.err.contains("matrix-fault"), "stderr=" + trunc(r.err));
    check("matrix: message-fault fiber DONE",
        r.f != null && r.f.state == FiberState.DONE, "no fiber or state");
    check("matrix: message-fault raw status FAULT",
        r.f != null && rootStatusIs(r.f.scheduler, r.f, Abi.FAULT), "status");
    check("matrix: message-fault carrier released", carrierReleased(r), "carrier held");
  }

  private static void bareFault() throws Exception {
    IoRun r = runScenario(Scenario.BARE_FAULT);
    check("matrix: bare-FAULT exits 4", r.exit == Abi.EXIT_FAULT, "exit " + r.exit);
    check("matrix: bare-FAULT fallback diagnostic",
        r.err.contains("bare FAULT"), "stderr=" + trunc(r.err));
    check("matrix: bare-FAULT sets no fault message",
        r.f != null && r.f.faultMessage() == null, "fault set or no fiber");
    check("matrix: bare-FAULT raw status FAULT",
        r.f != null && rootStatusIs(r.f.scheduler, r.f, Abi.FAULT), "status");
    check("matrix: bare-FAULT carrier released", carrierReleased(r), "carrier held");
  }

  private static void userFault() throws Exception {
    IoRun r = runScenario(Scenario.USER_FAULT);
    check("matrix: USER exits 1", r.exit == Abi.EXIT_UNCAUGHT, "exit " + r.exit);
    check("matrix: USER exact report",
        r.err.equals("prog: Uncaught exception java.lang.String\n"), "stderr=" + trunc(r.err));
    check("matrix: USER keeps raised tag",
        r.f != null && r.f.raised != null && HsException.USER.equals(r.f.raised.tag()),
        "raised lost");
    check("matrix: USER carrier released", carrierReleased(r), "carrier held");
  }

  private static void hostError() throws Exception {
    IoRun r = runScenario(Scenario.HOST_ERROR);
    check("matrix: host-Error exits 4", r.exit == Abi.EXIT_FAULT, "exit " + r.exit);
    check("matrix: host-Error names the throw",
        r.err.contains("NullPointerException"), "stderr=" + trunc(r.err));
    check("matrix: host-Error raw status FAULT",
        r.f != null && rootStatusIs(r.f.scheduler, r.f, Abi.FAULT), "status");
    check("matrix: host-Error carrier released", carrierReleased(r), "carrier held");
  }

  private static void soeError() throws Exception {
    IoRun r = runScenario(Scenario.SOE_ERROR);
    check("matrix: SOE exits 4", r.exit == Abi.EXIT_FAULT, "exit " + r.exit);
    check("matrix: SOE keeps ADR 0012 message",
        r.err.contains("host StackOverflowError, which ADR 0012 forbids"),
        "stderr=" + trunc(r.err));
    check("matrix: SOE records nothing (Error propagates)",
        r.f != null && rootStatusIs(r.f.scheduler, r.f, Abi.CONTINUE), "status moved");
    check("matrix: SOE carrier released", carrierReleased(r), "carrier held");
  }

  private static void blockIdle() throws Exception {
    IoRun r = runScenario(Scenario.BLOCK_IDLE);
    check("matrix: BLOCK exits 4", r.exit == Abi.EXIT_FAULT, "exit " + r.exit);
    check("matrix: BLOCK idle-nonterminal diagnostic",
        r.err.contains("idle nonterminal"), "stderr=" + trunc(r.err));
    check("matrix: BLOCK raw status BLOCK",
        r.f != null && rootStatusIs(r.f.scheduler, r.f, Abi.BLOCK), "status");
    check("matrix: BLOCK settled DONE only by shutdown",
        r.f != null && r.f.state == FiberState.DONE, "state");
    check("matrix: BLOCK carrier released", carrierReleased(r), "carrier held");
  }

  private static void guardClean() throws Exception {
    IoRun r = runScenario(Scenario.GUARD_CLEAN);
    check("matrix: guard boundary exits 0", r.exit == Abi.EXIT_OK, "exit " + r.exit);
    check("matrix: guard boundary stdout empty", r.out.isEmpty(), "stdout=" + trunc(r.out));
    check("matrix: guard boundary stderr empty", r.err.isEmpty(), "stderr=" + trunc(r.err));
    check("matrix: guard boundary yielded 99999",
        r.f != null && r.f.yields == 99999L, "yields");
  }

  private static void guardBreach() throws Exception {
    IoRun r = runScenario(Scenario.GUARD_BREACH);
    check("matrix: guard breach exits 4", r.exit == Abi.EXIT_FAULT, "exit " + r.exit);
    check("matrix: guard breach diagnostic",
        r.err.contains("step guard breach"), "stderr=" + trunc(r.err));
    check("matrix: guard breach carrier released", carrierReleased(r), "carrier held");
  }

  private static void legacyDecimal() throws Exception {
    Path dir = Files.createTempDirectory("ghc-jvm-startupcheck-");
    Path jar = dir.resolve("prog.jar");
    IoRun r;
    try {
      writeJar(jar, legacyJar("hs/main/Main"));
      r = drive(new String[] {jar.toString(), "Main.entry", "42"});
    } finally {
      Files.deleteIfExists(jar);
      Files.deleteIfExists(dir);
    }
    check("matrix: legacy decimal exits 0", r.exit == Abi.EXIT_OK, "exit " + r.exit);
    check("matrix: legacy decimal prints 42", r.out.equals("42\n"), "stdout=" + trunc(r.out));
    check("matrix: legacy stderr empty", r.err.isEmpty(), "stderr=" + trunc(r.err));
  }

  private static Map<String, byte[]> legacyJar(String internal) {
    Map<String, byte[]> jar = new HashMap<>();
    jar.put(internal + ".class", entryModule(internal, Scenario.LEGACY_DONE));
    jar.put("hs/main/Main.link.json", legacyManifest("Main", internal));
    return jar;
  }

  private static byte[] legacyManifest(String module, String klass) {
    Map<String, Object> id =
        Map.of("entity", "binding", "module", module, "name", "entry", "ns", "v", "unit", "main");
    Map<String, Object> fn = Map.of("id", id, "refs", List.of(), "kind", "function", "label", 0,
        "arity", 1, "arg_reps", List.of("int"), "result_reps", List.of("int"));
    return Json.render(Map.ofEntries(Map.entry("format", "ghc-jvm-link"), Map.entry("version", 3),
        Map.entry("rts_abi", Abi.RTS_ABI), Map.entry("unit", "main"), Map.entry("module", module),
        Map.entry("class", klass), Map.entry("bindings", List.of(fn)),
        Map.entry("imports", List.of()), Map.entry("statics", List.of()),
        Map.entry("constructors", List.of()), Map.entry("static_defs", List.of())))
        .getBytes(StandardCharsets.UTF_8);
  }

  private static void cliBoundaries() throws Exception {
    Path dir = Files.createTempDirectory("ghc-jvm-startupcheck-");
    Path jar = dir.resolve("prog.jar");
    try {
      writeJar(jar, ioJar("hs/main/Main", Scenario.CLEAN));
      String j = jar.toString();
      String[][] cases = {
        {"--io", "--fuel", "0", j, "Main.main"},
        {"--io", "--stack-limit", "0", j, "Main.main"},
        {"--io", "--fuel", "-7", j, "Main.main"},
        {"--bogus", j, "Main.main"},
        {"--io", j},
      };
      String[] names = {"fuel-0", "stack-0", "fuel-negative", "unknown-option", "bad-arity"};
      for (int k = 0; k < cases.length; k++) {
        IoRun r = drive(cases[k]);
        check("matrix: CLI rejects " + names[k],
            r.exit == Abi.EXIT_USAGE && r.err.contains("usage:"), "exit " + r.exit);
      }
    } finally {
      Files.deleteIfExists(jar);
      Files.deleteIfExists(dir);
    }
  }

  /**
   * INV-QUAL-007 triad for the direct {@code --io} program boundary: it must
   * capture argv exactly like the packaged path, so {@code getProgArgv} /
   * {@code getArgs} / {@code getProgName} observe the program instead of
   * faulting on a null holder. Five upstream should_run tests died on that
   * fault (cgrun055, T1861, T7319, ffi022, T19569a); the pre-fix {@code --io}
   * path passed {@code null} where {@link Main#runPackaged} captures.
   * Regression: the published holder is non-null with argv exactly [jar].
   * Positive: fill serves argc 1 and argv0 is the jar. Negative: a null
   * holder refuses loudly, malformed captures throw REFUSED, and load
   * failures exit EXIT_LOAD before driving anything.
   */
  private static void ioArgvCapture() throws Exception {
    Path dir = Files.createTempDirectory("ghc-jvm-startupcheck-");
    Path jar = dir.resolve("prog.jar");
    IoRun r;
    try {
      writeJar(jar, ioJar("hs/main/Main", Scenario.CLEAN));
      r = drive(new String[] {"--io", jar.toString(), "Main.main"});
    } finally {
      Files.deleteIfExists(jar);
      Files.deleteIfExists(dir);
    }
    check("matrix: io argv run exits 0", r.exit == Abi.EXIT_OK, "exit " + r.exit);
    ProgramArgv h =
        r.f != null && r.f.scheduler != null ? r.f.scheduler.programArgv : null;
    // Regression: the pre-fix --io path published null here.
    check("matrix: io argv holder published", h != null, "programArgv was null");
    if (h != null) {
      // Positive: zero program args, so argv is exactly [jar].
      check("matrix: io argv argc is 1", h.argc() == 1, "argc=" + h.argc());
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      try (NativeSegment argcSeg = new NativeSegment(4);
          NativeSegment argvSeg = new NativeSegment(8)) {
        Addr argcCell = argcSeg.addr(0);
        Addr argvCell = argvSeg.addr(0);
        int s = ProgramArgv.fillArgv(f, argcCell, argvCell, h);
        check("matrix: io argv fill returns", s == Abi.RETURN,
            "status=" + s + " fault=" + f.faultMessage());
        check("matrix: io argv argc cell is 1", argcCell.readInt32OffAt(0) == 1,
            "argc=" + argcCell.readInt32OffAt(0));
        byte[] utf8 = jar.toString().getBytes(StandardCharsets.UTF_8);
        byte[] want = new byte[utf8.length + 1];
        System.arraycopy(utf8, 0, want, 0, utf8.length);
        Addr table = argvCell.readAddrOff(0);
        byte[] got = table.readAddrOff(0).readNativeBytes(0, want.length);
        check("matrix: io argv argv0 is the jar", Arrays.equals(got, want), "argv0 mismatch");
      }
    }
    // Negative: a null holder still fails LOUDLY and deterministically
    // instead of silently observing an empty argv (the direct-runIo
    // embedder contract the fix preserves).
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    try (NativeSegment argcSeg = new NativeSegment(4);
        NativeSegment argvSeg = new NativeSegment(8)) {
      int s = ProgramArgv.fillArgv(f, argcSeg.addr(0), argvSeg.addr(0), null);
      boolean ok = s == Abi.FAULT && f.faultMessage() != null
          && f.faultMessage().contains("null ProgramArgv holder");
      check("matrix: io argv null holder refuses", ok,
          "status=" + s + " fault=" + f.faultMessage());
    }
    // Malformed capture fails fast: every invalid capture input throws a
    // named REFUSED diagnostic (never a silent holder), and the --io
    // boundary maps that family to EXIT_LOAD before driving anything
    // (no fiber published, same exit the capture catch returns).
    check("matrix: io argv capture refuses null argv0",
        refusedCapture(null, List.of(), "null argv0"), "no REFUSED throw");
    check("matrix: io argv capture refuses embedded NUL",
        refusedCapture("pr\0og", List.of(), "NUL"), "no REFUSED throw");
    check("matrix: io argv capture refuses null programArgs",
        refusedCapture("prog", null, "null programArgs"), "no REFUSED throw");
    Path missingDir = Files.createTempDirectory("ghc-jvm-startupcheck-");
    Path missing = missingDir.resolve("no-such-prog.jar");
    IoRun bad;
    try {
      bad = drive(new String[] {"--io", missing.toString(), "Main.main"});
    } finally {
      Files.deleteIfExists(missing);
      Files.deleteIfExists(missingDir);
    }
    check("matrix: io argv load failure exits EXIT_LOAD",
        bad.exit == Abi.EXIT_LOAD, "exit " + bad.exit);
    check("matrix: io argv load failure drives nothing", bad.f == null, "fiber published");
    check("matrix: io argv load failure is loud",
        bad.err.contains("ghc-jvm:"), "stderr=" + trunc(bad.err));
  }

  /** True when capture throws IllegalStateException naming REFUSED + want. */
  private static boolean refusedCapture(String argv0, List<String> args, String want) {
    try {
      ProgramArgv.capture(argv0, args);
    } catch (IllegalStateException e) {
      return e.getMessage() != null
          && e.getMessage().contains("REFUSED")
          && e.getMessage().contains(want);
    }
    return false;
  }

  private static void linkOnlyIdles() throws Exception {
    Path dir = Files.createTempDirectory("ghc-jvm-startupcheck-");
    Path jar = dir.resolve("prog.jar");
    IoRun r;
    try {
      writeJar(jar, ioJar("hs/main/Main", Scenario.CLEAN));
      r = drive(new String[] {"--link-only", "--io", jar.toString(), "Main.main"});
    } finally {
      Files.deleteIfExists(jar);
      Files.deleteIfExists(dir);
    }
    check("matrix: link-only exits 0", r.exit == Abi.EXIT_OK, "exit " + r.exit);
    check("matrix: link-only silent", r.out.isEmpty() && r.err.isEmpty(), "out/err");
    check("matrix: link-only starts nothing", r.f == null, "fiber ran");
  }

  private static void atomicity() {
    Scheduler s = new Scheduler(1);
    Info dummy = Stop.frame(0, 1);
    int threw = 0;
    try {
      s.newRoot(1, 10, 10, false, dummy, false);
    } catch (IllegalArgumentException e) {
      threw++;
    }
    try {
      s.newRoot(0, 0, 10, false, dummy, false);
    } catch (IllegalArgumentException e) {
      threw++;
    }
    try {
      s.newRoot(0, 10, 0, false, dummy, false);
    } catch (IllegalArgumentException e) {
      threw++;
    }
    try {
      s.newRoot(0, 10, 10, false, null, false);
    } catch (IllegalArgumentException e) {
      threw++;
    }
    check("matrix: newRoot rejects 4 bad shapes", threw == 4, "threw=" + threw);
    check("matrix: failed roots leave no trace", s.trace.isEmpty(), "trace=" + s.trace);
    check("matrix: failed roots leave runq empty",
        s.caps.get(0).runq.isEmpty(), "runq nonempty");
    Fiber root = s.newRoot(0, 10, 10, false, dummy, false);
    check("matrix: valid root takes id 1", root.id == 1, "id=" + root.id);
    check("matrix: valid root starts CONTINUE",
        rootStatusIs(s, root, Abi.CONTINUE), rootStatusDetail(s, root));
    check("matrix: trace shows only the valid spawn",
        s.trace.size() == 1 && s.trace.get(0).equals("spawn 1 cap=0"), "trace=" + s.trace);
  }

  private static void foreignStatus() {
    Scheduler s = new Scheduler(1);
    int threw = 0;
    try {
      s.rootDispatchStatus(new Fiber(8, 8, false));
    } catch (IllegalArgumentException e) {
      threw++;
    }
    try {
      s.rootDispatchStatus(null);
    } catch (IllegalArgumentException e) {
      threw++;
    }
    try {
      s.rootDispatchStatus(s.newFiber(0));
    } catch (IllegalArgumentException e) {
      threw++;
    }
    check("matrix: foreign/non-root status rejected", threw == 3, "threw=" + threw);
  }

  /** Host entry: YIELD once, then DONE. */
  static final class YieldOnce extends Code {
    int calls;

    @Override
    public int run(int label, Fiber f) {
      calls++;
      return calls == 1 ? Abi.YIELD : Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, label, Abi.FUNCTION, "yield-once", 0, 0, 0, 0);
    }
  }

  private static void statusSeries() {
    Scheduler s = new Scheduler(1);
    Info entry = Info.block(new YieldOnce(), 0, Abi.FUNCTION, "yield-once", 0, 0, 0, 0);
    Fiber root = s.newRoot(0, 100, 100, false, entry, false);
    boolean c0 = rootStatusIs(s, root, Abi.CONTINUE);
    boolean step1 = s.stepCapability(0);
    boolean cy = rootStatusIs(s, root, Abi.YIELD);
    boolean boundMid = s.caps.get(0).carrier == Thread.currentThread();
    boolean step2 = s.stepCapability(0);
    boolean cd = rootStatusIs(s, root, Abi.DONE);
    boolean idleEnd = !s.stepCapability(0);
    s.unbindCarrier(0);
    boolean released = s.caps.get(0).carrier == null;
    check("matrix: series CONTINUE->YIELD->DONE",
        c0 && step1 && cy && step2 && cd && idleEnd, "series");
    check("matrix: carrier bound across loop, released after",
        boundMid && released, "binding");
  }

  /**
   * D5 mapping rows via reflection over private Main helpers: production
   * exposes no test seam (SR3); snapshot/drain/shutdown throws are not
   * end-to-end triggerable, so these rows drive the exact mapping code.
   */
  private static Object newOutcome() throws Exception {
    Class<?> ioOutcome = Class.forName("ghcjvm.rts.Main$IoOutcome");
    java.lang.reflect.Constructor<?> ctor = ioOutcome.getDeclaredConstructor();
    ctor.setAccessible(true);
    return ctor.newInstance();
  }

  private static void setOutcome(Object o, String field, Object value) throws Exception {
    java.lang.reflect.Field fld = o.getClass().getDeclaredField(field);
    fld.setAccessible(true);
    if (value instanceof Boolean bv) {
      fld.setBoolean(o, bv);
    } else if (value instanceof Integer iv) {
      fld.setInt(o, iv);
    } else {
      fld.set(o, value);
    }
  }

  @SuppressWarnings("unchecked")
  private static java.util.List<String> outcomeDiags(Object o) throws Exception {
    java.lang.reflect.Field fld = o.getClass().getDeclaredField("cleanupDiags");
    fld.setAccessible(true);
    return (java.util.List<String>) fld.get(o);
  }

  private static String captureMapReflective(Object o, Fiber f) throws Exception {
    Class<?> ioOutcome = Class.forName("ghcjvm.rts.Main$IoOutcome");
    java.lang.reflect.Method map = Main.class.getDeclaredMethod(
        "mapIoOutcome", String.class, Fiber.class, ioOutcome, boolean.class);
    map.setAccessible(true);
    ByteArrayOutputStream b = new ByteArrayOutputStream();
    PrintStream prev = System.err;
    System.setErr(new PrintStream(b, true, StandardCharsets.UTF_8));
    int exit;
    try {
      exit = (Integer) map.invoke(null, "prog.jar", f, o, false);
    } finally {
      System.setErr(prev);
    }
    return exit + "|" + b.toString(StandardCharsets.UTF_8);
  }

  private static Object cleanOutcomeReflective() throws Exception {
    Object o = newOutcome();
    setOutcome(o, "owned", true);
    setOutcome(o, "saved", true);
    setOutcome(o, "lastReturned", Abi.DONE);
    setOutcome(o, "state", FiberState.DONE);
    return o;
  }

  private static void mappingUnits() throws Exception {
    Fiber f = new Fiber(8, 8, false);
    Object dualA = cleanOutcomeReflective();
    outcomeDiags(dualA).add("drain failed: x");
    String ra = captureMapReflective(dualA, f);
    check("matrix: cleanup-only turns 0 into 4",
        ra.startsWith("4|") && ra.contains("startup clean but cleanup failed")
            && ra.contains("drain failed: x"),
        trunc(ra));
    Object dualB = cleanOutcomeReflective();
    setOutcome(dualB, "uncaught", true);
    setOutcome(dualB, "payload", "boom");
    setOutcome(dualB, "fault", "residual");
    outcomeDiags(dualB).add("shutdown failed: y");
    String rb = captureMapReflective(dualB, f);
    check("matrix: primary 1 survives cleanup failure",
        rb.startsWith("1|") && rb.contains("prog: Uncaught exception java.lang.String")
            && rb.contains("shutdown failed: y"),
        trunc(rb));
    Object snap = cleanOutcomeReflective();
    setOutcome(snap, "saved", false);
    setOutcome(snap, "snapshotFailed", true);
    setOutcome(snap, "snapshotDiag", "snapshot failed: x");
    check("matrix: snapshot failure maps 4",
        captureMapReflective(snap, f).startsWith("4|"), "not 4");
    Object bind = cleanOutcomeReflective();
    setOutcome(bind, "owned", false);
    check("matrix: mismatch maps bind-conflict 4",
        captureMapReflective(bind, f).contains("bind conflict"), "not bind");
    Object guard = cleanOutcomeReflective();
    setOutcome(guard, "guardBreach", true);
    check("matrix: guard flag maps 4",
        captureMapReflective(guard, f).contains("step guard breach"), "not guard");
    Object soe = cleanOutcomeReflective();
    setOutcome(soe, "loopCause", new StackOverflowError());
    check("matrix: SOE cause keeps message",
        captureMapReflective(soe, f).contains("ADR 0012"), "not soe");
    Object ise = cleanOutcomeReflective();
    setOutcome(ise, "loopCause", new IllegalStateException("x"));
    check("matrix: ISE cause maps bind-conflict",
        captureMapReflective(ise, f).contains("bind conflict"), "not bind");
    Object bare = cleanOutcomeReflective();
    setOutcome(bare, "lastReturned", Abi.FAULT);
    check("matrix: bare FAULT fallback",
        captureMapReflective(bare, f).contains("bare FAULT"), "not bare");
    Object blk = cleanOutcomeReflective();
    setOutcome(blk, "lastReturned", Abi.BLOCK);
    setOutcome(blk, "state", FiberState.RUNNING);
    check("matrix: BLOCK maps idle-nonterminal 4",
        captureMapReflective(blk, f).contains("idle nonterminal"), "not idle");
    Object snapUser = cleanOutcomeReflective();
    setOutcome(snapUser, "uncaught", true);
    setOutcome(snapUser, "payload", "boom");
    setOutcome(snapUser, "snapshotFailed", true);
    setOutcome(snapUser, "snapshotDiag", "snapshot failed: x");
    String ru = captureMapReflective(snapUser, f);
    check("matrix: captured USER survives snapshot failure-ever",
        ru.startsWith("1|") && ru.contains("Uncaught exception") && ru.contains("snapshot failed"),
        trunc(ru));
    Object snapClean = cleanOutcomeReflective();
    setOutcome(snapClean, "snapshotFailed", true);
    setOutcome(snapClean, "snapshotDiag", "snapshot failed: x");
    String rc = captureMapReflective(snapClean, f);
    check("matrix: clean plus snapshot failure-ever turns 0 into 4",
        rc.startsWith("4|") && rc.contains("startup clean but cleanup failed")
            && rc.contains("snapshot failed"),
        trunc(rc));
  }

  private static void bindCas() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    java.util.concurrent.atomic.AtomicReference<Throwable> thrown =
        new java.util.concurrent.atomic.AtomicReference<>();
    Thread t =
        new Thread(
            () -> {
              try {
                s.bindCarrier(0);
              } catch (Throwable e) {
                thrown.set(e);
              }
            });
    t.start();
    t.join(10000);
    boolean ise = thrown.get() instanceof IllegalStateException;
    boolean undisturbed = s.caps.get(0).carrier == Thread.currentThread();
    s.unbindCarrier(0);
    check("matrix: second live carrier faults", ise && !t.isAlive(), "no ISE");
    check("matrix: foreign holder undisturbed then released",
        undisturbed && s.caps.get(0).carrier == null, "disturbed");
  }

  // ------------------------------------------------------------ jar builders

  private static void writeJar(Path jar, Map<String, byte[]> files) throws Exception {
    try (JarOutputStream o = new JarOutputStream(Files.newOutputStream(jar))) {
      for (Map.Entry<String, byte[]> e : files.entrySet()) {
        o.putNextEntry(new JarEntry(e.getKey()));
        o.write(e.getValue());
        o.closeEntry();
      }
    }
  }

  private static Map<String, byte[]> ioJar(String internal, Scenario sc) {
    Map<String, byte[]> jar = new HashMap<>();
    jar.put(internal + ".class", entryModule(internal, sc));
    jar.put("hs/main/Main.link.json", ioManifest("Main", internal));
    return jar;
  }

  private static byte[] ioManifest(String module, String klass) {
    Map<String, Object> id =
        Map.of("entity", "binding", "module", module, "name", "main", "ns", "v", "unit", "main");
    Map<String, Object> fn = Map.of("id", id, "refs", List.of(), "kind", "function", "label", 0,
        "arity", 1, "arg_reps", List.of(), "result_reps", List.of("lifted"));
    return Json.render(Map.ofEntries(Map.entry("format", "ghc-jvm-link"), Map.entry("version", 3),
        Map.entry("rts_abi", Abi.RTS_ABI), Map.entry("unit", "main"), Map.entry("module", module),
        Map.entry("class", klass), Map.entry("bindings", List.of(fn)),
        Map.entry("imports", List.of()), Map.entry("statics", List.of()),
        Map.entry("constructors", List.of()), Map.entry("static_defs", List.of())))
        .getBytes(StandardCharsets.UTF_8);
  }

  private static final MethodTypeDesc MT_INFO_BLOCK_WITH_FORMAL = MethodTypeDesc.of(
      ClassDesc.of("ghcjvm.rts.Info"), ClassDesc.of("ghcjvm.rts.Code"), ConstantDescs.CD_int,
      ConstantDescs.CD_int, ConstantDescs.CD_String, ConstantDescs.CD_int, ConstantDescs.CD_int,
      ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int);

  /**
   * A generated module whose entry publishes the running fiber under
   * {@link #OWNED_KEY} on every call. CLEAN returns YIELD on the first call and
   * DONE on re-dispatch, and never mutates {@code f.next}. Status literals are
   * embedded ints: {@code Abi} is not loader-allowlisted.
   */
  private static byte[] entryModule(String name, Scenario sc) {
    ClassDesc self = ClassDesc.ofInternalName(name);
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
    ClassDesc registry = ClassDesc.of("ghcjvm.rts.CafRegistry");
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
        ConstantDescs.CD_Object.arrayType(), info.arrayType());
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.return_();
      });
      clb.withMethodBody("run",
          MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int, fiber),
          ClassFile.ACC_PUBLIC, cb -> {
            switch (sc) {
              case CLEAN -> {
                cb.getstatic(registry, "RUNTIME", registry);
                cb.ldc(OWNED_KEY);
                cb.invokevirtual(registry, "get",
                    MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_String));
                cb.astore(3);
                cb.getstatic(registry, "RUNTIME", registry);
                cb.ldc(OWNED_KEY);
                cb.aload(2);
                cb.invokevirtual(registry, "putIfAbsent", MethodTypeDesc.of(
                    ConstantDescs.CD_Object, ConstantDescs.CD_String, ConstantDescs.CD_Object));
                cb.pop();
                Label second = cb.newLabel();
                cb.aload(3);
                cb.ifnonnull(second);
                cb.ldc(Abi.YIELD);
                cb.ireturn();
                cb.labelBinding(second);
                cb.ldc(Abi.DONE);
                cb.ireturn();
              }
              case MESSAGE_FAULT -> {
                cb.getstatic(registry, "RUNTIME", registry);
                cb.ldc(OWNED_KEY);
                cb.aload(2);
                cb.invokevirtual(registry, "putIfAbsent", MethodTypeDesc.of(
                    ConstantDescs.CD_Object, ConstantDescs.CD_String, ConstantDescs.CD_Object));
                cb.pop();
                cb.aload(2);
                cb.ldc("matrix-fault");
                cb.invokevirtual(fiber, "fault",
                    MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_String));
                cb.ireturn();
              }
              case BARE_FAULT -> {
                cb.getstatic(registry, "RUNTIME", registry);
                cb.ldc(OWNED_KEY);
                cb.aload(2);
                cb.invokevirtual(registry, "putIfAbsent", MethodTypeDesc.of(
                    ConstantDescs.CD_Object, ConstantDescs.CD_String, ConstantDescs.CD_Object));
                cb.pop();
                cb.ldc(Abi.FAULT);
                cb.ireturn();
              }
              case USER_FAULT -> {
                ClassDesc hse = ClassDesc.of("ghcjvm.rts.HsException");
                cb.getstatic(registry, "RUNTIME", registry);
                cb.ldc(OWNED_KEY);
                cb.aload(2);
                cb.invokevirtual(registry, "putIfAbsent", MethodTypeDesc.of(
                    ConstantDescs.CD_Object, ConstantDescs.CD_String, ConstantDescs.CD_Object));
                cb.pop();
                cb.new_(hse);
                cb.dup();
                cb.ldc("user");
                cb.ldc("boom");
                cb.invokespecial(hse, "<init>", MethodTypeDesc.of(
                    ConstantDescs.CD_void, ConstantDescs.CD_String, ConstantDescs.CD_Object));
                cb.astore(3);
                cb.aload(2);
                cb.aload(3);
                cb.invokevirtual(
                    fiber, "raise", MethodTypeDesc.of(ConstantDescs.CD_int, hse));
                cb.ireturn();
              }
              case HOST_ERROR -> {
                cb.getstatic(registry, "RUNTIME", registry);
                cb.ldc(OWNED_KEY);
                cb.aload(2);
                cb.invokevirtual(registry, "putIfAbsent", MethodTypeDesc.of(
                    ConstantDescs.CD_Object, ConstantDescs.CD_String, ConstantDescs.CD_Object));
                cb.pop();
                cb.aconst_null();
                cb.arraylength();
                cb.pop();
                cb.ldc(Abi.FAULT);
                cb.ireturn();
              }
              case SOE_ERROR -> {
                cb.getstatic(registry, "RUNTIME", registry);
                cb.ldc(OWNED_KEY);
                cb.aload(2);
                cb.invokevirtual(registry, "putIfAbsent", MethodTypeDesc.of(
                    ConstantDescs.CD_Object, ConstantDescs.CD_String, ConstantDescs.CD_Object));
                cb.pop();
                cb.aload(0);
                cb.iload(1);
                cb.aload(2);
                cb.invokevirtual(self, "run", MethodTypeDesc.of(
                    ConstantDescs.CD_int, ConstantDescs.CD_int, fiber));
                cb.ireturn();
              }
              case BLOCK_IDLE -> {
                cb.getstatic(registry, "RUNTIME", registry);
                cb.ldc(OWNED_KEY);
                cb.aload(2);
                cb.invokevirtual(registry, "putIfAbsent", MethodTypeDesc.of(
                    ConstantDescs.CD_Object, ConstantDescs.CD_String, ConstantDescs.CD_Object));
                cb.pop();
                cb.ldc(Abi.BLOCK);
                cb.ireturn();
              }
              case GUARD_CLEAN, GUARD_BREACH -> {
                cb.getstatic(registry, "RUNTIME", registry);
                cb.ldc(OWNED_KEY);
                cb.aload(2);
                cb.invokevirtual(registry, "putIfAbsent", MethodTypeDesc.of(
                    ConstantDescs.CD_Object, ConstantDescs.CD_String, ConstantDescs.CD_Object));
                cb.pop();
                cb.aload(2);
                cb.getfield(fiber, "yields", ConstantDescs.CD_long);
                cb.ldc(sc == Scenario.GUARD_CLEAN ? 99999L : 200000L);
                cb.lcmp();
                Label toDone = cb.newLabel();
                cb.ifge(toDone);
                cb.ldc(Abi.YIELD);
                cb.ireturn();
                cb.labelBinding(toDone);
                cb.ldc(Abi.DONE);
                cb.ireturn();
              }
              case LEGACY_DONE -> {
                cb.ldc(Abi.DONE);
                cb.ireturn();
              }
            }
          });
      clb.withMethodBody("info", MethodTypeDesc.of(info, ConstantDescs.CD_int),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.aload(0);
            cb.iload(1);
            cb.ldc(Abi.FUNCTION);
            cb.ldc(name);
            cb.iconst_0();
            cb.iconst_0();
            cb.iconst_1();
            cb.iconst_0();
            cb.iconst_0();
            cb.invokestatic(
                ClassDesc.of("ghcjvm.rts.Info"), "blockWithFormal", MT_INFO_BLOCK_WITH_FORMAL);
            cb.areturn();
          });
    });
  }
}
