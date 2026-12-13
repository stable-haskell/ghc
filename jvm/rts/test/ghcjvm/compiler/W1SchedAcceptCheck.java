// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.W1SchedAcceptBridge;
import java.io.File;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;

/**
 * Scheduling-accept --io consumer: fork/MVar handoff, delay#,
 * stdin-wait, stdin-wait-wakeup, timer-handoff, and timer-leftover
 * production probes from {@code
 * tests/primops/fixtures/scheduling-accept/Main.hs}, plus the
 * deterministic timer-pump suites.
 *
 * <p>STATUS: source-ready, capture-owed (corpus); runnable now
 * (selftest, pump). Corpus modes drive the real production launcher
 * ({@code ghcjvm.rts.Main --io} on the built {@code program.jar})
 * and compare stdout bytes exactly. EOF-profile probes run with
 * stdin from {@code /dev/null}; the wakeup probe runs with stdin a
 * live-empty pipe fed one byte after the stderr ready marker
 * (bounded synchronization, no fixed sleep). A missing program jar
 * refuses loudly (integrator-owned FE/JSTG capture window). The
 * known {@code root idle nonterminal} fault signature on a timer
 * leg is a pump REGRESSION (fail, never a vacuous pass, never
 * misreported as a byte mismatch).
 *
 * <p>Modes: {@code --selftest} pins oracle bytes, literal lengths,
 * the pump-fault matcher, the wakeup feed spec, refusal paths, and
 * usage (runnable now, no build); {@code --pump} runs the
 * deterministic VIRTUAL-timer mechanism and production-beat
 * contract suites (runnable now, needs the built RTS classes);
 * {@code --canceldrive} runs the cancel-drive full-rootdrive
 * regression (runnable now, needs the built RTS classes);
 * {@code --sched | --timer | --stdin | --wakeup | --handoff |
 * --leftover | --all} run corpus probes against jars (refuse
 * pre-capture, qualify post-capture).
 */
public final class W1SchedAcceptCheck {
  private W1SchedAcceptCheck() {}

  static final String ENTRY_SCHED = "Main.probeSched";
  static final String ENTRY_TIMER = "Main.probeTimer";
  static final String ENTRY_STDIN = "Main.probeStdin";
  static final String ENTRY_WAKEUP = "Main.probeStdinWakeup";
  static final String ENTRY_HANDOFF = "Main.probeTimerHandoff";
  static final String ENTRY_LEFTOVER = "Main.probeTimerLeftover";

  static final byte[] WANT_SCHED = bytes("sched:ok\n");
  static final byte[] WANT_TIMER = bytes("timer:ok\n");
  static final byte[] WANT_STDIN = bytes("stdin:ok\n");
  static final byte[] WANT_WAKEUP = bytes("wakeup:ok\n");
  static final byte[] WANT_HANDOFF = bytes("handoff:ok\n");
  static final byte[] WANT_LEFTOVER = bytes("leftover:ok\n");
  static final byte[] WANT_FAIL = bytes("FAIL\n");
  static final byte[] WANT_NATIVE_ALL =
      bytes("sched:ok\ntimer:ok\nstdin:ok\nwakeup:ok\nhandoff:ok\nleftover:ok\n");

  private static final long RUN_TIMEOUT_MS = 60_000L;

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static byte[] bytes(String text) {
    return text.getBytes(StandardCharsets.UTF_8);
  }

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok " + name);
    } else {
      System.out.println("FAIL " + name + ": " + detail);
      FAILURES.add(name);
    }
  }

  private record Config(String probe, String rtsJar, String programJar, String javaExe,
      List<String> extraCp) {}

  private static Config parse(String[] args) {
    String probe = null;
    String rtsJar = null;
    String programJar = null;
    String javaExe = "java";
    List<String> extraCp = new ArrayList<>();
    for (int i = 0; i < args.length; i++) {
      switch (args[i]) {
        case "--sched", "--timer", "--stdin", "--wakeup", "--handoff", "--leftover", "--all" -> {
          if (probe != null) {
            throw new IllegalArgumentException("one probe flag only");
          }
          probe = args[i];
        }
        case "--rts" -> rtsJar = next(args, i++);
        case "--program" -> programJar = next(args, i++);
        case "--java" -> javaExe = next(args, i++);
        case "--cp" -> extraCp.add(next(args, i++));
        default -> throw new IllegalArgumentException("unknown argument: " + args[i]);
      }
    }
    if (probe == null) {
      throw new IllegalArgumentException(
          "need --sched | --timer | --stdin | --wakeup | --handoff | --leftover | --all");
    }
    if (rtsJar == null || programJar == null) {
      throw new IllegalArgumentException("need --rts RTS.jar --program PROGRAM.jar");
    }
    return new Config(probe, rtsJar, programJar, javaExe, List.copyOf(extraCp));
  }

  private static String next(String[] args, int i) {
    if (i + 1 >= args.length) {
      throw new IllegalArgumentException("flag " + args[i] + " needs a value");
    }
    return args[i + 1];
  }

  private static void corpus(Config cfg) throws Exception {
    if (!Files.isRegularFile(Path.of(cfg.rtsJar()))) {
      throw new AssertionError("FAIL scheduling-accept: RTS jar missing: " + cfg.rtsJar()
          + "; run `make jvm` or pass the built ghc-jvm-rts.jar. Refusing, not skipping.");
    }
    List<String> classpath = new ArrayList<>();
    classpath.add(cfg.rtsJar());
    classpath.addAll(cfg.extraCp());
    List<String[]> probes = switch (cfg.probe()) {
      case "--sched" -> List.<String[]>of(new String[] {"sched", ENTRY_SCHED});
      case "--timer" -> List.<String[]>of(new String[] {"timer", ENTRY_TIMER});
      case "--stdin" -> List.<String[]>of(new String[] {"stdin", ENTRY_STDIN});
      case "--wakeup" -> List.<String[]>of(new String[] {"wakeup", ENTRY_WAKEUP});
      case "--handoff" -> List.<String[]>of(new String[] {"handoff", ENTRY_HANDOFF});
      case "--leftover" -> List.<String[]>of(new String[] {"leftover", ENTRY_LEFTOVER});
      default -> List.<String[]>of(new String[] {"sched", ENTRY_SCHED},
          new String[] {"timer", ENTRY_TIMER}, new String[] {"stdin", ENTRY_STDIN},
          new String[] {"wakeup", ENTRY_WAKEUP}, new String[] {"handoff", ENTRY_HANDOFF},
          new String[] {"leftover", ENTRY_LEFTOVER});
    };
    for (String[] probe : probes) {
      runProbe(cfg, classpath, probe[0], probe[1]);
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("schedaccept-corpus " + probes.size() + "/" + probes.size());
  }

  private static void runProbe(Config cfg, List<String> classpath, String name, String entry)
      throws Exception {
    byte[] want = switch (name) {
      case "sched" -> WANT_SCHED;
      case "timer" -> WANT_TIMER;
      case "wakeup" -> WANT_WAKEUP;
      case "handoff" -> WANT_HANDOFF;
      case "leftover" -> WANT_LEFTOVER;
      default -> WANT_STDIN;
    };
    W1SchedAcceptBridge.RunResult r = name.equals("wakeup")
        ? W1SchedAcceptBridge.runIoProgramFeed(cfg.javaExe(), classpath, cfg.programJar(), entry,
            RUN_TIMEOUT_MS, W1SchedAcceptBridge.WAKEUP_FEED)
        : W1SchedAcceptBridge.runIoProgram(
            cfg.javaExe(), classpath, cfg.programJar(), entry, RUN_TIMEOUT_MS);
    if ((name.equals("timer") || name.equals("handoff")) && r.exit() != 0
        && W1SchedAcceptBridge.isTimerPumpFault(r.stderr())) {
      throw new AssertionError("FAIL scheduling-accept " + name + ": timer-pump regression:"
          + " runIo must hold a run-queue-idle root across timer waits (the R5"
          + " waitForeignRoot owned-handle scan); an idle-nonterminal fault here is an RTS"
          + " defect, never a pass and never a byte mismatch. stderr tail: " + tail(r.stderr()));
    }
    check(name + ": exit 0", r.exit() == 0, "exit=" + r.exit() + " stderr=" + tail(r.stderr()));
    try {
      W1SchedAcceptBridge.expectBytes(name, want, r.stdout());
      check(name + ": stdout bytes", true, "");
    } catch (AssertionError mismatch) {
      check(name + ": stdout bytes", false,
          mismatch.getMessage() + " stderr=" + tail(r.stderr()));
    }
  }

  private static String tail(String stderr) {
    String clean = stderr.replace("\n", "\\n");
    return clean.length() > 400 ? clean.substring(clean.length() - 400) : clean;
  }

  private static void selftest() throws Exception {
    // Oracle byte pins (hand literals; the fixture must emit exactly these).
    check("bytes: sched", new String(WANT_SCHED, StandardCharsets.UTF_8).equals("sched:ok\n")
        && WANT_SCHED.length == 9, "len=" + WANT_SCHED.length);
    check("bytes: timer", new String(WANT_TIMER, StandardCharsets.UTF_8).equals("timer:ok\n")
        && WANT_TIMER.length == 9, "len=" + WANT_TIMER.length);
    check("bytes: stdin", new String(WANT_STDIN, StandardCharsets.UTF_8).equals("stdin:ok\n")
        && WANT_STDIN.length == 9, "len=" + WANT_STDIN.length);
    check("bytes: wakeup",
        new String(WANT_WAKEUP, StandardCharsets.UTF_8).equals("wakeup:ok\n")
            && WANT_WAKEUP.length == 10,
        "len=" + WANT_WAKEUP.length);
    check("bytes: handoff",
        new String(WANT_HANDOFF, StandardCharsets.UTF_8).equals("handoff:ok\n")
            && WANT_HANDOFF.length == 11,
        "len=" + WANT_HANDOFF.length);
    check("bytes: leftover",
        new String(WANT_LEFTOVER, StandardCharsets.UTF_8).equals("leftover:ok\n")
            && WANT_LEFTOVER.length == 12,
        "len=" + WANT_LEFTOVER.length);
    check("bytes: fail", new String(WANT_FAIL, StandardCharsets.UTF_8).equals("FAIL\n")
        && WANT_FAIL.length == 5, "len=" + WANT_FAIL.length);
    check("bytes: native-all",
        new String(WANT_NATIVE_ALL, StandardCharsets.UTF_8)
                .equals("sched:ok\ntimer:ok\nstdin:ok\nwakeup:ok\nhandoff:ok\nleftover:ok\n")
            && WANT_NATIVE_ALL.length == 60,
        "len=" + WANT_NATIVE_ALL.length);
    // Entries are distinct stable binders under module Main (never
    // GHC-generated wrappers, the mythreadid rule).
    Set<String> entries = new HashSet<>(List.of(ENTRY_SCHED, ENTRY_TIMER, ENTRY_STDIN,
        ENTRY_WAKEUP, ENTRY_HANDOFF, ENTRY_LEFTOVER));
    check("entries: distinct Main binders",
        entries.size() == 6 && entries.stream().allMatch(e -> e.startsWith("Main.probe")),
        entries.toString());
    // Wakeup feed spec: the pinned stderr marker and stdin byte. No
    // fixed delay anywhere on this path: the feed is causally after
    // the marker, bounded by the run cap.
    W1SchedAcceptBridge.FeedSpec feed = W1SchedAcceptBridge.WAKEUP_FEED;
    check("feed: pinned marker",
        feed.marker() != null
            && new String(feed.marker(), StandardCharsets.UTF_8).equals("RDY\n")
            && feed.marker().length == 4,
        "marker=" + (feed.marker() == null ? "null"
            : new String(feed.marker(), StandardCharsets.UTF_8).replace("\n", "\\n")));
    check("feed: pinned byte", feed.value() == (byte) 'x', "value=" + feed.value());
    check("feed: bounded by run cap", RUN_TIMEOUT_MS > 0, "cap=" + RUN_TIMEOUT_MS);
    // Child argv carries the FFM native-access grant the fd-wait legs
    // require (FdWaitOps poll/select bind); pinned here so a dropped
    // grant fails the runnable-now selftest, never a corpus leg.
    check("argv: native-access grant",
        W1SchedAcceptBridge.NATIVE_ACCESS_GRANT.equals("--enable-native-access=ALL-UNNAMED"),
        W1SchedAcceptBridge.NATIVE_ACCESS_GRANT);
    // Feed guards: missing jar refuses before any spawn; a null
    // feed, an empty marker, or a nonpositive timeout is a usage
    // error, also before any spawn (an empty temp jar reaches the
    // guard).
    try {
      W1SchedAcceptBridge.runIoProgramFeed(
          "java", List.of("rts.jar"), "/nonexistent/program.jar", ENTRY_WAKEUP, 1000,
          W1SchedAcceptBridge.WAKEUP_FEED);
      check("refuse: feed-missing-jar", false, "missing jar accepted");
    } catch (AssertionError e) {
      check("refuse: feed-missing-jar",
          e.getMessage().contains("integrator") && e.getMessage().contains("Refusing"),
          e.getMessage());
    }
    Path tmpJar = Files.createTempFile("schedaccept-guard-", ".jar");
    try {
      expectFeedGuard(tmpJar, null, 1000, "null");
      expectFeedGuard(tmpJar, new W1SchedAcceptBridge.FeedSpec(null, (byte) 'x'), 1000, "null-mark");
      expectFeedGuard(
          tmpJar, new W1SchedAcceptBridge.FeedSpec(new byte[0], (byte) 'x'), 1000, "empty-mark");
      expectFeedGuard(tmpJar, W1SchedAcceptBridge.WAKEUP_FEED, 0, "zero-timeout");
      expectFeedGuard(tmpJar, W1SchedAcceptBridge.WAKEUP_FEED, -5, "negative-timeout");
    } finally {
      Files.deleteIfExists(tmpJar);
    }
    // Pump-fault matcher: positive plus near-miss negatives.
    check("pump: positive",
        W1SchedAcceptBridge.isTimerPumpFault(
            "ghc-jvm: fault: root idle nonterminal: status=1 state=BLOCKED"),
        "no match");
    check("pump: empty", !W1SchedAcceptBridge.isTimerPumpFault(""), "false positive");
    check("pump: null", !W1SchedAcceptBridge.isTimerPumpFault(null), "false positive");
    check("pump: near-miss",
        !W1SchedAcceptBridge.isTimerPumpFault("root idle terminal: status=0"),
        "false positive");
    check("pump: other-fault",
        !W1SchedAcceptBridge.isTimerPumpFault("ghc-jvm: fault: bad file descriptor"),
        "false positive");
    // Comparator: equal passes, any deviation fails closed.
    try {
      W1SchedAcceptBridge.expectBytes("self", WANT_SCHED, bytes("sched:ok\n"));
      check("cmp: equal", true, "");
    } catch (AssertionError e) {
      check("cmp: equal", false, e.getMessage());
    }
    try {
      W1SchedAcceptBridge.expectBytes("self", WANT_SCHED, WANT_FAIL);
      check("cmp: mismatch-refuses", false, "FAIL bytes accepted as sched");
    } catch (AssertionError e) {
      check("cmp: mismatch-refuses", e.getMessage().contains("FAIL"), e.getMessage());
    }
    try {
      W1SchedAcceptBridge.expectBytes("self", WANT_SCHED, bytes("sched:ok"));
      check("cmp: truncation-refuses", false, "missing newline accepted");
    } catch (AssertionError e) {
      check("cmp: truncation-refuses", true, "");
    }
    // Missing program jar refuses loudly (no java launched).
    try {
      W1SchedAcceptBridge.runIoProgram(
          "java", List.of("rts.jar"), "/nonexistent/program.jar", ENTRY_SCHED, 1000);
      check("refuse: missing-jar", false, "missing jar accepted");
    } catch (AssertionError e) {
      check("refuse: missing-jar",
          e.getMessage().contains("integrator") && e.getMessage().contains("Refusing"),
          e.getMessage());
    }
    // Usage: probe flag required, jars required, unknown flags refused.
    expectUsage(new String[] {}, "empty");
    expectUsage(new String[] {"--sched"}, "missing-jars");
    expectUsage(new String[] {"--bogus", "--rts", "a", "--program", "b"}, "unknown-flag");
    expectUsage(new String[] {"--sched", "--timer", "--rts", "a", "--program", "b"},
        "two-probes");
    expectUsage(new String[] {"--pump", "--rts", "a", "--program", "b"}, "mode-as-probe");
    Config ok =
        parse(new String[] {"--all", "--rts", "r.jar", "--program", "p.jar", "--java", "/bin/j"});
    check("usage: valid", ok.probe().equals("--all") && ok.javaExe().equals("/bin/j"),
        "parse");
    Config handoff = parse(new String[] {"--handoff", "--rts", "r.jar", "--program", "p.jar"});
    check("usage: handoff", handoff.probe().equals("--handoff"), "parse");
    Config leftover = parse(new String[] {"--leftover", "--rts", "r.jar", "--program", "p.jar"});
    check("usage: leftover", leftover.probe().equals("--leftover"), "parse");
    // EOF-stdin precondition for corpus runs: the resolved source
    // exists and reads EOF immediately (whether /dev/null or the
    // empty-temp fallback).
    File eof = W1SchedAcceptBridge.stdinEof();
    check("stdin: eof-source exists", eof.isFile(), String.valueOf(eof));
    int first;
    try (java.io.InputStream in = Files.newInputStream(eof.toPath())) {
      first = in.read();
    }
    check("stdin: eof-source reads EOF", first == -1, "byte=" + first);
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("schedaccept-checks " + passed + " passed, 0 failed");
  }

  private static void expectUsage(String[] args, String name) {
    try {
      parse(args);
      check("usage: " + name + "-refused", false, "accepted");
    } catch (IllegalArgumentException e) {
      check("usage: " + name + "-refused", true, "");
    }
  }

  private static void expectFeedGuard(
      Path programJar, W1SchedAcceptBridge.FeedSpec feed, long timeoutMs, String name) {
    try {
      W1SchedAcceptBridge.runIoProgramFeed(
          "java", List.of("rts.jar"), programJar.toString(), ENTRY_WAKEUP, timeoutMs, feed);
      check("feed-guard: " + name + "-refused", false, "accepted");
    } catch (IllegalArgumentException e) {
      check("feed-guard: " + name + "-refused", true, "");
    } catch (Exception e) {
      check("feed-guard: " + name + "-refused", false, "wrong failure: " + e);
    }
  }

  private static void runPump(String name, Runnable scenario) {
    try {
      scenario.run();
      check("pump: " + name, true, "");
    } catch (AssertionError e) {
      check("pump: " + name, false, String.valueOf(e.getMessage()));
    } catch (Throwable t) {
      check("pump: " + name, false, "unexpected " + t);
    }
  }

  /**
   * Deterministic timer-pump suites: the mechanism scenarios prove
   * idle-then-wake-then-observe at the scheduler level; the contract
   * scenarios probe the production {@code Main.waitForeignRoot}
   * beat. Needs the built RTS classes on the classpath. The hold
   * scenario is failing-first against the pre-pump tree (owner:
   * integrator, R5 owned-handle scan).
   */
  private static void pump() {
    runPump("mechanism-handoff", W1SchedAcceptBridge::pumpMechanismHandoff);
    runPump("mechanism-done-quiesce", W1SchedAcceptBridge::pumpMechanismDoneQuiesce);
    runPump("mechanism-cancel", W1SchedAcceptBridge::pumpMechanismCancelRelease);
    runPump("contract-hold", W1SchedAcceptBridge::pumpContractHold);
    runPump("contract-done-release", W1SchedAcceptBridge::pumpContractDoneRelease);
    runPump("contract-cancel-applied", W1SchedAcceptBridge::pumpContractCancelApplied);
    runPump("contract-cancel-pending", W1SchedAcceptBridge::pumpContractCancelPending);
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("schedaccept-pump " + passed + " passed, 0 failed");
  }

  private static void runCancel(String name, Runnable scenario) {
    try {
      scenario.run();
      check("canceldrive: " + name, true, "");
    } catch (AssertionError e) {
      check("canceldrive: " + name, false, String.valueOf(e.getMessage()));
    } catch (Throwable t) {
      check("canceldrive: " + name, false, "unexpected " + t);
    }
  }

  /**
   * Cancel-drive full-rootdrive regression (Goal 0028): both gated
   * cancel windows after the last idle drain, each driven through the
   * real {@code Main.awaitForeignRoot} loop to the real snapshot
   * verdict. Needs the built RTS classes on the classpath.
   */
  private static void canceldrive() {
    runCancel("posted-wake", W1SchedAcceptBridge::cancelDrivePostedWake);
    runCancel("withheld-wake", W1SchedAcceptBridge::cancelDriveWithheldWake);
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("schedaccept-canceldrive " + passed + " passed, 0 failed");
  }

  /**
   * Exit-overtake regression (Goal 0028): an exit published at the
   * false-wait/cancel-release boundary ends the wait with no
   * side-effect dispatch, and an overtake during safe-exit cleanup
   * abandons the C-finalizer drain. Needs the built RTS classes.
   */
  private static void exitovertake() {
    runCancel("release-boundary", W1SchedAcceptBridge::exitOvertakeAtReleaseBoundary);
    runCancel("drain-abandon", W1SchedAcceptBridge::exitOvertakeAbandonsCFinalizerDrain);
    runCancel("signal-routing", W1SchedAcceptBridge::exitSignalTerminalRouting);
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("schedaccept-exitovertake " + passed + " passed, 0 failed");
  }

  public static void main(String[] args) throws Exception {
    if (args.length == 1 && args[0].equals("--selftest")) {
      selftest();
      return;
    }
    if (args.length == 1 && args[0].equals("--pump")) {
      pump();
      return;
    }
    if (args.length == 1 && args[0].equals("--canceldrive")) {
      canceldrive();
      return;
    }
    if (args.length == 1 && args[0].equals("--exitovertake")) {
      exitovertake();
      return;
    }
    try {
      corpus(parse(args));
    } catch (IllegalArgumentException e) {
      throw new IllegalArgumentException("usage: W1SchedAcceptCheck --selftest | --pump"
          + " | --canceldrive | --exitovertake"
          + " | (--sched|--timer|--stdin|--wakeup|--handoff|--leftover|--all)"
          + " --rts RTS.jar --program PROGRAM.jar [--java EXE] [--cp EXTRA.jar]: "
          + e.getMessage(), e);
    }
  }
}
