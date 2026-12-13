// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * Phase 28 program-argv launcher for stock upstream {@code runtests.py}
 * executables.
 *
 * <p>Usage: {@code java ... ghcjvm.rts.StockTestsuiteLauncher
 * <program.jar> <Module.main> <argv0> [prog_args...]}. Links
 * {@code Module.main} plus the {@code flushStdHandles} shutdown root,
 * captures the pre-separated program argv (Haskell {@code getProgName} /
 * {@code getArgs} view), runs the same {@link Main#runIo} path as
 * {@code Main --io}, and exits with the same status contract.
 *
 * <p>Lives in the compiler-test tree (never {@code jvm/rts/}) but in
 * package {@code ghcjvm.rts}, so the package-private {@code Main} seam
 * ({@code signalTerminalRequest}, {@code readJar}, {@code runIo},
 * {@code deliverSignalTerminal}, {@code hsExit},
 * {@code flushLibcStdioForProcessExit}) and the {@code NativeBootstrap}
 * selectors stay reachable without widening the RTS API.
 */
public final class StockTestsuiteLauncher {
  private StockTestsuiteLauncher() {}

  public static void main(String[] argv) {
    long initStartNs = System.nanoTime();
    if (argv.length < 3) {
      System.err.println(
          "usage: StockTestsuiteLauncher PROGRAM.jar Module.main argv0 [args...]");
      System.exit(Main.hsExit(Abi.EXIT_USAGE));
      return;
    }
    String jar = argv[0];
    String entry = argv[1];
    String argv0 = argv[2];
    List<String> rawArgs = Arrays.asList(Arrays.copyOfRange(argv, 3, argv.length));
    List<String> progArgs = splitProgArgs(rawArgs);
    RtsStatsSpec statsSpec = parseRtsStats(rawArgs);
    int dot = entry.lastIndexOf('.');
    if (dot <= 0 || dot == entry.length() - 1) {
      System.err.println("ghc-jvm: entry must be Module.name");
      System.exit(Main.hsExit(Abi.EXIT_USAGE));
      return;
    }
    if (System.getProperty("ghcjvm.allowUserFfi") == null) {
      System.setProperty("ghcjvm.allowUserFfi", "true");
    }
    if (System.getProperty("ghcjvm.program.jar") == null) {
      System.setProperty("ghcjvm.program.jar", jar);
    }
    resetInheritedIgnoredSignals();
    String mod = entry.substring(0, dot);
    String name = entry.substring(dot + 1);
    Main.signalTerminalRequest = null;
    try {
      NativeBootstrap.selectNative();
      NativeBootstrap.selectSignalNative();
    } catch (IllegalStateException e) {
      System.err.println("ghc-jvm: native profile selection failed: " + e.getMessage());
      System.exit(Main.hsExit(Abi.EXIT_LOAD));
      return;
    }
    Linker linker;
    Info[] roots;
    try {
      java.util.Map<String, byte[]> jarFiles = Main.readJar(jar);
      linker = new Linker(jarFiles);
      if ("Main".equals(mod) && "main".equals(name)) {
        java.util.Map<String, Object> zcMainRoot = java.util.Map.of(
            "entity", "binding",
            "unit", "main",
            "module", ":Main",
            "name", "main",
            "ns", "v");
        try {
          roots = linker.linkRoot(zcMainRoot, mod, 1, List.of(), List.of("lifted"));
        } catch (Linker.Refused noZcMain) {
          if (noZcMain.getMessage() != null
              && noZcMain.getMessage().startsWith("no exported root binding ")) {
            roots = linker.linkUnion(mod, name, 1, List.of(), List.of("lifted"),
                "GHC.Internal.TopHandler", "flushStdHandles", 1, List.of(), List.of("lifted"));
          } else {
            throw noZcMain;
          }
        }
      } else {
        roots = linker.linkUnion(mod, name, 1, List.of(), List.of("lifted"),
            "GHC.Internal.TopHandler", "flushStdHandles", 1, List.of(), List.of("lifted"));
      }
      // The C-driven callback exit path (foreign export ccall) flushes
      // buffered Haskell stdout/stderr by driving this same linked entry
      // before terminating the process with the ExitCode status.
      MallocOps.registerShutdownFlush(roots[1]);
    } catch (Linker.Refused e) {
      System.err.println("ghc-jvm: link refused: " + e.getMessage());
      System.exit(Main.hsExit(Abi.EXIT_LINK));
      return;
    } catch (Loader.Rejected | Json.Refused | IOException e) {
      System.err.println("ghc-jvm: load failed: " + e.getMessage());
      System.exit(Main.hsExit(Abi.EXIT_LOAD));
      return;
    } catch (LinkageError e) {
      System.err.println("ghc-jvm: load failed: " + e);
      System.exit(Main.hsExit(Abi.EXIT_LOAD));
      return;
    } catch (StackOverflowError e) {
      System.err.println("ghc-jvm: load failed: host StackOverflowError while linking");
      System.exit(Main.hsExit(Abi.EXIT_LOAD));
      return;
    } catch (RuntimeException e) {
      System.err.println("ghc-jvm: load failed: " + e);
      System.exit(Main.hsExit(Abi.EXIT_LOAD));
      return;
    }
    ProgramArgv captured;
    try {
      captured = ProgramArgv.capture(argv0, progArgs);
    } catch (IllegalStateException e) {
      System.err.println("ghc-jvm: " + e.getMessage());
      System.exit(Main.hsExit(Abi.EXIT_LOAD));
      return;
    }
    long mutStartNs = System.nanoTime();
    int status = Main.runIo(jar, roots[0], roots[1], Abi.DEFAULT_FUEL,
        2_097_152, false, false, linker, captured);
    long mutEndNs = System.nanoTime();
    if (status == Main.SIGNAL_TERMINAL_PENDING) {
      status = Main.deliverSignalTerminal();
    }
    if (statsSpec != null && statsSpec.target != null) {
      writeRtsStats(statsSpec.target, statsSpec.machineReadable, initStartNs, mutStartNs, mutEndNs);
    }
    Main.flushLibcStdioForProcessExit();
    System.exit(Main.hsExit(status));
  }

  @SuppressWarnings("restricted")
  private static void resetInheritedIgnoredSignals() {
    try {
      var linker = java.lang.foreign.Linker.nativeLinker();
      var sigSym = linker.defaultLookup().find("signal");
      if (sigSym.isPresent()) {
        var mh =
            linker.downcallHandle(
                sigSym.get(),
                java.lang.foreign.FunctionDescriptor.of(
                    java.lang.foreign.ValueLayout.ADDRESS,
                    java.lang.foreign.ValueLayout.JAVA_INT,
                    java.lang.foreign.ValueLayout.ADDRESS));
        // SIGPIPE (13) and SIGXFSZ (25): reset Python-inherited SIG_IGN to SIG_DFL (0)
        for (int sig : new int[] {13, 25}) {
          var unused =
              (java.lang.foreign.MemorySegment)
                  mh.invokeExact(sig, java.lang.foreign.MemorySegment.NULL);
        }
      }
    } catch (Throwable ignored) {
    }
  }

  private static final class RtsStatsSpec {
    final String target;
    final boolean machineReadable;

    RtsStatsSpec(String target, boolean machineReadable) {
      this.target = target;
      this.machineReadable = machineReadable;
    }
  }

  /**
   * Split raw launcher args into program args (RtsFlags.c): {@code +RTS ...
   * -RTS} / {@code --RTS} groups are consumed, and {@code --} is passed
   * through to the program along with everything after it, disabling all
   * further {@code +RTS} / {@code -RTS} processing (pinned
   * {@code rts/RtsFlags.c}: "The '--' argument is passed through to the
   * program, but disables all further +RTS ... -RTS processing").
   */
  public static List<String> splitProgArgs(List<String> raw) {
    List<String> prog = new ArrayList<>();
    int i = 0;
    int n = raw.size();
    while (i < n) {
      String tok = raw.get(i);
      if ("--".equals(tok)) {
        prog.add(tok);
        prog.addAll(raw.subList(i + 1, n));
        break;
      }
      if ("+RTS".equals(tok)) {
        i++;
        while (i < n) {
          String r = raw.get(i);
          if ("-RTS".equals(r) || "--RTS".equals(r) || "--".equals(r)) {
            break;
          }
          i++;
        }
        if (i < n && ("-RTS".equals(raw.get(i)) || "--RTS".equals(raw.get(i)))) {
          i++;
        }
      } else {
        prog.add(tok);
        i++;
      }
    }
    return prog;
  }

  private static RtsStatsSpec parseRtsStats(List<String> raw) {
    String statsTarget = null;
    boolean machineReadable = false;
    int i = 0;
    int n = raw.size();
    while (i < n) {
      String tok = raw.get(i);
      if ("--".equals(tok)) {
        break;
      }
      if ("+RTS".equals(tok)) {
        i++;
        while (i < n) {
          String rt = raw.get(i);
          if ("-RTS".equals(rt) || "--RTS".equals(rt) || "--".equals(rt)) {
            break;
          }
          if ("--machine-readable".equals(rt)) {
            machineReadable = true;
          } else if ("-t".equals(rt)) {
            if (i + 1 < n && !raw.get(i + 1).startsWith("-")) {
              statsTarget = raw.get(i + 1);
              i++;
            } else {
              statsTarget = "stderr";
            }
          } else if (rt.startsWith("-t")) {
            String rest = rt.substring(2);
            statsTarget = rest.isEmpty() ? "stderr" : rest;
          }
          i++;
        }
        if (i < n && ("-RTS".equals(raw.get(i)) || "--RTS".equals(raw.get(i)))) {
          i++;
        }
      } else {
        i++;
      }
    }
    return new RtsStatsSpec(statsTarget, machineReadable);
  }

  private static void writeRtsStats(
      String target,
      boolean machineReadable,
      long initStartNs,
      long mutStartNs,
      long mutEndNs) {
    long bytesAllocated = Math.max(0L, Main.lastRootBytesAllocated);
    long usedHeap = 0L;
    long maxHeap = 0L;
    try {
      var mem = java.lang.management.ManagementFactory.getMemoryMXBean().getHeapMemoryUsage();
      usedHeap = Math.max(0L, mem.getUsed());
      maxHeap = Math.max(usedHeap, mem.getCommitted());
    } catch (Throwable ignored) {
      Runtime rt = Runtime.getRuntime();
      maxHeap = Math.max(0L, rt.totalMemory());
      usedHeap = Math.max(0L, maxHeap - rt.freeMemory());
    }
    if (bytesAllocated == 0L) {
      bytesAllocated = usedHeap;
    }
    long numGcs = 0L;
    long gcTimeMs = 0L;
    try {
      for (var gc : java.lang.management.ManagementFactory.getGarbageCollectorMXBeans()) {
        long c = gc.getCollectionCount();
        if (c > 0) {
          numGcs += c;
        }
        long t = gc.getCollectionTime();
        if (t > 0) {
          gcTimeMs += t;
        }
      }
    } catch (Throwable ignored) {
    }
    long peakMb = Math.max(1L, (maxHeap + (1024L * 1024L - 1L)) / (1024L * 1024L));
    double initWallSec = Math.max(0.0, (mutStartNs - initStartNs) / 1_000_000_000.0);
    double gcWallSec = Math.max(0.0, gcTimeMs / 1000.0);
    double totalMutWallSec = Math.max(0.0, (mutEndNs - mutStartNs) / 1_000_000_000.0);
    double mutWallSec = Math.max(0.0, totalMutWallSec - gcWallSec);
    String initStr = String.format(java.util.Locale.ROOT, "%.3f", initWallSec);
    String mutStr = String.format(java.util.Locale.ROOT, "%.3f", mutWallSec);
    String gcStr = String.format(java.util.Locale.ROOT, "%.3f", gcWallSec);
    String body;
    if (machineReadable) {
      body =
          " [(\"bytes allocated\", \"" + bytesAllocated + "\")\n"
              + " ,(\"num_GCs\", \"" + numGcs + "\")\n"
              + " ,(\"average_bytes_used\", \"" + usedHeap + "\")\n"
              + " ,(\"max_bytes_used\", \"" + maxHeap + "\")\n"
              + " ,(\"num_byte_usage_samples\", \"1\")\n"
              + " ,(\"peak_megabytes_allocated\", \"" + peakMb + "\")\n"
              + " ,(\"init_cpu_seconds\", \"" + initStr + "\")\n"
              + " ,(\"init_wall_seconds\", \"" + initStr + "\")\n"
              + " ,(\"mut_cpu_seconds\", \"" + mutStr + "\")\n"
              + " ,(\"mut_wall_seconds\", \"" + mutStr + "\")\n"
              + " ,(\"GC_cpu_seconds\", \"" + gcStr + "\")\n"
              + " ,(\"GC_wall_seconds\", \"" + gcStr + "\")\n"
              + " ]\n";
    } else {
      body =
          "<<ghc: " + bytesAllocated + " bytes, " + numGcs + " GCs, "
              + usedHeap + "/" + maxHeap + " avg/max bytes residency "
              + "(1 samples), " + peakMb + "M in use, "
              + initStr + " INIT (" + initStr + " elapsed), "
              + mutStr + " MUT (" + mutStr + " elapsed), "
              + gcStr + " GC (" + gcStr + " elapsed) :ghc>>\n";
    }
    if ("stderr".equals(target)) {
      System.err.print(body);
      System.err.flush();
    } else {
      try {
        Path p = Path.of(target);
        if (!p.isAbsolute()) {
          p = Path.of(System.getProperty("user.dir", ".")).resolve(p);
        }
        Files.writeString(p, body, StandardCharsets.UTF_8);
      } catch (IOException ignored) {
      }
    }
  }
}
