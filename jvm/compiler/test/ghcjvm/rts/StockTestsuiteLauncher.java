// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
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
    if (argv.length < 3) {
      System.err.println(
          "usage: StockTestsuiteLauncher PROGRAM.jar Module.main argv0 [args...]");
      System.exit(Main.hsExit(Abi.EXIT_USAGE));
      return;
    }
    String jar = argv[0];
    String entry = argv[1];
    String argv0 = argv[2];
    List<String> progArgs = Arrays.asList(Arrays.copyOfRange(argv, 3, argv.length));
    int dot = entry.lastIndexOf('.');
    if (dot <= 0 || dot == entry.length() - 1) {
      System.err.println("ghc-jvm: entry must be Module.name");
      System.exit(Main.hsExit(Abi.EXIT_USAGE));
      return;
    }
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
            linker = new Linker(jarFiles);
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
    int status = Main.runIo(jar, roots[0], roots[1], Abi.DEFAULT_FUEL,
        Abi.DEFAULT_STACK_LIMIT, false, false, linker, captured);
    if (status == Main.SIGNAL_TERMINAL_PENDING) {
      status = Main.deliverSignalTerminal();
    }
    Main.flushLibcStdioForProcessExit();
    System.exit(Main.hsExit(status));
  }
}
