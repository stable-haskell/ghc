// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import ghcjvm.rts.MallocOps;

/**
 * Behavioral probe for the checked C companion lane
 * ({@code MallocOps.invokeCheckedC}). Modes:
 *
 * <ul>
 *   <li>{@code noload} — initializes {@code CheckedCompanion} only and
 *       prints {@code OK noload}; proves class loading alone loads no
 *       companion library and reads no manifest.
 *   <li>{@code <sha256> <symbol> <signature> <arg>...} — calls {@code
 *       invokeCheckedC}, flushes C stdio so companion output reaches this
 *       process's stdout deterministically, and prints {@code OK} only
 *       after the call returns.
 *   <li>{@code value <sha256> <symbol> <signature> <arg>...} — calls
 *       {@code CheckedCompanion.invokeValue} (the value-returning lane),
 *       flushes C stdio as above, and prints {@code OK <result>} with the
 *       returned {@code long} only after the call returns.
 *   <li>{@code checkmanifest <file> <sha256> <symbol> <signature>} —
 *       reads the file bytes (looping to EOF via {@code readAllBytes})
 *       and runs only the canonical parse plus schema selection
 *       ({@code CheckedCompanion.parseManifest}); loads no library.
 * </ul>
 *
 * Exit codes: 0 success ({@code OK}), 2 usage, 3 deterministic refusal
 * ({@code REFUSED ...} from the product), 4 any other failure.
 */
public final class Goal0037CheckedCompanion {
  private Goal0037CheckedCompanion() {}

  public static void main(String[] argv) {
    if (argv.length == 1 && argv[0].equals("noload")) {
      try {
        Class.forName("ghcjvm.rts.CheckedCompanion");
      } catch (Throwable t) {
        System.out.println("ERROR " + t);
        System.exit(4);
        return;
      }
      System.out.println("OK noload");
      return;
    }
    if (argv.length == 5 && argv[0].equals("checkmanifest")) {
      byte[] bytes;
      try {
        bytes = java.nio.file.Files.readAllBytes(java.nio.file.Path.of(argv[1]));
      } catch (Throwable t) {
        System.out.println("ERROR " + t);
        System.exit(4);
        return;
      }
      try {
        CheckedCompanion.parseManifest(bytes, argv[2], argv[3], argv[4]);
      } catch (IllegalStateException e) {
        System.out.println("REFUSED " + e.getMessage());
        System.exit(3);
        return;
      } catch (Throwable t) {
        System.out.println("ERROR " + t);
        System.exit(4);
        return;
      }
      System.out.println("OK");
      return;
    }
    if (argv.length >= 1 && argv[0].equals("value")) {
      if (argv.length < 4) {
        System.out.println("ERROR usage: value <sha256> <symbol> <signature> <args...>");
        System.exit(2);
        return;
      }
      long[] valueArgs = new long[argv.length - 4];
      try {
        for (int i = 0; i < valueArgs.length; i++) {
          valueArgs[i] = Long.parseLong(argv[i + 4]);
        }
      } catch (NumberFormatException e) {
        System.out.println("ERROR bad numeric argument: " + e.getMessage());
        System.exit(4);
        return;
      }
      long result;
      try {
        result = CheckedCompanion.invokeValue(argv[1], argv[2], argv[3], valueArgs);
      } catch (IllegalStateException e) {
        System.out.println("REFUSED " + e.getMessage());
        System.exit(3);
        return;
      } catch (Throwable t) {
        System.out.println("ERROR " + t);
        System.exit(4);
        return;
      }
      MallocOps.flushCStdioIfNeeded();
      System.out.println("OK " + result);
      return;
    }
    if (argv.length < 3) {
      System.out.println(
          "ERROR usage: noload | value <sha256> <symbol> <signature> <args...>"
              + " | <sha256> <symbol> <signature> <args...>");
      System.exit(2);
      return;
    }
    long[] args = new long[argv.length - 3];
    try {
      for (int i = 0; i < args.length; i++) {
        args[i] = Long.parseLong(argv[i + 3]);
      }
    } catch (NumberFormatException e) {
      System.out.println("ERROR bad numeric argument: " + e.getMessage());
      System.exit(4);
      return;
    }
    try {
      MallocOps.invokeCheckedC(argv[0], argv[1], argv[2], args);
    } catch (IllegalStateException e) {
      System.out.println("REFUSED " + e.getMessage());
      System.exit(3);
      return;
    } catch (Throwable t) {
      System.out.println("ERROR " + t);
      System.exit(4);
      return;
    }
    MallocOps.flushCStdioIfNeeded();
    System.out.println("OK");
  }
}
