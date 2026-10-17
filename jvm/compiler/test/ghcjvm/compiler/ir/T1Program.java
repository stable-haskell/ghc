// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.ir;

import java.lang.constant.ClassDesc;
import java.nio.file.Files;
import java.nio.file.Path;

/**
 * Shared-integration composer, second leg (test-only): producer T1
 * bytes to a real runnable program.
 *
 * <p>Usage: {@code T1Program T1-TEXT OUT-CLASS-FILE}: parses the T1
 * transport text, builds the worker, emits a runnable class whose
 * {@code main} prints {@code op(41L)}, and writes it to the output
 * path. Run the result with {@code java -cp <dir> <ClassName>} (the
 * plusOne program prints {@code 42}). Every failure is a refusal or
 * a usage error, never a guessed program. Production admission still
 * uses the validated reference route.
 */
public final class T1Program {
  private T1Program() {}

  public static void main(String[] args) throws Exception {
    if (args.length != 2) {
      System.err.println("usage: T1Program T1-TEXT OUT-CLASS-FILE");
      System.exit(2);
    }
    IrV0.IrFunc func;
    try {
      func = IrTransport.parse(args[0]);
    } catch (IrV0.Refused r) {
      System.err.println("T1Program refused transport: " + r.getMessage());
      System.exit(1);
      return;
    }
    Path out = Path.of(args[1]);
    String fileName = out.getFileName().toString();
    if (!fileName.endsWith(".class") || fileName.length() <= ".class".length()) {
      System.err.println("T1Program output must be a .class file path");
      System.exit(2);
      return;
    }
    String className = fileName.substring(0, fileName.length() - ".class".length());
    if (className.contains("/") || className.contains("\\")) {
      System.err.println("T1Program output must be a plain file name (default package)");
      System.exit(2);
      return;
    }
    byte[] bytes;
    try {
      bytes = IrBodyEmitter.emitProgram(func, ClassDesc.of(className));
    } catch (IrV0.Refused r) {
      System.err.println("T1Program refused emission: " + r.getMessage());
      System.exit(1);
      return;
    }
    Files.write(out, bytes);
    System.out.println(out.toString());
  }
}
