// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.io.IOException;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;

/**
 * Contract checks for {@link AssembleExecutable} frame-evidence extraction:
 * the additive frame's two exact resources ({@link FrameBridge#FRAME_PATH}
 * and {@link FrameBridge#FRAME_RECEIPT_PATH}) are admitted to the stage
 * byte-identical, unrelated {@code META-INF/} entries stay out, unsafe
 * entries are still refused, and duplicate entries cannot silently corrupt
 * staged bytes.
 *
 * <p>Drives the REAL extraction path (private
 * {@code AssembleExecutable.extractProgram} via reflection):
 * {@code run()} would require a full entry record, RTS tree, and assembly,
 * while the whitelist, unsafe-entry, and stage-escape guards all live in
 * {@code extractProgram}.
 *
 * <pre>
 * java -cp ... ghcjvm.compiler.AssembleFrameEvidenceCheck
 * </pre>
 */
final class AssembleFrameEvidenceCheck {
  private static int checks;

  private AssembleFrameEvidenceCheck() {}

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
  }

  public static void main(String[] argv) throws Exception {
    Path work = Files.createTempDirectory("assemble-frame-evidence-check");
    try {
      byte[] frameBytes = "{\"frame\":\"plan-v1\"}".getBytes(StandardCharsets.UTF_8);
      byte[] receiptBytes = "{\"frame\":\"receipt-v1\"}".getBytes(StandardCharsets.UTF_8);
      byte[] classBytes =
          new byte[] {(byte) 0xCA, (byte) 0xFE, (byte) 0xBA, (byte) 0xBE, 0, 0, 0, 1};
      byte[] decoyBytes = "unrelated notes".getBytes(StandardCharsets.UTF_8);

      // (1)+(2): exact 2 frame resources admitted byte-identical; decoy kept out.
      Path program = work.resolve("program.jar");
      try (JarOutputStream out = new JarOutputStream(Files.newOutputStream(program))) {
        writeEntry(out, "com/example/Foo.class", classBytes);
        writeEntry(out, FrameBridge.FRAME_PATH, frameBytes);
        writeEntry(out, FrameBridge.FRAME_RECEIPT_PATH, receiptBytes);
        writeEntry(out, "META-INF/NOTES.txt", decoyBytes);
      }
      Path stage = work.resolve("stage");
      Files.createDirectories(stage);
      extract(program, stage);
      check("frame-plan-byte-identical",
          Arrays.equals(Files.readAllBytes(stage.resolve(FrameBridge.FRAME_PATH)), frameBytes));
      check("frame-receipt-byte-identical",
          Arrays.equals(
              Files.readAllBytes(stage.resolve(FrameBridge.FRAME_RECEIPT_PATH)), receiptBytes));
      check("unrelated-meta-inf-not-admitted",
          !Files.exists(stage.resolve("META-INF/NOTES.txt")));

      // (3): unsafe entries (.. or leading /) still refused with IOException.
      Path unsafeDotdot = work.resolve("unsafe-dotdot.jar");
      try (JarOutputStream out = new JarOutputStream(Files.newOutputStream(unsafeDotdot))) {
        writeEntry(out, "com/example/Foo.class", classBytes);
        writeEntry(out, "../evil.txt", "evil".getBytes(StandardCharsets.UTF_8));
      }
      Path unsafeStage = work.resolve("stage-unsafe-dotdot");
      Files.createDirectories(unsafeStage);
      boolean dotdotRefused = false;
      try {
        extract(unsafeDotdot, unsafeStage);
      } catch (IOException expected) {
        dotdotRefused = true;
      }
      Path unsafeSlash = work.resolve("unsafe-slash.jar");
      try (JarOutputStream out = new JarOutputStream(Files.newOutputStream(unsafeSlash))) {
        writeEntry(out, "com/example/Foo.class", classBytes);
        writeEntry(out, "/abs.txt", "evil".getBytes(StandardCharsets.UTF_8));
      }
      Path unsafeStageSlash = work.resolve("stage-unsafe-slash");
      Files.createDirectories(unsafeStageSlash);
      boolean slashRefused = false;
      try {
        extract(unsafeSlash, unsafeStageSlash);
      } catch (IOException expected) {
        slashRefused = true;
      }
      check("unsafe-entries-refused", dotdotRefused && slashRefused);

      // (4): duplicate entries do not silently corrupt: extraction either
      // throws or stages one of the two payloads intact -- never a mix.
      // This observes existing behavior; it does not weaken it.
      byte[] first = "frame-first".getBytes(StandardCharsets.UTF_8);
      byte[] second = "frame-second".getBytes(StandardCharsets.UTF_8);
      Path dup = work.resolve("dup.jar");
      try (JarOutputStream out = new JarOutputStream(Files.newOutputStream(dup))) {
        writeEntry(out, "com/example/Foo.class", classBytes);
        writeEntry(out, FrameBridge.FRAME_PATH, first);
        writeEntry(out, FrameBridge.FRAME_PATH, second);
        writeEntry(out, FrameBridge.FRAME_RECEIPT_PATH, receiptBytes);
      }
      Path dupStage = work.resolve("stage-dup");
      Files.createDirectories(dupStage);
      boolean dupThrew = false;
      byte[] dupStaged = null;
      try {
        extract(dup, dupStage);
      } catch (IOException expected) {
        dupThrew = true;
      }
      if (!dupThrew) {
        dupStaged = Files.readAllBytes(dupStage.resolve(FrameBridge.FRAME_PATH));
      }
      check("duplicate-no-silent-corrupt",
          dupThrew || Arrays.equals(dupStaged, first) || Arrays.equals(dupStaged, second));

      System.out.println("AssembleFrameEvidenceCheck: " + checks + " checks passed");
    } finally {
      deleteTree(work);
    }
  }

  /**
   * Invokes the real {@code AssembleExecutable.extractProgram(Path, Path)}
   * via reflection (it is private). Unwraps {@link InvocationTargetException}
   * so the {@link IOException} guards (unsafe entry, stage escape) surface
   * directly to the checks above.
   */
  private static void extract(Path program, Path stage) throws Exception {
    Method m =
        AssembleExecutable.class.getDeclaredMethod("extractProgram", Path.class, Path.class);
    m.setAccessible(true);
    try {
      m.invoke(null, program, stage);
    } catch (InvocationTargetException e) {
      Throwable cause = e.getCause();
      if (cause instanceof Exception) {
        throw (Exception) cause;
      }
      throw e;
    }
  }

  private static void writeEntry(JarOutputStream out, String name, byte[] bytes)
      throws IOException {
    out.putNextEntry(new JarEntry(name));
    out.write(bytes);
    out.closeEntry();
  }

  private static void deleteTree(Path root) throws Exception {
    try (var walk = Files.walk(root)) {
      for (Path p : walk.sorted(java.util.Comparator.reverseOrder()).toList()) {
        Files.deleteIfExists(p);
      }
    }
  }
}
