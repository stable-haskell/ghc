// SPDX-License-Identifier: Apache-2.0
package ghcjvm.classfile;

import java.lang.classfile.Attributes;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;

/** Library Class-File verifier plus {@code java -Xverify:all}. */
public final class Verifiers {
  public static final class Report {
    public final int libraryErrors;
    /** Emitted classes the library class-file PARSER could not read at all. */
    public final int parseErrors;
    public final boolean xverifyAccept;
    /** Some class was never seen by the JVM. A missing file is not a rejection. */
    public final boolean xverifyNotFound;
    /** Some class was READ by the JVM and then refused (ClassFormatError/VerifyError). */
    public final boolean xverifyRejected;
    /** Which JVM stage refused: {@code class-parser}, {@code bytecode-verifier}, or {@code none}. */
    public final String xverifyStage;
    public final String xverifyDetail;
    public final int maxCode;
    public final int maxPool;
    public final boolean anyOverMethod;
    public final boolean anyOverBlock;
    public final boolean anyOverPool;

    Report(
        int libraryErrors,
        int parseErrors,
        boolean xverifyAccept,
        boolean xverifyNotFound,
        boolean xverifyRejected,
        String xverifyStage,
        String xverifyDetail,
        int maxCode,
        int maxPool,
        boolean anyOverMethod,
        boolean anyOverBlock,
        boolean anyOverPool) {
      this.libraryErrors = libraryErrors;
      this.parseErrors = parseErrors;
      this.xverifyAccept = xverifyAccept;
      this.xverifyNotFound = xverifyNotFound;
      this.xverifyRejected = xverifyRejected;
      this.xverifyStage = xverifyStage;
      this.xverifyDetail = xverifyDetail;
      this.maxCode = maxCode;
      this.maxPool = maxPool;
      this.anyOverMethod = anyOverMethod;
      this.anyOverBlock = anyOverBlock;
      this.anyOverPool = anyOverPool;
    }
  }

  private Verifiers() {}

  public static Report check(List<Emitter.Emitted> classes, Path disk, Path loadCheckCp) throws Exception {
    ClassFile cf = ClassFile.of();
    int libErr = 0;
    int parseErr = 0;
    int maxCode = 0;
    int maxPool = 0;
    boolean overMethod = false;
    boolean overBlock = false;
    boolean overPool = false;
    Files.createDirectories(disk);
    List<String> names = new ArrayList<>();
    for (int i = 0; i < classes.size(); i++) {
      Emitter.Emitted e = classes.get(i);
      names.add(e.binaryName);
      // Write FIRST and unconditionally, so that whatever this method then
      // says about the bytes, the JVM below is looking at the same bytes.
      // When the write was downstream of a successful parse, unparseable
      // bytes reached -Xverify:all as a MISSING FILE and the resulting
      // ClassNotFoundException was scored as "the JVM rejected it".
      writeClass(disk, e);
      List<VerifyError> errs = cf.verify(e.bytes);
      libErr += errs.size();
      ClassModel model;
      try {
        model = cf.parse(e.bytes);
      } catch (RuntimeException ex) {
        // The library class-file parser could not read these bytes. That is
        // not a constant-pool overflow: reporting it as overPool names the
        // wrong falsifier for JVM-003.
        parseErr++;
        continue;
      }
      int pool = model.constantPool().size();
      if (pool > maxPool) {
        maxPool = pool;
      }
      if (pool > Limits.POOL_MAX) {
        overPool = true;
      }
      for (MethodModel m : model.methods()) {
        var code = m.findAttribute(Attributes.code());
        if (code.isEmpty()) {
          continue;
        }
        CodeAttribute ca = code.get();
        int len = ca.codeLength();
        if (len > maxCode) {
          maxCode = len;
        }
        if (len > Limits.METHOD_CODE_MAX) {
          overMethod = true;
        }
        if (len > Limits.SPLIT_BLOCK_MAX) {
          overBlock = true;
        }
      }
    }
    boolean xv = true;
    boolean notFound = false;
    boolean rejected = false;
    String stage = "none";
    String detail = "no-classes";
    if (!names.isEmpty()) {
      StringBuilder d = new StringBuilder();
      for (int i = 0; i < names.size(); i++) {
        Xv one = xverify(disk, loadCheckCp, names.get(i));
        xv &= one.accept();
        notFound |= one.notFound();
        rejected |= one.rejected();
        if (one.rejected() && "none".equals(stage)) {
          stage = one.stage();
        }
        d.append(names.get(i)).append('=').append(one.accept() ? "ok" : one.msg());
        if (i + 1 < names.size()) {
          d.append(';');
        }
      }
      detail = d.toString();
    }
    return new Report(
        libErr, parseErr, xv, notFound, rejected, stage, detail, maxCode, maxPool, overMethod,
        overBlock, overPool);
  }

  public static void writeClass(Path root, Emitter.Emitted e) throws Exception {
    String rel = e.binaryName.replace('.', '/') + ".class";
    Path p = root.resolve(rel);
    Files.createDirectories(p.getParent());
    Files.write(p, e.bytes);
  }

  /** One {@code -Xverify:all} load, classified by {@link LoadCheck}'s exit code. */
  private record Xv(int code, String msg) {
    boolean accept() {
      return code == LoadCheck.LOADED;
    }

    /** The JVM never saw a class file. This is not a rejection. */
    boolean notFound() {
      return code == LoadCheck.NOT_FOUND;
    }

    /** The JVM read this class and refused it. */
    boolean rejected() {
      return code == LoadCheck.FORMAT_ERROR || code == LoadCheck.VERIFY_ERROR;
    }

    String stage() {
      return switch (code) {
        case LoadCheck.FORMAT_ERROR -> "class-parser";
        case LoadCheck.VERIFY_ERROR -> "bytecode-verifier";
        default -> "none";
      };
    }
  }

  static Xv xverify(Path classRoot, Path loadCheckCp, String binaryName) throws Exception {
    String java = Path.of(System.getProperty("java.home"), "bin", "java").toString();
    String cp = loadCheckCp.toAbsolutePath() + ":" + classRoot.toAbsolutePath();
    ProcessBuilder pb =
        new ProcessBuilder(
            java, "-Xverify:all", "-cp", cp, "ghcjvm.classfile.LoadCheck", binaryName);
    pb.redirectErrorStream(true);
    Process p = pb.start();
    byte[] out = p.getInputStream().readAllBytes();
    int code = p.waitFor();
    String msg = new String(out, StandardCharsets.UTF_8).replace('\n', ' ').trim();
    return new Xv(code, "rc" + code + ":" + msg);
  }
}
