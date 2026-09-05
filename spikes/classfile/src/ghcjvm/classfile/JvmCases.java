// SPDX-License-Identifier: Apache-2.0
package ghcjvm.classfile;

import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.List;

/**
 * Executable JVM-001..006. Frozen pins are read from {@link Limits}, never retuned.
 *
 * <p>VERDICT RULE: a row's verdict is a function of what was OBSERVED, never of
 * which R7 defect flag was switched on. A control that reads its own flag
 * ({@code pass = !noSplit && ...}) reports FAIL whether or not the defect had
 * any effect, so it measures nothing: neutering the defect leaves it green.
 * Each row therefore names the first observation that is wrong -- its
 * falsifier -- and the R7 driver asserts that specific falsifier.
 */
public final class JvmCases {
  public record Outcome(
      String id,
      String status,
      boolean specDetermined,
      String silentDocument,
      String observation,
      String detail,
      /** The observation that made this row fail, or null when it passed. */
      String falsifier) {}

  private JvmCases() {}

  private static Outcome outcome(String id, String falsifier, String observation, String detail) {
    return new Outcome(
        id, falsifier == null ? "PASS" : "FAIL", true, null, observation, detail, falsifier);
  }

  /**
   * Repository root: the nearest ancestor carrying {@code .git} (a directory in
   * a normal clone, a file in a worktree). Null if there is none.
   */
  private static Path repoRoot() {
    Path p = Path.of("").toAbsolutePath();
    while (p != null
        && !Files.isDirectory(p.resolve(".git"))
        && !Files.isRegularFile(p.resolve(".git"))) {
      p = p.getParent();
    }
    return p;
  }

  /**
   * Render a path for the ARTIFACT: repo-relative when it is inside the
   * repository, unchanged when it is not.
   *
   * <p>2026-09-05. JVM-005 recorded absolute paths, so running the spike from a
   * different checkout rewrote a tracked artifact and the completion ritual
   * could not bind it by SHA-256. This removes ONE known cause of that
   * variation. It is NOT a claim that the artifact is byte-reproducible across
   * hosts, and nothing about what JVM-005 tests changes: the paths are recorded
   * output, not inputs to emission. A path outside the repository -- the
   * temporary directory {@code JvmMain} creates when {@code --path-b} is not
   * given -- stays absolute, because there is nothing honest to relativise it
   * against.
   */
  static String forArtifact(Path p) {
    Path abs = p.toAbsolutePath().normalize();
    Path root = repoRoot();
    if (root != null && abs.startsWith(root)) {
      return root.relativize(abs).toString().replace(java.io.File.separatorChar, '/');
    }
    return abs.toString();
  }

  public static List<Outcome> runAll(Path pathA, Path pathB, Path loadCp, Path srcDir)
      throws Exception {
    List<Outcome> out = new ArrayList<>();
    out.add(jvm001(false, pathA, loadCp));
    out.add(jvm002(false, pathA, loadCp));
    out.add(jvm003(false, pathA, loadCp));
    out.add(jvm004(false, pathA, loadCp));
    out.add(jvm005(false, pathA, pathB, loadCp, srcDir));
    out.add(jvm006(false, pathA, loadCp));
    return out;
  }

  /**
   * Falsifier shared by the two splitting rows (JVM-001 straight-line,
   * JVM-002 tableswitch). First wrong observation wins.
   */
  private static String splitFalsifier(Compiled c) {
    if (c.emitError != null) {
      return "emit-error";
    }
    if (c.plan.rejected) {
      return "plan-rejected";
    }
    if (c.v == null) {
      return "no-classes-emitted";
    }
    if (c.overBlock()) {
      return "over-split-block";
    }
    if (c.methodCount() <= 1) {
      return "not-split";
    }
    return verifyFalsifier(c.v, true);
  }

  /** Falsifier for the verification observations common to every emitting row. */
  private static String verifyFalsifier(Verifiers.Report v, boolean checkPool) {
    if (v.libraryErrors > 0) {
      return "library-verify-error";
    }
    if (v.parseErrors > 0) {
      return "unparseable-class";
    }
    if (v.anyOverMethod) {
      return "over-method-code";
    }
    if (checkPool && v.anyOverPool) {
      return "over-pool";
    }
    if (!v.xverifyAccept) {
      // A class the JVM never saw is not a class the JVM rejected.
      return v.xverifyNotFound ? "jvm-class-not-found" : "jvm-refused";
    }
    return null;
  }

  public static Outcome jvm001(boolean noSplit, Path dest, Path loadCp) throws Exception {
    Options opt = Options.correct();
    opt.noSplit = noSplit;
    Compiled c = compile(Generator.jvm001(), opt, dest.resolve("j001"), loadCp);
    String falsifier = splitFalsifier(c);
    return outcome(
        "JVM-001",
        falsifier,
        "pairs="
            + Generator.jvm001().straightPairs()
            + " methods="
            + c.methodCount()
            + " maxCode="
            + (c.v == null ? -1 : c.v.maxCode)
            + " splitBlockMax="
            + Limits.SPLIT_BLOCK_MAX
            + " overBlock="
            + c.overBlock()
            + " libErr="
            + (c.v == null ? -1 : c.v.libraryErrors)
            + " parseErr="
            + (c.v == null ? -1 : c.v.parseErrors)
            + " xverify="
            + (c.v != null && c.v.xverifyAccept),
        "noSplit=" + noSplit + " seed=" + Limits.SEED + " xdetail=" + (c.v == null ? "" : c.v.xverifyDetail));
  }

  public static Outcome jvm002(boolean noSplit, Path dest, Path loadCp) throws Exception {
    Options opt = Options.correct();
    opt.noSplit = noSplit;
    Ir ir = Generator.jvm002();
    Compiled c = compile(ir, opt, dest.resolve("j002"), loadCp);
    String falsifier = splitFalsifier(c);
    return outcome(
        "JVM-002",
        falsifier,
        "cases="
            + ir.switchCases()
            + " methods="
            + c.methodCount()
            + " maxCode="
            + (c.v == null ? -1 : c.v.maxCode)
            + " overBlock="
            + c.overBlock()
            + " libErr="
            + (c.v == null ? -1 : c.v.libraryErrors)
            + " parseErr="
            + (c.v == null ? -1 : c.v.parseErrors)
            + " xverify="
            + (c.v != null && c.v.xverifyAccept),
        "noSplit=" + noSplit + " maxCasesPerBlock=" + Splitter.maxSwitchCasesPerBlock());
  }

  public static Outcome jvm003(boolean noShard, Path dest, Path loadCp) throws Exception {
    Options opt = Options.correct();
    opt.noShard = noShard;
    Ir ir = Generator.jvm003();
    Compiled c = compile(ir, opt, dest.resolve("j003"), loadCp);
    // BOUND: maxFieldsPerClass() is a conservative cap (4 pool entries per
    // field plus 64), so the unsharded class here holds ~16381 pool entries
    // and never approaches POOL_MAX=65535. The observable claim this row can
    // falsify is therefore "the splitter shards past the cap", witnessed by
    // the emitted class count -- not "the JVM saw an oversized pool".
    String falsifier;
    if (c.emitError != null) {
      falsifier = "emit-error";
    } else if (c.plan.rejected) {
      falsifier = "plan-rejected";
    } else if (c.v == null) {
      falsifier = "no-classes-emitted";
    } else if (c.emitted.size() <= 1) {
      falsifier = "not-sharded";
    } else {
      falsifier = verifyFalsifier(c.v, true);
    }
    return outcome(
        "JVM-003",
        falsifier,
        "symbols="
            + ir.symbols().size()
            + " classes="
            + c.emitted.size()
            + " maxPool="
            + (c.v == null ? -1 : c.v.maxPool)
            + " poolMax="
            + Limits.POOL_MAX
            + " overPool="
            + (c.v != null && c.v.anyOverPool)
            + " parseErr="
            + (c.v == null ? -1 : c.v.parseErrors)
            + " xverify="
            + (c.v != null && c.v.xverifyAccept),
        "noShard=" + noShard + " maxFieldsPerClass=" + Splitter.maxFieldsPerClass());
  }

  public static Outcome jvm004(boolean badStack, Path dest, Path loadCp) throws Exception {
    Options opt = Options.correct();
    opt.badStack = badStack;
    Ir ir = Generator.jvm004();
    Compiled c = compile(ir, opt, dest.resolve("j004"), loadCp);
    String falsifier;
    if (c.emitError != null) {
      falsifier = "emit-error";
    } else if (c.v == null) {
      falsifier = "no-classes-emitted";
    } else {
      falsifier = verifyFalsifier(c.v, false);
    }
    return outcome(
        "JVM-004",
        falsifier,
        "depth="
            + ir.nestDepth()
            + " methods="
            + c.methodCount()
            + " libErr="
            + (c.v == null ? -1 : c.v.libraryErrors)
            + " xverify="
            + (c.v != null && c.v.xverifyAccept)
            + " emitError="
            + (c.emitError != null),
        "badStack="
            + badStack
            + " xdetail="
            + (c.v == null ? "" : c.v.xverifyDetail)
            + " emitMsg="
            + (c.emitError == null ? "" : c.emitError));
  }

  public static Outcome jvm005(
      boolean embedPath, Path pathA, Path pathB, Path loadCp, Path srcDir) throws Exception {
    List<String> structural = Structural.hits(srcDir);
    boolean pathsDiffer = !pathA.toAbsolutePath().normalize().equals(pathB.toAbsolutePath().normalize());
    int n = Limits.N_REPEATS;
    List<String> fps = new ArrayList<>();
    List<String> usedPaths = new ArrayList<>();
    for (int i = 0; i < n; i++) {
      Path dest = (i % 2 == 0) ? pathA.resolve("j005-" + i) : pathB.resolve("j005-" + i);
      usedPaths.add(forArtifact(dest));
      Options opt = Options.correct();
      opt.embedPath = embedPath;
      opt.destAbsolute = dest.toAbsolutePath().toString();
      Ir ir = Generator.jvm001();
      Splitter.Result plan = Splitter.plan(ir, opt);
      List<Emitter.Emitted> em = Emitter.emit(plan);
      fps.add(fingerprint(em));
    }
    int mismatches = 0;
    for (int i = 1; i < fps.size(); i++) {
      if (!fps.get(0).equals(fps.get(i))) {
        mismatches++;
      }
    }
    String falsifier;
    if (n != 30) {
      falsifier = "wrong-N"; // frozen pin guard, not a calibration knob
    } else if (!pathsDiffer) {
      falsifier = "paths-not-distinct";
    } else if (!structural.isEmpty()) {
      falsifier = "structural-hit";
    } else if (mismatches > 0) {
      falsifier = "fingerprint-mismatch";
    } else {
      falsifier = null;
    }
    // Recorded for the reader, repo-relative so a different checkout does not
    // rewrite the artifact. The absolute form is still what the run used;
    // pathsDiffer above is computed from the absolute, normalized paths.
    //
    // 2026-09-05, stated because it is easy to misread the row: these two paths
    // are NOT inputs to what JVM-005 measures. `opt.destAbsolute` has exactly
    // one read site (Splitter.java:138), guarded by `opt.embedPath`, which is
    // false in the PASS configuration -- the R7 defect is the only thing that
    // ever feeds a path into emission. So the row records two paths it does not
    // use, and those unused paths were the whole reason the artifact was not
    // reproducible: it paid the cost of the path without getting the test.
    // Making them relative does not add or remove any coverage.
    String pathAabs = forArtifact(pathA);
    String pathBabs = forArtifact(pathB);
    return outcome(
        "JVM-005",
        falsifier,
        "N="
            + n
            + " mismatches="
            + mismatches
            + " rule-of-three-bound~="
            + (3.0 / n)
            + " pathsDiffer="
            + pathsDiffer
            + " structuralHits="
            + structural.size()
            + " fp0="
            + (fps.isEmpty() ? "" : fps.get(0)),
        "path_a="
            + pathAabs
            + " path_b="
            + pathBabs
            + " embedPath="
            + embedPath
            + " structural="
            + structural
            + " seed="
            + Limits.SEED
            + " usedPath0="
            + (usedPaths.isEmpty() ? "" : usedPaths.get(0))
            + " usedPath1="
            + (usedPaths.size() < 2 ? "" : usedPaths.get(1)));
  }

  public static Outcome jvm006(boolean skipReject, Path dest, Path loadCp) throws Exception {
    Options opt = Options.correct();
    opt.skipReject = skipReject;
    Ir ir = Generator.jvm006();
    Splitter.Result plan = Splitter.plan(ir, opt);
    List<Emitter.Emitted> em = Emitter.emit(plan);
    boolean emitted = !em.isEmpty();
    Verifiers.Report v = null;
    if (emitted) {
      v = Verifiers.check(em, dest.resolve("j006"), loadCp);
    }
    String falsifier;
    if (!emitted) {
      // The malformed IR never became bytes. That is the claim.
      falsifier = plan.rejected ? null : "no-classes-emitted";
    } else if (v.xverifyAccept) {
      falsifier = "FAIL-ARCHITECTURE-jvm-accepted-invalid-class";
    } else if (v.xverifyNotFound) {
      // The bytes never reached the JVM, so its ClassNotFoundException says
      // nothing about them. Scoring that as a rejection is how this row used
      // to claim -Xverify:all coverage it never had.
      falsifier = "emitted-invalid-not-loaded";
    } else if (v.libraryErrors == 0) {
      falsifier = "emitted-invalid-no-library-error";
    } else if (!v.xverifyRejected) {
      falsifier = "emitted-invalid-jvm-verdict-unclear";
    } else {
      falsifier = "emitted-invalid-jvm-refused";
    }
    return outcome(
        "JVM-006",
        falsifier,
        "rejected="
            + plan.rejected
            + " emitted="
            + emitted
            + " libErr="
            + (v == null ? -1 : v.libraryErrors)
            + " jvmLoaded="
            + (v != null && v.xverifyAccept)
            + " jvmNotFound="
            + (v != null && v.xverifyNotFound)
            + " jvmRefused="
            + (v != null && v.xverifyRejected)
            + " refusalStage="
            + (v == null ? "n/a" : v.xverifyStage)
            + " reason="
            + plan.reason
            + (v != null && v.xverifyAccept ? " FAIL-ARCHITECTURE" : ""),
        "skipReject="
            + skipReject
            + " xdetail="
            + (v == null ? "" : v.xverifyDetail)
            + " note="
            + (!emitted
                ? "nothing was emitted, so no JVM refusal was exercised"
                : "the truncated bytes are refused by the JVM class parser (ClassFormatError);"
                    + " this row does not exercise the bytecode verifier"));
  }

  static final class Compiled {
    final Splitter.Result plan;
    final List<Emitter.Emitted> emitted;
    final Verifiers.Report v;
    final String emitError;

    Compiled(Splitter.Result plan, List<Emitter.Emitted> emitted, Verifiers.Report v, String emitError) {
      this.plan = plan;
      this.emitted = emitted;
      this.v = v;
      this.emitError = emitError;
    }

    int methodCount() {
      int n = 0;
      for (int i = 0; i < plan.classes.size(); i++) {
        n += plan.classes.get(i).methods.size();
      }
      return n;
    }

    boolean overBlock() {
      return v != null && v.anyOverBlock;
    }
  }

  static Compiled compile(Ir ir, Options opt, Path dest, Path loadCp) throws Exception {
    Files.createDirectories(dest);
    opt.destAbsolute = dest.toAbsolutePath().toString();
    Splitter.Result plan = Splitter.plan(ir, opt);
    List<Emitter.Emitted> em;
    Verifiers.Report v = null;
    try {
      em = Emitter.emit(plan);
      if (!em.isEmpty()) {
        v = Verifiers.check(em, dest, loadCp);
      }
      return new Compiled(plan, em, v, null);
    } catch (RuntimeException ex) {
      return new Compiled(plan, List.of(), null, ex.getMessage());
    }
  }

  static String fingerprint(List<Emitter.Emitted> em) throws Exception {
    MessageDigest md = MessageDigest.getInstance("SHA-256");
    for (int i = 0; i < em.size(); i++) {
      Emitter.Emitted e = em.get(i);
      md.update(e.binaryName.getBytes(java.nio.charset.StandardCharsets.UTF_8));
      md.update(e.bytes);
    }
    byte[] d = md.digest();
    StringBuilder sb = new StringBuilder(d.length * 2);
    for (int i = 0; i < d.length; i++) {
      sb.append(String.format("%02x", d[i]));
    }
    return sb.toString();
  }
}
