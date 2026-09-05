// SPDX-License-Identifier: Apache-2.0
package ghcjvm.classfile;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.List;

/**
 * Driver. Default: JVM-001..006. {@code --negative}: R7 defects; each named
 * assertion must FAIL ({@code r7_unseen=0}).
 */
public final class JvmMain {
  private JvmMain() {}

  public static void main(String[] args) throws Exception {
    boolean negative = false;
    Path pathA = null;
    Path pathB = null;
    for (int i = 0; i < args.length; i++) {
      if ("--negative".equals(args[i])) {
        negative = true;
      } else if ("--path-a".equals(args[i]) && i + 1 < args.length) {
        pathA = Path.of(args[++i]);
      } else if ("--path-b".equals(args[i]) && i + 1 < args.length) {
        pathB = Path.of(args[++i]);
      }
    }
    if (negative) {
      System.exit(runNegative());
      return;
    }
    System.exit(runSuite(pathA, pathB));
  }

  private static Path spikeRoot() {
    Path cwd = Path.of("").toAbsolutePath();
    if (Files.isDirectory(cwd.resolve("src/ghcjvm/classfile"))) {
      return cwd;
    }
    return cwd.resolve("spikes/classfile");
  }

  /** Root-gate redirect. Unset keeps the tracked {@code out/} path. */
  private static Path artifactDir(Path fallback) {
    String env = System.getenv("SPIKE_ARTIFACT_DIR");
    if (env != null && !env.isBlank()) {
      return Path.of(env);
    }
    return fallback;
  }

  private static int runSuite(Path pathAArg, Path pathBArg) throws Exception {
    Path root = spikeRoot();
    Path loadCp = root.resolve("out");
    Path pathA =
        (pathAArg != null ? pathAArg : root.resolve("out/path-a")).toAbsolutePath().normalize();
    Path pathB =
        (pathBArg != null
                ? pathBArg
                : Files.createTempDirectory("ghcjvm-classfile-path-b-"))
            .toAbsolutePath()
            .normalize();
    Path srcDir = root.resolve("src/ghcjvm/classfile");
    System.out.println("frozen seed=" + Limits.SEED
        + " methodCodeMax=" + Limits.METHOD_CODE_MAX
        + " poolMax=" + Limits.POOL_MAX
        + " splitBlockMax=" + Limits.SPLIT_BLOCK_MAX
        + " N=" + Limits.N_REPEATS);
    System.out.println("path_a=" + pathA);
    System.out.println("path_b=" + pathB);
    System.out.println("paths_differ=" + !pathA.equals(pathB));

    List<JvmCases.Outcome> outcomes = JvmCases.runAll(pathA, pathB, loadCp, srcDir);
    int fail = 0;
    int notFalsified = 0;
    boolean arch = false;
    List<String> lines = new ArrayList<>();
    for (int i = 0; i < outcomes.size(); i++) {
      JvmCases.Outcome o = outcomes.get(i);
      String line = format(o);
      System.out.println(line);
      lines.add(line);
      if ("NOT-FALSIFIED".equals(o.status())) {
        notFalsified++;
        if (o.silentDocument() == null || o.silentDocument().isBlank()) {
          System.out.println(o.id() + " ERROR: NOT-FALSIFIED without silent document");
          fail++;
        }
      } else if ("FAIL".equals(o.status())) {
        fail++;
        if (o.observation().contains("FAIL-ARCHITECTURE")) {
          arch = true;
        }
      }
    }
    String joint;
    if (arch) {
      joint = "FAIL-ARCHITECTURE";
    } else if (fail > 0) {
      joint = "FAIL-IMPLEMENTATION";
    } else if (notFalsified > 0) {
      joint = "UNRESOLVED";
    } else {
      joint = "PASS";
    }
    System.out.println("fail=" + fail + " not_falsified=" + notFalsified + " of " + outcomes.size());
    System.out.println("joint=" + joint);
    Path outDir = artifactDir(root.resolve("out"));
    Files.createDirectories(outDir);
    Path report = outDir.resolve("jvm-outcomes.txt");
    lines.add("joint=" + joint);
    Files.write(report, lines, StandardCharsets.UTF_8);
    System.out.println("artifact " + report + " sha256=" + sha256(report));
    return fail == 0 ? 0 : 1;
  }

  private static int runNegative() throws Exception {
    Path root = spikeRoot();
    Path loadCp = root.resolve("out");
    Path dest = root.resolve("out/r7").toAbsolutePath();
    Path srcDir = root.resolve("src/ghcjvm/classfile");
    Path pathA = dest.resolve("a");
    Path pathB = dest.resolve("b");
    int unseen = 0;

    // Each row must fail for its OWN reason. Asserting only status==FAIL
    // accepts a row that failed because its defect flag was set rather than
    // because the defect had an effect.
    unseen +=
        expectFail(
            "JVM-001-split",
            JvmCases.jvm001(true, dest.resolve("n001"), loadCp),
            "over-split-block");
    unseen +=
        expectFail(
            "JVM-002-switch",
            JvmCases.jvm002(true, dest.resolve("n002"), loadCp),
            "over-split-block");
    unseen +=
        expectFail(
            "JVM-003-shard", JvmCases.jvm003(true, dest.resolve("n003"), loadCp), "not-sharded");
    unseen +=
        expectFail(
            "JVM-004-stack", JvmCases.jvm004(true, dest.resolve("n004"), loadCp), "emit-error");
    unseen +=
        expectFail(
            "JVM-005-path",
            JvmCases.jvm005(true, pathA, pathB, loadCp, srcDir),
            "fingerprint-mismatch");
    JvmCases.Outcome d6 = JvmCases.jvm006(true, dest.resolve("n006"), loadCp);
    if (d6.observation().contains("FAIL-ARCHITECTURE")) {
      System.out.println("R7 JVM-006-reject " + format(d6));
      System.out.println("R7 FAIL-ARCHITECTURE: invalid class accepted by JVM");
      unseen++;
    } else {
      // The invalid bytes must reach disk and be refused by a JVM that read
      // them. "emitted-invalid-not-loaded" (ClassNotFoundException) fails here.
      unseen += expectFail("JVM-006-reject", d6, "emitted-invalid-jvm-refused");
    }

    System.out.println("r7_unseen=" + unseen);
    return unseen == 0 ? 0 : 2;
  }

  private static int expectFail(String name, JvmCases.Outcome o, String expectedFalsifier) {
    System.out.println("R7 " + name + " " + format(o));
    if (!"FAIL".equals(o.status())) {
      System.out.println(
          "R7 NOT-FIRED: " + name + " did not fail with the defect reintroduced;"
              + " the control measures nothing");
      return 1;
    }
    if (!expectedFalsifier.equals(o.falsifier())) {
      System.out.println(
          "R7 WRONG-FALSIFIER: " + name + " failed on " + o.falsifier()
              + " but the defect should show as " + expectedFalsifier);
      return 1;
    }
    System.out.println("R7 observed FAIL of " + name + " falsifier=" + o.falsifier());
    return 0;
  }

  private static String format(JvmCases.Outcome o) {
    return o.id()
        + " status="
        + o.status()
        + " spec="
        + (o.specDetermined() ? "determined" : "silent")
        + (o.silentDocument() == null ? "" : " silent_document=" + o.silentDocument())
        + (o.falsifier() == null ? "" : " falsifier=" + o.falsifier())
        + " obs="
        + o.observation()
        + " detail="
        + o.detail();
  }

  private static String sha256(Path p) throws Exception {
    MessageDigest md = MessageDigest.getInstance("SHA-256");
    byte[] digest = md.digest(Files.readAllBytes(p));
    StringBuilder hex = new StringBuilder();
    for (byte b : digest) {
      hex.append(String.format("%02x", b));
    }
    return hex.toString();
  }
}
