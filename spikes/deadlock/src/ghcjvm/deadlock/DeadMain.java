// SPDX-License-Identifier: Apache-2.0
package ghcjvm.deadlock;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.List;

/**
 * Driver. Default: DEAD-001..008. UNRESOLVED rows are not counted as PASS.
 * {@code --negative}: R7 defects; each named assertion must FAIL.
 */
public final class DeadMain {
  private DeadMain() {}

  /** Root-gate redirect. Unset keeps the tracked {@code out/} path. */
  static Path artifactDir(Path fallback) {
    String env = System.getenv("SPIKE_ARTIFACT_DIR");
    if (env != null && !env.isBlank()) {
      return Path.of(env);
    }
    return fallback;
  }

  public static void main(String[] args) throws Exception {
    boolean negative = false;
    for (String a : args) {
      if ("--negative".equals(a) || "--reintroduce-continuation-java-root".equals(a)) {
        negative = true;
      }
    }
    if (negative) {
      System.exit(runNegative());
      return;
    }
    System.exit(runSuite());
  }

  private static int runSuite() throws Exception {
    List<DeadCases.Outcome> outcomes = DeadCases.runAll();
    int determinedFail = 0;
    int unresolved = 0;
    boolean dead001Falsifier = false;
    boolean dead008NotEnumerable = false;
    List<String> lines = new ArrayList<>();
    for (DeadCases.Outcome o : outcomes) {
      String line = format(o);
      System.out.println(line);
      lines.add(line);
      if ("UNRESOLVED".equals(o.status())) {
        unresolved++;
        if (o.silentDocument() == null || o.silentDocument().isBlank()) {
          System.out.println(o.id() + " ERROR: UNRESOLVED without silent document");
          determinedFail++;
        }
      } else if ("FAIL".equals(o.status()) && o.specDetermined()) {
        determinedFail++;
        if ("DEAD-001".equals(o.id()) && o.observation().contains("mvarIndependent=true")) {
          dead001Falsifier = true;
        }
        if ("DEAD-008".equals(o.id()) && o.observation().contains("enumerable=false")) {
          dead008NotEnumerable = true;
        }
      }
    }

    String joint;
    if (dead001Falsifier || dead008NotEnumerable) {
      joint = "FAIL-ARCHITECTURE";
    } else if (determinedFail > 0) {
      joint = "FAIL-IMPLEMENTATION";
    } else if (unresolved > 0) {
      joint = "UNRESOLVED";
    } else {
      joint = "PASS";
    }
    System.out.println(
        "determined_fail="
            + determinedFail
            + " unresolved="
            + unresolved
            + " of "
            + outcomes.size());
    System.out.println("joint=" + joint);
    Path outDir = artifactDir(
        Files.isDirectory(Path.of("spikes/deadlock/src"))
            ? Path.of("spikes/deadlock/out")
            : Path.of("out"));
    Files.createDirectories(outDir);
    Path report = outDir.resolve("dead-outcomes.txt");
    lines.add("joint=" + joint);
    Files.write(report, lines, StandardCharsets.UTF_8);
    System.out.println("artifact " + report + " sha256=" + sha256(report));
    return determinedFail == 0 ? 0 : 1;
  }

  /**
   * R7. Each row must FAIL with its defect reintroduced, AND must fail on the
   * falsifier that defect is supposed to produce.
   *
   * <p>2026-09-05. Until today a row only had to reach status=FAIL, and the
   * status of DEAD-004 was partly a function of the injected flag itself
   * ({@code && !resourceOnly}). Neutralising the defect while leaving the flag
   * set therefore still printed "R7 observed FAIL of DEAD-004
   * (blockedDelivered=true)" on a run that observed blockedDelivered=false, and
   * still returned r7_unseen=0. A control that cannot miss is not a control.
   * {@link #expectFail} now mirrors {@code JvmMain.expectFail} in
   * spikes/classfile: NOT-FIRED and WRONG-FALSIFIER are both counted as unseen.
   */
  private static int runNegative() {
    int unseen = 0;

    DeadCases.Outcome d1 = DeadCases.dead001(true);
    unseen += expectFail("DEAD-001-continuationJavaRoot", d1,
        "mvarIndependent=true", d1.observation().contains("mvarIndependent=true"));

    DeadCases.Outcome d3 = DeadCases.dead003(true);
    unseen += expectFail("DEAD-003-ignoreWaitEdge", d3,
        "falseBlocked=true", d3.observation().contains("falseBlocked=true"));

    DeadCases.Outcome d6 = DeadCases.dead006(true);
    unseen += expectFail("DEAD-006-naiveWaitState", d6,
        "bad>0 (wake and deadlock-take both succeeded on one WaitState)",
        !d6.observation().contains(" bad=0 "));

    DeadCases.Outcome d7 = DeadCases.dead007(true);
    unseen += expectFail("DEAD-007-unboundedDelivery", d7,
        "notOne>0 (more than one delivery reached the continuation)",
        !d7.observation().contains(" notOne=0 "));

    DeadCases.Outcome d8 = DeadCases.dead008(true);
    unseen += expectFail("DEAD-008-skipNativeRegistry", d8,
        "prematureDead=true", d8.observation().contains("prematureDead=true"));

    DeadCases.Outcome d5 = DeadCases.dead005(true);
    unseen += expectFail("DEAD-005-stm-keepTvarRoot", d5,
        "tvarMarked=true", d5.observation().contains("tvarMarked=true"));

    DeadCases.Outcome d4 = DeadCases.dead004(true);
    unseen += expectFail("DEAD-004-resourceOnlyDeadlock", d4,
        "blockedDelivered=true", d4.observation().contains("blockedDelivered=true"));

    System.out.println("r7_unseen=" + unseen);
    return unseen == 0 ? 0 : 2;
  }

  /**
   * @param falsifier the observation the reintroduced defect is supposed to
   *     produce, named positively at the call site
   * @param falsifierObserved whether THIS run actually observed it
   * @return 1 if the control did not fire, or fired for the wrong reason
   */
  private static int expectFail(
      String name, DeadCases.Outcome o, String falsifier, boolean falsifierObserved) {
    System.out.println("R7 " + name + " " + format(o));
    if (!"FAIL".equals(o.status())) {
      System.out.println(
          "R7 NOT-FIRED: " + name + " did not fail with the defect reintroduced;"
              + " the control measures nothing");
      return 1;
    }
    if (!falsifierObserved) {
      System.out.println(
          "R7 WRONG-FALSIFIER: " + name + " failed, but the run did not observe "
              + falsifier + "; observed " + o.observation());
      return 1;
    }
    System.out.println("R7 observed FAIL of " + name + " falsifier=" + falsifier);
    return 0;
  }

  private static String format(DeadCases.Outcome o) {
    return o.id()
        + " status="
        + o.status()
        + " spec="
        + (o.specDetermined() ? "determined" : "silent")
        + (o.silentDocument() == null ? "" : " silent_document=" + o.silentDocument())
        + " obs="
        + o.observation()
        + " continuationSurvived="
        + o.continuationSurvived()
        + " continuationReceived="
        + o.continuationReceived()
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
