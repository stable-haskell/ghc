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
    Path outDir =
        Files.isDirectory(Path.of("spikes/deadlock/src"))
            ? Path.of("spikes/deadlock/out")
            : Path.of("out");
    Files.createDirectories(outDir);
    Path report = outDir.resolve("dead-outcomes.txt");
    lines.add("joint=" + joint);
    Files.write(report, lines, StandardCharsets.UTF_8);
    System.out.println("artifact " + report + " sha256=" + sha256(report));
    return determinedFail == 0 ? 0 : 1;
  }

  private static int runNegative() {
    int unseen = 0;
    DeadCases.Outcome d1 = DeadCases.dead001(true);
    System.out.println("R7 DEAD-001 continuationJavaRoot " + format(d1));
    if (!"FAIL".equals(d1.status())) {
      System.out.println("R7 FAIL: DEAD-001 did not fail when continuation Java root reintroduced");
      unseen++;
    } else {
      System.out.println("R7 observed FAIL of DEAD-001 when continuation Java field is semantic");
    }

    DeadCases.Outcome d3 = DeadCases.dead003(true);
    System.out.println("R7 DEAD-003 ignoreWaitEdge " + format(d3));
    if (!"FAIL".equals(d3.status())) {
      System.out.println("R7 FAIL: DEAD-003 did not fail when wait-edge ignored");
      unseen++;
    } else {
      System.out.println("R7 observed FAIL of DEAD-003 (false blocked exception)");
    }

    DeadCases.Outcome d6 = DeadCases.dead006(true);
    System.out.println("R7 DEAD-006 naiveWaitState " + format(d6));
    if (!"FAIL".equals(d6.status())) {
      System.out.println("R7 FAIL: DEAD-006 did not fail without CAS");
      unseen++;
    } else {
      System.out.println("R7 observed FAIL of DEAD-006 (double transition without CAS)");
    }

    DeadCases.Outcome d7 = DeadCases.dead007(true);
    System.out.println("R7 DEAD-007 unboundedDelivery " + format(d7));
    if (!"FAIL".equals(d7.status())) {
      System.out.println("R7 FAIL: DEAD-007 did not fail with unbounded delivery");
      unseen++;
    } else {
      System.out.println("R7 observed FAIL of DEAD-007 (double-enqueue)");
    }

    DeadCases.Outcome d8 = DeadCases.dead008(true);
    System.out.println("R7 DEAD-008 skipNativeRegistry " + format(d8));
    if (!"FAIL".equals(d8.status())) {
      System.out.println("R7 FAIL: DEAD-008 did not fail when native table skipped");
      unseen++;
    } else {
      System.out.println("R7 observed FAIL of DEAD-008 (premature dead without registry)");
    }

    DeadCases.Outcome d5 = DeadCases.dead005(true);
    System.out.println("R7 DEAD-005-stm keepTvarRoot " + format(d5));
    if (!"FAIL".equals(d5.status())) {
      System.out.println("R7 FAIL: DEAD-005 did not fail when a writer-root exists");
      unseen++;
    } else {
      System.out.println("R7 observed FAIL of DEAD-005 (STM retry not classified with live TVar root)");
    }

    DeadlockPass.Options all = DeadlockPass.Options.correct();
    all.deliverAllUnmarked = true;
    DeadCases.Outcome d2 = DeadCases.dead002(all);
    System.out.println("R7 DEAD-002-one-participant deliverAllUnmarked " + format(d2));
    if (!"FAIL".equals(d2.status())) {
      System.out.println("R7 FAIL: DEAD-002 did not fail when all unmarked waiters are classified");
      unseen++;
    } else {
      System.out.println("R7 observed FAIL of DEAD-002 (one-participant rule removed)");
    }

    DeadlockPass.Options ignTid = DeadlockPass.Options.correct();
    ignTid.ignoreThreadHandleRoot = true;
    DeadCases.Outcome d4 = DeadCases.dead004(ignTid);
    System.out.println("R7 DEAD-004-threadid ignoreThreadHandleRoot " + format(d4));
    if (!"FAIL".equals(d4.status())) {
      System.out.println("R7 FAIL: DEAD-004 did not fail when ThreadId roots are ignored");
      unseen++;
    } else {
      System.out.println("R7 observed FAIL of DEAD-004 (ThreadId-suppress rule removed)");
    }

    System.out.println("r7_unseen=" + unseen);
    return unseen == 0 ? 0 : 2;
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
