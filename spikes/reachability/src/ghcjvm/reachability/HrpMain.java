// SPDX-License-Identifier: Apache-2.0
package ghcjvm.reachability;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;
import java.util.function.Function;

/**
 * Drives the shipped {@link SemanticPass}. Modes:
 * <ul>
 *   <li>default: run HRP-001..010; compare HRP-001..003 against frozen
 *       {@code oracle/expected/0001/programs.json}; exit 0 iff all matrix
 *       cases pass. Oracle disagreement is a FINDING, not an edit.</li>
 *   <li>{@code --reintroduce-admin-roots} (alias {@code --negative}): the R7
 *       gate. Every declared {@link Defect} is injected into the row whose
 *       assertion guards it; that row must FAIL with the defect on and PASS with
 *       it off. Reports {@code r7_unseen} (assertions never observed failing)
 *       and {@code r7_unrestored}, and exits non-zero unless both are 0.</li>
 * </ul>
 */
public final class HrpMain {
  private static final Map<String, String> ORACLE_PROGRAM = new LinkedHashMap<>();

  static {
    ORACLE_PROGRAM.put("HRP-001", "WeakKeyLive");
    ORACLE_PROGRAM.put("HRP-002", "WeakKeyDeadCycle");
    ORACLE_PROGRAM.put("HRP-003", "WeakChain");
  }

  private HrpMain() {}

  /** Root-gate redirect. Unset keeps the tracked {@code out/} path. */
  static Path artifactDir(Path fallback) {
    String env = System.getenv("SPIKE_ARTIFACT_DIR");
    if (env != null && !env.isBlank()) {
      return Path.of(env);
    }
    return fallback;
  }

  /** One R7 negative control: a defect set, the row it targets, and the case. */
  private record Control(
      String name, String row, Set<Defect> defects, Function<Set<Defect>, HrpCases.Outcome> run) {}

  private static final List<Control> R7_CONTROLS = List.of(
      new Control("drop-value-activation", "HRP-001",
          Set.of(Defect.DROP_VALUE_ACTIVATION), HrpCases::hrp001),
      new Control("weak-fields-are-semantic-roots", "HRP-002",
          Set.of(Defect.WEAK_FIELDS_ARE_SEMANTIC_ROOTS), HrpCases::hrp002),
      new Control("never-clear", "HRP-002",
          Set.of(Defect.NEVER_CLEAR), HrpCases::hrp002),
      new Control("single-weak-scan", "HRP-003",
          Set.of(Defect.SINGLE_WEAK_SCAN), HrpCases::hrp003),
      new Control("reverse-weak-order", "HRP-003",
          Set.of(Defect.REVERSE_WEAK_ORDER), HrpCases::hrp003),
      new Control("admin-roots-semantic", "HRP-004",
          Set.of(Defect.ADMIN_ROOTS_SEMANTIC), HrpCases::hrp004),
      new Control("admin-roots-in-mark-set", "HRP-004",
          Set.of(Defect.ADMIN_ROOTS_IN_MARK_SET), HrpCases::hrp004),
      new Control("follow-admin-edges-as-strong", "HRP-004",
          Set.of(Defect.FOLLOW_ADMIN_EDGES_AS_STRONG), HrpCases::hrp004),
      new Control("repeat-finalization", "HRP-005",
          Set.of(Defect.REPEAT_FINALIZATION), HrpCases::hrp005),
      new Control("process-cleared-records", "HRP-006",
          Set.of(Defect.PROCESS_CLEARED_RECORDS), HrpCases::hrp006),
      new Control("reactivate-cleared-if-key-marked", "HRP-006",
          Set.of(Defect.REACTIVATE_CLEARED_IF_KEY_MARKED), HrpCases::hrp006),
      new Control("drop-admin-retention", "HRP-007",
          Set.of(Defect.DROP_ADMIN_RETENTION), HrpCases::hrp007),
      new Control("drop-admin-retention-mid-loop", "HRP-008",
          Set.of(Defect.DROP_ADMIN_RETENTION), HrpCases::hrp008),
      new Control("no-round-cap", "HRP-009",
          Set.of(Defect.NO_ROUND_CAP), HrpCases::hrp009),
      new Control("no-object-cap", "HRP-009",
          Set.of(Defect.NO_OBJECT_CAP), HrpCases::hrp009),
      new Control("ignore-unclassified", "HRP-010",
          Set.of(Defect.IGNORE_UNCLASSIFIED), HrpCases::hrp010),
      new Control("literal-value-only-guard", "HRP-A09",
          Set.of(Defect.LITERAL_VALUE_ONLY_GUARD), HrpCases::hrpA09),
      new Control("drop-finalizer-activation", "HRP-A09",
          Set.of(Defect.DROP_FINALIZER_ACTIVATION), HrpCases::hrpA09));

  public static void main(String[] args) throws Exception {
    boolean negative = false;
    for (String a : args) {
      if ("--reintroduce-admin-roots".equals(a) || "--negative".equals(a)) {
        negative = true;
      }
    }
    if (negative) {
      System.exit(runNegative());
      return;
    }

    Path expected = findProgramsJson();
    String frozenJson = Files.readString(expected, StandardCharsets.UTF_8);
    System.out.println("frozen_oracle_path=" + expected.toAbsolutePath().normalize());

    List<HrpCases.Outcome> outcomes = HrpCases.runAll();
    int failed = 0;
    int oracleDisagree = 0;
    int vacuousCount = 0;
    List<String> lines = new ArrayList<>();
    for (HrpCases.Outcome o : outcomes) {
      // 2026-09-05. A row whose detail carries VACUITY= is emitted as
      // pass=VACUOUS, not pass=true. HRP-007 and HRP-008 assert things that
      // cannot fail -- registry().size() on a strongly-held ArrayList cannot
      // change, and System.gc() cannot perturb a strongly-held graph -- so
      // recording them as passes overstated the evidence in the one place a
      // machine reads. The prose label was already honest; this makes the field
      // agree with it.
      boolean vacuous = o.detail() != null && o.detail().contains("VACUITY=");
      String line =
          o.id()
              + " pass="
              + (vacuous ? "VACUOUS" : String.valueOf(o.pass()))
              + " obs="
              + o.observation()
              + (o.oracleFrozen() == null ? "" : " oracle_shape=" + o.oracleFrozen())
              + " detail="
              + o.detail();
      System.out.println(line);
      lines.add(line);
      String program = ORACLE_PROGRAM.get(o.id());
      if (program != null) {
        String fileStdout = jsonStdout(frozenJson, program);
        if (fileStdout == null) {
          System.out.println(
              o.id() + " FINDING: no stdout for " + program + " in " + expected);
          oracleDisagree++;
        } else {
          String frozen = fileStdout.strip();
          boolean agree = o.observation().equals(frozen);
          System.out.println(
              o.id()
                  + " oracle_agree="
                  + agree
                  + " spike="
                  + o.observation()
                  + " frozen_file="
                  + frozen);
          if (!agree) {
            System.out.println(
                o.id()
                    + " FINDING: spike disagrees with frozen oracle/expected/0001/programs.json;"
                    + " disagreement is the finding; file not edited");
            oracleDisagree++;
          }
        }
      }
      if (o.detail() != null && o.detail().contains("VACUITY=")) {
        vacuousCount++;
      } else if (!o.pass()) {
        failed++;
      }
    }
    int graded = outcomes.size() - vacuousCount;
    System.out.println(
        "failed=" + failed + " graded=" + graded + " vacuous=" + vacuousCount
            + " of " + outcomes.size());
    System.out.println("oracle_disagree=" + oracleDisagree);
    // A joint carrying vacuous rows cannot be a clean PASS: those rows
    // contribute no confirmation, and the bound is target-defined (the
    // WeakReference prohibition makes a non-vacuous tracer-side assertion
    // inadmissible, not merely absent).
    String joint =
        failed != 0 ? "FAIL-IMPLEMENTATION" : (vacuousCount > 0 ? "PASS-WITH-BOUND" : "PASS");
    System.out.println("joint=" + joint);
    Path outDir = artifactDir(
        Files.isDirectory(Path.of("spikes/reachability/src"))
            ? Path.of("spikes/reachability/out")
            : Path.of("out"));
    Files.createDirectories(outDir);
    Path report = outDir.resolve("hrp-outcomes.txt");
    // 2026-09-05. The artifact previously ended at the last HRP row and stated
    // NO VERDICT: the tally and joint went to stdout only. A completion record
    // binds this file by hash, and a verdict that lives only in a console log
    // cannot be bound to it. The joint, the tally it derives from, and the
    // oracle agreement are now IN the artifact.
    lines.add(
        "failed=" + failed + " graded=" + graded + " vacuous=" + vacuousCount
            + " of " + outcomes.size());
    lines.add("oracle_disagree=" + oracleDisagree);
    lines.add("joint=" + joint);
    Files.write(report, lines, StandardCharsets.UTF_8);
    MessageDigest md = MessageDigest.getInstance("SHA-256");
    byte[] digest = md.digest(Files.readAllBytes(report));
    StringBuilder hex = new StringBuilder();
    for (byte b : digest) {
      hex.append(String.format("%02x", b));
    }
    System.out.println("artifact " + report + " sha256=" + hex);
    System.exit(failed == 0 ? 0 : 1);
  }

  /**
   * FREEZE-CRITERIA R7. Every declared defect must be OBSERVED to fail the
   * assertion that guards it, and the assertion must be observed to pass again
   * when the defect is removed. {@code r7_unseen} counts assertions never seen
   * failing: an assertion never observed failing is not yet a test.
   */
  private static int runNegative() {
    int unseen = 0;
    int unrestored = 0;
    TreeSet<String> rows = new TreeSet<>();
    TreeSet<String> defectsExercised = new TreeSet<>();
    for (Control c : R7_CONTROLS) {
      HrpCases.Outcome on = c.run().apply(c.defects());
      HrpCases.Outcome off = c.run().apply(Set.of());
      rows.add(c.row());
      for (Defect d : c.defects()) {
        defectsExercised.add(d.name());
      }
      System.out.println(
          "R7 " + c.row() + " " + c.name()
              + " defect_on_pass=" + on.pass() + " defect_off_pass=" + off.pass()
              + " obs=" + on.observation());
      if (on.pass()) {
        System.out.println(
            "R7 FAIL: " + c.row() + " did not fail under " + HrpCases.names(c.defects()));
        unseen++;
      } else {
        System.out.println("R7 observed FAIL of " + c.row() + " under " + c.name());
      }
      if (!off.pass()) {
        System.out.println("R7 FAIL: " + c.row() + " does not pass with the defect removed");
        unrestored++;
      }
    }
    TreeSet<String> undeclared = new TreeSet<>();
    for (Defect d : Defect.values()) {
      if (!defectsExercised.contains(d.name())) {
        undeclared.add(d.name());
      }
    }
    if (!undeclared.isEmpty()) {
      System.out.println("R7 FAIL: declared defects with no control: " + undeclared);
      unseen += undeclared.size();
    }
    System.out.println(
        "r7_controls=" + R7_CONTROLS.size()
            + " r7_rows_covered=" + rows.size() + " " + rows
            + " r7_defects=" + Defect.values().length);
    System.out.println("r7_unrestored=" + unrestored);
    System.out.println("r7_unseen=" + unseen);
    return unseen == 0 && unrestored == 0 ? 0 : 2;
  }

  static Path findProgramsJson() {
    Path p = Path.of("").toAbsolutePath().normalize();
    for (int i = 0; i < 8 && p != null; i++, p = p.getParent()) {
      Path cand = p.resolve("oracle/expected/0001/programs.json");
      if (Files.isRegularFile(cand)) {
        return cand;
      }
    }
    throw new IllegalStateException(
        "frozen oracle/expected/0001/programs.json not found from " + Path.of("").toAbsolutePath());
  }

  /** Extract a JSON string field {@code stdout} from the object whose {@code id} matches. */
  static String jsonStdout(String json, String caseId) {
    String idNeedle = "\"id\": \"" + caseId + "\"";
    int idAt = json.indexOf(idNeedle);
    if (idAt < 0) {
      return null;
    }
    String stdoutKey = "\"stdout\": \"";
    int s = json.indexOf(stdoutKey, idAt);
    int nextId = json.indexOf("\"id\":", idAt + idNeedle.length());
    if (s < 0 || (nextId >= 0 && s > nextId)) {
      return null;
    }
    s += stdoutKey.length();
    StringBuilder sb = new StringBuilder();
    for (int i = s; i < json.length(); i++) {
      char c = json.charAt(i);
      if (c == '\\') {
        i++;
        if (i >= json.length()) {
          break;
        }
        char n = json.charAt(i);
        if (n == 'n') {
          sb.append('\n');
        } else if (n == '"') {
          sb.append('"');
        } else if (n == '\\') {
          sb.append('\\');
        } else {
          sb.append(n);
        }
      } else if (c == '"') {
        break;
      } else {
        sb.append(c);
      }
    }
    return sb.toString();
  }
}
