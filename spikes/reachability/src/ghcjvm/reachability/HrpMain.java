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

/**
 * Drives the shipped {@link SemanticPass}. Modes:
 * <ul>
 *   <li>default: run HRP-001..010; compare HRP-001..003 against frozen
 *       {@code oracle/expected/0001/programs.json}; exit 0 iff all matrix
 *       cases pass. Oracle disagreement is a FINDING, not an edit.</li>
 *   <li>{@code --reintroduce-admin-roots}: R7 defect; HRP-004 must FAIL</li>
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

  public static void main(String[] args) throws Exception {
    boolean negative = false;
    for (String a : args) {
      if ("--reintroduce-admin-roots".equals(a)) {
        negative = true;
      }
    }
    if (negative) {
      int unseen = 0;
      HrpCases.Outcome o = HrpCases.hrp004(true);
      System.out.println("R7 HRP-004-admin countAdmin=true pass=" + o.pass() + " obs=" + o.observation());
      if (o.pass()) {
        System.out.println("R7 FAIL: counting admin roots as semantic did not make the cycle live");
        unseen++;
      } else {
        System.out.println("R7 observed FAIL of HRP-004 when admin roots are counted");
      }
      HrpCases.Outcome h6 = HrpCases.hrp006(true);
      System.out.println("R7 HRP-006-cleared reactivateCleared=true pass=" + h6.pass() + " obs=" + h6.observation());
      if (h6.pass()) {
        System.out.println("R7 FAIL: remaining-cleared still held after reactivate-cleared defect");
        unseen++;
      } else {
        System.out.println("R7 observed FAIL of HRP-006 remaining-cleared (record retrievable again)");
      }
      System.out.println("r7_unseen=" + unseen);
      System.exit(unseen == 0 ? 0 : 2);
    }

    Path expected = findProgramsJson();
    String frozenJson = Files.readString(expected, StandardCharsets.UTF_8);
    System.out.println("frozen_oracle_path=" + expected.toAbsolutePath().normalize());

    List<HrpCases.Outcome> outcomes = HrpCases.runAll();
    int failed = 0;
    int oracleDisagree = 0;
    List<String> lines = new ArrayList<>();
    for (HrpCases.Outcome o : outcomes) {
      String line =
          o.id()
              + " pass="
              + o.pass()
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
      if (!o.pass()) {
        failed++;
      }
    }
    System.out.println("failed=" + failed + " of " + outcomes.size());
    System.out.println("oracle_disagree=" + oracleDisagree);
    String joint = failed == 0 ? "PASS" : "FAIL-IMPLEMENTATION";
    System.out.println("joint=" + joint);
    Path outDir =
        Files.isDirectory(Path.of("spikes/reachability/src"))
            ? Path.of("spikes/reachability/out")
            : Path.of("out");
    Files.createDirectories(outDir);
    Path report = outDir.resolve("hrp-outcomes.txt");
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
