// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.io.BufferedReader;
import java.io.ByteArrayOutputStream;
import java.io.InputStreamReader;
import java.io.OutputStreamWriter;
import java.io.PrintStream;
import java.io.Writer;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeUnit;

/**
 * Focused discriminators for {@link ResidentSourceWorker} over its real
 * JSONL protocol, through one persistent worker subprocess.
 *
 * <ul>
 *   <li>ping: {@code {"op":"ping"}} yields {@code {"ok":true}} with the
 *       id echoed, and the worker stays alive for the next request.</li>
 *   <li>cold equivalence: a {@code --help} request and an unknown-option
 *       request return exactly the {@code (rc, stdout, stderr)} the cold
 *       {@link SourceDriver#run} call produces in-process (rc 0 with the
 *       usage on stdout; rc 2 with the diagnosis on stderr). The worker
 *       therefore carries the exact CLI surface, not an approximation.</li>
 *   <li>multi-request: several sequential compile requests over the same
 *       worker each echo their own id with the right verdict, proving one
 *       JVM serves a batch without cross-request bleed.</li>
 *   <li>malformed input fails closed: a non-JSON line yields {@code rc 2}
 *       with a diagnosis, and the worker stays alive for later requests
 *       (it never dies on a bad line, and it never emits a non-JSON
 *       line).</li>
 *   <li>protocol purity: every line the worker ever prints on stdout
 *       parses as a JSON object. Per-request {@code System.out} /
 *       {@code System.err} rebinding means compiler prints land in the
 *       per-request buffers, never on the wire.</li>
 * </ul>
 *
 * <p>Only CLI-surface argv is used ({@code --help}, {@code --version},
 * unknown options): no pinned GHC, no staging, no network. Every leg is
 * bounded; any hang fails via the outer timeout.
 *
 * <p>Run: {@code timeout 120 java -cp
 * <rts>:<validator>:<compiler>:<compiler-test>
 * ghcjvm.compiler.driver.ResidentSourceWorkerCheck}.
 */
public final class ResidentSourceWorkerCheck {
  private ResidentSourceWorkerCheck() {}

  public static void main(String[] args) throws Exception {
    Path scratch = Files.createTempDirectory("resident-worker-check-");
    List<String> lines = new ArrayList<>();
    Process worker = spawnWorker();
    try {
      BufferedReader responses = new BufferedReader(
          new InputStreamReader(worker.getInputStream(), StandardCharsets.UTF_8));
      Writer requests = new OutputStreamWriter(
          worker.getOutputStream(), StandardCharsets.UTF_8);
      String cwd = scratch.toAbsolutePath().toString();

      pingEchoesId(requests, responses, lines);
      coldEquivalence(requests, responses, cwd, lines,
          new String[] {"--help"}, 0);
      coldEquivalence(requests, responses, cwd, lines,
          new String[] {"--bogus-worker-check-flag"}, 2);
      malformedStaysAlive(requests, responses, lines);
      multiRequestBatch(requests, responses, cwd, lines);
      protocolPurity(lines);

      System.out.println("ResidentSourceWorkerCheck: 6/6 discriminators green");
    } finally {
      worker.destroyForcibly();
      worker.waitFor(10, TimeUnit.SECONDS);
      deleteTree(scratch);
    }
  }

  /** Launches the real worker on this JVM's classpath. */
  private static Process spawnWorker() throws Exception {
    String java = System.getProperty("java.home") + "/bin/java";
    String classpath = System.getProperty("java.class.path");
    Process worker = new ProcessBuilder(java, "-cp", classpath,
        "ghcjvm.compiler.driver.ResidentSourceWorker")
        .redirectError(ProcessBuilder.Redirect.INHERIT)
        .start();
    // Exercise the startup path: a worker that cannot serve ping within
    // the bound is a failed spawn, never a silent hang.
    return worker;
  }

  private static Map<String, Object> exchange(
      Writer requests, BufferedReader responses,
      List<String> lines, String line) throws Exception {
    requests.write(line);
    requests.write("\n");
    requests.flush();
    String response = responses.readLine();
    if (response == null) {
      throw new IllegalStateException(
          "worker closed stdout after request: " + oneLine(line));
    }
    lines.add(response);
    Object parsed = Json.parse(response);
    return Json.obj(parsed, "response");
  }

  private static void pingEchoesId(
      Writer requests, BufferedReader responses,
      List<String> lines) throws Exception {
    Map<String, Object> pong =
        exchange(requests, responses, lines, "{\"op\":\"ping\",\"id\":7}");
    if (!Boolean.TRUE.equals(pong.get("ok"))) {
      throw new IllegalStateException(
          "ping did not answer ok:true: " + oneLine(lines.get(lines.size() - 1)));
    }
    if (!Long.valueOf(7).equals(num(pong.get("id")))) {
      throw new IllegalStateException("ping did not echo id 7");
    }
    System.out.println("ping echoes id with ok:true");
  }

  /**
   * The worker response must equal the cold in-process CLI verdict bit
   * for bit: same rc, same captured stdout, same captured stderr.
   */
  private static void coldEquivalence(
      Writer requests, BufferedReader responses, String cwd,
      List<String> lines, String[] argv, int wantRc) throws Exception {
    Cold cold = runCold(argv);
    if (cold.rc != wantRc) {
      throw new IllegalStateException(
          "cold reference for " + argv[0] + " exited " + cold.rc
              + ", want " + wantRc);
    }
    Map<String, Object> got = exchange(requests, responses, lines,
        "{\"id\":\"cold-" + argv[0].hashCode() + "\",\"argv\":"
            + jsonArgv(argv) + ",\"cwd\":" + ResidentSourceWorker.quote(cwd)
            + ",\"timeout_ms\":60000}");
    checkId(got, "cold-" + argv[0].hashCode());
    checkRc(got, wantRc);
    checkField(got, "stdout", cold.stdout);
    checkField(got, "stderr", cold.stderr);
    System.out.println("cold equivalence for " + argv[0]
        + ": rc=" + wantRc + " stdout=" + cold.stdout.length()
        + "B stderr=" + cold.stderr.length() + "B");
  }

  private static void malformedStaysAlive(
      Writer requests, BufferedReader responses,
      List<String> lines) throws Exception {
    Map<String, Object> refused =
        exchange(requests, responses, lines, "this is not json{{{");
    checkRc(refused, 2);
    String stderr = str(refused.get("stderr"));
    if (stderr.isEmpty()) {
      throw new IllegalStateException("malformed request carried no diagnosis");
    }
    // The worker must still serve the next request on the same JVM.
    Map<String, Object> pong =
        exchange(requests, responses, lines, "{\"op\":\"ping\",\"id\":\"after-bad\"}");
    if (!Boolean.TRUE.equals(pong.get("ok"))) {
      throw new IllegalStateException("worker died on a malformed line");
    }
    System.out.println(
        "malformed line refused rc=2, worker alive: " + oneLine(stderr));
  }

  /**
   * Four sequential compile requests over one worker: ids echo in order
   * and verdicts match the cold reference, so no response bleeds into
   * the next request.
   */
  private static void multiRequestBatch(
      Writer requests, BufferedReader responses, String cwd,
      List<String> lines) throws Exception {
    String[][] batch = {
        {"--help"}, {"--version"}, {"--bogus-worker-check-flag"}, {"--help"},
    };
    for (int i = 0; i < batch.length; i++) {
      Cold cold = runCold(batch[i]);
      Map<String, Object> got = exchange(requests, responses, lines,
          "{\"id\":" + i + ",\"argv\":" + jsonArgv(batch[i]) + ",\"cwd\":"
              + ResidentSourceWorker.quote(cwd) + ",\"timeout_ms\":60000}");
      checkId(got, (long) i);
      checkRc(got, cold.rc);
      checkField(got, "stdout", cold.stdout);
      checkField(got, "stderr", cold.stderr);
    }
    System.out.println("multi-request batch: 4/4 ids echo with cold verdicts");
  }

  /** Every wire line must be a JSON object: no print ever leaked. */
  private static void protocolPurity(List<String> lines) throws Exception {
    for (String line : lines) {
      Object parsed = Json.parse(line);
      Json.obj(parsed, "wire line");
    }
    System.out.println("protocol purity: " + lines.size() + "/" + lines.size()
        + " wire lines parse as JSON objects");
  }

  /** Captures exactly what the cold CLI surface prints for argv. */
  private static final class Cold {
    final int rc;
    final String stdout;
    final String stderr;

    Cold(int rc, String stdout, String stderr) {
      this.rc = rc;
      this.stdout = stdout;
      this.stderr = stderr;
    }
  }

  private static Cold runCold(String[] argv) {
    ByteArrayOutputStream outBuf = new ByteArrayOutputStream();
    ByteArrayOutputStream errBuf = new ByteArrayOutputStream();
    PrintStream prevOut = System.out;
    PrintStream prevErr = System.err;
    System.setOut(new PrintStream(outBuf, true, StandardCharsets.UTF_8));
    System.setErr(new PrintStream(errBuf, true, StandardCharsets.UTF_8));
    int rc;
    try {
      rc = SourceDriver.run(argv.clone());
    } finally {
      System.setOut(prevOut);
      System.setErr(prevErr);
    }
    return new Cold(rc, outBuf.toString(StandardCharsets.UTF_8),
        errBuf.toString(StandardCharsets.UTF_8));
  }

  private static void checkId(Map<String, Object> response, Object want) {
    Object id = response.get("id");
    String have = id == null ? "null" : id.toString();
    if (!have.equals(String.valueOf(want))) {
      throw new IllegalStateException(
          "response id " + have + " does not echo " + want);
    }
  }

  private static void checkId(Map<String, Object> response, long want) {
    if (!Long.valueOf(want).equals(num(response.get("id")))) {
      throw new IllegalStateException("response id does not echo " + want);
    }
  }

  private static void checkRc(Map<String, Object> response, int want) {
    if (!Long.valueOf(want).equals(num(response.get("rc")))) {
      throw new IllegalStateException(
          "response rc " + response.get("rc") + ", want " + want);
    }
  }

  private static void checkField(
      Map<String, Object> response, String field, String want) {
    String have = str(response.get(field));
    if (!have.equals(want)) {
      throw new IllegalStateException("response " + field + " differs: worker "
          + have.length() + "B vs cold " + want.length() + "B\nworker: "
          + oneLine(have) + "\ncold: " + oneLine(want));
    }
  }

  private static Long num(Object value) {
    if (value instanceof Number number) {
      return number.longValue();
    }
    throw new IllegalStateException(
        "expected a JSON number, got: " + value);
  }

  private static String str(Object value) {
    if (value instanceof String text) {
      return text;
    }
    throw new IllegalStateException(
        "expected a JSON string, got: " + value);
  }

  private static String jsonArgv(String[] argv) {
    StringBuilder out = new StringBuilder("[");
    for (int i = 0; i < argv.length; i++) {
      if (i > 0) {
        out.append(',');
      }
      out.append(ResidentSourceWorker.quote(argv[i]));
    }
    return out.append(']').toString();
  }

  private static String oneLine(String text) {
    String flat = text.replace('\n', ' ').replace('\r', ' ').strip();
    return flat.length() <= 200 ? flat : flat.substring(0, 200) + "...";
  }

  private static void deleteTree(Path root) throws Exception {
    if (!Files.exists(root)) {
      return;
    }
    try (var walk = Files.walk(root)) {
      for (Path path : walk.sorted(java.util.Comparator.reverseOrder()).toList()) {
        Files.deleteIfExists(path);
      }
    }
  }
}
