// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.io.BufferedReader;
import java.io.ByteArrayOutputStream;
import java.io.InputStreamReader;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.TimeoutException;

/**
 * Persistent line-delimited JSON (JSONL) resident compiler worker.
 *
 * <p>One JVM serves many consecutive compile requests over {@code stdin} /
 * {@code stdout}, so a matrix campaign pays one cold start (plus JIT
 * warm-up over the reader, optimizer, codegen, loader-check, and pruner
 * lanes) instead of one JVM per test. Every request invokes the exact
 * {@link SourceDriver} CLI surface, and every response carries the exact
 * {@code (rc, stdout, stderr)} the cold subprocess would have produced.
 *
 * <p>Protocol (UTF-8, one JSON object per line, responses on the process's
 * original {@code stdout}, which is never rebound):
 *
 * <ul>
 *   <li>compile: {@code {"id": "...", "argv": [...], "cwd": "/abs/path",
 *       "timeout_ms": 60000}} — {@code argv} is the exact CLI argv the
 *       cold driver accepts; {@code cwd} must be an absolute existing
 *       directory and becomes this request's working directory. {@code
 *       timeout_ms} defaults to {@code 60000} and bounds the whole
 *       request.</li>
 *   <li>response: {@code {"id": "...", "rc": 0, "stdout": "...",
 *       "stderr": "...", "elapsed_ms": 42}}.</li>
 *   <li>ping: {@code {"op": "ping"}} (an {@code "id"} is echoed when
 *       present) yields {@code {"ok": true}}.</li>
 *   <li>malformed requests yield {@code rc 2} with the diagnosis on
 *       {@code stderr}; the worker stays alive. EOF exits {@code 0}.</li>
 * </ul>
 *
 * <p>Per-request diagnostic capture: the worker saves its protocol stream
 * before rebinding {@code System.out}/{@code System.err} to per-request
 * buffers, so user and compiler prints can never corrupt the JSONL
 * stream. On request timeout the worker emits {@code rc 124} and halts
 * (the supervisor respawns a clean JVM); the stale compile task can
 * therefore never bleed into a later response.
 *
 * <p>Run: {@code java -cp <compiler>:<rts>:<validator>
 * ghcjvm.compiler.driver.ResidentSourceWorker}.
 */
public final class ResidentSourceWorker {
  /** Default per-request bound in milliseconds. */
  public static final long DEFAULT_TIMEOUT_MS = 60_000;

  private ResidentSourceWorker() {}

  public static void main(String[] args) throws Exception {
    // Resident-lane gate (see DriverPipeline#inProcessBuildJvm): this
    // JVM serves every request, so the compiler and assembly stages run
    // in-process instead of paying a cold JVM spawn per compile. The
    // property never leaves this JVM (child argv is untouched), so the
    // cold CLI path keeps its subprocess route byte-identical.
    System.setProperty(
        DriverPipeline.IN_PROCESS_BUILD_JVM_PROPERTY, "true");
    PrintStream protocolOut = System.out;
    BufferedReader in = new BufferedReader(
        new InputStreamReader(System.in, StandardCharsets.UTF_8));
    ExecutorService exec = Executors.newSingleThreadExecutor(task -> {
      Thread thread = new Thread(task, "resident-compile");
      thread.setDaemon(true);
      return thread;
    });
    try {
      String line;
      while ((line = in.readLine()) != null) {
        if (line.isEmpty()) {
          continue;
        }
        handle(line, protocolOut, exec);
      }
    } finally {
      exec.shutdownNow();
    }
  }

  private static void handle(
      String line, PrintStream protocolOut, ExecutorService exec) {
    Object id = null;
    Map<String, Object> req;
    try {
      req = Json.obj(Json.parse(line), "request");
    } catch (Exception e) {
      emit(protocolOut, "{\"id\":null,\"rc\":2,\"stdout\":\"\",\"stderr\":"
          + quote("malformed request: " + message(e)) + ",\"elapsed_ms\":0}");
      return;
    }
    id = req.get("id");
    Object op = req.get("op");
    if (op != null) {
      if ("ping".equals(op)) {
        emit(protocolOut, "{\"ok\":true" + idField(id) + "}");
      } else {
        emit(protocolOut, "{\"id\":" + jsonOf(id) + ",\"rc\":2,\"stdout\":\"\","
            + "\"stderr\":" + quote("unknown op: " + op) + ",\"elapsed_ms\":0}");
      }
      return;
    }
    List<String> argv;
    String cwd;
    long timeoutMs = DEFAULT_TIMEOUT_MS;
    try {
      argv = stringList(Json.arr(req.get("argv"), "argv"));
      Object cwdRaw = req.get("cwd");
      if (!(cwdRaw instanceof String)) {
        throw new IllegalArgumentException("cwd must be a string");
      }
      cwd = (String) cwdRaw;
      Object timeoutRaw = req.get("timeout_ms");
      if (timeoutRaw != null) {
        timeoutMs = Json.num(timeoutRaw, "timeout_ms").longValue();
      }
      if (timeoutMs <= 0) {
        throw new IllegalArgumentException("timeout_ms must be positive");
      }
    } catch (Exception e) {
      emit(protocolOut, "{\"id\":" + jsonOf(id) + ",\"rc\":2,\"stdout\":\"\","
          + "\"stderr\":" + quote("bad request: " + message(e)) + ",\"elapsed_ms\":0}");
      return;
    }
    if (argv.isEmpty()) {
      emit(protocolOut, "{\"id\":" + jsonOf(id) + ",\"rc\":2,\"stdout\":\"\","
          + "\"stderr\":\"argv must not be empty\",\"elapsed_ms\":0}");
      return;
    }
    Path cwdPath = Path.of(cwd);
    if (!cwdPath.isAbsolute() || !Files.isDirectory(cwdPath)) {
      emit(protocolOut, "{\"id\":" + jsonOf(id) + ",\"rc\":2,\"stdout\":\"\","
          + "\"stderr\":" + quote("cwd is not an absolute directory: " + cwd)
          + ",\"elapsed_ms\":0}");
      return;
    }
    runCompile(id, argv, cwd, timeoutMs, protocolOut, exec);
  }

  private static void runCompile(
      Object id, List<String> argv, String cwd, long timeoutMs,
      PrintStream protocolOut, ExecutorService exec) {
    long start = System.nanoTime();
    ByteArrayOutputStream outBuf = new ByteArrayOutputStream();
    ByteArrayOutputStream errBuf = new ByteArrayOutputStream();
    PrintStream prevOut = System.out;
    PrintStream prevErr = System.err;
    System.setOut(new PrintStream(outBuf, true, StandardCharsets.UTF_8));
    System.setErr(new PrintStream(errBuf, true, StandardCharsets.UTF_8));
    // The driver resolves relative spellings against user.dir at request
    // time; single-flight per JVM makes this race-free.
    System.setProperty("user.dir", cwd);
    String[] cli = argv.toArray(new String[0]);
    Future<Integer> task = exec.submit(() -> SourceDriver.run(cli));
    int rc;
    String failure = null;
    boolean fatal = false;
    try {
      rc = task.get(timeoutMs, TimeUnit.MILLISECONDS);
    } catch (TimeoutException e) {
      // Never restore the streams here: the stale task may still be
      // printing into the per-request buffers, and restoring would let
      // it corrupt the protocol stream or a later response. Emit the
      // timeout verdict, flush, and halt; the supervisor respawns clean.
      emit(protocolOut, "{\"id\":" + jsonOf(id) + ",\"rc\":124,\"stdout\":\"\","
          + "\"stderr\":" + quote("request timed out after " + timeoutMs + "ms")
          + ",\"elapsed_ms\":" + elapsedMs(start) + "}");
      protocolOut.flush();
      Runtime.getRuntime().halt(124);
      return;
    } catch (ExecutionException e) {
      rc = 1;
      failure = stackOf(e.getCause());
      fatal = e.getCause() instanceof VirtualMachineError;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      rc = 1;
      failure = "interrupted while waiting for the compile task";
    }
    String stdout = outBuf.toString(StandardCharsets.UTF_8);
    String stderr = errBuf.toString(StandardCharsets.UTF_8);
    if (failure != null) {
      stderr = stderr + failure;
    }
    System.setOut(prevOut);
    System.setErr(prevErr);
    emit(protocolOut, "{\"id\":" + jsonOf(id) + ",\"rc\":" + rc
        + ",\"stdout\":" + quote(stdout) + ",\"stderr\":" + quote(stderr)
        + ",\"elapsed_ms\":" + elapsedMs(start) + "}");
    if (fatal) {
      protocolOut.flush();
      Runtime.getRuntime().halt(1);
    }
  }

  private static List<String> stringList(List<Object> raw) throws Exception {
    List<String> out = new ArrayList<>(raw.size());
    for (Object entry : raw) {
      out.add(Json.str(entry, "argv element"));
    }
    return out;
  }

  private static long elapsedMs(long start) {
    return (System.nanoTime() - start) / 1_000_000L;
  }

  private static String message(Exception e) {
    String text = e.getMessage();
    return text == null ? e.toString() : text;
  }

  private static String stackOf(Throwable cause) {
    if (cause == null) {
      return "compile task failed\n";
    }
    StringBuilder text = new StringBuilder();
    text.append(cause).append('\n');
    for (StackTraceElement frame : cause.getStackTrace()) {
      text.append("    at ").append(frame).append('\n');
      if (text.length() > 16_384) {
        break;
      }
    }
    return text.toString();
  }

  private static void emit(PrintStream protocolOut, String line) {
    // Single-flight per JVM: no interleaving is possible except from a
    // timed-out stale task, which never reaches this stream (it is
    // halted, never restored). Synchronized as backstop documentation.
    synchronized (protocolOut) {
      protocolOut.println(line);
      protocolOut.flush();
    }
  }

  private static String idField(Object id) {
    return id == null ? "" : ",\"id\":" + jsonOf(id);
  }

  private static String jsonOf(Object value) {
    if (value == null) {
      return "null";
    }
    if (value instanceof Number || value instanceof Boolean) {
      return value.toString();
    }
    return quote(value.toString());
  }

  /** Lowercase hex digits for {@code \\u} escapes (matches {@code %04x}). */
  private static final char[] QUOTE_HEX = "0123456789abcdef".toCharArray();

  /**
   * Minimal JSON string escaper for response emission (UTF-8 kept raw).
   * Hot on every response: control escapes append from the digit table,
   * never through a formatter allocation per character. See Note
   * [Driver boot publish throughput] in {@code Resources}.
   */
  static String quote(String text) {
    StringBuilder out = new StringBuilder(text.length() + 2);
    out.append('"');
    for (int i = 0; i < text.length(); i++) {
      char c = text.charAt(i);
      switch (c) {
        case '"':
          out.append("\\\"");
          break;
        case '\\':
          out.append("\\\\");
          break;
        case '\n':
          out.append("\\n");
          break;
        case '\r':
          out.append("\\r");
          break;
        case '\t':
          out.append("\\t");
          break;
        case '\b':
          out.append("\\b");
          break;
        case '\f':
          out.append("\\f");
          break;
        default:
          if (c < 0x20) {
            out.append("\\u");
            out.append(QUOTE_HEX[(c >>> 12) & 0xF]);
            out.append(QUOTE_HEX[(c >>> 8) & 0xF]);
            out.append(QUOTE_HEX[(c >>> 4) & 0xF]);
            out.append(QUOTE_HEX[c & 0xF]);
          } else {
            out.append(c);
          }
          break;
      }
    }
    out.append('"');
    return out.toString();
  }
}
