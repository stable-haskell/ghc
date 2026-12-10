// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.io.BufferedReader;
import java.io.ByteArrayOutputStream;
import java.io.InputStreamReader;
import java.io.BufferedOutputStream;
import java.io.IOException;
import java.io.PrintStream;
import java.net.StandardProtocolFamily;
import java.net.UnixDomainSocketAddress;
import java.nio.channels.Channels;
import java.nio.channels.ClosedChannelException;
import java.nio.channels.ServerSocketChannel;
import java.nio.channels.SocketChannel;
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
import java.util.concurrent.atomic.AtomicBoolean;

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
 * <p>Socket mode ({@code --socket <path>}): the identical JSONL
 * protocol is served over a persistent Unix-domain socket
 * ({@code ServerSocketChannel.open(StandardProtocolFamily.UNIX)} bound
 * to {@code UnixDomainSocketAddress.of(path)}) instead of stdio, so one
 * daemon JVM ({@code -Xmx4g} friendly) can serve many concurrent client
 * connections — one handler thread per connection from a cached pool,
 * compiles still serialized single-flight (they rebind
 * {@code System.out}/{@code System.err}, which is process-global).
 * {@code {"op":"shutdown"}} replies {@code {"ok":true,...}} and closes
 * the listener; EOF on a connection closes only that connection.
 * SIGTERM/EOF cleanup deletes the socket file. A stale socket file
 * from a dead daemon is unlinked before bind, but a socket path that
 * still accepts a connection is live-owned and is refused fail-closed
 * (exit 2) instead of being unlinked from under its owner
 * (INV-COMP-008 epoch discipline); a non-socket path or a
 * relative path is likewise refused. Request timeouts keep
 * the stdio semantics exactly: emit {@code rc 124}, then halt so the
 * supervisor respawns a clean JVM.
 *
 * <p>Run: {@code java -cp <compiler>:<rts>:<validator>
 * ghcjvm.compiler.driver.ResidentSourceWorker [--socket <path>]}.
 */
public final class ResidentSourceWorker {
  /** Default per-request bound in milliseconds. */
  public static final long DEFAULT_TIMEOUT_MS = 60_000;

  /** Serializes compiles: they rebind process-global System streams. */
  private static final Object COMPILE_LOCK = new Object();

  private ResidentSourceWorker() {}

  public static void main(String[] args) throws Exception {
    // Resident-lane gate (see DriverPipeline#inProcessBuildJvm): this
    // JVM serves every request, so the compiler and assembly stages run
    // in-process instead of paying a cold JVM spawn per compile. The
    // property never leaves this JVM (child argv is untouched), so the
    // cold CLI path keeps its subprocess route byte-identical.
    System.setProperty(
        DriverPipeline.IN_PROCESS_BUILD_JVM_PROPERTY, "true");
    if (args.length == 0) {
      serveStdio();
      return;
    }
    if (args.length == 2 && "--socket".equals(args[0])) {
      serveSocket(Path.of(args[1]));
      return;
    }
    System.err.println("usage: ResidentSourceWorker [--socket <abs-path>]");
    System.exit(2);
  }

  private static ExecutorService newCompileExecutor() {
    return Executors.newSingleThreadExecutor(task -> {
      Thread thread = new Thread(task, "resident-compile");
      thread.setDaemon(true);
      return thread;
    });
  }

  private static void serveStdio() throws Exception {
    PrintStream protocolOut = System.out;
    BufferedReader in = new BufferedReader(
        new InputStreamReader(System.in, StandardCharsets.UTF_8));
    ExecutorService exec = newCompileExecutor();
    try {
      String line;
      while ((line = in.readLine()) != null) {
        if (line.isEmpty()) {
          continue;
        }
        if (handle(line, protocolOut, exec)) {
          break;
        }
      }
    } finally {
      exec.shutdownNow();
    }
  }

  private static void serveSocket(Path socketPath) throws Exception {
    if (!socketPath.isAbsolute()) {
      System.err.println("resident worker: --socket path must be absolute: "
          + socketPath);
      System.exit(2);
    }
    Path parent = socketPath.getParent();
    if (parent == null || !Files.isDirectory(parent)) {
      System.err.println("resident worker: --socket parent is not a directory: "
          + socketPath);
      System.exit(2);
    }
    if (Files.exists(socketPath)) {
      // No Files.isSocket in the JDK: a stale socket file reports as
      // "other" (not regular/directory/link), which is exactly the
      // deletable-stale case; regular files and directories refuse.
      boolean staleSocket = Files.readAttributes(socketPath,
          java.nio.file.attribute.BasicFileAttributes.class).isOther();
      if (!staleSocket) {
        System.err.println("resident worker: --socket path exists and is not "
            + "a socket, refusing: " + socketPath);
        System.exit(2);
      }
      // A connectable socket is live-owned (INV-COMP-008): refuse
      // rather than unlink it from under the serving worker. Only a
      // refused probe (dead daemon) may unlink the stale file.
      if (socketAcceptsConnection(socketPath)) {
        System.err.println("resident worker: --socket path is "
            + "live-owned, refusing: " + socketPath);
        System.exit(2);
      }
      Files.delete(socketPath);
    }
    ExecutorService exec = newCompileExecutor();
    ExecutorService connections = Executors.newCachedThreadPool(task -> {
      Thread thread = new Thread(task, "resident-socket-client");
      thread.setDaemon(true);
      return thread;
    });
    AtomicBoolean shutdown = new AtomicBoolean(false);
    ServerSocketChannel server = ServerSocketChannel.open(
        StandardProtocolFamily.UNIX);
    try {
      server.bind(UnixDomainSocketAddress.of(socketPath));
      Runtime.getRuntime().addShutdownHook(new Thread(() -> {
        shutdown.set(true);
        try {
          server.close();
        } catch (IOException ignored) {
          // Hook cleanup is best-effort; unlink below still runs.
        }
        try {
          Files.deleteIfExists(socketPath);
        } catch (IOException ignored) {
          // Nothing more can be done during JVM teardown.
        }
      }, "resident-socket-cleanup"));
      while (!shutdown.get()) {
        SocketChannel channel;
        try {
          channel = server.accept();
        } catch (ClosedChannelException e) {
          break;
        }
        SocketChannel accepted = channel;
        connections.execute(() -> serveConnection(accepted, exec, shutdown, server));
      }
    } finally {
      shutdown.set(true);
      try {
        server.close();
      } catch (IOException ignored) {
        // Listener cleanup is best-effort on the already-closing path.
      }
      connections.shutdownNow();
      exec.shutdownNow();
      Files.deleteIfExists(socketPath);
    }
  }

  /** True when a live worker accepts connections at {@code socketPath}. */
  private static boolean socketAcceptsConnection(Path socketPath) {
    try (SocketChannel probe = SocketChannel.open(
        StandardProtocolFamily.UNIX)) {
      probe.connect(UnixDomainSocketAddress.of(socketPath));
      return true;
    } catch (IOException | RuntimeException e) {
      return false;
    }
  }

  private static void serveConnection(
      SocketChannel channel, ExecutorService exec, AtomicBoolean shutdown,
      ServerSocketChannel server) {
    try (channel) {
      BufferedReader in = new BufferedReader(new InputStreamReader(
          Channels.newInputStream(channel), StandardCharsets.UTF_8));
      PrintStream protocolOut = new PrintStream(
          new BufferedOutputStream(Channels.newOutputStream(channel)),
          true, StandardCharsets.UTF_8);
      String line;
      while ((line = in.readLine()) != null) {
        if (line.isEmpty()) {
          continue;
        }
        if (handle(line, protocolOut, exec)) {
          shutdown.set(true);
          try {
            server.close();
          } catch (IOException ignored) {
            // Closing the listener is the shutdown signal itself.
          }
          break;
        }
      }
    } catch (IOException ignored) {
      // Client disconnect / EOF ends only this connection.
    }
  }

  /** Returns true when the request asked this worker to shut down. */
  private static boolean handle(
      String line, PrintStream protocolOut, ExecutorService exec) {
    Object id = null;
    Map<String, Object> req;
    try {
      req = Json.obj(Json.parse(line), "request");
    } catch (Exception e) {
      emit(protocolOut, "{\"id\":null,\"rc\":2,\"stdout\":\"\",\"stderr\":"
          + quote("malformed request: " + message(e)) + ",\"elapsed_ms\":0}");
      return false;
    }
    id = req.get("id");
    Object op = req.get("op");
    if (op != null) {
      if ("ping".equals(op)) {
        emit(protocolOut, "{\"ok\":true" + idField(id) + "}");
      } else if ("shutdown".equals(op)) {
        emit(protocolOut, "{\"ok\":true,\"shutdown\":true" + idField(id) + "}");
        protocolOut.flush();
        return true;
      } else {
        emit(protocolOut, "{\"id\":" + jsonOf(id) + ",\"rc\":2,\"stdout\":\"\","
            + "\"stderr\":" + quote("unknown op: " + op) + ",\"elapsed_ms\":0}");
      }
      return false;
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
      return false;
    }
    if (argv.isEmpty()) {
      emit(protocolOut, "{\"id\":" + jsonOf(id) + ",\"rc\":2,\"stdout\":\"\","
          + "\"stderr\":\"argv must not be empty\",\"elapsed_ms\":0}");
      return false;
    }
    Path cwdPath = Path.of(cwd);
    if (!cwdPath.isAbsolute() || !Files.isDirectory(cwdPath)) {
      emit(protocolOut, "{\"id\":" + jsonOf(id) + ",\"rc\":2,\"stdout\":\"\","
          + "\"stderr\":" + quote("cwd is not an absolute directory: " + cwd)
          + ",\"elapsed_ms\":0}");
      return false;
    }
    runCompile(id, argv, cwd, timeoutMs, protocolOut, exec);
    return false;
  }

  private static void runCompile(
      Object id, List<String> argv, String cwd, long timeoutMs,
      PrintStream protocolOut, ExecutorService exec) {
    // Socket mode serves concurrent connections, but compiles rebind
    // process-global System streams and user.dir: serialize them
    // single-flight exactly as stdio mode always did.
    synchronized (COMPILE_LOCK) {
      runCompileLocked(id, argv, cwd, timeoutMs, protocolOut, exec);
    }
  }

  private static void runCompileLocked(
      Object id, List<String> argv, String cwd, long timeoutMs,
      PrintStream protocolOut, ExecutorService exec) {
    long start = System.nanoTime();
    ByteArrayOutputStream outBuf = new ByteArrayOutputStream();
    ByteArrayOutputStream errBuf = new ByteArrayOutputStream();
    PrintStream prevOut = System.out;
    PrintStream prevErr = System.err;
    String prevUserDir = System.getProperty("user.dir");
    System.setOut(new PrintStream(outBuf, true, StandardCharsets.UTF_8));
    System.setErr(new PrintStream(errBuf, true, StandardCharsets.UTF_8));
    // The driver resolves relative spellings against user.dir at request
    // time; single-flight per JVM makes this race-free. The pre-request
    // value is restored in the finally below so no request's cwd can leak
    // into idle/ping handling or a later request that reads user.dir
    // before rebinding it.
    System.setProperty("user.dir", cwd);
    String[] cli = argv.toArray(new String[0]);
    Future<Integer> task = exec.submit(() -> SourceDriver.run(cli));
    try {
      int rc;
      String failure = null;
      boolean fatal = false;
      try {
        rc = task.get(timeoutMs, TimeUnit.MILLISECONDS);
      } catch (TimeoutException e) {
        // Never restore the streams here: halt never returns, so the
        // finally below does not run and the stale task may still be
        // printing into the per-request buffers; restoring would let it
        // corrupt the protocol stream or a later response. Emit the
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
        // Clear the flag instead of restoring it: this thread serves the
        // next request, and a sticky interrupt would make its Future.get
        // throw immediately, corrupting an unrelated later response.
        Thread.interrupted();
        rc = 1;
        failure = "interrupted while waiting for the compile task";
      }
      String stdout = outBuf.toString(StandardCharsets.UTF_8);
      String stderr = errBuf.toString(StandardCharsets.UTF_8);
      if (failure != null) {
        stderr = stderr + failure;
      }
      emit(protocolOut, "{\"id\":" + jsonOf(id) + ",\"rc\":" + rc
          + ",\"stdout\":" + quote(stdout) + ",\"stderr\":" + quote(stderr)
          + ",\"elapsed_ms\":" + elapsedMs(start) + "}");
      if (fatal) {
        protocolOut.flush();
        Runtime.getRuntime().halt(1);
      }
    } finally {
      System.setOut(prevOut);
      System.setErr(prevErr);
      if (prevUserDir == null) {
        System.clearProperty("user.dir");
      } else {
        System.setProperty("user.dir", prevUserDir);
      }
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
