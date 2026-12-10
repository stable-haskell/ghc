// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.io.BufferedReader;
import java.io.ByteArrayOutputStream;
import java.io.InputStreamReader;
import java.io.BufferedOutputStream;
import java.io.IOException;
import java.io.OutputStream;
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
import java.util.concurrent.ArrayBlockingQueue;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.RejectedExecutionException;
import java.util.concurrent.ThreadPoolExecutor;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.TimeoutException;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.locks.ReentrantLock;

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
 *       timeout_ms} defaults to {@code 600000} and bounds the whole
 *       request; values outside {@code (0, 600000]} refuse {@code rc 2}.</li>
 *   <li>response: {@code {"id": "...", "rc": 0, "stdout": "...",
 *       "stderr": "...", "elapsed_ms": 42}}.</li>
 *   <li>ping: {@code {"op": "ping"}} (an {@code "id"} is echoed when
 *       present) yields {@code {"ok": true}}.</li>
 *   <li>an optional {@code "env"} object may name exactly
 *       {@code GHC_JVM_EXTRA_CLOSURE_DOCS_DIR} / {@code
 *       GHC_JVM_EXTRA_CLOSURE_JAR} (string values); it applies as this
 *       request's closure bindings only (see Note [Per-request closure
 *       env in the resident worker]).</li>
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
 * connections — one handler thread per connection from a bounded pool,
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
  /*
   * Note [Bounded resident capture, timeout, and connections]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The TIMEOUT_99 cluster (45 timeouts, e.g. T13704b/T15646) traced
   * to this worker: its 60s default fired rc 124 on legitimate large
   * compiles long before the adapter's 600s bound, an unbounded
   * timeout_ms could pin the single-flight compile slot forever, the
   * per-request ByteArrayOutputStream capture grew without limit so
   * one hung/verbose compile OOM-killed the JVM shared by every
   * later test, and socket mode accepted unbounded connections.
   * Bounds now mirror the supervisors that own the budgets: default
   * and maximum timeout are the adapter's 600s (the runner relay
   * waits that plus slack), each captured stream retains at most
   * MAX_CAPTURE_BYTES and then discards with a truncation marker in
   * the reported text, and socket connections run on a bounded pool
   * whose rejection closes the excess channel. Oversized capture
   * never changes rc: only the retained diagnostic text is capped.
   * The per-request bound also covers waiting for the single-flight
   * compile slot: a queued request whose deadline expires while a
   * compile ahead of it runs is refused rc 124 at once (no task was
   * submitted, so no halt and no stale prints), instead of waiting
   * unboundedly behind the slot and then receiving a fresh full bound.
   * Request lines are likewise retained to MAX_REQUEST_LINE_CHARS; a
   * longer line is drained to its newline and refused rc 2, so a
   * newline-less flood cannot grow the shared JVM without limit.
   */

  /** Default per-request bound in milliseconds (the adapter's 600s). */
  public static final long DEFAULT_TIMEOUT_MS = 600_000;

  /** Maximum accepted per-request bound in milliseconds. */
  public static final long MAX_TIMEOUT_MS = 600_000;

  /** Retained bytes per captured stream; excess is discarded. */
  static final long MAX_CAPTURE_BYTES = 8L * 1024 * 1024;

  /** Bounded socket-connection pool shape (threads / queued). */
  private static final int MAX_CONNECTION_THREADS = 16;
  private static final int MAX_QUEUED_CONNECTIONS = 64;

  /**
   * Per-request stdout/stderr capture retaining at most
   * {@link #MAX_CAPTURE_BYTES} bytes (See Note [Bounded resident
   * capture, timeout, and connections]). Writes beyond the cap are
   * discarded and flagged; {@link #text()} appends the marker.
   */
  static final class BoundedCapture extends OutputStream {
    private final ByteArrayOutputStream retained = new ByteArrayOutputStream();
    private boolean truncated;

    @Override
    public synchronized void write(int b) {
      if (retained.size() < MAX_CAPTURE_BYTES) {
        retained.write(b);
      } else {
        truncated = true;
      }
    }

    @Override
    public synchronized void write(byte[] b, int off, int len) {
      int room = (int) MAX_CAPTURE_BYTES - retained.size();
      if (room <= 0) {
        truncated = true;
        return;
      }
      if (len <= room) {
        retained.write(b, off, len);
      } else {
        retained.write(b, off, room);
        truncated = true;
      }
    }

    /** Retained byte count (excludes the truncation marker). */
    int size() {
      return retained.size();
    }

    /** True when any written byte was discarded past the cap. */
    boolean truncated() {
      return truncated;
    }

    /** Retained text, plus the truncation marker when capped. */
    String text() {
      String body = retained.toString(StandardCharsets.UTF_8);
      return truncated ? body + "\n[truncated]\n" : body;
    }
  }

  /** Serializes compiles: they rebind process-global System streams. */
  private static final ReentrantLock COMPILE_LOCK = new ReentrantLock(true);

  /** Retained chars per request line; excess is drained and refused. */
  static final int MAX_REQUEST_LINE_CHARS = 1_048_576;

  /** Sentinel returned by {@link #readRequestLine} for an oversized line. */
  static final String OVERSIZED_REQUEST_LINE = "\u0000oversized-request-line";

  /**
   * Acquire the single-flight compile slot within {@code waitMs}.
   * See Note [Bounded resident capture, timeout, and connections].
   */
  static boolean awaitCompileSlot(long waitMs) throws InterruptedException {
    return COMPILE_LOCK.tryLock(waitMs, TimeUnit.MILLISECONDS);
  }

  /** Release the compile slot held by the calling thread. */
  static void releaseCompileSlot() {
    COMPILE_LOCK.unlock();
  }

  /**
   * Read one request line retaining at most {@link #MAX_REQUEST_LINE_CHARS}
   * chars (trailing CR stripped, as {@code readLine} did). Returns
   * {@code null} at EOF with nothing read, or {@link #OVERSIZED_REQUEST_LINE}
   * after draining an overlong line through its newline (or EOF).
   */
  static String readRequestLine(BufferedReader in) throws IOException {
    StringBuilder retained = new StringBuilder();
    boolean oversized = false;
    int c = -1;
    while ((c = in.read()) != -1) {
      if (c == '\n') {
        break;
      }
      if (!oversized) {
        if (retained.length() < MAX_REQUEST_LINE_CHARS) {
          retained.append((char) c);
        } else {
          oversized = true;
        }
      }
    }
    if (c == -1 && retained.length() == 0 && !oversized) {
      return null;
    }
    if (oversized) {
      return OVERSIZED_REQUEST_LINE;
    }
    int len = retained.length();
    if (len > 0 && retained.charAt(len - 1) == '\r') {
      retained.setLength(len - 1);
    }
    return retained.toString();
  }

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
      while ((line = readRequestLine(in)) != null) {
        if (line.isEmpty()) {
          continue;
        }
        if (OVERSIZED_REQUEST_LINE.equals(line)) {
          emit(protocolOut, oversizedLineResponse());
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

  /** rc 2 verdict for a drained overlong request line (bounded read). */
  private static String oversizedLineResponse() {
    return "{\"id\":null,\"rc\":2,\"stdout\":\"\",\"stderr\":"
        + quote("request line exceeds " + MAX_REQUEST_LINE_CHARS + " chars")
        + ",\"elapsed_ms\":0}";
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
    ExecutorService connections = new ThreadPoolExecutor(
        MAX_CONNECTION_THREADS, MAX_CONNECTION_THREADS, 0L,
        TimeUnit.MILLISECONDS, new ArrayBlockingQueue<>(MAX_QUEUED_CONNECTIONS),
        task -> {
          Thread thread = new Thread(task, "resident-socket-client");
          thread.setDaemon(true);
          return thread;
        }, new ThreadPoolExecutor.AbortPolicy());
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
        try {
          connections.execute(() -> serveConnection(accepted, exec, shutdown, server));
        } catch (RejectedExecutionException e) {
          // Bounded pool saturated (See Note [Bounded resident capture,
          // timeout, and connections]): refuse this connection only.
          try {
            accepted.close();
          } catch (IOException ignored) {
            // Nothing more can be done for a refused connection.
          }
        }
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
      while ((line = readRequestLine(in)) != null) {
        if (line.isEmpty()) {
          continue;
        }
        if (OVERSIZED_REQUEST_LINE.equals(line)) {
          emit(protocolOut, oversizedLineResponse());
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
    String[] closurePair;
    try {
      closurePair = closurePairOf(req.get("env"));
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
      if (timeoutMs <= 0 || timeoutMs > MAX_TIMEOUT_MS) {
        throw new IllegalArgumentException("timeout_ms must be in (0, "
            + MAX_TIMEOUT_MS + "]");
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
    runCompile(id, argv, cwd, timeoutMs, closurePair, protocolOut, exec);
    return false;
  }

  /*
   * Note [Per-request closure env in the resident worker]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A resident JVM's process environment is fixed at spawn, so the
   * testsuite closure bindings (``GHC_JVM_EXTRA_CLOSURE_DOCS_DIR`` /
   * ``GHC_JVM_EXTRA_CLOSURE_JAR``) cannot ride the spawn env when one
   * persistent worker serves many compiles under different bindings:
   * a pair applied for one request would otherwise leak into every
   * later request (and a pair missing at spawn could never be supplied
   * later). Requests therefore may carry an ``"env"`` object naming
   * exactly those two keys; the worker applies them as the
   * ``SourceDriver`` closure properties (property-or-env resolution,
   * present-but-blank blocks the environment fallback -- see Note
   * [Extra closure env wiring] in ``SourceDriver``) for the duration
   * of that one compile and restores the pre-request values
   * afterwards, exactly like ``user.dir``. A request without ``env``
   * clears both properties (legacy environment fallback); a request
   * with ``env`` always wins over the spawn environment, key by key
   * (absent key = explicit blank). The applied pair is cached in
   * {@link #appliedClosureKey} keyed on the exact ``(docs, jar)``
   * values: re-applying the identical pair is a no-op set, and any
   * change or unset re-keys before the compile task starts, so stale
   * closure documents can never be served. Malformed shapes (non-map
   * env, unknown keys, non-string values) refuse ``rc 2`` fail-closed
   * and the worker stays alive.
   */
  /** Cache key of the closure pair currently applied (see Note [Per-request closure env in the resident worker]). */
  private static volatile String appliedClosureKey;

  /** The exact ``(docs, jar)`` property pair a request applies, or null for legacy env fallback. */
  static String[] closurePairOf(Object envRaw) throws Exception {
    if (envRaw == null) {
      return null;
    }
    Map<String, Object> env = Json.obj(envRaw, "env");
    String docs = "";
    String jar = "";
    for (Map.Entry<String, Object> entry : env.entrySet()) {
      String key = entry.getKey();
      if (!key.equals(SourceDriver.EXTRA_CLOSURE_DOCS_DIR_ENV)
          && !key.equals(SourceDriver.EXTRA_CLOSURE_JAR_ENV)) {
        throw new IllegalArgumentException("env key not admitted: " + key);
      }
      String value = Json.str(entry.getValue(), "env." + key);
      if (SourceDriver.EXTRA_CLOSURE_DOCS_DIR_ENV.equals(key)) {
        docs = value;
      } else {
        jar = value;
      }
    }
    return new String[] {docs, jar};
  }

  /**
   * Cache key for one applied pair (null pair = the legacy fallback).
   * Length-prefixed per component (null as {@code -1:}) so the encoding
   * is unambiguous: no pair of distinct pairs shares a key, and null,
   * {@code ""}, and the literal {@code "null"} stay distinct — the old
   * newline-joined spelling aliased {@code ("a\nb","c")} with
   * {@code ("a","b\nc")} and a restored {@code (docs,null)} pair with
   * {@code (docs,"null")}, letting the apply cache-hit skip setting
   * this request's closure properties entirely.
   */
  private static String closureKey(String[] pair) {
    return pair == null ? "<env>" : closureEncode(pair[0]) + closureEncode(pair[1]);
  }

  /** Length-prefixed encoding of one closure component (null distinct). */
  private static String closureEncode(String value) {
    return value == null ? "-1:" : value.length() + ":" + value;
  }

  /** True when both closure properties already hold exactly {@code pair}. */
  private static boolean closurePropsMatch(String[] pair) {
    String docs = System.getProperty(SourceDriver.EXTRA_CLOSURE_DOCS_PROP);
    String jar = System.getProperty(SourceDriver.EXTRA_CLOSURE_JAR_PROP);
    if (pair == null) {
      return docs == null && jar == null;
    }
    return (pair[0] == null ? docs == null : pair[0].equals(docs))
        && (pair[1] == null ? jar == null : pair[1].equals(jar));
  }

  /**
   * Applies one request's closure pair as the SourceDriver properties
   * and returns the pre-request pair for {@link #restoreClosurePair}.
   * A null pair clears both properties (legacy environment fallback).
   */
  static String[] applyClosurePair(String[] pair) {
    String[] previous = new String[] {
      System.getProperty(SourceDriver.EXTRA_CLOSURE_DOCS_PROP),
      System.getProperty(SourceDriver.EXTRA_CLOSURE_JAR_PROP)};
    String key = closureKey(pair);
    if (key.equals(appliedClosureKey) && closurePropsMatch(pair)) {
      return previous;
    }
    appliedClosureKey = key;
    if (pair == null) {
      System.clearProperty(SourceDriver.EXTRA_CLOSURE_DOCS_PROP);
      System.clearProperty(SourceDriver.EXTRA_CLOSURE_JAR_PROP);
    } else {
      System.setProperty(SourceDriver.EXTRA_CLOSURE_DOCS_PROP, pair[0]);
      System.setProperty(SourceDriver.EXTRA_CLOSURE_JAR_PROP, pair[1]);
    }
    return previous;
  }

  /** Restores the pre-request closure pair (null clears) and re-keys the cache. */
  static void restoreClosurePair(String[] previous) {
    if (previous[0] == null) {
      System.clearProperty(SourceDriver.EXTRA_CLOSURE_DOCS_PROP);
    } else {
      System.setProperty(SourceDriver.EXTRA_CLOSURE_DOCS_PROP, previous[0]);
    }
    if (previous[1] == null) {
      System.clearProperty(SourceDriver.EXTRA_CLOSURE_JAR_PROP);
    } else {
      System.setProperty(SourceDriver.EXTRA_CLOSURE_JAR_PROP, previous[1]);
    }
    appliedClosureKey = closureKey(
        previous[0] == null && previous[1] == null ? null : previous);
  }

  private static void runCompile(
      Object id, List<String> argv, String cwd, long timeoutMs, String[] closurePair,
      PrintStream protocolOut, ExecutorService exec) {
    // Socket mode serves concurrent connections, but compiles rebind
    // process-global System streams and user.dir: serialize them
    // single-flight exactly as stdio mode always did. The slot wait
    // counts toward this request's bound (See Note [Bounded resident
    // capture, timeout, and connections]): expiry while queued is a
    // plain rc 124 with no submission, so the compile ahead is not
    // halted and no stale task exists to corrupt later responses.
    long start = System.nanoTime();
    boolean acquired;
    try {
      acquired = awaitCompileSlot(timeoutMs);
    } catch (InterruptedException e) {
      Thread.interrupted();
      emit(protocolOut, "{\"id\":" + jsonOf(id) + ",\"rc\":1,\"stdout\":\"\","
          + "\"stderr\":" + quote("interrupted while waiting for the compile slot")
          + ",\"elapsed_ms\":" + elapsedMs(start) + "}");
      return;
    }
    if (!acquired) {
      emit(protocolOut, "{\"id\":" + jsonOf(id) + ",\"rc\":124,\"stdout\":\"\","
          + "\"stderr\":" + quote("timed out waiting for compile slot after "
              + timeoutMs + "ms")
          + ",\"elapsed_ms\":" + elapsedMs(start) + "}");
      return;
    }
    try {
      long remainingMs = timeoutMs - elapsedMs(start);
      if (remainingMs <= 0) {
        emit(protocolOut, "{\"id\":" + jsonOf(id) + ",\"rc\":124,\"stdout\":\"\","
            + "\"stderr\":" + quote("request timed out after " + timeoutMs + "ms")
            + ",\"elapsed_ms\":" + elapsedMs(start) + "}");
        return;
      }
      runCompileLocked(id, argv, cwd, remainingMs, closurePair, start, protocolOut, exec);
    } finally {
      releaseCompileSlot();
    }
  }

  private static void runCompileLocked(
      Object id, List<String> argv, String cwd, long timeoutMs, String[] closurePair,
      long start, PrintStream protocolOut, ExecutorService exec) {
    BoundedCapture outBuf = new BoundedCapture();
    BoundedCapture errBuf = new BoundedCapture();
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
    // Per-request closure bindings (see Note [Per-request closure env
    // in the resident worker]): applied before the compile task and
    // restored in the finally below, so no request's closure can leak
    // into a later request in this JVM.
    String[] prevClosurePair = applyClosurePair(closurePair);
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
      String stdout = outBuf.text();
      String stderr = errBuf.text();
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
      restoreClosurePair(prevClosurePair);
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
