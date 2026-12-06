// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.TimeUnit;
import java.util.regex.Pattern;

/**
 * Bounded subprocess execution for driver stages.
 *
 * <p>Every spawn is argv-style (never a shell string), runs with an
 * explicit working directory, carries an explicit timeout, and drains
 * stdout and stderr through fixed per-stream caps (1 MiB each). An
 * overrun is never truncated silently: the outcome reports {@link
 * Outcome#overCap} and the pipeline fails the build loudly, the same
 * way the reference driver fails a run whose output passes its cap.
 *
 * <p>The child environment is a sanitized allowlist, not the inherited
 * environment minus a denylist. Credential-shaped names are stripped
 * first (deny patterns run before any keep rule, so a kept family can
 * never smuggle one back in); then only these survive: the POSIX /
 * toolchain identity set, the thirteen glibc locale categories, the
 * enumerated Nix toolchain inputs, and the salted Nix wrapper-marker
 * shape. Everything else is dropped. This mirrors the reference
 * {@code agent_env.sanitize_env} name for name; the comments there
 * carry the measured rationale, which is not repeated here.
 *
 * <p>Caller overrides are restricted to {@code PATH} and
 * {@code PYTHONPATH} — the only two the reference pipeline ever
 * passes (recorded frontend tool roots, recorded validator path) —
 * and must arrive as complete values. Anything else is refused loudly
 * rather than forwarded.
 *
 * <p>Timeout handling destroys only the direct child (then
 * forcibly), reaps it, and reports {@link Outcome#timedOut}. The
 * driver makes no process-group or supervision claim: unlike the
 * reference process-group runner, a Java spawn cannot end the child's
 * own descendants, and orphaned grandchildren are possible. The
 * agreed process-group seam is still pending; nothing here supervises
 * production. Reader threads are joined on a bound and a linger is
 * reported loudly instead of racing silently.
 *
 * <p>No Python is ever spawned from this class itself; the normal
 * path is JVM-only and the old Python install is preserved
 * separately, never consulted here.
 *
 * <p>{@link #runSupervised} routes a stage through the adopted
 * compiler-owned supervisor helper ({@link Supervisor}): stdin stays
 * open during the run (EOF cancels), the deadline covers execution
 * plus drain, over-cap refuses at 16 MiB per stream, and post-kill
 * drain is bounded. Exit meaning stays with the helper's own failure
 * protocol; raw diagnostics are retained and no claim beyond it is
 * made. The helper binary must be installed; until then the pipeline
 * keeps direct-child semantics.
 */
public final class Subprocess {
  /** Per-stream capture cap; overruns refuse the build, never truncate. */
  public static final int MAX_OUTPUT_BYTES = 1 << 20;

  /** Grace for a destroyed child to exit before it is forcibly killed. */
  private static final long DESTROY_GRACE_SECONDS = 5;

  /** Bound for joining one stream-drain thread after the child is reaped. */
  private static final long READER_JOIN_MILLIS = 30_000;

  /** Per-stream capture cap on the supervised route; overruns refuse. */
  public static final int SUPERVISED_MAX_OUTPUT_BYTES = 16 << 20;

  /** Post-kill drain bound on the supervised route. */
  private static final long SUPERVISED_JOIN_MILLIS = 2_000;

  /** The only caller-override names the reference pipeline ever passes. */
  private static final List<String> EXTRA_NAMES = List.of("PATH", "PYTHONPATH");

  /** Credential-shaped names stripped before any keep rule (case-insensitive). */
  private static final List<Pattern> DENY = List.of(
      Pattern.compile("API[_-]?KEY", Pattern.CASE_INSENSITIVE),
      Pattern.compile("ACCESS[_-]?TOKEN", Pattern.CASE_INSENSITIVE),
      Pattern.compile("AUTH[_-]?TOKEN", Pattern.CASE_INSENSITIVE),
      Pattern.compile("SECRET", Pattern.CASE_INSENSITIVE),
      Pattern.compile("PASSWORD", Pattern.CASE_INSENSITIVE),
      Pattern.compile("PRIVATE[_-]?KEY", Pattern.CASE_INSENSITIVE),
      Pattern.compile("SSH_AUTH_SOCK", Pattern.CASE_INSENSITIVE),
      Pattern.compile("SSH_AGENT_PID", Pattern.CASE_INSENSITIVE),
      Pattern.compile("^SSH_KEY", Pattern.CASE_INSENSITIVE),
      Pattern.compile("GITHUB_TOKEN", Pattern.CASE_INSENSITIVE),
      Pattern.compile("^GH_TOKEN$", Pattern.CASE_INSENSITIVE),
      Pattern.compile("GITLAB_TOKEN", Pattern.CASE_INSENSITIVE),
      Pattern.compile("GITLAB_PRIVATE_TOKEN", Pattern.CASE_INSENSITIVE),
      Pattern.compile("^AWS_", Pattern.CASE_INSENSITIVE),
      Pattern.compile("GOOGLE_APPLICATION_CREDENTIALS", Pattern.CASE_INSENSITIVE),
      Pattern.compile("OPENAI_", Pattern.CASE_INSENSITIVE),
      Pattern.compile("ANTHROPIC_", Pattern.CASE_INSENSITIVE),
      Pattern.compile("XAI_API", Pattern.CASE_INSENSITIVE),
      Pattern.compile("GROK_API", Pattern.CASE_INSENSITIVE),
      Pattern.compile("CACHIX_AUTH", Pattern.CASE_INSENSITIVE),
      Pattern.compile("NIX_USER_CONF", Pattern.CASE_INSENSITIVE),
      Pattern.compile("BROWSER", Pattern.CASE_INSENSITIVE),
      Pattern.compile("CHROME_", Pattern.CASE_INSENSITIVE),
      Pattern.compile("GNUPGHOME", Pattern.CASE_INSENSITIVE));

  /** POSIX/toolchain identity names kept verbatim. */
  private static final List<String> KEEP = List.of(
      "PATH", "HOME", "USER", "LOGNAME", "LANG", "LC_ALL", "LC_CTYPE", "TERM",
      "TMPDIR", "TMP", "TEMP", "NIX_PATH", "NIX_SSL_CERT_FILE", "DEVELOPER_DIR",
      "SDKROOT", "SSL_CERT_FILE", "JAVA_HOME", "MACOSX_DEPLOYMENT_TARGET",
      "GHC0", "GHC_JVM_PROFILE", "GHC_JVM_SRC", "PYTHONPATH", "TZ",
      "PYTHONHASHSEED", "PWD", "SHLVL", "_");

  /** The glibc locale categories (a strict superset on darwin). */
  private static final List<String> KEEP_LC = List.of(
      "LC_ALL", "LC_COLLATE", "LC_CTYPE", "LC_MESSAGES", "LC_MONETARY",
      "LC_NUMERIC", "LC_TIME", "LC_PAPER", "LC_NAME", "LC_ADDRESS",
      "LC_TELEPHONE", "LC_MEASUREMENT", "LC_IDENTIFICATION");

  /** Enumerated Nix toolchain inputs (never matched by prefix). */
  private static final List<String> KEEP_NIX = List.of(
      "NIX_PATH", "NIX_SSL_CERT_FILE", "NIX_STORE", "NIX_PROFILES",
      "NIX_USER_PROFILE_DIR", "NIX_BUILD_CORES", "NIX_BUILD_TOP",
      "NIX_CC", "NIX_BINTOOLS", "NIX_APPLE_SDK_VERSION",
      "NIX_CFLAGS_COMPILE", "NIX_CFLAGS_COMPILE_FOR_TARGET",
      "NIX_CFLAGS_LINK", "NIX_LDFLAGS", "NIX_LDFLAGS_FOR_TARGET",
      "NIX_LDFLAGS_BEFORE", "NIX_HARDENING_ENABLE", "NIX_ENFORCE_NO_NATIVE",
      "NIX_DONT_SET_RPATH", "NIX_DONT_SET_RPATH_FOR_BUILD",
      "NIX_NO_SELF_RPATH", "NIX_IGNORE_LD_THROUGH_GCC");

  /** Salted Nix wrapper markers: known family, known role, triple. */
  private static final Pattern KEEP_NIX_MARKER = Pattern.compile(
      "^NIX_(?:CC|BINTOOLS|PKG_CONFIG)_WRAPPER_TARGET_(?:HOST|BUILD|TARGET)_[A-Za-z0-9_]+$");

  /**
   * B-B3 single-pass sanitize: the keep families as one hash set (a
   * single probe per name instead of three linear scans) and the deny
   * shapes as one combined alternation (a single matcher pass per
   * name instead of up to twenty-five). Membership and find
   * semantics are unchanged: the set is the exact union of the three
   * keep lists, and the alternation matches exactly when some deny
   * shape matches.
   */
  private static final Set<String> KEEP_EXACT = unionKeep();

  /** One matcher pass over every deny shape; see {@link #KEEP_EXACT}. */
  private static final Pattern DENY_ANY = compileDenyAny();

  private Subprocess() {}

  /** Exact union of the keep lists, built once at class init. */
  private static java.util.Set<String> unionKeep() {
    java.util.HashSet<String> names =
        new java.util.HashSet<>(KEEP.size() + KEEP_LC.size() + KEEP_NIX.size());
    names.addAll(KEEP);
    names.addAll(KEEP_LC);
    names.addAll(KEEP_NIX);
    return java.util.Collections.unmodifiableSet(names);
  }

  /** Alternation of every deny shape, built once at class init. */
  private static Pattern compileDenyAny() {
    StringBuilder alt = new StringBuilder();
    for (Pattern pattern : DENY) {
      if (alt.length() > 0) {
        alt.append('|');
      }
      alt.append("(?:").append(pattern.pattern()).append(')');
    }
    return Pattern.compile(alt.toString(), Pattern.CASE_INSENSITIVE);
  }

  /**
   * What a bounded stage execution produced.
   *
   * @param overCap true when a stream passed the cap: bytes were lost, fail loudly.
   * @param readersLingered true when a drain thread was still alive after the join bound.
   */
  public record Outcome(
      int exit, String stdout, String stderr,
      boolean overCap, boolean readersLingered, boolean timedOut) {}

  /** The sanitized allowlist over the current process environment. */
  public static Map<String, String> sanitizedBase() {
    return sanitize(System.getenv());
  }

  /** The sanitized allowlist over an explicit map (test seam). */
  static Map<String, String> sanitize(Map<String, String> env) {
    // B-B3: the result map is presized for the whole input (no resize
    // copies while filling); insertion order is unchanged. See
    // KEEP_EXACT/DENY_ANY for the single-pass membership checks.
    Map<String, String> out = new LinkedHashMap<>(Math.max(16, env.size() * 2));
    for (Map.Entry<String, String> entry : env.entrySet()) {
      if (denied(entry.getKey())) {
        continue;
      }
      if (KEEP_EXACT.contains(entry.getKey())
          || KEEP_NIX_MARKER.matcher(entry.getKey()).matches()) {
        out.put(entry.getKey(), entry.getValue());
      }
    }
    return Map.copyOf(out);
  }

  private static boolean denied(String name) {
    return DENY_ANY.matcher(name).find();
  }

  /**
   * Runs {@code argv} with {@code cwd} as its working directory.
   *
   * @param extraEnv complete caller-override values for {@code PATH}
   *     and/or {@code PYTHONPATH} only; any other name is refused
   */
  public static Outcome run(
      List<String> argv, Path cwd, Duration timeout, Map<String, String> extraEnv)
      throws IOException {
    Objects.requireNonNull(argv, "argv");
    Objects.requireNonNull(cwd, "cwd");
    Objects.requireNonNull(timeout, "timeout");
    Objects.requireNonNull(extraEnv, "extraEnv");
    if (argv.isEmpty()) {
      throw new IllegalArgumentException("argv must not be empty");
    }
    checkExtraEnv(extraEnv);
    ProcessBuilder builder = new ProcessBuilder(new ArrayList<>(argv));
    builder.directory(cwd.toFile());
    Map<String, String> env = builder.environment();
    env.clear();
    env.putAll(sanitizedBase());
    env.putAll(extraEnv);
    Process process = builder.start();
    try {
      process.getOutputStream().close();
    } catch (IOException e) {
      process.destroyForcibly();
      throw new IOException("cannot close stage stdin for " + argv.get(0), e);
    }
    CappedReader stdoutReader = new CappedReader(process.getInputStream());
    CappedReader stderrReader = new CappedReader(process.getErrorStream());
    Thread stdoutThread = new Thread(stdoutReader, "driver-stdout");
    Thread stderrThread = new Thread(stderrReader, "driver-stderr");
    stdoutThread.setDaemon(true);
    stderrThread.setDaemon(true);
    stdoutThread.start();
    stderrThread.start();
    boolean finished;
    try {
      finished = process.waitFor(timeout.toMillis(), TimeUnit.MILLISECONDS);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      process.destroyForcibly();
      throw new IOException("interrupted while waiting for " + argv.get(0), e);
    }
    boolean timedOut = false;
    if (!finished) {
      timedOut = true;
      process.destroy();
      reap(process);
    }
    // Reap the direct child so its exit status is collected; only when
    // this returns is the child fully reaped.
    try {
      process.waitFor();
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      process.destroyForcibly();
      throw new IOException("interrupted while reaping " + argv.get(0), e);
    }
    // Non-short-circuit | on purpose: both drains are always joined.
    boolean lingered = !join(stdoutThread) | !join(stderrThread);
    int exit;
    try {
      exit = process.exitValue();
    } catch (IllegalThreadStateException e) {
      exit = -1;
    }
    boolean overCap = stdoutReader.truncated() || stderrReader.truncated();
    return new Outcome(
        exit,
        stdoutReader.text(),
        stderrReader.text(),
        overCap,
        lingered,
        timedOut);
  }

  /** Shared extraEnv gate: PATH/PYTHONPATH complete values only, never credentials. */
  private static void checkExtraEnv(Map<String, String> extraEnv) {
    for (String name : extraEnv.keySet()) {
      if (!EXTRA_NAMES.contains(name)) {
        throw new IllegalArgumentException(
            "refusing to forward non-allowlisted override " + name
                + "; the pipeline passes PATH/PYTHONPATH only");
      }
      if (denied(name)) {
        throw new IllegalArgumentException("refusing to forward credential variable " + name);
      }
    }
  }

  /**
   * Runs {@code toolArgv} under the adopted supervisor helper.
   *
   * <p>The helper owns the group lifetime; Java never signals a group
   * and never invents a PGID. Stdin stays open during the run and EOF
   * cancels; the deadline covers execution plus drain; post-kill drain
   * is bounded at {@value #SUPERVISED_JOIN_MILLIS}ms. Over-cap and
   * linger refuse loudly like the direct route.
   */
  public static Outcome runSupervised(
      Path supervisorBin,
      long cpuSeconds,
      List<String> toolArgv,
      Path cwd,
      Duration timeout,
      Map<String, String> extraEnv)
      throws IOException {
    Objects.requireNonNull(supervisorBin, "supervisorBin");
    Objects.requireNonNull(toolArgv, "toolArgv");
    Objects.requireNonNull(cwd, "cwd");
    Objects.requireNonNull(timeout, "timeout");
    Objects.requireNonNull(extraEnv, "extraEnv");
    List<String> argv = Supervisor.argv(supervisorBin, timeout, cpuSeconds, toolArgv);
    checkExtraEnv(extraEnv);
    ProcessBuilder builder = new ProcessBuilder(new ArrayList<>(argv));
    builder.directory(cwd.toFile());
    Map<String, String> env = builder.environment();
    env.clear();
    env.putAll(sanitizedBase());
    env.putAll(extraEnv);
    Process process = builder.start();
    java.io.OutputStream stdin = process.getOutputStream();
    CappedReader stdoutReader =
        new CappedReader(process.getInputStream(), SUPERVISED_MAX_OUTPUT_BYTES);
    CappedReader stderrReader =
        new CappedReader(process.getErrorStream(), SUPERVISED_MAX_OUTPUT_BYTES);
    Thread stdoutThread = new Thread(stdoutReader, "driver-sup-stdout");
    Thread stderrThread = new Thread(stderrReader, "driver-sup-stderr");
    stdoutThread.setDaemon(true);
    stderrThread.setDaemon(true);
    stdoutThread.start();
    stderrThread.start();
    long deadline = System.nanoTime() + timeout.toNanos();
    // An already-expired deadline is NOT success: it must take the
    // cancel path below, never return while the helper/tool may live.
    boolean finished;
    try {
      long waitNanos = deadline - System.nanoTime();
      finished = waitNanos > 0 && process.waitFor(waitNanos, TimeUnit.NANOSECONDS);
    } catch (InterruptedException e) {
      // Bounded uninterruptible cleanup: the interrupt flag stays clear
      // until the helper has had its EOF-cancel grace, so the grace wait
      // cannot spuriously throw and force-destroy past the helper's own
      // group cleanup. The flag is restored before propagating.
      closeQuietly(stdin);
      boolean reaped = waitUninterruptibly(process, SUPERVISED_JOIN_MILLIS);
      if (!reaped) {
        process.destroyForcibly();
        reaped = waitUninterruptibly(process, SUPERVISED_JOIN_MILLIS);
      }
      joinMillisQuietly(stdoutThread, SUPERVISED_JOIN_MILLIS);
      joinMillisQuietly(stderrThread, SUPERVISED_JOIN_MILLIS);
      Thread.currentThread().interrupt();
      throw new IOException(
          "interrupted while waiting for supervisor; helper "
              + (reaped ? "reaped after EOF-cancel" : "force-destroyed past grace"),
          e);
    }
    boolean timedOut = false;
    if (!finished) {
      timedOut = true;
      closeQuietly(stdin);
      joinMillis(stdoutThread, SUPERVISED_JOIN_MILLIS);
      joinMillis(stderrThread, SUPERVISED_JOIN_MILLIS);
      process.destroyForcibly();
      reap(process);
    } else {
      closeQuietly(stdin);
    }
    long remaining = Math.max(0, deadline - System.nanoTime());
    boolean lingered = !joinNanos(stdoutThread, remaining) | !joinNanos(stderrThread, remaining);
    int exit;
    try {
      exit = process.exitValue();
    } catch (IllegalThreadStateException e) {
      exit = -1;
    }
    boolean overCap = stdoutReader.truncated() || stderrReader.truncated();
    return new Outcome(
        exit,
        stdoutReader.text(),
        stderrReader.text(),
        overCap,
        lingered,
        timedOut);
  }

  private static void closeQuietly(java.io.OutputStream stream) {
    try {
      stream.close();
    } catch (IOException e) {
      // Benign: stdin is best-effort EOF-cancel only; the wait/reap below decides.
    }
  }

  /** Bounded cooperative reap wait; true when the child exited in bound. */
  private static boolean reapMillis(Process process, long millis) {
    try {
      return process.waitFor(Math.max(0, millis), TimeUnit.MILLISECONDS);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      return false;
    }
  }

  /**
   * Uninterruptible bounded reap: loops through interrupts until the
   * child exits or the bound elapses. The caller's interrupt flag is
   * left untouched; the caller restores and propagates it after
   * cleanup. Used only on the interruption path, where a spurious
   * throw would skip the helper's EOF-cancel grace.
   */
  private static boolean waitUninterruptibly(Process process, long millis) {
    long end = System.nanoTime() + Math.max(0, millis) * 1_000_000L;
    boolean interrupted = false;
    try {
      while (true) {
        long left = end - System.nanoTime();
        if (left <= 0) {
          return false;
        }
        try {
          return process.waitFor(left, TimeUnit.NANOSECONDS);
        } catch (InterruptedException e) {
          interrupted = true;
        }
      }
    } finally {
      if (interrupted) {
        Thread.currentThread().interrupt();
      }
    }
  }

  /** Bounded pump join that survives interrupts; the flag is preserved. */
  private static void joinMillisQuietly(Thread thread, long millis) {
    long end = System.nanoTime() + Math.max(0, millis) * 1_000_000L;
    while (thread.isAlive()) {
      long left = end - System.nanoTime();
      if (left <= 0) {
        return;
      }
      try {
        thread.join(left / 1_000_000L, (int) (left % 1_000_000L));
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        return;
      }
      if (Thread.currentThread().isInterrupted()) {
        return;
      }
    }
  }

  /** Destroy, grace, forcibly destroy, grace: the direct child only. */
  private static void reap(Process process) {
    try {
      if (!process.waitFor(DESTROY_GRACE_SECONDS, TimeUnit.SECONDS)) {
        process.destroyForcibly();
        process.waitFor(DESTROY_GRACE_SECONDS, TimeUnit.SECONDS);
      }
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      process.destroyForcibly();
    }
  }

  /** Joins a drain thread on a bound; false when it lingered past it. */
  private static boolean join(Thread thread) {
    return joinMillis(thread, READER_JOIN_MILLIS);
  }

  private static boolean joinMillis(Thread thread, long millis) {
    if (millis <= 0) {
      return !thread.isAlive();
    }
    try {
      thread.join(millis);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      return false;
    }
    return !thread.isAlive();
  }

  private static boolean joinNanos(Thread thread, long nanos) {
    if (nanos <= 0) {
      return !thread.isAlive();
    }
    try {
      thread.join(nanos / 1_000_000L, (int) (nanos % 1_000_000L));
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      return false;
    }
    return !thread.isAlive();
  }

  /** Stream drain capped per instance; overruns flag, never truncate silently. */
  private static final class CappedReader implements Runnable {
    private final InputStream stream;
    private final int cap;
    private final ByteArrayOutputStream buffer = new ByteArrayOutputStream();
    private boolean truncated;

    CappedReader(InputStream stream) {
      this(stream, MAX_OUTPUT_BYTES);
    }

    CappedReader(InputStream stream, int cap) {
      this.stream = stream;
      this.cap = cap;
    }

    @Override
    public void run() {
      byte[] chunk = new byte[8192];
      try (InputStream in = stream) {
        int read;
        while ((read = in.read(chunk)) != -1) {
          int room = cap - buffer.size();
          if (room <= 0) {
            truncated = true;
            continue;
          }
          buffer.write(chunk, 0, Math.min(room, read));
          if (read > room) {
            truncated = true;
          }
        }
      } catch (IOException e) {
        truncated = true;
      }
    }

    String text() {
      return buffer.toString(java.nio.charset.StandardCharsets.UTF_8);
    }

    boolean truncated() {
      return truncated;
    }
  }
}
