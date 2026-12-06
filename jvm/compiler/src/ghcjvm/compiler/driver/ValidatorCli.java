// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.validator.Finding;
import ghcjvm.validator.Validation;
import ghcjvm.validator.Validator;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Small compiler-owned JSTG validation CLI over the independent in-process
 * {@code ghcjvm.validator} engine.
 *
 * <p>Usage: {@code ValidatorCli --deadline-ms <millis> <absolute-doc>...}
 *
 * <p>Each document is read fully (refused past {@link #MAX_DOC_BYTES} bytes),
 * then validated on the main thread via
 * {@code ghcjvm.validator.Validator.validate(byte[])}. No Python interpreter
 * is spawned or required, and no old receipts are read: only the bytes hashed
 * now are validated now.
 *
 * <p>Deadline mechanism (document granularity): the overall budget starts when
 * argument parsing completes. Before starting each document — and again after
 * a document validates clean — elapsed time is compared to the budget; past
 * budget the document and every remaining one are refused with an attributed
 * {@code TIMEOUT} finding whose message names the validator-timeout. A
 * document already refused on its merits keeps its own attribution. No worker
 * thread is killed, interrupted, or pretended dead: validation is a single
 * in-process call on the main thread, and a timeout never claims an in-flight
 * validation ended.
 *
 * <p>Hard-timeout seam: the hard timeout is supplied by the supervisor around
 * this CLI as a process (process kill). The CLI additionally arms a watchdog
 * that self-expires the whole owned JVM via {@link System#exit} with the
 * refusal code {@link #EXIT_REFUSED} {@link #WATCHDOG_GRACE_MS} after its own
 * deadline passes, so a stuck validation cannot linger past supervision. The
 * watchdog performs no {@code Thread.stop}, JNI, {@code Unsafe}, or
 * {@code Future.cancel} pretense.
 *
 * <p>Output: one tab-separated line per document on stdout, {@code VALID} or
 * {@code REFUSED} with rule/path attribution. Exit {@code 0} when every
 * document is valid, {@link #EXIT_REFUSED} on any refusal, {@link #EXIT_USAGE}
 * on bad usage.
 */
public final class ValidatorCli {
  private ValidatorCli() {}

  /** Refusal exit code; also used by the watchdog self-expiry. */
  static final int EXIT_REFUSED = 1;

  /** Usage-error exit code. */
  static final int EXIT_USAGE = 2;

  /** Per-document read bound; larger documents are refused, never streamed. */
  static final long MAX_DOC_BYTES = 64L * 1024L * 1024L;

  /** Watchdog grace past the CLI deadline before the JVM self-expires. */
  static final long WATCHDOG_GRACE_MS = 10_000L;

  /** CLI version line; the contract hash binds the validated schema. */
  static final String VERSION = "ghcjvm-validator-cli 1.0.0";

  public static void main(String[] args) {
    Parsed parsed;
    try {
      parsed = parse(args);
    } catch (IllegalArgumentException e) {
      System.err.println("usage: ValidatorCli --deadline-ms <millis> <absolute-doc>...; "
          + "contract schema=" + Validator.SCHEMA_ID + "@" + Validator.SCHEMA_SHA256 + "; "
          + e.getMessage());
      System.exit(EXIT_USAGE);
      return;
    }
    if (parsed.help) {
      System.out.println(helpText());
      System.out.flush();
      System.exit(0);
      return;
    }
    if (parsed.version) {
      System.out.println(versionLine());
      System.out.flush();
      System.exit(0);
      return;
    }
    long startNanos = System.nanoTime();
    AtomicReference<String> current = new AtomicReference<>("<starting>");
    Thread watchdog = armWatchdog(parsed.deadlineMs, current);
    watchdog.setDaemon(true);
    watchdog.start();
    boolean anyRefused = false;
    boolean timedOut = false;
    for (String docArg : parsed.docs) {
      current.set(docArg);
      Path doc = Path.of(docArg);
      if (!doc.isAbsolute()) {
        anyRefused = true;
        emitRefused(docArg, "CLI-ARGS", "#",
            "non-absolute doc path refused; absolute paths only: " + docArg);
        continue;
      }
      if (timedOut || elapsedMs(startNanos) >= parsed.deadlineMs) {
        timedOut = true;
        anyRefused = true;
        emitRefused(docArg, "TIMEOUT", "#",
            "validator-timeout: overall deadline of " + parsed.deadlineMs
                + "ms exceeded before validating " + docArg);
        continue;
      }
      // Bounded read: at most MAX_DOC_BYTES+1 bytes ever enter memory,
      // so growing files, pipes, and special inputs cannot blow past
      // the bound between a size probe and the read (no Files.size +
      // Files.readAllBytes TOCTOU). Overflow refuses before validation.
      byte[] bytes;
      try (java.io.InputStream in = Files.newInputStream(doc)) {
        bytes = in.readNBytes((int) (MAX_DOC_BYTES + 1));
      } catch (IOException e) {
        anyRefused = true;
        emitRefused(docArg, "CLI-IO", "#", "cannot read " + docArg + ": " + message(e));
        continue;
      }
      if (bytes.length > MAX_DOC_BYTES) {
        anyRefused = true;
        emitRefused(docArg, "LIMIT", "#",
            "document exceeds the " + MAX_DOC_BYTES
                + "-byte read bound; refusing");
        continue;
      }
      Validation result;
      try {
        result = Validator.validate(bytes);
      } catch (RuntimeException | Error e) {
        anyRefused = true;
        emitRefused(docArg, "ENGINE", "#",
            "validator engine failed on " + docArg + ": " + message(e));
        continue;
      }
      if (!result.isValid()) {
        anyRefused = true;
        if (result.findings().isEmpty()) {
          emitRefused(docArg, "ENGINE", "#",
              "validator reported invalid with no findings for " + docArg);
        } else {
          Finding first = result.findings().get(0);
          emitRefused(docArg, first.rule(), first.path(), first.message());
        }
        continue;
      }
      if (elapsedMs(startNanos) >= parsed.deadlineMs) {
        timedOut = true;
        anyRefused = true;
        emitRefused(docArg, "TIMEOUT", "#",
            "validator-timeout: overall deadline of " + parsed.deadlineMs
                + "ms passed while validating " + docArg + "; refusing past budget");
        continue;
      }
      System.out.println("VALID\t" + escape(docArg));
    }
    System.out.flush();
    System.exit(anyRefused ? EXIT_REFUSED : 0);
  }

  /** Arms the self-expiry watchdog; documented hard-timeout backstop. */
  private static Thread armWatchdog(long deadlineMs, AtomicReference<String> current) {
    long delay = deadlineMs >= Long.MAX_VALUE - WATCHDOG_GRACE_MS
        ? Long.MAX_VALUE
        : deadlineMs + WATCHDOG_GRACE_MS;
    Thread watchdog = new Thread(() -> {
      try {
        Thread.sleep(delay);
      } catch (InterruptedException e) {
        return;
      }
      try {
        System.out.println("REFUSED\t" + escape(current.get()) + "\tTIMEOUT\t#\t"
            + escape("validator-timeout: watchdog self-expiring the owned JVM past its deadline"));
        System.out.flush();
      } catch (Throwable ignored) {
        // Best effort only; the exit below is the guarantee.
      }
      System.exit(EXIT_REFUSED);
    }, "ghcjvm-validator-cli-watchdog");
    return watchdog;
  }

  private static long elapsedMs(long startNanos) {
    return (System.nanoTime() - startNanos) / 1_000_000L;
  }

  private static void emitRefused(String doc, String rule, String path, String msg) {
    System.out.println("REFUSED\t" + escape(doc) + "\t" + escape(rule)
        + "\t" + escape(path) + "\t" + escape(msg));
  }

  /**
   * B-B3 single-pass escaper: one scan maps each character directly
   * instead of four full {@code replace} passes (each copying the
   * whole line). The output is byte-identical: backslashes double,
   * and tab/newline/carriage-return take their short escapes, exactly
   * as the chained replaces spelled them.
   */
  private static String escape(String s) {
    StringBuilder out = new StringBuilder(s.length());
    for (int i = 0; i < s.length(); i++) {
      char c = s.charAt(i);
      switch (c) {
        case '\\' -> out.append("\\\\");
        case '\t' -> out.append("\\t");
        case '\n' -> out.append("\\n");
        case '\r' -> out.append("\\r");
        default -> out.append(c);
      }
    }
    return out.toString();
  }

  private static String message(Throwable t) {
    String m = t.getMessage();
    return m == null ? t.toString() : m;
  }

  private static String versionLine() {
    return VERSION + " contract schema=" + Validator.SCHEMA_ID + "@" + Validator.SCHEMA_SHA256
        + " engine=" + Validator.ENGINE_ID + "/" + Validator.ENGINE_VERSION;
  }

  private static String helpText() {
    return "usage: ValidatorCli --deadline-ms <millis> <absolute-doc>...\n"
        + "Validates each JSTG v2 document in-process (no Python, no receipts).\n"
        + "Prints one VALID|REFUSED line per document with rule/path attribution.\n"
        + "Deadline is honored at document granularity on the main thread; past\n"
        + "budget documents are refused with a TIMEOUT validator-timeout finding.\n"
        + "The hard timeout is the supervisor's process kill around this CLI;\n"
        + "the CLI also self-expires the owned JVM via System.exit(1) "
        + WATCHDOG_GRACE_MS + "ms after its own deadline.\n"
        + "contract schema=" + Validator.SCHEMA_ID + "@" + Validator.SCHEMA_SHA256 + "\n"
        + "engine " + Validator.ENGINE_ID + "/" + Validator.ENGINE_VERSION;
  }

  private static final class Parsed {
    long deadlineMs = -1;
    List<String> docs = new ArrayList<>();
    boolean help;
    boolean version;
  }

  static Parsed parse(String[] args) {
    Parsed parsed = new Parsed();
    // B-B3: the positional list never holds more than every argument.
    List<String> positional = new ArrayList<>(args.length);
    for (int i = 0; i < args.length; i++) {
      String arg = args[i];
      if (arg.equals("--help") || arg.equals("-h")) {
        parsed.help = true;
      } else if (arg.equals("--version")) {
        parsed.version = true;
      } else if (arg.equals("--deadline-ms")) {
        if (i + 1 >= args.length) {
          throw new IllegalArgumentException("--deadline-ms requires a millisecond value");
        }
        parsed.deadlineMs = parseMillis(args[++i]);
      } else if (arg.startsWith("--deadline-ms=")) {
        parsed.deadlineMs = parseMillis(arg.substring("--deadline-ms=".length()));
      } else if (arg.startsWith("-")) {
        throw new IllegalArgumentException("unknown option: " + arg);
      } else {
        positional.add(arg);
      }
    }
    if (parsed.help || parsed.version) {
      return parsed;
    }
    if (parsed.deadlineMs < 0) {
      throw new IllegalArgumentException("missing required --deadline-ms <millis>");
    }
    if (positional.isEmpty()) {
      throw new IllegalArgumentException("no documents given");
    }
    parsed.docs = List.copyOf(positional);
    return parsed;
  }

  private static long parseMillis(String raw) {
    long value;
    try {
      value = Long.parseLong(raw);
    } catch (NumberFormatException e) {
      throw new IllegalArgumentException("bad --deadline-ms value: " + raw);
    }
    if (value < 1) {
      throw new IllegalArgumentException("--deadline-ms must be at least 1");
    }
    return value;
  }
}
