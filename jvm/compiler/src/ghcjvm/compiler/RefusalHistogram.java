// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.nio.file.StandardOpenOption;

/**
 * WO-NOFIB-JVMDIRECT-UNLOCK Phase 1: opt-in refusal-histogram sink for the
 * {@code $pure} / {@code $pureRec} / {@code $unboxed} / {@code $jvmDirect}
 * admission analyses.
 *
 * <p>When {@code -Dghcjvm.codegen.refusalHistogram=&lt;path&gt;} names a file,
 * the two lowering analyses append one tab-separated line per analyzed
 * top-level closure: {@code family, module, key, outcome}, where {@code
 * outcome} is {@code ADMITTED:&lt;worker&gt;} or {@code
 * REFUSED:&lt;layer&gt;[:&lt;detail&gt;]}. Layers name the first failing
 * admission gate in general STG/JSTG terms (purity, signature lanes,
 * call-target resolution, SCC shape, commit exits); they never name
 * benchmarks, symbols, or magic constants.
 *
 * <p>Unset property: zero behavior change (no file, no extra work beyond a
 * single null check per analysis). The dump runs compiler-side only and never
 * perturbs verdicts, emission, or generated-program bytes.
 */
final class RefusalHistogram {
  /** System property naming the histogram output file (unset disables). */
  static final String PROPERTY = "ghcjvm.codegen.refusalHistogram";

  private static volatile Path cachedPath;
  private static volatile String cachedRaw;
  private static volatile boolean resolved;
  private static volatile boolean warned;

  // B3: one shared open-option array for every histogram append.
  private static final java.nio.file.OpenOption[] WRITE_OPTIONS = {
      StandardOpenOption.CREATE, StandardOpenOption.APPEND};

  /*
   * Note [B3 Compiler Support Perf]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Hot-path allocation discipline for the compiler support lane
   * (FrameBridge / PlanBridge / PlanCollectionBridge / Primops /
   * LocalFunctions / Wave9Region / Main driver helpers /
   * SourceDriver / SelfHostedBootstrapDriver / RefusalHistogram):
   * the cell scrub below is a single pass that returns the input
   * untouched when no tab/newline/CR occurs (the common case), so
   * clean histogram fields allocate nothing. Recorded lines and
   * verdicts are unchanged.
   */

  private RefusalHistogram() {}

  /** Whether histogram recording is enabled (property names a path). */
  static boolean enabled() {
    return path() != null;
  }

  private static Path path() {
    String raw = System.getProperty(PROPERTY);
    if (resolved && java.util.Objects.equals(raw, cachedRaw)) {
      return cachedPath;
    }
    synchronized (RefusalHistogram.class) {
      raw = System.getProperty(PROPERTY);
      if (resolved && java.util.Objects.equals(raw, cachedRaw)) {
        return cachedPath;
      }
      cachedRaw = raw;
      cachedPath = null;
      if (raw != null && !raw.isBlank()) {
        try {
          Path p = Paths.get(raw);
          Path parent = p.toAbsolutePath().getParent();
          if (parent != null) {
            Files.createDirectories(parent);
          }
          cachedPath = p;
        } catch (Exception e) {
          warnOnce("refusal histogram disabled: " + e);
        }
      }
      resolved = true;
      return cachedPath;
    }
  }

  private static void warnOnce(String msg) {
    if (!warned) {
      warned = true;
      System.err.println("RefusalHistogram: " + msg);
    }
  }

  private static String cell(String s) {
    if (s == null) {
      return "-";
    }
    // B3 Compiler Support Perf: single pass; clean fields (the common
    // case) return the input with no copy instead of three replaces.
    int dirty = -1;
    for (int i = 0, n = s.length(); i < n; i++) {
      char c = s.charAt(i);
      if (c == '\t' || c == '\n' || c == '\r') {
        dirty = i;
        break;
      }
    }
    if (dirty < 0) {
      return s;
    }
    StringBuilder sb = new StringBuilder(s.length());
    sb.append(s, 0, dirty).append(' ');
    for (int i = dirty + 1, n = s.length(); i < n; i++) {
      char c = s.charAt(i);
      sb.append(c == '\t' || c == '\n' || c == '\r' ? ' ' : c);
    }
    return sb.toString();
  }

  /**
   * Append one histogram record. Safe under concurrent module compiles
   * (single synchronized writer); I/O failure disables with one stderr
   * warning and never throws into the analysis.
   */
  static void record(String family, String module, String key, String outcome) {
    Path p = path();
    if (p == null) {
      return;
    }
    String line =
        cell(family) + "\t" + cell(module) + "\t" + cell(key) + "\t" + cell(outcome) + "\n";
    synchronized (RefusalHistogram.class) {
      try {
        // B3: shared varargs array; the per-record write allocated one per line.
        Files.write(p, line.getBytes(StandardCharsets.UTF_8), WRITE_OPTIONS);
      } catch (IOException e) {
        cachedPath = null;
        warnOnce("refusal histogram disabled: " + e);
      }
    }
  }
}
