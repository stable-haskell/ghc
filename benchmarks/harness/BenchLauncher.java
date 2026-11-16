// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.lang.management.GarbageCollectorMXBean;
import java.lang.management.ManagementFactory;
import java.lang.management.MemoryMXBean;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.util.ArrayList;
import java.util.List;

/**
 * Diagnostic phase-split launcher for the native-vs-JVM benchmark suite.
 *
 * <p>Captures the earliest practical Java-entry monotonic timestamp and the
 * {@code RuntimeMXBean} uptime, takes optional allocation/GC counter deltas
 * via the supported {@code com.sun.management} extensions, then delegates to
 * the production packaged-launch path ({@link JarMain#main}), and finally
 * writes phase-split and allocation diagnostics to a sidecar JSONL file.
 *
 * <p>Application stdout is never polluted: diagnostics go only to the
 * sidecar file named by {@code -Dghcjvm.bench.metrics=ABS_PATH}. Unsupported
 * MXBean values are recorded as {@code null}, never zero.
 *
 * <p>Ordinary {@code cold-e2e} measurements keep using {@code java -jar} and
 * the existing production hooks (including normal re-exec behavior). This
 * launcher is a separately labelled diagnostic launch.
 */
public final class BenchLauncher {
  private BenchLauncher() {}

  /** Sidecar metrics destination: {@code -Dghcjvm.bench.metrics=ABS_PATH}. */
  static final String METRICS_PROPERTY = "ghcjvm.bench.metrics";

  public static void main(String[] argv) throws Exception {
    // Earliest practical Java-entry observation, before management helpers.
    long entryNanos = System.nanoTime();
    Long uptimeMillis = readUptimeMillis();
    AllocSnapshot before = readAlloc();
    List<GcSnapshot> gcBefore = readGc();

    int status = JarMain.run(java.util.Arrays.asList(argv).toArray(new String[0]));

    AllocSnapshot after = readAlloc();
    List<GcSnapshot> gcAfter = readGc();
    long exitNanos = System.nanoTime();

    String dest = System.getProperty(METRICS_PROPERTY);
    if (dest != null && !dest.isBlank()) {
      // Collected at process exit, after JarMain.run completes: zero
      // runtime overhead during the benchmark. Reflection only, so this
      // launcher keeps no compile-time dependency on RTS internals.
      writeSidecar(Path.of(dest).toAbsolutePath(), entryNanos, uptimeMillis,
          before, after, gcBefore, gcAfter, exitNanos, status,
          imageId(entryNanos), System.getProperty("ghcjvm.reexec.xrs"),
          readSwitchPointsJson(), readSpeculationCounts());
    }
    Main.flushLibcStdioForProcessExit();
    System.out.flush();
    System.err.flush();
    StartupTimings.finish(status);
    System.exit(status);
  }

  private static Long readUptimeMillis() {
    try {
      return ManagementFactory.getRuntimeMXBean().getUptime();
    } catch (RuntimeException unavailable) {
      return null;
    }
  }

  /** Carrier allocation snapshot; {@code null} bytes when unsupported. */
  private static final class AllocSnapshot {
    final Long currentBytes;
    final Long totalBytes;

    AllocSnapshot(Long currentBytes, Long totalBytes) {
      this.currentBytes = currentBytes;
      this.totalBytes = totalBytes;
    }
  }

  private static AllocSnapshot readAlloc() {
    try {
      com.sun.management.ThreadMXBean ext =
          (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();
      if (!ext.isThreadAllocatedMemorySupported()) return new AllocSnapshot(null, null);
      Long cur = ext.getCurrentThreadAllocatedBytes();
      // No single "all threads" getter exists: sum per-thread counters,
      // treating any unsupported thread as unsupported overall (null).
      Long tot = null;
      try {
        long[] ids = ManagementFactory.getThreadMXBean().getAllThreadIds();
        long sum = 0L;
        boolean ok = true;
        for (long id : ids) {
          long v = ext.getThreadAllocatedBytes(id);
          if (v < 0) {
            ok = false;
            break;
          }
          sum += v;
        }
        if (ok) tot = sum;
      } catch (RuntimeException unavailable) {
        tot = null;
      }
      return new AllocSnapshot(cur, tot);
    } catch (RuntimeException | NoClassDefFoundError unavailable) {
      return new AllocSnapshot(null, null);
    }
  }

  private static final class GcSnapshot {
    final String name;
    final long count;
    final long timeMs;

    GcSnapshot(String name, long count, long timeMs) {
      this.name = name;
      this.count = count;
      this.timeMs = timeMs;
    }
  }

  private static List<GcSnapshot> readGc() {
    List<GcSnapshot> out = new ArrayList<>();
    try {
      for (GarbageCollectorMXBean bean : ManagementFactory.getGarbageCollectorMXBeans()) {
        long count = bean.getCollectionCount();
        long time = bean.getCollectionTime();
        // Approximate cumulative counters; -1 means undefined on this VM.
        if (count < 0 && time < 0) continue;
        out.add(new GcSnapshot(bean.getName(), count, time));
      }
    } catch (RuntimeException unavailable) {
      // Fall through with a partial list; missing counters stay missing.
    }
    return out;
  }

  /**
   * Best-effort {@code RtsSwitchPoints} state as a JSON object literal,
   * or {@code null} when the class or its predicates are unavailable.
   *
   * <p>Reflection only ({@code Class.forName}) so this launcher keeps
   * zero compile-time references to RTS internals; invoked once at
   * process exit, never on the benchmark hot path.
   */
  private static String readSwitchPointsJson() {
    try {
      Class<?> cls = Class.forName("ghcjvm.rts.RtsSwitchPoints");
      String[] methods = {
        "isSingleCapability", "isNoPinOrShrink", "isNoCompactRegions",
        "isNoPrompts", "isNoAsyncThrow", "isSingleFiberUnbounded",
      };
      String[] keys = {
        "single_capability", "no_pin_or_shrink", "no_compact_regions",
        "no_prompts", "no_async_throw", "single_fiber_unbounded",
      };
      StringBuilder sb = new StringBuilder(128);
      sb.append('{');
      for (int i = 0; i < methods.length; i++) {
        Object value = cls.getMethod(methods[i]).invoke(null);
        if (i > 0) sb.append(',');
        sb.append('"').append(keys[i]).append("\":")
            .append(Boolean.TRUE.equals(value) ? "true" : "false");
      }
      sb.append('}');
      return sb.toString();
    } catch (Throwable _) {
      return null;
    }
  }

  /**
   * Best-effort {@code [attempts, successes, aborts]} speculation totals,
   * or {@code null} when {@code SpeculationProfiler} is unavailable.
   *
   * <p>Sums {@code attempts=X successes=Y aborts=Z} across every
   * {@code SpeculationProfiler.snapshot()} entry, plus an optional
   * {@code JvmDirectSupport.enters()/commits()/aborts()} probe when that
   * class ever exposes those static methods. Reflection only; invoked
   * once at process exit.
   */
  private static long[] readSpeculationCounts() {
    long attempts = 0L;
    long successes = 0L;
    long aborts = 0L;
    try {
      Class<?> cls = Class.forName("ghcjvm.rts.SpeculationProfiler");
      @SuppressWarnings("unchecked")
      java.util.Map<String, String> snapshot =
          (java.util.Map<String, String>) cls.getMethod("snapshot").invoke(null);
      if (snapshot == null) return null;
      for (String record : snapshot.values()) {
        if (record == null) continue;
        for (String part : record.split("\\s+")) {
          int eq = part.indexOf('=');
          if (eq < 0) continue;
          String key = part.substring(0, eq);
          long value;
          try {
            value = Long.parseLong(part.substring(eq + 1));
          } catch (NumberFormatException bad) {
            continue;
          }
          if (value < 0) continue;
          if (key.equals("attempts")) attempts += value;
          else if (key.equals("successes")) successes += value;
          else if (key.equals("aborts")) aborts += value;
        }
      }
    } catch (Throwable _) {
      return null;
    }
    // Optional future probe: JvmDirectSupport.enters()/commits()/aborts().
    try {
      Class<?> direct = Class.forName("ghcjvm.rts.JvmDirectSupport");
      attempts += ((Number) direct.getMethod("enters").invoke(null)).longValue();
      successes += ((Number) direct.getMethod("commits").invoke(null)).longValue();
      aborts += ((Number) direct.getMethod("aborts").invoke(null)).longValue();
    } catch (Throwable _) {
      // Absent on this RTS build: SpeculationProfiler totals stand alone.
    }
    return new long[] {attempts, successes, aborts};
  }

  private static void writeSidecar(Path dest, long entryNanos, Long uptimeMillis,
      AllocSnapshot before, AllocSnapshot after, List<GcSnapshot> gcBefore,
      List<GcSnapshot> gcAfter, long exitNanos, int status,
      String imageId, String reexecXrs,
      String switchPointsJson, long[] speculation) {
    StringBuilder sb = new StringBuilder(1024);
    sb.append('{');
    jsonField(sb, "clock_domain", "\"java-nanotime\"", true);
    jsonField(sb, "image_id", quote(imageId), false);
    jsonField(sb, "reexec_xrs",
        reexecXrs == null ? "null" : quote(reexecXrs), false);
    jsonField(sb, "entry_nanos", Long.toString(entryNanos), false);
    jsonField(sb, "entry_uptime_ms",
        uptimeMillis == null ? "null" : uptimeMillis.toString(), false);
    jsonField(sb, "exit_nanos", Long.toString(exitNanos), false);
    jsonField(sb, "carrier_alloc_before_bytes",
        before.currentBytes == null ? "null" : before.currentBytes.toString(), false);
    jsonField(sb, "carrier_alloc_after_bytes",
        after.currentBytes == null ? "null" : after.currentBytes.toString(), false);
    jsonField(sb, "carrier_alloc_delta_bytes",
        (before.currentBytes == null || after.currentBytes == null)
            ? "null" : Long.toString(after.currentBytes - before.currentBytes), false);
    jsonField(sb, "total_alloc_after_bytes",
        after.totalBytes == null ? "null" : after.totalBytes.toString(), false);
    jsonField(sb, "total_alloc_delta_bytes",
        (before.totalBytes == null || after.totalBytes == null)
            ? "null" : Long.toString(after.totalBytes - before.totalBytes), false);
    sb.append(",\"gc\":[");
    for (int i = 0; i < gcAfter.size(); i++) {
      GcSnapshot a = gcAfter.get(i);
      GcSnapshot b = findGc(gcBefore, a.name);
      // Unsupported MXBean counters are null, never zero and never -1.
      String dCount = (b == null || a.count < 0 || b.count < 0)
          ? "null" : Long.toString(a.count - b.count);
      String dTime = (b == null || a.timeMs < 0 || b.timeMs < 0)
          ? "null" : Long.toString(a.timeMs - b.timeMs);
      if (i > 0) sb.append(',');
      sb.append("{\"name\":").append(quote(a.name))
        .append(",\"delta_count\":").append(dCount)
        .append(",\"delta_time_ms\":").append(dTime).append('}');
    }
    sb.append("]");
    jsonField(sb, "switch_points",
        switchPointsJson == null ? "null" : switchPointsJson, false);
    jsonField(sb, "spec_attempts",
        speculation == null ? "null" : Long.toString(speculation[0]), false);
    jsonField(sb, "spec_successes",
        speculation == null ? "null" : Long.toString(speculation[1]), false);
    jsonField(sb, "spec_aborts",
        speculation == null ? "null" : Long.toString(speculation[2]), false);
    jsonField(sb, "exit_status", Integer.toString(status), false);
    sb.append("}\n");
    try {
      Path parent = dest.getParent();
      if (parent != null) Files.createDirectories(parent);
      Files.writeString(dest, sb.toString(), StandardCharsets.UTF_8,
          StandardOpenOption.CREATE, StandardOpenOption.APPEND);
    } catch (IOException e) {
      System.err.println("ghc-jvm: bench sidecar write failed: " + e);
    }
  }

  /** Launcher-observed image identity (pid + entry stamp, for trace joins). */
  private static String imageId(long entryNanos) {
    long pid;
    try {
      pid = ProcessHandle.current().pid();
    } catch (RuntimeException unavailable) {
      pid = 0L;
    }
    return "bench-launcher-" + pid + "-" + entryNanos;
  }

  private static GcSnapshot findGc(List<GcSnapshot> list, String name) {
    for (GcSnapshot s : list) {
      if (s.name.equals(name)) return s;
    }
    return null;
  }

  private static void jsonField(StringBuilder sb, String key, String value, boolean first) {
    if (!first) {
      // Separator handled by caller convention: fields comma-joined.
    }
    sb.append(first ? "" : ",").append(quote(key)).append(':').append(value);
  }

  private static String quote(String s) {
    return '"' + s.replace("\\", "\\\\").replace("\"", "\\\"") + '"';
  }
}
