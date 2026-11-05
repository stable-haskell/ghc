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
      writeSidecar(Path.of(dest).toAbsolutePath(), entryNanos, uptimeMillis,
          before, after, gcBefore, gcAfter, exitNanos, status,
          imageId(entryNanos), System.getProperty("ghcjvm.reexec.xrs"));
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

  private static void writeSidecar(Path dest, long entryNanos, Long uptimeMillis,
      AllocSnapshot before, AllocSnapshot after, List<GcSnapshot> gcBefore,
      List<GcSnapshot> gcAfter, long exitNanos, int status,
      String imageId, String reexecXrs) {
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
    sb.append("\"gc\":[");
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
    sb.append("],");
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
