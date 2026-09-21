// SPDX-License-Identifier: Apache-2.0
/**
 * Measurement probe for W0.10: cold-start identity and metaspace MXBeans.
 *
 * Not part of the RTS. Compiled and run only by the bench harness into a
 * temporary class directory outside the worktree.
 *
 * Usage:
 *   java -cp CLASSDIR BenchProbe startup
 *   java -cp CLASSDIR BenchProbe metaspace
 *
 * stdout is deterministic JSON for the requested mode (no timers).
 */
import java.lang.management.ManagementFactory;
import java.lang.management.MemoryPoolMXBean;
import java.lang.management.MemoryType;
import java.lang.management.MemoryUsage;
import java.util.ArrayList;
import java.util.List;

public final class BenchProbe {
  private BenchProbe() {}

  public static void main(String[] args) {
    if (args.length != 1) {
      System.err.println("usage: BenchProbe startup|metaspace");
      System.exit(2);
    }
    switch (args[0]) {
      case "startup" -> {
        // Fixed functional output so flag-off / identity smokes compare bytes.
        System.out.println("{\"probe\":\"startup\",\"ok\":true}");
      }
      case "metaspace" -> System.out.println(metaspaceJson());
      default -> {
        System.err.println("unknown mode: " + args[0]);
        System.exit(2);
      }
    }
  }

  private static String metaspaceJson() {
    List<String> pools = new ArrayList<>();
    long used = 0L;
    long committed = 0L;
    long max = 0L;
    boolean sawMax = false;
    for (MemoryPoolMXBean pool : ManagementFactory.getMemoryPoolMXBeans()) {
      if (pool.getType() != MemoryType.NON_HEAP) {
        continue;
      }
      String name = pool.getName();
      // Report every non-heap pool; callers filter "Metaspace" / "Compressed Class Space".
      MemoryUsage u = pool.getUsage();
      long uUsed = u.getUsed();
      long uCommitted = u.getCommitted();
      long uMax = u.getMax();
      used += uUsed;
      committed += uCommitted;
      if (uMax >= 0) {
        max += uMax;
        sawMax = true;
      }
      pools.add(
          "{\"name\":"
              + jsonString(name)
              + ",\"used_bytes\":"
              + uUsed
              + ",\"committed_bytes\":"
              + uCommitted
              + ",\"max_bytes\":"
              + uMax
              + "}");
    }
    StringBuilder sb = new StringBuilder();
    sb.append("{\"probe\":\"metaspace\"");
    sb.append(",\"non_heap_used_bytes\":").append(used);
    sb.append(",\"non_heap_committed_bytes\":").append(committed);
    sb.append(",\"non_heap_max_bytes\":").append(sawMax ? max : -1);
    sb.append(",\"pools\":[");
    for (int i = 0; i < pools.size(); i++) {
      if (i > 0) {
        sb.append(',');
      }
      sb.append(pools.get(i));
    }
    sb.append("]}");
    return sb.toString();
  }

  private static String jsonString(String s) {
    StringBuilder b = new StringBuilder("\"");
    for (int i = 0; i < s.length(); i++) {
      char c = s.charAt(i);
      switch (c) {
        case '\\' -> b.append("\\\\");
        case '"' -> b.append("\\\"");
        case '\n' -> b.append("\\n");
        case '\r' -> b.append("\\r");
        case '\t' -> b.append("\\t");
        default -> {
          if (c < 0x20) {
            b.append(String.format("\\u%04x", (int) c));
          } else {
            b.append(c);
          }
        }
      }
    }
    b.append('"');
    return b.toString();
  }
}
