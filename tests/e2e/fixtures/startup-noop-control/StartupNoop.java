// SPDX-License-Identifier: Apache-2.0
import java.lang.management.ManagementFactory;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;

/** Minimal Java main used to measure the JDK bootstrap boundary. */
public final class StartupNoop {
  private StartupNoop() {}

  public static void main(String[] args) throws Exception {
    long uptimeAtMainEntryMillis = ManagementFactory.getRuntimeMXBean().getUptime();
    long mainStartNanos = System.nanoTime();
    long mainElapsedNanos = System.nanoTime() - mainStartNanos;

    String traceValue = System.getProperty("ghcjvm.startup.noop.trace");
    if (traceValue == null || traceValue.isBlank()) {
      throw new IllegalStateException("missing owned startup control trace path");
    }
    String trace = "{\"schema\":1,\"jvm_uptime_at_main_entry_ms\":"
        + uptimeAtMainEntryMillis + ",\"main_elapsed_ns\":" + mainElapsedNanos + "}\n";
    Files.writeString(Path.of(traceValue), trace, StandardCharsets.UTF_8,
        StandardOpenOption.CREATE_NEW, StandardOpenOption.WRITE);
  }
}
