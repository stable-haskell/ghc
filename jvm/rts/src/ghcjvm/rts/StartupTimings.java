// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.lang.management.ManagementFactory;
import java.nio.ByteBuffer;
import java.nio.channels.FileChannel;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.EnumMap;
import java.util.List;
import java.util.UUID;

/** Optional bounded per-image timing for packaged executable startup. */
public final class StartupTimings {
  /** Explicit opt-in; Reexec forwards only this property. */
  public static final String TRACE_PROPERTY = "ghcjvm.startup.trace";

  private enum Phase {
    JAR_READ("jar_read"),
    METADATA_PARSE("metadata_parse"),
    REACHABILITY_LINKING("reachability_linking"),
    GENERATED_CLASS_LOAD_INIT("generated_class_load_init"),
    RTS_INIT("rts_init"),
    NATIVE_BIND("native_bind"),
    NATIVE_SELECT("native_select"),
    HASKELL_RUN_MAIN_IO("haskell_run_main_io"),
    SHUTDOWN("shutdown");

    private final String label;

    Phase(String label) {
      this.label = label;
    }

    /**
     * B3 label cache: {@code values()} allocates a fresh array per call,
     * so the per-begin parse consults this pre-built map instead.
     * Unknown labels still map to null; semantics unchanged.
     */
    private static final java.util.Map<String, Phase> BY_LABEL = buildLabels();

    private static java.util.Map<String, Phase> buildLabels() {
      java.util.Map<String, Phase> m = new java.util.HashMap<>();
      for (Phase phase : values()) {
        m.put(phase.label, phase);
      }
      return java.util.Map.copyOf(m);
    }

    private static Phase parse(String value) {
      if (value == null) {
        return null;
      }
      return BY_LABEL.get(value);
    }
  }

  private static final StartupTimings INSTANCE = configured();
  private final Path destination;
  private final String imageId;
  private final Deque<Scope> active = new ArrayDeque<>();
  private final EnumMap<Phase, Totals> totals = new EnumMap<>(Phase.class);
  private long imageStartNanos;
  private Long jvmUptimeAtImageStartMillis;
  private boolean checkpointed;
  private boolean finished;

  private StartupTimings(Path destination) {
    this.destination = destination;
    this.imageId = destination == null ? "" : UUID.randomUUID().toString();
    this.imageStartNanos = destination == null ? 0L : System.nanoTime();
  }

  private static StartupTimings configured() {
    String value = System.getProperty(TRACE_PROPERTY);
    if (value == null || value.isBlank()) return new StartupTimings(null);
    try {
      return new StartupTimings(Path.of(value).toAbsolutePath());
    } catch (RuntimeException e) {
      return new StartupTimings(null);
    }
  }

  /** Start one of the fixed phase aggregates; unknown labels are ignored. */
  public static Scope begin(String phaseName) {
    Phase phase = phaseName == null ? null : Phase.parse(phaseName);
    if (INSTANCE.destination == null || phase == null) return Scope.NOOP;
    return INSTANCE.open(phase);
  }

  /*
   * Note [Cold-Start ManagementFactory-Free Startup Clock]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The first `ManagementFactory.getRuntimeMXBean()` call initializes the
   * whole `java.management` module (20-350ms of class loading on a cold
   * JVM, measured on Temurin 25), and the old shapes paid it on EVERY
   * traced cold fork: once for the entry uptime below and once for the
   * JVM-flag reading in `safeVmFlags`. The trace is opt-in diagnostics,
   * but profiling a cold start should not distort the cold start. Both
   * reads therefore go through `java.base`-only sources first, with the
   * MXBean as the fallback when the fast source is unavailable (same
   * values on every reachable shape, same nulls otherwise):
   *
   * <ul>
   *   <li>entry uptime: `ProcessHandle.current().info().startInstant()`
   *       (OS process start to entry, in millis) instead of
   *       `getUptime()` (JVM start to entry). The two differ only by the
   *       launcher gap before `libjvm` initializes; the record keeps the
   *       same field name, unit, and image-local meaning, and stays
   *       nullable when the platform withholds the instant.</li>
   *   <li>JVM flags: `Reexec.vmInputArguments()` (raw process argv cut at
   *       the first `-jar` when that cut is exact, else the MXBean exactly
   *       as before) instead of `getInputArguments()` directly. The
   *       argv-first answer equals the MXBean answer on every reachable
   *       launch shape (pinned by `ColdStartupBootFastCheck`), and the
   *       existing allowlist filter below is unchanged.</li>
   * </ul>
   */

  /** Entry uptime through the `java.base`-only process start instant (See Note [Cold-Start ManagementFactory-Free Startup Clock]). */
  private static Long entryUptimeMillis() {
    try {
      java.util.Optional<java.time.Instant> start =
          ProcessHandle.current().info().startInstant();
      if (start.isPresent()) {
        long millis = java.time.Duration.between(
            start.get(), java.time.Instant.now()).toMillis();
        return millis >= 0 ? millis : 0L;
      }
    } catch (RuntimeException unavailable) {
      // Fall through to the MXBean below.
    }
    try {
      return ManagementFactory.getRuntimeMXBean().getUptime();
    } catch (RuntimeException unavailable) {
      return null;
    }
  }

  /** Initialize the image-local clock before any packaged work begins. */
  public static void startImage() {
    if (INSTANCE.destination == null) return;
    // Image-local measure from process start to this application-entry
    // point (See Note [Cold-Start ManagementFactory-Free Startup Clock]).
    // Kept separate from the nanoTime phase clock; it does not establish
    // a wall-clock origin across exec.
    INSTANCE.jvmUptimeAtImageStartMillis = entryUptimeMillis();
    INSTANCE.imageStartNanos = System.nanoTime();
  }

  /**
   * Persist the current image before a genuine exec replaces it. The record
   * has no exit status because this image did not exit; its clock is local.
   */
  public static void checkpointBeforeExec() {
    INSTANCE.checkpoint();
  }

  /** Persist the final record for this JVM image. */
  public static void finish(int exitStatus) {
    INSTANCE.finishImage("image_exit", exitStatus);
  }

  /** Record cleanup-complete signal delivery without inventing an OS status. */
  public static void finishSignalPending() {
    INSTANCE.finishImage("signal_delivery_pending", null);
  }

  private synchronized Scope open(Phase phase) {
    if (finished || checkpointed) return Scope.NOOP;
    Scope parent = active.peekLast();
    Scope scope = new Scope(this, phase, parent, System.nanoTime());
    active.addLast(scope);
    return scope;
  }

  private synchronized void close(Scope scope, long endNanos) {
    if (scope.closed) return;
    scope.closed = true;
    scope.endNanos = endNanos;
    long inclusive = Math.max(0L, endNanos - scope.startNanos);
    long exclusive = Math.max(0L, inclusive - scope.childNanos);
    Totals aggregate = totals.computeIfAbsent(scope.phase, unused -> new Totals());
    aggregate.count++;
    aggregate.inclusiveNanos += inclusive;
    aggregate.exclusiveNanos += exclusive;
    if (scope.parent != null) scope.parent.childNanos += inclusive;
    active.removeLastOccurrence(scope);
  }

  private void closeActive(long endNanos) {
    while (!active.isEmpty()) close(active.peekLast(), endNanos);
  }

  private synchronized void checkpoint() {
    if (destination == null || finished || checkpointed) return;
    closeActive(System.nanoTime());
    appendRecord("before_exec", null, System.nanoTime() - imageStartNanos);
    checkpointed = true;
  }

  private synchronized void finishImage(String boundary, Integer exitStatus) {
    if (destination == null || finished) return;
    long endNanos = System.nanoTime();
    closeActive(endNanos);
    appendRecord(boundary, exitStatus, Math.max(0L, endNanos - imageStartNanos));
    // Post-G/H phase attribution: when RTS counters are enabled, append
    // their deterministic snapshot as a separate record. The phase records
    // above are byte-identical to the counters-off shape (no new keys, no
    // schema change); only this additive line appears, and only with both
    // ghcjvm.startup.trace and ghcjvm.rts.counters set.
    if (RtsCounters.ENABLED) {
      appendCountersRecord(Math.max(0L, endNanos - imageStartNanos));
    }
    finished = true;
  }

  private void appendRecord(String boundary, Integer exitStatus, long observedNanos) {
    StringBuilder record = new StringBuilder(512);
    record.append("{\"image_id\":\"").append(imageId)
        .append("\",\"pid\":").append(processId())
        .append(",\"boundary\":\"").append(boundary).append('"')
        .append(",\"clock\":\"local_System.nanoTime\"")
        .append(",\"observed_image_nanos\":").append(Math.max(0L, observedNanos))
        .append(",\"jvm_uptime_at_image_start_ms\":");
    if (jvmUptimeAtImageStartMillis == null) record.append("null");
    else record.append(jvmUptimeAtImageStartMillis);
    record.append(",\"exit_status\":");
    if (exitStatus == null) record.append("null");
    else record.append(exitStatus);
    record.append(",\"safe_vm_flags\":").append(safeVmFlags())
        .append(",\"trace_configured\":true")
        .append(",\"unattributed\":\"JVM startup/exec overhead and other untimed launcher/runtime work; compare only outer wall time\"")
        .append(",\"phases\":[");
    boolean first = true;
    for (Phase phase : Phase.values()) {
      Totals value = totals.get(phase);
      if (value == null) continue;
      if (!first) record.append(',');
      first = false;
      record.append("{\"name\":\"").append(phase.label)
          .append("\",\"count\":").append(value.count)
          .append(",\"inclusive_ns\":").append(value.inclusiveNanos)
          .append(",\"exclusive_ns\":").append(value.exclusiveNanos).append('}');
    }
    record.append("]}\n");
    try (FileChannel channel = FileChannel.open(destination,
        StandardOpenOption.CREATE, StandardOpenOption.WRITE, StandardOpenOption.APPEND)) {
      ByteBuffer bytes = StandardCharsets.UTF_8.encode(record.toString());
      while (bytes.hasRemaining()) channel.write(bytes);
      channel.force(true);
    } catch (IOException | SecurityException ignored) {
      // Diagnostics cannot alter application streams, status, or Haskell outcome.
    }
  }

  /**
   * Append the deterministic {@link RtsCounters} snapshot as its own JSON
   * line. The envelope mirrors {@link #appendRecord} (same image, pid,
   * clock, observed nanos, flags) with boundary {@code "rts_counters"} and
   * a {@code "counters"} object in place of the {@code "phases"} array, so
   * existing phase-record readers see an additive line, never a changed
   * schema. Called only when {@link RtsCounters#ENABLED} holds.
   */
  private void appendCountersRecord(long observedNanos) {
    StringBuilder record = new StringBuilder(512);
    record.append("{\"image_id\":\"").append(imageId)
        .append("\",\"pid\":").append(processId())
        .append(",\"boundary\":\"rts_counters\"")
        .append(",\"clock\":\"local_System.nanoTime\"")
        .append(",\"observed_image_nanos\":").append(Math.max(0L, observedNanos))
        .append(",\"jvm_uptime_at_image_start_ms\":");
    if (jvmUptimeAtImageStartMillis == null) record.append("null");
    else record.append(jvmUptimeAtImageStartMillis);
    record.append(",\"exit_status\":null")
        .append(",\"safe_vm_flags\":").append(safeVmFlags())
        .append(",\"trace_configured\":true")
        .append(",\"unattributed\":\"JVM startup/exec overhead and other untimed launcher/runtime work; compare only outer wall time\"")
        .append(",\"counters\":").append(RtsCounters.reportJson())
        .append("}\n");
    try (FileChannel channel = FileChannel.open(destination,
        StandardOpenOption.CREATE, StandardOpenOption.WRITE, StandardOpenOption.APPEND)) {
      ByteBuffer bytes = StandardCharsets.UTF_8.encode(record.toString());
      while (bytes.hasRemaining()) channel.write(bytes);
      channel.force(true);
    } catch (IOException | SecurityException ignored) {
      // Diagnostics cannot alter application streams, status, or Haskell outcome.
    }
  }

  private static long processId() {
    try {
      return ProcessHandle.current().pid();
    } catch (RuntimeException ignored) {
      try {
        String runtimeName = ManagementFactory.getRuntimeMXBean().getName();
        int at = runtimeName.indexOf('@');
        return Long.parseLong(at < 0 ? runtimeName : runtimeName.substring(0, at));
      } catch (RuntimeException unavailable) {
        return 0L;
      }
    }
  }

  /** Record reviewed resource caps only; arbitrary properties and agents stay private. */
  private static String safeVmFlags() {
    List<String> flags = new ArrayList<>();
    try {
      // See Note [Cold-Start ManagementFactory-Free Startup Clock]: the
      // argv-first reading equals the MXBean reading on every reachable
      // launch shape, without initializing java.management.
      List<String> inputArgs = Reexec.vmInputArguments();
      if (inputArgs != null) {
        for (String arg : inputArgs) {
          if ("-Xrs".equals(arg)
              || "-Dghcjvm.reexec.xrs=true".equals(arg)
              || Reexec.allowlistedResourceFlag(arg)) {
            flags.add(arg);
          }
        }
      }
    } catch (RuntimeException ignored) {
      // Missing MXBean details do not interfere with measurements.
    }
    StringBuilder out = new StringBuilder("[");
    for (int i = 0; i < flags.size(); i++) {
      if (i != 0) out.append(',');
      out.append('"').append(flags.get(i)).append('"');
    }
    return out.append(']').toString();
  }

  private static final class Totals {
    private long count;
    private long inclusiveNanos;
    private long exclusiveNanos;
  }

  /** A nestable phase scope; exclusive time subtracts child scopes. */
  public static final class Scope implements AutoCloseable {
    private static final Scope NOOP = new Scope(null, null, null, 0L);
    private final StartupTimings owner;
    private final Phase phase;
    private final Scope parent;
    private final long startNanos;
    private long childNanos;
    private long endNanos;
    private boolean closed;

    private Scope(StartupTimings owner, Phase phase, Scope parent, long startNanos) {
      this.owner = owner;
      this.phase = phase;
      this.parent = parent;
      this.startNanos = startNanos;
    }

    @Override
    public void close() {
      if (owner != null) owner.close(this, System.nanoTime());
    }
  }
}
