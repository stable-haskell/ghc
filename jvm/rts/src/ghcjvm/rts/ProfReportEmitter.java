// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.concurrent.ConcurrentHashMap;

/**
 * Slice-1 {@code -xc} stack-trace formatting and canonical {@code .prof}
 * report writing.
 *
 * <p>See Note [Cost-Centre Stacks and -xc Exception Traces] in
 * {@link CostCentreStack}. Every entry point is strictly gated: with
 * profiling OFF the {@code -xc} formatters return {@link Optional#empty()}
 * and the {@code .prof} writer returns {@code false} without creating a
 * file, so non-profiling execution pays one volatile read and nothing else.
 * No {@code Thunk}/{@code Pap} hot method names this class.
 *
 * <p>All output is deterministic: frames render innermost-first from the
 * explicit Haskell stack ({@link Fiber} reference lane, never the Java
 * stack, INV-STACK-002), payloads render by class name only (no identity
 * hashes, no {@code toString} side effects), {@code .prof} rows sort by
 * {@code (module, centre)}, counts are exact caller-supplied samples, and
 * no timestamps, dates, or wall-clock values appear anywhere.
 *
 * <p>Slice 3 adds the live attribution counters ({@link #noteEntry} and
 * {@link #snapshotSamples}, fed by {@link CostCentreStack} pushes and
 * thunk/CAF/PAP entries while runtime profiling is armed) plus the live
 * {@code .prof} writer ({@link #writeLiveProfReport}), the {@code -xc}
 * stderr seam ({@link #emitUncaughtToStderr}), and the at-exit seam
 * ({@link #maybeWriteLiveProfAtExit}). Ticks are entry-sampled (one tick
 * per recorded entry, scaling with real execution counts), not wall-clock
 * sampled; attributed allocation is exactly the heap CCS nodes the push
 * allocated ({@link CostCentreStack#CCS_NODE_ALLOC_BYTES} per node), so
 * every number in the live report is reproducible run to run. Wall-clock
 * time sampling is explicitly later work, never silently substituted.
 *
 * <p>Slice 4 renders {@code -xc} from the carrier's raise-site snapshot
 * (see {@link #xcTrace}) and adds the GHC-shaped canonical summary writer
 * ({@link #writeGhcProfReport}): upstream header, program, total
 * time/alloc, and {@code COST CENTRE/MODULE/SRC/%time/%alloc} columns over
 * the same entry-sampled counters. The tree ({@code individual/inherited})
 * section and per-binding source spans stay later work and are documented
 * on the writer, never fabricated.
 *
 * <p>Slice 5 records genuine per-centre allocation bytes from allocation
 * sites ({@link #noteAlloc}, fed by {@link CostCentreStack#noteAlloc} from
 * compiler-emitted {@code noteAlloc} calls behind the compile-time
 * profiling gate): the live counters' alloc lane now mixes the Slice-3 CCS
 * node bytes with real constructor estimates, the live {@code .prof} writer
 * sorts top cost-centres first (ticks desc, then alloc desc, then
 * {@code (module, centre)} — the same order contract as {@link
 * #writeGhcProfReport}), and {@code TOTAL alloc} is the exact sum of every
 * attributed byte. Thunk/PAP/fun-value allocations stay later work (the
 * same boundary the compiler's constructor charge documents), never
 * fabricated.
 */
public final class ProfReportEmitter {
  private ProfReportEmitter() {}

  /**
   * Parsed Slice-1 runtime/compiler profiling request. {@code prof} arms
   * {@code .prof} attribution ({@code -prof} at compile time,
   * {@code +RTS -p} at run time); {@code xc} arms {@code -xc} exception
   * traces ({@code +RTS -xc}); {@code fprofAuto} records that a
   * {@code -fprof-auto*} compile flag was seen (codegen emission is a later
   * slice: recognition only); {@code profOutput} is the {@code -po} output
   * path, or null for the default.
   */
  public record RtsProfOptions(boolean prof, boolean xc, boolean fprofAuto, String profOutput) {}

  /**
   * Recognize Slice-1 profiling tokens in a raw argument list (both bare
   * and {@code +RTS ... -RTS} wrapped spellings): {@code -p} / {@code -prof}
   * arm {@code .prof}, {@code -xc} arms exception traces, {@code -po FILE}
   * (or {@code -poFILE}) names the report, and any {@code -fprof-auto*}
   * token is recorded. Unrecognized non-profiling tokens (other
   * RTS/consumer flags such as {@code -N4}) pass through; any other
   * {@code -p...} token is an unknown profiling option and fails closed
   * with {@link IllegalArgumentException} (matching the compile-time
   * {@code CcsProfPhaseHook} refusal); null input fails closed with
   * {@link IllegalArgumentException}.
   */
  public static RtsProfOptions parseRtsArgs(List<String> args) {
    if (args == null) {
      throw new IllegalArgumentException("profiling args must not be null");
    }
    boolean prof = false;
    boolean xc = false;
    boolean fprofAuto = false;
    String out = null;
    for (int i = 0; i < args.size(); i++) {
      String a = args.get(i);
      if (a == null) {
        continue;
      }
      switch (a) {
        case "-p", "-prof" -> prof = true;
        case "-xc" -> xc = true;
        default -> {
          if (a.startsWith("-fprof-auto")) {
            fprofAuto = true;
          } else if (a.equals("-po") && i + 1 < args.size() && args.get(i + 1) != null) {
            out = args.get(++i);
          } else if (a.startsWith("-po") && a.length() > 3) {
            out = a.substring(3);
          } else if (a.startsWith("-p")) {
            throw new IllegalArgumentException("unknown profiling option: " + a);
          }
        }
      }
    }
    if (out != null && out.isEmpty()) {
      throw new IllegalArgumentException("-po needs a non-empty path");
    }
    return new RtsProfOptions(prof, xc, fprofAuto, out);
  }

  /**
   * Arm (or disarm) the runtime gates from parsed options. Null options fail
   * closed loudly. Test-only callers should pair this with
   * {@link RtsSwitchPoints#resetForTests} afterwards.
   */
  public static void apply(RtsProfOptions opts) {
    Objects.requireNonNull(opts, "profiling options");
    RtsSwitchPoints.setProfilingEnabled(opts.prof());
    RtsSwitchPoints.setXcEnabled(opts.xc());
  }

  /**
   * Slice-3 launch property naming the {@code +RTS -p} report path
   * ({@code -po}). Read at exit-seam time so the driver can route
   * {@code -po} through the backend/launch JVM argv without touching
   * hot paths (one property read per program run, never per entry).
   * See {@code CcsProfPhaseHook#runtimeJvmArgs}.
   */
  public static final String PROF_OUTPUT_PROPERTY = "ghcjvm.rts.profOutput";

  /**
   * Live per-centre attribution counters, keyed by interned
   * {@link CostCentreStack.CostCentre}. Each cell is
   * {@code [ticks, allocBytes, entries]}. Written only by
   * {@link #noteEntry} while runtime profiling is armed; read by
   * {@link #snapshotSamples} and cleared by {@link #resetLiveCounters}
   * (and {@link RtsSwitchPoints#resetForTests}). Cell updates hold the
   * cell monitor, so concurrent fibers never tear a triple; lost-update
   * races are impossible, at the cost of one uncontended lock per
   * recorded entry (profiling only — the gate rejects everything when
   * OFF before the map is even consulted).
   */
  private static final ConcurrentHashMap<CostCentreStack.CostCentre, long[]> LIVE =
      new ConcurrentHashMap<>();

  /**
   * Record one live attribution hit for {@code cc}: one entry, one
   * entry-sampled tick, plus {@code allocBytes} of attributed allocation
   * (exactly the heap CCS nodes the push allocated; 0 for installs that
   * allocate none). Strictly gated: with profiling OFF (or a null
   * centre) this returns without consulting the map. Negative sizes
   * are fail-closed to 0, never subtracted from the totals.
   */
  public static void noteEntry(CostCentreStack.CostCentre cc, long allocBytes) {
    if (!RtsSwitchPoints.isProfilingEnabled() || cc == null) {
      return;
    }
    long alloc = Math.max(0L, allocBytes);
    long[] cell = LIVE.computeIfAbsent(cc, k -> new long[3]);
    synchronized (cell) {
      cell[0]++;
      cell[1] += alloc;
      cell[2]++;
    }
  }

  /**
   * Slice-5 allocation-site attribution: add {@code bytes} to {@code cc}'s
   * alloc lane without recording a tick or an entry (allocation is not an
   * entry). Fed by {@link CostCentreStack#noteAlloc} from compiler-emitted
   * allocation sites behind the compile-time profiling gate, so the
   * per-centre and {@code TOTAL alloc} numbers in the {@code .prof} report
   * are genuine attributed estimates alongside the entry-sampled
   * {@code %time}. Strictly gated like {@link #noteEntry}; a null centre
   * or a non-positive size records nothing (non-positive sizes are
   * fail-closed to silence, never subtracted from the totals).
   */
  public static void noteAlloc(CostCentreStack.CostCentre cc, long bytes) {
    if (!RtsSwitchPoints.isProfilingEnabled() || cc == null || bytes <= 0) {
      return;
    }
    long[] cell = LIVE.computeIfAbsent(cc, k -> new long[3]);
    synchronized (cell) {
      cell[1] += bytes;
    }
  }

  /**
   * A deterministic snapshot of the live counters as {@link ProfSample}s,
   * sorted top cost-centres first: ticks desc, then alloc bytes desc, then
   * {@code (module, centre)} asc — the same order contract as {@link
   * #writeGhcProfReport}, so the heaviest centres head the report. Empty
   * when nothing was recorded (profiling OFF, or an unprofiled binary that
   * pushed no centres — attribution is never fabricated). The returned
   * list is a copy.
   */
  public static List<ProfSample> snapshotSamples() {
    List<ProfSample> out = new ArrayList<>(LIVE.size());
    for (Map.Entry<CostCentreStack.CostCentre, long[]> e : LIVE.entrySet()) {
      CostCentreStack.CostCentre cc = e.getKey();
      long[] cell = e.getValue();
      long ticks;
      long alloc;
      long entries;
      synchronized (cell) {
        ticks = cell[0];
        alloc = cell[1];
        entries = cell[2];
      }
      out.add(new ProfSample(cc.module(), cc.name(), ticks, alloc, entries));
    }
    out.sort(Comparator.comparingLong(ProfSample::ticks).reversed()
        .thenComparing(Comparator.comparingLong(ProfSample::allocBytes).reversed())
        .thenComparing(ProfSample::module)
        .thenComparing(ProfSample::centre));
    return out;
  }

  /** Clear the live counters. Idempotent; also runs from {@link RtsSwitchPoints#resetForTests}. */
  public static void resetLiveCounters() {
    LIVE.clear();
  }

  /**
   * Report path for the {@code +RTS -p} at-exit seam: the
   * {@code -Dghcjvm.rts.profOutput=...} launch property when set, else
   * {@code <progName>.prof} in the current directory. Null or empty
   * {@code progName} fails closed loudly; a {@link SecurityException}
   * on the property read falls back to the default.
   */
  public static Path profOutputPath(String progName) {
    if (progName == null || progName.isEmpty()) {
      throw new IllegalArgumentException("prof report needs a program name");
    }
    String configured;
    try {
      configured = System.getProperty(PROF_OUTPUT_PROPERTY);
    } catch (SecurityException e) {
      configured = null;
    }
    if (configured == null || configured.isEmpty()) {
      return Path.of(progName + ".prof");
    }
    return Path.of(configured);
  }

  /**
   * Write the Slice-5 live {@code .prof} summary over the current
   * {@link #snapshotSamples}: fixed header (no timestamps), one row per
   * centre sorted top-first (ticks desc, then alloc desc, then
   * {@code (module, centre)}) with {@code %TIME} / {@code %ALLOC} shares
   * plus exact counts, then totals. Returns {@code false} and creates
   * nothing when {@code +RTS -p} did not arm this runtime. An empty
   * snapshot still writes a valid totals-only report (all zeros): an
   * unprofiled binary run under {@code +RTS -p} records no centres and
   * fabricates none. Null inputs fail closed loudly. Two writes over
   * unchanged counters render byte-identical text.
   */
  public static boolean writeLiveProfReport(Path out, String progName) throws IOException {
    if (!RtsSwitchPoints.isProfilingEnabled()) {
      return false;
    }
    Objects.requireNonNull(out, "prof output path");
    if (progName == null || progName.isEmpty()) {
      throw new IllegalArgumentException("prof report needs a program name");
    }
    List<ProfSample> sorted = snapshotSamples();
    long totalTicks = 0;
    long totalAlloc = 0;
    long totalEntries = 0;
    for (ProfSample s : sorted) {
      totalTicks += s.ticks();
      totalAlloc += s.allocBytes();
      totalEntries += s.entries();
    }
    StringBuilder sb = new StringBuilder();
    sb.append("GHC-JVM live .prof report (Slice 5, deterministic, entry-sampled, top-first)\n");
    sb.append("program: ").append(progName).append('\n');
    sb.append("COST CENTRE\tMODULE\t%TIME\t%ALLOC\tTICKS\tALLOC(B)\tENTRIES\n");
    for (ProfSample s : sorted) {
      double pctTime = totalTicks == 0 ? 0.0 : 100.0 * s.ticks() / totalTicks;
      double pctAlloc = totalAlloc == 0 ? 0.0 : 100.0 * s.allocBytes() / totalAlloc;
      sb.append(s.centre()).append('\t').append(s.module()).append('\t')
          .append(String.format(Locale.ROOT, "%.1f", pctTime)).append('\t')
          .append(String.format(Locale.ROOT, "%.1f", pctAlloc)).append('\t')
          .append(s.ticks()).append('\t').append(s.allocBytes()).append('\t')
          .append(s.entries()).append('\n');
    }
    sb.append("TOTAL\t-\t100.0\t100.0\t").append(totalTicks).append('\t').append(totalAlloc)
        .append('\t').append(totalEntries).append('\n');
    Path parent = out.toAbsolutePath().getParent();
    if (parent != null) {
      Files.createDirectories(parent);
    }
    Files.writeString(out, sb.toString(), StandardCharsets.UTF_8);
    return true;
  }

  /**
   * Emit the {@code +RTS -xc} uncaught-exception CCS backtrace to
   * {@code stderr} (the packaged-launcher seam behind
   * {@code TopHandler.report}): the same body as {@link #uncaughtReport}
   * for the fiber's {@link HsException}. Returns {@code true} only after
   * printing. Strictly gated: with {@code -xc} OFF (or a null fiber, a
   * null/absent raise, or a non-{@link HsException} raise) this prints
   * nothing and returns {@code false}. Never throws: a printing failure
   * reports {@code false} instead of masking the primary outcome.
   */
  public static boolean emitUncaughtToStderr(Fiber f) {
    if (!RtsSwitchPoints.isXcEnabled() || f == null || !(f.raised instanceof HsException raised)) {
      return false;
    }
    Optional<String> body = uncaughtReport(f, raised);
    if (body.isEmpty()) {
      return false;
    }
    try {
      System.err.print(body.get());
      System.err.flush();
      return true;
    } catch (RuntimeException e) {
      return false;
    }
  }

  /**
   * The {@code +RTS -p} at-exit seam: when profiling is armed, snapshot
   * the live counters and write them to {@link #profOutputPath(String)}.
   * Returns {@code true} only after a successful write. With profiling
   * OFF (or a null/empty program name) this writes nothing and returns
   * {@code false}. Never throws: an {@link IOException} (or any other
   * failure) appends a diagnostic to {@code diags} (or {@code stderr}
   * when {@code diags} is null) and returns {@code false}, so a report
   * failure can never mask the program's primary exit outcome.
   */
  public static boolean maybeWriteLiveProfAtExit(String progName, List<String> diags) {
    if (!RtsSwitchPoints.isProfilingEnabled()) {
      return false;
    }
    if (progName == null || progName.isEmpty()) {
      return false;
    }
    try {
      return writeLiveProfReport(profOutputPath(progName), progName);
    } catch (Throwable t) {
      String note = "prof report failed: " + t.getMessage();
      if (diags != null) {
        diags.add(note);
      } else {
        try {
          System.err.println("ghc-jvm: " + note);
        } catch (RuntimeException ignored) {
          // Last-resort stderr is best-effort; the outcome still stands.
        }
      }
      return false;
    }
  }

  /**
   * One deterministic attribution sample: exact tick count, allocated
   * bytes, and entry count for a single cost centre. Rejects null
   * identities and negative counts loudly.
   */
  public record ProfSample(String module, String centre, long ticks, long allocBytes, long entries) {
    public ProfSample {
      if (module == null || module.isEmpty() || centre == null || centre.isEmpty()) {
        throw new IllegalArgumentException("sample needs module and centre");
      }
      if (ticks < 0 || allocBytes < 0 || entries < 0) {
        throw new IllegalArgumentException("sample counts must not be negative");
      }
    }
  }

  /**
   * Format the {@code -xc} trace for {@code raise#} / an uncaught Haskell
   * exception: the exception tag plus side-effect-free payload class, the
   * raise-site CCS path, then raise-site Haskell frames innermost-first by
   * {@link Info} name. Empty unless {@code +RTS -xc} armed this runtime;
   * empty for null inputs. Two calls over the same state render
   * byte-identical text.
   *
   * <p>Slice 4: the CCS and frames come from the carrier's raise-site
   * snapshot ({@link HsException#raiseCcs}, {@link HsException#raiseFrames})
   * whenever the raise stamped one, so a fully unwound uncaught exception
   * still reports where it was raised (upstream {@code stg_raisezh} /
   * {@code raiseAsync} semantics). Unstamped carriers (direct construction,
   * STM control, gate-OFF raises) fall back to the fiber's current CCS and
   * live frames, exactly the Slice-1 behavior.
   */
  public static Optional<String> xcTrace(Fiber f, HsException raised) {
    if (!RtsSwitchPoints.isXcEnabled() || f == null || raised == null) {
      return Optional.empty();
    }
    StringBuilder sb = new StringBuilder();
    sb.append("*** Exception (CCS stack trace):\n");
    sb.append("***   ").append(renderTag(raised)).append('\n');
    CostCentreStack site = raised.raiseCcs();
    String path = (site != null && !site.isEmpty())
        ? site.ccsPath()
        : CostCentreStack.currentOf(f).ccsPath();
    sb.append("*** CCS: ").append(path).append('\n');
    List<String> frames = raised.raiseFrames();
    if (frames == null) {
      frames = liveFrameNames(f);
    }
    if (frames.isEmpty()) {
      sb.append("***   <no Haskell frames>\n");
    } else {
      for (String name : frames) {
        sb.append("***   ").append(name).append('\n');
      }
    }
    return Optional.of(sb.toString());
  }

  /**
   * Uncaught-exception report: the process-exit header plus the
   * {@code -xc} body. Same gating and determinism as {@link #xcTrace}.
   */
  public static Optional<String> uncaughtReport(Fiber f, HsException raised) {
    if (!RtsSwitchPoints.isXcEnabled() || f == null || raised == null) {
      return Optional.empty();
    }
    StringBuilder sb = new StringBuilder();
    sb.append("Uncaught Haskell exception (ghc-jvm RTS, +RTS -xc):\n");
    Optional<String> body = xcTrace(f, raised);
    if (body.isEmpty()) {
      return Optional.empty();
    }
    sb.append(body.get());
    return Optional.of(sb.toString());
  }

  /**
   * Write the canonical Slice-1 {@code .prof} summary: fixed header (no
   * timestamps), one row per sample sorted by {@code (module, centre)},
   * then exact totals. Returns {@code false} and creates nothing when
   * {@code +RTS -p} did not arm this runtime. Null inputs fail closed
   * loudly; an empty sample list still writes a valid totals-only report.
   */
  public static boolean writeProfReport(Path out, List<ProfSample> samples, String progName)
      throws IOException {
    if (!RtsSwitchPoints.isProfilingEnabled()) {
      return false;
    }
    Objects.requireNonNull(out, "prof output path");
    Objects.requireNonNull(samples, "prof samples");
    if (progName == null || progName.isEmpty()) {
      throw new IllegalArgumentException("prof report needs a program name");
    }
    List<ProfSample> sorted = new ArrayList<>(samples);
    sorted.sort(Comparator.comparing(ProfSample::module).thenComparing(ProfSample::centre));
    long totalTicks = 0;
    long totalAlloc = 0;
    long totalEntries = 0;
    for (ProfSample s : sorted) {
      if (s == null) {
        throw new IllegalArgumentException("prof sample must not be null");
      }
      totalTicks += s.ticks();
      totalAlloc += s.allocBytes();
      totalEntries += s.entries();
    }
    StringBuilder sb = new StringBuilder();
    sb.append("GHC-JVM .prof report (Slice 1, deterministic)\n");
    sb.append("program: ").append(progName).append('\n');
    sb.append("COST CENTRE\tMODULE\tTICKS\tALLOC(B)\tENTRIES\n");
    for (ProfSample s : sorted) {
      sb.append(s.centre()).append('\t').append(s.module()).append('\t')
          .append(s.ticks()).append('\t').append(s.allocBytes()).append('\t')
          .append(s.entries()).append('\n');
    }
    sb.append("TOTAL\t-\t").append(totalTicks).append('\t').append(totalAlloc).append('\t')
        .append(totalEntries).append('\n');
    Path parent = out.toAbsolutePath().getParent();
    if (parent != null) {
      Files.createDirectories(parent);
    }
    Files.writeString(out, sb.toString(), StandardCharsets.UTF_8);
    return true;
  }

  /**
   * Slice-4 GHC-shaped canonical {@code .prof} summary over explicit
   * samples: upstream header (date line, program line, total time/alloc),
   * then one {@code COST CENTRE/MODULE/SRC/%time/%alloc} row per sample.
   * Column widths, number shapes, and line order replicate the pinned GHC
   * 9.14 {@code .prof} summary section byte-for-byte for the same inputs
   * (12/17/55/6/6 row layout, {@code %11.2f} seconds, grouped alloc).
   *
   * <p>Honest boundaries, documented rather than faked:
   * <ul>
   *   <li>Time is entry-sampled ticks at 1000 us, not wall-clock samples:
   *       {@code total time = ticks / 1000.0}. Shares still sum
   *       deterministically.</li>
   *   <li>The {@code SRC} column renders {@code <no location info>} for
   *       every row (GHC's own spelling for span-less centres): the JSTG
   *       contract carries no per-binding spans yet.</li>
   *   <li>Rows sort by ticks desc, then alloc desc, then
   *       {@code (module, centre)} asc. Upstream sorts its time-sampled
   *       table by descending time with encounter-order ties, so row
   *       order may differ from native while shares agree.</li>
   *   <li>The {@code individual/inherited} tree section is not emitted:
   *       we collect flat counters, not tree samples. A summary-only
   *       report is what this writer promises.</li>
   * </ul>
   *
   * <p>Strictly gated: with {@code +RTS -p} OFF this returns {@code false}
   * and creates nothing. Null {@code out}/{@code samples}, a null element,
   * or a null/empty {@code progName}/{@code rtsArgs}/{@code dateLine} fails
   * closed loudly. An empty sample list still writes a valid totals-zero
   * report. Two calls over equal inputs render byte-identical text.
   */
  public static boolean writeGhcProfReport(
      Path out, String progName, String rtsArgs, String dateLine, List<ProfSample> samples)
      throws IOException {
    if (!RtsSwitchPoints.isProfilingEnabled()) {
      return false;
    }
    Objects.requireNonNull(out, "prof output path");
    Objects.requireNonNull(samples, "prof samples");
    if (progName == null || progName.isEmpty()) {
      throw new IllegalArgumentException("prof report needs a program name");
    }
    if (rtsArgs == null || rtsArgs.isEmpty()) {
      throw new IllegalArgumentException("prof report needs RTS args");
    }
    if (dateLine == null || dateLine.isEmpty()) {
      throw new IllegalArgumentException("prof report needs a date line");
    }
    List<ProfSample> sorted = new ArrayList<>(samples);
    for (ProfSample s : sorted) {
      if (s == null) {
        throw new IllegalArgumentException("prof sample must not be null");
      }
    }
    sorted.sort(Comparator.comparingLong(ProfSample::ticks).reversed()
        .thenComparing(Comparator.comparingLong(ProfSample::allocBytes).reversed())
        .thenComparing(ProfSample::module)
        .thenComparing(ProfSample::centre));
    long totalTicks = 0;
    long totalAlloc = 0;
    for (ProfSample s : sorted) {
      totalTicks += s.ticks();
      totalAlloc += s.allocBytes();
    }
    double secs = totalTicks / 1000.0;
    StringBuilder sb = new StringBuilder();
    sb.append('\t').append(dateLine).append(" Time and Allocation Profiling Report  (Final)\n");
    sb.append('\n');
    sb.append("\t   ").append(progName).append(' ').append(rtsArgs).append('\n');
    sb.append('\n');
    sb.append(String.format(Locale.ROOT,
        "\ttotal time  = %11.2f secs   (%d ticks @ 1000 us, 1 processor)\n", secs, totalTicks));
    sb.append("\ttotal alloc = ")
        .append(String.format(Locale.US, "%,d", totalAlloc))
        .append(" bytes  (excludes profiling overheads)\n");
    sb.append('\n');
    sb.append(String.format(Locale.ROOT, "%-12s%-17s%-56s%5s %6s",
        "COST CENTRE", "MODULE", "SRC", "%time", "%alloc")).append('\n');
    sb.append('\n');
    for (ProfSample s : sorted) {
      double pctTime = totalTicks == 0 ? 0.0 : 100.0 * s.ticks() / totalTicks;
      double pctAlloc = totalAlloc == 0 ? 0.0 : 100.0 * s.allocBytes() / totalAlloc;
      sb.append(String.format(Locale.ROOT, "%-12s%-17s%-55s%6.1f %6.1f",
          s.centre(), s.module(), "<no location info>", pctTime, pctAlloc)).append('\n');
    }
    sb.append('\n');
    Path parent = out.toAbsolutePath().getParent();
    if (parent != null) {
      Files.createDirectories(parent);
    }
    Files.writeString(out, sb.toString(), StandardCharsets.UTF_8);
    return true;
  }

  /**
   * Side-effect-free exception tag rendering: {@code tag} plus the payload
   * class name only (never {@code toString}, never identity hash), so
   * formatting cannot force thunks or vary run to run.
   */
  static String renderTag(HsException raised) {
    Object payload = raised.payload();
    String what = payload == null ? "null" : payload.getClass().getName();
    return raised.tag() + ": " + what;
  }

  /**
   * Live Haskell frame names innermost-first: every {@link Info} in the
   * fiber's reference lane from the top down. Same-package direct read of
   * the explicit stack (INV-STACK-002); never the Java stack. Never throws:
   * a null lane or underflow yields the frames seen so far.
   */
  static List<String> liveFrameNames(Fiber f) {
    List<String> names = new ArrayList<>();
    Object[] rs;
    int rsp;
    try {
      rs = f.rs;
      rsp = f.rsp;
    } catch (RuntimeException e) {
      return names;
    }
    if (rs == null || rsp < 0) {
      return names;
    }
    int top = Math.min(rsp, rs.length);
    for (int i = top - 1; i >= 0; i--) {
      Object slot;
      try {
        slot = rs[i];
      } catch (RuntimeException e) {
        break;
      }
      if (slot instanceof Info info && info.name != null) {
        names.add(info.name);
      }
    }
    return names;
  }
}
