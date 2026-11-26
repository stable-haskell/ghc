// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;
import java.util.Objects;
import java.util.Optional;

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
   * token is recorded. Unrecognized tokens are ignored (other RTS/consumer
   * flags pass through); null input fails closed with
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
   * fiber's current CCS path, then live Haskell frames innermost-first by
   * {@link Info} name. Empty unless {@code +RTS -xc} armed this runtime;
   * empty for null inputs. Two calls over the same state render
   * byte-identical text.
   */
  public static Optional<String> xcTrace(Fiber f, HsException raised) {
    if (!RtsSwitchPoints.isXcEnabled() || f == null || raised == null) {
      return Optional.empty();
    }
    StringBuilder sb = new StringBuilder();
    sb.append("*** Exception (CCS stack trace):\n");
    sb.append("***   ").append(renderTag(raised)).append('\n');
    sb.append("*** CCS: ").append(CostCentreStack.currentOf(f).ccsPath()).append('\n');
    List<String> frames = liveFrameNames(f);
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
