// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.StringItem;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.cas.CasCondyEmitter;
import ghcjvm.compiler.cas.CasStore;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Json;
import java.io.BufferedOutputStream;
import java.io.IOException;
import java.io.OutputStream;
import java.io.PrintStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.MethodModel;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.time.LocalDateTime;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.regex.Pattern;
import java.util.zip.ZipEntry;
import java.util.zip.ZipOutputStream;

/**
 * The JSTG v2 to classfile compiler (ADR 0011).
 *
 * <pre>
 * java -cp ghc-jvm-compiler.jar ghcjvm.compiler.Main [--trace-phases] [--require-entry] [--check-prim-bounds] [--record-targets=FILE] [--cp CP] [--ref-doc REF.jstg.json...] --jar OUT.jar DOC.jstg.json...
 * </pre>
 *
 * <p>All documents form one program, with distinct module names across units.
 * Reference documents ({@code --ref-doc}, repeatable) join the program for
 * cross-module resolution, {@code Admission}, and {@code agree}, but are
 * never compiled: no {@code JstgOpt}, no {@code Codegen}, no
 * {@code .class}/{@code .link.json} JAR entries. Skipping the optimizer is
 * exact, not a shortcut: every pass preserves the surface {@code Admission}
 * and {@code agree} read across modules (binder identities and reps,
 * closure update/args shapes, constructor/tycon/external tables, and the
 * interface fingerprint), so an unoptimized reference admits and agrees
 * exactly like an optimized one. Only the reference documents the fresh
 * user documents can observe are loaded (see {@code loadReferenceDocs}).
 * The compile-only ({@code -c}) lane passes the boot-library snapshot as
 * reference documents so the output JAR holds exactly the freshly compiled
 * user modules.
 * Every binding gets an
 * admission verdict; refused bindings emit no code and are recorded in the
 * module's link manifest, and the linker refuses the program only if one is
 * reachable (ADR 0012 section 8). The JAR holds one class and one
 * {@code .link.json} manifest per module and is byte-identical for identical
 * inputs.
 *
 * <p>Exit status: 0 success; 2 usage; 3 a document was refused, documents
 * contradict each other (a call's argument representations differ from its
 * callee's, or a document was compiled against another version of a module it
 * imports), or a module could not be emitted; 4 an I/O error.
 */
public final class Main {
  private Main() {}

  /** Fixed JAR entry time, so repeated builds are byte-identical. */
  static final LocalDateTime ENTRY_TIME = LocalDateTime.of(2000, 1, 1, 0, 0);

  public static void main(String[] argv) {
    System.exit(run(argv));
  }

  /** Program-entry resource: the recorded GHC root identity (Goal 0028 packaging). */
  static final String ENTRY_RESOURCE = "META-INF/ghcjvm/entry.json";

  /**
   * Prim-bounds marker resource: present in a program JAR only when the
   * compile carried {@code --check-prim-bounds} (driven by GHC's
   * {@code -fcheck-prim-bounds}, never by a test name or a new user flag).
   * The executable-assembly allowlist ({@link AssembleExecutable}) preserves
   * exactly this entry into the final {@code java -jar} target, and the
   * testsuite target wrapper maps exactly this entry (with exactly {@link
   * #checkPrimBoundsMarkerBytes()} bytes) onto {@code
   * -Dghcjvm.checkPrimBounds=true} at launch. JARs compiled without the
   * flag carry no such entry. The name deliberately avoids the {@code
   * META-INF/ghcjvm/} tree so launcher metadata keeps its exact set.
   */
  public static final String CHECK_PRIM_BOUNDS_MARKER = "META-INF/ghc-jvm-check-prim-bounds";

  /**
   * Exact marker bytes: deterministic, tiny, and fixed. The wrapper honors
   * the marker only when the entry carries exactly these bytes, so a
   * truncated or hand-injected lookalike fails closed.
   */
  private static final byte[] CHECK_PRIM_BOUNDS_MARKER_BYTES =
      "check-prim-bounds\n".getBytes(StandardCharsets.UTF_8);

  /** A fresh copy of {@link #CHECK_PRIM_BOUNDS_MARKER} exact entry bytes. */
  public static byte[] checkPrimBoundsMarkerBytes() {
    return CHECK_PRIM_BOUNDS_MARKER_BYTES.clone();
  }

  /**
   * Wave 28B: optimizer seam settings for {@code opt :: MSTG -> MSTG}
   * ({@code JstgOpt.run}, a {@code Doc -> Doc} pipeline).
   *
   * <p>Resolved from the CLI first, then the {@code ghcjvm.opt.*} system
   * properties: {@code --opt-jstg} forces the {@code "default"} pass spec,
   * {@code --opt-jstg=<spec>} selects {@code none}, {@code default}, or a
   * comma-separated pass list; the default is
   * {@code System.getProperty("ghcjvm.opt.jstg", "default")}.
   * {@code --emit-opt-jstg=<DIR>} (or {@code -Dghcjvm.opt.emitDir=<DIR>})
   * writes the deterministic {@code Writer.write(optDoc)} bytes to
   * {@code <DIR>/<module>.opt.jstg.json} per compiled module (outside the
   * {@code --jar}, so packaging byte-identity is untouched).
   * {@code --stats-json=<FILE>} (or {@code -Dghcjvm.opt.statsJson=<FILE>})
   * writes the deterministic sorted-key Gate-1 receipt (per-module and
   * aggregate {@code JstgOpt} pass match/rewrite counts plus per-module
   * emitted fast-path worker counts). {@code -Dghcjvm.opt.lint=true}
   * enables {@code OptCtx} pre/post {@code JstgVerify} linting across every
   * pass in {@code Main} (default on, matching {@link OptCtx}'s default).
   */
  static final class OptSettings {
    final String spec;
    final Path emitDir;
    final Path statsJson;
    final boolean lint;
    /**
     * Boot-document lint flag captured alongside {@link #lint} at resolution
     * time. Boot documents historically read {@code ghcjvm.opt.lint} with a
     * false default (only an explicitly set property arms their lint), while
     * user documents use the true default; capturing both here keeps one
     * run's flags from being re-read mid-compile in a resident JVM.
     */
    final boolean bootLint;

    OptSettings(String spec, Path emitDir, Path statsJson, boolean lint, boolean bootLint) {
      this.spec = spec;
      this.emitDir = emitDir;
      this.statsJson = statsJson;
      this.lint = lint;
      this.bootLint = bootLint;
    }

    /** Property-only resolution (the static {@code compile} API seam). */
    static OptSettings current() {
      return new OptSettings(
          System.getProperty("ghcjvm.opt.jstg", "default"),
          propPath("ghcjvm.opt.emitDir"),
          propPath("ghcjvm.opt.statsJson"),
          Boolean.parseBoolean(System.getProperty("ghcjvm.opt.lint", "true")),
          Boolean.parseBoolean(System.getProperty("ghcjvm.opt.lint", "false")));
    }

    private static Path propPath(String key) {
      String v = System.getProperty(key);
      return v == null || v.isEmpty() ? null : Path.of(v);
    }

    OptCtx newCtx() {
      return new OptCtx(lint, 4);
    }
  }

  /**
   * Wave 28B Gate-1 receipt: per-module {@code JstgOpt} pass statistics and
   * emitted fast-path worker counts, plus their aggregates. Rendered with
   * sorted keys so the bytes are deterministic for a fixed input set.
   */
  static final class StatsCollector {
    private final Map<String, Map<String, OptCtx.PassStats>> passes = new TreeMap<>();
    private final Map<String, Map<String, Long>> workers = new TreeMap<>();

    synchronized void recordModule(String module, OptCtx ctx, Map<String, Long> workerCounts) {
      Map<String, OptCtx.PassStats> perPass = new TreeMap<>();
      for (String pass : ctx.passNames()) {
        perPass.put(pass, ctx.statsFor(pass));
      }
      passes.put(module, perPass);
      workers.put(module, new TreeMap<>(workerCounts));
    }

    /** Deterministic sorted-key JSON receipt. */
    synchronized String renderJson() {
      Map<String, long[]> aggMatched = new TreeMap<>();
      Map<String, long[]> aggRewrote = new TreeMap<>();
      Map<String, Map<String, Long>> aggCounters = new TreeMap<>();
      Map<String, Long> aggWorkers = new TreeMap<>();
      for (String w : WORKER_KEYS) {
        aggWorkers.put(w, 0L);
      }
      for (Map.Entry<String, Map<String, OptCtx.PassStats>> me : passes.entrySet()) {
        for (Map.Entry<String, OptCtx.PassStats> pe : me.getValue().entrySet()) {
          aggMatched.computeIfAbsent(pe.getKey(), k -> new long[1])[0] += pe.getValue().matchedSites();
          aggRewrote.computeIfAbsent(pe.getKey(), k -> new long[1])[0] += pe.getValue().rewrittenSites();
          Map<String, Long> agg = aggCounters.computeIfAbsent(pe.getKey(), k -> new TreeMap<>());
          for (Map.Entry<String, Long> ce : pe.getValue().counters().entrySet()) {
            agg.merge(ce.getKey(), ce.getValue(), Long::sum);
          }
        }
        Map<String, Long> w = workers.get(me.getKey());
        if (w != null) {
          for (Map.Entry<String, Long> e : w.entrySet()) {
            aggWorkers.merge(e.getKey(), e.getValue(), Long::sum);
          }
        }
      }
      StringBuilder sb = new StringBuilder("{\"aggregate\":{");
      renderPasses(sb, aggMatched, aggRewrote, aggCounters);
      sb.append(",\"workers\":");
      renderWorkers(sb, aggWorkers);
      sb.append("},\"modules\":{");
      boolean first = true;
      for (String module : passes.keySet()) {
        if (!first) {
          sb.append(',');
        }
        first = false;
        appendJsonString(sb, module);
        sb.append(":{\"passes\":{");
        boolean f2 = true;
        for (Map.Entry<String, OptCtx.PassStats> pe : passes.get(module).entrySet()) {
          if (!f2) {
            sb.append(',');
          }
          f2 = false;
          appendJsonString(sb, pe.getKey());
          sb.append(':');
          renderPassStats(sb, pe.getValue());
        }
        sb.append("},\"workers\":");
        renderWorkers(sb, workers.getOrDefault(module, emptyWorkers()));
        sb.append('}');
      }
      sb.append("}}");
      return sb.toString();
    }

    private static void renderPasses(StringBuilder sb, Map<String, long[]> matched,
        Map<String, long[]> rewrote, Map<String, Map<String, Long>> counters) {
      sb.append("\"passes\":{");
      boolean first = true;
      for (String pass : new TreeMap<>(counters).keySet()) {
        if (!first) {
          sb.append(',');
        }
        first = false;
        appendJsonString(sb, pass);
        sb.append(':');
        long m = matched.containsKey(pass) ? matched.get(pass)[0] : 0L;
        long r = rewrote.containsKey(pass) ? rewrote.get(pass)[0] : 0L;
        renderPassStats(sb, new OptCtx.PassStats(m, r, counters.get(pass)));
      }
      for (String pass : new TreeMap<>(matched).keySet()) {
        if (counters.containsKey(pass)) {
          continue;
        }
        if (!first) {
          sb.append(',');
        }
        first = false;
        appendJsonString(sb, pass);
        long r = rewrote.containsKey(pass) ? rewrote.get(pass)[0] : 0L;
        sb.append("{\"counters\":{},\"matched\":").append(matched.get(pass)[0]);
        sb.append(",\"rewrote\":").append(r).append('}');
      }
      for (String pass : new TreeMap<>(rewrote).keySet()) {
        if (counters.containsKey(pass) || matched.containsKey(pass)) {
          continue;
        }
        if (!first) {
          sb.append(',');
        }
        first = false;
        appendJsonString(sb, pass);
        sb.append("{\"counters\":{},\"matched\":0,\"rewrote\":").append(rewrote.get(pass)[0])
            .append('}');
      }
      sb.append('}');
    }

    private static void renderPassStats(StringBuilder sb, OptCtx.PassStats s) {
      sb.append("{\"counters\":{");
      boolean first = true;
      for (Map.Entry<String, Long> e : new TreeMap<>(s.counters()).entrySet()) {
        if (!first) {
          sb.append(',');
        }
        first = false;
        appendJsonString(sb, e.getKey());
        sb.append(':').append(e.getValue());
      }
      sb.append("},\"matched\":").append(s.matchedSites());
      sb.append(",\"rewrote\":").append(s.rewrittenSites()).append('}');
    }

    private static void renderWorkers(StringBuilder sb, Map<String, Long> w) {
      sb.append('{');
      boolean first = true;
      for (String key : WORKER_KEYS) {
        if (!first) {
          sb.append(',');
        }
        first = false;
        appendJsonString(sb, key);
        sb.append(':').append(w.getOrDefault(key, 0L));
      }
      sb.append('}');
    }
  }

  /** Fast-path worker families in the Gate-1 receipt (sorted). */
  static final List<String> WORKER_KEYS = List.of("comprehensionSum", "direct", "foldShow",
      "jvmDirect", "pure", "pureRec", "regionEscape", "sdirect", "speculativeIs", "unboxed");

  private static Map<String, Long> emptyWorkers() {
    Map<String, Long> out = new TreeMap<>();
    for (String k : WORKER_KEYS) {
      out.put(k, 0L);
    }
    return out;
  }

  private static final Pattern WORKER_METHOD_RE =
      Pattern.compile("^b\\d+\\$(direct|pure|pureRec|unboxed|jvmDirect|sdirect)$");

  /**
   * Count emitted fast-path worker methods in one module's class bytes. The
   * six {@code $direct}/etc. families name real methods; the four inline
   * {@code Let}-rewrite lowerings ({@code foldShow}, {@code speculativeIs},
   * {@code comprehensionSum}, {@code regionEscape}) report 0 here (they
   * leave no named methods, only rewritten expressions).
   */
  static Map<String, Long> countEmittedWorkers(byte[] cls) {
    Map<String, Long> out = emptyWorkers();
    for (MethodModel m : ClassFile.of().parse(cls).methods()) {
      var mt = WORKER_METHOD_RE.matcher(m.methodName().stringValue());
      if (mt.matches()) {
        out.merge(mt.group(1), 1L, Long::sum);
      }
    }
    return out;
  }

  // B3: shared hex digits for control escapes (no per-char String.format alloc).
  private static final char[] HEX_DIGITS = "0123456789abcdef".toCharArray();

  private static void appendJsonString(StringBuilder sb, String s) {
    sb.append('"');
    for (int i = 0, n = s.length(); i < n; i++) {
      char c = s.charAt(i);
      if (c == '"') {
        sb.append("\\\"");
      } else if (c == '\\') {
        sb.append("\\\\");
      } else if (c < 0x20) {
        sb.append("\\u")
            .append(HEX_DIGITS[(c >>> 12) & 0xF])
            .append(HEX_DIGITS[(c >>> 8) & 0xF])
            .append(HEX_DIGITS[(c >>> 4) & 0xF])
            .append(HEX_DIGITS[c & 0xF]);
      } else {
        sb.append(c);
      }
    }
    sb.append('"');
  }

  /**
   * In-process entry for the resident driver lane (see
   * {@code ghcjvm.compiler.driver.DriverPipeline}): identical to the
   * subprocess entry, minus the exit call so a host JVM can serve many
   * compilations. Never calls {@code System.exit}; returns the exit code
   * the CLI would have produced.
   */
  public static int run(String[] argv) {
    // w277-s4c: nested @response files expand before any parsing
    // (stock GHC expands @file tokens before flag parsing); a missing,
    // cyclic, bare, or malformed response file fails closed on the
    // usage banner (exit 2) instead of stock's panic.
    try {
      argv =
          UnitPaths.expandResponseFiles(
                  List.of(argv), Path.of(System.getProperty("user.dir", ".")))
              .toArray(new String[0]);
    } catch (IOException | IllegalArgumentException e) {
      return usage(String.valueOf(e.getMessage()));
    }
    // Per-request isolation: drop any cross-JAR worker index a previous
    // in-process compile installed in this JVM, and drop this run's own
    // index on return (see the finally below). compileProgram installs
    // this run's own index before emitting, and the cas-condy store lane
    // still observes it within this run, exactly as cold; without the
    // return-side clear a warm JVM would keep serving this request's
    // static twins to later in-process compiles (cold JVM: empty).
    Codegen.CrossJarWorkers.setActive(Map.of());
    // Note [Per-request verbosity in Main]: -v<n> is GHC's OptIntSuffix
    // flag (bare -v = level 1, optional '=', optional '-', digits;
    // zero/negative clamp quiet), last-wins within this argv only --
    // parsed fresh per run and never stored in a static, so a resident
    // JVM cannot leak one request's level into the next. Level >= 2
    // enables the same phase trace as --trace-phases; malformed -v
    // suffixes fall through to unknownFlag's malformed banner.
    int verbosity = 0;
    boolean tracePhases = false;
    for (int i = 0; i < argv.length; i++) {
      if ((argv[i].equals("--jar") || argv[i].equals("--boot-docs") || argv[i].equals("--ref-doc")
              || argv[i].equals("--cp")
              || argv[i].equals("--emit-opt-jstg") || argv[i].equals("--stats-json")
              || argv[i].equals("--cas-dir"))
          && i + 1 < argv.length) {
        i++; // An output filename, boot-docs directory, --cp, opt output path, or CAS dir is not an option.
      } else if (argv[i].equals("--trace-phases")) {
        tracePhases = true;
      } else if (verbosityLevel(argv[i]) >= 0) {
        verbosity = verbosityLevel(argv[i]);
      }
    }
    Trace trace = tracePhases || verbosity >= 2 ? new Trace(System.err) : null;
    Phase total = trace == null ? null : trace.begin("total", "program", 0);
    try {
      return run(argv, trace);
    } finally {
      end(total);
      // Return-side isolation (see the start-of-run clear above): no
      // request's worker index outlives its request in a resident JVM,
      // on success, refusal, or throw alike.
      Codegen.CrossJarWorkers.setActive(Map.of());
    }
  }

  /*
   * Note [Multi-module Linking progress]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Stock {@code ghc --make} prints one {@code [i of n] Compiling} line
   * per module and finishes with {@code [n of n] Linking <output>},
   * where linking itself is the final counted step (two modules render
   * {@code [1 of 3]} / {@code [2 of 3]} / {@code [3 of 3] Linking}).
   * The frontend lane runs {@code -no-link}, so its verbatim output
   * carries the Compiling lines but never the Linking step; this
   * compiler owns the actual JAR write, so a successful verbose
   * multi-document compile emits the missing final line here (and the
   * {@code SourceDriver} facade emits the same line for source builds,
   * whose Compiling lines arrive via the frontend). Emission is gated
   * on an explicit {@code -v>=1} in this argv plus at least two
   * compiled documents, and only after the JAR write succeeds, so
   * quiet builds, refusals, and single-document compiles stay silent
   * exactly like stock {@code ghc}.
   */
  /**
   * The stock final progress step for a build of {@code moduleCount}
   * modules linking to {@code outputSpelling}: linking counts as one
   * further step, so both numbers are {@code moduleCount + 1}.
   *
   * @throws IllegalArgumentException on a non-positive module count or
   *     an empty output spelling (fail-closed; never renders junk)
   */
  public static String linkingProgressLine(int moduleCount, String outputSpelling) {
    if (moduleCount < 1) {
      throw new IllegalArgumentException("moduleCount must be positive: " + moduleCount);
    }
    java.util.Objects.requireNonNull(outputSpelling, "outputSpelling");
    if (outputSpelling.isEmpty()) {
      throw new IllegalArgumentException("outputSpelling must not be empty");
    }
    int step = moduleCount + 1;
    return "[" + step + " of " + step + "] Linking " + outputSpelling;
  }

  private static int run(String[] argv, Trace trace) {
    int verbosity = 0;
    Path jar = null;
    List<Path> bootDirs = new ArrayList<>();
    List<Path> refDocs = new ArrayList<>();
    List<Path> docs = new ArrayList<>();
    List<Path> cpEntries = new ArrayList<>();
    boolean requireEntry = false;
    boolean checkPrimBounds = false;
    Path recordTargets = null;
    // Slice 2 (ADR 0031): linkage mode (default aot: zero change to the JAR
    // path) plus the content-addressed store directory for cas-condy.
    String linkMode = "aot";
    Path casDir = null;
    // Wave 28B: CLI overrides over the ghcjvm.opt.* properties.
    OptSettings base = OptSettings.current();
    String optSpec = base.spec;
    Path emitDir = base.emitDir;
    Path statsJson = base.statsJson;
    for (int i = 0; i < argv.length; i++) {
      if (argv[i].equals("--jar") && i + 1 < argv.length) {
        jar = Path.of(argv[++i]);
      } else if (argv[i].equals("--boot-docs") && i + 1 < argv.length) {
        bootDirs.add(Path.of(argv[++i]));
      } else if (argv[i].equals("--ref-doc") && i + 1 < argv.length) {
        refDocs.add(Path.of(argv[++i]));
      } else if (argv[i].equals("--cp") && i + 1 < argv.length) {
        for (String part : argv[++i].split(java.io.File.pathSeparator)) {
          if (!part.isEmpty()) {
            cpEntries.add(Path.of(part));
          }
        }
      } else if (argv[i].equals("--trace-phases")) {
        // Diagnostic only; never affects the program or emitted entries.
      } else if (argv[i].equals("--require-entry")) {
        requireEntry = true;
      } else if (argv[i].equals("--check-prim-bounds")) {
        checkPrimBounds = true;
      } else if (argv[i].startsWith("--record-targets=")) {
        String value = argv[i].substring("--record-targets=".length());
        if (value.isEmpty()) {
          return usage("--record-targets needs a file");
        }
        recordTargets = Path.of(value);
      } else if (argv[i].equals("--opt-jstg")) {
        optSpec = "default";
      } else if (argv[i].startsWith("--opt-jstg=")) {
        String value = argv[i].substring("--opt-jstg=".length());
        if (value.isEmpty()) {
          return usage("--opt-jstg needs a spec");
        }
        optSpec = value;
      } else if (argv[i].equals("--emit-opt-jstg")) {
        if (i + 1 >= argv.length || argv[i + 1].isEmpty()) {
          return usage("--emit-opt-jstg needs a directory");
        }
        emitDir = Path.of(argv[++i]);
      } else if (argv[i].startsWith("--emit-opt-jstg=")) {
        String value = argv[i].substring("--emit-opt-jstg=".length());
        if (value.isEmpty()) {
          return usage("--emit-opt-jstg needs a directory");
        }
        emitDir = Path.of(value);
      } else if (argv[i].equals("--stats-json")) {
        if (i + 1 >= argv.length || argv[i + 1].isEmpty()) {
          return usage("--stats-json needs a file");
        }
        statsJson = Path.of(argv[++i]);
      } else if (argv[i].startsWith("--stats-json=")) {
        String value = argv[i].substring("--stats-json=".length());
        if (value.isEmpty()) {
          return usage("--stats-json needs a file");
        }
        statsJson = Path.of(value);
      } else if (argv[i].startsWith("--link-mode=")) {
        String value = argv[i].substring("--link-mode=".length());
        if (!value.equals("aot") && !value.equals("cas-condy")) {
          return usage("--link-mode wants aot or cas-condy, got " + value);
        }
        linkMode = value;
      } else if (argv[i].equals("--link-mode")) {
        return usage("--link-mode needs a value (aot or cas-condy)");
      } else if (argv[i].equals("--cas-dir") && i + 1 < argv.length) {
        casDir = Path.of(argv[++i]);
      } else if (argv[i].startsWith("--cas-dir=")) {
        String value = argv[i].substring("--cas-dir=".length());
        if (value.isEmpty()) {
          return usage("--cas-dir needs a directory");
        }
        casDir = Path.of(value);
      } else if (verbosityLevel(argv[i]) >= 0) {
        // Per-request verbosity (see Note [Per-request verbosity in
        // Main]): diagnostic only, already folded into the trace above.
        // Last-wins within this argv; also gates Linking progress
        // (see Note [Multi-module Linking progress]).
        verbosity = verbosityLevel(argv[i]);
      } else if (argv[i].equals("--print-libdir")) {
        // w277-s4c: exact spelling only (stock: --print-libdir=foo is
        // unrecognised); prints the libdir and exits 0 where reached.
        System.out.println(libdir());
        return 0;
      } else if (argv[i].equals("--info")) {
        // w277-s4c: exact spelling only; the Project Unit Id resolves
        // last-wins from -this-unit-id (UnitPaths.resolveThisUnitId).
        String unit = UnitPaths.resolveThisUnitId(List.of(argv));
        System.out.println(" [(\"LibDir\",\"" + infoEscape(libdir()) + "\")");
        System.out.println(
            " ,(\"Project Unit Id\",\""
                + infoEscape(unit == null ? "ghc-9.14.1" : unit)
                + "\")");
        System.out.println(" ,(\"Project version\",\"9.14.1\")");
        System.out.println(" ]");
        return 0;
      } else if (argv[i].equals("-this-unit-id")) {
        // w277-s4c: separate spelling consumes its value here (the
        // value itself is resolved for --info by UnitPaths); a trailing
        // bare spelling carries no value and rides past.
        if (i + 1 < argv.length) {
          i++;
        }
      } else if ("-this-unit-id".equals(UnitPaths.prefixFlag(argv[i]))) {
        // w277-s4c: joined/= spellings ride whole (value resolved for
        // --info by UnitPaths); never a bogus document operand.
      } else if (argv[i].equals("--help")) {
        // W275: --help is this internal compiler's own usage lane
        // (stdout, exit 0), never GHC's unrecognised-flag banner.
        System.out.println(
            "usage: ghcjvm.compiler.Main [--help] [--require-entry] [--check-prim-bounds]"
                + " [--opt-jstg[=SPEC]] [--emit-opt-jstg=DIR]"
                + " [--stats-json=FILE] [--cp CP] [--link-mode=aot|cas-condy] [--cas-dir=DIR]"
                + " [--ref-doc REF.jstg.json...] --jar OUT.jar DOC.jstg.json...");
        return 0;
      } else if (argv[i].equals("--jar")) {
        // W275: a trailing known value flag names its missing value
        // on this compiler's own usage banner (exit 2), never the
        // unrecognised-flag banner for a flag that exists.
        return usage("--jar needs a file");
      } else if (argv[i].equals("--boot-docs")) {
        return usage("--boot-docs needs a directory");
      } else if (argv[i].equals("--ref-doc")) {
        return usage("--ref-doc needs a file");
      } else if (argv[i].equals("--cp")) {
        return usage("--cp needs a value");
      } else if (argv[i].equals("--cas-dir")) {
        return usage("--cas-dir needs a directory");
      } else if (argv[i].startsWith("--")) {
        return unknownFlag(argv[i]);
      } else if (argv[i].startsWith("-") && argv[i].length() > 1) {
        // W272: single-dash unknowns earn GHC's unrecognised-flag
        // banner (exit 1) like the -- shapes above, never this
        // driver's usage banner via a bogus document path; a lone
        // "-" still rides as a document operand.
        return unknownFlag(argv[i]);
      } else {
        docs.add(Path.of(argv[i]));
      }
    }
    if (jar == null || docs.isEmpty()) {
      return usage("--jar and at least one document are required");
    }
    // Slice 2 (ADR 0031): cas-condy populates the content-addressed store in
    // addition to the identical JAR; it needs an explicit store directory.
    if (linkMode.equals("cas-condy") && casDir == null) {
      return usage("--link-mode=cas-condy needs --cas-dir <DIR>");
    }
    if (casDir != null && linkMode.equals("aot")) {
      return usage("--cas-dir needs --link-mode=cas-condy");
    }
    if (recordTargets != null) {
      String collision = findRecordCollision(jar, docs, bootDirs, refDocs, recordTargets);
      if (collision != null) {
        return usage(collision);
      }
    }
    if (statsJson != null) {
      String collision = findRecordCollision(jar, docs, bootDirs, refDocs, statsJson);
      if (collision != null) {
        return usage(collision);
      }
    }
    OptSettings opt = new OptSettings(optSpec, emitDir, statsJson, base.lint, base.bootLint);
    StatsCollector stats = statsJson == null ? null : new StatsCollector();
    try {
      CompileOutcome result =
          compileFull(docs, bootDirs, refDocs, cpEntries, trace, requireEntry, recordTargets, opt, stats);
      if (checkPrimBounds) {
        // The prim-bounds marker is package-time metadata, not compiled
        // output: it rides the program JAR only on this flagged lane and
        // is preserved verbatim by executable assembly. Unflagged lanes
        // keep no such entry.
        result.entries.put(CHECK_PRIM_BOUNDS_MARKER, checkPrimBoundsMarkerBytes());
      }
      Phase writing = trace == null ? null : trace.begin("write-jar", identity(jar), 0);
      try {
        writeJar(jar, result.entries);
      } finally {
        end(writing);
      }
      // See Note [Multi-module Linking progress]: the JAR write is this
      // lane's link step, so the stock final progress line follows it.
      if (verbosity >= 1 && docs.size() >= 2) {
        System.err.println(linkingProgressLine(docs.size(), jar.toString()));
      }
      // The target record publishes only FULL compiler success including
      // the JAR write: a writeJar failure publishes no record even though
      // compilation itself succeeded.
      if (recordTargets != null && result.entryModule != null) {
        writeTargetRecord(recordTargets, result.entryModule, result.targetRows, result.docBytes);
      }
      // Wave 28B Gate-1: the stats receipt publishes alongside the JAR on
      // full success only, and never as a JAR entry (Rule 1: the --jar
      // entry set is untouched by the optimizer seam).
      if (statsJson != null && stats != null) {
        Path parent = statsJson.toAbsolutePath().getParent();
        if (parent != null) {
          Files.createDirectories(parent);
        }
        Files.writeString(statsJson, stats.renderJson(), StandardCharsets.UTF_8);
      }
      // Slice 2 (ADR 0031): cas-condy populates the content-addressed store
      // after the identical JAR write. The JAR path above is untouched by the
      // mode flag, so --link-mode=aot and --link-mode=cas-condy emit
      // byte-identical JARs for identical inputs.
      if (linkMode.equals("cas-condy")) {
        populateCasStore(bootDirs, docs, casDir, opt);
      }
      return 0;
    } catch (Json.Refused | Codegen.Failure | Admission.Inconsistent e) {
      System.err.println("ghc-jvm-compiler: " + e.getMessage());
      return 3;
    } catch (IllegalArgumentException e) {
      return usage(String.valueOf(e.getMessage()));
    } catch (IOException e) {
      System.err.println("ghc-jvm-compiler: " + e);
      return 4;
    } catch (StackOverflowError e) {
      // The reader and the passes recurse on expression depth (review AC13, F5).
      System.err.println("ghc-jvm-compiler: " + TOO_DEEP);
      return 3;
    }
  }

  // Note [W270 GHC-shaped unknown-flag refusals]: GHC reports flags
  // absent from its table as `ghc: unrecognised flag: X` plus the
  // Usage trailer, exit 1 (see SourceDriver.unknownFlagError); every
  // other Main refusal keeps the usage() banner below, exit 2.
  // W274: single-dash -O/-v/-j suffixes GHC parses as OptIntSuffix
  // (optional '=', optional '-', digits) earn GHC's own refusal
  // headers instead: a malformed suffix the malformed-integer banner
  // (no blank line), a non-positive -j the Syntax banner. Valid
  // integer suffixes (-O2, -j2) stay unrecognised here: Main owns no
  // such flag; valid -v suffixes are owned per-request (see Note
  // [Per-request verbosity in Main]). Verified against stock ghc 9.14.
  private static int unknownFlag(String flag) {
    String refusal = intSuffixRefusal(flag);
    if (refusal == null) {
      refusal = missingArgumentRefusal(flag);
    }
    if (refusal != null) {
      System.err.println("ghc: on the commandline: " + refusal);
      System.err.println("Usage: For basic information, try the `--help' option.");
      return 1;
    }
    System.err.println("ghc: unrecognised flag: " + flag);
    // W282: stock GHC appends a did-you-mean block for the bare/-=-joined
    // -x spellings and for -show-all-packages (verified against stock
    // ghc 9.14); joined -xhs and every other spelling stay plain.
    if (flag.equals("-x") || flag.startsWith("-x=")) {
      System.err.println("did you mean one of:\n  -D\n  -F\n  -H");
    } else if (flag.equals("-show-all-packages")) {
      System.err.println("did you mean one of:\n  -hide-all-packages");
    }
    System.err.println();
    System.err.println("Usage: For basic information, try the `--help' option.");
    return 1;
  }

  /**
   * GHC OptIntSuffix level for a {@code -v} token (see Note
   * [Per-request verbosity in Main]): bare {@code -v} is level 1, an
   * optional {@code =} and {@code -} precede the digits, zero and
   * negative levels clamp to 0, large levels saturate at 3. Returns
   * -1 when the token is not a well-formed {@code -v} flag, so the
   * caller keeps the unknown-flag refusal for malformed suffixes.
   */
  private static int verbosityLevel(String flag) {
    if (!flag.startsWith("-v")) {
      return -1;
    }
    if (flag.equals("-v")) {
      return 1;
    }
    String rest = flag.substring(2);
    if (rest.startsWith("=")) {
      rest = rest.substring(1);
    }
    boolean negative = rest.startsWith("-");
    if (negative) {
      rest = rest.substring(1);
    }
    if (rest.isEmpty()) {
      return -1;
    }
    int level = 0;
    for (int k = 0; k < rest.length(); k++) {
      char c = rest.charAt(k);
      if (c < '0' || c > '9') {
        return -1;
      }
      level = Math.min(3, level * 10 + (c - '0'));
    }
    return negative ? 0 : level;
  }

  // W280: stock GHC parses -Werror=/-Wwarn=/-Wno-error=/-W= as its
  // payload-taking warning prefixes with an empty payload, answered
  // with the missing-argument banner (no blank line), never the
  // unrecognised banner; -Wfoo=/-Wno-warn= stay unrecognised here.
  private static String missingArgumentRefusal(String flag) {
    if (flag.equals("-W=") || flag.equals("-Werror=") || flag.equals("-Wwarn=")
        || flag.equals("-Wno-error=")) {
      return "missing argument for flag: " + flag;
    }
    return null;
  }

  // Stock-GHC refusal wording for a malformed/non-positive -O/-v/-j
  // integer suffix, or null for the unrecognised banner (W274 note).
  private static String intSuffixRefusal(String flag) {
    if (flag.length() <= 2 || flag.charAt(0) != '-'
        || (flag.charAt(1) != 'O' && flag.charAt(1) != 'v' && flag.charAt(1) != 'j')) {
      return null;
    }
    String rest = flag.substring(2);
    if (rest.startsWith("=")) {
      rest = rest.substring(1);
    }
    boolean negative = rest.startsWith("-");
    String digits = negative ? rest.substring(1) : rest;
    boolean allDigits = !digits.isEmpty();
    boolean anyNonZero = false;
    for (int k = 0; k < digits.length(); k++) {
      char c = digits.charAt(k);
      if (c < '0' || c > '9') {
        allDigits = false;
        break;
      }
      anyNonZero |= c != '0';
    }
    if (!allDigits) {
      return "malformed integer argument in " + flag;
    }
    if (flag.charAt(1) == 'j' && (negative || !anyNonZero)) {
      return "Syntax: -j[n] where n > 0";
    }
    return null;
  }

  /**
   * Libdir for {@code --print-libdir}/{@code --info} (w277-s4c): the
   * {@code ghcjvm.libdir} system property, else {@code GHC_JVM_LIBDIR},
   * else this class's code-source location, else the working directory.
   */
  static String libdir() {
    String prop = System.getProperty("ghcjvm.libdir");
    if (prop != null && !prop.isEmpty()) {
      return prop;
    }
    String env = System.getenv("GHC_JVM_LIBDIR");
    if (env != null && !env.isEmpty()) {
      return env;
    }
    try {
      var source = Main.class.getProtectionDomain().getCodeSource();
      if (source != null && source.getLocation() != null) {
        return Path.of(source.getLocation().toURI()).toString();
      }
    } catch (Exception ignored) {
      // Fall through to the working directory below.
    }
    return System.getProperty("user.dir", ".");
  }

  /** Minimal escaping for one {@code --info} string value (w277-s4c). */
  private static String infoEscape(String value) {
    return value.replace("\\", "\\\\").replace("\"", "\\\"");
  }

  private static int usage(String message) {
    System.err.println("ghc-jvm-compiler: " + message);
    System.err.println(
        "usage: ghcjvm.compiler.Main [--require-entry] [--check-prim-bounds] [--opt-jstg[=SPEC]] [--emit-opt-jstg=DIR]"
            + " [--stats-json=FILE] [--cp CP] [--link-mode=aot|cas-condy] [--cas-dir=DIR]"
            + " [--ref-doc REF.jstg.json...] --jar OUT.jar DOC.jstg.json...");
    return 2;
  }

  /**
   * Slice 2 (ADR 0031): compile one self-contained SCC mini-{@link Doc} to
   * its JAR entries through the untouched {@code Codegen} path. This is the
   * public seam {@code ghcjvm.compiler.cas} uses: {@code Codegen} stays
   * package-private, and {@code Codegen.Failure} (also package-private) is
   * mapped to {@link Json.Refused} here so callers outside this package can
   * handle it. The single-module program keeps admission semantics identical
   * to full-module compilation.
   */
  public static Map<String, byte[]> compileSccMiniDoc(Doc miniDoc)
      throws IOException, Json.Refused {
    java.util.Objects.requireNonNull(miniDoc, "miniDoc");
    Map<String, Doc> program = new LinkedHashMap<>();
    program.put(miniDoc.module(), miniDoc);
    return compileSccMiniDocs(program).get(miniDoc.module());
  }

  /**
   * Slice 2 (ADR 0031): compile a family of SCC mini-{@link Doc}s against one
   * shared admission program, returning per-module JAR entries. Cross-SCC
   * references resolve as ordinary cross-module imports (admitted, never
   * refused), so every SCC emits its faithful code plus the import linkage
   * the weaver then re-roots to {@code CasLinkBootstrap}. Additive seam:
   * {@code Codegen} itself is untouched.
   */
  public static Map<String, Map<String, byte[]>> compileSccMiniDocs(
      Map<String, Doc> program) throws IOException, Json.Refused {
    java.util.Objects.requireNonNull(program, "program");
    return compileSccMiniDocs(program, program.keySet());
  }

  /**
   * Slice 2 (ADR 0031): admit the whole mini-doc family as one program but
   * run {@code Codegen} for {@code targets} only. Incremental links admit
   * recompiled SCCs against the full family (hits included), so a
   * downstream mutation still resolves its unchanged dependencies; cache hits
   * skip {@code Codegen} completely.
   */
  public static Map<String, Map<String, byte[]>> compileSccMiniDocs(
      Map<String, Doc> program, java.util.Set<String> targets)
      throws IOException, Json.Refused {
    java.util.Objects.requireNonNull(program, "program");
    java.util.Objects.requireNonNull(targets, "targets");
    Admission admission;
    try {
      admission = Admission.forFrozenProgram(new LinkedHashMap<>(program));
    } catch (Admission.Inconsistent e) {
      throw new Json.Refused("cas scc program: " + e.getMessage());
    }
    Map<String, Map<String, byte[]>> out = new LinkedHashMap<>();
    for (Doc miniDoc : program.values()) {
      if (!targets.contains(miniDoc.module())) {
        continue;
      }
      try {
        out.put(miniDoc.module(),
            compileModule(admission, miniDoc, null, null, null, null, null, null));
      } catch (Codegen.Failure f) {
        throw new Json.Refused("cas scc " + miniDoc.module() + ": " + f.getMessage());
      }
    }
    return out;
  }

  /**
   * Slice 2 (ADR 0031): populate the content-addressed store for
   * {@code --link-mode=cas-condy} after the identical JAR write. Reads the
   * same boot plus user documents through the same {@code JstgOpt} seam as
   * compilation, then links each document per-SCC into {@code casDir}.
   * Linking is per document: cross-document references carry no DepSlot and
   * refuse admission in the mini-doc loudly but non-fatally (the identical
   * JAR path is unaffected); single-document candidate families link fully.
   */
  static void populateCasStore(
      List<Path> bootDirs, List<Path> docs, Path casDir, OptSettings opt)
      throws IOException, Json.Refused {
    CasStore store = CasStore.at(casDir);
    List<Path> all = new ArrayList<>();
    for (Path bootDir : bootDirs) {
      try (var stream = Files.list(bootDir)) {
        // B3 Compiler Support Perf: indexed gather plus one sort, no
        // per-entry lambda, predicate, or sorted-stream pipeline.
        List<Path> listed = new ArrayList<>();
        for (Path p : (Iterable<Path>) stream::iterator) {
          if (p.getFileName().toString().endsWith(".jstg.json")) {
            listed.add(p);
          }
        }
        listed.sort(null);
        all.addAll(listed);
      }
    }
    all.addAll(docs);
    OptCtx ctx = opt == null ? new OptCtx(false, 4) : opt.newCtx();
    String spec = opt == null ? "default" : opt.spec;
    for (Path p : all) {
      Doc d = Reader.read(Files.readAllBytes(p));
      try {
        d = JstgOpt.run(d, spec, ctx);
      } catch (RuntimeException e) {
        throw new Json.Refused(p.getFileName() + ": opt " + spec + " refused: " + e.getMessage());
      }
      try {
        CasCondyEmitter.linkDoc(d, store);
      } catch (IOException e) {
        throw new Json.Refused(p.getFileName() + ": cas link failed: " + e.getMessage());
      }
    }
  }

  /** Compile documents to JAR entries: entry name to bytes. */
  static Map<String, byte[]> compile(List<Path> paths) throws IOException, Json.Refused, Codegen.Failure {
    return compile(paths, List.of());
  }

  /**
   * Wave 22B: compile documents with an explicit cross-JAR worker classpath
   * (link {@code .link.json} jars or directories, as with {@code --cp}).
   * Callee workers recorded there resolve to static twin targets; anything
   * else keeps the {@code ImportBootstrap} fallback.
   */
  static Map<String, byte[]> compile(List<Path> paths, List<Path> cpEntries)
      throws IOException, Json.Refused, Codegen.Failure {
    return compileFull(paths, List.of(), List.of(), cpEntries, null, false, null,
        OptSettings.current(), null).entries;
  }

  private static Map<String, byte[]> compile(
      List<Path> paths, Trace trace, boolean requireEntry, Path recordTargets)
      throws IOException, Json.Refused, Codegen.Failure {
    return compileFull(paths, trace, requireEntry, recordTargets,
        OptSettings.current(), null).entries;
  }

  /** Full compilation result: JAR entries plus plan-target record inputs. */
  static final class CompileOutcome {
    final Map<String, byte[]> entries;
    final String entryModule;
    final Map<String, List<Map<String, Object>>> targetRows;
    final Map<String, byte[]> docBytes;

    CompileOutcome(
        Map<String, byte[]> entries, String entryModule,
        Map<String, List<Map<String, Object>>> targetRows, Map<String, byte[]> docBytes) {
      this.entries = entries;
      this.entryModule = entryModule;
      this.targetRows = targetRows;
      this.docBytes = docBytes;
    }
  }

  private static CompileOutcome compileFull(
      List<Path> paths, Trace trace, boolean requireEntry, Path recordTargets,
      OptSettings opt, StatsCollector stats)
      throws IOException, Json.Refused, Codegen.Failure {
    return compileFull(paths, List.of(), List.of(), List.of(), trace, requireEntry, recordTargets,
        opt, stats);
  }

  private static CompileOutcome compileFull(
      List<Path> paths, List<Path> bootDirs, Trace trace, boolean requireEntry, Path recordTargets,
      OptSettings opt, StatsCollector stats)
      throws IOException, Json.Refused, Codegen.Failure {
    return compileFull(paths, bootDirs, List.of(), List.of(), trace, requireEntry, recordTargets,
        opt, stats);
  }

  private static CompileOutcome compileFull(
      List<Path> paths, List<Path> bootDirs, List<Path> refDocs, List<Path> cpEntries, Trace trace,
      boolean requireEntry, Path recordTargets, OptSettings opt, StatsCollector stats)
      throws IOException, Json.Refused, Codegen.Failure {
    Phase compiling = trace == null ? null : trace.begin("compile", "program", 0);
    try {
      return compileProgram(paths, bootDirs, refDocs, cpEntries, trace, requireEntry,
          recordTargets, opt, stats);
    } finally {
      end(compiling);
    }
  }

  private static CompileOutcome compileProgram(
      List<Path> paths, List<Path> bootDirs, List<Path> refDocs, List<Path> cpEntries, Trace trace,
      boolean requireEntry, Path recordTargets, OptSettings opt, StatsCollector stats)
      throws IOException, Json.Refused, Codegen.Failure {
    if (opt == null) {
      opt = OptSettings.current();
    }
    // Wave 22B: resolve the cross-JAR static worker index before emitting
    // any module: explicit --cp entries first, then the default stored
    // boot links when present. Unresolved callees keep ImportBootstrap.
    List<Path> workerCp = new ArrayList<>(cpEntries == null ? List.of() : cpEntries);
    Path storedLinks = Path.of(System.getProperty("user.dir", "."))
        .resolve(".build").resolve("boot-archive").resolve("boot-links-stored.jar");
    if (Files.isRegularFile(storedLinks) && !workerCp.contains(storedLinks)) {
      workerCp.add(storedLinks);
    }
    Codegen.CrossJarWorkers.setActive(Codegen.CrossJarWorkers.indexOf(workerCp));
    Map<String, Doc> program = new LinkedHashMap<>();
    // Note [Parallel boot intake]
    // ~~~~~~~~~~~~~~~~~~~~~~~~~~~
    // The boot lane formerly read, hashed, parsed, and optimized the
    // ~207 snapshot documents strictly one at a time on the calling
    // thread, so a cold compile (first sighting in this JVM, where both
    // memos miss) paid the full sequential intake while the positional
    // pipeline below already fans out over {@code modulePool}. Each
    // boot document's read/parse/optimize product depends only on its
    // own bytes and the shared content-keyed memos (single-flighted per
    // key in DocMemo), so the products are now computed concurrently
    // and merged here strictly in boot-dir then sorted-path order:
    // duplicate-module precedence and the first refusal (parse refusal
    // unwrapped exactly as the sequential loop propagated it, optimizer
    // refusal filename-wrapped, IllegalArgumentException usage errors
    // unwrapped) are identical to the sequential loop this replaces.
    List<Path> bootFilesAll = new ArrayList<>();
    for (Path bootDir : bootDirs) {
      // D-121: a --boot-docs path that is not an existing directory refuses.
      if (!Files.isDirectory(bootDir)) {
        throw new Json.Refused("--boot-docs path is not a directory: " + bootDir);
      }
      // Indexed gather plus one sort (the populateCasStore shape): no
      // per-entry lambda, predicate, or sorted-stream pipeline.
      List<Path> listed = new ArrayList<>();
      try (var stream = Files.list(bootDir)) {
        for (Path p : (Iterable<Path>) stream::iterator) {
          if (p.getFileName().toString().endsWith(".jstg.json")) {
            listed.add(p);
          }
        }
      }
      listed.sort(null);
      bootFilesAll.addAll(listed);
    }
    if (!bootFilesAll.isEmpty()) {
      final OptSettings bootSettings = opt;
      ExecutorService bootPool = modulePool(bootFilesAll.size());
      try {
        List<Future<Doc>> bootFutures = new ArrayList<>(bootFilesAll.size());
        for (Path bp : bootFilesAll) {
          bootFutures.add(bootPool.submit(() -> prepareBootDoc(bp, bootSettings)));
        }
        for (int i = 0; i < bootFilesAll.size(); i++) {
          Path bp = bootFilesAll.get(i);
          Doc bd;
          try {
            bd = bootFutures.get(i).get();
          } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            throw new Json.Refused(bp.getFileName() + ": interrupted while reading boot documents");
          } catch (ExecutionException e) {
            Throwable cause = e.getCause();
            if (cause instanceof IOException ioe) {
              throw ioe;
            }
            if (cause instanceof Json.Refused refused) {
              throw refused;
            }
            if (cause instanceof RuntimeException re) {
              throw re;
            }
            if (cause instanceof Error err) {
              throw err;
            }
            throw new Json.Refused(bp.getFileName() + ": " + cause);
          }
          // D-121: duplicate boot modules refuse; boot modules occupy the program.
          if (program.containsKey(bd.module())) {
            throw new Json.Refused(bp.getFileName() + ": module " + bd.module() + " given twice");
          }
          program.put(bd.module(), bd);
        }
      } finally {
        bootPool.shutdownNow();
      }
    }
    // FIX-CLI3-1SEC-C: reference-only documents for the compile-only
    // lane. They join the program for cross-module resolution,
    // Admission, and agree, but need neither JstgOpt (every pass
    // preserves the cross-module surface Admission and agree read)
    // nor Codegen (they are never emitted, and never join userProgram).
    // Only the references the program can observe are loaded (see Note
    // [Reference documents close transitively] in loadReferenceDocs):
    // parsing the 207 boot-snapshot documents is milliseconds, while
    // optimizing all of them cost ~19s of the -c wall time for symbols
    // the user module never references. The merge below is strictly
    // sequential in argv order, so duplicate/refusal precedence among
    // the loaded documents is identical to loading them one by one.
    //
    // The raw user documents are read here (exactly the same bytes,
    // parser, and refusal attribution as the compile loop below)
    // purely to seed the referenced-module set; a reference no loaded
    // document names is exactly like an absent one, and absent modules
    // already fail closed downstream. The exact bytes, content hash,
    // and parsed document are retained per positional slot and handed
    // to prepareOne below, so the compile loop pays no second file
    // read, hash pass, or memo probe for these documents (the former
    // re-read shared only the parse memo and still repaid the read and
    // the hash of every user document on the reference lane).
    List<Doc> freshDocs;
    List<byte[]> freshBytes = null;
    List<String> freshHashes = null;
    if (refDocs == null || refDocs.isEmpty()) {
      freshDocs = List.of();
    } else {
      freshDocs = new ArrayList<>(paths.size());
      freshBytes = new ArrayList<>(paths.size());
      freshHashes = new ArrayList<>(paths.size());
      for (Path p : paths) {
        try {
          byte[] fresh = Files.readAllBytes(p);
          String freshHash = DocMemo.hashOf(fresh);
          freshDocs.add(DocMemo.parse(fresh, freshHash));
          freshBytes.add(fresh);
          freshHashes.add(freshHash);
        } catch (Json.Refused e) {
          throw new Json.Refused(p.getFileName() + ": " + e.getMessage());
        } catch (StackOverflowError e) {
          throw new Json.Refused(p.getFileName() + ": " + TOO_DEEP);
        }
      }
    }
    Map<Path, Doc> loadedRefs = loadReferenceDocs(
        refDocs == null ? List.of() : refDocs, freshDocs);
    for (Map.Entry<Path, Doc> entry : loadedRefs.entrySet()) {
      Doc rd = entry.getValue();
      Path rp = entry.getKey();
      // D-121: a reference document collides like any program module.
      if (program.containsKey(rd.module())) {
        throw new Json.Refused(rp.getFileName() + ": module " + rd.module() + " given twice");
      }
      program.put(rd.module(), rd);
    }
    // See Note [Link-lane reachable emission]: the advisory emission
    // plan over the positional documents. Null keeps the exact legacy
    // behavior (every positional document is optimized and emitted in
    // full) on every lane.
    final LinkClosure linkClosure =
        requireEntry ? planLinkClosure(paths, bootDirs) : null;
    final Set<String> emitModules =
        linkClosure == null ? null : linkClosure.emitModules;
    final Set<String> reachableBinders =
        linkClosure == null ? null : linkClosure.reachableBinders;
    Map<String, Doc> userProgram = new LinkedHashMap<>();
    Map<String, Path> docPaths = new LinkedHashMap<>();
    Map<String, byte[]> docBytes = new LinkedHashMap<>();
    Map<String, OptCtx> optCtxByModule = new LinkedHashMap<>();
    // See Note [Parallel module pipeline]: the read/parse/prune/opt
    // product per positional document is computed concurrently, then
    // merged here strictly in argv order, so duplicate precedence, map
    // contents, sidecars, and the first refusal are identical to the
    // sequential loop this replaces.
    final OptSettings settings = opt;
    final boolean useMemo = stats == null && reachableBinders == null;
    List<Future<PreparedDoc>> preparedFutures = new ArrayList<>(paths.size());
    ExecutorService preparePool = modulePool(paths.size());
    try {
      for (int i = 0; i < paths.size(); i++) {
        final Path p = paths.get(i);
        // Per-slot pre-read products (see the freshDocs seeding above):
        // null on lanes without reference documents, where prepareOne
        // performs its own read/hash/parse exactly as before.
        final byte[] preBytes = freshBytes == null ? null : freshBytes.get(i);
        final String preHash = freshHashes == null ? null : freshHashes.get(i);
        final Doc preParsed = freshDocs.isEmpty() ? null : freshDocs.get(i);
        preparedFutures.add(preparePool.submit(
            () -> prepareOne(p, trace, settings, emitModules, reachableBinders, useMemo,
                preBytes, preHash, preParsed)));
      }
      for (int i = 0; i < paths.size(); i++) {
        Path p = paths.get(i);
        PreparedDoc prepared;
        try {
          prepared = preparedFutures.get(i).get();
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
          throw new Json.Refused(p.getFileName() + ": interrupted while reading documents");
        } catch (ExecutionException e) {
          Throwable cause = e.getCause();
          if (cause instanceof IOException ioe) {
            throw ioe;
          }
          if (cause instanceof Json.Refused refused) {
            throw refused;
          }
          if (cause instanceof RuntimeException re) {
            throw re;
          }
          if (cause instanceof Error err) {
            throw err;
          }
          throw new Json.Refused(p.getFileName() + ": " + cause);
        }
        Doc d = prepared.doc;
        // D-121: a user document collides with any existing boot/user module.
        if (userProgram.put(d.module(), d) != null || program.containsKey(d.module())) {
          throw new Json.Refused(p.getFileName() + ": module " + d.module() + " given twice");
        }
        program.put(d.module(), d);
        docPaths.put(d.module(), p);
        docBytes.put(d.module(), prepared.bytes);
        if (prepared.emit) {
          optCtxByModule.put(d.module(), prepared.optCtx);
        }
        // Wave 28B: optional optimized-Doc sidecar, outside the --jar.
        // See Note [Link-lane reachable emission]: documents outside the
        // closure are never optimized, so they write no ".opt." sidecar.
        if (settings.emitDir != null && prepared.emit) {
          try {
            Files.createDirectories(settings.emitDir);
            Files.write(settings.emitDir.resolve(d.module() + ".opt.jstg.json"),
                Writer.write(d).getBytes(StandardCharsets.UTF_8));
          } catch (IOException e) {
            throw new Json.Refused(p.getFileName() + ": cannot write --emit-opt-jstg (" + e + ")");
          }
        }
      }
    } finally {
      preparePool.shutdownNow();
    }
    Admission admission;
    Phase admitting = trace == null ? null : trace.begin("admission", "program", 0);
    try {
      admission = Admission.forFrozenProgram(program);
    } finally {
      end(admitting);
    }
    Map<String, byte[]> entries = new TreeMap<>();
    Map<String, List<Map<String, Object>>> targetRows = new TreeMap<>();
    // See Note [Parallel module pipeline]: one module's admission and
    // emission is independent of every other module's once the frozen
    // program exists, so modules compile concurrently while the merge
    // below stays strictly in program order: duplicate/coexistence
    // precedence, diagnostics order, stats, and the first refusal are
    // identical to the sequential loop this replaces.
    List<Doc> emitDocs = new ArrayList<>();
    for (Doc d : userProgram.values()) {
      // See Note [Link-lane reachable emission]: documents outside the
      // closure are resolution-only (parsed, admitted, agreed) and
      // contribute no classes.
      if (emitModules == null || emitModules.contains(d.module())) {
        emitDocs.add(d);
      }
    }
    // See Note [Emitted-here callees skip the stored static index] in
    // Codegen: the reachable-emission plan renumbers kept blocks, so a
    // caller emitted here must resolve an in-program callee by symbol
    // rather than through the stored pre-pruning index. Lanes without a
    // plan carry no set and resolve exactly as before.
    if (linkClosure != null) {
      Set<String> emittedHere = new LinkedHashSet<>();
      for (Doc d : emitDocs) {
        emittedHere.add(d.module());
      }
      admission = admission.withEmittedModules(emittedHere);
    }
    final Admission frozenAdmission = admission;
    final boolean collectRows = recordTargets != null;
    final boolean collectStats = stats != null;
    List<Future<ModuleOutcome>> emitFutures = new ArrayList<>(emitDocs.size());
    ExecutorService emitPool = modulePool(emitDocs.size());
    try {
      for (Doc d : emitDocs) {
        final Path docPath = docPaths.get(d.module());
        final byte[] moduleBytes = docBytes.get(d.module());
        final OptCtx moduleCtx = optCtxByModule.get(d.module());
        emitFutures.add(emitPool.submit(
            () -> emitOne(frozenAdmission, d, trace, docPath, moduleBytes,
                moduleCtx, collectRows, collectStats)));
      }
      for (int i = 0; i < emitDocs.size(); i++) {
        Doc d = emitDocs.get(i);
        ModuleOutcome outcome;
        try {
          try {
            outcome = emitFutures.get(i).get();
          } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            throw new Json.Refused(d.module() + ": interrupted while emitting modules");
          } catch (ExecutionException e) {
            Throwable cause = e.getCause();
            if (cause instanceof Json.Refused refused) {
              throw refused;
            }
            if (cause instanceof Codegen.Failure failure) {
              throw failure;
            }
            if (cause instanceof RuntimeException re) {
              throw re;
            }
            if (cause instanceof Error err) {
              throw err;
            }
            throw new Json.Refused(d.module() + ": " + cause);
          }
          for (String diagnostic : outcome.diagnostics) {
            System.err.println(diagnostic);
          }
          // Raw unit/module spellings can share a class path even when their
          // module names differ (u/A:B and u:A.B). Refuse before merging bytes.
          Phase merging = trace == null ? null : trace.begin("entry-merge", identity(d), 0);
          try {
            for (String name : outcome.entries.keySet()) {
              if (entries.containsKey(name)) {
                throw new Json.Refused(d.module() + ": duplicate emitted entry " + name);
              }
            }
            boolean collectionPresent = entries.containsKey(PlanCollectionBridge.PLAN_PATH)
                || outcome.entries.containsKey(PlanCollectionBridge.PLAN_PATH);
            boolean singlePresent = entries.containsKey(PlanBridge.PLAN_PATH)
                || outcome.entries.containsKey(PlanBridge.PLAN_PATH);
            if (collectionPresent && singlePresent) {
              throw new Json.Refused(d.module() + ": single and collection plan resources cannot coexist");
            }
            entries.putAll(outcome.entries);
          } finally {
            end(merging);
          }
          if (outcome.rows != null) {
            targetRows.put(d.module(), outcome.rows);
          }
          if (collectStats) {
            stats.recordModule(d.module(), outcome.statsCtx, outcome.workerCounts);
          }
        } catch (StackOverflowError e) {
          // Admission and code generation recurse on expression depth: name the module.
          throw new Json.Refused(d.module() + ": " + TOO_DEEP);
        }
      }
    } finally {
      emitPool.shutdownNow();
    }
    Phase agreement = trace == null ? null : trace.begin("agree", "program", 0);
    try {
      agree(program);
    } finally {
      end(agreement);
    }
    Phase entry = trace == null ? null : trace.begin("entry-record", "program", 0);
    String entryModule;
    try {
      entryModule = recordEntry(userProgram, admission, entries, requireEntry);
    } finally {
      end(entry);
    }
    return new CompileOutcome(entries, entryModule, targetRows, docBytes);
  }

  /**
   * Modules one fresh user document can observe: its same-unit interface
   * imports plus every module named by any identity anywhere in the
   * document (binders, free variables, call/constructor/operation
   * references, case scrutinee and alternative binders, the result
   * type constructor of tag-to-enum operations, and the constructor,
   * type-constructor, and external tables). Scope is ignored on purpose:
   * over-approximating only loads documents the unfiltered loader also
   * loaded, while under-approximating would drop a resolution the user
   * module needs. The document's own module is never included.
   */
  static Set<String> referencedModules(Doc doc) {
    return referencedModules(doc, true);
  }

  /**
   * The operation references one document can observe: the same walk
   * as {@link #referencedModules} without the interface imports.
   * Imports are compile-time instance scope (the frontend already
   * materialized every needed dictionary as a body reference), so the
   * emission closure follows bodies only; the three backstop modules
   * cover the implicit Codegen references instead.
   */
  static Set<String> referencedBodies(Doc doc) {
    return referencedModules(doc, false);
  }

  static Set<String> referencedModules(Doc doc, boolean includeImports) {
    Set<String> out = new LinkedHashSet<>();
    if (includeImports) {
      out.addAll(doc.iface().imports().keySet());
    }
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          bindModules(b, out);
        }
      } else if (item instanceof StringItem s) {
        identModule(s.binder().id(), out);
      }
    }
    for (Jstg.Constructor c : doc.constructors().values()) {
      identModule(c.id(), out);
      identModule(c.tycon(), out);
    }
    for (Jstg.TyConEntry t : doc.tycons().values()) {
      identModule(t.id(), out);
      for (Jstg.Ident c : t.constructors()) {
        identModule(c, out);
      }
    }
    for (Jstg.External e : doc.externals().values()) {
      identModule(e.id(), out);
    }
    out.remove(doc.module());
    return out;
  }

  private static void identModule(Jstg.Ident id, Set<String> out) {
    if (id != null && id.module() != null) {
      out.add(id.module());
    }
  }

  private static void bindModules(Bind b, Set<String> out) {
    identModule(b.binder().id(), out);
    if (b.rhs() instanceof Jstg.Closure c) {
      for (Jstg.Ident f : c.free()) {
        identModule(f, out);
      }
      for (Jstg.Binder a : c.args()) {
        identModule(a.id(), out);
      }
      exprModules(c.body(), out);
    } else if (b.rhs() instanceof Jstg.ConRhs c) {
      identModule(c.con(), out);
      for (Jstg.Arg a : c.args()) {
        argModules(a, out);
      }
    }
  }

  private static void argModules(Jstg.Arg a, Set<String> out) {
    if (a instanceof Jstg.VarArg v) {
      identModule(v.id(), out);
    }
  }

  private static void exprModules(Jstg.Expr e, Set<String> out) {
    switch (e) {
      case Jstg.App app -> {
        identModule(app.fun(), out);
        for (Jstg.Arg a : app.args()) {
          argModules(a, out);
        }
      }
      case Jstg.LitE ignored -> {}
      case Jstg.ConE con -> {
        identModule(con.con(), out);
        for (Jstg.Arg a : con.args()) {
          argModules(a, out);
        }
      }
      case Jstg.OpE op -> {
        for (Jstg.Arg a : op.args()) {
          argModules(a, out);
        }
        identModule(op.resultTycon(), out);
      }
      case Jstg.CaseE c -> {
        exprModules(c.scrut(), out);
        identModule(c.binder().id(), out);
        if (c.altType() != null) {
          identModule(c.altType().tycon(), out);
        }
        for (Jstg.Alt a : c.alts()) {
          identModule(a.con(), out);
          for (Jstg.Binder b : a.binders()) {
            identModule(b.id(), out);
          }
          exprModules(a.rhs(), out);
        }
      }
      case Jstg.LetE l -> {
        for (Jstg.Bind b : l.binds()) {
          bindModules(b, out);
        }
        exprModules(l.body(), out);
      }
      case Jstg.TickE t -> exprModules(t.body(), out);
    }
  }

  /** A filename shaped like {@code <Module>.jstg.json} declares that module. */
  static final Pattern REF_MODULE_RE =
      Pattern.compile("[A-Z][A-Za-z0-9_']*(\\.[A-Z][A-Za-z0-9_']*)*\\.jstg\\.json");

  /**
   * The module a reference filename stands for, or null when the filename
   * is not shaped like {@code <Module>.jstg.json}. A null (custom test
   * filename) always loads: it cannot be attributed to any one module, so
   * filtering it out could drop a resolution the user module needs.
   */
  static String refModuleName(Path rp) {
    String file = rp.getFileName().toString();
    if (!REF_MODULE_RE.matcher(file).matches()) {
      return null;
    }
    return file.substring(0, file.length() - ".jstg.json".length());
  }

  /**
   * Note [Reference documents close transitively]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A reference document's own bindings are admitted against the program,
   * so every module a loaded reference document names must itself be in
   * the program: the link-time references of intermediate boot documents
   * live in linked objects exactly like the user documents' do. Loading
   * only the modules the fresh documents name directly drops transitively
   * needed boot documents, and the dropped modules' dependents then
   * refuse with "not in the program" at admission (surfacing at packaging
   * as "link refused: reachable binding ... is refused"), even though the
   * defining documents were passed on the command line. The needed set
   * therefore closes transitively: the fresh documents seed it (see
   * {@link #referencedModules}), every newly loaded reference document
   * extends it with its own references, and selection repeats until no
   * unloaded reference document is named anymore. The closure only ever
   * adds documents the program can observe through named references, so
   * genuinely unreferenced documents still never load, genuinely missing
   * modules still refuse downstream exactly as before, and the fixpoint
   * terminates (the needed set grows monotonically over the finite
   * reference list; every round loads at least one new document).
   *
   * <p>Load reference-only documents with a bounded fork-join: each
   * selected document is read independently (fresh {@link Doc} per task;
   * the only shared state is the {@code ConcurrentHashMap}-backed intake
   * registry keyed per document, plus thread-safe reference-queue
   * drains). Documents whose filename is not shaped like
   * {@code <Module>.jstg.json} always load (see {@link #refModuleName}),
   * so custom test filenames keep working. The returned map follows argv
   * order exactly, and the caller merges sequentially, so
   * duplicate/refusal precedence among the loaded documents is identical
   * to sequential loading: the first failure in argv order wins, carrying
   * its filename.
   *
   * <p>Reference documents are parsed but never optimized: every
   * {@code JstgOpt} pass preserves the cross-module surface
   * {@code Admission} and {@code agree} read (binder identities and reps,
   * closure update/args shapes, constructor/tycon/external tables, and
   * the interface fingerprint), so the unoptimized document admits and
   * agrees exactly like the optimized one, at a fraction of the cost.
   *
   * <p>The pool is bounded by the available processors (which honors
   * the build lease's {@code -XX:ActiveProcessorCount=4} inside the
   * pipeline) and by the selected reference count; threads are daemons
   * and the pool is shut down before returning either way.
   */
  static Map<Path, Doc> loadReferenceDocs(List<Path> refs, List<Doc> freshDocs)
      throws IOException, Json.Refused {
    if (refs.isEmpty()) {
      return Map.of();
    }
    Set<String> needed = new LinkedHashSet<>();
    for (Doc d : freshDocs) {
      needed.addAll(referencedModules(d));
    }
    // GHC.Internal.Prim/Types/Base backstop implicit Codegen references;
    // harmless when the snapshot carries no such file, converging to the
    // unfiltered loader whenever it does.
    needed.add("GHC.Internal.Prim");
    needed.add("GHC.Internal.Types");
    needed.add("GHC.Internal.Base");
    // See Note [Reference documents close transitively]: one selection
    // round per fixpoint step; every round loads at least one new
    // document, so the loop terminates over the finite reference list.
    Map<Path, Doc> parsed = new LinkedHashMap<>();
    List<Path> pending = new ArrayList<>(refs);
    while (true) {
      List<Path> wanted = new ArrayList<>(pending.size());
      for (Path rp : pending) {
        String module = refModuleName(rp);
        if (module == null || needed.contains(module)) {
          wanted.add(rp);
        }
      }
      if (wanted.isEmpty()) {
        break;
      }
      Map<Path, Doc> round = loadReferencePaths(wanted);
      for (Map.Entry<Path, Doc> entry : round.entrySet()) {
        parsed.put(entry.getKey(), entry.getValue());
        needed.addAll(referencedModules(entry.getValue()));
      }
      pending.removeAll(wanted);
    }
    // The caller merges sequentially in map order, so emit in argv order:
    // duplicate/refusal precedence stays identical to sequential loading.
    Map<Path, Doc> out = new LinkedHashMap<>();
    for (Path rp : refs) {
      Doc d = parsed.get(rp);
      if (d != null) {
        out.put(rp, d);
      }
    }
    return out;
  }

  /**
   * Read one fixpoint round of reference documents in parallel, in argv
   * order. The first failure in round argv order wins, carrying its
   * filename, exactly like the former single-round loader.
   */
  private static Map<Path, Doc> loadReferencePaths(List<Path> wanted)
      throws IOException, Json.Refused {
    int threads = Math.min(wanted.size(),
        Math.max(2, Runtime.getRuntime().availableProcessors()));
    ExecutorService pool = Executors.newFixedThreadPool(threads, task -> {
      Thread loader = new Thread(task, "ref-doc-loader");
      loader.setDaemon(true);
      return loader;
    });
    try {
      List<Future<Doc>> futures = new ArrayList<>(wanted.size());
      for (Path rp : wanted) {
        futures.add(pool.submit(() -> loadOneReferenceDoc(rp)));
      }
      Map<Path, Doc> out = new LinkedHashMap<>();
      for (int i = 0; i < wanted.size(); i++) {
        try {
          out.put(wanted.get(i), futures.get(i).get());
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
          throw new Json.Refused(
              wanted.get(i).getFileName() + ": interrupted while loading reference document");
        } catch (ExecutionException e) {
          Throwable cause = e.getCause();
          if (cause instanceof Json.Refused refused) {
            throw refused;
          }
          if (cause instanceof IOException ioe) {
            throw ioe;
          }
          if (cause instanceof RuntimeException re) {
            throw re;
          }
          if (cause instanceof Error err) {
            throw err;
          }
          throw new Json.Refused(wanted.get(i).getFileName() + ": " + cause);
        }
      }
      return out;
    } finally {
      pool.shutdownNow();
    }
  }

  /**
   * Read one reference document without optimizing it. {@code Admission}
   * and {@code agree} only read top-level binder definitions (arities and
   * reps), constructor/tycon/external tables, and module fingerprints —
   * all preserved verbatim by every {@code JstgOpt} pass — and a reference
   * document is never emitted, so its internal bodies need no optimizer
   * treatment. Skipping the passes here is exact and removes ~19s of
   * {@code -c} wall time spent optimizing symbols the user module never
   * references.
   */
  private static Doc loadOneReferenceDoc(Path rp)
      throws IOException, Json.Refused {
    try {
      // See Note [In-process document memo] in DocMemo: reference
      // documents are parsed through the shared memo, so repeated
      // -c builds in this JVM re-hash instead of re-parse them.
      return DocMemo.parse(Files.readAllBytes(rp));
    } catch (Json.Refused e) {
      throw new Json.Refused(rp.getFileName() + ": " + e.getMessage());
    }
  }

  /**
   * Declaring modules of the entry-shaped binders over parsed
   * documents: the same shape {@link #recordEntry} requires (a
   * value-namespace, ord-less {@code :Main.main} binding), without the
   * admission-based runnable check -- over-approximating only adds
   * roots, and entry recording still fails closed downstream on a
   * missing or ambiguous root.
   *
   * <p>Note [Link-lane reachable emission]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The link lane ({@code --require-entry}) used to optimize and emit
   * every positional document, so each executable build recompiled the
   * whole immutable boot snapshot (~207 documents, ~85s at {@code -O0}
   * and ~160s at the default spec against the 30s per-test budget).
   * Only entry-reachable documents can execute, so the lane now emits
   * exactly the reachable closure (see {@link #reachableModules}):
   * every parsed document still joins the program for cross-module
   * resolution, Admission, agree, and entry recording, but documents
   * outside the closure are handled exactly like reference-only
   * documents -- parsed, never optimized, never emitted. Inside the
   * closure, only reachable top-level bindings are kept (see
   * {@link #reachableBinderKeys} and {@link #retainReachableBinders}):
   * constructor, type-constructor, and external tables travel whole,
   * as does every string literal, while dead bindings drop out before
   * optimization.
   *
   * <p>The closure follows the operation references the compile-only
   * lane trusts for reference loading ({@link #referencedBodies} plus
   * the Prim/Types/Base backstop), closed transitively. Interface
   * imports stay out of the transitive walk: they are compile-time
   * instance scope and the frontend already materialized every needed
   * dictionary as a body reference, so following them would drag in
   * the whole re-export world. Scope is ignored on purpose, so the
   * closure can only be larger than the true runtime need, never
   * smaller. The roots are the declaring modules of the entry-shaped
   * binders, plus the declaring modules of the RTS-observed bindings
   * (see {@link #RTS_OBSERVED_ROOTS}): the RTS shutdown flush and
   * the RTS exception CAFs are linked by (module, name) outside any
   * verdict reference, so the verdict walk can never reach them and
   * they must be seeded explicitly. {@code --main-is} keeps working
   * because the root identity fixes {@code :Main} regardless of the
   * declaring module. When no shaped root is found, when the
   * advisory pre-read fails for any reason, or when an entry root
   * itself does not admit over the positional pre-read (a partial
   * program whose boot documents travel as reference-only, as on the
   * bound-archive link lane), the lane keeps the exact legacy
   * behavior (every positional document is optimized and emitted)
   * and entry recording fails closed exactly like before.
   *
   * <p>No argv, flag, or artifact contract changes: the bound-archive
   * link lane is untouched (its boot documents already travel as
   * reference-only and the archive supplies their classes). Emitted
   * classes of a reachable-closed program differ from the full
   * compile's only by dead-binding elimination (fewer top-level
   * bindings, shifted per-module entry labels): every symbolic
   * reference edge of a kept binding resolves exactly as in the full
   * compile, and the loader accepts the closure.
   */
  static Set<String> entryRootModules(Map<String, Doc> program) {
    Set<String> roots = new LinkedHashSet<>();
    for (Doc d : program.values()) {
      for (Item item : d.bindings()) {
        if (!(item instanceof BindGroup g)) {
          continue;
        }
        for (Bind b : g.binds()) {
          Jstg.Ident id = b.binder().id();
          if (id == null || id.module() == null || id.ord() >= 0) {
            continue;
          }
          // See Note [Linker entry roots survive pruning] below (same
          // entry shape as entryRootBinderKeys: the :Main wrapper plus
          // the user-facing Main entry the linker resolves by name).
          boolean entryModule =
              ":Main".equals(id.module()) || "Main".equals(id.module());
          if (!"v".equals(id.ns())
              || !"binding".equals(id.entity())
              || !"main".equals(id.unit())
              || !entryModule
              || !"main".equals(id.name())) {
            continue;
          }
          roots.add(d.module());
        }
      }
    }
    return roots;
  }

  /**
   * Transitive module closure over parsed documents: the roots plus
   * everything they can observe through {@link #referencedModules},
   * seeded with the implicit-Codegen backstop modules (the same three
   * {@link #loadReferenceDocs} always loads). Modules with no parsed
   * document are ignored -- absent modules already fail closed
   * downstream -- so the result only ever selects among documents the
   * legacy loader also owned.
   */
  static Set<String> reachableModules(Map<String, Doc> program, Set<String> roots) {
    Set<String> needed = new LinkedHashSet<>(roots);
    needed.add("GHC.Internal.Prim");
    needed.add("GHC.Internal.Types");
    needed.add("GHC.Internal.Base");
    // See Note [Link-lane reachable emission]: the RTS observes these
    // modules by name outside any verdict reference (the shutdown
    // flush and the exception CAFs in {@link #RTS_OBSERVED_ROOTS}),
    // so they seed the module closure even when no body references
    // them. Absent modules are ignored by the loop below.
    needed.add("GHC.Internal.TopHandler");
    needed.add("GHC.Internal.Exception.Type");
    needed.add("GHC.Internal.Control.Exception.Base");
    needed.add("GHC.Internal.IO.Exception");
    List<String> work = new ArrayList<>(needed);
    while (!work.isEmpty()) {
      String module = work.remove(work.size() - 1);
      Doc d = program.get(module);
      if (d == null) {
        continue;
      }
      for (String ref : referencedBodies(d)) {
        if (!needed.contains(ref) && program.containsKey(ref)) {
          needed.add(ref);
          work.add(ref);
        }
      }
    }
    return needed;
  }

  /**
   * The link-lane emission plan: which modules to emit and which
   * top-level bindings to keep. Both sets derive from the same
   * advisory pre-read; a null plan keeps the exact legacy behavior
   * (every positional document optimized and emitted in full).
   */
  static final class LinkClosure {
    final Set<String> emitModules;
    final Set<String> reachableBinders;

    LinkClosure(Set<String> emitModules, Set<String> reachableBinders) {
      this.emitModules = emitModules;
      this.reachableBinders = reachableBinders;
    }
  }

  /**
   * Advisory pre-read of the positional documents for the link lane:
   * parses every path (no optimization, no program mutation) and
   * returns the reachable emission plan, or null when the lane must
   * keep the exact legacy behavior (a duplicate module, an unreadable
   * document, a {@code --boot-docs} build, no entry-shaped root, or
   * any binder-walk failure). A null return never changes any verdict:
   * the main loop re-reads the same paths and refuses exactly like
   * before.
   */
  static LinkClosure planLinkClosure(List<Path> paths, List<Path> bootDirs) {
    if (paths == null || bootDirs == null || !bootDirs.isEmpty()) {
      return null;
    }
    Map<String, Doc> pre = new LinkedHashMap<>();
    try {
      for (Path p : paths) {
        // Through the shared parse memo (see Note [In-process document
        // memo] in DocMemo): this advisory pre-read formerly bypassed
        // the memo with a direct Reader.read, re-parsing every
        // positional document (the full ~207-document snapshot on the
        // link lane) immediately before prepareOne parsed the same
        // bytes again. Memo hits return the identical Doc the main
        // loop will own; refusals are the same Json.Refused values and
        // still fold to a null (legacy-behavior) plan below.
        Doc d = DocMemo.parse(Files.readAllBytes(p));
        if (pre.put(d.module(), d) != null) {
          return null;
        }
      }
    } catch (IOException | Json.Refused | StackOverflowError | RuntimeException e) {
      return null;
    }
    Set<String> roots = entryRootModules(pre);
    if (roots.isEmpty()) {
      return null;
    }
    Set<String> emit = reachableModules(pre, roots);
    Admission walk = Admission.forFrozenProgram(pre);
    Set<String> binders = reachableBinderKeys(pre, walk);
    if (binders == null) {
      return null;
    }
    return new LinkClosure(emit, binders);
  }

  /**
   * Identity keys of the entry-shaped binders over parsed documents:
   * the same shape {@link #recordEntry} requires (a value-namespace,
   * ord-less {@code :Main.main} binding), plus the user-facing {@code
   * Main.main} the link lane resolves as the program entry. The
   * declaring modules of these binders seed {@link #reachableModules};
   * the keys themselves seed {@link #reachableBinderKeys}.
   *
   * <p>Note [Linker entry roots survive pruning]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The RTS entry wrapper ({@code :Main.main}) calls the run-wrapped
   * body ({@code Main.main4}) directly, bypassing the user-facing
   * {@code Main.main} binding, so no verdict reference ever reaches
   * {@code Main.main} -- yet the link lane resolves the requested
   * entry by (module, name) from the emitted manifest ({@code
   * Linker.findEntry}: "the launcher asks for Main.main"). Pruning an
   * unreferenced {@code Main.main} keeps every verdict edge but drops
   * the entry itself, and the link then refuses with "no exported
   * binding Main.main". Seeding matches the exact entry shape (main
   * unit, value namespace, ord-less {@code main} in {@code Main} or
   * {@code :Main}): over-approximating only retains one extra
   * top-level binding, and absent shapes seed nothing.
   */
  static Set<String> entryRootBinderKeys(Map<String, Doc> program) {
    Set<String> roots = new LinkedHashSet<>();
    for (Doc d : program.values()) {
      for (Item item : d.bindings()) {
        if (!(item instanceof BindGroup g)) {
          continue;
        }
        for (Bind b : g.binds()) {
          Jstg.Ident id = b.binder().id();
          if (id == null || id.module() == null || id.ord() >= 0) {
            continue;
          }
          // See Note [Linker entry roots survive pruning] above.
          boolean entryModule =
              ":Main".equals(id.module()) || "Main".equals(id.module());
          if (!"v".equals(id.ns())
              || !"binding".equals(id.entity())
              || !"main".equals(id.unit())
              || !entryModule
              || !"main".equals(id.name())) {
            continue;
          }
          roots.add(id.key());
        }
      }
    }
    return roots;
  }

  /**
   * Bindings the RTS observes by (module, name) outside admission
   * verdict references, so the verdict walk below can never reach
   * them: the shutdown-flush second root ({@code
   * GHC.Internal.TopHandler} {@code flushStdHandles}, linked by name
   * in the RTS linker and run by {@code ghcjvm.rts.Main} before
   * teardown), and the RTS exception CAFs (the RTS linker {@code
   * RTS_EXCEPTION_CAFS} table). A program that drops {@code
   * flushStdHandles} skips the shutdown flush and loses
   * block-buffered handle bytes (measured: the identical program
   * exits 0 with empty stdout instead of flushing); dropping an
   * exception CAF removes the RTS's own failure value. Seeding
   * matches any binder with the same module and name --
   * over-approximating only adds roots, and absent pairs seed
   * nothing.
   */
  static final List<String[]> RTS_OBSERVED_ROOTS = List.of(
      new String[] {"GHC.Internal.TopHandler", "flushStdHandles"},
      new String[] {"GHC.Internal.Exception.Type", "underflowException"},
      new String[] {"GHC.Internal.Exception.Type", "overflowException"},
      new String[] {"GHC.Internal.Exception.Type", "divZeroException"},
      new String[] {"GHC.Internal.Control.Exception.Base", "nonTermination"},
      new String[] {"GHC.Internal.IO.Exception", "stackOverflow"},
      new String[] {"GHC.Internal.IO.Exception", "heapOverflow"},
      new String[] {"GHC.Internal.IO.Exception", "allocationLimitExceeded"},
      new String[] {"GHC.Internal.IO.Exception", "blockedIndefinitelyOnMVar"},
      new String[] {"GHC.Internal.IO.Exception", "blockedIndefinitelyOnSTM"});

  /**
   * Identity keys of the top-level bindings reachable from the entry
   * roots through admission verdict references, closed transitively.
   * Seeds are the entry-shaped binders, every binder of the three
   * backstop modules (implicit Codegen references have no verdict
   * edge), every constructor-worker external (workers are called
   * through the externals table, not through a binding reference),
   * and every {@link #RTS_OBSERVED_ROOTS} binding (observed by name
   * by the RTS, never through a verdict edge). String literals are
   * leaves and always kept, so they need no seed. Returns null on
   * any failure, and null when an entry root itself does not admit:
   * every live binding hangs off the entry, so a refused entry would
   * collapse the reachable set to the seeds and drop live code --
   * the caller then keeps the exact legacy behavior either way.
   *
   * <p>Note [Refused bindings stay reachable]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A refused non-entry binding is still emitted (as a
   * manifest-recorded stub the main loop retries around), so its
   * verdict references stay live program edges: the walk traverses
   * them exactly like admitted bindings. Skipping them prunes live
   * dependencies of kept bindings, and the pruned document then
   * fails {@code JstgVerify} capture checking (T14868: a {@code -g}
   * tick refusal on {@code main1} dropped it while the kept {@code
   * main10} still referenced it). Only a refused entry root aborts
   * the walk, exactly as before.
   */
  static Set<String> reachableBinderKeys(Map<String, Doc> program, Admission admission) {
    try {
      Map<String, Map.Entry<Doc, Bind>> binds = new LinkedHashMap<>();
      Set<String> conWorkers = new LinkedHashSet<>();
      Set<String> rtsRoots = new LinkedHashSet<>();
      for (Doc d : program.values()) {
        for (Item item : d.bindings()) {
          if (item instanceof BindGroup g) {
            for (Bind b : g.binds()) {
              Jstg.Ident id = b.binder().id();
              if (id != null) {
                binds.putIfAbsent(id.key(), Map.entry(d, b));
                for (String[] root : RTS_OBSERVED_ROOTS) {
                  if (root[0].equals(id.module()) && root[1].equals(id.name())) {
                    rtsRoots.add(id.key());
                  }
                }
              }
            }
          }
        }
        for (Jstg.External e : d.externals().values()) {
          if (e != null && "con-worker".equals(e.details()) && e.id() != null) {
            conWorkers.add(e.id().key());
          }
        }
      }
      Set<String> entryRoots = entryRootBinderKeys(program);
      Set<String> roots = new LinkedHashSet<>(entryRoots);
      for (String backstop : List.of("GHC.Internal.Prim", "GHC.Internal.Types", "GHC.Internal.Base")) {
        Doc d = program.get(backstop);
        if (d == null) {
          continue;
        }
        for (Item item : d.bindings()) {
          if (item instanceof BindGroup g) {
            for (Bind b : g.binds()) {
              if (b.binder().id() != null) {
                roots.add(b.binder().id().key());
              }
            }
          }
        }
      }
      roots.addAll(conWorkers);
      roots.addAll(rtsRoots);
      Set<String> seen = new LinkedHashSet<>();
      List<String> work = new ArrayList<>(roots);
      while (!work.isEmpty()) {
        String key = work.remove(work.size() - 1);
        if (!seen.add(key)) {
          continue;
        }
        Map.Entry<Doc, Bind> loc = binds.get(key);
        if (loc == null) {
          continue;
        }
        Verdict v;
        try {
          v = admission.admitBind(loc.getKey(), loc.getValue());
        } catch (RuntimeException | StackOverflowError e) {
          return null;
        }
        // See Note [Refused bindings stay reachable] below.
        if (v.refusal() != null && entryRoots.contains(key)) {
          // An entry root that does not admit (a partial pre-read whose
          // boot documents live outside the positional paths, for
          // example) blinds the whole walk: continuing would collapse
          // the reachable set to the seeds and drop live bindings, so
          // the plan aborts to the exact legacy behavior instead.
          return null;
        }
        for (String ref : v.refs()) {
          if (!seen.contains(ref) && binds.containsKey(ref)) {
            work.add(ref);
          }
        }
      }
      return seen;
    } catch (RuntimeException e) {
      return null;
    }
  }

  /**
   * The document with only reachable top-level bindings kept.
   * Constructor, type-constructor, and external tables travel whole
   * (link metadata, not code), as does every string literal (leaf
   * data, never walked). Empty bind groups drop out; a document that
   * keeps everything is returned as-is.
   */
  static Doc retainReachableBinders(Doc d, Set<String> reachable) {
    boolean dropped = false;
    List<Item> kept = new ArrayList<>(d.bindings().size());
    for (Item item : d.bindings()) {
      if (item instanceof BindGroup g) {
        List<Bind> binds = new ArrayList<>(g.binds().size());
        for (Bind b : g.binds()) {
          if (b.binder().id() == null || reachable.contains(b.binder().id().key())) {
            binds.add(b);
          } else {
            dropped = true;
          }
        }
        if (!binds.isEmpty()) {
          kept.add(new BindGroup(g.rec(), binds));
        }
      } else {
        kept.add(item);
      }
    }
    if (!dropped) {
      return d;
    }
    return new Doc(d.unit(), d.module(), d.requires(), List.copyOf(kept),
        d.constructors(), d.tycons(), d.externals(), d.iface());
  }

  /**
   * Record the program entry root (Goal 0028 packaging): GHC's exact
   * root-main binder identity plus the declaring document module, as
   * {@link #ENTRY_RESOURCE}. The root is the binding whose identity is
   * a value-namespace, ord-less binder in the owning document's
   * colon module ({@code :Main.main} in {@code Main}; the same rule
   * admits a {@code -main-is} root) and that classifies FUNCTION. No
   * numbered-inference, no refs scanning: the recorded identity pair
   * IS the proof, and the linker revalidates kind and shape. Missing
   * or ambiguous roots fail closed only for executable builds ({@code
   * --require-entry}); library compiles without a unique root skip
   * the resource silently. A root-shaped binder that is a genuine
   * CAF/thunk (the O0 shape) is RECORDED like a function root: the
   * metadata is truthful either way, and the LINKER refuses CAF-root
   * execution loudly (CAF entry is a distinct owed semantic). Only a
   * root-shaped binder that classifies as neither is a loud refusal
   * under the flag (it names the binder).
   */
  private record RootHit(Doc doc, Jstg.Ident id) {}

  /*
   * Note [B3 Compiler Support Perf]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Hot-path allocation discipline for the compiler support lane
   * (FrameBridge / PlanBridge / PlanCollectionBridge / Primops /
   * LocalFunctions / Wave9Region / Main driver helpers /
   * SourceDriver / SelfHostedBootstrapDriver / RefusalHistogram):
   * the boot-dir gather above uses an indexed loop plus one sort
   * (no per-entry stream pipeline), and the ambiguous-roots refusal
   * below is outlined cold so the success path builds no diagnostic
   * text. Entry identities, messages, and verdicts are unchanged.
   */

  /** Cold ambiguous-roots refusal: same sorted pretty list, built off the hot path. */
  private static Json.Refused ambiguousRootsFailure(List<RootHit> runnable) {
    List<String> names = new ArrayList<>(runnable.size());
    for (int i = 0, n = runnable.size(); i < n; i++) {
      names.add(runnable.get(i).id().pretty());
    }
    names.sort(null);
    return new Json.Refused("ambiguous program entry roots: " + names);
  }

  /**
   * Record the program entry root; returns its declaring module, or null
   * when no entry is recorded. Callers treat a null return as "no entry",
   * never as an error.
   */
  private static String recordEntry(
      Map<String, Doc> program, Admission admission, Map<String, byte[]> entries,
      boolean requireEntry) throws Json.Refused {
    List<RootHit> shaped = new ArrayList<>();
    List<RootHit> runnable = new ArrayList<>();
    for (Doc d : program.values()) {
      for (Item item : d.bindings()) {
        if (!(item instanceof BindGroup g)) {
          continue;
        }
        for (Bind b : g.binds()) {
          Jstg.Ident id = b.binder().id();
          if (id == null || id.module() == null || id.ord() >= 0) {
            continue;
          }
          // Exact GHC root identity (rOOT_MAIN, fixed module :Main even
          // under -main-is: Tc/Module uses it regardless of the
          // declaring module). The OWNING document is recorded
          // separately from the hit; never expect :Other.
          if (!"v".equals(id.ns())
              || !"binding".equals(id.entity())
              || !"main".equals(id.unit())
              || !":Main".equals(id.module())
              || !"main".equals(id.name())) {
            continue;
          }
          RootHit hit = new RootHit(d, id);
          shaped.add(hit);
          Admission.Top top = admission.topIn(d, id);
          if (top != null
              && (top.kind() == Admission.TopKind.FUNCTION
                  || top.kind() == Admission.TopKind.THUNK)) {
            runnable.add(hit);
          }
        }
      }
    }
    if (requireEntry) {
      if (shaped.isEmpty()) {
        throw new Json.Refused("no program entry root (a :Module.main value binder is required)");
      }
      if (runnable.isEmpty()) {
        RootHit bad = shaped.get(0);
        throw new Json.Refused("program entry root " + bad.id().pretty()
            + " in " + bad.doc().module() + " is neither a function nor a CAF");
      }
      if (runnable.size() > 1) {
        throw ambiguousRootsFailure(runnable);
      }
    } else if (runnable.size() != 1) {
      return null;
    }
    RootHit root = runnable.get(0);
    Map<String, Object> idObj = new TreeMap<>();
    idObj.put("entity", root.id().entity());
    idObj.put("module", root.id().module());
    idObj.put("name", root.id().name());
    idObj.put("ns", root.id().ns());
    idObj.put("unit", root.id().unit());
    Map<String, Object> record = new TreeMap<>();
    record.put("declaring_module", root.doc().module());
    record.put("entry", idObj);
    record.put("io", Boolean.TRUE);
    record.put("schema", 1);
    entries.put(ENTRY_RESOURCE, Json.render(record).getBytes(StandardCharsets.UTF_8));
    return root.doc().module();
  }

  /**
   * Structured plan-target record for {@code --record-targets} (plan-auto
   * seam): the entry document's admitted worker rows only, with the SHA-256
   * of those exact input bytes. Written atomically beside the destination
   * on full success through a uniquely acquired temp (no fixed sibling
   * clobbered, no symlink followed); without atomic rename support the
   * publish refuses and preserves any prior record. Over budget yields
   * an explicit marker instead of a truncation, and no unique entry
   * root yields no file. Never affects the program or emitted entries.
   * A record failure still fails the compiler even when the ordinary
   * JAR was already written; callers must not publish then.
   *
   * <p>Schema 2 (frozen identity seam): worker rows preserve the binder's
   * optional parent exactly ({@code "parent"} only when the admitted
   * identity carries one; absent otherwise, never coerced). Schema 1
   * (value-only, no parent) stays frozen: decoders keep accepting v1
   * records byte-identically. This is separate from the native-plan
   * v1/v1.1/v1.2 gates.
   */
  static final int TARGET_RECORD_VERSION = 2;
  static final long TARGET_RECORD_MAX_BYTES = 1048576;
  static final int TARGET_RECORD_MAX_ROWS = 1024;

  private static void writeTargetRecord(
      Path destination, String entryModule, Map<String, List<Map<String, Object>>> rowsByModule,
      Map<String, byte[]> docBytes) throws IOException {
    byte[] input = docBytes.get(entryModule);
    if (input == null) {
      throw new IOException("plan-target record has no input bytes for " + entryModule);
    }
    List<Map<String, Object>> rows =
        new ArrayList<>(rowsByModule.getOrDefault(entryModule, List.of()));
    Map<String, Object> record = new TreeMap<>();
    record.put("plan_targets_v", TARGET_RECORD_VERSION);
    record.put("entry_doc", entryModule);
    record.put("doc_sha256", sha256Hex(input));
    if (rows.size() > TARGET_RECORD_MAX_ROWS) {
      record.put("outside_auto_budget", Boolean.TRUE);
    } else {
      record.put("targets", rows);
    }
    byte[] body = Json.render(record).getBytes(StandardCharsets.UTF_8);
    if (body.length > TARGET_RECORD_MAX_BYTES) {
      // Budget marker carries NO targets key: the strict decoder
      // accepts exactly plan_targets_v, entry_doc, doc_sha256,
      // outside_auto_budget:true.
      Map<String, Object> marker = new TreeMap<>();
      marker.put("plan_targets_v", TARGET_RECORD_VERSION);
      marker.put("entry_doc", entryModule);
      marker.put("doc_sha256", sha256Hex(input));
      marker.put("outside_auto_budget", Boolean.TRUE);
      body = Json.render(marker).getBytes(StandardCharsets.UTF_8);
    }
    // Uniquely acquired temp in the SAME parent: no fixed sibling name is
    // ever clobbered and no preexisting symlink is followed. Atomic move
    // only: without atomic rename support the publish refuses, the prior
    // record (if any) is preserved, and only the owned temp is cleaned.
    Path parent = destination.toAbsolutePath().getParent();
    if (parent == null) {
      throw new IOException("plan-target record has no parent directory: " + destination);
    }
    Path tmp = Files.createTempFile(parent, ".targets", ".new");
    try {
      Files.write(tmp, body);
      try {
        Files.move(tmp, destination,
            java.nio.file.StandardCopyOption.ATOMIC_MOVE,
            java.nio.file.StandardCopyOption.REPLACE_EXISTING);
      } catch (java.nio.file.AtomicMoveNotSupportedException e) {
        throw new IOException(
            "plan-target record needs an atomic move; refusing without one for " + destination, e);
      }
    } finally {
      Files.deleteIfExists(tmp);
    }
  }

  /**
   * Fail-closed verdict lookup for one {@code --record-targets} row:
   * a missing verdict for a genuine binder-backed key refuses loudly.
   * Compiler-synthesized helpers never reach this lookup (See Note
   * [Plan-target record excludes synthesized helpers] in Codegen).
   */
  static Verdict recordTargetVerdict(
      Map<String, Verdict> verdicts, String module, String key) throws Json.Refused {
    Verdict v = verdicts.get(key);
    if (v == null) {
      throw new Json.Refused(module + ": plan-target record has no verdict for " + key);
    }
    return v;
  }

  /** Reject a record destination aliasing the JAR output or any input
   * document BEFORE any mutation: without this the record write would
   * overwrite the just-written JAR (or an input) with JSON and still
   * report success. One namespace seam covers every spelling: each
   * path resolves component-wise with no leading normalization, so an
   * absent leaf under a symlinked parent and a {@code ..} through a
   * symlink both compare equal to the spelled-through path, and a
   * dangling link refuses via the resulting I/O error. Surviving
   * hardlink aliases (no shared spelling) are caught by file identity.
   * Lookup only; nothing is created, followed for writing, or removed.
   * Concurrently moving parents are out of scope: callers own a static
   * tree for the run. The native consumer always passes distinct owned
   * paths regardless. */
  private static String findRecordCollision(
      Path jar, List<Path> docs, List<Path> bootDirs, List<Path> refDocs, Path record) {
    try {
      // D-123: boot .jstg.json inputs are inputs too; the record must not
      // overwrite them. FIX-CLI3-FAST-C: reference documents are inputs
      // as well.
      List<Path> bootFiles = new ArrayList<>();
      for (Path bootDir : bootDirs) {
        if (Files.isDirectory(bootDir)) {
          try (var stream = Files.list(bootDir)) {
            bootFiles.addAll(
                stream
                    .filter(p -> p.getFileName().toString().endsWith(".jstg.json"))
                    .sorted()
                    .toList());
          }
        } else if (Files.exists(bootDir, LinkOption.NOFOLLOW_LINKS)) {
          bootFiles.add(bootDir);
        }
      }
      List<Path> refFiles = refDocs == null ? List.of() : refDocs;
      List<Path> inputs = new ArrayList<>(docs.size() + bootFiles.size() + refFiles.size());
      inputs.addAll(docs);
      inputs.addAll(bootFiles);
      inputs.addAll(refFiles);
      Path owned = canonicalNamespace(record);
      if (owned.equals(canonicalNamespace(jar))) {
        return "--record-targets aliases --jar; refusing before mutation";
      }
      for (Path doc : inputs) {
        if (owned.equals(canonicalNamespace(doc))) {
          return "--record-targets aliases an input document; refusing before mutation";
        }
      }
      if (Files.exists(record, LinkOption.NOFOLLOW_LINKS)) {
        if (Files.exists(jar) && Files.isSameFile(record, jar)) {
          return "--record-targets aliases --jar; refusing before mutation";
        }
        for (Path doc : inputs) {
          if (Files.exists(doc) && Files.isSameFile(record, doc)) {
            return "--record-targets aliases an input document; refusing before mutation";
          }
        }
      }
    } catch (IOException e) {
      return "--record-targets preflight unreadable (" + e.getMessage() + "); refusing before mutation";
    }
    return null;
  }

  /** Namespace form of a path, resolved one POSIX component at a time
   * with NO leading lexical normalization: {@code ..} must pop the
   * already-resolved prefix (a symlink parent changes what {@code ..}
   * means), never a pre-stripped spelling. From the filesystem root,
   * each {@code .} is skipped, each {@code ..} pops the resolved
   * prefix, and each other name resolves through {@code toRealPath}
   * when it exists (following that level's links) or appends
   * lexically when absent (absent names cannot hide links, and a
   * later {@code ..} still pops them). A dangling or unreadable link
   * refuses via the resulting I/O error, fail closed before mutation. */
  private static Path canonicalNamespace(Path path) throws IOException {
    Path absolute = path.toAbsolutePath();
    Path resolved = absolute.getRoot();
    if (resolved == null) {
      throw new IOException("record preflight needs an absolute path for " + path);
    }
    for (Path part : absolute) {
      String name = part.toString();
      if (name.equals(".") || name.isEmpty()) {
        continue;
      }
      if (name.equals("..")) {
        Path parent = resolved.getParent();
        if (parent != null) {
          resolved = parent;
        }
        continue;
      }
      Path next = resolved.resolve(name);
      if (Files.exists(next, LinkOption.NOFOLLOW_LINKS)) {
        next = next.toRealPath();
      }
      resolved = next;
    }
    return resolved;
  }

  private static String sha256Hex(byte[] input) throws IOException {
    try {
      byte[] digest = java.security.MessageDigest.getInstance("SHA-256").digest(input);
      StringBuilder sb = new StringBuilder(digest.length * 2);
      for (byte b : digest) {
        sb.append(Character.forDigit((b >> 4) & 0xF, 16));
        sb.append(Character.forDigit(b & 0xF, 16));
      }
      return sb.toString();
    } catch (java.security.NoSuchAlgorithmException e) {
      throw new IOException("SHA-256 unavailable", e);
    }
  }

  /**
   * Every home-unit import a document records (spec V2.7) names the version of
   * the module that the input documents hold. These names do not qualify a
   * foreign unit, so a supplied document in another unit is not that import.
   * A document compiled against another version
   * is refused, naming the module and both hashes (Goal 0005 review round A2,
   * finding 3). It runs after admission, so a mismatch that admission can name
   * more precisely keeps that diagnostic.
   */
  /*
   * Note [B3 bridge admission allocation]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The cross-module agreement scan walks each document's imports in
   * sorted order (the pre-existing first-mismatch precedence) but avoids
   * copying every import map through a fresh TreeMap: maps that already
   * carry the natural sorted order iterate directly, and only an
   * unsorted view pays for one sorted copy. The mismatch diagnostic is
   * built in the cold helper below so the hot agree path stays small
   * (C2 FreqInlineSize 325 B budget).
   */
  static void agree(Map<String, Doc> program) {
    for (Doc d : program.values()) {
      for (Map.Entry<String, String> imp : sortedImports(d).entrySet()) {
        Doc dep = program.get(imp.getKey());
        if (dep != null && dep.unit().equals(d.unit()) && !dep.iface().hash().equals(imp.getValue())) {
          throw refuseDisagree(d, imp.getKey(), imp.getValue(), dep.iface().hash());
        }
      }
    }
  }

  /** Sorted import view: the live map when already naturally sorted, else one copy. */
  private static Map<String, String> sortedImports(Doc d) {
    Map<String, String> imports = d.iface().imports();
    if (imports instanceof java.util.SortedMap<?, ?> sorted
        && sorted.comparator() == null) {
      return imports;
    }
    return new TreeMap<>(imports);
  }

  /** Cold agreement-refusal builder: keeps message concat off the hot scan. */
  private static Admission.Inconsistent refuseDisagree(
      Doc d, String depModule, String recorded, String actual) {
    return new Admission.Inconsistent(d.module() + ": compiled against another version of module " + depModule
        + " (its document records interface " + recorded + ", and " + depModule + "'s document has "
        + actual + ")");
  }

  /** The refusal for a document too deep to compile; Goal 0005's N11DeepDocument matches it. */
  static final String TOO_DEEP = "a document nests too deeply to compile";

  /*
   * Note [Parallel module pipeline]
   * -------------------------------
   * One positional document's read/parse/prune/opt product
   * (prepareOne) and one admitted module's emission (emitOne) depend
   * only on immutable shared inputs: the parsed documents, the frozen
   * Admission, per-module OptCtx values, and content-keyed memos whose
   * methods are synchronized (DocMemo) or lock-free concurrent
   * (Codegen.CrossJarWorkers, OptCtx counters, StatsCollector,
   * PrintStream sinks). No pass or emitter family keeps shared mutable
   * iteration state, so all modules run concurrently on a bounded pool
   * sized by the available processors (which honors the build lease's
   * -XX:ActiveProcessorCount=4); threads are daemons and the pool is
   * shut down before returning either way, mirroring
   * loadReferenceDocs. The merge stays sequential in argv/program
   * order: duplicate-module, duplicate-entry, and plan-coexistence
   * precedence, diagnostics order, stats/target rows, and the first
   * refusal (Json.Refused, Codegen.Failure, IOException, or the
   * unwrapped IllegalArgumentException usage error) are exactly what
   * the sequential loops produced, and the entry bytes are identical.
   * Diagnostics print during the ordered merge, so --trace-phases
   * event interleaving across modules is the only observable
   * difference, and trace output is diagnostic-only.
   */
  private static ExecutorService modulePool(int tasks) {
    int threads = tasks < 2 ? 1 : Math.min(tasks,
        Math.max(2, Runtime.getRuntime().availableProcessors()));
    ExecutorService pool = Executors.newFixedThreadPool(threads, task -> {
      Thread worker = new Thread(task, "module-pipeline");
      worker.setDaemon(true);
      return worker;
    });
    return pool;
  }

  /** The read/parse/prune/opt product for one positional document. */
  private record PreparedDoc(Path path, byte[] bytes, Doc doc, OptCtx optCtx, boolean emit) {}

  /**
   * One boot document's read/parse/optimize product (see Note
   * [Parallel boot intake]). Parse refusals propagate unwrapped
   * exactly as the former sequential loop propagated them; optimizer
   * refusals are filename-wrapped and unknown-spec
   * {@link IllegalArgumentException}s propagate for CLI usage.
   */
  private static Doc prepareBootDoc(Path bp, OptSettings opt)
      throws IOException, Json.Refused {
    // See Note [In-process document memo] in DocMemo: the parse and
    // the optimization below hit the shared memo on byte-identical
    // snapshot documents, so repeated compiles in this JVM skip both.
    byte[] bootBytes = Files.readAllBytes(bp);
    // See Note [Intake Memo Hash Reuse] in DocMemo: one hash serves
    // both memos, so each boot document pays exactly one pass.
    String bootHash = DocMemo.hashOf(bootBytes);
    Doc read = DocMemo.parse(bootBytes, bootHash);
    // Wave 28B: run the Doc -> Doc optimizer before the program owns
    // the document. With spec "none"/"" JstgOpt returns the identical
    // reference (Zero-Pass Byte-Identity); otherwise carryFacts files
    // the rewritten Doc's own intake via ImportDirectLowering, and the
    // caller's program map holds the strong reference through Admission
    // and Codegen so the WeakDocKey DocMeta stays live.
    try {
      return DocMemo.optimize(read, bootHash, opt.spec, new OptCtx(opt.bootLint, 4));
    } catch (IllegalArgumentException e) {
      throw e;
    } catch (RuntimeException e) {
      throw new Json.Refused(
          bp.getFileName() + ": opt " + opt.spec + " refused: " + e.getMessage());
    }
  }

  private static PreparedDoc prepareOne(
      Path p, Trace trace, OptSettings opt, Set<String> emitModules,
      Set<String> reachableBinders, boolean useMemo,
      byte[] preBytes, String preHash, Doc preParsed)
      throws IOException, Json.Refused {
    byte[] bytes;
    String input = trace == null ? null : identity(p);
    Doc parsed;
    // See Note [Intake Memo Hash Reuse] in DocMemo: one hash serves
    // both the parse memo below and the optimizer memo after pruning,
    // so each positional document pays exactly one pass. When the
    // reference-lane seeding already read, hashed, and parsed this
    // exact slot, those products are reused verbatim (same bytes,
    // same refusal attribution already applied at seeding time).
    String contentHash;
    if (preParsed != null) {
      Phase reading = trace == null ? null : trace.begin("read", input, 0);
      end(reading);
      contentHash = preHash;
      bytes = preBytes;
      Phase parsing = trace == null ? null : trace.begin("parse", input, 0);
      end(parsing);
      parsed = preParsed;
    } else {
      try {
        Phase reading = trace == null ? null : trace.begin("read", input, 0);
        try {
          bytes = Files.readAllBytes(p);
        } finally {
          end(reading);
        }
        contentHash = DocMemo.hashOf(bytes);
        Phase parsing = trace == null ? null : trace.begin("parse", input, 0);
        try {
          // See Note [In-process document memo] in DocMemo: a byte-
          // identical document compiles from the shared parse value.
          parsed = DocMemo.parse(bytes, contentHash);
        } finally {
          end(parsing);
        }
      } catch (Json.Refused e) {
        throw new Json.Refused(p.getFileName() + ": " + e.getMessage());
      } catch (StackOverflowError e) {
        // The reader and the passes recurse on expression depth: name the input.
        throw new Json.Refused(p.getFileName() + ": " + TOO_DEEP);
      }
    }
    // See Note [Link-lane reachable emission]: drop unreachable
    // bindings before optimization. The optimizer only transforms
    // present bindings, so it cannot name an absent binder; the
    // pruned document optimizes exactly like the full one minus dead
    // code. Documents outside the closure skip the optimizer cleanly.
    Doc d = parsed;
    if (reachableBinders != null) {
      d = retainReachableBinders(d, reachableBinders);
    }
    Phase optimizing = trace == null ? null : trace.begin("opt-jstg", input, 0);
    try {
      OptCtx ctx = opt.newCtx();
      if (emitModules == null || emitModules.contains(d.module())) {
        // Wave 28B: same Doc -> Doc seam as boot docs. A lint or
        // soundness refusal names the module and the offending pass;
        // an unknown spec propagates for CLI usage (exit 2). The
        // optimizer memo serves unpruned repeated compiles; pruned
        // link-lane documents and --stats-json runs invoke JstgOpt.run.
        d = useMemo
            ? DocMemo.optimize(parsed, contentHash, opt.spec, ctx)
            : JstgOpt.run(d, opt.spec, ctx);
        return new PreparedDoc(p, bytes, d, ctx, true);
      }
      return new PreparedDoc(p, bytes, d, null, false);
    } catch (IllegalArgumentException e) {
      throw e;
    } catch (RuntimeException e) {
      throw new Json.Refused(p.getFileName() + ": opt " + opt.spec + " refused: " + e.getMessage());
    } finally {
      end(optimizing);
    }
  }

  /** One module's emission product: entries plus ordered diagnostics. */
  private static final class ModuleOutcome {
    final Map<String, byte[]> entries;
    final List<Map<String, Object>> rows;
    final OptCtx statsCtx;
    final Map<String, Long> workerCounts;
    final List<String> diagnostics;

    ModuleOutcome(
        Map<String, byte[]> entries, List<Map<String, Object>> rows,
        OptCtx statsCtx, Map<String, Long> workerCounts, List<String> diagnostics) {
      this.entries = entries;
      this.rows = rows;
      this.statsCtx = statsCtx;
      this.workerCounts = workerCounts;
      this.diagnostics = diagnostics;
    }
  }

  private static void diagnose(List<String> diagnostics, String message) {
    if (diagnostics == null) {
      System.err.println(message);
    } else {
      diagnostics.add(message);
    }
  }

  private static ModuleOutcome emitOne(
      Admission admission, Doc d, Trace trace, Path docPath, byte[] docBytes,
      OptCtx optCtx, boolean collectRows, boolean collectStats)
      throws Codegen.Failure, Json.Refused {
    List<String> diagnostics = new ArrayList<>();
    Phase module = trace == null ? null : trace.begin("module", identity(d), 0);
    try {
      try {
        return emitModule(admission, d, trace, docPath, docBytes, optCtx,
            collectStats, collectRows, diagnostics);
      } catch (StackOverflowError e) {
        // Admission and code generation recurse on expression depth: name the module.
        throw new Json.Refused(d.module() + ": " + TOO_DEEP);
      }
    } finally {
      end(module);
    }
  }

  /** Admit and emit one module: its class and its link manifest. */
  static Map<String, byte[]> compileModule(
      Admission admission, Doc d, Trace trace, Path docPath, byte[] docBytes,
      Map<String, List<Map<String, Object>>> targetRows)
      throws Codegen.Failure, Json.Refused {
    return compileModule(admission, d, trace, docPath, docBytes, targetRows, null, null);
  }

  /**
   * Wave 28B: admit and emit one module with its Gate-1 receipt inputs. When
   * {@code stats} is non-null, the module's {@code JstgOpt} pass counters
   * (from {@code optCtx}) plus its emitted fast-path worker counts are
   * recorded; nothing is added to the returned entries (Rule 1).
   */
  static Map<String, byte[]> compileModule(
      Admission admission, Doc d, Trace trace, Path docPath, byte[] docBytes,
      Map<String, List<Map<String, Object>>> targetRows, OptCtx optCtx, StatsCollector stats)
      throws Codegen.Failure, Json.Refused {
    ModuleOutcome outcome = emitModule(
        admission, d, trace, docPath, docBytes, optCtx,
        stats != null, targetRows != null, null);
    if (targetRows != null) {
      targetRows.put(d.module(), outcome.rows);
    }
    if (stats != null) {
      stats.recordModule(d.module(), outcome.statsCtx, outcome.workerCounts);
    }
    return outcome.entries;
  }

  /**
   * The shared admit-and-emit core behind {@link #compileModule} and the
   * ordered merge in {@code compileProgram}. With a null
   * {@code diagnostics} sink every refusal prints immediately, exactly
   * like the historical sequential path; the parallel pipeline passes
   * a buffer and prints during the ordered merge instead. Row and
   * stats capture follow the same rule: computed when requested,
   * recorded by the caller.
   */
  /*
   * Note [Known static data-label normalization] (w296-p06): the five
   * read-only bytestring RealFloat tables and the unix `nocldstop` cell are
   * exact static C byte regions addressed by data labels (see Note [Known
   * static data-label payloads] in Codegen). Admission refuses bare data
   * labels, so the shared admit-and-emit core rewrites those six exact
   * labels to string literals carrying the identical payload before any
   * admission verdict; every other label keeps its original node and stays
   * refused exactly as before. Binder identities, reps, and tables are
   * untouched, so admission/agree fingerprints and emitted code keep the
   * ordinary static-string shape. Documents with no known label keep their
   * identity (no copy is made).
   * See Note [Known static data-label normalization].
   */
  private static Doc normalizeKnownDataLabels(Doc doc) {
    LabelRewrite rw = new LabelRewrite();
    List<Item> items = new ArrayList<>(doc.bindings().size());
    for (Item item : doc.bindings()) {
      switch (item) {
        case BindGroup g -> {
          List<Bind> binds = new ArrayList<>(g.binds().size());
          for (Bind b : g.binds()) {
            binds.add(rw.bind(b));
          }
          items.add(new BindGroup(g.rec(), binds));
        }
        case StringItem s -> items.add(s);
      }
    }
    if (!rw.changed) {
      return doc;
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), items,
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  /** Total payload rewrite over the sealed expression hierarchy. */
  private static final class LabelRewrite {
    boolean changed;

    Bind bind(Bind b) {
      return new Bind(b.binder(), rhs(b.rhs()));
    }

    Rhs rhs(Rhs r) {
      return switch (r) {
        case Closure c -> new Closure(c.update(), c.ccs(), c.free(), c.args(),
            expr(c.body()), c.typeReps(), c.deadEnd());
        case ConRhs c -> new ConRhs(c.ccs(), c.con(), args(c.args()), c.ticks());
      };
    }

    Expr expr(Expr e) {
      return switch (e) {
        case App a -> new App(a.fun(), args(a.args()));
        case LitE le -> new LitE(lit(le.lit()));
        case ConE c -> new ConE(c.con(), args(c.args()), c.argReps());
        case OpE o -> new OpE(o.op(), args(o.args()), o.resultReps(), o.resultTycon());
        case CaseE c -> new CaseE(expr(c.scrut()), c.binder(), c.altType(), alts(c.alts()));
        case LetE l -> new LetE(l.noEscape(), l.rec(), binds(l.binds()), expr(l.body()));
        case TickE t -> new TickE(t.tick(), expr(t.body()));
      };
    }

    List<Bind> binds(List<Bind> bs) {
      List<Bind> out = new ArrayList<>(bs.size());
      for (Bind b : bs) {
        out.add(bind(b));
      }
      return out;
    }

    List<Alt> alts(List<Alt> as) {
      List<Alt> out = new ArrayList<>(as.size());
      for (Alt a : as) {
        out.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), expr(a.rhs())));
      }
      return out;
    }

    List<Arg> args(List<Arg> as) {
      List<Arg> out = new ArrayList<>(as.size());
      for (Arg a : as) {
        out.add(arg(a));
      }
      return out;
    }

    Arg arg(Arg a) {
      return switch (a) {
        case VarArg v -> v;
        case LitArg la -> new LitArg(lit(la.lit()));
      };
    }

    Lit lit(Lit l) {
      if (!"label".equals(l.kind()) || !"data".equals(l.labelWhat())) {
        return l;
      }
      byte[] payload = Codegen.knownDataLabelPayload(l.labelName());
      if (payload == null) {
        return l;
      }
      changed = true;
      return new Lit("string", null, null, null, payload.clone(), null, null, null);
    }
  }

  private static ModuleOutcome emitModule(
      Admission admission, Doc d, Trace trace, Path docPath, byte[] docBytes,
      OptCtx optCtx, boolean collectStats, boolean collectRows, List<String> diagnostics)
      throws Codegen.Failure, Json.Refused {
    d = normalizeKnownDataLabels(d);
    Map<String, byte[]> entries = new TreeMap<>();
    Map<String, Verdict> verdicts = new HashMap<>();
    List<Verdict> order = new ArrayList<>();
    Phase bindings = trace == null ? null : trace.begin("binding-admission", identity(d), 0);
    try {
      for (Item item : d.bindings()) {
        switch (item) {
          case BindGroup g -> {
            for (Bind b : g.binds()) {
              Verdict v = admission.admitBind(d, b);
              verdicts.put(v.id().key(), v);
              order.add(v);
            }
          }
          case StringItem s -> {
            Verdict v = admission.admit(d, s);
            verdicts.put(v.id().key(), v);
            order.add(v);
          }
        }
      }
    } finally {
      end(bindings);
    }
    for (Verdict v : order) {
      if (v.refusal() != null) {
        diagnose(diagnostics,
            "ghc-jvm-compiler: " + d.module() + ": refused " + v.id().pretty() + ": " + v.refusal());
      }
    }
    // A failure owned by one binding refuses that binding, which is recorded
    // in the manifest, and the module is emitted again (F4). Each round
    // refuses one more binding, so this ends. A present-but-invalid
    // worker sidecar fails the module loudly (no silent reference
    // fallback). The same holds for a present-but-invalid method plan
    // sidecar; at most one substitution lane runs per module.
    WorkerBridge.Sub workerSub = null;
    PlanBridge.Selected planSel = null;
    PlanCollectionBridge.Selected collectionSel = null;
    FrameBridge.Selected frameSel = null;
    if (docPath != null && docBytes != null) {
      collectionSel = PlanCollectionBridge.select(docPath, docBytes);
      workerSub = WorkerBridge.select(docPath, docBytes);
      planSel = PlanBridge.select(docPath, docBytes);
      frameSel = FrameBridge.select(docPath, docBytes);
      // Recheck presence after reading: a concurrent single sidecar must not
      // turn a selected collection into a mixed or silently ignored lane.
      if (collectionSel != null) {
        PlanCollectionBridge.requireSingleAbsent(docPath);
      }
    }
    Codegen cg;
    byte[] cls;
    int attempt = 0;
    // Note [Pool-Budget $direct Gate] (w281): one measured-refusal retry
    // with $direct workers gated off (see Codegen.directGated). Only a
    // Stage-1 pool/method footprint refusal triggers it; every other
    // failure keeps the F4 owner-refusal round below unchanged.
    boolean poolDirectGated = false;
    while (true) {
      attempt++;
      Phase constructing = trace == null ? null : trace.begin("codegen-construct", identity(d), attempt);
      try {
        cg = new Codegen(admission, d, verdicts, workerSub, planSel, collectionSel, frameSel);
        cg.directGated = poolDirectGated;
      } finally {
        end(constructing);
      }
      try {
        Phase generating = trace == null ? null : trace.begin("codegen-compile", identity(d), attempt);
        try {
          cls = cg.compile();
        } finally {
          end(generating);
        }
        break;
      } catch (Codegen.Failure f) {
        String fmsg = f.getMessage();
        if (!poolDirectGated && fmsg != null
            && (fmsg.contains("POOL_SAFE") || fmsg.contains("METHODS_SAFE"))) {
          poolDirectGated = true;
          continue;
        }
        Verdict v = f.owner() == null ? null : verdicts.get(f.owner().key());
        if (v == null || v.refusal() != null) {
          throw f;
        }
        Verdict refused = new Verdict(v.id(), f.getMessage(), v.refs());
        verdicts.put(v.id().key(), refused);
        order.set(order.indexOf(v), refused);
        diagnose(diagnostics,
            "ghc-jvm-compiler: " + d.module() + ": refused " + v.id().pretty() + ": " + f.getMessage());
      }
    }
    // Wave 28B Gate-1: record the module's opt pass counters and emitted
    // fast-path worker counts. Never a JAR entry (Rule 1).
    OptCtx statsCtx = null;
    Map<String, Long> workerCounts = null;
    if (collectStats) {
      try {
        workerCounts = countEmittedWorkers(cls);
      } catch (RuntimeException e) {
        throw new Codegen.Failure(
            "worker count failed for " + d.module() + ": " + e.getMessage());
      }
      statsCtx = optCtx == null ? new OptCtx(false, 4) : optCtx;
    }
    if (trace != null) {
      // Compiler-owned plan-target record (ADR 0026 seam): the final
      // admitted worker-key to b-label map, independent of any plan
      // sidecar, so the FIRST exact target for a fresh worker comes
      // from the compiler instead of a guessed bN. Only the final
      // successful attempt is reachable here: each retry round
      // constructs a new Codegen, and failures throw before this
      // point. Sorted for stable output; diagnostic only, never
      // affects the program or emitted entries.
      // See Note [Plan-target record excludes synthesized helpers] in Codegen.
      for (String key : new TreeMap<>(cg.targetLabels()).keySet()) {
        diagnose(diagnostics, "ghc-jvm-compiler: " + cg.className + ": plan-target b"
            + cg.targetLabels().get(key) + " " + key);
      }
    }
    List<Map<String, Object>> rows = null;
    if (collectRows) {
      // Structured twin of the stderr record above, for --record-targets:
      // owner and class are preserved as independent exact keys; the
      // worker object carries exactly the fields the plan-side
      // identity check accepts (ord and parent only when the binder
      // carries them; parent is preserved exactly, never coerced).
      // See Note [Plan-target record excludes synthesized helpers] in
      // Codegen: synthesized helpers never reach the lookup below, so
      // a missing verdict here is a genuine binder-backed key and
      // still refuses fail-closed.
      rows = new ArrayList<>();
      for (String key : new TreeMap<>(cg.targetLabels()).keySet()) {
        Verdict v = recordTargetVerdict(verdicts, d.module(), key);
        Jstg.Ident id = v.id();
        Map<String, Object> worker = new TreeMap<>();
        worker.put("entity", id.entity());
        worker.put("module", id.module());
        worker.put("name", id.name());
        worker.put("ns", id.ns());
        worker.put("unit", id.unit());
        if (id.ord() >= 0) {
          worker.put("ord", id.ord());
        }
        if (id.parent() != null) {
          worker.put("parent", id.parent());
        }
        Map<String, Object> row = new TreeMap<>();
        row.put("worker", worker);
        row.put("owner", cg.className);
        row.put("method", "b" + cg.targetLabels().get(key));
        // Fixed v1 family banks: every plan lane this record serves
        // requires exactly (0,1), enforced by projection refusal.
        // A lane needing other banks requires a new record version.
        row.put("bank_x", 0);
        row.put("bank_y", 1);
        row.put("class", cg.className + ".class");
        rows.add(row);
      }
    }
    entries.put(cg.className + ".class", cls);
    Phase manifest = trace == null ? null : trace.begin("manifest", identity(d), attempt);
    try {
      entries.put(cg.className + ".link.json", cg.manifest(order).getBytes(StandardCharsets.UTF_8));
      byte[] receipt = cg.loweringReceipt(cls);
      byte[] planReceipt = cg.planReceipt(cls);
      byte[] collectionReceipt = cg.planCollectionReceipt(cls);
      byte[] frameReceipt = cg.frameReceipt(cls);
      int emittedLanes = (receipt == null ? 0 : 1) + (planReceipt == null ? 0 : 1)
          + (collectionReceipt == null ? 0 : 1) + (frameReceipt == null ? 0 : 1);
      if (emittedLanes > 1) {
        throw new Json.Refused(d.module() + ": multiple substitution lanes emitted");
      }
      if (receipt != null) {
        entries.put(WorkerBridge.RECEIPT_PATH, receipt);
        if (entries.containsKey(WorkerBridge.JSTG_PATH)) {
          throw new Json.Refused(d.module() + ": duplicate lowering evidence entry");
        }
        entries.put(WorkerBridge.JSTG_PATH, docBytes);
      } else if (planReceipt != null) {
        entries.put(PlanBridge.PLAN_RECEIPT_PATH, planReceipt);
        if (planSel == null) {
          throw new Json.Refused(d.module() + ": plan receipt without a plan selection");
        }
        if (entries.containsKey(PlanBridge.PLAN_PATH)) {
          throw new Json.Refused(d.module() + ": duplicate plan evidence entry");
        }
        entries.put(PlanBridge.PLAN_PATH, planSel.planBytes());
        if (entries.containsKey(WorkerBridge.JSTG_PATH)) {
          throw new Json.Refused(d.module() + ": duplicate lowering evidence entry");
        }
        entries.put(WorkerBridge.JSTG_PATH, docBytes);
      } else if (frameReceipt != null) {
        entries.put(FrameBridge.FRAME_RECEIPT_PATH, frameReceipt);
        if (frameSel == null) {
          throw new Json.Refused(d.module() + ": frame receipt without a frame selection");
        }
        if (entries.containsKey(FrameBridge.FRAME_PATH)) {
          throw new Json.Refused(d.module() + ": duplicate frame evidence entry");
        }
        entries.put(FrameBridge.FRAME_PATH, frameSel.frameBytes());
        if (entries.containsKey(WorkerBridge.JSTG_PATH)) {
          throw new Json.Refused(d.module() + ": duplicate lowering evidence entry");
        }
        entries.put(WorkerBridge.JSTG_PATH, docBytes);
      } else if (collectionReceipt != null) {
        if (collectionSel == null) {
          throw new Json.Refused(d.module() + ": collection receipt without a selection");
        }
        PlanCollectionBridge.requireSingleAbsent(docPath);
        entries.put(PlanCollectionBridge.RECEIPT_PATH, collectionReceipt);
        entries.put(PlanCollectionBridge.PLAN_PATH, collectionSel.collection().collectionBytes());
        if (entries.putIfAbsent(WorkerBridge.JSTG_PATH, docBytes) != null) {
          throw new Json.Refused(d.module() + ": duplicate lowering evidence entry");
        }
      } else if (collectionSel != null) {
        throw new Codegen.Failure("method plan collection selected but no substitution was emitted");
      } else if (workerSub != null) {
        // A present sidecar selected a worker but nothing was
        // substituted: exact-one substitution or whole-module
        // failure. Only an ABSENT sidecar takes the normal
        // reference route; a present-but-unrealized selection
        // never falls back silently.
        throw new Codegen.Failure(
            "worker sidecar selected " + workerSub.unit() + ":" + workerSub.module() + ":"
                + workerSub.name() + ":" + workerSub.ns() + " but no substitution was emitted");
      } else if (planSel != null) {
        // Same no-silent-fallback rule for the plan lane: a
        // present plan sidecar that substitutes nothing fails the
        // module instead of lowering the reference route.
        throw new Codegen.Failure(
            "method plan sidecar selected " + planSel.plan().worker().unit() + ":"
                + planSel.plan().worker().module() + ":" + planSel.plan().worker().name() + ":"
                + planSel.plan().worker().ns() + " but no substitution was emitted");
      } else if (frameSel != null) {
        // Same no-silent-fallback rule for the frame lane: a
        // present frame sidecar that substitutes nothing fails the
        // module instead of lowering the reference route.
        throw new Codegen.Failure(
            "frame sidecar selected " + frameSel.caller().unit() + ":"
                + frameSel.caller().module() + ":" + frameSel.caller().name() + ":"
                + frameSel.caller().ns() + " but no substitution was emitted");
      }
    } finally {
      end(manifest);
    }
    return new ModuleOutcome(entries, rows, statsCtx, workerCounts, diagnostics);
  }

  private static String identity(Doc doc) {
    return doc.unit() + ":" + doc.module();
  }

  private static String identity(Path path) {
    Path name = path.getFileName();
    return name == null ? "<root>" : name.toString();
  }

  private static void end(Phase phase) {
    if (phase != null) {
      phase.end();
    }
  }

  /** Per-invocation diagnostics. All durations are inclusive and non-additive. */
  private static final class Trace {
    private final PrintStream sink;
    private final Runtime heap = Runtime.getRuntime();
    private final long started = System.nanoTime();

    Trace(PrintStream sink) {
      this.sink = sink;
    }

    Phase begin(String name, String identity, int attempt) {
      Phase phase = new Phase(this, name, identity, attempt, System.nanoTime());
      record(phase, "begin", phase.started);
      return phase;
    }

    void record(Phase phase, String event, long now) {
      long committed = heap.totalMemory();
      long used = committed - heap.freeMemory();
      sink.println("{\"attempt\":" + phase.attempt
          + ",\"compiler_phase\":" + Json.render(event)
          + ",\"duration_kind\":\"inclusive_nonadditive\""
          + ",\"duration_ns\":" + (event.equals("end") ? now - phase.started : 0)
          + ",\"elapsed_ns\":" + (now - started)
          + ",\"heap_committed_bytes\":" + committed
          + ",\"heap_max_bytes\":" + heap.maxMemory()
          + ",\"heap_used_bytes\":" + used
          + ",\"identity\":" + Json.render(phase.identity)
          + ",\"phase\":" + Json.render(phase.name) + "}");
      sink.flush();
    }
  }

  private static final class Phase {
    private final Trace trace;
    private final String name;
    private final String identity;
    private final int attempt;
    private final long started;

    Phase(Trace trace, String name, String identity, int attempt, long started) {
      this.trace = trace;
      this.name = name;
      this.identity = identity;
      this.attempt = attempt;
      this.started = started;
    }

    void end() {
      trace.record(this, "end", System.nanoTime());
    }
  }

  /*
   * Note [Program JAR Write Throughput]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Every {@code Main --jar} compile ends here, so per-entry overhead
   * scales with the program: the old sink wrote the zip stream straight
   * to the file channel, paying a sub-kilobyte write syscall per
   * deflate flush, and copied the entry map through a fresh
   * {@code TreeMap} re-sort even though the compiler-owned maps that
   * reach this sink are already sorted. The buffered file sink coalesces
   * the flushes (JarAsm precedent: buffering changes only write
   * chunking, never entry bytes, order, times, or level, so the artifact
   * stays byte-identical), and a naturally-sorted {@code TreeMap}
   * iterates directly instead of re-sorting. Only the natural-order
   * fast path skips the copy: any other map (or a custom comparator)
   * still sorts through a fresh {@code TreeMap} exactly as before, so
   * entry order, times, and bytes are identical on every lane (no
   * workload-name, symbol, or constant special-casing).
   */

  /** A JAR whose bytes depend only on its entries: sorted, fixed times, no manifest. */
  static void writeJar(Path jar, Map<String, byte[]> entries) throws IOException {
    Path parent = jar.toAbsolutePath().getParent();
    if (parent != null) {
      Files.createDirectories(parent);
    }
    // D-120: unique sibling temp (JarAsm precedent); no fixed name is ever
    // truncated and a failed move always cleans up.
    Path tmp = Files.createTempFile(parent, jar.getFileName().toString(), ".tmp");
    try {
      // See Note [Program JAR Write Throughput]: the buffered sink
      // coalesces deflate-flush syscalls and a naturally-sorted map
      // skips the re-sort copy; order, times, and bytes are unchanged.
      // Only natural-order TreeMaps skip the copy: any other map (or a
      // custom comparator) still sorts through a fresh TreeMap exactly
      // as before.
      Map<String, byte[]> ordered = entries;
      if (!(entries instanceof TreeMap<?, ?> tree) || tree.comparator() != null) {
        ordered = new TreeMap<>(entries);
      }
      try (OutputStream os = Files.newOutputStream(tmp);
          OutputStream buffered = new BufferedOutputStream(os, 1 << 20);
          ZipOutputStream zip = new ZipOutputStream(buffered)) {
        for (Map.Entry<String, byte[]> e : ordered.entrySet()) {
          ZipEntry z = new ZipEntry(e.getKey());
          z.setTimeLocal(ENTRY_TIME);
          zip.putNextEntry(z);
          zip.write(e.getValue());
          zip.closeEntry();
        }
      }
      Files.move(tmp, jar, java.nio.file.StandardCopyOption.REPLACE_EXISTING,
          java.nio.file.StandardCopyOption.ATOMIC_MOVE);
    } finally {
      Files.deleteIfExists(tmp);
    }
  }
}
