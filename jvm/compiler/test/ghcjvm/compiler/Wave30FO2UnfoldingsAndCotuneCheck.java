// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.driver.Resources;
import ghcjvm.compiler.driver.SourceCompile;
import java.io.ByteArrayOutputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * Wave 30F slice check: full GHC {@code -O2} cross-module unfolding and
 * specialization parity across the JVM driver, the refresh script, and the
 * pure-Haskell frontend driver.
 *
 * <p>What is proven here, and how:
 *
 * <ul>
 *   <li>Constants: {@link SourceDriver#FRONTEND_COTUNE_FLAGS} stays the
 *   pinned W25 four-pass list (pin cross-check, never edited) and {@link
 *   SourceDriver#FRONTEND_O2_UNFOLDING_FLAGS} carries exactly {@code
 *   -fexpose-all-unfoldings} and {@code -fspecialise-aggressively}.</li>
 *   <li>Argv matrix: {@link SourceCompile#frontendArgv} emits zero extra
 *   flags at {@code -O0}/{@code -O1}/{@code -O2} with {@code
 *   frontendCotune == false} (opt-out stays clean and deterministic,
 *   including the plain 5-arg overload at {@code -O2}); with {@code
 *   frontendCotune == true} it emits the 4 W25 flags at {@code -O0} and
 *   {@code -O1} (no O2 flags) and all 6 flags in exact order at {@code
 *   -O2}, immediately after the co-tuning passes.</li>
 *   <li>Script parity: {@code scripts/refresh_boot_archive.py} keeps the
 *   one-argument {@code frontend_flags} behavior byte-identical, returns
 *   the full {@code -O2 ...} set with {@code o2_unfoldings=True}, and
 *   surfaces {@code --o2-unfoldings} in {@code --help}.</li>
 *   <li>Haskell parity: {@code PureCompilerMain.hs} mirrors the O2 flags
 *   as {@code frontendO2UnfoldingFlags} and gates them on {@code
 *   optLevel opts == "-O2"} alongside {@code effectiveFrontendCotune}.</li>
 * </ul>
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.compiler.Wave30FO2UnfoldingsAndCotuneCheck}.
 */
public final class Wave30FO2UnfoldingsAndCotuneCheck {
  private Wave30FO2UnfoldingsAndCotuneCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() throws Exception {
    FAILURES.clear();
    constants();
    argvMatrix();
    scriptProbe();
    haskellParity();
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    int n = run();
    System.out.println("wave30f-o2-unfoldings-cotune-cases " + n);
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ---------------------------------------------------------------- constants

  private static final List<String> COTUNE =
      List.of("-fdicts-strict", "-fspec-constr", "-flate-dmd-anal", "-funbox-small-strict-fields");
  private static final List<String> O2 =
      List.of("-fexpose-all-unfoldings", "-fspecialise-aggressively");

  private static void constants() {
    check("w30f.cotune.pinned",
        SourceDriver.FRONTEND_COTUNE_FLAGS.equals(COTUNE),
        String.valueOf(SourceDriver.FRONTEND_COTUNE_FLAGS));
    check("w30f.o2unfold.flags",
        SourceDriver.FRONTEND_O2_UNFOLDING_FLAGS.equals(O2),
        String.valueOf(SourceDriver.FRONTEND_O2_UNFOLDING_FLAGS));
  }

  // --------------------------------------------------------------- argv matrix

  private static Resources resources() {
    Path root = Path.of("/tmp/w30f-o2-check").toAbsolutePath();
    Resources.BootDoc doc =
        new Resources.BootDoc(root.resolve("boot.jstg.json"), "0".repeat(64));
    return new Resources(
        root,
        root.resolve("frontend"),
        root.resolve("java"),
        root.resolve("compiler.jar"),
        root.resolve("rts.jar"),
        root.resolve("bcprov.jar"),
        root.resolve("rts-classes"),
        root.resolve("native"),
        root.resolve("licenses"),
        root.resolve("schema.json"),
        List.of(),
        root.resolve("index.json"),
        List.of(doc),
        Map.of());
  }

  private static SourceCompile.Identity identity() {
    Path cwd = Path.of("/tmp/w30f-o2-check/work").toAbsolutePath();
    Path candidate = cwd.resolve("Main.hs");
    return new SourceCompile.Identity("Main.hs", cwd, candidate, candidate);
  }

  private static List<String> extraFlags(String opt, boolean cotune) {
    Path dir = Path.of("/tmp/w30f-o2-check/out").toAbsolutePath();
    List<String> argv =
        SourceCompile.frontendArgv(resources(), identity(), opt, cotune, dir, dir);
    int o = argv.indexOf(opt);
    int n = argv.indexOf("-no-link");
    check("w30f.argv.shape-" + opt + "-" + cotune, o >= 0 && n > o, String.valueOf(argv));
    if (o < 0 || n <= o) {
      return List.of();
    }
    return List.copyOf(argv.subList(o + 1, n));
  }

  private static void argvMatrix() {
    check("w30f.argv.o0-plain-empty",
        extraFlags("-O0", false).isEmpty(), "opt-out at -O0 must add nothing");
    check("w30f.argv.o1-plain-empty",
        extraFlags("-O1", false).isEmpty(), "opt-out at -O1 must add nothing");
    check("w30f.argv.o2-plain-empty",
        extraFlags("-O2", false).isEmpty(), "opt-out at -O2 must add nothing");
    check("w30f.argv.o0-cotune-four",
        extraFlags("-O0", true).equals(COTUNE),
        "explicit cotune at -O0 carries only the 4 W25 flags");
    check("w30f.argv.o1-cotune-four",
        extraFlags("-O1", true).equals(COTUNE),
        "-O1 cotune must not carry O2 unfolding flags");
    List<String> wantO2 = new ArrayList<>(COTUNE);
    wantO2.addAll(O2);
    check("w30f.argv.o2-cotune-six",
        extraFlags("-O2", true).equals(wantO2),
        "want " + wantO2);
    // The plain 5-arg overload stays byte-identical (no flags) even at -O2.
    Path dir = Path.of("/tmp/w30f-o2-check/out").toAbsolutePath();
    List<String> plain =
        SourceCompile.frontendArgv(resources(), identity(), "-O2", dir, dir);
    check("w30f.argv.o2-5arg-empty",
        plain.get(plain.indexOf("-O2") + 1).equals("-no-link"), String.valueOf(plain));
  }

  // --------------------------------------------------------------- script probe

  private static String python() {
    String[] cands = {"python3", "python"};
    for (String c : cands) {
      try {
        Process p = new ProcessBuilder(c, "--version").start();
        if (p.waitFor() == 0) {
          return c;
        }
      } catch (Exception ignored) {
      }
    }
    return null;
  }

  private static String runPython(List<String> argv, Path workdir) throws Exception {
    ProcessBuilder pb = new ProcessBuilder(argv);
    pb.directory(workdir.toFile());
    pb.redirectErrorStream(true);
    Process p = pb.start();
    ByteArrayOutputStream out = new ByteArrayOutputStream();
    p.getInputStream().transferTo(out);
    int rc = p.waitFor();
    if (rc != 0) {
      throw new IllegalStateException("rc=" + rc + ": " + out.toString(StandardCharsets.UTF_8));
    }
    return out.toString(StandardCharsets.UTF_8);
  }

  private static void scriptProbe() {
    String py = python();
    check("w30f-script-python", py != null, "need python3 for script probes");
    if (py == null) {
      return;
    }
    Path root = Path.of("").toAbsolutePath();
    try {
      String help = runPython(List.of(py, "scripts/refresh_boot_archive.py", "--help"), root);
      check("w30f-script-o2-flag", help.contains("--o2-unfoldings"),
          "--help must surface --o2-unfoldings");
      check("w30f-script-cotune-flag", help.contains("--frontend-cotune"),
          "--help must keep surfacing --frontend-cotune");
    } catch (Exception ex) {
      check("w30f-script-help", false, ex.toString());
    }
    String probe = String.join("\n",
        "import importlib.util",
        "spec = importlib.util.spec_from_file_location(",
        "    'rba', 'scripts/refresh_boot_archive.py')",
        "m = importlib.util.module_from_spec(spec); spec.loader.exec_module(m)",
        "assert m.frontend_flags(False) == ['-O1'], m.frontend_flags(False)",
        "assert m.frontend_flags(True) == ['-O1', '-fdicts-strict', '-fspec-constr',",
        "    '-flate-dmd-anal'], m.frontend_flags(True)",
        "assert list(m.FRONTEND_FLAGS) == ['-O1', '-fdicts-strict', '-fspec-constr',",
        "    '-flate-dmd-anal']",
        "assert m.FRONTEND_O2_UNFOLDING_FLAGS == ('-funbox-small-strict-fields', '-fexpose-all-unfoldings', '-fspecialise-aggressively')",
        "exp = ['-O2', '-fdicts-strict', '-fspec-constr', '-flate-dmd-anal', '-funbox-small-strict-fields', '-fexpose-all-unfoldings', '-fspecialise-aggressively']",
        "assert m.frontend_flags(False, o2_unfoldings=True) == exp",
        "assert m.frontend_flags(True, o2_unfoldings=True) == exp",
        "print('w30f-script-probe ok')");
    try {
      String out = runPython(List.of(py, "-c", probe), root);
      check("w30f-script-probe", out.contains("w30f-script-probe ok"), "probe output: " + out);
    } catch (Exception ex) {
      check("w30f-script-probe", false, ex.toString());
    }
  }

  // --------------------------------------------------------------- haskell parity

  private static void haskellParity() {
    Path hs = Path.of("").toAbsolutePath()
        .resolve("native-hs/classfile-writer/PureCompilerMain.hs");
    String src;
    try {
      src = java.nio.file.Files.readString(hs, StandardCharsets.UTF_8);
    } catch (Exception ex) {
      check("w30f-hs-read", false, ex.toString());
      return;
    }
    String wantDef = "frontendO2UnfoldingFlags = [\"-fexpose-all-unfoldings\", \"-fspecialise-aggressively\"]";
    check("w30f-hs-def", src.contains(wantDef), "missing: " + wantDef);
    check("w30f-hs-gate-o2", src.contains("optLevel opts == \"-O2\""),
        "missing optLevel -O2 gate");
    check("w30f-hs-gate-cotune",
        src.contains("effectiveFrontendCotune opts && optLevel opts == \"-O2\""),
        "O2 flags must be gated on effectiveFrontendCotune && -O2");
    check("w30f-hs-use",
        src.contains("then frontendO2UnfoldingFlags else []"),
        "O2 flags must feed the frontend argv");
    // The Haskell mirror must spell exactly the Java constant.
    String hsList = "[" + String.join(", ",
        SourceDriver.FRONTEND_O2_UNFOLDING_FLAGS.stream()
            .map(f -> "\"" + f + "\"").toList())
        + "]";
    check("w30f-hs-java-match", src.contains("frontendO2UnfoldingFlags = " + hsList),
        "Haskell mirror must equal " + hsList);
  }
}
