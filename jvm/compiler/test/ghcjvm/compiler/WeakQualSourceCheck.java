// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * Goal 0027/0012 end-to-end weak-pointer qualification check.
 *
 * <p>Compiles and runs all five qualification programs in {@code
 * tests/weak-qual-src/} ({@code WeakLiveKey}, {@code WeakDeadKey}, {@code
 * WeakKeyValueCycle}, {@code WeakSingleFinalizer}, {@code WeakRepeatFinalize})
 * at both {@code -O0} and {@code -O1} using the bound frontend, {@link
 * Main#compile}, {@code boot-archive.jar}, and {@code ghcjvm.rts.Main
 * --profile native --io}, asserting exit {@code 0} and the exact expected
 * stdout per program. The install {@code docs} closure is extended with the
 * vendored {@code tests/weak-qual-src/closure} documents (genuine
 * unit-{@code ghc-internal} mints of the pinned upstream sources; see
 * {@code PROVENANCE.md} there), which close the -O0 reference gap exactly
 * like the S0 closure refresh.
 *
 * <p>Also pins the negative admission controls for the three {@code
 * performGC}-family foreign rows ({@code performMajorGC}, {@code
 * performBlockingMajorGC}, {@code performGC}): wrong conv, wrong safety,
 * wrong target, wrong arity, and non-empty result reps all refuse.
 *
 * <p>Exits nonzero on any failure.
 */
public final class WeakQualSourceCheck {
  private WeakQualSourceCheck() {}

  static final List<String> FAILURES = new ArrayList<>();

  static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("ok weak-qual: " + name);
    } else {
      System.out.println("FAIL weak-qual: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  static final class QualProgram {
    final String stem;
    final String expect;

    QualProgram(String stem, String expect) {
      this.stem = stem;
      this.expect = expect;
    }
  }

  static final List<QualProgram> PROGRAMS =
      List.of(
          new QualProgram(
              "WeakLiveKey",
              "WEAK-LIVE-KEY start\n"
                  + "WEAK-LIVE-KEY key=1\n"
                  + "WEAK-LIVE-KEY alive=True\n"
                  + "WEAK-LIVE-KEY payload=99\n"
                  + "WEAK-LIVE-KEY end\n"),
          new QualProgram(
              "WeakDeadKey", "WEAK-DEAD-KEY start\n" + "WEAK-DEAD-KEY alive=False\n" + "WEAK-DEAD-KEY end\n"),
          new QualProgram(
              "WeakKeyValueCycle",
              "WEAK-CYCLE start\n" + "WEAK-CYCLE alive=False\n" + "WEAK-CYCLE end\n"),
          new QualProgram(
              "WeakSingleFinalizer",
              "WEAK-FINALIZER start\n" + "WEAK-FINALIZER fired=1\n" + "WEAK-FINALIZER end\n"),
          new QualProgram(
              "WeakRepeatFinalize",
              "WEAK-REPEAT-FINALIZE start\n"
                  + "WEAK-REPEAT-FINALIZE before=True\n"
                  + "WEAK-REPEAT-FINALIZE key=1\n"
                  + "WEAK-REPEAT-FINALIZE fired=1\n"
                  + "WEAK-REPEAT-FINALIZE alive=False\n"
                  + "WEAK-REPEAT-FINALIZE end\n"));

  static final String INSTALL_PREFIX =
      "/private/tmp/jvm-ghc-install-0029-literal-caf-current-09dcd63";

  static Path firstPresent(Path... candidates) {
    for (Path p : candidates) {
      if (p != null && Files.isRegularFile(p)) {
        return p;
      }
    }
    return null;
  }

  static Path repoRoot() {
    try {
      Path cs =
          Path.of(
              WeakQualSourceCheck.class
                  .getProtectionDomain()
                  .getCodeSource()
                  .getLocation()
                  .toURI());
      for (Path p = cs; p != null; p = p.getParent()) {
        if (Files.isRegularFile(p.resolve("tests/weak-qual-src/WeakLiveKey.hs"))
            && Files.isRegularFile(p.resolve("Makefile"))) {
          return p;
        }
      }
    } catch (Exception e) {
      check("repo root resolves", false, String.valueOf(e));
    }
    Path cwd = Path.of("").toAbsolutePath();
    for (Path p = cwd; p != null; p = p.getParent()) {
      if (Files.isRegularFile(p.resolve("tests/weak-qual-src/WeakLiveKey.hs"))
          && Files.isRegularFile(p.resolve("Makefile"))) {
        return p;
      }
    }
    return null;
  }

  static final class ProcResult {
    final int exit;
    final String stdout;
    final String stderr;

    ProcResult(int exit, String stdout, String stderr) {
      this.exit = exit;
      this.stdout = stdout;
      this.stderr = stderr;
    }
  }

  static ProcResult runProcess(List<String> argv, Path cwd, Path home, long timeoutSeconds)
      throws Exception {
    ProcessBuilder pb = new ProcessBuilder(argv);
    pb.directory(cwd.toFile());
    Map<String, String> env = pb.environment();
    env.put("HOME", home.toString());
    env.put("TMPDIR", home.toString());
    pb.redirectErrorStream(false);
    Process proc = pb.start();
    // Drain both streams on threads so a verbose or hung child can neither
    // fill the pipe buffers nor block the exit wait below.
    java.io.ByteArrayOutputStream outBuf = new java.io.ByteArrayOutputStream();
    java.io.ByteArrayOutputStream errBuf = new java.io.ByteArrayOutputStream();
    Thread outDrain =
        new Thread(
            () -> {
              try {
                proc.getInputStream().transferTo(outBuf);
              } catch (java.io.IOException e) {
                // Stream closed; partial output stands.
              }
            },
            "weak-qual-check-stdout-drain");
    outDrain.setDaemon(true);
    Thread errDrain =
        new Thread(
            () -> {
              try {
                proc.getErrorStream().transferTo(errBuf);
              } catch (java.io.IOException e) {
                // Stream closed; partial output stands.
              }
            },
            "weak-qual-check-stderr-drain");
    errDrain.setDaemon(true);
    outDrain.start();
    errDrain.start();
    boolean done = proc.waitFor(timeoutSeconds, java.util.concurrent.TimeUnit.SECONDS);
    if (!done) {
      proc.destroyForcibly();
      proc.waitFor(30, java.util.concurrent.TimeUnit.SECONDS);
      throw new AssertionError("process timed out after " + timeoutSeconds + "s: " + argv.get(0));
    }
    outDrain.join(30000);
    errDrain.join(30000);
    return new ProcResult(
        proc.exitValue(),
        outBuf.toString(StandardCharsets.UTF_8),
        errBuf.toString(StandardCharsets.UTF_8));
  }

  static Map<String, byte[]> readJar(Path jar) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    try (JarFile jf = new JarFile(jar.toFile())) {
      var entries = jf.entries();
      while (entries.hasMoreElements()) {
        var entry = entries.nextElement();
        if (!entry.isDirectory()) {
          try (var in = jf.getInputStream(entry)) {
            files.put(entry.getName(), in.readAllBytes());
          }
        }
      }
    }
    return files;
  }

  static String lastLines(String text, int keep) {
    String[] lines = text.split("\n");
    if (lines.length <= keep) {
      return text;
    }
    StringBuilder sb = new StringBuilder();
    for (int i = lines.length - keep; i < lines.length; i++) {
      sb.append(lines[i]).append('\n');
    }
    return sb.toString();
  }

  // ------------------------------------------------------------ programs

  static void partPrograms(Path work, Path root) throws Exception {
    Path qualDir = root.resolve("tests/weak-qual-src");
    for (QualProgram qp : PROGRAMS) {
      if (!Files.isRegularFile(qualDir.resolve(qp.stem + ".hs"))) {
        check("program source present " + qp.stem, false, qualDir + " / " + qp.stem);
        return;
      }
    }
    check("program sources present", true, "");
    Path frontend =
        firstPresent(
            root.resolve(".build/boot-archive/frontend/bin/ghc-jvm-frontend"),
            Path.of(INSTALL_PREFIX + "/libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend"));
    Path bootJar =
        firstPresent(
            root.resolve(".build/boot-archive/boot-archive.jar"),
            Path.of(INSTALL_PREFIX + "/share/ghc-jvm/boot-archive.jar"));
    check(
        "toolchain present",
        frontend != null && bootJar != null,
        "frontend=" + frontend + " bootJar=" + bootJar);
    if (frontend == null || bootJar == null) {
      return;
    }
    Path docsDir = bootJar.getParent().resolve("docs");
    if (!Files.isDirectory(docsDir)) {
      docsDir = Path.of(INSTALL_PREFIX + "/share/ghc-jvm/docs");
    }
    List<Path> baseDocs;
    try (var stream = Files.list(docsDir)) {
      baseDocs =
          stream
              .filter(p -> p.getFileName().toString().endsWith(".jstg.json"))
              .sorted()
              .toList();
    }
    check("base docs present", baseDocs.size() >= 200, docsDir + " count=" + baseDocs.size());
    if (baseDocs.size() < 200) {
      return;
    }
    Path rtsJar = root.resolve(".build/jvm/ghc-jvm-rts.jar");
    check("rts jar present", Files.isRegularFile(rtsJar), String.valueOf(rtsJar));
    if (!Files.isRegularFile(rtsJar)) {
      return;
    }
    // The qualifiers print through the C-backed stdio path, so the run leg
    // needs the native profile and its staged signal library.
    Path prefixGuess = bootJar.getParent();
    if (prefixGuess != null && prefixGuess.getParent() != null && prefixGuess.getParent().getParent() != null) {
      prefixGuess = prefixGuess.getParent().getParent();
    }
    Path posiLib =
        firstPresent(
            prefixGuess == null
                ? null
                : prefixGuess.resolve("libexec/ghc-jvm/native/native/darwin64/libposixsignal.dylib"),
            Path.of(INSTALL_PREFIX + "/libexec/ghc-jvm/native/native/darwin64/libposixsignal.dylib"));
    check("native signal lib present", posiLib != null, "posiLib=" + posiLib);
    if (posiLib == null) {
      return;
    }
    // Closure refresh: the install docs lack GHC.Internal.System.Mem (and
    // any further -O0 gap the vendored closure closes), which the -O0 Main
    // units reference. Every document in tests/weak-qual-src/closure is a
    // genuine unit-ghc-internal mint of the pinned upstream sources (see
    // PROVENANCE.md there). It must be present: a silent fallback to the
    // unrefreshed closure would reintroduce -O0 refusals.
    Path closureDir = root.resolve("tests/weak-qual-src/closure");
    List<Path> closureDocs = new ArrayList<>();
    if (Files.isDirectory(closureDir)) {
      try (var stream = Files.list(closureDir)) {
        closureDocs =
            stream
                .filter(p -> p.getFileName().toString().endsWith(".jstg.json"))
                .sorted()
                .toList();
      }
    }
    check(
        "weak closure refresh present",
        !closureDocs.isEmpty(),
        closureDir + " count=" + closureDocs.size());
    if (closureDocs.isEmpty()) {
      return;
    }
    String javaBin = System.getProperty("java.home") + "/bin/java";
    Map<String, byte[]> bootEntries = readJar(bootJar);

    for (String opt : List.of("-O0", "-O1")) {
      String tag = opt.substring(1);
      for (QualProgram qp : PROGRAMS) {
        Path run = work.resolve("run-" + qp.stem + "-" + tag);
        Path jstgOut = run.resolve("jstg");
        Path ghcOut = run.resolve("ghc");
        Files.createDirectories(jstgOut);
        Files.createDirectories(ghcOut);
        List<String> feArgs =
            List.of(
                frontend.toString(),
                "--jstg-out",
                jstgOut.toString(),
                opt,
                "-no-link",
                "-outputdir",
                ghcOut.toString(),
                qualDir.resolve(qp.stem + ".hs").toString());
        ProcResult fe = runProcess(feArgs, run, run, 600);
        check(
            "frontend " + qp.stem + " " + opt + " exits 0",
            fe.exit == 0,
            "exit=" + fe.exit + " stderr=" + fe.stderr);
        if (fe.exit != 0) {
          continue;
        }
        Path freshMain = jstgOut.resolve("Main.jstg.json");
        check(
            "frontend " + qp.stem + " " + opt + " writes Main",
            Files.isRegularFile(freshMain),
            "main=" + Files.isRegularFile(freshMain));
        if (!Files.isRegularFile(freshMain)) {
          continue;
        }
        List<Path> docs = new ArrayList<>(baseDocs);
        docs.add(freshMain);
        docs.addAll(closureDocs);
        Map<String, byte[]> entries;
        try {
          entries = Main.compile(docs);
        } catch (Exception e) {
          check("compiler " + qp.stem + " " + opt + " compiles", false, String.valueOf(e));
          continue;
        }
        check("compiler " + qp.stem + " " + opt + " compiles", true, "");
        // Our unit must admit with no refusal at all.
        List<String> ourRefusals = new ArrayList<>();
        byte[] manifestBytes = entries.get("hs/main/Main.link.json");
        if (manifestBytes == null) {
          ourRefusals.add("hs/main/Main.link.json: missing manifest");
        } else {
          String manifestText = new String(manifestBytes, StandardCharsets.UTF_8);
          String[] segments = manifestText.split("\"kind\":\"refused\"");
          for (int i = 1; i < segments.length; i++) {
            String context = segments[i].length() > 220 ? segments[i].substring(0, 220) : segments[i];
            ourRefusals.add("hs/main/Main.link.json refused:" + context);
          }
        }
        check(
            "compiler " + qp.stem + " " + opt + " admits Main",
            ourRefusals.isEmpty(),
            ourRefusals.isEmpty() ? "" : String.valueOf(ourRefusals));
        if (!ourRefusals.isEmpty()) {
          System.out.println(
              "note weak-qual: "
                  + qp.stem
                  + " "
                  + opt
                  + " link+run skipped after admission refusal: "
                  + ourRefusals);
          continue;
        }
        Map<String, byte[]> merged = new LinkedHashMap<>(bootEntries);
        merged.putAll(entries);
        Path program = run.resolve("weak-program.jar");
        Main.writeJar(program, merged);
        List<String> runArgv =
            List.of(
                javaBin,
                "--enable-native-access=ALL-UNNAMED",
                "-Dghcjvm.posi.lib=" + posiLib,
                "-Xmx1g",
                "-cp",
                rtsJar.toString(),
                "ghcjvm.rts.Main",
                "--profile",
                "native",
                "--io",
                program.toString(),
                "Main.main");
        ProcResult r = runProcess(runArgv, run, run, 300);
        check(
            qp.stem + " " + opt + " exits 0",
            r.exit == 0,
            "exit=" + r.exit + " stderr=" + lastLines(r.stderr, 8));
        check(
            qp.stem + " " + opt + " prints expected stdout",
            qp.expect.equals(r.stdout),
            "stdout=" + r.stdout + " stderr=" + lastLines(r.stderr, 8));
      }
    }
  }

  // ------------------------------------------------------------ admission

  static Admission.Verdict admitForeign(
      String label,
      String conv,
      String safety,
      String target,
      Boolean isFunction,
      List<List<Rep>> argReps,
      List<Rep> resultReps) {
    return admitForeignDummy(label, conv, safety, target, isFunction, argReps, resultReps, 0);
  }

  /**
   * Variant with {@code dummies} leading closure parameters that the foreign
   * operation does not take. A zero-argument foreign operation cannot sit
   * directly in a top-level function closure (which needs at least one
   * argument), so the missing-token shape is exercised with one unused dummy
   * parameter: the closure is well-formed and the refusal names the foreign
   * operation itself.
   */
  static Admission.Verdict admitForeignDummy(
      String label,
      String conv,
      String safety,
      String target,
      Boolean isFunction,
      List<List<Rep>> argReps,
      List<Rep> resultReps,
      int dummies) {
    List<Binder> params = new ArrayList<>();
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < dummies; i++) {
      Ident v = new Ident("w" + i, "id", "u", null, "value", "w" + i, null, 100 + i);
      params.add(new Binder(v, List.of(Rep.INT), false));
    }
    for (int i = 0; i < argReps.size(); i++) {
      Ident v = new Ident("v" + i, "id", "u", null, "value", "v" + i, null, i);
      List<Rep> rep = argReps.get(i);
      params.add(new Binder(v, rep == null ? List.of() : List.copyOf(rep), false));
      args.add(new VarArg(v));
    }
    Ident f = new Ident("f", "id", "u", "M", "value", "f", null, 0);
    OpE body =
        new OpE(new Op("foreign", label, null, conv, safety, target, isFunction), args, resultReps, null);
    Bind bind =
        new Bind(
            new Binder(f, List.of(Rep.INT), true),
            new Closure("reentrant", "none", List.of(), params, body, resultReps, false));
    Doc doc =
        new Doc(
            "u",
            "M",
            List.of(),
            List.of(new BindGroup(false, List.of(bind))),
            Map.of(),
            Map.of(),
            Map.of(),
            new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind);
  }

  static final List<Rep> TOK = List.of();
  static final List<Rep> INT = List.of(Rep.INT);

  static void expectAdmit(String name, Admission.Verdict v) {
    check(name + " admits", v.refusal() == null, String.valueOf(v.refusal()));
  }

  static void expectRefuse(String name, Admission.Verdict v, String needle) {
    check(
        name + " refuses",
        v.refusal() != null && v.refusal().contains(needle),
        String.valueOf(v.refusal()));
  }

  static void partC() {
    for (String label : List.of("performMajorGC", "performBlockingMajorGC", "performGC")) {
      expectAdmit(label + " exact", admitForeign(label, "ccall", "safe", "static", true, List.of(TOK), List.of()));
      expectRefuse(
          label + " capi conv",
          admitForeign(label, "capi", "safe", "static", true, List.of(TOK), List.of()),
          "foreign operation " + label);
      expectRefuse(
          label + " unsafe safety",
          admitForeign(label, "ccall", "unsafe", "static", true, List.of(TOK), List.of()),
          "foreign operation " + label);
      expectRefuse(
          label + " dynamic target",
          admitForeign(label, "ccall", "safe", "dynamic", true, List.of(TOK), List.of()),
          "foreign operation " + label);
      expectRefuse(
          label + " extra arg",
          admitForeign(label, "ccall", "safe", "static", true, List.of(TOK, TOK), List.of()),
          "foreign operation " + label);
      expectRefuse(
          label + " missing token",
          admitForeignDummy(label, "ccall", "safe", "static", true, List.of(), List.of(), 1),
          "foreign operation " + label);
      expectRefuse(
          label + " int result",
          admitForeign(label, "ccall", "safe", "static", true, List.of(TOK), INT),
          "foreign operation " + label);
      expectRefuse(
          label + " non-function",
          admitForeign(label, "ccall", "safe", "static", false, List.of(TOK), List.of()),
          "foreign operation " + label);
    }
    // An unknown sibling label stays refused even in the exact safe-static
    // token shape (the module's minor-collection entry is bound to the
    // admitted "performGC" C label, never to a "performMinorGC" label).
    expectRefuse(
        "performMinorGC label",
        admitForeign("performMinorGC", "ccall", "safe", "static", true, List.of(TOK), List.of()),
        "foreign operation performMinorGC");
  }

  // ------------------------------------------------------------------- entry

  /** Runs the program legs and the admission legs. Exits nonzero on any failure. */
  public static void main(String[] args) {
    try {
      Path work = Files.createTempDirectory("weak-qual-source-check-");
      Path root = repoRoot();
      if (root == null) {
        check("repo root resolves", false, "no ancestor carries tests/weak-qual-src + Makefile");
      } else {
        partPrograms(work, root);
      }
      partC();
    } catch (Exception e) {
      check("check runs", false, String.valueOf(e));
    }
    if (FAILURES.isEmpty()) {
      System.out.println("WeakQualSourceCheck: all checks passed");
    } else {
      System.out.println("WeakQualSourceCheck: " + FAILURES.size() + " failures: " + FAILURES);
      System.exit(1);
    }
  }
}
