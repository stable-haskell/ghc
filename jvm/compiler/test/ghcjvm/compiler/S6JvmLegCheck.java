// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.MutVar;
import ghcjvm.rts.Pap;
import ghcjvm.rts.Stop;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeUnit;

/**
 * S6 (Goal 0024) generated-JVM execution/counter leg for the shrunk ka6
 * RefVoidField program. No frontend runs here: both legs compile the retained
 * JSTG exports in-process ({@link Main#compile} plus {@link Main#writeJar}),
 * so the only inputs are hash-pinned files under the resolved evidence root
 * (a repo {@code tests/primops/fixtures/s6-shrunk/} landing slot when the
 * coordinator commits the retained bytes, else {@code /tmp/s6-shrunk/}).
 *
 * <p>The leg splits by optimization level, because only one level can execute:
 * <ul>
 * <li>O0 proves the S6 admission shape ({@code runBox} lowers to a function
 * through the marker-only void frame) and pins the documented link refusals
 * ({@code Main.main} via {@code main1}, {@code runBox} via {@code runBox1}:
 * both need {@code $fNumInt} from {@code ghc-internal}, which is not in the
 * program). The only O0 execution crumb is {@code newCounter} (allocate and
 * read back 0). O0 verdicts are identical before and after S6, so this leg is
 * a regression pin, not the failing-first leg.
 * <li>O1 carries the execution/counter leg: the kernel ({@code newCounter},
 * {@code bump}, {@code countF}, {@code $wrunBox}, {@code runBox1}, {@code
 * runBox}, {@code runAll}) links, and the focused run drives the genuine
 * 6-element counter loop through generated code: the counter reads 6 before
 * any result forcing (the bumps ran through the S6 unknown-{@code [REF,VOID]}
 * site inside {@code $wrunBox}), the forced heads are {@code
 * [1,3,-1,35,-33,85]}, and the rendered bytes equal the retained {@code
 * native-O0.out} byte for byte. Rendering ({@code show}/{@code putStr}) stays
 * Java-side because {@code itos} is refused from the program; the generated
 * leg proves values plus counter, Java proves bytes.
 * </ul>
 *
 * <p>Native O0 and O1 outputs are byte-identical (same sha), so the O1 JVM
 * bytes are compared against {@code native-O0.out} exactly as required.
 *
 * <p>Follows the {@code SchedIoExampleCheck} discipline: the same jar entries
 * feed the in-process link+run legs and a launcher-style subprocess leg (this
 * check re-executed with {@code --emit}, separate stdout/stderr drains,
 * bounded 120 s wait, exit 0, exact-bytes stdout, empty stderr on its own
 * stream). Unknown arguments, missing inputs, and hash mismatches fail closed
 * (nonzero exit, never a silent pass).
 */
public final class S6JvmLegCheck {
  private S6JvmLegCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  // Retained-evidence pins (sha256 over exact file bytes; no FE rerun).
  private static final String PIN_FE_O0_MAIN = "edf751e28b41206f8ccf7027a8c3a2e8c61bbe7d43947e8ad039956f3e7f7d93";
  private static final String PIN_FE_O0_RV = "a7592aa4035cc7a2f04e3657c5db4316da2e5d6efda9c4528eb2629ebea0ab5b";
  private static final String PIN_FE_O1_MAIN = "e035cf6b929d346936177d964ce3c5c0223aff0345529c4e53c897e1ce891219";
  private static final String PIN_FE_O1_RV = "5c43b77dc920e55b21ef629b83c89e22021917fa2d5616304ef1a7ce59ac7068";
  private static final String PIN_NATIVE_O0_OUT = "5edf71a3c8fa823363ee01310e219cb3ff481b779c0fdc5f9572e1a1a68d5a69";

  /** The 19 retained output bytes: six results plus the counter 6. */
  private static final String EXPECTED_TEXT = "1\n3\n-1\n35\n-33\n85\n6\n";
  private static final List<Long> EXPECTED_RESULTS = List.of(1L, 3L, -1L, 35L, -33L, 85L);
  private static final List<Long> INPUTS = List.of(0L, 1L, -1L, 17L, -17L, 42L);

  private static final long FIBER_FUEL = 1 << 16;
  private static final int FIBER_LIMIT = 256;

  private static final Info IHASH = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
  private static final Info CONS = Info.constructor(":", 2, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info NIL = Info.constructor("[]", 1, new byte[0]);

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Resolved, hash-verified evidence inputs. */
  private record Inputs(Path o0Main, Path o0Rv, Path o1Main, Path o1Rv, Path expected, Path root) {}

  /** Compiled jar on disk plus its entries read back (Linker input). */
  private record Compiled(Path jar, Map<String, byte[]> jarFiles) {}

  public static void main(String[] args) throws Exception {
    if (args.length == 4 && args[0].equals("--emit")) {
      System.exit(emitChild(Path.of(args[1]), Path.of(args[2]), Path.of(args[3])));
      return;
    }
    if (args.length != 0) {
      System.err.println("usage: S6JvmLegCheck [--emit O1MAIN O1RV EXPECTED]");
      System.exit(2);
      return;
    }
    suite();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  /**
   * Child mode: re-verify the pinned inputs, compile the O1 program jar
   * in-process, run the focused counter loop, and write exactly the retained
   * bytes to stdout. Silent on success; any failure diagnoses on stderr and
   * exits 1 so the parent's empty-stderr assertion cannot pass vacuously.
   *
   * <p>The in-process compile announces its (expected, manifest-asserted)
   * refusals on stderr by design; that build chatter is captured during the
   * compile alone, checked line-for-line against the emitted manifests, and
   * then discarded, so the child's stderr proves the RUN wrote nothing.
   */
  private static int emitChild(Path o1Main, Path o1Rv, Path expected) {
    try {
      verifyFile(o1Main, PIN_FE_O1_MAIN);
      verifyFile(o1Rv, PIN_FE_O1_RV);
      byte[] want = verifyExpected(expected);
      ByteArrayOutputStream buildLog = new ByteArrayOutputStream();
      java.io.PrintStream origErr = System.err;
      System.setErr(new java.io.PrintStream(buildLog, true, StandardCharsets.UTF_8));
      Compiled c;
      try {
        c = compileJar(List.of(o1Main, o1Rv), "s6jvmleg-emit-");
      } finally {
        System.setErr(origErr);
      }
      checkBuildLog(c.jarFiles, buildLog.toString(StandardCharsets.UTF_8));
      byte[] got = focusedBytes(c.jarFiles);
      if (!Arrays.equals(got, want)) {
        System.err.println("s6-jvm-leg --emit: rendered bytes differ");
        return 1;
      }
      System.out.write(got);
      System.out.flush();
      return 0;
    } catch (Throwable t) {
      System.err.println("s6-jvm-leg --emit: " + t);
      return 1;
    }
  }

  /**
   * The captured compile diagnostics must be exactly the manifested refusal
   * lines (same {@code ghc-jvm-compiler: <module>: refused <pretty>:
   * <refusal>} shape the compiler prints): no hidden warnings, and any
   * regression that refuses one more binding (or admits one) fails the child.
   */
  private static void checkBuildLog(Map<String, byte[]> files, String captured) throws Exception {
    java.util.Set<String> want = new java.util.TreeSet<>();
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (!e.getKey().endsWith(".link.json")) {
        continue;
      }
      Map<String, Object> manifest = Json.obj(Json.parse(e.getValue()), "manifest");
      String module = Json.str(manifest.get("module"), "module");
      for (Object raw : Json.arr(manifest.get("bindings"), "bindings")) {
        Map<String, Object> item = Json.obj(raw, "binding");
        if (!"refused".equals(item.get("kind"))) {
          continue;
        }
        Map<String, Object> id = Json.obj(item.get("id"), "id");
        String pretty = id.get("module") + "." + id.get("name")
            + (id.containsKey("ord") ? "#" + id.get("ord") : "");
        want.add("ghc-jvm-compiler: " + module + ": refused " + pretty + ": " + item.get("refusal"));
      }
    }
    java.util.Set<String> got = new java.util.TreeSet<>();
    for (String line : captured.split("\n")) {
      if (!line.isEmpty()) {
        got.add(line);
      }
    }
    if (!got.equals(want)) {
      java.util.Set<String> extra = new java.util.TreeSet<>(got);
      extra.removeAll(want);
      java.util.Set<String> missing = new java.util.TreeSet<>(want);
      missing.removeAll(got);
      throw new IllegalStateException("build log differs: extra=" + extra + " missing=" + missing);
    }
  }

  private static void suite() throws Exception {
    Inputs in = resolve();
    if (in == null) {
      return;
    }
    try {
      Compiled o0 = compileJar(List.of(in.o0Main(), in.o0Rv()), "s6jvmleg-O0-");
      o0Legs(o0);
      Compiled o1 = compileJar(List.of(in.o1Main(), in.o1Rv()), "s6jvmleg-O1-");
      o1Legs(o1, in.expected());
      if (FAILURES.isEmpty()) {
        emitSubprocess(in);
      } else {
        check("s6-jvm-leg: subprocess leg skipped after earlier failures", false, String.join(",", FAILURES));
      }
    } catch (Throwable t) {
      check("s6-jvm-leg: suite runs without infrastructure failure", false, t.toString());
    }
  }

  private static Inputs resolve() throws Exception {
    Path repo = Path.of("tests/primops/fixtures/s6-shrunk");
    Path tmp = Path.of("/tmp/s6-shrunk");
    Path root = validRoot(repo) ? repo : validRoot(tmp) ? tmp : null;
    check("s6-jvm-leg: evidence root resolves (repo slot or /tmp/s6-shrunk)", root != null, "no root");
    if (root == null) {
      return null;
    }
    try {
      Path o0Main = root.resolve("fe-O0/Main.jstg.json");
      Path o0Rv = root.resolve("fe-O0/RefVoidField.jstg.json");
      Path o1Main = root.resolve("fe-O1/Main.jstg.json");
      Path o1Rv = root.resolve("fe-O1/RefVoidField.jstg.json");
      Path expected = root.resolve("native-O0.out");
      verifyFile(o0Main, PIN_FE_O0_MAIN);
      verifyFile(o0Rv, PIN_FE_O0_RV);
      verifyFile(o1Main, PIN_FE_O1_MAIN);
      verifyFile(o1Rv, PIN_FE_O1_RV);
      byte[] want = verifyExpected(expected);
      check("s6-jvm-leg: retained inputs verify against pins under " + root, true, "");
      Path err = root.resolve("native-O0.err");
      if (Files.isRegularFile(err)) {
        check("s6-jvm-leg: retained native-O0.err is empty", Files.size(err) == 0, "size=" + Files.size(err));
      } else {
        System.out.println("ok s6-jvm-leg: retained native-O0.err absent (note only)");
      }
      if (!Arrays.equals(want, EXPECTED_TEXT.getBytes(StandardCharsets.UTF_8))) {
        check("s6-jvm-leg: retained bytes render the pinned text", false, bytesPreview(want));
        return null;
      }
      return new Inputs(o0Main, o0Rv, o1Main, o1Rv, expected, root);
    } catch (Throwable t) {
      check("s6-jvm-leg: retained inputs verify against pins under " + root, false, t.toString());
      return null;
    }
  }

  private static boolean validRoot(Path root) {
    return Files.isRegularFile(root.resolve("fe-O0/Main.jstg.json"))
        && Files.isRegularFile(root.resolve("fe-O0/RefVoidField.jstg.json"))
        && Files.isRegularFile(root.resolve("fe-O1/Main.jstg.json"))
        && Files.isRegularFile(root.resolve("fe-O1/RefVoidField.jstg.json"))
        && Files.isRegularFile(root.resolve("native-O0.out"));
  }

  private static void verifyFile(Path p, String pin) throws Exception {
    MessageDigest sha = MessageDigest.getInstance("SHA-256");
    byte[] digest = sha.digest(Files.readAllBytes(p));
    StringBuilder hex = new StringBuilder();
    for (byte b : digest) {
      hex.append(String.format("%02x", b));
    }
    if (!hex.toString().equals(pin)) {
      throw new IllegalStateException(p + " sha256 " + hex + " != pinned " + pin);
    }
  }

  private static byte[] verifyExpected(Path expected) throws Exception {
    verifyFile(expected, PIN_NATIVE_O0_OUT);
    byte[] want = Files.readAllBytes(expected);
    if (want.length != EXPECTED_TEXT.getBytes(StandardCharsets.UTF_8).length) {
      throw new IllegalStateException("native-O0.out length " + want.length);
    }
    return want;
  }

  private static Compiled compileJar(List<Path> docs, String prefix) throws Exception {
    Map<String, byte[]> entries = Main.compile(docs);
    Path dir = Files.createTempDirectory(prefix);
    Path jar = dir.resolve("out.jar");
    Main.writeJar(jar, entries);
    Map<String, byte[]> jarFiles = new LinkedHashMap<>();
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
      java.util.Enumeration<java.util.jar.JarEntry> en = jf.entries();
      while (en.hasMoreElements()) {
        java.util.jar.JarEntry e = en.nextElement();
        if (!e.isDirectory()) {
          try (InputStream in = jf.getInputStream(e)) {
            jarFiles.put(e.getName(), in.readAllBytes());
          }
        }
      }
    }
    return new Compiled(jar, jarFiles);
  }

  // ================================================================ O0 legs

  private static void o0Legs(Compiled o0) throws Exception {
    Map<String, String> mainKinds = manifestKinds(o0.jarFiles, "Main");
    Map<String, String> rvKinds = manifestKinds(o0.jarFiles, "RefVoidField");
    check("s6-jvm-leg O0: runBox lowers to function (S6 shape)",
        "function".equals(rvKinds.get("RefVoidField.runBox")), String.valueOf(rvKinds.get("RefVoidField.runBox")));
    check("s6-jvm-leg O0: Main.main lowers to function",
        "function".equals(mainKinds.get("Main.main")), String.valueOf(mainKinds.get("Main.main")));
    Map<String, String> refusals = manifestRefusals(o0.jarFiles);
    for (String b : List.of("RefVoidField.runBox1", "Main.main1", "Main.countF", "RefVoidField.bump")) {
      String r = refusals.get(b);
      check("s6-jvm-leg O0: " + b + " refused on $fNumInt", r != null && r.contains("$fNumInt"), String.valueOf(r));
    }
    String topRefusal = refusals.get(":Main.main");
    check("s6-jvm-leg O0: :Main.main refused on runMainIO",
        topRefusal != null && topRefusal.contains("runMainIO"), String.valueOf(topRefusal));

    expectLinkRefused(o0.jarFiles, "Main", "main", 1, List.of(), List.of("lifted"),
        "s6-jvm-leg O0: Main.main link refuses via main1 $fNumInt", "$fNumInt");
    expectLinkRefused(o0.jarFiles, "RefVoidField", "runBox", 3, List.of("lifted", "lifted"), List.of("lifted"),
        "s6-jvm-leg O0: runBox link refuses via runBox1 $fNumInt", "runBox1");

    Info box = new Linker(o0.jarFiles).link("RefVoidField", "Box", 1, List.of("lifted"), List.of("lifted"));
    check("s6-jvm-leg O0: Box links", box != null && box.formalArity == 1, "null/wrong arity");
    Info newCounter = new Linker(o0.jarFiles).link("RefVoidField", "newCounter", 1, List.of(), List.of("unlifted"));
    check("s6-jvm-leg O0: newCounter links", newCounter != null && newCounter.formalArity == 1, "null/wrong arity");
    Fiber f = new Fiber(FIBER_FUEL, FIBER_LIMIT, true);
    f.pushInfo(Stop.frame(0, 1));
    f.next = newCounter;
    int status = Dispatcher.run(f);
    check("s6-jvm-leg O0: newCounter runs DONE", status == Abi.DONE, "status=" + status + " fault=" + f.faultMessage());
    boolean cellZero =
        status == Abi.DONE && f.r[0] instanceof MutVar mv && forceInt(mv.read()) == 0L;
    check("s6-jvm-leg O0: fresh counter cell reads 0", cellZero, String.valueOf(f.r[0]));
    check("s6-jvm-leg O0: newCounter empties explicit stack",
        f.stackDepthRefs() == 0 && f.stackDepthWords() == 0, "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
  }

  // ================================================================ O1 legs

  private static void o1Legs(Compiled o1, Path expected) throws Exception {
    Map<String, String> mainKinds = manifestKinds(o1.jarFiles, "Main");
    Map<String, String> rvKinds = manifestKinds(o1.jarFiles, "RefVoidField");
    for (String b : List.of("RefVoidField.$wrunBox", "RefVoidField.runBox1", "RefVoidField.runBox",
        "RefVoidField.bump", "RefVoidField.newCounter", "Main.countF", "Main.runAll")) {
      String kind = b.startsWith("Main.") ? mainKinds.get(b) : rvKinds.get(b);
      check("s6-jvm-leg O1: " + b + " lowers to function", "function".equals(kind), String.valueOf(kind));
    }
    Map<String, String> refusals = manifestRefusals(o1.jarFiles);
    check("s6-jvm-leg O1: main1 refused on itos",
        refusals.get("Main.main1") != null && refusals.get("Main.main1").contains("itos"),
        String.valueOf(refusals.get("Main.main1")));
    check("s6-jvm-leg O1: main14 refused on runMainIO",
        refusals.get("Main.main14") != null && refusals.get("Main.main14").contains("runMainIO"),
        String.valueOf(refusals.get("Main.main14")));

    expectLinkRefused(o1.jarFiles, "Main", "main", 1, List.of(), List.of("lifted"),
        "s6-jvm-leg O1: Main.main link refuses via main1 itos", "itos");

    Info newCounter = new Linker(o1.jarFiles).link("RefVoidField", "newCounter", 1, List.of(), List.of("unlifted"));
    Info countF = new Linker(o1.jarFiles).link("Main", "countF", 3, List.of("unlifted", "lifted"), List.of("lifted"));
    Info runAll = new Linker(o1.jarFiles).link("Main", "runAll", 3, List.of("lifted", "lifted"), List.of("lifted"));
    Info bump = new Linker(o1.jarFiles).link("RefVoidField", "bump", 2, List.of("unlifted"), List.of());
    Info wrunBox =
        new Linker(o1.jarFiles).link("RefVoidField", "$wrunBox", 3, List.of("lifted", "lifted"), List.of("lifted"));
    check("s6-jvm-leg O1: kernel links with pinned arities",
        newCounter.formalArity == 1 && countF.formalArity == 3 && runAll.formalArity == 3
            && bump.formalArity == 2 && wrunBox.formalArity == 3,
        "arities " + newCounter.formalArity + "/" + countF.formalArity + "/" + runAll.formalArity + "/"
            + bump.formalArity + "/" + wrunBox.formalArity);

    // Single-step leg: isolate the S6 ww [x, void#] site. Fresh counter,
    // f = countF v, one $wrunBox application: value 2*17+1, counter 0 -> 1.
    MutVar v0 = callNewCounter(newCounter);
    Object f0 = Pap.ofFunction(countF).applyRef(v0);
    check("s6-jvm-leg O1: countF v is a PAP with arityLeft 2",
        f0 instanceof Pap pap && pap.arityLeft == 2, String.valueOf(f0));
    Fiber g = new Fiber(FIBER_FUEL, FIBER_LIMIT, true);
    g.pushInfo(Stop.frame(0, 1));
    g.r[0] = f0;
    g.r[1] = ihash(17);
    g.next = wrunBox;
    int gs = Dispatcher.run(g);
    check("s6-jvm-leg O1: single $wrunBox runs DONE", gs == Abi.DONE, "status=" + gs + " fault=" + g.faultMessage());
    long single = gs == Abi.DONE ? forceInt(g.r[0]) : Long.MIN_VALUE;
    check("s6-jvm-leg O1: single $wrunBox computes 35", single == 35L, "got " + single);
    check("s6-jvm-leg O1: single $wrunBox bumps the counter to 1", forceInt(v0.read()) == 1L,
        "cell=" + v0.read());

    // Full-loop leg: the genuine 6-element traversal through generated code.
    MutVar v = callNewCounter(newCounter);
    Object f = Pap.ofFunction(countF).applyRef(v);
    Object list = nil();
    for (int i = INPUTS.size() - 1; i >= 0; i--) {
      list = Con.make(CONS, new long[0], new Object[] {ihash(INPUTS.get(i)), list});
    }
    Fiber h = new Fiber(FIBER_FUEL, FIBER_LIMIT, true);
    h.pushInfo(Stop.frame(0, 1));
    h.r[0] = f;
    h.r[1] = list;
    h.next = runAll;
    int hs = Dispatcher.run(h);
    check("s6-jvm-leg O1: runAll loop runs DONE", hs == Abi.DONE, "status=" + hs + " fault=" + h.faultMessage());
    long preForce = hs == Abi.DONE ? forceInt(v.read()) : Long.MIN_VALUE;
    check("s6-jvm-leg O1: counter reads 6 before any result forcing", preForce == 6L, "got " + preForce);
    List<Long> vals = hs == Abi.DONE ? walkList(h.r[0]) : List.of();
    check("s6-jvm-leg O1: forced heads are [1,3,-1,35,-33,85]", EXPECTED_RESULTS.equals(vals), String.valueOf(vals));
    check("s6-jvm-leg O1: counter still 6 after forcing", forceInt(v.read()) == 6L, "cell=" + v.read());
    check("s6-jvm-leg O1: runAll empties explicit stack",
        h.stackDepthRefs() == 0 && h.stackDepthWords() == 0, "refs=" + h.stackDepthRefs() + " words=" + h.stackDepthWords());

    byte[] want = Files.readAllBytes(expected);
    byte[] got = render(vals, forceInt(v.read()));
    check("s6-jvm-leg O1: rendered bytes equal retained native-O0.out (" + want.length + " bytes)",
        Arrays.equals(got, want), bytesPreview(got));
    check("s6-jvm-leg O1: stdout carries the counter 6 line",
        new String(got, StandardCharsets.UTF_8).endsWith("\n6\n"), bytesPreview(got));
  }

  /** The full O1 focused run reduced to its 19 output bytes (shared by suite and child). */
  private static byte[] focusedBytes(Map<String, byte[]> jarFiles) throws Exception {
    Info newCounter = new Linker(jarFiles).link("RefVoidField", "newCounter", 1, List.of(), List.of("unlifted"));
    Info countF = new Linker(jarFiles).link("Main", "countF", 3, List.of("unlifted", "lifted"), List.of("lifted"));
    Info runAll = new Linker(jarFiles).link("Main", "runAll", 3, List.of("lifted", "lifted"), List.of("lifted"));
    MutVar v = callNewCounter(newCounter);
    Object f = Pap.ofFunction(countF).applyRef(v);
    Object list = nil();
    for (int i = INPUTS.size() - 1; i >= 0; i--) {
      list = Con.make(CONS, new long[0], new Object[] {ihash(INPUTS.get(i)), list});
    }
    Fiber h = new Fiber(FIBER_FUEL, FIBER_LIMIT, true);
    h.pushInfo(Stop.frame(0, 1));
    h.r[0] = f;
    h.r[1] = list;
    h.next = runAll;
    int hs = Dispatcher.run(h);
    if (hs != Abi.DONE) {
      throw new IllegalStateException("runAll status=" + hs + " fault=" + h.faultMessage());
    }
    return render(walkList(h.r[0]), forceInt(v.read()));
  }

  /**
   * Run the program through a real process boundary: this check re-executed as
   * {@code --emit}. Stdout and stderr are captured on SEPARATE streams (a
   * daemon drains stderr from process start, so a full stderr pipe can never
   * wedge the child): exact-bytes equality on stdout plus a standalone
   * empty-stderr assertion. Bounded by a blocking 120 s wait, never a spin.
   */
  private static void emitSubprocess(Inputs in) throws Exception {
    String java = ProcessHandle.current().info().command().orElse("java");
    ProcessBuilder pb = new ProcessBuilder(java, "-Xmx1g", "-cp", System.getProperty("java.class.path"),
        "ghcjvm.compiler.S6JvmLegCheck", "--emit", in.o1Main().toString(), in.o1Rv().toString(),
        in.expected().toString());
    pb.redirectErrorStream(false);
    Process p = pb.start();
    ByteArrayOutputStream errBuf = new ByteArrayOutputStream();
    Thread errDrain = new Thread(() -> {
      try (InputStream inStream = p.getErrorStream()) {
        inStream.transferTo(errBuf);
      } catch (IOException ignored) {
        // Destroyed on timeout; the timeout check below reports it.
      }
    }, "s6-jvm-leg-stderr");
    errDrain.setDaemon(true);
    errDrain.start();
    boolean done = p.waitFor(120, TimeUnit.SECONDS);
    if (!done) {
      p.destroyForcibly();
      errDrain.join(5000);
      check("s6-jvm-leg: --emit completes within 120s", false, "timed out, destroyed");
      return;
    }
    check("s6-jvm-leg: --emit completes within 120s", true, "");
    ByteArrayOutputStream outBuf = new ByteArrayOutputStream();
    try (InputStream inStream = p.getInputStream()) {
      inStream.transferTo(outBuf);
    }
    errDrain.join(5000);
    int exit = p.exitValue();
    byte[] want = Files.readAllBytes(in.expected());
    byte[] got = outBuf.toByteArray();
    byte[] err = errBuf.toByteArray();
    check("s6-jvm-leg: --emit exits 0", exit == 0,
        "exit " + exit + " out=" + bytesPreview(got) + " err=" + bytesPreview(err));
    check("s6-jvm-leg: --emit stdout is byte-identical to native-O0.out (" + want.length + " bytes)",
        Arrays.equals(got, want), bytesPreview(got));
    check("s6-jvm-leg: --emit leaves stderr empty", err.length == 0, bytesPreview(err));
  }

  // ================================================================ helpers

  private static void expectLinkRefused(Map<String, byte[]> files, String module, String name, int arity,
      List<String> argReps, List<String> resultReps, String leg, String want) {
    try {
      new Linker(files).link(module, name, arity, argReps, resultReps);
      check(leg, false, "linked, expected refusal containing " + want);
    } catch (Linker.Refused e) {
      check(leg, e.getMessage() != null && e.getMessage().contains(want), String.valueOf(e.getMessage()));
    } catch (Throwable t) {
      check(leg, false, t.toString());
    }
  }

  private static Map<String, String> manifestKinds(Map<String, byte[]> files, String module) throws Exception {
    Map<String, String> kinds = new LinkedHashMap<>();
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (!e.getKey().endsWith(".link.json")) {
        continue;
      }
      Map<String, Object> manifest = Json.obj(Json.parse(e.getValue()), "manifest");
      if (!module.equals(manifest.get("module"))) {
        continue;
      }
      for (Object raw : Json.arr(manifest.get("bindings"), "bindings")) {
        Map<String, Object> item = Json.obj(raw, "binding");
        Map<String, Object> id = Json.obj(item.get("id"), "id");
        if (id.containsKey("ord")) {
          continue;
        }
        kinds.put(id.get("module") + "." + id.get("name"), Json.str(item.get("kind"), "kind"));
      }
    }
    return kinds;
  }

  private static Map<String, String> manifestRefusals(Map<String, byte[]> files) throws Exception {
    Map<String, String> refusals = new LinkedHashMap<>();
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (!e.getKey().endsWith(".link.json")) {
        continue;
      }
      Map<String, Object> manifest = Json.obj(Json.parse(e.getValue()), "manifest");
      for (Object raw : Json.arr(manifest.get("bindings"), "bindings")) {
        Map<String, Object> item = Json.obj(raw, "binding");
        if (!"refused".equals(item.get("kind"))) {
          continue;
        }
        Map<String, Object> id = Json.obj(item.get("id"), "id");
        refusals.put(id.get("module") + "." + id.get("name"), String.valueOf(item.get("refusal")));
      }
    }
    return refusals;
  }

  private static MutVar callNewCounter(Info newCounter) {
    Fiber f = new Fiber(FIBER_FUEL, FIBER_LIMIT, true);
    f.pushInfo(Stop.frame(0, 1));
    f.next = newCounter;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE || !(f.r[0] instanceof MutVar mv)) {
      throw new IllegalStateException("newCounter status=" + status + " fault=" + f.faultMessage());
    }
    return mv;
  }

  /** A Java-side ENTER stub: forcing a value mirrors native spine/head evaluation. */
  private static final class EnterFun extends Code {
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "s6-enter", 0, 1, 1, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final EnterFun ENTER = new EnterFun();

  private static Object force(Object o) {
    if (o instanceof Con) {
      return o;
    }
    Fiber f = new Fiber(FIBER_FUEL, FIBER_LIMIT, true);
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = o;
    f.next = ENTER.self;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException("force status=" + status + " fault=" + f.faultMessage());
    }
    return f.r[0];
  }

  private static long forceInt(Object o) {
    Object v = force(o);
    if (v instanceof Con.W1 w) {
      return w.w0;
    }
    throw new IllegalStateException("not I#: " + v);
  }

  private static List<Long> walkList(Object o) {
    List<Long> out = new ArrayList<>();
    Object cur = force(o);
    for (int i = 0; i < 100; i++) {
      if (!(cur instanceof Con c)) {
        throw new IllegalStateException("not a Con: " + cur);
      }
      if (c.tag() == 1) {
        return out; // []
      }
      if (c.tag() != 2 || !(c instanceof Con.R2 r2)) {
        throw new IllegalStateException("not (:): " + cur);
      }
      out.add(forceInt(r2.r0));
      cur = force(r2.r1);
    }
    throw new IllegalStateException("list exceeds 100 cells");
  }

  private static Con ihash(long x) {
    return Con.make(IHASH, new long[] {x}, new Object[0]);
  }

  private static Con nil() {
    return Con.make(NIL, new long[0], new Object[0]);
  }

  private static byte[] render(List<Long> vals, long counter) {
    StringBuilder sb = new StringBuilder();
    for (long v : vals) {
      sb.append(v).append('\n');
    }
    sb.append(counter).append('\n');
    return sb.toString().getBytes(StandardCharsets.UTF_8);
  }

  private static String bytesPreview(byte[] b) {
    String s = new String(b, StandardCharsets.UTF_8);
    return b.length + " bytes: " + (s.length() > 120 ? s.substring(0, 120) + "..." : s).replace("\n", "\\n");
  }
}
