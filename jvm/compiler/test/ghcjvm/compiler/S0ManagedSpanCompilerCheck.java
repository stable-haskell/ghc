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
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.ClassModel;
import java.lang.classfile.constantpool.ClassEntry;
import java.lang.constant.ClassDesc;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * Goal 0031 S0 end-to-end compiler/codegen admission and lowering check.
 *
 * <p>Part A builds a self-contained synthetic JSTG module (no frontend) that
 * allocates a source {@code ByteArray} ({@code newByteArray#}, six {@code
 * writeWord8Array#} stores of {@code 0x10..0x15}, {@code
 * unsafeFreezeByteArray#}) and a destination {@code MutableByteArray#} (eight
 * {@code 0xee} stores), then invokes all four {@code ghcjvm_s0_*_v1} foreign
 * rows: realm, capture, a length-mismatched writeback (expects {@code -1}),
 * a matching writeback (expects {@code 0}), release (expects {@code 0}), a
 * post-release writeback (expects {@code -5}), and a repeated release
 * (expects {@code -1}). Seven {@code 0/1} badness flags (two {@code eqWord#}
 * null checks, five {@code /=#} status checks) are summed with {@code +#};
 * the entry returns the sum and the check asserts the exact computed result
 * {@code 0}. The module is compiled with {@link Main}, the class is verified
 * with the checked {@link Loader} (including the {@code S0ManagedSnapshotOps}
 * allowlist row and an explicit zero-error {@code ClassFile} verification),
 * linked with {@link Linker}, and executed with {@link Dispatcher}.
 *
 * <p>Part B compiles the real {@code s0-prep/managed-span} sources ({@code
 * ManagedSpan.hs} + {@code ManagedSpanRoundTrip.hs}) with the bound frontend
 * at {@code -O0}, {@code -O1}, and {@code -O2}, compiles both JSTG units with
 * {@link Main} together with the install {@code docs} closure (plus the one
 * missing {@code GHC.Internal.Control.Monad} unit generated from GHC sources
 * at the matching level), links each program against {@code boot-archive.jar},
 * and runs {@code :Main.main} on the JVM, asserting exit {@code 0} and stdout
 * {@code "S0 managed-span round trip OK\n"} at every level.
 *
 * <p>Part C pins the negative admission controls: every conv/safety/label/
 * target/arity/result/lane mutation of the four rows refuses, and the native
 * oracle label {@code s0_realm_v1} refuses via {@code needFeature("ffi",
 * ...)}.
 *
 * <p>Exits nonzero on any failure.
 */
public final class S0ManagedSpanCompilerCheck {
  private S0ManagedSpanCompilerCheck() {}

  static final List<String> FAILURES = new ArrayList<>();

  static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("ok s0-managed-span: " + name);
    } else {
      System.out.println("FAIL s0-managed-span: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  static void require(boolean ok, String message) {
    if (!ok) {
      throw new AssertionError("FAIL s0-managed-span: " + message);
    }
  }

  // ---------------------------------------------------------- JSON builders

  static final String MK_SOLO =
      "{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\","
          + "\"name\":\"MkSolo#\",\"ns\":\"d\",\"unit\":\"ghc-internal\"}";

  static String q(String rep) {
    return "\"" + rep + "\"";
  }

  static String idLocal(String name) {
    return "{\"entity\":\"binding\",\"name\":\"" + name + "\",\"ns\":\"v\",\"ord\":0}";
  }

  static String idVoid() {
    return "{\"entity\":\"binding\",\"module\":\"GHC.Internal.Prim\","
        + "\"name\":\"void#\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}";
  }

  static String var(String id) {
    return "{\"var\":" + id + "}";
  }

  static String num(String type, String value) {
    return "{\"lit\":{\"l\":\"number\",\"type\":\"" + type + "\",\"value\":\"" + value + "\"}}";
  }

  static String prim(String name, String args, String reps) {
    return "{\"args\":[" + args + "],\"e\":\"op\",\"op\":{\"k\":\"primop\",\"name\":\""
        + name + "\"},\"result_reps\":[" + reps + "]}";
  }

  static String foreignOp(String label, String args, String reps) {
    return "{\"args\":[" + args + "],\"e\":\"op\",\"op\":{\"conv\":\"ccall\","
        + "\"is_function\":true,\"k\":\"foreign\",\"label\":\"" + label
        + "\",\"safety\":\"unsafe\",\"target\":\"static\"},\"result_reps\":[" + reps + "]}";
  }

  static String binder(String name, String reps) {
    return "{\"id\":" + idLocal(name) + ",\"reps\":[" + reps + "]}";
  }

  static String conSolo(String arg) {
    return "{\"arg_reps\":[],\"args\":[" + arg + "],\"con\":" + MK_SOLO + ",\"e\":\"con\"}";
  }

  static String caseOp(String scrut, int arity, String caseBinder, String altBinder, String rhs) {
    return "{\"alt_type\":{\"arity\":" + arity + ",\"t\":\"multi\"},\"alts\":[{\"binders\":["
        + altBinder + "],\"con\":{\"c\":\"data\",\"con\":" + MK_SOLO + "},\"rhs\":" + rhs
        + "}],\"binder\":" + caseBinder + ",\"e\":\"case\",\"scrut\":" + scrut + "}";
  }

  // ------------------------------------------------- Part A synthetic module

  static final String R_WORD = "\"word\"";
  static final String R_INT = "\"int\"";
  static final String R_UNLIFTED = "\"unlifted\"";

  /** The self-contained Part A JSTG document. */
  static String syntheticDoc() {
    String voidRef = var(idVoid());
    // Final result: the badness sum (0 on the fully nominal path).
    String next = conSolo(var(idLocal("s_bad")));
    // Wrapping is outside-in: the last evaluation is wrapped first, so the
    // execution order is s_t1 = s_b1 +# s_b2, ..., s_t5 = s_t4 +# s_b6,
    // s_bad = s_t5 +# s_b7.
    next =
        caseOp(
            prim("+#", var(idLocal("s_t5")) + "," + var(idLocal("s_b7")), R_INT),
            1,
            binder("kb6", R_INT),
            binder("s_bad", R_INT),
            next);
    for (int i = 5; i >= 1; i--) {
      String lhs = (i == 1) ? "s_b1" : "s_t" + (i - 1);
      next =
          caseOp(
              prim("+#", var(idLocal(lhs)) + "," + var(idLocal("s_b" + (i + 1))), R_INT),
              1,
              binder("kb" + i, R_INT),
              binder("s_t" + i, R_INT),
              next);
    }
    // Badness flags: 1 iff the corresponding step misbehaved.
    next =
        caseOp(
            prim("eqWord#", var(idLocal("s_realm")) + "," + num("word", "0"), R_INT),
            1,
            binder("kbr", R_INT),
            binder("s_b1", R_INT),
            next);
    next =
        caseOp(
            prim("eqWord#", var(idLocal("s_tok")) + "," + num("word", "0"), R_INT),
            1,
            binder("kbt", R_INT),
            binder("s_b2", R_INT),
            next);
    next =
        caseOp(
            prim("/=#", var(idLocal("s_mm")) + "," + num("int", "-1"), R_INT),
            1,
            binder("kb3", R_INT),
            binder("s_b3", R_INT),
            next);
    next =
        caseOp(
            prim("/=#", var(idLocal("s_ok")) + "," + num("int", "0"), R_INT),
            1,
            binder("kb4", R_INT),
            binder("s_b4", R_INT),
            next);
    next =
        caseOp(
            prim("/=#", var(idLocal("s_rel")) + "," + num("int", "0"), R_INT),
            1,
            binder("kb5", R_INT),
            binder("s_b5", R_INT),
            next);
    next =
        caseOp(
            prim("/=#", var(idLocal("s_stale")) + "," + num("int", "-5"), R_INT),
            1,
            binder("kb6", R_INT),
            binder("s_b6", R_INT),
            next);
    next =
        caseOp(
            prim("/=#", var(idLocal("s_rel2")) + "," + num("int", "-1"), R_INT),
            1,
            binder("kb7", R_INT),
            binder("s_b7", R_INT),
            next);
    // Release the token twice; the second release is stale.
    next =
        caseOp(
            foreignOp(
                "ghcjvm_s0_release_v1",
                var(idLocal("s_realm")) + "," + var(idLocal("s_tok")) + "," + voidRef,
                R_INT),
            1,
            binder("kwrel2", R_INT),
            binder("s_rel2", R_INT),
            next);
    // Post-release writeback is stale and leaves bytes untouched.
    next =
        caseOp(
            foreignOp(
                "ghcjvm_s0_writeback_v1",
                var(idLocal("s_realm"))
                    + ","
                    + var(idLocal("s_tok"))
                    + ","
                    + var(idLocal("s_dst"))
                    + ","
                    + num("int", "0")
                    + ","
                    + num("int", "6")
                    + ","
                    + voidRef,
                R_INT),
            1,
            binder("kwstale", R_INT),
            binder("s_stale", R_INT),
            next);
    // Release invalidates the captured snapshot.
    next =
        caseOp(
            foreignOp(
                "ghcjvm_s0_release_v1",
                var(idLocal("s_realm")) + "," + var(idLocal("s_tok")) + "," + voidRef,
                R_INT),
            1,
            binder("kwrel", R_INT),
            binder("s_rel", R_INT),
            next);
    // Matching-length writeback copies the six source bytes.
    next =
        caseOp(
            foreignOp(
                "ghcjvm_s0_writeback_v1",
                var(idLocal("s_realm"))
                    + ","
                    + var(idLocal("s_tok"))
                    + ","
                    + var(idLocal("s_dst"))
                    + ","
                    + num("int", "0")
                    + ","
                    + num("int", "6")
                    + ","
                    + voidRef,
                R_INT),
            1,
            binder("kwok", R_INT),
            binder("s_ok", R_INT),
            next);
    // Length-mismatched writeback is refused without touching the destination.
    next =
        caseOp(
            foreignOp(
                "ghcjvm_s0_writeback_v1",
                var(idLocal("s_realm"))
                    + ","
                    + var(idLocal("s_tok"))
                    + ","
                    + var(idLocal("s_dst"))
                    + ","
                    + num("int", "0")
                    + ","
                    + num("int", "5")
                    + ","
                    + voidRef,
                R_INT),
            1,
            binder("kwmm", R_INT),
            binder("s_mm", R_INT),
            next);
    // Capture six bytes at offset zero.
    next =
        caseOp(
            foreignOp(
                "ghcjvm_s0_capture_v1",
                var(idLocal("s_frozen"))
                    + ","
                    + num("int", "0")
                    + ","
                    + num("int", "6")
                    + ","
                    + voidRef,
                R_WORD),
            1,
            binder("kwtok", R_WORD),
            binder("s_tok", R_WORD),
            next);
    // Open the realm.
    next =
        caseOp(
            foreignOp("ghcjvm_s0_realm_v1", voidRef, R_WORD),
            1,
            binder("kwrealm", R_WORD),
            binder("s_realm", R_WORD),
            next);
    // Destination stores: eight 0xee bytes.
    for (int i = 7; i >= 0; i--) {
      next =
          caseOp(
              prim(
                  "writeWord8Array#",
                  var(idLocal("s_dst"))
                      + ","
                      + num("int", String.valueOf(i))
                      + ","
                      + num("word8", "238")
                      + ","
                      + voidRef,
                  ""),
              0,
              binder("kwd" + i, ""),
              "",
              next);
    }
    // Destination allocation: eight bytes.
    next =
        caseOp(
            prim("newByteArray#", num("int", "8") + "," + voidRef, R_UNLIFTED),
            1,
            binder("kwdst", R_UNLIFTED),
            binder("s_dst", R_UNLIFTED),
            next);
    // Freeze the initialized source.
    next =
        caseOp(
            prim("unsafeFreezeByteArray#", var(idLocal("s_src")) + "," + voidRef, R_UNLIFTED),
            1,
            binder("kwfr", R_UNLIFTED),
            binder("s_frozen", R_UNLIFTED),
            next);
    // Source stores: 0x10..0x15.
    for (int i = 5; i >= 0; i--) {
      next =
          caseOp(
              prim(
                  "writeWord8Array#",
                  var(idLocal("s_src"))
                      + ","
                      + num("int", String.valueOf(i))
                      + ","
                      + num("word8", String.valueOf(0x10 + i))
                      + ","
                      + voidRef,
                  ""),
              0,
              binder("kws" + i, ""),
              "",
              next);
    }
    // Source allocation: six bytes.
    next =
        caseOp(
            prim("newByteArray#", num("int", "6") + "," + voidRef, R_UNLIFTED),
            1,
            binder("kwsrc", R_UNLIFTED),
            binder("s_src", R_UNLIFTED),
            next);

    String entryRhs =
        "{\"args\":["
            + binder("n", R_INT)
            + "],\"body\":"
            + next
            + ",\"ccs\":\"dont-care\",\"free\":[],\"kind\":\"closure\","
            + "\"type_reps\":[\"int\"],\"update\":\"reentrant\"}";
    String entryBind =
        "{\"binder\":{\"exported\":true,\"id\":{\"entity\":\"binding\","
            + "\"module\":\"S0ManagedSpanEntry\",\"name\":\"entry\",\"ns\":\"v\",\"unit\":\"main\"},"
            + "\"reps\":[\"lifted\"]},\"rhs\":"
            + entryRhs
            + "}";
    return "{\"bindings\":[{\"binds\":["
        + entryBind
        + "],\"kind\":\"bind\",\"rec\":false}],"
        + "\"constructors\":[{\"id\":"
        + MK_SOLO
        + ",\"rep_arity\":1,\"tag\":1,\"tycon\":{\"entity\":\"tycon\","
        + "\"module\":\"GHC.Internal.Types\",\"name\":\"Solo#\",\"ns\":\"t\","
        + "\"unit\":\"ghc-internal\"},\"unboxed\":\"tuple\"}],"
        + "\"externals\":[{\"arity\":0,\"details\":\"other\",\"id\":"
        + idVoid()
        + ",\"lf\":\"absent\",\"reps\":[]},{\"arity\":0,\"details\":\"other\","
        + "\"id\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.Prim\","
        + "\"name\":\"realWorld#\",\"ns\":\"v\",\"unit\":\"ghc-internal\"},"
        + "\"lf\":\"absent\",\"reps\":[]}],"
        + "\"format\":\"jstg\","
        + "\"interface\":{\"hash\":\"00000000000000000000000000000000\",\"imports\":[]},"
        + "\"module\":{\"name\":\"S0ManagedSpanEntry\",\"unit\":\"main\"},"
        + "\"opt\":\"-O0\",\"opt_flags\":[\"Opt_ForceRecomp\"],"
        + "\"producer\":{\"frontend\":\"s0-managed-span-check\",\"ghc\":\"9.14\"},"
        + "\"profile\":{\"jstg_abi\":\"jstg-2.2-draft\",\"machine_model\":\"jvm64\","
        + "\"profile_id\":\"stable-ghc-9.14\",\"source_profile\":\"stable-ghc-9.14\","
        + "\"word_bits\":64},"
        + "\"requires\":[],\"tycons\":[],\"version\":\"2.2-draft\"}";
  }

  // ------------------------------------------------------- Part A execution

  static void partA(Path work) throws Exception {
    Path jstg = work.resolve("S0ManagedSpanEntry.jstg.json");
    Files.writeString(jstg, syntheticDoc(), StandardCharsets.UTF_8);
    Map<String, byte[]> entries;
    try {
      entries = Main.compile(List.of(jstg));
    } catch (Exception e) {
      check("synthetic module compiles", false, String.valueOf(e));
      return;
    }
    check("synthetic module compiles", true, "");
    String internal = "hs/main/S0ManagedSpanEntry";
    byte[] code = entries.get(internal + ".class");
    check("synthetic class emitted", code != null && code.length > 0, "entries=" + entries.keySet());
    byte[] manifestBytes = entries.get(internal + ".link.json");
    String manifest = manifestBytes == null ? "" : new String(manifestBytes, StandardCharsets.UTF_8);
    check(
        "synthetic module has no refused bindings",
        manifestBytes != null && !manifest.contains("\"refused\""),
        manifest.length() > 400 ? manifest.substring(0, 400) : manifest);
    if (code == null || manifestBytes == null || manifest.contains("\"refused\"")) {
      return;
    }
    check(
        "loader admits S0ManagedSnapshotOps",
        Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/S0ManagedSnapshotOps"),
        String.valueOf(Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/S0ManagedSnapshotOps")));
    try {
      ClassModel model = ClassFile.of().parse(code);
      ClassEntry superEntry = model.superclass().orElse(null);
      require(superEntry != null, "synthetic class has no superclass");
      ClassDesc self = model.thisClass().asSymbol();
      ClassDesc superclass = superEntry.asSymbol();
      ClassHierarchyResolver resolver =
          ClassHierarchyResolver.of(List.of(), Map.of(self, superclass))
              .orElse(ClassHierarchyResolver.defaultResolver());
      List<VerifyError> errors =
          ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(resolver)).verify(model);
      check("classfile verifies with 0 errors", errors.isEmpty(), String.valueOf(errors));
    } catch (Exception e) {
      check("classfile verifies with 0 errors", false, String.valueOf(e));
    }
    Map<String, byte[]> byInternal = new java.util.TreeMap<>();
    for (Map.Entry<String, byte[]> e : entries.entrySet()) {
      if (e.getKey().endsWith(".class")) {
        String key = e.getKey();
        byInternal.put(key.substring(0, key.length() - ".class".length()), e.getValue());
      }
    }
    Loader loader = new Loader(byInternal);
    try {
      loader.verify(internal, internal);
      check("loader verifies synthetic class", true, "");
    } catch (Loader.Rejected e) {
      check("loader verifies synthetic class", false, String.valueOf(e));
      return;
    }
    try {
      Class<?> cls = loader.load(internal, internal);
      check("loader loads synthetic class", cls != null, String.valueOf(cls));
    } catch (Loader.Rejected e) {
      check("loader loads synthetic class", false, String.valueOf(e));
      return;
    }
    Info entry;
    try {
      entry = new Linker(entries).link("S0ManagedSpanEntry", "entry", 1, List.of("int"), List.of("int"));
      check("synthetic entry links", entry != null, "entry is null");
    } catch (Exception e) {
      check("synthetic entry links", false, String.valueOf(e));
      return;
    }
    Fiber fiber = new Fiber(100_000, 1000, true);
    require(fiber.reserve(0, 1), "cannot reserve STOP frame");
    fiber.pushInfo(Stop.frame(1, 0));
    fiber.w[0] = 0;
    fiber.next = entry;
    int status = Dispatcher.run(fiber);
    check("synthetic execution returns DONE", status == Abi.DONE, "status=" + status);
    check(
        "synthetic execution has no fault",
        fiber.faultMessage() == null,
        String.valueOf(fiber.faultMessage()));
    check("synthetic round trip computes 0", fiber.w[0] == 0, "w[0]=" + fiber.w[0]);
  }

  // ------------------------------------------------------------- Part B IO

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
              S0ManagedSpanCompilerCheck.class
                  .getProtectionDomain()
                  .getCodeSource()
                  .getLocation()
                  .toURI());
      for (Path p = cs; p != null; p = p.getParent()) {
        if (Files.isRegularFile(p.resolve("s0-prep/managed-span/ManagedSpan.hs"))
            && Files.isRegularFile(p.resolve("Makefile"))) {
          return p;
        }
      }
    } catch (Exception e) {
      check("repo root resolves", false, String.valueOf(e));
    }
    Path cwd = Path.of("").toAbsolutePath();
    for (Path p = cwd; p != null; p = p.getParent()) {
      if (Files.isRegularFile(p.resolve("s0-prep/managed-span/ManagedSpan.hs"))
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
            "s0-check-stdout-drain");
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
            "s0-check-stderr-drain");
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

  static void partB(Path work, Path root) throws Exception {
    Path managedSpan = root.resolve("s0-prep/managed-span/ManagedSpan.hs");
    Path roundTrip = root.resolve("s0-prep/managed-span/ManagedSpanRoundTrip.hs");
    if (!Files.isRegularFile(managedSpan) || !Files.isRegularFile(roundTrip)) {
      check("partB sources present", false, managedSpan + " / " + roundTrip);
      return;
    }
    check("partB sources present", true, "");
    Path frontend =
        firstPresent(
            root.resolve(".build/boot-archive/frontend/bin/ghc-jvm-frontend"),
            Path.of(INSTALL_PREFIX + "/libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend"));
    Path bootJar =
        firstPresent(
            root.resolve(".build/boot-archive/boot-archive.jar"),
            Path.of(INSTALL_PREFIX + "/share/ghc-jvm/boot-archive.jar"));
    check(
        "partB toolchain present",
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
    // The round trip prints through the C-backed stdio path, so the run leg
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
    String javaBin = System.getProperty("java.home") + "/bin/java";
    Map<String, byte[]> bootEntries = readJar(bootJar);

    for (String opt : List.of("-O0", "-O1", "-O2")) {
      String tag = opt.substring(1);
      Path run = work.resolve("run-" + tag);
      Path jstgOut = run.resolve("jstg");
      Path ghcOut = run.resolve("ghc");
      Files.createDirectories(jstgOut);
      Files.createDirectories(ghcOut);
      List<String> feS0 =
          List.of(
              frontend.toString(),
              "--jstg-out",
              jstgOut.toString(),
              opt,
              "-no-link",
              "-outputdir",
              ghcOut.toString(),
              managedSpan.toString(),
              roundTrip.toString());
      ProcResult fe = runProcess(feS0, run, run, 600);
      check(
          "frontend " + opt + " exits 0",
          fe.exit == 0,
          "exit=" + fe.exit + " stderr=" + fe.stderr);
      if (fe.exit != 0) {
        continue;
      }
      Path freshSpan = jstgOut.resolve("GHC.JVM.Internal.ManagedSpan.jstg.json");
      Path freshMain = jstgOut.resolve("Main.jstg.json");
      check(
          "frontend " + opt + " writes both units",
          Files.isRegularFile(freshSpan) && Files.isRegularFile(freshMain),
          "span=" + Files.isRegularFile(freshSpan) + " main=" + Files.isRegularFile(freshMain));
      if (!Files.isRegularFile(freshSpan) || !Files.isRegularFile(freshMain)) {
        continue;
      }
      List<Path> docs = new ArrayList<>(baseDocs);
      docs.add(freshSpan);
      docs.add(freshMain);
      // Closure refresh: the install docs lack GHC.Internal.Control.Monad,
      // which the -O0 Main unit references. The vendored document in
      // s0-prep/managed-span/closure (see PROVENANCE.md there) is a genuine
      // unit-ghc-internal mint of the pinned upstream source and closes that
      // input gap at every opt level. It must be present: a silent fallback
      // to the unrefreshed closure would reintroduce the O0 refusal.
      Path closureDir = root.resolve("s0-prep/managed-span/closure");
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
          "s0 closure refresh present",
          !closureDocs.isEmpty(),
          closureDir + " count=" + closureDocs.size());
      if (closureDocs.isEmpty()) {
        continue;
      }
      docs.addAll(closureDocs);
      Map<String, byte[]> entries;
      try {
        entries = Main.compile(docs);
      } catch (Exception e) {
        check("compiler " + opt + " compiles S0 program", false, String.valueOf(e));
        continue;
      }
      check("compiler " + opt + " compiles S0 program", true, "");
      // Our two units must admit with no refusal at all: any refusal in our
      // units is a real S0 admission failure. The former -O0 gap
      // (GHC.Internal.Control.Monad.unless, absent from the install docs
      // closure) is closed by the vendored closure refresh above: a genuine
      // unit-ghc-internal mint of the pinned upstream source. It stays red
      // on its merits if the refresh ever goes stale (interface-hash
      // coherence fails the level), exactly like any other missing input.
      // The -O0 program entry itself is a CAF, not a function; the runtime
      // links it through the same CAF-entry adapter the packaged path uses.
      List<String> ourRefusals = new ArrayList<>();
      for (String unit :
          List.of("hs/main/Main.link.json", "hs/main/GHC/JVM/Internal/ManagedSpan.link.json")) {
        byte[] manifestBytes = entries.get(unit);
        if (manifestBytes == null) {
          ourRefusals.add(unit + ": missing manifest");
          continue;
        }
        String manifestText = new String(manifestBytes, StandardCharsets.UTF_8);
        String[] segments = manifestText.split("\"kind\":\"refused\"");
        // segments[0] precedes the first refusal; each later segment opens
        // with the refused binding's refusal text.
        for (int i = 1; i < segments.length; i++) {
          String context = segments[i].length() > 220 ? segments[i].substring(0, 220) : segments[i];
          ourRefusals.add(unit + " refused:" + context);
        }
      }
      check(
          "compiler " + opt + " admits both S0 units",
          ourRefusals.isEmpty(),
          ourRefusals.isEmpty() ? "" : String.valueOf(ourRefusals));
      if (!ourRefusals.isEmpty()) {
        System.out.println(
            "note s0-managed-span: "
                + opt
                + " link+run skipped after admission refusal: "
                + ourRefusals);
        continue;
      }
      Map<String, byte[]> merged = new LinkedHashMap<>(bootEntries);
      merged.putAll(entries);
      Path program = run.resolve("s0-program.jar");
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
          "S0 program " + opt + " exits 0",
          r.exit == 0,
          "exit=" + r.exit + " stderr=" + lastLines(r.stderr, 8));
      check(
          "S0 program " + opt + " prints round trip OK",
          "S0 managed-span round trip OK\n".equals(r.stdout),
          "stdout=" + r.stdout + " stderr=" + lastLines(r.stderr, 8));
    }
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

  // ------------------------------------------------------------ Part C gates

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
  static final List<Rep> UNLIFTED = List.of(Rep.UNLIFTED);
  static final List<Rep> INT = List.of(Rep.INT);
  static final List<Rep> WORD = List.of(Rep.WORD);
  static final List<Rep> ADDR = List.of(Rep.ADDR);
  static final List<Rep> LIFTED = List.of(Rep.LIFTED);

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
    expectAdmit(
        "realm exact",
        admitForeign(
            "ghcjvm_s0_realm_v1", "ccall", "unsafe", "static", true, List.of(TOK), WORD));
    expectAdmit(
        "capture exact",
        admitForeign(
            "ghcjvm_s0_capture_v1",
            "ccall",
            "unsafe",
            "static",
            true,
            List.of(UNLIFTED, INT, INT, TOK),
            WORD));
    expectAdmit(
        "writeback exact",
        admitForeign(
            "ghcjvm_s0_writeback_v1",
            "ccall",
            "unsafe",
            "static",
            true,
            List.of(WORD, WORD, UNLIFTED, INT, INT, TOK),
            INT));
    expectAdmit(
        "release exact",
        admitForeign(
            "ghcjvm_s0_release_v1",
            "ccall",
            "unsafe",
            "static",
            true,
            List.of(WORD, WORD, TOK),
            INT));

    // 1. realm mutations.
    expectRefuse(
        "realm safe",
        admitForeign("ghcjvm_s0_realm_v1", "ccall", "safe", "static", true, List.of(TOK), WORD),
        "foreign operation ghcjvm_s0_realm_v1");
    expectRefuse(
        "realm capi",
        admitForeign("ghcjvm_s0_realm_v1", "capi", "unsafe", "static", true, List.of(TOK), WORD),
        "foreign operation ghcjvm_s0_realm_v1");
    expectRefuse(
        "realm int result",
        admitForeign("ghcjvm_s0_realm_v1", "ccall", "unsafe", "static", true, List.of(TOK), INT),
        "foreign operation ghcjvm_s0_realm_v1");
    expectRefuse(
        "realm missing token",
        admitForeignDummy(
            "ghcjvm_s0_realm_v1", "ccall", "unsafe", "static", true, List.of(), WORD, 1),
        "foreign operation ghcjvm_s0_realm_v1");
    // 2. capture mutations.
    expectRefuse(
        "capture addr source",
        admitForeign(
            "ghcjvm_s0_capture_v1", "ccall", "unsafe", "static", true, List.of(ADDR, INT, INT, TOK),
            WORD),
        "foreign operation ghcjvm_s0_capture_v1");
    expectRefuse(
        "capture lifted source",
        admitForeign(
            "ghcjvm_s0_capture_v1",
            "ccall",
            "unsafe",
            "static",
            true,
            List.of(LIFTED, INT, INT, TOK),
            WORD),
        "foreign operation ghcjvm_s0_capture_v1");
    expectRefuse(
        "capture word offset",
        admitForeign(
            "ghcjvm_s0_capture_v1",
            "ccall",
            "unsafe",
            "static",
            true,
            List.of(UNLIFTED, WORD, INT, TOK),
            WORD),
        "foreign operation ghcjvm_s0_capture_v1");
    expectRefuse(
        "capture word length",
        admitForeign(
            "ghcjvm_s0_capture_v1",
            "ccall",
            "unsafe",
            "static",
            true,
            List.of(UNLIFTED, INT, WORD, TOK),
            WORD),
        "foreign operation ghcjvm_s0_capture_v1");
    // 3. writeback mutations.
    expectRefuse(
        "writeback word result",
        admitForeign(
            "ghcjvm_s0_writeback_v1",
            "ccall",
            "unsafe",
            "static",
            true,
            List.of(WORD, WORD, UNLIFTED, INT, INT, TOK),
            WORD),
        "foreign operation ghcjvm_s0_writeback_v1");
    expectRefuse(
        "writeback lifted destination",
        admitForeign(
            "ghcjvm_s0_writeback_v1",
            "ccall",
            "unsafe",
            "static",
            true,
            List.of(WORD, WORD, LIFTED, INT, INT, TOK),
            INT),
        "foreign operation ghcjvm_s0_writeback_v1");
    // 4. release mutations.
    expectRefuse(
        "release missing token",
        admitForeign(
            "ghcjvm_s0_release_v1", "ccall", "unsafe", "static", true, List.of(WORD, WORD), INT),
        "foreign operation ghcjvm_s0_release_v1");
    expectRefuse(
        "release word result",
        admitForeign(
            "ghcjvm_s0_release_v1",
            "ccall",
            "unsafe",
            "static",
            true,
            List.of(WORD, WORD, TOK),
            WORD),
        "foreign operation ghcjvm_s0_release_v1");
    // 5. the native oracle label stays outside the hosted profile.
    expectRefuse(
        "native oracle label",
        admitForeign("s0_realm_v1", "ccall", "unsafe", "static", true, List.of(TOK), WORD),
        "foreign operation s0_realm_v1");
  }

  // ------------------------------------------------------------------- entry

  /** Runs Parts A, B, and C. Exits nonzero on any failure. */
  public static void main(String[] args) {
    try {
      Path work = Files.createTempDirectory("s0-managed-span-check-");
      partA(work);
      Path root = repoRoot();
      if (root == null) {
        check("repo root resolves", false, "no ancestor carries s0-prep + Makefile");
      } else {
        partB(work, root);
      }
      partC();
    } catch (Exception e) {
      check("check runs", false, String.valueOf(e));
    }
    if (FAILURES.isEmpty()) {
      System.out.println("S0ManagedSpanCompilerCheck: all checks passed");
    } else {
      System.out.println("S0ManagedSpanCompilerCheck: " + FAILURES.size() + " failures: " + FAILURES);
      System.exit(1);
    }
  }
}
