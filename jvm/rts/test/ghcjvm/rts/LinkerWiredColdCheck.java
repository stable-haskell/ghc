// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;

/**
 * Lane {@code perf-rts-linker-wired-cold-p0} triad in one check: cold
 * link/condy linearity and redundant work in {@link Linker}, {@link
 * WiredImage}, and {@link LinkerCondyBootstrap} (no guest code ever runs).
 *
 * <p>Defects (cold startup attributes cold link/lookup/condy/class
 * resolution on the critical path; JFR job-0834 plus the {@code
 * self-compile-hello:cold-e2e} 21.382x gap):
 *
 * <ul>
 *   <li>every cold link cross-checked each import slot through a linear
 *   {@code List.indexOf} over the wired module table (quadratic in the
 *   boot closure width);</li>
 *   <li>every wired SHA-256 paid one JCA provider lookup plus one digest
 *   allocation (two to four hashes per reached module);</li>
 *   <li>every settled-immutable condy probed both link-published tables
 *   unconditionally, even when the first table already held the entry
 *   the requested type accepts;</li>
 *   <li>every shared-boot module inflated and hashed its parent bytes
 *   twice: once in the plan-phase verify, once in the define-phase
 *   boot resolution.</li>
 * </ul>
 *
 * <p>The repair (this lane's three files only):
 *
 * <ul>
 *   <li>{@code WiredImage.Image} carries a module-name to table-index map
 *   built once at parse, so {@code indexOf} is O(1) (See Note
 *   [Cold-Start Wired Module Index]);</li>
 *   <li>{@code WiredImage.sha256} reuses a per-thread cached digest
 *   (See Note [Cold-Start SHA-256 Digest Reuse]);</li>
 *   <li>{@code LinkerCondyBootstrap.bootstrap} returns a first-table hit
 *   satisfying the requested type without a second probe, keeping probe
 *   order, the demand-hook trigger, and both refusals bit-identical
 *   (See Note [Condy Single-Probe Fast Path]);</li>
 *   <li>{@code Linker} records plan-verified parent bytes and reuses them
 *   in the define phase instead of re-inflating and re-hashing (See Note
 *   [Cold-Start Shared-Boot Parent-Byte Reuse]).</li>
 * </ul>
 *
 * <p>Zero workload-name, symbol, or constant special-casing (INV-QUAL-006):
 * the index, digest, probe, and byte cache all key on arbitrary module
 * names, byte arrays, and symbols. All {@code Loader.check} capability
 * and fail-closed link checks are untouched.
 *
 * <p>Regression: the new mechanisms engage (indexed lookup agrees with
 * table order, the digest cache serves, the parent-byte cache records
 * exactly one entry on the shared-boot link) and every preserved verdict
 * holds. Positive (+): the condy resolution matrix, digest vectors, the
 * indexed-lookup contract on a wide synthetic image, and a shared-boot
 * end-to-end link with zero program-byte inflation. Negative (-): both
 * condy refusals keep their exact messages, skewed shared-boot bytes
 * refuse before any define, a corrupt wired image refuses at parse, and
 * an absent image keeps the legacy path.
 */
public final class LinkerWiredColdCheck {
  private LinkerWiredColdCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + ": " + detail));
    if (ok) {
      checks++;
    } else {
      FAILURES.add(name);
    }
  }

  /** A Code whose only block returns DONE. */
  private static final class Done extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.FUNCTION, "done", 0, 0, 0, 0);
    }
  }

  private static String hex(byte[] bytes) {
    StringBuilder sb = new StringBuilder(bytes.length * 2);
    for (byte b : bytes) {
      sb.append(Character.forDigit((b >> 4) & 0xF, 16));
      sb.append(Character.forDigit(b & 0xF, 16));
    }
    return sb.toString();
  }

  private static void regressionIndex() {
    List<String> modules = new ArrayList<>();
    Map<String, WiredImage.Row> rows = new HashMap<>();
    for (int i = 0; i < 200; i++) {
      String module = "M" + i;
      modules.add(module);
      byte[] digest = WiredImage.sha256(module.getBytes(StandardCharsets.UTF_8));
      rows.put(module,
          new WiredImage.Row(module, "hs/m/" + module, digest, digest, new int[0], new int[0],
              null, List.of(), List.of()));
    }
    WiredImage.Image image = new WiredImage.Image(modules, rows);
    boolean agrees = true;
    for (int i = 0; i < modules.size(); i++) {
      if (image.indexOf(modules.get(i)) != i) {
        agrees = false;
      }
    }
    check("index.agrees-with-table-order", agrees, "indexed lookup skews table order");
    check(
        "index.absent-is-minus-one", image.indexOf("Nope") == -1, "absent module must miss");
  }

  private static void regressionDigest() throws Exception {
    // NIST vector: SHA-256("abc").
    String abc =
        "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad";
    check("digest.abc-vector", hex(WiredImage.sha256("abc".getBytes(StandardCharsets.UTF_8)))
        .equals(abc), "known-answer mismatch");
    byte[] empty = WiredImage.sha256(new byte[0]);
    check("digest.empty-vector",
        hex(empty).equals("e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"),
        "empty digest mismatch");
    // Reuse resets: a large input hashed after small ones matches a fresh digest.
    byte[] big = new byte[1 << 20];
    Arrays.fill(big, (byte) 0xA5);
    byte[] expect =
        java.security.MessageDigest.getInstance("SHA-256").digest(big);
    check("digest.reuse-resets",
        Arrays.equals(WiredImage.sha256(big), expect), "cached digest state leaks across calls");
    // Per-thread confinement: a second thread observes identical digests.
    final byte[][] other = new byte[1][];
    Thread t = new Thread(() -> {
      other[0] = WiredImage.sha256("abc".getBytes(StandardCharsets.UTF_8));
    });
    t.start();
    t.join(10000);
    check("digest.thread-confined", other[0] != null && hex(other[0]).equals(abc),
        "worker thread digest mismatch");
  }

  private static Object resolve(String symbol, Class<?> type) {
    try {
      return LinkerCondyBootstrap.bootstrap(null, "site", type, "u", "M", symbol);
    } catch (BootstrapMethodError e) {
      return e;
    }
  }

  private static String refusalOf(String symbol, Class<?> type) {
    Object out = resolve(symbol, type);
    return out instanceof BootstrapMethodError e ? e.getMessage() : null;
  }

  private static void positiveCondyMatrix() {
    LinkerCondyBootstrap.clearDemandMaterializer();
    LinkerCondyBootstrap.resetForTest();
    try {
      Done owner = new Done();
      Info infoOnly =
          Info.blockWithFormal(owner, 3, Abi.FUNCTION, "M.f", 0, 0, 1, 0, 0);
      Con conValue = Con.of0(1);
      Info conInfo =
          Info.blockWithFormal(owner, 4, Abi.FUNCTION, "M.k", 0, 0, 1, 0, 0);
      LinkerCondyBootstrap.publishInfo("M#f-info", infoOnly);
      LinkerCondyBootstrap.publish("M#k-value", conValue);
      LinkerCondyBootstrap.publish("M#k-both-v", conValue);
      LinkerCondyBootstrap.publishInfo("M#k-both-v", conInfo);

      // Value-only symbol: exact and widening types hit the value.
      check("condy.value-con", resolve("M#k-value", Con.class) == conValue,
          "value symbol must resolve its Con");
      check("condy.value-object", resolve("M#k-value", Object.class) == conValue,
          "Object-typed site must resolve the published value");
      // Info-only symbol: Info and Object hit the descriptor; Con refuses.
      check("condy.info-info", resolve("M#f-info", Info.class) == infoOnly,
          "descriptor symbol must resolve its Info");
      check("condy.info-object", resolve("M#f-info", Object.class) == infoOnly,
          "Object-typed site must resolve the published descriptor");
      // Both tables: probe order (VALUES first) is preserved per type.
      check("condy.both-con", resolve("M#k-both-v", Con.class) == conValue,
          "Con-typed site on a dual symbol must resolve the value");
      check("condy.both-info", resolve("M#k-both-v", Info.class) == conInfo,
          "Info-typed site on a dual symbol must resolve the descriptor");
      check("condy.both-object", resolve("M#k-both-v", Object.class) == conValue,
          "Object-typed site on a dual symbol must resolve the value first");

      // Negative: exact refusal messages are preserved.
      String wrongType = refusalOf("M#k-value", Info.class);
      check("condy.wrong-type-refuses",
          wrongType != null && wrongType.contains("is not a") && wrongType.contains("Info"),
          "wrong-type refusal changed: " + wrongType);
      String unknown = refusalOf("M#absent", Con.class);
      check("condy.unknown-refuses",
          unknown != null && unknown.contains("no settled immutable"),
          "unknown-symbol refusal changed: " + unknown);
      String needsTriple = refusalOf(null, Con.class);
      check("condy.null-symbol-refuses",
          needsTriple != null && needsTriple.contains("requires (unit, module, symbol)"),
          "null-symbol refusal changed: " + needsTriple);
      String badType;
      try {
        LinkerCondyBootstrap.bootstrap(null, "site", String.class, "u", "M", "M#k-value");
        badType = null;
      } catch (BootstrapMethodError e) {
        badType = e.getMessage();
      }
      check("condy.disallowed-type-refuses",
          badType != null && badType.contains("must be one of"),
          "disallowed-type refusal changed: " + badType);
      // A present-but-wrongly-typed entry never arms the demand hook path:
      // the hook would flip this flag if it ran.
      final boolean[] hooked = {false};
      LinkerCondyBootstrap.setDemandMaterializer(m -> {
        hooked[0] = true;
        return false;
      });
      try {
        check("condy.typed-miss-skips-hook", resolve("M#k-value", Info.class)
            instanceof BootstrapMethodError, "typed miss must still refuse");
        check("condy.hook-not-run-on-typed-entry", !hooked[0],
            "demand hook must not run for a present-but-wrongly-typed entry");
        check("condy.unknown-arms-hook", resolve("M#zz-missing", Con.class)
            instanceof BootstrapMethodError && hooked[0],
            "demand hook must run exactly on the both-miss path");
      } finally {
        LinkerCondyBootstrap.clearDemandMaterializer();
      }
    } finally {
      LinkerCondyBootstrap.resetForTest();
    }
  }

  private static byte[] moduleClass(String internal) {
    ClassDesc self = ClassDesc.ofInternalName(internal);
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
        ConstantDescs.CD_Object.arrayType(), info.arrayType());
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.return_();
      });
      clb.withMethodBody("run",
          MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int, fiber),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.ldc(Abi.DONE);
            cb.ireturn();
          });
      clb.withMethodBody("info", MethodTypeDesc.of(info, ConstantDescs.CD_int),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.aload(0);
            cb.iload(1);
            cb.ldc(Abi.FUNCTION);
            cb.ldc(internal.replace('/', '.'));
            cb.iconst_0();
            cb.iconst_0();
            cb.iconst_1();
            cb.iconst_0();
            cb.iconst_0();
            cb.invokestatic(ClassDesc.of("ghcjvm.rts.Info"), "blockWithFormal",
                MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Info"), ClassDesc.of("ghcjvm.rts.Code"),
                    ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_String,
                    ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int,
                    ConstantDescs.CD_int, ConstantDescs.CD_int));
            cb.areturn();
          });
    });
  }

  private static Map<String, Object> bindingId(String module, String name) {
    return Map.of(
        "entity", "binding", "module", module, "name", name, "ns", "v", "unit", "main");
  }

  private static byte[] manifest(String module, String klass,
      List<Map<String, Object>> bindings) {
    Map<String, Object> binding = Map.of("id", bindingId(module, "main"), "refs", List.of(),
        "kind", "function", "label", 0, "arity", 1, "arg_reps", List.of(), "result_reps",
        List.of("lifted"));
    return Json.render(Map.ofEntries(Map.entry("format", "ghc-jvm-link"), Map.entry("version", 2),
        Map.entry("rts_abi", Abi.RTS_ABI), Map.entry("unit", "main"),
        Map.entry("module", module), Map.entry("class", klass),
        Map.entry("bindings", bindings.isEmpty() ? List.of(binding) : bindings),
        Map.entry("imports", List.of()), Map.entry("statics", List.of()),
        Map.entry("constructors", List.of()), Map.entry("static_defs", List.of())))
        .getBytes(StandardCharsets.UTF_8);
  }

  private static Path scratch;
  private static int jarSeq;

  private static Path writeJar(Map<String, byte[]> files) throws Exception {
    Path jar = scratch.resolve("lane-fixture-" + (jarSeq++) + ".jar");
    try (JarOutputStream out = new JarOutputStream(Files.newOutputStream(jar))) {
      for (Map.Entry<String, byte[]> e : files.entrySet()) {
        out.putNextEntry(new JarEntry(e.getKey()));
        out.write(e.getValue());
        out.closeEntry();
      }
    }
    return jar;
  }

  private static void positiveSharedBootLink() throws Exception {
    // Shared-cache shape: the program jar carries the manifest + wired
    // image but NOT the class bytes; the shared parent loader does.
    byte[] bootClass = moduleClass("hs/main/Boot");
    byte[] bootManifest = manifest("Boot", "hs/main/Boot", List.of());
    Map<String, byte[]> full = new HashMap<>();
    full.put("hs/main/Boot.class", bootClass);
    full.put("hs/main/Boot.link.json", bootManifest);
    Linker probe = new Linker(full);
    CafRegistry.RUNTIME.resetForTest();
    Info probeInfo;
    try {
      probeInfo = probe.link("Boot", "main", 1, List.of(), List.of("lifted"));
    } finally {
      CafRegistry.RUNTIME.resetForTest();
    }
    check("boot.probe-linked", probeInfo.kind == Abi.FUNCTION, "kind=" + probeInfo.kind);
    byte[] image = probe.emitWiredImage();

    Path bootDir = Files.createTempDirectory(scratch, "boot-parent-");
    Path bootClassFile = bootDir.resolve("hs/main/Boot.class");
    Files.createDirectories(bootClassFile.getParent());
    Files.write(bootClassFile, bootClass);
    Map<String, byte[]> programOnly = new HashMap<>();
    programOnly.put("hs/main/Boot.link.json", bootManifest);
    programOnly.put(WiredImage.ENTRY, image);
    Path programJar = writeJar(programOnly);

    URLClassLoader parent =
        new URLClassLoader(new URL[] {bootDir.toUri().toURL()},
            JarMain.class.getClassLoader());
    Linker.bootParentForTests = parent;
    try (Main.LazyJar lazy = Main.LazyJar.scan(programJar.toString())) {
      Linker linker = new Linker(lazy);
      check("boot.sees-image", linker.hasWiredImage(), "no image");
      Info info;
      CafRegistry.RUNTIME.resetForTest();
      try {
        info = linker.link("Boot", "main", 1, List.of(), List.of("lifted"));
      } finally {
        CafRegistry.RUNTIME.resetForTest();
      }
      check("boot.parent-links", info.kind == Abi.FUNCTION, "kind=" + info.kind);
      check("boot.parent-verified",
          linker.bootVerifiedModules().contains("Boot"),
          "bootVerified=" + linker.bootVerifiedModules());
      check("boot.parent-cache-records",
          linker.verifiedParentBytesForTests() == 1,
          "parent-byte cache must record the plan-verified bytes");
      check("boot.no-program-inflation", lazy.inflatedEntries() == 2,
          "inflated=" + lazy.inflatedEntries());
      check("boot.defined", linker.definedShards().contains("Boot"),
          "defined=" + linker.definedShards());
    } finally {
      Linker.bootParentForTests = null;
      parent.close();
    }

    // Receipt skew: shared bytes differ from the recorded digest -> the
    // define-phase compare still refuses before any define.
    byte[] skewed = bootClass.clone();
    skewed[skewed.length - 1] = (byte) (skewed[skewed.length - 1] ^ 0xFF);
    Path skewDir = Files.createTempDirectory(scratch, "boot-skew-");
    Path skewFile = skewDir.resolve("hs/main/Boot.class");
    Files.createDirectories(skewFile.getParent());
    Files.write(skewFile, skewed);
    URLClassLoader skewParent =
        new URLClassLoader(new URL[] {skewDir.toUri().toURL()},
            JarMain.class.getClassLoader());
    Linker.bootParentForTests = skewParent;
    try (Main.LazyJar lazy = Main.LazyJar.scan(programJar.toString())) {
      Linker linker = new Linker(lazy);
      try {
        CafRegistry.RUNTIME.resetForTest();
        try {
          linker.link("Boot", "main", 1, List.of(), List.of("lifted"));
        } finally {
          CafRegistry.RUNTIME.resetForTest();
        }
        check("boot.skew-refuses", false, "linked skewed shared bytes");
      } catch (Loader.Rejected e) {
        check("boot.skew-refuses", e.getMessage() != null
            && e.getMessage().contains("shared boot class mismatch"), e.getMessage());
      }
      check("boot.skew-before-define", !linker.definedShards().contains("Boot"),
          "defined=" + linker.definedShards());
    } finally {
      Linker.bootParentForTests = null;
      skewParent.close();
    }
  }

  private static void negativeCorruptImage() throws Exception {
    // Structurally corrupt wired images refuse at parse, never silently downgrade.
    Map<String, byte[]> files = new HashMap<>();
    files.put(WiredImage.ENTRY, new byte[] {0x42, 0x00, 0x01});
    try {
      new Linker(files);
      check("image.corrupt-refuses", false, "parsed a corrupt wired image");
    } catch (Linker.Refused e) {
      check("image.corrupt-refuses", true, e.getMessage());
    } catch (Json.Refused e) {
      check("image.corrupt-refuses", false, "wrong refusal family: " + e.getMessage());
    }
    // Absent image keeps the legacy path: a manifest-only eager link verifies
    // and links end to end with no wired bytes anywhere.
    byte[] legClass = moduleClass("hs/main/Leg");
    byte[] legManifest = manifest("Leg", "hs/main/Leg", List.of());
    Map<String, byte[]> legFiles = new HashMap<>();
    legFiles.put("hs/main/Leg.class", legClass);
    legFiles.put("hs/main/Leg.link.json", legManifest);
    Linker leg = new Linker(legFiles);
    check("image.absent-no-wired", !leg.hasWiredImage(), "imageless link reports an image");
    CafRegistry.RUNTIME.resetForTest();
    Info legInfo;
    try {
      legInfo = leg.link("Leg", "main", 1, List.of(), List.of("lifted"));
    } finally {
      CafRegistry.RUNTIME.resetForTest();
    }
    check("image.absent-keeps-legacy", legInfo.kind == Abi.FUNCTION,
        "kind=" + legInfo.kind);
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: LinkerWiredColdCheck");
    }
    scratch = Files.createTempDirectory("linker-wired-cold-check-");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    Linker.bootParentForTests = null;
    try {
      regressionIndex();
      regressionDigest();
      positiveCondyMatrix();
      positiveSharedBootLink();
      negativeCorruptImage();
    } finally {
      Linker.bootParentForTests = null;
      LinkerCondyBootstrap.clearDemandMaterializer();
      LinkerCondyBootstrap.resetForTest();
      CafRegistry.RUNTIME.resetForTest();
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("linker-wired-cold-checks FAIL " + FAILURES);
      System.exit(1);
    }
    System.out.println("linker-wired-cold-checks " + checks);
  }
}
