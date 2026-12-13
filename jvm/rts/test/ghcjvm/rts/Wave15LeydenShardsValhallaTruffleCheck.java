// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Enumeration;
import java.util.HashMap;
import java.util.HexFormat;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * W15-4 unified verification and measurement harness (TODO line 38).
 *
 * <p>Covers all four sub-experiments end to end:
 *
 * <ol>
 *   <li>Lazy cold-shard loading: a synthetic four-module program (entry
 *       {@code E}, second root {@code S}, two cold {@code $fstableZC} CAF
 *       auxiliaries {@code C1}/{@code C2}) links identically in eager and
 *       lazy ({@code -Dghcjvm.lazyShards=true}) mode while lazy mode
 *       defines fewer classes; corrupted cold-shard bytes are still refused
 *       with {@code Loader.Rejected} in both modes (ADR 0012 §1 upfront
 *       {@code Loader.verify}); {@code materializeAuxiliary} completes the
 *       deferred wave with identical behavior.</li>
 *   <li>JDK 25 Project Leyden {@code -XX:AOTCache} (JEP 483/514/515): pins
 *       the {@link Reexec} allowlist, then runs a live record → create →
 *       use cycle on a real dynamically linked JVM-GHC executable JAR
 *       (built here from RTS classes plus the synthetic {@code E}
 *       program), asserting exit 0 and byte-identical stdout and reporting
 *       cold-e2e wall time before vs after the cache.</li>
 *   <li>Project Valhalla carrier probe: live {@code javac
 *       --enable-preview} probe decides whether the {@code value class}
 *       leg compiles (Temurin 25 GA rejects it — JEP 401 targets Valhalla
 *       EA, not JDK 25; standard 25 ships JEP 519 + JEP 514/515 Leyden).
 *       The identity-carrier leg always runs; when the value leg runs, its
 *       checksums must agree, and both legs report ns/op and bytes/op.</li>
 *   <li>Truffle-style guest engine: runs the isolated
 *       {@code jstg.guest} prototype (correctness self-checks plus
 *       unfused/fused/Pap/OSR benchmarks on this VM, plus GraalVM 25 when
 *       present) and differentially checks the same programs against
 *       {@link Dispatcher#run} (block-recursive sum; real {@link Pap} +
 *       {@link Apply} higher-order map).</li>
 * </ol>
 *
 * <p>Run (from the repository root, inside {@code nix develop}):
 * {@code java -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave15LeydenShardsValhallaTruffleCheck [leyden-out-dir]}.
 * Exits nonzero on any failure. Performance numbers are reported
 * observations, never gates (INV-TEST-002).
 */
public final class Wave15LeydenShardsValhallaTruffleCheck {
  private Wave15LeydenShardsValhallaTruffleCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  /** Report-only observation (never a gate): prints `note <name> <detail>`. */
  private static void note(String name, String detail) {
    System.out.println("note " + name + " " + detail);
  }

  public static void main(String[] args) throws Exception {
    Path leydenOut = args.length > 0
        ? Path.of(args[0])
        : Files.createTempDirectory("w15-leyden");
    lazyShardsLeg();
    leydenAotLeg(leydenOut);
    valhallaLeg();
    truffleLeg();
    System.out.println(
        "Wave15LeydenShardsValhallaTruffleCheck: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }

  // ============================================================ leg 1: lazy shards

  private static Map<String, Object> w15BindingId(String module, String name, String unit) {
    return Map.of("entity", "binding", "module", module, "name", name, "ns", "v", "unit", unit);
  }

  /** Entry module {@code E}: block-recursive word sum (n in w0, acc in w1). */
  private static byte[] w15ClassE() {
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
    ClassDesc self = ClassDesc.ofInternalName("hs/w15/E");
    ClassDesc words = ClassDesc.ofDescriptor("[J");
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
        ConstantDescs.CD_Object.arrayType(), info.arrayType());
    MethodTypeDesc block = MethodTypeDesc.of(info, code,
        ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_String,
        ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int,
        ConstantDescs.CD_int, ConstantDescs.CD_int);
    MethodTypeDesc infoOf = MethodTypeDesc.of(info, ConstantDescs.CD_int);
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.return_();
      });
      clb.withMethodBody("run", MethodTypeDesc.of(ConstantDescs.CD_int,
          ConstantDescs.CD_int, fiber), ClassFile.ACC_PUBLIC, cb -> {
            var done = cb.newLabel();
            var cont = cb.newLabel();
            // if (f.w[0] == 0) goto done
            cb.aload(2);
            cb.getfield(fiber, "w", words);
            cb.iconst_0();
            cb.laload();
            cb.lconst_0();
            cb.lcmp();
            cb.ifeq(done);
            // f.w[1] += f.w[0]
            cb.aload(2);
            cb.getfield(fiber, "w", words);
            cb.iconst_1();
            cb.aload(2);
            cb.getfield(fiber, "w", words);
            cb.iconst_1();
            cb.laload();
            cb.aload(2);
            cb.getfield(fiber, "w", words);
            cb.iconst_0();
            cb.laload();
            cb.ladd();
            cb.lastore();
            // f.w[0]--
            cb.aload(2);
            cb.getfield(fiber, "w", words);
            cb.iconst_0();
            cb.aload(2);
            cb.getfield(fiber, "w", words);
            cb.iconst_0();
            cb.laload();
            cb.lconst_1();
            cb.lsub();
            cb.lastore();
            // faithful fuel accounting: YIELD if exhausted (never at n=5000)
            cb.aload(2);
            cb.dup();
            cb.getfield(fiber, "fuel", ConstantDescs.CD_long);
            cb.lconst_1();
            cb.lsub();
            cb.putfield(fiber, "fuel", ConstantDescs.CD_long);
            cb.aload(2);
            cb.getfield(fiber, "fuel", ConstantDescs.CD_long);
            cb.lconst_0();
            cb.lcmp();
            cb.ifgt(cont);
            cb.ldc(Abi.YIELD);
            cb.ireturn();
            cb.labelBinding(cont);
            // f.next = this.info(0); return CONTINUE (block recursion)
            cb.aload(2);
            cb.aload(0);
            cb.iconst_0();
            cb.invokevirtual(self, "info", infoOf);
            cb.putfield(fiber, "next", info);
            cb.ldc(Abi.CONTINUE);
            cb.ireturn();
            cb.labelBinding(done);
            // f.w[0] = f.w[1]; return RETURN
            cb.aload(2);
            cb.getfield(fiber, "w", words);
            cb.iconst_0();
            cb.aload(2);
            cb.getfield(fiber, "w", words);
            cb.iconst_1();
            cb.laload();
            cb.lastore();
            cb.ldc(Abi.RETURN);
            cb.ireturn();
          });
      clb.withMethodBody("info", infoOf, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.iload(1);
        cb.ldc(Abi.FUNCTION);
        cb.ldc("E.run");
        cb.iconst_2();
        cb.iconst_0();
        cb.iconst_2();
        cb.iconst_0();
        cb.iconst_0();
        cb.invokestatic(info, "blockWithFormal", block);
        cb.areturn();
      });
    });
  }

  /** Second root {@code S}: constant word program (never run in the cold leg). */
  private static byte[] w15ClassS() {
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
        ConstantDescs.CD_Object.arrayType(), info.arrayType());
    MethodTypeDesc block = MethodTypeDesc.of(info, code,
        ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_String,
        ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int,
        ConstantDescs.CD_int, ConstantDescs.CD_int);
    MethodTypeDesc infoOf = MethodTypeDesc.of(info, ConstantDescs.CD_int);
    return ClassFile.of().build(ClassDesc.ofInternalName("hs/w15/S"), clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.return_();
      });
      clb.withMethodBody("run", MethodTypeDesc.of(ConstantDescs.CD_int,
          ConstantDescs.CD_int, fiber), ClassFile.ACC_PUBLIC, cb -> {
            cb.aload(2);
            cb.getfield(fiber, "w", ClassDesc.ofDescriptor("[J"));
            cb.iconst_0();
            cb.ldc(7L);
            cb.lastore();
            cb.ldc(Abi.RETURN);
            cb.ireturn();
          });
      clb.withMethodBody("info", infoOf, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.iload(1);
        cb.ldc(Abi.FUNCTION);
        cb.ldc("S.stop");
        cb.iconst_0();
        cb.iconst_0();
        cb.iconst_1();
        cb.iconst_0();
        cb.iconst_0();
        cb.invokestatic(info, "blockWithFormal", block);
        cb.areturn();
      });
    });
  }

  /** Cold auxiliary {@code C}: exposes one THUNK info for its fstable CAF. */
  private static byte[] w15ClassC(String module, String cafName, int label) {
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
        ConstantDescs.CD_Object.arrayType(), info.arrayType());
    MethodTypeDesc thunkInfo = MethodTypeDesc.of(info, code, ConstantDescs.CD_int, ConstantDescs.CD_String);
    MethodTypeDesc infoOf = MethodTypeDesc.of(info, ConstantDescs.CD_int);
    return ClassFile.of().build(ClassDesc.ofInternalName("hs/w15aux/" + module), clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.return_();
      });
      clb.withMethodBody("run", MethodTypeDesc.of(ConstantDescs.CD_int,
          ConstantDescs.CD_int, fiber), ClassFile.ACC_PUBLIC, cb -> {
            cb.ldc(Abi.RETURN);
            cb.ireturn();
          });
      clb.withMethodBody("info", infoOf, ClassFile.ACC_PUBLIC, cb -> {
        var hit = cb.newLabel();
        var miss = cb.newLabel();
        cb.iload(1);
        // `label` is a small int constant baked into this fixture builder.
        cb.bipush(label);
        cb.if_icmpne(miss);
        cb.labelBinding(hit);
        cb.aload(0);
        cb.iload(1);
        cb.ldc(module + "." + cafName);
        cb.invokestatic(info, "thunk", thunkInfo);
        cb.areturn();
        cb.labelBinding(miss);
        cb.aconst_null();
        cb.areturn();
      });
    });
  }

  private static byte[] w15Manifest(String module, String unit, String className,
      List<Object> bindings) {
    return Json.render(Map.ofEntries(
        Map.entry("format", "ghc-jvm-link"), Map.entry("version", 3),
        Map.entry("rts_abi", Abi.RTS_ABI), Map.entry("unit", unit),
        Map.entry("module", module), Map.entry("class", className),
        Map.entry("bindings", bindings), Map.entry("imports", List.of()),
        Map.entry("constructors", List.of()), Map.entry("statics", List.of()),
        Map.entry("static_defs", List.of()))).getBytes(StandardCharsets.UTF_8);
  }

  private static Map<String, Object> w15Fn(String module, String name, String unit,
      int label, int arity, List<String> argReps, List<String> resultReps) {
    return Map.of("id", w15BindingId(module, name, unit), "refs", List.of(),
        "kind", "function", "label", label, "arity", arity,
        "arg_reps", argReps, "result_reps", resultReps);
  }

  private static Map<String, Object> w15Caf(String module, String name, String unit, int label) {
    return Map.of("id", w15BindingId(module, name, unit), "refs", List.of(),
        "kind", "caf", "label", label);
  }

  private static byte[] w15ManifestFull(String module, String unit, String className,
      List<Object> bindings, List<Object> constructors, List<Object> statics,
      List<Object> staticDefs) {
    return Json.render(Map.ofEntries(
        Map.entry("format", "ghc-jvm-link"), Map.entry("version", 3),
        Map.entry("rts_abi", Abi.RTS_ABI), Map.entry("unit", unit),
        Map.entry("module", module), Map.entry("class", className),
        Map.entry("bindings", bindings), Map.entry("imports", List.of()),
        Map.entry("constructors", constructors), Map.entry("statics", statics),
        Map.entry("static_defs", staticDefs))).getBytes(StandardCharsets.UTF_8);
  }

  private static Map<String, Object> w15FnRefs(String module, String name, String unit,
      int label, int arity, List<String> argReps, List<String> resultReps, List<Object> refs) {
    return Map.of("id", w15BindingId(module, name, unit), "refs", refs,
        "kind", "function", "label", label, "arity", arity,
        "arg_reps", argReps, "result_reps", resultReps);
  }

  private static Map<String, Object> w15StaticBinding(String module, String name, String unit) {
    return Map.of("id", w15BindingId(module, name, unit), "refs", List.of(),
        "kind", "static", "label", 0);
  }

  private static Map<String, Object> w15Constructor(String module, String name, String unit,
      int tag, List<String> reps) {
    return Map.of("id", Map.of("entity", "constructor", "module", module, "name", name,
        "ns", "d", "unit", unit), "tag", tag, "field_reps", reps);
  }

  private static Map<String, Object> w15Slot(String module, String name, String unit) {
    return Map.of("id", w15BindingId(module, name, unit), "kind", "binding");
  }

  private static Map<String, Object> w15StaticDef(String module, String name, String unit,
      String conName, List<Object> args) {
    return Map.of("id", w15BindingId(module, name, unit),
        "con", Map.of("entity", "constructor", "module", module, "name", conName,
            "ns", "d", "unit", unit),
        "args", args);
  }

  /** Cold function auxiliary: a void function for demand-materialized foreign exports. */
  private static byte[] w15ClassCFunc(String module, String infoName) {
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
        ConstantDescs.CD_Object.arrayType(), info.arrayType());
    MethodTypeDesc block = MethodTypeDesc.of(info, code,
        ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_String,
        ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int,
        ConstantDescs.CD_int, ConstantDescs.CD_int);
    MethodTypeDesc infoOf = MethodTypeDesc.of(info, ConstantDescs.CD_int);
    return ClassFile.of().build(ClassDesc.ofInternalName("hs/w15aux/" + module), clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.return_();
      });
      clb.withMethodBody("run", MethodTypeDesc.of(ConstantDescs.CD_int,
          ConstantDescs.CD_int, fiber), ClassFile.ACC_PUBLIC, cb -> {
            cb.ldc(Abi.RETURN);
            cb.ireturn();
          });
      clb.withMethodBody("info", infoOf, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.iload(1);
        cb.ldc(Abi.FUNCTION);
        cb.ldc(infoName);
        cb.iconst_0();
        cb.iconst_0();
        cb.iconst_1();
        cb.iconst_0();
        cb.iconst_0();
        cb.invokestatic(info, "blockWithFormal", block);
        cb.areturn();
      });
    });
  }

  /**
   * The four-module universe: entry {@code E} (word sum), second root
   * {@code S} (constant), and two cold fstable CAF auxiliaries. Passing a
   * non-null {@code corruptC1} swaps in corrupted {@code C1} bytes for the
   * security leg.
   */
  private static Map<String, byte[]> w15Universe(byte[] corruptC1) {
    Map<String, byte[]> jar = new HashMap<>();
    jar.put("hs/w15/E.class", w15ClassE());
    jar.put("hs/w15/S.class", w15ClassS());
    byte[] c1 = corruptC1 != null ? corruptC1 : w15ClassC("C1", "$fstableZCc1", 5);
    jar.put("hs/w15aux/C1.class", c1);
    jar.put("hs/w15aux/C2.class", w15ClassC("C2", "$fstableZCc2", 5));
    jar.put("hs/w15/E.link.json", w15Manifest("E", "w15", "hs/w15/E",
        List.of(w15Fn("E", "run", "w15", 0, 2, List.of("word", "word"), List.of("word")))));
    jar.put("hs/w15/S.link.json", w15Manifest("S", "w15", "hs/w15/S",
        List.of(w15Fn("S", "stop", "w15", 0, 1, List.of(), List.of("lifted")))));
    jar.put("hs/w15aux/C1.link.json", w15Manifest("C1", "w15aux", "hs/w15aux/C1",
        List.of(w15Caf("C1", "$fstableZCc1", "w15aux", 5))));
    jar.put("hs/w15aux/C2.link.json", w15Manifest("C2", "w15aux", "hs/w15aux/C2",
        List.of(w15Caf("C2", "$fstableZCc2", "w15aux", 5))));
    return jar;
  }

  /**
   * P2 universe: eager {@code E}/{@code S} each own one static
   * ({@code s}=7, {@code t}=9) while cold {@code C1} (a void function
   * foreign export) and {@code C2} (a CAF) stay deferred. The entry and
   * second root reuse the proven sum/constant shapes; only their manifests
   * gain the static rows.
   */
  private static Map<String, byte[]> w15P2Universe() {
    Map<String, byte[]> jar = new HashMap<>();
    jar.put("hs/w15/E.class", w15ClassE());
    jar.put("hs/w15/S.class", w15ClassS());
    jar.put("hs/w15aux/C1.class", w15ClassCFunc("C1", "C1.export"));
    jar.put("hs/w15aux/C2.class", w15ClassC("C2", "$fstableZCc2", 5));
    Map<String, Object> eRun = w15FnRefs("E", "run", "w15", 0, 2,
        List.of("word", "word"), List.of("word"),
        List.of(w15BindingId("E", "s", "w15")));
    jar.put("hs/w15/E.link.json", w15ManifestFull("E", "w15", "hs/w15/E",
        List.of(eRun, w15StaticBinding("E", "s", "w15")),
        List.of(w15Constructor("E", "K", "w15", 1, List.of("int"))),
        List.of(w15Slot("E", "s", "w15")),
        List.of(w15StaticDef("E", "s", "w15", "K", List.of(Map.of("word", "7"))))));
    Map<String, Object> sStop = w15FnRefs("S", "stop", "w15", 0, 1,
        List.of(), List.of("lifted"),
        List.of(w15BindingId("S", "t", "w15")));
    jar.put("hs/w15/S.link.json", w15ManifestFull("S", "w15", "hs/w15/S",
        List.of(sStop, w15StaticBinding("S", "t", "w15")),
        List.of(w15Constructor("S", "K", "w15", 1, List.of("int"))),
        List.of(w15Slot("S", "t", "w15")),
        List.of(w15StaticDef("S", "t", "w15", "K", List.of(Map.of("word", "9"))))));
    jar.put("hs/w15aux/C1.link.json", w15Manifest("C1", "w15aux", "hs/w15aux/C1",
        List.of(Map.of("id", w15BindingId("C1", "$fstableZCc1", "w15aux"), "refs", List.of(),
            "kind", "function", "label", 0, "arity", 1,
            "arg_reps", List.of(), "result_reps", List.of()))));
    jar.put("hs/w15aux/C2.link.json", w15Manifest("C2", "w15aux", "hs/w15aux/C2",
        List.of(w15Caf("C2", "$fstableZCc2", "w15aux", 5))));
    return jar;
  }

  private static Info[] w15LinkUnion(Linker linker)
      throws Linker.Refused, Loader.Rejected, Json.Refused {
    return linker.linkUnion("E", "run", 2, List.of("word", "word"), List.of("word"),
        "S", "stop", 1, List.of(), List.of("lifted"));
  }

  private static long runEntry(Info entry, long n) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = n;
    f.w[1] = 0;
    f.next = entry;
    int st = Dispatcher.run(f);
    if (st != Abi.DONE) {
      throw new AssertionError("entry did not finish DONE, status=" + st);
    }
    return f.w[0];
  }

  private static String withProp(String key, String value, Runnable body) {
    String prior = System.getProperty(key);
    if (value == null) {
      System.clearProperty(key);
    } else {
      System.setProperty(key, value);
    }
    try {
      body.run();
      return prior;
    } finally {
      if (prior == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, prior);
      }
    }
  }

  private static void lazyShardsLeg() {
    final long n = 5000L;
    final long want = n * (n + 1) / 2;
    withProp("ghcjvm.allowUserFfi", "true", () -> withProp("ghcjvm.lazyShards", null, () -> {
      try {
        Linker eager = new Linker(w15Universe(null));
        Info[] infos = w15LinkUnion(eager);
        check("shards.eager.verified4", eager.verifiedShardCount() == 4,
            "verified=" + eager.verifiedShards());
        check("shards.eager.defined4", eager.definedShardCount() == 4,
            "defined=" + eager.definedShards());
        check("shards.eager.deferred0", eager.deferredShards().isEmpty(),
            "deferred=" + eager.deferredShards());
        check("shards.eager.entryShape",
            infos[0] != null && infos[0].kind == Abi.FUNCTION && infos[0].formalArity == 2
                && "E.run".equals(infos[0].name),
            "entry=" + (infos[0] == null ? "null" : infos[0].name));
        check("shards.eager.secondShape",
            infos[1] != null && infos[1].kind == Abi.FUNCTION && infos[1].formalArity == 1
                && "S.stop".equals(infos[1].name),
            "second=" + (infos[1] == null ? "null" : infos[1].name));
        long acc = runEntry(infos[0], n);
        check("shards.eager.runs", acc == want, "acc=" + acc + " want=" + want);
        check("shards.eager.auxNoop", eager.materializeAuxiliary() == 0,
            "materialize on eager link must be a no-op");
      } catch (Linker.Refused | Loader.Rejected | Json.Refused e) {
        throw new AssertionError("eager link failed: " + e, e);
      }
    }));
    withProp("ghcjvm.allowUserFfi", "true", () -> withProp("ghcjvm.lazyShards", "true", () -> {
      try {
        Linker lazy = new Linker(w15Universe(null));
        Info[] infos = w15LinkUnion(lazy);
        check("shards.lazy.verified4", lazy.verifiedShardCount() == 4,
            "verified=" + lazy.verifiedShards());
        check("shards.lazy.defined2", lazy.definedShardCount() == 2,
            "defined=" + lazy.definedShards());
        check("shards.lazy.deferredC",
            lazy.deferredShards().size() == 2
                && lazy.deferredShards().contains("C1")
                && lazy.deferredShards().contains("C2"),
            "deferred=" + lazy.deferredShards());
        check("shards.lazy.entryShape",
            infos[0] != null && infos[0].kind == Abi.FUNCTION && infos[0].formalArity == 2
                && "E.run".equals(infos[0].name),
            "entry=" + (infos[0] == null ? "null" : infos[0].name));
        long acc = runEntry(infos[0], n);
        check("shards.lazy.runsIdentical", acc == want, "acc=" + acc + " want=" + want);
        int materialized = lazy.materializeAuxiliary();
        check("shards.lazy.materialized2", materialized == 2, "materialized=" + materialized);
        check("shards.lazy.defined4After", lazy.definedShardCount() == 4,
            "defined=" + lazy.definedShards());
        check("shards.lazy.deferred0After", lazy.deferredShards().isEmpty(),
            "deferred=" + lazy.deferredShards());
        check("shards.lazy.auxNoop2", lazy.materializeAuxiliary() == 0,
            "second materialize must be a no-op");
        long acc2 = runEntry(infos[0], n);
        check("shards.lazy.runsAfterMaterialize", acc2 == want, "acc=" + acc2);
      } catch (Linker.Refused | Loader.Rejected | Json.Refused e) {
        throw new AssertionError("lazy link failed: " + e, e);
      }
    }));
    // Corrupt the class-file magic: the bytes no longer parse, so the
    // upfront Loader.check refuses them in both modes before any define.
    // (A single-bit flip deep in the constant pool can survive the
    // structural checks and fail later at define/link time instead, which
    // would not pin the upfront ADR 0012 §1 confinement this leg proves.)
    byte[] corrupt = w15ClassC("C1", "$fstableZCc1", 5).clone();
    corrupt[0] = 0x00;
    corrupt[1] = 0x00;
    corrupt[2] = 0x00;
    corrupt[3] = 0x00;
    withProp("ghcjvm.allowUserFfi", "true", () -> withProp("ghcjvm.lazyShards", null, () -> {
      Linker eager = null;
      try {
        eager = new Linker(w15Universe(corrupt));
        w15LinkUnion(eager);
        check("shards.eager.corruptRefused", false, "corrupt C1 linked without refusal");
      } catch (Loader.Rejected rejected) {
        check("shards.eager.corruptRefused", true, "");
        if (eager != null) {
          check("shards.eager.corruptDefined0", eager.definedShardCount() == 0,
              "defined=" + eager.definedShards());
        }
      } catch (Linker.Refused | Json.Refused e) {
        check("shards.eager.corruptRefused", false, "wrong refusal: " + e);
      }
    }));
    withProp("ghcjvm.allowUserFfi", "true", () -> withProp("ghcjvm.lazyShards", "true", () -> {
      Linker lazy = null;
      try {
        lazy = new Linker(w15Universe(corrupt));
        w15LinkUnion(lazy);
        check("shards.lazy.corruptRefused", false, "corrupt C1 linked without refusal");
      } catch (Loader.Rejected rejected) {
        check("shards.lazy.corruptRefused", true, "");
        if (lazy != null) {
          check("shards.lazy.corruptDefined0", lazy.definedShardCount() == 0,
              "defined=" + lazy.definedShards());
        }
      } catch (Linker.Refused | Json.Refused e) {
        check("shards.lazy.corruptRefused", false, "wrong refusal: " + e);
      }
    }));
    withProp("ghcjvm.allowUserFfi", "true", () -> withProp("ghcjvm.lazyShards", "true", () -> {
      try {
        Map<String, byte[]> single = new HashMap<>();
        single.put("hs/w15/E.class", w15ClassE());
        single.put("hs/w15/E.link.json", w15Manifest("E", "w15", "hs/w15/E",
            List.of(w15Fn("E", "run", "w15", 0, 2, List.of("word", "word"), List.of("word")))));
        Linker linker = new Linker(single);
        Info entry = linker.link("E", "run", 2, List.of("word", "word"), List.of("word"));
        check("shards.single.lazyNoCold",
            linker.deferredShards().isEmpty() && linker.definedShardCount() == 1,
            "deferred=" + linker.deferredShards() + " defined=" + linker.definedShards());
        long acc = runEntry(entry, n);
        check("shards.single.runs", acc == want, "acc=" + acc);
      } catch (Linker.Refused | Loader.Rejected | Json.Refused e) {
        throw new AssertionError("single link failed: " + e, e);
      }
    }));
    p2StaticIdempotency(n, want);
    p2DemandForeignExport();
    p1AuxArityRefusal();
    p2StubDemandBinds();
    p3SuccessiveEagerLink(n, want);
    p3SuccessiveLazyLink(n, want);
  }

  /**
   * P2: incremental static construction is idempotent across eager and cold
   * waves. Two eager statics ({@code E.s}=7, {@code S.t}=9) build in phase
   * one; materializing cold shards {@code [C1, C2]} must not rebuild them
   * (no {@code Refused: static built twice}) while resolving exactly.
   */
  private static void p2StaticIdempotency(long n, long want) {
    withProp("ghcjvm.allowUserFfi", "true", () -> withProp("ghcjvm.lazyShards", "true", () -> {
      try {
        Linker linker = new Linker(w15P2Universe());
        Info[] infos = w15LinkUnion(linker);
        check("shards.p2.eagerDefined2", linker.definedShardCount() == 2,
            "defined=" + linker.definedShards());
        check("shards.p2.deferredC",
            linker.deferredShards().size() == 2
                && linker.deferredShards().contains("C1")
                && linker.deferredShards().contains("C2"),
            "deferred=" + linker.deferredShards());
        long acc = runEntry(infos[0], n);
        check("shards.p2.runsBefore", acc == want, "acc=" + acc);
        int materialized = 0;
        try {
          materialized = linker.materializeAuxiliary();
        } catch (Linker.Refused refused) {
          check("shards.p2.noRefused", false, String.valueOf(refused));
          return;
        }
        check("shards.p2.materialized2", materialized == 2, "materialized=" + materialized);
        check("shards.p2.defined4After", linker.definedShardCount() == 4,
            "defined=" + linker.definedShards());
        check("shards.p2.deferred0After", linker.deferredShards().isEmpty(),
            "deferred=" + linker.deferredShards());
        check("shards.p2.auxNoop2", linker.materializeAuxiliary() == 0,
            "second materialize must be a no-op");
        long have7 = -1;
        long have9 = -1;
        for (Object value : linker.staticsSnapshot()) {
          if (value instanceof Con.W1 w1) {
            if (w1.w0 == 7L) {
              have7 = 7L;
            } else if (w1.w0 == 9L) {
              have9 = 9L;
            }
          }
        }
        check("shards.p2.staticS7", have7 == 7L, "s≠7");
        check("shards.p2.staticT9", have9 == 9L, "t≠9");
        long acc2 = runEntry(infos[0], n);
        check("shards.p2.runsAfter", acc2 == want, "acc=" + acc2);
      } catch (Linker.Refused | Loader.Rejected | Json.Refused e) {
        throw new AssertionError("p2 static idempotency failed: " + e, e);
      }
    }));
  }

  /**
   * P2: a cold-shard foreign export demand-materializes on lookup. {@code C1}
   * defines a void function export never referenced from {@code Main}; it
   * starts deferred, resolves through {@code MallocOps} without an explicit
   * {@code materializeAuxiliary()} call, and returns exactly.
   */
  private static void p2DemandForeignExport() {
    withProp("ghcjvm.allowUserFfi", "true", () -> withProp("ghcjvm.lazyShards", "true", () -> {
      try {
        Linker linker = new Linker(w15P2Universe());
        w15LinkUnion(linker);
        check("shards.p2demand.deferredC1", linker.deferredShards().contains("C1"),
            "deferred=" + linker.deferredShards());
        Object result = MallocOps.invokeForeign("c1", "->void", new Object[0]);
        check("shards.p2demand.voidResult", result == null, "result=" + result);
        check("shards.p2demand.materialized",
            !linker.deferredShards().contains("C1") && linker.definedShards().contains("C1"),
            "deferred=" + linker.deferredShards() + " defined=" + linker.definedShards());
        check("shards.p2demand.deferred0AfterC", !linker.deferredShards().contains("C1"),
            "deferred=" + linker.deferredShards());
      } catch (Linker.Refused | Loader.Rejected | Json.Refused e) {
        throw new AssertionError("p2 demand link failed: " + e, e);
      }
    }));
  }

  /**
   * W15-FIX2 P1: a cold shard with a bad manifest foreign-export arity
   * (formal 1 vs manifest 2) must fail loudly on every path, publish nothing,
   * and latch the refusal. {@code C1}'s class exposes formal arity 1 while
   * its manifest claims arity 2. {@code invokeForeign("c1", ...)} (demand
   * hook) and {@code materializeAuxiliary()} must both refuse with
   * {@code REFUSED}/arity diagnostics, {@code "c1"} must stay unpublished in
   * {@code MallocOps} (an execution returning {@code null} would prove it
   * leaked), and retries must refuse again instead of returning {@code 0}.
   */
  private static void p1AuxArityRefusal() {
    withProp("ghcjvm.allowUserFfi", "true", () -> withProp("ghcjvm.lazyShards", "true", () -> {
      Linker linker;
      try {
        linker = new Linker(w15BadArityUniverse());
        w15LinkUnion(linker);
      } catch (Linker.Refused | Loader.Rejected | Json.Refused e) {
        throw new AssertionError("p1 lazy link failed: " + e, e);
      }
      check("shards.p1.deferredC1", linker.deferredShards().contains("C1"),
          "deferred=" + linker.deferredShards());
      // Demand path first: the hook must refuse loudly, never execute c1.
      try {
        Object result = MallocOps.invokeForeign("c1", "->void", new Object[0]);
        check("shards.p1.demandRefuses", false,
            "invokeForeign executed a bad-arity export instead of refusing, result=" + result);
      } catch (IllegalStateException e) {
        String msg = String.valueOf(e.getMessage());
        check("shards.p1.demandRefuses",
            msg.contains("REFUSED") || msg.contains("arity"), "message=" + msg);
      } catch (RuntimeException e) {
        check("shards.p1.demandRefuses", false, "wrong unchecked refusal: " + e);
      }
      // Explicit wave must refuse with the arity diagnostic.
      try {
        int done = linker.materializeAuxiliary();
        check("shards.p1.materializeRefuses", false,
            "materializeAuxiliary returned " + done + " instead of refusing");
      } catch (Linker.Refused e) {
        check("shards.p1.materializeRefuses", String.valueOf(e.getMessage()).contains("arity"),
            "message=" + e.getMessage());
      } catch (Loader.Rejected | Json.Refused e) {
        check("shards.p1.materializeRefuses", false, "wrong refusal: " + e);
      }
      // Retry must refuse again: never a silent 0, never an execution.
      try {
        int done = linker.materializeAuxiliary();
        check("shards.p1.retryRefuses", false,
            "second materializeAuxiliary returned " + done + " instead of refusing");
      } catch (Linker.Refused e) {
        check("shards.p1.retryRefuses", true, "");
      } catch (Loader.Rejected | Json.Refused e) {
        check("shards.p1.retryRefuses", false, "wrong refusal: " + e);
      }
      try {
        Object result = MallocOps.invokeForeign("c1", "->void", new Object[0]);
        check("shards.p1.retryDemandRefuses", false,
            "second invokeForeign executed instead of refusing, result=" + result);
      } catch (IllegalStateException e) {
        String msg = String.valueOf(e.getMessage());
        check("shards.p1.retryDemandRefuses",
            msg.contains("REFUSED") || msg.contains("arity"), "message=" + msg);
      } catch (RuntimeException e) {
        check("shards.p1.retryDemandRefuses", false, "wrong unchecked refusal: " + e);
      }
      // The selective export wave shares the latch and must refuse as well.
      try {
        int done = linker.materializeDeferredForeignExports();
        check("shards.p1.selectiveRefuses", false,
            "selective wave returned " + done + " instead of refusing");
      } catch (Linker.Refused e) {
        check("shards.p1.selectiveRefuses", true, "");
      } catch (Loader.Rejected | Json.Refused e) {
        check("shards.p1.selectiveRefuses", false, "wrong refusal: " + e);
      }
      MallocOps.clearForeignExports();
      MallocOps.clearDemandMaterializer();
    }));
  }

  /**
   * W15-FIX2 P2: the native C export-stub installation path demand-
   * materializes a cold {@code foreign export} without any prior {@code
   * invokeForeign} or {@code materializeAuxiliary} call, while a pure-
   * Haskell cold shard without {@code foreignExports} stays deferred. The
   * fixture links {@code E}/{@code S} eagerly, defers export shard
   * {@code C1} plus a pure exception-CAF cold shard, then calls {@code
   * MallocOps.ensureUserStubsPublished()} (the same entry point the native
   * {@code __ghcjvm_export_*} pointer binding uses). Only the export shard
   * may define; the pure shard stays deferred.
   */
  private static void p2StubDemandBinds() {
    withProp("ghcjvm.allowUserFfi", "true", () -> withProp("ghcjvm.lazyShards", "true", () -> {
      Linker linker;
      try {
        linker = new Linker(w15StubUniverse());
        w15LinkUnion(linker);
      } catch (Linker.Refused | Loader.Rejected | Json.Refused e) {
        throw new AssertionError("p2 stub link failed: " + e, e);
      }
      check("shards.p2stub.deferredC1", linker.deferredShards().contains("C1"),
          "deferred=" + linker.deferredShards());
      check("shards.p2stub.deferredPure",
          linker.deferredShards().contains("GHC.Internal.Exception.Type"),
          "deferred=" + linker.deferredShards());
      int before = linker.definedShardCount();
      // Native stub installation path: no invokeForeign, no materialize yet.
      MallocOps.ensureUserStubsPublished();
      check("shards.p2stub.c1Materialized",
          linker.definedShards().contains("C1") && !linker.deferredShards().contains("C1"),
          "deferred=" + linker.deferredShards() + " defined=" + linker.definedShards());
      check("shards.p2stub.pureStaysDeferred",
          linker.deferredShards().contains("GHC.Internal.Exception.Type")
              && !linker.definedShards().contains("GHC.Internal.Exception.Type"),
          "deferred=" + linker.deferredShards() + " defined=" + linker.definedShards());
      check("shards.p2stub.definedGrowsOne", linker.definedShardCount() == before + 1,
          "before=" + before + " defined=" + linker.definedShards());
      check("shards.p2stub.noExportsDeferred", !linker.deferredHasForeignExports(),
          "deferred=" + linker.deferredShards());
      try {
        Object result = MallocOps.invokeForeign("c1", "->void", new Object[0]);
        check("shards.p2stub.c1Executes", result == null, "result=" + result);
      } catch (RuntimeException e) {
        check("shards.p2stub.c1Executes", false, "invokeForeign refused after stub demand: " + e);
      }
      MallocOps.clearForeignExports();
      MallocOps.clearDemandMaterializer();
    }));
  }

  /**
   * W15-FIX3 P2: successive links in one JVM. Lazy Linker A (stub universe
   * with deferred exports, hook armed) stays strongly reachable while
   * Linker B links the same universe eagerly. B's initial export
   * registration must not re-enter A's hook (no {@code CAF link stage
   * active} clash); B links fully and runs exactly.
   */
  private static void p3SuccessiveEagerLink(long n, long want) {
    withProp("ghcjvm.allowUserFfi", "true", () -> withProp("ghcjvm.lazyShards", "true", () -> {
      Linker lazyA;
      try {
        lazyA = new Linker(w15StubUniverse());
        w15LinkUnion(lazyA);
      } catch (Linker.Refused | Loader.Rejected | Json.Refused e) {
        throw new AssertionError("p3 eager: lazy A link failed: " + e, e);
      }
      check("shards.p3eager.aDeferredC1", lazyA.deferredShards().contains("C1"),
          "deferred=" + lazyA.deferredShards());
      check("shards.p3eager.aHookArmed", lazyA.deferredHasForeignExports(),
          "deferred=" + lazyA.deferredShards());
      java.util.List<Linker> retain = new java.util.ArrayList<>();
      retain.add(lazyA);
      withProp("ghcjvm.lazyShards", null, () -> {
        try {
          Linker eagerB = new Linker(w15StubUniverse());
          Info[] infos;
          try {
            infos = w15LinkUnion(eagerB);
          } catch (IllegalStateException e) {
            check("shards.p3eager.noStageClash", false,
                "eager B re-entered A's hook: " + e);
            return;
          }
          check("shards.p3eager.noStageClash", true, "");
          check("shards.p3eager.bDefined4", eagerB.definedShardCount() == 4,
              "defined=" + eagerB.definedShards());
          check("shards.p3eager.bDeferred0", eagerB.deferredShards().isEmpty(),
              "deferred=" + eagerB.deferredShards());
          check("shards.p3eager.bEntryShape",
              infos[0] != null && infos[0].kind == Abi.FUNCTION && infos[0].formalArity == 2
                  && "E.run".equals(infos[0].name),
              "entry=" + (infos[0] == null ? "null" : infos[0].name));
          long acc = runEntry(infos[0], n);
          check("shards.p3eager.bRuns", acc == want, "acc=" + acc + " want=" + want);
          check("shards.p3eager.aStillRetained",
              retain.size() == 1 && retain.get(0) == lazyA
                  && lazyA.deferredShards().contains("C1"),
              "A must stay strongly reachable with its cold shard");
        } catch (Linker.Refused | Loader.Rejected | Json.Refused e) {
          check("shards.p3eager.noStageClash", false, "eager B refused: " + e);
        } finally {
          MallocOps.clearForeignExports();
          MallocOps.clearDemandMaterializer();
        }
      });
      check("shards.p3eager.retainA", retain.size() == 1 && retain.get(0) == lazyA,
          "lazy A must stay reachable across the eager link");
      MallocOps.clearForeignExports();
      MallocOps.clearDemandMaterializer();
    }));
  }

  /**
   * W15-FIX3 P2: successive lazy links in one JVM. Lazy Linker A (deferred
   * exports, hook armed) stays strongly reachable while Linker B lazily
   * links a universe with one eager export alongside one deferred export.
   * B's eager registration inside its link stage must not re-enter A's
   * hook; B then shows the exact deferred set and its own demand path
   * materializes the cold export while the pure shard stays deferred.
   */
  private static void p3SuccessiveLazyLink(long n, long want) {
    withProp("ghcjvm.allowUserFfi", "true", () -> withProp("ghcjvm.lazyShards", "true", () -> {
      Linker lazyA;
      try {
        lazyA = new Linker(w15StubUniverse());
        w15LinkUnion(lazyA);
      } catch (Linker.Refused | Loader.Rejected | Json.Refused e) {
        throw new AssertionError("p3 lazy: lazy A link failed: " + e, e);
      }
      check("shards.p3lazy.aDeferredC1", lazyA.deferredShards().contains("C1"),
          "deferred=" + lazyA.deferredShards());
      java.util.List<Linker> retain = new java.util.ArrayList<>();
      retain.add(lazyA);
      Linker lazyB;
      try {
        lazyB = new Linker(w15StubUniverseEagerCold());
      } catch (Linker.Refused | Json.Refused e) {
        throw new AssertionError("p3 lazy: B construction failed: " + e, e);
      }
      Info[] infos;
      try {
        infos = w15LinkUnion(lazyB);
      } catch (IllegalStateException e) {
        check("shards.p3lazy.noStageClash", false,
            "lazy B re-entered A's hook: " + e);
        MallocOps.clearForeignExports();
        MallocOps.clearDemandMaterializer();
        return;
      } catch (Linker.Refused | Loader.Rejected | Json.Refused e) {
        check("shards.p3lazy.noStageClash", false, "lazy B refused: " + e);
        MallocOps.clearForeignExports();
        MallocOps.clearDemandMaterializer();
        return;
      }
      check("shards.p3lazy.noStageClash", true, "");
      check("shards.p3lazy.bDefined2", lazyB.definedShardCount() == 2,
          "defined=" + lazyB.definedShards());
      check("shards.p3lazy.bDeferredC1", lazyB.deferredShards().contains("C1"),
          "deferred=" + lazyB.deferredShards());
      check("shards.p3lazy.bDeferredPure",
          lazyB.deferredShards().contains("GHC.Internal.Exception.Type"),
          "deferred=" + lazyB.deferredShards());
      check("shards.p3lazy.bHookArmed", lazyB.deferredHasForeignExports(),
          "deferred=" + lazyB.deferredShards());
      long acc = runEntry(infos[0], n);
      check("shards.p3lazy.bRuns", acc == want, "acc=" + acc + " want=" + want);
      int before = lazyB.definedShardCount();
      try {
        Object result = MallocOps.invokeForeign("c1", "->void", new Object[0]);
        check("shards.p3lazy.c1Executes", result == null, "result=" + result);
      } catch (RuntimeException e) {
        check("shards.p3lazy.c1Executes", false, "demand on B refused: " + e);
      }
      check("shards.p3lazy.c1Materialized",
          lazyB.definedShards().contains("C1") && !lazyB.deferredShards().contains("C1"),
          "deferred=" + lazyB.deferredShards() + " defined=" + lazyB.definedShards());
      check("shards.p3lazy.pureStaysDeferred",
          lazyB.deferredShards().contains("GHC.Internal.Exception.Type")
              && !lazyB.definedShards().contains("GHC.Internal.Exception.Type"),
          "deferred=" + lazyB.deferredShards() + " defined=" + lazyB.definedShards());
      check("shards.p3lazy.definedGrowsOne", lazyB.definedShardCount() == before + 1,
          "before=" + before + " defined=" + lazyB.definedShards());
      check("shards.p3lazy.noExportsDeferred", !lazyB.deferredHasForeignExports(),
          "deferred=" + lazyB.deferredShards());
      check("shards.p3lazy.aStillRetained",
          retain.size() == 1 && retain.get(0) == lazyA,
          "lazy A must stay reachable across the lazy link");
      MallocOps.clearForeignExports();
      MallocOps.clearDemandMaterializer();
    }));
  }

  /**
   * W15-FIX3 P2 fixture: the stub universe plus one eager {@code foreign
   * export} in the entry module. {@code E} gains {@code $fstableZCeager}
   * (label 1; the {@code E} class answers every label with the proven
   * arity-2 run block, so validation passes) while cold export {@code C1}
   * and the pure exception-CAF shard stay deferred. A lazy link therefore
   * registers one export eagerly inside its link stage and stashes one.
   */
  private static Map<String, byte[]> w15StubUniverseEagerCold() {
    Map<String, byte[]> jar = new HashMap<>();
    jar.put("hs/w15/E.class", w15ClassE());
    jar.put("hs/w15/S.class", w15ClassS());
    jar.put("hs/w15aux/C1.class", w15ClassCFunc("C1", "C1.export"));
    jar.put("hs/base/GHC/Internal/Exception/Type.class",
        w15ClassCAt("hs/base/GHC/Internal/Exception/Type",
            "GHC.Internal.Exception.Type.underflowException", 5));
    Map<String, Object> eRun = w15FnRefs("E", "run", "w15", 0, 2,
        List.of("word", "word"), List.of("word"),
        List.of(w15BindingId("E", "s", "w15")));
    Map<String, Object> eEager = Map.of("id", w15BindingId("E", "$fstableZCeager", "w15"),
        "refs", List.of(), "kind", "function", "label", 1, "arity", 2,
        "arg_reps", List.of("word", "word"), "result_reps", List.of("word"));
    jar.put("hs/w15/E.link.json", w15ManifestFull("E", "w15", "hs/w15/E",
        List.of(eRun, eEager, w15StaticBinding("E", "s", "w15")),
        List.of(w15Constructor("E", "K", "w15", 1, List.of("int"))),
        List.of(w15Slot("E", "s", "w15")),
        List.of(w15StaticDef("E", "s", "w15", "K", List.of(Map.of("word", "7"))))));
    Map<String, Object> sStop = w15FnRefs("S", "stop", "w15", 0, 1,
        List.of(), List.of("lifted"),
        List.of(w15BindingId("S", "t", "w15")));
    jar.put("hs/w15/S.link.json", w15ManifestFull("S", "w15", "hs/w15/S",
        List.of(sStop, w15StaticBinding("S", "t", "w15")),
        List.of(w15Constructor("S", "K", "w15", 1, List.of("int"))),
        List.of(w15Slot("S", "t", "w15")),
        List.of(w15StaticDef("S", "t", "w15", "K", List.of(Map.of("word", "9"))))));
    jar.put("hs/w15aux/C1.link.json", w15Manifest("C1", "w15aux", "hs/w15aux/C1",
        List.of(Map.of("id", w15BindingId("C1", "$fstableZCc1", "w15aux"), "refs", List.of(),
            "kind", "function", "label", 0, "arity", 1,
            "arg_reps", List.of(), "result_reps", List.of()))));
    jar.put("hs/base/GHC/Internal/Exception/Type.link.json",
        w15Manifest("GHC.Internal.Exception.Type", "base",
            "hs/base/GHC/Internal/Exception/Type",
            List.of(w15Caf("GHC.Internal.Exception.Type", "underflowException", "base", 5))));
    return jar;
  }

  /**
   * W15-FIX2 P1 fixture: the P2 universe with a tampered {@code C1}
   * manifest claiming arity 2 while the {@code C1} class exposes formal
   * arity 1, so the deferred formal-arity cross-check must refuse.
   */
  private static Map<String, byte[]> w15BadArityUniverse() {
    Map<String, byte[]> jar = w15P2Universe();
    jar.put("hs/w15aux/C1.link.json", w15Manifest("C1", "w15aux", "hs/w15aux/C1",
        List.of(Map.of("id", w15BindingId("C1", "$fstableZCc1", "w15aux"), "refs", List.of(),
            "kind", "function", "label", 0, "arity", 2,
            "arg_reps", List.of("word", "word"), "result_reps", List.of()))));
    return jar;
  }

  /**
   * Cold CAF class builder at an arbitrary internal class name (W15-FIX2
   * P2 fixture support): exposes one THUNK info for a cold auxiliary CAF,
   * mirroring {@link #w15ClassC} without the {@code hs/w15aux} prefix.
   */
  private static byte[] w15ClassCAt(String internalName, String infoName, int label) {
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
        ConstantDescs.CD_Object.arrayType(), info.arrayType());
    MethodTypeDesc thunkInfo = MethodTypeDesc.of(info, code, ConstantDescs.CD_int, ConstantDescs.CD_String);
    MethodTypeDesc infoOf = MethodTypeDesc.of(info, ConstantDescs.CD_int);
    return ClassFile.of().build(ClassDesc.ofInternalName(internalName), clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.return_();
      });
      clb.withMethodBody("run", MethodTypeDesc.of(ConstantDescs.CD_int,
          ConstantDescs.CD_int, fiber), ClassFile.ACC_PUBLIC, cb -> {
            cb.ldc(Abi.RETURN);
            cb.ireturn();
          });
      clb.withMethodBody("info", infoOf, ClassFile.ACC_PUBLIC, cb -> {
        var hit = cb.newLabel();
        var miss = cb.newLabel();
        cb.iload(1);
        cb.bipush(label);
        cb.if_icmpne(miss);
        cb.labelBinding(hit);
        cb.aload(0);
        cb.iload(1);
        cb.ldc(infoName);
        cb.invokestatic(info, "thunk", thunkInfo);
        cb.areturn();
        cb.labelBinding(miss);
        cb.aconst_null();
        cb.areturn();
      });
    });
  }

  /**
   * W15-FIX2 P2 fixture: eager {@code E}/{@code S} (the proven sum/constant
   * shapes with statics), one cold function foreign export {@code C1}, and
   * one pure-Haskell cold CAF shard (an exception-CAF auxiliary with no
   * {@code $fstableZC} name, hence no {@code MallocOps} export) that must
   * stay deferred while the export shard demand-materializes.
   */
  private static Map<String, byte[]> w15StubUniverse() {
    Map<String, byte[]> jar = new HashMap<>();
    jar.put("hs/w15/E.class", w15ClassE());
    jar.put("hs/w15/S.class", w15ClassS());
    jar.put("hs/w15aux/C1.class", w15ClassCFunc("C1", "C1.export"));
    jar.put("hs/base/GHC/Internal/Exception/Type.class",
        w15ClassCAt("hs/base/GHC/Internal/Exception/Type",
            "GHC.Internal.Exception.Type.underflowException", 5));
    Map<String, Object> eRun = w15FnRefs("E", "run", "w15", 0, 2,
        List.of("word", "word"), List.of("word"),
        List.of(w15BindingId("E", "s", "w15")));
    jar.put("hs/w15/E.link.json", w15ManifestFull("E", "w15", "hs/w15/E",
        List.of(eRun, w15StaticBinding("E", "s", "w15")),
        List.of(w15Constructor("E", "K", "w15", 1, List.of("int"))),
        List.of(w15Slot("E", "s", "w15")),
        List.of(w15StaticDef("E", "s", "w15", "K", List.of(Map.of("word", "7"))))));
    Map<String, Object> sStop = w15FnRefs("S", "stop", "w15", 0, 1,
        List.of(), List.of("lifted"),
        List.of(w15BindingId("S", "t", "w15")));
    jar.put("hs/w15/S.link.json", w15ManifestFull("S", "w15", "hs/w15/S",
        List.of(sStop, w15StaticBinding("S", "t", "w15")),
        List.of(w15Constructor("S", "K", "w15", 1, List.of("int"))),
        List.of(w15Slot("S", "t", "w15")),
        List.of(w15StaticDef("S", "t", "w15", "K", List.of(Map.of("word", "9"))))));
    jar.put("hs/w15aux/C1.link.json", w15Manifest("C1", "w15aux", "hs/w15aux/C1",
        List.of(Map.of("id", w15BindingId("C1", "$fstableZCc1", "w15aux"), "refs", List.of(),
            "kind", "function", "label", 0, "arity", 1,
            "arg_reps", List.of(), "result_reps", List.of()))));
    jar.put("hs/base/GHC/Internal/Exception/Type.link.json",
        w15Manifest("GHC.Internal.Exception.Type", "base",
            "hs/base/GHC/Internal/Exception/Type",
            List.of(w15Caf("GHC.Internal.Exception.Type", "underflowException", "base", 5))));
    return jar;
  }

  /**
   * Real dynamically linked JVM-GHC program entry: reads its own JAR (via
   * {@code -Dw15.jar}), links the synthetic {@code E} program with the
   * real {@link Linker}/{@link Loader}/{@link Dispatcher}, and prints the
   * deterministic sum. Every launch cold-links before it runs, which is
   * what the Leyden cycle below trains on.
   */
  public static final class LeydenMain {
    public static void main(String[] args) throws Exception {
      String jarPath = System.getProperty("w15.jar");
      if (jarPath == null) {
        throw new IllegalStateException("REFUSED: -Dw15.jar is required");
      }
      Map<String, byte[]> files = new HashMap<>();
      try (JarFile jar = new JarFile(jarPath)) {
        Enumeration<java.util.jar.JarEntry> entries = jar.entries();
        while (entries.hasMoreElements()) {
          java.util.jar.JarEntry entry = entries.nextElement();
          String name = entry.getName();
          if (entry.isDirectory()) {
            continue;
          }
          byte[] bytes;
          try (var in = jar.getInputStream(entry)) {
            bytes = in.readAllBytes();
          }
          // Raw entry names: the Linker splits `.class` vs `.link.json`
          // itself, so keys must keep their suffixes.
          if (name.endsWith(".class") || name.endsWith(".link.json")) {
            files.put(name, bytes);
          }
        }
      }
      Linker linker = new Linker(files);
      Info entry = linker.link("E", "run", 2, List.of("word", "word"), List.of("word"));
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      f.pushInfo(Stop.frame(1, 0));
      long n = args.length > 0 ? Long.parseLong(args[0]) : 5000L;
      f.w[0] = n;
      f.w[1] = 0;
      f.next = entry;
      int st = Dispatcher.run(f);
      if (st != Abi.DONE) {
        throw new IllegalStateException("program did not finish DONE, status=" + st);
      }
      System.out.println("w15-leyden-sum=" + f.w[0]);
    }
  }

  private record ForkResult(int exit, byte[] stdout, byte[] stderr, long wallNs) {}

  private static ForkResult fork(String javaBin, List<String> flags, String jar,
      List<String> jarArgs, Map<String, String> sysProps) throws Exception {
    List<String> argv = new ArrayList<>();
    argv.add(javaBin);
    argv.addAll(flags);
    for (Map.Entry<String, String> prop : sysProps.entrySet()) {
      argv.add("-D" + prop.getKey() + "=" + prop.getValue());
    }
    argv.add("-jar");
    argv.add(jar);
    argv.addAll(jarArgs);
    long t0 = System.nanoTime();
    ProcessBuilder builder = new ProcessBuilder(argv);
    builder.redirectInput(ProcessBuilder.Redirect.PIPE);
    Process child = builder.start();
    child.getOutputStream().close();
    byte[] stdout;
    byte[] stderr;
    try (var out = child.getInputStream(); var err = child.getErrorStream()) {
      stdout = out.readAllBytes();
      stderr = err.readAllBytes();
    }
    // Bounded wait: a hung child fails the leg instead of the harness.
    boolean done = child.waitFor(300, java.util.concurrent.TimeUnit.SECONDS);
    long wall = System.nanoTime() - t0;
    if (!done) {
      child.destroyForcibly();
      throw new AssertionError("fork timed out: " + argv);
    }
    return new ForkResult(child.exitValue(), stdout, stderr, wall);
  }

  private static void jarUp(Path jarPath, Map<String, byte[]> program) throws Exception {
    Map<String, byte[]> classes = new HashMap<>();
    String[] pathEntries = System.getProperty("java.class.path", "").split(
        java.util.regex.Pattern.quote(java.io.File.pathSeparator));
    for (String entry : pathEntries) {
      Path root = Path.of(entry);
      if (!Files.isDirectory(root)) {
        continue;
      }
      try (var stream = Files.walk(root)) {
        var it = stream.iterator();
        while (it.hasNext()) {
          Path file = it.next();
          if (file.toString().endsWith(".class")) {
            String rel = root.relativize(file).toString().replace(java.io.File.separatorChar, '/');
            if (!classes.containsKey(rel)) {
              classes.put(rel, Files.readAllBytes(file));
            }
          }
        }
      }
    }
    if (!classes.containsKey("ghcjvm/rts/Linker.class")) {
      throw new AssertionError("RTS classes not found on java.class.path");
    }
    classes.put("hs/w15/E.class", program.get("hs/w15/E.class"));
    classes.put("hs/w15/S.class", program.get("hs/w15/S.class"));
    var manifest = new java.util.jar.Manifest();
    manifest.getMainAttributes().put(java.util.jar.Attributes.Name.MANIFEST_VERSION, "1.0");
    manifest.getMainAttributes().put(java.util.jar.Attributes.Name.MAIN_CLASS,
        Wave15LeydenShardsValhallaTruffleCheck.LeydenMain.class.getName());
    try (var out = new java.util.jar.JarOutputStream(Files.newOutputStream(jarPath), manifest)) {
      List<String> names = new ArrayList<>(classes.keySet());
      names.sort(null);
      for (String name : names) {
        out.putNextEntry(new java.util.zip.ZipEntry(name));
        out.write(classes.get(name));
        out.closeEntry();
      }
      List<String> resources = new ArrayList<>();
      for (String name : program.keySet()) {
        if (name.endsWith(".link.json")) {
          resources.add(name);
        }
      }
      resources.sort(null);
      for (String name : resources) {
        out.putNextEntry(new java.util.zip.ZipEntry(name));
        out.write(program.get(name));
        out.closeEntry();
      }
    }
  }

  private static String tail(byte[] bytes) {
    String text = new String(bytes, StandardCharsets.UTF_8);
    return text.length() > 2000 ? text.substring(text.length() - 2000) : text;
  }

  private static void leydenAotLeg(Path out) throws Exception {
    for (String mode : List.of("record", "create", "on", "auto", "off")) {
      String flag = "-XX:AOTMode=" + mode;
      check("leyden.allowlist.mode." + mode, Reexec.allowlistedResourceFlag(flag),
          flag + " must be allowlisted");
    }
    check("leyden.allowlist.noUse", !Reexec.allowlistedResourceFlag("-XX:AOTMode=use"),
        "Temurin 25 rejects AOTMode=use, so the allowlist must too");
    for (String bad : List.of("-XX:AOTMode=", "-XX:AOTMode=RECORD", "-XX:AOTMode=record ",
        "-XX:AOTMode=create;evil", "-XX:AOTMode")) {
      check("leyden.allowlist.rejectMode." + HexFormat.of().formatHex(bad.getBytes()),
          !Reexec.allowlistedResourceFlag(bad), bad + " must be refused");
    }
    check("leyden.allowlist.rejectNul",
        !Reexec.allowlistedResourceFlag("-XX:AOTMode=record\0"), "NUL must be refused");
    for (String good : List.of("-XX:AOTCache=/tmp/w15/app.aot", "-XX:AOTCache=app.aot",
        "-XX:AOTConfiguration=/tmp/w15/app.aotconf", "-XX:AOTConfiguration=app.aotconf")) {
      check("leyden.allowlist.path." + good, Reexec.allowlistedResourceFlag(good),
          good + " must be allowlisted");
    }
    for (String bad : List.of("-XX:AOTCache=", "-XX:AOTCache=/tmp/x.jar",
        "-XX:AOTCache=/tmp/x.aot ", "-XX:AOTCache=/tmp/../x.aot",
        "-XX:AOTCache=/tmp/x.aot;rm", "-XX:AOTCache=/tmp/$x.aot",
        "-XX:AOTCache=/tmp/x=a.aot", "-XX:AOTCache", "-XX:AOTConfiguration=/tmp/x.aot")) {
      check("leyden.allowlist.rejectPath." + HexFormat.of().formatHex(bad.getBytes()),
          !Reexec.allowlistedResourceFlag(bad), bad + " must be refused");
    }
    check("leyden.allowlist.rejectPathNul",
        !Reexec.allowlistedResourceFlag("-XX:AOTConfiguration=/tmp/x.aotconf\0"),
        "NUL path must be refused");
    String javaBin = Reexec.javaBin();
    Files.createDirectories(out);
    Path jar = out.resolve("w15-leyden.jar");
    Map<String, byte[]> program = new HashMap<>();
    program.put("hs/w15/E.class", w15ClassE());
    program.put("hs/w15/S.class", w15ClassS());
    program.put("hs/w15/E.link.json", w15Manifest("E", "w15", "hs/w15/E",
        List.of(w15Fn("E", "run", "w15", 0, 2, List.of("word", "word"), List.of("word")))));
    program.put("hs/w15/S.link.json", w15Manifest("S", "w15", "hs/w15/S",
        List.of(w15Fn("S", "stop", "w15", 0, 1, List.of(), List.of("lifted")))));
    jarUp(jar, program);
    check("leyden.jarBuilt", Files.isRegularFile(jar) && Files.size(jar) > 0, "" + jar);
    Map<String, String> props = Map.of("w15.jar", jar.toAbsolutePath().toString());
    List<String> progArgs = List.of("5000");
    Path aotconf = out.resolve("app.aotconf");
    Path aotcache = out.resolve("app.aot");
    Files.deleteIfExists(aotconf);
    Files.deleteIfExists(aotcache);
    ForkResult record = fork(javaBin,
        List.of("-XX:AOTMode=record", "-XX:AOTConfiguration=" + aotconf), jar.toString(),
        progArgs, props);
    check("leyden.record.exit0", record.exit() == 0,
        "exit=" + record.exit() + " stderr=" + tail(record.stderr()));
    check("leyden.record.confWritten",
        Files.isRegularFile(aotconf) && Files.size(aotconf) > 0, "" + aotconf);
    ForkResult create = fork(javaBin,
        List.of("-XX:AOTMode=create", "-XX:AOTConfiguration=" + aotconf,
            "-XX:AOTCache=" + aotcache),
        jar.toString(), progArgs, props);
    check("leyden.create.exit0", create.exit() == 0,
        "exit=" + create.exit() + " stderr=" + tail(create.stderr()));
    check("leyden.create.cacheWritten",
        Files.isRegularFile(aotcache) && Files.size(aotcache) > 0, "" + aotcache);
    int forks = 3;
    List<ForkResult> baseline = new ArrayList<>();
    List<ForkResult> cached = new ArrayList<>();
    for (int i = 0; i < forks; i++) {
      baseline.add(fork(javaBin, List.of(), jar.toString(), progArgs, props));
      cached.add(fork(javaBin, List.of("-XX:AOTCache=" + aotcache), jar.toString(),
          progArgs, props));
    }
    byte[] reference = null;
    boolean allExit0 = record.exit() == 0 && create.exit() == 0;
    for (ForkResult sample : baseline) {
      allExit0 &= sample.exit() == 0;
      if (reference == null) {
        reference = sample.stdout();
      }
      allExit0 &= java.util.Arrays.equals(reference, sample.stdout());
    }
    for (ForkResult sample : cached) {
      allExit0 &= sample.exit() == 0;
      allExit0 &= java.util.Arrays.equals(reference, sample.stdout());
    }
    check("leyden.forks.exit0Identical", allExit0,
        "all forks must exit 0 with byte-identical stdout");
    List<Long> baseNs = new ArrayList<>();
    List<Long> cachedNs = new ArrayList<>();
    for (ForkResult sample : baseline) {
      baseNs.add(sample.wallNs());
    }
    for (ForkResult sample : cached) {
      cachedNs.add(sample.wallNs());
    }
    baseNs.sort(null);
    cachedNs.sort(null);
    long baseMed = baseNs.get(baseNs.size() / 2);
    long cachedMed = cachedNs.get(cachedNs.size() / 2);
    double speedup = cachedMed > 0 ? (double) baseMed / cachedMed : Double.NaN;
    note("leyden.timing",
        "baselineMedianMs=" + String.format("%.1f", baseMed / 1e6)
            + " cachedMedianMs=" + String.format("%.1f", cachedMed / 1e6)
            + " speedup=" + String.format("%.3f", speedup)
            + " stdoutBytes=" + (reference == null ? -1 : reference.length)
            + " cacheBytes=" + Files.size(aotcache));
    // `-Xlog:aot` logs to stdout by default, so scan both streams.
    ForkResult probe = fork(javaBin,
        List.of("-XX:AOTCache=" + aotcache, "-Xlog:aot"), jar.toString(),
        progArgs, props);
    byte[] combined = new byte[probe.stdout().length + probe.stderr().length];
    System.arraycopy(probe.stdout(), 0, combined, 0, probe.stdout().length);
    System.arraycopy(probe.stderr(), 0, combined, probe.stdout().length, probe.stderr().length);
    String log = new String(combined, StandardCharsets.UTF_8);
    String lower = log.toLowerCase(java.util.Locale.ROOT);
    boolean mapped = lower.contains("mapped static")
        || lower.contains("opened aot cache")
        || lower.contains("using aot");
    check("leyden.cacheMapped", mapped, "HotSpot must map the produced AOT cache; log=" + tail(combined));
  }

  private record BenchSample(double nsPerOp, double bytesPerOp, long acc) {}

  private static Map<String, BenchSample> parseBenchLines(List<String> lines, String prefix) {
    Map<String, BenchSample> samples = new HashMap<>();
    // Trailing `.*`: bench lines carry node counters after `acc=` (Truffle
    // legs) while carrier lines end there; `matches()` needs the full line.
    java.util.regex.Pattern pattern = java.util.regex.Pattern.compile(
        "bench (\\w+) .*ns/op=([0-9.]+) bytes/op=([0-9.\\-]+) acc=(-?\\d+).*");
    for (String line : lines) {
      var matcher = pattern.matcher(line.trim());
      if (matcher.matches()) {
        samples.put(prefix + matcher.group(1),
            new BenchSample(Double.parseDouble(matcher.group(2)),
                Double.parseDouble(matcher.group(3)), Long.parseLong(matcher.group(4))));
      }
    }
    return samples;
  }

  private static List<String> runJavaMain(String javaBin, List<String> flags, String classpath,
      String main, List<String> mainArgs) throws Exception {
    List<String> argv = new ArrayList<>();
    argv.add(javaBin);
    argv.addAll(flags);
    argv.add("-cp");
    argv.add(classpath);
    argv.add(main);
    argv.addAll(mainArgs);
    ProcessBuilder builder = new ProcessBuilder(argv);
    builder.redirectInput(ProcessBuilder.Redirect.PIPE);
    Process child = builder.start();
    child.getOutputStream().close();
    byte[] stdout;
    byte[] stderr;
    try (var out = child.getInputStream(); var err = child.getErrorStream()) {
      stdout = out.readAllBytes();
      stderr = err.readAllBytes();
    }
    boolean done = child.waitFor(300, java.util.concurrent.TimeUnit.SECONDS);
    if (!done) {
      child.destroyForcibly();
      throw new AssertionError("child timed out: " + argv);
    }
    if (child.exitValue() != 0) {
      throw new AssertionError("child failed: " + argv + "\n"
          + new String(stdout, StandardCharsets.UTF_8)
          + new String(stderr, StandardCharsets.UTF_8));
    }
    List<String> lines = new ArrayList<>();
    for (String line : new String(stdout, StandardCharsets.UTF_8).split("\\R")) {
      if (!line.isBlank()) {
        lines.add(line);
      }
    }
    return lines;
  }

  private static Path repoSources(String dir) {
    Path base = Path.of(System.getProperty("w15.repo", "."));
    Path sources = base.resolve(dir);
    if (!Files.isDirectory(sources)) {
      throw new AssertionError("sources not found (run from the repository root): " + sources);
    }
    return sources;
  }

  private static String javacBin(String javaBin) {
    Path java = Path.of(javaBin);
    Path javac = java.resolveSibling("javac");
    if (Files.isExecutable(javac)) {
      return javac.toString();
    }
    return "javac";
  }

  private static void javac(Path javacBin, Path outDir, Path sourcesDir, List<String> files,
      List<String> extraFlags) throws Exception {
    List<String> argv = new ArrayList<>();
    argv.add(javacBin.toString());
    argv.addAll(extraFlags);
    argv.add("-d");
    argv.add(outDir.toString());
    for (String file : files) {
      Path candidate = sourcesDir.resolve(file);
      if (!Files.isRegularFile(candidate)) {
        throw new AssertionError("source not found: " + candidate);
      }
      argv.add(candidate.toString());
    }
    ProcessBuilder builder = new ProcessBuilder(argv);
    Process child = builder.start();
    byte[] stdout;
    byte[] stderr;
    try (var out = child.getInputStream(); var err = child.getErrorStream()) {
      stdout = out.readAllBytes();
      stderr = err.readAllBytes();
    }
    boolean done = child.waitFor(300, java.util.concurrent.TimeUnit.SECONDS);
    if (!done || child.exitValue() != 0) {
      throw new AssertionError("javac failed (" + child.exitValue() + "): " + argv + "\n"
          + new String(stdout, StandardCharsets.UTF_8)
          + new String(stderr, StandardCharsets.UTF_8));
    }
  }

  // ============================================================ leg 3: Valhalla carriers

  private static void valhallaLeg() throws Exception {
    String javaBin = Reexec.javaBin();
    String javac = javacBin(javaBin);
    Path sources = repoSources("jvm/rts/valhalla-preview");
    Path work = Files.createTempDirectory("w15-valhalla");
    Path idOut = work.resolve("identity");
    Files.createDirectories(idOut);
    javac(Path.of(javac), idOut, sources,
        List.of("IdentityCarrierBench.java", "IdentityAddr.java", "IdentityWord2.java"),
        List.of());
    List<String> idLines = runJavaMain(javaBin, List.of(), idOut.toString(),
        "IdentityCarrierBench", List.of("--iters=1000000"));
    Map<String, BenchSample> identity = parseBenchLines(idLines, "identity.");
    for (String loop : List.of("addrBox", "word2Add", "word2Escape")) {
      BenchSample sample = identity.get("identity." + loop);
      check("valhalla.identity." + loop, sample != null && sample.acc() != 0,
          "missing/degenerate bench line for " + loop);
      if (sample != null) {
        note("valhalla.identity." + loop,
            "ns/op=" + sample.nsPerOp() + " bytes/op=" + sample.bytesPerOp());
      }
    }
    // Live probe: does THIS JDK's javac accept `value class` (JEP 401)?
    // Standard JDK 25 (Temurin 25.0.3) rejects it; Valhalla EA accepts it.
    // The probe outcome is recorded, never assumed.
    Path probeSrc = work.resolve("ProbeV.java");
    Files.writeString(probeSrc,
        "public value class ProbeV { public final long x; public ProbeV(long x) { this.x = x; } }\n");
    Path probeOut = work.resolve("probe");
    Files.createDirectories(probeOut);
    List<String> probeArgv = List.of(javac, "--release", "25", "--enable-preview",
        "-d", probeOut.toString(), probeSrc.toString());
    ProcessBuilder probeBuilder = new ProcessBuilder(probeArgv);
    Process probe = probeBuilder.start();
    byte[] probeErr;
    try (var err = probe.getErrorStream(); var out = probe.getInputStream()) {
      out.readAllBytes();
      probeErr = err.readAllBytes();
    }
    boolean probeDone = probe.waitFor(300, java.util.concurrent.TimeUnit.SECONDS);
    boolean probeOk = probeDone && probe.exitValue() == 0;
    note("valhalla.probe",
        "javac --enable-preview value-class probe accepted=" + probeOk
            + (probeOk ? "" : " stderr=" + tail(probeErr)));
    check("valhalla.probeRecorded", true, "");
    if (!probeOk) {
      note("valhalla.value",
          "skipped: standard JDK 25 has no JEP 401 value classes (expected; "
              + "Temurin 25 ships JEP 519 + Leyden instead). Identity leg above stands alone.");
      return;
    }
    Path valueOut = work.resolve("value");
    Files.createDirectories(valueOut);
    javac(Path.of(javac), valueOut, sources,
        List.of("ValueCarrierBench.java", "ValueAddr.java", "ValueWord2.java"),
        List.of("--release", "25", "--enable-preview"));
    List<String> valueLines = runJavaMain(javaBin, List.of("--enable-preview"),
        valueOut.toString(), "ValueCarrierBench", List.of("--iters=1000000"));
    Map<String, BenchSample> value = parseBenchLines(valueLines, "value.");
    for (String loop : List.of("addrBox", "word2Add", "word2Escape")) {
      BenchSample id = identity.get("identity." + loop);
      BenchSample val = value.get("value." + loop);
      check("valhalla.value." + loop, val != null && id != null && val.acc() == id.acc(),
          "value acc=" + (val == null ? "missing" : val.acc())
              + " identity acc=" + (id == null ? "missing" : id.acc()));
      if (val != null) {
        note("valhalla.value." + loop,
            "ns/op=" + val.nsPerOp() + " bytes/op=" + val.bytesPerOp());
      }
    }
  }

  // ============================================================ leg 4: Truffle guest + Dispatcher differential

  /**
   * Hand-written block-recursive word sum (the JSTG worker shape, zero Java
   * stack growth): {@code w0 = n}, {@code w1 = acc}, self-{@code CONTINUE}
   * until {@code n == 0}, then {@code RETURN} with {@code w0 = acc}.
   */
  static final class SumCode extends Code {
    static final SumCode CODE = new SumCode();
    static final Info SUM =
        Info.blockWithFormal(CODE, 0, Abi.FUNCTION, "w15sum", 2, 0, 2, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      if (f.w[0] == 0) {
        f.w[0] = f.w[1];
        return Abi.RETURN;
      }
      f.w[1] += f.w[0];
      f.w[0]--;
      if (--f.fuel <= 0) {
        return Abi.YIELD;
      }
      f.next = SUM;
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return label == 0 ? SUM : null;
    }
  }

  /** Hand-written increment block (the higher-order call target). */
  static final class IncCode extends Code {
    static final IncCode CODE = new IncCode();
    static final Info INC =
        Info.blockWithFormal(CODE, 0, Abi.FUNCTION, "w15inc", 1, 0, 1, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      f.w[0] = f.w[0] + 1;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return label == 0 ? INC : null;
    }
  }

  private static long runRtsSum(long n) {
    SumCode.CODE.markTrusted();
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = n;
    f.w[1] = 0;
    f.next = SumCode.SUM;
    int st = Dispatcher.run(f);
    if (st != Abi.DONE) {
      throw new AssertionError("RTS sum did not finish DONE, status=" + st);
    }
    return f.w[0];
  }

  private static long runRtsMapInc(long n) {
    IncCode.CODE.markTrusted();
    Pap incPap = Pap.ofFunction(IncCode.INC);
    long acc = 0;
    for (long i = 1; i <= n; i++) {
      // Real higher-order apply through the RTS: unknown-target word apply
      // saturates the Pap and enters it; the dispatcher runs it to DONE.
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      f.pushInfo(Stop.frame(1, 0));
      int st = Apply.applyWord(f, incPap, i);
      if (st != Abi.CONTINUE) {
        throw new AssertionError("apply did not enter, status=" + st);
      }
      int done = Dispatcher.run(f);
      if (done != Abi.DONE) {
        throw new AssertionError("map element did not finish DONE, status=" + done);
      }
      acc += f.w[0];
    }
    return acc;
  }

  private static void truffleLeg() throws Exception {
    String javaBin = Reexec.javaBin();
    String javac = javacBin(javaBin);
    Path sources = repoSources("jvm/truffle-proto");
    Path work = Files.createTempDirectory("w15-truffle");
    Path out = work.resolve("guest");
    Files.createDirectories(out);
    List<String> guestFiles;
    try (var stream = Files.list(sources)) {
      guestFiles = new ArrayList<>();
      var it = stream.iterator();
      while (it.hasNext()) {
        Path file = it.next();
        if (file.getFileName().toString().endsWith(".java")) {
          guestFiles.add(file.getFileName().toString());
        }
      }
    }
    guestFiles.sort(null);
    javac(Path.of(javac), out, sources, guestFiles, List.of());
    final long n = 5000L;
    final long wantSum = n * (n + 1) / 2;
    final long wantMap = wantSum + n;
    List<String> lines = runJavaMain(javaBin, List.of(), out.toString(),
        "jstg.guest.JstgGuestBench", List.of("--n=" + n));
    for (String line : lines) {
      System.out.println("guest | " + line);
    }
    int okCount = 0;
    for (String line : lines) {
      if (line.startsWith("ok guest-") || line.startsWith("guest-correctness ok")) {
        okCount++;
      }
      if (line.startsWith("FAIL ")) {
        check("truffle.guestSelfCheck", false, line);
      }
    }
    check("truffle.guestSelfCheck", okCount >= 7, "ok lines=" + okCount);
    Map<String, BenchSample> samples = parseBenchLines(lines, "guest.");
    BenchSample unfused = samples.get("guest.mapFoldUnfused");
    BenchSample fused = samples.get("guest.mapFoldFused");
    BenchSample pap = samples.get("guest.mapPapAdd10");
    BenchSample fold = samples.get("guest.foldRangeOsr");
    check("truffle.guestUnfused", unfused != null && unfused.acc() == wantMap,
        "acc=" + (unfused == null ? "missing" : unfused.acc()) + " want=" + wantMap);
    check("truffle.guestFused", fused != null && fused.acc() == wantMap,
        "acc=" + (fused == null ? "missing" : fused.acc()) + " want=" + wantMap);
    check("truffle.guestPap",
        pap != null && pap.acc() == wantSum + 10 * n,
        "acc=" + (pap == null ? "missing" : pap.acc()));
    check("truffle.guestFold", fold != null && fold.acc() == wantSum,
        "acc=" + (fold == null ? "missing" : fold.acc()));
    for (Map.Entry<String, BenchSample> sample : samples.entrySet()) {
      note("truffle." + sample.getKey(),
          "ns/op=" + sample.getValue().nsPerOp()
              + " bytes/op=" + sample.getValue().bytesPerOp());
    }
    // Differential against the real RTS through Dispatcher.run.
    long rtsSum = runRtsSum(n);
    check("truffle.rtsSum", rtsSum == wantSum, "rts=" + rtsSum + " want=" + wantSum);
    check("truffle.diffFold", fold != null && rtsSum == fold.acc(),
        "rts=" + rtsSum + " guest=" + (fold == null ? "missing" : fold.acc()));
    long rtsMap = runRtsMapInc(n);
    check("truffle.rtsMap", rtsMap == wantMap, "rts=" + rtsMap + " want=" + wantMap);
    check("truffle.diffMap", unfused != null && rtsMap == unfused.acc(),
        "rts=" + rtsMap + " guest=" + (unfused == null ? "missing" : unfused.acc()));
    // GraalVM leg: run the same guest bench under GraalVM 25 when present
    // (GRAAL_HOME or /tmp/graalvm-25); otherwise record Temurin-only.
    List<String> graalCandidates = new ArrayList<>();
    String graalHome = System.getenv("GRAAL_HOME");
    if (graalHome != null && !graalHome.isBlank()) {
      graalCandidates.add(graalHome + "/bin/java");
    }
    graalCandidates.add("/tmp/graalvm-25/bin/java");
    String graalJava = null;
    for (String candidate : graalCandidates) {
      if (Files.isExecutable(Path.of(candidate))) {
        graalJava = candidate;
        break;
      }
    }
    if (graalJava == null) {
      note("truffle.graal", "absent (no GRAAL_HOME/tmp/graalvm-25 java); "
          + "Temurin 25 C2 leg above stands alone: " + System.getProperty("java.vm.name"));
    } else {
      List<String> graalFlags = List.of("-XX:+UnlockExperimentalVMOptions",
          "-Djdk.graal.PartialEscapeAnalysis=true");
      List<String> graalLines = runJavaMain(graalJava, graalFlags, out.toString(),
          "jstg.guest.JstgGuestBench", List.of("--n=" + n));
      for (String line : graalLines) {
        System.out.println("guest-graal | " + line);
      }
      Map<String, BenchSample> graal = parseBenchLines(graalLines, "graal.");
      BenchSample graalFused = graal.get("graal.mapFoldFused");
      BenchSample graalUnfused = graal.get("graal.mapFoldUnfused");
      check("truffle.graalFused",
          graalFused != null && graalFused.acc() == wantMap,
          "acc=" + (graalFused == null ? "missing" : graalFused.acc()));
      check("truffle.graalUnfused",
          graalUnfused != null && graalUnfused.acc() == wantMap,
          "acc=" + (graalUnfused == null ? "missing" : graalUnfused.acc()));
      for (Map.Entry<String, BenchSample> sample : graal.entrySet()) {
        note("truffle." + sample.getKey(),
            "ns/op=" + sample.getValue().nsPerOp()
                + " bytes/op=" + sample.getValue().bytesPerOp());
      }
    }
  }
}
