// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Linker;
import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Instruction;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.ConstantInstruction;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * PrimFloatEncode compiler-regression emit check (Goal 0028 slice).
 *
 * <p>One admit leg per pinned machine-word {@code Double#}/{@code Float#}
 * encoder ({@code rts/StgPrimFloat.c:51-133}): the fixture must admit (no
 * {@code foreign operation} refusal), lower to its exact {@code
 * PrimFloatEncodeOps} leg, and link. Every other conv, safety, target,
 * function flag, arity, token, label, and rep must refuse: the wrong-target
 * dynamic call names {@code <dynamic>} (it carries no label key), all other
 * mutations name the label.
 * Follows the {@code FFIAdmissionCheck} sigInstall section pattern
 * (compileJar admit + bytecode-blob runtime-target check + Linker link +
 * mutation refusals), except every leg runs to completion so one red leg
 * never starves the rest.
 *
 * <p>Frozen admission shapes (integrator-owned oracle, verified against real
 * O1 frontend export of {@code PrimFloatEncodeSlice}): k=foreign
 * conv=ccall safety=unsafe target=static is_function=true, THREE args
 * (STG threads the {@code realWorld#} state token last even though the
 * helpers are pure at the Haskell level):
 * {@code __word_encodeDouble (WORD,INT,VOID)->[DOUBLE]},
 * {@code __int_encodeDouble (INT,INT,VOID)->[DOUBLE]},
 * {@code __word_encodeFloat (WORD,INT,VOID)->[FLOAT]},
 * {@code __int_encodeFloat (INT,INT,VOID)->[FLOAT]}. Results ride the word
 * lane as bit-words ({@code Double#} via {@code doubleToLongBits}, {@code
 * Float#} via {@code floatToIntBits} widened); the emitted call descriptors
 * are {@code (JJ)D} and {@code (JJ)F}.
 *
 * <p>Native oracle binding (frozen, bound separately, never re-captured
 * here): {@code tests/primops/fixtures/primfloatencode/
 * primfloatencode-native.txt} (sha256 {@code
 * c0b4e72a8e9ff4d22a54505d8ab0bba1858f228aebee481e9b1b3f24b558ed90},
 * 86 lanes {@code <lane> <observed>}). Cited rows: INT64_MIN lanes 15/16/
 * 17/18 = +2^63/+2^64/+0/+inf (lane 15 bit-identical to lane 14) and lanes
 * 62/63/64 = +2^63f/+0/+inf; convert-then-scale order witnesses lanes 49
 * and 85 = 0x2. Any disagreement is evidence about the pinned toolchain,
 * never a cue to weaken a row.
 *
 * <p>Leg 3 (real compiled-Haskell acceptance) compiles {@code
 * tests/primops/fixtures/primfloatencode/PrimFloatEncodeSlice.jstg.json}
 * through the same admit+lower path when present. It is expected absent
 * until the integrator leased batch exports it; absence SKIPs with the
 * exact export command (never a failure, never a silent skip). The env
 * override {@code PRIMFLOAT_SLICE_JSTG} may point at a leased-batch export
 * elsewhere for scratch verification. Do NOT run the heavy export from
 * this check.
 *
 * <p>RED-WIRING-PENDING semantics: legs that are red solely because the
 * base lacks the integrator wiring ({@code Admission} primFloat row, {@code
 * Codegen} emitPrimFloat dispatch, {@code PrimFloatEncodeOps} legs) report
 * the exact missing symbol per leg. That is expected, not failure.
 */
public final class PrimFloatEncodeEmitCheck {
  private PrimFloatEncodeEmitCheck() {}

  static final List<String> FAILURES = new ArrayList<>();

  static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("ok primfloat-emit: " + name);
    } else {
      System.out.println("FAIL primfloat-emit: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  /** One admit leg per helper. */
  record Helper(
      String file,
      String module,
      String label,
      String method,
      String mantissaRep,
      String resultRep,
      String descriptor,
      String bitsMethod) {}

  static final List<Helper> HELPERS = List.of(
      new Helper(
          "emit-word-double.jstg.json",
          "EmitWordDouble",
          "__word_encodeDouble",
          "wordEncodeDouble",
          "word",
          "double",
          "(JJ)D",
          "doubleToLongBits"),
      new Helper(
          "emit-int-double.jstg.json",
          "EmitIntDouble",
          "__int_encodeDouble",
          "intEncodeDouble",
          "int",
          "double",
          "(JJ)D",
          "doubleToLongBits"),
      new Helper(
          "emit-word-float.jstg.json",
          "EmitWordFloat",
          "__word_encodeFloat",
          "wordEncodeFloat",
          "word",
          "float",
          "(JJ)F",
          "floatToIntBits"),
      new Helper(
          "emit-int-float.jstg.json",
          "EmitIntFloat",
          "__int_encodeFloat",
          "intEncodeFloat",
          "int",
          "float",
          "(JJ)F",
          "floatToIntBits"));

  static final String TOKEN_ARG =
      "{\"var\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.Prim\","
          + "\"name\":\"realWorld#\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}}";
  static final String MANTISSA_ARG =
      "{\"var\":{\"entity\":\"binding\",\"name\":\"m\",\"ns\":\"v\",\"ord\":0}}";

  static final Path SLICE_JSTG =
      Paths.get("tests/primops/fixtures/primfloatencode/PrimFloatEncodeSlice.jstg.json");

  static Path fixture(String name) {
    return Paths.get("tests/primops/fixtures/primfloatencode/" + name);
  }

  static Map<String, byte[]> compileJar(Path src, String prefix) throws Exception {
    Path dir = Files.createTempDirectory(prefix);
    Path jstg = dir.resolve(src.getFileName());
    Files.copy(src, jstg);
    Map<String, byte[]> entries = Main.compile(List.of(jstg));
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
    return jarFiles;
  }

  static String manifestOf(Map<String, byte[]> jar, String module) {
    byte[] raw = jar.get("hs/main/" + module + ".link.json");
    if (raw == null) {
      return null;
    }
    return new String(raw, StandardCharsets.UTF_8);
  }

  static String blobOf(Map<String, byte[]> jar, String module) {
    byte[] code = jar.get("hs/main/" + module + ".class");
    if (code == null) {
      return "";
    }
    return new String(code, StandardCharsets.ISO_8859_1);
  }

  static List<Instruction> allInstructions(byte[] code) {
    return ClassFile.of().parse(code).methods().stream()
        .flatMap(m -> m.code().stream())
        .flatMap(c -> c.elementStream())
        .filter(Instruction.class::isInstance)
        .map(Instruction.class::cast)
        .toList();
  }

  /**
   * The {@code Float#} word lane must be zero-extended: the entry
   * method's instruction stream carries the consecutive {@code i2l ->
   * ldc 0xFFFF_FFFFL -> land} triple right after {@code
   * floatToIntBits}, so negative floats (e.g. -1.0f, bits {@code
   * 0xBF800000}) ride the 64-bit lane as {@code 0x00000000_BF800000L}
   * instead of sign-extended.
   */
  static boolean hasZeroExtendSequence(byte[] code) {
    List<Instruction> body = allInstructions(code);
    for (int i = 0; i + 2 < body.size(); i++) {
      if (body.get(i).opcode() == Opcode.I2L
          && body.get(i + 1) instanceof ConstantInstruction c
          && c.constantValue().equals(0xFFFF_FFFFL)
          && body.get(i + 2).opcode() == Opcode.LAND) {
        return true;
      }
    }
    return false;
  }

  static String mutate(String base, String needle, String replacement, String what) {
    if (!base.contains(needle)) {
      FAILURES.add("primfloat-emit fixture drift: " + what);
      return base;
    }
    return base.replace(needle, replacement);
  }

  static void admitLeg(Helper h) {
    String tag = h.module() + " " + h.label();
    Map<String, byte[]> jar;
    try {
      jar = compileJar(fixture(h.file()), "primfloat-ok-");
    } catch (Exception e) {
      check(tag + " compiles", false, String.valueOf(e));
      return;
    }
    String manifest = manifestOf(jar, h.module());
    check(
        tag + " ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    String blob = blobOf(jar, h.module());
    check(
        tag + " ok lowers to PrimFloatEncodeOps." + h.method(),
        blob.contains("ghcjvm/rts/PrimFloatEncodeOps")
            && blob.contains(h.method())
            && blob.contains(h.descriptor()),
        "missing runtime target/method/descriptor");
    check(
        tag + " ok converts result to bit-word",
        blob.contains(h.bitsMethod()),
        "missing " + h.bitsMethod());
    if (h.resultRep().equals("float")) {
      byte[] code = jar.get("hs/main/" + h.module() + ".class");
      check(
          tag + " float word lane is zero-extended",
          code != null && hasZeroExtendSequence(code),
          "missing i2l -> ldc 0xFFFF_FFFFL -> land");
    }
    String linked;
    try {
      Object entry = new Linker(jar)
          .link(h.module(), "entry", 2, List.of(h.mantissaRep(), "int"), List.of(h.resultRep()));
      linked = entry == null ? "entry is null" : null;
    } catch (Exception bad) {
      linked = String.valueOf(bad.getMessage());
    }
    check(tag + " ok links", linked == null, linked == null ? "linked" : linked);
  }

  static void refuseMutated(
      Helper h, String mutated, String needle, String label, List<String> linkArgReps) {
    String tag = h.module() + " " + label;
    Map<String, byte[]> jar;
    try {
      Path tmp = Files.createTempFile("primfloat-mutated-", ".jstg.json");
      Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
      jar = compileJar(tmp, "primfloat-mutated-");
    } catch (Exception e) {
      check(tag + " compiles", false, String.valueOf(e));
      return;
    }
    String manifest = manifestOf(jar, h.module());
    check(
        tag + " refusal is recorded",
        manifest != null && manifest.contains(needle),
        String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link(h.module(), "entry", 2, linkArgReps, List.of(h.resultRep()));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    } catch (Exception e) {
      rejected = "unexpected " + e.getClass().getSimpleName() + ": " + e.getMessage();
    }
    check(
        tag + " link is refused",
        rejected != null && rejected.contains(needle),
        String.valueOf(rejected));
  }

  static void negativeLegs(Helper h) {
    String base;
    try {
      base = Files.readString(fixture(h.file()), StandardCharsets.UTF_8);
    } catch (Exception e) {
      check(h.module() + " fixture reads", false, String.valueOf(e));
      return;
    }
    String label = h.label();
    String needle = "foreign operation " + label;
    List<String> okArgs = List.of(h.mantissaRep(), "int");
    refuseMutated(
        h,
        mutate(base, "\"conv\":\"ccall\"", "\"conv\":\"capi\"", "conv"),
        needle,
        "capi conv",
        okArgs);
    refuseMutated(
        h,
        mutate(base, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        needle,
        "safe safety",
        okArgs);
    // Dynamic foreign calls carry no label/is_function keys at all (Reader
    // foreignOp: exact keys [conv,k,safety,target], name <dynamic>), so the
    // wrong-target mutation rewrites the whole op object and the refusal
    // names <dynamic> (CompilerAbiCheck IPE precedent).
    refuseMutated(
        h,
        mutate(
            base,
            "{\"conv\":\"ccall\",\"is_function\":true,\"k\":\"foreign\",\"label\":\""
                + label
                + "\",\"safety\":\"unsafe\",\"target\":\"static\"}",
            "{\"conv\":\"ccall\",\"k\":\"foreign\",\"safety\":\"unsafe\",\"target\":\"dynamic\"}",
            "target"),
        "foreign operation <dynamic>",
        "dynamic target",
        okArgs);
    refuseMutated(
        h,
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        needle,
        "non-function",
        okArgs);
    refuseMutated(
        h, mutate(base, "," + TOKEN_ARG, "", "token arity"), needle, "token arity", okArgs);
    refuseMutated(
        h,
        mutate(base, TOKEN_ARG, MANTISSA_ARG, "token rep"),
        needle,
        "non-void token",
        okArgs);
    String otherResult = h.resultRep().equals("double") ? "float" : "double";
    refuseMutated(
        h,
        mutate(
            base,
            "\"result_reps\":[\"" + h.resultRep() + "\"]",
            "\"result_reps\":[\"" + otherResult + "\"]",
            "result rep"),
        needle,
        otherResult + " result",
        okArgs);
    String otherMantissa = h.mantissaRep().equals("word") ? "int" : "word";
    refuseMutated(
        h,
        mutate(
            base,
            "\"name\":\"m\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"" + h.mantissaRep() + "\"]",
            "\"name\":\"m\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"" + otherMantissa + "\"]",
            "mantissa rep"),
        needle,
        otherMantissa + " mantissa",
        List.of(otherMantissa, "int"));
    refuseMutated(
        h,
        mutate(base, "\"label\":\"" + label + "\"", "\"label\":\"" + label + "Bogus\"", "label"),
        "foreign operation " + label + "Bogus",
        "bogus label",
        okArgs);
  }

  static void helperSection(Helper h) {
    try {
      admitLeg(h);
    } catch (Exception e) {
      check(h.module() + " admit leg runs", false, String.valueOf(e));
    }
    try {
      negativeLegs(h);
    } catch (Exception e) {
      check(h.module() + " negative legs run", false, String.valueOf(e));
    }
  }

  static void sliceLeg() {
    String override = System.getenv("PRIMFLOAT_SLICE_JSTG");
    Path slice = override == null || override.isEmpty() ? SLICE_JSTG : Paths.get(override);
    if (!Files.isRegularFile(slice)) {
      System.out.println("SKIP primfloat-emit: slice leg (no Slice JSTG at " + slice + ")");
      System.out.println(
          "SKIP primfloat-emit: integrator leased batch exports it with "
              + "(heavy lease only; never from this check):");
      System.out.println(
          "SKIP primfloat-emit: .build/frontend/bin/ghc-jvm-frontend"
              + " --jstg-out <outdir> -O1 -no-link -outputdir <objdir>"
              + " tests/primops/fixtures/primfloatencode/PrimFloatEncodeSlice.hs");
      System.out.println(
          "SKIP primfloat-emit: then place the export at " + SLICE_JSTG);
      return;
    }
    Map<String, byte[]> jar;
    try {
      jar = compileJar(slice, "primfloat-slice-");
    } catch (Exception e) {
      check("slice compiles", false, String.valueOf(e));
      return;
    }
    String manifest = manifestOf(jar, "PrimFloatEncodeSlice");
    for (Helper h : HELPERS) {
      String needle = "foreign operation " + h.label();
      check(
          "slice admits " + h.label(),
          manifest != null && !manifest.contains(needle),
          manifest == null ? "no manifest" : "refusal present for " + h.label());
    }
    StringBuilder all = new StringBuilder();
    for (Map.Entry<String, byte[]> e : jar.entrySet()) {
      if (e.getKey().endsWith(".class")) {
        all.append(new String(e.getValue(), StandardCharsets.ISO_8859_1));
      }
    }
    String blob = all.toString();
    for (Helper h : HELPERS) {
      check(
          "slice lowers to PrimFloatEncodeOps." + h.method(),
          blob.contains("ghcjvm/rts/PrimFloatEncodeOps")
              && blob.contains(h.method())
              && blob.contains(h.descriptor()),
          "missing runtime target/method/descriptor");
    }
    String linked;
    try {
      Object entry =
          new Linker(jar).link("PrimFloatEncodeSlice", "entry", 1, List.of("int"), List.of("int"));
      linked = entry == null ? "entry is null" : null;
    } catch (Exception bad) {
      linked = String.valueOf(bad.getMessage());
    }
    check("slice entry links", linked == null, linked == null ? "linked" : linked);
  }

  /** Run every leg to completion; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    for (Helper h : HELPERS) {
      helperSection(h);
    }
    try {
      sliceLeg();
    } catch (Exception e) {
      check("slice leg runs", false, String.valueOf(e));
    }
    long failed = FAILURES.size();
    System.out.println("PrimFloatEncodeEmitCheck: " + (failed == 0 ? "all ok" : failed + " failed"));
    return (int) failed;
  }

  public static void main(String[] args) {
    System.exit(run());
  }
}
