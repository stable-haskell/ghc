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
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.ByteArrayOps;
import ghcjvm.rts.CStringOps;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Json;
import ghcjvm.rts.Loader;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.PrimFloatEncodeOps;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * Phase 21 boot-closure expansion check.
 *
 * <p>Part 1 pins the new RTS legs and admission/Codegen shapes directly:
 * {@code CStringOps.panic} / {@code absentError} over STATIC and NATIVE
 * addresses (exact fault text, FAULT status, malformed-input fault),
 * {@code PrimFloatEncodeOps.rintDouble} / {@code rintFloat} over
 * hand-derived exact IEEE-754 bit rows (positive-zero edges, ties to even,
 * integral/infinite/NaN passthrough with exact NaN bits), synthetic
 * Admission verdicts for the {@code stg_paniczh} / {@code
 * stg_absentErrorzh} primcall rows and the {@code rintDouble} / {@code
 * rintFloat} foreign rows (exact shapes admit; wrong unit, label, conv,
 * safety, target, function flag, arity, lane, token, and result all
 * refuse), the {@code Loader} RTS allowlist entries, and Codegen
 * lowering pins (the real {@code GHC.Internal.Prim.Panic} class names
 * {@code CStringOps.panic} / {@code absentError} with descriptor
 * {@code (Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;)I}; the real {@code
 * GHC.Internal.Float.RealFracMethods} class names {@code
 * PrimFloatEncodeOps.rintDouble} / {@code rintFloat} with descriptors
 * {@code (D)D} / {@code (F)F}), plus mutated single-doc compiles proving
 * bad shapes never lower (manifest refusal naming the operation and a
 * refused link).
 *
 * <p>Part 2 compiles the full install {@code docs} closure plus the three
 * vendored refresh documents ({@code tests/boot-closure-services/closure}
 * for {@code GHC.Internal.Prim.Panic}, {@code
 * tests/weak-qual-src/closure} for {@code GHC.Internal.System.Mem}, {@code
 * s0-prep/managed-span/closure} for {@code GHC.Internal.Control.Monad})
 * and verifies five modules ({@code GHC.Internal.Prim.Panic}, {@code
 * GHC.Internal.Bignum.BigNat}, {@code GHC.Internal.Bignum.Natural}, {@code
 * GHC.Internal.Bignum.WordArray}, {@code GHC.Internal.Float.RealFracMethods})
 * admit with ZERO refused bindings, plus targeted admission in the two
 * partially-covered modules ({@code GHC.Internal.Event.Manager} {@code
 * step4}/{@code step5}, {@code GHC.Internal.Conc.Sync} {@code
 * setAllocationCounter1}; the out-of-scope concurrency/event-manager
 * foreign rows stay refused there).
 *
 * <p>Part 3 end-to-end compiles and runs both qualification programs
 * ({@code FingerprintTypeableQual}, {@code NaturalAndRealFracQual}) at
 * both {@code -O0} and {@code -O1} (following {@code
 * WeakQualSourceCheck}), verifying exit 0 and exact stdout match.
 *
 * <p>Exits nonzero on any failure. {@code memcpy} and {@code aToWordzh}
 * stay refused throughout (negative legs name them explicitly).
 */
public final class BootClosureServicesCheck {
  private BootClosureServicesCheck() {}

  static final List<String> FAILURES = new ArrayList<>();

  static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("ok boot-closure: " + name);
    } else {
      System.out.println("FAIL boot-closure: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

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
              BootClosureServicesCheck.class
                  .getProtectionDomain()
                  .getCodeSource()
                  .getLocation()
                  .toURI());
      for (Path p = cs; p != null; p = p.getParent()) {
        if (Files.isRegularFile(p.resolve("tests/boot-closure-services/FingerprintTypeableQual.hs"))
            && Files.isRegularFile(p.resolve("Makefile"))) {
          return p;
        }
      }
    } catch (Exception e) {
      check("repo root resolves", false, String.valueOf(e));
    }
    Path cwd = Path.of("").toAbsolutePath();
    for (Path p = cwd; p != null; p = p.getParent()) {
      if (Files.isRegularFile(p.resolve("tests/boot-closure-services/FingerprintTypeableQual.hs"))
          && Files.isRegularFile(p.resolve("Makefile"))) {
        return p;
      }
    }
    return null;
  }

  // ---------------------------------------------------------- Part 1: RTS

  static void rintDoubleRows() {
    // {input bits, expected output bits}, hand-derived from the pinned
    // primFloat.c semantics (biased-exponent dispatch, ties to even,
    // positive-zero edges, exact NaN passthrough).
    long[][] rows = {
      {0x0000000000000000L, 0x0000000000000000L}, // +0.0 -> +0.0
      {0x8000000000000000L, 0x0000000000000000L}, // -0.0 -> +0.0
      {0x3FE0000000000000L, 0x0000000000000000L}, // +0.5 -> +0.0
      {0xBFE0000000000000L, 0x0000000000000000L}, // -0.5 -> +0.0
      {0x3FB999999999999AL, 0x0000000000000000L}, // +0.2 -> +0.0
      {0xBFB999999999999AL, 0x0000000000000000L}, // -0.2 -> +0.0
      {0x3FF8000000000000L, 0x4000000000000000L}, // +1.5 -> +2.0
      {0x4004000000000000L, 0x4000000000000000L}, // +2.5 -> +2.0 (even)
      {0xBFF8000000000000L, 0xC000000000000000L}, // -1.5 -> -2.0
      {0xC004000000000000L, 0xC000000000000000L}, // -2.5 -> -2.0 (even)
      {0x4008000000000000L, 0x4008000000000000L}, // +3.0 unchanged
      {0x4330000000000000L, 0x4330000000000000L}, // +2^52 unchanged (exp 1075)
      {0x4330000000000001L, 0x4330000000000001L}, // +2^52+0.5 unchanged (exp 1075)
      {0x7FF0000000000000L, 0x7FF0000000000000L}, // +inf unchanged
      {0xFFF0000000000000L, 0xFFF0000000000000L}, // -inf unchanged
      {0x7FF8000000000001L, 0x7FF8000000000001L}, // NaN payload preserved
    };
    for (long[] row : rows) {
      double got = PrimFloatEncodeOps.rintDouble(Double.longBitsToDouble(row[0]));
      long bits = Double.doubleToRawLongBits(got);
      check(
          "rintDouble 0x" + Long.toHexString(row[0]),
          bits == row[1],
          "got 0x" + Long.toHexString(bits) + " want 0x" + Long.toHexString(row[1]));
    }
    // 1e15+0.5 is exactly representable and even after scaling: rounds to 1e15.
    double big = PrimFloatEncodeOps.rintDouble(1e15 + 0.5);
    check(
        "rintDouble 1e15+0.5 rounds to 1e15",
        Double.doubleToRawLongBits(big) == Double.doubleToLongBits(1e15),
        "got " + big);
  }

  static void rintFloatRows() {
    // {input bits, expected output bits}, same pinned semantics at float precision.
    int[][] rows = {
      {0x00000000, 0x00000000}, // +0.0f -> +0.0f
      {0x80000000, 0x00000000}, // -0.0f -> +0.0f
      {0x3F000000, 0x00000000}, // +0.5f -> +0.0f
      {0xBF000000, 0x00000000}, // -0.5f -> +0.0f
      {0x3E4CCCCD, 0x00000000}, // +0.2f -> +0.0f
      {0x3FC00000, 0x40000000}, // +1.5f -> +2.0f
      {0x40200000, 0x40000000}, // +2.5f -> +2.0f (even)
      {0xBFC00000, 0xC0000000}, // -1.5f -> -2.0f
      {0x3F800000, 0x3F800000}, // +1.0f unchanged
      {0x4B000000, 0x4B000000}, // +2^23 unchanged (exp 150)
      {0x7F800000, 0x7F800000}, // +inf unchanged
      {0xFF800000, 0xFF800000}, // -inf unchanged
      {0x7FC00001, 0x7FC00001}, // NaN payload preserved
    };
    for (int[] row : rows) {
      float got = PrimFloatEncodeOps.rintFloat(Float.intBitsToFloat(row[0]));
      int bits = Float.floatToRawIntBits(got);
      check(
          "rintFloat 0x" + Integer.toHexString(row[0]),
          bits == row[1],
          "got 0x" + Integer.toHexString(bits) + " want 0x" + Integer.toHexString(row[1]));
    }
  }

  static void panicRows() {
    Fiber f = new Fiber(100_000, 1000, true);
    int st = CStringOps.panic(f, Addr.staticBytes(new byte[] {'b', 'o', 'o', 'm'}));
    check("panic static ascii status", st == Abi.FAULT, "status=" + st);
    check("panic static ascii message", "boom".equals(f.faultMessage()), String.valueOf(f.faultMessage()));

    Fiber f2 = new Fiber(100_000, 1000, true);
    int st2 = CStringOps.panic(f2, Addr.staticBytes(new byte[] {'a', 0, 'b'}));
    check("panic embedded NUL stops", st2 == Abi.FAULT && "a".equals(f2.faultMessage()),
        "status=" + st2 + " msg=" + f2.faultMessage());

    Fiber f3 = new Fiber(100_000, 1000, true);
    int st3 = CStringOps.panic(f3, Addr.staticBytes(new byte[] {'x', 'y'}));
    check("panic virtual terminator", st3 == Abi.FAULT && "xy".equals(f3.faultMessage()),
        "status=" + st3 + " msg=" + f3.faultMessage());

    Fiber f4 = new Fiber(100_000, 1000, true);
    int st4 = CStringOps.panic(f4, Addr.staticBytes("λ".getBytes(StandardCharsets.UTF_8)));
    check("panic utf8 message", st4 == Abi.FAULT && "λ".equals(f4.faultMessage()),
        "status=" + st4 + " msg=" + f4.faultMessage());

    try (NativeSegment seg = new NativeSegment(8)) {
      seg.setByte(0, (byte) 'h');
      seg.setByte(1, (byte) 'i');
      seg.setByte(2, (byte) 0);
      Fiber f5 = new Fiber(100_000, 1000, true);
      int st5 = CStringOps.panic(f5, seg.addr(0));
      check("panic native message", st5 == Abi.FAULT && "hi".equals(f5.faultMessage()),
          "status=" + st5 + " msg=" + f5.faultMessage());
    }

    Fiber f6 = new Fiber(100_000, 1000, true);
    int st6 = CStringOps.panic(f6, Addr.staticBytes(new byte[] {(byte) 0xFF, (byte) 0xFE}));
    check(
        "panic malformed input faults with message",
        st6 == Abi.FAULT && f6.faultMessage() != null && f6.faultMessage().startsWith("cstring is not valid UTF-8"),
        "status=" + st6 + " msg=" + f6.faultMessage());

    // Boundary: 65,536 'a' bytes with the virtual NUL at payload end is accepted.
    byte[] maxPayload = new byte[65536];
    java.util.Arrays.fill(maxPayload, (byte) 'a');
    Fiber fMax = new Fiber(100_000, 1000, true);
    int stMax = CStringOps.panic(fMax, Addr.staticBytes(maxPayload));
    check(
        "panic static max length accepted",
        stMax == Abi.FAULT && "a".repeat(65536).equals(fMax.faultMessage()),
        "status=" + stMax + " len=" + (fMax.faultMessage() == null ? "null" : fMax.faultMessage().length()));

    // Boundary: 65,537 'a' bytes with no NUL refuses.
    byte[] overPayload = new byte[65537];
    java.util.Arrays.fill(overPayload, (byte) 'a');
    Fiber fOver = new Fiber(100_000, 1000, true);
    int stOver = CStringOps.panic(fOver, Addr.staticBytes(overPayload));
    check(
        "panic static over length refuses",
        stOver == Abi.FAULT
            && fOver.faultMessage() != null
            && fOver.faultMessage().contains("exceeds maximum diagnostic length"),
        "status=" + stOver + " msg=" + fOver.faultMessage());

    // Boundary: pinned NATIVE ByteArray with 65,537+ non-NUL bytes refuses.
    ByteArray pinnedOver = ByteArrayOps.newPinnedByteArray(65538);
    ByteArrayOps.set(pinnedOver, 0, 65538, (long) 'a');
    Addr pinnedOverAddr = ByteArrayOps.mutableByteArrayContents(pinnedOver);
    Fiber fNativeOver = new Fiber(100_000, 1000, true);
    int stNativeOver = CStringOps.panic(fNativeOver, pinnedOverAddr);
    check(
        "panic native over length refuses",
        stNativeOver == Abi.FAULT
            && fNativeOver.faultMessage() != null
            && fNativeOver.faultMessage().contains("exceeds maximum diagnostic length"),
        "status=" + stNativeOver + " msg=" + fNativeOver.faultMessage());

    try {
      CStringOps.panic(null, Addr.staticBytes(new byte[] {'x'}));
      check("panic null fiber refused", false, "no exception");
    } catch (IllegalStateException e) {
      check("panic null fiber refused", e.getMessage() != null && e.getMessage().contains("REFUSED"),
          String.valueOf(e.getMessage()));
    }

    Fiber f7 = new Fiber(100_000, 1000, true);
    int st7 = CStringOps.absentError(f7, Addr.staticBytes(new byte[] {'q'}));
    check("absentError status", st7 == Abi.FAULT, "status=" + st7);
    check("absentError message", "Oops!  Entered absent arg q".equals(f7.faultMessage()),
        String.valueOf(f7.faultMessage()));

    try {
      CStringOps.absentError(null, Addr.staticBytes(new byte[] {'x'}));
      check("absentError null fiber refused", false, "no exception");
    } catch (IllegalStateException e) {
      check("absentError null fiber refused", e.getMessage() != null && e.getMessage().contains("REFUSED"),
          String.valueOf(e.getMessage()));
    }
  }

  static void partRts() {
    rintDoubleRows();
    rintFloatRows();
    panicRows();
    check(
        "loader admits CStringOps",
        Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/CStringOps"),
        "RTS_ALLOWLIST=" + Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/CStringOps"));
    check(
        "loader admits PrimFloatEncodeOps",
        Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/PrimFloatEncodeOps"),
        "RTS_ALLOWLIST=" + Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/PrimFloatEncodeOps"));
  }

  // ------------------------------------------------- Part 1: Admission

  static final List<Rep> TOK = List.of();
  static final List<Rep> ADDR = List.of(Rep.ADDR);
  static final List<Rep> DOUBLE = List.of(Rep.DOUBLE);
  static final List<Rep> FLOAT = List.of(Rep.FLOAT);
  static final List<Rep> INT = List.of(Rep.INT);

  /**
   * Synthetic primcall verdict over locals ({@code dummies} leading INT
   * closure parameters the primcall does not take, mirroring the
   * WeakQualSourceCheck foreign helper). The primcall carries no conv,
   * safety, target, or function flag (pinned Panic shape).
   */
  static Admission.Verdict admitPrimcall(
      String label, String unit, List<List<Rep>> argReps, List<Rep> resultReps, int dummies) {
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
        new OpE(new Op("primcall", label, unit, null, null, null, null), args, resultReps, null);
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

  static Admission.Verdict admitForeign(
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

  static void expectAdmit(String name, Admission.Verdict v) {
    check(name + " admits", v.refusal() == null, String.valueOf(v.refusal()));
  }

  static void expectRefuse(String name, Admission.Verdict v, String needle) {
    check(
        name + " refuses",
        v.refusal() != null && v.refusal().contains(needle),
        String.valueOf(v.refusal()));
  }

  static void partAdmission() {
    for (String label : List.of("stg_paniczh", "stg_absentErrorzh")) {
      expectAdmit(
          label + " exact",
          admitPrimcall(label, "ghc-internal", List.of(ADDR, TOK), List.of(), 0));
      expectRefuse(
          label + " wrong unit",
          admitPrimcall(label, "main", List.of(ADDR, TOK), List.of(), 0),
          "primcall operation " + label);
      expectRefuse(
          label + " missing token",
          admitPrimcall(label, "ghc-internal", List.of(ADDR), List.of(), 1),
          "primcall operation " + label);
      expectRefuse(
          label + " extra arg",
          admitPrimcall(label, "ghc-internal", List.of(ADDR, TOK, TOK), List.of(), 0),
          "primcall operation " + label);
      expectRefuse(
          label + " int result",
          admitPrimcall(label, "ghc-internal", List.of(ADDR, TOK), INT, 0),
          "primcall operation " + label);
      expectRefuse(
          label + " word lane",
          admitPrimcall(label, "ghc-internal", List.of(List.of(Rep.WORD), TOK), List.of(), 0),
          "primcall operation " + label);
      expectRefuse(
          label + " non-void token",
          admitPrimcall(label, "ghc-internal", List.of(ADDR, INT), List.of(), 0),
          "primcall operation " + label);
    }
    expectRefuse(
        "aToWordzh stays refused",
        admitPrimcall("aToWordzh", "ghc-internal", List.of(ADDR, TOK), List.of(), 0),
        "primcall operation aToWordzh");
    expectRefuse(
        "panic bogus label",
        admitPrimcall("stg_paniczhBogus", "ghc-internal", List.of(ADDR, TOK), List.of(), 0),
        "primcall operation stg_paniczhBogus");

    for (String label : List.of("rintDouble", "rintFloat")) {
      List<Rep> lane = label.equals("rintDouble") ? DOUBLE : FLOAT;
      expectAdmit(
          label + " exact",
          admitForeign(label, "ccall", "unsafe", "static", true, List.of(lane, TOK), lane, 0));
      expectRefuse(
          label + " capi conv",
          admitForeign(label, "capi", "unsafe", "static", true, List.of(lane, TOK), lane, 0),
          "foreign operation " + label);
      expectRefuse(
          label + " safe safety",
          admitForeign(label, "ccall", "safe", "static", true, List.of(lane, TOK), lane, 0),
          "foreign operation " + label);
      // Synthetic ops keep their label (the Reader assigns <dynamic> only
      // when parsing document text; the single-doc legs below pin that).
      expectRefuse(
          label + " dynamic target",
          admitForeign(label, "ccall", "unsafe", "dynamic", true, List.of(lane, TOK), lane, 0),
          "foreign operation " + label);
      expectRefuse(
          label + " non-function",
          admitForeign(label, "ccall", "unsafe", "static", false, List.of(lane, TOK), lane, 0),
          "foreign operation " + label);
      expectRefuse(
          label + " missing token",
          admitForeign(label, "ccall", "unsafe", "static", true, List.of(lane), lane, 1),
          "foreign operation " + label);
      expectRefuse(
          label + " non-void token",
          admitForeign(label, "ccall", "unsafe", "static", true, List.of(lane, INT), lane, 0),
          "foreign operation " + label);
      List<Rep> other = label.equals("rintDouble") ? FLOAT : DOUBLE;
      expectRefuse(
          label + " swapped result",
          admitForeign(label, "ccall", "unsafe", "static", true, List.of(lane, TOK), other, 0),
          "foreign operation " + label);
      expectRefuse(
          label + " swapped lane",
          admitForeign(label, "ccall", "unsafe", "static", true, List.of(other, TOK), lane, 0),
          "foreign operation " + label);
      expectRefuse(
          label + " memcpy label",
          admitForeign("memcpy", "ccall", "unsafe", "static", true, List.of(lane, TOK), lane, 0),
          "foreign operation memcpy");
      expectRefuse(
          label + " bogus label",
          admitForeign(
              label + "Bogus", "ccall", "unsafe", "static", true, List.of(lane, TOK), lane, 0),
          "foreign operation " + label + "Bogus");
    }
  }

  // ------------------------------------------------- Part 1: Codegen

  static String mutate(String base, String needle, String replacement, String what) {
    if (!base.contains(needle)) {
      FAILURES.add("boot-closure fixture drift: " + what);
      return base;
    }
    return base.replace(needle, replacement);
  }

  static Map<String, byte[]> compileSingle(Path src, String prefix) throws Exception {
    // Absolute: child processes resolve these paths under their own cwd.
    Path dir = Files.createTempDirectory(prefix).toAbsolutePath();
    Path jstg = dir.resolve(src.getFileName());
    Files.copy(src, jstg);
    Map<String, byte[]> entries = Main.compile(List.of(jstg));
    Path jar = dir.resolve("out.jar");
    Main.writeJar(jar, entries);
    Map<String, byte[]> jarFiles = new LinkedHashMap<>();
    try (JarFile jf = new JarFile(jar.toFile())) {
      var en = jf.entries();
      while (en.hasMoreElements()) {
        var e = en.nextElement();
        if (!e.isDirectory()) {
          try (var in = jf.getInputStream(e)) {
            jarFiles.put(e.getName(), in.readAllBytes());
          }
        }
      }
    }
    return jarFiles;
  }

  static void refuseSingle(
      String mutated, String prefix, String module, String needle, String label,
      String entry, int arity, List<String> argReps, List<String> resultReps) throws Exception {
    Path tmp = Files.createTempFile("boot-closure-mutated-", ".jstg.json").toAbsolutePath();
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileSingle(tmp, prefix);
    String manifest = null;
    for (Map.Entry<String, byte[]> e : jar.entrySet()) {
      if (e.getKey().endsWith(".link.json")) {
        manifest = new String(e.getValue(), StandardCharsets.UTF_8);
      }
    }
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle),
        String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link(module, entry, arity, argReps, resultReps);
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle),
        String.valueOf(rejected));
  }

  static void partCodegenNegatives(Path root) throws Exception {
    Path panicDoc = root.resolve("tests/boot-closure-services/closure/GHC.Internal.Prim.Panic.jstg.json");
    if (!Files.isRegularFile(panicDoc)) {
      check("panic closure doc present", false, String.valueOf(panicDoc));
      return;
    }
    check("panic closure doc present", true, "");
    String panicBase = Files.readString(panicDoc, StandardCharsets.UTF_8);
    if (panicBase.contains("\"kind\":\"refused\"")) {
      check("panic closure doc has no refusal marker", false, "vendored doc pre-refused");
      return;
    }
    // aToWordzh keeps its held refusal on the exact panic shape.
    refuseSingle(
        mutate(panicBase, "\"label\":\"stg_paniczh\"", "\"label\":\"aToWordzh\"", "panic label"),
        "panic-mutated-", "GHC.Internal.Prim.Panic", "primcall operation aToWordzh",
        "panic aToWordzh label", "panicError", 1, List.of("addr"), List.of("lifted"));
    // A same-label site from another unit stays refused.
    refuseSingle(
        mutate(
            panicBase,
            "\"label\":\"stg_paniczh\",\"unit\":\"ghc-internal\"",
            "\"label\":\"stg_paniczh\",\"unit\":\"main\"",
            "panic unit"),
        "panic-mutated-", "GHC.Internal.Prim.Panic", "primcall operation stg_paniczh",
        "panic wrong unit", "panicError", 1, List.of("addr"), List.of("lifted"));
    // Dropped state token: wrong arity.
    String tokenArg =
        ",{\"var\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.Prim\","
            + "\"name\":\"realWorld#\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}}";
    if (panicBase.split(java.util.regex.Pattern.quote(tokenArg), -1).length - 1 != 3) {
      check("panic token anchor count", false, "expected 3 token args");
    } else {
      refuseSingle(
          panicBase.replace(tokenArg, ""),
          "panic-mutated-", "GHC.Internal.Prim.Panic", "primcall operation stg_paniczh",
          "panic dropped token arity", "panicError", 1, List.of("addr"), List.of("lifted"));
    }

    // rint negatives mutate the install RealFracMethods document (read-only).
    Path bootJar =
        firstPresent(
            root.resolve(".build/boot-archive/boot-archive.jar"),
            Path.of(INSTALL_PREFIX + "/share/ghc-jvm/boot-archive.jar"));
    Path docsDir = bootJar == null ? null : bootJar.getParent().resolve("docs");
    if (docsDir == null || !Files.isDirectory(docsDir)) {
      docsDir = Path.of(INSTALL_PREFIX + "/share/ghc-jvm/docs");
    }
    if (!Files.isDirectory(docsDir)) {
      check("install docs present", false, String.valueOf(docsDir));
      return;
    }
    Path rintDoc = docsDir.resolve("GHC.Internal.Float.RealFracMethods.jstg.json");
    if (!Files.isRegularFile(rintDoc)) {
      check("realfracmethods doc present", false, String.valueOf(rintDoc));
      return;
    }
    String rintBase = Files.readString(rintDoc, StandardCharsets.UTF_8);
    String doubleOp =
        "{\"conv\":\"ccall\",\"is_function\":true,\"k\":\"foreign\",\"label\":\"rintDouble\","
            + "\"safety\":\"unsafe\",\"target\":\"static\"}";
    // memcpy keeps its held refusal on the exact rint shape.
    refuseSingle(
        mutate(rintBase, "\"label\":\"rintDouble\"", "\"label\":\"memcpy\"", "rint label"),
        "rint-mutated-", "GHC.Internal.Float.RealFracMethods", "foreign operation memcpy",
        "rint memcpy label", "roundDoubleInt", 1, List.of("lifted"), List.of("lifted"));
    refuseSingle(
        mutate(rintBase, "\"safety\":\"unsafe\",\"target\":\"static\"},\"result_reps\":[\"double\"]",
            "\"safety\":\"safe\",\"target\":\"static\"},\"result_reps\":[\"double\"]", "rint safety"),
        "rint-mutated-", "GHC.Internal.Float.RealFracMethods", "foreign operation rintDouble",
        "rint safe safety", "roundDoubleInt", 1, List.of("lifted"), List.of("lifted"));
    refuseSingle(
        mutate(rintBase, "\"conv\":\"ccall\",\"is_function\":true,\"k\":\"foreign\",\"label\":\"rintDouble\"",
            "\"conv\":\"capi\",\"is_function\":true,\"k\":\"foreign\",\"label\":\"rintDouble\"", "rint conv"),
        "rint-mutated-", "GHC.Internal.Float.RealFracMethods", "foreign operation rintDouble",
        "rint capi conv", "roundDoubleInt", 1, List.of("lifted"), List.of("lifted"));
    refuseSingle(
        mutate(rintBase, doubleOp,
            "{\"conv\":\"ccall\",\"k\":\"foreign\",\"safety\":\"unsafe\",\"target\":\"dynamic\"}",
            "rint target"),
        "rint-mutated-", "GHC.Internal.Float.RealFracMethods", "foreign operation <dynamic>",
        "rint dynamic target", "roundDoubleInt", 1, List.of("lifted"), List.of("lifted"));
    refuseSingle(
        mutate(rintBase, "\"target\":\"static\"},\"result_reps\":[\"double\"]",
            "\"target\":\"static\"},\"result_reps\":[\"float\"]", "rint result"),
        "rint-mutated-", "GHC.Internal.Float.RealFracMethods", "foreign operation rintDouble",
        "rint swapped result", "roundDoubleInt", 1, List.of("lifted"), List.of("lifted"));
  }

  // ------------------------------------------------------------ Part 2

  static String classBlob(Map<String, byte[]> entries, String key) {
    byte[] code = entries.get(key);
    return code == null ? null : new String(code, StandardCharsets.ISO_8859_1);
  }

  static String manifestOf(Map<String, byte[]> entries, String key) {
    byte[] raw = entries.get(key);
    return raw == null ? null : new String(raw, StandardCharsets.UTF_8);
  }

  static void assertZeroRefusals(Map<String, byte[]> entries, String key, String tag) {
    String manifest = manifestOf(entries, key);
    if (manifest == null) {
      check(tag + " manifest present", false, key);
      return;
    }
    check(tag + " manifest present", true, "");
    String[] segments = manifest.split("\"kind\":\"refused\"");
    if (segments.length == 1) {
      check(tag + " admits with zero refused bindings", true, "");
      return;
    }
    StringBuilder detail = new StringBuilder("refused=" + (segments.length - 1));
    for (int i = 1; i < Math.min(segments.length, 4); i++) {
      String ctx = segments[i];
      detail.append(" [").append(i).append("] ")
          .append(ctx.substring(0, Math.min(200, ctx.length())));
    }
    check(tag + " admits with zero refused bindings", false, detail.toString());
  }

  /**
   * Targeted admission: the named bindings must be present and NOT refused
   * (other bindings in the same module may stay refused). Binding kinds
   * come from the link manifest ({@code id.name} plus {@code kind}).
   */
  static void assertBindingsAdmitted(
      Map<String, byte[]> entries, String key, String tag, List<String> names) {
    String manifest = manifestOf(entries, key);
    if (manifest == null) {
      check(tag + " manifest present", false, key);
      return;
    }
    check(tag + " manifest present", true, "");
    Map<String, Object> root;
    try {
      root = Json.obj(Json.parse(manifest.getBytes(StandardCharsets.UTF_8)), tag);
    } catch (Json.Refused bad) {
      check(tag + " manifest parses", false, String.valueOf(bad.getMessage()));
      return;
    }
    List<Object> bindings;
    try {
      bindings = Json.arr(Json.get(root, "bindings", tag), tag);
    } catch (Json.Refused bad) {
      check(tag + " manifest has bindings", false, String.valueOf(bad.getMessage()));
      return;
    }
    Map<String, String> kinds = new LinkedHashMap<>();
    for (Object b : bindings) {
      try {
        Map<String, Object> bm = Json.obj(b, tag);
        Map<String, Object> id = Json.obj(Json.get(bm, "id", tag), tag);
        kinds.put(Json.str(Json.get(id, "name", tag), tag), Json.str(Json.get(bm, "kind", tag), tag));
      } catch (Json.Refused bad) {
        check(tag + " binding parses", false, String.valueOf(bad.getMessage()));
        return;
      }
    }
    for (String name : names) {
      String kind = kinds.get(name);
      check(tag + " " + name + " admitted",
          kind != null && !"refused".equals(kind), "kind=" + kind);
    }
  }

  static void partClosure(Path root) throws Exception {
    Path bootJar =
        firstPresent(
            root.resolve(".build/boot-archive/boot-archive.jar"),
            Path.of(INSTALL_PREFIX + "/share/ghc-jvm/boot-archive.jar"));
    check("closure toolchain present", bootJar != null, "bootJar=" + bootJar);
    if (bootJar == null) {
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
    java.util.Set<String> baseNames = new java.util.HashSet<>();
    for (Path p : baseDocs) {
      baseNames.add(p.getFileName().toString());
    }
    List<Path> closureDocs =
        List.of(
            root.resolve("tests/boot-closure-services/closure/GHC.Internal.Prim.Panic.jstg.json"),
            root.resolve("tests/weak-qual-src/closure/GHC.Internal.System.Mem.jstg.json"),
            root.resolve("s0-prep/managed-span/closure/GHC.Internal.Control.Monad.jstg.json"));
    boolean closuresPresent = true;
    for (Path p : closureDocs) {
      boolean ok = Files.isRegularFile(p);
      check("closure refresh present " + p.getFileName(), ok, String.valueOf(p));
      closuresPresent &= ok;
    }
    if (!closuresPresent) {
      return;
    }
    List<Path> docs = new ArrayList<>(baseDocs);
    for (Path p : closureDocs) {
      if (baseNames.contains(p.getFileName().toString())) {
        check("closure refresh still needed " + p.getFileName(), false,
            "install closure now ships it; delete the refresh");
        return;
      }
      docs.add(p);
    }
    Map<String, byte[]> entries;
    try {
      entries = Main.compile(docs);
    } catch (Exception e) {
      check("closure compiles", false, String.valueOf(e));
      return;
    }
    check("closure compiles", true, "modules=" + entries.size());

    String panicBlob =
        classBlob(entries, "hs/ghc-internal/GHC/Internal/Prim/Panic.class");
    check(
        "panic lowers to CStringOps.panic",
        panicBlob != null
            && panicBlob.contains("ghcjvm/rts/CStringOps")
            && panicBlob.contains("panic")
            && panicBlob.contains("(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;)I"),
        panicBlob == null ? "no Panic class" : "missing runtime target/descriptor");
    check(
        "panic lowers to CStringOps.absentError",
        panicBlob != null && panicBlob.contains("absentError"),
        panicBlob == null ? "no Panic class" : "missing absentError leg");
    String rintBlob =
        classBlob(entries, "hs/ghc-internal/GHC/Internal/Float/RealFracMethods.class");
    check(
        "realfracmethods lowers to PrimFloatEncodeOps.rintDouble",
        rintBlob != null
            && rintBlob.contains("ghcjvm/rts/PrimFloatEncodeOps")
            && rintBlob.contains("rintDouble")
            && rintBlob.contains("(D)D"),
        rintBlob == null ? "no RealFracMethods class" : "missing runtime target/descriptor");
    check(
        "realfracmethods lowers to PrimFloatEncodeOps.rintFloat",
        rintBlob != null && rintBlob.contains("rintFloat") && rintBlob.contains("(F)F"),
        rintBlob == null ? "no RealFracMethods class" : "missing runtime target/descriptor");

    assertZeroRefusals(
        entries, "hs/ghc-internal/GHC/Internal/Prim/Panic.link.json", "prim panic");
    assertZeroRefusals(
        entries, "hs/ghc-internal/GHC/Internal/Bignum/BigNat.link.json", "bignum bignat");
    assertZeroRefusals(
        entries, "hs/ghc-internal/GHC/Internal/Bignum/Natural.link.json", "bignum natural");
    assertZeroRefusals(
        entries, "hs/ghc-internal/GHC/Internal/Bignum/WordArray.link.json", "bignum wordarray");
    assertZeroRefusals(
        entries,
        "hs/ghc-internal/GHC/Internal/Float/RealFracMethods.link.json",
        "float realfracmethods");
    assertBindingsAdmitted(
        entries, "hs/ghc-internal/GHC/Internal/Event/Manager.link.json", "event manager",
        List.of("step4", "step5"));
    assertBindingsAdmitted(
        entries, "hs/ghc-internal/GHC/Internal/Conc/Sync.link.json", "conc sync",
        List.of("setAllocationCounter1"));
  }

  // ------------------------------------------------------------ Part 3

  static final class QualProgram {
    final String stem;
    final String expect;

    QualProgram(String stem, String expect) {
      this.stem = stem;
      this.expect = expect;
    }
  }

  static final String FINGERPRINT_EXPECT =
      "FP-FINGERPRINT fingerprint0=00000000000000000000000000000000\n"
          + "FP-FINGERPRINT empty=d41d8cd98f00b204e9800998ecf8427e\n"
          + "FP-FINGERPRINT abc=2fd36776089275271be2a71ed2c95d2b\n"
          + "FP-FINGERPRINT nul=fac8e851da01bf5d1f9456cc0a34da49\n"
          + "FP-FINGERPRINT lambda=737eb8ff0ce9116ee43794e99b0a3c61\n"
          + "FP-FINGERPRINT gclef=8f2daf0991bb43d8e78732dea0a72229\n"
          + "FP-FINGERPRINT long=e5c1dd0aefb42733fb15f9dab7f540c2\n"
          + "FP-FINGERPRINT combined=4249f1628ece809f61df1c1a353f688f\n"
          + "FP-TYPEABLE int=Int\n"
          + "FP-TYPEABLE intfp=7bfc0019dbaae284e31a46fcf295a4d2\n"
          + "FP-TYPEABLE bool=Bool\n"
          + "FP-TYPEABLE listint=[Int]\n"
          + "FP-TYPEABLE maybestr=Maybe [Char]\n"
          + "FP-TYPEABLE either=Either Int Bool\n"
          + "FP-TYPEABLE tc-pkg=ghc-internal\n"
          + "FP-TYPEABLE tc-mod=GHC.Internal.Types\n"
          + "FP-TYPEABLE tc-name=List\n"
          + "FP-TYPEABLE eqt-int-int=True\n"
          + "FP-TYPEABLE eqt-int-bool=False\n";

  static final String NATURAL_EXPECT =
      "NAT-SUB sub=63\n"
          + "NAT-SUB big=1361129467683753853816604941579653742591\n"
          + "NAT-QUOTREM qr=(14,2)\n"
          + "NAT-GCD gcd=6\n"
          + "NAT-SHOW pow=1606938044258990275541962092341162602522202993782792835301376\n"
          + "SUM-INT int=42\n"
          + "SUM-INT str=-1\n"
          + "SUM-STR int=is-int\n"
          + "SUM-STR str=ok\n"
          + "SUM-NEST pair=7\n"
          + "SUM-NEST str=-1\n"
          + "RF-ROUND-DI [-2,-2,0,0,0,0,0,2,2,1000000000000000]\n"
          + "RF-ROUND-DG [-2,-2,0,0,0,0,0,2,2,1000000000000000]\n"
          + "RF-ROUND-FI [-2,-2,0,0,0,0,0,2,2,999999986991104]\n"
          + "RF-ROUND-FG [-2,-2,0,0,0,0,0,2,2,999999986991104]\n"
          + "RF-PROPER-D [(-2,-0.5),(-1,-0.5),(0,-0.5),(0,-0.2),(0,0.0),(0,0.2),(0,0.5),(1,0.5),(2,0.5),(1000000000000000,0.5)]\n"
          + "RF-PROPER-F [(-2,-0.5),(-1,-0.5),(0,-0.5),(0,-0.2),(0,0.0),(0,0.2),(0,0.5),(1,0.5),(2,0.5),(999999986991104,0.0)]\n"
          + "RF-FLOOR-D [-3,-2,-1,-1,0,0,0,1,2,1000000000000000]\n"
          + "RF-CEIL-D [-2,-1,0,0,0,1,1,2,3,1000000000000001]\n"
          + "RF-TRUNC-D [-2,-1,0,0,0,0,0,1,2,1000000000000000]\n"
          + "RF-FLOOR-F [-3,-2,-1,-1,0,0,0,1,2,999999986991104]\n"
          + "RF-CEIL-F [-2,-1,0,0,0,1,1,2,3,999999986991104]\n"
          + "RF-TRUNC-F [-2,-1,0,0,0,0,0,1,2,999999986991104]\n"
          + "RF-CASTW32=3212836864\n"
          + "RF-ENCF-NEG=3212836864\n";

  static final List<QualProgram> PROGRAMS =
      List.of(
          new QualProgram("FingerprintTypeableQual", FINGERPRINT_EXPECT),
          new QualProgram("NaturalAndRealFracQual", NATURAL_EXPECT));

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
            "boot-closure-check-stdout-drain");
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
            "boot-closure-check-stderr-drain");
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

  static void partPrograms(Path work, Path root) throws Exception {
    Path qualDir = root.resolve("tests/boot-closure-services");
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
    // The Fingerprint legs hash through Bouncy Castle MD5 (pinned
    // org.bouncycastle:bcprov-jdk18on:1.83, the same jar the executable
    // assembler passes via --dep); it rides the run classpath.
    Path bcJar = root.resolve(".build/deps/bcprov-jdk18on-1.83.jar");
    check("bouncycastle jar present", Files.isRegularFile(bcJar), String.valueOf(bcJar));
    if (!Files.isRegularFile(bcJar)) {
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
    java.util.Set<String> baseNames = new java.util.HashSet<>();
    for (Path p : baseDocs) {
      baseNames.add(p.getFileName().toString());
    }
    List<Path> closureDocs =
        List.of(
            root.resolve("tests/boot-closure-services/closure/GHC.Internal.Prim.Panic.jstg.json"),
            root.resolve("tests/weak-qual-src/closure/GHC.Internal.System.Mem.jstg.json"),
            root.resolve("s0-prep/managed-span/closure/GHC.Internal.Control.Monad.jstg.json"));
    for (Path p : closureDocs) {
      if (!Files.isRegularFile(p)) {
        check("closure refresh present " + p.getFileName(), false, String.valueOf(p));
        return;
      }
      if (baseNames.contains(p.getFileName().toString())) {
        check("closure refresh still needed " + p.getFileName(), false,
            "install closure now ships it; delete the refresh");
        return;
      }
    }
    check("closure refresh present", true, "count=" + closureDocs.size());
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
              "note boot-closure: "
                  + qp.stem
                  + " "
                  + opt
                  + " link+run skipped after admission refusal: "
                  + ourRefusals);
          continue;
        }
        Map<String, byte[]> merged = new LinkedHashMap<>(bootEntries);
        merged.putAll(entries);
        Path program = run.resolve("boot-closure-program.jar");
        Main.writeJar(program, merged);
        List<String> runArgv =
            List.of(
                javaBin,
                "--enable-native-access=ALL-UNNAMED",
                "-Dghcjvm.posi.lib=" + posiLib,
                "-Xmx1g",
                "-cp",
                rtsJar + ":" + bcJar,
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

  // ------------------------------------------------------------------- entry

  /** Runs the RTS, admission, codegen, closure, and program legs. Exits nonzero on any failure. */
  public static void main(String[] args) {
    try {
      // Absolute: child frontend/run processes resolve these under their own cwd.
      Path work = Files.createTempDirectory("boot-closure-services-check-").toAbsolutePath();
      partRts();
      partAdmission();
      Path root = repoRoot();
      if (root == null) {
        check("repo root resolves", false, "no ancestor carries tests/boot-closure-services + Makefile");
      } else {
        partCodegenNegatives(root);
        partClosure(root);
        partPrograms(work, root);
      }
    } catch (Exception e) {
      check("check runs", false, String.valueOf(e));
    }
    if (FAILURES.isEmpty()) {
      System.out.println("BootClosureServicesCheck: all checks passed");
    } else {
      System.out.println("BootClosureServicesCheck: " + FAILURES.size() + " failures: " + FAILURES);
      System.exit(1);
    }
  }
}
