// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.ClassModel;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * Executes source-produced scalar FMA finished methods against the frozen native oracle.
 * The methods are extracted from native library envelope e04819de868c162a97772892326b88ea
 * 5b341f5833d952337b02b2577332523f, produced from frontend document
 * 89cf3932f7e0882bd13fb1c082ef0ed6f8569db40d8b78f8501b2c5748db04a5 (full source
 * a810cc9950af2a708c35c9b2dafe6f6e983864da0158fa9c91ec962d8931f17b).
 */
public final class NativeFmaExecutionCheck {
  private NativeFmaExecutionCheck() {}

  private record Inputs(long x, long y, long z) {}

  private static final int[] EDGE_ROWS = {0, 1, 5, 9, 14, 17, 20, 23};
  private static final Inputs[] FLOAT_INPUTS = {
      new Inputs(0x3f800001L, 0x3f7ffffeL, 0xbf800000L),
      new Inputs(0x3f800001L, 0x3f7ffffeL, 0x3f800000L),
      new Inputs(0x00000000L, 0x3f800000L, 0x80000000L),
      new Inputs(0x00000001L, 0x3f000000L, 0x00000001L),
      new Inputs(0x7f7fffffL, 0x40000000L, 0xff7fffffL),
      new Inputs(0x7f800000L, 0x00000000L, 0x3f800000L),
      new Inputs(0x7fc12345L, 0x40000000L, 0x3f800000L),
      new Inputs(0xbfc00000L, 0x40100000L, 0x3f400000L)
  };
  private static final Inputs[] DOUBLE_INPUTS = {
      new Inputs(0x3ff0000000000001L, 0x3feffffffffffffeL, 0xbff0000000000000L),
      new Inputs(0x3ff0000000000001L, 0x3feffffffffffffeL, 0x3ff0000000000000L),
      new Inputs(0x0000000000000000L, 0x3ff0000000000000L, 0x8000000000000000L),
      new Inputs(0x0000000000000001L, 0x3fe0000000000000L, 0x0000000000000001L),
      new Inputs(0x7fefffffffffffffL, 0x4000000000000000L, 0xffefffffffffffffL),
      new Inputs(0x7ff0000000000000L, 0x0000000000000000L, 0x3ff0000000000000L),
      new Inputs(0x7ff8123456789abcL, 0x4000000000000000L, 0x3ff0000000000000L),
      new Inputs(0xbff8000000000000L, 0x4002000000000000L, 0x3fe8000000000000L)
  };

  private static int checks;

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) throw new AssertionError("FAIL " + name);
  }

  private static Map<Integer, Long> readOracle(Path path) throws Exception {
    byte[] bytes = Files.readAllBytes(path);
    String sha = hex(MessageDigest.getInstance("SHA-256").digest(bytes));
    check("native FMA expectation SHA is the preserved oracle",
        sha.equals("4756a38eb9164cced1203610dc6d55298dc3cdc87bf88947eb9f1f614666ca1d"));
    List<String> lines = Files.readAllLines(path, StandardCharsets.US_ASCII);
    Map<Integer, Long> result = new HashMap<>();
    for (String line : lines) {
      String[] cols = line.split(" ");
      if (cols.length != 2) throw new AssertionError("bad native FMA oracle row: " + line);
      if (result.put(Integer.parseInt(cols[0]), Long.parseLong(cols[1])) != null) {
        throw new AssertionError("duplicate native FMA oracle selector: " + cols[0]);
      }
    }
    check("native FMA expectation has all 385 ordered observations", result.size() == 385
        && result.keySet().stream().mapToInt(Integer::intValue).min().orElse(-1) == 0
        && result.keySet().stream().mapToInt(Integer::intValue).max().orElse(-1) == 384);
    check("native FMA default selector remains -1", Long.valueOf(-1).equals(result.get(384)));
    return Map.copyOf(result);
  }

  private static String hex(byte[] bytes) {
    StringBuilder out = new StringBuilder(bytes.length * 2);
    for (byte value : bytes) out.append(String.format("%02x", value & 0xff));
    return out.toString();
  }

  private static FinishedModuleReplay.FinishedMethod readMethod(Path path, String expectedSha)
      throws Exception {
    String sha = hex(MessageDigest.getInstance("SHA-256").digest(Files.readAllBytes(path)));
    check("source-produced FMA method bytes match captured " + path.getFileName(),
        sha.equals(expectedSha));
    FinishedModuleReplay.FinishedMethod method =
        FinishedModuleReplay.decode(Files.readString(path, StandardCharsets.UTF_8));
    if (method.infos().size() != 1) {
      throw new AssertionError("FMA method must carry exactly one info: " + path);
    }
    var info = method.infos().get(0);
    if (info.kind() != FinishedModuleReplay.InfoKind.FUNCTION
        || info.incomingW() != 3 || info.incomingR() != 0
        || info.savedW() != 0 || info.savedR() != 0) {
      throw new AssertionError("FMA worker geometry is not W3 -> W0: " + info);
    }
    return method;
  }

  private static byte[] emit(FinishedModuleReplay.FinishedMethod method) {
    int label = method.infos().get(0).index();
    ModuleCodeWriter.ModuleSpec spec = new ModuleCodeWriter.ModuleSpec(
        method.owner().replace('/', '.'), List.of(method), List.of(method.binding()),
        List.of(), List.of(), List.of(), label);
    return ModuleCodeWriter.buildCollection(spec);
  }

  private static Class<?> define(String binaryName, byte[] bytes) {
    class GeneratedLoader extends ClassLoader {
      GeneratedLoader() { super(NativeFmaExecutionCheck.class.getClassLoader()); }
      Class<?> define() { return defineClass(binaryName, bytes, 0, bytes.length); }
    }
    return new GeneratedLoader().define();
  }

  private static Object load(String binaryName, byte[] bytes,
      FinishedModuleReplay.FinishedMethod method) throws Exception {
    ClassModel model = ClassFile.of().parse(bytes);
    var verifier = ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(
        ClassHierarchyResolver.of(List.of(), Map.of(model.thisClass().asSymbol(),
            model.superclass().orElseThrow().asSymbol()))
            .orElse(ClassHierarchyResolver.defaultResolver())));
    var errors = verifier.verify(model);
    check("FMA finished class passes JVM class verification", errors.isEmpty());
    Class<?> generated = define(binaryName, bytes);
    Object instance = generated.getConstructor(Info[].class, Object[].class, Info[].class)
        .newInstance(new Info[0], new Object[0], new Info[0]);
    check("FMA finished class loads and constructs", instance != null);
    check("FMA Info keeps the source RETURN ABI label",
        ((Info) generated.getMethod("info", int.class).invoke(
            instance, method.infos().get(0).index())).kind == Abi.FUNCTION);
    return instance;
  }

  private static void runRows(String width,
      FinishedModuleReplay.FinishedMethod method, Map<Integer, Long> oracle,
      Inputs[] inputs, boolean float32) throws Exception {
    String binaryName = method.owner().replace('/', '.');
    byte[] bytes = emit(method);
    Object instance = load(binaryName, bytes, method);
    var run = instance.getClass().getMethod("run", int.class, Fiber.class);
    for (int i = 0; i < EDGE_ROWS.length; i++) {
      int row = EDGE_ROWS[i];
      Inputs input = inputs[i];
      Fiber fiber = new Fiber(1000L, 128, false);
      fiber.w[0] = float32 ? input.x() & 0xffff_ffffL : input.x();
      fiber.w[1] = float32 ? input.y() & 0xffff_ffffL : input.y();
      fiber.w[2] = float32 ? input.z() & 0xffff_ffffL : input.z();
      long originalY = fiber.w[1];
      long originalZ = fiber.w[2];
      int status = (int) run.invoke(instance, method.infos().get(0).index(), fiber);
      check(width + " row " + row + " returns ABI status 2", status == Abi.RETURN);
      check(width + " row " + row + " preserves input W1/W2", 
          fiber.w[1] == originalY && fiber.w[2] == originalZ);
      int bitsSelector = float32 ? row : 96 + row;
      int flagSelector = float32 ? 192 + row : 288 + row;
      boolean expectedNaN = oracle.get(flagSelector) == 1L;
      boolean actualNaN;
      long actualBits;
      if (float32) {
        int raw = (int) fiber.w[0];
        float value = Float.intBitsToFloat(raw);
        actualNaN = value != value;
        actualBits = Integer.toUnsignedLong(raw);
      } else {
        double value = Double.longBitsToDouble(fiber.w[0]);
        actualNaN = value != value;
        actualBits = fiber.w[0];
      }
      check(width + " row " + row + " follows native NaN classification",
          actualNaN == expectedNaN);
      if (!expectedNaN) {
        check(width + " row " + row + " preserves exact native result bits",
            actualBits == oracle.get(bitsSelector));
      }
    }
  }

  private static void fusedDiscriminator() {
    Inputs f = FLOAT_INPUTS[0];
    float fx = Float.intBitsToFloat((int) f.x());
    float fy = Float.intBitsToFloat((int) f.y());
    float fz = Float.intBitsToFloat((int) f.z());
    long floatUnfused = Integer.toUnsignedLong(Float.floatToRawIntBits((fx * fy) + fz));
    check("Float cancellation vector distinguishes fused from separately rounded math",
        floatUnfused == 0L);
    Inputs d = DOUBLE_INPUTS[0];
    double dx = Double.longBitsToDouble(d.x());
    double dy = Double.longBitsToDouble(d.y());
    double dz = Double.longBitsToDouble(d.z());
    check("Double cancellation vector distinguishes fused from separately rounded math",
        Double.doubleToRawLongBits((dx * dy) + dz) == 0L);
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 3) {
      throw new IllegalArgumentException(
          "usage: NativeFmaExecutionCheck FLOAT_FINISHED.json DOUBLE_FINISHED.json NATIVE_EXPECTED");
    }
    Map<Integer, Long> oracle = readOracle(Path.of(args[2]));
    FinishedModuleReplay.FinishedMethod floatMethod = readMethod(Path.of(args[0]),
        "6a1bcedda0bba6918743c636cc2ce7286bf4b7f1c19e18f6457d93e93d131831");
    FinishedModuleReplay.FinishedMethod doubleMethod = readMethod(Path.of(args[1]),
        "b8ee0b0a15a671f74812b43f84a849972f31b78ad4783992a076cbcb04dfb4e5");
    check("Float method owns its three FP operand conversions and Math.fma Float call",
        hasFmaCall(floatMethod, "(FFF)F"));
    check("Double method owns its three FP operand conversions and Math.fma Double call",
        hasFmaCall(doubleMethod, "(DDD)D"));
    fusedDiscriminator();
    runRows("Float", floatMethod, oracle, FLOAT_INPUTS, true);
    runRows("Double", doubleMethod, oracle, DOUBLE_INPUTS, false);
    System.out.println("NativeFmaExecutionCheck: " + checks + " checks passed");
  }

  private static boolean hasFmaCall(
      FinishedModuleReplay.FinishedMethod method, String descriptor) {
    return method.code().stream().anyMatch(op -> op instanceof FinishedModuleReplay.InvokeOp call
        && call.op().equals("invokestatic")
        && call.owner().equals("java.lang.Math") && call.name().equals("fma")
        && call.descriptor().equals(descriptor));
  }
}
