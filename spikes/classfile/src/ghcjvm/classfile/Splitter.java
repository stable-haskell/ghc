// SPDX-License-Identifier: Apache-2.0
package ghcjvm.classfile;

import java.util.ArrayList;
import java.util.List;

/**
 * STRUCTURAL ARGUMENT (JVM-005 / FREEZE-CRITERIA E7):
 *
 * This class, {@link Emitter}, {@link Generator}, and {@link Ir} iterate only
 * {@link ArrayList}s by increasing index. They do not iterate HashMap/HashSet,
 * do not call identityHashCode, do not read the clock, and do not put an
 * absolute path, URI, or user.dir into any class name or (in the correct
 * configuration) any classfile attribute. Method and field names are the
 * prefix {@code b}/{@code s}/{@code n} plus a decimal index. Block order is
 * the IR order. That is why two destinations cannot change the bytes: the
 * destination is not an input to emission unless the R7 {@code embedPath}
 * defect is set.
 *
 * If that argument could not be made, N=30 matching hashes would not be a
 * PASS (FREEZE-CRITERIA E7).
 */
public final class Splitter {
  public static final class MethodPlan {
    public final String name;
    public final String desc;
    public final Kind kind;
    public final int straightPairs;
    public final int switchLow;
    public final int switchCount;
    public final int nestTarget; // >=0: call n{target}()I
    public final boolean nestLeaf;
    public final boolean badStack;

    public enum Kind {
      STRAIGHT,
      SWITCH,
      TRAMPOLINE,
      NEST
    }

    MethodPlan(
        String name,
        String desc,
        Kind kind,
        int straightPairs,
        int switchLow,
        int switchCount,
        int nestTarget,
        boolean nestLeaf,
        boolean badStack) {
      this.name = name;
      this.desc = desc;
      this.kind = kind;
      this.straightPairs = straightPairs;
      this.switchLow = switchLow;
      this.switchCount = switchCount;
      this.nestTarget = nestTarget;
      this.nestLeaf = nestLeaf;
      this.badStack = badStack;
    }
  }

  public static final class ClassPlan {
    public final String binaryName;
    public final List<MethodPlan> methods;
    public final List<String> fieldNames;
    public final String sourceFile;

    ClassPlan(String binaryName, List<MethodPlan> methods, List<String> fieldNames, String sourceFile) {
      this.binaryName = binaryName;
      this.methods = methods;
      this.fieldNames = fieldNames;
      this.sourceFile = sourceFile;
    }
  }

  public static final class Result {
    public final List<ClassPlan> classes;
    public final boolean rejected;
    public final String reason;
    public final byte[] invalidBytes;

    Result(List<ClassPlan> classes, boolean rejected, String reason, byte[] invalidBytes) {
      this.classes = classes;
      this.rejected = rejected;
      this.reason = reason;
      this.invalidBytes = invalidBytes;
    }

    public static Result ok(List<ClassPlan> classes) {
      return new Result(classes, false, null, null);
    }

    public static Result reject(String reason) {
      return new Result(List.of(), true, reason, null);
    }

    public static Result invalidEmission(byte[] bytes) {
      return new Result(List.of(), false, "emitted-invalid", bytes);
    }
  }

  private Splitter() {}

  /** tableswitch at pc 1 after iload_0: 1 + pad2 + 12 + 4*n, plus 2-byte body. */
  public static int tableswitchBytes(int n) {
    return 16 + 4 * n + 2;
  }

  public static int maxSwitchCasesPerBlock() {
    int n = 0;
    while (tableswitchBytes(n + 1) <= Limits.SPLIT_BLOCK_MAX) {
      n++;
    }
    return n;
  }

  /**
   * Conservative field-per-class cap so utf8+NameAndType+Fieldref stay under
   * {@link Limits#POOL_MAX}. Four entries/field plus 64 overhead.
   */
  public static int maxFieldsPerClass() {
    return (Limits.POOL_MAX - 64) / 4;
  }

  public static Result plan(Ir ir, Options opt) {
    if (ir.shape() == Ir.Shape.MALFORMED) {
      if (opt.skipReject) {
        return Result.invalidEmission(
            new byte[] {
              (byte) 0xca, (byte) 0xfe, (byte) 0xba, (byte) 0xbe, 0x00, 0x00, 0x00, 0x45, 0x01, 0x02
            });
      }
      return Result.reject("malformed: " + ir.malformation());
    }
    String src = "ir";
    if (opt.embedPath && opt.destAbsolute != null) {
      src = opt.destAbsolute;
    }
    return switch (ir.shape()) {
      case STRAIGHT -> Result.ok(List.of(planStraight(ir, opt, src)));
      case SWITCH -> Result.ok(List.of(planSwitch(ir, opt, src)));
      case POOL -> Result.ok(planPool(ir, opt, src));
      case NEST -> Result.ok(List.of(planNest(ir, opt, src)));
      case MALFORMED -> Result.reject("malformed");
    };
  }

  private static ClassPlan planStraight(Ir ir, Options opt, String src) {
    List<MethodPlan> methods = new ArrayList<>();
    int pairs = ir.straightPairs();
    int maxPairs = (Limits.SPLIT_BLOCK_MAX - 1) / 2;
    if (opt.noSplit) {
      methods.add(
          new MethodPlan("run", "()V", MethodPlan.Kind.STRAIGHT, pairs, 0, 0, -1, false, false));
    } else {
      int remaining = pairs;
      int b = 0;
      List<String> blockNames = new ArrayList<>();
      while (remaining > 0) {
        int take = remaining > maxPairs ? maxPairs : remaining;
        String name = "b" + b;
        blockNames.add(name);
        methods.add(
            new MethodPlan(name, "()V", MethodPlan.Kind.STRAIGHT, take, 0, 0, -1, false, false));
        remaining -= take;
        b++;
      }
      methods.add(
          0,
          new MethodPlan(
              "run", "()V", MethodPlan.Kind.TRAMPOLINE, blockNames.size(), 0, 0, -1, false, false));
    }
    return new ClassPlan(ir.binaryName(), methods, List.of(), src);
  }

  private static ClassPlan planSwitch(Ir ir, Options opt, String src) {
    List<MethodPlan> methods = new ArrayList<>();
    int cases = ir.switchCases();
    int cap = maxSwitchCasesPerBlock();
    if (cap < 1) {
      throw new IllegalStateException("SPLIT_BLOCK_MAX cannot hold a tableswitch");
    }
    if (opt.noSplit || cases <= cap) {
      methods.add(
          new MethodPlan("run", "(I)I", MethodPlan.Kind.SWITCH, 0, 0, cases, -1, false, false));
    } else {
      int low = 0;
      int shard = 0;
      List<int[]> ranges = new ArrayList<>();
      while (low < cases) {
        int take = cases - low > cap ? cap : cases - low;
        String name = "s" + shard;
        methods.add(
            new MethodPlan(name, "(I)I", MethodPlan.Kind.SWITCH, 0, low, take, -1, false, false));
        ranges.add(new int[] {low, take, shard});
        low += take;
        shard++;
      }
      methods.add(
          0,
          new MethodPlan(
              "run",
              "(I)I",
              MethodPlan.Kind.TRAMPOLINE,
              ranges.size(),
              0,
              cases,
              -1,
              false,
              false));
    }
    return new ClassPlan(ir.binaryName(), methods, List.of(), src);
  }

  private static List<ClassPlan> planPool(Ir ir, Options opt, String src) {
    List<String> symbols = ir.symbols();
    int cap = maxFieldsPerClass();
    List<ClassPlan> out = new ArrayList<>();
    if (opt.noShard) {
      out.add(new ClassPlan(ir.binaryName(), List.of(mainVoid()), symbols, src));
      return out;
    }
    int shard = 0;
    int i = 0;
    while (i < symbols.size()) {
      int take = symbols.size() - i > cap ? cap : symbols.size() - i;
      List<String> slice = new ArrayList<>();
      for (int k = 0; k < take; k++) {
        slice.add(symbols.get(i + k));
      }
      String name = shard == 0 ? ir.binaryName() : ir.binaryName() + "S" + shard;
      out.add(new ClassPlan(name, List.of(mainVoid()), slice, src));
      i += take;
      shard++;
    }
    return out;
  }

  private static ClassPlan planNest(Ir ir, Options opt, String src) {
    List<MethodPlan> methods = new ArrayList<>();
    int depth = ir.nestDepth();
    for (int i = 0; i < depth; i++) {
      boolean leaf = i == depth - 1;
      methods.add(
          new MethodPlan(
              "n" + i,
              "()I",
              MethodPlan.Kind.NEST,
              0,
              0,
              0,
              leaf ? -1 : i + 1,
              leaf,
              opt.badStack && leaf));
    }
    methods.add(
        0, new MethodPlan("run", "()V", MethodPlan.Kind.TRAMPOLINE, depth, 0, 0, 0, false, false));
    return new ClassPlan(ir.binaryName(), methods, List.of(), src);
  }

  private static MethodPlan mainVoid() {
    return new MethodPlan("run", "()V", MethodPlan.Kind.STRAIGHT, 0, 0, 0, -1, false, false);
  }
}
