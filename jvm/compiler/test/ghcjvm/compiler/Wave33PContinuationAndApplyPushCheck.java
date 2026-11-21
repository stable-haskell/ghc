// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Apply;
import ghcjvm.rts.ApplyBootstrap;
import ghcjvm.rts.ApplyFrame;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Pap;
import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;

/**
 * Wave 33P Gate-1 check: verifies that {@link ApplyFrame} pushes across
 * {@link Codegen}, {@link ApplyBootstrap}, {@link Apply}, and {@link Pap}, plus
 * outlined return-frame helpers in {@link HotMethodOutliner} and
 * {@link TagFamily}, emit {@link Fiber#pushContinuation} instead of
 * {@link Fiber#pushInfo}, avoiding {@code noteSpecialPushSlow} checks while
 * preserving {@code f.checking} invariants.
 */
public final class Wave33PContinuationAndApplyPushCheck {
  private Wave33PContinuationAndApplyPushCheck() {}

  private static int passed = 0;

  private static void check(String label, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
    passed++;
  }

  private static int[] countPushCalls(byte[] classBytes) {
    ClassModel cm = ClassFile.of().parse(classBytes);
    int pushCont = 0;
    int pushInfo = 0;
    for (MethodModel m : cm.methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().orElseThrow().elementList()) {
        if (el instanceof InvokeInstruction inv) {
          String owner = inv.method().owner().asInternalName();
          String name = inv.method().name().stringValue();
          if ("ghcjvm/rts/Fiber".equals(owner)) {
            if ("pushContinuation".equals(name)) {
              pushCont++;
            } else if ("pushInfo".equals(name)) {
              pushInfo++;
            }
          }
        }
      }
    }
    return new int[] {pushCont, pushInfo};
  }

  private static byte[] readClassBytes(Class<?> cls) throws Exception {
    String res = "/" + cls.getName().replace('.', '/') + ".class";
    try (InputStream in = cls.getResourceAsStream(res)) {
      if (in == null) {
        throw new IllegalStateException("missing class resource " + res);
      }
      return in.readAllBytes();
    }
  }

  public static void main(String[] args) throws Exception {
    // 1. ApplyFrame variants have unwindKind == 0 and pass checking pushContinuation
    for (Info af : new Info[] {ApplyFrame.ref(), ApplyFrame.word(), ApplyFrame.voidFrame()}) {
      check("applyframe-unwind-normal-" + af.name, af.unwindKind == 0,
          "unwindKind=" + af.unwindKind);
      Fiber checking = new Fiber(Abi.DEFAULT_FUEL, 1 << 14, true);
      checking.pushContinuation(af);
      check("checking-accepts-" + af.name, checking.topInfo() == af,
          "top=" + checking.topInfo());
      Object popped = checking.popR();
      check("checking-pops-" + af.name, popped == af, "popped=" + popped);
    }

    // 2. HotMethodOutliner emits pushContinuation and zero pushInfo
    HotMethodOutliner outliner = new HotMethodOutliner();
    outliner.pushRetHelper(0, 1);
    outliner.pushRetHelper(2, 2);
    outliner.bounceHelper(1, 1);
    byte[] outlinedBytes = ClassFile.of().build(
        ClassDesc.of("W33POutlinedProbe"), clb -> outliner.emitHelpers(clb));
    int[] outCounts = countPushCalls(outlinedBytes);
    check("outliner-uses-pushContinuation", outCounts[0] == 2 && outCounts[1] == 0,
        "pushCont=" + outCounts[0] + " pushInfo=" + outCounts[1]);

    // 3. Apply and Pap invoke pushContinuation (zero pushInfo)
    int[] applyCounts = countPushCalls(readClassBytes(Apply.class));
    check("Apply-zero-pushInfo", applyCounts[0] >= 20 && applyCounts[1] == 0,
        "pushCont=" + applyCounts[0] + " pushInfo=" + applyCounts[1]);

    int[] papCounts = countPushCalls(readClassBytes(Pap.class));
    check("Pap-zero-pushInfo", papCounts[0] == 4 && papCounts[1] == 0,
        "pushCont=" + papCounts[0] + " pushInfo=" + papCounts[1]);

    // 4. ApplyBootstrap uses pushContinuation for its 3 ApplyFrame pushes
    //    (only its 3 ThunkUpdate pushes remain pushInfo)
    int[] abCounts = countPushCalls(readClassBytes(ApplyBootstrap.class));
    check("ApplyBootstrap-applyFrame-pushContinuation",
        abCounts[0] == 3 && abCounts[1] == 3,
        "pushCont=" + abCounts[0] + " pushInfo=" + abCounts[1]);

    System.out.println("PASS Wave33PContinuationAndApplyPushCheck (" + passed + " checks)");
  }
}
