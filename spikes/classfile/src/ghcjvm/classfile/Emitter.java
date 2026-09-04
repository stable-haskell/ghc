// SPDX-License-Identifier: Apache-2.0
package ghcjvm.classfile;

import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.classfile.attribute.SourceFileAttribute;
import java.lang.classfile.instruction.SwitchCase;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.AccessFlag;
import java.util.ArrayList;
import java.util.List;
import java.util.Optional;

/**
 * JDK 25 Class-File API emitter. Walks {@link Splitter.ClassPlan} by index.
 * Does not consult the filesystem path except the R7 SourceFile defect.
 */
public final class Emitter {
  public static final class Emitted {
    public final String binaryName;
    public final byte[] bytes;

    Emitted(String binaryName, byte[] bytes) {
      this.binaryName = binaryName;
      this.bytes = bytes;
    }
  }

  private Emitter() {}

  public static List<Emitted> emit(Splitter.Result plan) {
    if (plan.rejected) {
      return List.of();
    }
    if (plan.invalidBytes != null) {
      List<Emitted> one = new ArrayList<>();
      one.add(new Emitted("ghcjvm.split.Invalid", plan.invalidBytes));
      return one;
    }
    List<Emitted> out = new ArrayList<>();
    for (int c = 0; c < plan.classes.size(); c++) {
      out.add(emitClass(plan.classes.get(c)));
    }
    return out;
  }

  private static Emitted emitClass(Splitter.ClassPlan cp) {
    ClassDesc thisClass = ClassDesc.of(cp.binaryName);
    ClassFile cf = ClassFile.of();
    byte[] bytes =
        cf.build(
            thisClass,
            clb -> {
              clb.withFlags(AccessFlag.PUBLIC, AccessFlag.SUPER);
              clb.with(SourceFileAttribute.of(cp.sourceFile));
              for (int f = 0; f < cp.fieldNames.size(); f++) {
                String fn = cp.fieldNames.get(f);
                clb.withField(fn, ClassDesc.ofDescriptor("I"), fb -> fb.withFlags(AccessFlag.PUBLIC, AccessFlag.STATIC));
              }
              for (int m = 0; m < cp.methods.size(); m++) {
                Splitter.MethodPlan mp = cp.methods.get(m);
                MethodTypeDesc mtd = MethodTypeDesc.ofDescriptor(mp.desc);
                clb.withMethodBody(
                    mp.name,
                    mtd,
                    ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
                    cob -> emitBody(cob, thisClass, cp, mp));
              }
            });
    return new Emitted(cp.binaryName, bytes);
  }

  private static void emitBody(
      CodeBuilder cob, ClassDesc thisClass, Splitter.ClassPlan cp, Splitter.MethodPlan mp) {
    switch (mp.kind) {
      case STRAIGHT -> {
        for (int i = 0; i < mp.straightPairs; i++) {
          cob.iconst_0();
          cob.pop();
        }
        cob.return_();
      }
      case SWITCH -> emitSwitch(cob, mp);
      case TRAMPOLINE -> emitTrampoline(cob, thisClass, cp, mp);
      case NEST -> {
        if (mp.badStack) {
          cob.ireturn();
          return;
        }
        if (mp.nestLeaf) {
          cob.iconst_0();
          cob.ireturn();
        } else {
          cob.invokestatic(thisClass, "n" + mp.nestTarget, MethodTypeDesc.ofDescriptor("()I"));
          cob.ireturn();
        }
      }
    }
  }

  private static void emitTrampoline(
      CodeBuilder cob, ClassDesc thisClass, Splitter.ClassPlan cp, Splitter.MethodPlan mp) {
    if ("()V".equals(mp.desc) && mp.switchCount == 0 && mp.nestTarget < 0) {
      int blocks = mp.straightPairs;
      for (int i = 0; i < blocks; i++) {
        cob.invokestatic(thisClass, "b" + i, MethodTypeDesc.ofDescriptor("()V"));
      }
      cob.return_();
      return;
    }
    if ("()V".equals(mp.desc) && mp.nestTarget >= 0) {
      cob.invokestatic(thisClass, "n0", MethodTypeDesc.ofDescriptor("()I"));
      cob.pop();
      cob.return_();
      return;
    }
    // switch dispatcher: if (x < hi) return sK(x);
    cob.iload(0);
    cob.istore(1);
    int cap = Splitter.maxSwitchCasesPerBlock();
    int low = 0;
    int shard = 0;
    int total = mp.switchCount;
    while (low < total) {
      int take = total - low > cap ? cap : total - low;
      int hi = low + take;
      Label skip = cob.newLabel();
      cob.iload(1);
      cob.ldc(hi);
      cob.if_icmpge(skip);
      cob.iload(1);
      cob.invokestatic(thisClass, "s" + shard, MethodTypeDesc.ofDescriptor("(I)I"));
      cob.ireturn();
      cob.labelBinding(skip);
      low = hi;
      shard++;
    }
    cob.iconst_0();
    cob.ireturn();
  }

  private static void emitSwitch(CodeBuilder cob, Splitter.MethodPlan mp) {
    cob.iload(0);
    Label def = cob.newLabel();
    Label body = cob.newLabel();
    List<SwitchCase> cases = new ArrayList<>();
    int low = mp.switchLow;
    int n = mp.switchCount;
    for (int i = 0; i < n; i++) {
      cases.add(SwitchCase.of(low + i, body));
    }
    int high = low + n - 1;
    cob.tableswitch(low, high, def, cases);
    cob.labelBinding(def);
    cob.iconst_0();
    cob.ireturn();
    cob.labelBinding(body);
    cob.iconst_0();
    cob.ireturn();
  }
}
