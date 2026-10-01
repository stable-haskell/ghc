// SPDX-License-Identifier: Apache-2.0
import ghcjvm.compiler.Primops;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.nio.file.Files;
import java.nio.file.Path;

/**
 * TOUCH-TT-2b (TT1-2/TT2-1): run the {@code touch#} emitter directly with
 * non-identity slot arrays (first argument slot 7, never 0) and write the
 * resulting class to {@code args[0]}. The keepalive test disassembles it
 * and requires the fence call to load slot 7 -- the emitter's OWN argument
 * slot -- so a hardcoded-slot mutant ({@code cb.aload(0)}) diverges.
 * Uses only the public {@link Primops} API plus the JDK ClassFile API.
 */
public class TouchSlotProbe {
  public static void main(String[] args) throws Exception {
    Primops.Spec s = Primops.spec("touch#");
    int[] a = new int[s.argSlots()];
    for (int i = 0; i < a.length; i++) {
      a[i] = 7 + i;
    }
    int[] r = new int[s.resultSlots()];
    for (int i = 0; i < r.length; i++) {
      r[i] = 11 + i;
    }
    System.out.println("ARGSLOTS:" + s.argSlots() + " RESULT-SLOTS:" + s.resultSlots());
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("TouchSlot"),
        cb -> cb.withMethod("run",
            MethodTypeDesc.of(ConstantDescs.CD_void),
            9,
            mb -> mb.withCode(mcb -> {
              s.emitter().emit(mcb, a, r);
              mcb.return_();
            })));
    Files.write(Path.of(args[0]), bytes);
    System.out.println("SLOT-PROBE-WROTE:" + args[0]);
  }
}
