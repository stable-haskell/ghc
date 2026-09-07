// SPDX-License-Identifier: Apache-2.0
package ghcjvm.plant;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.ConstantInstruction;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Optional;

/**
 * Probe: does the method code contain ldc of CONSTANT_Integer WANT?
 * That is Emit.loadInt's ldc arm. Does not change Emit.
 *
 * Args: CLASSFILE WANT
 */
public final class PlantHasLdc {
  private PlantHasLdc() {}

  public static void main(String[] args) throws Exception {
    byte[] bytes = Files.readAllBytes(Path.of(args[0]));
    int want = Integer.parseInt(args[1]);
    ClassModel cm = ClassFile.of().parse(bytes);
    boolean hit = false;
    for (MethodModel meth : cm.methods()) {
      Optional<CodeAttribute> code = meth.findAttribute(java.lang.classfile.Attributes.code());
      if (code.isEmpty()) {
        continue;
      }
      for (var el : code.get()) {
        if (el instanceof ConstantInstruction ci) {
          String op = ci.opcode().name();
          if (!op.startsWith("LDC")) {
            continue;
          }
          Object v = ci.constantValue();
          if (v instanceof Integer i && i == want) {
            hit = true;
          }
        }
      }
    }
    System.out.println("ldc-int=" + hit);
  }
}
