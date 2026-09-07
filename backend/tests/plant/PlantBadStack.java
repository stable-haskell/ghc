// SPDX-License-Identifier: Apache-2.0
package ghcjvm.plant;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.AccessFlag;
import java.nio.file.Files;
import java.nio.file.Path;

/**
 * Control: stack underflow in an ordinary static method, not
 * {@code <clinit>}. Loader.check must report {@code refused=verify-error}.
 * PlantBadVerify's underflow used to live in {@code <clinit>}, so
 * removing {@code cf.verify} still refused {@code clinit}.
 */
public final class PlantBadStack {
  private PlantBadStack() {}

  public static byte[] bytes() {
    // DROP_STACK_MAPS: the builder would otherwise refuse this at
    // generate-time. The control is Loader.check's verifier.
    return ClassFile.of(ClassFile.StackMapsOption.DROP_STACK_MAPS)
        .build(
            ClassDesc.of("ghcjvm.plant.BadStack"),
            clb -> {
              clb.withFlags(AccessFlag.PUBLIC, AccessFlag.SUPER);
              clb.withMethodBody(
                  "run$s0",
                  MethodTypeDesc.ofDescriptor("()V"),
                  ClassFile.ACC_STATIC,
                  cob -> cob.ireturn());
            });
  }

  public static void main(String[] args) throws Exception {
    Files.write(Path.of(args[0]), bytes());
  }
}
