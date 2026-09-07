// SPDX-License-Identifier: Apache-2.0
package ghcjvm.plant;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.AccessFlag;
import java.nio.file.Files;
import java.nio.file.Path;

/** Control: a class the verifier must refuse (ireturn with an empty stack). */
public final class PlantBadVerify {
  private PlantBadVerify() {}

  public static byte[] bytes() {
    // DROP_STACK_MAPS: the builder would otherwise refuse this at
    // generate-time. The control is the JVM verifier, not the library.
    return ClassFile.of(ClassFile.StackMapsOption.DROP_STACK_MAPS)
        .build(
            ClassDesc.of("ghcjvm.plant.BadVerify"),
            clb -> {
              clb.withFlags(AccessFlag.PUBLIC, AccessFlag.SUPER);
              // Verified on class initialization, which --load-only now forces.
              clb.withMethodBody(
                  "<clinit>",
                  MethodTypeDesc.ofDescriptor("()V"),
                  ClassFile.ACC_STATIC,
                  cob -> cob.ireturn());
            });
  }

  public static void main(String[] args) throws Exception {
    Files.write(Path.of(args[0]), bytes());
  }
}
