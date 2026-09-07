// SPDX-License-Identifier: Apache-2.0
package ghcjvm.plant;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.AccessFlag;
import java.nio.file.Files;
import java.nio.file.Path;

/**
 * Control: a well-formed but non-empty {@code <clinit>}. Loader.check
 * must report {@code refused=clinit}, not {@code verify-error}. The
 * verify-error arm is PlantBadStack (underflow in an ordinary method).
 */
public final class PlantBadVerify {
  private PlantBadVerify() {}

  public static byte[] bytes() {
    return ClassFile.of()
        .build(
            ClassDesc.of("ghcjvm.plant.BadVerify"),
            clb -> {
              clb.withFlags(AccessFlag.PUBLIC, AccessFlag.SUPER);
              // Non-empty and verifiable: iconst_0/pop is "code", not
              // absent/empty. The clinit gate must be the one that fires.
              clb.withMethodBody(
                  "<clinit>",
                  MethodTypeDesc.ofDescriptor("()V"),
                  ClassFile.ACC_STATIC,
                  cob -> {
                    cob.iconst_0();
                    cob.pop();
                    cob.return_();
                  });
            });
  }

  public static void main(String[] args) throws Exception {
    Files.write(Path.of(args[0]), bytes());
  }
}
