// SPDX-License-Identifier: Apache-2.0
package ghcjvm.plant;

import java.lang.classfile.ClassFile;
import java.lang.classfile.Label;
import java.lang.classfile.attribute.ConstantValueAttribute;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.AccessFlag;
import java.nio.file.Files;
import java.nio.file.Path;

/**
 * Control: major 50+ class with a branch and no StackMapTable.
 * If this method were ever invoked it would print {@code executed=1}.
 * The loader must refuse it first.
 *
 * Args: OUTFILE BINARY MEMBER
 */
public final class PlantNoStackMap {
  private PlantNoStackMap() {}

  public static byte[] bytes(String binary, String member) {
    ClassDesc thisClass = ClassDesc.of(binary);
    // ClassFile.of() before MethodTypeDesc.ofDescriptor: the latter
    // otherwise NPEs inside ConstantDescs.<clinit>.
    ClassFile cf = ClassFile.of(ClassFile.StackMapsOption.DROP_STACK_MAPS);
    return cf.build(
            thisClass,
            clb -> {
              clb.withFlags(AccessFlag.PUBLIC, AccessFlag.SUPER);
              clb.withField(
                  "SLOTS",
                  ClassDesc.ofDescriptor("I"),
                  fb -> {
                    fb.withFlags(AccessFlag.PUBLIC, AccessFlag.STATIC, AccessFlag.FINAL);
                    fb.with(ConstantValueAttribute.of(1));
                  });
              clb.withMethodBody(
                  member,
                  MethodTypeDesc.ofDescriptor("(Lghcjvm/runtime/Bank;)V"),
                  ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
                  cob -> {
                    Label skip = cob.newLabel();
                    cob.iconst_0();
                    cob.ifeq(skip);
                    cob.getstatic(ClassDesc.of("java.lang.System"), "out",
                        ClassDesc.of("java.io.PrintStream"));
                    cob.ldc("executed=1");
                    cob.invokevirtual(
                        ClassDesc.of("java.io.PrintStream"),
                        "println",
                        MethodTypeDesc.ofDescriptor("(Ljava/lang/String;)V"));
                    cob.labelBinding(skip);
                    cob.return_();
                  });
            });
  }

  public static void main(String[] args) throws Exception {
    Files.write(Path.of(args[0]), bytes(args[1], args[2]));
  }
}
