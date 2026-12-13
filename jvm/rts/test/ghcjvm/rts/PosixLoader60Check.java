// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;

public final class PosixLoader60Check {
  private PosixLoader60Check() {}

  private static final String MODULE = "hs/test/Posix";
  private static final ClassDesc CODE = ClassDesc.of("ghcjvm.rts.Code");

  // Even unused references must be confined by the constant-pool scan.
  private static void check(String owner, String name, String desc, String refusal)
      throws Loader.Rejected {
    ClassDesc target = ClassDesc.of("ghcjvm.rts." + owner);
    byte[] bytes = ClassFile.of().build(ClassDesc.of("hs.test.Posix"), cb -> {
      cb.withSuperclass(CODE);
      var cp = cb.constantPool();
      if (desc.equals("I")) {
        cp.fieldRefEntry(target, name, ClassDesc.ofDescriptor(desc));
      } else if (name.equals("interfaceRef")) {
        cp.interfaceMethodRefEntry(target, "chdir", MethodTypeDesc.ofDescriptor(desc));
      } else {
        cp.methodRefEntry(target, name, MethodTypeDesc.ofDescriptor(desc));
      }
    });
    try {
      Loader.check(MODULE, MODULE, bytes);
      if (refusal != null) throw new AssertionError("accepted " + owner + "." + name + desc);
    } catch (Loader.Rejected error) {
      if (refusal == null || !error.getMessage().contains(refusal)) throw error;
    }
  }

  public static void main(String[] args) throws Loader.Rejected {
    String addr = "Lghcjvm/rts/Addr;";
    String chdir = "(" + addr + ")I";
    check("PosixCwdOps", "chdir", chdir, null);
    check("PosixDirOps", "readdir", "(" + addr + addr + ")I", null);
    check("ProcessWaitOps", "waitForProcess", "(Lghcjvm/rts/Fiber;J" + addr + ")I", null);
    check("PosixSignalOps", "readNoCldstop", "()J", null);
    check("PosixCwdOps", "chdir", "(J)I", "denied runtime method");
    check("ProcessWaitOps", "close", "()V", "denied runtime method");
    check("PosixSignalOps", "raiseMasked", "(I)I", "denied runtime method");
    check("PosixCwdOps", "secret", "I", "permits only method references");
    check("PosixCwdOps", "interfaceRef", chdir, "permits only method references");
    check("PosixUnreviewedOps", "chdir", chdir, "outside its module");
    System.out.println("PosixLoader60Check: 10 passed");
  }
}
