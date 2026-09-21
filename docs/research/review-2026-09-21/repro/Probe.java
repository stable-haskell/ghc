// SPDX-License-Identifier: Apache-2.0
// Read-only probes of JDK 25 Class-File API behaviour used by ghcjvm.compiler.Codegen.
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.constant.ConstantDescs;

public class Probe {
  public static void main(String[] a) {
    probeUninitLocal();
    probeDottedInternalName();
    probeHugeMethod();
    probeHugeConstantPool();
  }

  // 1. aload of a local that was never stored (Codegen localFunValues self-reference).
  static void probeUninitLocal() {
    ClassDesc cd = ClassDesc.of("P1");
    try {
      byte[] bs = ClassFile.of().build(cd, clb -> {
        clb.withMethodBody("m", MethodTypeDesc.of(ConstantDescs.CD_Object), ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> {
              cb.aload(3);   // local 3 never stored
              cb.areturn();
            });
      });
      System.out.println("1 uninit-local: BUILT " + bs.length + " bytes");
      try {
        java.lang.invoke.MethodHandles.lookup().defineClass(bs).getMethod("m").invoke(null);
        System.out.println("1 uninit-local: LOADED AND RAN");
      } catch (Throwable t) {
        System.out.println("1 uninit-local: load/run -> " + t.getClass().getName() + ": " + t.getMessage());
      }
    } catch (Throwable t) {
      System.out.println("1 uninit-local: build -> " + t.getClass().getName() + ": " + t.getMessage());
    }
  }

  // 2. A unit id containing '.' in classNameOf.
  static void probeDottedInternalName() {
    try {
      ClassDesc cd = ClassDesc.ofInternalName("hs/base-4.20.0.0/Data/Map");
      System.out.println("2 dotted-unit: accepted " + cd.descriptorString());
    } catch (Throwable t) {
      System.out.println("2 dotted-unit: " + t.getClass().getName() + ": " + t.getMessage());
    }
  }

  // 3. A method body over 64 KiB.
  static void probeHugeMethod() {
    ClassDesc cd = ClassDesc.of("P3");
    try {
      byte[] bs = ClassFile.of().build(cd, clb ->
          clb.withMethodBody("m", MethodTypeDesc.of(ConstantDescs.CD_void), ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
              cb -> {
                for (int i = 0; i < 40000; i++) {
                  cb.ldc(i);       // ~3 bytes each
                  cb.pop();
                }
                cb.return_();
              }));
      System.out.println("3 huge-method: BUILT " + bs.length + " bytes (no refusal!)");
    } catch (Throwable t) {
      System.out.println("3 huge-method: " + t.getClass().getName() + ": " + t.getMessage());
    }
  }

  // 4. More than 65535 constant-pool entries.
  static void probeHugeConstantPool() {
    ClassDesc cd = ClassDesc.of("P4");
    try {
      byte[] bs = ClassFile.of().build(cd, clb -> {
        for (int j = 0; j < 40; j++) {
          final int base = j * 2000;
          clb.withMethodBody("m" + j, MethodTypeDesc.of(ConstantDescs.CD_void), ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
              cb -> {
                for (int i = 0; i < 2000; i++) {
                  cb.ldc("s" + (base + i));
                  cb.pop();
                }
                cb.return_();
              });
        }
      });
      System.out.println("4 huge-cp: BUILT " + bs.length + " bytes (no refusal!)");
    } catch (Throwable t) {
      System.out.println("4 huge-cp: " + t.getClass().getName() + ": " + t.getMessage());
    }
  }
}
