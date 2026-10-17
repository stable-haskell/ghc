// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import ghcjvm.compiler.Primops;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;

/** Exercise the seven registered emitters sharing Addr.readInt8Off, not a model. */
public final class StaticRead8EmitRun {
  private StaticRead8EmitRun() {}

  private static int checks;
  private static final String[] OPS = {
      "readInt8OffAddr#", "readWord8OffAddr#", "readCharOffAddr#",
      "readWord8OffAddrAsChar#", "indexInt8OffAddr#", "indexWord8OffAddr#",
      "indexWord8OffAddrAsChar#"
  };

  private static MethodHandle reader(String name) throws ReflectiveOperationException {
    Primops.Spec spec = Primops.spec(name);
    ClassDesc owner = ClassDesc.of("ghcjvm.rts.StaticRead8EmitterStub");
    MethodTypeDesc type = MethodTypeDesc.of(ClassDesc.ofDescriptor("J"),
        ClassDesc.of("java.lang.Object"), ClassDesc.ofDescriptor("J"));
    byte[] bytes = ClassFile.of().build(owner, builder ->
        builder.withMethodBody("read", type, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> {
          // State tokens are zero-width. Deliberately relocate the result slot.
          spec.emitter().emit(code, new int[] {0, 1}, new int[] {7});
          code.lload(7);
          code.lreturn();
        }));
    MethodHandles.Lookup lookup = MethodHandles.lookup()
        .defineHiddenClass(bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    return lookup.findStatic(lookup.lookupClass(), "read",
        MethodType.methodType(long.class, Object.class, long.class));
  }

  private static void value(String name, MethodHandle reader, Addr base, long offset, long expected)
      throws Throwable {
    long actual = (long) reader.invokeExact((Object) base, offset);
    if (actual != expected) {
      throw new AssertionError(name + ": " + actual + " != " + expected);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static void bounds(String name, MethodHandle reader, Addr base, long offset)
      throws Throwable {
    try {
      long ignored = (long) reader.invokeExact((Object) base, offset);
      throw new AssertionError(name + ": unexpectedly returned " + ignored);
    } catch (IndexOutOfBoundsException expected) {
      checks++;
      System.out.println("ok " + name);
    }
  }

  public static void main(String[] args) throws Throwable {
    Addr base = Addr.staticBytes(new byte[] {0, 0x7f, (byte) 0x80, (byte) 0xff});
    for (String name : OPS) {
      MethodHandle reader = reader(name);
      boolean signed = name.equals("readInt8OffAddr#") || name.equals("indexInt8OffAddr#");
      long[] expected = signed ? new long[] {0, 127, -128, -1, 0}
          : new long[] {0, 127, 128, 255, 0};
      for (int i = 0; i < expected.length; i++) {
        value(name + "-offset" + i, reader, base, i, expected[i]);
      }
      value(name + "-base1-offset1", reader, base.plus(1), 1, signed ? -128 : 128);
      value(name + "-base2-offset-negative1", reader, base.plus(2), -1, 127);
      value(name + "-base3-terminator", reader, base.plus(3), 1, 0);
      bounds(name + "-negative", reader, base, -1);
      bounds(name + "-past-terminator", reader, base, 5);
    }
    System.out.println("static-read8-emitter-checks " + checks);
  }
}
