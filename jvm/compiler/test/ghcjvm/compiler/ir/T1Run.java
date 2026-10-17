// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.ir;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;

/**
 * Shared-integration composer (test-only): producer T1 bytes through
 * the consumer to execution.
 *
 * <p>Usage: {@code T1Run T1-TEXT LONG-INPUT}: parses the T1 transport
 * text, builds the worker, emits the API-writer method, invokes it
 * with the input long, and prints the result long. Every failure is a
 * refusal or a usage error, never a guessed value. This is the
 * byte-level composition of the Haskell producer side and the Java
 * consumer side over the frozen T1 grammar; it exercises no
 * production admission path (the validated reference route stays the
 * production path for the first incremental worker).
 */
public final class T1Run {
  private T1Run() {}

  public static void main(String[] args) throws Throwable {
    if (args.length != 2) {
      System.err.println("usage: T1Run T1-TEXT LONG-INPUT");
      System.exit(2);
    }
    IrV0.IrFunc func;
    try {
      func = IrTransport.parse(args[0]);
    } catch (IrV0.Refused r) {
      System.err.println("T1Run refused transport: " + r.getMessage());
      System.exit(1);
      return;
    }
    long input;
    try {
      input = Long.parseLong(args[1]);
    } catch (NumberFormatException e) {
      System.err.println("T1Run bad long input: " + args[1]);
      System.exit(2);
      return;
    }
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.ir.T1RunStub");
    byte[] bytes;
    try {
      bytes = IrBodyEmitter.emitClass(func, cd, "op");
    } catch (IrV0.Refused r) {
      System.err.println("T1Run refused emission: " + r.getMessage());
      System.exit(1);
      return;
    }
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      System.err.println("T1Run emitted class failed verification");
      System.exit(1);
    }
    MethodHandles.Lookup lookup =
        MethodHandles.lookup().defineHiddenClass(bytes, true);
    MethodHandle op = lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long.class, long.class));
    long got = (long) op.invokeExact(input);
    System.out.println(got);
  }
}
