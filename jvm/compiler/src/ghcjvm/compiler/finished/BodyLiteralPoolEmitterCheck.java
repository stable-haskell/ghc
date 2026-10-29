// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_void;

import ghcjvm.rts.Addr;
import java.lang.classfile.ClassBuilder;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Constructor;
import java.lang.reflect.Method;
import java.util.List;

/** Focused emitted-class check for exact body-literal pool bytes and refusal bounds. */
public final class BodyLiteralPoolEmitterCheck {
  private static final String HOLDER_NAME =
      "ghcjvm.compiler.finished.generated.BodyLiteralPoolProbe";
  private static final ClassDesc CD_HOLDER = ClassDesc.of(HOLDER_NAME);
  private static final ClassDesc CD_OBJECT = ClassDesc.of("java.lang.Object");
  private static final ClassDesc CD_OBJECT_ARR = CD_OBJECT.arrayType();

  private BodyLiteralPoolEmitterCheck() {}

  public static void main(String[] args) throws ReflectiveOperationException {
    List<BodyLiteralContext> literals = List.of(
        literal(0, "00ff7f"), literal(1, ""));
    byte[] bytes = ClassFile.of().build(CD_HOLDER, BodyLiteralPoolEmitterCheck::build);
    Class<?> generated = new Loader().define(HOLDER_NAME, bytes);
    Constructor<?> constructor = generated.getConstructor();
    Object holder = constructor.newInstance();
    Method get = generated.getMethod("get", int.class);
    Object first = get.invoke(holder, 0);
    Object second = get.invoke(holder, 1);
    check(first instanceof Addr, "pool element is an Addr");
    check(second instanceof Addr, "empty payload is an Addr");
    check(java.util.Arrays.equals(((Addr) first).staticPayload(), new byte[] {0, (byte) 0xff, 0x7f}),
        "literal bytes are exact and preserve high-bit payloads");
    check(((Addr) second).staticPayload().length == 0, "empty literal payload is preserved");
    check(first != second, "literal entries receive distinct address objects");
    expectRefusal(() -> BodyLiteralPoolEmitter.emit(null, CD_HOLDER, List.of()),
        "empty literal pool refuses");
    expectRefusal(() -> BodyLiteralPoolEmitter.emit(null, CD_HOLDER,
        List.of(literal(1, "01"))), "nondense literal index refuses");
    expectRefusal(() -> BodyLiteralPoolEmitter.emit(null, CD_HOLDER,
        List.of(literal(0, "01"), literal(1, "01"))), "duplicate payload refuses");
    System.out.println("PASS 8 body literal pool emitter checks");
  }

  private static void build(ClassBuilder clb) {
    clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
    clb.withSuperclass(CD_OBJECT);
    clb.withField("bodyLiterals", CD_OBJECT_ARR,
        ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
    clb.withMethodBody("<init>", MethodTypeDesc.of(CD_void), ClassFile.ACC_PUBLIC, cb -> {
      cb.aload(0);
      cb.invokespecial(CD_OBJECT, "<init>", MethodTypeDesc.of(CD_void));
      BodyLiteralPoolEmitter.emit(cb, CD_HOLDER, List.of(literal(0, "00ff7f"), literal(1, "")));
      cb.return_();
    });
    clb.withMethodBody("get", MethodTypeDesc.of(CD_OBJECT, CD_int), ClassFile.ACC_PUBLIC,
        cb -> {
          cb.aload(0);
          cb.getfield(CD_HOLDER, "bodyLiterals", CD_OBJECT_ARR);
          cb.iload(1);
          cb.aaload();
          cb.areturn();
        });
  }

  private static BodyLiteralContext literal(int index, String bytes) {
    return new BodyLiteralContext(index, bytes, List.of());
  }

  private static void expectRefusal(Runnable action, String label) {
    try {
      action.run();
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      return;
    }
    throw new AssertionError(label);
  }

  private static void check(boolean condition, String label) {
    if (!condition) throw new AssertionError(label);
  }

  private static final class Loader extends ClassLoader {
    Class<?> define(String name, byte[] bytes) { return defineClass(name, bytes, 0, bytes.length); }
  }
}
