// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.classfile.TypeKind;
import java.util.HashSet;
import java.util.HexFormat;
import java.util.List;
import java.util.Set;

/** Emits the expression-only immutable {@code Addr[]} source pool as a private module field. */
final class BodyLiteralPoolEmitter {
  private static final ClassDesc CD_OBJECT = ClassDesc.of("java.lang.Object");
  private static final ClassDesc CD_OBJECT_ARR = CD_OBJECT.arrayType();
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final ClassDesc CD_BYTE_ARR = ClassDesc.ofDescriptor("[B");
  private static final MethodTypeDesc MT_STATIC_BYTES =
      MethodTypeDesc.of(CD_ADDR, CD_BYTE_ARR);

  private BodyLiteralPoolEmitter() {}

  /**
   * Emits assignment of one exact byte payload per dense literal index. This pool is distinct
   * from the legacy {@code statics} table even when a payload matches a top-level string.
   */
  static void emit(CodeBuilder cb, ClassDesc thisClass, List<BodyLiteralContext> literals) {
    validate(literals);
    cb.aload(0);
    cb.ldc(literals.size());
    cb.anewarray(CD_OBJECT);
    for (BodyLiteralContext literal : literals) {
      cb.dup();
      cb.ldc(literal.index());
      byte[] payload = HexFormat.of().parseHex(literal.bytes());
      cb.ldc(payload.length);
      cb.newarray(TypeKind.BYTE);
      for (int i = 0; i < payload.length; i++) {
        cb.dup();
        cb.ldc(i);
        cb.ldc(Byte.toUnsignedInt(payload[i]));
        cb.bastore();
      }
      cb.invokestatic(CD_ADDR, "staticBytes", MT_STATIC_BYTES);
      cb.aastore();
    }
    cb.putfield(thisClass, "bodyLiterals", CD_OBJECT_ARR);
  }

  private static void validate(List<BodyLiteralContext> literals) {
    if (literals == null || literals.isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "body literal pool emitter requires nonempty literals");
    }
    Set<String> payloads = new HashSet<>();
    for (int i = 0; i < literals.size(); i++) {
      BodyLiteralContext literal = literals.get(i);
      if (literal == null || literal.index() != i || !payloads.add(literal.bytes())) {
        throw new FinishedModuleReplay.FinishedRefused(
            "body literal pool must be dense and uniquely interned");
      }
    }
  }
}
