// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.classfile.ClassBuilder;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.classfile.instruction.SwitchCase;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.List;

/**
 * Iso-05 part 2: module-private specialized {@code Con} subclasses for wide
 * constructors (wider than {@code W2R3}).
 *
 * <p>Wide constructors otherwise fall back to {@code Con.ConN} (a shell plus a
 * {@code long[]} plus an {@code Object[]} = 3 heap allocations per wide AST
 * record/GHC node). This class emits one module-private companion per wide
 * shape instead (codegen keeps the {@code Con.ConN} fallback; the emitter
 * and its strict loader rule stay pinned by
 * {@code WaveIso05FlatPapAndWideConCheck}): {@code <Module>$Con_w<W>r<R>}, a {@code public final class}
 * extending {@code ghcjvm.rts.Con} with ONLY {@code public final long
 * w0..w<W-1>} and {@code public final Object r0..r<R-1>} fields, a single
 * {@code <init>(Info, long..., Object...)} calling {@code super(info)} and
 * setting those {@code final} fields, {@code wordCount}/{@code refCount}/
 * {@code word(int)}/{@code ref(int)} overrides, and ZERO {@code <clinit>} or
 * arbitrary methods. One heap object per wide constructor instead of three.
 *
 * <p>{@link ghcjvm.rts.Loader} admits such companions only under its strict
 * wide-{@code Con} verification (final class, {@code Con} superclass, zero
 * interfaces, final instance fields of type {@code J} or {@code
 * Ljava/lang/Object;}, zero {@code <clinit>}, only {@code <init>} plus the
 * safe accessor overrides touching exclusively this-fields and {@code
 * Con.<init>(Info)}); anything else is rejected fail-closed.
 */
final class WideConSubclass {
  private WideConSubclass() {}

  /**
   * See Note [B3 Compiler Lowering Perf] in {@link ColdArmOutlining}:
   * every descriptor below is a class-load constant (the old shape
   * re-parsed the class names and rebuilt the fixed method types on
   * every wide companion). The descriptors are immutable and the
   * emitted bytes are identical.
   */
  private static final ClassDesc CD_CON = ClassDesc.of("ghcjvm.rts.Con");
  private static final ClassDesc CD_INFO = ClassDesc.of("ghcjvm.rts.Info");
  private static final ClassDesc CD_IOOBE =
      ClassDesc.of("java.lang.IndexOutOfBoundsException");
  private static final MethodTypeDesc MT_VOID = MethodTypeDesc.of(ConstantDescs.CD_void);
  private static final MethodTypeDesc MT_INT = MethodTypeDesc.of(ConstantDescs.CD_int);
  private static final MethodTypeDesc MT_SUPER_INIT =
      MethodTypeDesc.of(ConstantDescs.CD_void, CD_INFO);
  private static final MethodTypeDesc MT_LONG_INT =
      MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_int);
  private static final MethodTypeDesc MT_OBJ_INT =
      MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_int);

  /** Companion internal name for a wide shape in the emitting module. */
  static String companionInternalName(String moduleInternalName, int words, int refs) {
    return moduleInternalName + "$Con_w" + words + "r" + refs;
  }

  /** Whether the shape is wide (beyond {@code W2R3}, i.e. {@code Con.Shape.N}). */
  static boolean isWide(int words, int refs) {
    return ghcjvm.rts.Con.shape(words, refs) == ghcjvm.rts.Con.Shape.N;
  }

  /**
   * Emit the companion class bytes. The class is {@code public final} with
   * superclass {@code ghcjvm.rts.Con}, zero interfaces, zero
   * {@code <clinit>}, and only the methods the loader rule admits.
   */
  static byte[] emit(String internalName, int words, int refs) {
    if (words < 0 || refs < 0 || words + refs == 0) {
      throw new IllegalArgumentException(
          "wide companion needs at least one field: w" + words + "r" + refs);
    }
    ClassDesc self = ClassDesc.ofInternalName(internalName);
    ClassDesc con = CD_CON;
    ClassDesc info = CD_INFO;
    ClassDesc obj = ConstantDescs.CD_Object;
    ClassDesc ioobe = CD_IOOBE;
    return ClassFile.of()
        .build(
            self,
            clb -> {
              clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
              clb.withSuperclass(con);
              for (int i = 0; i < words; i++) {
                clb.withField("w" + i, ConstantDescs.CD_long,
                    ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL);
              }
              for (int i = 0; i < refs; i++) {
                clb.withField("r" + i, obj, ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL);
              }
              emitInit(clb, self, con, info, words, refs);
              emitCounts(clb, words, refs);
              emitWord(clb, self, ioobe, words);
              emitRef(clb, self, obj, ioobe, refs);
            });
  }

  private static void emitInit(
      ClassBuilder clb, ClassDesc self, ClassDesc con, ClassDesc info, int words, int refs) {
    // B3: exact array instead of a growable list plus a toArray copy.
    ClassDesc[] params = new ClassDesc[1 + words + refs];
    params[0] = info;
    for (int i = 0; i < words; i++) {
      params[1 + i] = ConstantDescs.CD_long;
    }
    for (int i = 0; i < refs; i++) {
      params[1 + words + i] = ConstantDescs.CD_Object;
    }
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void, params);
    clb.withMethodBody(
        "<init>",
        mt,
        ClassFile.ACC_PUBLIC,
        cob -> {
          cob.aload(0);
          cob.aload(1);
          cob.invokespecial(con, "<init>", MT_SUPER_INIT);
          int slot = 2;
          for (int i = 0; i < words; i++) {
            cob.aload(0);
            cob.lload(slot);
            cob.putfield(self, "w" + i, ConstantDescs.CD_long);
            slot += 2;
          }
          for (int i = 0; i < refs; i++) {
            cob.aload(0);
            cob.aload(slot);
            cob.putfield(self, "r" + i, ConstantDescs.CD_Object);
            slot += 1;
          }
          cob.return_();
        });
  }

  private static void emitCounts(ClassBuilder clb, int words, int refs) {
    clb.withMethodBody(
        "wordCount", MT_INT, ClassFile.ACC_PUBLIC, cob -> emitIntConst(cob, words));
    clb.withMethodBody(
        "refCount", MT_INT, ClassFile.ACC_PUBLIC, cob -> emitIntConst(cob, refs));
  }

  private static void emitIntConst(CodeBuilder cob, int value) {
    // iconst/bipush/sipush/ldc admission: the classfile API picks the
    // narrowest form for the constant.
    cob.ldc(value);
    cob.ireturn();
  }

  private static void emitWord(ClassBuilder clb, ClassDesc self, ClassDesc ioobe, int words) {
    clb.withMethodBody(
        "word",
        MT_LONG_INT,
        ClassFile.ACC_PUBLIC,
        cob -> {
          if (words == 0) {
            emitThrow(cob, ioobe);
            return;
          }
          Label fail = cob.newLabel();
          List<SwitchCase> cases = new ArrayList<>(words);
          for (int i = 0; i < words; i++) {
            Label at = cob.newLabel();
            cases.add(SwitchCase.of(i, at));
          }
          cob.iload(1);
          cob.tableswitch(0, words - 1, fail, cases);
          for (int i = 0; i < words; i++) {
            cob.labelBinding(cases.get(i).target());
            cob.aload(0);
            cob.getfield(self, "w" + i, ConstantDescs.CD_long);
            cob.lreturn();
          }
          cob.labelBinding(fail);
          emitThrow(cob, ioobe);
        });
  }

  private static void emitRef(
      ClassBuilder clb, ClassDesc self, ClassDesc obj, ClassDesc ioobe, int refs) {
    clb.withMethodBody(
        "ref",
        MT_OBJ_INT,
        ClassFile.ACC_PUBLIC,
        cob -> {
          if (refs == 0) {
            emitThrow(cob, ioobe);
            return;
          }
          Label fail = cob.newLabel();
          List<SwitchCase> cases = new ArrayList<>(refs);
          for (int i = 0; i < refs; i++) {
            cases.add(SwitchCase.of(i, cob.newLabel()));
          }
          cob.iload(1);
          cob.tableswitch(0, refs - 1, fail, cases);
          for (int i = 0; i < refs; i++) {
            cob.labelBinding(cases.get(i).target());
            cob.aload(0);
            cob.getfield(self, "r" + i, obj);
            cob.areturn();
          }
          cob.labelBinding(fail);
          emitThrow(cob, ioobe);
        });
  }

  private static void emitThrow(CodeBuilder cob, ClassDesc ioobe) {
    cob.new_(ioobe);
    cob.dup();
    cob.invokespecial(ioobe, "<init>", MT_VOID);
    cob.athrow();
  }
}
