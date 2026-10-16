// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.PromptTag;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Instruction;
import java.lang.classfile.Opcode;
import java.lang.classfile.TypeKind;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.StoreInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.List;
import java.util.Set;

/**
 * Prepared direct-family classfile/identity checks. No execution recorded yet.
 * Default family mode uses a local proposed Spec, not shared admission.
 * Registered mode additionally requires Main's actual Spec/registry adoption.
 */
public final class PromptTagEmitCheck {
  private PromptTagEmitCheck() {}

  private static final String NAME = "newPromptTag#";
  private static final int RESULT_SLOT = 6;
  private static final long LOW = 0x123456789abcdef0L;
  private static final long HIGH = 0x0fedcba987654321L;
  private static int checks;

  private static void check(String name, boolean condition) {
    if (!condition) {
      throw new AssertionError(name);
    }
    checks++;
  }

  private static void shape(Primops.Spec spec) {
    check("logical and physical shape", spec.arity() == 1 && spec.results() == 2
        && spec.argReps().equals(List.of(Rep.VOID))
        && spec.resultReps().equals(List.of(Rep.VOID, Rep.UNLIFTED))
        && spec.argSlots() == 0 && spec.resultSlots() == 1 && spec.resultIsRef(1));
  }

  private static byte[] emit(Primops.Spec spec) {
    ClassDesc owner = ClassDesc.of("ghcjvm.compiler.PromptTagEmitterProbe");
    MethodTypeDesc type = MethodTypeDesc.of(ConstantDescs.CD_Object.arrayType(),
        ConstantDescs.CD_Object, ConstantDescs.CD_long);
    return ClassFile.of().build(owner, clb -> clb.withMethodBody("allocate", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          cb.ldc(LOW); cb.lstore(4); // slots 4/5, immediately below the REF result
          cb.ldc(HIGH); cb.lstore(7); // slots 7/8, immediately above the REF result
          cb.aload(0); cb.astore(RESULT_SLOT); // pre-existing decoy must be replaced
          spec.emitter().emit(cb, new int[0], new int[] {RESULT_SLOT});
          cb.iconst_3(); cb.anewarray(ConstantDescs.CD_Object);
          cb.dup(); cb.iconst_0(); cb.aload(RESULT_SLOT); cb.aastore();
          cb.dup(); cb.iconst_1(); cb.aload(0); cb.aastore();
          cb.dup(); cb.iconst_2(); cb.iconst_3(); cb.newarray(TypeKind.LONG);
          cb.dup(); cb.iconst_0(); cb.lload(1); cb.lastore();
          cb.dup(); cb.iconst_1(); cb.lload(4); cb.lastore();
          cb.dup(); cb.iconst_2(); cb.lload(7); cb.lastore(); cb.aastore();
          cb.areturn();
        }));
  }

  private static void emitted(Primops.Spec spec) throws Throwable {
    byte[] bytes = emit(spec);
    check("JDK classfile verification", ClassFile.of().verify(bytes).isEmpty());
    List<Instruction> code = ClassFile.of().parse(bytes).methods().stream()
        .filter(m -> m.methodName().stringValue().equals("allocate"))
        .flatMap(m -> m.code().stream()).flatMap(body -> body.elementStream())
        .filter(Instruction.class::isInstance).map(Instruction.class::cast).toList();
    List<InvokeInstruction> calls = code.stream().filter(InvokeInstruction.class::isInstance)
        .map(InvokeInstruction.class::cast).toList();
    check("one actual helper call", calls.size() == 1);
    InvokeInstruction call = calls.getFirst();
    check("exact no-argument branded descriptor", call.opcode() == Opcode.INVOKESTATIC
        && call.method().owner().asInternalName().equals("ghcjvm/rts/PromptTag")
        && call.method().name().stringValue().equals("fresh")
        && call.method().type().stringValue().equals("()Lghcjvm/rts/PromptTag;"));
    int at = code.indexOf(call);
    check("relocated REF store immediately after helper", at + 1 < code.size()
        && code.get(at + 1) instanceof StoreInstruction store
        && store.opcode() == Opcode.ASTORE && store.slot() == RESULT_SLOT);

    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    MethodHandle allocate = lookup.findStatic(lookup.lookupClass(), "allocate",
        MethodType.methodType(Object[].class, Object.class, long.class));
    Object sentinel = new Object();
    long word = 0xfedcba9876543210L;
    Object[] first = (Object[]) allocate.invokeExact(sentinel, word);
    Object[] second = (Object[]) allocate.invokeExact(sentinel, word);
    check("generated calls allocate branded distinct references",
        first.length == 3 && second.length == 3
            && first[0] instanceof PromptTag && second[0] instanceof PromptTag
            && first[0] != second[0] && first[0] != sentinel && second[0] != sentinel);
    for (Object[] result : List.of(first, second)) {
      check("input reference survives relocated result", result[1] == sentinel);
      check("input and adjacent word locals survive REF store", result[2] instanceof long[] words
          && words.length == 3 && words[0] == word && words[1] == LOW && words[2] == HIGH);
    }
  }

  private static void malformed(Primops.Emitter emitter, int[] args, int[] results) {
    try {
      ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.PromptTagMalformedProbe"), clb ->
          clb.withMethodBody("probe", MethodTypeDesc.of(ConstantDescs.CD_void),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                emitter.emit(cb, args, results);
                cb.return_();
              }));
    } catch (IllegalArgumentException refused) {
      check("normalized slot shape refused", refused.getMessage().contains(NAME));
      return;
    }
    throw new AssertionError("malformed normalized slot arrays accepted");
  }

  public static void main(String[] args) throws Throwable {
    if (args.length > 1 || (args.length == 1
        && !args[0].equals("family") && !args[0].equals("registered"))) {
      throw new IllegalArgumentException("usage: PromptTagEmitCheck [family|registered]");
    }
    PromptTagFamily family = new PromptTagFamily();
    check("family identity and exact emitter", family.id().equals("prompttag")
        && family.emitters().keySet().equals(Set.of(NAME, "prompt#")));
    check("allocator remains a plain non-control emitter",
        family.handlers().keySet().equals(Set.of("prompt#"))
        && family.codegenOwned().equals(Set.of("prompt#"))
        && family.controlEffects().equals(Set.of("prompt#"))
        && !family.handlers().containsKey(NAME));
    Primops.Emitter emitter = family.emitters().get(NAME);
    try {
      family.emitters().put(NAME, emitter);
      throw new AssertionError("mutable emitter map");
    } catch (UnsupportedOperationException immutable) {
      checks++;
    }
    Primops.Spec spec = new Primops.Spec(1, 2,
        List.of(Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED), emitter);
    shape(spec);
    malformed(emitter, null, new int[] {6});
    malformed(emitter, new int[] {0}, new int[] {6});
    malformed(emitter, new int[0], null);
    malformed(emitter, new int[0], new int[0]);
    malformed(emitter, new int[0], new int[] {6, 9});
    malformed(emitter, new int[0], new int[] {-1});
    malformed(emitter, new int[0], new int[] {65535});
    emitted(spec);
    if (args.length == 1 && args[0].equals("registered")) {
      Primops.Spec registered = Primops.spec(NAME);
      shape(registered);
      check("registered exact family emitter", registered.emitter() == emitter);
      check("registered no control effect", !Primops.isControlEffect(NAME));
      emitted(registered);
    }
    System.out.println("PromptTagEmitCheck PASS " + checks);
  }
}
