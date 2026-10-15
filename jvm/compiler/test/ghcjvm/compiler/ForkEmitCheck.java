// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.ForkOpsCheck;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Opcode;
import java.lang.classfile.Instruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.LoadInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;

/** Verifies ordinary emitter names, verifier safety, ABI refs and load/store order. */
public final class ForkEmitCheck {
  private static int checks;

  private ForkEmitCheck() {}

  private static void check(String name, boolean ok) {
    if (!ok) throw new AssertionError(name);
    checks++;
    System.out.println("ok " + name);
  }

  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_THREAD_ID = ClassDesc.of("ghcjvm.rts.ThreadId");
  private static final ClassDesc CD_OBJECT = ClassDesc.of("java.lang.Object");
  private static final ClassDesc CD_FORK_OPS = ClassDesc.of("ghcjvm.rts.ForkOps");

  private static byte[] stubs(ForkFamily family) {
    ClassDesc owner = ClassDesc.of("ghcjvm.compiler.ForkEmitterProbe");
    return ClassFile.of().build(owner, clb -> {
      clb.withMethodBody("plain", MethodTypeDesc.of(CD_THREAD_ID, CD_OBJECT, CD_FIBER, CD_OBJECT),
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
            family.emitters().get("fork#").emit(cb, new int[] {2}, new int[] {3});
            cb.aload(3);
            cb.areturn();
          });
      clb.withMethodBody("on", MethodTypeDesc.of(CD_THREAD_ID, CD_OBJECT, CD_FIBER,
          ConstantDescs.CD_long, CD_OBJECT), ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
            family.emitters().get("forkOn#").emit(cb, new int[] {2, 4}, new int[] {5});
            cb.aload(5);
            cb.areturn();
          });
    });
  }

  private static List<Instruction> instructions(byte[] bytes, String name) {
    return ClassFile.of().parse(bytes).methods().stream()
        .filter(m -> m.methodName().stringValue().equals(name))
        .flatMap(m -> m.code().stream()).flatMap(body -> body.elementStream())
        .filter(Instruction.class::isInstance).map(Instruction.class::cast).toList();
  }

  private static void checkCall(List<Instruction> code, String name, String method,
      MethodTypeDesc type, List<Integer> slots) {
    List<InvokeInstruction> calls = code.stream().filter(InvokeInstruction.class::isInstance)
        .map(InvokeInstruction.class::cast).toList();
    check(name + " one helper call", calls.size() == 1);
    if (calls.size() != 1) return;
    InvokeInstruction call = calls.getFirst();
    check(name + " exact static descriptor", call.opcode() == Opcode.INVOKESTATIC
        && call.method().owner().asSymbol().equals(CD_FORK_OPS)
        && call.method().name().stringValue().equals(method)
        && call.typeSymbol().equals(type));
    int callIndex = code.indexOf(call);
    List<Integer> loaded = code.subList(0, callIndex).stream()
        .filter(LoadInstruction.class::isInstance).map(LoadInstruction.class::cast)
        .map(LoadInstruction::slot).toList();
    check(name + " exact load order", loaded.equals(slots));
    check(name + " result stored after call", callIndex + 1 < code.size()
        && code.get(callIndex + 1) instanceof java.lang.classfile.instruction.StoreInstruction store
        && store.slot() == (name.equals("fork") ? 3 : 5));
  }

  private static List<String> compiledRows(Path document) throws Exception {
    Map<String, byte[]> entries = Main.compile(List.of(document));
    Linker linker = new Linker(entries);
    Info plain = linker.link("ForkEntry", "entryPlain", 2,
        List.of("int"), List.of("int"));
    Info on = linker.link("ForkEntry", "entryOn", 3,
        List.of("int", "int"), List.of("int"));
    Info lazy = linker.link("ForkEntry", "entryLazyResult", 1,
        List.of(), List.of("int"));
    return List.of(
        "plain " + ForkOpsCheck.runCompiledEntry(plain, 1701),
        "on-negative " + ForkOpsCheck.runCompiledEntry(on, -1, 2701),
        "on-minimum " + ForkOpsCheck.runCompiledEntry(on, Long.MIN_VALUE, 3701),
        "on-maximum " + ForkOpsCheck.runCompiledEntry(on, Long.MAX_VALUE, 4701),
        "lazy-result " + ForkOpsCheck.runCompiledEntry(lazy));
  }

  private static void haskell(Path o0, Path o1, Path nativeOutput) throws Exception {
    List<String> nativeRows = Files.readAllLines(nativeOutput);
    List<String> expected = List.of("plain 1701", "on-negative 2701", "on-minimum 3701",
        "on-maximum 4701", "lazy-result 5901");
    check("native-fork-corpus-exact", nativeRows.equals(expected));
    for (Path document : List.of(o0, o1)) {
      List<String> actual = compiledRows(document);
      check(document.getFileName() + " JVM/native rows", actual.equals(nativeRows));
      actual.forEach(System.out::println);
    }
  }

  public static void main(String[] args) {
    if (args.length == 4 && args[0].equals("--haskell")) {
      try {
        haskell(Path.of(args[1]), Path.of(args[2]), Path.of(args[3]));
      } catch (Exception e) {
        throw new RuntimeException("compiled fork fixture failed", e);
      }
      System.out.println("fork-haskell PASS " + checks);
      return;
    }
    ForkFamily family = new ForkFamily();
    check("family identity", family.id().equals("forktwo"));
    check("exact ordinary emitters", family.emitters().keySet().equals(Set.of("fork#", "forkOn#")));
    check("no handlers or control effects", family.handlers().isEmpty()
        && family.codegenOwned().isEmpty() && family.controlEffects().isEmpty());
    byte[] bytes = stubs(family);
    check("classfile verifies", ClassFile.of().verify(bytes).isEmpty());
    checkCall(instructions(bytes, "plain"), "fork", "fork",
        MethodTypeDesc.of(CD_THREAD_ID, CD_FIBER, CD_OBJECT), List.of(1, 2));
    checkCall(instructions(bytes, "on"), "forkOn", "forkOn",
        MethodTypeDesc.of(CD_THREAD_ID, CD_FIBER, ConstantDescs.CD_long, CD_OBJECT),
        List.of(1, 2, 4));
    System.out.println("fork-emit-check PASS " + checks);
  }
}
