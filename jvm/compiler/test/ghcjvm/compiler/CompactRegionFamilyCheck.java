// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.CompactRegionOps;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Instruction;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.LoadInstruction;
import java.lang.classfile.instruction.StoreInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.List;

/**
 * Focused bytecode and runtime checks for the compact family: emitter identity and
 * exact shape for {@code compactNew#}, {@code compactResize#}, and {@code compactSize#}, presence
 * of the eight codegen-owned compact handler rows, single-call bytecode inspection per plain
 * emitter, and stub execution through the real {@link CompactRegionOps}.
 *
 * <p>Spec plus registration in {@code Primops} are coordinator-owned: the local Spec here mirrors
 * the expected registration shape (the {@code Compact#} carrier on the {@code ADDR} object lane
 * per the {@code StablePtrFamily} opaque-carrier precedent, {@code State#} erased as {@code
 * VOID}) without asserting anything against the live registry.
 */
public final class CompactRegionFamilyCheck {
  private CompactRegionFamilyCheck() {}

  private static int checks;

  private interface ThrowingAction {
    void run() throws Throwable;
  }

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static void refuses(String name, ThrowingAction action, String detail) {
    try {
      action.run();
    } catch (IllegalStateException e) {
      check(name, e.getMessage() != null && e.getMessage().contains(detail));
      return;
    } catch (Throwable failure) {
      throw new AssertionError(name + ": expected IllegalStateException got " + failure, failure);
    }
    throw new AssertionError(name + " was accepted");
  }

  /** The eight codegen-owned compact primops: handler rows plus throwing emitter stubs. */
  private static final List<String> OWNED =
      List.of("compactContains#", "compactContainsAny#", "compactGetFirstBlock#",
          "compactGetNextBlock#", "compactAllocateBlock#", "compactFixupPointers#", "compactAdd#",
          "compactAddWithSharing#");

  private static Primops.Spec localSpec(String name) {
    Primops.Emitter emitter = new CompactRegionFamily().emitters().get(name);
    if (emitter == null) {
      throw new AssertionError("missing emitter " + name);
    }
    return switch (name) {
      case "compactNew#" -> new Primops.Spec(2, 2,
          List.of(Rep.WORD, Rep.VOID), List.of(Rep.VOID, Rep.ADDR), emitter);
      case "compactResize#" -> new Primops.Spec(3, 1,
          List.of(Rep.ADDR, Rep.WORD, Rep.VOID), List.of(Rep.VOID), emitter);
      case "compactSize#" -> new Primops.Spec(2, 2,
          List.of(Rep.ADDR, Rep.VOID), List.of(Rep.VOID, Rep.WORD), emitter);
      default -> throw new AssertionError("unexpected primop " + name);
    };
  }

  private static MethodHandle emit(String name, MethodTypeDesc descriptor,
      int[] argSlots, int[] resultSlots) throws Throwable {
    Primops.Spec spec = localSpec(name);
    ClassDesc cls =
        ClassDesc.of("ghcjvm.compiler.CompactRegionStub_" + name.replaceAll("[^A-Za-z0-9]", "_"));
    byte[] bytes = ClassFile.of().build(cls, clb ->
        clb.withMethodBody("op", descriptor,
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> {
              spec.emitter().emit(cb, argSlots, resultSlots);
              switch (name) {
                case "compactNew#" -> {
                  cb.aload(resultSlots[0]);
                  cb.areturn();
                }
                case "compactResize#" -> cb.return_();
                case "compactSize#" -> {
                  cb.lload(resultSlots[0]);
                  cb.lreturn();
                }
                default -> throw new AssertionError(name);
              }
            }));
    check(name + " verifies", ClassFile.of().verify(bytes).isEmpty());
    inspectCall(name, bytes, argSlots, resultSlots);
    Class<?> defined = MethodHandles.lookup().defineClass(bytes);
    return MethodHandles.lookup().findStatic(defined, "op", MethodType.fromMethodDescriptorString(
        descriptor.descriptorString(), CompactRegionFamilyCheck.class.getClassLoader()));
  }

  private static void inspectCall(
      String name, byte[] bytes, int[] argSlots, int[] resultSlots) {
    String method = switch (name) {
      case "compactNew#" -> "newRegion";
      case "compactResize#" -> "resize";
      case "compactSize#" -> "size";
      default -> throw new AssertionError(name);
    };
    MethodTypeDesc descriptor = switch (name) {
      case "compactNew#" -> MethodTypeDesc.ofDescriptor("(J)Ljava/lang/Object;");
      case "compactResize#" -> MethodTypeDesc.ofDescriptor("(Ljava/lang/Object;J)V");
      case "compactSize#" -> MethodTypeDesc.ofDescriptor("(Ljava/lang/Object;)J");
      default -> throw new AssertionError(name);
    };
    List<Instruction> instructions = ClassFile.of().parse(bytes).methods().stream()
        .flatMap(methodModel -> methodModel.code().stream())
        .flatMap(code -> code.elementStream())
        .filter(element -> element instanceof Instruction)
        .map(element -> (Instruction) element).toList();
    List<InvokeInstruction> calls = instructions.stream()
        .filter(element -> element instanceof InvokeInstruction)
        .map(element -> (InvokeInstruction) element).toList();
    check(name + " one runtime call", calls.size() == 1);
    InvokeInstruction call = calls.getFirst();
    check(name + " exact runtime invocation", call.opcode() == Opcode.INVOKESTATIC
        && call.method().owner().asInternalName().equals("ghcjvm/rts/CompactRegionOps")
        && call.method().name().stringValue().equals(method)
        && call.typeSymbol().equals(descriptor));
    int callIndex = instructions.indexOf(call);
    List<Integer> loaded = instructions.subList(0, callIndex).stream()
        .filter(element -> element instanceof LoadInstruction)
        .map(element -> ((LoadInstruction) element).slot()).toList();
    List<Integer> wantedLoads = new ArrayList<>();
    for (int slot : argSlots) {
      wantedLoads.add(slot);
    }
    check(name + " exact input slot order", loaded.equals(wantedLoads));
    check(name + " no stores before runtime call",
        instructions.subList(0, callIndex).stream().noneMatch(e -> e instanceof StoreInstruction));
    List<Integer> stored = instructions.subList(callIndex + 1, instructions.size()).stream()
        .filter(element -> element instanceof StoreInstruction)
        .map(element -> ((StoreInstruction) element).slot()).toList();
    // The stub epilogue reloads (never stores) the result slot, so every store after the call
    // is an emitter result store; compactResize# stores nothing (VOID erasure).
    List<Integer> wantedStores = new ArrayList<>();
    for (int slot : resultSlots) {
      wantedStores.add(slot);
    }
    check(name + " exact result stores and VOID erasure", stored.equals(wantedStores));
  }

  private static void emitters() throws Throwable {
    check("family-identity", new CompactRegionFamily().id().equals("compactregion"));
    check("family-emitter-set", new CompactRegionFamily().emitters().keySet().equals(
        java.util.Set.of("compactNew#", "compactResize#", "compactSize#", "compactContains#",
            "compactContainsAny#", "compactGetFirstBlock#", "compactGetNextBlock#",
            "compactAllocateBlock#", "compactFixupPointers#", "compactAdd#",
            "compactAddWithSharing#")));
    check("family-dispatch", new CompactRegionFamily().handlers().keySet().equals(
        java.util.Set.copyOf(OWNED))
        && new CompactRegionFamily().codegenOwned().equals(java.util.Set.copyOf(OWNED))
        && new CompactRegionFamily().controlEffects().isEmpty());
    for (String owned : OWNED) {
      check("family-owns-" + owned,
          new CompactRegionFamily().emitters().containsKey(owned)
              && new CompactRegionFamily().handlers().containsKey(owned)
              && new CompactRegionFamily().codegenOwned().contains(owned));
    }

    MethodHandle make = emit("compactNew#",
        MethodTypeDesc.ofDescriptor("(JJJLjava/lang/Object;Ljava/lang/Object;)Ljava/lang/Object;"),
        new int[] {4}, new int[] {7});
    MethodHandle resize = emit("compactResize#",
        MethodTypeDesc.ofDescriptor("(Ljava/lang/Object;Ljava/lang/Object;JJ)V"),
        new int[] {1, 4}, new int[0]);
    MethodHandle size = emit("compactSize#",
        MethodTypeDesc.ofDescriptor("(Ljava/lang/Object;Ljava/lang/Object;JJ)J"),
        new int[] {1}, new int[] {4});

    Object fresh = (Object) make.invokeExact(11L, 22L, 0L, new Object(), (Object) null);
    check("emitted new0 size", CompactRegionOps.size(fresh) == 4096L);
    resize.invokeExact(new Object(), fresh, 33L, 0L);
    check("emitted resize0 grows", CompactRegionOps.size(fresh) == 8192L);
    long bytes = (long) size.invokeExact(new Object(), fresh, 44L, 55L);
    check("emitted size reads", bytes == 8192L);

    Object second = (Object) make.invokeExact(11L, 22L, 3993L, new Object(), (Object) null);
    check("emitted new rounds", CompactRegionOps.size(second) == 8192L);
    check("emitted regions independent", CompactRegionOps.size(fresh) == 8192L);

    Object foreign = new Object();
    refuses("emitted size refuses foreign carrier", () -> {
      long ignored = (long) size.invokeExact(new Object(), foreign, 44L, 55L);
      throw new AssertionError("size skipped relocated operand: " + ignored);
    }, "non-CompactRegion");
    refuses("emitted resize refuses null carrier",
        () -> { resize.invokeExact(new Object(), (Object) null, 33L, 0L); },
        "non-CompactRegion");
    Object wrap = (Object) make.invokeExact(11L, 22L, -1L, new Object(), (Object) null);
    check("emitted new wraps huge unsigned", CompactRegionOps.size(wrap) == 4096L);
    refuses("emitted new refuses zero-block",
        () -> make.invokeExact(11L, 22L, -104L, new Object(), (Object) null),
        "zero-block");
  }

  private static void runtime() {
    Object region = CompactRegionOps.newRegion(0);
    check("runtime new0", CompactRegionOps.size(region) == 4096L);
    CompactRegionOps.resize(region, 0);
    CompactRegionOps.resize(region, 0);
    check("runtime resize chain", CompactRegionOps.size(region) == 12288L);
    Object other = CompactRegionOps.newRegion(10_000_000);
    check("runtime clamp", CompactRegionOps.size(other) == 1032192L);
    check("runtime independence", CompactRegionOps.size(region) == 12288L);
    check("runtime unsigned wrap",
        CompactRegionOps.size(CompactRegionOps.newRegion(-1L)) == 4096L);
    refuses("runtime zero-block refusal",
        () -> CompactRegionOps.newRegion(-104L), "18446744073709551512");
    refuses("runtime carrier refusal",
        () -> CompactRegionOps.size(new Object()), "non-CompactRegion");
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new IllegalArgumentException("no modes: runs emitters then runtime");
    }
    emitters();
    runtime();
    System.out.println("ok CompactRegionFamilyCheck " + checks);
  }
}
