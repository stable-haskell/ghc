// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Abi;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.StablePtrOps;
import ghcjvm.rts.StableTable;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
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
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/** Focused runtime and bytecode checks for the stable-pointer primop family. */
public final class StablePtrCheck {
  private StablePtrCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) throw new AssertionError(name);
    checks++;
    System.out.println("ok " + name);
  }

  private static void refuses(String name, Runnable action, String detail) {
    try {
      action.run();
      throw new AssertionError(name + " was accepted");
    } catch (IllegalStateException e) {
      check(name, e.getMessage() != null && e.getMessage().contains(detail));
    }
  }

  private static final class LazyPayload {
    int value;
  }

  private static void runtime() {
    LazyPayload lazy = new LazyPayload();
    Object ptr = StablePtrOps.make(lazy);
    check("payload-identity", StablePtrOps.deRef(ptr) == lazy);
    Thunk lazyThunk = new Thunk(ghcjvm.rts.MutVar.AtomicApply.APP_INFO);
    Object lazyThunkPtr = StablePtrOps.make(lazyThunk);
    check("thunk-payload-not-entered", StablePtrOps.deRef(lazyThunkPtr) == lazyThunk
        && lazyThunk.stateAcquire() == Thunk.UNEVALUATED);
    check("same-pointer-equal", StablePtrOps.equal(ptr, ptr) == 1L);
    Object second = StablePtrOps.make(lazy);
    check("same-referent-separate-pointer", StablePtrOps.equal(ptr, second) == 0L);
    check("two-live-pointers-deref-same-payload",
        StablePtrOps.deRef(ptr) == StablePtrOps.deRef(second));

    ByteArray unliftedObjectCarrier = new ByteArray(8);
    Object byteArrayPtr = StablePtrOps.make(unliftedObjectCarrier);
    check("unlifted-object-carrier", StablePtrOps.deRef(byteArrayPtr) == unliftedObjectCarrier);

    refuses("invalid-object-carrier", () -> StablePtrOps.deRef(new Object()), "non-StablePtr");
    refuses("null-deref-carrier", () -> StablePtrOps.deRef(null), "non-StablePtr");
    refuses("null-equality-carrier", () -> StablePtrOps.equal(null, ptr), "non-StablePtr");
    refuses("null-payload-refused", () -> StablePtrOps.make(null), "null payload");
    StableTable foreign = new StableTable();
    Object foreignPtr = foreign.mkPtr(lazy);
    check("colliding-table-id", ((StableTable.StablePtr) ptr).id
        == ((StableTable.StablePtr) foreignPtr).id);
    refuses("foreign-table-carrier", () -> StablePtrOps.deRef(foreignPtr), "not owned");
    refuses("foreign-table-equality", () -> StablePtrOps.equal(ptr, foreignPtr), "not owned");

    StableTable.StablePtr stale = (StableTable.StablePtr) StablePtrOps.make(new Object());
    StableTable.RUNTIME.free(stale.id);
    refuses("stale-pointer-dereference", () -> StablePtrOps.deRef(stale), "stale StablePtr");

    Object doomed = StablePtrOps.make(new Object());
    StablePtrOps.free(doomed);
    refuses("freed-pointer-dereference", () -> StablePtrOps.deRef(doomed), "stale StablePtr");
    refuses("double-free", () -> StablePtrOps.free(doomed), "stale StablePtr");
    refuses("null-free-carrier", () -> StablePtrOps.free(null), "non-StablePtr");
    refuses("invalid-free-carrier", () -> StablePtrOps.free(new Object()), "non-StablePtr");
    refuses("foreign-table-free", () -> StablePtrOps.free(foreignPtr), "not owned");
  }

  private static Primops.Spec localSpec(String name) {
    Primops.Emitter emitter = new StablePtrFamily().emitters().get(name);
    if (emitter == null) throw new AssertionError("missing emitter " + name);
    return switch (name) {
      case "makeStablePtr#" -> new Primops.Spec(2, 2,
          List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.ADDR), emitter);
      case "deRefStablePtr#" -> new Primops.Spec(2, 2,
          List.of(Rep.ADDR, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), emitter);
      case "eqStablePtr#" -> new Primops.Spec(2, 1,
          List.of(Rep.ADDR, Rep.ADDR), List.of(Rep.INT), emitter);
      default -> throw new AssertionError("unexpected primop " + name);
    };
  }

  private static MethodHandle emit(String name, MethodTypeDesc descriptor,
      int[] argSlots, int[] resultSlots) throws Throwable {
    Primops.Spec spec = localSpec(name);
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.StablePtrStub_" + name.replaceAll("[^A-Za-z0-9]", "_"));
    byte[] bytes = ClassFile.of().build(cls, clb ->
        clb.withMethodBody("op", descriptor,
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> {
              spec.emitter().emit(cb, argSlots, resultSlots);
              if (name.equals("eqStablePtr#")) {
                cb.lload(resultSlots[0]);
                cb.lreturn();
              } else {
                cb.aload(resultSlots[0]);
                cb.areturn();
              }
            }));
    check(name + " verifies", ClassFile.of().verify(bytes).isEmpty());
    inspectCall(name, bytes, argSlots, resultSlots);
    Class<?> defined = MethodHandles.lookup().defineClass(bytes);
    return MethodHandles.lookup().findStatic(defined, "op", MethodType.fromMethodDescriptorString(
        descriptor.descriptorString(), StablePtrCheck.class.getClassLoader()));
  }

  private static void inspectCall(String name, byte[] bytes, int[] argSlots, int[] resultSlots) {
    String method = switch (name) {
      case "makeStablePtr#" -> "make";
      case "deRefStablePtr#" -> "deRef";
      case "eqStablePtr#" -> "equal";
      default -> throw new AssertionError(name);
    };
    MethodTypeDesc descriptor = switch (name) {
      case "makeStablePtr#", "deRefStablePtr#" ->
          MethodTypeDesc.ofDescriptor("(Ljava/lang/Object;)Ljava/lang/Object;");
      case "eqStablePtr#" ->
          MethodTypeDesc.ofDescriptor("(Ljava/lang/Object;Ljava/lang/Object;)J");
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
        && call.method().owner().asInternalName().equals("ghcjvm/rts/StablePtrOps")
        && call.method().name().stringValue().equals(method)
        && call.typeSymbol().equals(descriptor));
    int callIndex = instructions.indexOf(call);
    List<Integer> loaded = instructions.subList(0, callIndex).stream()
        .filter(element -> element instanceof LoadInstruction)
        .map(element -> ((LoadInstruction) element).slot()).toList();
    List<Integer> wantedLoads = new ArrayList<>();
    for (int slot : argSlots) wantedLoads.add(slot);
    check(name + " exact input slot order", loaded.equals(wantedLoads));
    check(name + " no stores before runtime call",
        instructions.subList(0, callIndex).stream().noneMatch(e -> e instanceof StoreInstruction));
    List<Integer> stored = instructions.subList(callIndex + 1, instructions.size()).stream()
        .filter(element -> element instanceof StoreInstruction)
        .map(element -> ((StoreInstruction) element).slot()).toList();
    List<Integer> wantedStores = new ArrayList<>();
    for (int slot : resultSlots) wantedStores.add(slot);
    check(name + " exact result stores and VOID erasure", stored.equals(wantedStores));
  }

  private static void emitters() throws Throwable {
    check("family-identity", new StablePtrFamily().id().equals("stableptr"));
    check("family-emitter-set", new StablePtrFamily().emitters().keySet().equals(
        java.util.Set.of("makeStablePtr#", "deRefStablePtr#", "eqStablePtr#")));
    check("family-no-dispatch", new StablePtrFamily().handlers().isEmpty()
        && new StablePtrFamily().codegenOwned().isEmpty()
        && new StablePtrFamily().controlEffects().isEmpty());

    MethodHandle make = emit("makeStablePtr#",
        MethodTypeDesc.ofDescriptor("(Ljava/lang/Object;Ljava/lang/Object;Ljava/lang/Object;"
            + "Ljava/lang/Object;Ljava/lang/Object;)Ljava/lang/Object;"),
        new int[] {4}, new int[] {4});
    MethodHandle deref = emit("deRefStablePtr#",
        MethodTypeDesc.ofDescriptor("(Ljava/lang/Object;Ljava/lang/Object;Ljava/lang/Object;"
            + "Ljava/lang/Object;Ljava/lang/Object;)Ljava/lang/Object;"),
        new int[] {4}, new int[] {4});
    MethodHandle equal = emit("eqStablePtr#",
        MethodTypeDesc.ofDescriptor("(Ljava/lang/Object;Ljava/lang/Object;Ljava/lang/Object;"
            + "Ljava/lang/Object;Ljava/lang/Object;Ljava/lang/Object;Ljava/lang/Object;)J"),
        new int[] {4, 6}, new int[] {4});
    Object payload = new Object();
    Object made = (Object) make.invokeExact(
        new Object(), new Object(), new Object(), new Object(), payload);
    check("make alias slot", StablePtrOps.deRef(made) == payload);
    Object read = (Object) deref.invokeExact(new Object(), new Object(), new Object(), new Object(), made);
    check("deref alias slot", read == payload);
    long eq = (long) equal.invokeExact(
        new Object(), new Object(), new Object(), new Object(), made, new Object(), made);
    check("equal reads both inputs before aliased result", eq == 1L);
    StableTable foreign = new StableTable();
    Object foreignPtr = foreign.mkPtr(payload);
    try {
      long ignored = (long) equal.invokeExact(
          new Object(), new Object(), new Object(), new Object(), made, new Object(), foreignPtr);
      throw new AssertionError("equal skipped second relocated operand: " + ignored);
    } catch (IllegalStateException e) {
      check("equal reads relocated second input", e.getMessage().contains("not owned"));
    }
  }

  private static void registered() {
    for (String name : List.of("makeStablePtr#", "deRefStablePtr#", "eqStablePtr#")) {
      Primops.Spec spec = Primops.spec(name);
      check("registered-" + name, spec.emitter() != null);
      switch (name) {
        case "makeStablePtr#" -> check("registered-shape-" + name,
            spec.arity() == 2 && spec.results() == 2
                && spec.argReps().equals(List.of(Rep.LIFTED, Rep.VOID))
                && spec.resultReps().equals(List.of(Rep.VOID, Rep.ADDR))
                && Primops.argRepPoly(name, 0));
        case "deRefStablePtr#" -> check("registered-shape-" + name,
            spec.arity() == 2 && spec.results() == 2
                && spec.argReps().equals(List.of(Rep.ADDR, Rep.VOID))
                && spec.resultReps().equals(List.of(Rep.VOID, Rep.LIFTED))
                && Primops.resultRepPoly(name, 1));
        case "eqStablePtr#" -> check("registered-shape-" + name,
            spec.arity() == 2 && spec.results() == 1
                && spec.argReps().equals(List.of(Rep.ADDR, Rep.ADDR))
                && spec.resultReps().equals(List.of(Rep.INT)));
        default -> throw new AssertionError(name);
      }
    }
  }

  /**
   * Execute the actual frontend/compiler fixture (reg_suite haskell-diff).
   * Runs the 3 closed-entry arms in-process, compares each against the
   * native oracle parsed from the native output file, and reprints the
   * lines byte-exact (BulkFillCheck precedent).
   */
  private static void haskell(Path program, Path nativeOutput) throws Exception {
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jar = new JarFile(program.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        var entry = entries.nextElement();
        if (entry.getName().endsWith(".class") || entry.getName().endsWith(".link.json")) {
          try (var input = jar.getInputStream(entry)) {
            if (files.putIfAbsent(entry.getName(), input.readAllBytes()) != null) {
              throw new AssertionError("duplicate program entry " + entry.getName());
            }
          }
        }
      }
    }
    Linker linker = new Linker(files);
    Info entry = linker.link("StablePtrEntry", "entry", 1, List.of("int"), List.of("int"));
    List<String> lines = Files.readAllLines(nativeOutput);
    if (lines.size() != 3) {
      throw new AssertionError("native corpus has " + lines.size() + " lines, expected 3");
    }
    long[] want = new long[3];
    for (int i = 0; i < 3; i++) {
      String[] parts = lines.get(i).trim().split(" ");
      if (parts.length != 2 || Integer.parseInt(parts[0]) != i) {
        throw new AssertionError("native line shape: " + lines.get(i));
      }
      want[i] = Long.parseLong(parts[1]);
    }
    for (int index = 0; index < 3; index++) {
      Fiber fiber = new Fiber(100_000, 1000, true);
      if (!fiber.reserve(0, 1)) {
        throw new AssertionError("cannot reserve STOP frame");
      }
      fiber.pushInfo(Stop.frame(1, 0));
      fiber.w[0] = index;
      fiber.next = entry;
      if (Dispatcher.run(fiber) != Abi.DONE) {
        throw new AssertionError("compiled Haskell execution " + index);
      }
      if (fiber.faultMessage() != null) {
        throw new AssertionError("compiled Haskell fault " + index);
      }
      if (fiber.w[0] != want[index]) {
        throw new AssertionError("native/JVM mismatch at " + index + ": expected=" + want[index]
            + " actual=" + fiber.w[0]);
      }
    }
    for (int i = 0; i < 3; i++) {
      System.out.println(i + " " + want[i]);
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length == 3 && args[0].equals("--haskell")) {
      haskell(Path.of(args[1]), Path.of(args[2]));
      return;
    }
    String mode = args.length == 0 ? "family" : args[0];
    if (!mode.equals("family") && !mode.equals("runtime") && !mode.equals("registered")) {
      throw new IllegalArgumentException("mode must be family, runtime, or registered");
    }
    if (mode.equals("runtime") || mode.equals("registered")) runtime();
    if (mode.equals("family") || mode.equals("registered")) emitters();
    if (mode.equals("registered")) registered();
    System.out.println("StablePtrCheck " + mode + " " + checks);
  }
}
