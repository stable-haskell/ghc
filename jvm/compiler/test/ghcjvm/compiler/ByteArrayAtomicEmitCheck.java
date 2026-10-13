// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.LoadInstruction;
import java.lang.classfile.instruction.StoreInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/** Direct emission and registered admission checks for ByteArray atomics. */
public final class ByteArrayAtomicEmitCheck {
  private ByteArrayAtomicEmitCheck() {}

  private record Row(String method, int values, String result, List<Rep> args, List<Rep> results) {
    MethodTypeDesc helperType() {
      ClassDesc[] params = new ClassDesc[values + 1];
      params[0] = ConstantDescs.CD_Object;
      for (int i = 1; i < params.length; i++) params[i] = ConstantDescs.CD_long;
      return MethodTypeDesc.of(result.equals("V") ? ConstantDescs.CD_void : ConstantDescs.CD_long,
          params);
    }
  }

  private static final List<Rep> READ_ARGS = List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID);
  private static final List<Rep> READ_RESULTS = List.of(Rep.VOID, Rep.INT);
  private static final List<Rep> WRITE_ARGS = List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID);
  private static final List<Rep> VOID_RESULTS = List.of(Rep.VOID);
  private static final List<Rep> CAS_INT_ARGS =
      List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.INT, Rep.VOID);
  private static final List<Rep> CAS32_ARGS =
      List.of(Rep.UNLIFTED, Rep.INT, Rep.INT32, Rep.INT32, Rep.VOID);
  private static final List<Rep> CAS64_ARGS =
      List.of(Rep.UNLIFTED, Rep.INT, Rep.INT64, Rep.INT64, Rep.VOID);
  private static final List<Rep> FETCH_ARGS = List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID);

  private static final Map<String, Row> ROWS = Map.ofEntries(
      Map.entry("atomicReadIntArray#", row("atomicReadWord", 1, "J", READ_ARGS, READ_RESULTS)),
      Map.entry("atomicWriteIntArray#", row("atomicWriteWord", 2, "V", WRITE_ARGS, VOID_RESULTS)),
      Map.entry("casIntArray#", row("casWord", 3, "J", CAS_INT_ARGS, READ_RESULTS)),
      Map.entry("casInt32Array#", row("casInt32", 3, "J", CAS32_ARGS,
          List.of(Rep.VOID, Rep.INT32))),
      Map.entry("casInt64Array#", row("casInt64", 3, "J", CAS64_ARGS,
          List.of(Rep.VOID, Rep.INT64))),
      Map.entry("fetchAddIntArray#", row("fetchAddWord", 2, "J", FETCH_ARGS, READ_RESULTS)),
      Map.entry("fetchSubIntArray#", row("fetchSubWord", 2, "J", FETCH_ARGS, READ_RESULTS)),
      Map.entry("fetchAndIntArray#", row("fetchAndWord", 2, "J", FETCH_ARGS, READ_RESULTS)),
      Map.entry("fetchOrIntArray#", row("fetchOrWord", 2, "J", FETCH_ARGS, READ_RESULTS)),
      Map.entry("fetchXorIntArray#", row("fetchXorWord", 2, "J", FETCH_ARGS, READ_RESULTS)));

  private static Row row(String method, int values, String result, List<Rep> args,
      List<Rep> results) {
    return new Row(method, values, result, args, results);
  }

  private static void require(boolean ok, String message) {
    if (!ok) throw new AssertionError(message);
  }

  private static byte[] emitStub(String name, Row row) {
    Primops.Emitter emitter = new ByteArrayAtomicFamily().emitters().get(name);
    require(emitter != null, "missing emitter " + name);
    ClassDesc[] params = new ClassDesc[row.values() + 1];
    params[0] = ConstantDescs.CD_Object;
    for (int i = 1; i < params.length; i++) params[i] = ConstantDescs.CD_long;
    MethodTypeDesc stubType = MethodTypeDesc.of(
        row.result().equals("V") ? ConstantDescs.CD_void : ConstantDescs.CD_long, params);
    byte[] bytes = ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.ByteArrayAtomicStub"),
        clb -> clb.withMethodBody("op", stubType,
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
              int[] slots = new int[row.values() + 1];
              slots[0] = 0;
              for (int i = 1; i < slots.length; i++) slots[i] = 2 * i - 1;
              emitter.emit(cb, slots, row.result().equals("V") ? new int[0] : new int[] {1});
              if (!row.result().equals("V")) { cb.lload(1); cb.lreturn(); }
              else cb.return_();
            }));
    require(ClassFile.of().verify(bytes).isEmpty(),
        "verification failed: " + name + " " + ClassFile.of().verify(bytes));
    inspectCall(name, row, bytes);
    return bytes;
  }

  private static MethodHandle linkStub(String name, Row row) throws Throwable {
    byte[] bytes = emitStub(name, row);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    MethodType runtimeType = MethodType.methodType(row.result().equals("V") ? void.class : long.class,
        row.values() == 1 ? new Class<?>[] {Object.class, long.class}
            : row.values() == 2 ? new Class<?>[] {Object.class, long.class, long.class}
            : new Class<?>[] {Object.class, long.class, long.class, long.class});
    return lookup.findStatic(lookup.lookupClass(), "op", runtimeType);
  }

  private static void family() {
    for (Map.Entry<String, Row> entry : ROWS.entrySet()) {
      emitStub(entry.getKey(), entry.getValue());
    }
    System.out.println("ok bytearray atomic classfile shape for ten rows");
  }

  private static void linkageParentRed() throws Throwable {
    int missing = 0;
    for (Map.Entry<String, Row> entry : ROWS.entrySet()) {
      String name = entry.getKey();
      Row row = entry.getValue();
      MethodHandle op = linkStub(name, row);
      Object[] invokeArgs = new Object[row.values() + 1];
      invokeArgs[0] = new Object();
      for (int i = 1; i < invokeArgs.length; i++) invokeArgs[i] = 0L;
      try {
        op.invokeWithArguments(invokeArgs);
        throw new AssertionError("parent-red expected missing helper " + row.method());
      } catch (NoSuchMethodError expected) {
        String message = expected.getMessage();
        require(message != null && message.contains("ghcjvm.rts.ByteArrayOps")
                && message.contains(row.method()),
            "linkage error did not identify frozen helper " + row.method() + ": " + message);
        missing++;
        System.out.println("RED linkage-parent-red " + name + " -> " + row.method()
            + row.helperType().descriptorString());
      }
    }
    require(missing == ROWS.size(), "parent-red requires all ten missing helpers: " + missing);
  }

  private static void runtime() throws Throwable {
    for (boolean pinned : List.of(false, true)) {
      ghcjvm.rts.ByteArray array = pinned
          ? ghcjvm.rts.ByteArrayOps.newPinnedByteArray(24)
          : ghcjvm.rts.ByteArrayOps.newByteArray(24);
      require(array.isPinned() == pinned, "runtime allocation pin mode");
      array.writeInt64(0, 0);
      array.writeInt32(4, 0);
      array.writeInt64(16, 0);
      long got = (long) linkStub("atomicReadIntArray#", ROWS.get("atomicReadIntArray#"))
          .invokeExact((Object) array, 0L);
      require(got == 0, "runtime atomic read " + pinned);
      linkStub("atomicWriteIntArray#", ROWS.get("atomicWriteIntArray#"))
          .invokeExact((Object) array, 0L, 41L);
      require(array.readInt64(0) == 41, "runtime atomic write changes cell " + pinned);
      long success = (long) linkStub("casIntArray#", ROWS.get("casIntArray#"))
          .invokeExact((Object) array, 0L, 41L, 17L);
      require(success == 41 && array.readInt64(0) == 17, "runtime word CAS success " + pinned);
      long failure = (long) linkStub("casIntArray#", ROWS.get("casIntArray#"))
          .invokeExact((Object) array, 0L, 99L, 18L);
      require(failure == 17 && array.readInt64(0) == 17, "runtime word CAS failure " + pinned);
      long max = Long.MAX_VALUE;
      long add = (long) linkStub("fetchAddIntArray#", ROWS.get("fetchAddIntArray#"))
          .invokeExact((Object) array, 0L, max);
      require(add == 17, "runtime fetchAdd old value " + pinned);
      long sub = (long) linkStub("fetchSubIntArray#", ROWS.get("fetchSubIntArray#"))
          .invokeExact((Object) array, 0L, 1L);
      require(sub == max + 17, "runtime fetchSub wrap witness " + pinned);
      long and = (long) linkStub("fetchAndIntArray#", ROWS.get("fetchAndIntArray#"))
          .invokeExact((Object) array, 0L, max);
      require(and == max + 16, "runtime fetchAnd witness " + pinned);
      long or = (long) linkStub("fetchOrIntArray#", ROWS.get("fetchOrIntArray#"))
          .invokeExact((Object) array, 0L, Long.MIN_VALUE);
      require(or == 15, "runtime fetchOr witness " + pinned);
      long xor = (long) linkStub("fetchXorIntArray#", ROWS.get("fetchXorIntArray#"))
          .invokeExact((Object) array, 0L, Long.MIN_VALUE);
      require(xor == max + 16, "runtime fetchXor witness " + pinned);
      long cas32 = (long) linkStub("casInt32Array#", ROWS.get("casInt32Array#"))
          .invokeExact((Object) array, 1L, 0L, (long) Integer.MIN_VALUE);
      require(cas32 == 0, "runtime Int32 CAS witness " + pinned);
      long signed32 = (long) linkStub("casInt32Array#", ROWS.get("casInt32Array#"))
          .invokeExact((Object) array, 1L, (long) Integer.MIN_VALUE, 0L);
      require(signed32 == Integer.MIN_VALUE && array.readInt32(4) == 0,
          "runtime signed Int32 witness/value " + pinned);
      long cas64 = (long) linkStub("casInt64Array#", ROWS.get("casInt64Array#"))
          .invokeExact((Object) array, 2L, 0L, Long.MIN_VALUE);
      require(cas64 == 0 && array.readInt64(16) == Long.MIN_VALUE,
          "runtime Int64 CAS witness/value " + pinned);
      System.out.println("ok runtime heap/pinned atomic witnesses pinned=" + pinned);
    }
  }

  private static void inspectCall(String name, Row row, byte[] bytes) {
    List<java.lang.classfile.Instruction> code = ClassFile.of().parse(bytes).methods().stream()
        .flatMap(method -> method.code().stream())
        .flatMap(body -> body.elementStream())
        .filter(element -> element instanceof java.lang.classfile.Instruction)
        .map(element -> (java.lang.classfile.Instruction) element).toList();
    List<InvokeInstruction> calls = code.stream()
        .filter(element -> element instanceof InvokeInstruction)
        .map(element -> (InvokeInstruction) element).toList();
    require(calls.size() == 1, name + " must emit exactly one helper call: " + calls);
    InvokeInstruction call = calls.getFirst();
    require(call.opcode() == Opcode.INVOKESTATIC
            && call.method().owner().asInternalName().equals("ghcjvm/rts/ByteArrayOps")
            && call.method().name().stringValue().equals(row.method())
            && call.typeSymbol().equals(row.helperType()),
        name + " helper owner/name/descriptor mismatch: " + call);

    int callIndex = code.indexOf(call);
    require(code.subList(0, callIndex).stream().noneMatch(element -> element instanceof StoreInstruction),
        name + " must load all aliased inputs before any result store");
    List<Integer> loaded = code.subList(0, callIndex).stream()
        .filter(element -> element instanceof LoadInstruction)
        .map(element -> ((LoadInstruction) element).slot()).toList();
    List<Integer> wanted = new ArrayList<>();
    wanted.add(0);
    for (int i = 1; i <= row.values(); i++) wanted.add(2 * i - 1);
    require(loaded.equals(wanted), name + " helper input slot order " + loaded + " != " + wanted);
    List<Integer> stored = code.subList(callIndex + 1, code.size()).stream()
        .filter(element -> element instanceof StoreInstruction)
        .map(element -> ((StoreInstruction) element).slot()).toList();
    List<Integer> wantedStores = row.result().equals("V") ? List.of() : List.of(1);
    require(stored.equals(wantedStores), name + " result store/VOID erasure " + stored);
  }

  private static Admission.Verdict admit(String name, List<Rep> argReps, List<Rep> docResults) {
    List<Binder> params = new ArrayList<>();
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < argReps.size(); i++) {
      Ident v = new Ident("v" + i, "id", "u", null, "value", "v" + i, null, i);
      Rep rep = argReps.get(i);
      params.add(new Binder(v, rep.isVoid() ? List.of() : List.of(rep), false));
      args.add(new VarArg(v));
    }
    Ident f = new Ident("f", "id", "u", "M", "value", "f", null, 0);
    OpE body = new OpE(new Op("primop", name, null, null, null, null, null), args, docResults, null);
    Bind bind = new Bind(new Binder(f, List.of(Rep.INT), true),
        new Closure("reentrant", "none", List.of(), params, body, docResults, false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind);
  }

  private static void registered() {
    for (Map.Entry<String, Row> entry : ROWS.entrySet()) {
      String name = entry.getKey();
      Row row = entry.getValue();
      Primops.Spec spec = Primops.spec(name);
      require(spec.arity() == row.args().size() && spec.results() == row.results().size()
              && spec.argReps().equals(row.args()) && spec.resultReps().equals(row.results()),
          "registered Spec shape mismatch for " + name + ": " + spec);
      Admission.Verdict positive = admit(name, row.args(), row.results().stream()
          .filter(rep -> !rep.isVoid()).toList());
      require(positive.refusal() == null, "registered positive refused " + name + ": "
          + positive.refusal());
      List<Rep> wrongArgs = new ArrayList<>(row.args());
      wrongArgs.set(wrongArgs.size() - 2, Rep.DOUBLE);
      require(admit(name, wrongArgs, row.results().stream().filter(rep -> !rep.isVoid()).toList())
              .refusal() != null,
          "registered wrong-representation operand admitted " + name);
      List<Rep> wrongResults = new ArrayList<>(
          row.results().stream().filter(rep -> !rep.isVoid()).toList());
      if (wrongResults.isEmpty()) wrongResults.add(Rep.DOUBLE);
      else wrongResults.set(0, Rep.DOUBLE);
      require(admit(name, row.args(), wrongResults).refusal() != null,
          "registered wrong-representation/result-count control admitted " + name);
      System.out.println("ok registered " + name + " Spec/Admission and wrong-rep controls");
    }
  }

  private static void registeredParentRed() {
    int absent = 0;
    for (Map.Entry<String, Row> entry : ROWS.entrySet()) {
      String name = entry.getKey();
      Row row = entry.getValue();
      try {
        Primops.spec(name);
        throw new AssertionError("registered-parent-red requires absent Spec: " + name);
      } catch (IllegalArgumentException missing) {
        Admission.Verdict verdict = admit(name, row.args(), row.results().stream()
            .filter(rep -> !rep.isVoid()).toList());
        require(verdict.refusal() != null,
            "registered-parent-red Admission unexpectedly admitted " + name);
        absent++;
        System.out.println("RED registered-parent-red " + name + ": " + missing.getMessage());
      }
    }
    require(absent == ROWS.size(), "registered-parent-red requires all ten Specs absent: " + absent);
  }

  /**
   * Execute the actual frontend/compiler fixture (reg_suite haskell-diff).
   * Runs the heap + pinned closed entries in-process at salt 101,
   * compares each against the native oracle parsed from the native output
   * file (native is the oracle; Java only parses the format), and reprints
   * the lines byte-exact (BulkFillCheck precedent).
   */
  private static void haskell(Path program, Path nativeOutput) throws Exception {
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jar = new JarFile(program.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        var entry = entries.nextElement();
        if (entry.getName().endsWith(".class") || entry.getName().endsWith(".link.json")) {
          try (var input = jar.getInputStream(entry)) {
            require(files.putIfAbsent(entry.getName(), input.readAllBytes()) == null,
                "duplicate program entry " + entry.getName());
          }
        }
      }
    }
    Linker linker = new Linker(files);
    List<String> lines = Files.readAllLines(nativeOutput);
    require(lines.size() == 2, "native corpus has " + lines.size() + " lines, expected 2");
    long[] want = new long[2];
    for (int i = 0; i < 2; i++) {
      want[i] = Long.parseLong(lines.get(i).trim());
    }
    String[] entries = {"heapEntry", "pinnedEntry"};
    for (int index = 0; index < 2; index++) {
      Info entry = linker.link("ByteArrayAtomicSlice", entries[index], 1,
          List.of("int"), List.of("int"));
      Fiber fiber = new Fiber(100_000, 1000, true);
      require(fiber.reserve(0, 1), "cannot reserve STOP frame");
      fiber.pushInfo(Stop.frame(1, 0));
      fiber.w[0] = 101;
      fiber.next = entry;
      require(Dispatcher.run(fiber) == Abi.DONE, "compiled Haskell execution " + entries[index]);
      require(fiber.faultMessage() == null, "compiled Haskell fault " + entries[index]);
      require(fiber.w[0] == want[index], "native/JVM mismatch at " + entries[index]
          + ": expected=" + want[index] + " actual=" + fiber.w[0]);
    }
    for (int i = 0; i < 2; i++) {
      System.out.println(want[i]);
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length == 3 && args[0].equals("--haskell")) {
      haskell(Path.of(args[1]), Path.of(args[2]));
      return;
    }
    String mode = args.length == 0 ? "family" : args.length == 1 ? args[0] : null;
    ByteArrayAtomicFamily family = new ByteArrayAtomicFamily();
    require(family.emitters().keySet().equals(ROWS.keySet()), "ten-row emitter inventory mismatch");
    require(family.handlers().isEmpty() && family.codegenOwned().isEmpty()
        && family.controlEffects().isEmpty(), "unexpected control/codegen ownership");
    if ("family".equals(mode)) {
      family();
    } else if ("linkage-parent-red".equals(mode)) {
      linkageParentRed();
    } else if ("runtime".equals(mode)) {
      runtime();
    } else if ("registered".equals(mode)) {
      registered();
    } else if ("registered-parent-red".equals(mode)) {
      registeredParentRed();
    } else {
      System.err.println("usage: ByteArrayAtomicEmitCheck "
          + "[family|runtime|registered|linkage-parent-red|registered-parent-red]");
      System.exit(2);
    }
  }
}
