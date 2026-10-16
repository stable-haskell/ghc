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
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Instruction;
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
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/** Direct emission, runtime, and registered admission checks for narrow Addr CAS. */
public final class SubwordAddrCasFamilyCheck {
  private SubwordAddrCasFamilyCheck() {}

  private record Row(String method, String result, List<Rep> args, List<Rep> results) {
    MethodTypeDesc helperType() {
      return MethodTypeDesc.of(ConstantDescs.CD_long, ClassDesc.of("ghcjvm.rts.Addr"),
          ConstantDescs.CD_long, ConstantDescs.CD_long);
    }
  }

  private static final List<Rep> CAS8_ARGS =
      List.of(Rep.ADDR, Rep.WORD8, Rep.WORD8, Rep.VOID);
  private static final List<Rep> CAS8_RESULTS = List.of(Rep.VOID, Rep.WORD8);
  private static final List<Rep> CAS16_ARGS =
      List.of(Rep.ADDR, Rep.WORD16, Rep.WORD16, Rep.VOID);
  private static final List<Rep> CAS16_RESULTS = List.of(Rep.VOID, Rep.WORD16);

  private static final Map<String, Row> ROWS = Map.of(
      "atomicCasWord8Addr#", new Row("casWord8", "J", CAS8_ARGS, CAS8_RESULTS),
      "atomicCasWord16Addr#", new Row("casWord16", "J", CAS16_ARGS, CAS16_RESULTS));

  private static void require(boolean ok, String message) {
    if (!ok) throw new AssertionError(message);
  }

  private static MethodHandle linkStub(String name, Row row) throws Throwable {
    Primops.Emitter emitter = new SubwordAddrCasFamily().emitters().get(name);
    require(emitter != null, "missing emitter " + name);
    ClassDesc owner = ClassDesc.of("ghcjvm.compiler.SubwordAddrCasStub" + row.method());
    MethodTypeDesc type = MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object,
        ConstantDescs.CD_long, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(owner, cb -> cb.withMethodBody("run", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> {
          // Relocate every input and poison the original slots to detect bad slot selection.
          code.aload(0); code.astore(6);
          code.lload(1); code.lstore(8);
          code.lload(3); code.lstore(10);
          code.aconst_null(); code.astore(0);
          code.lconst_0(); code.lstore(1);
          code.ldc(0xDEADBEEFCAFEL); code.lstore(3);
          emitter.emit(code, new int[] {6, 8, 10}, new int[] {12});
          code.lload(12); code.lreturn();
        }));
    require(ClassFile.of().verify(bytes).isEmpty(), "verification failed: " + name);
    inspectCall(name, row, bytes);
    Class<?> hidden = MethodHandles.lookup().defineHiddenClass(bytes, true).lookupClass();
    return MethodHandles.lookup().findStatic(hidden, "run",
        MethodType.methodType(long.class, Object.class, long.class, long.class));
  }

  private static void inspectCall(String name, Row row, byte[] bytes) {
    List<Instruction> code = ClassFile.of().parse(bytes).methods().stream()
        .flatMap(method -> method.code().stream()).flatMap(body -> body.elementStream())
        .filter(element -> element instanceof Instruction).map(element -> (Instruction) element)
        .toList();
    List<InvokeInstruction> calls = code.stream()
        .filter(element -> element instanceof InvokeInstruction)
        .map(element -> (InvokeInstruction) element).toList();
    require(calls.size() == 1, name + " must emit exactly one helper call: " + calls);
    InvokeInstruction call = calls.getFirst();
    require(call.opcode() == Opcode.INVOKESTATIC
            && call.method().owner().asInternalName().equals("ghcjvm/rts/SubwordAddrCasOps")
            && call.method().name().stringValue().equals(row.method())
            && call.typeSymbol().equals(row.helperType()),
        name + " helper owner/name/descriptor mismatch: " + call);
    int callIndex = code.indexOf(call);
    int lastStore = -1;
    for (int i = 0; i < callIndex; i++) {
      if (code.get(i) instanceof StoreInstruction) lastStore = i;
    }
    List<Integer> loaded = code.subList(lastStore + 1, callIndex).stream()
        .filter(element -> element instanceof LoadInstruction)
        .map(element -> ((LoadInstruction) element).slot()).toList();
    require(loaded.equals(List.of(6, 8, 10)),
        name + " helper input slot order " + loaded);
    List<Integer> stored = code.subList(callIndex + 1, code.size()).stream()
        .filter(element -> element instanceof StoreInstruction)
        .map(element -> ((StoreInstruction) element).slot()).toList();
    require(stored.equals(List.of(12)), name + " result store " + stored);
  }

  private static void family() throws Throwable {
    SubwordAddrCasFamily family = new SubwordAddrCasFamily();
    require(family.id().equals("subwordaddrcas"), "family identity");
    require(family.emitters().keySet().equals(ROWS.keySet()), "two-row emitter inventory mismatch");
    require(family.handlers().isEmpty() && family.codegenOwned().isEmpty()
        && family.controlEffects().isEmpty(), "unexpected control/codegen ownership");
    for (Map.Entry<String, Row> entry : ROWS.entrySet()) {
      linkStub(entry.getKey(), entry.getValue());
    }
    System.out.println("ok subwordaddrcas classfile shape for two rows");
  }

  private static void runtime() throws Throwable {
    MethodHandle cas8 = linkStub("atomicCasWord8Addr#", ROWS.get("atomicCasWord8Addr#"));
    MethodHandle cas16 = linkStub("atomicCasWord16Addr#", ROWS.get("atomicCasWord16Addr#"));
    try (NativeSegment segment = new NativeSegment(8)) {
      segment.setByte(1, (byte) 0xAA);
      Object one = segment.addr(1);
      long win8 = (long) cas8.invokeExact(one, 0xAAL, 0x55L);
      require(win8 == 0xAAL && segment.getByte(1) == (byte) 0x55,
          "runtime Word8 CAS success");
      long loss8 = (long) cas8.invokeExact(one, 0xAAL, 0xFFL);
      require(loss8 == 0x55L && segment.getByte(1) == (byte) 0x55,
          "runtime Word8 CAS failure");
      segment.setByte(2, (byte) 0x80);
      Object two = segment.addr(2);
      long zero8 = (long) cas8.invokeExact(two, 0x1_80L, 0x1_FFL);
      require(zero8 == 0x80L && segment.getByte(2) == (byte) 0xFF,
          "runtime Word8 truncation/witness");
      segment.setShort(4, (short) 0xAAAA);
      Object four = segment.addr(4);
      long win16 = (long) cas16.invokeExact(four, 0xAAAAL, 0x5555L);
      require(win16 == 0xAAAAL && segment.getShort(4) == (short) 0x5555,
          "runtime Word16 CAS success");
      long loss16 = (long) cas16.invokeExact(four, 0xAAAAL, 0x1234L);
      require(loss16 == 0x5555L && segment.getShort(4) == (short) 0x5555,
          "runtime Word16 CAS failure");
      segment.setShort(6, (short) 0x8000);
      Object six = segment.addr(6);
      long zero16 = (long) cas16.invokeExact(six, 0x1_8000L, 0x1_FFFFL);
      require(zero16 == 0x8000L && segment.getShort(6) == (short) 0xFFFF,
          "runtime Word16 truncation/witness");
      System.out.println("ok subwordaddrcas runtime native CAS witnesses");
    }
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
    require(absent == ROWS.size(), "registered-parent-red requires both Specs absent: " + absent);
  }

  /**
   * Execute the actual frontend/compiler fixture (reg_suite haskell-diff):
   * runs the closed entry in-process for all 16 selector/observation pairs,
   * compares each against the native oracle, and reprints the lines
   * byte-exact. Runs post-registration; the unregistered primops fail at
   * link time before this slice integrates.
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
    List<String> rows = Files.readAllLines(nativeOutput);
    require(rows.size() == 16, "native corpus has " + rows.size() + " lines, expected 16");
    int index = 0;
    for (int selector = 0; selector < 8; selector++) {
      for (int observation = 0; observation < 2; observation++) {
        String line = rows.get(index++);
        String[] parts = line.split(" ", -1);
        require(parts.length == 3 && Integer.parseInt(parts[0]) == selector
            && Integer.parseInt(parts[1]) == observation,
            "misordered or malformed oracle row: " + line);
        long expected = Long.parseLong(parts[2]);
        Info entry = linker.link("SubwordAddrCasEntry", "entry", 1,
            List.of("int"), List.of("int"));
        Fiber fiber = new Fiber(100_000, 1000, true);
        require(fiber.reserve(0, 1), "cannot reserve STOP frame");
        fiber.pushInfo(Stop.frame(1, 0));
        fiber.w[0] = selector * 2 + observation;
        fiber.next = entry;
        require(Dispatcher.run(fiber) == Abi.DONE, "compiled Haskell execution " + line);
        require(fiber.faultMessage() == null, "compiled Haskell fault " + line);
        require(fiber.w[0] == expected, "native/JVM mismatch at " + line
            + ": expected=" + expected + " actual=" + fiber.w[0]);
        System.out.println(line);
      }
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length == 3 && args[0].equals("--haskell")) {
      haskell(Path.of(args[1]), Path.of(args[2]));
      return;
    }
    String mode = args.length == 0 ? "family" : args.length == 1 ? args[0] : null;
    SubwordAddrCasFamily family = new SubwordAddrCasFamily();
    require(family.emitters().keySet().equals(ROWS.keySet()), "two-row emitter inventory mismatch");
    require(family.handlers().isEmpty() && family.codegenOwned().isEmpty()
        && family.controlEffects().isEmpty(), "unexpected control/codegen ownership");
    if ("family".equals(mode)) {
      family();
    } else if ("runtime".equals(mode)) {
      runtime();
    } else if ("registered".equals(mode)) {
      registered();
    } else if ("registered-parent-red".equals(mode)) {
      registeredParentRed();
    } else {
      System.err.println("usage: SubwordAddrCasFamilyCheck "
          + "[family|runtime|registered|registered-parent-red]");
      System.exit(2);
    }
  }
}
