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
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import ghcjvm.rts.VecCarrier;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.TypeCheckInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.jar.JarFile;

/**
 * Focused checks for the six ByteArray templates and all 180 concrete emitters.
 * Local Specs permit pre-registration emitter evidence. Registered mode is
 * deliberately red until shared Specs, exact VEC refs and admission are wired.
 * Raw-byte scalar modeling is independent of helper output; it is not native
 * vector differential qualification. The committed Haskell programs exercise
 * all six operations for each pinned shape once integration can build them.
 */
public final class VecByteArrayEmitCheck {
  private VecByteArrayEmitCheck() {}
  private static int checks;
  private static final long DECOY_A = 0x123456789abcdef0L;
  private static final long DECOY_B = 0x0fedcba987654321L;
  private static final String[] HELPERS = {
      "indexArray", "readArray", "writeArray", "indexArrayAs", "readArrayAs", "writeArrayAs"
  };
  private static final Set<String> NEGATIVE_FIXTURES = Set.of(
      "VbaRefuseArity.jstg.json", "VbaRefuseState.jstg.json", "VbaRefuseRep.jstg.json",
      "VbaRefuseElement.jstg.json", "VbaRefuseWidth.jstg.json", "VbaRefuseCount.jstg.json",
      "VbaRefuseResult.jstg.json");

  // Independent catalog input: pinned ALL_VECTOR_TYPES, not family emitter keys.
  private static final String[] CATALOG = {
      "Int8X16", "Int16X8", "Int32X4", "Int64X2",
      "Int8X32", "Int16X16", "Int32X8", "Int64X4",
      "Int8X64", "Int16X32", "Int32X16", "Int64X8",
      "Word8X16", "Word16X8", "Word32X4", "Word64X2",
      "Word8X32", "Word16X16", "Word32X8", "Word64X4",
      "Word8X64", "Word16X32", "Word32X16", "Word64X8",
      "FloatX4", "DoubleX2", "FloatX8", "DoubleX4", "FloatX16", "DoubleX8"
  };
  private record Shape(String element, int lanes, VecCarrier.Kind kind) {
    Rep rep() { return Rep.vec(lanes, element.toLowerCase(Locale.ROOT)); }
    int laneBytes() { return kind.elemBits / 8; }
    int bytes() { return lanes * laneBytes(); }
    String vector() { return element + "X" + lanes; }
    String name(int operation) {
      String verb = switch (operation % 3) {
        case 0 -> "index";
        case 1 -> "read";
        default -> "write";
      };
      return operation < 3 ? verb + vector() + "Array#"
          : verb + element + "ArrayAs" + vector() + "#";
    }
  }

  private static List<Shape> shapes() {
    List<Shape> out = new ArrayList<>();
    for (String vector : CATALOG) {
      int x = vector.lastIndexOf('X');
      String element = vector.substring(0, x);
      int lanes = Integer.parseInt(vector.substring(x + 1));
      String prefix = element.startsWith("Int") ? "I" + element.substring(3)
          : element.startsWith("Word") ? "W" + element.substring(4)
          : element.equals("Float") ? "F32" : "F64";
      out.add(new Shape(element, lanes, VecCarrier.Kind.valueOf(prefix + "x" + lanes)));
    }
    return List.copyOf(out);
  }

  private static void check(String name, boolean ok) {
    if (!ok) { throw new AssertionError(name); }
    checks++;
  }

  @FunctionalInterface private interface Action { void run() throws Throwable; }
  private static void expect(String name, Class<? extends Throwable> type, Action action) {
    try { action.run(); }
    catch (Throwable ex) {
      if (!type.isInstance(ex)) { throw new AssertionError(name + ": " + ex, ex); }
      checks++;
      return;
    }
    throw new AssertionError(name + ": expected " + type.getSimpleName());
  }

  private static Primops.Spec spec(Shape shape, int operation) {
    Primops.Emitter emitter = new VecByteArrayFamily().emitters().get(shape.name(operation));
    return switch (operation % 3) {
      case 0 -> new Primops.Spec(2, 1, List.of(Rep.UNLIFTED, Rep.INT),
          List.of(shape.rep()), emitter);
      case 1 -> new Primops.Spec(3, 2, List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID),
          List.of(Rep.VOID, shape.rep()), emitter);
      default -> new Primops.Spec(4, 1, List.of(Rep.UNLIFTED, Rep.INT, shape.rep(), Rep.VOID),
          List.of(Rep.VOID), emitter);
    };
  }

  private static void inspect(byte[] bytes, Shape shape, int operation) {
    check("verified " + shape.name(operation), ClassFile.of().verify(bytes).isEmpty());
    var elements = ClassFile.of().parse(bytes).methods().stream()
        .flatMap(m -> m.code().stream()).flatMap(c -> c.elementStream()).toList();
    var calls = elements.stream().filter(InvokeInstruction.class::isInstance)
        .map(InvokeInstruction.class::cast).toList();
    check("single helper " + shape.name(operation), calls.size() == 1);
    var call = calls.get(0);
    String read = "(Ljava/lang/Object;JLghcjvm/rts/VecCarrier$Kind;)Lghcjvm/rts/VecCarrier;";
    String write = "(Ljava/lang/Object;JLghcjvm/rts/VecCarrier;Lghcjvm/rts/VecCarrier$Kind;)V";
    check("exact helper descriptor " + shape.name(operation),
        call.opcode() == Opcode.INVOKESTATIC
            && call.method().owner().asInternalName().equals("ghcjvm/rts/VecByteArrayOps")
            && call.method().name().stringValue().equals(HELPERS[operation])
            && call.method().type().stringValue().equals(operation % 3 == 2 ? write : read));
    var fields = elements.stream().filter(FieldInstruction.class::isInstance)
        .map(FieldInstruction.class::cast).toList();
    check("constant kind " + shape.name(operation), fields.size() == 1
        && fields.get(0).opcode() == Opcode.GETSTATIC
        && fields.get(0).field().owner().asInternalName().equals("ghcjvm/rts/VecCarrier$Kind")
        && fields.get(0).field().name().stringValue().equals(shape.kind().name())
        && fields.get(0).field().type().stringValue().equals("Lghcjvm/rts/VecCarrier$Kind;"));
    var casts = elements.stream().filter(TypeCheckInstruction.class::isInstance)
        .map(TypeCheckInstruction.class::cast).toList();
    check("exact carrier cast " + shape.name(operation), operation % 3 == 2
        ? casts.size() == 1 && casts.get(0).opcode() == Opcode.CHECKCAST
            && casts.get(0).type().asInternalName().equals("ghcjvm/rts/VecCarrier")
        : casts.isEmpty());
  }

  /** Relocate inputs, erase old inputs, surround output with long decoys. */
  private static MethodHandle stub(Shape shape, int operation) throws Exception {
    boolean write = operation % 3 == 2;
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.VbaStub" + shape.vector() + operation);
    MethodTypeDesc type = write
        ? MethodTypeDesc.of(ConstantDescs.CD_long.arrayType(), ConstantDescs.CD_Object,
            ConstantDescs.CD_long, ConstantDescs.CD_Object)
        : MethodTypeDesc.of(ConstantDescs.CD_Object.arrayType(), ConstantDescs.CD_Object,
            ConstantDescs.CD_long);
    Primops.Spec spec = spec(shape, operation);
    check("State erasure " + shape.name(operation), spec.argSlots() == (write ? 3 : 2)
        && spec.resultSlots() == (write ? 0 : 1));
    byte[] bytes = ClassFile.of().build(cls, clb -> clb.withMethodBody("run", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          cb.aload(0); cb.astore(7);
          cb.lload(1); cb.lstore(9);
          if (write) { cb.aload(3); cb.astore(12); cb.aconst_null(); cb.astore(3); }
          cb.aconst_null(); cb.astore(0);
          cb.ldc(-123L); cb.lstore(1);
          cb.ldc(DECOY_A); cb.lstore(14);
          cb.ldc(DECOY_B); cb.lstore(16);
          spec.emitter().emit(cb, write ? new int[] {7, 9, 12} : new int[] {7, 9},
              write ? new int[0] : new int[] {20});
          if (write) {
            cb.iconst_2(); cb.newarray(java.lang.classfile.TypeKind.LONG);
            cb.dup(); cb.iconst_0(); cb.lload(14); cb.lastore();
            cb.dup(); cb.iconst_1(); cb.lload(16); cb.lastore();
          } else {
            cb.iconst_3(); cb.anewarray(ConstantDescs.CD_Object);
            cb.dup(); cb.iconst_0(); cb.aload(20); cb.aastore();
            // References adjacent to the result would mask accidental word stores;
            // store the two raw word sentinels in a long[] without boxing calls.
            cb.dup(); cb.iconst_1(); cb.iconst_2();
            cb.newarray(java.lang.classfile.TypeKind.LONG);
            cb.dup(); cb.iconst_0(); cb.lload(14); cb.lastore();
            cb.dup(); cb.iconst_1(); cb.lload(16); cb.lastore(); cb.aastore();
            cb.dup(); cb.iconst_2(); cb.aload(7); cb.aastore();
          }
          cb.areturn();
        }));
    inspect(bytes, shape, operation);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "run", write
        ? MethodType.methodType(long[].class, Object.class, long.class, Object.class)
        : MethodType.methodType(Object[].class, Object.class, long.class));
  }

  private static VecCarrier read(MethodHandle stub, Object array, long index) throws Throwable {
    Object[] result = (Object[]) stub.invokeExact(array, index);
    check("read result decoys", Arrays.equals((long[]) result[1], new long[] {DECOY_A, DECOY_B})
        && result[2] == array);
    return (VecCarrier) result[0];
  }

  private static void write(MethodHandle stub, Object array, long index, Object vector)
      throws Throwable {
    long[] result = (long[]) stub.invokeExact(array, index, vector);
    check("write result decoys", Arrays.equals(result, new long[] {DECOY_A, DECOY_B}));
  }

  /** Byte pattern independent of VecCarrier.canonical and the runtime codec. */
  private static byte[] pattern(int count) {
    byte[] bytes = new byte[count];
    for (int i = 0; i < count; i++) { bytes[i] = (byte) (i * 37 + 11); }
    return bytes;
  }

  private static ByteArray byteArray(byte[] bytes) {
    ByteArray array = new ByteArray(bytes.length);
    for (int i = 0; i < bytes.length; i++) { array.writeInt8(i, bytes[i]); }
    return array;
  }

  private static byte[] bytes(ByteArray array) {
    byte[] out = new byte[array.length()];
    for (int i = 0; i < out.length; i++) { out[i] = array.readInt8(i); }
    return out;
  }

  private static long modelLane(byte[] bytes, int offset, Shape shape, int lane) {
    int start = offset + lane * shape.laneBytes();
    long value = 0;
    // Multiplication by powers of 256, independently of helper shift/OR codec.
    for (int i = shape.laneBytes() - 1; i >= 0; i--) {
      value = value * 256 + Byte.toUnsignedInt(bytes[start + i]);
    }
    if (shape.element().startsWith("Int") && shape.laneBytes() < 8) {
      int width = shape.laneBytes() * 8;
      long sign = 1L << (width - 1);
      if ((value & sign) != 0) { value -= 1L << width; }
    }
    return value;
  }

  private static void laneModel(String tag, VecCarrier vector, byte[] source, int base, Shape shape) {
    check(tag + " exact kind", vector.kind() == shape.kind());
    for (int lane = 0; lane < shape.lanes(); lane++) {
      check(tag + " lane " + lane, vector.lane(lane) == modelLane(source, base, shape, lane));
    }
  }

  private static void family() throws Throwable {
    VecByteArrayFamily family = new VecByteArrayFamily();
    Set<String> expected = new HashSet<>();
    for (Shape shape : shapes()) {
      for (int operation = 0; operation < 6; operation++) { expected.add(shape.name(operation)); }
    }
    check("identity", family.id().equals("vecbytearray"));
    check("180 exact names", expected.size() == 180 && family.emitters().keySet().equals(expected));
    check("no handlers/control/parks", family.handlers().isEmpty()
        && family.codegenOwned().isEmpty() && family.controlEffects().isEmpty());
    check("no cross-element As names", !expected.contains("indexWord8ArrayAsFloatX4#"));
    for (Shape shape : shapes()) {
      MethodHandle[] stubs = new MethodHandle[6];
      for (int operation = 0; operation < 6; operation++) { stubs[operation] = stub(shape, operation); }
      byte[] source = pattern(shape.bytes() * 3);
      ByteArray array = byteArray(source);
      for (int operation : new int[] {0, 1, 3, 4}) {
        int base = operation < 3 ? shape.bytes() : shape.laneBytes();
        laneModel(shape.name(operation), read(stubs[operation], array, 1), source, base, shape);
        laneModel(shape.name(operation) + " frozen", read(stubs[operation], array.freeze(), 1),
            source, base, shape);
      }
      long[] raw = new long[shape.lanes()];
      for (int lane = 0; lane < raw.length; lane++) { raw[lane] = modelLane(source, 0, shape, lane); }
      VecCarrier value = VecCarrier.of(shape.kind(), raw);
      for (int operation : new int[] {2, 5}) {
        byte[] before = pattern(shape.bytes() * 3);
        ByteArray destination = byteArray(before);
        int base = operation == 2 ? shape.bytes() : shape.laneBytes();
        byte[] wanted = before.clone();
        System.arraycopy(source, 0, wanted, base, shape.bytes());
        write(stubs[operation], destination, 1, value);
        check(shape.name(operation) + " complete byte span", Arrays.equals(bytes(destination), wanted));
        byte[] saved = bytes(destination);
        expect(shape.name(operation) + " wrong Java carrier", ClassCastException.class,
            () -> write(stubs[operation], destination, 0, "not vector"));
        VecCarrier.Kind wrong = shape.kind() == VecCarrier.Kind.I8x16
            ? VecCarrier.Kind.W8x16 : VecCarrier.Kind.I8x16;
        expect(shape.name(operation) + " wrong kind", IllegalArgumentException.class,
            () -> write(stubs[operation], destination, 0, VecCarrier.broadcast(wrong, 9)));
        check(shape.name(operation) + " malformed stores preserve bytes",
            Arrays.equals(bytes(destination), saved));
      }
      for (int operation = 0; operation < 6; operation++) {
        final int op = operation;
        boolean write = op % 3 == 2;
        expect(shape.name(op) + " slot arity", IllegalArgumentException.class,
            () -> ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.BadVbaStub"),
                clb -> clb.withMethodBody("bad", MethodTypeDesc.of(ConstantDescs.CD_void),
                    ClassFile.ACC_STATIC, cb -> {
                      spec(shape, op).emitter().emit(cb,
                          new int[write ? 4 : 3], new int[write ? 0 : 1]);
                      cb.return_();
                    })));
      }
    }
    rawFloating();
    System.out.println("vec-bytearray-emit-checks " + checks);
  }

  /** Explicit signaling NaNs, payloads, signs and signed zero, without Java FP. */
  private static void rawFloating() throws Throwable {
    for (Shape shape : shapes().stream().filter(s -> s.kind().isFloat).toList()) {
      long[] special = shape.laneBytes() == 4
          ? new long[] {0x7f800001L, 0x80000000L, 0xffc12345L, 0L}
          : new long[] {0x7ff0000000000001L, 0x8000000000000000L,
              0xfff8123456789abcL, 0L};
      long[] lanes = new long[shape.lanes()];
      for (int i = 0; i < lanes.length; i++) { lanes[i] = special[i % special.length]; }
      VecCarrier value = VecCarrier.of(shape.kind(), lanes);
      ByteArray array = new ByteArray(shape.bytes() * 2);
      for (int operation : new int[] {2, 5}) {
        write(stub(shape, operation), array, 1, value);
        VecCarrier read = read(stub(shape, operation - 1), array, 1);
        check("raw FP " + shape.name(operation), Arrays.equals(read.lanes(), lanes));
      }
    }
  }

  private static String admit(String name, List<Rep> reps, List<Rep> results) {
    Ident top = new Ident("top", "binding", "u", "MVba", "v", "f", null, -1);
    List<Binder> params = new ArrayList<>();
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < reps.size(); i++) {
      Ident id = new Ident("p" + i, "binding", null, null, "v", "x" + i, null, i);
      params.add(new Binder(id, reps.get(i).isVoid() ? List.of() : List.of(reps.get(i)), false));
      args.add(new VarArg(id));
    }
    OpE body = new OpE(new Op("primop", name, null, null, null, null, null), args, results, null);
    Bind bind = new Bind(new Binder(top, List.of(Rep.LIFTED), true),
        new Closure("reentrant", "none", List.of(), params, body, results, false));
    Doc doc = new Doc("u", "MVba", List.of("vec"), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("MVba", doc)).admitBind(doc, bind).refusal();
  }

  private static List<Rep> results(Primops.Spec spec) {
    return spec.resultReps().stream().filter(r -> !r.isVoid()).toList();
  }

  private static Path fixture(Path root, String name) {
    Path relative = Path.of("jvm/compiler/test/ghcjvm/compiler/fixtures/vec-bytearray", name);
    return root.resolve(relative);
  }

  private static void fixtureChecks(Path root, boolean registered) throws Exception {
    Doc positive = Reader.read(Files.readAllBytes(fixture(root, "VbaPositive.jstg.json")));
    Set<String> seen = new HashSet<>();
    for (Item item : positive.bindings()) {
      for (Bind bind : ((BindGroup) item).binds()) {
        Closure closure = (Closure) bind.rhs();
        OpE operation = (OpE) closure.body();
        Shape shape = shapes().stream().filter(s -> {
          for (int op = 0; op < 6; op++) {
            if (s.name(op).equals(operation.op().name())) { return true; }
          }
          return false;
        }).findFirst().orElseThrow();
        int op = 0;
        while (!shape.name(op).equals(operation.op().name())) { op++; }
        Primops.Spec spec = spec(shape, op);
        check("fixture arity", operation.args().size() == spec.arity());
        check("fixture exact reps", closure.args().stream().flatMap(a -> a.reps().stream()).toList()
            .equals(spec.argReps().stream().filter(r -> !r.isVoid()).toList())
            && operation.resultReps().equals(results(spec))
            && closure.typeReps().equals(results(spec)));
        if (registered) {
          check("fixture admitted " + operation.op().name(),
              new Admission(Map.of("MVba", positive)).admitBind(positive, bind).refusal() == null);
        }
        seen.add(operation.op().name());
      }
    }
    check("fixture covers all 180", seen.equals(new VecByteArrayFamily().emitters().keySet()));
    for (String name : NEGATIVE_FIXTURES) {
      Doc doc = Reader.read(Files.readAllBytes(fixture(root, name)));
      for (Item item : doc.bindings()) {
        for (Bind bind : ((BindGroup) item).binds()) {
          check("fixture refused " + name,
              new Admission(Map.of("MVba", doc)).admitBind(doc, bind).refusal() != null);
        }
      }
    }
  }

  private static void refusals(Path root) throws Exception {
    for (Shape shape : shapes()) {
      for (int op = 0; op < 6; op++) {
        Primops.Spec spec = spec(shape, op);
        List<Rep> args = new ArrayList<>(spec.argReps());
        args.remove(args.size() - 1);
        check("missing arg " + shape.name(op), admit(shape.name(op), args, results(spec)) != null);
        args = new ArrayList<>(spec.argReps());
        args.set(0, Rep.INT);
        check("wrong array rep " + shape.name(op), admit(shape.name(op), args, results(spec)) != null);
        args = new ArrayList<>(spec.argReps());
        args.set(1, Rep.WORD);
        check("wrong index rep " + shape.name(op), admit(shape.name(op), args, results(spec)) != null);
        for (Rep wrong : List.of(Rep.INT, Rep.vec(shape.lanes(), "word8"),
            Rep.vec(shape.lanes() * 2, shape.element().toLowerCase(Locale.ROOT)),
            Rep.vec(3, shape.element().toLowerCase(Locale.ROOT)))) {
          if (wrong.equals(shape.rep())) { continue; }
          args = new ArrayList<>(spec.argReps());
          List<Rep> res = results(spec);
          if (op % 3 == 2) { args.set(2, wrong); } else { res = List.of(wrong); }
          check("wrong vector shape " + shape.name(op), admit(shape.name(op), args, res) != null);
        }
      }
    }
    fixtureChecks(root, false);
    System.out.println("vec-bytearray-refusals " + checks);
  }

  private static void registered(Path root) throws Exception {
    for (Shape shape : shapes()) {
      for (int op = 0; op < 6; op++) {
        Primops.Spec actual = Primops.spec(shape.name(op));
        Primops.Spec local = spec(shape, op);
        check("registered exact Spec " + shape.name(op), actual.arity() == local.arity()
            && actual.results() == local.results() && actual.argReps().equals(local.argReps())
            && actual.resultReps().equals(local.resultReps()));
        check("VEC physical reference " + shape.name(op), op % 3 == 2
            ? actual.argIsRef(2) : actual.resultIsRef(op % 3 == 1 ? 1 : 0));
        check("registered admission " + shape.name(op),
            admit(shape.name(op), actual.argReps(), results(actual)) == null);
      }
    }
    fixtureChecks(root, true);
    System.out.println("vec-bytearray-registered 180");
  }

  private static void haskell(Path program, Path modelOutput) throws Exception {
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jar = new JarFile(program.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        var entry = entries.nextElement();
        if (!entry.isDirectory()) {
          try (var stream = jar.getInputStream(entry)) { files.put(entry.getName(), stream.readAllBytes()); }
        }
      }
    }
    Info entry = new Linker(files).link("VecByteArrayEntry", "entry", 1, List.of("int"), List.of("int"));
    Set<Long> rows = new HashSet<>();
    for (String line : Files.readAllLines(modelOutput)) {
      String[] parts = line.split(" ");
      if (parts.length != 2) { throw new AssertionError("scalar model row " + line); }
      long index = Long.parseLong(parts[0]);
      long expected = Long.parseLong(parts[1]);
      check("model row range/unique", index >= 0 && index < 30 && rows.add(index));
      Fiber fiber = new Fiber(100_000, 1000, true);
      check("reserve STOP", fiber.reserve(0, 1));
      fiber.pushInfo(Stop.frame(1, 0));
      fiber.w[0] = index;
      fiber.next = entry;
      check("Haskell JVM completed", Dispatcher.run(fiber) == Abi.DONE);
      check("Haskell matches independent scalar byte model " + index, fiber.w[0] == expected);
      System.out.println(line);
    }
    check("complete 30 shape corpus", rows.size() == 30);
  }

  /** A captured native scalar model supplies every raw lane word, including FP. */
  private static void scalarBits(Path modelOutput) throws Throwable {
    int[] motif = {1, 0, 0, 0, 0, 0, 240, 127, 0, 0, 0, 0, 0, 0, 0, 128,
        1, 0, 128, 127, 0, 0, 0, 128, 69, 35, 193, 255, 0, 0, 0, 0,
        188, 154, 120, 86, 52, 18, 248, 255, 0, 0, 0, 0, 0, 0, 0, 128,
        0, 0, 0, 0, 0, 0, 0, 0};
    Set<String> seen = new HashSet<>();
    List<Shape> shapes = shapes();
    for (String line : Files.readAllLines(modelOutput)) {
      String[] parts = line.split(" ");
      int index = Integer.parseInt(parts[0]);
      check("scalar bits index", index >= 0 && index < shapes.size());
      Shape shape = shapes.get(index);
      check("scalar bits unique/view", seen.add(index + " " + parts[1])
          && (parts[1].equals("ordinary") || parts[1].equals("as")));
      check("scalar bits exact lane count", parts.length == shape.lanes() + 2);
      byte[] source = new byte[shape.bytes() * 3];
      for (int i = 0; i < source.length; i++) {
        int pos = i % 64;
        source[i] = (byte) (pos < motif.length ? motif[pos] : (i * 37 + index + 11) & 255);
      }
      VecCarrier actual = read(stub(shape, parts[1].equals("ordinary") ? 0 : 3),
          byteArray(source), 1);
      long mask = shape.kind().elemBits == 64 ? -1L : (1L << shape.kind().elemBits) - 1;
      for (int lane = 0; lane < shape.lanes(); lane++) {
        check("native scalar raw lane " + index + " " + parts[1] + " " + lane,
            (actual.lane(lane) & mask) == Long.parseUnsignedLong(parts[lane + 2]));
      }
    }
    check("all 60 scalar bits rows", seen.size() == 60);
    System.out.println("vec-bytearray-scalar-bits 60");
  }

  public static void main(String[] args) throws Throwable {
    if (args.length == 3 && args[0].equals("--haskell")) {
      haskell(Path.of(args[1]), Path.of(args[2])); return;
    }
    if (args.length == 2 && args[0].equals("--scalar-bits")) {
      scalarBits(Path.of(args[1])); return;
    }
    String mode = args.length == 0 ? "all" : args[0];
    Path fixtureRoot = Path.of(args.length > 1 ? args[1]
        : System.getProperty("ghcjvm.fixture.root", "."));
    switch (mode) {
      case "family" -> family();
      case "refusals" -> refusals(fixtureRoot);
      case "registered" -> registered(fixtureRoot);
      case "all" -> { family(); refusals(fixtureRoot); }
      default -> throw new IllegalArgumentException(
          "family|refusals|registered [repository-root]|--haskell program model-output");
    }
  }
}
