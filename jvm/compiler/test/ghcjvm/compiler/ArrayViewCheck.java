// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Rep;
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
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.MutVar;
import ghcjvm.rts.HsArray;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.Map;
import java.util.jar.JarFile;

/** Focused classfile and runtime checks for array clone/thaw view primops. */
public final class ArrayViewCheck {
  private ArrayViewCheck() {}

  private record ViewOp(String name, int arity, List<Rep> args, List<Rep> results,
      boolean mutableResult, boolean alias) {}

  private static final ArrayFamily FAMILY = new ArrayFamily();
  private static final List<ViewOp> OPS = List.of(
      new ViewOp("cloneArray#", 3, List.of(Rep.UNLIFTED, Rep.INT, Rep.INT),
          List.of(Rep.UNLIFTED), false, false),
      new ViewOp("cloneSmallArray#", 3, List.of(Rep.UNLIFTED, Rep.INT, Rep.INT),
          List.of(Rep.UNLIFTED), false, false),
      new ViewOp("thawArray#", 4, List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
          List.of(Rep.VOID, Rep.UNLIFTED), true, false),
      new ViewOp("thawSmallArray#", 4, List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
          List.of(Rep.VOID, Rep.UNLIFTED), true, false),
      new ViewOp("unsafeThawArray#", 2, List.of(Rep.UNLIFTED, Rep.VOID),
          List.of(Rep.VOID, Rep.UNLIFTED), true, true),
      new ViewOp("unsafeThawSmallArray#", 2, List.of(Rep.UNLIFTED, Rep.VOID),
          List.of(Rep.VOID, Rep.UNLIFTED), true, true));

  private static void require(boolean ok, String message) {
    if (!ok) throw new AssertionError(message);
  }

  private static Admission.Verdict admit(String name, List<Rep> argReps,
      List<Rep> docResults) {
    List<Binder> params = new ArrayList<>();
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < argReps.size(); i++) {
      Ident id = new Ident("v" + i, "id", "u", null, "value", "v" + i, null, i);
      Rep rep = argReps.get(i);
      params.add(new Binder(id, rep.isVoid() ? List.of() : List.of(rep), false));
      args.add(new VarArg(id));
    }
    Ident f = new Ident("f", "id", "u", "M", "value", "f", null, 0);
    OpE body = new OpE(new Op("primop", name, null, null, null, null, null),
        args, docResults, null);
    Bind bind = new Bind(new Binder(f, List.of(Rep.INT), true),
        new Closure("reentrant", "none", List.of(), params, body, docResults, false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind);
  }

  private static void checkRegisteredShape(ViewOp op) {
    List<Rep> docResults = List.of(Rep.UNLIFTED); // State# result is VOID and absent here.
    Admission.Verdict positive = admit(op.name(), op.args(), docResults);
    require(positive.refusal() == null, "registered admission refused: " + op.name()
        + " (" + positive.refusal() + ")");
    Primops.Spec spec = Primops.spec(op.name());
    require(spec.arity() == op.arity() && spec.results() == op.results().size()
        && spec.argReps().equals(op.args()) && spec.resultReps().equals(op.results()),
        "wrong registered Spec: " + op.name());
    require(spec.argSlots() == (op.name().startsWith("clone") ? 3
            : op.name().startsWith("thaw") ? 3 : 1)
        && spec.resultSlots() == 1, "wrong non-VOID slot width: " + op.name());
    require(admit(op.name(), op.args().subList(0, op.args().size() - 1), docResults)
            .refusal() != null, "short arity admitted: " + op.name());
    List<Rep> tooMany = new ArrayList<>(op.args());
    tooMany.add(Rep.INT);
    require(admit(op.name(), tooMany, docResults).refusal() != null,
        "surplus arity admitted: " + op.name());
    require(admit(op.name(), op.args(), List.of()).refusal() != null,
        "missing result admitted: " + op.name());
    require(admit(op.name(), op.args(), List.of(Rep.UNLIFTED, Rep.UNLIFTED)).refusal() != null,
        "surplus result admitted: " + op.name());
    List<Rep> wrongCarrier = new ArrayList<>(op.args());
    wrongCarrier.set(0, Rep.INT);
    require(admit(op.name(), wrongCarrier, docResults).refusal() != null,
        "wrong carrier representation admitted: " + op.name());
    require(admit(op.name(), op.args(), List.of(Rep.INT)).refusal() != null,
        "wrong result representation admitted: " + op.name());
  }

  private static Primops.Emitter emitter(ViewOp op, boolean registered) {
    Primops.Emitter emitter = registered
        ? Primops.spec(op.name()).emitter() : FAMILY.emitters().get(op.name());
    require(emitter != null, "missing emitter: " + op.name());
    return emitter;
  }

  private static java.lang.invoke.MethodHandle emit(ViewOp op, boolean registered)
      throws Throwable {
    Primops.Emitter emitter = emitter(op, registered);
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.ArrayViewStub");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_Object,
        ConstantDescs.CD_Object, ConstantDescs.CD_long, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          int[] args = op.alias() ? new int[] {0} : new int[] {0, 1, 3};
          emitter.emit(cb, args, new int[] {5});
          cb.aload(5);
          cb.areturn();
        }));
    require(ClassFile.of().verify(bytes).isEmpty(), "class verification failed: " + op.name());
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(Object.class, Object.class, long.class, long.class));
  }

  private static HsArray source() {
    HsArray src = new HsArray(4);
    src.write(0, "zero");
    src.write(1, new Thunk(MutVar.AtomicApply.APP_INFO,
        new long[0], new Object[] {new Object(), new Object()}));
    src.write(2, "two");
    src.write(3, "three");
    return src.unsafeFreeze();
  }

  private static int check(ViewOp op, boolean registered) throws Throwable {
    java.lang.invoke.MethodHandle handle = emit(op, registered);
    int checks = 0;
    int[][] ranges = op.alias()
        ? new int[][] {{0, 4}}
        : new int[][] {{0, 0}, {0, 4}, {1, 2}, {4, 0}};
    for (int[] range : ranges) {
      HsArray src = source();
      Object[] before = new Object[src.length()];
      for (int i = 0; i < before.length; i++) before[i] = src.read(i);
      Object raw = (Object) handle.invokeExact(
          (Object) src, (long) range[0], (long) range[1]);
      HsArray got = (HsArray) raw;
      require(got.length() == range[1], op.name() + " length at " + range[0]);
      require(got.isFrozen() == !op.mutableResult(), op.name() + " frozen metadata");
      for (int i = 0; i < range[1]; i++) {
        require(got.read(i) == before[range[0] + i], op.name() + " shallow element " + i);
      }
      require(((Thunk) src.read(1)).stateAcquire() == Thunk.UNEVALUATED,
          op.name() + " forced an array element while copying");
      if (op.alias()) {
        require(got == src, op.name() + " must preserve closure identity");
        got.write(0, "changed");
        require(src.read(0).equals("changed"), op.name() + " alias mutation");
      } else {
        require(got != src, op.name() + " must allocate independent array");
        if (range[1] > 0) {
          got.write(0, "changed");
          require(src.read(range[0]) == before[range[0]], op.name() + " copy independence");
        }
      }
      checks++;
    }
    if (!op.alias()) {
      HsArray src = source();
      try {
        Object ignored = (Object) handle.invokeExact((Object) src, -1L, 1L);
        throw new AssertionError(op.name() + " accepted negative offset");
      } catch (IndexOutOfBoundsException expected) {
        checks++;
      }
      try {
        Object ignored = (Object) handle.invokeExact((Object) src, 3L, 2L);
        throw new AssertionError(op.name() + " accepted overrun");
      } catch (IndexOutOfBoundsException expected) {
        checks++;
      }
    }
    // The UNEVALUATED Thunk identity above is preserved through each view.
    checks += 1;
    return checks;
  }

  /**
   * Execute the actual frontend/compiler fixture (reg_suite haskell-diff).
   * Runs the 6 closed-entry arms in-process, compares each against the
   * native tuple parsed from the native output file (native is the oracle;
   * Java only parses the format), and reprints the tuple line byte-exact.
   * This is the durable regression for the pure-unlifted-case ENTER fault
   * (Codegen bindAndDispatch no-enter guard): arms 0/3 faulted pre-fix.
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
    Info entry = linker.link("ArrayViewExec", "entry", 1, List.of("int"), List.of("int"));
    List<String> expected = Files.readAllLines(nativeOutput);
    require(expected.size() == 1, "native corpus has " + expected.size() + " lines, expected 1");
    String tuple = expected.get(0).trim();
    require(tuple.startsWith("arrayView ("), "native line shape: " + tuple);
    String[] parts = tuple.substring("arrayView (".length(), tuple.length() - 1).split(",");
    require(parts.length == 6, "native tuple has " + parts.length + " values, expected 6");
    long[] want = new long[6];
    for (int i = 0; i < 6; i++) {
      want[i] = Long.parseLong(parts[i].trim());
    }
    for (int index = 0; index < 6; index++) {
      Fiber fiber = new Fiber(100_000, 1000, true);
      require(fiber.reserve(0, 1), "cannot reserve STOP frame");
      fiber.pushInfo(Stop.frame(1, 0));
      fiber.w[0] = index;
      fiber.next = entry;
      require(Dispatcher.run(fiber) == Abi.DONE, "compiled Haskell execution " + index);
      require(fiber.faultMessage() == null, "compiled Haskell fault " + index);
      require(fiber.w[0] == want[index],
          "native/JVM mismatch at " + index + ": expected=" + want[index] + " actual=" + fiber.w[0]);
    }
    System.out.println(tuple);
  }

  public static void main(String[] args) throws Throwable {
    if (args.length == 3 && args[0].equals("--haskell")) {
      haskell(Path.of(args[1]), Path.of(args[2]));
      return;
    }
    boolean registered;
    if (args.length == 0) registered = false;
    else if (args.length == 1 && args[0].equals("--registered")) registered = true;
    else {
      System.err.println("usage: ArrayViewCheck [--registered] | --haskell <program.jar> <native.out>");
      System.exit(2);
      return;
    }
    int total = 0;
    for (ViewOp op : OPS) {
      if (registered) checkRegisteredShape(op);
      total += check(op, registered);
      System.out.println("ok " + op.name() + (registered ? " registered" : " direct"));
    }
    System.out.println("PASS cases=" + total);
  }
}
