// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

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
import ghcjvm.rts.Addr;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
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
import java.util.Set;
import java.util.jar.JarFile;

/**
 * Focused bulk-fill slice check (Goal 0024 B1, F-N1-narrow): the single
 * {@code setAddrRange#} emitter over the frozen integrated entry
 * {@code ghcjvm/rts/Addr.setRange(JJ)V}.
 *
 * <p>Modes (exact; anything else prints usage to stderr and exits 2):
 * {@code family} (default) pins the local Spec shape {@code (4,1,
 * [ADDR,INT,INT,VOID],[VOID])}, pins every arity/result-count/wrong-lane
 * mutant as distinct from the pin (plus {@code Spec} by-construction
 * count guards), emits the production {@link BulkFamily} emitter into a
 * stub with relocated slots and decoys, classfile-verifies the stub,
 * pins exactly one {@code INVOKEVIRTUAL ghcjvm/rts/Addr.setRange(JJ)V}
 * in the emitted code, and behaviorally linkage-probes the stub through
 * the integrated RTS entry (native-segment fill, low-8, zero-len noop,
 * neg-len/overrun/pure refusals). {@code registered} proves the live
 * {@code Primops.spec} shape plus admission (one positive, seven refusal
 * plants); pre-wiring it fails on the admission refusal / unknown
 * primop, which is the failing-first red. {@code --haskell
 * <program.jar> <native.out>} runs the 14 closed-entry arms in-process
 * against the native oracle (reg_suite haskell-diff).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <classes> ghcjvm.compiler.BulkFillCheck [family|registered]}.
 */
public final class BulkFillCheck {
  private BulkFillCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static final String NAME = "setAddrRange#";

  private static final List<Rep> PIN_ARGS =
      List.of(Rep.ADDR, Rep.INT, Rep.INT, Rep.VOID);
  private static final List<Rep> PIN_RESULTS = List.of(Rep.VOID);

  private static void familyIdentity() {
    BulkFamily family = new BulkFamily();
    check("family-identity", family.id().equals("bulk"));
    check("family-1-emitter", family.emitters().keySet().equals(Set.of(NAME)));
    check("family-no-dispatch", family.handlers().isEmpty()
        && family.codegenOwned().isEmpty() && family.controlEffects().isEmpty());
  }

  private static Primops.Spec localSpec() {
    Primops.Emitter e = new BulkFamily().emitters().get(NAME);
    if (e == null) {
      throw new AssertionError("missing emitter " + NAME);
    }
    return new Primops.Spec(4, 1, PIN_ARGS, PIN_RESULTS, e);
  }

  private static void specShape() {
    Primops.Spec s = localSpec();
    check("shape-arity-results", s.arity() == 4 && s.results() == 1);
    check("shape-arg-reps", s.argReps().equals(PIN_ARGS));
    check("shape-result-reps", s.resultReps().equals(PIN_RESULTS));
    check("shape-slots", s.argSlots() == 3 && s.resultSlots() == 0);
    check("shape-lanes", s.argIsRef(0) && !s.argIsRef(1) && !s.argIsRef(2)
        && !s.argIsRef(3) && !s.resultIsRef(0));
  }

  private record Mutant(String tag, List<Rep> args, List<Rep> results) {}

  private static final List<Mutant> MUTANTS = List.of(
      new Mutant("short-args",
          List.of(Rep.ADDR, Rep.INT, Rep.INT), PIN_RESULTS),
      new Mutant("surplus-args",
          List.of(Rep.ADDR, Rep.INT, Rep.INT, Rep.VOID, Rep.INT), PIN_RESULTS),
      new Mutant("surplus-results",
          PIN_ARGS, List.of(Rep.VOID, Rep.INT)),
      new Mutant("missing-results",
          PIN_ARGS, List.of()),
      new Mutant("wrong-dst",
          List.of(Rep.INT, Rep.INT, Rep.INT, Rep.VOID), PIN_RESULTS),
      new Mutant("wrong-len",
          List.of(Rep.ADDR, Rep.WORD, Rep.INT, Rep.VOID), PIN_RESULTS),
      new Mutant("wrong-byte",
          List.of(Rep.ADDR, Rep.INT, Rep.WORD, Rep.VOID), PIN_RESULTS),
      new Mutant("wrong-result",
          PIN_ARGS, List.of(Rep.INT)));

  /** Every single-mutant shape must differ from the pin. */
  private static void shapeNegatives() {
    Primops.Emitter e = new BulkFamily().emitters().get(NAME);
    for (Mutant m : MUTANTS) {
      check("neg-" + m.tag(),
          !m.args().equals(PIN_ARGS) || !m.results().equals(PIN_RESULTS));
    }
    // Count-skewed shapes are refused by Spec construction itself.
    for (Mutant m : MUTANTS) {
      if (m.args().size() == 4 && m.results().size() == 1) {
        continue;
      }
      try {
        new Primops.Spec(4, 1, m.args(), m.results(), e);
        throw new AssertionError("ctor admitted " + m.tag());
      } catch (IllegalArgumentException expected) {
        check("ctor-" + m.tag(), true);
      }
    }
  }

  /** Emit a (ref, long, long) -> void fill stub with relocated slots. */
  private static byte[] emitFill(String tag, Primops.Spec spec) {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.BulkFillStub" + tag);
    MethodTypeDesc type = MethodTypeDesc.of(ClassDesc.ofDescriptor("V"),
        ClassDesc.of("java.lang.Object"), ClassDesc.ofDescriptor("J"),
        ClassDesc.ofDescriptor("J"));
    byte[] bytes = ClassFile.of().build(cls, cb -> cb.withMethodBody("fill", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> {
          code.aload(0);
          code.astore(7);
          code.lload(1);
          code.lstore(9);
          code.lload(3);
          code.lstore(13);
          code.aconst_null();
          code.astore(0);
          code.lconst_0();
          code.lstore(1);
          code.lconst_0();
          code.lstore(3);
          spec.emitter().emit(code, new int[] {7, 9, 13}, new int[0]);
          code.return_();
        }));
    check(tag + "-verify", ClassFile.of().verify(bytes).isEmpty());
    return bytes;
  }

  /** The emitted stub must call exactly the frozen RTS entry, once. */
  private static void emitShape(String tag, byte[] bytes) {
    MethodTypeDesc want = MethodTypeDesc.of(CD_void, CD_long, CD_long);
    long hits = ClassFile.of().parse(bytes).methods().stream()
        .flatMap(m -> m.code().stream())
        .flatMap(code -> code.elementStream())
        .filter(el -> el instanceof InvokeInstruction invoke
            && invoke.opcode() == Opcode.INVOKEVIRTUAL
            && invoke.method().owner().asInternalName().equals("ghcjvm/rts/Addr")
            && invoke.method().name().stringValue().equals("setRange")
            && invoke.typeSymbol().equals(want))
        .count();
    check(tag + "-one-setRange-call", hits == 1);
  }

  /**
   * Behavioral probe through the integrated RTS entry (the
   * not-yet-integrated NoSuchMethod premise retired at integration):
   * the verified stub fills a NATIVE segment range, honors low-8-bit
   * and zero-len rules, and refuses negative/overrun/pure shapes.
   */
  private static void linkageProbe(String tag, byte[] bytes) throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(
        bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    MethodHandle mh = lookup.findStatic(lookup.lookupClass(), "fill",
        MethodType.methodType(void.class, Object.class, long.class, long.class));
    try (NativeSegment seg = new NativeSegment(16)) {
      mh.invokeExact((Object) seg.addr(0), 16L, 0x41L);
      boolean all = true;
      for (int i = 0; i < 16; i++) {
        all &= seg.getByte(i) == (byte) 0x41;
      }
      check(tag + "-fills-range", all);
      mh.invokeExact((Object) seg.addr(4), 4L, 0x1ABL);
      check(tag + "-low8", seg.getByte(4) == (byte) 0xAB && seg.getByte(3) == (byte) 0x41);
      mh.invokeExact((Object) seg.addr(16), 0L, 0xFFL);
      check(tag + "-zero-len-noop", seg.getByte(15) == (byte) 0x41);
      expectFill(tag + "-neg-len", mh, seg.addr(0), -1L, 0L, IndexOutOfBoundsException.class);
      expectFill(tag + "-overrun", mh, seg.addr(0), 17L, 0L, IndexOutOfBoundsException.class);
      expectFill(tag + "-pure-refused", mh, Addr.pure(0), 8L, 0x41L, IllegalStateException.class);
    }
  }

  private static void expectFill(String name, MethodHandle mh, Object dst, long len, long value,
      Class<? extends Throwable> type) throws Throwable {
    try {
      mh.invokeExact(dst, len, value);
    } catch (Throwable t) {
      check(name, type.isInstance(t));
      return;
    }
    throw new AssertionError(name + ": admitted");
  }

  private static void familyMode() throws Throwable {
    familyIdentity();
    specShape();
    shapeNegatives();
    byte[] bytes = emitFill("Fill", localSpec());
    emitShape("Fill", bytes);
    linkageProbe("Fill", bytes);
    System.out.println("bulk-checks " + checks);
  }

  /**
   * Admission probe over the full Spec arity (void positions are zero-width
   * binders with empty reps); the document lists non-void results only, per
   * the frontend void elision (Admission PR-3).
   */
  private static Admission.Verdict admit(List<Rep> argReps, List<Rep> docResults) {
    List<Binder> params = new ArrayList<>();
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < argReps.size(); i++) {
      Ident v = new Ident("v" + i, "id", "u", null, "value", "v" + i, null, i);
      Rep rep = argReps.get(i);
      params.add(new Binder(v, rep.isVoid() ? List.of() : List.of(rep), false));
      args.add(new VarArg(v));
    }
    Ident f = new Ident("f", "id", "u", "M", "value", "f", null, 0);
    OpE body = new OpE(new Op("primop", NAME, null, null, null, null, null),
        args, docResults, null);
    Bind bind = new Bind(new Binder(f, List.of(Rep.INT), true),
        new Closure("reentrant", "none", List.of(), params, body, docResults, false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind);
  }

  private static void plant(List<Rep> argReps, List<Rep> docResults, String tag) {
    Admission.Verdict v = admit(argReps, docResults);
    if (v.refusal() == null) {
      throw new AssertionError("plant admitted: " + tag);
    }
    System.out.println("ok registered-plant-" + tag);
  }

  private static void registeredMode() {
    // State-only: the document lists zero results (VOID State# elided, PR-3).
    List<Rep> docResults = List.of();
    // Admission first: on an unwired parent this refuses the unknown name
    // (failing-first red); the Spec pin below only runs once admitted.
    Admission.Verdict ok = admit(PIN_ARGS, docResults);
    if (ok.refusal() != null) {
      throw new AssertionError("positive admission refused: " + NAME
          + " (" + ok.refusal() + ")");
    }
    System.out.println("ok registered-admission-good");
    Primops.Spec s = Primops.spec(NAME);
    Primops.Spec local = localSpec();
    if (s.arity() != local.arity() || s.results() != local.results()
        || !s.argReps().equals(local.argReps())
        || !s.resultReps().equals(local.resultReps())) {
      throw new AssertionError("registered shape skew " + NAME);
    }
    System.out.println("ok registered-spec-pin");
    List<Rep> shortArgs = PIN_ARGS.subList(0, PIN_ARGS.size() - 1);
    plant(shortArgs, docResults, "short-arity");
    List<Rep> longArgs = new ArrayList<>(PIN_ARGS);
    longArgs.add(Rep.INT);
    plant(longArgs, docResults, "surplus-arity");
    plant(PIN_ARGS, List.of(Rep.INT), "surplus-result");
    plant(PIN_ARGS, List.of(Rep.INT, Rep.INT), "surplus-results");
    List<Rep> wrongDst = new ArrayList<>(PIN_ARGS);
    wrongDst.set(0, Rep.INT);
    plant(wrongDst, docResults, "wrong-dst");
    List<Rep> wrongLen = new ArrayList<>(PIN_ARGS);
    wrongLen.set(1, Rep.WORD);
    plant(wrongLen, docResults, "wrong-len");
    List<Rep> wrongByte = new ArrayList<>(PIN_ARGS);
    wrongByte.set(2, Rep.WORD);
    plant(wrongByte, docResults, "wrong-byte");
    System.out.println("bulk-registered 1");
  }

  private static void require(boolean ok, String message) {
    if (!ok) throw new AssertionError(message);
  }

  /**
   * Execute the actual frontend/compiler fixture (reg_suite haskell-diff).
   * Runs the 14 closed-entry arms in-process, compares each against the
   * native oracle parsed from the native output file (native is the oracle;
   * Java only parses the format), and reprints the lines byte-exact
   * (ArrayViewCheck precedent).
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
    Info entry = linker.link("BulkEntry", "entry", 1, List.of("int"), List.of("int"));
    List<String> lines = Files.readAllLines(nativeOutput);
    require(lines.size() == 14, "native corpus has " + lines.size() + " lines, expected 14");
    long[] want = new long[14];
    for (int i = 0; i < 14; i++) {
      String[] parts = lines.get(i).trim().split(" ");
      require(parts.length == 2, "native line shape: " + lines.get(i));
      require(Integer.parseInt(parts[0]) == i, "native line index: " + lines.get(i));
      want[i] = Long.parseLong(parts[1]);
    }
    for (int index = 0; index < 14; index++) {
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
    for (int i = 0; i < 14; i++) {
      System.out.println(i + " " + want[i]);
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length == 3 && args[0].equals("--haskell")) {
      haskell(Path.of(args[1]), Path.of(args[2]));
      return;
    }
    String mode = args.length == 0 ? "family" : args.length == 1 ? args[0] : null;
    if ("family".equals(mode)) {
      familyMode();
    } else if ("registered".equals(mode)) {
      registeredMode();
    } else {
      System.err.println("usage: BulkFillCheck [family|registered] | --haskell <program.jar> <native.out>");
      System.exit(2);
    }
  }
}
