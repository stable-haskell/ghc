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
 * Focused S2 addrcopy slice check (Goal 0024 W5): the two {@code
 * copyAddrToAddr#} / {@code copyAddrToAddrNonOverlapping#} emitters over
 * the frozen entries {@code ghcjvm/rts/AddrCopyOps.copy} /
 * {@code copyNonOverlapping} with JVM descriptor {@code
 * (Ljava/lang/Object;Ljava/lang/Object;J)V}.
 *
 * <p>Modes (exact; anything else prints usage to stderr and exits 2):
 * {@code family} (default) pins the local Spec shapes {@code (4,1,
 * [ADDR,ADDR,INT,VOID],[VOID])} for both rows, pins every
 * arity/result-count/wrong-lane mutant as distinct from the pin (plus
 * {@code Spec} by-construction count guards), emits the production {@link
 * AddrCopyFamily} emitters into stubs with relocated slots and decoys,
 * classfile-verifies the stubs, pins exactly one {@code INVOKESTATIC
 * ghcjvm/rts/AddrCopyOps.copy/copyNonOverlapping(Object,Object,J)V} per
 * stub, and behaviorally probes both stubs through the new RTS entries
 * (forward/backward overlap, touching spans, cross-owner, STATIC incl
 * NUL, PURE refusal, STATIC-dst refusal, zero-len end-exact/past-end,
 * bounds, negative length, closed owners, wrong carriers). {@code
 * registered} proves the live {@code Primops.spec} shapes plus admission
 * (one positive and refusal plants per row); pre-wiring it fails on the
 * admission refusal / unknown primop, which is the failing-first red.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -Xverify:all -cp <classes> ghcjvm.compiler.AddrCopyCheck [family|registered]}.
 */
public final class AddrCopyCheck {
  private AddrCopyCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static final String COPY = "copyAddrToAddr#";
  private static final String COPY_NO = "copyAddrToAddrNonOverlapping#";

  private static final List<Rep> PIN_ARGS =
      List.of(Rep.ADDR, Rep.ADDR, Rep.INT, Rep.VOID);
  private static final List<Rep> PIN_RESULTS = List.of(Rep.VOID);

  private static void familyIdentity() {
    AddrCopyFamily family = new AddrCopyFamily();
    check("family-identity", family.id().equals("addrcopy"));
    check("family-2-emitters", family.emitters().keySet().equals(Set.of(COPY, COPY_NO)));
    check("family-no-dispatch", family.handlers().isEmpty()
        && family.codegenOwned().isEmpty() && family.controlEffects().isEmpty());
  }

  private static Primops.Spec localSpec(String name) {
    Primops.Emitter e = new AddrCopyFamily().emitters().get(name);
    if (e == null) {
      throw new AssertionError("missing emitter " + name);
    }
    return new Primops.Spec(4, 1, PIN_ARGS, PIN_RESULTS, e);
  }

  private static void specShape(String tag, String name) {
    Primops.Spec s = localSpec(name);
    check(tag + "-shape-arity-results", s.arity() == 4 && s.results() == 1);
    check(tag + "-shape-arg-reps", s.argReps().equals(PIN_ARGS));
    check(tag + "-shape-result-reps", s.resultReps().equals(PIN_RESULTS));
    check(tag + "-shape-slots", s.argSlots() == 3 && s.resultSlots() == 0);
    check(tag + "-shape-lanes", s.argIsRef(0) && s.argIsRef(1) && !s.argIsRef(2)
        && !s.argIsRef(3) && !s.resultIsRef(0));
  }

  private record Mutant(String tag, List<Rep> args, List<Rep> results) {}

  private static final List<Mutant> MUTANTS = List.of(
      new Mutant("short-args",
          List.of(Rep.ADDR, Rep.ADDR, Rep.INT), PIN_RESULTS),
      new Mutant("surplus-args",
          List.of(Rep.ADDR, Rep.ADDR, Rep.INT, Rep.VOID, Rep.INT), PIN_RESULTS),
      new Mutant("surplus-results",
          PIN_ARGS, List.of(Rep.VOID, Rep.INT)),
      new Mutant("missing-results",
          PIN_ARGS, List.of()),
      new Mutant("wrong-src",
          List.of(Rep.INT, Rep.ADDR, Rep.INT, Rep.VOID), PIN_RESULTS),
      new Mutant("wrong-dst",
          List.of(Rep.ADDR, Rep.INT, Rep.INT, Rep.VOID), PIN_RESULTS),
      new Mutant("wrong-len",
          List.of(Rep.ADDR, Rep.ADDR, Rep.WORD, Rep.VOID), PIN_RESULTS),
      new Mutant("wrong-result",
          PIN_ARGS, List.of(Rep.INT)));

  /** Every single-mutant shape must differ from the pin. */
  private static void shapeNegatives(String tag, String name) {
    Primops.Emitter e = new AddrCopyFamily().emitters().get(name);
    for (Mutant m : MUTANTS) {
      check(tag + "-neg-" + m.tag(),
          !m.args().equals(PIN_ARGS) || !m.results().equals(PIN_RESULTS));
    }
    // Count-skewed shapes are refused by Spec construction itself.
    for (Mutant m : MUTANTS) {
      if (m.args().size() == 4 && m.results().size() == 1) {
        continue;
      }
      try {
        new Primops.Spec(4, 1, m.args(), m.results(), e);
        throw new AssertionError("ctor admitted " + tag + " " + m.tag());
      } catch (IllegalArgumentException expected) {
        check(tag + "-ctor-" + m.tag(), true);
      }
    }
  }

  /** Emit a (ref, ref, long) -> void copy stub with relocated slots. */
  private static byte[] emitCopy(String tag, Primops.Spec spec) {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.AddrCopyStub" + tag);
    MethodTypeDesc type = MethodTypeDesc.of(ClassDesc.ofDescriptor("V"),
        ClassDesc.of("java.lang.Object"), ClassDesc.of("java.lang.Object"),
        ClassDesc.ofDescriptor("J"));
    byte[] bytes = ClassFile.of().build(cls, cb -> cb.withMethodBody("copy", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> {
          code.aload(0);
          code.astore(7);
          code.aload(1);
          code.astore(8);
          code.lload(2);
          code.lstore(9);
          code.aconst_null();
          code.astore(0);
          code.aconst_null();
          code.astore(1);
          code.lconst_0();
          code.lstore(2);
          spec.emitter().emit(code, new int[] {7, 8, 9}, new int[0]);
          code.return_();
        }));
    check(tag + "-verify", ClassFile.of().verify(bytes).isEmpty());
    return bytes;
  }

  /** The emitted stub must call exactly the frozen RTS entry, once. */
  private static void emitShape(String tag, byte[] bytes, String method) {
    ClassDesc cdObject = ClassDesc.of("java.lang.Object");
    MethodTypeDesc want = MethodTypeDesc.of(CD_void, cdObject, cdObject, CD_long);
    long hits = ClassFile.of().parse(bytes).methods().stream()
        .flatMap(m -> m.code().stream())
        .flatMap(code -> code.elementStream())
        .filter(el -> el instanceof InvokeInstruction invoke
            && invoke.opcode() == Opcode.INVOKESTATIC
            && invoke.method().owner().asInternalName().equals("ghcjvm/rts/AddrCopyOps")
            && invoke.method().name().stringValue().equals(method)
            && invoke.typeSymbol().equals(want))
        .count();
    check(tag + "-one-" + method + "-call", hits == 1);
  }

  private static byte[] segBytes(NativeSegment seg, int n) {
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = seg.getByte(i);
    }
    return out;
  }

  private static boolean bytesEqual(byte[] a, byte[] b) {
    if (a.length != b.length) {
      return false;
    }
    for (int i = 0; i < a.length; i++) {
      if (a[i] != b[i]) {
        return false;
      }
    }
    return true;
  }

  private static void expectCopy(String name, MethodHandle mh, Object src, Object dst, long len,
      Class<? extends Throwable> type) throws Throwable {
    try {
      mh.invokeExact(src, dst, len);
    } catch (Throwable t) {
      check(name, type.isInstance(t));
      return;
    }
    throw new AssertionError(name + ": admitted");
  }

  /**
   * Behavioral probe through the new RTS entry: overlap in both
   * directions, touching spans, cross-owner, STATIC incl NUL, PURE and
   * STATIC-dst refusals, zero-len end-exact/past-end, bounds, negative
   * length, closed owners, and wrong carriers.
   */
  private static void linkageProbe(String tag, byte[] bytes) throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(
        bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    MethodHandle mh = lookup.findStatic(lookup.lookupClass(), "copy",
        MethodType.methodType(void.class, Object.class, Object.class, long.class));
    try (NativeSegment seg = new NativeSegment(8)) {
      for (int i = 0; i < 8; i++) {
        seg.setByte(i, (byte) (i + 1));
      }
      Addr p = seg.addr(0);
      // Forward overlap (memmove): [1..8], p -> p+2 len 6 => [1,2,1,2,3,4,5,6].
      mh.invokeExact((Object) p, (Object) p.plus(2), 6L);
      check(tag + "-overlap-fwd",
          bytesEqual(segBytes(seg, 8), new byte[] {1, 2, 1, 2, 3, 4, 5, 6}));
      // Backward overlap: reset, p+2 -> p len 6 => [3,4,5,6,7,8,7,8].
      for (int i = 0; i < 8; i++) {
        seg.setByte(i, (byte) (i + 1));
      }
      mh.invokeExact((Object) p.plus(2), (Object) p, 6L);
      check(tag + "-overlap-bwd",
          bytesEqual(segBytes(seg, 8), new byte[] {3, 4, 5, 6, 7, 8, 7, 8}));
      // Touching spans: reset, p -> p+4 len 4 => [1,2,3,4,1,2,3,4].
      for (int i = 0; i < 8; i++) {
        seg.setByte(i, (byte) (i + 1));
      }
      mh.invokeExact((Object) p, (Object) p.plus(4), 4L);
      check(tag + "-touching",
          bytesEqual(segBytes(seg, 8), new byte[] {1, 2, 3, 4, 1, 2, 3, 4}));
      // Self copy is a no-op over identical bytes.
      mh.invokeExact((Object) p, (Object) p, 8L);
      check(tag + "-self",
          bytesEqual(segBytes(seg, 8), new byte[] {1, 2, 3, 4, 1, 2, 3, 4}));
      // Zero-len: in-span and end-exact bases are no-ops.
      mh.invokeExact((Object) p.plus(3), (Object) p.plus(5), 0L);
      mh.invokeExact((Object) p.plus(8), (Object) p.plus(8), 0L);
      check(tag + "-zero-len-noop",
          bytesEqual(segBytes(seg, 8), new byte[] {1, 2, 3, 4, 1, 2, 3, 4}));
      expectCopy(tag + "-zero-src-past-end", mh, p.plus(9), p, 0L,
          IndexOutOfBoundsException.class);
      expectCopy(tag + "-zero-dst-past-end", mh, p, p.plus(9), 0L,
          IndexOutOfBoundsException.class);
      expectCopy(tag + "-neg-len", mh, p, p, -1L, IndexOutOfBoundsException.class);
      expectCopy(tag + "-src-overrun", mh, p.plus(6), p, 4L,
          IndexOutOfBoundsException.class);
      expectCopy(tag + "-dst-overrun", mh, p, p.plus(6), 4L,
          IndexOutOfBoundsException.class);
      expectCopy(tag + "-pure-src", mh, Addr.pure(0), p, 1L, IllegalStateException.class);
      expectCopy(tag + "-pure-dst", mh, p, Addr.pure(0), 1L, IllegalStateException.class);
      Addr lit = Addr.staticBytes(new byte[] {97, 98});
      expectCopy(tag + "-static-dst", mh, p, lit, 1L, IllegalStateException.class);
      expectCopy(tag + "-wrong-src", mh, "nope", p, 1L, IllegalArgumentException.class);
      expectCopy(tag + "-wrong-dst", mh, p, "nope", 1L, IllegalArgumentException.class);
      // STATIC source incl NUL: "ab"# len 3 => [97,98,0].
      for (int i = 0; i < 8; i++) {
        seg.setByte(i, (byte) 0x5A);
      }
      mh.invokeExact((Object) lit, (Object) p, 3L);
      check(tag + "-static-nul",
          seg.getByte(0) == 97 && seg.getByte(1) == 98 && seg.getByte(2) == 0
              && seg.getByte(3) == (byte) 0x5A);
      // STATIC offsets: +1 len 2 => [98,0]; +2 len 1 => [0]; +2 len 0 noop.
      mh.invokeExact((Object) lit.plus(1), (Object) p.plus(4), 2L);
      check(tag + "-static-off", seg.getByte(4) == 98 && seg.getByte(5) == 0);
      mh.invokeExact((Object) lit.plus(2), (Object) p.plus(6), 1L);
      check(tag + "-static-nul-only", seg.getByte(6) == 0);
      mh.invokeExact((Object) lit.plus(2), (Object) p.plus(7), 0L);
      mh.invokeExact((Object) lit.plus(3), (Object) p.plus(7), 0L);
      check(tag + "-static-zero-end-exact", seg.getByte(7) == (byte) 0x5A);
      expectCopy(tag + "-static-overrun", mh, lit, p, 4L, IndexOutOfBoundsException.class);
      expectCopy(tag + "-static-off-overrun", mh, lit.plus(1), p, 3L,
          IndexOutOfBoundsException.class);
      expectCopy(tag + "-static-zero-past-end", mh, lit.plus(4), p, 0L,
          IndexOutOfBoundsException.class);
      expectCopy(tag + "-static-neg-base", mh, lit.plus(-1), p, 1L,
          IndexOutOfBoundsException.class);
    }
    // Cross-owner copy is lawful on both rows.
    try (NativeSegment a = new NativeSegment(4); NativeSegment b = new NativeSegment(4)) {
      for (int i = 0; i < 4; i++) {
        a.setByte(i, (byte) (10 * (i + 1)));
        b.setByte(i, (byte) 0);
      }
      mh.invokeExact((Object) a.addr(0), (Object) b.addr(0), 4L);
      check(tag + "-cross-owner",
          bytesEqual(segBytes(b, 4), new byte[] {10, 20, 30, 40})
              && bytesEqual(segBytes(a, 4), new byte[] {10, 20, 30, 40}));
    }
    // Closed owners refuse on both lanes.
    NativeSegment c = new NativeSegment(4);
    Addr src = c.addr(0);
    NativeSegment d = new NativeSegment(4);
    Addr dst = d.addr(0);
    c.close();
    expectCopy(tag + "-closed-src", mh, src, dst, 1L, IllegalStateException.class);
    d.close();
    expectCopy(tag + "-closed-dst", mh, src, dst, 1L, IllegalStateException.class);
    expectCopy(tag + "-closed-zero-len", mh, src, dst, 0L, IllegalStateException.class);
  }

  private static void familyMode() throws Throwable {
    familyIdentity();
    specShape("Copy", COPY);
    shapeNegatives("Copy", COPY);
    byte[] copyBytes = emitCopy("Copy", localSpec(COPY));
    emitShape("Copy", copyBytes, "copy");
    linkageProbe("Copy", copyBytes);
    specShape("CopyNo", COPY_NO);
    shapeNegatives("CopyNo", COPY_NO);
    byte[] noBytes = emitCopy("CopyNo", localSpec(COPY_NO));
    emitShape("CopyNo", noBytes, "copyNonOverlapping");
    linkageProbe("CopyNo", noBytes);
    System.out.println("addrcopy-checks " + checks);
  }

  /**
   * Admission probe over the full Spec arity (void positions are zero-width
   * binders with empty reps); the document lists non-void results only, per
   * the frontend void elision (Admission PR-3).
   */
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
    OpE body = new OpE(new Op("primop", name, null, null, null, null, null),
        args, docResults, null);
    Bind bind = new Bind(new Binder(f, List.of(Rep.INT), true),
        new Closure("reentrant", "none", List.of(), params, body, docResults, false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind);
  }

  private static void plant(String name, List<Rep> argReps, List<Rep> docResults, String tag) {
    Admission.Verdict v = admit(name, argReps, docResults);
    if (v.refusal() == null) {
      throw new AssertionError("plant admitted: " + name + " " + tag);
    }
    System.out.println("ok registered-plant-" + tag + "-" + name);
  }

  private static void registeredRow(String name) {
    // State-only: the document lists zero results (VOID State# elided, PR-3).
    List<Rep> docResults = List.of();
    // Admission first: on an unwired parent this refuses the unknown name
    // (failing-first red); the Spec pin below only runs once admitted.
    Admission.Verdict ok = admit(name, PIN_ARGS, docResults);
    if (ok.refusal() != null) {
      throw new AssertionError("positive admission refused: " + name
          + " (" + ok.refusal() + ")");
    }
    System.out.println("ok registered-admission-good-" + name);
    Primops.Spec s = Primops.spec(name);
    Primops.Spec local = localSpec(name);
    if (s.arity() != local.arity() || s.results() != local.results()
        || !s.argReps().equals(local.argReps())
        || !s.resultReps().equals(local.resultReps())) {
      throw new AssertionError("registered shape skew " + name);
    }
    System.out.println("ok registered-spec-pin-" + name);
    List<Rep> shortArgs = PIN_ARGS.subList(0, PIN_ARGS.size() - 1);
    plant(name, shortArgs, docResults, "short-arity");
    List<Rep> longArgs = new ArrayList<>(PIN_ARGS);
    longArgs.add(Rep.INT);
    plant(name, longArgs, docResults, "surplus-arity");
    plant(name, PIN_ARGS, List.of(Rep.INT), "surplus-result");
    plant(name, PIN_ARGS, List.of(Rep.INT, Rep.INT), "surplus-results");
    List<Rep> wrongSrc = new ArrayList<>(PIN_ARGS);
    wrongSrc.set(0, Rep.INT);
    plant(name, wrongSrc, docResults, "wrong-src");
    List<Rep> wrongDst = new ArrayList<>(PIN_ARGS);
    wrongDst.set(1, Rep.INT);
    plant(name, wrongDst, docResults, "wrong-dst");
    List<Rep> wrongLen = new ArrayList<>(PIN_ARGS);
    wrongLen.set(2, Rep.WORD);
    plant(name, wrongLen, docResults, "wrong-len");
  }

  private static void registeredMode() {
    registeredRow(COPY);
    registeredRow(COPY_NO);
    System.out.println("addrcopy-registered 2");
  }

  private static void haskell(Path program, Path nativeOutput) throws Exception {
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jar = new JarFile(program.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        var jarEntry = entries.nextElement();
        if (!jarEntry.isDirectory()) {
          try (var input = jar.getInputStream(jarEntry)) {
            files.put(jarEntry.getName(), input.readAllBytes());
          }
        }
      }
    }
    Linker linker = new Linker(files);
    Info entry = linker.link("AddrCopyEntry", "entry", 1, List.of("int"), List.of("int"));
    int count = 0;
    for (String line : Files.readAllLines(nativeOutput)) {
      String[] parts = line.split(" ");
      long arg = Long.parseLong(parts[0]);
      long expected = Long.parseLong(parts[1]);
      Fiber fiber = new Fiber(100_000, 1000, true);
      if (!fiber.reserve(0, 1)) {
        throw new AssertionError("cannot reserve STOP frame");
      }
      fiber.pushInfo(Stop.frame(1, 0));
      fiber.w[0] = arg;
      fiber.next = entry;
      if (Dispatcher.run(fiber) != Abi.DONE) {
        throw new AssertionError("Haskell execution failed: " + line);
      }
      if (fiber.w[0] != expected) {
        throw new AssertionError("native/JVM mismatch: " + line + " got " + fiber.w[0]);
      }
      count++;
      // Identical output is earned only after every JVM result slot matches.
      System.out.println(line);
    }
    if (count != 12) {
      throw new AssertionError("incomplete native corpus: " + count);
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
      System.err.println("usage: AddrCopyCheck [family|registered]");
      System.exit(2);
    }
  }
}
