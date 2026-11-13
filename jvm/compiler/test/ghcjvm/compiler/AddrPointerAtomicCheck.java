// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;

import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Addr;
import ghcjvm.rts.NativeSegment;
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
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Focused Addr-pointer-atomic slice check: the 2 {@code
 * atomicCasAddrAddr#} / {@code atomicExchangeAddrAddr#} emitters over the
 * frozen {@link ghcjvm.rts.AddrPointerAtomicOps} entries.
 *
 * <p>Modes: {@code family} (default) pins the production {@link
 * AddrPointerAtomicFamily} emitters through local Specs (frozen shapes
 * from {@code primops/vendor/primops.txt.pp}, not live registration) with
 * relocated slots and decoys, verifies each stub, pins the single helper
 * call (owner/name/descriptor, slot order, result stores), and runs
 * behavioral probes through the REAL entries. {@code registered} proves
 * live {@code Primops.spec} shapes (post-coordinator wiring; fails on the
 * parent with {@code IllegalArgumentException}, which is the failing-first
 * red).
 *
 * <p>Registered-cell roundtrips need the package-private install API, so
 * they live in {@code ghcjvm.rts.AddrPointerAtomicCheck} (same underlying
 * methods this check pins the emitters to); behavior here covers
 * everything reachable without registration: zero-cell null witnesses,
 * unregistered/stale refusals, CAS win/lose/order on zero cells, and
 * fail-closed lane negatives. Read-only and lifted-cell negatives need
 * package-private RTS setup and likewise live in the RTS check.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -Xverify:all -cp <classes> ghcjvm.compiler.AddrPointerAtomicCheck [family|registered]}.
 */
public final class AddrPointerAtomicCheck {
  private AddrPointerAtomicCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static final Set<String> NAMES = Set.of(
      "atomicCasAddrAddr#", "atomicExchangeAddrAddr#");

  private static final Map<String, String> METHODS = Map.of(
      "atomicCasAddrAddr#", "casAddr",
      "atomicExchangeAddrAddr#", "exchangeAddr");

  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");

  private static void familyIdentity() {
    AddrPointerAtomicFamily family = new AddrPointerAtomicFamily();
    check("family-identity", family.id().equals("addrpointeratomic"));
    check("family-2-emitters", family.emitters().keySet().equals(NAMES));
    check("family-no-dispatch", family.handlers().isEmpty()
        && family.codegenOwned().isEmpty() && family.controlEffects().isEmpty());
  }

  private static Primops.Spec localSpec(String name) {
    AddrPointerAtomicFamily family = new AddrPointerAtomicFamily();
    Primops.Emitter e = family.emitters().get(name);
    if (e == null) {
      throw new AssertionError("missing emitter " + name);
    }
    return switch (name) {
      case "atomicExchangeAddrAddr#" -> new Primops.Spec(3, 2,
          List.of(Rep.ADDR, Rep.ADDR, Rep.VOID), List.of(Rep.VOID, Rep.ADDR), e);
      case "atomicCasAddrAddr#" -> new Primops.Spec(4, 2,
          List.of(Rep.ADDR, Rep.ADDR, Rep.ADDR, Rep.VOID),
          List.of(Rep.VOID, Rep.ADDR), e);
      default -> throw new AssertionError("unexpected " + name);
    };
  }

  private static void specShapes() {
    for (String name : NAMES) {
      Primops.Spec s = localSpec(name);
      boolean ok = switch (name) {
        case "atomicExchangeAddrAddr#" -> s.arity() == 3 && s.results() == 2
            && s.argSlots() == 2 && s.resultSlots() == 1;
        default -> s.arity() == 4 && s.results() == 2
            && s.argSlots() == 3 && s.resultSlots() == 1;
      };
      check("shape-" + name, ok);
      boolean reps = s.argReps().get(0).equals(Rep.ADDR)
          && s.argReps().get(s.argReps().size() - 1).equals(Rep.VOID)
          && s.resultReps().equals(List.of(Rep.VOID, Rep.ADDR))
          && s.argReps().stream().filter(r -> r.equals(Rep.ADDR)).count()
              == (name.equals("atomicExchangeAddrAddr#") ? 2 : 3);
      check("reps-" + name, reps);
    }
  }

  private static MethodTypeDesc expectedCall(String name) {
    return switch (name) {
      case "atomicExchangeAddrAddr#" -> MethodTypeDesc.of(CD_ADDR, CD_ADDR, CD_ADDR);
      default -> MethodTypeDesc.of(CD_ADDR, CD_ADDR, CD_ADDR, CD_ADDR);
    };
  }

  private static void inspectCall(String name, byte[] bytes, List<Integer> argSlots,
      List<Integer> resultSlots, List<Integer> scaffoldStores) {
    List<Instruction> code = ClassFile.of().parse(bytes).methods().stream()
        .flatMap(method -> method.code().stream())
        .flatMap(body -> body.elementStream())
        .filter(element -> element instanceof Instruction)
        .map(element -> (Instruction) element).toList();
    List<InvokeInstruction> calls = code.stream()
        .filter(element -> element instanceof InvokeInstruction)
        .map(element -> (InvokeInstruction) element).toList();
    // A duplicated-call mutant emits != 1 helper call and dies here.
    check("callpins-" + name + "-single", calls.size() == 1);
    InvokeInstruction call = calls.getFirst();
    check("callpins-" + name + "-target",
        call.opcode() == Opcode.INVOKESTATIC
            && call.method().owner().asInternalName().equals("ghcjvm/rts/AddrPointerAtomicOps")
            && call.method().name().stringValue().equals(METHODS.get(name))
            && call.typeSymbol().equals(expectedCall(name)));
    int callIndex = code.indexOf(call);
    // Pre-call stores must be exactly the scaffolding relocation/decoy
    // sequence: any emitter store before the call (a result-store-first
    // mutant) adds an entry and dies here.
    List<Integer> preStores = code.subList(0, callIndex).stream()
        .filter(element -> element instanceof StoreInstruction)
        .map(element -> ((StoreInstruction) element).slot()).toList();
    check("callpins-" + name + "-scaffold-stores", preStores.equals(scaffoldStores));
    // Loads after the last scaffolding store must be exactly the declared
    // arg slots in order: a mutant loading a poisoned original slot or
    // swapping CAS operands dies here.
    int lastStore = -1;
    for (int i = 0; i < callIndex; i++) {
      if (code.get(i) instanceof StoreInstruction) {
        lastStore = i;
      }
    }
    List<Integer> loaded = code.subList(lastStore + 1, callIndex).stream()
        .filter(element -> element instanceof LoadInstruction)
        .map(element -> ((LoadInstruction) element).slot()).toList();
    check("callpins-" + name + "-slot-order", loaded.equals(argSlots));
    List<Integer> stored = code.subList(callIndex + 1, code.size()).stream()
        .filter(element -> element instanceof StoreInstruction)
        .map(element -> ((StoreInstruction) element).slot()).toList();
    check("callpins-" + name + "-result-store", stored.equals(resultSlots));
  }

  /** Emit a (ref, ref) -> ref exchange stub with relocated slots and decoys. */
  private static MethodHandle emitXchg(String tag, Primops.Spec spec) throws Exception {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.AddrPointerAtomicXchgStub" + tag);
    MethodTypeDesc type = MethodTypeDesc.of(CD_Object, CD_Object, CD_Object);
    byte[] bytes = ClassFile.of().build(cls, clb ->
        clb.withMethodBody("xchg", type, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          cb.aload(0);
          cb.astore(4);
          cb.aload(1);
          cb.astore(5);
          cb.aconst_null();
          cb.astore(0);
          cb.aconst_null();
          cb.astore(1);
          cb.aconst_null();
          cb.astore(7);
          spec.emitter().emit(cb, new int[] {4, 5}, new int[] {7});
          cb.aload(7);
          cb.areturn();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new AssertionError("verify failed " + tag);
    }
    check("verify-" + tag, true);
    inspectCall("atomicExchangeAddrAddr#", bytes, List.of(4, 5), List.of(7),
        List.of(4, 5, 0, 1, 7));
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "xchg",
        MethodType.methodType(Object.class, Object.class, Object.class));
  }

  /** Emit a (ref, ref, ref) -> ref CAS stub with relocated slots and decoys. */
  private static MethodHandle emitCas(String tag, Primops.Spec spec) throws Exception {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.AddrPointerAtomicCasStub" + tag);
    MethodTypeDesc type =
        MethodTypeDesc.of(CD_Object, CD_Object, CD_Object, CD_Object);
    byte[] bytes = ClassFile.of().build(cls, clb ->
        clb.withMethodBody("cas", type, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          cb.aload(0);
          cb.astore(6);
          cb.aload(1);
          cb.astore(8);
          cb.aload(2);
          cb.astore(11);
          cb.aconst_null();
          cb.astore(0);
          cb.aconst_null();
          cb.astore(1);
          cb.aconst_null();
          cb.astore(2);
          cb.aconst_null();
          cb.astore(14);
          spec.emitter().emit(cb, new int[] {6, 8, 11}, new int[] {14});
          cb.aload(14);
          cb.areturn();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new AssertionError("verify failed " + tag);
    }
    check("verify-" + tag, true);
    inspectCall("atomicCasAddrAddr#", bytes, List.of(6, 8, 11), List.of(14),
        List.of(6, 8, 11, 0, 1, 2, 14));
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "cas",
        MethodType.methodType(Object.class, Object.class, Object.class, Object.class));
  }

  private static Addr xchg(MethodHandle mh, Addr base, Addr v) throws Throwable {
    // Object-typed temp: a direct (Addr) cast would retarget the
    // signature-polymorphic invokeExact site to an Addr return.
    Object out = mh.invokeExact((Object) base, (Object) v);
    return (Addr) out;
  }

  private static Addr cas(MethodHandle mh, Addr base, Addr expect, Addr update)
      throws Throwable {
    Object out = mh.invokeExact((Object) base, (Object) expect, (Object) update);
    return (Addr) out;
  }

  private interface ThrowingAction {
    void run() throws Throwable;
  }

  private static void refuses(String name, ThrowingAction action,
      Class<? extends Throwable> type) {
    try {
      action.run();
      throw new AssertionError(name + " admitted");
    } catch (Throwable failure) {
      if (!type.isInstance(failure)) {
        throw new AssertionError(name, failure);
      }
      checks++;
      System.out.println("ok " + name);
    }
  }

  private static void refusesMsg(String name, ThrowingAction action,
      Class<? extends Throwable> type, String fragment) {
    try {
      action.run();
      throw new AssertionError(name + " admitted");
    } catch (Throwable failure) {
      if (!type.isInstance(failure)
          || failure.getMessage() == null
          || !failure.getMessage().contains(fragment)) {
        throw new AssertionError(name, failure);
      }
      checks++;
      System.out.println("ok " + name);
    }
  }

  private static boolean isNull(Addr a) {
    return a.profile() == Addr.Profile.PURE && a.token == 0;
  }

  private static void exchangeGroup() throws Throwable {
    MethodHandle xg = emitXchg("Xchg", localSpec("atomicExchangeAddrAddr#"));
    // Zero cell, no registration: witness is null, update word lands.
    try (NativeSegment seg = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      Addr base = seg.addr(0);
      Addr prior = xchg(xg, base, t1.addr(0));
      check("xchg-zero-prior-null", isNull(prior));
      check("xchg-zero-cell-now-update", seg.getLong(0) == t1.baseAddress());
    }
    // Exchange-to-null on a zero cell: witness null, cell stays zero.
    try (NativeSegment seg = new NativeSegment(8)) {
      Addr base = seg.addr(0);
      check("xchg-null-roundtrip",
          isNull(xchg(xg, base, Addr.nullAddr())) && seg.getLong(0) == 0L);
    }
    // Chained exchange post-W5PTR-repair: the first exchange publishes t1's
    // ownership record, so the second exchange's witness decodes to the t1
    // prior (no throw), the cell holds W2, and a typed readback observes t2.
    try (NativeSegment seg = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8);
        NativeSegment t2 = new NativeSegment(8)) {
      Addr base = seg.addr(0);
      xchg(xg, base, t1.addr(0));
      Addr prior = xchg(xg, base, t2.addr(0));
      check("xchg-chain-prior-t1",
          prior.profile() == Addr.Profile.NATIVE && prior.token == 0 && prior.owner == t1);
      check("xchg-chain-cell-now-t2", seg.getLong(0) == t2.baseAddress());
      Addr back = base.readAddrOff(0);
      check("xchg-chain-readback-t2",
          back.profile() == Addr.Profile.NATIVE && back.token == 0 && back.owner == t2);
    }
  }

  private static void casGroup() throws Throwable {
    MethodHandle cs = emitCas("Cas", localSpec("atomicCasAddrAddr#"));
    // Win on a zero cell: witness null, update word lands.
    try (NativeSegment seg = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      Addr base = seg.addr(0);
      Addr win = cas(cs, base, Addr.nullAddr(), t1.addr(0));
      check("cas-win-witness-null", isNull(win));
      check("cas-win-cell-now-update", seg.getLong(0) == t1.baseAddress());
    }
    // Operand-order mutant kill on a zero cell: swapped (expect, update)
    // loses with a null witness and stores nothing; the ordered CAS wins.
    try (NativeSegment seg = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      Addr base = seg.addr(0);
      Addr lose = cas(cs, base, t1.addr(0), Addr.nullAddr());
      check("mutant-cas-order-loses", isNull(lose) && seg.getLong(0) == 0L);
      Addr win = cas(cs, base, Addr.nullAddr(), t1.addr(0));
      check("mutant-cas-order-wins", isNull(win) && seg.getLong(0) == t1.baseAddress());
    }
    // Pure-nonzero expectation never matches zero; witness decodes (null).
    try (NativeSegment seg = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      Addr base = seg.addr(0);
      Addr lose = cas(cs, base, Addr.pure(5), t1.addr(0));
      check("cas-pure-expect-loses", isNull(lose) && seg.getLong(0) == 0L);
    }
  }

  private static void refusalGroup() throws Throwable {
    MethodHandle xg = emitXchg("XchgNeg", localSpec("atomicExchangeAddrAddr#"));
    MethodHandle cs = emitCas("CasNeg", localSpec("atomicCasAddrAddr#"));
    try (NativeSegment seg = new NativeSegment(16);
        NativeSegment t1 = new NativeSegment(8)) {
      Addr good = t1.addr(0);
      Addr base = seg.addr(0);
      // Unregistered nonzero word: witness decode refuses (no invented carrier).
      seg.setLong(0, 0x0102030405060708L);
      refusesMsg("neg-xchg-unregistered", () -> xchg(xg, base, good),
          IllegalStateException.class, "unregistered pointer cell");
      seg.setLong(0, 0x0102030405060708L);
      refusesMsg("neg-cas-unregistered", () -> cas(cs, base, Addr.nullAddr(), good),
          IllegalStateException.class, "stale or unregistered pointer word");
      check("neg-cas-loss-no-store", seg.getLong(0) == 0x0102030405060708L);
      seg.setLong(0, 0L);
      // Lane and profile negatives through the emitted stubs.
      refusesMsg("neg-pure-base", () -> xchg(xg, Addr.pure(0), good),
          IllegalStateException.class, "wrong-profile");
      refusesMsg("neg-static-base", () -> xchg(xg, Addr.staticBytes(new byte[8]), good),
          IllegalStateException.class, "static Addr#");
      refuses("neg-unaligned", () -> xchg(xg, seg.addr(1), good),
          IndexOutOfBoundsException.class);
      refuses("neg-out-of-span", () -> xchg(xg, seg.addr(16), good),
          IndexOutOfBoundsException.class);
      refusesMsg("neg-null-value", () -> xchg(xg, base, null),
          IllegalStateException.class, "null value Addr");
      refusesMsg("neg-null-base", () -> xchg(xg, null, good),
          IllegalStateException.class, "null Addr");
      refusesMsg("neg-null-expected", () -> cas(cs, base, null, good),
          IllegalStateException.class, "null expected Addr");
      refusesMsg("neg-static-value", () -> xchg(xg, base, Addr.staticBytes(new byte[8])),
          IllegalStateException.class, "static Addr#");
    }
    // Closed base owner refuses (no escape past close).
    NativeSegment doomed = new NativeSegment(8);
    Addr doomedAddr = doomed.addr(0);
    doomed.close();
    try (NativeSegment t1 = new NativeSegment(8)) {
      refuses("neg-closed-base", () -> xchg(xg, doomedAddr, t1.addr(0)),
          IllegalStateException.class);
    }
  }

  private static void familyMode() throws Throwable {
    familyIdentity();
    specShapes();
    exchangeGroup();
    casGroup();
    refusalGroup();
    System.out.println("addrpointeratomic-checks " + checks);
  }

  private static void registeredMode() {
    // Post-coordinator wiring: both Specs registered with frozen shapes.
    // Pre-wiring this throws IllegalArgumentException("unsupported primop …")
    // on the first name, which is the failing-first red.
    for (String name : NAMES.stream().sorted().toList()) {
      Primops.Spec s = Primops.spec(name);
      Primops.Spec local = localSpec(name);
      if (s.arity() != local.arity() || s.results() != local.results()
          || !s.argReps().equals(local.argReps())
          || !s.resultReps().equals(local.resultReps())) {
        throw new AssertionError("registered shape skew " + name);
      }
      System.out.println("ok registered-" + name);
    }
    System.out.println("addrpointeratomic-registered 2");
  }

  public static void main(String[] args) throws Throwable {
    String mode = args.length == 0 ? "family" : args[0];
    if (mode.equals("family")) {
      familyMode();
    } else if (mode.equals("registered")) {
      registeredMode();
    } else {
      throw new IllegalArgumentException("unknown mode " + mode);
    }
  }
}
