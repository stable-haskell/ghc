// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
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
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.jar.JarFile;

/**
 * Focused OffAddr word-atomic slice check (Goal 0024 W6): the 9
 * atomic/read/write/CAS/exchange/fetch emitters over the frozen
 * {@code Addr} word-atomic entries.
 *
 * <p>Modes: {@code family} (default) pins the production {@link
 * OffAddrAtomicFamily} emitters through local Specs (frozen shapes from
 * {@code primops/vendor/primops.txt.pp}, not live registration) with
 * relocated slots and decoys, verifies each stub, pins the single
 * helper call (owner/name/descriptor, slot order, result stores), and
 * runs behavioral probes through the REAL {@code Addr} entries: CAS
 * win/lose, exchange, add/sub wrap, and/or/xor witnesses, plus
 * unaligned/short-span/pure/static/closed refusals. {@code registered}
 * proves live {@code Primops.spec} shapes (post-coordinator wiring;
 * fails on the parent with {@code IllegalArgumentException}, which is
 * the failing-first red).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -Xverify:all -cp <classes> ghcjvm.compiler.OffAddrAtomicCheck [family|registered]}.
 */
public final class OffAddrAtomicCheck {
  private OffAddrAtomicCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static final Set<String> NAMES = Set.of(
      "atomicReadWordAddr#", "atomicWriteWordAddr#", "atomicCasWordAddr#",
      "atomicExchangeWordAddr#", "fetchAddWordAddr#", "fetchSubWordAddr#",
      "fetchAndWordAddr#", "fetchOrWordAddr#", "fetchXorWordAddr#");

  private static final Map<String, String> METHODS = Map.of(
      "atomicReadWordAddr#", "atomicReadWord",
      "atomicWriteWordAddr#", "atomicWriteWord",
      "atomicCasWordAddr#", "casWord",
      "atomicExchangeWordAddr#", "exchangeWord",
      "fetchAddWordAddr#", "fetchAddWord",
      "fetchSubWordAddr#", "fetchSubWord",
      "fetchAndWordAddr#", "fetchAndWord",
      "fetchOrWordAddr#", "fetchOrWord",
      "fetchXorWordAddr#", "fetchXorWord");

  private static void familyIdentity() {
    OffAddrAtomicFamily family = new OffAddrAtomicFamily();
    check("family-identity", family.id().equals("offaddratomic"));
    check("family-9-emitters", family.emitters().keySet().equals(NAMES));
    check("family-no-dispatch", family.handlers().isEmpty()
        && family.codegenOwned().isEmpty() && family.controlEffects().isEmpty());
  }

  private static Primops.Spec localSpec(String name) {
    OffAddrAtomicFamily family = new OffAddrAtomicFamily();
    Primops.Emitter e = family.emitters().get(name);
    if (e == null) {
      throw new AssertionError("missing emitter " + name);
    }
    return switch (name) {
      case "atomicReadWordAddr#" -> new Primops.Spec(2, 2,
          List.of(Rep.ADDR, Rep.VOID), List.of(Rep.VOID, Rep.WORD), e);
      case "atomicWriteWordAddr#" -> new Primops.Spec(3, 1,
          List.of(Rep.ADDR, Rep.WORD, Rep.VOID), List.of(Rep.VOID), e);
      case "atomicCasWordAddr#" -> new Primops.Spec(4, 2,
          List.of(Rep.ADDR, Rep.WORD, Rep.WORD, Rep.VOID),
          List.of(Rep.VOID, Rep.WORD), e);
      case "atomicExchangeWordAddr#", "fetchAddWordAddr#", "fetchSubWordAddr#",
          "fetchAndWordAddr#", "fetchOrWordAddr#", "fetchXorWordAddr#" ->
          new Primops.Spec(3, 2,
              List.of(Rep.ADDR, Rep.WORD, Rep.VOID),
              List.of(Rep.VOID, Rep.WORD), e);
      default -> throw new AssertionError("unexpected " + name);
    };
  }

  private static void specShapes() {
    for (String name : NAMES) {
      Primops.Spec s = localSpec(name);
      boolean ok = switch (name) {
        case "atomicReadWordAddr#" -> s.arity() == 2 && s.results() == 2
            && s.argSlots() == 1 && s.resultSlots() == 1;
        case "atomicWriteWordAddr#" -> s.arity() == 3 && s.results() == 1
            && s.argSlots() == 2 && s.resultSlots() == 0;
        case "atomicCasWordAddr#" -> s.arity() == 4 && s.results() == 2
            && s.argSlots() == 3 && s.resultSlots() == 1;
        default -> s.arity() == 3 && s.results() == 2
            && s.argSlots() == 2 && s.resultSlots() == 1;
      };
      check("shape-" + name, ok);
      // Spec pin: exact representation vectors from primops.txt.pp.
      boolean reps = s.argReps().get(0).equals(Rep.ADDR)
          && s.argReps().get(s.argReps().size() - 1).equals(Rep.VOID)
          && (s.resultReps().size() == 1
              ? s.resultReps().get(0).equals(Rep.VOID)
              : s.resultReps().equals(List.of(Rep.VOID, Rep.WORD)));
      check("reps-" + name, reps);
    }
  }

  private static MethodTypeDesc expectedCall(String name) {
    return switch (name) {
      case "atomicReadWordAddr#" -> MethodTypeDesc.of(CD_long);
      case "atomicWriteWordAddr#" -> MethodTypeDesc.of(CD_void, CD_long);
      case "atomicCasWordAddr#" -> MethodTypeDesc.of(CD_long, CD_long, CD_long);
      default -> MethodTypeDesc.of(CD_long, CD_long);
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
        call.opcode() == Opcode.INVOKEVIRTUAL
            && call.method().owner().asInternalName().equals("ghcjvm/rts/Addr")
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
    // arg slots in order: a mutant loading a poisoned original slot (0/1/3)
    // or swapping CAS operands dies here.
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

  /** Emit a (ref) -> long read stub with relocated slots and decoys. */
  private static MethodHandle emitRead(String tag, String name, Primops.Spec spec)
      throws Exception {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.OffAddrAtomicReadStub" + tag);
    MethodTypeDesc type = MethodTypeDesc.of(CD_long, CD_Object);
    byte[] bytes = ClassFile.of().build(cls, clb ->
        clb.withMethodBody("rd", type, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          cb.aload(0);
          cb.astore(4);
          cb.aconst_null();
          cb.astore(0);
          cb.ldc(0xDEADBEEFCAFEL);
          cb.lstore(10);
          spec.emitter().emit(cb, new int[] {4}, new int[] {10});
          cb.lload(10);
          cb.lreturn();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new AssertionError("verify failed " + tag);
    }
    check("verify-" + tag, true);
    inspectCall(name, bytes, List.of(4), List.of(10), List.of(4, 0, 10));
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "rd",
        MethodType.methodType(long.class, Object.class));
  }

  /** Emit a (ref, long) -> void write stub with relocated slots and decoys. */
  private static MethodHandle emitWrite(String tag, Primops.Spec spec) throws Exception {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.OffAddrAtomicWriteStub" + tag);
    MethodTypeDesc type = MethodTypeDesc.of(CD_void, CD_Object, CD_long);
    byte[] bytes = ClassFile.of().build(cls, cb -> cb.withMethodBody("wr", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> {
          code.aload(0);
          code.astore(7);
          code.lload(1);
          code.lstore(9);
          code.aconst_null();
          code.astore(0);
          code.lconst_0();
          code.lstore(1);
          spec.emitter().emit(code, new int[] {7, 9}, new int[0]);
          code.return_();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new AssertionError("verify failed " + tag);
    }
    check("verify-" + tag, true);
    inspectCall("atomicWriteWordAddr#", bytes, List.of(7, 9), List.of(),
        List.of(7, 9, 0, 1));
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(
        bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    return lookup.findStatic(lookup.lookupClass(), "wr",
        MethodType.methodType(void.class, Object.class, long.class));
  }

  /** Emit a (ref, long) -> long RMW stub with relocated slots and decoys. */
  private static MethodHandle emitRmw(String tag, String name, Primops.Spec spec)
      throws Exception {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.OffAddrAtomicRmwStub" + tag);
    MethodTypeDesc type = MethodTypeDesc.of(CD_long, CD_Object, CD_long);
    byte[] bytes = ClassFile.of().build(cls, clb ->
        clb.withMethodBody("rmw", type, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          cb.aload(0);
          cb.astore(4);
          cb.lload(1);
          cb.lstore(6);
          cb.aconst_null();
          cb.astore(0);
          cb.ldc(-777L);
          cb.lstore(1);
          cb.ldc(0x123456789ABCDEF0L);
          cb.lstore(10);
          spec.emitter().emit(cb, new int[] {4, 6}, new int[] {10});
          cb.lload(10);
          cb.lreturn();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new AssertionError("verify failed " + tag);
    }
    check("verify-" + tag, true);
    inspectCall(name, bytes, List.of(4, 6), List.of(10), List.of(4, 6, 0, 1, 10));
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "rmw",
        MethodType.methodType(long.class, Object.class, long.class));
  }

  /** Emit a (ref, long, long) -> long CAS stub with relocated slots and decoys. */
  private static MethodHandle emitCas(String tag, Primops.Spec spec) throws Exception {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.OffAddrAtomicCasStub" + tag);
    MethodTypeDesc type = MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long);
    byte[] bytes = ClassFile.of().build(cls, clb ->
        clb.withMethodBody("cas", type, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          cb.aload(0);
          cb.astore(6);
          cb.lload(1);
          cb.lstore(8);
          cb.lload(3);
          cb.lstore(11);
          cb.aconst_null();
          cb.astore(0);
          cb.lconst_0();
          cb.lstore(1);
          cb.lconst_0();
          cb.lstore(3);
          cb.ldc(0x0BADF00DDEADL);
          cb.lstore(14);
          spec.emitter().emit(cb, new int[] {6, 8, 11}, new int[] {14});
          cb.lload(14);
          cb.lreturn();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new AssertionError("verify failed " + tag);
    }
    check("verify-" + tag, true);
    inspectCall("atomicCasWordAddr#", bytes, List.of(6, 8, 11), List.of(14),
        List.of(6, 8, 11, 0, 1, 3, 14));
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "cas",
        MethodType.methodType(long.class, Object.class, long.class, long.class));
  }

  private static long read(MethodHandle mh, Addr addr) throws Throwable {
    return (long) mh.invokeExact((Object) addr);
  }

  private static void write(MethodHandle mh, Addr addr, long v) throws Throwable {
    mh.invokeExact((Object) addr, v);
  }

  private static long rmw(MethodHandle mh, Addr addr, long v) throws Throwable {
    return (long) mh.invokeExact((Object) addr, v);
  }

  private static long cas(MethodHandle mh, Addr addr, long expect, long update)
      throws Throwable {
    return (long) mh.invokeExact((Object) addr, expect, update);
  }

  private static void readWriteGroup() throws Throwable {
    MethodHandle rd = emitRead("Read", "atomicReadWordAddr#", localSpec("atomicReadWordAddr#"));
    MethodHandle wr = emitWrite("Write", localSpec("atomicWriteWordAddr#"));
    try (NativeSegment seg = new NativeSegment(16)) {
      Addr base = seg.addr(0);
      Addr lane8 = seg.addr(8);
      long[] vectors = {0L, 1L, -1L, 42L, Long.MAX_VALUE, Long.MIN_VALUE,
        0x0102030405060708L, 0x8000000000000000L, 0xFFFFFFFFFFFFFFFFL};
      for (long v : vectors) {
        write(wr, base, v);
        check("rw-roundtrip-" + Long.toHexString(v), read(rd, base) == v);
      }
      // Lanes are independent 8-byte cells (LE layout, no cross-talk).
      write(wr, base, 0x0102030405060708L);
      write(wr, lane8, 0x1112131415161718L);
      check("rw-lane0", read(rd, base) == 0x0102030405060708L);
      check("rw-lane8", read(rd, lane8) == 0x1112131415161718L);
      check("rw-le-bytes", seg.getByte(0) == (byte) 0x08
          && seg.getByte(7) == (byte) 0x01
          && seg.getByte(8) == (byte) 0x18 && seg.getByte(15) == (byte) 0x11);
      // Second aligned lane inside one segment.
      write(wr, lane8, -1L);
      check("rw-lane8-rw", read(rd, lane8) == -1L && read(rd, base) == 0x0102030405060708L);
    }
  }

  private static void casGroup() throws Throwable {
    MethodHandle rd = emitRead("ReadCas", "atomicReadWordAddr#", localSpec("atomicReadWordAddr#"));
    MethodHandle wr = emitWrite("WriteCas", localSpec("atomicWriteWordAddr#"));
    MethodHandle cs = emitCas("Cas", localSpec("atomicCasWordAddr#"));
    try (NativeSegment seg = new NativeSegment(16)) {
      Addr base = seg.addr(0);
      // Win: witness is the old word, cell moves to the update.
      write(wr, base, 41L);
      long win = cas(cs, base, 41L, 17L);
      check("cas-win-witness", win == 41L);
      check("cas-win-value", read(rd, base) == 17L);
      // Lose: witness is the current word, cell unchanged.
      long lose = cas(cs, base, 99L, 18L);
      check("cas-lose-witness", lose == 17L);
      check("cas-lose-value", read(rd, base) == 17L);
      // Operand-order mutant kill: swapped (expect, update) must lose.
      // Current is 17; cas(expect=18, update=17) loses and returns 17,
      // while the swapped mutant cas(expect=17, update=18) would win.
      long order = cas(cs, base, 18L, 17L);
      check("mutant-cas-order-loses", order == 17L && read(rd, base) == 17L);
      long orderWin = cas(cs, base, 17L, 18L);
      check("mutant-cas-order-wins", orderWin == 17L && read(rd, base) == 18L);
      // Bit-pattern edges: all-ones and sign-bit CAS.
      write(wr, base, -1L);
      check("cas-ones", cas(cs, base, -1L, Long.MIN_VALUE) == -1L
          && read(rd, base) == Long.MIN_VALUE);
      check("cas-min-lose", cas(cs, base, Long.MAX_VALUE, 0L) == Long.MIN_VALUE
          && read(rd, base) == Long.MIN_VALUE);
    }
  }

  private static void exchangeGroup() throws Throwable {
    MethodHandle rd = emitRead("ReadXchg", "atomicReadWordAddr#", localSpec("atomicReadWordAddr#"));
    MethodHandle wr = emitWrite("WriteXchg", localSpec("atomicWriteWordAddr#"));
    MethodHandle xg = emitRmw("Xchg", "atomicExchangeWordAddr#",
        localSpec("atomicExchangeWordAddr#"));
    try (NativeSegment seg = new NativeSegment(16)) {
      Addr base = seg.addr(0);
      write(wr, base, 5L);
      long old = rmw(xg, base, 9L);
      check("xchg-old", old == 5L);
      check("xchg-new", read(rd, base) == 9L);
      // Back-to-back exchanges thread the prior value.
      check("xchg-chain", rmw(xg, base, -1L) == 9L && read(rd, base) == -1L);
      check("xchg-chain2", rmw(xg, base, Long.MIN_VALUE) == -1L
          && read(rd, base) == Long.MIN_VALUE);
    }
  }

  private static void fetchArithGroup() throws Throwable {
    MethodHandle rd = emitRead("ReadArith", "atomicReadWordAddr#", localSpec("atomicReadWordAddr#"));
    MethodHandle wr = emitWrite("WriteArith", localSpec("atomicWriteWordAddr#"));
    MethodHandle add = emitRmw("Add", "fetchAddWordAddr#", localSpec("fetchAddWordAddr#"));
    MethodHandle sub = emitRmw("Sub", "fetchSubWordAddr#", localSpec("fetchSubWordAddr#"));
    try (NativeSegment seg = new NativeSegment(16)) {
      Addr base = seg.addr(0);
      // Plain add/sub return the prior word.
      write(wr, base, 10L);
      check("add-old", rmw(add, base, 5L) == 10L);
      check("add-new", read(rd, base) == 15L);
      check("sub-old", rmw(sub, base, 5L) == 15L);
      check("sub-new", read(rd, base) == 10L);
      // Add-vs-sub mutant kill: the final value distinguishes the op.
      write(wr, base, 100L);
      check("mutant-add-not-sub", rmw(add, base, 1L) == 100L && read(rd, base) == 101L);
      check("mutant-sub-not-add", rmw(sub, base, 1L) == 101L && read(rd, base) == 100L);
      // Wrap mod 2^64: MAX + 1 -> MIN, MIN - 1 -> MAX.
      write(wr, base, Long.MAX_VALUE);
      check("add-wrap-old", rmw(add, base, 1L) == Long.MAX_VALUE);
      check("add-wrap-new", read(rd, base) == Long.MIN_VALUE);
      write(wr, base, Long.MIN_VALUE);
      check("sub-wrap-old", rmw(sub, base, 1L) == Long.MIN_VALUE);
      check("sub-wrap-new", read(rd, base) == Long.MAX_VALUE);
      // Full-circle: add MAX then 1 wraps twice deterministically.
      write(wr, base, 17L);
      check("add-max-old", rmw(add, base, Long.MAX_VALUE) == 17L);
      check("add-max-new", read(rd, base) == Long.MIN_VALUE + 16L);
      // Negative operand: add(-1) == sub(1).
      write(wr, base, 0L);
      check("add-neg-old", rmw(add, base, -1L) == 0L);
      check("add-neg-new", read(rd, base) == -1L);
      check("sub-neg", rmw(sub, base, -1L) == -1L && read(rd, base) == 0L);
    }
  }

  private static void fetchBitGroup() throws Throwable {
    MethodHandle rd = emitRead("ReadBit", "atomicReadWordAddr#", localSpec("atomicReadWordAddr#"));
    MethodHandle wr = emitWrite("WriteBit", localSpec("atomicWriteWordAddr#"));
    MethodHandle and = emitRmw("And", "fetchAndWordAddr#", localSpec("fetchAndWordAddr#"));
    MethodHandle or = emitRmw("Or", "fetchOrWordAddr#", localSpec("fetchOrWordAddr#"));
    MethodHandle xor = emitRmw("Xor", "fetchXorWordAddr#", localSpec("fetchXorWordAddr#"));
    try (NativeSegment seg = new NativeSegment(16)) {
      Addr base = seg.addr(0);
      write(wr, base, 0xFF00FF00FF00FF00L);
      check("and-old", rmw(and, base, 0x0F0F0F0F0F0F0F0FL) == 0xFF00FF00FF00FF00L);
      check("and-new", read(rd, base) == 0x0F000F000F000F00L);
      // Op-confusion mutant kill: AND/OR/XOR distinguished by final value.
      write(wr, base, 0xFF00FF00FF00FF00L);
      check("mutant-or-not-and", rmw(or, base, 0x0F0F0F0F0F0F0F0FL) == 0xFF00FF00FF00FF00L
          && read(rd, base) == 0xFF0FFF0FFF0FFF0FL);
      write(wr, base, 0xFF00FF00FF00FF00L);
      check("mutant-xor-not-or", rmw(xor, base, 0x0F0F0F0F0F0F0F0FL) == 0xFF00FF00FF00FF00L
          && read(rd, base) == 0xF00FF00FF00FF00FL);
      // Identity/annihilator edges.
      write(wr, base, 0x123456789ABCDEF0L);
      check("and-all-ones", rmw(and, base, -1L) == 0x123456789ABCDEF0L
          && read(rd, base) == 0x123456789ABCDEF0L);
      check("or-zero", rmw(or, base, 0L) == 0x123456789ABCDEF0L
          && read(rd, base) == 0x123456789ABCDEF0L);
      check("xor-self", rmw(xor, base, 0x123456789ABCDEF0L) == 0x123456789ABCDEF0L
          && read(rd, base) == 0L);
      check("and-zero", rmw(and, base, 0L) == 0L && read(rd, base) == 0L);
    }
  }

  private interface Lane {
    long run(Addr addr) throws Throwable;
  }

  private static void refusalGroup() throws Throwable {
    MethodHandle rd = emitRead("ReadRef", "atomicReadWordAddr#", localSpec("atomicReadWordAddr#"));
    MethodHandle wr = emitWrite("WriteRef", localSpec("atomicWriteWordAddr#"));
    MethodHandle cs = emitCas("CasRef", localSpec("atomicCasWordAddr#"));
    MethodHandle xg = emitRmw("XchgRef", "atomicExchangeWordAddr#",
        localSpec("atomicExchangeWordAddr#"));
    MethodHandle add = emitRmw("AddRef", "fetchAddWordAddr#",
        localSpec("fetchAddWordAddr#"));
    MethodHandle sub = emitRmw("SubRef", "fetchSubWordAddr#",
        localSpec("fetchSubWordAddr#"));
    MethodHandle and = emitRmw("AndRef", "fetchAndWordAddr#",
        localSpec("fetchAndWordAddr#"));
    MethodHandle or = emitRmw("OrRef", "fetchOrWordAddr#",
        localSpec("fetchOrWordAddr#"));
    MethodHandle xor = emitRmw("XorRef", "fetchXorWordAddr#",
        localSpec("fetchXorWordAddr#"));
    Map<String, Lane> lanes = Map.of(
        "atomicReadWordAddr#", addr -> read(rd, addr),
        "atomicWriteWordAddr#", addr -> { write(wr, addr, 1L); return 0L; },
        "atomicCasWordAddr#", addr -> cas(cs, addr, 0L, 1L),
        "atomicExchangeWordAddr#", addr -> rmw(xg, addr, 1L),
        "fetchAddWordAddr#", addr -> rmw(add, addr, 1L),
        "fetchSubWordAddr#", addr -> rmw(sub, addr, 1L),
        "fetchAndWordAddr#", addr -> rmw(and, addr, 1L),
        "fetchOrWordAddr#", addr -> rmw(or, addr, 1L),
        "fetchXorWordAddr#", addr -> rmw(xor, addr, 1L));
    // Unaligned lanes (tokens 1..7) refuse on all 9 entries.
    try (NativeSegment seg = new NativeSegment(16)) {
      for (long token = 1; token < 8; token++) {
        Addr unaligned = seg.addr(token);
        for (Map.Entry<String, Lane> entry : lanes.entrySet()) {
          try {
            entry.getValue().run(unaligned);
            throw new AssertionError("unaligned-" + token + " admitted "
                + entry.getKey());
          } catch (IndexOutOfBoundsException expected) {
            // Counted once per token below.
          }
        }
        check("unaligned-token-" + token + "-x9", true);
      }
      // Short span: token 12 in a 16-byte segment leaves [12, 20).
      Addr shortSpan = seg.addr(12);
      for (Map.Entry<String, Lane> entry : lanes.entrySet()) {
        try {
          entry.getValue().run(shortSpan);
          throw new AssertionError("short-span admitted " + entry.getKey());
        } catch (IndexOutOfBoundsException expected) {
          // Counted below.
        }
      }
      check("short-span-token-12-x9", true);
      // Past-end token refuses identically.
      Addr pastEnd = seg.addr(16);
      for (Map.Entry<String, Lane> entry : lanes.entrySet()) {
        try {
          entry.getValue().run(pastEnd);
          throw new AssertionError("past-end admitted " + entry.getKey());
        } catch (IndexOutOfBoundsException expected) {
          // Counted below.
        }
      }
      check("past-end-token-16-x9", true);
      // Refused RMW lanes leave the segment untouched.
      Addr base = seg.addr(0);
      write(wr, base, 0x5A5A5A5A5A5A5A5AL);
      write(wr, seg.addr(8), 0x5A5A5A5A5A5A5A5AL);
      try {
        rmw(add, seg.addr(12), 1L);
        throw new AssertionError("short-span add admitted");
      } catch (IndexOutOfBoundsException expected) {
        check("short-span-add", true);
      }
      check("refused-unchanged", read(rd, base) == 0x5A5A5A5A5A5A5A5AL
          && read(rd, seg.addr(8)) == 0x5A5A5A5A5A5A5A5AL);
    }
    // Pure, static, and closed profiles refuse on all 9 entries.
    Addr pure = Addr.pure(0L);
    for (Map.Entry<String, Lane> entry : lanes.entrySet()) {
      try {
        entry.getValue().run(pure);
        throw new AssertionError("pure admitted " + entry.getKey());
      } catch (IllegalStateException expected) {
        // Counted below.
      }
    }
    check("pure-x9", true);
    Addr statik = Addr.staticBytes(new byte[16]);
    for (Map.Entry<String, Lane> entry : lanes.entrySet()) {
      try {
        entry.getValue().run(statik);
        throw new AssertionError("static admitted " + entry.getKey());
      } catch (IllegalStateException expected) {
        // Counted below.
      }
    }
    check("static-x9", true);
    NativeSegment closedSeg = new NativeSegment(16);
    Addr closed = closedSeg.addr(0);
    closedSeg.close();
    for (Map.Entry<String, Lane> entry : lanes.entrySet()) {
      try {
        entry.getValue().run(closed);
        throw new AssertionError("closed admitted " + entry.getKey());
      } catch (IllegalStateException expected) {
        // Counted below.
      }
    }
    check("closed-x9", true);
  }

  private static void familyMode() throws Throwable {
    familyIdentity();
    specShapes();
    readWriteGroup();
    casGroup();
    exchangeGroup();
    fetchArithGroup();
    fetchBitGroup();
    refusalGroup();
    System.out.println("offaddratomic-checks " + checks);
  }

  private static void registeredMode() {
    // Post-coordinator wiring: all 9 Specs registered with frozen shapes.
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
    System.out.println("offaddratomic-registered 9");
  }

  /** Run frontend/compiler output per native corpus line (reg_suite haskell-diff). */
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
    Info entry = linker.link("OffAddrAtomicEntry", "entry", 1, List.of("int"), List.of("int"));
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
    if (count != 25) {
      throw new AssertionError("incomplete native corpus: " + count);
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length == 3 && args[0].equals("--haskell")) {
      haskell(Path.of(args[1]), Path.of(args[2]));
      return;
    }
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
