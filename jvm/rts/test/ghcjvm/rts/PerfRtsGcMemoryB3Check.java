// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * P0 {@code perf-parity-100pct} B3 triad check: RTS Addr / ByteArray /
 * Weak / StablePtr / KeepAlive / AllocationCharge fast-path C2
 * inline-budget optimization.
 *
 * <p>B3 reshapes only the owned surface: every hot refusal string
 * concatenation moves out of the hot entries into small cold builders
 * ({@code ByteArray} lifted/bounds/alignment/shrink/resize/slice guards,
 * {@code HeapClosureOps} descriptor arms, {@code Weak} C-finalizer
 * nonzero-flag scan, {@code MallocOps} memchr dispatch/range guards,
 * {@code ByteArrayAddrCopyOps} static-source base arm), the cold
 * literal/raw-address memchr arms move out of {@code memchrAddr}, and
 * {@code fromStatic} shares one literal length and one array wrapper
 * across its span check, head split, and both bulk transfers. Every
 * refusal class and message is byte-identical; VarHandle/JMM ordering,
 * freeze publication, and INV-STACK-001..005 / INV-HEAP-001..005 are
 * intact.
 *
 * <ul>
 *   <li>regression: the real-{@code .class} C2 budget oracle (touched hot
 *   entries fit {@code FreqInlineSize}, hot entries carry zero
 *   string-concat {@code invokedynamic}, cold helpers present, delegation
 *   shapes hold);</li>
 *   <li>positive (+): Addr/Addr and ByteArray/Addr copy round-trips
 *   (native, STATIC-plus-NUL, end-exact empty), allocation-charge
 *   formulas and charged wrappers, weak create/deref/finalize
 *   round-trips, stable make/deref/equal/free/name identity, KeepAlive
 *   keeper apply/return, heap-identity wrap/invert, constructor
 *   unpack/measure, memmove, and memchr find/miss/empty;</li>
 *   <li>negative (-): length, profile, span, token, carrier, bank, and
 *   stale-handle refusals fail closed with the exact pre-B3 refusal
 *   classes and messages.</li>
 * </ul>
 *
 * <p>General-purpose and mode-agnostic: synthetic arrays, segments,
 * constructors, fibers, and tables only, no workload identity, one
 * standard {@code java.vm.info} read for the interpreter label (zero
 * flag-sprawl surface). Harness protocol: {@code ok b3-<name>} per leg;
 * any failure prints {@code FAIL b3-<name>} and exits nonzero.
 *
 * <p>Run (all modes):
 * {@code java -Xmx1g -Xverify:all --enable-native-access=ALL-UNNAMED -cp
 * <rts>:<rts-test> ghcjvm.rts.PerfRtsGcMemoryB3Check}, plus the
 * {@code -Xint}, compact-headers, and Tier1 variants.
 */
public final class PerfRtsGcMemoryB3Check {
  private PerfRtsGcMemoryB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok b3-" + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL b3-" + name + ": " + detail);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  /** Single standard-VM read used only to label the interpreter runs. */
  private static final String VM_INFO =
      System.getProperty("java.vm.info", "");

  private static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  // --- Regression: real-.class C2 budget oracle. ---

  private static Map<String, int[]> codeShapes(Class<?> cls) throws Exception {
    Map<String, int[]> out = new HashMap<>();
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel mm : ClassFile.of().parse(bytes).methods()) {
        var code = mm.code();
        if (code.isEmpty()) {
          continue;
        }
        final int[] shape = {0, 0};
        if (code.get() instanceof CodeAttribute attr) {
          for (CodeElement e : attr.elementList()) {
            if (e instanceof Instruction ic) {
              shape[0] += ic.sizeInBytes();
              if (e instanceof InvokeDynamicInstruction dyn
                  && dyn.bootstrapMethod().owner().descriptorString()
                      .equals("Ljava/lang/invoke/StringConcatFactory;")) {
                shape[1]++;
              }
            }
          }
        }
        String key = mm.methodName().stringValue() + mm.methodType().stringValue();
        out.put(key, shape);
      }
    }
    return out;
  }

  private static void budget(Map<String, int[]> shapes, String name, String tag, int bound) {
    boolean found = false;
    for (Map.Entry<String, int[]> e : shapes.entrySet()) {
      if (!e.getKey().startsWith(name + "(")) {
        continue;
      }
      found = true;
      check("budget-present-" + tag, true);
      check("budget-" + tag, e.getValue()[0] <= bound,
          e.getKey() + "=" + e.getValue()[0] + "B (bound " + bound + "B)");
    }
    if (!found) {
      check("budget-present-" + tag, false, "no Code for " + name);
    }
  }

  private static void inlineBudgets() throws Exception {
    Map<String, int[]> addrCopy = codeShapes(AddrCopyOps.class);
    Map<String, int[]> baAddrCopy = codeShapes(ByteArrayAddrCopyOps.class);
    Map<String, int[]> byteArray = codeShapes(ByteArray.class);
    Map<String, int[]> byteArrayOps = codeShapes(ByteArrayOps.class);
    Map<String, int[]> charge = codeShapes(AllocationCharge.class);
    Map<String, int[]> counter = codeShapes(AllocationCounterOps.class);
    Map<String, int[]> weak = codeShapes(Weak.class);
    Map<String, int[]> stableOps = codeShapes(StablePtrOps.class);
    Map<String, int[]> stableTable = codeShapes(StableTable.class);
    Map<String, int[]> keepAlive = codeShapes(KeepAlive.class);
    Map<String, int[]> heapAddr = codeShapes(HeapAddrOps.class);
    Map<String, int[]> heapClosure = codeShapes(HeapClosureOps.class);
    Map<String, int[]> memMove = codeShapes(MemMoveOps.class);
    Map<String, int[]> malloc = codeShapes(MallocOps.class);
    Map<String, int[]> addr = codeShapes(Addr.class);
    Map<String, int[]> addrAtomic = codeShapes(AddrPointerAtomicOps.class);
    Map<String, int[]> resume = codeShapes(WeakResume.class);
    Map<String, int[]> taker = codeShapes(WeakSnapshotTaker.class);
    Map<String, int[]> foreign = codeShapes(ForeignPtrOps.class);
    // B3-GCMEM hot core: every hot copy/charge/lookup/keeper entry fits
    // HotSpot C2 FreqInlineSize.
    budget(addrCopy, "copy", "addrcopy-copy", 325);
    budget(addrCopy, "copyNonOverlapping", "addrcopy-copyno", 325);
    budget(addrCopy, "copyImpl", "addrcopy-impl", 325);
    budget(addrCopy, "validatedSrcSegment", "addrcopy-srcseg", 325);
    budget(addrCopy, "checkedNativeDst", "addrcopy-dstseg", 325);
    budget(baAddrCopy, "toAddr", "baaddrcopy-toaddr", 325);
    budget(baAddrCopy, "fromAddr", "baaddrcopy-fromaddr", 325);
    budget(baAddrCopy, "fromPure", "baaddrcopy-frompure", 325);
    budget(baAddrCopy, "fromStatic", "baaddrcopy-fromstatic", 325);
    budget(baAddrCopy, "checkedNativeDst", "baaddrcopy-dstseg", 325);
    budget(byteArray, "copy", "bytearray-copy", 325);
    budget(byteArray, "compare", "bytearray-compare", 325);
    budget(byteArray, "setRange", "bytearray-setrange", 325);
    budget(byteArray, "elemIndex", "bytearray-elemindex", 325);
    budget(byteArray, "copyRangeToSegment", "bytearray-copytoseg", 325);
    budget(byteArray, "copyFromSegment", "bytearray-copyfromseg", 325);
    budget(byteArray, "refuseIfLiftedCells", "bytearray-liftedcells", 325);
    budget(byteArray, "refuseIfLiftedIntersect", "bytearray-liftedintersect", 325);
    budget(byteArray, "bounds", "bytearray-bounds", 325);
    budget(byteArray, "align", "bytearray-align", 325);
    budget(byteArray, "shrinkLocked", "bytearray-shrinklocked", 325);
    budget(byteArray, "resizeLocked", "bytearray-resizelocked", 325);
    budget(byteArrayOps, "newByteArray", "bytearrayops-new", 325);
    budget(byteArrayOps, "newPinnedByteArray", "bytearrayops-newpinned", 325);
    budget(byteArrayOps, "newAlignedPinnedByteArray", "bytearrayops-newaligned", 325);
    budget(byteArrayOps, "asBA", "bytearrayops-asba", 325);
    budget(byteArrayOps, "checkSize", "bytearrayops-checksize", 325);
    budget(byteArrayOps, "elem", "bytearrayops-elem", 325);
    budget(charge, "newByteArrayBytes", "charge-formula", 325);
    budget(charge, "otherKindBytes", "charge-otherkind", 325);
    budget(charge, "chargeAfterSuccess", "charge-apply", 325);
    budget(charge, "newByteArrayCharged", "charge-new", 325);
    budget(charge, "newPinnedByteArrayCharged", "charge-newpinned", 325);
    budget(charge, "newAlignedPinnedByteArrayCharged", "charge-newaligned", 325);
    budget(counter, "setCurrent", "counter-set", 325);
    budget(counter, "setOther", "counter-setother", 325);
    budget(counter, "readCurrent", "counter-read", 325);
    budget(counter, "readOther", "counter-readother", 325);
    budget(counter, "chargeCurrent", "counter-charge", 325);
    budget(weak, "mk", "weak-mk", 325);
    budget(weak, "mkProven", "weak-mkproven", 325);
    budget(weak, "mkNoFinalizer", "weak-mknofin", 325);
    budget(weak, "insert", "weak-insert", 325);
    budget(weak, "insertSingleOwner", "weak-insertsingle", 325);
    budget(weak, "bounceIfTriggered", "weak-bounce", 325);
    budget(weak, "addC", "weak-addc", 325);
    budget(weak, "deRef", "weak-deref", 325);
    budget(weak, "finalizeExplicit", "weak-finalize", 325);
    budget(weak, "runCFinalizers", "weak-runc", 325);
    budget(weak, "validateCFinalizers", "weak-validatec", 325);
    budget(stableOps, "make", "stableops-make", 325);
    budget(stableOps, "deRef", "stableops-deref", 325);
    budget(stableOps, "equal", "stableops-equal", 325);
    budget(stableOps, "free", "stableops-free", 325);
    budget(stableOps, "requireRuntimePtr", "stableops-require", 325);
    budget(stableOps, "requireOwned", "stableops-owned", 325);
    budget(stableTable, "mkPtr", "stabletable-mk", 325);
    budget(stableTable, "deRef", "stabletable-deref", 325);
    budget(stableTable, "contains", "stabletable-contains", 325);
    budget(stableTable, "findPtr", "stabletable-find", 325);
    budget(stableTable, "getById", "stabletable-getbyid", 325);
    budget(stableTable, "free", "stabletable-free", 325);
    budget(stableTable, "mkName", "stabletable-mkname", 325);
    budget(stableTable, "stableNameToInt", "stabletable-nametoint", 325);
    budget(keepAlive, "apply", "keepalive-apply", 325);
    budget(keepAlive, "run", "keepalive-run", 325);
    budget(heapAddr, "fromValue", "heapaddr-from", 325);
    budget(heapAddr, "toValue", "heapaddr-to", 325);
    budget(heapAddr, "anyToAddr", "heapaddr-anytoaddr", 325);
    budget(heapAddr, "addrToAny", "heapaddr-addrtoany", 325);
    budget(heapClosure, "refField", "heapclosure-reffield", 325);
    budget(heapClosure, "wordField", "heapclosure-wordfield", 325);
    budget(heapClosure, "captureWords", "heapclosure-capwords", 325);
    budget(heapClosure, "captureRefs", "heapclosure-caprefs", 325);
    budget(heapClosure, "closureSize", "heapclosure-size", 325);
    budget(heapClosure, "constructorSizeWords", "heapclosure-ctor", 325);
    budget(heapClosure, "constructorSizeWordsSlow", "heapclosure-ctorslow", 325);
    budget(heapClosure, "fieldOffsets", "heapclosure-offsets", 325);
    budget(memMove, "move", "memmove-move", 325);
    budget(malloc, "memchrOffset", "memchr-offset", 325);
    budget(malloc, "memchrAddr", "memchr-addr", 325);
    budget(malloc, "memchrStatic", "memchr-static", 325);
    budget(malloc, "memchrPure", "memchr-pure", 325);
    budget(malloc, "rangeCheck", "memchr-rangecheck", 325);
    budget(addr, "plus", "addr-plus", 325);
    budget(addr, "minus", "addr-minus", 325);
    budget(addr, "plusCarrier", "addr-pluscarrier", 325);
    budget(addr, "minusCarrier", "addr-minuscarrier", 325);
    budget(addr, "box", "addr-box", 325);
    budget(addr, "pure", "addr-pure", 325);
    budget(addr, "staticPayload", "addr-staticpayload", 325);
    budget(addr, "setRange", "addr-setrange", 325);
    budget(addr, "minusAddr", "addr-minusaddr", 325);
    budget(addrAtomic, "casAddr", "addratomic-cas", 325);
    budget(addrAtomic, "exchangeAddr", "addratomic-exchange", 325);
    budget(resume, "createFrame", "resume-create", 325);
    budget(resume, "attachFrame", "resume-attach", 325);
    budget(resume, "run", "resume-run", 325);
    budget(taker, "take", "taker-take", 325);
    budget(taker, "supplyPending", "taker-supply", 325);
    budget(foreign, "addConcFinalizer", "foreign-addconc", 325);
    budget(foreign, "addConcFinalizersChained", "foreign-addchained", 325);
  }

  private static void hotZeroConcat() throws Exception {
    Map<String, Map<String, int[]>> owners = new HashMap<>();
    owners.put("AddrCopyOps", codeShapes(AddrCopyOps.class));
    owners.put("ByteArrayAddrCopyOps", codeShapes(ByteArrayAddrCopyOps.class));
    owners.put("ByteArray", codeShapes(ByteArray.class));
    owners.put("ByteArrayOps", codeShapes(ByteArrayOps.class));
    owners.put("AllocationCharge", codeShapes(AllocationCharge.class));
    owners.put("AllocationCounterOps", codeShapes(AllocationCounterOps.class));
    owners.put("Weak", codeShapes(Weak.class));
    owners.put("StablePtrOps", codeShapes(StablePtrOps.class));
    owners.put("StableTable", codeShapes(StableTable.class));
    owners.put("KeepAlive", codeShapes(KeepAlive.class));
    owners.put("HeapAddrOps", codeShapes(HeapAddrOps.class));
    owners.put("HeapClosureOps", codeShapes(HeapClosureOps.class));
    owners.put("MemMoveOps", codeShapes(MemMoveOps.class));
    owners.put("Addr", codeShapes(Addr.class));
    owners.put("AddrPointerAtomicOps", codeShapes(AddrPointerAtomicOps.class));
    owners.put("WeakResume", codeShapes(WeakResume.class));
    owners.put("WeakSnapshotTaker", codeShapes(WeakSnapshotTaker.class));
    owners.put("ForeignPtrOps", codeShapes(ForeignPtrOps.class));
    String[] hot = {"copy", "copyNonOverlapping", "copyImpl", "validatedSrcSegment",
        "checkedNativeDst", "toAddr", "fromAddr", "fromPure", "fromStatic",
        "setRange", "elemIndex", "compare", "copyRangeToSegment", "copyFromSegment",
        "refuseIfLiftedCells", "refuseIfLiftedIntersect", "bounds", "align",
        "shrinkLocked", "resizeLocked", "asBA", "checkSize", "elem",
        "newByteArray", "newPinnedByteArray", "newAlignedPinnedByteArray",
        "newByteArrayBytes", "otherKindBytes", "chargeAfterSuccess",
        "newByteArrayCharged", "newPinnedByteArrayCharged",
        "newAlignedPinnedByteArrayCharged", "setCurrent", "setOther",
        "readCurrent", "readOther", "chargeCurrent", "mk", "mkProven",
        "mkNoFinalizer", "insert", "insertSingleOwner", "bounceIfTriggered",
        "addC", "deRef", "finalizeExplicit", "runCFinalizers",
        "validateCFinalizers", "make", "equal", "free", "requireRuntimePtr",
        "requireOwned", "mkPtr", "contains", "findPtr", "getById", "mkName",
        "stableNameToInt", "apply", "run", "fromValue", "toValue",
        "anyToAddr", "addrToAny", "refField", "wordField", "captureWords",
        "captureRefs", "closureSize", "constructorSizeWords",
        "constructorSizeWordsSlow", "fieldOffsets", "move", "memchrOffset",
        "memchrAddr", "memchrStatic", "memchrPure", "rangeCheck", "plus",
        "minus", "plusCarrier", "minusCarrier", "box", "pure",
        "staticPayload", "minusAddr", "casAddr", "exchangeAddr",
        "createFrame", "attachFrame", "take", "supplyPending",
        "addConcFinalizer", "addConcFinalizersChained"};
    List<String> offenders = new ArrayList<>();
    for (Map.Entry<String, Map<String, int[]>> owner : owners.entrySet()) {
      for (Map.Entry<String, int[]> e : owner.getValue().entrySet()) {
        for (String name : hot) {
          if (e.getKey().startsWith(name + "(") && e.getValue()[1] != 0) {
            offenders.add(owner.getKey() + "#" + e.getKey() + " concat=" + e.getValue()[1]);
          }
        }
      }
    }
    check("hot-zero-concat", offenders.isEmpty(), offenders.toString());
  }

  private static void coldHelpersPresent() {
    String[] helpers = {"ByteArray#coldLiftedCells", "ByteArray#coldLiftedIntersect",
        "ByteArray#coldBounds", "ByteArray#coldUnaligned", "ByteArray#coldShrink",
        "ByteArray#coldSliceSpan", "ByteArray#coldViewCapacity", "ByteArray#coldResize",
        "HeapClosureOps#coldNonConstructor", "HeapClosureOps#coldLegacyDescriptor",
        "Weak#coldNonzeroFlag",
        "MallocOps#coldMemchrNegative", "MallocOps#coldMemchrOwner",
        "MallocOps#coldMemchrRange", "MallocOps#memchrStatic", "MallocOps#memchrPure",
        "ByteArrayAddrCopyOps#coldStaticBase"};
    List<String> missing = new ArrayList<>();
    for (String helper : helpers) {
      String cls = helper.substring(0, helper.indexOf('#'));
      String method = helper.substring(helper.indexOf('#') + 1);
      boolean found = false;
      try {
        Class<?> c = Class.forName("ghcjvm.rts." + cls);
        for (java.lang.reflect.Method m : c.getDeclaredMethods()) {
          if (m.getName().equals(method)) {
            found = true;
            break;
          }
        }
      } catch (ClassNotFoundException e) {
        found = false;
      }
      if (!found) {
        missing.add(helper);
      }
    }
    check("cold-helpers-present", missing.isEmpty(), missing.toString());
  }

  // --- Regression: delegation shapes (hot bodies call the cold arms). ---

  /** Count one owner/name invoke pair in one method body. */
  private static int countInvokes(Class<?> cls, String method, Opcode op, String owner,
      String... names) throws Exception {
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (!m.methodName().stringValue().equals(method)) {
          continue;
        }
        if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
          throw new IllegalStateException(method + " has no Code attribute");
        }
        CodeModel code = attr;
        int n = 0;
        for (var e : code.elementStream().toList()) {
          if (e instanceof InvokeInstruction ii
              && ii.opcode() == op
              && ii.owner().asInternalName().equals(owner)) {
            for (String name : names) {
              if (ii.name().stringValue().equals(name)) {
                n++;
              }
            }
          }
        }
        return n;
      }
    }
    throw new IllegalStateException(method + " not found in " + cls.getSimpleName());
  }

  /** Count one opcode in one method body (real compiled .class bytes). */
  private static int countOpcode(Class<?> cls, String method, Opcode op) throws Exception {
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (!m.methodName().stringValue().equals(method)) {
          continue;
        }
        if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
          throw new IllegalStateException(method + " has no Code attribute");
        }
        int n = 0;
        for (CodeElement e : attr.elementStream().toList()) {
          if (e instanceof Instruction i && i.opcode() == op) {
            n++;
          }
        }
        return n;
      }
    }
    throw new IllegalStateException(method + " not found in " + cls.getSimpleName());
  }

  private static void delegationLegs() throws Exception {
    boolean byteArrayCold = countInvokes(ByteArray.class, "refuseIfLiftedCells",
            Opcode.INVOKESTATIC, "ghcjvm/rts/ByteArray", "coldLiftedCells") == 1
        && countInvokes(ByteArray.class, "refuseIfLiftedIntersect",
            Opcode.INVOKESTATIC, "ghcjvm/rts/ByteArray", "coldLiftedIntersect") == 1
        && countInvokes(ByteArray.class, "bounds",
            Opcode.INVOKESTATIC, "ghcjvm/rts/ByteArray", "coldBounds") == 1
        && countInvokes(ByteArray.class, "align",
            Opcode.INVOKESTATIC, "ghcjvm/rts/ByteArray", "coldUnaligned") == 1
        && countInvokes(ByteArray.class, "shrinkLocked",
            Opcode.INVOKESTATIC, "ghcjvm/rts/ByteArray", "coldShrink") == 1
        && countInvokes(ByteArray.class, "sliceExact",
            Opcode.INVOKESTATIC, "ghcjvm/rts/ByteArray", "coldSliceSpan") == 1
        && countInvokes(ByteArray.class, "resizeLocked",
            Opcode.INVOKESTATIC, "ghcjvm/rts/ByteArray", "coldResize") == 1
        && countOpcode(ByteArray.class, "bounds", Opcode.INVOKEDYNAMIC) == 0
        && countOpcode(ByteArray.class, "align", Opcode.INVOKEDYNAMIC) == 0;
    check("deleg-bytearray-cold", byteArrayCold,
        "guards must delegate to cold builders with no hot concat");

    boolean heapClosureCold = countInvokes(HeapClosureOps.class, "constructorSizeWordsSlow",
            Opcode.INVOKESTATIC, "ghcjvm/rts/HeapClosureOps", "coldNonConstructor") == 1
        && countInvokes(HeapClosureOps.class, "constructorSizeWordsSlow",
            Opcode.INVOKESTATIC, "ghcjvm/rts/HeapClosureOps", "coldLegacyDescriptor") == 1
        && countInvokes(HeapClosureOps.class, "fieldOffsets",
            Opcode.INVOKESTATIC, "ghcjvm/rts/HeapClosureOps", "coldNonConstructor") == 1
        && countInvokes(HeapClosureOps.class, "fieldOffsets",
            Opcode.INVOKESTATIC, "ghcjvm/rts/HeapClosureOps", "coldLegacyDescriptor") == 1;
    check("deleg-heapclosure-cold", heapClosureCold,
        "descriptor arms must share the cold builders");

    boolean weakCold = countInvokes(Weak.class, "runCFinalizers",
            Opcode.INVOKESTATIC, "ghcjvm/rts/Weak", "coldNonzeroFlag") == 1
        && countInvokes(Weak.class, "validateCFinalizers",
            Opcode.INVOKESTATIC, "ghcjvm/rts/Weak", "coldNonzeroFlag") == 1;
    check("deleg-weak-cold", weakCold,
        "both C-finalizer scans must share the cold nonzero-flag refusal");

    boolean memchrCold = countInvokes(MallocOps.class, "memchrAddr",
            Opcode.INVOKESTATIC, "ghcjvm/rts/MallocOps", "memchrStatic") == 1
        && countInvokes(MallocOps.class, "memchrAddr",
            Opcode.INVOKESTATIC, "ghcjvm/rts/MallocOps", "memchrPure") == 1
        && countInvokes(MallocOps.class, "memchrOffset",
            Opcode.INVOKESTATIC, "ghcjvm/rts/MallocOps", "coldMemchrNegative") == 1
        && countInvokes(MallocOps.class, "memchrOffset",
            Opcode.INVOKESTATIC, "ghcjvm/rts/MallocOps", "coldMemchrOwner") == 1
        && countInvokes(MallocOps.class, "rangeCheck",
            Opcode.INVOKESTATIC, "ghcjvm/rts/MallocOps", "coldMemchrRange") == 1
        && countOpcode(MallocOps.class, "memchrAddr", Opcode.INVOKEDYNAMIC) == 0;
    check("deleg-memchr-cold", memchrCold,
        "memchr dispatch must outline literal/raw arms and refusal assembly");

    boolean staticCold = countInvokes(ByteArrayAddrCopyOps.class, "fromStatic",
            Opcode.INVOKESTATIC, "ghcjvm/rts/ByteArrayAddrCopyOps", "coldStaticBase") == 1
        && countInvokes(ByteArrayAddrCopyOps.class, "fromStatic",
            Opcode.INVOKESTATIC, "java/lang/foreign/MemorySegment", "ofArray") == 1;
    check("deleg-fromstatic-cold", staticCold,
        "fromStatic must share one wrapper and outline the base refusal");
  }

  // --- Positive (+): copy/charge/weak/stable/keeper/measure round-trips. ---

  private static NativeSegment freshSeg(int bytes) {
    return new NativeSegment(bytes);
  }

  private static void addrCopyRows() {
    NativeSegment sseg = freshSeg(64);
    NativeSegment dseg = freshSeg(64);
    byte[] data = {1, 2, 3, 4, 5, 6, 7, 8};
    java.lang.foreign.MemorySegment.copy(
        java.lang.foreign.MemorySegment.ofArray(data), 0, sseg.segment(), 0, 8);
    Addr src = Addr.nativeAddr(sseg, 0);
    Addr dst = Addr.nativeAddr(dseg, 0);
    AddrCopyOps.copy(src, dst, 8);
    boolean roundtrip = true;
    for (int i = 0; i < 8; i++) {
      if (dseg.getByte(i) != data[i]) {
        roundtrip = false;
      }
    }
    check("pos-addrcopy-native", roundtrip, "bytes");
    // Overlapping same-owner copy keeps memmove semantics.
    AddrCopyOps.copy(Addr.nativeAddr(sseg, 0), Addr.nativeAddr(sseg, 2), 4);
    check("pos-addrcopy-overlap",
        sseg.getByte(2) == 1 && sseg.getByte(3) == 2
            && sseg.getByte(4) == 3 && sseg.getByte(5) == 4,
        "memmove");
    // Non-overlapping row copies identically. Bytes [0,8) of sseg were
    // shifted by the overlap copy above: [1,2,1,2,3,4,7,8].
    NativeSegment dseg2 = freshSeg(64);
    AddrCopyOps.copyNonOverlapping(src, Addr.nativeAddr(dseg2, 8), 8);
    byte[] shifted = {1, 2, 1, 2, 3, 4, 7, 8};
    boolean noRoundtrip = true;
    for (int i = 0; i < 8; i++) {
      if (dseg2.getByte(8 + i) != shifted[i]) {
        noRoundtrip = false;
      }
    }
    check("pos-addrcopy-nonoverlap", noRoundtrip, "bytes");
    // STATIC source copies the literal plus the NUL terminator.
    NativeSegment dseg3 = freshSeg(16);
    AddrCopyOps.copy(Addr.staticBytes(new byte[] {10, 20}), Addr.nativeAddr(dseg3, 0), 3);
    check("pos-addrcopy-static-nul",
        dseg3.getByte(0) == 10 && dseg3.getByte(1) == 20 && dseg3.getByte(2) == 0,
        "literal+terminator");
    // Zero-length end-exact copies are side-effect-free.
    AddrCopyOps.copy(src, Addr.nativeAddr(dseg3, 16), 0);
    check("pos-addrcopy-empty-endexact", true);
  }

  private static void byteArrayAddrRows() {
    ByteArray s = ByteArrayOps.newByteArray(8);
    for (int i = 0; i < 8; i++) {
      s.writeInt8(i, (byte) (i + 1));
    }
    NativeSegment dseg = freshSeg(16);
    Addr d = Addr.nativeAddr(dseg, 0);
    ByteArrayAddrCopyOps.toAddr(s, 0, d, 8);
    boolean toOk = true;
    for (int i = 0; i < 8; i++) {
      if (dseg.getByte(i) != (byte) (i + 1)) {
        toOk = false;
      }
    }
    check("pos-baaddrcopy-toaddr", toOk, "bytes");
    ByteArray r = ByteArrayOps.newByteArray(8);
    ByteArrayAddrCopyOps.fromAddr(d, r, 0, 8);
    boolean fromOk = true;
    for (int i = 0; i < 8; i++) {
      if (r.readInt8(i) != (byte) (i + 1)) {
        fromOk = false;
      }
    }
    check("pos-baaddrcopy-fromaddr", fromOk, "bytes");
    // STATIC source through fromAddr: literal plus the NUL terminator.
    ByteArray lit = ByteArrayOps.newByteArray(8);
    ByteArrayAddrCopyOps.fromAddr(Addr.staticBytes(new byte[] {5, 6}), lit, 0, 3);
    check("pos-baaddrcopy-static-nul",
        lit.readInt8(0) == 5 && lit.readInt8(1) == 6 && lit.readInt8(2) == 0,
        "literal+terminator");
    // Bulk ByteArray-to-ByteArray copy round-trips through one transfer.
    ByteArray dst = ByteArrayOps.newByteArray(8);
    ByteArray.copy(s, 0, dst, 0, 8);
    boolean bulkOk = true;
    for (int i = 0; i < 8; i++) {
      if (dst.readInt8(i) != (byte) (i + 1)) {
        bulkOk = false;
      }
    }
    check("pos-bytearray-copy", bulkOk, "bytes");
    // setRange + elemIndex + shrink keep one logical length.
    dst = ByteArrayOps.newByteArray(8);
    ByteArrayOps.set(dst, 0, 8, 7L);
    check("pos-bytearray-setrange", dst.readInt8(3) == 7, "fill");
    check("pos-bytearray-elemindex",
        ByteArrayOps.elemIndex(dst, 0, 8, 7L) == 0L
            && ByteArrayOps.elemIndex(dst, 0, 8, 9L) == -1L,
        "scan");
    ByteArrayOps.shrink(dst, 2);
    check("pos-bytearray-shrink", ByteArrayOps.sizeof(dst) == 2L, "length");
  }

  private static void chargeRows() {
    check("pos-charge-formula",
        AllocationCharge.newByteArrayBytes(0) == 16L
            && AllocationCharge.newByteArrayBytes(1) == 24L
            && AllocationCharge.newByteArrayBytes(8) == 24L
            && AllocationCharge.newByteArrayBytes(9) == 32L,
        "byte counts");
    Fiber f = bareFiber();
    long before = AllocationCounterOps.readCurrent(f);
    AllocationCharge.newByteArrayCharged(f, 8);
    check("pos-charge-new", AllocationCounterOps.readCurrent(f) - before == -24L, "delta");
    AllocationCounterOps.setCurrent(f, 1000L);
    check("pos-counter-setread", AllocationCounterOps.readCurrent(f) == 1000L, "value");
    AllocationCharge.newPinnedByteArrayCharged(f, 8);
    check("pos-charge-newpinned",
        AllocationCounterOps.readCurrent(f) == 1000L - 24L, "delta");
    AllocationCharge.newAlignedPinnedByteArrayCharged(f, 8, 16L);
    check("pos-charge-newaligned",
        AllocationCounterOps.readCurrent(f) == 1000L - 48L, "delta");
  }

  /** Never-entered callable action carrier for the weak legs. */
  private static final class Nop extends Code {
    static final Nop CODE = new Nop();
    static final Info INFO = Info.blockWithFormal(
        CODE, 0, Abi.FUNCTION, "b3-weak-action", 0, 0, 1, 0, 0);

    private Nop() {}

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return INFO;
    }
  }

  private static void weakRows() {
    Weak.resetForTest();
    Fiber f = bareFiber();
    Con key = Con.of0(7);
    Con value = Con.ofWord1(3, 0x11L);
    Pap action = Pap.ofFunction(Nop.INFO);
    int st = Weak.mk(f, key, value, action);
    check("pos-weak-mk", st == Abi.RETURN && f.r[0] instanceof Weak, "status=" + st);
    Weak w = (Weak) f.r[0];
    int d = Weak.deRef(f, w);
    check("pos-weak-deref-live", d == Abi.RETURN && f.w[0] == 1 && f.r[0] == value, "live");
    int fin = Weak.finalizeExplicit(f, w);
    check("pos-weak-finalize-action",
        fin == Abi.RETURN && f.w[0] == 1 && f.r[0] == action, "published");
    int d2 = Weak.deRef(f, w);
    check("pos-weak-deref-dead",
        d2 == Abi.RETURN && f.w[0] == 0 && f.r[0] == Weak.DUMMY, "dead");
    int st2 = Weak.mkNoFinalizer(f, key, value);
    check("pos-weak-mknofin", st2 == Abi.RETURN && f.r[0] instanceof Weak, "status=" + st2);
    Weak w2 = (Weak) f.r[0];
    int fin2 = Weak.finalizeExplicit(f, w2);
    check("pos-weak-finalize-nofin",
        fin2 == Abi.RETURN && f.w[0] == 0 && f.r[0] == Weak.DUMMY, "no-action");
    Weak.resetForTest();
  }

  private static void stableRows() {
    StableTable t = new StableTable();
    Object referent = new Object();
    StableTable.StablePtr sp = t.mkPtr(referent);
    check("pos-stable-mk-deref",
        t.deRef(sp.id) == referent && t.contains(sp) && t.findPtr(sp.id) == sp
            && t.getById(sp.id) == sp,
        "identity");
    t.free(sp.id);
    check("pos-stable-free", t.findPtr(sp.id) == null && !t.contains(sp), "released");
    Object key = new Object();
    Object name = StableTable.makeStableName(key);
    check("pos-stable-name",
        name instanceof StableTable.StableName
            && StableTable.stableNameToInt(name) >= 1L
            && StableTable.makeStableName(key) == name,
        "same-entry");
    Object carrier = StablePtrOps.make(referent);
    check("pos-stableops-deref", StablePtrOps.deRef(carrier) == referent, "payload");
    check("pos-stableops-equal-self", StablePtrOps.equal(carrier, carrier) == 1L, "self");
    Object carrier2 = StablePtrOps.make(new Object());
    check("pos-stableops-equal-other", StablePtrOps.equal(carrier, carrier2) == 0L, "other");
    StablePtrOps.free(carrier);
    StablePtrOps.free(carrier2);
    check("pos-stableops-free", true);
    check("pos-resume-frames",
        WeakResume.createFrame() != null && WeakResume.attachFrame() != null
            && WeakResume.createFrame() != WeakResume.attachFrame(),
        "shapes");
  }

  /** Minimal state action for the keeper legs (mirrors KeepAliveCheck). */
  private static final class KeepAction extends Code {
    final Object result;
    final Info self;

    KeepAction(Object result) {
      this.result = result;
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "b3-keep-action", 0, 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void keepAliveRows() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 128, true);
    f.pushInfo(Stop.frame(0, 1));
    Object kept = new Object();
    Object result = new Object();
    KeepAction action = new KeepAction(result);
    int st = KeepAlive.apply(f, kept, action.self);
    if (st == Abi.CONTINUE) {
      Info frame = f.topInfo();
      check("pos-keepalive-frame",
          frame.refArgs == 1 && frame.wordArgs == 0 && frame.refSlots == 1 && frame.wordSlots == 0,
          "shape");
      int rc = frame.code.run(frame.label, f);
      check("pos-keepalive-return", rc == Abi.RETURN, "status=" + rc);
    } else {
      // Wave 30G inline fast path: the action completed across applyVoid.
      check("pos-keepalive-fast", st == Abi.RETURN && f.r[0] == result, "status=" + st);
    }
  }

  private static void heapRows() {
    Con c = Con.ofWord1(4, 0x5AL);
    Addr a = HeapAddrOps.fromValue(c);
    check("pos-heapaddr-wrap", a.profile() == Addr.Profile.MANAGED && a.token == 0L, "shape");
    check("pos-heapaddr-invert", HeapAddrOps.toValue(a) == c, "identity");
    Fiber f = bareFiber();
    int anyStatus = HeapAddrOps.anyToAddr(f, c);
    Object anyAddr = f.r[0];
    check("pos-heapaddr-anytoaddr",
        anyStatus == Abi.RETURN && anyAddr instanceof Addr a2
            && a2.profile() == Addr.Profile.MANAGED && HeapAddrOps.toValue(a2) == c,
        "status=" + anyStatus);
    check("pos-heapaddr-addrtoany",
        HeapAddrOps.addrToAny(f, a) == Abi.RETURN && f.r[0] == c, "status");
    check("pos-con-cached", Con.of0(3) == Con.of0(3), "identity");
    Con r2 = Con.ofRef2(2, "a", "b");
    check("pos-heapclosure-refs",
        "a".equals(HeapClosureOps.refField(r2, 0))
            && "b".equals(HeapClosureOps.refField(r2, 1)),
        "lanes");
    check("pos-heapclosure-word",
        HeapClosureOps.wordField(c, 0) == 0x5AL, "lane");
    long[] words = HeapClosureOps.captureWords(new long[] {1L, 2L, 3L}, 2);
    check("pos-heapclosure-capwords",
        words.length == 2 && words[0] == 1L && words[1] == 2L, "prefix");
    Object[] refs = HeapClosureOps.captureRefs(new Object[] {"p", "q"}, 1);
    check("pos-heapclosure-caprefs", refs.length == 1 && "p".equals(refs[0]), "prefix");
    Info nothing = Info.constructor("B3.Nothing", 1, new byte[0], new String[0]);
    Con nil = Con.make(nothing, new long[0], new Object[0]);
    Fiber g = bareFiber();
    g.w[0] = 0x123456789abcdef0L;
    g.r[0] = nil;
    int status = HeapClosureOps.closureSize(g, nil);
    check("pos-heapclosure-size",
        status == Abi.RETURN && g.w[0] == 2L, "status=" + status + " w0=" + g.w[0]);
    check("pos-heapclosure-clears", g.r[0] == null, "lanes");
  }

  private static void memRows() {
    NativeSegment sseg = freshSeg(16);
    NativeSegment dseg = freshSeg(16);
    byte[] data = {9, 8, 7, 6};
    java.lang.foreign.MemorySegment.copy(
        java.lang.foreign.MemorySegment.ofArray(data), 0, sseg.segment(), 0, 4);
    Addr out = MemMoveOps.move(Addr.nativeAddr(dseg, 0), Addr.nativeAddr(sseg, 0), 4);
    boolean moved = out != null;
    for (int i = 0; i < 4; i++) {
      if (dseg.getByte(i) != data[i]) {
        moved = false;
      }
    }
    check("pos-memmove", moved, "bytes");
    ByteArray ba = ByteArrayOps.newByteArray(8);
    byte[] hello = {104, 101, 108, 108, 111, 0, 0, 0};
    for (int i = 0; i < 8; i++) {
      ba.writeInt8(i, hello[i]);
    }
    check("pos-memchr-found", MallocOps.memchrOffset(ba, 0, 101, 5) == 1L, "index");
    check("pos-memchr-miss", MallocOps.memchrOffset(ba, 0, 122, 5) == -1L, "absent");
    check("pos-memchr-empty", MallocOps.memchrOffset(ba, 0, 101, 0) == -1L, "empty");
    Addr na = Addr.nativeAddr(sseg, 0);
    java.lang.foreign.MemorySegment.copy(
        java.lang.foreign.MemorySegment.ofArray(hello), 0, sseg.segment(), 0, 5);
    check("pos-memchr-native", MallocOps.memchrOffset(na, 0, 108, 5) == 2L, "index");
    Addr sa = Addr.staticBytes(new byte[] {104, 101, 108, 108, 111});
    check("pos-memchr-static", MallocOps.memchrOffset(sa, 0, 108, 5) == 2L, "index");
  }

  // --- Negative (-): byte-identical refusal classes and messages. ---

  private static void refusesExact(
      String name, Class<? extends Throwable> type, String exact, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure) && exact.equals(failure.getMessage()),
          "threw [" + failure + "] want [" + exact + "]");
      return;
    }
    check(name, false, "admitted");
  }

  private static void faultContains(String name, String needle, int status, Fiber f) {
    check(name, status == Abi.FAULT && f.faultMessage() != null
        && f.faultMessage().contains(needle),
        "status=" + status + " fault=" + f.faultMessage());
  }

  private static void negativeRows() {
    NativeSegment sseg = freshSeg(64);
    NativeSegment dseg = freshSeg(64);
    Addr src = Addr.nativeAddr(sseg, 0);
    Addr dst = Addr.nativeAddr(dseg, 0);
    refusesExact("neg-addrcopy-len", IndexOutOfBoundsException.class,
        "copyAddrToAddr# negative length: -2", () -> AddrCopyOps.copy(src, dst, -2));
    refusesExact("neg-addrcopy-pure-src", IllegalStateException.class,
        "REFUSED: copyAddrToAddr# on a pure Addr# token",
        () -> AddrCopyOps.copy(Addr.pure(0), dst, 1));
    refusesExact("neg-addrcopy-dst-base", IndexOutOfBoundsException.class,
        "copyAddrToAddr# dst base out of span: 65",
        () -> AddrCopyOps.copy(src, Addr.nativeAddr(dseg, 65), 0));
    ByteArray ba = ByteArrayOps.newByteArray(8);
    refusesExact("neg-toaddr-len", IndexOutOfBoundsException.class,
        "toAddr negative length: -2", () -> ByteArrayAddrCopyOps.toAddr(ba, 0, dst, -2));
    refusesExact("neg-toaddr-static-dst", IllegalStateException.class,
        "REFUSED: toAddr on a static Addr# byte region",
        () -> ByteArrayAddrCopyOps.toAddr(ba, 0, Addr.staticBytes(new byte[] {1}), 1));
    refusesExact("neg-fromaddr-pure", IllegalStateException.class,
        "REFUSED: fromAddr on a pure Addr# token",
        () -> ByteArrayAddrCopyOps.fromAddr(Addr.pure(7), ba, 0, 1));
    Addr negBase = Addr.staticBytes(new byte[] {1}).plus(-5);
    refusesExact("neg-fromaddr-static-base", IndexOutOfBoundsException.class,
        "fromAddr static src base out of span: -5",
        () -> ByteArrayAddrCopyOps.fromAddr(negBase, ba, 0, 0));
    refusesExact("neg-charge-size", IndexOutOfBoundsException.class,
        "AllocationCharge.newByteArrayBytes nBytes -5",
        () -> AllocationCharge.newByteArrayBytes(-5));
    refusesExact("neg-charge-kind", UnsupportedOperationException.class,
        "OWED: no pinned allocation-charge formula for kind Nope",
        () -> AllocationCharge.otherKindBytes("Nope"));
    refusesExact("neg-charge-nullfiber", NullPointerException.class,
        "AllocationCharge.newByteArrayCharged fiber",
        () -> AllocationCharge.newByteArrayCharged(null, 8));
    StableTable t = new StableTable();
    refusesExact("neg-stable-stale", IllegalStateException.class,
        "stale StablePtr 424242", () -> t.deRef(424242L));
    refusesExact("neg-stableops-null", IllegalStateException.class,
        "REFUSED: makeStablePtr# on null payload", () -> StablePtrOps.make(null));
    refusesExact("neg-stable-nametype", IllegalStateException.class,
        "REFUSED: stableNameToInt# on non-StableName java.lang.Object",
        () -> StableTable.stableNameToInt(new Object()));
    refusesExact("neg-heapaddr-value", IllegalStateException.class,
        "REFUSED: anyToAddr# requires a lifted heap closure"
            + " (constructor, function/PAP, or thunk; never forced), got java.lang.Object",
        () -> HeapAddrOps.fromValue(new Object()));
    refusesExact("neg-heapaddr-null", IllegalStateException.class,
        "REFUSED: addrToAny# with null Addr", () -> HeapAddrOps.toValue(null));
    Con c = Con.ofWord1(4, 0x5AL);
    Addr displaced = HeapAddrOps.fromValue(c).plus(1);
    refusesExact("neg-heapaddr-token", IllegalStateException.class,
        "REFUSED: addrToAny# requires the zero-offset identity origin, got token 1",
        () -> HeapAddrOps.toValue(displaced));
    refusesExact("neg-heapclosure-ref", IllegalStateException.class,
        "REFUSED: refField on a non-constructor value"
            + " (partial: ordinary boxed DataCons only)",
        () -> HeapClosureOps.refField(new Object(), 0));
    refusesExact("neg-heapclosure-bank", NullPointerException.class,
        "HeapClosureOps.capture word bank", () -> HeapClosureOps.captureWords(null, 0));
    Fiber g = bareFiber();
    g.w[0] = 0x123456789abcdef0L;
    int sizeStatus = HeapClosureOps.closureSize(g, new Object());
    faultContains("neg-heapclosure-size", "closureSize#", sizeStatus, g);
    Fiber f = bareFiber();
    Con key = Con.of0(7);
    Con value = Con.ofWord1(3, 0x11L);
    int mkNull = Weak.mk(f, null, value, Pap.ofFunction(Nop.INFO));
    faultContains("neg-weak-mk-null", "mkWeak#", mkNull, f);
    int derefBad = Weak.deRef(f, new Object());
    faultContains("neg-weak-deref-nonweak", "deRefWeak#", derefBad, f);
    try {
      Weak.mk(null, key, value, Pap.ofFunction(Nop.INFO));
      check("neg-weak-nullfiber", false, "admitted");
    } catch (NullPointerException npe) {
      check("neg-weak-nullfiber",
          "mkWeak# fiber".equals(npe.getMessage()), "threw [" + npe + "]");
    }
    Fiber k = new Fiber(Abi.DEFAULT_FUEL, 128, true);
    k.pushInfo(Stop.frame(0, 1));
    int badApply = KeepAlive.apply(k, new Object(), new Object());
    check("neg-keepalive-bad-action", badApply == Abi.FAULT,
        "status=" + badApply + " fault=" + k.faultMessage());
    try {
      MemMoveOps.move(dst, src, 0x1_0000_0000L);
      check("neg-memmove-huge", false, "admitted");
    } catch (IndexOutOfBoundsException oob) {
      check("neg-memmove-huge",
          oob.getMessage() != null
              && oob.getMessage().startsWith("memmove size exceeds snapshot limit: "),
          "threw [" + oob + "]");
    }
    refusesExact("neg-memchr-negative", IllegalStateException.class,
        "REFUSED: memchrOffset with negative base -1 or length 5",
        () -> MallocOps.memchrOffset(ba, -1, 101, 5));
    ByteArray span8 = ByteArrayOps.newByteArray(8);
    refusesExact("neg-memchr-range", IllegalStateException.class,
        "REFUSED: memchrOffset range [5, 10) over span 8",
        () -> MallocOps.memchrOffset(span8, 5, 101, 5));
    try {
      AllocationCounterOps.readOther(f, new Object());
      check("neg-counter-readother", false, "admitted");
    } catch (IllegalStateException refused) {
      check("neg-counter-readother",
          refused.getMessage() != null
              && refused.getMessage().contains("allocation-counter read of unresolvable ThreadId#"),
          "threw [" + refused + "]");
    }
    int setBad = AllocationCounterOps.setOther(f, 1L, new Object());
    faultContains("neg-counter-setother", "setOtherThreadAllocationCounter#", setBad, f);
    ByteArray bounds4 = ByteArrayOps.newByteArray(4);
    refusesExact("neg-bytearray-bounds", IndexOutOfBoundsException.class,
        "-1+1 of 4", () -> bounds4.writeInt8(-1, (byte) 0));
    // In-span but misaligned: bounds pass, the alignment guard refuses.
    ByteArray align16 = ByteArrayOps.newByteArray(16);
    refusesExact("neg-bytearray-align", IndexOutOfBoundsException.class,
        "unaligned atomic lane 4 width 8", () -> align16.atomicWriteWord(4, 1L));
    Weak.resetForTest();
  }

  public static void main(String[] args) throws Exception {
    inlineBudgets();
    hotZeroConcat();
    coldHelpersPresent();
    delegationLegs();
    addrCopyRows();
    byteArrayAddrRows();
    chargeRows();
    weakRows();
    stableRows();
    keepAliveRows();
    heapRows();
    memRows();
    negativeRows();
    if (FAILURES.isEmpty()) {
      System.out.println("b3-gcmem checks " + passed + " passed"
          + " (vm.info=" + VM_INFO + ")");
    } else {
      System.out.println("b3-gcmem FAILURES " + FAILURES);
      System.exit(1);
    }
  }
}
