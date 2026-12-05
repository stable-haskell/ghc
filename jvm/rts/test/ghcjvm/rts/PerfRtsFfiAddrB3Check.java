// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodType;
import java.net.URL;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * P0 {@code perf-parity-100pct} B3 triad check: JVM RTS Addr/ByteArray/
 * ForeignPtr/Posix/FFI fast-path inline-budget optimization.
 *
 * <p>B3 reshapes only the owned surface ({@code Addr}, {@code ByteArray},
 * {@code ForeignPtrOps} (+ nested {@code DrainCode}/{@code SeqCode}), {@code
 * PosixFdOps}, {@code UnsafeFfiFastPath}; {@code FfiDowncallBootstrap} needs
 * no change and is pinned): cold refusal/diagnostic string concatenations
 * move out of the hot entries into small cold builders (shared {@code
 * cold*} constructors plus the {@code minusBorrowResult} borrow arm, the
 * {@code resolvePointerTarget} pointer-target tail, the {@code
 * refuseLiftedCellAt}/{@code refuseInstallOverlap} scans, the {@code
 * xorOverlapWords} overlap lane, the {@code drainCFin} drain arm, and the
 * FFI {@code coldFastFailed}/{@code coldVerifiedLeafFailed}/{@code leafKey}
 * constructors), the over-budget bodies split below 325 B ({@code minus}
 * 382 B, {@code minusPlus}/{@code minusByPlus} 401 B, {@code minusAddr}
 * 352 B, {@code installPointerCells} 413 B, both {@code readAddrOffAt}
 * 373/417 B, {@code xorWords} 377 B, {@code isIntegralWordRep} 410 B,
 * {@code DrainCode#drainCase} 361 B), and the exact-message builders keep
 * every refusal byte-identical. VarHandle/JMM ordering, every bounds/
 * alignment/mutability/lifetime check, and INV-STACK-001..005 are intact.
 *
 * <ul>
 *   <li>regression: the real-{@code .class} C2 budget oracle (every method
 *   in the owned classes is {@code <= 325} bytes of bytecode and every hot
 *   entry carries zero {@code invokedynamic} string concats);</li>
 *   <li>positive (+): factory/arithmetic/unsigned-compare rows, static and
 *   native scalar lanes, span validation, zero-rule and install roundtrips,
 *   memchr/sum/index/popcount/xor kernels, ByteArray scalar/bulk/atomic
 *   rows, ForeignPtr shared-env caching, Posix constants and prefix rows,
 *   FFI eligibility/shape/bootstrap rows, and the explicit raw lane;</li>
 *   <li>negative (-): null/wrong-profile/cross-profile/unaligned/
 *   out-of-span/closed/unregistered/missing-handle inputs refuse
 *   fail-closed with the exact pre-B3 refusal classes and messages.</li>
 * </ul>
 *
 * <p>General-purpose: synthetic segments, arrays, and descriptors only, no
 * workload identity. The probe pins {@code allowUserFfi=false} around its
 * strict legs (saved/restored) and toggles the raw lane explicitly (see
 * {@link #run}), so the strict verdicts are identical in every ambient
 * mode; the one production {@code allowUserFfi} lookup stays on the cold
 * unregistered-word arm. Harness protocol: {@code ok b3-<name>} per leg;
 * any failure prints {@code FAIL b3-<name>} and exits nonzero.
 *
 * <p>Run (all modes):
 * {@code java -Xmx384m -Xverify:all --enable-native-access=ALL-UNNAMED -cp
 * <rts>:<rts-test> ghcjvm.rts.PerfRtsFfiAddrB3Check}, plus the
 * {@code -Xint}, {@code TieredStopLevel=1}, compact-headers, and
 * {@code -Dghcjvm.allowUserFfi=true} (alone and with {@code -Xint})
 * variants. Exit nonzero on failure.
 *
 * <p>Hermetic flag discipline: the strict legs (and every refusal below)
 * are defined for {@code allowUserFfi=false}, so {@link #run} pins the
 * flag off (saved/restored) around all legs. The raw-word lane keeps its
 * own explicit save/set/restore toggle inside {@link #rawBorrowRows}, so
 * both disciplines are exercised in every ambient mode instead of the
 * ambient flag silently flipping strict verdicts.
 */
public final class PerfRtsFfiAddrB3Check {
  private PerfRtsFfiAddrB3Check() {}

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

  private static void refuses(String name, Class<? extends Throwable> type, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure), "threw " + failure);
      return;
    }
    check(name, false, "admitted");
  }

  private static void refusesMsg(
      String name, Class<? extends Throwable> type, String cause, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure)
          && failure.getMessage() != null && failure.getMessage().contains(cause),
          "threw " + failure);
      return;
    }
    check(name, false, "admitted");
  }

  // --- Regression: real-.class C2 budget oracle. ---

  /**
   * Hot entries: every method on the JIT-observed synchronous fast path
   * must carry zero {@code invokedynamic} string concats (all rendering
   * lives in the cold builders). Link-time, allocation-time, and
   * record-generated methods ({@code ByteArray#<init>}, {@code
   * PosixFdOps#bind/linkHandle}, {@code FfiDowncallBootstrap#planSite},
   * {@code PointerTarget#toString/hashCode/equals}) are not hot entries;
   * they still satisfy the size bound.
   */
  private static final Set<String> HOT_ENTRIES = Set.of(
      "Addr#profileOf", "Addr#box", "Addr#pure", "Addr#nativeAddr", "Addr#nullAddr",
      "Addr#managedAddr", "Addr#anchorReferent", "Addr#anchorReferentOwner",
      "Addr#plus", "Addr#plusAddr", "Addr#plusCarrier", "Addr#minus", "Addr#minusPlus",
      "Addr#minusByPlus", "Addr#minusAddr", "Addr#minusCarrier", "Addr#minusPlusCarrier",
      "Addr#minusByPlusCarrier", "Addr#eq", "Addr#eqCarrier", "Addr#eqAddr",
      "Addr#eqPlusCarrier", "Addr#eqPlus", "Addr#lt", "Addr#le", "Addr#gt", "Addr#ge",
      "Addr#ltAddr", "Addr#leAddr", "Addr#gtAddr", "Addr#geAddr",
      "Addr#ltPlus", "Addr#lePlus", "Addr#gtPlus", "Addr#gePlus",
      "Addr#ltByPlus", "Addr#leByPlus", "Addr#gtByPlus", "Addr#geByPlus",
      "Addr#rem", "Addr#remAddr", "Addr#elementAddress", "Addr#elementAddressStatic",
      "Addr#checkedAdd", "Addr#checkedElement", "Addr#byteAddress", "Addr#byteAddressStatic",
      "Addr#requireCompatible", "Addr#requireCompatibleStatic", "Addr#refuseIfStatic",
      "Addr#require", "Addr#refuseIfStaticOwner", "Addr#requireOwner",
      "Addr#requireOpenOwner", "Addr#requireOpenOwnerStatic", "Addr#openNative",
      "Addr#openNativeStatic", "Addr#plusValidate", "Addr#plusValidateStatic",
      "Addr#validatePlusLane", "Addr#validatePlusCarrier", "Addr#effToken",
      "Addr#wordBits", "Addr#wordBitsAt", "Addr#wordBitsStatic", "Addr#wordBitsValidated",
      "Addr#carrierBits", "Addr#readInt8Off", "Addr#readInt8OffPlus", "Addr#readCharOff",
      "Addr#readWideCharOff", "Addr#readWideCharOffPlus", "Addr#writeWideCharOff",
      "Addr#writeWideCharOffPlus", "Addr#readInt16Off", "Addr#readInt16OffAt",
      "Addr#readInt16OffAtPlus", "Addr#readInt16OffPlus", "Addr#readInt32Off",
      "Addr#readInt32OffAt", "Addr#readInt32OffAtPlus", "Addr#readInt64Off",
      "Addr#readInt64OffAt", "Addr#readInt64OffAtPlus", "Addr#readInt64OffPlus",
      "Addr#readPlusUint8Off", "Addr#readWord8Off", "Addr#writeInt8Off",
      "Addr#writeInt8OffPlus", "Addr#writeInt16Off", "Addr#writeInt16OffAt",
      "Addr#writeInt16OffAtPlus", "Addr#writeInt16OffPlus", "Addr#writeInt32Off",
      "Addr#writeInt32OffAt", "Addr#writeInt32OffAtPlus", "Addr#writeInt64Off",
      "Addr#writeInt64OffAt", "Addr#writeInt64OffAtPlus", "Addr#writeInt64OffPlus",
      "Addr#fastReadWord8", "Addr#fastReadWord8AsLong", "Addr#fastWriteWord8",
      "Addr#fastReadInt32", "Addr#fastWriteInt32", "Addr#fastReadInt64",
      "Addr#fastWriteInt64", "Addr#checkFastSpan", "Addr#validateSpan",
      "Addr#readAddrOff", "Addr#readAddrOffAt", "Addr#readAddrOffByteOffset",
      "Addr#readNativeBytes", "Addr#writeNativeBytes", "Addr#setRange",
      "Addr#atomicLane", "Addr#atomicReadWord", "Addr#atomicWriteWord",
      "Addr#casWord", "Addr#fetchAddWord", "Addr#fetchXorWord",
      "Addr#memchrCarrier", "Addr#memchrNativeBulk", "Addr#memchrStaticScan",
      "Addr#memchrSwarHit", "Addr#sumBytes", "Addr#popCountWords", "Addr#indexOfByte",
      "Addr#xorWords", "Addr#sumStaticBytes", "Addr#scanStaticBytes",
      "Addr#staticPayload", "Addr#staticBytes", "Addr#installPointerCells",
      "Addr#asNativeOffset", "Addr#asPureToken", "Addr#toInt", "Addr#fromInt",
      "Addr#refuseIfLiftedIntersect", "Addr#refuseIfLiftedIntersectStatic",
      "Addr#refuseLiftedOn", "Addr#indexCharOffAddr", "Addr#indexInt8OffAddr",
      "ByteArray#readInt8", "ByteArray#readInt16", "ByteArray#readInt32",
      "ByteArray#readInt64", "ByteArray#readFloat", "ByteArray#readDouble",
      "ByteArray#readInt8Slow", "ByteArray#readInt32Slow", "ByteArray#readInt64Slow",
      "ByteArray#writeInt8", "ByteArray#writeInt32", "ByteArray#writeInt64",
      "ByteArray#setRange", "ByteArray#setRangeSlow", "ByteArray#copy",
      "ByteArray#compare", "ByteArray#tryCompareFast", "ByteArray#copyRangeFast",
      "ByteArray#elemIndex", "ByteArray#elemIndexSlow", "ByteArray#atomicReadWord",
      "ByteArray#atomicWriteWord", "ByteArray#casWord", "ByteArray#casInt32",
      "ByteArray#casInt64", "ByteArray#fetchAddWord", "ByteArray#fetchXorWord",
      "ByteArray#length", "ByteArray#freeze",
      "ForeignPtrOps#addConcFinalizer", "ForeignPtrOps#addConcFinalizersChained",
      "ForeignPtrOps#resolveContents", "ForeignPtrOps#resolveOldList",
      "ForeignPtrOps#sharedEnv", "ForeignPtrOps#installArgsValid",
      "ForeignPtrOps#findContentsInN", "ForeignPtrOps#singleMutVarCell",
      "ForeignPtrOps#singleRefField", "ForeignPtrOps#nonCellField",
      "ForeignPtrOps#isContents",
      "ForeignPtrOps$DrainCode#run", "ForeignPtrOps$DrainCode#drainCase",
      "ForeignPtrOps$SeqCode#run", "ForeignPtrOps$SeqCode#step",
      "PosixFdOps#read", "PosixFdOps#write", "PosixFdOps#close", "PosixFdOps#dup",
      "PosixFdOps#dup2", "PosixFdOps#lseek", "PosixFdOps#ftruncate",
      "PosixFdOps#storageSlice", "PosixFdOps#checkedFd", "PosixFdOps#isNativeProfile",
      "PosixFdOps#selectNativeProfile", "PosixFdOps#seekSet", "PosixFdOps#seekCur",
      "PosixFdOps#seekEnd", "PosixFdOps#stripCapiPrefix", "PosixFdOps#boundLibrary",
      "UnsafeFfiFastPath#absFast", "UnsafeFfiFastPath#labsFast",
      "UnsafeFfiFastPath#llabsFast", "UnsafeFfiFastPath#fabsFast",
      "UnsafeFfiFastPath#isUnsafeFastEligible", "UnsafeFfiFastPath#isVerifiedLeafFast",
      "UnsafeFfiFastPath#resolveVerifiedLeaf", "UnsafeFfiFastPath#invokeVerifiedLeaf0L",
      "UnsafeFfiFastPath#invokeVerifiedLeaf1L", "UnsafeFfiFastPath#invokeVerifiedLeaf2L",
      "UnsafeFfiFastPath#isIntegralWordRep", "UnsafeFfiFastPath#linkVerifiedLeaf",
      "UnsafeFfiFastPath#preboundHandle", "UnsafeFfiFastPath#addConcFinalizerFast",
      "FfiDowncallBootstrap#bootstrapPlan0", "FfiDowncallBootstrap#bootstrapPlan1",
      "FfiDowncallBootstrap#bootstrapPlan2", "FfiDowncallBootstrap#bootstrapPlan3",
      "FfiDowncallBootstrap#bootstrapPlan4", "FfiDowncallBootstrap#bootstrapPlan5",
      "FfiDowncallBootstrap#bootstrapPlan6",
      "FfiDowncallBootstrap#bootstrapIsVerifiedLeaf", "FfiDowncallBootstrap#adapterFor",
      "FfiDowncallBootstrap#scalarAdapter", "FfiDowncallBootstrap#unboxedAdapterFor");

  private static final List<String> OWNED_CLASSES = List.of(
      "Addr", "Addr$Anchor", "Addr$Profile", "Addr$PointerTarget",
      "ByteArray", "ByteArray$Pin", "ByteArray$CountedLoopView", "ByteArray$CoverDoubt",
      "ForeignPtrOps", "ForeignPtrOps$DrainCode", "ForeignPtrOps$DrainEnv",
      "ForeignPtrOps$EnvCache", "ForeignPtrOps$SeqCode",
      "PosixFdOps", "PosixFdOps$Binding",
      "UnsafeFfiFastPath", "FfiDowncallBootstrap");

  private static Path classFile(String simple) throws Exception {
    URL base = PerfRtsFfiAddrB3Check.class.getResource("Addr.class");
    if (base == null || !"file".equals(base.getProtocol())) {
      throw new AssertionError("cannot locate real .class files (need file: cp, got " + base + ")");
    }
    Path dir = Path.of(base.toURI()).getParent();
    return dir.resolve(simple + ".class");
  }

  private static void sizeOracle() throws Exception {
    Map<String, List<String>> over = new HashMap<>();
    Map<String, List<String>> hotIndy = new HashMap<>();
    for (String simple : OWNED_CLASSES) {
      ClassModel cm = ClassFile.of().parse(classFile(simple));
      String owner = simple;
      for (MethodModel mm : cm.methods()) {
        String name = mm.methodName().stringValue();
        if (name.equals("<clinit>")) {
          continue;
        }
        // Record-generated carriers keep their synthesized bodies; they are
        // tiny and never hot entries.
        if (simple.equals("Addr$PointerTarget")
            && (name.equals("toString") || name.equals("hashCode") || name.equals("equals"))) {
          continue;
        }
        final int[] size = {0};
        final int[] indy = {0};
        mm.code().ifPresent((CodeModel code) -> {
          for (CodeElement e : code.elementList()) {
            if (e instanceof Instruction ic) {
              size[0] += ic.sizeInBytes();
              if (ic.opcode() == Opcode.INVOKEDYNAMIC) {
                indy[0]++;
              }
            }
          }
        });
        if (mm.code().isEmpty()) {
          continue;
        }
        String key = owner + "#" + name;
        if (size[0] > 325) {
          over.computeIfAbsent(owner, k -> new ArrayList<>()).add(key + "=" + size[0]);
        }
        if (HOT_ENTRIES.contains(key) && indy[0] != 0) {
          hotIndy.computeIfAbsent(owner, k -> new ArrayList<>()).add(key + " indy=" + indy[0]);
        }
      }
    }
    check("budget-no-over-325B", over.isEmpty(), over.toString());
    check("budget-hot-zero-indy", hotIndy.isEmpty(), hotIndy.toString());
  }

  // --- Shared fixtures. ---

  private static NativeSegment segment(long bytes) {
    return new NativeSegment(bytes);
  }

  private static Addr nativeAt(NativeSegment seg, long off) {
    return Addr.nativeAddr(seg, off);
  }

  private static Addr staticOf(byte... payload) {
    return Addr.staticBytes(payload);
  }

  /** Never-entered code for drain-env descriptors. */
  private static final class DummyCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("b3 dummy entered");
    }

    @Override
    public Info info(int label) {
      return DUMMY;
    }
  }

  private static final DummyCode DUMMY_CODE = new DummyCode();
  private static final Info DUMMY =
      Info.blockWithFormal(DUMMY_CODE, 0, Abi.FUNCTION, "b3-dummy", 0, 0, 0, 0, 0);

  // --- Positive (+): Addr factories, arithmetic, and lanes. ---

  private static void addrFactoryRows() {
    check("addr-null-singleton", Addr.nullAddr() == Addr.nullAddr());
    check("addr-pure-zero-singleton", Addr.pure(0L) == Addr.nullAddr());
    check("addr-pure-token", Addr.pure(7L).asPureToken() == 7L);
    Object ref = new Object();
    Addr m = Addr.managedAddr(ref);
    check("addr-managed-profile", m.profile() == Addr.Profile.MANAGED);
    check("addr-managed-minus-self", m.minus(m) == 0L);
    NativeSegment seg = segment(32);
    Addr n = nativeAt(seg, 8);
    check("addr-native-token", n.asNativeOffset() == 8L);
    check("addr-plus-pure", Addr.pure(10L).plus(5L).asPureToken() == 15L);
    check("addr-minus-pure", Addr.pure(10L).minus(Addr.pure(3L)) == 7L);
    check("addr-minus-plus-fused", Addr.pure(10L).minusPlus(Addr.pure(3L), 2L) == 9L);
    check("addr-minus-by-plus-fused", Addr.pure(10L).minusByPlus(Addr.pure(3L), 2L) == 5L);
    check("addr-2lane-minus", Addr.minusAddr(null, 10L, null, 3L) == 7L);
    check("addr-2lane-plus", Addr.plusAddr(null, 10L, 5L) == 15L);
    check("addr-lt-row", Addr.ltAddr(null, 1L, null, 2L) && !Addr.ltAddr(null, 2L, null, 1L));
    check("addr-ge-row", Addr.geAddr(null, 2L, null, 2L) && !Addr.geAddr(null, 1L, null, 2L));
    check("addr-rem-row", Addr.remAddr(null, 7L, 3L) == 1L);
  }

  private static void addrStaticRows() {
    Addr s = staticOf((byte) 1, (byte) 2, (byte) 0);
    check("addr-static-read", s.readInt8Off(0) == 1 && s.readInt8Off(2) == 0);
    check("addr-static-payload", java.util.Arrays.equals(s.staticPayload(), new byte[]{1, 2, 0}));
    check("addr-char-nul", s.readCharOff(3) == '\0' && s.readCharOff(1) == (char) 2);
    check("addr-static-8off",
        Addr.readInt8Off(s.owner, s.token, 1) == 2);
  }

  private static void addrNativeRows() {
    NativeSegment seg = segment(32);
    Addr.fastWriteWord8(seg, 0, (byte) 9);
    check("addr-native-rw8", Addr.fastReadWord8(seg, 0) == 9);
    Addr.fastWriteInt32(seg, 8, 0x01020304);
    check("addr-native-rw32", Addr.fastReadInt32(seg, 8) == 0x01020304);
    Addr.fastWriteInt64(seg, 16, 0x0102030405060708L);
    check("addr-native-rw64", Addr.fastReadInt64(seg, 16) == 0x0102030405060708L);
    Addr.validateSpan(seg, 0, 24, false);
    check("addr-validate-span", Addr.fastReadWord8(seg, 0) == 9);
    nativeAt(seg, 0).atomicWriteWord(42L);
    check("addr-atomic-rw", nativeAt(seg, 0).atomicReadWord() == 42L);
  }

  private static void addrPointerRows() {
    NativeSegment src = segment(16);
    // Zero word decodes to the null singleton after the span checks.
    src.setLongOpen(0, 0L);
    check("addr-readaddr-zero", Addr.readAddrOffAt(src, 0) == Addr.nullAddr());
    // Trusted install roundtrip: the published word resolves to the target.
    NativeSegment target = segment(16);
    long bits = target.baseAddress() + 0L;
    src.setLongOpen(0, bits);
    Addr.installPointerCells(src, Map.of(0L, new Addr.PointerTarget(target, 0L)));
    Addr got = Addr.readAddrOffAt(src, 0);
    check("addr-install-roundtrip", got.owner == target && got.token == 0L);
  }

  private static void addrKernelRows() {
    Addr base = staticOf((byte) 'h', (byte) 'e', (byte) 'l', (byte) 'l', (byte) 'o');
    Object found = Addr.memchrCarrier(base, 'l', 5);
    check("addr-memchr", found instanceof Addr a && a.token == base.token + 2);
    byte[] bytes = {1, 2, 3, 4};
    check("addr-sum", Addr.sumBytes(bytes, 0, 4) == 10L);
    check("addr-index", Addr.indexOfByte(bytes, 0, 4, (byte) 3) == 2);
    NativeSegment seg = segment(16);
    Addr.fastWriteInt64(seg, 0, -1L);
    check("addr-popcount", Addr.popCountWords(seg, 0, 1) == 64L);
    NativeSegment dst = segment(16);
    NativeSegment src = segment(16);
    Addr.fastWriteInt64(dst, 0, 0xFFL);
    Addr.fastWriteInt64(src, 0, 0x0FL);
    Addr.xorWords(dst, 0, src, 0, 1);
    check("addr-xor", Addr.fastReadInt64(dst, 0) == 0xF0L);
  }

  // --- Positive (+): ByteArray scalar, bulk, and atomic rows. ---

  private static void byteArrayRows() {
    ByteArray a = new ByteArray(16);
    a.writeInt8(0, (byte) 7);
    check("ba-scalar-8", a.readInt8(0) == 7);
    a.writeInt32(4, 0x01020304);
    check("ba-scalar-32", a.readInt32(4) == 0x01020304);
    a.writeInt64(8, 0x0102030405060708L);
    check("ba-scalar-64", a.readInt64(8) == 0x0102030405060708L);
    a.setRange(0, 4, (byte) 3);
    check("ba-setrange-fill", a.readInt8(2) == 3);
    ByteArray src = new ByteArray(8);
    ByteArray dst = new ByteArray(8);
    src.writeInt64(0, 0x1122334455667788L);
    ByteArray.copy(src, 0, dst, 0, 8);
    check("ba-copy", ByteArray.compare(src, 0, dst, 0, 8) == 0);
    dst.writeInt8(0, (byte) 0x11);
    src.writeInt8(0, (byte) 0x12);
    check("ba-compare-order", ByteArray.compare(src, 0, dst, 0, 8) > 0);
    ByteArray s = new ByteArray(8);
    s.writeInt8(5, (byte) 9);
    check("ba-elem-index", s.elemIndex(0, 8, (byte) 9) == 5
        && s.elemIndex(0, 5, (byte) 9) == -1);
    ByteArray w = new ByteArray(8);
    w.atomicWriteWord(0, 42L);
    check("ba-atomic-rw", w.atomicReadWord(0) == 42L);
    check("ba-atomic-cas", w.casWord(0, 42L, 43L) == 42L && w.atomicReadWord(0) == 43L);
  }

  // --- Positive (+): ForeignPtr fast-install decline lanes. ---

  private static final Scheduler SCHED = new Scheduler(1);

  /** A scheduler-rooted fiber (the only kind install validation accepts). */
  private static Fiber root() {
    return SCHED.newRoot(0, 1000, 64, false, DUMMY, false);
  }

  private static Info info(String name) {
    return Info.blockWithFormal(DUMMY_CODE, 0, Abi.FUNCTION, name, 0, 0, 0, 0, 0);
  }

  private static void foreignPtrRows() {
    Info fp = info("b3-fp");
    Info plain = info("b3-plain");
    Info malloc = info("b3-malloc");
    Info hask = info("b3-hask");
    Info noFin = info("b3-nofin");
    Info cFin = info("b3-cfin");
    Info cons = info("b3-cons");
    Object fin = new Object();
    Object nil = new Object();
    Object unit = new Object();
    Object noFinStatic = new Object();
    check("fptr-fallback-const", ForeignPtrOps.FALLBACK == -1);
    // Null fiber declines before any shape work.
    check("fptr-decline-null-fiber",
        ForeignPtrOps.addConcFinalizer(
                null, new Object(), fin, fp, plain, malloc, hask, noFin, cFin, cons,
                nil, unit, noFinStatic)
            == ForeignPtrOps.FALLBACK);
    // Unevaluated (non-Con) contents decline to the worker body.
    check("fptr-decline-garbage-contents",
        ForeignPtrOps.addConcFinalizer(
                root(), new Object(), fin, fp, plain, malloc, hask, noFin, cFin, cons,
                nil, unit, noFinStatic)
            == ForeignPtrOps.FALLBACK);
    // A Con carrying an unrelated info also declines (no contents match).
    check("fptr-decline-unrelated-con",
        ForeignPtrOps.addConcFinalizer(
                root(), new Con.R1(info("b3-other"), new Object()), fin, fp, plain,
                malloc, hask, noFin, cFin, cons, nil, unit, noFinStatic)
            == ForeignPtrOps.FALLBACK);
  }

  // --- Positive (+): Posix constants and prefix rows. ---

  private static void posixRows() {
    check("posix-espipe", PosixFdOps.ESPIPE == 29);
    check("posix-seek-consts",
        PosixFdOps.seekSet() == 0 && PosixFdOps.seekCur() == 1 && PosixFdOps.seekEnd() == 2);
    check("posix-strip-prefix", "read".equals(PosixFdOps.stripCapiPrefix("capiZCread")));
    check("posix-strip-plain", "read".equals(PosixFdOps.stripCapiPrefix("read")));
    check("posix-strip-null", "".equals(PosixFdOps.stripCapiPrefix(null)));
  }

  // --- Positive (+): FFI eligibility, shape, and bootstrap rows. ---

  private static void ffiRows() {
    boolean linked = UnsafeFfiFastPath.preboundHandle("abs") != null;
    check("ffi-eligible-abs-linked",
        UnsafeFfiFastPath.isUnsafeFastEligible("abs", "int32->int32", "unsafe", false, false)
            == linked);
    check("ffi-eligible-safe-no",
        !UnsafeFfiFastPath.isUnsafeFastEligible("abs", "int32->int32", "safe", false, false));
    check("ffi-eligible-dynamic-no",
        !UnsafeFfiFastPath.isUnsafeFastEligible("abs", "int32->int32", "unsafe", true, false));
    check("ffi-eligible-unknown-no",
        !UnsafeFfiFastPath.isUnsafeFastEligible("nope", "int32->int32", "unsafe", false, false));
    check("ffi-eligible-interruptible-no",
        !UnsafeFfiFastPath.isUnsafeFastEligible(
            "abs", "int32->int32", "interruptible", false, false));
    try {
      int v = UnsafeFfiFastPath.absFast(-3);
      check("ffi-abs-value", linked && v == 3);
    } catch (IllegalStateException e) {
      check("ffi-abs-unlinked", !linked && e.getMessage() != null
          && e.getMessage().contains("no linked handle"));
    }
    MethodHandle r1 = UnsafeFfiFastPath.resolveVerifiedLeaf("abs", "int32->int32");
    MethodHandle r2 = UnsafeFfiFastPath.resolveVerifiedLeaf("abs", "int32->int32");
    check("ffi-resolve-stable", r1 == r2);
    check("ffi-bootstrap-names",
        FfiDowncallBootstrap.ALLOWED_BOOTSTRAPS.contains("bootstrapPlan0")
            && FfiDowncallBootstrap.ALLOWED_BOOTSTRAPS.contains("bootstrapIsVerifiedLeaf")
            && FfiDowncallBootstrap.BOOTSTRAP_DESC.equals(
                "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;"
                    + "Ljava/lang/invoke/MethodType;Ljava/lang/String;)Ljava/lang/invoke/CallSite;"));
    check("ffi-adapter-shape",
        "scalar-2".equals(FfiDowncallBootstrap.adapterShapeForTest(
            MethodType.methodType(long.class, long.class, long.class)))
            && "boxed".equals(FfiDowncallBootstrap.adapterShapeForTest(
                MethodType.methodType(long.class, long.class, long.class,
                    long.class, long.class, long.class))));
  }

  // --- Negative (-): Addr refusals, exact classes and messages. ---

  private static void addrNegativeRows() {
    refusesMsg("neg-addr-unknown-owner", IllegalStateException.class, "unknown owner",
        () -> Addr.profileOf(new Object()));
    refusesMsg("neg-minus-null", IllegalStateException.class, "with null Addr",
        () -> Addr.pure(1L).minus(null));
    refusesMsg("neg-minus-cross", IllegalStateException.class, "cross-profile",
        () -> Addr.pure(1L).minus(nativeAt(segment(16), 0)));
    refusesMsg("neg-minus-static", IllegalStateException.class, "static Addr# byte region",
        () -> staticOf((byte) 1).minus(staticOf((byte) 2)));
    Object a = new Object();
    Object b = new Object();
    refusesMsg("neg-managed-cross", IllegalStateException.class, "distinct managed originals",
        () -> Addr.managedAddr(a).minus(Addr.managedAddr(b)));
    NativeSegment seg = segment(16);
    // Fresh segments are never native-touched, so an unregistered nonzero
    // word refuses even though the flag state below does not matter here.
    seg.setLongOpen(0, 0x12345678L);
    refusesMsg("neg-readaddr-unregistered", IllegalStateException.class,
        "unregistered pointer cell", () -> Addr.readAddrOffAt(seg, 0));
    refusesMsg("neg-readaddr-span", IndexOutOfBoundsException.class, "cell out of span",
        () -> Addr.readAddrOffAt(seg, 1000));
    refusesMsg("neg-validate-span-neg", IndexOutOfBoundsException.class, "negative length",
        () -> Addr.validateSpan(seg, 0, -1, false));
    refusesMsg("neg-validate-span-pure", IllegalStateException.class, "NATIVE segment or STATIC",
        () -> Addr.validateSpan(null, 0, 4, false));
    refusesMsg("neg-validate-span-overrun", IndexOutOfBoundsException.class, "over a NATIVE span",
        () -> Addr.validateSpan(seg, 0, 1000, false));
    refusesMsg("neg-fast-oob", IndexOutOfBoundsException.class, "over",
        () -> Addr.fastReadWord8(seg, 1000));
    refusesMsg("neg-atomic-unaligned", IndexOutOfBoundsException.class, "unaligned lane",
        () -> nativeAt(seg, 1).atomicReadWord());
    refusesMsg("neg-install-null-src", IllegalStateException.class, "closed or missing",
        () -> Addr.installPointerCells(null, Map.of()));
    refusesMsg("neg-install-null-cells", IllegalStateException.class, "null cells",
        () -> Addr.installPointerCells(seg, null));
    refusesMsg("neg-install-span", IndexOutOfBoundsException.class, "out of span",
        () -> Addr.installPointerCells(
            seg, Map.of(1000L, new Addr.PointerTarget(seg, 0L))));
    refusesMsg("neg-static-write", IllegalStateException.class, "writable NATIVE",
        () -> Addr.fastWriteWord8(staticOf((byte) 1), 0, (byte) 2));
  }

  // --- Negative (-): ByteArray refusals. ---

  private static void byteArrayNegativeRows() {
    ByteArray a = new ByteArray(8);
    ByteArray b = new ByteArray(8);
    refusesMsg("neg-ba-copy-neg", IndexOutOfBoundsException.class, "copy n=",
        () -> ByteArray.copy(a, 0, b, 0, -1));
    refusesMsg("neg-ba-compare-neg", IndexOutOfBoundsException.class, "compare n=",
        () -> ByteArray.compare(a, 0, b, 0, -1));
    refusesMsg("neg-ba-oob", IndexOutOfBoundsException.class, "of",
        () -> a.readInt8(1000));
  }

  // --- Negative (-): Posix and FFI refusals. ---

  private static void posixNegativeRows() {
    // Bind once (idempotent): the fd-lane and storage refusals below run
    // after the link step, exactly like production syscalls.
    PosixFdOps.selectNativeProfile();
    NativeSegment seg = segment(16);
    Addr buf = nativeAt(seg, 0);
    refusesMsg("neg-posix-fd-lane", IllegalStateException.class, "outside the int32 lane",
        () -> PosixFdOps.read(1L << 40, buf, 1));
    refusesMsg("neg-posix-pure", IllegalStateException.class, "not a NATIVE Addr",
        () -> PosixFdOps.read(3, Addr.pure(0), 1));
    refusesMsg("neg-posix-null", IllegalStateException.class, "with null Addr",
        () -> PosixFdOps.read(3, null, 1));
  }

  private static void ffiNegativeRows() {
    refusesMsg("neg-ffi-invoke-null", IllegalStateException.class, "no verified-leaf handle",
        () -> UnsafeFfiFastPath.invokeVerifiedLeaf0L(null, "s", "int32->int32"));
    refusesMsg("neg-ffi-invoke-null-1", IllegalStateException.class, "no verified-leaf handle",
        () -> UnsafeFfiFastPath.invokeVerifiedLeaf1L(null, "s", "int32->int32", 1L));
  }

  /**
   * Explicit raw-word lane (runs under {@code allowUserFfi=true}): a
   * C-written word in a native-touched owner decodes as a NATIVE external
   * borrow, while an untouched owner still refuses. Saved/restored around
   * the section so ambient mode never leaks into the strict legs.
   */
  private static void rawBorrowRows() {
    String saved = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      NativeSegment touched = segment(16);
      touched.markNativeTouched();
      touched.setLongOpen(0, 0x12345678L);
      Addr got = Addr.readAddrOffAt(touched, 0);
      check("addr-raw-unregistered-borrow", got.profile() == Addr.Profile.NATIVE);
      NativeSegment fresh = segment(16);
      fresh.setLongOpen(0, 0x12345678L);
      refusesMsg("neg-readaddr-untouched-true", IllegalStateException.class,
          "unregistered pointer cell", () -> Addr.readAddrOffAt(fresh, 0));
    } finally {
      if (saved == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", saved);
      }
    }
  }

  private static void run() throws Exception {
    sizeOracle();
    String saved = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "false");
    try {
      addrFactoryRows();
      addrStaticRows();
      addrNativeRows();
      addrPointerRows();
      addrKernelRows();
      byteArrayRows();
      foreignPtrRows();
      posixRows();
      ffiRows();
      addrNegativeRows();
      byteArrayNegativeRows();
      posixNegativeRows();
      ffiNegativeRows();
    } finally {
      if (saved == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", saved);
      }
    }
    rawBorrowRows();
    System.out.println("b3-ffiaddr checks done passed=" + passed);
    if (!FAILURES.isEmpty()) {
      System.out.println("FAILURES: " + FAILURES);
      System.exit(1);
    }
  }

  public static void main(String[] args) throws Exception {
    run();
  }
}
