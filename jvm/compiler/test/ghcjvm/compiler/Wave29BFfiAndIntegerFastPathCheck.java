// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Con;
import ghcjvm.rts.DeviceErrno;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.FfiDowncallBootstrap;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsArray;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.StaticCLeafVerifier;
import ghcjvm.rts.Stop;
import ghcjvm.rts.ThreadId;
import ghcjvm.rts.ThreadObserveOps;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.invoke.CallSite;
import java.lang.invoke.ConstantCallSite;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.math.BigInteger;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;

/**
 * Wave 29B verification check:
 * <ul>
 *   <li>(1) {@link FfiDowncallBootstrap} adapts verified C leaves to W21-4
 *       32-bit/narrow {@code (int)int}, {@code (int,int)int}, and {@code (int)void}
 *       call-site descriptors via {@code MethodHandles.explicitCastArguments},
 *       skipping {@code invokeForeignPlan<N>L} carrier/errno work while matching
 *       signed/unsigned boundary values bit-for-bit.</li>
 *   <li>(2) {@link ThreadObserveOps#listThreads} clones the scheduler's
 *       epoch-cached {@code Object[]} holder snapshot into a fresh frozen
 *       {@link HsArray} (validating epoch invalidation on spawn AND zero
 *       {@code ArrayStoreException} if {@code unsafeThawArray#} mutates a slot
 *       with a non-{@code ThreadId} closure).</li>
 *   <li>(3) {@link BigNatIntrinsic} emits inline {@code IS} fast paths for
 *       {@code integerFromInt#}, {@code integerFromWord#}, {@code integerQuot},
 *       {@code integerDiv}, {@code integerQuotRem#}, and {@code integerDivMod#},
 *       passing {@link Loader#check} and matching {@link BigInteger} across
 *       positive, negative, {@code 2^63} unsigned, and {@code Long.MIN_VALUE / -1}
 *       overflow cases.</li>
 * </ul>
 */
public final class Wave29BFfiAndIntegerFastPathCheck {
  private static int checks;

  private static void check(String label, boolean cond, String detail) {
    checks++;
    if (!cond) {
      throw new AssertionError(
          "Wave29BFfiAndIntegerFastPathCheck failed: " + label + " (" + detail + ")");
    }
  }

  public static void main(String[] args) throws Throwable {
    checkFfiNarrowLeafAdaptation();
    checkListThreadsEpochCloneAndUnsafeThawSafety();
    checkBigNatIsFastPaths();
    System.out.println("Wave29BFfiAndIntegerFastPathCheck OK (" + checks + " checks)");
  }

  // --------------------------------------------------- 1. FFI narrow leaf adaptation

  private static final String C_LEAF_SRC =
      """
      #include <stdint.h>
      uint32_t bench_transform(uint32_t x) { return x * 2654435761u + 1013904223u; }
      int32_t w29b_i32_add(int32_t a, int32_t b) { return (int32_t)((uint32_t)a + (uint32_t)b); }
      uint8_t w29b_u8_not(uint8_t x) { return (uint8_t)(~x); }
      int8_t w29b_i8_neg(int8_t x) { return (int8_t)(-(uint8_t)x); }
      void w29b_void_leaf(int32_t x) { (void)x; }
      """;

  private static String findCc() {
    for (String cand : new String[] {"cc", "clang", "gcc"}) {
      for (String dir : System.getenv("PATH").split(java.io.File.pathSeparator)) {
        Path p = Path.of(dir, cand);
        if (Files.isExecutable(p)) {
          return p.toString();
        }
      }
    }
    throw new IllegalStateException("no C compiler on PATH");
  }

  private static void checkFfiNarrowLeafAdaptation() throws Throwable {
    String prevLibs = System.getProperty("ghcjvm.user.libs");
    String prevAllow = System.getProperty("ghcjvm.allowUserFfi");
    try {
      boolean darwin =
          System.getProperty("os.name", "").toLowerCase(Locale.ROOT).contains("mac");
      Path dir = Files.createTempDirectory("w29b-leaf-");
      Path cSrc = dir.resolve("w29bleaf.c");
      Files.writeString(cSrc, C_LEAF_SRC);
      Path dylib = dir.resolve(darwin ? "libw29bleaf.dylib" : "libw29bleaf.so");
      List<String> cmd = new ArrayList<>();
      cmd.add(findCc());
      if (darwin) {
        cmd.addAll(List.of("-dynamiclib", "-O2", "-o", dylib.toString(), cSrc.toString()));
      } else {
        cmd.addAll(List.of("-shared", "-fPIC", "-O2", "-o", dylib.toString(), cSrc.toString()));
      }
      Process proc = new ProcessBuilder(cmd).redirectErrorStream(true).start();
      String out = new String(proc.getInputStream().readAllBytes());
      int rc = proc.waitFor();
      check("C leaf library compiled", rc == 0, out);

      System.setProperty("ghcjvm.user.libs", dylib.toString());
      System.setProperty("ghcjvm.allowUserFfi", "true");

      check(
          "bench_transform verified leaf",
          StaticCLeafVerifier.isVerifiedErrnoFreeLeaf(dylib, "bench_transform"),
          dylib.toString());

      MethodHandles.Lookup lookup = MethodHandles.lookup();
      CallSite benchSite =
          FfiDowncallBootstrap.bootstrapPlan1(
              lookup,
              "bench_transform",
              MethodType.methodType(int.class, int.class),
              "word32->word32");
      check("bench_transform ConstantCallSite", benchSite instanceof ConstantCallSite, "");
      check(
          "bench_transform adapted to (int)int",
          benchSite.getTarget().type().equals(MethodType.methodType(int.class, int.class)),
          String.valueOf(benchSite.getTarget().type()));

      DeviceErrno.set(73);
      long sum = 0L;
      for (int i = 0; i < 10_000; i++) {
        int raw = (int) benchSite.getTarget().invokeExact(670615 + i);
        sum += Integer.toUnsignedLong(raw);
      }
      check(
          "bench_transform 10k unsigned sum matches oracle",
          sum == 21_475_849_766_360L,
          "sum=" + sum);
      check(
          "adapted leaf skipped carrier errno overwrite",
          DeviceErrno.get() == 73,
          "errno=" + DeviceErrno.get());
      DeviceErrno.set(0);

      CallSite i32Add =
          FfiDowncallBootstrap.bootstrapPlan2(
              lookup,
              "w29b_i32_add",
              MethodType.methodType(int.class, int.class, int.class),
              "int32,int32->int32");
      int r1 = (int) i32Add.getTarget().invokeExact(Integer.MAX_VALUE, 1);
      check("i32_add wraps to Integer.MIN_VALUE", r1 == Integer.MIN_VALUE, "got=" + r1);
      int r2 = (int) i32Add.getTarget().invokeExact(-100, 42);
      check("i32_add negative sum", r2 == -58, "got=" + r2);

      CallSite u8Site =
          FfiDowncallBootstrap.bootstrapPlan1(
              lookup, "w29b_u8_not", MethodType.methodType(int.class, int.class), "word8->word8");
      int u8 = (int) u8Site.getTarget().invokeExact(0);
      check("u8_not(0) zero-extended to 255", u8 == 255, "got=" + u8);

      CallSite i8Site =
          FfiDowncallBootstrap.bootstrapPlan1(
              lookup, "w29b_i8_neg", MethodType.methodType(int.class, int.class), "int8->int8");
      int i8 = (int) i8Site.getTarget().invokeExact(1);
      check("i8_neg(1) sign-extended to -1", i8 == -1, "got=" + i8);

      CallSite voidSite =
          FfiDowncallBootstrap.bootstrapPlan1(
              lookup, "w29b_void_leaf", MethodType.methodType(void.class, int.class), "int32->void");
      DeviceErrno.set(91);
      voidSite.getTarget().invokeExact(12345);
      check(
          "void leaf skipped carrier errno overwrite",
          DeviceErrno.get() == 91,
          "errno=" + DeviceErrno.get());
      DeviceErrno.set(0);
    } finally {
      if (prevLibs == null) {
        System.clearProperty("ghcjvm.user.libs");
      } else {
        System.setProperty("ghcjvm.user.libs", prevLibs);
      }
      if (prevAllow == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prevAllow);
      }
    }
  }

  // -------------------------------------- 2. ThreadObserveOps.listThreads + HsArray

  private static void checkListThreadsEpochCloneAndUnsafeThawSafety() {
    Scheduler sched = new Scheduler(1);
    Fiber f1 = sched.newFiber(0);
    HsArray a1 = ThreadObserveOps.listThreads(sched);
    HsArray a2 = ThreadObserveOps.listThreads(sched);
    check("listThreads returns distinct HsArray per call", a1 != a2, "");
    check("listThreads frozen", a1.isFrozen() && a2.isFrozen(), "");
    check("listThreads length 1", a1.length() == 1 && a2.length() == 1, "len=" + a1.length());
    check(
        "listThreads canonical ThreadId identity",
        a1.read(0) == a2.read(0) && a1.read(0) == ThreadId.forFiber(f1),
        "");

    // Crucial regression check: unsafeThawArray# + writeArray# writes a non-ThreadId
    // Closure/Object directly into a1's backing array (MM-8) — must NOT throw
    // ArrayStoreException AND must NOT mutate a2 or the scheduler's cached snapshot!
    Object arbitraryThunk = new Object();
    a1.write(0, arbitraryThunk);
    check("unsafeThaw write accepts non-ThreadId element", a1.read(0) == arbitraryThunk, "");
    check("mutating a1 leaves a2 intact", a2.read(0) == ThreadId.forFiber(f1), "");
    HsArray a2b = ThreadObserveOps.listThreads(sched);
    check("mutating a1 leaves scheduler cached snapshot intact", a2b.read(0) == ThreadId.forFiber(f1), "");

    // Spawning a new fiber bumps census epoch and invalidates cached snapshot immediately.
    Fiber f2 = sched.newFiber(0);
    HsArray a3 = ThreadObserveOps.listThreads(sched);
    check("spawn bumps listThreads length to 2", a3.length() == 2, "len=" + a3.length());
    check("child ThreadId present", a3.read(1) == ThreadId.forFiber(f2), "");
  }

  // ------------------------------------------- 3. BigNatIntrinsic 1-limb IS fast paths

  private static final String INT_UNIT = "ghc-internal";
  private static final String INT_MOD = "GHC.Internal.Bignum.Integer";
  private static final String TYPES_MOD = "GHC.Internal.Types";

  private static Ident intGid(String mod, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", mod);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", INT_UNIT);
    return new Ident(Json.render(m), "binding", INT_UNIT, mod, "v", name, null, -1);
  }

  private static Ident intLid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  private static Ident intConId(String mod, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", mod);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", INT_UNIT);
    return new Ident(Json.render(m), "constructor", INT_UNIT, mod, "d", name, null, -1);
  }

  private static Ident intTyId(String mod, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", mod);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", INT_UNIT);
    return new Ident(Json.render(m), "tycon", INT_UNIT, mod, "t", name, null, -1);
  }

  private static Object boxBigInt(BigInteger v, Info isInfo, Info ipInfo, Info inInfo) {
    if (v.bitLength() <= 63) {
      return new Con.W1(isInfo, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(ipInfo, BigNatOps.fromBigInteger(v));
    }
    return new Con.R1(inInfo, BigNatOps.fromBigInteger(v.negate()));
  }

  private static BigInteger unboxBigInt(Object o) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    if (c instanceof Con.W1 w && c.info.tag == 1) {
      return BigInteger.valueOf(w.w0);
    }
    if (c instanceof Con.R1 r && r.r0 instanceof ByteArray ba) {
      BigInteger mag = BigNatOps.toBigInteger(ba);
      return c.info.tag == 2 ? mag : mag.negate();
    }
    throw new AssertionError("unexpected Integer closure: " + o);
  }

  private static void checkBigNatIsFastPaths() throws Exception {
    Ident intTy = intTyId(INT_MOD, "Integer");
    Ident cIS = intConId(INT_MOD, "IS");
    Ident cIP = intConId(INT_MOD, "IP");
    Ident cIN = intConId(INT_MOD, "IN");
    Ident pairTy = intTyId(TYPES_MOD, "(#,#)");
    Ident cPair = intConId(TYPES_MOD, "(#,#)");

    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(cIS.key(), new Constructor(cIS, intTy, 1, 1, List.of(Rep.INT), null));
    ctors.put(cIP.key(), new Constructor(cIP, intTy, 2, 1, List.of(Rep.UNLIFTED), null));
    ctors.put(cIN.key(), new Constructor(cIN, intTy, 3, 1, List.of(Rep.UNLIFTED), null));
    ctors.put(
        cPair.key(),
        new Constructor(cPair, pairTy, 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), "tuple"));

    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(intTy.key(), new TyConEntry(intTy, List.of(cIS, cIP, cIN), List.of(1, 2, 3)));
    tycons.put(pairTy.key(), new TyConEntry(pairTy, List.of(cPair), List.of(1)));

    List<Bind> binds = new ArrayList<>();

    Binder fInt = new Binder(intLid("xInt", 1), List.of(Rep.INT), false);
    binds.add(
        new Bind(
            new Binder(intGid(INT_MOD, "integerFromInt#"), List.of(Rep.LIFTED), true),
            new Closure(
                "reentrant",
                "none",
                List.of(),
                List.of(fInt),
                new ConE(cIS, List.of(new VarArg(fInt.id())), List.of()),
                List.of(Rep.LIFTED),
                false)));

    Binder fWord = new Binder(intLid("xWord", 2), List.of(Rep.WORD), false);
    Ident fwId = intGid(INT_MOD, "integerFromWord#");
    binds.add(
        new Bind(
            new Binder(fwId, List.of(Rep.LIFTED), true),
            new Closure(
                "reentrant",
                "none",
                List.of(),
                List.of(fWord),
                new App(fwId, List.of(new VarArg(fWord.id()))),
                List.of(Rep.LIFTED),
                false)));

    for (String singleDiv : List.of("integerQuot", "integerDiv")) {
      Binder a = new Binder(intLid(singleDiv + "_a", 10), List.of(Rep.LIFTED), false);
      Binder b = new Binder(intLid(singleDiv + "_b", 11), List.of(Rep.LIFTED), false);
      binds.add(
          new Bind(
              new Binder(intGid(INT_MOD, singleDiv), List.of(Rep.LIFTED), true),
              new Closure(
                  "reentrant",
                  "none",
                  List.of(),
                  List.of(a, b),
                  new App(a.id(), List.of()),
                  List.of(Rep.LIFTED),
                  false)));
    }

    for (String pairDiv : List.of("integerQuotRem#", "integerDivMod#")) {
      Binder a = new Binder(intLid(pairDiv + "_a", 20), List.of(Rep.LIFTED), false);
      Binder b = new Binder(intLid(pairDiv + "_b", 21), List.of(Rep.LIFTED), false);
      binds.add(
          new Bind(
              new Binder(intGid(INT_MOD, pairDiv), List.of(Rep.LIFTED), true),
              new Closure(
                  "reentrant",
                  "none",
                  List.of(),
                  List.of(a, b),
                  new ConE(cPair, List.of(new VarArg(a.id()), new VarArg(b.id())), List.of()),
                  List.of(Rep.LIFTED, Rep.LIFTED),
                  false)));
    }

    Doc doc =
        new Doc(
            INT_UNIT,
            INT_MOD,
            List.of(),
            List.of(new BindGroup(true, binds)),
            ctors,
            tycons,
            Map.of(),
            new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));

    Path tmpDir = Files.createTempDirectory("w29b-int-check");
    Path jsonPath = tmpDir.resolve("Integer.jstg.json");
    Files.writeString(jsonPath, Writer.write(doc));
    Map<String, byte[]> files = Main.compile(List.of(jsonPath));
    String clsEntry = "hs/ghc_internal/GHC/Internal/Bignum/Integer.class";
    byte[] bytes = files.get(clsEntry);
    if (bytes == null) {
      for (Map.Entry<String, byte[]> e : files.entrySet()) {
        if (e.getKey().endsWith(".class")) {
          bytes = e.getValue();
          break;
        }
      }
    }
    check("compiled Integer class present", bytes != null, String.valueOf(files.keySet()));

    ClassModel cm = ClassFile.of().parse(bytes);
    String internal = cm.thisClass().asInternalName();
    Loader.check(internal, internal, bytes);
    check("Loader.check accepted compiled Integer intrinsics", true, internal);

    int ldivs = 0;
    int lrems = 0;
    int floorDivs = 0;
    int floorMods = 0;
    int boxIsCalls = 0;
    for (MethodModel m : cm.methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof Instruction ins && ins.opcode() == Opcode.LDIV) {
          ldivs++;
        } else if (el instanceof Instruction ins && ins.opcode() == Opcode.LREM) {
          lrems++;
        } else if (el instanceof InvokeInstruction inv) {
          String owner = inv.method().owner().asInternalName();
          String name = inv.method().name().stringValue();
          if ("java/lang/Math".equals(owner) && "floorDiv".equals(name)) {
            floorDivs++;
          } else if ("java/lang/Math".equals(owner) && "floorMod".equals(name)) {
            floorMods++;
          } else if ("ghcjvm/rts/BigNatOps".equals(owner) && "boxIS".equals(name)) {
            boxIsCalls++;
          }
        }
      }
    }
    // Wave 29B single-division divMod: integerDivMod# divides once
    // (LDIV+LREM plus the O(1) truncating-to-flooring sign correction in
    // BigNatIntrinsic.emitQuotRemPairSpec) instead of the old two-call
    // floorDiv+floorMod form that paid two hardware divisions. So the
    // compiled unit carries LDIV x3 (quot, quotRem, divMod), LREM x2
    // (quotRem, divMod), floorDiv x1 (integerDiv single only) and zero
    // floorMod (no integerMod is bound in this unit). The flooring
    // semantics of the new shape are pinned by the 8 div/divMod value
    // cases below (negative dividends AND divisors, MIN_VALUE/-1 slow
    // leg), not by the redundant call shape.
    check("inline LDIV emitted for quot/quotRem/divMod", ldivs >= 3, "ldivs=" + ldivs);
    check("inline LREM emitted for quotRem/divMod", lrems >= 2, "lrems=" + lrems);
    check("inline Math.floorDiv emitted for div", floorDivs >= 1, "floorDivs=" + floorDivs);
    check("no Math.floorMod: divMod divides once (LDIV+LREM+sign adjust)", floorMods == 0,
        "floorMods=" + floorMods);
    check("inline BigNatOps.boxIS emitted across 5 IS-spec workers", boxIsCalls >= 7, "boxIS=" + boxIsCalls);

    Linker linker = new Linker(files);
    Info fromIntFn = linker.link(INT_MOD, "integerFromInt#", 1, List.of("int"), List.of("lifted"));
    Info fromWordFn = linker.link(INT_MOD, "integerFromWord#", 1, List.of("word"), List.of("lifted"));
    Info quotFn =
        linker.link(INT_MOD, "integerQuot", 2, List.of("lifted", "lifted"), List.of("lifted"));
    Info divFn =
        linker.link(INT_MOD, "integerDiv", 2, List.of("lifted", "lifted"), List.of("lifted"));
    Info qremFn =
        linker.link(
            INT_MOD, "integerQuotRem#", 2, List.of("lifted", "lifted"), List.of("lifted", "lifted"));
    Info dmodFn =
        linker.link(
            INT_MOD, "integerDivMod#", 2, List.of("lifted", "lifted"), List.of("lifted", "lifted"));

    Con sampleIs = (Con) evalWordToRef(fromIntFn, -42L);
    check("integerFromInt#(-42) == -42", unboxBigInt(sampleIs).equals(BigInteger.valueOf(-42L)), "");
    Info isInfo = sampleIs.info;

    Con samplePosWord = (Con) evalWordToRef(fromWordFn, 123456789L);
    check(
        "integerFromWord#(123456789) == IS 123456789",
        samplePosWord instanceof Con.W1
            && unboxBigInt(samplePosWord).equals(BigInteger.valueOf(123456789L)),
        "");

    Con highWord = (Con) evalWordToRef(fromWordFn, Long.MIN_VALUE);
    BigInteger twoPow63 = BigInteger.ONE.shiftLeft(63);
    check(
        "integerFromWord#(2^63) -> IP(2^63)",
        highWord instanceof Con.R1 && unboxBigInt(highWord).equals(twoPow63),
        String.valueOf(unboxBigInt(highWord)));
    Info ipInfo = highWord.info;
    Info inInfo = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

    long[][] cases = {
      {20L, 6L},
      {-7L, 3L},
      {7L, -3L},
      {-7L, -3L},
      {0L, 5L},
      {Long.MAX_VALUE, -7L},
      {Long.MIN_VALUE, 2L},
      {Long.MIN_VALUE, -1L},
    };
    for (long[] pair : cases) {
      BigInteger a = BigInteger.valueOf(pair[0]);
      BigInteger b = BigInteger.valueOf(pair[1]);
      Object ca = boxBigInt(a, isInfo, ipInfo, inInfo);
      Object cb = boxBigInt(b, isInfo, ipInfo, inInfo);

      BigInteger wantQuot = a.divide(b);
      BigInteger wantRem = a.remainder(b);
      BigInteger[] qr = a.divideAndRemainder(b);
      BigInteger wantDiv = qr[0];
      BigInteger wantMod = qr[1];
      if (qr[1].signum() != 0 && (qr[1].signum() < 0) != (b.signum() < 0)) {
        wantDiv = wantDiv.subtract(BigInteger.ONE);
        wantMod = wantMod.add(b);
      }

      BigInteger gotQuot = unboxBigInt(eval2RefTo1Ref(quotFn, ca, cb));
      BigInteger gotDiv = unboxBigInt(eval2RefTo1Ref(divFn, ca, cb));
      Object[] gotQR = eval2RefTo2Ref(qremFn, ca, cb);
      Object[] gotDM = eval2RefTo2Ref(dmodFn, ca, cb);

      String tag = pair[0] + "/" + pair[1];
      check("quot " + tag, gotQuot.equals(wantQuot), gotQuot + " != " + wantQuot);
      check("div " + tag, gotDiv.equals(wantDiv), gotDiv + " != " + wantDiv);
      check(
          "quotRem " + tag,
          unboxBigInt(gotQR[0]).equals(wantQuot) && unboxBigInt(gotQR[1]).equals(wantRem),
          unboxBigInt(gotQR[0]) + "," + unboxBigInt(gotQR[1]));
      check(
          "divMod " + tag,
          unboxBigInt(gotDM[0]).equals(wantDiv) && unboxBigInt(gotDM[1]).equals(wantMod),
          unboxBigInt(gotDM[0]) + "," + unboxBigInt(gotDM[1]));
    }
  }

  private static Object evalWordToRef(Info entry, long w) {
    Fiber f = new Fiber(10_000, 1024, true);
    f.pushInfo(Stop.frame(0, 1));
    f.w[0] = w;
    f.next = entry;
    int st = Dispatcher.run(f);
    check(
        "evalWordToRef DONE",
        st == Abi.DONE && f.faultMessage() == null,
        String.valueOf(f.faultMessage()));
    return f.r[0];
  }

  private static Object eval2RefTo1Ref(Info entry, Object a, Object b) {
    Fiber f = new Fiber(10_000, 1024, true);
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = a;
    f.r[1] = b;
    f.next = entry;
    int st = Dispatcher.run(f);
    check(
        "eval2RefTo1Ref DONE",
        st == Abi.DONE && f.faultMessage() == null,
        String.valueOf(f.faultMessage()));
    return f.r[0];
  }

  private static Object[] eval2RefTo2Ref(Info entry, Object a, Object b) {
    Fiber f = new Fiber(10_000, 1024, true);
    f.pushInfo(Stop.frame(0, 2));
    f.r[0] = a;
    f.r[1] = b;
    f.next = entry;
    int st = Dispatcher.run(f);
    check(
        "eval2RefTo2Ref DONE",
        st == Abi.DONE && f.faultMessage() == null,
        String.valueOf(f.faultMessage()));
    return new Object[] {f.r[0], f.r[1]};
  }
}
