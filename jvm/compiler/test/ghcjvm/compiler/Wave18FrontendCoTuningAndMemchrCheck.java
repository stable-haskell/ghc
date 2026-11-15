// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.MallocOps;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 18 Track W18-1: selective GHC frontend {@code -O2} pass co-tuning and
 * the owner-relative heap {@code memchr} compiler intrinsic.
 *
 * <p>Part A pins the {@link MemchrIntrinsic} contract without touching the
 * shared boot archive: the pure {@code matches} shape gates (covered labels
 * admit; wrong label/conv/safety/target/function flag/arity/result refuse),
 * the emitted bytecode (the intrinsic fires exactly one {@code
 * MallocOps.memchrOffset} call on the covered shape and stays off when
 * {@code -Dghcjvm.memchrIntrinsic=false}, keeping the legacy foreign path),
 * linked execution of the lowered code over a {@link NativeSegment} buffer
 * (found returns the owner-preserving {@code base.plus(rel)}, missing and
 * zero-length return {@code nullAddr#}), and the {@code MallocOps}
 * consumer contract the intrinsic relies on (needle {@code & 0xFF} masking,
 * {@code len == 0} answering {@code -1} without dereferencing, null and
 * over-range refusals).
 *
 * <p>Part B is the selective frontend co-tuning experiment. Using the pinned
 * {@code .build/frontend/bin/ghc-jvm-frontend} in an isolated temporary
 * directory (the shared {@code .build/boot-archive} is only read), it
 * compiles a two-module Haskell workload exercising dictionary-heavy
 * polymorphic loops ({@code -fdicts-strict}), recursive
 * {@code Maybe}/{@code Either}/tuple accumulators ({@code -fspec-constr}),
 * late demand-analysis shapes ({@code -flate-dmd-anal}), and foreign {@code
 * c_memchr} over {@code Ptr Word8} under three flag profiles (baseline
 * {@code -O1}, co-tuned {@code -O1} plus the three passes, full {@code
 * -O2}), then compiles each profile's JSTG end-to-end and runs it,
 * asserting byte-identical deterministic stdout and recording the exact
 * measured numbers (frontend time, JSTG/JAR sizes, wall time, warm
 * {@code ns/op}) in this check's stdout.
 *
 * <p>Exits nonzero on any failure.
 */
public final class Wave18FrontendCoTuningAndMemchrCheck {
  private Wave18FrontendCoTuningAndMemchrCheck() {}

  static final List<String> FAILURES = new ArrayList<>();

  static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("ok w18: " + name);
    } else {
      System.out.println("FAIL w18: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    partMatchesGates();
    partBytecodeIntrinsic();
    partMemchrContract();
    partCoTuneWiring();
    partCoTuneExperiment();
    System.out.println(
        "w18-note: GHC may sink free before pure minusAddr# (native-invisible; pinned JSTG"
            + " evidence in the W18-1 report), so the workload follows the ByteString"
            + " ForeignPtr+touch pattern: GC-managed owners never close, keeping"
            + " owner-preserving arithmetic exact without pinning or FFI downcalls.");
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n;
    try {
      n = run();
    } catch (Throwable t) {
      check("check runs", false, String.valueOf(t));
      n = FAILURES.size();
    }
    if (n != 0) {
      System.out.println("Wave18FrontendCoTuningAndMemchrCheck: " + n + " failures: " + FAILURES);
      System.exit(1);
    }
    System.out.println("Wave18FrontendCoTuningAndMemchrCheck: all checks passed");
  }

  // ------------------------------------------------------------- A1: gates

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", 0);
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static OpE foreignOp(
      String k, String label, String conv, String safety, String target, Boolean isFun,
      int arity, List<Rep> res) {
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < arity; i++) {
      args.add(new VarArg(lid("a" + i)));
    }
    return new OpE(new Op(k, label, "bytestring", conv, safety, target, isFun), args, res, null);
  }

  private static OpE memchrShape() {
    return foreignOp("foreign", "memchr", "ccall", "unsafe", "static", true, 4, List.of(Rep.ADDR));
  }

  private static void partMatchesGates() {
    check("w18: covered memchr admits", MemchrIntrinsic.matches(memchrShape()), "no match");
    check("w18: c_memchr alias admits",
        MemchrIntrinsic.matches(
            foreignOp("foreign", "c_memchr", "ccall", "unsafe", "static", true, 4,
                List.of(Rep.ADDR))),
        "no match");
    check("w18: bytestring shim admits",
        MemchrIntrinsic.matches(
            foreignOp("foreign", "hs_bytestring_memchr", "ccall", "unsafe", "static", true, 4,
                List.of(Rep.ADDR))),
        "no match");
    check("w18: memcpy refuses",
        !MemchrIntrinsic.matches(
            foreignOp("foreign", "memcpy", "ccall", "unsafe", "static", true, 4,
                List.of(Rep.ADDR))),
        "memcpy matched");
    check("w18: safe memchr refuses",
        !MemchrIntrinsic.matches(
            foreignOp("foreign", "memchr", "ccall", "safe", "static", true, 4, List.of(Rep.ADDR))),
        "safe matched");
    check("w18: capi memchr refuses",
        !MemchrIntrinsic.matches(
            foreignOp("foreign", "memchr", "capi", "unsafe", "static", true, 4, List.of(Rep.ADDR))),
        "capi matched");
    check("w18: dynamic memchr refuses",
        !MemchrIntrinsic.matches(
            foreignOp("foreign", "memchr", "ccall", "unsafe", "dynamic", true, 4,
                List.of(Rep.ADDR))),
        "dynamic matched");
    check("w18: non-function memchr refuses",
        !MemchrIntrinsic.matches(
            foreignOp("foreign", "memchr", "ccall", "unsafe", "static", false, 4,
                List.of(Rep.ADDR))),
        "non-function matched");
    check("w18: arity 3 refuses",
        !MemchrIntrinsic.matches(
            foreignOp("foreign", "memchr", "ccall", "unsafe", "static", true, 3,
                List.of(Rep.ADDR))),
        "arity 3 matched");
    check("w18: int result refuses",
        !MemchrIntrinsic.matches(
            foreignOp("foreign", "memchr", "ccall", "unsafe", "static", true, 4, List.of(Rep.INT))),
        "int result matched");
    check("w18: primop kind refuses",
        !MemchrIntrinsic.matches(
            foreignOp("primop", "memchr", "ccall", "unsafe", "static", true, 4,
                List.of(Rep.ADDR))),
        "primop kind matched");
    check("w18: intrinsic enabled by default", MemchrIntrinsic.enabled(), "kill-switch on");
  }

  // ------------------------------------------------- A2: bytecode + run

  private static final String MODULE = "W18M";

  private static Ident gid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", MODULE);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", MODULE, "v", name, null, -1);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Ident voidPrim() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "GHC.Internal.Prim");
    m.put("name", "void#");
    m.put("ns", "v");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "binding", "ghc-internal", "GHC.Internal.Prim", "v", "void#",
        null, -1);
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException("refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  /**
   * Synthetic {@code find base needle len token -> Addr#} over foreign
   * {@code memchr}: {@code CInt}-wide needle ({@code INT32}) and {@code
   * CSize}-wide length ({@code WORD64}), mirroring the real bytestring
   * declaration. {@code localToken} selects the local zero-width formal
   * (the common worker shape) versus the global {@code GHC.Internal.Prim
   * void#} the pinned frontend emits at saturated call sites.
   */
  private static Compiled compileFind(boolean localToken) throws Exception {
    Ident base = lid("base");
    Ident needle = lid("needle");
    Ident len = lid("len");
    Ident r = lid("r");
    List<Binder> formals = new ArrayList<>();
    formals.add(localBinder(base, List.of(Rep.ADDR)));
    formals.add(localBinder(needle, List.of(Rep.INT32)));
    formals.add(localBinder(len, List.of(Rep.WORD64)));
    List<Arg> call = new ArrayList<>();
    call.add(new VarArg(base));
    call.add(new VarArg(needle));
    call.add(new VarArg(len));
    Map<String, External> externals;
    if (localToken) {
      Ident stok = lid("stok");
      formals.add(new Binder(stok, List.of(), false));
      call.add(new VarArg(stok));
      externals = Map.of();
    } else {
      call.add(new VarArg(voidPrim()));
      externals = Map.of(voidPrim().key(), new External(voidPrim(), 0, "", "", List.of(), false));
    }
    Op foreign =
        new Op("foreign", "memchr", "bytestring", "ccall", "unsafe", "static", true);
    CaseE body =
        new CaseE(new OpE(foreign, call, List.of(Rep.ADDR), null), localBinder(r, List.of(Rep.ADDR)),
            new AltType("prim", 0, null, Rep.ADDR),
            List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))));
    Bind find =
        new Bind(topBinder(gid("find"), List.of(Rep.ADDR)),
            new Closure("reentrant", "none", List.of(), formals, body, List.of(Rep.ADDR), false));
    Doc doc = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(find))),
        Map.of(), Map.of(), externals, new Interface("x".repeat(32), Map.of()));
    return compileDoc(doc);
  }

  private static long countMemchrOffsets(byte[] bytes) throws Exception {
    ClassModel cm = ClassFile.of().parse(bytes);
    long n = 0;
    for (MethodModel mm : cm.methods()) {
      if (mm.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : mm.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.owner().asInternalName().equals("ghcjvm/rts/MallocOps")
            && inv.name().stringValue().equals("memchrOffset")) {
          n++;
        }
      }
    }
    return n;
  }

  private static Addr runFind(Compiled c, Addr base, long needle, long len, int arity)
      throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    // Arity counts formals including the zero-width State# token (the lane
    // strings cover value lanes only): 4 with a local token, 3 with the
    // global void# spelling.
    Info entry = new Linker(files).link(MODULE, "find", arity, List.of("addr", "int32", "word64"),
        List.of("addr"));
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = base;
    f.w[0] = needle;
    f.w[1] = len;
    f.next = entry;
    int status = Dispatcher.run(f);
    int yields = 0;
    while (status == Abi.YIELD) {
      yields++;
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage() + " yields=" + yields);
    }
    return (Addr) f.r[0];
  }

  private static void partBytecodeIntrinsic() {
    String prevFfi = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      Compiled local = compileFind(true);
      check("w18: intrinsic fires, local token",
          countMemchrOffsets(local.bytes()) == 1, "offsets=" + countMemchrOffsets(local.bytes()));
      Compiled global = compileFind(false);
      check("w18: intrinsic fires, global void# token",
          countMemchrOffsets(global.bytes()) == 1,
          "offsets=" + countMemchrOffsets(global.bytes()));
      try (NativeSegment seg = new NativeSegment(128)) {
        byte[] pattern = new byte[128];
        for (int i = 0; i < pattern.length; i++) {
          pattern[i] = (byte) ((i * 2 + 1) & 0xFF);
        }
        for (int p : new int[] {8, 25, 71}) {
          pattern[p] = (byte) 0x5A;
        }
        for (int i = 0; i < pattern.length; i++) {
          seg.setByte(i, pattern[i]);
        }
        Addr base = seg.addr(8);
        Addr found = runFind(local, base, 0x5A, 64, 4);
        check("w18: found is owner-preserving plus",
            found.eq(base.plus(0)) && found.eq(seg.addr(8)), "found=" + found);
        Addr shifted = seg.addr(9);
        Addr foundShifted = runFind(global, shifted, 0x5A, 64, 3);
        check("w18: shifted base composes", foundShifted.eq(shifted.plus(16)),
            "rel=" + (foundShifted.eq(shifted.plus(16)) ? "16" : String.valueOf(foundShifted)));
        Addr missing = runFind(local, base, 0x5C, 64, 4);
        check("w18: missing is nullAddr#", missing.eq(Addr.nullAddr()), "missing=" + missing);
        Addr empty = runFind(local, base, 0x5A, 0, 4);
        check("w18: empty is nullAddr#", empty.eq(Addr.nullAddr()), "empty=" + empty);
      }
      String prevMem = System.getProperty("ghcjvm.memchrIntrinsic");
      System.setProperty("ghcjvm.memchrIntrinsic", "false");
      try {
        Compiled legacy = compileFind(true);
        check("w18: kill-switch keeps legacy path",
            countMemchrOffsets(legacy.bytes()) == 0,
            "offsets=" + countMemchrOffsets(legacy.bytes()));
        try (NativeSegment seg = new NativeSegment(64)) {
          for (int i = 0; i < 64; i++) {
            seg.setByte(i, (byte) ((i * 2 + 1) & 0xFF));
          }
          seg.setByte(10, (byte) 0x5A);
          Addr base = seg.addr(0);
          Addr found = runFind(legacy, base, 0x5A, 64, 4);
          check("w18: legacy fallback agrees (FFM memchr)",
              found.eq(base.plus(10)), "found=" + found);
          Addr missing = runFind(legacy, base, 0x5C, 64, 4);
          check("w18: legacy missing is nullAddr#", missing.eq(Addr.nullAddr()),
              "missing=" + missing);
        }
      } finally {
        if (prevMem == null) {
          System.clearProperty("ghcjvm.memchrIntrinsic");
        } else {
          System.setProperty("ghcjvm.memchrIntrinsic", prevMem);
        }
      }
    } catch (Exception e) {
      check("w18: bytecode intrinsic runs", false, String.valueOf(e));
    } finally {
      if (prevFfi == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prevFfi);
      }
    }
  }

  // --------------------------------------------- A3: consumer contract

  private static boolean refusesMemchr(Object owner, long base, long len) {
    try {
      MallocOps.memchrOffset(owner, base, 0x5A, len);
      return false;
    } catch (IllegalStateException e) {
      return true;
    }
  }

  /**
   * The exact {@code MallocOps.memchrOffset} behaviors the intrinsic relies
   * on: needle masking, empty-span short-circuit (including on a null
   * owner), per-space scans, and loud fail-closed refusals. The exhaustive
   * alignment sweeps stay owned by the W16 verifier; these are the edges
   * the lowering's correctness depends on.
   */
  private static void partMemchrContract() {
    byte[] pattern = new byte[32];
    for (int i = 0; i < pattern.length; i++) {
      pattern[i] = (byte) ((i * 2 + 1) & 0xFF);
    }
    pattern[0] = (byte) 0x5A;
    pattern[17] = (byte) 0x5A;
    pattern[31] = (byte) 0x5A;
    ByteArray heap = new ByteArray(32);
    for (int i = 0; i < 32; i++) {
      heap.writeInt8(i, pattern[i]);
    }
    try (NativeSegment seg = new NativeSegment(32)) {
      for (int i = 0; i < 32; i++) {
        seg.setByte(i, pattern[i]);
      }
      check("w18: heap ByteArray found",
          MallocOps.memchrOffset(heap, 1, 0x5A, 31) == 16L, "rel!=16");
      check("w18: heap ByteArray missing",
          MallocOps.memchrOffset(heap, 1, 0x5C, 31) == -1L, "found phantom");
      check("w18: byte[] static literal found",
          MallocOps.memchrOffset(pattern, 0, 0x5A, 32) == 0L, "rel!=0");
      check("w18: segment found",
          MallocOps.memchrOffset(seg, 0, 0x5A, 32) == 0L, "rel!=0");
      check("w18: boxed NATIVE Addr found",
          MallocOps.memchrOffset(seg.addr(5), 0, 0x5A, 27) == 12L, "rel!=12");
      Addr stat = Addr.staticBytes(pattern);
      check("w18: boxed STATIC Addr found",
          MallocOps.memchrOffset(stat, 1, 0x5A, 31) == 16L, "rel!=16");
      check("w18: needle masked & 0xFF",
          MallocOps.memchrOffset(heap, 0, 0x15A, 32) == 0L, "mask!=0x5A");
      check("w18: len 0 answers -1 without deref",
          MallocOps.memchrOffset(heap, 0, 0x5A, 0) == -1L, "len0!= -1");
      check("w18: null owner len 0 answers -1",
          MallocOps.memchrOffset(null, 0, 0x5A, 0) == -1L, "null len0 faulted");
      check("w18: null owner len>0 fails closed", refusesMemchr(null, 0, 1), "null passed");
      check("w18: over-range fails closed", refusesMemchr(heap, 30, 10), "over-range passed");
      check("w18: negative base fails closed", refusesMemchr(heap, -1, 10), "negative passed");
    }
  }

  // --------------------------------------------- B0: wiring evidence

  private static void partCoTuneWiring() {
    check("w18: cotune flags pinned",
        SourceDriver.FRONTEND_COTUNE_FLAGS.equals(List.of(
            "-fdicts-strict", "-fspec-constr", "-flate-dmd-anal", "-funbox-small-strict-fields")),
        String.valueOf(SourceDriver.FRONTEND_COTUNE_FLAGS));
    check("w18: cotune env pinned",
        "GHC_JVM_FRONTEND_COTUNE".equals(SourceDriver.FRONTEND_COTUNE_ENV),
        SourceDriver.FRONTEND_COTUNE_ENV);
  }

  // --------------------------------------------- B: co-tuning experiment

  static final String KERNEL_HS =
      "{-# LANGUAGE ForeignFunctionInterface #-}\n"
          + "{-# LANGUAGE BangPatterns #-}\n"
          + "-- SPDX-License-Identifier: Apache-2.0\n"
          + "-- | W18-1 co-tuning workload kernels: dictionary-heavy polymorphic\n"
          + "-- numeric loops (-fdicts-strict), recursive Maybe/Either/tuple\n"
          + "-- accumulators (-fspec-constr), and foreign c_memchr over Ptr\n"
          + "-- Word8 in the ByteString.elemIndex style.\n"
          + "module W18Kernel\n"
          + "  ( polySumInt\n"
          + "  , polySumDouble\n"
          + "  , countEqInt\n"
          + "  , walkMaybe\n"
          + "  , mixEither\n"
          + "  , tupWalk\n"
          + "  , elemIndexMC\n"
          + "  , elemIndexEmpty\n"
          + "  , w18clock\n"
          + "  , benchOnce\n"
          + "  ) where\n"
          + "\n"
          + "import Data.List (foldl')\n"
          + "import Data.Word (Word8, Word64)\n"
          + "import Foreign.C.Types (CInt(..), CSize(..))\n"
          + "import Foreign.ForeignPtr (mallocForeignPtrBytes, withForeignPtr)\n"
          + "import Foreign.Ptr (Ptr, minusPtr, nullPtr)\n"
          + "import Foreign.Storable (pokeElemOff)\n"
          + "\n"
          + "foreign import ccall unsafe \"memchr\" c_memchr"
          + " :: Ptr Word8 -> CInt -> CSize -> IO (Ptr Word8)\n"
          + "foreign import ccall unsafe \"getMonotonicNSec\" c_clock :: IO Word64\n"
          + "\n"
          + "w18clock :: IO Word64\n"
          + "w18clock = c_clock\n"
          + "\n"
          + "{-# NOINLINE polySum #-}\n"
          + "polySum :: Num a => [a] -> a\n"
          + "polySum = foldl (+) 0\n"
          + "\n"
          + "polySumInt :: Int\n"
          + "polySumInt = polySum ([1 .. 20000] :: [Int])\n"
          + "\n"
          + "polySumDouble :: Double\n"
          + "polySumDouble = polySum (map fromIntegral ([1 .. 4000] :: [Int]))\n"
          + "\n"
          + "{-# NOINLINE countEq #-}\n"
          + "countEq :: Eq a => a -> [a] -> Int\n"
          + "countEq x = foldl' (\\n y -> if x == y then n + 1 else n) 0\n"
          + "\n"
          + "countEqInt :: Int\n"
          + "countEqInt = countEq (7 :: Int) ([1 .. 10000] ++ [7, 7, 7])\n"
          + "\n"
          + "{-# NOINLINE walkMaybe #-}\n"
          + "walkMaybe :: Int -> Maybe Int -> Int\n"
          + "walkMaybe 0 acc = case acc of\n"
          + "  Nothing -> 0\n"
          + "  Just m -> m\n"
          + "walkMaybe n acc = walkMaybe (n - 1) (case acc of\n"
          + "  Nothing -> Just n\n"
          + "  Just m -> Just (m + n))\n"
          + "\n"
          + "{-# NOINLINE mixEither #-}\n"
          + "mixEither :: Int -> Either Int Int -> Int\n"
          + "mixEither 0 e = either id id e\n"
          + "mixEither n e = mixEither (n - 1) (case e of\n"
          + "  Left l -> Right (l + n)\n"
          + "  Right r -> Left (r - n))\n"
          + "\n"
          + "{-# NOINLINE tupWalk #-}\n"
          + "tupWalk :: Int -> (Int, Int) -> Int\n"
          + "tupWalk 0 (!a, !b) = a + b\n"
          + "tupWalk n (!a, !b) = tupWalk (n - 1) (b, a + b)\n"
          + "\n"
          + "{-# NOINLINE elemIndexMC #-}\n"
          + "elemIndexMC :: Int -> Word8 -> IO Int\n"
          + "elemIndexMC n w = do\n"
          + "  fp <- mallocForeignPtrBytes n\n"
          + "  withForeignPtr fp $ \\p -> do\n"
          + "    let fill i\n"
          + "          | i >= n = return ()\n"
          + "          | otherwise = pokeElemOff p i"
          + " (fromIntegral ((i * 31 + 7) `mod` 251) :: Word8) >> fill (i + 1)\n"
          + "    fill 0\n"
          + "    q <- c_memchr p (fromIntegral w) (fromIntegral n)\n"
          + "    let !r = if q == nullPtr then -1 else q `minusPtr` p\n"
          + "    return r\n"
          + "\n"
          + "elemIndexEmpty :: IO Int\n"
          + "elemIndexEmpty = do\n"
          + "  fp <- mallocForeignPtrBytes 1\n"
          + "  withForeignPtr fp $ \\p -> do\n"
          + "    q <- c_memchr p 0 0\n"
          + "    let !t = if q == nullPtr then -1 else -2\n"
          + "    return t\n"
          + "\n"
          + "benchOnce :: IO (Int, Double, Int, Int, Int, Int, Int, Int, Int)\n"
          + "benchOnce = do\n"
          + "  f <- elemIndexMC 4096 0x5A\n"
          + "  m <- elemIndexMC 4096 0xFF\n"
          + "  e <- elemIndexEmpty\n"
          + "  return (polySumInt, polySumDouble, countEqInt,"
          + " walkMaybe 5000 Nothing, mixEither 2000 (Left 0),"
          + " tupWalk 90 (0, 1), f, m, e)\n";

  static final String MAIN_HS =
      "-- SPDX-License-Identifier: Apache-2.0\n"
          + "-- | W18-1 co-tuning workload entry: deterministic result lines\n"
          + "-- plus one self-measured warm ns/op line.\n"
          + "module Main (main) where\n"
          + "\n"
          + "import Control.Monad (replicateM_)\n"
          + "import Data.Word (Word64)\n"
          + "import W18Kernel\n"
          + "\n"
          + "warmupIters :: Int\n"
          + "warmupIters = 30\n"
          + "\n"
          + "timedIters :: Int\n"
          + "timedIters = 300\n"
          + "\n"
          + "main :: IO ()\n"
          + "main = do\n"
          + "  (a, b, c, d, e, f, g, h, i) <- benchOnce\n"
          + "  putStrLn (\"w18_poly_int=\" ++ show a)\n"
          + "  putStrLn (\"w18_poly_double=\" ++ show b)\n"
          + "  putStrLn (\"w18_count_eq=\" ++ show c)\n"
          + "  putStrLn (\"w18_maybe=\" ++ show d)\n"
          + "  putStrLn (\"w18_either=\" ++ show e)\n"
          + "  putStrLn (\"w18_tup=\" ++ show f)\n"
          + "  putStrLn (\"w18_memchr_found=\" ++ show g)\n"
          + "  putStrLn (\"w18_memchr_absent=\" ++ show h)\n"
          + "  putStrLn (\"w18_memchr_empty=\" ++ show i)\n"
          + "  replicateM_ warmupIters benchOnce\n"
          + "  t0 <- w18clock\n"
          + "  replicateM_ timedIters benchOnce\n"
          + "  t1 <- w18clock\n"
          + "  putStrLn (\"w18_ns_per_op=\""
          + " ++ show ((t1 - t0) `div` fromIntegral timedIters))\n";

  /** Deterministic stdout block: hand-verified kernel answers. */
  static final String EXPECTED_DET =
      "w18_poly_int=200010000\n"
          + "w18_poly_double=8002000.0\n"
          + "w18_count_eq=4\n"
          + "w18_maybe=12502500\n"
          + "w18_either=1000\n"
          + "w18_tup=7540113804746346429\n"
          + "w18_memchr_found=197\n"
          + "w18_memchr_absent=-1\n"
          + "w18_memchr_empty=-1\n";

  static Path firstPresent(Path... candidates) {
    for (Path p : candidates) {
      if (p != null && Files.isRegularFile(p)) {
        return p;
      }
    }
    return null;
  }

  static Path repoRoot() {
    try {
      Path cs =
          Path.of(
              Wave18FrontendCoTuningAndMemchrCheck.class
                  .getProtectionDomain()
                  .getCodeSource()
                  .getLocation()
                  .toURI());
      for (Path p = cs; p != null; p = p.getParent()) {
        if (Files.isRegularFile(p.resolve("Makefile"))
            && Files.isExecutable(p.resolve(".build/frontend/bin/ghc-jvm-frontend"))) {
          return p;
        }
      }
    } catch (Exception e) {
      check("w18: repo root resolves", false, String.valueOf(e));
    }
    Path cwd = Path.of("").toAbsolutePath();
    for (Path p = cwd; p != null; p = p.getParent()) {
      if (Files.isRegularFile(p.resolve("Makefile"))
          && Files.isExecutable(p.resolve(".build/frontend/bin/ghc-jvm-frontend"))) {
        return p;
      }
    }
    return null;
  }

  record ProcResult(int exit, String stdout, String stderr) {}

  static ProcResult runProcess(List<String> argv, Path cwd, Path home, long timeoutSeconds)
      throws Exception {
    ProcessBuilder pb = new ProcessBuilder(argv);
    pb.directory(cwd.toFile());
    Map<String, String> env = pb.environment();
    env.put("HOME", home.toString());
    env.put("TMPDIR", home.toString());
    pb.redirectErrorStream(false);
    Process proc = pb.start();
    java.io.ByteArrayOutputStream outBuf = new java.io.ByteArrayOutputStream();
    java.io.ByteArrayOutputStream errBuf = new java.io.ByteArrayOutputStream();
    Thread outDrain =
        new Thread(
            () -> {
              try {
                proc.getInputStream().transferTo(outBuf);
              } catch (java.io.IOException e) {
                // Stream closed; partial output stands.
              }
            },
            "w18-stdout-drain");
    outDrain.setDaemon(true);
    Thread errDrain =
        new Thread(
            () -> {
              try {
                proc.getErrorStream().transferTo(errBuf);
              } catch (java.io.IOException e) {
                // Stream closed; partial output stands.
              }
            },
            "w18-stderr-drain");
    errDrain.setDaemon(true);
    outDrain.start();
    errDrain.start();
    boolean done = proc.waitFor(timeoutSeconds, java.util.concurrent.TimeUnit.SECONDS);
    if (!done) {
      proc.destroyForcibly();
      proc.waitFor(30, java.util.concurrent.TimeUnit.SECONDS);
      throw new AssertionError("process timed out after " + timeoutSeconds + "s: " + argv.get(0));
    }
    outDrain.join(30000);
    errDrain.join(30000);
    return new ProcResult(
        proc.exitValue(), outBuf.toString(StandardCharsets.UTF_8), errBuf.toString(
            StandardCharsets.UTF_8));
  }

  static Map<String, byte[]> readJar(Path jar) throws Exception {
    Map<String, byte[]> entries = new LinkedHashMap<>();
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
      var it = jf.entries();
      while (it.hasMoreElements()) {
        var e = it.nextElement();
        if (!e.isDirectory()) {
          entries.put(e.getName(), jf.getInputStream(e).readAllBytes());
        }
      }
    }
    return entries;
  }

  static String lastLines(String text, int n) {
    String[] lines = text.split("\n", -1);
    int from = Math.max(0, lines.length - n);
    StringBuilder sb = new StringBuilder();
    for (int i = from; i < lines.length; i++) {
      if (sb.length() > 0) {
        sb.append("\\n");
      }
      sb.append(lines[i]);
    }
    return sb.toString();
  }

  private record Profile(String tag, String opt, List<String> extra) {}

  private static long dirJstgBytes(Path jstg) throws Exception {
    long total = 0;
    try (var stream = Files.list(jstg)) {
      for (Path p : stream.filter(q -> q.getFileName().toString().endsWith(".jstg.json")).toList()) {
        total += Files.size(p);
      }
    }
    return total;
  }

  private static Path scanPosiLib(Path root) {
    Path nativeDir = root.resolve(".build/boot-archive/native/native");
    Path darwin = nativeDir.resolve("darwin64/libposixsignal.dylib");
    Path linux = nativeDir.resolve("linux64/libposixsignal.so");
    Path found = firstPresent(darwin, linux);
    if (found != null) {
      return found;
    }
    try (var stream = Files.walk(nativeDir, 3)) {
      return stream
          .filter(p -> p.getFileName().toString().startsWith("libposixsignal"))
          .filter(Files::isRegularFile)
          .sorted()
          .findFirst()
          .orElse(null);
    } catch (Exception e) {
      return null;
    }
  }

  private static void partCoTuneExperiment() {
    Path root = repoRoot();
    check("w18: repo root resolves", root != null, "no ancestor carries Makefile + frontend");
    if (root == null) {
      return;
    }
    Path frontend = firstPresent(root.resolve(".build/frontend/bin/ghc-jvm-frontend"),
        root.resolve(".build/boot-archive/frontend/bin/ghc-jvm-frontend"));
    check("w18: frontend present", frontend != null, String.valueOf(root));
    if (frontend == null) {
      return;
    }
    Path bootJar = firstPresent(root.resolve(".build/boot-archive/boot-archive.jar"));
    check("w18: boot archive present", bootJar != null, String.valueOf(root));
    if (bootJar == null) {
      return;
    }
    Path docsDir = bootJar.getParent().resolve("docs");
    List<Path> baseDocs = new ArrayList<>();
    try (var stream = Files.list(docsDir)) {
      baseDocs =
          stream
              .filter(p -> p.getFileName().toString().endsWith(".jstg.json"))
              .sorted()
              .toList();
    } catch (Exception e) {
      check("w18: boot docs list", false, String.valueOf(e));
      return;
    }
    check("w18: boot docs present", baseDocs.size() >= 200, "count=" + baseDocs.size());
    if (baseDocs.size() < 200) {
      return;
    }
    Path rtsJar = root.resolve(".build/jvm/ghc-jvm-rts.jar");
    check("w18: rts jar present", Files.isRegularFile(rtsJar), String.valueOf(rtsJar));
    if (!Files.isRegularFile(rtsJar)) {
      return;
    }
    Path bcJar = root.resolve(".build/deps/bcprov-jdk18on-1.83.jar");
    Path posiLib = scanPosiLib(root);
    check("w18: native signal lib present", posiLib != null, String.valueOf(root));
    if (posiLib == null) {
      return;
    }
    Path work;
    try {
      work = Files.createTempDirectory("w18-cotune-").toAbsolutePath();
      Path src = work.resolve("src");
      Files.createDirectories(src);
      Files.writeString(src.resolve("W18Kernel.hs"), KERNEL_HS, StandardCharsets.UTF_8);
      Files.writeString(src.resolve("Main.hs"), MAIN_HS, StandardCharsets.UTF_8);
    } catch (Exception e) {
      check("w18: work dir stages", false, String.valueOf(e));
      return;
    }
    String prevFfi = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      Map<String, byte[]> bootEntries = readJar(bootJar);
      List<Profile> profiles = List.of(new Profile("O1", "-O1", List.of()),
          new Profile("O1-cotune", "-O1", SourceDriver.FRONTEND_COTUNE_FLAGS),
          new Profile("O2", "-O2", List.of()));
      List<String> dets = new ArrayList<>();
      for (Profile p : profiles) {
        try {
          dets.add(runProfile(frontend, baseDocs, bootEntries, rtsJar,
              bcJar, posiLib, work, p));
        } catch (Exception e) {
          check("w18: profile " + p.tag() + " runs", false, String.valueOf(e));
        }
      }
      if (dets.size() == profiles.size()) {
        boolean identical = dets.stream().distinct().count() == 1;
        check("w18: stdout byte-identical across profiles", identical,
            "distinct=" + dets.stream().distinct().count());
      }
    } catch (Exception e) {
      check("w18: experiment runs", false, String.valueOf(e));
    } finally {
      if (prevFfi == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prevFfi);
      }
    }
  }

  private static String runProfile(Path frontend, List<Path> baseDocs,
      Map<String, byte[]> bootEntries, Path rtsJar, Path bcJar, Path posiLib, Path work,
      Profile p) throws Exception {
    Path run = work.resolve("run-" + p.tag());
    Path jstgOut = run.resolve("jstg");
    Path ghcOut = run.resolve("ghc");
    Path src = work.resolve("src");
    Files.createDirectories(jstgOut);
    Files.createDirectories(ghcOut);
    List<String> feArgs = new ArrayList<>();
    feArgs.add(frontend.toString());
    feArgs.add("--jstg-out");
    feArgs.add(jstgOut.toString());
    feArgs.add(p.opt());
    feArgs.addAll(p.extra());
    feArgs.add("-no-link");
    feArgs.add("-outputdir");
    feArgs.add(ghcOut.toString());
    feArgs.add("Main.hs");
    feArgs.add("W18Kernel.hs");
    long feStart = System.nanoTime();
    ProcResult fe = runProcess(feArgs, src, run, 600);
    long feMs = (System.nanoTime() - feStart) / 1_000_000L;
    check("w18: frontend " + p.tag() + " exits 0", fe.exit() == 0,
        "exit=" + fe.exit() + " stderr=" + lastLines(fe.stderr(), 8));
    Path freshMain = jstgOut.resolve("Main.jstg.json");
    Path freshKernel = jstgOut.resolve("W18Kernel.jstg.json");
    check("w18: frontend " + p.tag() + " writes Main+Kernel",
        Files.isRegularFile(freshMain) && Files.isRegularFile(freshKernel),
        "main=" + Files.isRegularFile(freshMain) + " kernel=" + Files.isRegularFile(freshKernel));
    long jstgBytes = dirJstgBytes(jstgOut);
    List<Path> docs = new ArrayList<>(baseDocs);
    docs.add(freshMain);
    docs.add(freshKernel);
    long beStart = System.nanoTime();
    Map<String, byte[]> entries;
    try {
      entries = Main.compile(docs);
    } catch (Exception e) {
      check("w18: compiler " + p.tag() + " compiles", false, String.valueOf(e));
      throw e;
    }
    long beMs = (System.nanoTime() - beStart) / 1_000_000L;
    check("w18: compiler " + p.tag() + " compiles", true, "");
    Map<String, byte[]> merged = new LinkedHashMap<>(bootEntries);
    merged.putAll(entries);
    Path program = run.resolve("w18-" + p.tag() + ".jar");
    Main.writeJar(program, merged);
    long jarBytes = Files.size(program);
    String javaBin = System.getProperty("java.home") + "/bin/java";
    String cp = rtsJar.toString() + (Files.isRegularFile(bcJar) ? ":" + bcJar : "");
    List<String> runArgv = List.of(javaBin, "--enable-native-access=ALL-UNNAMED",
        "-Dghcjvm.posi.lib=" + posiLib, "-Xmx1g", "-cp", cp, "ghcjvm.rts.Main", "--profile",
        "native", "--io", program.toString(), "Main.main");
    long runStart = System.nanoTime();
    ProcResult r = runProcess(runArgv, run, run, 300);
    long runMs = (System.nanoTime() - runStart) / 1_000_000L;
    check("w18: program " + p.tag() + " exits 0", r.exit() == 0,
        "exit=" + r.exit() + " stderr=" + lastLines(r.stderr(), 8));
    String[] lines = r.stdout().split("\n", -1);
    int n = lines.length;
    if (n > 0 && lines[n - 1].isEmpty()) {
      n--;
    }
    String det;
    long nsPerOp = -1;
    if (n > 0 && lines[n - 1].startsWith("w18_ns_per_op=")) {
      nsPerOp = Long.parseLong(lines[n - 1].substring("w18_ns_per_op=".length()));
      det = String.join("\n", java.util.Arrays.copyOf(lines, n - 1)) + "\n";
    } else {
      det = r.stdout();
    }
    check("w18: program " + p.tag() + " prints expected stdout", EXPECTED_DET.equals(det),
        "stdout=" + r.stdout());
    check("w18: program " + p.tag() + " reports ns/op", nsPerOp > 0, "ns_per_op=" + nsPerOp);
    System.out.println("w18-profile tag=" + p.tag() + " frontend_ms=" + feMs + " backend_ms=" + beMs
        + " jstg_bytes=" + jstgBytes + " jar_bytes=" + jarBytes + " run_ms=" + runMs
        + " ns_per_op=" + nsPerOp);
    return det;
  }
}

