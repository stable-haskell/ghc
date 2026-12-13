// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave regression for the ten RTS IO/linker defects D-143, D-151, D-157,
 * D-164, D-169, D-171, D-172, D-179, D-182 and D-183. Standalone
 * {@code main}; every expectation is a hardcoded pinned value or a
 * source-derived refusal, never an oracle file. Run with
 * {@code --enable-native-access=ALL-UNNAMED}.
 */
@SuppressWarnings("restricted")
public final class DefectsRtsIoLinkWaveCheck {
  private DefectsRtsIoLinkWaveCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static final Info BOX_INFO =
      Info.constructor("DefectsWave.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static final class FailCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during defects-wave check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final FailCode ACT_BODY = new FailCode();
  private static final Info ACT_FUN =
      Info.blockWithFormal(ACT_BODY, 0, Abi.FUNCTION, "defects-wave-act", 0, 0, 1, 0, 0);

  private static Pap act() {
    return Pap.ofFunction(ACT_FUN);
  }

  private static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static Fiber parkOn(MVar m) {
    Fiber f = fresh();
    f.next = ReEnter.frame();
    int st = m.take(f);
    if (st != Abi.BLOCK || f.state != FiberState.BLOCKED) {
      throw new AssertionError("park setup status=" + st + " state=" + f.state);
    }
    return f;
  }

  // ---------------------------------------------------------- D-143: same-fd relock

  private static void d143SameFdRelock() {
    PosixFdTable.resetLocksForTest();
    try {
      check("d143-first-excl", PosixFdTable.lockFile(5, 1L, 1L, 1) == 0, "first lock refused");
      int relock = PosixFdTable.lockFile(5, 2L, 2L, 0);
      check("d143-relock-refused", relock == -1, "relock rc=" + relock);
      int third = PosixFdTable.lockFile(9, 1L, 1L, 1);
      check("d143-old-hold-kept", third == -1, "third rc=" + third);
      check("d143-unlock5", PosixFdTable.unlockFile(5) == 0, "unlock 5 failed");
      check("d143-after-cleanup", PosixFdTable.lockFile(9, 1L, 1L, 1) == 0,
          "lock after unlock refused");
      check("d143-unlock9", PosixFdTable.unlockFile(9) == 0, "unlock 9 failed");
      // + : ordinary shared/exclusive rows still behave (D-141 intact).
      check("d143-shared-a", PosixFdTable.lockFile(10, 7L, 9L, 0) == 0, "shared a refused");
      check("d143-shared-b", PosixFdTable.lockFile(11, 7L, 9L, 0) == 0, "shared b refused");
      check("d143-excl-conflict", PosixFdTable.lockFile(12, 7L, 9L, 1) == -1,
          "excl conflict missed");
      check("d143-same-shared-idem", PosixFdTable.lockFile(10, 7L, 9L, 0) == 0,
          "shared repeat refused");
      check("d143-same-excl-repeat", PosixFdTable.lockFile(12, 7L, 9L, 1) == -1,
          "repeat excl unexpectedly granted");
      // - : closing the fd releases its lock (POSIX close semantics).
      check("d143-close-setup", PosixFdTable.lockFile(5, 3L, 3L, 1) == 0, "setup refused");
      PosixFdTable.noteClosed(5);
      check("d143-close-releases", PosixFdTable.lockFile(9, 3L, 3L, 1) == 0,
          "close did not release the lock");
    } finally {
      PosixFdTable.resetLocksForTest();
    }
  }

  // ------------------------------------------- D-151/D-183: stat layouts

  private static void withOs(String name, String arch, Runnable body) {
    String prevName = System.getProperty("os.name");
    String prevArch = System.getProperty("os.arch");
    System.setProperty("os.name", name);
    System.setProperty("os.arch", arch);
    try {
      body.run();
    } finally {
      if (prevName == null) {
        System.clearProperty("os.name");
      } else {
        System.setProperty("os.name", prevName);
      }
      if (prevArch == null) {
        System.clearProperty("os.arch");
      } else {
        System.setProperty("os.arch", prevArch);
      }
    }
  }

  private static void d151StatArms() {
    withOs("Linux", "amd64", () -> {
      try (NativeSegment seg = new NativeSegment(144)) {
        seg.setLong(48, 0x123456789ABCDEF0L);
        seg.setInt(24, 0100644);
        Addr base = seg.addr(0);
        Object size =
            MallocOps.invokeForeign("__hscore_st_size", "addr->int64", new Object[] {base});
        check("d151-linux64-size",
            size instanceof Number n && n.longValue() == 0x123456789ABCDEF0L, "got " + size);
        Object mode =
            MallocOps.invokeForeign("__hscore_st_mode", "addr->word16", new Object[] {base});
        check("d151-linux64-mode",
            mode instanceof Number n && n.longValue() == 0100644L, "got " + mode);
        Object bufsiz = MallocOps.invokeForeign("__hscore_bufsiz", "->word64", new Object[0]);
        check("d151-linux64-bufsiz",
            bufsiz instanceof Number n && n.longValue() == 8192L, "got " + bufsiz);
        check("d151-linux64-pins",
            PosixTermOps.stSizeOff() == 48 && PosixTermOps.stModeOff() == 24
                && PosixTermOps.bufsiz() == 8192L,
            "sizeOff=" + PosixTermOps.stSizeOff() + " modeOff=" + PosixTermOps.stModeOff());
      }
    });
    withOs("Linux", "aarch64", () -> {
      try (NativeSegment seg = new NativeSegment(128)) {
        seg.setLong(48, -987654321L);
        seg.setInt(16, 0100755);
        Addr base = seg.addr(0);
        Object size =
            MallocOps.invokeForeign("__hscore_st_size", "addr->int64", new Object[] {base});
        check("d151-linuxa64-size",
            size instanceof Number n && n.longValue() == -987654321L, "got " + size);
        Object mode =
            MallocOps.invokeForeign("__hscore_st_mode", "addr->word16", new Object[] {base});
        check("d151-linuxa64-mode",
            mode instanceof Number n && n.longValue() == 0100755L, "got " + mode);
        Object bufsiz = MallocOps.invokeForeign("__hscore_bufsiz", "->word64", new Object[0]);
        check("d151-linuxa64-bufsiz",
            bufsiz instanceof Number n && n.longValue() == 8192L, "got " + bufsiz);
        check("d151-linuxa64-pins",
            PosixTermOps.stSizeOff() == 48 && PosixTermOps.stModeOff() == 16
                && PosixTermOps.bufsiz() == 8192L,
            "sizeOff=" + PosixTermOps.stSizeOff() + " modeOff=" + PosixTermOps.stModeOff());
      }
    });
    // - : non-Addr carriers are refused loudly instead of read past an owner.
    withOs("Linux", "amd64", () -> {
      boolean sizeRefused = false;
      try {
        MallocOps.invokeForeign("__hscore_st_size", "addr->int64", new Object[] {77L});
      } catch (IllegalStateException e) {
        sizeRefused = e.getMessage() != null && e.getMessage().contains("REFUSED");
      }
      check("d151-size-nonaddr-refused", sizeRefused, "accepted a non-Addr");
      boolean modeRefused = false;
      try {
        MallocOps.invokeForeign(
            "__hscore_st_mode", "addr->word16", new Object[] {Addr.pure(8L)});
      } catch (IllegalStateException e) {
        modeRefused = e.getMessage() != null && e.getMessage().contains("REFUSED");
      }
      check("d151-mode-pure-refused", modeRefused, "read past a pure token");
    });
  }

  private static void d183Aarch64Mtime() {
    withOs("Linux", "aarch64", () -> {
      check("d183-aarch64-off", PosixTermOps.stMtimeOff() == 88,
          "off=" + PosixTermOps.stMtimeOff());
      try (NativeSegment seg = new NativeSegment(128)) {
        seg.setLong(72, 0x2222222222222222L);
        seg.setLong(88, 0x1111111111111111L);
        check("d183-aarch64-mtim",
            PosixTermOps.statMtime(seg.addr(0)) == 0x1111111111111111L, "read st_atime");
      }
    });
    withOs("Linux", "amd64", () -> {
      check("d183-x64-off", PosixTermOps.stMtimeOff() == 88,
          "off=" + PosixTermOps.stMtimeOff());
    });
    withOs("Mac OS X", "x86_64", () -> {
      check("d183-darwin-off", PosixTermOps.stMtimeOff() == 48,
          "off=" + PosixTermOps.stMtimeOff());
    });
  }

  // ------------------------------------------------- D-157: static fromAddr

  private static void d157StaticFromAddr() {
    Addr one = Addr.staticBytes(new byte[] {0x41});
    // - : one literal byte plus the NUL (n = 2) into a one-byte array: the
    // array must be completely unchanged and the NUL throw.
    ByteArray tiny = new ByteArray(1);
    tiny.writeInt8(0, (byte) 0x5A);
    boolean threw = false;
    try {
      ByteArrayAddrCopyOps.fromAddr(one, tiny, 0L, 2L);
    } catch (IndexOutOfBoundsException e) {
      threw = true;
    }
    check("d157-nul-throws", threw, "no throw for the uncovered NUL");
    check("d157-unchanged", tiny.readInt8(0) == (byte) 0x5A,
        "byte=" + tiny.readInt8(0));
    // - : frozen destinations refuse before any store, even when sized.
    ByteArray frozenTwo = new ByteArray(2).freeze();
    boolean frozenThrew = false;
    try {
      ByteArrayAddrCopyOps.fromAddr(one, frozenTwo, 0L, 1L);
    } catch (IllegalStateException e) {
      frozenThrew = true;
    }
    check("d157-frozen-refused", frozenThrew, "stored into a frozen array");
    // + : exact and NUL-covered copies still land.
    ByteArray two = new ByteArray(2);
    ByteArrayAddrCopyOps.fromAddr(one, two, 0L, 2L);
    check("d157-literal-nul",
        two.readInt8(0) == (byte) 0x41 && two.readInt8(1) == (byte) 0,
        "bytes=" + two.readInt8(0) + "," + two.readInt8(1));
    ByteArray oneDst = new ByteArray(1);
    ByteArrayAddrCopyOps.fromAddr(one, oneDst, 0L, 1L);
    check("d157-literal-only", oneDst.readInt8(0) == (byte) 0x41,
        "byte=" + oneDst.readInt8(0));
  }

  // --------------------------------- D-164: C-finalizer throw after claim

  private static long libcFreeAddr() throws Exception {
    Field fld = MallocOps.class.getDeclaredField("LIBC_FREE_ADDR");
    fld.setAccessible(true);
    return fld.getLong(null);
  }

  private static Addr libcMalloc(long bytes) {
    Object res = MallocOps.invokeForeign("malloc", "word64->addr", new Object[] {bytes});
    if (!(res instanceof Addr addr)) {
      throw new AssertionError("libc malloc answered " + res);
    }
    return addr;
  }

  private static void d164CFinalizerThrow() throws Exception {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      NativeSegment deadFn = new NativeSegment(16);
      Addr deadFp = deadFn.addr(0);
      deadFn.close();
      // P2-1: per-finalizer containment — a throwing finalizer no longer
      // aborts the list from a direct call either; the remaining finalizer
      // on the same list still runs.
      long directLfa = libcFreeAddr();
      if (directLfa != 0L) {
        Addr directFp = NativeSegment.borrowExternal(
            MemorySegment.ofAddress(directLfa).reinterpret(Long.MAX_VALUE)).addr(0);
        Addr directPtr = libcMalloc(16);
        boolean directThrew = false;
        try {
          Weak.runCFinalizers(List.of(
              new Weak.CFinalizer(deadFp, Addr.nullAddr(), 0L, Addr.nullAddr()),
              new Weak.CFinalizer(directFp, directPtr, 0L, Addr.nullAddr())));
        } catch (RuntimeException e) {
          directThrew = true;
        }
        check("d164-throwing-contained", !directThrew, "throwing finalizer escaped runCFinalizers");
        check("d164-direct-older-ran",
            directPtr.owner instanceof NativeSegment directSeg && directSeg.isClosed(),
            "older finalizer on the same list was dropped");
      } else {
        check("d164-direct-skipped", true, "no libc free address on this platform");
      }

      Weak.resetForTest();
      Fiber mut = fresh();
      MVar gate = new MVar();
      Fiber parked = parkOn(gate);
      Object act1 = act();
      Weak.mk(mut, box("k1"), box("v1"), act1);
      Weak w1 = (Weak) mut.r[0];
      int a1 = Weak.addC(mut, deadFp, Addr.nullAddr(), 0L, Addr.nullAddr(), w1);
      check("d164-attach-thrower", a1 == Abi.RETURN && mut.w[0] == 1, "status=" + a1);
      Object act2 = act();
      Weak.mk(mut, box("k2"), box("v2"), act2);
      Weak w2 = (Weak) mut.r[0];
      long lfa = libcFreeAddr();
      Addr ptr2 = null;
      if (lfa != 0L) {
        Addr fp2 = NativeSegment.borrowExternal(
            MemorySegment.ofAddress(lfa).reinterpret(Long.MAX_VALUE)).addr(0);
        ptr2 = libcMalloc(16);
        int a2 = Weak.addC(mut, fp2, ptr2, 0L, Addr.nullAddr(), w2);
        check("d164-attach-runner", a2 == Abi.RETURN && mut.w[0] == 1, "status=" + a2);
      } else {
        Addr rel = LibdwDisabled.poolReleaseAddress();
        int a2 = Weak.addC(mut, rel, Addr.nullAddr(), 0L, Addr.nullAddr(), w2);
        check("d164-attach-noop", a2 == Abi.RETURN && mut.w[0] == 1, "status=" + a2);
      }
      RootSnapshot snap = new RootSnapshot.Builder().addFiber(parked).build();
      WeakTrace.PassResult pr;
      try {
        pr = WeakTrace.runPass(parked, snap);
      } catch (RuntimeException e) {
        check("d164-pass-survives", false, "drive threw: " + e);
        return;
      }
      check("d164-pass-survives", !pr.aborted && pr.deaths == 2,
          "aborted=" + pr.aborted + " deaths=" + pr.deaths);
      check("d164-records", pr.deathRecords.size() == 2,
          "size=" + pr.deathRecords.size());
      boolean seen1 = false;
      boolean seen2 = false;
      for (WeakTrace.Death d : pr.deathRecords) {
        if (d.action == act1) {
          seen1 = true;
        }
        if (d.action == act2) {
          seen2 = true;
        }
      }
      check("d164-both-actions", seen1 && seen2, "seen1=" + seen1 + " seen2=" + seen2);
      if (ptr2 != null && ptr2.owner instanceof NativeSegment seg) {
        check("d164-second-ran", seg.isClosed(), "second C finalizer never ran");
      }
      Weak.resetForTest();
      Fiber f = fresh();
      Object act3 = act();
      Weak.mk(f, box("k3"), box("v3"), act3);
      Weak w3 = (Weak) f.r[0];
      Weak.addC(f, deadFp, Addr.nullAddr(), 0L, Addr.nullAddr(), w3);
      int st = Weak.finalizeExplicit(f, w3);
      check("d164-explicit-delivers",
          st == Abi.RETURN && f.w[0] == 1 && f.r[0] == act3,
          "status=" + st + " w0=" + f.w[0]);
      check("d164-explicit-swept", Weak.registrySize() == 0,
          "size=" + Weak.registrySize());
    } finally {
      Weak.resetForTest();
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  // ----------------- D-164/P2-1: same-weak thrower + valid finalizer
  //
  // The throwing C finalizer is registered newest and the valid one older
  // on the SAME weak, via both finalizeExplicit and the pass drive. The
  // newest-first thrower must run first (and be contained), the older valid
  // finalizer must STILL run, and the Haskell action must be returned.
  private static void d164SameWeakContainment() throws Exception {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      long lfa = libcFreeAddr();
      if (lfa == 0L) {
        check("d164-same-weak-skipped", true, "no libc free address on this platform");
        return;
      }
      Addr freeFp = NativeSegment.borrowExternal(
          MemorySegment.ofAddress(lfa).reinterpret(Long.MAX_VALUE)).addr(0);
      NativeSegment deadFn = new NativeSegment(16);
      Addr deadFp = deadFn.addr(0);
      deadFn.close();

      Weak.resetForTest();
      Fiber f = fresh();
      Object act = act();
      Weak.mk(f, box("kE"), box("vE"), act);
      Weak w = (Weak) f.r[0];
      Addr validPtr = libcMalloc(16);
      int e1 = Weak.addC(f, freeFp, validPtr, 0L, Addr.nullAddr(), w);
      check("d164-same-weak-attach-valid", e1 == Abi.RETURN && f.w[0] == 1,
          "status=" + e1);
      int e2 = Weak.addC(f, deadFp, Addr.nullAddr(), 0L, Addr.nullAddr(), w);
      check("d164-same-weak-attach-thrower", e2 == Abi.RETURN && f.w[0] == 1,
          "status=" + e2);
      List<Weak.CFinalizer> peeked = Weak.peekCFinalizers(w);
      check("d164-same-weak-order",
          peeked.size() == 2 && peeked.get(0).fp == deadFp,
          "size=" + peeked.size());
      int st = Weak.finalizeExplicit(f, w);
      check("d164-same-weak-explicit",
          st == Abi.RETURN && f.w[0] == 1 && f.r[0] == act,
          "status=" + st + " w0=" + f.w[0]);
      check("d164-same-weak-older-ran",
          validPtr.owner instanceof NativeSegment validSeg && validSeg.isClosed(),
          "older C finalizer on the same weak was dropped");
      check("d164-same-weak-swept", Weak.registrySize() == 0,
          "size=" + Weak.registrySize());

      Weak.resetForTest();
      Fiber mut = fresh();
      MVar gate = new MVar();
      Fiber parked = parkOn(gate);
      Object act2 = act();
      Weak.mk(mut, box("kD"), box("vD"), act2);
      Weak w2 = (Weak) mut.r[0];
      Addr validPtr2 = libcMalloc(16);
      Weak.addC(mut, freeFp, validPtr2, 0L, Addr.nullAddr(), w2);
      Weak.addC(mut, deadFp, Addr.nullAddr(), 0L, Addr.nullAddr(), w2);
      RootSnapshot snap = new RootSnapshot.Builder().addFiber(parked).build();
      WeakTrace.PassResult pr;
      try {
        pr = WeakTrace.runPass(parked, snap);
      } catch (RuntimeException e) {
        check("d164-same-weak-pass", false, "drive threw: " + e);
        return;
      }
      check("d164-same-weak-pass",
          !pr.aborted && pr.deaths == 1 && pr.deathRecords.size() == 1,
          "aborted=" + pr.aborted + " deaths=" + pr.deaths);
      check("d164-same-weak-action",
          !pr.deathRecords.isEmpty() && pr.deathRecords.get(0).action == act2,
          "Haskell finalizer action was dropped");
      check("d164-same-weak-pass-older-ran",
          validPtr2.owner instanceof NativeSegment validSeg2 && validSeg2.isClosed(),
          "older C finalizer on the same weak was dropped");
    } finally {
      Weak.resetForTest();
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  // ------------------------------------------------ D-169: label Refused

  private static Object callLabelValue(String key, String name, String what) throws Exception {
    Method m = Linker.class.getDeclaredMethod(
        "labelValue", String.class, String.class, String.class);
    m.setAccessible(true);
    try {
      return m.invoke(null, key, name, what);
    } catch (InvocationTargetException e) {
      Throwable c = e.getCause();
      if (c instanceof Error err) {
        throw err;
      }
      if (c instanceof RuntimeException re) {
        throw re;
      }
      if (c instanceof Exception ex) {
        throw ex;
      }
      throw new IllegalStateException(c);
    }
  }

  private static void d169LabelRefused() throws Exception {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      for (String what : new String[] {"data", null, "function"}) {
        boolean refused = false;
        boolean unchecked = false;
        try {
          callLabelValue("k", "missing-wave-label-xyz", what);
        } catch (Linker.Refused r) {
          refused = r.getMessage() != null && r.getMessage().contains("unknown label");
        } catch (IllegalStateException e) {
          unchecked = true;
        }
        check("d169-refused-" + what, refused && !unchecked,
            "refused=" + refused + " unchecked=" + unchecked);
      }
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  // ------------------------------------------------- D-182: missing ids

  private static Map<String, Object> bindingId(String module, String name) {
    return Map.of("entity", "binding", "module", module, "name", name, "ns", "v", "unit", "main");
  }

  private static Map<String, Object> constructorId(String name) {
    return Map.of("entity", "constructor", "module", "A", "name", name, "ns", "d", "unit", "main");
  }

  private static Map<String, byte[]> manifestOnly(Map<String, Object> manifest) {
    byte[] json = Json.render(manifest).getBytes(StandardCharsets.UTF_8);
    Map<String, byte[]> jar = new HashMap<>();
    jar.put("hs/main/A.link.json", json);
    return jar;
  }

  private static Map<String, Object> baseManifest(List<Object> constructors) {
    Map<String, Object> manifest = new HashMap<>();
    manifest.put("format", "ghc-jvm-link");
    manifest.put("version", 3);
    manifest.put("rts_abi", Abi.RTS_ABI);
    manifest.put("unit", "main");
    manifest.put("module", "A");
    manifest.put("class", "hs/main/A");
    manifest.put("bindings", List.of());
    manifest.put("imports", List.of());
    manifest.put("constructors", constructors);
    manifest.put("statics", List.of());
    manifest.put("static_defs", List.of());
    return manifest;
  }

  private static void d182MissingIds() {
    Map<String, Object> noId = new HashMap<>();
    noId.put("tag", 1);
    noId.put("field_reps", List.of());
    boolean refused = false;
    boolean unchecked = false;
    try {
      new Linker(manifestOnly(baseManifest(List.of(noId))));
    } catch (Linker.Refused r) {
      refused = r.getMessage() != null && r.getMessage().contains("missing id");
    } catch (IllegalArgumentException | Json.Refused e) {
      unchecked = true;
    }
    check("d182-ctor-missing-id", refused && !unchecked,
        "refused=" + refused + " unchecked=" + unchecked);
    // Explicit JSON null ids are refused at the canonical-JSON layer (the
    // parser has no null literal); either checked refusal is fine, but an
    // unchecked IllegalArgumentException from key(Json.render(null)) is not.
    String nullJson = "{\"format\":\"ghc-jvm-link\",\"version\":3,\"rts_abi\":\""
        + Abi.RTS_ABI
        + "\",\"unit\":\"main\",\"module\":\"A\",\"class\":\"hs/main/A\",\"bindings\":[],"
        + "\"imports\":[],\"constructors\":[{\"id\":null,\"tag\":1,\"field_reps\":[]}],"
        + "\"statics\":[],\"static_defs\":[]}";
    Map<String, byte[]> nullJar = new HashMap<>();
    nullJar.put("hs/main/A.link.json", nullJson.getBytes(StandardCharsets.UTF_8));
    boolean nullRefused = false;
    boolean nullUnchecked = false;
    try {
      new Linker(nullJar);
    } catch (Linker.Refused | Json.Refused e) {
      nullRefused = true;
    } catch (IllegalArgumentException e) {
      nullUnchecked = true;
    }
    check("d182-ctor-null-id", nullRefused && !nullUnchecked,
        "refused=" + nullRefused + " unchecked=" + nullUnchecked);
    Map<String, Object> good = new HashMap<>();
    good.put("id", constructorId("K"));
    good.put("tag", 1);
    good.put("field_reps", List.of());
    boolean linked = false;
    try {
      new Linker(manifestOnly(baseManifest(List.of(good))));
      linked = true;
    } catch (Linker.Refused | Json.Refused e) {
      linked = false;
    }
    check("d182-ctor-present", linked, "well-formed constructor refused");
  }

  private static byte[] linkModuleClass() {
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
        ConstantDescs.CD_Object.arrayType(), info.arrayType());
    MethodTypeDesc block = MethodTypeDesc.of(info, code,
        ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_String,
        ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int,
        ConstantDescs.CD_int, ConstantDescs.CD_int);
    return ClassFile.of().build(ClassDesc.ofInternalName("hs/main/A"), clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.return_();
      });
      clb.withMethodBody("run", MethodTypeDesc.of(ConstantDescs.CD_int,
          ConstantDescs.CD_int, ClassDesc.of("ghcjvm.rts.Fiber")), ClassFile.ACC_PUBLIC, cb -> {
            cb.ldc(Abi.RETURN);
            cb.ireturn();
          });
      clb.withMethodBody("info", MethodTypeDesc.of(info, ConstantDescs.CD_int),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.aload(0);
            cb.iload(1);
            cb.ldc(Abi.FUNCTION);
            cb.ldc("A.entry");
            cb.iconst_1();
            cb.iconst_0();
            cb.ldc(1);
            cb.iconst_0();
            cb.iconst_0();
            cb.invokestatic(info, "blockWithFormal", block);
            cb.areturn();
          });
    });
  }

  private static Map<String, byte[]> linkFixture(
      List<Object> constructors, List<Object> slots, List<Object> defs,
      List<String> staticNames, List<String> reachable, List<Object> imports) {
    List<Object> refs = new ArrayList<>();
    for (String name : reachable) {
      refs.add(bindingId("A", name));
    }
    List<Object> bindings = new ArrayList<>();
    bindings.add(Map.of("id", bindingId("A", "entry"), "refs", refs, "kind", "function",
        "label", 0, "arity", 1, "arg_reps", List.of("int"), "result_reps", List.of("int")));
    for (String name : staticNames) {
      bindings.add(Map.of("id", bindingId("A", name), "refs", List.of(),
          "kind", "static", "label", 0));
    }
    byte[] manifest = Json.render(Map.ofEntries(
        Map.entry("format", "ghc-jvm-link"), Map.entry("version", 3),
        Map.entry("rts_abi", Abi.RTS_ABI), Map.entry("unit", "main"),
        Map.entry("module", "A"), Map.entry("class", "hs/main/A"),
        Map.entry("bindings", bindings), Map.entry("imports", imports),
        Map.entry("constructors", constructors), Map.entry("statics", slots),
        Map.entry("static_defs", defs))).getBytes(StandardCharsets.UTF_8);
    Map<String, byte[]> jar = new HashMap<>();
    jar.put("hs/main/A.class", linkModuleClass());
    jar.put("hs/main/A.link.json", manifest);
    return jar;
  }

  private static Map<String, Object> slot(String name, boolean constructor) {
    return Map.of("id", constructor ? constructorId(name) : bindingId("A", name),
        "kind", constructor ? "constructor" : "binding");
  }

  private static Map<String, Object> definition(String name, String con, List<Object> args) {
    return Map.of("id", bindingId("A", name), "con", constructorId(con), "args", args);
  }

  private static void expectLinkRefused(Map<String, byte[]> jar, String test, String fragment) {
    boolean refused = false;
    boolean unchecked = false;
    String message = "";
    try {
      Linker linker = new Linker(jar);
      linker.link("A", "entry", 1, List.of("int"), List.of("int"));
    } catch (Linker.Refused r) {
      refused = true;
      message = r.getMessage();
    } catch (IllegalArgumentException e) {
      unchecked = true;
      message = e.toString();
    } catch (Exception e) {
      message = e.toString();
    }
    check(test, refused && !unchecked && message != null && message.contains(fragment),
        "refused=" + refused + " unchecked=" + unchecked + " msg=" + message);
  }

  private static void d169LinkUnknownData() {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      Map<String, Object> ctor = Map.of(
          "id", constructorId("K"), "tag", 1, "field_reps", List.of("lifted"));
      Map<String, Object> def = definition("s", "K",
          List.of(Map.of("label", "missing-wave-data-xyz", "what", "data")));
      expectLinkRefused(
          linkFixture(List.of(ctor), List.of(slot("s", false)), List.of(def),
              List.of("s"), List.of("s"), List.of()),
          "d169-link-data", "unknown label");
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  private static void d182LinkMissingIds() {
    Map<String, Object> ctor = Map.of(
        "id", constructorId("K"), "tag", 1, "field_reps", List.of("lifted"));
    Map<String, Object> noDefId = Map.of(
        "con", constructorId("K"), "args", List.of());
    expectLinkRefused(
        linkFixture(List.of(ctor), List.of(slot("s", false)), List.of(noDefId),
            List.of("s"), List.of("s"), List.of()),
        "d182-link-def-id", "missing id");
    Map<String, Object> noCon = new HashMap<>();
    noCon.put("id", bindingId("A", "s"));
    noCon.put("args", List.of());
    expectLinkRefused(
        linkFixture(List.of(ctor), List.of(slot("s", false)), List.of(noCon),
            List.of("s"), List.of("s"), List.of()),
        "d182-link-def-con", "missing its constructor");
    Map<String, Object> badArg = new HashMap<>();
    badArg.put("id", bindingId("A", "s"));
    badArg.put("con", constructorId("K"));
    badArg.put("args", List.of(Map.of("kind", "constructor")));
    expectLinkRefused(
        linkFixture(List.of(ctor), List.of(slot("s", false)), List.of(badArg),
            List.of("s"), List.of("s"), List.of()),
        "d182-link-arg-static", "without a static reference");
  }

  // ----------------- D-182/P2-2: missing ids in imports and statics
  //
  // An entry manifest with a missing "id" in "imports", and one with a
  // missing "id" in "statics" (a {"kind":"binding"} slot), must both throw
  // Linker.Refused — never IllegalArgumentException from key(Json.render).
  private static void d182LinkMissingIdentities() {
    Map<String, Object> ctor = Map.of(
        "id", constructorId("K"), "tag", 1, "field_reps", List.of("lifted"));
    Map<String, Object> noImportId = new HashMap<>();
    noImportId.put("arity", 1);
    noImportId.put("arg_reps", List.of("int"));
    noImportId.put("result_reps", List.of("int"));
    expectLinkRefused(
        linkFixture(List.of(ctor), List.of(), List.of(),
            List.of(), List.of(), List.of(noImportId)),
        "d182-link-import-id", "missing or invalid id");
    expectLinkRefused(
        linkFixture(List.of(ctor), List.of(Map.of("kind", "binding")), List.of(),
            List.of(), List.of(), List.of()),
        "d182-link-statics-id", "missing or invalid id");
  }

  // -------------------------------- D-171: pin leak on convert throw

  private static void d171PinLeak() throws Exception {
    // The DowncallPlan record gained W11-3 components (pre-adapted unboxed
    // handles, critical-leaf bit), so the probe plan is built through the
    // production resolver instead of pinning the record's constructor shape.
    // The leak assertions below still exercise the real conversion/publish
    // path: the first array pins, the second argument's conversion throws,
    // and the finally must unpin.
    Object plan = MallocOps.resolveDowncallPlan("memcpy", "addr,addr->void");
    check("d171-plan-shape", plan != null, "memcpy plan did not resolve");
    if (plan == null) {
      return;
    }
    Class<?> planCls = Class.forName("ghcjvm.rts.MallocOps$DowncallPlan");
    Method exec = MallocOps.class.getDeclaredMethod("executePlan",
        planCls, String.class, String.class, Object[].class, boolean.class);
    exec.setAccessible(true);
    ByteArray first = new ByteArray(8);
    check("d171-pre-unpinned", !first.isPinned(), "fresh array pinned");
    boolean threw = false;
    try {
      exec.invoke(null, plan, "memcpy", "memcpy",
          new Object[] {first, "not-a-pointer"}, false);
    } catch (InvocationTargetException e) {
      Throwable c = e.getCause();
      threw = c instanceof IllegalStateException
          && c.getMessage() != null && c.getMessage().contains("FFI call to memcpy failed");
    }
    check("d171-convert-throws", threw, "second-arg conversion did not throw");
    check("d171-unpinned-after", !first.isPinned(), "first array left pinned");
    check("d171-usable-after", first.readInt8(0) == (byte) 0, "array disturbed");
  }

  // --------------------------------- D-172: top-level upcall abort

  private static final class RaiseCode extends Code {
    final HsException exn;
    final Info self;

    RaiseCode(String name, HsException exn) {
      this.exn = exn;
      this.self = Info.thunk(this, 0, name);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.raised = exn;
      return Abi.RAISE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Object callEvalUpcallClosure(Object closure, Object[] boxedArgs)
      throws Exception {
    Method m = MallocOps.class.getDeclaredMethod(
        "evalUpcallClosure", Object.class, Object[].class);
    m.setAccessible(true);
    try {
      return m.invoke(null, closure, (Object) boxedArgs);
    } catch (InvocationTargetException e) {
      Throwable c = e.getCause();
      if (c instanceof RuntimeException re) {
        throw re;
      }
      throw new IllegalStateException(c);
    }
  }

  private static Object callHandleUpcall(
      Object closure, boolean isStablePtr, String typeDesc, Object[] rawArgs)
      throws Exception {
    Method m = MallocOps.class.getDeclaredMethod(
        "handleUpcall", Object.class, boolean.class, String.class, Object[].class);
    m.setAccessible(true);
    try {
      return m.invoke(null, closure, isStablePtr, typeDesc, (Object) rawArgs);
    } catch (InvocationTargetException e) {
      Throwable c = e.getCause();
      if (c instanceof RuntimeException re) {
        throw re;
      }
      throw new IllegalStateException(c);
    }
  }

  private static void d172TopLevelAbort() throws Exception {
    check("d172-no-bound-fiber", DeviceErrno.BOUND.get() == null, "test runs bound");
    HsException boom = new HsException("boom", box("payload"));
    Thunk raising = new Thunk(new RaiseCode("wave-raise", boom).entry());
    boolean wordLoud = false;
    try {
      callHandleUpcall(raising, false, "L", new Object[0]);
    } catch (IllegalStateException e) {
      wordLoud = e.getMessage() != null && e.getMessage().contains("top-level upcall");
    }
    check("d172-word-loud", wordLoud, "top-level abort answered 0L");
    Thunk raisingVoid = new Thunk(new RaiseCode("wave-raise-void", boom).entry());
    boolean voidLoud = false;
    try {
      callHandleUpcall(raisingVoid, false, "v", new Object[0]);
    } catch (IllegalStateException e) {
      voidLoud = e.getMessage() != null && e.getMessage().contains("top-level upcall");
    }
    check("d172-void-loud", voidLoud, "top-level void abort answered void");
    // + : a nested callback still propagates onto the calling fiber.
    Fiber calling = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    Fiber prev = DeviceErrno.bindFiber(calling);
    try {
      Thunk nested = new Thunk(new RaiseCode("wave-raise-nested", boom).entry());
      Object res = callEvalUpcallClosure(nested, new Object[0]);
      check("d172-nested-propagates", res == null && calling.raised == boom,
          "res=" + res + " raised=" + calling.raised);
    } finally {
      DeviceErrno.unbindFiber(prev);
    }
  }

  // ------------------------- D-179: refused free skips libc free

  private static void d179LeasedFree() throws Exception {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      long lfa = libcFreeAddr();
      if (lfa == 0L) {
        check("d179-skipped", true, "no libc free address on this platform");
        return;
      }
      Addr ptr = libcMalloc(64);
      if (!(ptr.owner instanceof NativeSegment seg)) {
        check("d179-libc-owner", false, "owner=" + ptr.owner);
        return;
      }
      NativeOpLease lease = NativeOpLease.acquireSpan(ptr, 64L);
      try {
        boolean freeRefused = false;
        try {
          MallocOps.free(ptr);
        } catch (RuntimeException e) {
          freeRefused = true;
        }
        check("d179-free-refuses-leased", freeRefused, "free ignored the lease");
        boolean finalizerOk = false;
        try {
          MallocOps.invokeCFinalizer(Addr.pure(lfa), ptr, 0L, Addr.nullAddr());
          finalizerOk = true;
        } catch (RuntimeException e) {
          finalizerOk = false;
        }
        check("d179-finalizer-survives", finalizerOk, "finalizer threw on a lease");
        check("d179-lease-held",
            NativeOpLease.leasedCount(seg) == 1, "lease disturbed");
        check("d179-not-freed", !seg.isClosed(), "leased segment was freed");
      } finally {
        lease.release();
      }
      MallocOps.free(ptr);
      check("d179-freed-after-release", seg.isClosed(), "segment not freed");
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  public static void main(String[] args) throws Exception {
    d143SameFdRelock();
    d151StatArms();
    d183Aarch64Mtime();
    d157StaticFromAddr();
    d164CFinalizerThrow();
    d164SameWeakContainment();
    d169LabelRefused();
    d182MissingIds();
    d169LinkUnknownData();
    d182LinkMissingIds();
    d182LinkMissingIdentities();
    d171PinLeak();
    d172TopLevelAbort();
    d179LeasedFree();
    System.out.println("DefectsRtsIoLinkWaveCheck: " + passed + " passed, "
        + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.out.println("failures: " + FAILURES);
      System.exit(1);
    }
  }
}
