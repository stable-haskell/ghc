// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.io.DataOutputStream;
import java.io.IOException;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * ADR 0032 §2.2/§3 conformance for the production RTS: the
 * {@link HostRef} non-semantic classification (INV-HEAP-002), the
 * {@link HsHandle} outward-handle lifecycle with explicit-fiber
 * evaluation (INV-STACK-001..005) and structured
 * {@link HaskellRuntimeException} conversion, and the
 * {@link Loader#check} capability gate (default fail-closed, opt-in
 * {@code -Dghcjvm.ffi.allowJavaFfi} admission, {@code
 * -Dghcjvm.ffi.javaAllowlist} scoping, unconditional INV-HEAP-005
 * tamper refusal, {@code <clinit>} CAF prohibition intact).
 *
 * <p>Guest classfiles are hand-assembled (classfile version 50, no
 * stack maps) so the suite is hermetic: no host compiler, no fixture
 * classes, no network.
 */
public final class HostVmFfiRtsAndLoaderCheck {
  static int failures = 0;

  static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  // ---------------------------------------------------------------
  // HostRef (INV-HEAP-002)
  // ---------------------------------------------------------------

  static void testHostRef() {
    Object marker = new Object();
    HostRef ref = new HostRef(marker);
    check("hostref.target", ref.target == marker, "target identity");
    check("hostref.non-semantic", !HostRef.isSemanticHaskellRoot(),
        "HostRef must never be a semantic root");
    try {
      new HostRef(null);
      check("hostref.null", false, "null target accepted");
    } catch (NullPointerException expected) {
      check("hostref.null", true, "");
    }
  }

  // ---------------------------------------------------------------
  // WeakTrace: the trace never walks through a HostRef
  // ---------------------------------------------------------------

  static final Info BOX_INFO =
      Info.constructor("HostVmFfiCheck.Box", 1, new byte[] {Abi.REP_REF});

  static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  static Fiber parkOn(MVar gate) {
    Fiber f = fresh();
    f.next = ReEnter.frame();
    int st = gate.take(f);
    if (st != Abi.BLOCK || f.state != FiberState.BLOCKED) {
      throw new AssertionError("park setup status=" + st + " state=" + f.state);
    }
    return f;
  }

  static void testWeakTrace() throws Exception {
    // Leg A: the key is reachable only through a HostRef. The trace
    // must not cross the handle, so the weak dies.
    Fiber mutA = fresh();
    MVar gateA = new MVar();
    Fiber parkedA = parkOn(gateA);
    Con markerA = box("markerA");
    HostRef handleA = new HostRef(markerA);
    int mkA = Weak.mkNoFinalizer(mutA, markerA, box("valueA"));
    check("weaktrace.mk-a", mkA == Abi.RETURN, "status=" + mkA);
    Weak weakA = (Weak) mutA.r[0];
    RootSnapshot snapA =
        new RootSnapshot.Builder().addFiber(parkedA).statics(List.of(handleA)).build();
    WeakTrace.PassResult passA = WeakTrace.runPass(parkedA, snapA);
    check("weaktrace.no-abort-a", !passA.aborted, String.valueOf(passA.abortReason));
    check("weaktrace.dies-through-hostref",
        !passA.aborted && passA.deaths == 1, "deaths=" + passA.deaths);

    // Leg B (control): the same shape with the key itself in
    // statics stays alive, proving the leg-A death is the HostRef
    // leaf rule and not a broken fixture.
    Fiber mutB = fresh();
    MVar gateB = new MVar();
    Fiber parkedB = parkOn(gateB);
    Con markerB = box("markerB");
    Con valueB = box("valueB");
    int mkB = Weak.mkNoFinalizer(mutB, markerB, valueB);
    check("weaktrace.mk-b", mkB == Abi.RETURN, "status=" + mkB);
    Weak weakB = (Weak) mutB.r[0];
    RootSnapshot snapB =
        new RootSnapshot.Builder().addFiber(parkedB).statics(List.of(markerB)).build();
    WeakTrace.PassResult passB = WeakTrace.runPass(parkedB, snapB);
    check("weaktrace.no-abort-b", !passB.aborted, String.valueOf(passB.abortReason));
    check("weaktrace.lives-when-rooted",
        !passB.aborted && passB.deaths == 0, "deaths=" + passB.deaths);
    int d = Weak.deRef(mutB, weakB);
    check("weaktrace.deref-live",
        d == Abi.RETURN && mutB.w[0] == 1 && mutB.r[0] == valueB,
        "w0=" + mutB.w[0]);
    if (weakA == weakB) {
      check("weaktrace.distinct", false, "weak identity collision");
    } else {
      check("weaktrace.distinct", true, "");
    }
  }

  // ---------------------------------------------------------------
  // HsHandle lifecycle + explicit-fiber evaluation
  // ---------------------------------------------------------------

  static final class TestFun extends Code {
    final Info self;

    TestFun() {
      this.self =
          Info.block(this, 0, Abi.FUNCTION, "hs-handle-test-fun", 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  static void testHsHandle() {
    TestFun fun = new TestFun();
    Info papInfo = Info.block(fun, 0, Abi.PAP, "hs-handle-test-pap", 0, 0, 0, 0);
    Pap pap = Pap.ofN(papInfo, fun.self, new long[0], new Object[0],
        new byte[0], 1);
    HsHandle handle = HsHandle.export(pap);
    check("hshandle.root", handle.rootId() >= 1, "id=" + handle.rootId());
    check("hshandle.open", !handle.isClosed(), "fresh handle closed");
    Object out = handle.invoke();
    check("hshandle.invoke", out == pap, "fiber did not return the Pap");
    // The result must survive scheduler teardown and stay invocation-local.
    Pap other = Pap.ofN(papInfo, fun.self, new long[0], new Object[0], new byte[0], 1);
    try (HsHandle second = HsHandle.export(other)) {
      check("hshandle.independent", other != pap && second.invoke() == other
          && handle.invoke() == pap, "invocations shared or lost their result");
    }
    handle.close();
    check("hshandle.closed", handle.isClosed(), "close did not stick");
    handle.close();
    check("hshandle.idempotent", handle.isClosed(), "second close threw");
    try {
      handle.invoke();
      check("hshandle.post-close", false, "invoke after close succeeded");
    } catch (IllegalStateException expected) {
      check("hshandle.post-close", true, "");
    }
    try {
      HsHandle.export(null);
      check("hshandle.null", false, "null export accepted");
    } catch (NullPointerException expected) {
      check("hshandle.null", true, "");
    }

    // Structured conversion legs through finish().
    Fiber raisedFiber = fresh();
    raisedFiber.raised = new HsException("boom-tag", "boom-payload");
    try {
      HsHandle.finish(raisedFiber);
      check("hshandle.raised", false, "no throw");
    } catch (HaskellRuntimeException hre) {
      check("hshandle.raised",
          "boom-tag".equals(hre.hsTag()) && "boom-payload".equals(hre.hsPayload()),
          hre.toString());
    }
    Fiber faultFiber = fresh();
    faultFiber.fault("bang");
    try {
      HsHandle.finish(faultFiber);
      check("hshandle.fault", false, "no throw");
    } catch (HaskellRuntimeException hre) {
      check("hshandle.fault", hre.getMessage().contains("bang"),
          hre.getMessage());
    }
    Fiber blockedFiber = fresh();
    try {
      HsHandle.finish(blockedFiber);
      check("hshandle.blocked", false, "no throw");
    } catch (HaskellRuntimeException hre) {
      check("hshandle.blocked",
          hre.getMessage().contains("did not finish"), hre.getMessage());
    }
    Fiber doneFiber = fresh();
    Con answer = Con.make(
        Info.constructor("I#", 1, new byte[] {Abi.REP_INT}),
        new long[] {42}, new Object[0]);
    doneFiber.state = FiberState.DONE;
    doneFiber.r[0] = answer;
    check("hshandle.finish-value", HsHandle.finish(doneFiber) == answer,
        "WHNF not returned");
  }

  // ---------------------------------------------------------------
  // Hand-assembled guest classfiles (version 50: no stack maps)
  // ---------------------------------------------------------------

  /** One guest method plus the host refs its code needs. */
  static final class PlantMethod {
    final String name;
    final String desc;
    final int maxStack;
    final int maxLocals;
    final byte[] code;
    final List<String[]> refs;

    PlantMethod(String name, String desc, int maxStack, int maxLocals,
        byte[] code, List<String[]> refs) {
      this.name = name;
      this.desc = desc;
      this.maxStack = maxStack;
      this.maxLocals = maxLocals;
      this.code = code;
      this.refs = refs;
    }
  }

  static final class Asm {
    final Map<String, Integer> utf = new HashMap<>();
    final List<byte[]> entries = new ArrayList<>();

    int utf8(String s) {
      Integer have = utf.get(s);
      if (have != null) {
        return have;
      }
      try {
        ByteArrayOutputStream bos = new ByteArrayOutputStream();
        DataOutputStream dos = new DataOutputStream(bos);
        dos.writeByte(1);
        byte[] raw = s.getBytes("UTF-8");
        dos.writeShort(raw.length);
        dos.write(raw);
        dos.flush();
        entries.add(bos.toByteArray());
        int idx = entries.size();
        utf.put(s, idx);
        return idx;
      } catch (IOException impossible) {
        throw new AssertionError(impossible);
      }
    }

    int entry(int tag, int a, int b) {
      try {
        ByteArrayOutputStream bos = new ByteArrayOutputStream();
        DataOutputStream dos = new DataOutputStream(bos);
        dos.writeByte(tag);
        dos.writeShort(a);
        dos.writeShort(b);
        dos.flush();
        entries.add(bos.toByteArray());
        return entries.size();
      } catch (IOException impossible) {
        throw new AssertionError(impossible);
      }
    }

    int nat(String name, String desc) {
      return entry(12, utf8(name), utf8(desc));
    }

    /**
     * Append a CONSTANT_Class (tag plus name index, 3 bytes). The
     * generic {@link #entry} shape would append a spurious zero word,
     * misaligning every later pool entry so {@link Loader#check}
     * refuses the planted class with a parse error.
     */
    int cls(String internal) {
      try {
        ByteArrayOutputStream bos = new ByteArrayOutputStream();
        DataOutputStream dos = new DataOutputStream(bos);
        dos.writeByte(7);
        dos.writeShort(utf8(internal));
        dos.flush();
        entries.add(bos.toByteArray());
        return entries.size();
      } catch (IOException impossible) {
        throw new AssertionError(impossible);
      }
    }

    /**
     * Append a CONSTANT_Methodref (plus its owner Class and
     * NameAndType). With one host ref per plant this is the final
     * pool entry, so the invokestatic operand is patched from
     * {@code constant_pool_count - 1}.
     */
    int mref(String owner, String name, String desc) {
      int ownerCls = cls(owner);
      return entry(10, ownerCls, nat(name, desc));
    }
  }

  static byte[] plantClass(String internal, String superInternal,
      List<PlantMethod> methods) {
    try {
      Asm asm = new Asm();
      int thisCls = asm.cls(internal);
      int superCls = asm.cls(superInternal);
      int codeUtf = asm.utf8("Code");
      List<int[]> compiled = new ArrayList<>();
      for (PlantMethod m : methods) {
        int nameIdx = asm.utf8(m.name);
        int descIdx = asm.utf8(m.desc);
        asm.entry(12, nameIdx, descIdx);
        for (String[] ref : m.refs) {
          asm.mref(ref[0], ref[1], ref[2]);
        }
        compiled.add(new int[] {nameIdx, descIdx});
      }
      ByteArrayOutputStream bos = new ByteArrayOutputStream();
      DataOutputStream dos = new DataOutputStream(bos);
      dos.writeInt(0xCAFEBABE);
      dos.writeShort(0);
      dos.writeShort(50);
      dos.writeShort(asm.entries.size() + 1);
      for (byte[] e : asm.entries) {
        dos.write(e);
      }
      dos.writeShort(0x0021);
      dos.writeShort(thisCls);
      dos.writeShort(superCls);
      dos.writeShort(0);
      dos.writeShort(0);
      dos.writeShort(methods.size());
      for (int i = 0; i < methods.size(); i++) {
        PlantMethod m = methods.get(i);
        int[] idx = compiled.get(i);
        dos.writeShort(0x0009);
        dos.writeShort(idx[0]);
        dos.writeShort(idx[1]);
        dos.writeShort(1);
        dos.writeShort(codeUtf);
        ByteArrayOutputStream code = new ByteArrayOutputStream();
        DataOutputStream cdos = new DataOutputStream(code);
        cdos.writeShort(m.maxStack);
        cdos.writeShort(m.maxLocals);
        cdos.writeInt(m.code.length);
        cdos.write(m.code);
        cdos.writeShort(0);
        cdos.writeShort(0);
        cdos.flush();
        byte[] codeAttr = code.toByteArray();
        dos.writeInt(codeAttr.length);
        dos.write(codeAttr);
      }
      dos.writeShort(0);
      dos.flush();
      return bos.toByteArray();
    } catch (IOException impossible) {
      throw new AssertionError(impossible);
    }
  }

  /**
   * One host call: {@code invokestatic OWNER.NAME DESC} with a zero
   * placeholder operand, patched to the trailing Methodref index.
   */
  static byte[] plantOneCall(String owner, String name, String desc,
      byte[] prefix, byte[] suffix, int maxStack, int maxLocals) {
    byte[] code = new byte[prefix.length + 3 + suffix.length];
    System.arraycopy(prefix, 0, code, 0, prefix.length);
    code[prefix.length] = (byte) 0xB8;
    code[prefix.length + 1] = 0;
    code[prefix.length + 2] = 0;
    System.arraycopy(suffix, 0, code, prefix.length + 3, suffix.length);
    List<String[]> refs = new ArrayList<>();
    refs.add(new String[] {owner, name, desc});
    byte[] bytes = plantClass("p/T1", "ghcjvm/rts/Code", List.of(
        new PlantMethod("run", "()V", maxStack, maxLocals, code, refs)));
    int cpCount = ((bytes[8] & 0xFF) << 8) | (bytes[9] & 0xFF);
    int methodrefIdx = cpCount - 1;
    for (int i = 0; i + 2 < bytes.length; i++) {
      if ((bytes[i] & 0xFF) == 0xB8 && bytes[i + 1] == 0 && bytes[i + 2] == 0) {
        bytes[i + 1] = (byte) ((methodrefIdx >>> 8) & 0xFF);
        bytes[i + 2] = (byte) (methodrefIdx & 0xFF);
        return bytes;
      }
    }
    throw new AssertionError("no invokestatic site to patch");
  }

  static byte[] plantCallHost() {
    // invokestatic com/acme/Evil.ping ()V; return
    return plantOneCall("com/acme/Evil", "ping", "()V",
        new byte[0], new byte[] {(byte) 0xB1}, 0, 0);
  }

  static byte[] plantTamper() {
    // aconst_null; invokestatic com/acme/Evil.steal
    // (Lghcjvm/rts/Closure;)V; return
    return plantOneCall("com/acme/Evil", "steal",
        "(Lghcjvm/rts/Closure;)V",
        new byte[] {(byte) 0x01}, new byte[] {(byte) 0xB1}, 1, 0);
  }

  // ---------------------------------------------------------------
  // Loader.check capability gate
  // ---------------------------------------------------------------

  static boolean loaderAccepts(byte[] bytes) {
    try {
      Loader.check("p/T1", "p/T1", bytes);
      return true;
    } catch (Loader.Rejected rejected) {
      return false;
    }
  }

  static void withFlag(String flag, String allowlist, Runnable body) {
    String prevFlag = System.getProperty("ghcjvm.ffi.allowJavaFfi");
    String prevAllow = System.getProperty("ghcjvm.ffi.javaAllowlist");
    try {
      if (flag == null) {
        System.clearProperty("ghcjvm.ffi.allowJavaFfi");
      } else {
        System.setProperty("ghcjvm.ffi.allowJavaFfi", flag);
      }
      if (allowlist == null) {
        System.clearProperty("ghcjvm.ffi.javaAllowlist");
      } else {
        System.setProperty("ghcjvm.ffi.javaAllowlist", allowlist);
      }
      body.run();
    } finally {
      if (prevFlag == null) {
        System.clearProperty("ghcjvm.ffi.allowJavaFfi");
      } else {
        System.setProperty("ghcjvm.ffi.allowJavaFfi", prevFlag);
      }
      if (prevAllow == null) {
        System.clearProperty("ghcjvm.ffi.javaAllowlist");
      } else {
        System.setProperty("ghcjvm.ffi.javaAllowlist", prevAllow);
      }
    }
  }

  static void testLoaderGate() {
    byte[] hostCall = plantCallHost();
    withFlag(null, null, () ->
        check("loader.default-closed", !loaderAccepts(hostCall),
            "host call admitted without opt-in"));
    withFlag("false", null, () ->
        check("loader.explicit-false", !loaderAccepts(hostCall),
            "host call admitted with =false"));
    withFlag("true", null, () ->
        check("loader.opt-in", loaderAccepts(hostCall),
            "host call refused with opt-in"));
    withFlag("true", "other.*", () ->
        check("loader.allowlist-refuses", !loaderAccepts(hostCall),
            "host call admitted outside allowlist"));
    withFlag("true", "com.acme.*", () ->
        check("loader.allowlist-admits", loaderAccepts(hostCall),
            "host call refused inside allowlist"));
    withFlag("true", "com/acme/*", () ->
        check("loader.allowlist-slash", loaderAccepts(hostCall),
            "slash-spelled allowlist refused"));

    // INV-HEAP-005 tamper plant: the host owner is allowlisted but
    // the descriptor leaks a runtime-private Closure. Refused in
    // every mode, even fully authorized.
    byte[] tamper = plantTamper();
    withFlag(null, null, () ->
        check("loader.tamper-closed", !loaderAccepts(tamper),
            "tamper admitted without opt-in"));
    withFlag("true", "com.acme.*", () ->
        check("loader.tamper-allowlisted", !loaderAccepts(tamper),
            "tamper admitted despite allowlist"));
    withFlag("true", "ghcjvm.rts.*", () ->
        check("loader.tamper-rts-glob", !loaderAccepts(tamper),
            "tamper admitted via RTS glob"));

    // RTS interop value types: refused by default, admitted opt-in.
    byte[] hostRef = plantClass("p/T1", "ghcjvm/rts/Code", List.of(
        new PlantMethod("box", "(Lghcjvm/rts/HostRef;)Lghcjvm/rts/HostRef;",
            1, 1, new byte[] {(byte) 0x2A, (byte) 0xB0},
            new ArrayList<>())));
    withFlag(null, null, () ->
        check("loader.hostref-closed", !loaderAccepts(hostRef),
            "HostRef descriptor admitted without opt-in"));
    withFlag("true", null, () ->
        check("loader.hostref-open", loaderAccepts(hostRef),
            "HostRef descriptor refused with opt-in"));
    byte[] hsHandle = plantClass("p/T1", "ghcjvm/rts/Code", List.of(
        new PlantMethod("run", "(Lghcjvm/rts/HsHandle;)V",
            1, 1, new byte[] {(byte) 0x2A, (byte) 0x57, (byte) 0xB1},
            new ArrayList<>())));
    withFlag(null, null, () ->
        check("loader.hshandle-closed", !loaderAccepts(hsHandle),
            "HsHandle descriptor admitted without opt-in"));
    withFlag("true", null, () ->
        check("loader.hshandle-open", loaderAccepts(hsHandle),
            "HsHandle descriptor refused with opt-in"));

    // <clinit> CAF prohibition is intact under the opt-in.
    byte[] clinit = plantClass("p/T1", "ghcjvm/rts/Code", List.of(
        new PlantMethod("run", "()V", 0, 0, new byte[] {(byte) 0xB1},
            new ArrayList<>()),
        new PlantMethod("<clinit>", "()V", 0, 0,
            new byte[] {(byte) 0xB1}, new ArrayList<>())));
    withFlag("true", null, () ->
        check("loader.clinit-intact", !loaderAccepts(clinit),
            "<clinit> admitted with opt-in"));
    withFlag(null, null, () ->
        check("loader.clinit-closed", !loaderAccepts(clinit),
            "<clinit> admitted without opt-in"));

    // Pure guest module: passes in every mode (harness sanity).
    // The production LinuxOFD class first failed here. Only the two
    // public syscall owners are exposed. The worker queue, lease and
    // waiter types are scheduler-private, even with Java FFI enabled.
    byte[] dropReturn = {0x57, (byte) 0xb1};
    byte[] ofd = plantOneCall("ghcjvm/rts/OfdWaitOps", "request",
        "(Lghcjvm/rts/Fiber;JJLghcjvm/rts/Addr;)I",
        new byte[] {1, 9, 9, 1}, dropReturn, 6, 0);
    byte[] open = plantOneCall("ghcjvm/rts/OpenRequestOps", "openSafe",
        "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;JJ)I",
        new byte[] {1, 1, 9, 9}, dropReturn, 6, 0);
    withFlag(null, null, () -> {
      check("loader.linux-ofd", loaderAccepts(ofd), "production file lock refused");
      check("loader.safe-open", loaderAccepts(open), "production open refused");
    });
    for (String type : List.of("OfdWaitOps$Waiter", "OpenRequestOps$Request", "NativeOpLease")) {
      byte[] internal = plantOneCall("ghcjvm/rts/" + type, "probe", "()V",
          new byte[0], new byte[] {(byte) 0xb1}, 0, 0);
      withFlag(null, null, () -> check("loader.private-" + type,
          !loaderAccepts(internal), "private resource exposed"));
      withFlag("true", null, () -> check("loader.private-ffi-" + type,
          !loaderAccepts(internal), "private resource exposed through Java FFI"));
    }

    byte[] pure = plantClass("p/T1", "ghcjvm/rts/Code", List.of(
        new PlantMethod("run", "()V", 0, 0, new byte[] {(byte) 0xB1},
            new ArrayList<>())));
    withFlag(null, null, () ->
        check("loader.pure-closed", loaderAccepts(pure),
            "pure module refused without opt-in"));
    withFlag("true", null, () ->
        check("loader.pure-open", loaderAccepts(pure),
            "pure module refused with opt-in"));
  }

  // ---------------------------------------------------------------

  public static void main(String[] args) throws Exception {
    testHostRef();
    testWeakTrace();
    testHsHandle();
    testLoaderGate();
    System.out.println("host-vm-ffi-rts-loader-check: " + failures + " failures, 0 skips");
    if (failures != 0) {
      System.exit(1);
    }
  }
}
