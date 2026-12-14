// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.concurrent.locks.LockSupport;

/**
 * {@code MallocOps.requestAdjustor} checks (adj256): exactly four pinned
 * shapes park the caller while the callback runs as a READY child on the
 * caller's own {@code Scheduler}: {@code int,...->int} (descriptor
 * {@code 'L'} per lane, plus exact {@code True}/{@code False} Bool results
 * on the erased int lane), {@code ->void} (descriptor {@code "v"}, actual
 * unit settles), {@code int64->int64} ({@code "LL"}, exact {@code I64#}
 * boxing both ways) and {@code word64->word64} ({@code "ll"}, exact
 * {@code W64#}). Wide descriptors use the pinned production lane reps
 * ({@code Linker.repCode}: int64 {@code REP_INT}, word64 {@code REP_WORD});
 * forged descriptors, cross combinations, and malformed
 * results (non-unit void, wrong-prim wide results, arbitrary {@code C0}
 * on the Bool lane) fault deterministically.
 */
public final class Adj256Check {
  private Adj256Check() {}

  private static int passed, failed;
  private static Scheduler s;
  private static volatile String seenArgInfo;

  private interface Case {
    void run() throws Throwable;
  }

  private static final Info WORD_INFO =
      Info.constructor("adj256-word", 1, new byte[] {Abi.REP_WORD}, new String[] {"int"});
  // Production descriptors (Linker.repCode): int64 -> REP_INT, word64 -> REP_WORD.
  private static final Info I64_INFO =
      Info.constructor(
          "ghc-internal:GHC.Internal.Int.I64#(d)", 1, new byte[] {Abi.REP_INT},
          new String[] {"int64"});
  private static final Info W64_INFO =
      Info.constructor(
          "ghc-internal:GHC.Internal.Word.W64#(d)", 1, new byte[] {Abi.REP_WORD},
          new String[] {"word64"});
  private static final Info TRUE_INFO =
      Info.constructor(
          "ghc-internal:GHC.Internal.Types.True(d)", 2, new byte[0], new String[0]);
  private static final Info FALSE_TAG1_INFO =
      Info.constructor(
          "ghc-internal:GHC.Internal.Types.False(d)", 1, new byte[0], new String[0]);
  private static final Info UNIT_INFO =
      Info.constructor("ghc-internal:GHC.Internal.Tuple.()", 1, new byte[0], new String[0]);
  private static final Info UNIT_BARE_INFO =
      Info.constructor("GHC.Internal.Tuple.()", 1, new byte[0], new String[0]);
  private static final Info BOGUS_C0_INFO =
      Info.constructor("bogus.False", 1, new byte[0], new String[0]);

  private static long wordAt(Fiber f, int i) {
    return f.r[i] instanceof Con.W1 w ? w.w0 : 0L;
  }

  /** Synthetic one-arg callback: records arg info, returns arg + delta boxed with resultInfo. */
  private static final class AddCode extends Code {
    private final Info self;
    private final Info resultInfo;
    private final long delta;

    AddCode(String name, Info resultInfo, long delta) {
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 0, 1, 1, 0, 1);
      this.resultInfo = resultInfo;
      this.delta = delta;
    }

    @Override
    public int run(int label, Fiber f) {
      seenArgInfo =
          f.r[0] instanceof Con.W1 w && w.info != null
              ? w.info.name + ":rep=" + (w.info.fieldCount() > 0 ? w.info.fieldRep(0) : -1)
              : null;
      f.r[0] = new Con.W1(resultInfo, wordAt(f, 0) + delta);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Synthetic callback returning a preset result object at the given arity. */
  private static final class ConstResultCode extends Code {
    private final Info self;
    private final Object result;

    ConstResultCode(String name, int arity, Object result) {
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 0, arity, 1, 0, arity);
      this.result = result;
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

  public static void main(String[] args) throws Throwable {
    s = new Scheduler(1);
    try {
      run("regression.int-lane-preserved", Adj256Check::intLanePreserved);
      run("positive.void-unit", Adj256Check::voidUnit);
      run("positive.int64-add-one", Adj256Check::int64AddOne);
      run("positive.int64-negative-errno", Adj256Check::int64NegativeErrno);
      run("positive.word64-add-two", Adj256Check::word64AddTwo);
      run("positive.word64-maxbound-bits-errno", Adj256Check::word64MaxBoundBits);
      run("positive.bool-true-false", Adj256Check::boolTrueFalse);
      run("negative.forged-descriptor-refused", Adj256Check::forgedDescriptorRefused);
      run("negative.unsupported-combinations-refused", Adj256Check::unsupportedCombinations);
      run("negative.malformed-result-refused", Adj256Check::malformedResultRefused);
      run("negative.bad-arguments-refused", Adj256Check::badArgumentsRefused);
    } finally {
      s.shutdown();
    }
    System.out.println("adj256 passed=" + passed + " failed=" + failed);
    if (failed != 0) {
      System.exit(1);
    }
  }

  private static void run(String n, Case b) {
    try {
      b.run();
      passed++;
      System.out.println("ok " + n);
    } catch (Throwable t) {
      failed++;
      System.out.println("FAIL " + n + " :: " + t);
    }
  }

  private static void req(boolean c, String d) {
    if (!c) {
      throw new AssertionError(d);
    }
  }

  private static Fiber parkable() {
    Fiber f = s.newFiber(0);
    f.next = ContinueResume.frame();
    return f;
  }

  private static Addr cString(String text) {
    byte[] bytes = (text + "\0").getBytes(StandardCharsets.UTF_8);
    NativeSegment seg = new NativeSegment(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      seg.setByte(i, bytes[i]);
    }
    return Addr.nativeAddr(seg, 0);
  }

  /** Register a fresh adjustor through the production createAdjustor leg. */
  private static Addr adjustor(Code code, String desc) {
    Pap pap = Pap.ofFunction(code.info(0));
    StableTable.StablePtr hptr = StableTable.RUNTIME.mkPtr(pap);
    Addr typeAddr = cString(desc);
    Object stub =
        MallocOps.invokeForeign(
            "createAdjustor", "addr,addr,addr->addr", new Object[] {hptr, 0L, typeAddr});
    req(stub instanceof Addr, "createAdjustor answered " + stub);
    return (Addr) stub;
  }

  private static void freeAdjustor(Addr stub) {
    try {
      MallocOps.freeHaskellFunPtr(stub);
    } catch (RuntimeException ignored) {
    }
  }

  private static void awaitSettled(Fiber f) {
    long deadline = System.nanoTime() + 5_000_000_000L;
    while (f.state == FiberState.BLOCKED) {
      req(System.nanoTime() - deadline < 0L, "scheduler never settled, state=" + f.state);
      s.caps.get(0).drainInbox();
      s.stepCapability(0);
      if (f.state == FiberState.BLOCKED) {
        LockSupport.parkNanos(5_000_000L);
      }
    }
  }

  private static void faulted(Fiber f, int rc, String needle) {
    req(rc == Abi.FAULT, "rc=" + rc + " fault=" + f.faultMessage());
    req(f.state != FiberState.BLOCKED, "fiber parked on refusal");
    req(f.faultMessage() != null && f.faultMessage().contains(needle),
        "fault=" + f.faultMessage());
  }

  private static void applied(Fiber f, long expect) {
    awaitSettled(f);
    req(f.faultMessage() == null, "fault=" + f.faultMessage());
    req(f.readHandoffWord0() == expect, "w0=" + f.readHandoffWord0());
  }

  private static void settledFault(Fiber f, String needle) {
    awaitSettled(f);
    req(f.faultMessage() != null && f.faultMessage().contains(needle),
        "fault=" + f.faultMessage());
  }

  /** Regression: the pre-existing int lane (any W1 result info) still runs. */
  private static void intLanePreserved() {
    Addr stub = adjustor(new AddCode("adj256-int-add", WORD_INFO, 42L), "LL");
    try {
      Fiber f = parkable();
      int rc = MallocOps.requestAdjustor(f, stub, "int->int", new Object[] {42L});
      req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
      applied(f, 84L);
    } finally {
      freeAdjustor(stub);
    }
  }

  private static void voidUnit() {
    Object[][] spellings = {
      {UNIT_INFO, "unit-qualified"},
      {UNIT_BARE_INFO, "bare"},
    };
    for (Object[] spelling : spellings) {
      Addr stub =
          adjustor(
              new ConstResultCode("adj256-void-" + spelling[1], 0, new Con.C0((Info) spelling[0])),
              "v");
      try {
        int before = StableTable.RUNTIME.livePtrs().size();
        Fiber f = parkable();
        f.deviceErrno = 777;
        int rc = MallocOps.requestAdjustor(f, stub, "->void", new Object[0]);
        req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
        applied(f, 0L);
        req(f.deviceErrno == 777, "void settlement clobbered errno: " + f.deviceErrno);
        req(StableTable.RUNTIME.livePtrs().size() == before, "leaked callback root");
      } finally {
        freeAdjustor(stub);
      }
    }
  }

  private static void int64AddOne() {
    Addr stub = adjustor(new AddCode("adj256-i64-add", I64_INFO, 1L), "LL");
    try {
      seenArgInfo = null;
      Fiber f = parkable();
      int rc = MallocOps.requestAdjustor(f, stub, "int64->int64", new Object[] {41L});
      req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
      applied(f, 42L);
      req(seenArgInfo != null && seenArgInfo.contains("GHC.Internal.Int.I64#"),
          "arg not boxed I64#: " + seenArgInfo);
      req(seenArgInfo.contains(":rep=" + Abi.REP_INT),
          "arg I64# lane rep is not production REP_INT: " + seenArgInfo);
    } finally {
      freeAdjustor(stub);
    }
  }

  private static void int64NegativeErrno() {
    Addr stub = adjustor(new AddCode("adj256-i64-add-neg", I64_INFO, 1L), "LL");
    try {
      Fiber f = parkable();
      f.deviceErrno = 777;
      int rc = MallocOps.requestAdjustor(f, stub, "int64->int64", new Object[] {-6L});
      req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
      applied(f, -5L);
      req(f.deviceErrno == 777, "negative int64 lost errno: " + f.deviceErrno);
    } finally {
      freeAdjustor(stub);
    }
    // Signed bounds round-trip on the production REP_INT descriptor
    // (delta 0): Long.MIN_VALUE (negative, errno preserved) and
    // Long.MAX_VALUE settle exactly with no signedness widening.
    Addr idStub = adjustor(new AddCode("adj256-i64-id", I64_INFO, 0L), "LL");
    try {
      Fiber fMin = parkable();
      fMin.deviceErrno = 777;
      int rcMin =
          MallocOps.requestAdjustor(fMin, idStub, "int64->int64", new Object[] {Long.MIN_VALUE});
      req(rcMin == Abi.BLOCK, "rc=" + rcMin + " fault=" + fMin.faultMessage());
      applied(fMin, Long.MIN_VALUE);
      req(fMin.deviceErrno == 777, "Long.MIN_VALUE int64 lost errno: " + fMin.deviceErrno);
      Fiber fMax = parkable();
      int rcMax =
          MallocOps.requestAdjustor(fMax, idStub, "int64->int64", new Object[] {Long.MAX_VALUE});
      req(rcMax == Abi.BLOCK, "rc=" + rcMax + " fault=" + fMax.faultMessage());
      applied(fMax, Long.MAX_VALUE);
    } finally {
      freeAdjustor(idStub);
    }
  }

  private static void word64AddTwo() {
    Addr stub = adjustor(new AddCode("adj256-w64-add", W64_INFO, 2L), "ll");
    try {
      seenArgInfo = null;
      Fiber f = parkable();
      int rc = MallocOps.requestAdjustor(f, stub, "word64->word64", new Object[] {4L});
      req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
      applied(f, 6L);
      req(seenArgInfo != null && seenArgInfo.contains("GHC.Internal.Word.W64#"),
          "arg not boxed W64#: " + seenArgInfo);
      req(seenArgInfo.contains(":rep=" + Abi.REP_WORD),
          "arg W64# lane rep is not production REP_WORD: " + seenArgInfo);
    } finally {
      freeAdjustor(stub);
    }
  }

  private static void word64MaxBoundBits() {
    Addr stub = adjustor(new AddCode("adj256-w64-add-max", W64_INFO, 2L), "ll");
    try {
      Fiber f = parkable();
      f.deviceErrno = 777;
      int rc = MallocOps.requestAdjustor(f, stub, "word64->word64", new Object[] {-3L});
      req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
      applied(f, -1L);
      req(f.deviceErrno == 777, "all-ones word64 lost errno: " + f.deviceErrno);
    } finally {
      freeAdjustor(stub);
    }
    // Unsigned bound: all-ones bits (Word64 max) round-trip exactly on
    // the production REP_WORD descriptor (delta 0), errno preserved.
    Addr idStub = adjustor(new AddCode("adj256-w64-id", W64_INFO, 0L), "ll");
    try {
      Fiber f = parkable();
      f.deviceErrno = 777;
      int rc = MallocOps.requestAdjustor(f, idStub, "word64->word64", new Object[] {-1L});
      req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
      applied(f, -1L);
      req(f.deviceErrno == 777, "word64 max bits lost errno: " + f.deviceErrno);
    } finally {
      freeAdjustor(idStub);
    }
  }

  // Mixed Bool lane reviewed: True/False are nullary (empty field
  // reps), so the int64 REP_INT / word64 REP_WORD pin cannot reach
  // them; they still settle as 1/0 on the erased legacy int lane.
  private static void boolTrueFalse() {
    Object[][] cases = {
      {new Con.C0(TRUE_INFO), 1L, "true"},
      {new Con.C0(FALSE_TAG1_INFO), 0L, "false"},
    };
    for (Object[] c : cases) {
      Addr stub =
          adjustor(new ConstResultCode("adj256-bool-" + c[2], 1, c[0]), "LL");
      try {
        Fiber f = parkable();
        int rc = MallocOps.requestAdjustor(f, stub, "int->int", new Object[] {42L});
        req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
        applied(f, (Long) c[1]);
      } finally {
        freeAdjustor(stub);
      }
    }
  }

  private static void forgedDescriptorRefused() {
    // Each signature is well-formed for its lane but the registered
    // descriptor is forged/mismatched: the pinned descriptor refuses.
    String[][] cases = {
      {"LL", "word64->word64", "one"},
      {"ll", "int64->int64", "one"},
      {"L", "->void", "zero"},
      {"v", "->int", "zero"},
    };
    for (int i = 0; i < cases.length; i++) {
      Addr stub = adjustor(new AddCode("adj256-forged-" + i, WORD_INFO, 0L), cases[i][0]);
      try {
        Object[] callArgs = "zero".equals(cases[i][2]) ? new Object[0] : new Object[] {42L};
        Fiber f = parkable();
        faulted(f, MallocOps.requestAdjustor(f, stub, cases[i][1], callArgs), "incompatible");
      } finally {
        freeAdjustor(stub);
      }
    }
  }

  private static void unsupportedCombinations() {
    Addr stub = adjustor(new AddCode("adj256-combo", WORD_INFO, 0L), "LL");
    try {
      String[] sigs = {
        "word64->int", "int64->word64", "int->void", "int64,int64->int64", "->word64", "->int64",
      };
      for (String sig : sigs) {
        Fiber f = parkable();
        faulted(f, MallocOps.requestAdjustor(f, stub, sig, new Object[] {42L, 1L}), "unsupported");
      }
    } finally {
      freeAdjustor(stub);
    }
  }

  private static void malformedResultRefused() {
    // Void lane returning a W1 instead of the unit constructor.
    Addr voidStub =
        adjustor(new ConstResultCode("adj256-void-w1", 0, new Con.W1(WORD_INFO, 7L)), "v");
    try {
      Fiber f = parkable();
      int rc = MallocOps.requestAdjustor(f, voidStub, "->void", new Object[0]);
      req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
      settledFault(f, "not the unit constructor");
    } finally {
      freeAdjustor(voidStub);
    }
    // Int64 lane returning an I#-boxed (any other) W1 instead of I64#.
    Addr i64Stub = adjustor(new AddCode("adj256-i64-forged", WORD_INFO, 0L), "LL");
    try {
      Fiber f = parkable();
      int rc = MallocOps.requestAdjustor(f, i64Stub, "int64->int64", new Object[] {41L});
      req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
      settledFault(f, "not a boxed GHC.Internal.Int.I64#");
    } finally {
      freeAdjustor(i64Stub);
    }
    // Int lane returning an arbitrary C0, and a True-named C0 with wrong tag.
    Object[] forged = {
      new Con.C0(BOGUS_C0_INFO),
      new Con.C0(Info.constructor("ghc-internal:GHC.Internal.Types.True(d)", 1, new byte[0], new String[0])),
    };
    for (int i = 0; i < forged.length; i++) {
      Addr stub = adjustor(new ConstResultCode("adj256-int-forged-" + i, 1, forged[i]), "LL");
      try {
        Fiber f = parkable();
        int rc = MallocOps.requestAdjustor(f, stub, "int->int", new Object[] {42L});
        req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
        settledFault(f, "not a boxed signed 64-bit int");
      } finally {
        freeAdjustor(stub);
      }
    }
    // Forged field shape on correctly named/tagged descriptors: the
    // exact unit/Bool/I64#/W64# discriminants also pin field count,
    // lane representation, and (where present) semantic reps, so a
    // name+tag match on the wrong shape refuses at settlement.
    Info forgedUnitArity =
        Info.constructor(
            "ghc-internal:GHC.Internal.Tuple.()", 1, new byte[] {Abi.REP_WORD},
            new String[] {"int"});
    Addr unitStub =
        adjustor(
            new ConstResultCode("adj256-void-forgedarity", 0, new Con.C0(forgedUnitArity)), "v");
    try {
      Fiber f = parkable();
      int rc = MallocOps.requestAdjustor(f, unitStub, "->void", new Object[0]);
      req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
      settledFault(f, "not the unit constructor");
    } finally {
      freeAdjustor(unitStub);
    }
    Info forgedTrueArity =
        Info.constructor(
            "ghc-internal:GHC.Internal.Types.True(d)", 2, new byte[] {Abi.REP_WORD},
            new String[] {"int"});
    Addr boolStub =
        adjustor(
            new ConstResultCode("adj256-bool-forgedarity", 1, new Con.C0(forgedTrueArity)), "LL");
    try {
      Fiber f = parkable();
      int rc = MallocOps.requestAdjustor(f, boolStub, "int->int", new Object[] {42L});
      req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
      settledFault(f, "not a boxed signed 64-bit int");
    } finally {
      freeAdjustor(boolStub);
    }
    // Wrong signedness refuses with no widening: REP_WORD/"int64" is the
    // old fake-valid I64# shape (previously settled; the production
    // descriptor is REP_INT), and REP_INT/"word64" pins semantics apart
    // from the lane rep.
    Info[] forgedWide = {
      Info.constructor(
          "ghc-internal:GHC.Internal.Int.I64#(d)", 1, new byte[0], new String[0]),
      Info.constructor(
          "ghc-internal:GHC.Internal.Int.I64#(d)", 1, new byte[] {Abi.REP_REF},
          new String[] {"lifted"}),
      Info.constructor(
          "ghc-internal:GHC.Internal.Int.I64#(d)", 1, new byte[] {Abi.REP_WORD},
          new String[] {"word64"}),
      Info.constructor(
          "ghc-internal:GHC.Internal.Int.I64#(d)", 1, new byte[] {Abi.REP_WORD},
          new String[] {"int64"}),
      Info.constructor(
          "ghc-internal:GHC.Internal.Int.I64#(d)", 1, new byte[] {Abi.REP_INT},
          new String[] {"word64"}),
    };
    for (int i = 0; i < forgedWide.length; i++) {
      Addr stub = adjustor(new AddCode("adj256-i64-forgedshape-" + i, forgedWide[i], 0L), "LL");
      try {
        Fiber f = parkable();
        int rc = MallocOps.requestAdjustor(f, stub, "int64->int64", new Object[] {41L});
        req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
        settledFault(f, "not a boxed GHC.Internal.Int.I64#");
      } finally {
        freeAdjustor(stub);
      }
    }
    // Wrong signedness on the unsigned lane, both ways: correct rep
    // with signed semantics, and signed rep with unsigned semantics.
    Info[] forgedW64 = {
      Info.constructor(
          "ghc-internal:GHC.Internal.Word.W64#(d)", 1, new byte[] {Abi.REP_WORD},
          new String[] {"int64"}),
      Info.constructor(
          "ghc-internal:GHC.Internal.Word.W64#(d)", 1, new byte[] {Abi.REP_INT},
          new String[] {"word64"}),
    };
    for (int i = 0; i < forgedW64.length; i++) {
      Addr w64Stub = adjustor(new AddCode("adj256-w64-forgedsem-" + i, forgedW64[i], 0L), "ll");
      try {
        Fiber f = parkable();
        int rc = MallocOps.requestAdjustor(f, w64Stub, "word64->word64", new Object[] {41L});
        req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
        settledFault(f, "not a boxed GHC.Internal.Word.W64#");
      } finally {
        freeAdjustor(w64Stub);
      }
    }
  }

  private static void badArgumentsRefused() {
    Addr w64Stub = adjustor(new AddCode("adj256-w64-badargs", W64_INFO, 0L), "ll");
    try {
      Fiber f1 = parkable();
      faulted(f1, MallocOps.requestAdjustor(f1, w64Stub, "word64->word64",
          new Object[] {Integer.valueOf(42)}), "not a Long");
      Fiber f2 = parkable();
      faulted(f2, MallocOps.requestAdjustor(f2, w64Stub, "word64->word64",
          new Object[0]), "were passed");
    } finally {
      freeAdjustor(w64Stub);
    }
    Addr voidStub = adjustor(new ConstResultCode("adj256-void-badargs", 0, new Con.C0(UNIT_INFO)), "v");
    try {
      Fiber f3 = parkable();
      faulted(f3, MallocOps.requestAdjustor(f3, voidStub, "->void",
          new Object[] {42L}), "were passed");
    } finally {
      freeAdjustor(voidStub);
    }
  }
}
