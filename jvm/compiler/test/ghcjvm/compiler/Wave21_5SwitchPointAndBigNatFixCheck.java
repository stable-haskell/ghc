// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.ByteArrayOps;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.RtsSwitchPoints;
import java.lang.management.ManagementFactory;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 21.5 regression + litmus suite (shipped-code bugfix).
 *
 * <ul>
 *   <li>{@code MutableCallSite} guard folding + {@code syncAll}
 *       invalidation/reset round-trips (all six guards plus the folded
 *       single-capability + no-pin-or-shrink conjunction).</li>
 *   <li>{@code ByteArray.unpinnedAtBirth} scalar read/write fast lanes,
 *       plus {@code pin} / {@code shrink} transition safety (the
 *       invalidating mutation always lands after the guard retires).</li>
 *   <li>All three wired Wave-20 {@code Codegen} hooks: show length/fold
 *       fusion (zero {@code Con.R2} spine cells), the speculative
 *       {@code IS} loop (plus {@code Long.MAX_VALUE} overflow fallback),
 *       and the counted-loop view hoist.</li>
 *   <li>{@code BigNatOps.pow2(0..4096)} against
 *       {@code BigInteger.ONE.shiftLeft}, and small-vs-wide {@code
 *       integerMod} / {@code Rem} / {@code Div} / {@code Quot} (plus {@code
 *       QuotRem} / {@code DivMod}) differentials across positive, negative,
 *       and zero inputs.</li>
 * </ul>
 */
public final class Wave21_5SwitchPointAndBigNatFixCheck {
  private Wave21_5SwitchPointAndBigNatFixCheck() {}

  private static int failures = 0;

  private static void check(String name, boolean cond) {
    if (!cond) {
      failures++;
      System.out.println("FAIL " + name);
    }
  }

  private static Info linkedInfo(String name, int tag, byte[] reps, String[] sems) {
    return Info.constructor(name, tag, reps, sems);
  }

  private static final Info T_IS =
      linkedInfo("IS", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
  private static final Info T_IP =
      linkedInfo("IP", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
  private static final Info T_IN =
      linkedInfo("IN", 3, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
  private static final Info T_CONS =
      linkedInfo(":", 1, new byte[] {Abi.REP_REF, Abi.REP_REF},
          new String[] {"unlifted", "unlifted"});
  private static final Info T_CHAR =
      linkedInfo("C#", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
  private static final Info T_NIL = linkedInfo("[]", 0, new byte[0], new String[0]);

  private static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 63) {
      return new Con.W1(T_IS, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(T_IP, BigNatOps.fromBigInteger(v));
    }
    return new Con.R1(T_IN, BigNatOps.fromBigInteger(v.negate()));
  }

  private static BigInteger integerOf(Object c) {
    Con k = BigNatOps.unwrapEvaluatedCon(c);
    if (k instanceof Con.W1 w) {
      return BigInteger.valueOf(w.w0);
    }
    Con.R1 r = (Con.R1) k;
    BigInteger mag = BigNatOps.toBigInteger((ByteArray) r.r0);
    return k.info == T_IN ? mag.negate() : mag;
  }

  public static void main(String[] args) {
    RtsSwitchPoints.resetForTests();
    switchPointRoundTrips();
    infoAddrGuardRouting();
    byteArrayBirthLanes();
    hoistedByteLanes();
    codegenHookPredicates();
    showLengthShapes();
    pow2Shapes();
    countedLoopShapes();
    speculativeLoopShapes();
    foldShowShapes();
    pow2Values();
    smallVsWideDifferentials();
    speculativeLoopSums();
    showFusionValues();
    showBytesBoxedValues();
    RtsSwitchPoints.resetForTests();
    if (failures != 0) {
      System.out.println("Wave21_5SwitchPointAndBigNatFixCheck FAILURES=" + failures);
      System.exit(1);
    }
    System.out.println("Wave21_5SwitchPointAndBigNatFixCheck ok");
  }

  // ------------------------------------------------ switch-point guards

  private static void switchPointRoundTrips() {
    RtsSwitchPoints.resetForTests();
    check("w21.5: initial single capability", RtsSwitchPoints.isSingleCapability());
    check("w21.5: initial no-pin-or-shrink", RtsSwitchPoints.isNoPinOrShrink());
    check("w21.5: initial conjunction", RtsSwitchPoints.isSingleCapabilityAndNoPinOrShrink());
    check("w21.5: initial fast conjunction", RtsSwitchPoints.fastSingleCapNoPinOrShrink());
    check("w21.5: initial no-prompts", RtsSwitchPoints.isNoPrompts());
    check("w21.5: initial no-async-throw", RtsSwitchPoints.isNoAsyncThrow());
    check("w21.5: initial single-fiber-unbounded",
        RtsSwitchPoints.isSingleFiberUnbounded());
    // Production invokers agree with the flags while valid.
    check("w21.5: invoker single capability", invoke(RtsSwitchPoints.mhSingleCapability()));
    check("w21.5: invoker conjunction", invoke(RtsSwitchPoints.mhSingleCapNoPinOrShrink()));

    RtsSwitchPoints.invalidateSingleCapability();
    check("w21.5: single-capability retired", !RtsSwitchPoints.isSingleCapability());
    check("w21.5: conjunction retired with capability",
        !RtsSwitchPoints.fastSingleCapNoPinOrShrink());
    check("w21.5: no-pin-or-shrink survives capability loss",
        RtsSwitchPoints.isNoPinOrShrink());
    check("w21.5: invoker tracks retirement", !invoke(RtsSwitchPoints.mhSingleCapability()));
    check("w21.5: conjunction invoker tracks retirement",
        !invoke(RtsSwitchPoints.mhSingleCapNoPinOrShrink()));
    // Idempotent: a second invalidate pays no second fence and stays false.
    RtsSwitchPoints.invalidateSingleCapability();
    check("w21.5: single-capability stays retired", !RtsSwitchPoints.isSingleCapability());

    // Reset reinstalls constant-true targets: the folded guards observe the
    // reset era JVM-wide (syncAll) without restarting the VM.
    RtsSwitchPoints.resetForTests();
    check("w21.5: reset restores capability", RtsSwitchPoints.isSingleCapability());
    check("w21.5: reset restores conjunction", RtsSwitchPoints.fastSingleCapNoPinOrShrink());
    check("w21.5: reset restores invoker", invoke(RtsSwitchPoints.mhSingleCapability()));

    RtsSwitchPoints.invalidateNoPinOrShrink();
    check("w21.5: no-pin-or-shrink retired", !RtsSwitchPoints.isNoPinOrShrink());
    check("w21.5: conjunction retired with pin-or-shrink",
        !RtsSwitchPoints.fastSingleCapNoPinOrShrink());
    check("w21.5: capability survives pin-or-shrink loss",
        RtsSwitchPoints.isSingleCapability());
    RtsSwitchPoints.resetForTests();

    RtsSwitchPoints.invalidateNoPrompts();
    check("w21.5: no-prompts retired", !RtsSwitchPoints.isNoPrompts());
    check("w21.5: capability survives prompt", RtsSwitchPoints.isSingleCapability());
    RtsSwitchPoints.resetForTests();
    check("w21.5: reset restores prompts", RtsSwitchPoints.isNoPrompts());

    RtsSwitchPoints.invalidateSingleFiberUnbounded();
    check("w21.5: single-fiber-unbounded retired",
        !RtsSwitchPoints.isSingleFiberUnbounded());
    RtsSwitchPoints.resetForTests();
    check("w21.5: reset restores unbounded", RtsSwitchPoints.isSingleFiberUnbounded());

    RtsSwitchPoints.invalidateNoAsyncThrow();
    check("w21.5: no-async-throw retired", !RtsSwitchPoints.isNoAsyncThrow());
    check("w21.5: async throw also retires unbounded",
        !RtsSwitchPoints.isSingleFiberUnbounded());
    RtsSwitchPoints.resetForTests();
    check("w21.5: reset restores async+unbounded",
        RtsSwitchPoints.isNoAsyncThrow() && RtsSwitchPoints.isSingleFiberUnbounded());
  }

  private static boolean invoke(java.lang.invoke.MethodHandle mh) {
    try {
      return (boolean) mh.invokeExact();
    } catch (Throwable t) {
      throw new AssertionError(t);
    }
  }

  // ------------------------------------------------ ByteArray birth lanes

  private static void byteArrayBirthLanes() {
    RtsSwitchPoints.resetForTests();
    ByteArray a = new ByteArray(64);
    for (int i = 0; i < 64; i++) {
      a.writeInt8(i, (byte) (i * 7 + 13));
    }
    boolean roundTrip = true;
    for (int i = 0; i < 64; i++) {
      roundTrip &= a.readInt8(i) == (byte) (i * 7 + 13);
    }
    check("w21.5: unpinned int8 round-trip", roundTrip);

    for (int i = 0; i < 32; i++) {
      a.writeInt16(i * 2, (short) (i * 257 - 1000));
    }
    roundTrip = true;
    for (int i = 0; i < 32; i++) {
      roundTrip &= a.readInt16(i * 2) == (short) (i * 257 - 1000);
    }
    check("w21.5: unpinned int16 round-trip", roundTrip);

    for (int i = 0; i < 16; i++) {
      a.writeInt32(i * 4, i * 0x10101 + 7);
    }
    roundTrip = true;
    for (int i = 0; i < 16; i++) {
      roundTrip &= a.readInt32(i * 4) == i * 0x10101 + 7;
    }
    check("w21.5: unpinned int32 round-trip", roundTrip);

    for (int i = 0; i < 8; i++) {
      a.writeInt64(i * 8, 0x0102030405060708L * (i + 1));
    }
    roundTrip = true;
    for (int i = 0; i < 8; i++) {
      roundTrip &= a.readInt64(i * 8) == 0x0102030405060708L * (i + 1);
    }
    check("w21.5: unpinned int64 round-trip", roundTrip);

    a.writeFloat(0, 1.5f);
    a.writeDouble(8, -2.25);
    check("w21.5: unpinned float/double round-trip",
        a.readFloat(0) == 1.5f && a.readDouble(8) == -2.25);

    // Unaligned 64-bit lanes stay exact through the birth lane.
    a.writeInt64(3, 0x1122334455667788L);
    check("w21.5: unpinned unaligned int64", a.readInt64(3) == 0x1122334455667788L);
    a.writeDouble(5, 3.14159);
    check("w21.5: unpinned unaligned double", a.readDouble(5) == 3.14159);

    // Bounds still refuse on the birth lane (fail-closed, same diagnostics).
    boolean boundsRefused = false;
    try {
      a.readInt8(64);
    } catch (IndexOutOfBoundsException | IllegalStateException e) {
      boundsRefused = true;
    }
    check("w21.5: birth lane bounds refuse", boundsRefused);

    // Pinned-at-birth arrays take the legacy lane but stay exact.
    ByteArray pinned = ByteArrayOps.newPinnedByteArray(32);
    for (int i = 0; i < 32; i++) {
      pinned.writeInt8(i, (byte) (i + 1));
    }
    roundTrip = true;
    for (int i = 0; i < 32; i++) {
      roundTrip &= pinned.readInt8(i) == (byte) (i + 1);
    }
    check("w21.5: pinned-at-birth round-trip", roundTrip);

    // Frozen stores refuse; frozen reads stay exact.
    ByteArray fz = a.freeze();
    check("w21.5: frozen read exact", fz.readInt8(0) == a.readInt8(0));
    boolean frozenRefused = false;
    try {
      fz.writeInt8(0, (byte) 0);
    } catch (IllegalStateException e) {
      frozenRefused = true;
    }
    check("w21.5: frozen store refuses", frozenRefused);

    // pin() retires the guard BEFORE the mutation lands: post-pin reads
    // are exact on the legacy lane and the speculation reads retired.
    ByteArray p = new ByteArray(64);
    for (int i = 0; i < 64; i++) {
      p.writeInt8(i, (byte) (i * 3 + 1));
    }
    p.pin();
    check("w21.5: pin retires speculation", !RtsSwitchPoints.isNoPinOrShrink());
    check("w21.5: pin retires conjunction", !RtsSwitchPoints.fastSingleCapNoPinOrShrink());
    roundTrip = true;
    for (int i = 0; i < 64; i++) {
      roundTrip &= p.readInt8(i) == (byte) (i * 3 + 1);
    }
    check("w21.5: post-pin reads exact", roundTrip);
    RtsSwitchPoints.resetForTests();

    // shrink() retires the guard and narrows the logical length.
    ByteArray s = new ByteArray(64);
    for (int i = 0; i < 64; i++) {
      s.writeInt8(i, (byte) i);
    }
    s.shrink(32);
    check("w21.5: shrink retires speculation", !RtsSwitchPoints.isNoPinOrShrink());
    roundTrip = s.length() == 32;
    for (int i = 0; i < 32; i++) {
      roundTrip &= s.readInt8(i) == (byte) i;
    }
    check("w21.5: post-shrink reads exact", roundTrip);
    RtsSwitchPoints.resetForTests();
    check("w21.5: reset restores after shrink", RtsSwitchPoints.fastSingleCapNoPinOrShrink());
  }

  // ------------------------------------------------ hoisted view lanes

  private static void hoistedByteLanes() {
    RtsSwitchPoints.resetForTests();
    ByteArray a = new ByteArray(64);
    for (int i = 0; i < 64; i++) {
      a.writeInt8(i, (byte) (i * 5 + 2));
    }
    ByteArray.CountedLoopView v = ByteArray.countedLoopView(a);
    boolean roundTrip = true;
    for (int i = 0; i < 64; i++) {
      roundTrip &= ByteArrayOps.indexWord8Hoisted(a, v, i) == ((i * 5 + 2) & 0xFFL);
    }
    check("w21.5: hoisted read lane exact", roundTrip);

    for (int i = 0; i < 64; i++) {
      ByteArrayOps.writeWord8Hoisted(a, v, i, i + 100);
    }
    roundTrip = true;
    for (int i = 0; i < 64; i++) {
      roundTrip &= a.readInt8(i) == (byte) (i + 100);
    }
    check("w21.5: hoisted write lane exact", roundTrip);

    // A null view is the legacy lane (same diagnostics).
    check("w21.5: null view falls back",
        ByteArrayOps.indexWord8Hoisted(a, null, 7) == (a.readInt8(7) & 0xFFL));

    // A pinned view can never take the fast lane, but stays exact.
    ByteArray pinned = ByteArrayOps.newPinnedByteArray(16);
    pinned.writeInt8(3, (byte) 9);
    ByteArray.CountedLoopView pv = ByteArray.countedLoopView(pinned);
    check("w21.5: pinned view falls back",
        ByteArrayOps.indexWord8Hoisted(pinned, pv, 3) == 9L);
    check("w21.5: pinned view not single-cap", !ByteArray.countedLoopSingleCap(pv));

    // Out-of-range indexes fall back to the legacy diagnostics.
    boolean refused = false;
    try {
      ByteArrayOps.indexWord8Hoisted(a, v, 64);
    } catch (IndexOutOfBoundsException | IllegalStateException e) {
      refused = true;
    }
    check("w21.5: hoisted bounds refuse", refused);

    // A stale view (guard retired by a later pin) falls back, staying exact.
    ByteArray st = new ByteArray(16);
    for (int i = 0; i < 16; i++) {
      st.writeInt8(i, (byte) i);
    }
    ByteArray.CountedLoopView sv = ByteArray.countedLoopView(st);
    st.pin();
    check("w21.5: stale view falls back",
        ByteArrayOps.indexWord8Hoisted(st, sv, 4) == 4L);
    RtsSwitchPoints.resetForTests();
  }

  // ------------------------------------------------ hook predicates

  private static void codegenHookPredicates() {
    // Show fusion vocabulary: RTS entries plus the W6-1 JSTG producers.
    check("w21.5: show fusion integerShowLength", Codegen.isShowFusionOp("integerShowLength"));
    check("w21.5: show fusion integerToStringBytes",
        Codegen.isShowFusionOp("integerToStringBytes"));
    check("w21.5: show fusion foldShowBytes", Codegen.isShowFusionOp("foldShowBytes"));
    check("w21.5: show fusion JSTG producer",
        Codegen.isShowFusionOp("$fShowInteger_integerToString'"));
    check("w21.5: show fusion showsPrec worker", Codegen.isShowFusionOp("$w$cshowsPrec2"));
    check("w21.5: show fusion rejects show",
        !Codegen.isShowFusionOp("integerToString") && !Codegen.isShowFusionOp("length"));
    // Speculative IS vocabulary: the per-op IS speculation set.
    check("w21.5: speculative integerAdd", Codegen.isSpeculativeIsLoopOp("integerAdd"));
    check("w21.5: speculative integerSub", Codegen.isSpeculativeIsLoopOp("integerSub"));
    check("w21.5: speculative integerMul", Codegen.isSpeculativeIsLoopOp("integerMul"));
    check("w21.5: speculative integerXor", Codegen.isSpeculativeIsLoopOp("integerXor"));
    check("w21.5: speculative integerFromInt", Codegen.isSpeculativeIsLoopOp("integerFromInt"));
    check("w21.5: speculative rejects div",
        !Codegen.isSpeculativeIsLoopOp("integerDiv")
            && !Codegen.isSpeculativeIsLoopOp("length")
            && !Codegen.isSpeculativeIsLoopOp(null));
  }

  // ------------------------------------------------ synthetic JSTG

  private static Ident id(String key, String unit, String module, String name) {
    return new Ident(key, "id", unit, module, "value", name, null, 0);
  }

  private static Ident localId(String name) {
    return new Ident(name, "id", null, null, "value", name, null, 0);
  }

  private static Binder liftedBinder(String name) {
    return new Binder(localId(name), List.of(Rep.LIFTED), false);
  }

  private static Binder intBinder(String name) {
    return new Binder(localId(name), List.of(Rep.INT), false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  /** A nullary thunk closure right-hand side for a let-bound expression. */
  private static Closure thunk(Expr body) {
    return new Closure("reentrant", "none", List.of(), List.of(), body, null, false);
  }

  private static void showLengthShapes() {
    Ident nId = localId("n");
    Ident tmpId = localId("t");
    Ident nilId = id("nil", "base", "GHC.Types", "[]");
    Ident lengthFun = id("length", "base", "GHC.Internal.List", "length");
    Ident showFun =
        id("$fShowInteger_integerToString'", "base", "GHC.Internal.Show",
            "$fShowInteger_integerToString'");
    // length (integerToString n []) with the nil passed as a shared static.
    App showApp = new App(showFun, List.of(new VarArg(nId), new VarArg(nilId)));
    Closure cl = new Closure("reentrant", "none", List.of(), List.of(liftedBinder("n")),
        new LetE(false, false,
            List.of(new Bind(new Binder(tmpId, List.of(Rep.LIFTED), false), thunk(showApp))),
            new App(lengthFun, List.of(new VarArg(tmpId)))),
        List.of(Rep.INT), false);
    check("w21.5: show-length shape fires", BigNatIntrinsic.isShowLengthShape(cl));

    // A non-nil tail must refuse (length would add the tail).
    Ident csId = localId("cs");
    App showApp2 = new App(showFun, List.of(new VarArg(nId), new VarArg(csId)));
    Closure cl2 = new Closure("reentrant", "none", List.of(), List.of(liftedBinder("n")),
        new LetE(false, false,
            List.of(new Bind(new Binder(tmpId, List.of(Rep.LIFTED), false), thunk(showApp2))),
            new App(lengthFun, List.of(new VarArg(tmpId)))),
        List.of(Rep.INT), false);
    check("w21.5: show-length rejects open tail", !BigNatIntrinsic.isShowLengthShape(cl2));

    // A user-land length must refuse (module gate, no shadowing fuse).
    Ident lengthUser = id("length", null, null, "length");
    Closure cl3 = new Closure("reentrant", "none", List.of(), List.of(liftedBinder("n")),
        new LetE(false, false,
            List.of(new Bind(new Binder(tmpId, List.of(Rep.LIFTED), false), thunk(showApp))),
            new App(lengthUser, List.of(new VarArg(tmpId)))),
        List.of(Rep.INT), false);
    check("w21.5: show-length rejects local length", !BigNatIntrinsic.isShowLengthShape(cl3));

    // showsPrec with nonzero precedence must refuse (parens change length).
    Ident precFun = id("$w$cshowsPrec2", "base", "GHC.Internal.Show", "$w$cshowsPrec2");
    App showApp3 = new App(precFun,
        List.of(new LitArg(intLit("1")), new VarArg(nId), new VarArg(nilId)));
    Closure cl4 = new Closure("reentrant", "none", List.of(), List.of(liftedBinder("n")),
        new LetE(false, false,
            List.of(new Bind(new Binder(tmpId, List.of(Rep.LIFTED), false), thunk(showApp3))),
            new App(lengthFun, List.of(new VarArg(tmpId)))),
        List.of(Rep.INT), false);
    check("w21.5: show-length rejects nonzero prec", !BigNatIntrinsic.isShowLengthShape(cl4));

    // showsPrec with precedence 0 fuses (same rendering as show).
    App showApp4 = new App(precFun,
        List.of(new LitArg(intLit("0")), new VarArg(nId), new VarArg(nilId)));
    Closure cl5 = new Closure("reentrant", "none", List.of(), List.of(liftedBinder("n")),
        new LetE(false, false,
            List.of(new Bind(new Binder(tmpId, List.of(Rep.LIFTED), false), thunk(showApp4))),
            new App(lengthFun, List.of(new VarArg(tmpId)))),
        List.of(Rep.INT), false);
    check("w21.5: show-length fires on showsPrec 0", BigNatIntrinsic.isShowLengthShape(cl5));
  }

  private static void pow2Shapes() {
    Ident kId = localId("k");
    Ident twoId = localId("two");
    Ident powFun = id("^", "base", "GHC.Internal.Num", "^");
    Ident fromIntFun = id("integerFromInt", "ghc-internal",
        "GHC.Internal.Bignum.Integer", "integerFromInt");
    App twoApp = new App(fromIntFun, List.of(new LitArg(intLit("2"))));
    Closure cl = new Closure("reentrant", "none", List.of(), List.of(intBinder("k")),
        new LetE(false, false,
            List.of(new Bind(new Binder(twoId, List.of(Rep.LIFTED), false), thunk(twoApp))),
            new App(powFun, List.of(new VarArg(twoId), new VarArg(kId)))),
        List.of(Rep.LIFTED), false);
    check("w21.5: pow2 shape fires", BigNatIntrinsic.isPow2Shape(cl));

    // A boxed exponent cannot feed the register lane.
    Closure clBoxed = new Closure("reentrant", "none", List.of(), List.of(liftedBinder("k")),
        new LetE(false, false,
            List.of(new Bind(new Binder(twoId, List.of(Rep.LIFTED), false), thunk(twoApp))),
            new App(powFun, List.of(new VarArg(twoId), new VarArg(localId("k"))))),
        List.of(Rep.LIFTED), false);
    check("w21.5: pow2 rejects boxed exponent", !BigNatIntrinsic.isPow2Shape(clBoxed));

    // A non-literal base is the generic loop, not the shift intrinsic.
    Ident yId = localId("y");
    Closure clBase = new Closure("reentrant", "none", List.of(),
        List.of(intBinder("k"), liftedBinder("y")),
        new App(powFun, List.of(new VarArg(yId), new VarArg(kId))),
        List.of(Rep.LIFTED), false);
    check("w21.5: pow2 rejects unknown base", !BigNatIntrinsic.isPow2Shape(clBase));
  }

  private static void countedLoopShapes() {
    long before = Codegen.countedLoopHoists;
    Ident fnId = id("fill", "u", "M", "fill");
    Ident baId = localId("ba");
    Ident iId = localId("i");
    OpE read = new OpE(new Op("primop", "readWord8Array#", null, null, null, null, null),
        List.of(new VarArg(baId), new VarArg(iId)), List.of(Rep.WORD), null);
    Closure loop = new Closure("reentrant", "none", List.of(),
        List.of(liftedBinder("ba"), intBinder("i")),
        new CaseE(read, new Binder(localId("b"), List.of(Rep.WORD), false),
            new AltType("prim", 0, null, Rep.INT),
            List.of(new Alt("default", null, null, List.of(),
                new App(fnId, List.of(new VarArg(baId), new VarArg(iId)))))),
        List.of(Rep.LIFTED), false);
    check("w21.5: counted loop classifies", Codegen.isCountedByteLoopFn(fnId, loop));

    // Two lifted formals: the hoisted array is ambiguous, refuse.
    Closure loopTwo = new Closure("reentrant", "none", List.of(),
        List.of(liftedBinder("ba"), liftedBinder("bb"), intBinder("i")),
        new CaseE(read, new Binder(localId("b"), List.of(Rep.WORD), false),
            new AltType("prim", 0, null, Rep.INT),
            List.of(new Alt("default", null, null, List.of(),
                new App(fnId,
                    List.of(new VarArg(baId), new VarArg(localId("bb")), new VarArg(iId)))))),
        List.of(Rep.LIFTED), false);
    check("w21.5: counted loop rejects two arrays",
        !Codegen.isCountedByteLoopFn(fnId, loopTwo));

    // A non-self-recursive body is not a loop: no hoist.
    Closure noLoop = new Closure("reentrant", "none", List.of(),
        List.of(liftedBinder("ba"), intBinder("i")), read, List.of(Rep.LIFTED), false);
    check("w21.5: counted loop rejects straight line",
        !Codegen.isCountedByteLoopFn(fnId, noLoop));
    check("w21.5: no hoists recorded without emission", Codegen.countedLoopHoists == before);
  }

  // ------------------------------------------------ speculative loop shape

  private static Ident intBignumFun(String name) {
    return id(name, "ghc-internal", "GHC.Internal.Bignum.Integer", name);
  }

  private static Constructor isConstructor() {
    Ident tycon = id("Integer", "ghc-internal", "GHC.Internal.Bignum.Integer", "Integer");
    Ident isId = id("IS", "ghc-internal", "GHC.Internal.Bignum.Integer", "IS");
    return new Constructor(isId, tycon, 1, 1, List.of(Rep.INT), "boxed");
  }

  /**
   * The tail-sum {@code integer-tail} loop in JSTG form:
   * {@code go !acc i | i > n = acc | otherwise = go (acc + (fromIntegral i
   * `xor` s)) (i + 1)} with an explicit seq on the accumulator.
   */
  private static LetE tailSumLoop(Ident goId, boolean withSeq) {
    Ident accId = localId("acc");
    Ident iId = localId("i");
    Ident sId = localId("s");
    Ident nId = localId("n");
    Ident updId = localId("upd");
    Ident xId = localId("x");
    Ident fId = localId("f");
    Ident ipId = localId("ip");
    App fromInt = new App(intBignumFun("integerFromInt#"), List.of(new VarArg(iId)));
    App inner = new App(intBignumFun("integerXor"),
        List.of(new VarArg(fId), new VarArg(sId)));
    App upd = new App(intBignumFun("integerAdd"), List.of(new VarArg(accId), new VarArg(xId)));
    OpE step = new OpE(new Op("primop", "+#", null, null, null, null, null),
        List.of(new VarArg(iId), new LitArg(intLit("1"))), List.of(Rep.INT), null);
    App tail = new App(goId, List.of(new VarArg(updId), new VarArg(ipId)));
    LetE recArm = new LetE(false, false,
        List.of(new Bind(new Binder(fId, List.of(Rep.LIFTED), false), thunk(fromInt)),
            new Bind(new Binder(xId, List.of(Rep.LIFTED), false), thunk(inner)),
            new Bind(new Binder(updId, List.of(Rep.LIFTED), false), thunk(upd)),
            new Bind(new Binder(ipId, List.of(Rep.INT), false), thunk(step))),
        tail);
    OpE test = new OpE(new Op("primop", ">#", null, null, null, null, null),
        List.of(new VarArg(iId), new VarArg(nId)), List.of(Rep.INT), null);
    CaseE exit = new CaseE(test, new Binder(localId("b"), List.of(Rep.INT), false),
        new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(accId, List.of())),
            new Alt("default", null, null, List.of(), recArm)));
    Expr core = exit;
    if (withSeq) {
      // Variable scrutinees are nullary applications in JSTG.
      core = new CaseE(new App(accId, List.of()),
          new Binder(localId("sq"), List.of(Rep.LIFTED), false),
          new AltType("poly", 0, null, null),
          List.of(new Alt("default", null, null, List.of(), exit)));
    }
    Closure go = new Closure("reentrant", "none",
        List.of(sId, nId),
        List.of(liftedBinder("acc"), intBinder("i")),
        core, List.of(Rep.LIFTED), false);
    return new LetE(true, true, List.of(new Bind(new Binder(goId, List.of(Rep.LIFTED), false), go)),
        new App(goId, List.of(new VarArg(localId("z")), new VarArg(localId("o")))));
  }

  private static void speculativeLoopShapes() {
    Ident goId = id("go", null, null, "go");
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    Constructor isCon = isConstructor();
    ctors.put(isCon.id().key(), isCon);
    LetE fused = SpeculativeIsLoopLowering.rewriteLet(tailSumLoop(goId, true), ctors,
        new java.util.HashSet<>());
    check("w21.5: speculative loop fuses",
        SpeculativeIsLoopLowering.drainStats().fusedLoops() == 1);
    // The fused group keeps the slow loop plus the register loop and the
    // re-dispatched entry: three bindings in one recursive group.
    check("w21.5: fused group has three bindings",
        fused.binds().size() == 3 && fused.rec() && fused.noEscape());
    boolean hasPrimLoop = false;
    for (Bind b : fused.binds()) {
      // The register loop uses the unboxed int xor primop, spelled xorI#
      // codebase-wide since the -O2 SpeculativeIsLoopLowering promotion
      // (IntFamily, JvmDirectWorkerLowering, OptimisticEval, Primops and
      // PureWorkerLowering all admit xorI#; the xorInt# spelling is gone).
      if (b.rhs() instanceof Closure c && mentionsPrimop(c.body(), "xorI#")) {
        hasPrimLoop = true;
      }
    }
    check("w21.5: register loop uses unboxed xor", hasPrimLoop);

    // Without the accumulator seq the strictness proof fails: no rewrite.
    LetE same = SpeculativeIsLoopLowering.rewriteLet(tailSumLoop(goId, false), ctors,
        new java.util.HashSet<>());
    check("w21.5: lazy accumulator refuses",
        SpeculativeIsLoopLowering.drainStats().fusedLoops() == 0 && same.binds().size() == 1);
    check("w21.5: refusal recorded",
        !SpeculativeIsLoopLowering.drainRefusal().isEmpty());
  }

  // ------------------------------------------------ pow2 values

  private static void pow2Values() {
    int[] exponents = {0, 1, 2, 30, 61, 62, 63, 64, 65, 100, 127, 128, 1000, 4095, 4096};
    for (int k : exponents) {
      Fiber f = new Fiber(1000, 1000, false);
      Con got = BigNatOps.pow2(f, k, T_IS, T_IP);
      BigInteger want = BigInteger.ONE.shiftLeft(k);
      check("w21.5: pow2(" + k + ") value",
          got != null && integerOf(got).equals(want));
      check("w21.5: pow2(" + k + ") shape",
          got != null && (k < 62 ? got instanceof Con.W1 : got instanceof Con.R1));
    }
    Fiber f = new Fiber(1000, 1000, false);
    check("w21.5: pow2 negative refuses", BigNatOps.pow2(f, -1, T_IS, T_IP) == null);
    // A full 12-step squaring-loop equivalent: repeated doubling to 2^64.
    BigInteger acc = BigInteger.ONE;
    for (int i = 0; i < 64; i++) {
      acc = acc.add(acc);
    }
    Fiber g = new Fiber(1000, 1000, false);
    check("w21.5: pow2(64) matches doubling loop",
        integerOf(BigNatOps.pow2(g, 64, T_IS, T_IP)).equals(acc));
  }

  // ------------------------------------------------ small-vs-wide differentials

  private static void smallVsWideDifferentials() {
    BigInteger[] smalls = {
      BigInteger.ZERO, BigInteger.ONE, BigInteger.valueOf(5),
      BigInteger.valueOf(Long.MAX_VALUE), BigInteger.valueOf(Long.MAX_VALUE - 1),
    };
    BigInteger[] wides = {
      BigInteger.ONE.shiftLeft(64),
      BigInteger.ONE.shiftLeft(64).add(BigInteger.valueOf(7)),
      BigInteger.ONE.shiftLeft(128).add(BigInteger.ONE),
      BigInteger.TEN.pow(40),
    };
    // Non-negative small vs positive wide: mod/rem return a, div/quot return 0.
    for (BigInteger a : smalls) {
      for (BigInteger m : wides) {
        String tag = "w21.5: smallwide(" + a + "," + m.bitLength() + "b)";
        Fiber f = new Fiber(100000, 100000, false);
        check(tag + "-mod-handled", BigNatOps.integerMod(f, conInteger(a), conInteger(m),
            T_IS, T_IP, T_IN));
        check(tag + "-mod", integerOf(f.r[0]).equals(a));
        Fiber g = new Fiber(100000, 100000, false);
        check(tag + "-rem-handled", BigNatOps.integerRem(g, conInteger(a), conInteger(m),
            T_IS, T_IP, T_IN));
        check(tag + "-rem", integerOf(g.r[0]).equals(a));
        Fiber h = new Fiber(100000, 100000, false);
        check(tag + "-div-handled", BigNatOps.integerDiv(h, conInteger(a), conInteger(m),
            T_IS, T_IP, T_IN));
        check(tag + "-div", integerOf(h.r[0]).equals(BigInteger.ZERO));
        Fiber q = new Fiber(100000, 100000, false);
        check(tag + "-quot-handled", BigNatOps.integerQuot(q, conInteger(a), conInteger(m),
            T_IS, T_IP, T_IN));
        check(tag + "-quot", integerOf(q.r[0]).equals(BigInteger.ZERO));
        Fiber qr = new Fiber(100000, 100000, false);
        check(tag + "-quotrem-handled", BigNatOps.integerQuotRem(qr, conInteger(a),
            conInteger(m), T_IS, T_IP, T_IN));
        check(tag + "-quotrem",
            integerOf(qr.r[0]).equals(BigInteger.ZERO) && integerOf(qr.r[1]).equals(a));
        Fiber dm = new Fiber(100000, 100000, false);
        check(tag + "-divmod-handled", BigNatOps.integerDivMod(dm, conInteger(a),
            conInteger(m), T_IS, T_IP, T_IN));
        check(tag + "-divmod",
            integerOf(dm.r[0]).equals(BigInteger.ZERO) && integerOf(dm.r[1]).equals(a));
      }
    }
    // Sign rules stay exact on the slow path: negatives never take the lane.
    BigInteger[][] signs = {
      {BigInteger.valueOf(-3), BigInteger.valueOf(5)},
      {BigInteger.valueOf(3), BigInteger.valueOf(-5)},
      {BigInteger.valueOf(-3), BigInteger.valueOf(-5)},
      {BigInteger.valueOf(-1), BigInteger.ONE.shiftLeft(100)},
      {BigInteger.ONE.shiftLeft(70), BigInteger.valueOf(-7)},
      {BigInteger.valueOf(7), BigInteger.ZERO},
      {BigInteger.valueOf(-7), BigInteger.ZERO},
    };
    for (BigInteger[] sm : signs) {
      BigInteger a = sm[0];
      BigInteger m = sm[1];
      String tag = "w21.5: signs(" + a + "," + m + ")";
      if (m.equals(BigInteger.ZERO)) {
        Fiber f = new Fiber(100000, 100000, false);
        check(tag + "-mod-refuses-zero",
            !BigNatOps.integerMod(f, conInteger(a), conInteger(m), T_IS, T_IP, T_IN));
        continue;
      }
      BigInteger[] qr = a.divideAndRemainder(m);
      BigInteger qTrunc = qr[0];
      BigInteger rTrunc = qr[1];
      BigInteger qFloor = a.subtract(rTrunc).divide(m);
      // Adjust for floor when the remainder is nonzero and signs differ.
      if (!rTrunc.equals(BigInteger.ZERO) && (rTrunc.signum() < 0) != (m.signum() < 0)) {
        qFloor = qFloor.subtract(BigInteger.ONE);
      }
      BigInteger rFloor = a.subtract(qFloor.multiply(m));
      Fiber f = new Fiber(100000, 100000, false);
      check(tag + "-mod", BigNatOps.integerMod(f, conInteger(a), conInteger(m),
          T_IS, T_IP, T_IN) && integerOf(f.r[0]).equals(rFloor));
      Fiber g = new Fiber(100000, 100000, false);
      check(tag + "-rem", BigNatOps.integerRem(g, conInteger(a), conInteger(m),
          T_IS, T_IP, T_IN) && integerOf(g.r[0]).equals(rTrunc));
      Fiber h = new Fiber(100000, 100000, false);
      check(tag + "-div", BigNatOps.integerDiv(h, conInteger(a), conInteger(m),
          T_IS, T_IP, T_IN) && integerOf(h.r[0]).equals(qFloor));
      Fiber qq = new Fiber(100000, 100000, false);
      check(tag + "-quot", BigNatOps.integerQuot(qq, conInteger(a), conInteger(m),
          T_IS, T_IP, T_IN) && integerOf(qq.r[0]).equals(qTrunc));
    }
  }

  // ------------------------------------------------ speculative loop sums

  private static void speculativeLoopSums() {
    // The tail-sum integer-tail recurrence, unboxed: acc += fromInt(i) xor s.
    long seed = 0x12345678L;
    long[] steps = new long[1000];
    for (int i = 0; i < steps.length; i++) {
      steps[i] = i + 1;
    }
    Fiber f = new Fiber(1000000, 1000000, false);
    Con got = BigNatOps.speculativeLoopSum(f, 0L, steps, seed, T_IS, T_IP, T_IN);
    BigInteger want = BigInteger.ZERO;
    for (long s : steps) {
      want = want.add(BigInteger.valueOf(s ^ seed));
    }
    check("w21.5: speculative loop exact", integerOf(got).equals(want));

    // Long.MAX_VALUE overflow falls back to heap Integer, exactly.
    Fiber g = new Fiber(1000000, 1000000, false);
    Con ovf = BigNatOps.speculativeLoopSum(g, Long.MAX_VALUE, new long[] {1L}, 0L,
        T_IS, T_IP, T_IN);
    check("w21.5: speculative overflow fallback",
        integerOf(ovf).equals(BigInteger.valueOf(Long.MAX_VALUE).add(BigInteger.ONE)));
  }

  // ------------------------------------------------ show fusion values

  private static void showFusionValues() {
    BigInteger[] cases = {
      BigInteger.ZERO, BigInteger.ONE, BigInteger.valueOf(-1),
      BigInteger.valueOf(42), BigInteger.valueOf(-42000),
      BigInteger.TWO.pow(4096).add(BigInteger.valueOf(12345)),
      BigInteger.TWO.pow(4096).negate().subtract(BigInteger.valueOf(7)),
      BigInteger.TEN.pow(40).add(BigInteger.ONE),
    };
    for (BigInteger n : cases) {
      String tag = "w21.5: show(" + n.bitLength() + "b)";
      Object con = conInteger(n);
      String rendered = n.toString();
      check(tag + "-length", BigNatOps.integerShowLength(con) == rendered.length());
      byte[] bytes = BigNatOps.integerToStringBytes(con);
      check(tag + "-bytes", bytes != null && new String(bytes).equals(rendered));
      long folded = BigNatOps.foldShowBytes(con, 0L, (acc, b) -> acc + b);
      long want = 0;
      for (byte x : rendered.getBytes()) {
        want += x & 0xFFL;
      }
      check(tag + "-fold", folded == want);
    }
    // The sentinel input: 2^4096 + seed renders 1234 ASCII digits. The
    // legacy [Char] path materializes one Con.R2 cell per digit; the fused
    // path must render the identical digits with no Con.R2 spine at all.
    // Proof: walk the legacy spine (1234 cells, nil-terminated) and require
    // the fused render to cost at least 20KB less (a 1234-cell spine is
    // ~40KB; both share the same decimal-temporary work underneath).
    BigInteger sentinel = BigInteger.TWO.pow(4096).add(BigInteger.valueOf(987654321L));
    Object scon = conInteger(sentinel);
    Object nil = new Con.C0(T_NIL);
    Fiber lf = new Fiber(1000000, 1000000, false);
    long l0 = threadAllocatedBytes();
    boolean legacyOk = BigNatOps.integerToString(lf, scon, nil, T_CONS, T_CHAR);
    long l1 = threadAllocatedBytes();
    check("w21.5: legacy spine renders", legacyOk);
    int cells = 0;
    Object cur = lf.r[0];
    while (cur instanceof Con.R2 c) {
      cells++;
      cur = c.r1;
    }
    check("w21.5: legacy spine has 1234 cells", cells == sentinel.toString().length());
    check("w21.5: legacy spine is nil-terminated", cur == nil);
    long t0 = threadAllocatedBytes();
    long len = BigNatOps.integerShowLength(scon);
    long t1 = threadAllocatedBytes();
    byte[] bytes = BigNatOps.integerToStringBytes(scon);
    long t2 = threadAllocatedBytes();
    long folded = BigNatOps.foldShowBytes(scon, 0L, (acc, b) -> acc * 31 + b);
    long t3 = threadAllocatedBytes();
    check("w21.5: sentinel length", len == sentinel.toString().length());
    check("w21.5: sentinel bytes", bytes != null && new String(bytes).equals(sentinel.toString()));
    long wantFold = 0;
    for (byte x : sentinel.toString().getBytes()) {
      wantFold = wantFold * 31 + (x & 0xFFL);
    }
    check("w21.5: sentinel fold", folded == wantFold);
    if (l0 >= 0 && l1 >= 0 && t1 >= 0 && t2 >= 0) {
      // Single render vs single render: the legacy [Char] pass pays the
      // 1234-cell Con.R2 spine on top of the shared decimal work, while one
      // fused byte[] pass pays only the decimal work.
      long legacyBytes = l1 - l0;
      long fusedBytes = t2 - t1;
      check("w21.5: fused render avoids the spine (saves >20KB)",
          legacyBytes - fusedBytes > 20480L);
    }
  }

  private static long threadAllocatedBytes() {
    try {
      com.sun.management.ThreadMXBean mx =
          (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();
      if (!mx.isThreadAllocatedMemorySupported()) {
        return -1;
      }
      return mx.getThreadAllocatedBytes(Thread.currentThread().threadId());
    } catch (UnsupportedOperationException | ClassCastException e) {
      return -1;
    }
  }

  // ------------------------------------------------ Info/Addr guard routing
  //
  // Production fast paths in Info/Addr reach the guards only through the
  // static-final INVOKER_* dynamic invokers: the flags are private to
  // RtsSwitchPoints (no direct reads exist elsewhere), and every is*()
  // body routes via (boolean) INVOKER_*.invokeExact() with the volatile
  // flag as the fallback. These round-trips prove the routing is live:
  // retirement is visible through Info/Addr entry points and reset
  // restores it JVM-wide.

  private static void infoAddrGuardRouting() {
    RtsSwitchPoints.resetForTests();
    check("w21.5: info no-prompts valid", Info.isNoPrompts());
    check("w21.5: info single-fiber-unbounded valid", Info.isSingleFiberUnbounded());
    RtsSwitchPoints.invalidateNoPrompts();
    check("w21.5: info observes prompt retirement", !Info.isNoPrompts());
    check("w21.5: capability survives prompt (info)",
        RtsSwitchPoints.isSingleCapability());

    // Second-spawn retirement must flip the folded MCS target, not just the
    // legacy SwitchPoint: isSingleFiberUnbounded reads the invoker.
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.noteFiberSpawned();
    check("w21.5: first spawn keeps unbounded",
        RtsSwitchPoints.isSingleFiberUnbounded() && Info.isSingleFiberUnbounded());
    RtsSwitchPoints.noteFiberSpawned();
    check("w21.5: second spawn retires unbounded (MCS)",
        !RtsSwitchPoints.isSingleFiberUnbounded());
    check("w21.5: second spawn visible through info",
        !Info.isSingleFiberUnbounded());
    RtsSwitchPoints.resetForTests();
    check("w21.5: reset restores unbounded (info)",
        Info.isSingleFiberUnbounded() && RtsSwitchPoints.isSingleFiberUnbounded());

    // Addr static reads stay exact across guard retirement and reset.
    byte[] payload = new byte[] {0, 1, 2, 3, 4, 5, 6, 7};
    Addr a = Addr.staticBytes(payload);
    RtsSwitchPoints.invalidateSingleCapability();
    RtsSwitchPoints.invalidateNoPinOrShrink();
    boolean exact = true;
    for (int i = 0; i < payload.length; i++) {
      exact &= a.readInt8Off(i) == payload[i];
    }
    check("w21.5: addr static exact while retired", exact);
    RtsSwitchPoints.resetForTests();
    exact = true;
    for (int i = 0; i < payload.length; i++) {
      exact &= a.readInt8Off(i) == payload[i];
    }
    check("w21.5: addr static exact after reset", exact);
    RtsSwitchPoints.resetForTests();
  }

  // ------------------------------------------------ fold-show loop shapes

  private static Ident foldlFun() {
    return id("foldl'", "base", "GHC.Internal.List", "foldl'");
  }

  private static Map<String, Constructor> charCtors() {
    Ident tycon = id("Char", "ghc-internal", "GHC.Internal.Types", "Char");
    Ident ch = id("C#", "ghc-internal", "GHC.Internal.Types", "C#");
    return Map.of("char", new Constructor(ch, tycon, 1, 1, List.of(Rep.INT), "boxed"));
  }

  /**
   * Flat ANF group fusing {@code foldl' f z list} over a show producer.
   * {@code prec} selects the producer (null for {@code integerToString'},
   * an {@code Int#} literal for {@code $w$cshowsPrec2}); {@code bindZ}
   * controls whether the accumulator is let-bound locally (a formal
   * reference must refuse: no reps are visible at this level).
   */
  private static LetE foldShowGroup(Ident foldFun, Arg showTail, Arg prec, boolean bindZ) {
    Ident fId = localId("f");
    Ident zId = localId("z");
    Ident listId = localId("list");
    Ident nId = localId("n");
    List<Bind> binds = new ArrayList<>();
    binds.add(new Bind(new Binder(fId, List.of(Rep.LIFTED), false),
        new Closure("reentrant", "none", List.of(),
            List.of(liftedBinder("a"), liftedBinder("b")),
            new App(localId("a"), List.of()), List.of(Rep.LIFTED), false)));
    if (bindZ) {
      binds.add(new Bind(new Binder(zId, List.of(Rep.LIFTED), false),
          thunk(new LitE(intLit("0")))));
    }
    App showApp;
    if (prec != null) {
      Ident precFun =
          id("$w$cshowsPrec2", "base", "GHC.Internal.Show", "$w$cshowsPrec2");
      showApp = new App(precFun, List.of(prec, new VarArg(nId), showTail));
    } else {
      Ident showFun = id("$fShowInteger_integerToString'", "base", "GHC.Internal.Show",
          "$fShowInteger_integerToString'");
      showApp = new App(showFun, List.of(new VarArg(nId), showTail));
    }
    binds.add(new Bind(new Binder(listId, List.of(Rep.LIFTED), false), thunk(showApp)));
    binds.add(new Bind(new Binder(nId, List.of(Rep.LIFTED), false),
        thunk(new App(nId, List.of()))));
    App fold = new App(foldFun,
        List.of(new VarArg(fId), new VarArg(zId), new VarArg(listId)));
    return new LetE(false, false, binds, fold);
  }

  private static void checkFoldShowRefusal(String name, LetE let, Map<String, Constructor> ctors) {
    FoldShowLowering.drainStats();
    FoldShowLowering.drainRefusal();
    LetE out = FoldShowLowering.rewriteLet(let, ctors, Set.of());
    check("w21.5: " + name + " refuses", out == let);
    check("w21.5: " + name + " records no fuse",
        FoldShowLowering.drainStats().fusedLoops() == 0);
    check("w21.5: " + name + " pins reason",
        !FoldShowLowering.drainRefusal().isEmpty());
  }

  private static void foldShowShapes() {
    Ident nilId = id("nil", "base", "GHC.Types", "[]");
    FoldShowLowering.drainStats();
    FoldShowLowering.drainRefusal();
    LetE firing = foldShowGroup(foldlFun(), new VarArg(nilId), null, true);
    LetE out = FoldShowLowering.rewriteLet(firing, charCtors(), Set.of());
    check("w21.5: fold-show fuses", out != firing);
    check("w21.5: fold-show stats", FoldShowLowering.drainStats().fusedLoops() == 1);
    check("w21.5: fold-show no refusal", FoldShowLowering.drainRefusal().isEmpty());
    check("w21.5: fold-show renders bytes",
        mentionsPrimop(out, "integerToStringBytes#"));
    check("w21.5: fold-show sizes bytes", mentionsPrimop(out, "sizeofByteArray#"));
    check("w21.5: fold-show indexes bytes", mentionsPrimop(out, "indexWord8Array#"));
    check("w21.5: fold-show keeps slow foldl'", mentionsApp(out, "foldl'"));
    check("w21.5: fold-show boxes chars", mentionsCon(out, "C#"));

    // showsPrec 0 renders identically and fuses the same way.
    FoldShowLowering.drainStats();
    LetE precFiring =
        foldShowGroup(foldlFun(), new VarArg(nilId), new LitArg(intLit("0")), true);
    check("w21.5: fold-show fuses on showsPrec 0",
        FoldShowLowering.rewriteLet(precFiring, charCtors(), Set.of()) != precFiring
            && FoldShowLowering.drainStats().fusedLoops() == 1);

    // An already-evaluated Integer skips the force case but still fuses.
    Ident isId =
        id("IS", "ghc-internal", "GHC.Internal.Bignum.Integer", "IS");
    LetE evalN = foldShowGroup(foldlFun(), new VarArg(nilId), null, true);
    List<Bind> evalBinds = new ArrayList<>();
    for (Bind b : evalN.binds()) {
      if (b.binder().id().key().equals("n")) {
        evalBinds.add(new Bind(b.binder(), new ConRhs("none", isId,
            List.of(new LitArg(intLit("5"))), List.of())));
      } else {
        evalBinds.add(b);
      }
    }
    FoldShowLowering.drainStats();
    LetE evalIn = new LetE(false, false, evalBinds, evalN.body());
    check("w21.5: fold-show fuses evaluated integer",
        FoldShowLowering.rewriteLet(evalIn, charCtors(), Set.of()) != evalIn
            && FoldShowLowering.drainStats().fusedLoops() == 1);

    // Refusals: non-strict fold, user-land foldl', open tail, nonzero
    // precedence, formal (unbound) accumulator, missing C#.
    checkFoldShowRefusal("fold-show rejects fold",
        foldShowGroup(id("fold", "base", "GHC.Internal.List", "fold"),
            new VarArg(nilId), null, true),
        charCtors());
    checkFoldShowRefusal("fold-show rejects user foldl'",
        foldShowGroup(id("foldl'", null, null, "foldl'"), new VarArg(nilId), null, true),
        charCtors());
    checkFoldShowRefusal("fold-show rejects open tail",
        foldShowGroup(foldlFun(), new VarArg(localId("cs")), null, true), charCtors());
    checkFoldShowRefusal("fold-show rejects nonzero prec",
        foldShowGroup(foldlFun(), new VarArg(nilId), new LitArg(intLit("1")), true),
        charCtors());
    checkFoldShowRefusal("fold-show rejects formal accumulator",
        foldShowGroup(foldlFun(), new VarArg(nilId), null, false), charCtors());
    checkFoldShowRefusal("fold-show rejects missing char",
        foldShowGroup(foldlFun(), new VarArg(nilId), null, true), Map.of());
    RtsSwitchPoints.resetForTests();
  }

  // ------------------------------------------------ boxed show bytes values

  private static void showBytesBoxedValues() {
    RtsSwitchPoints.resetForTests();
    BigInteger[] vec = {
      BigInteger.ZERO,
      BigInteger.ONE,
      BigInteger.valueOf(-1),
      BigInteger.valueOf(Long.MAX_VALUE),
      BigInteger.valueOf(Long.MIN_VALUE),
      BigInteger.ONE.shiftLeft(100).add(BigInteger.valueOf(12345)),
      BigInteger.ONE.shiftLeft(100).negate().subtract(BigInteger.valueOf(7)),
      new BigInteger("123456789123456789123456789123456789"),
    };
    for (BigInteger v : vec) {
      Object con = conInteger(v);
      byte[] raw = BigNatOps.integerToStringBytes(con);
      ByteArray boxed = BigNatOps.integerToStringBytesBoxed(con);
      boolean same = raw != null && boxed != null
          && ByteArrayOps.sizeof(boxed) == raw.length;
      if (same) {
        for (int i = 0; i < raw.length; i++) {
          same &= boxed.readInt8(i) == raw[i];
        }
      }
      check("w21.5: boxed show bytes len=" + v.toString().length(), same);
    }
    // Invalid (non-Integer) input renders empty, never null, never forcing.
    ByteArray empty = BigNatOps.integerToStringBytesBoxed(new Object());
    check("w21.5: boxed show invalid empty",
        empty != null && ByteArrayOps.sizeof(empty) == 0);
    // Empty decodes back through the length entry.
    check("w21.5: boxed show empty length",
        BigNatOps.integerShowLength(new Object()) == -1);
    // Boxed arrays are ordinary unpinned births: scalar lanes round-trip.
    Object con = conInteger(BigInteger.valueOf(-123456789));
    ByteArray boxed = BigNatOps.integerToStringBytesBoxed(con);
    boxed.writeInt8(0, (byte) '9');
    check("w21.5: boxed show mutable lane",
        boxed.readInt8(0) == (byte) '9'
            && ByteArrayOps.sizeof(boxed)
                == BigNatOps.integerToStringBytes(con).length);
    RtsSwitchPoints.resetForTests();
  }

  private static boolean mentionsPrimop(Expr e, String name) {
    ArrayList<Expr> work = new ArrayList<>();
    if (e != null) {
      work.add(e);
    }
    while (!work.isEmpty()) {
      Expr x = work.remove(work.size() - 1);
      if (x instanceof OpE o) {
        if (name.equals(o.op().name())) {
          return true;
        }
      } else if (x instanceof CaseE c) {
        work.add(c.scrut());
        for (Alt a : c.alts()) {
          work.add(a.rhs());
        }
      } else if (x instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cl) {
            work.add(cl.body());
          }
        }
        work.add(l.body());
      } else if (x instanceof TickE t) {
        work.add(t.body());
      }
    }
    return false;
  }

  private static void pushChildren(ArrayList<Expr> work, Expr x) {
    if (x instanceof OpE) {
      // No child expressions.
    } else if (x instanceof App) {
      // Call arguments are atomic.
    } else if (x instanceof ConE) {
      // Constructor arguments are atomic.
    } else if (x instanceof CaseE c) {
      work.add(c.scrut());
      for (Alt a : c.alts()) {
        work.add(a.rhs());
      }
    } else if (x instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          work.add(cl.body());
        }
      }
      work.add(l.body());
    } else if (x instanceof TickE t) {
      work.add(t.body());
    }
  }

  private static boolean mentionsApp(Expr e, String name) {
    ArrayList<Expr> work = new ArrayList<>();
    if (e != null) {
      work.add(e);
    }
    while (!work.isEmpty()) {
      Expr x = work.remove(work.size() - 1);
      if (x instanceof App a) {
        if (name.equals(a.fun().name())) {
          return true;
        }
      }
      pushChildren(work, x);
    }
    return false;
  }

  private static boolean mentionsCon(Expr e, String name) {
    ArrayList<Expr> work = new ArrayList<>();
    if (e != null) {
      work.add(e);
    }
    while (!work.isEmpty()) {
      Expr x = work.remove(work.size() - 1);
      if (x instanceof ConE c) {
        if (name.equals(c.con().name())) {
          return true;
        }
      }
      pushChildren(work, x);
    }
    return false;
  }
}
