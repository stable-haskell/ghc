// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.List;

/**
 * Lane {@code rts-dispatcher-info-apply-opt} triad: the saturated
 * direct-entry probes ({@code Apply.tryDirect*} plus the shared {@code
 * directGuard}, and the {@code ApplyBootstrap.fast*} / {@code tryDirect*}
 * PIC pairs) read the captured lane image once per probe instead of twice,
 * and the {@code invokedynamic} link path reuses hoisted {@code MethodType}
 * constants.
 *
 * <p>See Note [Saturated Direct-Entry Single-Pass Counts] in {@link Apply}
 * for the optimization contract: callers precompute {@code (cw, cr)} with
 * the sealed-{@code shapeTag} tableswitch pair they already need, the guard
 * derives the saturated image with integer adds, and the async/checking gate
 * evaluates {@link Apply#directGateOpen} once. Branch order, fuel/register/
 * explicit-stack discipline, and the BLOCK/leaveDirect contract are
 * unchanged, so saturated, undersaturated, and mismatched shapes take
 * exactly the historical branches.
 *
 * <p>See Note [Direct-Entry Trampoline Shape] in {@link Info}, Note
 * [RunInner Safe-Point Cost Ladder] in {@link Dispatcher}, and Note
 * [ApplyFrame Saturated Shortcut] in {@link ApplyFrame} for the audited and
 * deliberately kept shapes on this lane (megamorphic bridge, per-block
 * safe-point reads, frame shortcut).
 *
 * <p>INV-QUAL-007 mapping (all legs live in this module):
 *
 * <ul>
 *   <li>regression: the six-argument {@code directGuard}, the widened PIC
 *       {@code tryDirect*} signatures, and the sixteen hoisted link-type
 *       constants resolve here (pre-fix sources carry the four-argument
 *       guard, the narrow PIC signatures, and inline link types, so every
 *       leg below fails there), and the post-fix guard bytecode carries no
 *       second lane-count read;
 *   <li>positive (+): saturated direct entry lands the exact register image
 *       through every probe (void/word/ref/RR/RW/WR/WW, the word-bit-heavy
 *       R3 shape included) in both runtime modes, the PIC fast paths agree,
 *       and the dispatcher plus the ApplyFrame shortcut keep exact state;
 *   <li>negative (-): malformed link types refuse, non-function entries
 *       expose no direct handle, formal-0 values refuse, oversaturation
 *       refuses, and closed gates decline the direct path deterministically
 *       (no silent miscompile, no new fault).
 * </ul>
 */
public final class RtsDispatcherInfoApplyOptTriadCheck {
  private RtsDispatcherInfoApplyOptTriadCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    } else {
      passed++;
    }
  }

  private static void checkRefused(String name, Runnable r, Class<? extends Throwable> want) {
    try {
      r.run();
      check(name, false, "expected " + want.getSimpleName() + ", nothing thrown");
    } catch (Throwable t) {
      check(name, want.isInstance(t), "wrong refusal: " + t);
    }
  }

  private static final boolean FAST_RUNTIME =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
  }

  private static Fiber checkingFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, true);
  }

  /** Lane reps: 0 = word lane, 1 = reference lane. */
  private static byte[] reps(int... lanes) {
    byte[] out = new byte[lanes.length];
    for (int i = 0; i < lanes.length; i++) {
      out[i] = lanes[i] == 0 ? Abi.REP_INT : Abi.REP_REF;
    }
    return out;
  }

  private static Info funInfo(String name, int wordArgs, int refArgs, int formalArity) {
    return Info.blockWithFormal(new DoneCode(name), 0, Abi.FUNCTION, name,
        wordArgs, refArgs, formalArity, 0, 0);
  }

  private static final class DoneCode extends Code {
    private final Info self;

    DoneCode(String name) {
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 0, 0, 1, 0, 0);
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

  // ------------------------------------------------- direct-entry callees

  /** Attaches a bound handle for {@code method} so the direct gate opens. */
  private static void attachDirect(Code code, Info info, String method, MethodType type)
      throws Throwable {
    MethodHandle mh = MethodHandles.lookup()
        .findVirtual(code.getClass(), method, type)
        .bindTo(code);
    info.attachDirectEntry(mh);
    info.markSlowDirectEligible();
  }

  private static final class Direct0 extends Code {
    final Info self;
    boolean directHit;

    Direct0(String name) {
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 0, 0, 1, 0, 0);
    }

    public int b0$direct(Fiber f) {
      return Abi.CONTINUE;
    }

    @Override
    public int runDirect0(int label, Fiber f) {
      directHit = true;
      return b0$direct(f);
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

  private static final class DirectW2 extends Code {
    final Info self;
    boolean directHit;

    DirectW2(String name) {
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 2, 0, 2, 0, 0);
    }

    public int b0$direct(Fiber f, long w0, long w1) {
      f.w[0] = w0;
      f.w[1] = w1;
      return Abi.CONTINUE;
    }

    @Override
    public int runDirectW2(int label, Fiber f, long w0, long w1) {
      directHit = true;
      return b0$direct(f, w0, w1);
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

  private static final class DirectR1 extends Code {
    final Info self;
    boolean directHit;

    DirectR1(String name) {
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 0, 1, 1, 0, 0);
    }

    public int b0$direct(Fiber f, Object r0) {
      f.r[0] = r0;
      return Abi.CONTINUE;
    }

    @Override
    public int runDirectR1(int label, Fiber f, Object r0) {
      directHit = true;
      return b0$direct(f, r0);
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

  private static final class DirectR3 extends Code {
    final Info self;
    boolean directHit;

    DirectR3(String name) {
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 0, 3, 3, 0, 0);
    }

    public int b0$direct(Fiber f, Object r0, Object r1, Object r2) {
      f.r[0] = r0;
      f.r[1] = r1;
      f.r[2] = r2;
      return Abi.CONTINUE;
    }

    @Override
    public int runDirectR3(int label, Fiber f, Object r0, Object r1, Object r2) {
      directHit = true;
      return b0$direct(f, r0, r1, r2);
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

  private static final class DirectW1R2 extends Code {
    final Info self;
    boolean directHit;

    DirectW1R2(String name) {
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 1, 2, 3, 0, 0);
    }

    public int b0$direct(Fiber f, long w0, Object r0, Object r1) {
      f.w[0] = w0;
      f.r[0] = r0;
      f.r[1] = r1;
      return Abi.CONTINUE;
    }

    @Override
    public int runDirectW1R2(int label, Fiber f, long w0, Object r0, Object r1) {
      directHit = true;
      return b0$direct(f, w0, r0, r1);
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

  private static final class DirectW2R1 extends Code {
    final Info self;
    boolean directHit;

    DirectW2R1(String name) {
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 2, 1, 3, 0, 0);
    }

    public int b0$direct(Fiber f, long w0, long w1, Object r0) {
      f.w[0] = w0;
      f.w[1] = w1;
      f.r[0] = r0;
      return Abi.CONTINUE;
    }

    @Override
    public int runDirectW2R1(int label, Fiber f, long w0, long w1, Object r0) {
      directHit = true;
      return b0$direct(f, w0, w1, r0);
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

  private static final class DirectW3 extends Code {
    final Info self;
    boolean directHit;

    DirectW3(String name) {
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 3, 0, 3, 0, 0);
    }

    public int b0$direct(Fiber f, long w0, long w1, long w2) {
      f.w[0] = w0;
      f.w[1] = w1;
      f.w[2] = w2;
      return Abi.CONTINUE;
    }

    @Override
    public int runDirectW3(int label, Fiber f, long w0, long w1, long w2) {
      directHit = true;
      return b0$direct(f, w0, w1, w2);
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

  // ------------------------------------------ regression: single-pass shape

  private static int countLaneReads(String methodName) throws Exception {
    String resource = Apply.class.getSimpleName() + ".class";
    try (InputStream in = Apply.class.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException("Apply.class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (!m.methodName().stringValue().equals(methodName)) {
          continue;
        }
        if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute code)) {
          throw new IllegalStateException(methodName + " has no Code attribute");
        }
        return (int) code.elementStream()
            .filter(e -> e instanceof InvokeInstruction)
            .map(e -> (InvokeInstruction) e)
            .filter(ii -> ii.owner().asInternalName().equals("ghcjvm/rts/Apply")
                && (ii.name().stringValue().equals("wordCountOf")
                    || ii.name().stringValue().equals("refCountOf")))
            .count();
      }
    }
    throw new IllegalStateException(methodName + " not found in Apply.class");
  }

  private static void singlePassGuard() throws Exception {
    java.lang.reflect.Method guard;
    try {
      guard = Apply.class.getDeclaredMethod("directGuard", Fiber.class, Pap.class, int.class,
          int.class, int.class, int.class);
    } catch (NoSuchMethodException e) {
      check("dio-guard-arity-shape", false, "pre-fix four-argument directGuard still present");
      check("dio-guard-nocounts", false, "pre-fix four-argument directGuard still present");
      return;
    }
    check("dio-guard-arity-shape", guard.getReturnType() == Info.class,
        "unexpected guard return: " + guard.getReturnType());
    check("dio-guard-nocounts", countLaneReads("directGuard") == 0,
        "guard re-reads the lane image");
  }

  private static void singlePassPic(String leg, String method, Class<?>... params)
      throws Exception {
    try {
      java.lang.reflect.Method m =
          ApplyBootstrap.class.getDeclaredMethod(method, params);
      check(leg, m.getReturnType() == int.class, "unexpected return: " + m.getReturnType());
    } catch (NoSuchMethodException e) {
      check(leg, false, "pre-fix narrow " + method + " still present");
    }
  }

  private static void singlePassPicSignatures() throws Exception {
    Class<?> f = Fiber.class;
    Class<?> p = Pap.class;
    Class<?> i = Info.class;
    singlePassPic("dio-pic-void", "tryDirectVoid", f, p, i, int.class, int.class);
    singlePassPic("dio-pic-ref", "tryDirectRef", f, p, i, int.class, int.class, Object.class);
    singlePassPic("dio-pic-word", "tryDirectWord", f, p, i, int.class, int.class, long.class);
    singlePassPic("dio-pic-rr", "tryDirectRR", f, p, i, int.class, int.class, Object.class,
        Object.class);
    singlePassPic("dio-pic-rw", "tryDirectRW", f, p, i, int.class, int.class, Object.class,
        long.class);
    singlePassPic("dio-pic-wr", "tryDirectWR", f, p, i, int.class, int.class, long.class,
        Object.class);
    singlePassPic("dio-pic-ww", "tryDirectWW", f, p, i, int.class, int.class, long.class,
        long.class);
  }

  /**
   * The site-pic substrates are private nested classes, so the tail is
   * compared by class (public lanes) and the head by simple name — no
   * compile-time reference to the new members, so this check still
   * compiles against the pre-fix overlay (the legs then fail loudly).
   */
  private static void linkConstant(String leg, String field, String headSimple,
      Class<?>... tail) throws Exception {
    java.lang.reflect.Field f;
    try {
      f = ApplyBootstrap.class.getDeclaredField(field);
      f.setAccessible(true);
    } catch (NoSuchFieldException | SecurityException e) {
      check(leg, false, "pre-fix inline link type still present");
      return;
    }
    Object got = f.get(null);
    if (!(got instanceof MethodType mt)) {
      check(leg, false, "link type mismatch for " + field + ": " + got);
      return;
    }
    boolean ok = mt.returnType() == int.class
        && mt.parameterCount() == 1 + tail.length
        && mt.parameterType(0).getSimpleName().equals(headSimple);
    for (int i = 0; ok && i < tail.length; i++) {
      ok = mt.parameterType(1 + i) == tail[i];
    }
    check(leg, ok, "link type mismatch for " + field + ": " + got);
  }

  private static void linkConstants() throws Exception {
    Class<?> f = Fiber.class;
    Class<?> o = Object.class;
    Class<?> l = long.class;
    linkConstant("dio-linkconst-void", "MT_LINK_VOID", "Fiber", o);
    linkConstant("dio-linkconst-ref", "MT_LINK_REF", "Fiber", o, o);
    linkConstant("dio-linkconst-word", "MT_LINK_WORD", "Fiber", o, l);
    linkConstant("dio-linkconst-rr", "MT_LINK_RR", "Fiber", o, o, o);
    linkConstant("dio-linkconst-rw", "MT_LINK_RW", "Fiber", o, o, l);
    linkConstant("dio-linkconst-wr", "MT_LINK_WR", "Fiber", o, l, o);
    linkConstant("dio-linkconst-ww", "MT_LINK_WW", "Fiber", o, l, l);
    linkConstant("dio-linkconst-site-void", "MT_SITE_VOID", "VoidPic", f, o);
    linkConstant("dio-linkconst-site-ref", "MT_SITE_REF", "RefPic", f, o, o);
    linkConstant("dio-linkconst-site-word", "MT_SITE_WORD", "WordPic", f, o, l);
    linkConstant("dio-linkconst-site-rr", "MT_SITE_RR", "RRPic", f, o, o, o);
    linkConstant("dio-linkconst-site-rw", "MT_SITE_RW", "RWPic", f, o, o, l);
    linkConstant("dio-linkconst-site-wr", "MT_SITE_WR", "WRPic", f, o, l, o);
    linkConstant("dio-linkconst-site-ww", "MT_SITE_WW", "WWPic", f, o, l, l);
    linkConstant("dio-linkconst-site-rv", "MT_SITE_RV", "RVPic", f, o, o);
    linkConstant("dio-linkconst-site-wv", "MT_SITE_WV", "WVPic", f, o, l);
  }

  private static boolean wordsAre(Fiber f, long... want) {
    for (int i = 0; i < want.length; i++) {
      if (f.w[i] != want[i]) {
        return false;
      }
    }
    return true;
  }

  private static boolean refsAre(Fiber f, Object... want) {
    for (int i = 0; i < want.length; i++) {
      if (f.r[i] != want[i]) {
        return false;
      }
    }
    return true;
  }

  // ------------------------------------------ positive: saturated direct

  private static void directLegs() throws Throwable {
    // Void: saturated C0 through the direct bridge.
    {
      Direct0 code = new Direct0("dio-d0");
      attachDirect(code, code.self, "b0$direct",
          MethodType.methodType(int.class, Fiber.class));
      Info pi = Pap.descriptor("dio-d0/pap");
      Pap pap = Pap.of0(pi, code.self, 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyVoid(f, pap);
      check("dio-direct-void",
          st == Abi.CONTINUE && code.directHit && f.fuel == fuelBefore - 1,
          "status=" + st + " hit=" + code.directHit);
    }
    // Word: one captured word plus one new word (W2 image).
    {
      DirectW2 code = new DirectW2("dio-dw2");
      attachDirect(code, code.self, "b0$direct",
          MethodType.methodType(int.class, Fiber.class, long.class, long.class));
      Info pi = Pap.descriptor("dio-dw2/pap");
      Pap pap = Pap.ofW1(pi, code.self, 7L, reps(0), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.tryDirectWord(f, pap, 8L);
      check("dio-direct-word",
          st == Abi.CONTINUE && code.directHit && f.fuel == fuelBefore - 1
              && wordsAre(f, 7L, 8L),
          "status=" + st + " hit=" + code.directHit);
    }
    // Reference: fresh single-ref saturation (R1 image).
    {
      DirectR1 code = new DirectR1("dio-dr1");
      attachDirect(code, code.self, "b0$direct",
          MethodType.methodType(int.class, Fiber.class, Object.class));
      Info pi = Pap.descriptor("dio-dr1/pap");
      Pap pap = Pap.of0(pi, code.self, 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      Object arg = new Object();
      int st = Apply.tryDirectRef(f, pap, arg);
      check("dio-direct-ref",
          st == Abi.CONTINUE && code.directHit && f.fuel == fuelBefore - 1
              && refsAre(f, arg),
          "status=" + st + " hit=" + code.directHit);
    }
    // R3: two captured refs plus one new ref — the megamorphic hotspot shape.
    {
      DirectR3 code = new DirectR3("dio-dr3");
      attachDirect(code, code.self, "b0$direct",
          MethodType.methodType(int.class, Fiber.class, Object.class, Object.class,
              Object.class));
      Object c0 = new Object();
      Object c1 = new Object();
      Object a0 = new Object();
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      // One captured ref plus two new refs saturates (0, 3).
      Pap one = Pap.ofR1(Pap.descriptor("dio-dr3one/pap"), code.self, c0, reps(1), 1);
      int st = Apply.tryDirectRR(f, one, c1, a0);
      check("dio-direct-r3",
          st == Abi.CONTINUE && code.directHit && f.fuel == fuelBefore - 1
              && refsAre(f, c0, c1, a0),
          "status=" + st + " hit=" + code.directHit);
    }
    // RW: captured ref, one new word, one new ref (W1R2 image).
    {
      DirectW1R2 code = new DirectW1R2("dio-drw");
      attachDirect(code, code.self, "b0$direct",
          MethodType.methodType(int.class, Fiber.class, long.class, Object.class,
              Object.class));
      Info pi = Pap.descriptor("dio-drw/pap");
      Object c0 = new Object();
      Object a0 = new Object();
      Pap pap = Pap.ofR1(pi, code.self, c0, reps(1), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.tryDirectRW(f, pap, a0, 5L);
      check("dio-direct-rw",
          st == Abi.CONTINUE && code.directHit && f.fuel == fuelBefore - 1
              && wordsAre(f, 5L) && refsAre(f, c0, a0),
          "status=" + st + " hit=" + code.directHit);
    }
    // WR: captured word, one new word, one new ref (W2R1 image).
    {
      DirectW2R1 code = new DirectW2R1("dio-dwr");
      attachDirect(code, code.self, "b0$direct",
          MethodType.methodType(int.class, Fiber.class, long.class, long.class,
              Object.class));
      Info pi = Pap.descriptor("dio-dwr/pap");
      Object a1 = new Object();
      Pap pap = Pap.ofW1(pi, code.self, 7L, reps(0), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.tryDirectWR(f, pap, 8L, a1);
      check("dio-direct-wr",
          st == Abi.CONTINUE && code.directHit && f.fuel == fuelBefore - 1
              && wordsAre(f, 7L, 8L) && refsAre(f, a1),
          "status=" + st + " hit=" + code.directHit);
    }
    // WW: captured word plus two new words (W3 image).
    {
      DirectW3 code = new DirectW3("dio-dww");
      attachDirect(code, code.self, "b0$direct",
          MethodType.methodType(int.class, Fiber.class, long.class, long.class,
              long.class));
      Info pi = Pap.descriptor("dio-dww/pap");
      Pap pap = Pap.ofW1(pi, code.self, 7L, reps(0), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.tryDirectWW(f, pap, 8L, 9L);
      check("dio-direct-ww",
          st == Abi.CONTINUE && code.directHit && f.fuel == fuelBefore - 1
              && wordsAre(f, 7L, 8L, 9L),
          "status=" + st + " hit=" + code.directHit);
    }
  }

  // ------------------------------------------ positive: PIC fast agreement

  private static void picLegs() throws Throwable {
    // Ref site through the widened fastRef -> tryDirectRef chain.
    {
      DirectR1 code = new DirectR1("dio-picr");
      attachDirect(code, code.self, "b0$direct",
          MethodType.methodType(int.class, Fiber.class, Object.class));
      Info pi = Pap.descriptor("dio-picr/pap");
      Pap pap = Pap.of0(pi, code.self, 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      Object arg = new Object();
      int st = ApplyBootstrap.fastRef(f, pap, arg, code.self);
      // The bound-entry direct path is a fast-mode specialization; the
      // default mode keeps the register path with the identical image and
      // no fuel debit, exactly like the historical fallback.
      boolean directOk = FAST_RUNTIME
          ? st == Abi.CONTINUE && code.directHit && f.fuel == fuelBefore - 1
          : st == Abi.CONTINUE && !code.directHit && f.fuel == fuelBefore;
      check("dio-pic-fastref", directOk && refsAre(f, arg),
          "status=" + st + " hit=" + code.directHit);
    }
    // Void site through the widened fastVoid -> tryDirectVoid chain.
    {
      Direct0 code = new Direct0("dio-picv");
      attachDirect(code, code.self, "b0$direct",
          MethodType.methodType(int.class, Fiber.class));
      Info pi = Pap.descriptor("dio-picv/pap");
      Pap pap = Pap.of0(pi, code.self, 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = ApplyBootstrap.fastVoid(f, pap, code.self);
      boolean directOk = FAST_RUNTIME
          ? st == Abi.CONTINUE && code.directHit && f.fuel == fuelBefore - 1
          : st == Abi.CONTINUE && !code.directHit && f.fuel == fuelBefore;
      check("dio-pic-fastvoid", directOk,
          "status=" + st + " hit=" + code.directHit);
    }
    // Correct link types still link; the bootstrap accepts its site type.
    {
      java.lang.invoke.CallSite s0 = ApplyBootstrap.bootstrapVoid(
          MethodHandles.lookup(), "dio-link",
          MethodType.methodType(int.class, Fiber.class, Object.class));
      check("dio-pic-link-void", s0 != null, "null site");
      java.lang.invoke.CallSite s1 = ApplyBootstrap.bootstrapRef(
          MethodHandles.lookup(), "dio-link",
          MethodType.methodType(int.class, Fiber.class, Object.class, Object.class));
      check("dio-pic-link-ref", s1 != null, "null site");
    }
  }

  // ------------------------------------------ positive: dispatch and frames

  private static void dispatchLegs() {
    // A single DONE block runs to DONE through the dispatch loop.
    {
      DoneCode code = new DoneCode("dio-done");
      Fiber f = fiber();
      f.next = code.self;
      int st = Dispatcher.run(f);
      check("dio-dispatch-done", st == Abi.DONE, "status=" + st);
    }
    // ApplyFrame lanes agree with the matching Apply entrypoint.
    {
      Info fun = funInfo("dio-frw", 2, 0, 2);
      Pap base = Pap.ofFunction(fun);
      Fiber b = fiber();
      if (Apply.applyWord(b, base, 10L) != Abi.RETURN) {
        check("dio-frame-word-build", false, "capture failed");
        return;
      }
      Pap p1 = (Pap) b.r[0];
      Fiber f1 = fiber();
      if (!f1.reserve(1, 1)) {
        check("dio-frame-word-build", false, "reserve failed");
        return;
      }
      f1.pushW(20L);
      f1.pushInfo(ApplyFrame.word());
      f1.r[0] = p1;
      int stFrame = f1.topInfo().code.run(0, f1);
      check("dio-frame-word",
          stFrame == Abi.CONTINUE && f1.next == fun && f1.w[0] == 10L && f1.w[1] == 20L,
          "status=" + stFrame);
    }
    {
      Info fun = funInfo("dio-frv", 1, 0, 2);
      Pap base = Pap.ofFunction(fun);
      Fiber b = fiber();
      if (Apply.applyWord(b, base, 6L) != Abi.RETURN) {
        check("dio-frame-void-build", false, "capture failed");
        return;
      }
      Pap p1 = (Pap) b.r[0];
      Fiber f1 = fiber();
      if (!f1.reserve(0, 1)) {
        check("dio-frame-void-build", false, "reserve failed");
        return;
      }
      f1.pushInfo(ApplyFrame.voidFrame());
      f1.r[0] = p1;
      int stFrame = f1.topInfo().code.run(0, f1);
      check("dio-frame-void",
          stFrame == Abi.CONTINUE && f1.next == fun && f1.w[0] == 6L,
          "status=" + stFrame);
    }
    {
      Info fun = funInfo("dio-frr", 0, 2, 2);
      Pap base = Pap.ofFunction(fun);
      Fiber b = fiber();
      if (Apply.applyRef(b, base, "a") != Abi.RETURN) {
        check("dio-frame-ref-build", false, "capture failed");
        return;
      }
      Pap p1 = (Pap) b.r[0];
      Fiber f1 = fiber();
      if (!f1.reserve(0, 2)) {
        check("dio-frame-ref-build", false, "reserve failed");
        return;
      }
      f1.pushR("c");
      f1.pushInfo(ApplyFrame.ref());
      f1.r[0] = p1;
      int stRef = f1.topInfo().code.run(0, f1);
      check("dio-frame-ref",
          stRef == Abi.CONTINUE && f1.next == fun && "a".equals(f1.r[0])
              && "c".equals(f1.r[1]),
          "status=" + stRef);
    }
  }

  // ------------------------------------------ negative: closedown legs

  private static void refusalLegs() throws Throwable {
    // Malformed invokedynamic site types refuse at link time.
    try {
      ApplyBootstrap.bootstrapVoid(MethodHandles.lookup(), "dio-bad",
          MethodType.methodType(int.class, Fiber.class));
      check("dio-neg-bootstrap-void-type", false, "nothing thrown");
    } catch (IllegalArgumentException e) {
      check("dio-neg-bootstrap-void-type", true, "");
    }
    try {
      ApplyBootstrap.bootstrapRef(MethodHandles.lookup(), "dio-bad",
          MethodType.methodType(int.class, Fiber.class, Object.class));
      check("dio-neg-bootstrap-ref-type", false, "nothing thrown");
    } catch (IllegalArgumentException e) {
      check("dio-neg-bootstrap-ref-type", true, "");
    }
    // Non-function entries expose no direct handle (fail closed, no throw).
    {
      DoneCode code = new DoneCode("dio-nonfun");
      Info thunkInfo = Info.block(code, 0, Abi.THUNK, "dio-nonfun-th", 0, 0, 0, 0);
      check("dio-neg-directentry-nonfunction", thunkInfo.directEntry() == null,
          "non-function exposed a direct entry");
    }
    // Formal-0 function values refuse (entered, never a value).
    checkRefused("dio-neg-offunction-formal0",
        () -> Pap.ofFunction(funInfo("dio-formal0", 1, 0, 0)),
        IllegalArgumentException.class);
    // Oversaturation refuses instead of minting a corrupt PAP.
    {
      Info fun = funInfo("dio-oversat", 1, 0, 2);
      Info pi = Pap.descriptor("dio-oversat/pap");
      Pap pap = Pap.ofW1(pi, fun, 1L, reps(0), 1);
      checkRefused("dio-neg-oversat-extend",
          () -> Apply.papExtendRR(pap, new Object(), new Object()),
          IllegalStateException.class);
    }
    // Null fibers fail closed.
    {
      Info fun = funInfo("dio-nullf", 2, 0, 2);
      Info pi = Pap.descriptor("dio-nullf/pap");
      Pap pap = Pap.ofW1(pi, fun, 1L, reps(0), 1);
      checkRefused("dio-neg-null-fiber",
          () -> Apply.tryDirectWord(null, pap, 2L),
          NullPointerException.class);
    }
    // Closed gates decline the direct path deterministically.
    {
      Info fun = funInfo("dio-gate", 2, 0, 2);
      Info pi = Pap.descriptor("dio-gate/pap");
      Pap pap = Pap.ofW1(pi, fun, 1L, reps(0), 1);
      check("dio-neg-gate-checking",
          Apply.tryDirectWord(checkingFiber(), pap, 2L) == Integer.MIN_VALUE,
          "checking fiber took the direct path");
      Fiber delivering = fiber();
      delivering.deliveringAsync = true;
      check("dio-neg-gate-delivering",
          Apply.tryDirectWord(delivering, pap, 2L) == Integer.MIN_VALUE,
          "delivering fiber took the direct path");
      Fiber limited = fiber();
      limited.allocLimitEnabled = true;
      check("dio-neg-gate-alloclimit",
          Apply.tryDirectWord(limited, pap, 2L) == Integer.MIN_VALUE,
          "allocation-limited fiber took the direct path");
    }
  }

  public static void main(String[] args) {
    try {
      singlePassGuard();
    } catch (Throwable t) {
      check("dio-guard-ran", false, t.toString());
    }
    try {
      singlePassPicSignatures();
    } catch (Throwable t) {
      check("dio-pic-ran", false, t.toString());
    }
    try {
      linkConstants();
    } catch (Throwable t) {
      check("dio-linkconst-ran", false, t.toString());
    }
    try {
      directLegs();
    } catch (Throwable t) {
      check("dio-direct-ran", false, t.toString());
    }
    try {
      picLegs();
    } catch (Throwable t) {
      check("dio-pic-fast-ran", false, t.toString());
    }
    try {
      dispatchLegs();
    } catch (Throwable t) {
      check("dio-dispatch-ran", false, t.toString());
    }
    try {
      refusalLegs();
    } catch (Throwable t) {
      check("dio-refusals-ran", false, t.toString());
    }
    if (FAILURES.isEmpty()) {
      System.out.println("ok rts-dispatcher-info-apply-opt-triad (" + passed + " checks)");
    } else {
      System.out.println("FAIL rts-dispatcher-info-apply-opt-triad: " + FAILURES.size()
          + " failed");
      System.exit(1);
    }
  }
}
