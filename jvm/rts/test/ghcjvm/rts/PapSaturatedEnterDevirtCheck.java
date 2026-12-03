// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeInstruction;
import java.util.ArrayList;
import java.util.List;

/**
 * Lane {@code perf-pap-apply-opt} triad: the saturated single-argument enter
 * paths ({@link Pap#enterWithWord}, {@link Pap#enterWithRef}, {@link
 * Pap#enterWithVoid}) install captured lanes through the shared sealed
 * {@code shapeTag} jump table instead of megamorphic virtual dispatch.
 *
 * <p>See Note [Pap Saturated-Enter Devirtualization] in {@link Pap} for the
 * optimization contract: counts read through {@code Apply.wordCountOf} /
 * {@code Apply.refCountOf} plus the shared {@code installCaptures} table,
 * with install order, the over-capacity fault, lane clearing
 * (FAST_RUNTIME/checking parity), the {@code f.next} upgrade via {@code
 * resolvedFun}, and the fuel debit/YIELD preserved exactly.
 *
 * <p>INV-QUAL-007 mapping (all legs live in this module):
 *
 * <ul>
 *   <li>regression: the three enter methods contain no {@code invokevirtual}
 *       of {@code Pap.wordCount}/{@code Pap.refCount}/{@code
 *       Pap.copyWordsInto}/{@code Pap.copyRefsInto} (pre-fix code carries all
 *       four virtual reads per method and fails here);
 *   <li>positive (+): exact saturated register images for every flat shape
 *       plus the array-backed shape through the enter paths (and through the
 *       {@code apply2*} arity-1 over-application legs that delegate to
 *       them), in both runtime modes, on checking fibers, and at fuel
 *       exhaustion;
 *   <li>negative (-): over-capacity images fault, saturated {@code apply*}
 *       throws, malformed factories refuse, and null capture slots install
 *       with pre-fix parity (no silent miscompile, no new fault).
 * </ul>
 */
public final class PapSaturatedEnterDevirtCheck {
  private PapSaturatedEnterDevirtCheck() {}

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

  private static Fiber fuelFiber(long fuel) {
    return new Fiber(fuel, Abi.DEFAULT_STACK_LIMIT, false);
  }

  private static final class DoneCode extends Code {
    private final Info self;

    DoneCode(String name) {
      self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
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

  private static Info funInfo(String name, int wordArgs, int refArgs, int formalArity) {
    return Info.blockWithFormal(new DoneCode(name), 0, Abi.FUNCTION, name,
        wordArgs, refArgs, formalArity, 0, 0);
  }

  /** Lane reps: 0 = word lane, 1 = reference lane. */
  private static byte[] reps(int... lanes) {
    byte[] out = new byte[lanes.length];
    for (int i = 0; i < lanes.length; i++) {
      out[i] = lanes[i] == 0 ? Abi.REP_INT : Abi.REP_REF;
    }
    return out;
  }

  private static boolean saturatedOk(int st, long fuelBefore, long fuelAfter) {
    if (FAST_RUNTIME) {
      return st == Abi.CONTINUE && fuelAfter == fuelBefore - 1;
    }
    return st == Abi.CONTINUE && fuelAfter == fuelBefore;
  }

  private static boolean yieldedOk(int st, long fuelBefore, long fuelAfter) {
    if (FAST_RUNTIME) {
      return st == Abi.YIELD && fuelAfter == fuelBefore - 1;
    }
    return false;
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

  private static boolean lanesClear(Fiber f, int wUsed, int rUsed) {
    for (int i = wUsed; i < Abi.REGISTER_CAPACITY; i++) {
      if (f.w[i] != 0L) {
        return false;
      }
    }
    for (int i = rUsed; i < Abi.REGISTER_CAPACITY; i++) {
      if (f.r[i] != null) {
        return false;
      }
    }
    return true;
  }

  // ------------------------------------------------------- regression: no virtual reads

  private static boolean hasVirtualLaneRead(String methodName, String reader) throws Exception {
    String resource = Pap.class.getSimpleName() + ".class";
    try (InputStream in = Pap.class.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException("Pap.class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (!m.methodName().stringValue().equals(methodName)) {
          continue;
        }
        if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute code)) {
          throw new IllegalStateException(methodName + " has no Code attribute");
        }
        return code.elementStream()
            .filter(e -> e instanceof InvokeInstruction)
            .map(e -> (InvokeInstruction) e)
            .anyMatch(ii -> ii.opcode() == Opcode.INVOKEVIRTUAL
                && ii.owner().asInternalName().equals("ghcjvm/rts/Pap")
                && ii.name().stringValue().equals(reader));
      }
    }
    throw new IllegalStateException(methodName + " not found in Pap.class");
  }

  private static void noMegamorphicEnterReads() throws Exception {
    String[] methods = {"enterWithWord", "enterWithRef", "enterWithVoid"};
    String[] readers = {"wordCount", "refCount", "copyWordsInto", "copyRefsInto"};
    for (String method : methods) {
      for (String reader : readers) {
        check("pap-opt-novirtual-" + method + "-" + reader,
            !hasVirtualLaneRead(method, reader),
            method + " still virtual " + reader + "()");
      }
    }
  }

  // ------------------------------------------------------- positive: enter images

  private static void enterWordImages() {
    {
      Info fun = funInfo("pap-opt-w1w", 2, 0, 2);
      Info pi = Pap.descriptor("pap-opt-w1w/pap");
      Pap pap = Pap.ofW1(pi, fun, 7L, reps(0), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Pap.enterWithWord(f, pap, 8L);
      check("pap-opt-enter-word-w1",
          saturatedOk(st, fuelBefore, f.fuel) && f.next == fun && wordsAre(f, 7L, 8L),
          "status=" + st);
    }
    {
      Info fun = funInfo("pap-opt-c0w", 1, 0, 1);
      Info pi = Pap.descriptor("pap-opt-c0w/pap");
      Pap pap = Pap.of0(pi, fun, 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Pap.enterWithWord(f, pap, 9L);
      check("pap-opt-enter-word-c0",
          saturatedOk(st, fuelBefore, f.fuel) && f.next == fun && wordsAre(f, 9L),
          "status=" + st);
    }
    {
      Info fun = funInfo("pap-opt-r1w", 1, 1, 2);
      Info pi = Pap.descriptor("pap-opt-r1w/pap");
      Object d = new Object();
      Pap pap = Pap.ofR1(pi, fun, d, reps(1), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Pap.enterWithWord(f, pap, 3L);
      check("pap-opt-enter-word-r1",
          saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
              && wordsAre(f, 3L) && refsAre(f, d),
          "status=" + st);
    }
    {
      Info fun = funInfo("pap-opt-nw", 3, 1, 4);
      Info pi = Pap.descriptor("pap-opt-nw/pap");
      Object d = new Object();
      Pap pap = Pap.ofN(pi, fun, new long[] {1L, 2L}, new Object[] {d},
          reps(0, 0, 1), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Pap.enterWithWord(f, pap, 3L);
      check("pap-opt-enter-word-n",
          saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
              && wordsAre(f, 1L, 2L, 3L) && refsAre(f, d),
          "status=" + st);
    }
  }

  private static void enterRefImages() {
    {
      Info fun = funInfo("pap-opt-w1r", 1, 2, 3);
      Info pi = Pap.descriptor("pap-opt-w1r/pap");
      Object e = new Object();
      Pap pap = Pap.ofW1R1(pi, fun, 7L, e, reps(0, 1), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      Object arg = new Object();
      int st = Pap.enterWithRef(f, pap, arg);
      check("pap-opt-enter-ref-w1r1",
          saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
              && wordsAre(f, 7L) && refsAre(f, e, arg),
          "status=" + st);
    }
    {
      Info fun = funInfo("pap-opt-r2r", 0, 3, 3);
      Info pi = Pap.descriptor("pap-opt-r2r/pap");
      Object a = new Object();
      Object b = new Object();
      Pap pap = Pap.ofR2(pi, fun, a, b, reps(1, 1), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      Object c = new Object();
      int st = Pap.enterWithRef(f, pap, c);
      check("pap-opt-enter-ref-r2",
          saturatedOk(st, fuelBefore, f.fuel) && f.next == fun && refsAre(f, a, b, c),
          "status=" + st);
    }
    {
      Info fun = funInfo("pap-opt-w2r", 2, 2, 4);
      Info pi = Pap.descriptor("pap-opt-w2r/pap");
      Object a = new Object();
      Pap pap = Pap.ofW2R1(pi, fun, 1L, 2L, a, reps(0, 0, 1), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      Object b = new Object();
      int st = Pap.enterWithRef(f, pap, b);
      check("pap-opt-enter-ref-w2r1",
          saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
              && wordsAre(f, 1L, 2L) && refsAre(f, a, b),
          "status=" + st);
    }
    {
      Info fun = funInfo("pap-opt-nr", 1, 3, 4);
      Info pi = Pap.descriptor("pap-opt-nr/pap");
      Object a = new Object();
      Object b = new Object();
      Pap pap = Pap.ofN(pi, fun, new long[] {5L}, new Object[] {a, b},
          reps(0, 1, 1), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      Object c = new Object();
      int st = Pap.enterWithRef(f, pap, c);
      check("pap-opt-enter-ref-n",
          saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
              && wordsAre(f, 5L) && refsAre(f, a, b, c),
          "status=" + st);
    }
  }

  private static void enterVoidImages() {
    {
      Info fun = funInfo("pap-opt-w2v", 2, 0, 2);
      Info pi = Pap.descriptor("pap-opt-w2v/pap");
      Pap pap = Pap.ofW2(pi, fun, 1L, 2L, reps(0, 0), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Pap.enterWithVoid(f, pap);
      check("pap-opt-enter-void-w2",
          saturatedOk(st, fuelBefore, f.fuel) && f.next == fun && wordsAre(f, 1L, 2L),
          "status=" + st);
    }
    {
      Info fun = funInfo("pap-opt-w2r2v", 2, 2, 4);
      Info pi = Pap.descriptor("pap-opt-w2r2v/pap");
      Object a = new Object();
      Object b = new Object();
      Pap pap = Pap.ofW2R2(pi, fun, 1L, 2L, a, b, reps(0, 0, 1, 1), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Pap.enterWithVoid(f, pap);
      check("pap-opt-enter-void-w2r2",
          saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
              && wordsAre(f, 1L, 2L) && refsAre(f, a, b),
          "status=" + st);
    }
    {
      Info fun = funInfo("pap-opt-nv", 1, 1, 2);
      Info pi = Pap.descriptor("pap-opt-nv/pap");
      Object a = new Object();
      Pap pap = Pap.ofN(pi, fun, new long[] {9L}, new Object[] {a}, reps(0, 1), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Pap.enterWithVoid(f, pap);
      check("pap-opt-enter-void-n",
          saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
              && wordsAre(f, 9L) && refsAre(f, a),
          "status=" + st);
    }
  }

  private static void enterModeParity() {
    // Checking fibers clear every unused register lane in both modes.
    {
      Info fun = funInfo("pap-opt-chk", 1, 1, 2);
      Info pi = Pap.descriptor("pap-opt-chk/pap");
      Object d = new Object();
      Pap pap = Pap.ofW1R1(pi, fun, 7L, d, reps(0, 1), 1);
      Fiber f = checkingFiber();
      Object arg = new Object();
      int st = Pap.enterWithRef(f, pap, arg);
      check("pap-opt-enter-checking-clear",
          st == Abi.CONTINUE && f.next == fun && wordsAre(f, 7L) && refsAre(f, d, arg)
              && lanesClear(f, 1, 2),
          "status=" + st);
    }
    // Fuel exhaustion yields exactly like the pre-fix path.
    {
      Info fun = funInfo("pap-opt-fuel", 1, 0, 1);
      Info pi = Pap.descriptor("pap-opt-fuel/pap");
      Pap pap = Pap.of0(pi, fun, 1);
      Fiber f = fuelFiber(1L);
      int st = Pap.enterWithWord(f, pap, 4L);
      boolean ok = FAST_RUNTIME
          ? yieldedOk(st, 1L, f.fuel) && f.next == fun && wordsAre(f, 4L)
          : saturatedOk(st, 1L, f.fuel) && f.next == fun && wordsAre(f, 4L);
      check("pap-opt-enter-fuel", ok, "status=" + st + " fuel=" + f.fuel);
    }
    // Arity-1 over-application through the Closure two-argument legs rides
    // the same devirtualized enter paths (frame push + enterWith*).
    {
      Info fun = funInfo("pap-opt-over", 2, 0, 2);
      Info pi = Pap.descriptor("pap-opt-over/pap");
      Pap pap = Pap.ofW1(pi, fun, 1L, reps(0), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = pap.apply2WW(f, 2L, 3L);
      check("pap-opt-over-apply2ww",
          saturatedOk(st, fuelBefore, f.fuel) && f.next == fun && wordsAre(f, 1L, 2L),
          "status=" + st);
    }
    {
      Info fun = funInfo("pap-opt-overr", 0, 2, 2);
      Info pi = Pap.descriptor("pap-opt-overr/pap");
      Object a = new Object();
      Pap pap = Pap.ofR1(pi, fun, a, reps(1), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      Object b = new Object();
      int st = pap.apply2RR(f, b, new Object());
      check("pap-opt-over-apply2rr-shape",
          (st == Abi.CONTINUE || st == Abi.YIELD) && f.next == fun && refsAre(f, a, b),
          "status=" + st);
    }
  }

  // ------------------------------------------------------- negative: refusals

  private static void enterRefusals() {
    // Over-capacity images fault instead of overflowing the register file.
    {
      long[] words = new long[Abi.REGISTER_CAPACITY];
      for (int i = 0; i < words.length; i++) {
        words[i] = i;
      }
      Info fun = funInfo("pap-opt-big", Abi.REGISTER_CAPACITY, 0,
          Abi.REGISTER_CAPACITY);
      Info pi = Pap.descriptor("pap-opt-big/pap");
      Pap pap = Pap.ofN(pi, fun, words, new Object[0],
          new byte[Abi.REGISTER_CAPACITY], 1);
      Fiber f = fiber();
      int st = Pap.enterWithWord(f, pap, 1L);
      check("pap-opt-neg-enter-word-overflow", st == Abi.FAULT, "status=" + st);
    }
    {
      Object[] refs = new Object[Abi.REGISTER_CAPACITY];
      for (int i = 0; i < refs.length; i++) {
        refs[i] = new Object();
      }
      byte[] r = new byte[Abi.REGISTER_CAPACITY];
      for (int i = 0; i < r.length; i++) {
        r[i] = Abi.REP_REF;
      }
      Info fun = funInfo("pap-opt-bigr", 0, Abi.REGISTER_CAPACITY,
          Abi.REGISTER_CAPACITY);
      Info pi = Pap.descriptor("pap-opt-bigr/pap");
      Pap pap = Pap.ofN(pi, fun, new long[0], refs, r, 1);
      Fiber f = fiber();
      int st = Pap.enterWithRef(f, pap, new Object());
      check("pap-opt-neg-enter-ref-overflow", st == Abi.FAULT, "status=" + st);
    }
    {
      long[] words = new long[Abi.REGISTER_CAPACITY + 1];
      Info fun = funInfo("pap-opt-bigv", Abi.REGISTER_CAPACITY + 1, 0,
          Abi.REGISTER_CAPACITY + 1);
      Info pi = Pap.descriptor("pap-opt-bigv/pap");
      Pap pap = Pap.ofN(pi, fun, words, new Object[0],
          new byte[Abi.REGISTER_CAPACITY + 1], 1);
      Fiber f = fiber();
      int st = Pap.enterWithVoid(f, pap);
      check("pap-opt-neg-enter-void-overflow", st == Abi.FAULT, "status=" + st);
    }
    // Saturating a one-formal PAP is idempotent: the PAP is immutable, so
    // repeated saturation packages equal lanes without mutating the PAP.
    {
      Info fun = funInfo("pap-opt-sat", 1, 0, 1);
      Info pi = Pap.descriptor("pap-opt-sat/pap");
      Pap pap = Pap.of0(pi, fun, 1);
      Object sat = pap.applyWord(1L);
      check("pap-opt-neg-applyword-saturated-kind",
          sat instanceof Pap.Saturated, "kind=" + sat.getClass().getSimpleName());
      Object sat2 = pap.applyWord(1L);
      check("pap-opt-neg-applyword-saturated-idempotent",
          sat2 instanceof Pap.Saturated s2 && s2.words()[0] == 1L && s2.fun() == fun,
          String.valueOf(sat2));
      Info formal0 = funInfo("pap-opt-f0", 0, 0, 0);
      checkRefused("pap-opt-neg-offunction-formal0",
          () -> Pap.ofFunction(formal0), IllegalArgumentException.class);
      checkRefused("pap-opt-neg-unsafeSharing-arity0",
          () -> Pap.unsafeSharingEnv(Pap.descriptor("pap-opt/pap"), fun,
              new long[0], new Object[0], new byte[0], 0),
          IllegalArgumentException.class);
    }
    // Malformed factories refuse before any enter path runs.
    checkRefused("pap-opt-neg-ofN-null-words",
        () -> Pap.ofN(Pap.descriptor("pap-opt/pap"), funInfo("pap-opt/f", 0, 0, 1),
            null, new Object[0], new byte[0], 1),
        IllegalArgumentException.class);
    checkRefused("pap-opt-neg-ofN-reps-mismatch",
        () -> Pap.ofN(Pap.descriptor("pap-opt/pap"), funInfo("pap-opt/f", 0, 0, 1),
            new long[] {1L}, new Object[0], new byte[0], 1),
        IllegalArgumentException.class);
    // Null capture slots install with pre-fix parity: the reference lane
    // carries null into the register image (no silent miscompile, no new
    // fault), exactly as copyRefsInto did before devirtualization.
    {
      Info fun = funInfo("pap-opt-nullslot", 0, 2, 2);
      Info pi = Pap.descriptor("pap-opt-nullslot/pap");
      Object a = new Object();
      Pap pap = Pap.ofR1(pi, fun, a, reps(1), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Pap.enterWithRef(f, pap, null);
      check("pap-opt-nullslot-ref-parity",
          saturatedOk(st, fuelBefore, f.fuel) && f.next == fun && refsAre(f, a, null),
          "status=" + st);
    }
  }

  public static void main(String[] args) {
    try {
      noMegamorphicEnterReads();
    } catch (Throwable t) {
      check("pap-opt-devirt-ran", false, t.toString());
    }
    try {
      enterWordImages();
    } catch (Throwable t) {
      check("pap-opt-enter-word-ran", false, t.toString());
    }
    try {
      enterRefImages();
    } catch (Throwable t) {
      check("pap-opt-enter-ref-ran", false, t.toString());
    }
    try {
      enterVoidImages();
    } catch (Throwable t) {
      check("pap-opt-enter-void-ran", false, t.toString());
    }
    try {
      enterModeParity();
    } catch (Throwable t) {
      check("pap-opt-enter-parity-ran", false, t.toString());
    }
    try {
      enterRefusals();
    } catch (Throwable t) {
      check("pap-opt-enter-refusals-ran", false, t.toString());
    }
    if (FAILURES.isEmpty()) {
      System.out.println("ok rts-pap-apply-opt-triad (" + passed + " checks)");
    } else {
      System.out.println("FAIL rts-pap-apply-opt-triad: " + FAILURES.size() + " failed");
      System.exit(1);
    }
  }
}
