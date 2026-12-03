// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.List;

/**
 * Lane {@code perf-rts-caf-ind-p0} check for the fused indirection peek:
 * {@link Thunk#payloadIfIndirect} plus {@link Thunk#unboxIfIndirect} read
 * the multiplexed slot once and decode from that snapshot, replacing the
 * old {@code stateAcquire} + {@code payload} pair (two
 * {@code isSingleCarrierFast} polls plus two {@code VarHandle} fences)
 * on every {@code makeStableName#} chase step
 * ({@link StableTable#mkName}) and every {@link Thunk.Selector#peekField}.
 *
 * <p>See Note [Fused Indirection Peek] in {@link Thunk} for the
 * optimization contract: a single acquire pairs with the publisher's
 * release store (INV-RTS-004, ADR 0013 R3F-4), verdicts match the old
 * pair exactly (non-indirection slots answer null, indirections answer
 * the unboxed payload with collision carriers unwrapped), and observing
 * the first published snapshot is the same linearizability class as
 * Note [W44 Settled-Chase Single-Read Hoist] (ADR 0013 L6
 * last-writer-wins). No benchmark, symbol, or posture special-casing
 * (INV-QUAL-006); the black-hole claim/publish/revert machine, CAF
 * ownership, explicit-stack discipline, and JMM ordering are untouched
 * (INV-RTS-001..004, INV-STACK-001..005, INV-RTS-003).
 *
 * <p>INV-QUAL-007 mapping (all legs live in this module):
 *
 * <ul>
 *   <li>regression: the new-symbol pins ({@code payloadIfIndirect} /
 *       {@code unboxIfIndirect} present, {@code StableTable.mkName} and
 *       {@code Selector.peekField} bytecode calling the fused shape
 *       with no remaining {@code stateAcquire}/{@code payload} pair).
 *       The pre-change tree fails exactly these legs;
 *   <li>positive (+): fused verdicts equal {@code payload()} across
 *       the full slot matrix (unevaluated, black-holed, Con, Pap,
 *       null/fiber collision boxes, raise closures, ApStack
 *       suspensions), multi-hop {@code makeStableName#} chase sharing,
 *       and settled/miss {@code peekField} arms, in both lanes;
 *   <li>negative (-): torn-plant null decodes to null without throwing,
 *       null stable names refuse loudly, black-holed cells name
 *       themselves, indirection cycles terminate, claimed selectors
 *       peek null, and double publish keeps last-writer-wins.
 * </ul>
 */
public final class ThunkFusedIndirectionPeekCheck {
  private ThunkFusedIndirectionPeekCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /**
   * Reflective handle to the fused peek. Null on the pre-change tree;
   * behavior legs then fall back to {@link Thunk#payload} as both
   * subject and oracle, so every pos/neg/jmm leg stays green
   * pre-change while exactly the reg legs fail (same contract as the
   * W44 check's plain/acquire twins).
   */
  private static final Method FUSED_PEEK = find("payloadIfIndirect");
  private static final Method FUSED_DECODE = find("unboxIfIndirect", Object.class);

  private static Method find(String name, Class<?>... params) {
    try {
      return Thunk.class.getDeclaredMethod(name, params);
    } catch (NoSuchMethodException e) {
      return null;
    }
  }

  private static Object fusedPeek(Thunk t) {
    if (FUSED_PEEK != null) {
      try {
        return FUSED_PEEK.invoke(t);
      } catch (ReflectiveOperationException e) {
        throw new AssertionError(e);
      }
    }
    return t.payload();
  }

  private static Object fusedDecode(Object cur) {
    if (FUSED_DECODE != null) {
      try {
        // Explicit single-element argv: a null cur must arrive as the one
        // parameter, never as the argv array itself.
        return FUSED_DECODE.invoke(null, new Object[] {cur});
      } catch (ReflectiveOperationException e) {
        throw new AssertionError(e);
      }
    }
    return null;
  }

  private static final Code DUMMY_CODE = new Code() {
    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return THUNK_INFO;
    }
  };

  private static final Info THUNK_INFO = Info.thunk(DUMMY_CODE, 0, "ffip-thunk");
  private static final Info CON_INFO = Info.constructor("FfipCon", 1, new byte[] {Abi.REP_WORD});
  private static final Info PAIR_INFO =
      Info.constructor("FfipPair", 1, new byte[] {Abi.REP_REF, Abi.REP_REF});

  private static Con wordCon(long w) {
    return new Con.W1(CON_INFO, w);
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
  }

  private static final class ConstBody extends Code {
    private final Object value;
    private final Info self;

    ConstBody(String name, Object value) {
      this.value = value;
      this.self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Build a real unflattened chain of {@code hops} indirections ending at
   * {@code leaf} by publishing outer links while inner thunks are still
   * unevaluated (so the publish-time WHNF unwrap keeps each link intact).
   */
  private static Thunk makeRawChain(int hops, Object leaf) {
    Thunk[] ts = new Thunk[hops];
    for (int i = 0; i < hops; i++) {
      ts[i] = new Thunk(THUNK_INFO);
    }
    for (int i = 0; i < hops - 1; i++) {
      ts[i].publish(ts[i + 1]);
    }
    ts[hops - 1].publish(leaf);
    return ts[0];
  }

  private static Thunk makeEvaluated(Object value) {
    Thunk t = new Thunk(THUNK_INFO);
    t.publish(value);
    return t;
  }

  private static ApStack suspension() {
    long[] words = new long[Abi.REGISTER_CAPACITY];
    Object[] refs = new Object[Abi.REGISTER_CAPACITY + 1];
    refs[Abi.REGISTER_CAPACITY] = AsyncResume.frame();
    return new ApStack(List.of(new ApStack.FrameSnap(AsyncResume.frame(), words, refs)));
  }

  private interface Checked {
    void run() throws Exception;
  }

  private static void inPlainLane(Checked r) {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.registerSingleCarrier(Thread.currentThread());
    try {
      r.run();
    } catch (Exception e) {
      throw new AssertionError(e);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void inAcquireLane(Checked r) {
    RtsSwitchPoints.resetForTests();
    try {
      r.run();
    } catch (Exception e) {
      throw new AssertionError(e);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  public static int run() {
    FAILURES.clear();
    try {
      regressionPins();
    } catch (Throwable t) {
      check("reg-pins-ran", false, t.toString());
    }
    try {
      inPlainLane(ThunkFusedIndirectionPeekCheck::peekLegs);
      inAcquireLane(ThunkFusedIndirectionPeekCheck::peekLegs);
    } catch (Throwable t) {
      check("pos-peek-ran", false, t.toString());
    }
    try {
      refusalLegs();
    } catch (Throwable t) {
      check("neg-refusal-ran", false, t.toString());
    }
    try {
      jmmLegs();
    } catch (Throwable t) {
      check("jmm-legs-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println(n == 0
        ? "PASS ThunkFusedIndirectionPeekCheck"
        : "FAIL ThunkFusedIndirectionPeekCheck (" + n + " legs)");
    if (n != 0) {
      System.exit(1);
    }
  }

  // ------------------------------------------------------------ regression

  private static boolean callsIn(
      Class<?> cls, String methodName, String ownerInternal, String called) throws Exception {
    String resource = cls.getSimpleName() + ".class";
    if (cls.getEnclosingClass() != null) {
      resource = cls.getEnclosingClass().getSimpleName() + "$" + cls.getSimpleName() + ".class";
    }
    Class<?> anchor = cls.getEnclosingClass() != null ? cls.getEnclosingClass() : cls;
    try (InputStream in = anchor.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(resource + " bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (!m.methodName().stringValue().equals(methodName)) {
          continue;
        }
        if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute code)) {
          throw new IllegalStateException(methodName + " has no Code attribute");
        }
        // The owner family covers inherited receivers: javac emits
        // this.payload() inside Selector against Thunk$Selector, while
        // t.payload() with a Thunk-typed t emits against Thunk.
        return code.elementStream()
            .filter(e -> e instanceof InvokeInstruction)
            .map(e -> (InvokeInstruction) e)
            .anyMatch(ii -> isFamilyCall(ii, ownerInternal, called));
      }
    }
    throw new IllegalStateException(methodName + " not found in " + resource);
  }

  /**
   * True when {@code ii} invokes {@code called} on {@code ownerInternal}
   * or on one of its nested classes (an inherited receiver keeps the
   * subclass as the symbolic owner, e.g. {@code Thunk$Selector}).
   */
  private static boolean isFamilyCall(
      InvokeInstruction ii, String ownerInternal, String called) {
    if (!ii.name().stringValue().equals(called)) {
      return false;
    }
    String owner = ii.owner().asInternalName();
    return owner.equals(ownerInternal) || owner.startsWith(ownerInternal + "$");
  }

  private static void regressionPins() throws Exception {
    check("reg.fused-peek-present", FUSED_PEEK != null, "no payloadIfIndirect");
    check("reg.fused-decode-present", FUSED_DECODE != null, "no unboxIfIndirect");
    check("reg.mkname-calls-fused",
        callsIn(StableTable.class, "mkName", "ghcjvm/rts/Thunk", "payloadIfIndirect"),
        "mkName does not call the fused peek");
    check("reg.mkname-no-state-read",
        !callsIn(StableTable.class, "mkName", "ghcjvm/rts/Thunk", "stateAcquire"),
        "mkName still pays the old stateAcquire read");
    check("reg.mkname-no-payload-read",
        !callsIn(StableTable.class, "mkName", "ghcjvm/rts/Thunk", "payload"),
        "mkName still pays the old payload read");
    check("reg.peekfield-no-payload-read",
        !callsIn(Thunk.Selector.class, "peekField", "ghcjvm/rts/Thunk", "payload"),
        "Selector.peekField still pays the old payload read");
  }

  // ------------------------------------------------- positive per-lane legs

  private static void peekLegs() {
    String lane = RtsSwitchPoints.isSingleCarrierFast() ? "plain" : "acquire";

    Thunk uneval = new Thunk(THUNK_INFO);
    check("pos." + lane + ".uneval-null",
        fusedPeek(uneval) == null && uneval.payload() == null,
        "unevaluated must peek null");

    Thunk bh = new Thunk(THUNK_INFO);
    if (!bh.tryClaimForTest()) {
      check("pos." + lane + ".blackhole-claimed", false, "test claim lost");
    } else {
      check("pos." + lane + ".blackhole-null",
          fusedPeek(bh) == null && bh.payload() == null,
          "blackholed must peek null");
    }

    Con con = wordCon(7L);
    Thunk tCon = makeEvaluated(con);
    check("pos." + lane + ".con",
        fusedPeek(tCon) == con && tCon.payload() == con, "con mismatch");

    Pap pap = Pap.ofFunction(
        Info.blockWithFormal(DUMMY_CODE, 0, Abi.FUNCTION, "ffip-fun", 1, 0, 1, 0, 0));
    Thunk tPap = makeEvaluated(pap);
    check("pos." + lane + ".pap",
        fusedPeek(tPap) == pap && tPap.payload() == pap, "pap mismatch");

    Thunk tNull = makeEvaluated(null);
    check("pos." + lane + ".nullbox-null",
        fusedPeek(tNull) == null && tNull.payload() == null,
        "null payload must peek null");

    Fiber payloadFiber = freshFiber();
    Thunk tFiber = makeEvaluated(payloadFiber);
    check("pos." + lane + ".fiberbox",
        fusedPeek(tFiber) == payloadFiber && tFiber.payload() == payloadFiber,
        "fiber collision box must round-trip");

    Thunk tRaise = new Thunk(THUNK_INFO);
    tRaise.publishRaise(new HsException("ffip-ex", con));
    Object peekRaise = fusedPeek(tRaise);
    check("pos." + lane + ".raise",
        peekRaise instanceof Thunk.RaiseClosure && peekRaise == tRaise.payload(),
        "raise closure must ride through");

    ApStack ap = suspension();
    Thunk tAp = new Thunk(THUNK_INFO);
    tAp.publishApStack(ap);
    check("pos." + lane + ".suspension",
        fusedPeek(tAp) == ap && tAp.payload() == ap,
        "suspension must ride through");

    // Multi-hop chase: every link resolves to the same settled leaf, so the
    // fused single-read hop and the old pair agree on the whole chain.
    Con leaf = wordCon(11L);
    Thunk chain3 = makeRawChain(3, leaf);
    StableTable.StableName nHead = StableTable.RUNTIME.mkName(chain3);
    StableTable.StableName nLeaf = StableTable.RUNTIME.mkName(leaf);
    check("pos." + lane + ".mkname-chain3-shares",
        nHead == nLeaf && nHead != null, "chain must name the settled leaf");

    // Settled selector: the constructor's eager shorten publishes the
    // field, so peekField takes the fused non-UNEVAL arm.
    Con pair = new Con.R2(PAIR_INFO, wordCon(101L), wordCon(202L));
    Thunk.Selector settled = new Thunk.Selector(THUNK_INFO, pair, 1);
    Object peeked = settled.peekField();
    check("pos." + lane + ".peekfield-settled",
        peeked instanceof Con.W1 w && w.word(0) == 202L,
        "peeked=" + peeked);

    // Miss arm: an unevaluated target never forces and peeks null.
    Thunk target = new Thunk(THUNK_INFO);
    Thunk.Selector miss = new Thunk.Selector(THUNK_INFO, target, 0);
    check("pos." + lane + ".peekfield-uneval-miss",
        miss.peekField() == null && target.stateAcquire() == Thunk.UNEVALUATED,
        "unevaluated target must peek null without forcing");
  }

  // --------------------------------------------------------------- refusals

  private static void refusalLegs() {
    check("neg.decode-torn-null", fusedDecode(null) == null,
        "torn-plant null must decode to null without throwing");

    boolean mkNullRefused = false;
    try {
      StableTable.RUNTIME.mkName(null);
    } catch (IllegalStateException e) {
      mkNullRefused = true;
    }
    check("neg.mkname-null-refuses", mkNullRefused, "null referent must refuse loudly");

    Thunk bh = new Thunk(THUNK_INFO);
    if (!bh.tryClaimForTest()) {
      check("neg.mkname-blackhole-names-self", false, "test claim lost");
    } else {
      Object named;
      try {
        named = StableTable.RUNTIME.mkName(bh);
      } catch (Throwable t) {
        named = null;
        check("neg.mkname-blackhole-names-self", false, "threw: " + t);
        return;
      }
      check("neg.mkname-blackhole-names-self", named != null, "blackhole must name itself");
    }

    // Adversarial cycle (t1 -> t2 -> t2): the chase must terminate on the
    // already-seen link instead of looping, exactly like the old pair.
    Thunk t1 = new Thunk(THUNK_INFO);
    Thunk t2 = new Thunk(THUNK_INFO);
    t1.publish(t2);
    t2.publish(t1);
    Object namedCycle;
    try {
      namedCycle = StableTable.RUNTIME.mkName(t1);
    } catch (Throwable t) {
      check("neg.mkname-cycle-terminates", false, "threw: " + t);
      return;
    }
    check("neg.mkname-cycle-terminates", namedCycle != null, "cycle must name a thunk");

    Thunk claimed = new Thunk(THUNK_INFO);
    Thunk.Selector sel = new Thunk.Selector(THUNK_INFO, claimed, 0);
    if (!sel.tryClaimForTest()) {
      check("neg.peekfield-claimed-null", false, "test claim lost");
    } else {
      check("neg.peekfield-claimed-null", sel.peekField() == null,
          "claimed selector must peek null");
    }

    Con con = wordCon(31L);
    Thunk twice = makeEvaluated(wordCon(41L));
    twice.publish(con);
    check("neg.publish-last-wins",
        fusedPeek(twice) == con && twice.payload() == con,
        "last publish must win through the fused peek");
  }

  // -------------------------------------------------------------------- JMM

  private static void jmmLegs() throws Exception {
    Con con = wordCon(51L);
    Thunk shared = new Thunk(new ConstBody("ffip-jmm", con).self);
    Thread publisher = new Thread(() -> shared.publish(con), "ffip-publisher");
    publisher.setDaemon(true);
    publisher.start();
    publisher.join(10_000L);
    long deadline = System.nanoTime() + 10_000_000_000L;
    Object seen = null;
    while (System.nanoTime() < deadline) {
      seen = fusedPeek(shared);
      if (seen == con) {
        break;
      }
    }
    check("jmm.fused-acquire-visible", seen == con, "seen=" + seen);

    // The fused peek observes the same single-evaluation discipline as the
    // old pair: exactly one of two racing claimants wins the black hole.
    Thunk claimed = new Thunk(new ConstBody("ffip-claim", con).self);
    Fiber f1 = freshFiber();
    Fiber f2 = freshFiber();
    boolean w1 = claimed.tryClaimUnevaluated(f1);
    boolean w2 = claimed.tryClaimUnevaluated(f2);
    check("jmm.single-evaluation",
        (w1 != w2)
            && claimed.stateAcquire() == Thunk.BLACKHOLE
            && fusedPeek(claimed) == null,
        "w1=" + w1 + " w2=" + w2);
    claimed.revertBlackhole();
    check("jmm.revert-restores-unevaluated",
        claimed.stateAcquire() == Thunk.UNEVALUATED && fusedPeek(claimed) == null,
        "state=" + claimed.stateAcquire());
  }
}
