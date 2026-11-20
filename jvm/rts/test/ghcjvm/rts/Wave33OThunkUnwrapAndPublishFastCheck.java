// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Wave 33O Gate-1 check: verifies direct-acquire {@link Thunk#unwrapIfCon},
 * {@link Thunk#publish} {@link Con} fast path, {@link Thunk#enter} evaluated
 * {@link Con} fast path, and direct-acquire loops in
 * {@link Thunk#forceDirect}/{@link Thunk#forceForApplyDirect}/{@link
 * Thunk#enterForCaseReturn} across unevaluated, blackholed, 1..5-hop chains,
 * boxed payloads ({@code null}, {@link Fiber}), {@link Pap}, and
 * {@link Thunk.RaiseClosure} cases.
 */
public final class Wave33OThunkUnwrapAndPublishFastCheck {
  private Wave33OThunkUnwrapAndPublishFastCheck() {}

  private static int passed = 0;

  private static void check(String label, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
    passed++;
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

  private static final Info THUNK_INFO = Info.thunk(DUMMY_CODE, 0, "w33o-thunk");
  private static final Info CON_INFO =
      Info.constructor("W33OCon", 1, new byte[]{Abi.REP_WORD});
  private static final Info PAIR_INFO =
      Info.constructor("W33OPair", 1, new byte[]{Abi.REP_REF, Abi.REP_REF});
  private static final Info FUN_INFO =
      Info.blockWithFormal(DUMMY_CODE, 0, Abi.FUNCTION, "w33o-fun", 1, 0, 1, 0, 0);
  private static final Info RET_INFO =
      Info.block(DUMMY_CODE, 0, Abi.RETURN_POINT, "w33o-ret", 0, 0, 0, 0);

  private static Thunk makeEvaluated(Object value) {
    Thunk t = new Thunk(THUNK_INFO);
    t.publish(value);
    return t;
  }

  /**
   * Build a real unflattened chain of {@code hops} indirections ending at
   * {@code leaf} by publishing outer links while inner thunks are still
   * unevaluated (so {@code unwrapWhnfDeep} keeps each link intact).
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

  public static void main(String[] args) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
    Con con = new Con.W1(CON_INFO, 42L);
    Pap pap = Pap.ofFunction(FUN_INFO);

    // 1. unwrapIfCon direct & non-thunk inputs
    check("direct-con", Thunk.unwrapIfCon(con) == con, "expected con");
    check("direct-pap", Thunk.unwrapIfCon(pap) == pap, "expected pap");
    check("direct-null", Thunk.unwrapIfCon(null) == null, "expected null");
    check("direct-str", Thunk.unwrapIfCon("abc").equals("abc"), "expected str");
    check("isWhnfCon-con", Thunk.isWhnfCon(con), "expected true");
    check("isWhnfCon-pap", !Thunk.isWhnfCon(pap), "expected false");

    // 2. unwrapIfCon unevaluated & blackholed thunks (never forces!)
    Thunk uneval = new Thunk(THUNK_INFO);
    check("uneval-returns-self", Thunk.unwrapIfCon(uneval) == uneval, "expected self");
    check("uneval-stays-uneval", uneval.stateAcquire() == Thunk.UNEVALUATED, "must not force");
    check("uneval-not-whnfCon", !Thunk.isWhnfCon(uneval), "expected false");

    Thunk bh = new Thunk(THUNK_INFO);
    Fiber owner = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
    int claimSt = bh.enter(owner);
    check("bh-claimed", claimSt == Abi.CONTINUE && bh.stateAcquire() == Thunk.BLACKHOLE,
        "claimSt=" + claimSt + " state=" + bh.stateAcquire());
    check("blackhole-returns-self", Thunk.unwrapIfCon(bh) == bh, "expected self");
    check("blackhole-not-whnfCon", !Thunk.isWhnfCon(bh), "expected false");

    // 3. unwrapIfCon 1..4 hop chains succeed; 5-hop stops at cap and returns orig
    for (int hops = 1; hops <= 4; hops++) {
      Thunk chain = makeRawChain(hops, con);
      check("chain-" + hops + "-resolves", Thunk.unwrapIfCon(chain) == con,
          "hops=" + hops + " got=" + Thunk.unwrapIfCon(chain));
      check("chain-" + hops + "-isWhnfCon", Thunk.isWhnfCon(chain), "hops=" + hops);
    }
    Thunk chain5 = makeRawChain(5, con);
    check("chain-5-returns-orig", Thunk.unwrapIfCon(chain5) == chain5, "5-hop exceeds 4-hop cap");
    check("chain-5-not-whnfCon", !Thunk.isWhnfCon(chain5), "5-hop exceeds 4-hop cap");

    // 4. unwrapIfCon with non-Con payloads including BoxedPayload (null, Fiber), Pap, RaiseClosure, broken chain
    Thunk tPap = makeEvaluated(pap);
    check("thunk-pap-returns-self", Thunk.unwrapIfCon(tPap) == tPap, "expected self");
    Thunk tNull = makeEvaluated(null);
    check("thunk-null-returns-self", Thunk.unwrapIfCon(tNull) == tNull, "expected self");
    Thunk tFiber = makeEvaluated(f);
    check("thunk-fiber-returns-self", Thunk.unwrapIfCon(tFiber) == tFiber, "expected self");
    check("thunk-fiber-payload-preserved", tFiber.payload() == f, "BoxedPayload must unbox to f");
    Thunk tRaise = new Thunk(THUNK_INFO);
    tRaise.publishRaise(new HsException("w33o-ex", con));
    check("thunk-raise-returns-self", Thunk.unwrapIfCon(tRaise) == tRaise, "expected self");
    Thunk brokenChain = makeRawChain(2, uneval);
    check("broken-chain-returns-orig", Thunk.unwrapIfCon(brokenChain) == brokenChain, "expected orig");

    // 5. publish(Con) fast path from claimed Fiber blackhole + clearEnv + enter(f)
    Thunk claimed = Thunk.ofRef1(THUNK_INFO, "captured-env");
    Fiber owner2 = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
    int stClaim2 = claimed.enter(owner2);
    check("claim-won", stClaim2 == Abi.CONTINUE && claimed.stateAcquire() == Thunk.BLACKHOLE,
        "stClaim2=" + stClaim2);
    claimed.publish(con);
    check("publish-con-state", claimed.stateAcquire() == Thunk.INDIRECTION, "expected INDIRECTION");
    check("publish-con-payload", claimed.payload() == con, "expected con");
    check("publish-con-unwrapIfCon", Thunk.unwrapIfCon(claimed) == con, "expected con");
    f.r[0] = claimed;
    int stEnter = claimed.enter(f);
    check("enter-con-fast-status", stEnter == Abi.RETURN && f.r[0] == con,
        "st=" + stEnter + " r0=" + f.r[0]);

    // 6. publish(Pap) and publish(Thunk->Con) general path from claimed Fiber blackhole
    Thunk claimed2 = new Thunk(THUNK_INFO);
    claimed2.enter(new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false));
    claimed2.publish(pap);
    check("publish-pap-payload", claimed2.payload() == pap, "expected pap");
    f.r[0] = claimed2;
    int stPap = claimed2.enter(f);
    check("enter-pap-status", stPap == Abi.RETURN && f.r[0] == pap, "st=" + stPap);

    Thunk claimed3 = new Thunk(THUNK_INFO);
    claimed3.enter(new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false));
    claimed3.publish(makeEvaluated(con));
    check("publish-thunk-unwraps-deep", claimed3.payload() == con, "expected flattened con");

    // 7. enter(f) on RaiseClosure still raises properly
    f.r[0] = tRaise;
    int stRaise = tRaise.enter(f);
    check("enter-raise-status", stRaise == Abi.RAISE, "st=" + stRaise);
    f.raised = null;

    // 8. enterForCaseReturn & forceDirect & forceForApplyDirect with evaluated Con / Pap / blackhole
    Thunk chain3Con = makeRawChain(3, con);
    int stCase = Thunk.enterForCaseReturn(f, chain3Con);
    check("enterForCaseReturn-chain3", stCase == Abi.RETURN && f.r[0] == con,
        "st=" + stCase + " r0=" + f.r[0]);

    f.pushInfo(RET_INFO);
    int stCaseBh = Thunk.enterForCaseReturn(f, bh);
    check("enterForCaseReturn-blackhole-declines", stCaseBh == Abi.ENTER && f.r[0] == bh,
        "st=" + stCaseBh);
    int depth = f.stackDepthRefs();
    int stForce = Thunk.forceDirect(f, chain3Con, RET_INFO, depth);
    if (Boolean.getBoolean("ghcjvm.fastRuntime")) {
      check("forceDirect-chain3-fast", stForce == Integer.MIN_VALUE && f.r[0] == con,
          "st=" + stForce + " r0=" + f.r[0]);
    } else {
      check("forceDirect-chain3-default", stForce == Abi.ENTER && f.r[0] == chain3Con,
          "st=" + stForce);
      f.popFrame(RET_INFO);
    }

    Thunk chain2Pap = makeRawChain(2, pap);
    f.pushInfo(RET_INFO);
    int depth2 = f.stackDepthRefs();
    int stApply = Thunk.forceForApplyDirect(f, chain2Pap, RET_INFO, depth2);
    if (Boolean.getBoolean("ghcjvm.fastRuntime")) {
      check("forceForApplyDirect-chain2-fast", stApply == Integer.MIN_VALUE && f.r[0] == pap,
          "st=" + stApply + " r0=" + f.r[0]);
    } else {
      check("forceForApplyDirect-chain2-default", stApply == Abi.ENTER, "st=" + stApply);
    }
    f.popFrame(RET_INFO);

    // 9. Selector post-settle zero-frame enter + inline forceDirect / enterForCaseReturn
    Thunk tupleThunk = new Thunk(THUNK_INFO);
    Thunk.Selector selEnter = new Thunk.Selector(THUNK_INFO, tupleThunk, 1);
    Thunk.Selector selForce = new Thunk.Selector(THUNK_INFO, tupleThunk, 0);
    Con fieldA = new Con.W1(CON_INFO, 101L);
    Con fieldB = new Con.W1(CON_INFO, 202L);
    tupleThunk.publish(new Con.R2(PAIR_INFO, fieldA, fieldB));
    int depthBeforeSel = f.stackDepthRefs();
    int stSelEnter = selEnter.enter(f);
    check("selector-enter-shortens-zero-frame",
        stSelEnter == Abi.RETURN && f.r[0] == fieldB && f.stackDepthRefs() == depthBeforeSel,
        "st=" + stSelEnter + " r0=" + f.r[0] + " depth=" + f.stackDepthRefs());
    f.pushInfo(RET_INFO);
    int selDepth = f.stackDepthRefs();
    int stSelForce = Thunk.forceDirect(f, selForce, RET_INFO, selDepth);
    if (Boolean.getBoolean("ghcjvm.fastRuntime")) {
      check("selector-forceDirect-shortens-inline",
          stSelForce == Integer.MIN_VALUE && f.r[0] == fieldA && f.stackDepthRefs() == selDepth - 1,
          "st=" + stSelForce + " r0=" + f.r[0]);
    } else {
      f.popFrame(RET_INFO);
    }

    // 10. forceDirect across the 64-slot INITIAL_STACK boundary keeps expectedReturnInfo intact
    if (Boolean.getBoolean("ghcjvm.fastRuntime")) {
      Fiber segFiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
      segFiber.reserve(0, Abi.INITIAL_STACK);
      for (int i = 0; i < Abi.INITIAL_STACK - 1; i++) {
        segFiber.pushInfo(RET_INFO);
      }
      segFiber.pushInfo(RET_INFO);
      int boundaryDepth = segFiber.stackDepthRefs();
      Code evalConCode = new Code() {
        final Info self = Info.thunk(this, 0, "w33o-boundary-thunk");
        @Override
        public int run(int label, Fiber fb) {
          fb.r[0] = fieldA;
          return Abi.RETURN;
        }
        @Override
        public Info info(int label) {
          return self;
        }
      };
      Thunk boundaryThunk = new Thunk(evalConCode.info(0));
      int stBoundary = Thunk.forceDirect(segFiber, boundaryThunk, RET_INFO, boundaryDepth);
      check("forceDirect-64slot-boundary-inline",
          stBoundary == Integer.MIN_VALUE
              && segFiber.r[0] == fieldA
              && segFiber.stackDepthRefs() == boundaryDepth - 1,
          "st=" + stBoundary + " depth=" + segFiber.stackDepthRefs());
    }

    System.out.println("PASS Wave33OThunkUnwrapAndPublishFastCheck (" + passed + " checks)");
  }
}
