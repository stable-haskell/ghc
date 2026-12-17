// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * W308 triad: StackBankPool scrub/aliasing, StackClone bounds/independence,
 * StackCapture slice, ShadowEvalContext stale memo, UnboxedRet lanes.
 * Run: java -cp <rts-classes>:<test-classes> ghcjvm.rts.StackCloneShadowW308Check
 */
public final class StackCloneShadowW308Check {
  private static int failures;

  private static void check(String name, boolean ok, Object detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + " :: " + detail);
    if (!ok) failures++;
  }

  private static Fiber fiber() {
    Fiber f = new Fiber(10_000, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static void push(Fiber f, Info info, long[] words, Object... refs) {
    if (!f.reserve(words.length, refs.length + 1)) throw new AssertionError("reserve");
    for (long w : words) f.pushW(w);
    for (Object r : refs) f.pushR(r);
    f.pushInfo(info);
  }

  private static final class Nop extends Code {
    final Info self;
    Nop(String name, int ws, int rs) {
      self = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, ws, rs);
    }
    @Override public int run(int label, Fiber f) { return f.fault("nop"); }
    @Override public Info info(int label) { return self; }
  }

  private static final class Block extends Code {
    final Info self = Info.thunk(this, 0, "w308.thunk");
    @Override public int run(int label, Fiber f) { return Abi.RETURN; }
    @Override public Info info(int label) { return self; }
  }

  public static void main(String[] a) throws Exception {
    // regression: negative liveRhw must fail closed (full scrub), not retain all
    {
      StackBankPool pool = new StackBankPool();
      Object[] rs = new Object[Fiber.INITIAL_BANK_SLOTS];
      java.util.Arrays.fill(rs, new Object());
      boolean rel = pool.release(new long[Fiber.INITIAL_BANK_SLOTS], rs, -1);
      var hit = pool.acquire();
      boolean allNull = hit != null;
      if (hit != null) for (Object o : hit.rs()) allNull &= (o == null);
      check("reg-neg-rhw-failclosed-scrub", rel && allNull, "stale retained");
    }
    // regression: double-release of same pair must not alias into two checkouts
    {
      StackBankPool pool = new StackBankPool();
      long[] ws = new long[Fiber.INITIAL_BANK_SLOTS];
      Object[] rs = new Object[Fiber.INITIAL_BANK_SLOTS];
      boolean first = pool.release(ws, rs, 0);
      boolean second = pool.release(ws, rs, 0);
      var h1 = pool.acquire();
      var h2 = pool.acquire();
      check("reg-pool-double-release-no-alias",
          first && !second && h1 != null && h2 == null,
          "first=" + first + " second=" + second + " h2=" + h2);
    }
    // regression: shadow memo must not serve stale identity after publish
    {
      Block b = new Block();
      Thunk t = new Thunk(b.self);
      ShadowEvalContext ctx = new ShadowEvalContext(308L);
      Object before = ctx.resolveShadow(t);
      Fiber owner = new Fiber(Abi.DEFAULT_FUEL, 1_000_000, false);
      boolean claimed = t.tryClaimUnevaluated(owner);
      Object payload = new Object();
      if (claimed) t.publish(payload);
      Object after = ctx.resolveShadow(t);
      check("reg-shadow-no-stale-memo",
          claimed && before == t && after == payload && t.stateAcquire() == Thunk.INDIRECTION,
          "before=" + before + " after=" + after);
    }
    // regression: clone segment slice bounds fail with segment diagnostic
    {
      Fiber f = fiber();
      push(f, ApplyFrame.ref(), new long[0], new Object());
      var snap = StackClone.snapshot(f);
      String msg = "";
      try { snap.segment(-1); } catch (IndexOutOfBoundsException e) { msg = e.getMessage(); }
      String msg2 = "";
      try { snap.segment(snap.segmentCount()); } catch (IndexOutOfBoundsException e) { msg2 = e.getMessage(); }
      check("reg-clone-segment-bounds",
          msg != null && msg.contains("segment") && msg2 != null && msg2.contains("segment"),
          msg + " / " + msg2);
    }
    // positive: bounded scrub contract preserved ([0,liveRhw) only)
    {
      StackBankPool pool = new StackBankPool();
      Object[] rs = new Object[Fiber.INITIAL_BANK_SLOTS];
      Object keep = new Object();
      rs[0] = new Object(); rs[10] = keep;
      pool.release(new long[Fiber.INITIAL_BANK_SLOTS], rs, 3);
      var hit = pool.acquire();
      check("pos-pool-bounded-scrub-kept",
          hit != null && hit.rs()[0] == null && hit.rs()[10] == keep, "bounded changed");
    }
    // positive: clone deep independence from live stack + accessor copies
    {
      Fiber f = fiber();
      Object payload = new Object();
      Nop frame = new Nop("w308-clone", 1, 1);
      push(f, frame.self, new long[] {77L}, payload);
      var snap = StackClone.snapshot(f);
      // mutate live stack after capture
      f.popRefFrame(); f.popW();
      push(f, frame.self, new long[] {99L}, new Object());
      Object[] refsCopy = snap.segment(0).refs();
      refsCopy[0] = null;
      long[] wordsCopy = snap.segment(0).words();
      wordsCopy[0] = -1L;
      var fr = snap.framesTopFirst().get(0);
      Object[] frRefs = fr.refs(); frRefs[0] = null;
      long[] frWords = fr.words(); frWords[0] = -1L;
      check("pos-clone-deep-independence",
          snap.segment(0).refs()[1] == payload && snap.segment(0).words()[0] == 77L
              && fr.refs()[0] == payload && fr.words()[0] == 77L
              && java.util.Arrays.asList(snap.segment(0).refs()).contains(payload),
          "refs0=" + snap.segment(0).refs()[0] + " w0=" + snap.segment(0).words()[0]);
    }
    // positive: capture slice extents + negative no-prompt refusal
    {
      PromptTag tag = PromptTag.fresh();
      Fiber f = fiber();
      push(f, PromptFrame.frame(), new long[0], tag);
      push(f, ApplyFrame.ref(), new long[0], new Object());
      var seg = StackCapture.topSegmentAbove(f, tag);
      check("pos-capture-slice", seg.words() == 0 && seg.refs() == 2 && seg.frames() == 1, seg);
      Fiber g = new Fiber(10_000, 1 << 20, true);
      Nop plain = new Nop("w308-plain", 0, 1);
      push(g, plain.self, new long[0], new Object());
      String msg = "";
      try { StackCapture.topSegmentAbove(g, tag); }
      catch (IllegalArgumentException e) { msg = e.getMessage(); }
      check("neg-capture-no-prompt", "no matching prompt".equals(msg), msg);
    }
    // positive: shadow unevaluated memo + discard (pinned identity contract)
    {
      Block b = new Block();
      Thunk t = new Thunk(b.self);
      ShadowEvalContext ctx = new ShadowEvalContext(309L);
      Object r1 = ctx.resolveShadow(t);
      check("pos-shadow-uneval-memo",
          r1 == t && ctx.resolveShadow(t) == t && ctx.memoSize() == 1
              && t.stateAcquire() == Thunk.UNEVALUATED, "memo=" + ctx.memoSize());
      ctx.discard();
      check("pos-shadow-discard", ctx.memoSize() == 0, "memo=" + ctx.memoSize());
    }
    // negative: full pool decline leaves caller arrays untouched
    {
      StackBankPool pool = new StackBankPool();
      for (int i = 0; i < 9; i++) {
        pool.release(new long[Fiber.INITIAL_BANK_SLOTS], new Object[Fiber.INITIAL_BANK_SLOTS], 0);
      }
      Object[] rs = new Object[Fiber.INITIAL_BANK_SLOTS];
      rs[0] = "keep";
      boolean declined = !pool.release(new long[Fiber.INITIAL_BANK_SLOTS], rs, 1);
      check("neg-pool-full-untouched", declined && "keep".equals(rs[0]), "rs0=" + rs[0]);
    }
    // negative: clone budget + null owner fail closed typed
    {
      Fiber f = fiber();
      push(f, ApplyFrame.ref(), new long[0], new Object());
      String reason = "";
      try { StackClone.snapshot(f, 0); }
      catch (StackClone.CloneFailedException e) { reason = e.reason().name(); }
      String nullReason = "";
      try { StackClone.snapshot(null); }
      catch (StackClone.CloneFailedException e) { nullReason = e.reason().name(); }
      check("neg-clone-budget-and-null",
          "ALLOC_FAILED".equals(reason) && "CORRUPT_EXTENT".equals(nullReason),
          reason + "/" + nullReason);
    }
    // positive: UnboxedRet lanes stay in their own carrier (no cross-lane bleed)
    {
      Object r = new Object();
      UnboxedRet.RetWR ra = new UnboxedRet.RetWR(7L, r);
      UnboxedRet.RetRW rb = new UnboxedRet.RetRW(r, 9L);
      UnboxedRet.RetWRR rc = new UnboxedRet.RetWRR(1L, r, null);
      check("pos-unboxedret-lanes",
          ra.w0 == 7L && ra.r0 == r && rb.r0 == r && rb.w0 == 9L && rc.w0 == 1L && rc.r1 == null,
          "lane mismatch");
    }
    // regression: stash publication must never serve a foreign pair. Each
    // thread repeatedly releases then acquires its own marked pair; its
    // stash is empty at every release (the previous acquire took its own
    // pair back), so post-fix every acquire returns its own pair by
    // identity. The pre-fix multi-store pairing could splice one thread's
    // identity onto another's cell and serve the foreign pair (or null).
    {
      StackBankPool pool = new StackBankPool();
      int nThreads = 8;
      int iters = 2000;
      java.util.concurrent.CyclicBarrier gate = new java.util.concurrent.CyclicBarrier(nThreads);
      boolean[] good = new boolean[nThreads];
      Thread[] ts = new Thread[nThreads];
      for (int ti = 0; ti < nThreads; ti++) {
        int id = ti;
        ts[ti] = new Thread(() -> {
          boolean ok = true;
          try {
            gate.await();
            for (int i = 0; i < iters && ok; i++) {
              long[] ws = new long[Fiber.INITIAL_BANK_SLOTS];
              Object[] rs = new Object[Fiber.INITIAL_BANK_SLOTS];
              ws[0] = id + 1L;
              ok = pool.release(ws, rs, 0);
              StackBankPool.BankPair back = ok ? pool.acquire() : null;
              ok = ok && back != null && back.ws() == ws && back.rs() == rs && back.ws()[0] == id + 1L;
              if (back != null && back.ws() != ws) pool.release(back.ws(), back.rs(), 0);
            }
          } catch (Exception e) {
            ok = false;
          }
          good[id] = ok;
        });
      }
      for (Thread th : ts) th.start();
      for (Thread th : ts) th.join(10_000);
      boolean allGood = true;
      boolean allDone = true;
      for (int i = 0; i < nThreads; i++) { allGood &= good[i]; allDone &= !ts[i].isAlive(); }
      check("reg-stash-publication-ownership", allDone && allGood, "foreign pair served");
    }
    // positive: ownership switches re-seed cleanly; each thread gets its
    // own pair back after the other thread used the cache in between.
    {
      StackBankPool pool = new StackBankPool();
      long[] ws = new long[Fiber.INITIAL_BANK_SLOTS];
      Object[] rs = new Object[Fiber.INITIAL_BANK_SLOTS];
      boolean mainRel = pool.release(ws, rs, 0);
      boolean[] seen = {false};
      Thread t = new Thread(() -> {
        long[] tws = new long[Fiber.INITIAL_BANK_SLOTS];
        Object[] trs = new Object[Fiber.INITIAL_BANK_SLOTS];
        StackBankPool.BankPair back = pool.release(tws, trs, 0) ? pool.acquire() : null;
        seen[0] = back != null && back.ws() == tws && back.rs() == trs;
      });
      t.start();
      t.join(10_000);
      StackBankPool.BankPair back = pool.acquire();
      check("pos-stash-reseed-own-pair",
          mainRel && seen[0] && !t.isAlive() && back != null && back.ws() == ws && back.rs() == rs,
          "re-seed lost own pair");
    }
    // negative: a foreign thread is never served this thread's stashed
    // pair (its own stash and the shared stack are both empty), and the
    // owner's pair stays put for its owner.
    {
      StackBankPool pool = new StackBankPool();
      long[] ws = new long[Fiber.INITIAL_BANK_SLOTS];
      Object[] rs = new Object[Fiber.INITIAL_BANK_SLOTS];
      boolean rel = pool.release(ws, rs, 0);
      boolean[] gotNull = {false};
      Thread t = new Thread(() -> { gotNull[0] = pool.acquire() == null; });
      t.start();
      t.join(10_000);
      StackBankPool.BankPair back = pool.acquire();
      check("neg-stash-foreign-never-served",
          rel && gotNull[0] && !t.isAlive() && back != null && back.ws() == ws
              && back.rs() == rs && pool.pooledPairs() == 0,
          "foreign thread served owner's pair");
    }
    if (failures != 0) { System.out.println("w308-check FAIL " + failures); System.exit(1); }
    System.out.println("w308-check PASS");
  }
}
