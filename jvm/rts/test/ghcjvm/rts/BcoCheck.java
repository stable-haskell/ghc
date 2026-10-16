// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Focused pins for the REAL first BCO dialect ({@link Bco}, {@link BcoOps}):
 * PARTIAL DIALECT everywhere — exactly the two-op program ({@code PUSH_G 0;
 * ENTER} over one ptr-table entry, empty literals, arity 0, copied {@code
 * Word64[0]}); no general-BCO claim.
 *
 * <p>Legs: the dialect refusal matrix (every non-dialect shape refuses with
 * a naming message, without entering); alias preservation (instr/literal/ptr
 * identity through {@code newBCO}, bitmap copied not aliased); AP_UPD Info
 * exactness (identity plus tag/lanes/formal via the existing {@code
 * blockWithFormal}); entry selection ({@code r0} is the selected ptr, {@code
 * ENTER} status); and update/black-hole/unwind DELEGATION (the EXISTING
 * {@link Thunk}, {@link ThunkUpdate}, and dispatcher machinery receives the
 * thunk — nothing here simulates it).
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.BcoCheck}. Prints one deterministic summary line.
 */
public final class BcoCheck {
  private BcoCheck() {}

  private static int checks;
  private static final long SENTINEL = 0x123456789abcdef0L;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("BcoCheck: " + name);
    }
    checks++;
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  /** The six instruction bytes {@code 0b 00 00 00 3a 00} (Word16 [11,0,58]). */
  private static ByteArray dialectInstrs() {
    ByteArray a = new ByteArray(6);
    byte[] program = new byte[] {11, 0, 0, 0, 58, 0};
    for (int i = 0; i < program.length; i++) {
      a.writeInt8(i, program[i]);
    }
    return a;
  }

  private static ByteArray emptyLits() {
    return new ByteArray(0);
  }

  /** A boxed Int 42 (legacy DataCon descriptor; ENTER returns it as a value). */
  private static Con boxed42() {
    Info info = Info.constructor("ghc-bco-probe-I", 1, new byte[] {Abi.REP_INT});
    return Con.make(info, new long[] {42L}, new Object[0]);
  }

  private static HsArray ptrsOf(Object value) {
    HsArray t = new HsArray(1);
    t.write(0, value);
    return t;
  }

  /** The 8 zero bitmap bytes (copied to {@code Word64[0]} at construction). */
  private static ByteArray zeroBitmap() {
    return new ByteArray(8);
  }

  /** Admit one dialect BCO, asserting the positive contract. */
  private static Bco admit(String name) {
    Fiber f = fiber();
    f.w[0] = SENTINEL;
    f.r[1] = new Object();
    ByteArray instrs = dialectInstrs();
    ByteArray lits = emptyLits();
    HsArray ptrs = ptrsOf(boxed42());
    ByteArray bitmap = zeroBitmap();
    int status = BcoOps.newBCO(f, instrs, lits, ptrs, 0L, bitmap);
    check(name + " status", status == Abi.RETURN);
    check(name + " payload is Bco", f.r[0] instanceof Bco);
    Bco bco = (Bco) f.r[0];
    check(name + " instrs aliased", bco.instrs() == instrs);
    check(name + " literals aliased", bco.literals() == lits);
    check(name + " ptrs aliased", bco.ptrs() == ptrs);
    check(name + " arity", bco.arity() == 0L);
    check(name + " recheck clean", bco.recheck() == null);
    check(name + " stale cleared", f.r[1] == null);
    check(name + " w0 untouched", f.w[0] == SENTINEL);
    check(name + " stack untouched",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    return bco;
  }

  private static void expectNewBcoRefused(String name, Object instr, Object lits, Object ptrs,
      long arity, Object bitmap, String needle) {
    Fiber f = fiber();
    f.w[0] = SENTINEL;
    Object sentinel = new Object();
    f.r[0] = sentinel;
    int status = BcoOps.newBCO(f, instr, lits, ptrs, arity, bitmap);
    check(name + " status", status == Abi.FAULT);
    check(name + " needle",
        f.faultMessage() != null && f.faultMessage().contains("REFUSED")
            && f.faultMessage().contains("newBCO#")
            && f.faultMessage().contains(needle));
    check(name + " r0 preserved", f.r[0] == sentinel);
    check(name + " w0 preserved", f.w[0] == SENTINEL);
    check(name + " stack untouched",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
  }

  private static void refusalMatrix() {
    // Carrier-type gates (no defensive reshape, no checkcast): each REFUSEs.
    expectNewBcoRefused("null-instrs", null, emptyLits(), ptrsOf(boxed42()), 0L, zeroBitmap(),
        "instrs");
    expectNewBcoRefused("text-instrs", "0b0000003a00", emptyLits(), ptrsOf(boxed42()), 0L,
        zeroBitmap(), "instrs");
    expectNewBcoRefused("null-lits", dialectInstrs(), null, ptrsOf(boxed42()), 0L, zeroBitmap(),
        "literals");
    expectNewBcoRefused("null-ptrs", dialectInstrs(), emptyLits(), null, 0L, zeroBitmap(), "ptrs");
    expectNewBcoRefused("bytes-ptrs", dialectInstrs(), emptyLits(), new ByteArray(8), 0L,
        zeroBitmap(), "ptrs");
    expectNewBcoRefused("null-bitmap", dialectInstrs(), emptyLits(), ptrsOf(boxed42()), 0L, null,
        "bitmap");
    // Instruction shapes: length, opcodes, and the no-count-prefix rule.
    ByteArray shortInstrs = new ByteArray(4);
    shortInstrs.writeInt8(0, (byte) 11);
    shortInstrs.writeInt8(3, (byte) 58);
    expectNewBcoRefused("short-instrs", shortInstrs, emptyLits(), ptrsOf(boxed42()), 0L,
        zeroBitmap(), "length 4");
    ByteArray emptyInstrs = new ByteArray(0);
    expectNewBcoRefused("empty-instrs", emptyInstrs, emptyLits(), ptrsOf(boxed42()), 0L,
        zeroBitmap(), "length 0");
    ByteArray counted = new ByteArray(8);
    byte[] prefix = new byte[] {3, 0, 11, 0, 0, 0, 58, 0};
    for (int i = 0; i < prefix.length; i++) {
      counted.writeInt8(i, prefix[i]);
    }
    expectNewBcoRefused("count-prefix-instrs", counted, emptyLits(), ptrsOf(boxed42()), 0L,
        zeroBitmap(), "no count prefix");
    ByteArray otherOp = dialectInstrs();
    otherOp.writeInt8(0, (byte) 12);
    expectNewBcoRefused("other-opcode", otherOp, emptyLits(), ptrsOf(boxed42()), 0L, zeroBitmap(),
        "PUSH_G");
    ByteArray otherArg = dialectInstrs();
    otherArg.writeInt8(2, (byte) 1);
    expectNewBcoRefused("other-index", otherArg, emptyLits(), ptrsOf(boxed42()), 0L, zeroBitmap(),
        "Word16 [11,0,58]");
    ByteArray noEnter = dialectInstrs();
    noEnter.writeInt8(4, (byte) 60);
    expectNewBcoRefused("no-enter", noEnter, emptyLits(), ptrsOf(boxed42()), 0L, zeroBitmap(),
        "ENTER");
    ByteArray flagBits = dialectInstrs();
    flagBits.writeInt8(1, (byte) 0x80);
    expectNewBcoRefused("flag-bits", flagBits, emptyLits(), ptrsOf(boxed42()), 0L, zeroBitmap(),
        "Word16 [11,0,58]");
    // Literal, ptr-table, arity, and bitmap shapes.
    ByteArray oneLit = new ByteArray(1);
    expectNewBcoRefused("nonempty-lits", dialectInstrs(), oneLit, ptrsOf(boxed42()), 0L,
        zeroBitmap(), "literals length 1");
    expectNewBcoRefused("empty-ptrs", dialectInstrs(), emptyLits(), new HsArray(0), 0L,
        zeroBitmap(), "ptrs length 0");
    HsArray two = new HsArray(2);
    two.write(0, boxed42());
    two.write(1, boxed42());
    expectNewBcoRefused("two-ptrs", dialectInstrs(), emptyLits(), two, 0L, zeroBitmap(),
        "ptrs length 2");
    expectNewBcoRefused("null-ptr", dialectInstrs(), emptyLits(), new HsArray(1), 0L,
        zeroBitmap(), "ptrs[0] is null");
    expectNewBcoRefused("arity-1", dialectInstrs(), emptyLits(), ptrsOf(boxed42()), 1L,
        zeroBitmap(), "arity 1");
    expectNewBcoRefused("arity-neg", dialectInstrs(), emptyLits(), ptrsOf(boxed42()), -1L,
        zeroBitmap(), "arity -1");
    expectNewBcoRefused("short-bitmap", dialectInstrs(), emptyLits(), ptrsOf(boxed42()), 0L,
        new ByteArray(7), "bitmap length 7");
    expectNewBcoRefused("empty-bitmap", dialectInstrs(), emptyLits(), ptrsOf(boxed42()), 0L,
        new ByteArray(0), "bitmap length 0");
    ByteArray dirtyBitmap = new ByteArray(8);
    dirtyBitmap.writeInt8(0, (byte) 1);
    expectNewBcoRefused("nonzero-bitmap", dialectInstrs(), emptyLits(), ptrsOf(boxed42()), 0L,
        dirtyBitmap, "nonzero bitmap");
    ByteArray highDirty = new ByteArray(8);
    highDirty.writeInt8(7, (byte) 0x80);
    expectNewBcoRefused("high-bitmap", dialectInstrs(), emptyLits(), ptrsOf(boxed42()), 0L,
        highDirty, "nonzero bitmap");
    // Null fiber fails fast (HeapClosureOps status-entry pattern).
    try {
      BcoOps.newBCO(null, dialectInstrs(), emptyLits(), ptrsOf(boxed42()), 0L, zeroBitmap());
      throw new AssertionError("BcoCheck: null fiber admitted by newBCO");
    } catch (NullPointerException expected) {
      checks++;
    }
    try {
      BcoOps.mkApUpd0(null, admit("pre-null-fiber"));
      throw new AssertionError("BcoCheck: null fiber admitted by mkApUpd0");
    } catch (NullPointerException expected) {
      checks++;
    }
  }

  private static void aliasPreservation() {
    Bco bco = admit("alias-admit");
    check("bitmap value", bco.bitmap().length == 1 && bco.bitmap()[0] == 0L);
    check("bitmap copies distinct", bco.bitmap() != bco.bitmap());
    // Post-hoc mutation of the bitmap input cannot reach the copied words.
    ByteArray bitmap = zeroBitmap();
    Fiber f = fiber();
    int status = BcoOps.newBCO(
        f, dialectInstrs(), emptyLits(), ptrsOf(boxed42()), 0L, bitmap);
    check("copy-admit status", status == Abi.RETURN);
    Bco copied = (Bco) f.r[0];
    bitmap.writeInt8(0, (byte) 0x7f);
    bitmap.writeInt8(7, (byte) 0x7f);
    check("bitmap copied not aliased", copied.bitmap()[0] == 0L && copied.recheck() == null);
    // The carrier constructor copies its bitmap argument too.
    long[] words = new long[] {0L};
    Bco direct = new Bco(dialectInstrs(), emptyLits(), ptrsOf(boxed42()), 0L, words);
    words[0] = 9L;
    check("ctor copies bitmap", direct.bitmap()[0] == 0L);
    // The carrier constructor is itself a dialect gate (loud, not silent).
    try {
      new Bco(new ByteArray(4), emptyLits(), ptrsOf(boxed42()), 0L, new long[] {0L});
      throw new AssertionError("BcoCheck: short instrs admitted by Bco()");
    } catch (IllegalArgumentException expected) {
      check("ctor refuses instrs", expected.getMessage().contains("partial dialect"));
    }
    try {
      new Bco(dialectInstrs(), emptyLits(), ptrsOf(boxed42()), 0L, new long[] {1L});
      throw new AssertionError("BcoCheck: dirty bitmap admitted by Bco()");
    } catch (IllegalArgumentException expected) {
      check("ctor refuses bitmap", expected.getMessage().contains("Word64[0]"));
    }
    check("admitted bco clean", bco.recheck() == null);
  }

  private static Thunk wrap(String name, Bco bco) {
    Fiber f = fiber();
    f.w[0] = SENTINEL;
    f.r[1] = new Object();
    int status = BcoOps.mkApUpd0(f, bco);
    check(name + " status", status == Abi.RETURN);
    check(name + " payload is Thunk", f.r[0] instanceof Thunk);
    Thunk ap = (Thunk) f.r[0];
    check(name + " starts unevaluated", ap.stateAcquire() == Thunk.UNEVALUATED);
    check(name + " info identity", ap.info == BcoOps.ap0Info());
    check(name + " info kind", ap.info.kind == Abi.THUNK);
    check(name + " info tag", ap.info.tag == 0);
    check(name + " info lanes", ap.info.wordArgs == 0 && ap.info.refArgs == 1);
    check(name + " info formal", ap.info.formalArity == 0);
    check(name + " info slots", ap.info.wordSlots == 0 && ap.info.refSlots == 0);
    check(name + " info code", ap.info.code != null);
    check(name + " info name", ap.info.name.contains("bco-ap0"));
    check(name + " env words", ap.words().length == 0);
    check(name + " env refs", ap.refs().length == 1 && ap.refs()[0] == bco);
    check(name + " stale cleared", f.r[1] == null);
    check(name + " w0 untouched", f.w[0] == SENTINEL);
    check(name + " stack untouched",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    return ap;
  }

  private static void mkApUpd0Refusals(Bco bco) {
    Object[] bad = new Object[] {null, new Object(), "bco", boxed42(), new Thunk(
        Info.thunk(new Code() {
          @Override
          public int run(int label, Fiber f) {
            throw new AssertionError("BcoCheck: foreign thunk entered");
          }

          @Override
          public Info info(int label) {
            throw new AssertionError("BcoCheck: foreign thunk info read");
          }
        }, 0, "bco-foreign-thunk"))};
    for (int i = 0; i < bad.length; i++) {
      Fiber f = fiber();
      f.w[0] = SENTINEL;
      Object sentinel = new Object();
      f.r[0] = sentinel;
      int status = BcoOps.mkApUpd0(f, bad[i]);
      check("non-bco-" + i + " status", status == Abi.FAULT);
      check("non-bco-" + i + " needle",
          f.faultMessage() != null && f.faultMessage().contains("REFUSED")
              && f.faultMessage().contains("mkApUpd0#"));
      check("non-bco-" + i + " r0 preserved", f.r[0] == sentinel);
      check("non-bco-" + i + " w0 preserved", f.w[0] == SENTINEL);
    }
    // Drift after admission refuses at wrap time (live recheck at entry).
    Bco shrink = admit("drift-shrunk");
    shrink.ptrs().shrink(0);
    Fiber f = fiber();
    check("shrunk-ptrs status", BcoOps.mkApUpd0(f, shrink) == Abi.FAULT
        && f.faultMessage().contains("mkApUpd0#")
        && f.faultMessage().contains("ptrs length 0"));
    Bco nulled = admit("drift-nulled");
    nulled.ptrs().write(0, null);
    Fiber g = fiber();
    check("nulled-ptr status", BcoOps.mkApUpd0(g, nulled) == Abi.FAULT
        && g.faultMessage().contains("ptrs[0] is null"));
    Bco patched = admit("drift-patched");
    patched.instrs().writeInt8(0, (byte) 2);
    Fiber h = fiber();
    check("patched-instrs status", BcoOps.mkApUpd0(h, patched) == Abi.FAULT
        && h.faultMessage().contains("Word16 [11,0,58]"));
    check("clean bco still wraps", BcoOps.mkApUpd0(fiber(), bco) == Abi.RETURN);
  }

  private static void entrySelection() {
    // Existing claim path: pushes the UPDATE frame, installs the BCO env.
    Bco bco = admit("entry-admit");
    Thunk ap = wrap("entry-wrap", bco);
    Object selected = bco.ptrs().read(0);
    Fiber f = fiber();
    f.pushInfo(Stop.frame(0, 1));
    int wordsBefore = f.stackDepthWords();
    int refsBefore = f.stackDepthRefs();
    f.r[0] = ap;
    int claimed = ap.enter(f);
    check("claim status", claimed == Abi.CONTINUE);
    check("claim blackholes", ap.stateAcquire() == Thunk.BLACKHOLE);
    check("claim installs ap0", f.next == BcoOps.ap0Info());
    check("claim installs env", f.r[0] == ap.refs()[0]);
    check("claim pushes update", f.stackDepthWords() == wordsBefore
        && f.stackDepthRefs() == refsBefore + 2);
    // Bounded entry: the AP_UPD block selects ptr 0 into r0 and ENTERs.
    int entered = f.next.code.run(f.next.label, f);
    check("entry status", entered == Abi.ENTER);
    check("entry selects ptr", f.r[0] == selected);
  }

  private static void updateDelegation() {
    // Full existing update path: claim, ENTER the value, publish, DONE.
    Bco bco = admit("update-admit");
    Object selected = bco.ptrs().read(0);
    Thunk ap = wrap("update-wrap", bco);
    Fiber f = fiber();
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = ap;
    check("update claim", ap.enter(f) == Abi.CONTINUE);
    int done = Dispatcher.run(f);
    check("update done", done == Abi.DONE);
    check("update delivers value", f.r[0] == selected);
    check("update publishes", ap.stateAcquire() == Thunk.INDIRECTION
        && ap.payload() == selected);
    check("update drains stacks",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    // A second force shares the indirection without re-running the body.
    Fiber g = fiber();
    g.pushInfo(Stop.frame(0, 1));
    g.r[0] = ap;
    check("second force shares", ap.enter(g) == Abi.RETURN && g.r[0] == selected);
    check("second force published", ap.stateAcquire() == Thunk.INDIRECTION);
  }

  private static void blackholeDelegation() {
    // Existing black-hole path: a second fiber parks; publish wakes it.
    Bco bco = admit("bh-admit");
    Thunk ap = wrap("bh-wrap", bco);
    Fiber owner = fiber();
    owner.pushInfo(Stop.frame(0, 1));
    owner.r[0] = ap;
    check("bh claim", ap.enter(owner) == Abi.CONTINUE
        && ap.stateAcquire() == Thunk.BLACKHOLE);
    Fiber waiter = fiber();
    waiter.pushInfo(Stop.frame(0, 1));
    waiter.r[0] = ap;
    check("bh parks", ap.enter(waiter) == Abi.BLOCK);
    check("bh waiter blocked", waiter.state == FiberState.BLOCKED
        && waiter.blockedOn == ap);
    check("bh still claimed", ap.stateAcquire() == Thunk.BLACKHOLE);
    Object selected = bco.ptrs().read(0);
    ap.publish(selected);
    check("bh publish wakes", waiter.state == FiberState.READY
        && waiter.blockedOn == null && waiter.waitToken == null);
    check("bh published", ap.stateAcquire() == Thunk.INDIRECTION
        && ap.payload() == selected);
    waiter.r[0] = ap;
    check("bh waiter shares", ap.enter(waiter) == Abi.RETURN
        && waiter.r[0] == selected);
    // Existing owner-death revert: BLACKHOLE back to UNEVALUATED, re-forced.
    Bco bco2 = admit("revert-admit");
    Thunk ap2 = wrap("revert-wrap", bco2);
    Fiber dead = fiber();
    dead.pushInfo(Stop.frame(0, 1));
    dead.r[0] = ap2;
    check("revert claim", ap2.enter(dead) == Abi.CONTINUE);
    ap2.revertBlackhole();
    check("revert unclaims", ap2.stateAcquire() == Thunk.UNEVALUATED);
    Fiber retry = fiber();
    retry.pushInfo(Stop.frame(0, 1));
    retry.r[0] = ap2;
    check("revert reclaims", ap2.enter(retry) == Abi.CONTINUE);
    check("revert runs", Dispatcher.run(retry) == Abi.DONE
        && retry.r[0] == bco2.ptrs().read(0)
        && ap2.stateAcquire() == Thunk.INDIRECTION);
  }

  private static void unwindDelegation() {
    // Existing sync unwind: a RAISE through the UPDATE frame publishes a
    // re-raise closure into the AP thunk (W7-3); the body never re-runs.
    Bco bco = admit("unwind-admit");
    Thunk ap = wrap("unwind-wrap", bco);
    Fiber f = fiber();
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = ap;
    check("unwind claim", ap.enter(f) == Abi.CONTINUE
        && ap.stateAcquire() == Thunk.BLACKHOLE);
    HsException failure = new HsException(HsException.USER, RtsExceptions.nonTermination());
    f.raised = failure;
    int unwound = ThunkUpdate.frame().code.unwind(f);
    check("unwind keeps raising", unwound == Abi.RAISE);
    check("unwind publishes raise", ap.stateAcquire() == Thunk.INDIRECTION);
    Fiber g = fiber();
    g.pushInfo(Stop.frame(0, 1));
    g.r[0] = ap;
    check("unwind reraises", ap.enter(g) == Abi.RAISE && g.raised == failure);
    check("unwind stays published", ap.stateAcquire() == Thunk.INDIRECTION);
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: BcoCheck");
    }
    Bco clean = admit("clean-admit");
    refusalMatrix();
    aliasPreservation();
    wrap("clean-wrap", clean);
    mkApUpd0Refusals(clean);
    entrySelection();
    updateDelegation();
    blackholeDelegation();
    unwindDelegation();
    System.out.println("bco-cases " + checks);
  }
}
