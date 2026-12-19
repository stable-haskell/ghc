// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * {@code MallocOps.invokeCheckedCUint8ByteArray} checks: the one pinned
 * {@code uint8*->uint8} checked-C shape rides a real guest {@link
 * ByteArray} carrier (actual object, non-empty logical payload, offset
 * exactly 0) through a synchronous unsafe-only downcall. The carrier is
 * pinned for the call alone (an existing pin is borrowed, never stolen;
 * an owned pin is released in a finally), no segment or address escapes
 * to the caller, and the {@code uint8} result zero-extends
 * ({@code 0xFF -> 255}, never {@code -1}).
 *
 * <p>Regression: before this door, {@code CheckedCompanion}'s grammar
 * refused {@code uint8*} outright ("unsupported parameter type"), so
 * the pinned shape had no legal route on any lane. The long[] value
 * lane and every safe lane still refuse it by name (a pin lifetime
 * cannot span a park or a worker queue; there is no safe door).
 *
 * <p>Refusals before provenance (signature text, offset, carrier type,
 * empty payload, frozen-unpinned) need no manifest and touch nothing:
 * no pin is taken and no byte changes. The positive cases call the
 * real pinned companion through the manifest named by {@code
 * GHC_JVM_TEST_C_INDEX}; the coordinator supplies the provisioned
 * library coordinates as system properties (no fixture identity is
 * hardcoded here):
 *
 * <pre>
 * -Dcheckedcbytearray.sha256=&lt;64 lowercase hex&gt;
 * -Dcheckedcbytearray.symbol=&lt;C identifier&gt;   (the uint8*-&gt;uint8 export)
 * </pre>
 *
 * <p>The three loan cases below validate the loan interval
 * deterministically through the same package-private primitive the
 * production manifest-bound read path calls ({@code
 * CheckedCompanion.loanByteArrayForCall}): a latch-blocked loan
 * body (read-only, like the real C {@code return arr[0]}) holds the
 * loan open while a racing alias shrink/resize/unpin is observed
 * {@code BLOCKED} on the pin monitor, a fresh pin's canonical owner
 * is observed native-touched from inside the body itself, and
 * frozen/empty carriers mutated after preflight refuse at the
 * loan-entry recheck with the body never invoked. No delay fixture,
 * no extra properties: the earlier sleep-and-delay-probe races
 * failed 3/16 on both JVMs because the delay properties were never
 * provisioned (the async caller died before taking any pin).
 *
 * <p>Each case prints one {@code checkedcbytearray <name> PASS|FAIL}
 * line; the run exits nonzero while any case fails.
 */
public final class CheckedCByteArrayCheck {
  private CheckedCByteArrayCheck() {}

  private static int passed = 0;
  private static int failed = 0;
  private static Scheduler s;

  private static final String SIG = "uint8*->uint8";
  private static final String DUMMY_SHA =
      "0000000000000000000000000000000000000000000000000000000000000000";
  private static final String SYMBOL = "checked_bytearray_probe";

  private interface Case {
    String run();
  }

  public interface Body {
    void run();
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: CheckedCByteArrayCheck");
    }
    s = new Scheduler(1);
    try {
      // Regression: the exact shape is admitted by the grammar and the
      // carrier reaches provenance (dummy digest refuses there, with no
      // pin taken and no byte changed); safe and long[] lanes refuse it.
      run("regression.grammar-admitted-no-pin-on-refusal", CheckedCByteArrayCheck::grammarAdmitted);
      run("regression.safe-lane-refuses-pointer", CheckedCByteArrayCheck::safeLaneRefuses);
      run("regression.long-lanes-refuse-pointer", CheckedCByteArrayCheck::longLanesRefuse);
      // Positives through the real pinned companion.
      run("positive.head-byte-sign-extremes", CheckedCByteArrayCheck::headSignExtremes);
      run("positive.already-pinned-borrowed", CheckedCByteArrayCheck::alreadyPinnedBorrowed);
      run("positive.frozen-pinned-carrier", CheckedCByteArrayCheck::frozenPinnedCarrier);
      run("positive.shrunk-nonempty-carrier", CheckedCByteArrayCheck::shrunkNonemptyCarrier);
      // Negatives: deterministic refusal before any downcall.
      run("negative.non-bytearray-carriers", CheckedCByteArrayCheck::nonByteArrayCarriers);
      run("negative.empty-payload", CheckedCByteArrayCheck::emptyPayload);
      run("negative.nonzero-offset", CheckedCByteArrayCheck::nonzeroOffset);
      run("negative.frozen-unpinned-carrier", CheckedCByteArrayCheck::frozenUnpinnedCarrier);
      run("negative.pointer-signature-spellings", CheckedCByteArrayCheck::pointerSpellings);
      run("negative.bad-sha-and-symbol", CheckedCByteArrayCheck::badShaAndSymbol);
      // Loan interval, deterministically via the production primitive.
      run("regression.pin-held-shrink-blocks", CheckedCByteArrayCheck::pinHeldShrinkBlocks);
      run(
          "regression.frozen-empty-recheck-after-preflight",
          CheckedCByteArrayCheck::frozenEmptyRecheckAfterPreflight);
      run("positive.fresh-pin-marked-during-call", CheckedCByteArrayCheck::freshPinMarked);
    } finally {
      SafeIoOps.detach(s);
      s.shutdown();
    }
    System.out.println(
        "checkedcbytearray-cases " + (passed + failed) + " passed=" + passed + " failed=" + failed);
    if (failed != 0) {
      System.exit(1);
    }
  }

  private static void run(String name, Case body) {
    try {
      String evidence = body.run();
      passed++;
      System.out.println("checkedcbytearray " + name + " PASS " + evidence);
    } catch (Throwable t) {
      failed++;
      System.out.println("checkedcbytearray " + name + " FAIL " + t);
    }
  }

  private static void require(boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError(detail);
    }
  }

  private static String expectRefused(String detail, Body body) {
    try {
      body.run();
    } catch (IllegalStateException refused) {
      require(
          refused.getMessage() != null && refused.getMessage().startsWith("REFUSED:"),
          detail + ": not a REFUSED refusal: " + refused.getMessage());
      return detail + " refused=" + refused.getMessage();
    }
    throw new AssertionError(detail + ": call was accepted");
  }

  private static ByteArray carrier(int... bytes) {
    ByteArray ba = new ByteArray(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      ba.writeInt8(i, (byte) bytes[i]);
    }
    return ba;
  }

  private static void requireHead(ByteArray ba, int expected) {
    require(
        Byte.toUnsignedInt(ba.readInt8(0)) == expected,
        "carrier head changed: expected "
            + expected
            + " got "
            + Byte.toUnsignedInt(ba.readInt8(0)));
  }

  private static String prop(String name) {
    String v = System.getProperty(name);
    require(v != null && !v.isEmpty(), "missing system property -D" + name);
    return v;
  }

  // ---- regression ---------------------------------------------------------

  private static String grammarAdmitted() {
    ByteArray ba = carrier(0x2A, 0x63);
    String evidence =
        expectRefused(
            "dummy-digest",
            () -> MallocOps.invokeCheckedCUint8ByteArray(DUMMY_SHA, SYMBOL, SIG, ba, 0L));
    require(
        !evidence.contains("unsupported parameter type 'uint8*'"),
        "grammar still refuses uint8*: " + evidence);
    require(
        !evidence.contains("requires exactly uint8*->uint8"),
        "exact shape refused: " + evidence);
    require(!ba.isPinned(), "provenance refusal took a pin");
    requireHead(ba, 0x2A);
    require(ba.length() == 2, "length changed on refusal: " + ba.length());
    return evidence + " head=42 unpinned=true";
  }

  private static String safeLaneRefuses() {
    Fiber f = s.newFiber(0);
    f.next = ContinueResume.frame();
    int rc = MallocOps.invokeCheckedCValueSafe(f, DUMMY_SHA, SYMBOL, SIG, new long[] {0L});
    require(rc == Abi.FAULT, "safe lane rc=" + rc + " fault=" + f.faultMessage());
    require(
        f.faultMessage() != null && f.faultMessage().contains("uint8* pointer shape"),
        "safe lane fault=" + f.faultMessage());
    require(f.state != FiberState.BLOCKED, "fiber parked on safe-lane refusal");
    return "safe refused fault=" + f.faultMessage();
  }

  private static String longLanesRefuse() {
    String a =
        expectRefused(
            "value-long-lane",
            () -> CheckedCompanion.invokeValue(DUMMY_SHA, SYMBOL, SIG, new long[] {0L}));
    String b =
        expectRefused(
            "void-long-lane",
            () -> CheckedCompanion.invoke(DUMMY_SHA, SYMBOL, SIG, new long[] {0L}));
    String c =
        expectRefused(
            "value-boundary-check",
            () -> CheckedCompanion.checkValueRequest(DUMMY_SHA, SYMBOL, SIG, new long[] {0L}));
    require(a.contains("uint8* pointer shape"), a);
    require(b.contains("uint8* pointer shape"), b);
    require(c.contains("uint8* pointer shape"), c);
    return a + " | " + b + " | " + c;
  }

  // ---- positives ------------------------------------------------------------

  private static long callReal(ByteArray ba) {
    return MallocOps.invokeCheckedCUint8ByteArray(
        prop("checkedcbytearray.sha256"), prop("checkedcbytearray.symbol"), SIG, ba, 0L);
  }

  private static String headSignExtremes() {
    int[] heads = {0xFF, 0x80, 0x00, 0x07};
    int[] tails = {0x00, 0x01, 0x7F, 0x63};
    StringBuilder evidence = new StringBuilder();
    for (int i = 0; i < heads.length; i++) {
      ByteArray ba = carrier(heads[i], tails[i]);
      long result = callReal(ba);
      require(
          result == heads[i],
          "head " + heads[i] + " (tail " + tails[i] + ") returned " + result);
      require(!ba.isPinned(), "owned pin not released after head " + heads[i]);
      requireHead(ba, heads[i]);
      require(ba.length() == 2, "length changed: " + ba.length());
      evidence.append("head=").append(heads[i]).append("->").append(result).append(' ');
    }
    return evidence.toString().trim();
  }

  private static String alreadyPinnedBorrowed() {
    ByteArray ba = carrier(0x5A, 0x11);
    ba.pin();
    require(ba.isPinned(), "precondition: carrier not pinned");
    long result = callReal(ba);
    require(result == 0x5A, "pinned head returned " + result);
    require(ba.isPinned(), "borrowed pin was stolen (unpinned by the call)");
    requireHead(ba, 0x5A);
    ba.unpin();
    require(!ba.isPinned(), "cleanup unpin failed");
    return "head=90 borrowedPinKept=true";
  }

  private static String frozenPinnedCarrier() {
    ByteArray ba = carrier(0xC3, 0x22);
    ba.pin();
    ByteArray frozen = ba.freeze();
    require(frozen.isFrozen() && frozen.isPinned(), "precondition: frozen+pinned");
    long result = callReal(frozen);
    require(result == 0xC3, "frozen pinned head returned " + result);
    require(frozen.isFrozen() && frozen.isPinned(), "frozen pinned state changed by call");
    requireHead(frozen, 0xC3);
    ba.unpin();
    return "head=195 frozenPinned=true";
  }

  private static String shrunkNonemptyCarrier() {
    ByteArray ba = carrier(0x2B, 0x33, 0x44, 0x55);
    ba.shrink(2);
    require(ba.length() == 2, "precondition length=" + ba.length());
    long result = callReal(ba);
    require(result == 0x2B, "shrunk head returned " + result);
    require(ba.length() == 2, "length changed by call: " + ba.length());
    require(!ba.isPinned(), "owned pin not released after shrunk call");
    requireHead(ba, 0x2B);
    return "head=43 shrunkLength=2";
  }

  // ---- negatives --------------------------------------------------------------

  private static String nonByteArrayCarriers() {
    ByteArray valid = carrier(0x01);
    String a =
        expectRefused(
            "null-carrier",
            () -> MallocOps.invokeCheckedCUint8ByteArray(DUMMY_SHA, SYMBOL, SIG, null, 0L));
    String b =
        expectRefused(
            "addr-carrier",
            () ->
                MallocOps.invokeCheckedCUint8ByteArray(
                    DUMMY_SHA, SYMBOL, SIG, Addr.nullAddr(), 0L));
    String c =
        expectRefused(
            "string-carrier",
            () -> MallocOps.invokeCheckedCUint8ByteArray(DUMMY_SHA, SYMBOL, SIG, "carrier", 0L));
    String d =
        expectRefused(
            "boxed-carrier",
            () -> MallocOps.invokeCheckedCUint8ByteArray(DUMMY_SHA, SYMBOL, SIG, 7L, 0L));
    require(!valid.isPinned(), "valid bystander pinned by refusals");
    return a + " | " + b + " | " + c + " | " + d;
  }

  private static String emptyPayload() {
    String a =
        expectRefused(
            "zero-capacity",
            () ->
                MallocOps.invokeCheckedCUint8ByteArray(
                    DUMMY_SHA, SYMBOL, SIG, new ByteArray(0), 0L));
    ByteArray shrunk = carrier(0x09, 0x09);
    shrunk.shrink(0);
    String b =
        expectRefused(
            "shrunk-to-zero",
            () -> MallocOps.invokeCheckedCUint8ByteArray(DUMMY_SHA, SYMBOL, SIG, shrunk, 0L));
    require(!shrunk.isPinned(), "shrunk-empty carrier pinned by refusal");
    return a + " | " + b;
  }

  private static String nonzeroOffset() {
    ByteArray ba = carrier(0x11, 0x22);
    String a =
        expectRefused(
            "offset-1",
            () -> MallocOps.invokeCheckedCUint8ByteArray(DUMMY_SHA, SYMBOL, SIG, ba, 1L));
    String b =
        expectRefused(
            "offset-neg",
            () -> MallocOps.invokeCheckedCUint8ByteArray(DUMMY_SHA, SYMBOL, SIG, ba, -1L));
    require(!ba.isPinned(), "offset refusal took a pin");
    requireHead(ba, 0x11);
    return a + " | " + b;
  }

  private static String frozenUnpinnedCarrier() {
    ByteArray frozen = carrier(0x44, 0x55).freeze();
    require(frozen.isFrozen() && !frozen.isPinned(), "precondition: frozen unpinned");
    String evidence =
        expectRefused(
            "frozen-unpinned",
            () -> MallocOps.invokeCheckedCUint8ByteArray(DUMMY_SHA, SYMBOL, SIG, frozen, 0L));
    require(evidence.contains("frozen and unpinned"), evidence);
    require(!frozen.isPinned(), "frozen refusal took a pin");
    requireHead(frozen, 0x44);
    return evidence;
  }

  private static String pointerSpellings() {
    ByteArray ba = carrier(0x01);
    String[] spellings = {
      "uint8*->int8",
      "uint8**->uint8",
      "uint8*->void",
      "void*->uint8",
      "uint8->uint8",
      "uint8*,uint8->uint8",
      "uint8*->uint8 ",
      " uint8*->uint8",
      "uint8*->uint8->uint8",
    };
    StringBuilder evidence = new StringBuilder();
    for (String spelling : spellings) {
      String refused =
          expectRefused(
              "spelling[" + spelling + "]",
              () ->
                  MallocOps.invokeCheckedCUint8ByteArray(
                      DUMMY_SHA, SYMBOL, spelling, ba, 0L));
      require(refused.contains("uint8*->uint8"), refused);
      evidence.append(refused).append(" | ");
    }
    require(!ba.isPinned(), "spelling refusals took a pin");
    requireHead(ba, 0x01);
    return evidence.toString().trim();
  }

  private static String badShaAndSymbol() {
    ByteArray ba = carrier(0x01);
    String a =
        expectRefused(
            "sha-short",
            () -> MallocOps.invokeCheckedCUint8ByteArray("abc", SYMBOL, SIG, ba, 0L));
    String b =
        expectRefused(
            "symbol-digit",
            () -> MallocOps.invokeCheckedCUint8ByteArray(DUMMY_SHA, "9probe", SIG, ba, 0L));
    require(!ba.isPinned(), "bad-coordinate refusal took a pin");
    return a + " | " + b;
  }

  // ---- loan interval (deterministic, same primitive as production) --------

  private static void sleepMs(long ms) {
    try {
      Thread.sleep(ms);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new AssertionError("interrupted");
    }
  }

  private static void joinMs(Thread t, long ms) {
    try {
      t.join(ms);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new AssertionError("interrupted joining");
    }
    require(!t.isAlive(), "thread did not finish within " + ms + "ms");
  }

  private static final class LoanRun {
    volatile long result;
    volatile Throwable error;
    final Thread thread;

    LoanRun(ByteArray ba, CheckedCompanion.ByteArrayLoanBody body) {
      thread =
          new Thread(
              () -> {
                try {
                  result = CheckedCompanion.loanByteArrayForCall(ba, body);
                } catch (Throwable t) {
                  error = t;
                }
              });
    }
  }

  private static void awaitLatch(java.util.concurrent.CountDownLatch latch, String what) {
    boolean released;
    try {
      released = latch.await(10, java.util.concurrent.TimeUnit.SECONDS);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new AssertionError("interrupted awaiting " + what);
    }
    require(released, "timed out awaiting " + what);
  }

  // Observable monitor state: the racer must reach BLOCKED on the pin
  // monitor the loan holds. Polling the thread state with a timeout
  // is deterministic here because the loan body cannot return until
  // the release latch opens, which only this thread controls.
  private static void awaitBlocked(Thread t, String what) {
    long deadline = System.nanoTime() + 10_000_000_000L;
    while (System.nanoTime() < deadline) {
      if (t.getState() == Thread.State.BLOCKED) {
        return;
      }
      if (!t.isAlive()) {
        break;
      }
      sleepMs(5);
    }
    throw new AssertionError(what + " not blocked on the pin monitor, state=" + t.getState());
  }

  // Read-only loan body, like the real pinned C (return arr[0]): it
  // reads the head byte through the loaned segment, signals entry,
  // then holds the loan open until released. It never writes through
  // the segment and never stores it.
  private static CheckedCompanion.ByteArrayLoanBody blockingBody(
      java.util.concurrent.CountDownLatch entered,
      java.util.concurrent.CountDownLatch release,
      long[] observedHead) {
    return seg -> {
      observedHead[0] = Byte.toUnsignedLong(seg.get(java.lang.foreign.ValueLayout.JAVA_BYTE, 0L));
      entered.countDown();
      awaitLatch(release, "loan release");
      return observedHead[0];
    };
  }

  private static long loanHead(ByteArray ba) {
    return CheckedCompanion.loanByteArrayForCall(
        ba, seg -> Byte.toUnsignedLong(seg.get(java.lang.foreign.ValueLayout.JAVA_BYTE, 0L)));
  }

  private static String pinHeldShrinkBlocks() {
    StringBuilder evidence = new StringBuilder();
    evidence.append(racerBlocks("shrink", ba -> ba.shrink(1), 1));
    evidence.append(' ');
    evidence.append(racerBlocks("resize", ba -> ba.resize(1), 1));
    evidence.append(' ');
    evidence.append(racerBlocks("unpin", ba -> ba.unpin(), 3));
    evidence.append(' ');
    evidence.append(loanErrorCleanup());
    return evidence.toString();
  }

  // One adversarial alias operation raced against a latch-held loan:
  // the loan body signals entry (pin taken, monitor held), the racer
  // must be observed BLOCKED on the pin monitor and incomplete, and
  // only after the loan returns (owned unpin inside the same hold)
  // may the racer proceed.
  private static String racerBlocks(String op, java.util.function.Consumer<ByteArray> action, int expectedLengthAfter) {
    ByteArray ba = carrier(0x2B, 0x33, 0x44);
    java.util.concurrent.CountDownLatch entered = new java.util.concurrent.CountDownLatch(1);
    java.util.concurrent.CountDownLatch release = new java.util.concurrent.CountDownLatch(1);
    long[] observedHead = new long[1];
    LoanRun loan = new LoanRun(ba, blockingBody(entered, release, observedHead));
    loan.thread.start();
    awaitLatch(entered, op + " loan entry");
    require(observedHead[0] == 0x2B, op + " loan body head=" + observedHead[0]);
    java.util.concurrent.atomic.AtomicBoolean racerDone =
        new java.util.concurrent.atomic.AtomicBoolean(false);
    java.util.concurrent.atomic.AtomicReference<Throwable> racerError =
        new java.util.concurrent.atomic.AtomicReference<>();
    Thread racer =
        new Thread(
            () -> {
              try {
                action.accept(ba);
                racerDone.set(true);
              } catch (Throwable t) {
                racerError.set(t);
              }
            });
    racer.start();
    awaitBlocked(racer, op + " racer");
    require(!racerDone.get(), op + " completed while the loan was in flight");
    release.countDown();
    joinMs(loan.thread, 10000);
    require(loan.error == null, op + " loan failed: " + loan.error);
    require(loan.result == 0x2B, op + " loan result=" + loan.result);
    joinMs(racer, 10000);
    require(racerError.get() == null, op + " racer failed: " + racerError.get());
    require(racerDone.get(), op + " racer never completed after the loan");
    require(
        ba.length() == expectedLengthAfter,
        op + " length after loan=" + ba.length() + " expected=" + expectedLengthAfter);
    requireHead(ba, 0x2B);
    require(!ba.isPinned(), op + " owned pin not released after loan");
    return op + "BlockedDuringLoan=true lengthAfter=" + expectedLengthAfter;
  }

  // Body failure cleanup: an owned pin is released (carrier intact
  // and reusable for a later successful loan); a borrowed pin is
  // never stolen, even on the error path.
  private static String loanErrorCleanup() {
    ByteArray ba = carrier(0x5A, 0x11);
    String owned = expectLoanBodyFailure(ba);
    require(!ba.isPinned(), "owned pin not cleaned up after loan body failure");
    requireHead(ba, 0x5A);
    require(ba.length() == 2, "length changed after loan body failure: " + ba.length());
    require(loanHead(ba) == 0x5A, "carrier unusable after loan body failure");
    require(!ba.isPinned(), "owned pin not released after recovery loan");
    ByteArray borrowed = carrier(0x63, 0x22);
    borrowed.pin();
    String kept = expectLoanBodyFailure(borrowed);
    require(borrowed.isPinned(), "borrowed pin stolen on loan body failure");
    borrowed.unpin();
    require(!borrowed.isPinned(), "cleanup unpin failed");
    return owned + " recovered=true " + kept;
  }

  private static String expectLoanBodyFailure(ByteArray ba) {
    try {
      CheckedCompanion.loanByteArrayForCall(
          ba,
          seg -> {
            throw new IllegalStateException("loan-body-failure");
          });
    } catch (IllegalStateException failure) {
      require(
          "loan-body-failure".equals(failure.getMessage()),
          "loan body failure not propagated: " + failure.getMessage());
      return "bodyFailurePropagated=true";
    }
    throw new AssertionError("loan body failure was swallowed");
  }

  // The loan-entry recheck is the authoritative check after the
  // production path's manifest I/O window. Deterministic form: the
  // carrier is mutated into the post-window state (racing unpin of a
  // frozen carrier completed; payload shrunk to empty) before the
  // loan is entered, so the recheck must refuse with the body never
  // invoked and no pin taken. A frozen carrier that is still pinned
  // passes the same recheck (positive control).
  private static String frozenEmptyRecheckAfterPreflight() {
    ByteArray mutable = carrier(0x44, 0x55);
    mutable.pin();
    ByteArray frozen = mutable.freeze();
    require(frozen.isFrozen() && frozen.isPinned(), "precondition: frozen pinned");
    mutable.unpin();
    require(frozen.isFrozen() && !frozen.isPinned(), "precondition: frozen unpinned");
    java.util.concurrent.atomic.AtomicBoolean invoked =
        new java.util.concurrent.atomic.AtomicBoolean(false);
    String frozenEvidence =
        expectRefused(
            "frozen-recheck",
            () ->
                CheckedCompanion.loanByteArrayForCall(
                    frozen,
                    seg -> {
                      invoked.set(true);
                      return 0L;
                    }));
    require(frozenEvidence.contains("frozen and unpinned"), frozenEvidence);
    require(!invoked.get(), "loan body invoked for frozen-unpinned carrier");
    require(!frozen.isPinned(), "frozen recheck refusal took a pin");
    requireHead(frozen, 0x44);

    ByteArray empty = carrier(0x09, 0x09);
    empty.shrink(0);
    require(empty.length() == 0, "precondition: empty payload");
    String emptyEvidence =
        expectRefused(
            "empty-recheck",
            () ->
                CheckedCompanion.loanByteArrayForCall(
                    empty,
                    seg -> {
                      invoked.set(true);
                      return 0L;
                    }));
    require(emptyEvidence.contains("empty logical payload"), emptyEvidence);
    require(!invoked.get(), "loan body invoked for empty carrier");
    require(!empty.isPinned(), "empty recheck refusal took a pin");

    ByteArray mutablePinned = carrier(0x44, 0x55);
    mutablePinned.pin();
    ByteArray frozenPinned = mutablePinned.freeze();
    long result = loanHead(frozenPinned);
    require(result == 0x44, "frozen-pinned loan head=" + result);
    require(
        frozenPinned.isFrozen() && frozenPinned.isPinned(),
        "frozen-pinned loan changed carrier state");
    mutablePinned.unpin();
    return frozenEvidence + " | " + emptyEvidence + " | frozenPinnedAdmitted=true";
  }

  // Observed from inside the loan body itself: the body runs only
  // after pin/borrow + native-touch marking, on the loaning thread
  // holding the pin monitor (the synchronized accessors below
  // re-enter it). No sleeps, no racing observer thread.
  private static String freshPinMarked() {
    ByteArray ba = carrier(0x17, 0x22);
    boolean[] fresh = new boolean[4];
    long[] freshValues = new long[2];
    long result =
        CheckedCompanion.loanByteArrayForCall(
            ba,
            seg -> {
              NativeSegment owner = ba.nativeSegment();
              fresh[0] = owner != null;
              fresh[1] = owner != null && owner.isNativeTouched();
              fresh[2] = owner != null && owner.canIndexGuestBytes();
              fresh[3] = ba.isPinned();
              freshValues[0] = seg.byteSize();
              freshValues[1] =
                  Byte.toUnsignedLong(seg.get(java.lang.foreign.ValueLayout.JAVA_BYTE, 0L));
              return freshValues[1];
            });
    require(result == 0x17, "fresh-pin loan result=" + result);
    require(fresh[0], "no canonical owner installed during the fresh-pin loan");
    require(fresh[1], "fresh-pin owner not native-touched during the loan");
    require(!fresh[2], "fresh-pin owner still guest-indexable during the loan");
    require(fresh[3], "carrier not pinned during its own loan");
    require(freshValues[0] == 2, "loan segment span=" + freshValues[0]);
    require(!ba.isPinned(), "owned pin not released after fresh-pin loan");
    requireHead(ba, 0x17);
    require(ba.length() == 2, "length changed by fresh-pin loan: " + ba.length());

    ByteArray borrowed = carrier(0x31, 0x22);
    borrowed.pin();
    boolean[] borrowedFlags = new boolean[2];
    long borrowedResult =
        CheckedCompanion.loanByteArrayForCall(
            borrowed,
            seg -> {
              NativeSegment owner = borrowed.nativeSegment();
              borrowedFlags[0] = owner != null && owner.isNativeTouched();
              borrowedFlags[1] = borrowed.isPinned();
              return Byte.toUnsignedLong(seg.get(java.lang.foreign.ValueLayout.JAVA_BYTE, 0L));
            });
    require(borrowedResult == 0x31, "borrowed-pin loan result=" + borrowedResult);
    require(borrowedFlags[0], "borrowed-pin owner not native-touched during loan");
    require(borrowedFlags[1], "borrowed carrier not pinned during loan");
    require(borrowed.isPinned(), "borrowed pin was stolen by the loan");
    borrowed.unpin();
    return "ownerDuringLoan=nativeTouched canIndexGuestBytes=false borrowedPinKept=true";
  }
}
