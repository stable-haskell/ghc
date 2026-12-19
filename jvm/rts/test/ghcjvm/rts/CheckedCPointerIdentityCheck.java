// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * {@code CheckedCompanion.invokePointerIdentityValue} checks: the one
 * pinned {@code void**->uint8} checked-C shape rides a real guest
 * {@link HsArray} carrier through a synchronous unsafe-only downcall.
 * The pinned C only compares {@code arr[0] == arr[1]}; no guest
 * reference crosses to C -- equal guest objects map to the same
 * private token in a call-confined segment, distinct objects to
 * distinct tokens, and the segment is closed on return. The
 * {@code uint8} result zero-extends ({@code 0} or {@code 1}).
 *
 * <p>Regression: before this door, {@code CheckedCompanion}'s grammar
 * refused {@code void**} outright ("unsupported parameter type 'void**'"
 * path), and the generic FFI table materialization refused lifted
 * elements, so the pinned shape (ByteArray elements in one fixture,
 * lifted closure elements in the other two) had no legal route.
 *
 * <p>Refusals before provenance (signature text, carrier type, length
 * below two) need no manifest and touch nothing. The positive cases
 * call the real pinned companion through the manifest named by
 * {@code GHC_JVM_TEST_C_INDEX}; the coordinator supplies the
 * provisioned library coordinates as system properties (no fixture
 * identity is hardcoded here):
 *
 * <pre>
 * -Dcheckedcpointeridentity.sha256=&lt;64 lowercase hex&gt;
 * -Dcheckedcpointeridentity.symbol=&lt;C identifier&gt;   (the void**-&gt;uint8 export)
 * </pre>
 *
 * <p>Each case prints one {@code checkedcpointeridentity <name>
 * PASS|FAIL} line; the run exits nonzero while any case fails.
 */
public final class CheckedCPointerIdentityCheck {
  private CheckedCPointerIdentityCheck() {}

  private static int passed = 0;
  private static int failed = 0;
  private static Scheduler s;

  private static final String SIG = "void**->uint8";
  private static final String DUMMY_SHA =
      "0000000000000000000000000000000000000000000000000000000000000000";
  private static final String SYMBOL = "checked_pointer_identity_probe";

  private interface Case {
    String run();
  }

  public interface Body {
    void run();
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: CheckedCPointerIdentityCheck");
    }
    s = new Scheduler(1);
    try {
      // Regression: the exact shape is admitted by the grammar and the
      // carrier reaches provenance (dummy digest refuses there, carrier
      // untouched); safe and long[] lanes refuse it.
      run("regression.grammar-admitted-carrier-untouched", CheckedCPointerIdentityCheck::grammarAdmitted);
      run("regression.safe-lane-refuses-identity", CheckedCPointerIdentityCheck::safeLaneRefuses);
      run("regression.long-lanes-refuse-identity", CheckedCPointerIdentityCheck::longLanesRefuse);
      // Positives through the real pinned companion.
      run("positive.same-object-slots", CheckedCPointerIdentityCheck::sameObjectSlots);
      run("positive.distinct-object-slots", CheckedCPointerIdentityCheck::distinctObjectSlots);
      run("positive.bytearray-elements", CheckedCPointerIdentityCheck::byteArrayElements);
      run("positive.null-slots", CheckedCPointerIdentityCheck::nullSlots);
      run("positive.extra-tail-slots-ignored", CheckedCPointerIdentityCheck::extraTailSlots);
      run("positive.production-carrier-entry", CheckedCPointerIdentityCheck::productionEntry);
      // Negatives: deterministic refusal before any downcall.
      run("negative.non-hsarray-carriers", CheckedCPointerIdentityCheck::nonHsArrayCarriers);
      run("negative.short-carriers", CheckedCPointerIdentityCheck::shortCarriers);
      run("negative.identity-signature-spellings", CheckedCPointerIdentityCheck::identitySpellings);
      run("negative.bad-sha-and-symbol", CheckedCPointerIdentityCheck::badShaAndSymbol);
      run("negative.nonzero-offset-entry", CheckedCPointerIdentityCheck::nonzeroOffsetEntry);
    } finally {
      SafeIoOps.detach(s);
      s.shutdown();
    }
    System.out.println(
        "checkedcpointeridentity-cases "
            + (passed + failed)
            + " passed="
            + passed
            + " failed="
            + failed);
    if (failed != 0) {
      System.exit(1);
    }
  }

  private static void run(String name, Case body) {
    try {
      String evidence = body.run();
      passed++;
      System.out.println("checkedcpointeridentity " + name + " PASS " + evidence);
    } catch (Throwable t) {
      failed++;
      System.out.println("checkedcpointeridentity " + name + " FAIL " + t);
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

  private static HsArray carrier(Object... elems) {
    HsArray arr = new HsArray(elems.length);
    for (int i = 0; i < elems.length; i++) {
      arr.write(i, elems[i]);
    }
    return arr;
  }

  private static void requireSlots(HsArray arr, Object... expected) {
    require(arr.length() == expected.length, "length changed: " + arr.length());
    for (int i = 0; i < expected.length; i++) {
      require(arr.read(i) == expected[i], "slot " + i + " changed by call");
    }
  }

  private static String prop(String name) {
    String v = System.getProperty(name);
    require(v != null && !v.isEmpty(), "missing system property -D" + name);
    return v;
  }

  private static long callReal(Object carrier) {
    return CheckedCompanion.invokePointerIdentityValue(
        prop("checkedcpointeridentity.sha256"), prop("checkedcpointeridentity.symbol"), SIG, carrier);
  }

  // ---- regression -----------------------------------------------------------

  private static String grammarAdmitted() {
    Object shared = new Object();
    HsArray arr = carrier(shared, shared);
    String evidence =
        expectRefused(
            "dummy-digest",
            () -> CheckedCompanion.invokePointerIdentityValue(DUMMY_SHA, SYMBOL, SIG, arr));
    require(
        !evidence.contains("unsupported parameter type 'void**'"),
        "grammar still refuses void**: " + evidence);
    require(
        !evidence.contains("requires exactly void**->uint8"),
        "exact shape refused: " + evidence);
    requireSlots(arr, shared, shared);
    return evidence + " slotsUntouched=true";
  }

  private static String safeLaneRefuses() {
    Fiber f = s.newFiber(0);
    f.next = ContinueResume.frame();
    int rc = MallocOps.invokeCheckedCValueSafe(f, DUMMY_SHA, SYMBOL, SIG, new long[] {0L});
    require(rc == Abi.FAULT, "safe lane rc=" + rc + " fault=" + f.faultMessage());
    require(
        f.faultMessage() != null && f.faultMessage().contains("void** pointer-identity shape"),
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
    require(a.contains("void** pointer-identity shape"), a);
    require(b.contains("void** pointer-identity shape"), b);
    require(c.contains("void** pointer-identity shape"), c);
    return a + " | " + b + " | " + c;
  }

  // ---- positives ------------------------------------------------------------

  private static String sameObjectSlots() {
    Object shared = new Object();
    HsArray arr = carrier(shared, shared);
    long result = callReal(arr);
    require(result == 1L, "same-object slots returned " + result + ", want 1");
    requireSlots(arr, shared, shared);
    return "same->1 slotsUntouched=true";
  }

  private static String distinctObjectSlots() {
    Object first = new Object();
    Object second = new Object();
    HsArray arr = carrier(first, second);
    long result = callReal(arr);
    require(result == 0L, "distinct-object slots returned " + result + ", want 0");
    requireSlots(arr, first, second);
    // Swapping slot order must not change the verdict.
    HsArray swapped = carrier(second, first);
    long swappedResult = callReal(swapped);
    require(swappedResult == 0L, "swapped distinct slots returned " + swappedResult);
    requireSlots(swapped, second, first);
    return "distinct->0 swapped->0";
  }

  private static String byteArrayElements() {
    ByteArray shared = new ByteArray(1);
    ByteArray other = new ByteArray(1);
    HsArray same = carrier(shared, shared);
    long sameResult = callReal(same);
    require(sameResult == 1L, "same ByteArray slots returned " + sameResult + ", want 1");
    requireSlots(same, shared, shared);
    HsArray distinct = carrier(shared, other);
    long distinctResult = callReal(distinct);
    require(distinctResult == 0L, "distinct ByteArray slots returned " + distinctResult);
    requireSlots(distinct, shared, other);
    require(!shared.isPinned() && !other.isPinned(), "element pin taken by identity call");
    return "bytearray same->1 distinct->0 unpinned=true";
  }

  private static String nullSlots() {
    HsArray bothNull = carrier(null, null);
    long both = callReal(bothNull);
    require(both == 1L, "null/null slots returned " + both + ", want 1");
    requireSlots(bothNull, null, null);
    Object present = new Object();
    HsArray mixed = carrier(null, present);
    long mixedResult = callReal(mixed);
    require(mixedResult == 0L, "null/object slots returned " + mixedResult + ", want 0");
    requireSlots(mixed, null, present);
    return "nullNull->1 nullObject->0";
  }

  private static String extraTailSlots() {
    Object shared = new Object();
    Object tail = new Object();
    HsArray arr = carrier(shared, shared, tail);
    long result = callReal(arr);
    require(result == 1L, "tail-ignored same slots returned " + result + ", want 1");
    requireSlots(arr, shared, shared, tail);
    return "length3 sameHead->1 tailUntouched=true";
  }

  private static String productionEntry() {
    Object shared = new Object();
    HsArray arr = carrier(shared, shared);
    long result =
        MallocOps.invokeCheckedCUint8ByteArray(
            prop("checkedcpointeridentity.sha256"),
            prop("checkedcpointeridentity.symbol"),
            SIG,
            arr,
            0L);
    require(result == 1L, "production carrier entry returned " + result + ", want 1");
    requireSlots(arr, shared, shared);
    return "productionEntry same->1";
  }

  // ---- negatives --------------------------------------------------------------

  private static String nonHsArrayCarriers() {
    Object shared = new Object();
    HsArray valid = carrier(shared, shared);
    String a =
        expectRefused(
            "null-carrier",
            () -> CheckedCompanion.invokePointerIdentityValue(DUMMY_SHA, SYMBOL, SIG, null));
    String b =
        expectRefused(
            "bytearray-carrier",
            () ->
                CheckedCompanion.invokePointerIdentityValue(
                    DUMMY_SHA, SYMBOL, SIG, new ByteArray(2)));
    String c =
        expectRefused(
            "addr-carrier",
            () ->
                CheckedCompanion.invokePointerIdentityValue(
                    DUMMY_SHA, SYMBOL, SIG, Addr.nullAddr()));
    String d =
        expectRefused(
            "string-carrier",
            () -> CheckedCompanion.invokePointerIdentityValue(DUMMY_SHA, SYMBOL, SIG, "carrier"));
    String e =
        expectRefused(
            "closure-carrier",
            () -> CheckedCompanion.invokePointerIdentityValue(DUMMY_SHA, SYMBOL, SIG, new Object()));
    requireSlots(valid, shared, shared);
    return a + " | " + b + " | " + c + " | " + d + " | " + e;
  }

  private static String shortCarriers() {
    Object shared = new Object();
    HsArray empty = carrier();
    String a =
        expectRefused(
            "zero-length",
            () -> CheckedCompanion.invokePointerIdentityValue(DUMMY_SHA, SYMBOL, SIG, empty));
    HsArray single = carrier(shared);
    String b =
        expectRefused(
            "length-one",
            () -> CheckedCompanion.invokePointerIdentityValue(DUMMY_SHA, SYMBOL, SIG, single));
    HsArray shrunk = carrier(shared, shared, shared);
    shrunk.shrink(1);
    String c =
        expectRefused(
            "shrunk-to-one",
            () -> CheckedCompanion.invokePointerIdentityValue(DUMMY_SHA, SYMBOL, SIG, shrunk));
    require(empty.length() == 0 && single.length() == 1 && shrunk.length() == 1,
        "short-carrier lengths changed on refusal");
    require(single.read(0) == shared, "single slot changed on refusal");
    return a + " | " + b + " | " + c;
  }

  private static String identitySpellings() {
    Object shared = new Object();
    HsArray arr = carrier(shared, shared);
    String[] spellings = {
      "void*->uint8",
      "void***->uint8",
      "void**->void",
      "void**->uint16",
      "void**->int8",
      "uint8**->uint8",
      "void**,uint8->uint8",
      "uint8,void**->uint8",
      "void**->uint8 ",
      " void**->uint8",
      "void**->uint8->uint8",
      "uint8*->uint8",
    };
    StringBuilder evidence = new StringBuilder();
    for (String spelling : spellings) {
      String refused =
          expectRefused(
              "spelling[" + spelling + "]",
              () ->
                  CheckedCompanion.invokePointerIdentityValue(DUMMY_SHA, SYMBOL, spelling, arr));
      require(refused.contains("void**->uint8"), refused);
      evidence.append(refused).append(" | ");
    }
    requireSlots(arr, shared, shared);
    return evidence.toString().trim();
  }

  private static String badShaAndSymbol() {
    Object shared = new Object();
    HsArray arr = carrier(shared, shared);
    String a =
        expectRefused(
            "sha-short",
            () -> CheckedCompanion.invokePointerIdentityValue("abc", SYMBOL, SIG, arr));
    String b =
        expectRefused(
            "symbol-digit",
            () -> CheckedCompanion.invokePointerIdentityValue(DUMMY_SHA, "9probe", SIG, arr));
    requireSlots(arr, shared, shared);
    return a + " | " + b;
  }

  private static String nonzeroOffsetEntry() {
    Object shared = new Object();
    HsArray arr = carrier(shared, shared);
    String a =
        expectRefused(
            "offset-1",
            () -> MallocOps.invokeCheckedCUint8ByteArray(DUMMY_SHA, SYMBOL, SIG, arr, 1L));
    String b =
        expectRefused(
            "offset-neg",
            () -> MallocOps.invokeCheckedCUint8ByteArray(DUMMY_SHA, SYMBOL, SIG, arr, -1L));
    require(a.contains("only offset 0"), a);
    require(b.contains("only offset 0"), b);
    requireSlots(arr, shared, shared);
    return a + " | " + b;
  }
}
