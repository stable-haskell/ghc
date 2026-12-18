// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.time.Instant;
import java.time.ZoneId;
import java.util.ArrayList;
import java.util.List;

/** Triad for TimeClockOps.getCurrentTimezoneSeconds (pinned time-1.15
 * HsTime.c get_current_timezone_seconds: tzset + localtime_r ->
 * tm_gmtoff / tm_isdst / tm_zone).
 * Regression: the production lowerer refused the ccall leg as an
 * unsupported foreign call, so Data.Time getCurrentTimeZone could not
 * be compiled at all. Positive: REAL libc legs for modern winter and
 * summer instants cross-checked against the independent JDK zone
 * rules oracle (offset seconds + DST flag), the historical mapping
 * is genuine libc localtime_r (1900 instant returns a real offset,
 * never the failure sentinel), the name resolves through the
 * registered pointer cell exactly as the Haskell peek does, repeated
 * calls are deterministic, and an out-of-range instant returns the
 * pinned 0x80000000 sentinel writing neither output. Negative:
 * null/pure/short/read-only/closed spans fail closed REFUSED before
 * any downcall, write, or errno publish. Pins: struct tm 56B,
 * tm_isdst@32, tm_gmtoff@40, tm_zone@48 (Darwin and Linux LP64).
 */
public final class TimeClockOpsTimezone68Check {
  private TimeClockOpsTimezone68Check() {}
  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) { passed++; } else { FAILURES.add(name); }
  }
  private interface Throwing { void run(); }
  private static void checkRefused(String name, Throwing body, String discriminant) {
    String msg = null;
    try { body.run(); } catch (IllegalStateException | IndexOutOfBoundsException e) {
      msg = String.valueOf(e.getMessage());
    }
    check(name, msg != null && msg.startsWith("REFUSED") && msg.contains(discriminant),
        String.valueOf(msg));
  }
  public static void main(String[] args) {
    System.out.println("info os.name=" + System.getProperty("os.name")
        + " os.arch=" + System.getProperty("os.arch"));
    layoutPins();
    visibility();
    timezoneLegs();
    sentinelLeg();
    refusalLegs();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("time-clock-ops-timezone68-cases " + passed);
  }
  private static void layoutPins() {
    var d = TimeClockOps.layoutFor("Darwin", "aarch64");
    var l = TimeClockOps.layoutFor("Linux", "x86_64");
    check("layout.darwin-tm-pins", d.tmSize == 56 && d.tmIsdstOff == 32
        && d.tmGmtoffOff == 40 && d.tmZoneOff == 48, d.name);
    check("layout.linux-tm-pins", l.tmSize == 56 && l.tmIsdstOff == 32
        && l.tmGmtoffOff == 40 && l.tmZoneOff == 48, l.name);
  }
  private static void visibility() {
    boolean facade = false;
    for (var m : TimeClockOps.class.getMethods()) {
      if (m.getName().equals("getCurrentTimezoneSeconds")
          && m.getDeclaringClass() == TimeClockOps.class) { facade = true; }
    }
    check("visibility.getCurrentTimezoneSeconds-public", facade,
        "getCurrentTimezoneSeconds must be public");
    check("visibility.selectors-confined",
        !isPublic("layout") && !isPublic("layoutFor"), "selectors must stay package-private");
  }
  private static boolean isPublic(String name) {
    try { TimeClockOps.class.getMethod(name); return true; }
    catch (NoSuchMethodException e) { return false; }
  }
  private static boolean printableName(String name) {
    if (name == null || name.isEmpty() || name.length() > 64) {
      return false;
    }
    for (int i = 0; i < name.length(); i++) {
      char c = name.charAt(i);
      if (c < 0x21 || c > 0x7e) {
        return false;
      }
    }
    return true;
  }
  private static String decodeName(Addr pnameCell) {
    Addr name = pnameCell.readAddrOff(0);
    return CStringOps.decodeCString(name);
  }
  private static void modernLeg(NativeSegment seg, long dstOff, long nameOff,
      long t, String tag) {
    Instant instant = Instant.ofEpochSecond(t);
    long wantSecs = ZoneId.systemDefault().getRules()
        .getOffset(instant).getTotalSeconds();
    boolean wantDst = ZoneId.systemDefault().getRules().isDaylightSavings(instant);
    DeviceErrno.set(4242);
    long secs = TimeClockOps.getCurrentTimezoneSeconds(
        t, seg.addr(dstOff), seg.addr(nameOff));
    check(tag + ".secs-match-jdk-oracle", secs == wantSecs,
        "secs=" + secs + " want=" + wantSecs);
    check(tag + ".dst-match-jdk-oracle", seg.getInt(dstOff) == (wantDst ? 1 : 0),
        "dst=" + seg.getInt(dstOff) + " wantDst=" + wantDst);
    check(tag + ".errno-preserved-on-success", DeviceErrno.get() == 4242,
        "errno=" + DeviceErrno.get());
    String name = decodeName(seg.addr(nameOff));
    check(tag + ".name-printable", printableName(name), "name=[" + name + "]");
    String again = decodeName(seg.addr(nameOff));
    check(tag + ".name-pointer-stable", again.equals(name),
        "[" + name + "] vs [" + again + "]");
  }
  private static void timezoneLegs() {
    try (NativeSegment seg = new NativeSegment(32)) {
      // This timestamp crashed both JVMs in localtime_r when the FFM
      // descriptor passed 0x5fee6600 as a pointer instead of &t.
      modernLeg(seg, 0L, 8L, 1609459200L, "regression.winter-2021");
      // Same cells reused: the second publication must replace the
      // first pointer cell, never leave a stale resolution.
      modernLeg(seg, 0L, 8L, 1625097600L, "positive.summer-2021-reused-cells");
      long secs1 = TimeClockOps.getCurrentTimezoneSeconds(
          1625097600L, seg.addr(0), seg.addr(8));
      int dst1 = seg.getInt(0);
      String name1 = decodeName(seg.addr(8));
      long secs2 = TimeClockOps.getCurrentTimezoneSeconds(
          1625097600L, seg.addr(0), seg.addr(8));
      check("positive.deterministic-repeat",
          secs2 == secs1 && seg.getInt(0) == dst1 && decodeName(seg.addr(8)).equals(name1),
          "secs1=" + secs1 + " secs2=" + secs2);
    }
    try (NativeSegment seg = new NativeSegment(40)) {
      for (int i = 0; i < 16; i++) { seg.setByte(i, (byte) 0x5a); }
      for (int i = 32; i < 40; i++) { seg.setByte(i, (byte) 0x5a); }
      modernLeg(seg, 16L, 24L, 0L, "positive.epoch-nonzero-base");
      boolean head = true;
      boolean tail = true;
      for (int i = 0; i < 16; i++) { head &= seg.getByte(i) == (byte) 0x5a; }
      for (int i = 32; i < 40; i++) { tail &= seg.getByte(i) == (byte) 0x5a; }
      check("positive.nonzero-base-no-overrun", head && tail,
          "headIntact=" + head + " tailIntact=" + tail);
    }
    // Historical mapping: a pre-1900 instant resolves through the same
    // host libc localtime_r the native C helper uses, so its offset
    // (sub-minute LMT in most zones) and abbreviation are genuine
    // device data, deterministic across calls, never the sentinel.
    try (NativeSegment seg = new NativeSegment(16)) {
      long secs = TimeClockOps.getCurrentTimezoneSeconds(
          -2208988800L, seg.addr(0), seg.addr(8));
      String name = decodeName(seg.addr(8));
      check("positive.historical-1900-not-sentinel", secs != 0x80000000L,
          "secs=" + secs);
      check("positive.historical-1900-shape",
          (seg.getInt(0) == 0 || seg.getInt(0) == 1) && printableName(name),
          "dst=" + seg.getInt(0) + " name=[" + name + "] secs=" + secs);
      long secsAgain = TimeClockOps.getCurrentTimezoneSeconds(
          -2208988800L, seg.addr(0), seg.addr(8));
      check("positive.historical-1900-deterministic",
          secsAgain == secs && decodeName(seg.addr(8)).equals(name),
          "secsAgain=" + secsAgain);
    }
  }
  private static void sentinelLeg() {
    // Pinned C contract: localtime_r failure returns 0x80000000 and
    // writes neither output (the Haskell caller fails without peeking).
    try (NativeSegment seg = new NativeSegment(16)) {
      for (int i = 0; i < 16; i++) { seg.setByte(i, (byte) 0x33); }
      long secs = TimeClockOps.getCurrentTimezoneSeconds(
          Long.MAX_VALUE, seg.addr(0), seg.addr(8));
      boolean untouched = true;
      for (int i = 0; i < 16; i++) { untouched &= seg.getByte(i) == (byte) 0x33; }
      check("negative.out-of-range-sentinel-no-writes",
          secs == 0x80000000L && untouched,
          "secs=" + secs + " untouched=" + untouched);
    }
  }
  private static void refusalLegs() {
    try (NativeSegment seg = new NativeSegment(32)) {
      DeviceErrno.set(7);
      checkRefused("negative.null-dst",
          () -> TimeClockOps.getCurrentTimezoneSeconds(0L, null, seg.addr(8)), "null Addr");
      checkRefused("negative.null-name",
          () -> TimeClockOps.getCurrentTimezoneSeconds(0L, seg.addr(0), null), "null Addr");
      checkRefused("negative.pure-dst",
          () -> TimeClockOps.getCurrentTimezoneSeconds(
              0L, Addr.nullAddr(), seg.addr(8)), "native Addr");
      checkRefused("negative.pure-name",
          () -> TimeClockOps.getCurrentTimezoneSeconds(
              0L, seg.addr(0), Addr.pure(8L)), "native Addr");
      check("negative.refusals-publish-no-errno", DeviceErrno.get() == 7,
          "errno=" + DeviceErrno.get());
    }
    try (NativeSegment alias = new NativeSegment(16)) {
      alias.setLong(0, 547L);
      checkRefused("negative.overlapping-outputs",
          () -> TimeClockOps.getCurrentTimezoneSeconds(
              1609459200L, alias.addr(4), alias.addr(0)), "overlap");
      check("negative.no-partial-publication", alias.getLong(0) == 547L, "overlap wrote data");
    }
    try (NativeSegment tiny = new NativeSegment(3)) {
      checkRefused("negative.short-dst-span",
          () -> TimeClockOps.getCurrentTimezoneSeconds(
              0L, tiny.addr(0), tiny.addr(0)), "dst span");
    }
    try (NativeSegment seg = new NativeSegment(15)) {
      for (int i = 0; i < 4; i++) { seg.setByte(i, (byte) 0x33); }
      checkRefused("negative.short-name-span",
          () -> TimeClockOps.getCurrentTimezoneSeconds(
              0L, seg.addr(0), seg.addr(8)), "name span");
      boolean untouched = true;
      for (int i = 0; i < 4; i++) { untouched &= seg.getByte(i) == (byte) 0x33; }
      check("negative.short-name-span-dst-untouched", untouched,
          "untouched=" + untouched);
    }
    NativeSegment ro = NativeSegment.readOnlyBytes(new byte[16]);
    try (NativeSegment seg = new NativeSegment(16)) {
      checkRefused("negative.read-only-dst",
          () -> TimeClockOps.getCurrentTimezoneSeconds(
              0L, Addr.nativeAddr(ro, 0), seg.addr(8)), "read-only");
      checkRefused("negative.read-only-name",
          () -> TimeClockOps.getCurrentTimezoneSeconds(
              0L, seg.addr(0), Addr.nativeAddr(ro, 0)), "read-only");
    }
    NativeSegment doomed = new NativeSegment(16);
    Addr dead = doomed.addr(0);
    doomed.close();
    try (NativeSegment seg = new NativeSegment(16)) {
      checkRefused("negative.closed-dst-owner",
          () -> TimeClockOps.getCurrentTimezoneSeconds(
              0L, dead, seg.addr(8)), "closed");
      checkRefused("negative.closed-name-owner",
          () -> TimeClockOps.getCurrentTimezoneSeconds(
              0L, seg.addr(0), dead), "closed");
    }
  }
}
