// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

/**
 * INV-QUAL-007 triad for the pinned-unit GCFlags getters backing
 * {@code GHC.RTS.Flags.getGCFlags} (testsuite {@code T12870g/h},
 * {@code stack004}).
 *
 * <p>Regression (pre-fix): no {@code gc*} getter existed and the
 * {@code -c<threshold>} value was parsed and discarded, so
 * {@code +RTS -G7 -RTS} / {@code +RTS -K0 -RTS} could not be observed
 * through the GCFlags surface at all. Positive (+): every pinned-unit
 * family against the exact {@code initRtsFlagsDefaults} constants
 * (words = bytes/8, blocks = bytes/4096). Negative (-): malformed
 * values and setter tokens for the constant fields refuse
 * fail-closed and leave prior state untouched.
 *
 * <p>Accuracy triad (pinned {@code RtsFlags.c}): valued {@code -c<n>}
 * sets only the threshold (bare {@code -c} alone sets {@code compact});
 * {@code -xb<v>} records {@code heapBase} with pinned base-0 parsing;
 * {@code -I} tokens apply in argv order with pinned {@code atof}
 * semantics ({@code -I1k} is 1.0s, {@code -I0} disables idle GC but
 * leaves the delay unchanged), while the legacy decoded size stays
 * recorded in {@code idleGcBytes()}.
 *
 * <p>Follow-up triad (pinned {@code openStatsFile} +
 * {@code normaliseRtsOpts}): the {@code statsFile} pointer is NULL for
 * bare/{@code stderr} {@code -S}/{@code -s}/{@code -t} suffixes, live
 * for any other file, and untouched by {@code -T}; post-parse
 * normalisation bumps {@code maxHeapSize} to a larger
 * {@code heapSizeSuggestion}, clamps {@code minAllocAreaSize} to the
 * maximum heap, forces {@code nurseryChunkSize} to 1024 blocks at a
 * (clamped) 16MiB allocation area, and zeroes {@code idleGCDelayTime}
 * for a zero tick interval (bare {@code -V}/{@code -V0}).
 *
 * <p>External-package section: generated {@code hs.main.Main} classes
 * invoke the symbolic getters from outside {@code ghcjvm.rts}, so each
 * exact name+type must resolve through
 * {@code MethodHandles.publicLookup()} (byte offsets are the lowerer's
 * concern and are not asserted here). Pre-fix every resolve threw
 * {@code IllegalAccessException} (package-private getters).
 *
 * <p>Run: {@code timeout 120 java -cp <rts>:<rts-test>
 * ghcjvm.rts.RtsFlagsGcCheck}.
 */
public final class RtsFlagsGcCheck {
  private RtsFlagsGcCheck() {}

  private static int checks;
  private static int failures;

  private static void eq(String name, long want, long got) {
    check(name, want == got, "want=" + want + " got=" + got);
  }

  private static void eq(String name, double want, double got) {
    check(name, Double.compare(want, got) == 0, "want=" + want + " got=" + got);
  }

  private static void check(String name, boolean ok, String detail) {
    checks++;
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  private static List<String> parse(String... toks) {
    return RtsFlags.parse(List.of(toks));
  }

  /** Resolve one symbolic getter as an outside-package caller would. */
  private static MethodHandle extPublic(String name, MethodType type) {
    try {
      return MethodHandles.publicLookup().findStatic(RtsFlags.class, name, type);
    } catch (Throwable e) {
      check("ext-resolve-" + name, false, e.toString());
      return null;
    }
  }

  private static Object extValue(String name, MethodHandle h) {
    if (h == null) {
      check("ext-invoke-" + name, false, "unresolved");
      return null;
    }
    try {
      return h.invokeWithArguments();
    } catch (Throwable e) {
      check("ext-invoke-" + name, false, e.toString());
      return null;
    }
  }

  private static boolean extRefused(String name, MethodType type) {
    try {
      MethodHandles.publicLookup().findStatic(RtsFlags.class, name, type);
      return false;
    } catch (IllegalAccessException | NoSuchMethodException e) {
      return true;
    }
  }

  private static boolean refused(String... toks) {
    try {
      parse(toks);
      return false;
    } catch (IllegalStateException e) {
      return e.getMessage() != null && e.getMessage().startsWith("REFUSED:");
    }
  }

  public static void main(String[] args) {
    check("reg-gc-reader-owner", Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/RtsFlags"),
        "guest classes cannot read GCFlags");
    check("neg-gc-owner-prefix", !Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/RtsFlags$Config"),
        "unexpected private flags class");
    for (var method : RtsFlags.class.getDeclaredMethods()) {
      int flags = method.getModifiers();
      if (java.lang.reflect.Modifier.isPublic(flags)) {
        check("read-only-" + method.getName(),
            java.lang.reflect.Modifier.isStatic(flags) && method.getParameterCount() == 0
                && method.getReturnType() != void.class,
            "flag initialization and mutation must remain runtime-private");
      }
    }
    // Regression: T12870g/h observe generations; stack004 observes -K0.
    RtsFlags.resetForTest();
    List<String> prog = parse("+RTS", "-G7", "-RTS", "arg");
    eq("reg-generations", 7, RtsFlags.generations());
    check("reg-prog-args", prog.equals(List.of("arg")), prog.toString());
    RtsFlags.resetForTest();
    parse("+RTS", "-K0", "-RTS");
    eq("reg-stack004-K0-words", 0, RtsFlags.gcMaxStkSizeWords());

    // Positive: pinned defaults with nothing set.
    RtsFlags.resetForTest();
    eq("def-giveStats", 0, RtsFlags.gcGiveStats());
    check("def-statsfile-null", RtsFlags.gcStatsFileAddr() == Addr.nullAddr(), "non-null");
    eq("def-maxStk", 0, RtsFlags.gcMaxStkSizeWords());
    eq("def-initialStk", 128, RtsFlags.gcInitialStkSizeWords());
    eq("def-stkChunk", 4096, RtsFlags.gcStkChunkSizeWords());
    eq("def-stkChunkBuf", 128, RtsFlags.gcStkChunkBufferSizeWords());
    eq("def-maxHeap", 0, RtsFlags.gcMaxHeapSizeBlocks());
    eq("def-minAllocArea", 1024, RtsFlags.gcMinAllocAreaBlocks());
    eq("def-largeAlloc", 0, RtsFlags.gcLargeAllocLimBlocks());
    eq("def-nursery", 0, RtsFlags.gcNurseryChunkBlocks());
    eq("def-minOldGen", 256, RtsFlags.gcMinOldGenBlocks());
    eq("def-heapSuggest", 0, RtsFlags.gcHeapSizeSuggestionBlocks());
    check("def-heapSuggestAuto", !RtsFlags.gcHeapSizeSuggestionAuto(), "auto");
    eq("def-oldGenFactor", 2.0, RtsFlags.gcOldGenFactor());
    eq("def-returnDecay", 4.0, RtsFlags.gcReturnDecayFactor());
    eq("def-pcFreeHeap", 3.0, RtsFlags.gcPcFreeHeap());
    eq("def-compactThreshold", 30.0, RtsFlags.gcCompactThreshold());
    eq("def-idleDelay", 300_000_000L, RtsFlags.gcIdleGCDelayTime());
    eq("def-heapBase", 0, RtsFlags.gcHeapBase());
    eq("def-allocLimitGrace", 25, RtsFlags.gcAllocLimitGraceBlocks());
    check("def-numa", !RtsFlags.gcNuma(), "numa");
    eq("def-numaMask", 1, RtsFlags.gcNumaMask());

    // Positive: one token per pinned-unit family.
    RtsFlags.resetForTest();
    parse("+RTS", "-K32m", "-k4m", "-kc1k", "-kb100", "-A8m", "-AL16m",
        "-n1m", "-O4m", "-M16m", "-H2m", "-F3", "-Fd2.5", "-m10",
        "-c25", "-I2", "-xb0x2000", "-T", "-RTS");
    eq("pos-maxStk-words", 4_194_304, RtsFlags.gcMaxStkSizeWords());
    eq("pos-initialStk-words", 524_288, RtsFlags.gcInitialStkSizeWords());
    eq("pos-stkChunk-words", 128, RtsFlags.gcStkChunkSizeWords());
    eq("pos-stkChunkBuf-words", 12, RtsFlags.gcStkChunkBufferSizeWords());
    eq("pos-minAllocArea-blocks", 2048, RtsFlags.gcMinAllocAreaBlocks());
    eq("pos-largeAlloc-blocks", 4096, RtsFlags.gcLargeAllocLimBlocks());
    eq("pos-nursery-blocks", 256, RtsFlags.gcNurseryChunkBlocks());
    eq("pos-minOldGen-blocks", 1024, RtsFlags.gcMinOldGenBlocks());
    eq("pos-maxHeap-blocks", 4096, RtsFlags.gcMaxHeapSizeBlocks());
    eq("pos-heapSuggest-blocks", 512, RtsFlags.gcHeapSizeSuggestionBlocks());
    eq("pos-oldGenFactor", 3.0, RtsFlags.gcOldGenFactor());
    eq("pos-returnDecay", 2.5, RtsFlags.gcReturnDecayFactor());
    eq("pos-pcFreeHeap", 10.0, RtsFlags.gcPcFreeHeap());
    eq("pos-compactThreshold", 25.0, RtsFlags.gcCompactThreshold());
    check("pos-valued-c-not-compact", !RtsFlags.compactGc(), "valued -c set compact");
    eq("pos-heapBase-xb-hex", 8192, RtsFlags.gcHeapBase());
    eq("pos-idleDelay-ns", 2_000_000_000L, RtsFlags.gcIdleGCDelayTime());
    eq("pos-giveStats-T", 1, RtsFlags.gcGiveStats());
    RtsFlags.resetForTest();
    parse("+RTS", "-H", "-S", "-RTS");
    check("pos-bare-H-auto", RtsFlags.gcHeapSizeSuggestionAuto(), "not auto");
    eq("pos-giveStats-S", 4, RtsFlags.gcGiveStats());
    // Pinned openStatsFile("") sets statsFile=NULL (= stderr): bare -S
    // reports Nothing through getGCFlags, not a file.
    check("pos-statsfile-S-bare-null", RtsFlags.gcStatsFileAddr() == Addr.nullAddr(),
        "bare -S must be NULL (stderr)");
    RtsFlags.resetForTest();
    parse("+RTS", "-s", "-RTS");
    eq("pos-giveStats-s", 3, RtsFlags.gcGiveStats());
    RtsFlags.resetForTest();
    parse("+RTS", "-t", "-RTS");
    eq("pos-giveStats-t", 2, RtsFlags.gcGiveStats());
    check("pos-statsfile-t-bare-null", RtsFlags.gcStatsFileAddr() == Addr.nullAddr(),
        "bare -t must be NULL (stderr)");
    RtsFlags.resetForTest();
    parse("+RTS", "-xq1m", "-RTS");
    eq("pos-allocLimitGrace-blocks", 256, RtsFlags.gcAllocLimitGraceBlocks());

    // External-package regression/positive: every symbolic getter the
    // production lowerer emits (exact name+descriptor) must resolve and
    // answer through the public lookup. State here: only -xq1m set, so
    // 256 blocks; everything else is the pinned default.
    MethodType tLong = MethodType.methodType(long.class);
    MethodType tInt = MethodType.methodType(int.class);
    MethodType tBool = MethodType.methodType(boolean.class);
    MethodType tDouble = MethodType.methodType(double.class);
    MethodType tAddr = MethodType.methodType(Addr.class);
    Object[][] extTable = {
        {"generations", tInt, 2},
        {"compactGc", tBool, false},
        {"ringBell", tBool, false},
        {"sweep", tBool, false},
        {"squeezeUpdFrames", tBool, true},
        {"gcHeapSizeSuggestionAuto", tBool, false},
        {"gcDoIdleGc", tBool, true},
        {"gcNuma", tBool, false},
        {"gcGiveStats", tLong, 0L},
        {"gcMaxStkSizeWords", tLong, 0L},
        {"gcInitialStkSizeWords", tLong, 128L},
        {"gcStkChunkSizeWords", tLong, 4096L},
        {"gcStkChunkBufferSizeWords", tLong, 128L},
        {"gcMaxHeapSizeBlocks", tLong, 0L},
        {"gcMinAllocAreaBlocks", tLong, 1024L},
        {"gcLargeAllocLimBlocks", tLong, 0L},
        {"gcNurseryChunkBlocks", tLong, 0L},
        {"gcMinOldGenBlocks", tLong, 256L},
        {"gcHeapSizeSuggestionBlocks", tLong, 0L},
        {"gcIdleGCDelayTime", tLong, 300_000_000L},
        {"gcHeapBase", tLong, 0L},
        {"gcAllocLimitGraceBlocks", tLong, 256L},
        {"gcNumaMask", tLong, 1L},
        {"gcOldGenFactor", tDouble, 2.0},
        {"gcReturnDecayFactor", tDouble, 4.0},
        {"gcPcFreeHeap", tDouble, 3.0},
        {"gcCompactThreshold", tDouble, 30.0},
    };
    Map<String, MethodHandle> extHandles = new LinkedHashMap<>();
    for (Object[] row : extTable) {
      String name = (String) row[0];
      MethodHandle h = extPublic(name, (MethodType) row[1]);
      check("ext-resolve-" + name, h != null, "publicLookup refused " + name);
      extHandles.put(name, h);
      Object got = extValue(name, h);
      check("ext-value-" + name, Objects.equals(row[2], got),
          "want=" + row[2] + " got=" + got);
    }
    MethodHandle statsAddr = extPublic("gcStatsFileAddr", tAddr);
    check("ext-resolve-gcStatsFileAddr", statsAddr != null, "publicLookup refused");
    check("ext-statsfile-def-null",
        extValue("gcStatsFileAddr", statsAddr) == Addr.nullAddr(), "non-null at mode 0");

    // Positive through the same external handles after token flips.
    RtsFlags.resetForTest();
    parse("+RTS", "-G7", "-K8m", "-B", "-c12.5", "-w", "-Z", "-H", "-I0", "-s", "-RTS");
    check("ext-pos-generations",
        Objects.equals(7, extValue("generations", extHandles.get("generations"))), "not 7");
    check("ext-pos-maxStk",
        Objects.equals(1_048_576L, extValue("gcMaxStkSizeWords", extHandles.get("gcMaxStkSizeWords"))),
        "not 1048576");
    check("ext-pos-ringBell",
        Objects.equals(true, extValue("ringBell", extHandles.get("ringBell"))), "not true");
    check("ext-pos-compactGc",
        Objects.equals(false, extValue("compactGc", extHandles.get("compactGc"))),
        "valued -c12.5 must not set compact (pinned case 'c')");
    check("ext-pos-compactThreshold",
        Objects.equals(12.5, extValue("gcCompactThreshold", extHandles.get("gcCompactThreshold"))),
        "not 12.5");
    check("ext-pos-sweep",
        Objects.equals(true, extValue("sweep", extHandles.get("sweep"))), "not true");
    check("ext-pos-squeeze",
        Objects.equals(false, extValue("squeezeUpdFrames", extHandles.get("squeezeUpdFrames"))),
        "not false");
    check("ext-pos-heapAuto",
        Objects.equals(true, extValue("gcHeapSizeSuggestionAuto",
            extHandles.get("gcHeapSizeSuggestionAuto"))), "not true");
    check("ext-pos-doIdleGc",
        Objects.equals(false, extValue("gcDoIdleGc", extHandles.get("gcDoIdleGc"))), "not false");
    check("ext-pos-idleDelay-I0-alone",
        Objects.equals(300_000_000L, extValue("gcIdleGCDelayTime", extHandles.get("gcIdleGCDelayTime"))),
        "-I0 alone must keep the 300ms default delay");
    check("ext-pos-giveStats",
        Objects.equals(3L, extValue("gcGiveStats", extHandles.get("gcGiveStats"))), "not 3");
    Object statsAfter = extValue("gcStatsFileAddr", statsAddr);
    check("ext-pos-statsfile-bare-s-null",
        statsAfter == Addr.nullAddr(), "bare -s must be NULL (stderr)");

    // Negative: refusals leave prior state untouched; constant-field
    // setters (--numa/--heap-base forms) refuse rather than being
    // silently accepted, keeping the pinned constants exact.
    RtsFlags.resetForTest();
    parse("+RTS", "-G3", "-K8m", "-c25", "-RTS");
    check("neg-bad-K-refused", refused("+RTS", "-Kfoo", "-RTS"), "accepted");
    eq("neg-K-unchanged", 1_048_576, RtsFlags.gcMaxStkSizeWords());
    check("neg-bad-c-refused", refused("+RTS", "-cNaN", "-RTS"), "accepted");
    eq("neg-c-unchanged", 25.0, RtsFlags.gcCompactThreshold());
    check("neg-bad-G-refused", refused("+RTS", "-G0", "-RTS"), "accepted");
    eq("neg-G-unchanged", 3, RtsFlags.generations());
    check("neg-numa-refused", refused("+RTS", "--numa", "-RTS"), "accepted");
    check("neg-numa-still-false", !RtsFlags.gcNuma(), "numa set");
    check("neg-unknown-refused", refused("+RTS", "-Zz9", "-RTS"), "accepted");

    // Negative limits: negative sizes/thresholds refuse fail-closed and
    // leave prior state untouched.
    check("neg-negK-refused", refused("+RTS", "-K-8m", "-RTS"), "accepted");
    check("neg-negM-refused", refused("+RTS", "-M-8m", "-RTS"), "accepted");
    check("neg-negc-refused", refused("+RTS", "-c-1", "-RTS"), "accepted");
    check("neg-negG-refused", refused("+RTS", "-G-3", "-RTS"), "accepted");
    check("neg-negI-refused", refused("+RTS", "-I-2", "-RTS"), "accepted");
    check("neg-negxq-refused", refused("+RTS", "-xq-4m", "-RTS"), "accepted");
    check("neg-negF-refused", refused("+RTS", "-F-1", "-RTS"), "accepted");
    eq("neg-limits-K-unchanged", 1_048_576, RtsFlags.gcMaxStkSizeWords());
    eq("neg-limits-c-unchanged", 25.0, RtsFlags.gcCompactThreshold());
    eq("neg-limits-G-unchanged", 3, RtsFlags.generations());

    // Negative (external lookup): wrong descriptors and invented stats
    // do not resolve; non-symbolic package-private getters stay closed
    // to the public lookup (visibility widened narrowly, not blanket).
    check("neg-ext-wrongtype-giveStats", extRefused("gcGiveStats", tInt), "resolved ()I");
    check("neg-ext-wrongtype-generations", extRefused("generations", tLong), "resolved ()J");
    check("neg-ext-wrongtype-threshold", extRefused("gcCompactThreshold", tLong),
        "resolved ()J");
    check("neg-ext-invented", extRefused("gcInventedStats", tLong), "resolved invented");
    check("neg-ext-private-capabilities", extRefused("capabilities", tInt),
        "resolved package-private");
    check("neg-ext-private-verbosity", extRefused("verbosity", tInt),
        "resolved package-private");
    check("neg-ext-private-stackSizeBytes", extRefused("stackSizeBytes", tLong),
        "resolved package-private");

    // Accuracy triad: pinned -c / -xb / -I semantics (pre-fix each
    // regression below failed: valued -c set compact, -xb was
    // discarded with gcHeapBase()==0, -I1k reported 1024ns and
    // -I2 -I0 reset the delay to the 300ms default).
    RtsFlags.resetForTest();
    parse("+RTS", "-c25", "-RTS");
    check("reg-c25-not-compact", !RtsFlags.compactGc(), "compact set by -c25");
    eq("reg-c25-threshold", 25.0, RtsFlags.gcCompactThreshold());
    RtsFlags.resetForTest();
    parse("+RTS", "-xb1000", "-RTS");
    eq("reg-xb1000-decimal-heapBase", 1000, RtsFlags.gcHeapBase());
    RtsFlags.resetForTest();
    parse("+RTS", "-I1k", "-RTS");
    eq("reg-I1k-one-second", 1_000_000_000L, RtsFlags.gcIdleGCDelayTime());
    RtsFlags.resetForTest();
    parse("+RTS", "-I2", "-I0", "-RTS");
    eq("reg-I2-then-I0-delay-kept", 2_000_000_000L, RtsFlags.gcIdleGCDelayTime());
    check("reg-I2-then-I0-disabled", !RtsFlags.gcDoIdleGc(), "doIdleGC still true");

    // Positive: bare/valued -c in both orders; -xb base-0 forms;
    // -I order, fraction and legacy recording; defaults untouched.
    RtsFlags.resetForTest();
    parse("+RTS", "-c", "-RTS");
    check("pos-bare-c-compact", RtsFlags.compactGc(), "bare -c did not set compact");
    eq("pos-bare-c-threshold-default", 30.0, RtsFlags.gcCompactThreshold());
    RtsFlags.resetForTest();
    parse("+RTS", "-c", "-c12.5", "-RTS");
    check("pos-c-then-valued-keeps-compact", RtsFlags.compactGc(), "valued -c cleared compact");
    eq("pos-c-then-valued-threshold", 12.5, RtsFlags.gcCompactThreshold());
    RtsFlags.resetForTest();
    parse("+RTS", "-c25", "-c", "-RTS");
    check("pos-valued-then-c-compact", RtsFlags.compactGc(), "bare -c did not set compact");
    eq("pos-valued-then-c-threshold-kept", 25.0, RtsFlags.gcCompactThreshold());
    RtsFlags.resetForTest();
    parse("+RTS", "-c0", "-xb0x10", "-RTS");
    check("pos-c0-not-compact", !RtsFlags.compactGc(), "-c0 set compact");
    eq("pos-c0-threshold", 0.0, RtsFlags.gcCompactThreshold());
    eq("pos-xb-hex-prefix", 16, RtsFlags.gcHeapBase());
    RtsFlags.resetForTest();
    parse("+RTS", "-xb010", "-RTS");
    eq("pos-xb-octal-prefix", 8, RtsFlags.gcHeapBase());
    RtsFlags.resetForTest();
    parse("+RTS", "-xb0", "-RTS");
    eq("pos-xb-zero", 0, RtsFlags.gcHeapBase());
    RtsFlags.resetForTest();
    parse("+RTS", "-I1k", "-RTS");
    eq("pos-I1k-legacy-bytes-kept", 1024, RtsFlags.idleGcBytes());
    check("pos-I1k-doIdle", RtsFlags.gcDoIdleGc(), "doIdleGC false after -I1k");
    RtsFlags.resetForTest();
    parse("+RTS", "-I2", "-I1k", "-RTS");
    eq("pos-I2-then-I1k-last-wins", 1_000_000_000L, RtsFlags.gcIdleGCDelayTime());
    RtsFlags.resetForTest();
    parse("+RTS", "-I1k", "-I2", "-RTS");
    eq("pos-I1k-then-I2-last-wins", 2_000_000_000L, RtsFlags.gcIdleGCDelayTime());
    RtsFlags.resetForTest();
    parse("+RTS", "-I0", "-I2", "-RTS");
    eq("pos-I0-then-I2-delay", 2_000_000_000L, RtsFlags.gcIdleGCDelayTime());
    check("pos-I0-then-I2-doIdle", RtsFlags.gcDoIdleGc(), "doIdleGC false after -I2");
    RtsFlags.resetForTest();
    parse("+RTS", "-I2", "-I", "-Iw3", "-RTS");
    eq("pos-bare-I-and-Iw-keep-delay", 2_000_000_000L, RtsFlags.gcIdleGCDelayTime());
    check("pos-bare-I-keeps-doIdle", RtsFlags.gcDoIdleGc(), "doIdleGC cleared by bare -I/-Iw");
    RtsFlags.resetForTest();
    parse("+RTS", "-I0.5", "-RTS");
    eq("pos-I-fraction", 500_000_000L, RtsFlags.gcIdleGCDelayTime());

    // Negative: malformed -c/-xb/-I refuse and leave prior state
    // (compact, threshold, heapBase, delay, legacy bytes) untouched.
    RtsFlags.resetForTest();
    parse("+RTS", "-c", "-c25", "-xb0x2000", "-I1k", "-RTS");
    check("neg-xb-bare-refused", refused("+RTS", "-xb", "-RTS"), "accepted bare -xb");
    check("neg-xb-garbage-refused", refused("+RTS", "-xbzz", "-RTS"), "accepted -xbzz");
    check("neg-xb-negative-refused", refused("+RTS", "-xb-1", "-RTS"), "accepted -xb-1");
    check("neg-xb-empty-hex-refused", refused("+RTS", "-xb0x", "-RTS"), "accepted -xb0x");
    eq("neg-xb-unchanged", 8192, RtsFlags.gcHeapBase());
    check("neg-c-garbage-refused", refused("+RTS", "-cfoo", "-RTS"), "accepted -cfoo");
    check("neg-c-unchanged-compact", RtsFlags.compactGc(), "compact cleared by refused -cfoo");
    eq("neg-c-unchanged-threshold", 25.0, RtsFlags.gcCompactThreshold());
    check("neg-I-garbage-refused", refused("+RTS", "-Ifoo", "-RTS"), "accepted -Ifoo");
    check("neg-I-bad-suffix-refused", refused("+RTS", "-I1x", "-RTS"), "accepted -I1x");
    eq("neg-I-unchanged-delay", 1_000_000_000L, RtsFlags.gcIdleGCDelayTime());
    eq("neg-I-unchanged-legacy-bytes", 1024, RtsFlags.idleGcBytes());
    check("neg-I-unchanged-doIdle", RtsFlags.gcDoIdleGc(), "doIdleGC changed by refused -I");

    // Follow-up triad: pinned openStatsFile pointer state. Pre-fix the
    // getter proxied gcStatsMode>=2, so every bare/stderr regression
    // below reported a file and -s<file> -T reported none.
    RtsFlags.resetForTest();
    parse("+RTS", "-s", "-RTS");
    eq("reg-bare-s-giveStats", 3, RtsFlags.gcGiveStats());
    check("reg-bare-s-statsfile-null", RtsFlags.gcStatsFileAddr() == Addr.nullAddr(),
        "bare -s must be NULL (stderr)");
    RtsFlags.resetForTest();
    parse("+RTS", "-Sstderr", "-RTS");
    eq("reg-Sstderr-giveStats", 4, RtsFlags.gcGiveStats());
    check("reg-Sstderr-statsfile-null", RtsFlags.gcStatsFileAddr() == Addr.nullAddr(),
        "-Sstderr must be NULL (stderr)");
    RtsFlags.resetForTest();
    parse("+RTS", "-sstderr", "-RTS");
    check("reg-sstderr-statsfile-null", RtsFlags.gcStatsFileAddr() == Addr.nullAddr(),
        "-sstderr must be NULL (stderr)");
    RtsFlags.resetForTest();
    parse("+RTS", "-tstderr", "-RTS");
    eq("reg-tstderr-giveStats", 2, RtsFlags.gcGiveStats());
    check("reg-tstderr-statsfile-null", RtsFlags.gcStatsFileAddr() == Addr.nullAddr(),
        "-tstderr must be NULL (stderr)");
    RtsFlags.resetForTest();
    parse("+RTS", "-sstats.out", "-T", "-RTS");
    eq("reg-sfile-then-T-giveStats", 1, RtsFlags.gcGiveStats());
    check("reg-sfile-then-T-statsfile-kept",
        RtsFlags.gcStatsFileAddr() != Addr.nullAddr(), "-T cleared statsFile");
    RtsFlags.resetForTest();
    parse("+RTS", "-sstats.out", "-S", "-RTS");
    eq("reg-sfile-then-bareS-giveStats", 4, RtsFlags.gcGiveStats());
    check("reg-sfile-then-bareS-statsfile-null",
        RtsFlags.gcStatsFileAddr() == Addr.nullAddr(), "bare -S kept file pointer");

    // Positive: file suffixes in every stats mode, -T composition,
    // exact "stderr" match, and last-stats-flag-wins ordering.
    RtsFlags.resetForTest();
    parse("+RTS", "-sstats.out", "-RTS");
    check("pos-sfile-statsfile", RtsFlags.gcStatsFileAddr() != Addr.nullAddr(), "null");
    RtsFlags.resetForTest();
    parse("+RTS", "-Sverbose.out", "-RTS");
    eq("pos-Sfile-giveStats", 4, RtsFlags.gcGiveStats());
    check("pos-Sfile-statsfile", RtsFlags.gcStatsFileAddr() != Addr.nullAddr(), "null");
    RtsFlags.resetForTest();
    parse("+RTS", "-ttiming.out", "-RTS");
    eq("pos-tfile-giveStats", 2, RtsFlags.gcGiveStats());
    check("pos-tfile-statsfile", RtsFlags.gcStatsFileAddr() != Addr.nullAddr(), "null");
    RtsFlags.resetForTest();
    parse("+RTS", "-T", "-RTS");
    eq("pos-T-alone-giveStats", 1, RtsFlags.gcGiveStats());
    check("pos-T-alone-statsfile-null", RtsFlags.gcStatsFileAddr() == Addr.nullAddr(),
        "-T alone must stay NULL");
    RtsFlags.resetForTest();
    parse("+RTS", "-T", "-sstats.out", "-RTS");
    eq("pos-T-then-sfile-giveStats", 3, RtsFlags.gcGiveStats());
    check("pos-T-then-sfile-statsfile", RtsFlags.gcStatsFileAddr() != Addr.nullAddr(),
        "null");
    RtsFlags.resetForTest();
    parse("+RTS", "-sstderr.out", "-RTS");
    check("pos-stderrfile-statsfile", RtsFlags.gcStatsFileAddr() != Addr.nullAddr(),
        "only exact 'stderr' is NULL");
    RtsFlags.resetForTest();
    parse("+RTS", "-sfirst.out", "-tsecond.out", "-RTS");
    eq("pos-sfile-then-tfile-giveStats", 2, RtsFlags.gcGiveStats());
    check("pos-sfile-then-tfile-statsfile",
        RtsFlags.gcStatsFileAddr() != Addr.nullAddr(), "null");

    // Follow-up triad: pinned normaliseRtsOpts. Pre-fix every getter
    // reported the raw parser value.
    RtsFlags.resetForTest();
    parse("+RTS", "-A16m", "-RTS");
    eq("reg-A16m-minAlloc", 4096, RtsFlags.gcMinAllocAreaBlocks());
    eq("reg-A16m-nursery", 1024, RtsFlags.gcNurseryChunkBlocks());
    RtsFlags.resetForTest();
    parse("+RTS", "-n1m", "-A16m", "-RTS");
    eq("reg-n-then-A16m-nursery", 1024, RtsFlags.gcNurseryChunkBlocks());
    RtsFlags.resetForTest();
    parse("+RTS", "-A16m", "-n1m", "-RTS");
    eq("reg-A16m-then-n-nursery", 1024, RtsFlags.gcNurseryChunkBlocks());
    RtsFlags.resetForTest();
    parse("+RTS", "-M16m", "-H32m", "-RTS");
    eq("reg-M16m-H32m-maxHeap-bumped", 8192, RtsFlags.gcMaxHeapSizeBlocks());
    eq("reg-M16m-H32m-suggest", 8192, RtsFlags.gcHeapSizeSuggestionBlocks());
    RtsFlags.resetForTest();
    parse("+RTS", "-H32m", "-M16m", "-RTS");
    eq("reg-H32m-then-M16m-maxHeap-bumped", 8192, RtsFlags.gcMaxHeapSizeBlocks());
    RtsFlags.resetForTest();
    parse("+RTS", "-M1m", "-RTS");
    eq("reg-M1m-maxHeap", 256, RtsFlags.gcMaxHeapSizeBlocks());
    eq("reg-M1m-minAlloc-clamped", 256, RtsFlags.gcMinAllocAreaBlocks());
    RtsFlags.resetForTest();
    parse("+RTS", "-A8m", "-M4m", "-RTS");
    eq("reg-A8m-M4m-minAlloc-clamped", 1024, RtsFlags.gcMinAllocAreaBlocks());
    RtsFlags.resetForTest();
    parse("+RTS", "-A16m", "-M8m", "-RTS");
    eq("reg-A16m-M8m-minAlloc-clamped", 2048, RtsFlags.gcMinAllocAreaBlocks());
    eq("reg-A16m-M8m-nursery-not-forced", 0, RtsFlags.gcNurseryChunkBlocks());
    RtsFlags.resetForTest();
    parse("+RTS", "-V", "-RTS");
    eq("reg-bareV-idleDelay-zero", 0, RtsFlags.gcIdleGCDelayTime());
    RtsFlags.resetForTest();
    parse("+RTS", "-V0", "-RTS");
    eq("reg-V0-idleDelay-zero", 0, RtsFlags.gcIdleGCDelayTime());
    RtsFlags.resetForTest();
    parse("+RTS", "-I2", "-V", "-RTS");
    eq("reg-I2-then-bareV-idleDelay-zero", 0, RtsFlags.gcIdleGCDelayTime());
    RtsFlags.resetForTest();
    parse("+RTS", "-V", "-I2", "-RTS");
    eq("reg-bareV-then-I2-idleDelay-zero", 0, RtsFlags.gcIdleGCDelayTime());

    // Positive: normalisation boundaries that must not fire, the
    // equal-value edges, fixer-before-nursery in the other direction,
    // and nonzero tick intervals leaving the idle delay alone.
    RtsFlags.resetForTest();
    parse("+RTS", "-A8m", "-n1m", "-RTS");
    eq("pos-A8m-nursery-kept", 256, RtsFlags.gcNurseryChunkBlocks());
    RtsFlags.resetForTest();
    parse("+RTS", "-A15m", "-n1m", "-RTS");
    eq("pos-A15m-minAlloc", 3840, RtsFlags.gcMinAllocAreaBlocks());
    eq("pos-A15m-nursery-kept", 256, RtsFlags.gcNurseryChunkBlocks());
    RtsFlags.resetForTest();
    parse("+RTS", "-A16m", "-M32m", "-RTS");
    eq("pos-A16m-M32m-minAlloc-equal-max", 4096, RtsFlags.gcMinAllocAreaBlocks());
    eq("pos-A16m-M32m-nursery", 1024, RtsFlags.gcNurseryChunkBlocks());
    RtsFlags.resetForTest();
    parse("+RTS", "-M16m", "-H2m", "-RTS");
    eq("pos-M16m-H2m-maxHeap-kept", 4096, RtsFlags.gcMaxHeapSizeBlocks());
    eq("pos-M16m-H2m-minAlloc-default", 1024, RtsFlags.gcMinAllocAreaBlocks());
    RtsFlags.resetForTest();
    parse("+RTS", "-M16m", "-H16m", "-RTS");
    eq("pos-M16m-H16m-maxHeap-equal", 4096, RtsFlags.gcMaxHeapSizeBlocks());
    RtsFlags.resetForTest();
    parse("+RTS", "-H32m", "-RTS");
    eq("pos-H32m-alone-maxHeap-zero", 0, RtsFlags.gcMaxHeapSizeBlocks());
    eq("pos-H32m-alone-suggest", 8192, RtsFlags.gcHeapSizeSuggestionBlocks());
    RtsFlags.resetForTest();
    parse("+RTS", "-A2m", "-M4m", "-RTS");
    eq("pos-A2m-M4m-minAlloc-kept", 512, RtsFlags.gcMinAllocAreaBlocks());
    RtsFlags.resetForTest();
    parse("+RTS", "-H", "-M1m", "-RTS");
    check("pos-bareH-M1m-auto", RtsFlags.gcHeapSizeSuggestionAuto(), "not auto");
    eq("pos-bareH-M1m-minAlloc-clamped", 256, RtsFlags.gcMinAllocAreaBlocks());
    RtsFlags.resetForTest();
    parse("+RTS", "-V0.5", "-RTS");
    eq("pos-V05-idleDelay-default", 300_000_000L, RtsFlags.gcIdleGCDelayTime());
    RtsFlags.resetForTest();
    parse("+RTS", "-I2", "-V0.5", "-RTS");
    eq("pos-I2-V05-idleDelay-kept", 2_000_000_000L, RtsFlags.gcIdleGCDelayTime());
    RtsFlags.resetForTest();
    parse("+RTS", "-V", "-V2", "-RTS");
    eq("pos-bareV-then-V2-idleDelay-kept", 300_000_000L, RtsFlags.gcIdleGCDelayTime());

    // Negative: malformed heap/tick values still refuse fail-closed
    // and leave the normalised view (and stats pointer) untouched.
    RtsFlags.resetForTest();
    parse("+RTS", "-A8m", "-n1m", "-M16m", "-H2m", "-I2", "-sstats.out", "-RTS");
    check("neg-A-garbage-refused", refused("+RTS", "-Afoo", "-RTS"), "accepted");
    eq("neg-A-garbage-minAlloc-unchanged", 2048, RtsFlags.gcMinAllocAreaBlocks());
    eq("neg-A-garbage-nursery-unchanged", 256, RtsFlags.gcNurseryChunkBlocks());
    check("neg-n-garbage-refused", refused("+RTS", "-nfoo", "-RTS"), "accepted");
    eq("neg-n-garbage-nursery-unchanged", 256, RtsFlags.gcNurseryChunkBlocks());
    check("neg-M-garbage-refused", refused("+RTS", "-Mfoo", "-RTS"), "accepted");
    eq("neg-M-garbage-maxHeap-unchanged", 4096, RtsFlags.gcMaxHeapSizeBlocks());
    check("neg-H-garbage-refused", refused("+RTS", "-Hfoo", "-RTS"), "accepted");
    eq("neg-H-garbage-suggest-unchanged", 512, RtsFlags.gcHeapSizeSuggestionBlocks());
    check("neg-V-garbage-refused", refused("+RTS", "-Vfoo", "-RTS"), "accepted");
    eq("neg-V-garbage-idleDelay-unchanged", 2_000_000_000L, RtsFlags.gcIdleGCDelayTime());
    check("neg-statsfile-unchanged-after-refusal",
        refused("+RTS", "-Kfoo", "-RTS")
            && RtsFlags.gcStatsFileAddr() != Addr.nullAddr()
            && RtsFlags.gcGiveStats() == 3,
        "refused token changed stats state");
    RtsFlags.resetForTest();
    parse("+RTS", "-V", "-RTS");
    check("neg-V-garbage-after-bareV-refused", refused("+RTS", "-Vfoo", "-RTS"),
        "accepted");
    eq("neg-V-garbage-after-bareV-idleDelay-zero", 0, RtsFlags.gcIdleGCDelayTime());

    // Addr carrier constructors: malloc(0) is a legal empty allocation;
    // a negative size refuses instead of wrapping to a huge request.
    check("pos-malloc0", MallocOps.malloc(0) != Addr.nullAddr(), "null carrier");
    boolean mallocNeg = false;
    try {
      MallocOps.malloc(-8);
    } catch (IllegalStateException e) {
      mallocNeg = e.getMessage() != null
          && e.getMessage().startsWith("REFUSED: malloc of negative size");
    }
    check("neg-malloc-negative", mallocNeg, "accepted negative size");

    System.out.println("rtsflags-gc-cases " + checks + " failures " + failures);
    if (failures > 0) {
      System.exit(1);
    }
  }
}
