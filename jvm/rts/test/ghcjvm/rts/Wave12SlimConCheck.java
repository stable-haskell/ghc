// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.management.ManagementFactory;
import java.lang.reflect.Field;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.List;

/**
 * Focused checks for the W12-5 slim {@code Con} (32B -&gt; 16-24B) plus the
 * {@code INTLIKE}/{@code CHARLIKE} static box tables.
 *
 * <p>Pins: {@code Con} declares exactly one instance field ({@code info});
 * every shape subclass declares only its payload fields plus the W19-3
 * inline {@code tag} copy on the zero-growth shapes ({@code C0}, {@code
 * W1}, {@code W2}, {@code R2}); per-class heap
 * sizes from field offsets agree with per-thread allocation deltas
 * (16B for {@code C0}/{@code R1}, 24B for {@code W1}/{@code R2} under
 * {@code -XX:+UseCompactObjectHeaders}); {@code boxInt} ({@code -128..255})
 * and {@code boxChar} ({@code 0..255}) share the per-descriptor table
 * (identity, zero allocation, fresh carriers outside the range, {@code
 * Con.make} routing); the {@code guestStatic}/{@code compactOwner} side
 * tables behave per instance, stay pristine for shared boxes, keep fresh
 * region members, and expunge dead entries; and a real {@code copyInto}
 * of scalar boxes keeps members fresh without tainting the shared tables.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave12SlimConCheck}. Prints one PASS/FAIL line per probe
 * plus a deterministic summary line; exits nonzero on any failure.
 */
public final class Wave12SlimConCheck {
  private Wave12SlimConCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  /** Neutral one-word descriptor (never INTLIKE/CHARLIKE). */
  private static final Info WORD_INFO =
      Info.constructor("Slim.Word", 1, new byte[] {Abi.REP_WORD}, new String[] {"word"});
  /** Neutral one-reference descriptor. */
  private static final Info REF_INFO =
      Info.constructor("Slim.Ref", 1, new byte[] {Abi.REP_REF}, new String[] {"lifted"});
  /** Neutral two-reference descriptor. */
  private static final Info REF2_INFO = Info.constructor(
      "Slim.Ref2", 1, new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});
  /** Canonical boxed-Int descriptor (W12-0 identity). */
  private static final Info INT_INFO = Info.constructor(
      "GHC.Internal.Types.I#", 1, new byte[] {Abi.REP_WORD}, new String[] {"word"});
  /** Canonical boxed-Char descriptor (W12-0 identity). */
  private static final Info CHAR_INFO = Info.constructor(
      "GHC.Internal.Types.C#", 1, new byte[] {Abi.REP_WORD}, new String[] {"word"});

  private static long align8(long v) {
    return (v + 7L) & ~7L;
  }

  private static long fieldBytes(Class<?> type, boolean compressedOops) {
    if (type == long.class || type == double.class) {
      return 8;
    }
    if (type == int.class || type == float.class) {
      return 4;
    }
    if (type == short.class || type == char.class) {
      return 2;
    }
    if (type == byte.class || type == boolean.class) {
      return 1;
    }
    return compressedOops ? 4 : 8;
  }

  /**
   * Heap size of {@code cls} from its instance-field inventory (header
   * included). Independent of the allocation counter below: the pinned
   * shapes carry one payload type each, so the total is order-independent.
   */
  private static long layoutSize(Class<?> cls, long header, boolean compressedOops) {
    long payload = 0;
    for (Class<?> k = cls; k != null; k = k.getSuperclass()) {
      for (Field f : k.getDeclaredFields()) {
        if (Modifier.isStatic(f.getModifiers())) {
          continue;
        }
        payload += fieldBytes(f.getType(), compressedOops);
      }
    }
    return align8(header + payload);
  }

  private static com.sun.management.ThreadMXBean allocationBean() {
    return AllocationBean.HOLDER;
  }

  /** Lazily initialized and cached: resolving the MXBean allocates. */
  private static final class AllocationBean {
    static final com.sun.management.ThreadMXBean HOLDER =
        ManagementFactory.getPlatformMXBean(com.sun.management.ThreadMXBean.class);
  }

  private static long allocatedNow() {
    return allocationBean().getCurrentThreadAllocatedBytes();
  }

  /** Only {@code info} may remain as a Con instance field. */
  private static void declaredFieldsPin() {
    List<String> instance = new ArrayList<>();
    for (Field f : Con.class.getDeclaredFields()) {
      if (!Modifier.isStatic(f.getModifiers())) {
        instance.add(f.getName() + ":" + f.getType().getName());
      }
    }
    check("slim.con-fields", instance.equals(List.of("info:ghcjvm.rts.Info")), instance.toString());
    checkShapeFields(Con.C0.class, List.of("tag:int"));
    checkShapeFields(Con.W1.class, List.of("tag:int", "w0:long"));
    checkShapeFields(Con.W2.class, List.of("tag:int", "w0:long", "w1:long"));
    checkShapeFields(Con.R1.class, List.of("r0:java.lang.Object"));
    checkShapeFields(Con.R2.class, List.of("tag:int", "r0:java.lang.Object", "r1:java.lang.Object"));
  }

  private static void checkShapeFields(Class<?> cls, List<String> expected) {
    List<String> instance = new ArrayList<>();
    for (Field f : cls.getDeclaredFields()) {
      if (!Modifier.isStatic(f.getModifiers())) {
        instance.add(f.getName() + ":" + f.getType().getName());
      }
    }
    check("slim.fields-" + cls.getSimpleName(), instance.equals(expected), instance.toString());
  }

  /** True when this JVM runs with {@code -XX:+UseCompactObjectHeaders}. */
  private static boolean useCompactObjectHeaders() throws Exception {
    com.sun.management.HotSpotDiagnosticMXBean diag =
        ManagementFactory.getPlatformMXBean(com.sun.management.HotSpotDiagnosticMXBean.class);
    return Boolean.parseBoolean(diag.getVMOption("UseCompactObjectHeaders").getValue());
  }

  /**
   * Re-run this check in a child JVM with {@code -XX:+UseCompactObjectHeaders}
   * when the launching JVM omitted the flag (e.g. a bare smoke invocation):
   * the 16B/24B slim layout pins below only hold under compact headers, so
   * the check re-execs once and propagates the child status instead of
   * failing on (or silently skipping) the environment. Guarded by the {@code
   * wave12slim.reexec} marker: a child that still lacks the flag fails
   * loudly on the pin instead of forking again.
   */
  private static void reexecWithCompactHeaders() throws Exception {
    String javaBin = System.getProperty("java.home") + java.io.File.separator + "bin"
        + java.io.File.separator + "java";
    List<String> cmd = new ArrayList<>();
    cmd.add(javaBin);
    cmd.add("--enable-native-access=ALL-UNNAMED");
    cmd.add("-XX:+UseCompactObjectHeaders");
    cmd.add("-Xmx1g");
    cmd.add("-Dwave12slim.reexec=1");
    cmd.add("-cp");
    cmd.add(System.getProperty("java.class.path"));
    cmd.add("ghcjvm.rts.Wave12SlimConCheck");
    System.exit(new ProcessBuilder(cmd).inheritIO().start().waitFor());
    throw new IllegalStateException("re-exec did not transfer");
  }

  /** Layout inventory agrees with allocation deltas; absolute 16B/24B under compact headers. */
  private static void heapSizePin() throws Exception {
    boolean compact = useCompactObjectHeaders();
    com.sun.management.HotSpotDiagnosticMXBean diag =
        ManagementFactory.getPlatformMXBean(com.sun.management.HotSpotDiagnosticMXBean.class);
    boolean compressedOops =
        Boolean.parseBoolean(diag.getVMOption("UseCompressedOops").getValue());
    check("slim.compact-headers", compact, "compact=" + compact + " compressedOops=" + compressedOops);
    long header = compact ? 8L : (compressedOops ? 12L : 16L);
    long c0 = layoutSize(Con.C0.class, header, compressedOops);
    long r1 = layoutSize(Con.R1.class, header, compressedOops);
    long w1 = layoutSize(Con.W1.class, header, compressedOops);
    long r2 = layoutSize(Con.R2.class, header, compressedOops);
    check("slim.layout-c0", !compact || c0 == 16L, "c0=" + c0);
    check("slim.layout-r1", !compact || r1 == 16L, "r1=" + r1);
    check("slim.layout-w1", !compact || w1 == 24L, "w1=" + w1);
    check("slim.layout-r2", !compact || r2 == 24L, "r2=" + r2);
    // Sacrificial settle: the first measured loop absorbs one-time thread-
    // local setup (profiling/metadata), so the pinned legs run steady-state.
    settleLoop(200_000);
    allocDeltaPin("slim.alloc-c0", 1_000_000, c0, () -> new Con.C0(WORD_INFO));
    Object payload = new Object();
    allocDeltaPin("slim.alloc-r1", 1_000_000, r1, () -> new Con.R1(REF_INFO, payload));
    allocDeltaPin("slim.alloc-w1", 1_000_000, w1, () -> new Con.W1(WORD_INFO, 7L));
    allocDeltaPin("slim.alloc-r2", 1_000_000, r2, () -> new Con.R2(REF2_INFO, payload, payload));
  }

  private interface Maker {
    Con make();
  }

  /** Unmeasured sacrificial loop: absorbs first-loop thread-local setup. */
  private static void settleLoop(int n) {
    Con[] sink = new Con[n];
    for (int i = 0; i < n; i++) {
      sink[i] = new Con.C0(WORD_INFO);
    }
    long checksum = 0;
    for (int i = 0; i < n; i += 1024) {
      checksum += System.identityHashCode(sink[i]);
    }
    if (checksum == 0x12345678L) {
      System.out.println("unreachable");
    }
  }

  private static void allocDeltaPin(String name, int n, long perObject, Maker maker) {
    for (int round = 0; round < 3; round++) {
      Con[] warm = new Con[4096];
      for (int i = 0; i < warm.length; i++) {
        warm[i] = maker.make();
      }
    }
    Con[] sink = new Con[n];
    allocatedNow();
    long before = allocatedNow();
    for (int i = 0; i < n; i++) {
      sink[i] = maker.make();
    }
    long delta = allocatedNow() - before;
    long checksum = 0;
    for (int i = 0; i < n; i += 1024) {
      checksum += System.identityHashCode(sink[i]);
    }
    check(name, delta == (long) n * perObject,
        "delta=" + delta + " expected=" + ((long) n * perObject) + " chk=" + checksum);
  }

  /** Box tables: identity, zero allocation, boundaries, make routing. */
  private static void boxTablePin() throws Exception {
    check("slim.int-identity", Con.boxInt(INT_INFO, 5L) == Con.boxInt(INT_INFO, 5L), "no sharing");
    check("slim.int-info", Con.boxInt(INT_INFO, 5L).info == INT_INFO, "info drift");
    check("slim.char-identity", Con.boxChar(CHAR_INFO, 65L) == Con.boxChar(CHAR_INFO, 65L),
        "no sharing");
    check("slim.char-info", Con.boxChar(CHAR_INFO, 65L).info == CHAR_INFO, "info drift");
    check("slim.int-lo", Con.boxInt(INT_INFO, -128L) == Con.boxInt(INT_INFO, -128L), "lo edge");
    check("slim.int-hi", Con.boxInt(INT_INFO, 255L) == Con.boxInt(INT_INFO, 255L), "hi edge");
    check("slim.int-below", Con.boxInt(INT_INFO, -129L) != Con.boxInt(INT_INFO, -129L),
        "below shared?!");
    check("slim.int-above", Con.boxInt(INT_INFO, 256L) != Con.boxInt(INT_INFO, 256L),
        "above shared?!");
    check("slim.char-lo", Con.boxChar(CHAR_INFO, 0L) == Con.boxChar(CHAR_INFO, 0L), "lo edge");
    check("slim.char-hi", Con.boxChar(CHAR_INFO, 255L) == Con.boxChar(CHAR_INFO, 255L), "hi edge");
    check("slim.char-above", Con.boxChar(CHAR_INFO, 256L) != Con.boxChar(CHAR_INFO, 256L),
        "above shared?!");
    check("slim.char-neg", Con.boxChar(CHAR_INFO, -1L) != Con.boxChar(CHAR_INFO, -1L),
        "negative shared?!");
    check("slim.int-payload", ((Con.W1) Con.boxInt(INT_INFO, -5L)).w0 == -5L, "payload drift");
    check("slim.make-int",
        Con.make(INT_INFO, new long[] {42L}, new Object[0]) == Con.boxInt(INT_INFO, 42L),
        "make bypasses table");
    check("slim.make-char",
        Con.make(CHAR_INFO, new long[] {65L}, new Object[0]) == Con.boxChar(CHAR_INFO, 65L),
        "make bypasses table");
    Con freshA = Con.make(WORD_INFO, new long[] {7L}, new Object[0]);
    Con freshB = Con.make(WORD_INFO, new long[] {7L}, new Object[0]);
    check("slim.make-neutral-fresh", freshA != freshB && freshA instanceof Con.W1, "aliased?!");
    zeroAllocBoxingPin();
  }

  private static void zeroAllocBoxingPin() {
    for (long v = -128; v <= 255; v++) {
      Con.boxInt(INT_INFO, v);
    }
    for (long c = 0; c <= 255; c++) {
      Con.boxChar(CHAR_INFO, c);
    }
    int n = 1_000_000;
    allocatedNow();
    long before = allocatedNow();
    long sum = 0;
    for (int i = 0; i < n; i++) {
      sum += ((Con.W1) Con.boxInt(INT_INFO, (long) (i % 384) - 128L)).w0;
      sum += ((Con.W1) Con.boxChar(CHAR_INFO, (long) (i & 0xFF))).w0;
    }
    long delta = allocatedNow() - before;
    check("slim.box-zero-alloc", delta == 0L, "delta=" + delta + " sum=" + sum);
  }

  /** Side tables: per-instance behavior, pristine shared boxes, fresh members. */
  private static void sideTablePin() {
    Con a = Con.make(WORD_INFO, new long[] {1L}, new Object[0]);
    Con b = Con.make(WORD_INFO, new long[] {2L}, new Object[0]);
    check("slim.static-fresh-false", !a.isGuestStatic() && !b.isGuestStatic(), "pre-marked?!");
    check("slim.owner-fresh-null", a.compactOwner() == null && b.compactOwner() == null,
        "pre-owned?!");
    a.markGuestStatic();
    check("slim.static-mark", a.isGuestStatic() && !b.isGuestStatic(), "mark leaked");
    Object region = new Object();
    a.setCompactOwner(region);
    check("slim.owner-set", a.compactOwner() == region && b.compactOwner() == null,
        "owner leaked");
    a.setCompactOwner(null);
    check("slim.owner-clear", a.compactOwner() == null, "clear failed");

    Con sharedInt = Con.boxInt(INT_INFO, 9L);
    Con sharedChar = Con.boxChar(CHAR_INFO, 66L);
    check("slim.shared-known",
        Con.isSharedStaticBox(sharedInt) && Con.isSharedStaticBox(sharedChar), "not detected");
    Con nearMiss = new Con.W1(INT_INFO, 9L);
    check("slim.shared-near-miss", !Con.isSharedStaticBox(nearMiss), "fresh W1 flagged?!");
    check("slim.shared-neutral", !Con.isSharedStaticBox(a), "neutral flagged?!");
    sharedInt.markGuestStatic();
    sharedChar.markGuestStatic();
    check("slim.shared-static-pristine",
        !sharedInt.isGuestStatic() && !sharedChar.isGuestStatic(), "shared box marked?!");
    sharedInt.setCompactOwner(region);
    sharedChar.setCompactOwner(region);
    check("slim.shared-owner-pristine",
        sharedInt.compactOwner() == null && sharedChar.compactOwner() == null, "shared box owned?!");
  }

  /** Dead side-table entries never leak: weak keys/values expunge on writes. */
  private static void sideTableExpiryPin() throws Exception {
    Field statics = Con.class.getDeclaredField("GUEST_STATICS");
    statics.setAccessible(true);
    Field owners = Con.class.getDeclaredField("COMPACT_OWNERS");
    owners.setAccessible(true);
    @SuppressWarnings("unchecked")
    java.util.Map<?, ?> staticMap = (java.util.Map<?, ?>) statics.get(null);
    @SuppressWarnings("unchecked")
    java.util.Map<?, ?> ownerMap = (java.util.Map<?, ?>) owners.get(null);
    Con live = Con.make(WORD_INFO, new long[] {3L}, new Object[0]);
    Object liveRegion = new Object();
    live.markGuestStatic();
    live.setCompactOwner(liveRegion);
    // Settle leftovers from earlier legs (their frames are gone), then baseline.
    // HotSpot's ReferenceHandler enqueues cleared WeakReferences asynchronously
    // AFTER System.gc() returns, so a zero-sleep loop can sample the baseline
    // while a dead entry (e.g. sideTablePin's marked `a`) is still queued:
    // baseline reads high, the 20k growth loop expunges it mid-loop, and all
    // three expiry legs fail together. Poll with GC + sleep until the write-
    // side expunge has drained the queues (bounded; a real leak still fails
    // the `== 1` pin below). Re-touching `live` on every round both keeps it
    // present and triggers expungeStatics/expungeOwners.
    for (int round = 0; round < 20; round++) {
      System.gc();
      try {
        Thread.sleep(50);
      } catch (InterruptedException ignored) {
        Thread.currentThread().interrupt();
      }
      live.markGuestStatic();
      live.setCompactOwner(liveRegion);
      if (staticMap.size() == 1 && ownerMap.size() == 1) {
        break;
      }
    }
    int staticBase = staticMap.size();
    int ownerBase = ownerMap.size();
    check("slim.expiry-base", staticBase == 1 && ownerBase == 1,
        "static=" + staticBase + " owner=" + ownerBase);
    // Hold every temp (and its region) so no collection mid-growth: exact +20000.
    List<Con> holders = new ArrayList<>(20_000);
    List<Object> regionHolders = new ArrayList<>(20_000);
    for (int i = 0; i < 20_000; i++) {
      Con tmp = Con.make(WORD_INFO, new long[] {i}, new Object[0]);
      Object tmpRegion = new Object();
      tmp.markGuestStatic();
      tmp.setCompactOwner(tmpRegion);
      holders.add(tmp);
      regionHolders.add(tmpRegion);
    }
    check("slim.expiry-grew", staticMap.size() == staticBase + 20_000
        && ownerMap.size() == ownerBase + 20_000,
        "static=" + staticMap.size() + " owner=" + ownerMap.size());
    holders.clear();
    regionHolders.clear();
    boolean settled = false;
    for (int round = 0; round < 20 && !settled; round++) {
      System.gc();
      try {
        Thread.sleep(50);
      } catch (InterruptedException ignored) {
        Thread.currentThread().interrupt();
      }
      live.markGuestStatic();
      live.setCompactOwner(liveRegion);
      settled = staticMap.size() == staticBase && ownerMap.size() == ownerBase;
    }
    check("slim.expiry-swept", settled,
        "static=" + staticMap.size() + "/" + staticBase + " owner=" + ownerMap.size() + "/"
            + ownerBase);
    check("slim.expiry-live-static", live.isGuestStatic(), "live entry lost");
    check("slim.expiry-live-owner", live.compactOwner() == liveRegion, "live edge lost");
  }

  /**
   * Real copyInto of scalar boxes: every copy is a fresh owned carrier
   * (never the shared {@code INTLIKE}/{@code CHARLIKE} box), recorded as
   * a member with its region edge, while the shared boxes stay pristine.
   */
  private static void compactScalarPin() {
    Object region = CompactRegionOps.newRegion(0);
    CompactGraphStorage storage = new CompactGraphStorage(region);
    Fiber f = new Fiber(1000, 1000, false);
    Con src = new Con.W1(INT_INFO, 7L);
    int status = CompactGraphOps.copyInto(f, region, src, CompactGraphOps.FLAG_SHARING);
    check("slim.copy-status", status == Abi.RETURN, "status=" + status);
    Object result = f.r[0];
    check("slim.copy-fresh",
        result instanceof Con.W1 && result != Con.boxInt(INT_INFO, 7L),
        "copy aliased the shared box");
    check("slim.copy-payload",
        result instanceof Con.W1 w && w.w0 == 7L, "payload drift");
    check("slim.copy-owned", CompactGraphOps.regionOf(result) == region, "copy unowned");
    check("slim.copy-member",
        result instanceof Con c && storage.isMember(c), "copy not recorded");
    check("slim.copy-member-count", storage.memberCount() == 1,
        "members=" + storage.memberCount());
    check("slim.copy-shared-pristine",
        Con.boxInt(INT_INFO, 7L).compactOwner() == null
            && !Con.boxInt(INT_INFO, 7L).isGuestStatic(),
        "shared box tainted");

    Con csrc = new Con.W1(CHAR_INFO, 65L);
    Fiber g = new Fiber(1000, 1000, false);
    int gstatus = CompactGraphOps.copyInto(g, region, csrc, CompactGraphOps.FLAG_SHARING);
    check("slim.copy-char-status", gstatus == Abi.RETURN, "status=" + gstatus);
    check("slim.copy-char-fresh",
        g.r[0] instanceof Con.W1 && g.r[0] != Con.boxChar(CHAR_INFO, 65L),
        "char copy aliased the shared box");
    check("slim.copy-char-owned", CompactGraphOps.regionOf(g.r[0]) == region,
        "char copy unowned");
    check("slim.copy-char-member",
        g.r[0] instanceof Con c && storage.isMember(c), "char copy not recorded");
    check("slim.copy-char-members", storage.memberCount() == 2,
        "members=" + storage.memberCount());
    check("slim.copy-char-pristine",
        Con.boxChar(CHAR_INFO, 65L).compactOwner() == null
            && !Con.boxChar(CHAR_INFO, 65L).isGuestStatic(),
        "shared char box tainted");
  }

  public static void main(String[] args) throws Exception {
    if (!ManagementFactory.getPlatformMXBean(com.sun.management.ThreadMXBean.class)
        .isThreadAllocatedMemorySupported()) {
      System.out.println("FAIL slim.alloc-supported: thread allocated memory unsupported");
      System.exit(1);
    }
    if (!useCompactObjectHeaders() && !"1".equals(System.getProperty("wave12slim.reexec"))) {
      reexecWithCompactHeaders();
    }
    declaredFieldsPin();
    heapSizePin();
    boxTablePin();
    sideTablePin();
    sideTableExpiryPin();
    compactScalarPin();
    System.out.println("wave12-slim-con-cases " + passed);
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
