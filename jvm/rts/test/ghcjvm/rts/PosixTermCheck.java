// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeUnit;

/**
 * FFI-B direct checks (Goal 0024 Hello FFI frontier): the frozen {@link
 * PosixTermOps} surface against pinned C semantics. Memory legs pin the
 * header-derived layouts (Darwin SDK 15.4, see {@link PosixTermOps} for
 * sys/stat.h and sys/cdefs.h hashes; Linux rows are test branches, not
 * qualification proof); syscall legs pin errno coupling, boundary values,
 * and the strict sigprocmask restore discipline. Every expected value is
 * a hardcoded bit pattern or a pinned header constant; this probe
 * consults no oracle file and invents no tolerance. Run narrow:
 * {@code javac --release 25 -Xlint:all -Werror} and
 * {@code java --enable-native-access=ALL-UNNAMED -Xmx1g -Xverify:all}.
 *
 * <p>Child mode {@code --probe-native-access} exercises only the gate (no
 * selection, no library load). Prints {@code ACCESS-GRANTED} and exits 0
 * when native access is granted, or {@code ACCESS-DENIED: REFUSED...}
 * and exits 2 on denial. {@code --no-denied-spawn} runs the suite minus
 * the nested spawn for deny-fork sandboxes.
 *
 * <p>Signal-number legs are platform-branched where C differs: Darwin
 * ({@code NSIG=32}, {@code SIG_BLOCK=1}) vs Linux ({@code _NSIG=65},
 * {@code SIG_BLOCK=0}). Darwin-observed libc quirks outside the pinned
 * contract ({@code sigaddset(0)} silent success, {@code sigaddset(32)}
 * success) are reported, never asserted.
 *
 * <p>fstat resolves to the platform's exact native symbol ({@code
 * fstat$INODE64} on Darwin x86_64, bare {@code fstat} elsewhere) with
 * the pinned 144-byte layout; all native legs run on every pinned LP64
 * profile. The resolved symbol is printed for provenance.
 */
public final class PosixTermCheck {
  private PosixTermCheck() {}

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

  private static byte pattern(int i) {
    return (byte) (i * 31 + 11);
  }

  public static void main(String[] args) {
    if (args.length > 0 && "--probe-native-access".equals(args[0])) {
      probeNativeAccess();
      return;
    }
    boolean allowSpawn = !(args.length > 0 && "--no-denied-spawn".equals(args[0]));
    memoryWithoutSelection();
    syscallRefusedBeforeSelection();
    nativeAccessGate(allowSpawn);
    visibility();
    selectNative();
    bindings();
    lflagLegs();
    termiosConstLegs();
    termiosSizeLegs();
    ccAddrLegs();
    statFieldLegs();
    sIsregInputLegs();
    memoryRefusalLegs();
    fstatLegs();
    tcgetattrLegs();
    tcsetattrLegs();
    sigemptysetLegs();
    sigaddsetLegs();
    sigprocmaskLegs();
    outputTargetLegs();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("posix-term-cases " + passed);
  }

  /**
   * Child-mode gate probe (no selection, no library load). Prints
   * {@code ACCESS-GRANTED} and exits 0 when granted, or {@code
   * ACCESS-DENIED: ...} and exits 2 on denial.
   */
  private static void probeNativeAccess() {
    try {
      PosixTermOps.requireNativeAccess();
    } catch (IllegalStateException e) {
      System.out.println("ACCESS-DENIED: " + e.getMessage());
      System.exit(2);
      return;
    }
    System.out.println("ACCESS-GRANTED");
    System.exit(0);
  }

  /** Memory helpers work before (and without) native-profile selection. */
  private static void memoryWithoutSelection() {
    boolean ok = true;
    String detail = "";
    try (NativeSegment seg = new NativeSegment(PosixTermOps.termiosSize())) {
      Addr base = seg.addr(0);
      PosixTermOps.pokeLflag(base, 0xA5A5L);
      ok &= PosixTermOps.lflag(base) == (0xA5A5L & widthMask());
      Addr cc = PosixTermOps.ccAddr(base);
      ok &= cc.owner == seg && cc.token == PosixTermOps.ccOff();
      if (!ok) {
        detail = "termios memory legs failed pre-selection";
      }
    } catch (RuntimeException e) {
      ok = false;
      detail = "threw pre-selection: " + e;
    }
    try (NativeSegment seg = new NativeSegment(PosixTermOps.statStructSize())) {
      Addr base = seg.addr(0);
      seg.setLong(PosixTermOps.stSizeOff(), 12345L);
      ok &= PosixTermOps.statSize(base) == 12345L;
      if (PosixTermOps.stModeWidth() == 2) {
        seg.setShort(PosixTermOps.stModeOff(), (short) 0x81A4);
        ok &= PosixTermOps.statMode(base) == 0x81A4;
      } else {
        seg.setInt(PosixTermOps.stModeOff(), 0x81A4);
        ok &= PosixTermOps.statMode(base) == 0x81A4;
      }
      if (!ok && detail.isEmpty()) {
        detail = "stat memory legs failed pre-selection";
      }
    } catch (RuntimeException e) {
      ok = false;
      detail = "threw pre-selection: " + e;
    }
    check("memory.preselection", ok, detail);
  }

  /** The five syscall helpers refuse until the native profile is selected. */
  private static void syscallRefusedBeforeSelection() {
    try (NativeSegment seg = new NativeSegment(256)) {
      Addr buf = seg.addr(0);
      checkRefused(
          "select.fstat-refused",
          () -> PosixTermOps.fstat(1L, buf),
          "native profile");
      checkRefused(
          "select.tcgetattr-refused",
          () -> PosixTermOps.tcgetattr(1L, buf),
          "native profile");
      checkRefused(
          "select.sigemptyset-refused", () -> PosixTermOps.sigemptyset(buf), "native profile");
      checkRefused(
          "select.sigaddset-refused",
          () -> PosixTermOps.sigaddset(buf, 22L),
          "native profile");
      checkRefused(
          "select.sigprocmask-refused",
          () -> PosixTermOps.sigprocmask(PosixTermOps.sigBlock(), null, buf),
          "native profile");
    }
  }

  private interface Throwing {
    void run();
  }

  private static void checkRefused(String name, Throwing body, String want) {
    boolean refused = false;
    String detail = "no refusal";
    try {
      body.run();
    } catch (IllegalStateException | IndexOutOfBoundsException e) {
      refused = String.valueOf(e.getMessage()).contains(want);
      detail = String.valueOf(e.getMessage());
    }
    check(name, refused, detail);
  }

  /**
   * The native-access gate fails closed. In-process it must pass under
   * the required flag; a subprocess deliberately launched without the
   * flag must refuse loudly (exit 2, {@code REFUSED} on stdout). Neither
   * leg loads the native library.
   */
  private static void nativeAccessGate(boolean allowSpawn) {
    boolean granted = false;
    String grantDetail = "";
    try {
      PosixTermOps.requireNativeAccess();
      granted = true;
    } catch (IllegalStateException e) {
      grantDetail = String.valueOf(e.getMessage());
    }
    check("gate.inprocess-granted", granted,
        "gate refused despite --enable-native-access: " + grantDetail);
    if (!allowSpawn) {
      return;
    }
    String javaBin = System.getProperty("java.home") + "/bin/java";
    String classpath = System.getProperty("java.class.path");
    List<String> cmd = List.of(javaBin, "-Xmx1g", "-Xverify:all", "-cp", classpath,
        "ghcjvm.rts.PosixTermCheck", "--probe-native-access");
    Process child = null;
    boolean ran = false;
    int exit = -1;
    String out = "";
    String spawnDetail = "";
    try {
      ProcessBuilder pb = new ProcessBuilder(cmd);
      pb.redirectErrorStream(true);
      child = pb.start();
      if (!child.waitFor(60, TimeUnit.SECONDS)) {
        spawnDetail = "child timed out after 60s";
      } else {
        exit = child.exitValue();
        out = new String(child.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
        ran = true;
      }
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      spawnDetail = "interrupted: " + e;
    } catch (Exception e) {
      spawnDetail = "cannot launch child: " + e;
    } finally {
      if (child != null && child.isAlive()) {
        child.destroy();
        boolean reaped = false;
        try {
          reaped = child.waitFor(5, TimeUnit.SECONDS);
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
        }
        if (!reaped) {
          child.destroyForcibly();
          try {
            reaped = child.waitFor(5, TimeUnit.SECONDS);
          } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
          }
        }
        if (reaped) {
          exit = child.exitValue();
          spawnDetail += " (reaped; exit=" + exit + ")";
        } else {
          spawnDetail += " (child still alive after forcible destroy)";
        }
      }
    }
    if (!ran) {
      check("gate.child-denied", false, spawnDetail);
      return;
    }
    String env = "JAVA_TOOL_OPTIONS=" + System.getenv("JAVA_TOOL_OPTIONS")
        + " JDK_JAVA_OPTIONS=" + System.getenv("JDK_JAVA_OPTIONS");
    if (exit == 0 && out.contains("ACCESS-GRANTED")) {
      check("gate.child-denied", false,
          "child granted without the flag; environment leak (" + env + ")");
      return;
    }
    boolean denied = exit == 2 && out.contains("ACCESS-DENIED") && out.contains("REFUSED");
    check("gate.child-denied", denied, "exit=" + exit + " out=" + out.trim() + " (" + env + ")");
  }

  /** The frozen facade methods are public (const legs ride alongside). */
  private static void visibility() {
    String[] pub = {
      "lflag", "pokeLflag", "ccAddr", "statSize", "statMode", "fstat", "tcgetattr",
      "sigemptyset", "sigaddset", "sigprocmask", "sigBlock", "tcsetattr",
    };
    boolean allPublic = true;
    for (String name : pub) {
      boolean found = false;
      for (var m : PosixTermOps.class.getMethods()) {
        if (m.getName().equals(name) && m.getDeclaringClass() == PosixTermOps.class) {
          found = true;
        }
      }
      allPublic &= found;
    }
    check("visibility.facade-public", allPublic, "a frozen facade method is not public");
    String leaked =
        publicLookup("selectNativeProfile")
            + publicLookup("isNativeProfile")
            + publicLookup("requireNativeAccess")
            + publicLookup("boundLibrary")
            + publicLookup("symbolTable")
            + publicLookup("resolvedSymbol")
            + publicLookup("isDarwinX86_64")
            + publicLookup("layout")
            + publicLookup("layoutName")
            + publicLookup("termiosSize");
    check("visibility.selectors-confined", leaked.isEmpty(), leaked);
    String confinedLeak = "";
    for (var m : PosixTermOps.class.getMethods()) {
      if (m.getDeclaringClass() != PosixTermOps.class) {
        continue;
      }
      if (m.getName().equals("symbolAddress")
          || m.getName().equals("resolvedSymbol")
          || m.getName().equals("isDarwinX86_64")) {
        confinedLeak += m.getName() + " is public (must be package-private); ";
      }
    }
    check("visibility.symbolAddress-confined", confinedLeak.isEmpty(), confinedLeak);
  }

  private static String publicLookup(String name) {
    try {
      PosixTermOps.class.getMethod(name);
    } catch (NoSuchMethodException e) {
      return "";
    }
    return name + " is public (must be package-private)";
  }

  /** One-way selection plus runtime identity record. */
  private static void selectNative() {
    try {
      PosixTermOps.selectNativeProfile();
    } catch (IllegalStateException e) {
      check("select.native", false, e.getMessage());
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    check("select.native", PosixTermOps.isNativeProfile(), "selection did not latch");
    PosixTermOps.selectNativeProfile();
    check("select.idempotent", PosixTermOps.isNativeProfile(), "second select unset");
    System.out.println("info os.name=" + System.getProperty("os.name"));
    System.out.println("info os.arch=" + System.getProperty("os.arch"));
    System.out.println("info java.version=" + System.getProperty("java.version"));
    System.out.println("info layout=" + PosixTermOps.layoutName());
    System.out.println("info library=" + PosixTermOps.boundLibrary());
  }

  /** All six frozen symbols resolve to nonzero addresses. */
  private static void bindings() {
    List<String> table = PosixTermOps.symbolTable();
    boolean shape =
        table.equals(
            List.of("fstat", "tcgetattr", "sigemptyset", "sigaddset", "sigprocmask", "tcsetattr"));
    check("bind.table-frozen", shape, String.valueOf(table));
    boolean allBound = true;
    for (String symbol : table) {
      long addr = PosixTermOps.symbolAddress(symbol);
      String nativeName = PosixTermOps.resolvedSymbol(symbol);
      System.out.println("bind " + symbol + " 0x" + Long.toHexString(addr)
          + (nativeName.equals(symbol) ? "" : " (native " + nativeName + ")"));
      allBound &= addr != 0L;
    }
    check("bind.6-nonzero", allBound, "a symbol bound to address 0");
    String fstatNative = PosixTermOps.resolvedSymbol("fstat");
    boolean fstatProvenance =
        PosixTermOps.isDarwinX86_64() ? fstatNative.equals("fstat$INODE64")
            : fstatNative.equals("fstat");
    System.out.println("info fstat.resolved=" + fstatNative);
    check("bind.fstat-resolved", fstatProvenance, "resolved=" + fstatNative);
    boolean unknown = false;
    try {
      PosixTermOps.symbolAddress("tcflow");
    } catch (IllegalArgumentException e) {
      unknown = true;
    }
    check("bind.unknown-rejected", unknown, "tcflow resolved or wrong error");
  }

  private static long widthMask() {
    return PosixTermOps.lflagWidth() == 8 ? 0xFFFFFFFFFFFFFFFFL : 0xFFFFFFFFL;
  }

  private static void lflagLegs() {
    long mask = widthMask();
    long[] values = {0L, 1L, 0xFFFFFFFFL, 0x123456789ABCDEF0L & mask, mask};
    for (long baseOff : new long[] {0L, 16L}) {
      try (NativeSegment seg = new NativeSegment(16 + PosixTermOps.termiosSize())) {
        Addr base = seg.addr(baseOff);
        boolean roundTrip = true;
        for (long v : values) {
          PosixTermOps.pokeLflag(base, v);
          roundTrip &= PosixTermOps.lflag(base) == (v & mask);
        }
        check("lflag.roundtrip@" + baseOff, roundTrip, "poke/read mismatch");
      }
    }
    // Truncation matches the C assignment width.
    try (NativeSegment seg = new NativeSegment(PosixTermOps.termiosSize())) {
      Addr base = seg.addr(0);
      PosixTermOps.pokeLflag(base, 0x1_00000001L);
      long expect = PosixTermOps.lflagWidth() == 8 ? 0x1_00000001L : 1L;
      check("lflag.truncation", PosixTermOps.lflag(base) == expect,
          "got 0x" + Long.toHexString(PosixTermOps.lflag(base)));
    }
    // Neighbour isolation: only the c_lflag bytes change.
    try (NativeSegment seg = new NativeSegment(PosixTermOps.termiosSize())) {
      int size = PosixTermOps.termiosSize();
      for (int i = 0; i < size; i++) {
        seg.setByte(i, pattern(i));
      }
      Addr base = seg.addr(0);
      PosixTermOps.pokeLflag(base, 0L);
      boolean isolated = true;
      int off = PosixTermOps.lflagOff();
      int width = PosixTermOps.lflagWidth();
      for (int i = 0; i < size; i++) {
        boolean inField = i >= off && i < off + width;
        isolated &= inField ? seg.getByte(i) == 0 : seg.getByte(i) == pattern(i);
      }
      check("lflag.isolation", isolated, "poke touched neighbours");
    }
    // Pure memory op: errno preserved.
    try (NativeSegment seg = new NativeSegment(PosixTermOps.termiosSize())) {
      Addr base = seg.addr(0);
      DeviceErrno.set(DeviceErrno.EIO);
      PosixTermOps.pokeLflag(base, 7L);
      long v = PosixTermOps.lflag(base);
      check("lflag.errno-preserved", v == 7L && DeviceErrno.get() == DeviceErrno.EIO,
          "v=" + v + " errno=" + DeviceErrno.get());
    }
    // Pinned offsets against the header derivation.
    String layout = PosixTermOps.layoutName();
    boolean pins;
    if (layout.startsWith("darwin")) {
      pins = PosixTermOps.termiosSize() == 72
          && PosixTermOps.lflagOff() == 24
          && PosixTermOps.lflagWidth() == 8
          && PosixTermOps.ccOff() == 32
          && PosixTermOps.ccLen() == 20;
    } else {
      pins = PosixTermOps.termiosSize() == 60
          && PosixTermOps.lflagOff() == 12
          && PosixTermOps.lflagWidth() == 4
          && PosixTermOps.ccOff() == 17
          && PosixTermOps.ccLen() == 32;
    }
    check("lflag.layout-pins", pins, "layout=" + layout);
  }

  private static void termiosConstLegs() {
    // Pinned per profile: Darwin from host sys/termios.h probe
    // (ICANON=256 ECHO=8 VMIN=16 VTIME=17 TCSANOW=0); Linux from
    // pinned glibc 2.42 bits (ICANON=2 ECHO=8 VMIN=6 VTIME=5 TCSANOW=0).
    boolean darwin = PosixTermOps.layoutName().startsWith("darwin");
    int[] expect = darwin ? new int[] {256, 8, 16, 17, 0, 22, 1, 3} : new int[] {2, 8, 6, 5, 0, 22, 0, 2};
    String[] names = {"icanon", "echo", "vmin", "vtime", "tcsanow", "sigttou", "sigBlock", "sigSetmask"};
    int[] got = {
      PosixTermOps.icanon(), PosixTermOps.echo(), PosixTermOps.vmin(),
      PosixTermOps.vtime(), PosixTermOps.tcsanow(), PosixTermOps.sigttou(),
      PosixTermOps.sigBlock(), PosixTermOps.sigSetmask()
    };
    for (int i = 0; i < names.length; i++) {
      check("termiosconst." + names[i], got[i] == expect[i],
          "got=" + got[i] + " want=" + expect[i]);
    }
    // Legs are pure constants: errno untouched.
    DeviceErrno.set(DeviceErrno.EPIPE);
    PosixTermOps.icanon();
    PosixTermOps.echo();
    PosixTermOps.vmin();
    PosixTermOps.vtime();
    PosixTermOps.tcsanow();
    PosixTermOps.sigttou();
    PosixTermOps.sigBlock();
    PosixTermOps.sigSetmask();
    check("termiosconst.errno-untouched", DeviceErrno.get() == DeviceErrno.EPIPE,
        "errno=" + DeviceErrno.get());
  }

  private static void termiosSizeLegs() {
    // Pinned per profile from the Layout ctors (struct sizes) and
    // BUFSIZ probes (Darwin 1024 host stdio.h, Linux 8192 glibc).
    boolean darwin = PosixTermOps.layoutName().startsWith("darwin");
    long[] expect = darwin ? new long[] {72, 144, 4, 1024} : new long[] {60, 144, 128, 8192};
    String[] names = {"sizeofTermios", "sizeofStat", "sizeofSigset", "bufsiz"};
    long[] got = {
      PosixTermOps.sizeofTermios(), PosixTermOps.sizeofStat(),
      PosixTermOps.sizeofSigset(), PosixTermOps.bufsiz()
    };
    for (int i = 0; i < names.length; i++) {
      check("termsize." + names[i], got[i] == expect[i],
          "got=" + got[i] + " want=" + expect[i]);
    }
    DeviceErrno.set(DeviceErrno.EPIPE);
    PosixTermOps.sizeofTermios();
    PosixTermOps.sizeofStat();
    PosixTermOps.sizeofSigset();
    PosixTermOps.bufsiz();
    check("termsize.errno-untouched", DeviceErrno.get() == DeviceErrno.EPIPE,
        "errno=" + DeviceErrno.get());
  }

  private static void ccAddrLegs() {
    for (long baseOff : new long[] {0L, 16L}) {
      try (NativeSegment seg = new NativeSegment(16 + PosixTermOps.termiosSize())) {
        for (int i = 0; i < seg.byteSize(); i++) {
          seg.setByte(i, pattern(i));
        }
        Addr base = seg.addr(baseOff);
        Addr cc = PosixTermOps.ccAddr(base);
        boolean identity =
            cc.profile() == Addr.Profile.NATIVE && cc.owner == seg
                && cc.token == baseOff + PosixTermOps.ccOff();
        check("ccAddr.identity@" + baseOff, identity,
            "profile=" + cc.profile() + " token=" + cc.token);
        // Writes through the retained owner land in the c_cc array.
        int len = PosixTermOps.ccLen();
        cc.writeInt8Off(0, (byte) 0x41);
        cc.writeInt8Off(len - 1, (byte) 0x42);
        boolean placed = seg.getByte(baseOff + PosixTermOps.ccOff()) == (byte) 0x41
            && seg.getByte(baseOff + PosixTermOps.ccOff() + len - 1) == (byte) 0x42;
        check("ccAddr.placement@" + baseOff, placed, "c_cc bytes misplaced");
      }
    }
    // Verified FULL c_cc span (FIX 4): the same-owner result is refused
    // unless [base+c_cc, base+c_cc+NCCS) lies fully in-span (not one byte).
    try (NativeSegment seg = new NativeSegment(1)) {
      checkRefused("ccAddr.short-refused", () -> PosixTermOps.ccAddr(seg.addr(0)), "REFUSED");
    }
    int ccOff = PosixTermOps.ccOff();
    int ccLen = PosixTermOps.ccLen();
    try (NativeSegment seg = new NativeSegment(ccOff + ccLen - 1)) {
      checkRefused(
          "ccAddr.one-short-refused", () -> PosixTermOps.ccAddr(seg.addr(0)), "REFUSED");
    }
    try (NativeSegment seg = new NativeSegment(ccOff + ccLen)) {
      for (int i = 0; i < seg.byteSize(); i++) {
        seg.setByte(i, pattern(i));
      }
      Addr cc = PosixTermOps.ccAddr(seg.addr(0));
      boolean identity = cc.owner == seg && cc.token == ccOff;
      cc.writeInt8Off(0, (byte) 0x41);
      cc.writeInt8Off(ccLen - 1, (byte) 0x42);
      boolean fullSpan = seg.getByte(ccOff) == (byte) 0x41
          && seg.getByte(ccOff + ccLen - 1) == (byte) 0x42
          && cc.readInt8Off(0) == (byte) 0x41
          && cc.readInt8Off(ccLen - 1) == (byte) 0x42;
      check("ccAddr.exact-full-span", identity && fullSpan,
          "identity=" + identity + " fullSpan=" + fullSpan);
    }
    // Boundary (FIELD-span contract, no full-struct expansion): only the
    // final c_cc array span is validated. A negative base such as
    // seg.addr(-ccOff) reaches final offset 0 and passes when the array
    // fits; the termios base itself is not checked. Documented here and
    // in PosixTermOps.ccAddr; later accesses use whole-owner bounds.
  }

  private static void statFieldLegs() {
    // st_size round-trips the full signed 64-bit range on every platform.
    try (NativeSegment seg = new NativeSegment(PosixTermOps.statStructSize())) {
      Addr base = seg.addr(0);
      boolean roundTrip = true;
      for (long v : new long[] {0L, 1L, -1L, Long.MIN_VALUE, Long.MAX_VALUE, 0x123456789ABCDEF0L}) {
        seg.setLong(PosixTermOps.stSizeOff(), v);
        roundTrip &= PosixTermOps.statSize(base) == v;
      }
      check("statSize.roundtrip", roundTrip, "st_size mismatch");
    }
    // st_mode width and zero-extension per platform.
    try (NativeSegment seg = new NativeSegment(PosixTermOps.statStructSize())) {
      Addr base = seg.addr(0);
      boolean modes;
      if (PosixTermOps.stModeWidth() == 2) {
        seg.setShort(PosixTermOps.stModeOff(), (short) 0xFFFF);
        boolean ext = PosixTermOps.statMode(base) == 0xFFFF;
        seg.setShort(PosixTermOps.stModeOff(), (short) 0100644);
        modes = ext && PosixTermOps.statMode(base) == 0100644;
      } else {
        seg.setInt(PosixTermOps.stModeOff(), 0xFFFFFFFF);
        boolean full = PosixTermOps.statMode(base) == 0xFFFFFFFF;
        seg.setInt(PosixTermOps.stModeOff(), 0100644);
        modes = full && PosixTermOps.statMode(base) == 0100644;
      }
      check("statMode.width", modes, "st_mode width/extension wrong");
    }
    // Token-relative reads at a nonzero base.
    try (NativeSegment seg = new NativeSegment(16 + PosixTermOps.statStructSize())) {
      Addr base = seg.addr(16);
      seg.setLong(16 + PosixTermOps.stSizeOff(), 987654321L);
      boolean ok = PosixTermOps.statSize(base) == 987654321L;
      check("statSize.base16", ok, "nonzero-base read wrong");
    }
    // Pure memory ops: errno preserved.
    try (NativeSegment seg = new NativeSegment(PosixTermOps.statStructSize())) {
      Addr base = seg.addr(0);
      DeviceErrno.set(DeviceErrno.EINTR);
      PosixTermOps.statSize(base);
      PosixTermOps.statMode(base);
      check("statFields.errno-preserved", DeviceErrno.get() == DeviceErrno.EINTR,
          "errno=" + DeviceErrno.get());
    }
    // Pinned offsets against the header derivation.
    String layout = PosixTermOps.layoutName();
    boolean pins;
    if (layout.startsWith("darwin")) {
      pins = PosixTermOps.statStructSize() == 144
          && PosixTermOps.stModeOff() == 4
          && PosixTermOps.stModeWidth() == 2
          && PosixTermOps.stSizeOff() == 96;
    } else if (layout.equals("linux-x86_64")) {
      pins = PosixTermOps.statStructSize() == 144
          && PosixTermOps.stModeOff() == 24
          && PosixTermOps.stModeWidth() == 4
          && PosixTermOps.stSizeOff() == 48;
    } else {
      pins = PosixTermOps.statStructSize() == 128
          && PosixTermOps.stModeOff() == 16
          && PosixTermOps.stModeWidth() == 4
          && PosixTermOps.stSizeOff() == 48;
    }
    check("statFields.layout-pins", pins, "layout=" + layout);
  }

  /**
   * S_ISREG input verification (the coordinator pure-inlines the ZC8
   * fold): the mode values {@link PosixTermOps#statMode} delivers feed
   * the pinned C formula {@code ((m & 0170000) == 0100000)} exactly.
   */
  private static void sIsregInputLegs() {
    int[][] rows = {
      {0100644, 1}, {0100000, 1}, {0040755, 0}, {0020000, 0}, {0060000, 0},
      {0010000, 0}, {0120000, 0}, {0140000, 0}, {0, 0}, {0xFFF, 0},
    };
    try (NativeSegment seg = new NativeSegment(PosixTermOps.statStructSize())) {
      Addr base = seg.addr(0);
      boolean allOk = true;
      for (int[] row : rows) {
        int mode = row[0];
        if (PosixTermOps.stModeWidth() == 2) {
          seg.setShort(PosixTermOps.stModeOff(), (short) mode);
        } else {
          seg.setInt(PosixTermOps.stModeOff(), mode);
        }
        int got = PosixTermOps.statMode(base);
        // Pinned C formula: ((m & S_IFMT) == S_IFREG).
        int isreg = ((got & 0170000) == 0100000) ? 1 : 0;
        int expect = (((mode & 0170000) == 0100000) ? 1 : 0);
        allOk &= got == mode && isreg == expect && isreg == row[1];
      }
      check("sIsreg.inputs", allOk, "statMode/formula mismatch");
    }
  }

  /** Memory-helper refusal legs: bad Addr classes and short spans. */
  private static void memoryRefusalLegs() {
    // A closed owner cannot be re-wrapped through the checked factory, so
    // build the stale Addr through an open segment first, then close it.
    NativeSegment doomed = new NativeSegment(256);
    Addr stale = doomed.addr(0);
    doomed.close();
    try (NativeSegment seg = new NativeSegment(8)) {
      Addr shortAddr = seg.addr(0);
      Addr pure = Addr.pure(7L);
      Addr nullAddr = Addr.nullAddr();
      Addr stat = Addr.staticBytes(new byte[] {1, 2, 3});
      checkRefused("memory.lflag-null", () -> PosixTermOps.lflag(null), "null Addr");
      checkRefused("memory.lflag-pure", () -> PosixTermOps.lflag(pure), "native Addr");
      checkRefused("memory.lflag-nulladdr", () -> PosixTermOps.lflag(nullAddr), "native Addr");
      checkRefused("memory.lflag-static", () -> PosixTermOps.lflag(stat), "native Addr");
      checkRefused("memory.lflag-closed", () -> PosixTermOps.lflag(stale), "closed");
      checkRefused("memory.lflag-short", () -> PosixTermOps.lflag(shortAddr), "REFUSED");
      checkRefused("memory.poke-closed", () -> PosixTermOps.pokeLflag(stale, 1L), "closed");
      checkRefused("memory.poke-short", () -> PosixTermOps.pokeLflag(shortAddr, 1L), "REFUSED");
      checkRefused("memory.cc-closed", () -> PosixTermOps.ccAddr(stale), "closed");
      checkRefused("memory.cc-pure", () -> PosixTermOps.ccAddr(pure), "native Addr");
      checkRefused("memory.statSize-short", () -> PosixTermOps.statSize(shortAddr), "REFUSED");
      checkRefused("memory.statMode-pure", () -> PosixTermOps.statMode(pure), "native Addr");
      checkRefused("memory.statMode-closed", () -> PosixTermOps.statMode(stale), "closed");
    }
  }

  private static void fstatLegs() {
    System.out.println("info fstat.native=" + PosixTermOps.resolvedSymbol("fstat"));
    try (NativeSegment seg = new NativeSegment(PosixTermOps.statStructSize())) {
      Addr buf = seg.addr(0);
      // Live leg on stdout: coupled rc/errno assertion (a closed stdout
      // reports EBADF instead of success; both are honest C outcomes).
      DeviceErrno.set(DeviceErrno.EIO);
      int rc = PosixTermOps.fstat(1L, buf);
      boolean coupled;
      if (rc == 0) {
        long size0 = PosixTermOps.statSize(buf);
        int mode0 = PosixTermOps.statMode(buf);
        int rc2 = PosixTermOps.fstat(1L, buf);
        coupled = rc2 == 0
            && DeviceErrno.get() == DeviceErrno.EIO
            && PosixTermOps.statSize(buf) == size0
            && PosixTermOps.statMode(buf) == mode0;
        System.out.println(
            "info fstat(1) size=" + size0 + " mode=0" + Integer.toOctalString(mode0));
      } else {
        coupled = rc == -1 && DeviceErrno.get() == DeviceErrno.EBADF;
      }
      check("fstat.stdio-coupled", coupled, "rc=" + rc + " errno=" + DeviceErrno.get());
      // Bad fds: -1/EBADF exactly.
      for (long bad : new long[] {-1L, 999999L}) {
        DeviceErrno.set(DeviceErrno.EIO);
        int brc = PosixTermOps.fstat(bad, buf);
        check("fstat.badfd-" + bad, brc == -1 && DeviceErrno.get() == DeviceErrno.EBADF,
            "rc=" + brc + " errno=" + DeviceErrno.get());
      }
      // NULL (both spellings) is refused, never faulted into C; the errno
      // cell is untouched by a refusal.
      DeviceErrno.set(DeviceErrno.EIO);
      checkRefused("fstat.null-ref", () -> PosixTermOps.fstat(1L, null), "null Addr");
      checkRefused(
          "fstat.nulladdr", () -> PosixTermOps.fstat(1L, Addr.nullAddr()), "native Addr");
      check("fstat.refusal-errno", DeviceErrno.get() == DeviceErrno.EIO,
          "errno=" + DeviceErrno.get());
    }
    try (NativeSegment seg = new NativeSegment(8)) {
      Addr shortAddr = seg.addr(0);
      checkRefused("fstat.short", () -> PosixTermOps.fstat(1L, shortAddr), "REFUSED");
    }
  }

  /**
   * ENODEV is 19 on Darwin (sys/errno.h) and Linux
   * (asm-generic/errno-base.h). It has no {@link DeviceErrno} constant
   * (shared file, lane-owned additions forbidden), so the tcgetattr legs
   * below pin the literal with this header citation.
   */
  private static final int ENODEV = 19;

  private static void tcgetattrLegs() {
    try (NativeSegment seg = new NativeSegment(PosixTermOps.termiosSize());
        NativeSegment stseg = new NativeSegment(PosixTermOps.statStructSize())) {
      Addr buf = seg.addr(0);
      Addr stbuf = stseg.addr(0);
      DeviceErrno.set(DeviceErrno.EIO);
      int bad = PosixTermOps.tcgetattr(-1L, buf);
      check("tcgetattr.badfd", bad == -1 && DeviceErrno.get() == DeviceErrno.EBADF,
          "rc=" + bad + " errno=" + DeviceErrno.get());
      // Typed legs on stdio: the fd's file type (via fstat, same helper
      // family, exact native symbol per PosixTermOps.resolvedSymbol so the
      // x86_64 stat offsets are correct) selects the pinned C outcome.
      // Regular files and pipes answer -1/ENOTTY; character devices either
      // answer 0 (a tty, errno preserved) or -1 (ENODEV for ioctl-less
      // devices such as /dev/null, ENOTTY where the driver reports it);
      // anything else is determinism-checked and reported, never
      // enumerated blind.
      for (long fd : new long[] {0L, 1L}) {
        int frc = PosixTermOps.fstat(fd, stbuf);
        int ftype = frc == 0 ? (PosixTermOps.statMode(stbuf) & 0170000) : -1;
        DeviceErrno.set(DeviceErrno.EIO);
        int rc = PosixTermOps.tcgetattr(fd, buf);
        int errno = DeviceErrno.get();
        System.out.println("info tcgetattr(" + fd + ") rc=" + rc + " errno=" + errno
            + " ftype=0" + Integer.toOctalString(ftype));
        boolean ok;
        String detail = "rc=" + rc + " errno=" + errno;
        if (ftype == 0100000 || ftype == 0010000) {
          ok = rc == -1 && errno == DeviceErrno.ENOTTY;
        } else if (ftype == 0020000) {
          ok = (rc == 0 && errno == DeviceErrno.EIO)
              || (rc == -1 && (errno == ENODEV || errno == DeviceErrno.ENOTTY));
        } else {
          DeviceErrno.set(DeviceErrno.EIO);
          int rc2 = PosixTermOps.tcgetattr(fd, buf);
          int errno2 = DeviceErrno.get();
          ok = rc == rc2 && errno == errno2
              && ((rc == 0 && errno == DeviceErrno.EIO) || rc == -1);
          detail += " redeterminism rc2=" + rc2 + " errno2=" + errno2;
        }
        check("tcgetattr.stdio" + fd + "-typed", ok, detail);
      }
      checkRefused(
          "tcgetattr.null-ref", () -> PosixTermOps.tcgetattr(1L, null), "null Addr");
      checkRefused(
          "tcgetattr.nulladdr",
          () -> PosixTermOps.tcgetattr(1L, Addr.nullAddr()),
          "native Addr");
    }
    try (NativeSegment seg = new NativeSegment(8)) {
      Addr shortAddr = seg.addr(0);
      checkRefused(
          "tcgetattr.short", () -> PosixTermOps.tcgetattr(1L, shortAddr), "REFUSED");
    }
  }

  /**
   * tcsetattr legs without touching the test process's own terminal:
   * bad-fd errno plus the null/short span refusals. A real-tty
   * round-trip would mutate process state and stays out of this unit
   * check; Hello's own run is the live path.
   */
  private static void tcsetattrLegs() {
    try (NativeSegment seg = new NativeSegment(PosixTermOps.termiosSize())) {
      Addr buf = seg.addr(0);
      DeviceErrno.set(DeviceErrno.EIO);
      int bad = PosixTermOps.tcsetattr(-1L, 0L, buf);
      check("tcsetattr.badfd", bad == -1 && DeviceErrno.get() == DeviceErrno.EBADF,
          "rc=" + bad + " errno=" + DeviceErrno.get());
      checkRefused(
          "tcsetattr.null-ref", () -> PosixTermOps.tcsetattr(1L, 0L, null), "null Addr");
      checkRefused(
          "tcsetattr.nulladdr",
          () -> PosixTermOps.tcsetattr(1L, 0L, Addr.nullAddr()),
          "native Addr");
    }
    try (NativeSegment seg = new NativeSegment(8)) {
      Addr shortAddr = seg.addr(0);
      checkRefused(
          "tcsetattr.short", () -> PosixTermOps.tcsetattr(1L, 0L, shortAddr), "REFUSED");
    }
  }

  private static void sigemptysetLegs() {
    int nbytes = PosixTermOps.sigsetBytes();
    try (NativeSegment seg = new NativeSegment(nbytes)) {
      Addr set = seg.addr(0);
      for (int i = 0; i < nbytes; i++) {
        seg.setByte(i, (byte) 0xFF);
      }
      DeviceErrno.set(DeviceErrno.EPIPE);
      int rc = PosixTermOps.sigemptyset(set);
      boolean cleared = rc == 0;
      for (int i = 0; i < nbytes; i++) {
        cleared &= seg.getByte(i) == 0;
      }
      cleared &= DeviceErrno.get() == DeviceErrno.EPIPE;
      check("sigemptyset.clears", cleared, "rc=" + rc + " errno=" + DeviceErrno.get());
      checkRefused(
          "sigemptyset.null-ref", () -> PosixTermOps.sigemptyset(null), "null Addr");
      checkRefused(
          "sigemptyset.nulladdr",
          () -> PosixTermOps.sigemptyset(Addr.nullAddr()),
          "native Addr");
    }
    if (nbytes > 1) {
      try (NativeSegment seg = new NativeSegment(nbytes - 1)) {
        Addr shortAddr = seg.addr(0);
        checkRefused(
            "sigemptyset.short", () -> PosixTermOps.sigemptyset(shortAddr), "REFUSED");
      }
    }
    boolean pins = PosixTermOps.layoutName().startsWith("darwin") ? nbytes == 4 : nbytes == 128;
    check("sigemptyset.layout-pins", pins, "sigsetBytes=" + nbytes);
  }

  private static void sigaddsetLegs() {
    boolean darwin = PosixTermOps.layoutName().startsWith("darwin");
    int nbytes = PosixTermOps.sigsetBytes();
    // Valid samples with exact bitmap pins. Darwin: u32 bit (signo-1)
    // (host-verified for 1/22/31). Linux: first u64 word bit (signo-1),
    // the kernel rt_sigprocmask ABI the 1024-bit glibc set shares.
    int[] valid = darwin ? new int[] {1, 22, 31} : new int[] {1, 22, 31, 32, 64};
    try (NativeSegment seg = new NativeSegment(nbytes)) {
      Addr set = seg.addr(0);
      for (int signo : valid) {
        PosixTermOps.sigemptyset(set);
        DeviceErrno.set(DeviceErrno.EPIPE);
        int rc = PosixTermOps.sigaddset(set, signo);
        boolean bitOk = rc == 0 && DeviceErrno.get() == DeviceErrno.EPIPE;
        if (darwin) {
          bitOk &= seg.getInt(0) == (1 << (signo - 1));
        } else {
          long word0 = seg.getLong(0);
          bitOk &= word0 == (1L << (signo - 1));
          for (int w = 1; w < nbytes / 8; w++) {
            bitOk &= seg.getLong(w * 8L) == 0L;
          }
        }
        check("sigaddset.valid-" + signo, bitOk,
            "rc=" + rc + " word0=0x" + Long.toHexString(word0(seg, darwin)));
      }
      // Invalid samples: -1/EINVAL exactly (POSIX-mandated).
      int[] invalid = darwin ? new int[] {-1, 33, 99} : new int[] {-1, 0, 65, 99};
      for (int signo : invalid) {
        PosixTermOps.sigemptyset(set);
        DeviceErrno.set(DeviceErrno.EPIPE);
        int rc = PosixTermOps.sigaddset(set, signo);
        check("sigaddset.invalid-" + signo,
            rc == -1 && DeviceErrno.get() == DeviceErrno.EINVAL,
            "rc=" + rc + " errno=" + DeviceErrno.get());
      }
      checkRefused(
          "sigaddset.null-ref", () -> PosixTermOps.sigaddset(null, 1L), "null Addr");
    }
    if (darwin) {
      // Darwin-observed libc quirks: reported, never asserted (C UB / out
      // of POSIX range; pinning them would freeze libSystem accidents).
      try (NativeSegment seg = new NativeSegment(nbytes)) {
        Addr set = seg.addr(0);
        PosixTermOps.sigemptyset(set);
        int rc0 = PosixTermOps.sigaddset(set, 0L);
        System.out.println("info darwin sigaddset(0) rc=" + rc0
            + " set=0x" + Integer.toHexString(seg.getInt(0)));
        PosixTermOps.sigemptyset(set);
        int rc32 = PosixTermOps.sigaddset(set, 32L);
        System.out.println("info darwin sigaddset(32) rc=" + rc32
            + " set=0x" + Integer.toHexString(seg.getInt(0)));
      }
    }
    boolean constPins;
    if (darwin) {
      constPins = PosixTermOps.sigttou() == 22
          && PosixTermOps.sigBlock() == 1
          && PosixTermOps.sigSetmask() == 3;
    } else {
      constPins = PosixTermOps.sigttou() == 22
          && PosixTermOps.sigBlock() == 0
          && PosixTermOps.sigSetmask() == 2;
    }
    check("sigaddset.const-pins", constPins,
        "ttou=" + PosixTermOps.sigttou() + " block=" + PosixTermOps.sigBlock()
            + " setmask=" + PosixTermOps.sigSetmask());
  }

  /**
   * sigprocmask legs with strict restore (try/finally): the calling native
   * thread's signal mask is identical after each leg however it ends.
   *
   * <p>Cleanup discipline (R2 section 4 repair): if the baseline query
   * fails, the baseline-dependent legs stop without touching {@code saved};
   * the finally restores only from a known-valid source ({@code saved} iff
   * the block succeeded, else the {@code q0} baseline); restore failure
   * stays observable via the leg detail plus the post-restore query. The
   * original block/use/restore witness is retained; a second controlled
   * exceptional business-action leg proves the finally restores on throw.
   * Each step is one persistent libc call; the caller sequences
   * block/use/restore explicitly (no auto-restore).
   */
  private static void sigprocmaskLegs() {
    boolean darwin = PosixTermOps.layoutName().startsWith("darwin");
    int nbytes = PosixTermOps.sigsetBytes();
    int block = PosixTermOps.sigBlock();
    int setmask = PosixTermOps.sigSetmask();
    int ttou = PosixTermOps.sigttou();
    try (NativeSegment q0seg = new NativeSegment(nbytes);
        NativeSegment q1seg = new NativeSegment(nbytes);
        NativeSegment q2seg = new NativeSegment(nbytes);
        NativeSegment savedSeg = new NativeSegment(nbytes);
        NativeSegment blockSeg = new NativeSegment(nbytes)) {
      Addr q0 = q0seg.addr(0);
      Addr q1 = q1seg.addr(0);
      Addr q2 = q2seg.addr(0);
      Addr saved = savedSeg.addr(0);
      Addr blockset = blockSeg.addr(0);
      PosixTermOps.sigemptyset(blockset);
      PosixTermOps.sigaddset(blockset, ttou);
      // Baseline query (NULL set leg): current mask into q0.
      DeviceErrno.set(DeviceErrno.EPIPE);
      int qrc = PosixTermOps.sigprocmask(block, null, q0);
      boolean baselineOk = qrc == 0;
      check("sigprocmask.query", baselineOk && DeviceErrno.get() == DeviceErrno.EPIPE,
          "rc=" + qrc + " errno=" + DeviceErrno.get());
      if (!baselineOk) {
        // Stop: q0/saved are not known-valid; do not block/restore from them.
        check("sigprocmask.null-spellings", false, "skipped: baseline query rc=" + qrc);
        check("sigprocmask.block-flow", false, "skipped: baseline query rc=" + qrc);
        check("sigprocmask.restored", false, "skipped: baseline query rc=" + qrc);
        check("sigprocmask.block-exceptional", false, "skipped: baseline query rc=" + qrc);
      } else {
        // Java-null and nullAddr() spellings of NULL agree.
        int qrc2 = PosixTermOps.sigprocmask(block, Addr.nullAddr(), q1);
        check("sigprocmask.null-spellings",
            qrc2 == 0 && wordsEqual(q0seg, q1seg, nbytes), "rc=" + qrc2);
        // Block SIGTTOU; strict restore in finally (original witness, repaired).
        boolean flow = false;
        String flowDetail = "";
        boolean haveSaved = false;
        try {
          int brc = PosixTermOps.sigprocmask(block, blockset, saved);
          if (brc != 0) {
            flowDetail = "block rc=" + brc + " errno=" + DeviceErrno.get();
          } else {
            haveSaved = true;
            if (!wordsEqual(q0seg, savedSeg, nbytes)) {
              flowDetail = "saved!=q0";
            } else {
              int q1rc = PosixTermOps.sigprocmask(block, null, q1);
              flow = q1rc == 0 && wordsEqualPlusBit(q0seg, q1seg, nbytes, ttou, darwin);
              if (!flow) {
                flowDetail = "q1 != q0|ttou";
              }
            }
          }
        } finally {
          Addr restoreSrc = haveSaved ? saved : q0;
          int rrc = PosixTermOps.sigprocmask(setmask, restoreSrc, null);
          if (rrc != 0) {
            flow = false;
            flowDetail = "restore rc=" + rrc + " errno=" + DeviceErrno.get()
                + (haveSaved ? " (from saved)" : " (from q0 baseline)");
          }
        }
        check("sigprocmask.block-flow", flow, flowDetail);
        // Post-restore query: mask identical to baseline.
        int q2rc = PosixTermOps.sigprocmask(block, null, q2);
        check("sigprocmask.restored",
            q2rc == 0 && wordsEqual(q0seg, q2seg, nbytes), "mask not restored");
        // Controlled exceptional business action after a successful block:
        // the use-leg throws; finally must still restore and the throw stays observable.
        boolean excFlow = false;
        String excDetail = "";
        boolean haveSaved2 = false;
        boolean restoreOk2 = false;
        int restoreRc2 = -1;
        try {
          try {
            int brc2 = PosixTermOps.sigprocmask(block, blockset, saved);
            if (brc2 != 0) {
              excDetail = "setup block rc=" + brc2 + " errno=" + DeviceErrno.get();
            } else {
              haveSaved2 = true;
              int qdrc = PosixTermOps.sigprocmask(block, null, q1);
              if (!(qdrc == 0 && wordsEqualPlusBit(q0seg, q1seg, nbytes, ttou, darwin))) {
                excDetail = "during != q0|ttou";
              } else {
                throw new RuntimeException("controlled-business-failure");
              }
            }
          } finally {
            Addr restoreSrc2 = haveSaved2 ? saved : q0;
            restoreRc2 = PosixTermOps.sigprocmask(setmask, restoreSrc2, null);
            restoreOk2 = restoreRc2 == 0;
            if (!restoreOk2) {
              excDetail = "restore rc=" + restoreRc2 + " errno=" + DeviceErrno.get()
                  + (haveSaved2 ? " (from saved)" : " (from q0 baseline)");
            }
          }
        } catch (RuntimeException e) {
          if (!"controlled-business-failure".equals(e.getMessage())) {
            excDetail = "unexpected exception: " + e;
          } else if (!restoreOk2) {
            excFlow = false;
          } else {
            int qxrc = PosixTermOps.sigprocmask(block, null, q2);
            excFlow = qxrc == 0 && wordsEqual(q0seg, q2seg, nbytes);
            if (!excFlow) {
              excDetail = "mask not restored after exception";
            }
          }
        }
        check("sigprocmask.block-exceptional", excFlow, excDetail);
      }
      // Invalid how with a non-NULL set: -1/EINVAL (with a NULL set C may
      // ignore how, so force validation with a live set).
      int[] badHow = darwin ? new int[] {0, 4, 99, -1} : new int[] {3, 99, -1};
      for (int how : badHow) {
        DeviceErrno.set(DeviceErrno.EPIPE);
        int rc = PosixTermOps.sigprocmask(how, blockset, null);
        check("sigprocmask.badhow-" + how,
            rc == -1 && DeviceErrno.get() == DeviceErrno.EINVAL,
            "rc=" + rc + " errno=" + DeviceErrno.get());
      }
      // Both-NULL query-and-discard with a valid how.
      DeviceErrno.set(DeviceErrno.EPIPE);
      int bothNull = PosixTermOps.sigprocmask(block, null, null);
      check("sigprocmask.both-null",
          bothNull == 0 && DeviceErrno.get() == DeviceErrno.EPIPE,
          "rc=" + bothNull + " errno=" + DeviceErrno.get());
    }
  }

  /** Snapshot all bytes of a segment (read-only segments allow reads). */
  private static byte[] snapshot(NativeSegment seg) {
    int n = (int) seg.byteSize();
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = seg.getByte(i);
    }
    return out;
  }

  /** Read-only owner with the deterministic pattern (auto scope; never close). */
  private static NativeSegment readOnlyPattern(int size) {
    byte[] bytes = new byte[size];
    for (int i = 0; i < size; i++) {
      bytes[i] = pattern(i);
    }
    return NativeSegment.readOnlyCString(bytes);
  }

  /**
   * Output-target refusal triple: REFUSED with {@code cause}, target bytes
   * preserved, errno untouched. The bad-fd/valid-arg choice makes the triple
   * prove no native call (a call would have changed errno or bytes).
   */
  private static void checkNoCallRefusal(
      String name, Throwing body, String cause, NativeSegment seg, int sentinel) {
    byte[] before = snapshot(seg);
    DeviceErrno.set(sentinel);
    boolean refused = false;
    String msg = "no refusal";
    try {
      body.run();
    } catch (IllegalStateException e) {
      msg = String.valueOf(e.getMessage());
      refused = msg.contains("REFUSED") && msg.contains(cause);
    }
    boolean bytesOk = Arrays.equals(before, snapshot(seg));
    boolean errnoOk = DeviceErrno.get() == sentinel;
    check(name, refused && bytesOk && errnoOk,
        "refused=" + refused + " msg=" + msg + " bytesOk=" + bytesOk
            + " errno=" + DeviceErrno.get());
  }

  /** Per-op output-target validation (FIX 3): refusal + success rows. */
  private static void outputTargetLegs() {
    int statSize = PosixTermOps.statStructSize();
    int termiosSize = PosixTermOps.termiosSize();
    int nbytes = PosixTermOps.sigsetBytes();
    int block = PosixTermOps.sigBlock();
    // fstat: read-only + lifted refuse; disjoint-lifted calls through.
    NativeSegment fstatRo = readOnlyPattern(statSize);
    checkNoCallRefusal("fstat.readonly-refusal",
        () -> PosixTermOps.fstat(-1L, fstatRo.addr(0)), "read-only", fstatRo, DeviceErrno.EIO);
    try (NativeSegment seg = new NativeSegment(statSize)) {
      for (int i = 0; i < statSize; i++) {
        seg.setByte(i, pattern(i));
      }
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(seg, Map.of(0L, (Object) carrier));
        checkNoCallRefusal("fstat.lifted-refusal",
            () -> PosixTermOps.fstat(-1L, seg.addr(0)), "lifted", seg, DeviceErrno.EIO);
      } finally {
        StableTable.RUNTIME.free(carrier.id);
      }
    }
    try (NativeSegment seg = new NativeSegment(statSize + 16)) {
      for (int i = 0; i < seg.byteSize(); i++) {
        seg.setByte(i, pattern(i));
      }
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(
            seg, Map.of((long) (statSize - 1), (Object) carrier));
        checkNoCallRefusal("fstat.lifted-farend-refusal",
            () -> PosixTermOps.fstat(-1L, seg.addr(0)), "lifted", seg, DeviceErrno.EIO);
      } finally {
        StableTable.RUNTIME.free(carrier.id);
      }
    }
    try (NativeSegment seg = new NativeSegment(statSize + 16)) {
      for (int i = 0; i < seg.byteSize(); i++) {
        seg.setByte(i, pattern(i));
      }
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(seg, Map.of((long) statSize, (Object) carrier));
        DeviceErrno.set(DeviceErrno.EIO);
        int rc = PosixTermOps.fstat(-1L, seg.addr(0));
        check("fstat.disjoint-success",
            rc == -1 && DeviceErrno.get() == DeviceErrno.EBADF,
            "rc=" + rc + " errno=" + DeviceErrno.get());
      } finally {
        StableTable.RUNTIME.free(carrier.id);
      }
    }
    // tcgetattr: same triple; bad fd proves no call via errno.
    NativeSegment tcRo = readOnlyPattern(termiosSize);
    checkNoCallRefusal("tcgetattr.readonly-refusal",
        () -> PosixTermOps.tcgetattr(-1L, tcRo.addr(0)), "read-only", tcRo, DeviceErrno.EIO);
    try (NativeSegment seg = new NativeSegment(termiosSize)) {
      for (int i = 0; i < termiosSize; i++) {
        seg.setByte(i, pattern(i));
      }
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(seg, Map.of(0L, (Object) carrier));
        checkNoCallRefusal("tcgetattr.lifted-refusal",
            () -> PosixTermOps.tcgetattr(-1L, seg.addr(0)), "lifted", seg, DeviceErrno.EIO);
      } finally {
        StableTable.RUNTIME.free(carrier.id);
      }
    }
    try (NativeSegment seg = new NativeSegment(termiosSize + 16)) {
      for (int i = 0; i < seg.byteSize(); i++) {
        seg.setByte(i, pattern(i));
      }
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(
            seg, Map.of((long) (termiosSize - 1), (Object) carrier));
        checkNoCallRefusal("tcgetattr.lifted-farend-refusal",
            () -> PosixTermOps.tcgetattr(-1L, seg.addr(0)), "lifted", seg, DeviceErrno.EIO);
      } finally {
        StableTable.RUNTIME.free(carrier.id);
      }
    }
    try (NativeSegment seg = new NativeSegment(termiosSize + 16)) {
      for (int i = 0; i < seg.byteSize(); i++) {
        seg.setByte(i, pattern(i));
      }
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(seg, Map.of((long) termiosSize, (Object) carrier));
        DeviceErrno.set(DeviceErrno.EIO);
        int rc = PosixTermOps.tcgetattr(-1L, seg.addr(0));
        check("tcgetattr.disjoint-success",
            rc == -1 && DeviceErrno.get() == DeviceErrno.EBADF,
            "rc=" + rc + " errno=" + DeviceErrno.get());
      } finally {
        StableTable.RUNTIME.free(carrier.id);
      }
    }
    // sigemptyset: valid call would clear bytes, so preservation proves no call.
    NativeSegment seRo = readOnlyPattern(nbytes);
    checkNoCallRefusal("sigemptyset.readonly-refusal",
        () -> PosixTermOps.sigemptyset(seRo.addr(0)), "read-only", seRo, DeviceErrno.EPIPE);
    try (NativeSegment seg = new NativeSegment(nbytes + 16)) {
      for (int i = 0; i < seg.byteSize(); i++) {
        seg.setByte(i, pattern(i));
      }
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(seg, Map.of(0L, (Object) carrier));
        checkNoCallRefusal("sigemptyset.lifted-refusal",
            () -> PosixTermOps.sigemptyset(seg.addr(0)), "lifted", seg, DeviceErrno.EPIPE);
      } finally {
        StableTable.RUNTIME.free(carrier.id);
      }
    }
    try (NativeSegment seg = new NativeSegment(nbytes + 16)) {
      for (int i = 0; i < seg.byteSize(); i++) {
        seg.setByte(i, pattern(i));
      }
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(
            seg, Map.of((long) (nbytes - 1), (Object) carrier));
        checkNoCallRefusal("sigemptyset.lifted-farend-refusal",
            () -> PosixTermOps.sigemptyset(seg.addr(0)), "lifted", seg, DeviceErrno.EPIPE);
      } finally {
        StableTable.RUNTIME.free(carrier.id);
      }
    }
    try (NativeSegment seg = new NativeSegment(nbytes + 16)) {
      for (int i = 0; i < seg.byteSize(); i++) {
        seg.setByte(i, pattern(i));
      }
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(seg, Map.of((long) nbytes, (Object) carrier));
        DeviceErrno.set(DeviceErrno.EPIPE);
        int rc = PosixTermOps.sigemptyset(seg.addr(0));
        boolean cleared = rc == 0 && DeviceErrno.get() == DeviceErrno.EPIPE;
        for (int i = 0; i < nbytes; i++) {
          cleared &= seg.getByte(i) == 0;
        }
        for (int i = nbytes; i < nbytes + 16; i++) {
          cleared &= seg.getByte(i) == pattern(i);
        }
        check("sigemptyset.disjoint-success", cleared, "rc=" + rc);
      } finally {
        StableTable.RUNTIME.free(carrier.id);
      }
    }
    // sigaddset: same output discipline (in-out target). Pattern byte0 is
    // 11 (0b1011), so signo1 (bit0) is already set and idempotent; signo3
    // (bit2 clear) is the discriminating no-effect witness with exact
    // bytes/errno checks.
    NativeSegment saRo = readOnlyPattern(nbytes);
    checkNoCallRefusal("sigaddset.readonly-refusal",
        () -> PosixTermOps.sigaddset(saRo.addr(0), 3L), "read-only", saRo, DeviceErrno.EPIPE);
    try (NativeSegment seg = new NativeSegment(nbytes + 16)) {
      for (int i = 0; i < seg.byteSize(); i++) {
        seg.setByte(i, pattern(i));
      }
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(seg, Map.of(0L, (Object) carrier));
        checkNoCallRefusal("sigaddset.lifted-refusal",
            () -> PosixTermOps.sigaddset(seg.addr(0), 3L), "lifted", seg, DeviceErrno.EPIPE);
      } finally {
        StableTable.RUNTIME.free(carrier.id);
      }
    }
    try (NativeSegment seg = new NativeSegment(nbytes + 16)) {
      for (int i = 0; i < seg.byteSize(); i++) {
        seg.setByte(i, pattern(i));
      }
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(
            seg, Map.of((long) (nbytes - 1), (Object) carrier));
        checkNoCallRefusal("sigaddset.lifted-farend-refusal",
            () -> PosixTermOps.sigaddset(seg.addr(0), 3L), "lifted", seg, DeviceErrno.EPIPE);
      } finally {
        StableTable.RUNTIME.free(carrier.id);
      }
    }
    try (NativeSegment seg = new NativeSegment(nbytes + 16)) {
      for (int i = 0; i < seg.byteSize(); i++) {
        seg.setByte(i, pattern(i));
      }
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(seg, Map.of((long) nbytes, (Object) carrier));
        PosixTermOps.sigemptyset(seg.addr(0));
        DeviceErrno.set(DeviceErrno.EPIPE);
        int rc = PosixTermOps.sigaddset(seg.addr(0), 1L);
        boolean darwin = PosixTermOps.layoutName().startsWith("darwin");
        boolean bitOk = rc == 0 && DeviceErrno.get() == DeviceErrno.EPIPE
            && word0(seg, darwin) == 1L;
        check("sigaddset.disjoint-success", bitOk, "rc=" + rc);
      } finally {
        StableTable.RUNTIME.free(carrier.id);
      }
    }
    // sigprocmask oldset: output discipline; set input allows read-only.
    NativeSegment pmRo = readOnlyPattern(nbytes);
    checkNoCallRefusal("sigprocmask.oldset-readonly-refusal",
        () -> PosixTermOps.sigprocmask(block, null, pmRo.addr(0)),
        "read-only", pmRo, DeviceErrno.EPIPE);
    try (NativeSegment seg = new NativeSegment(nbytes + 16)) {
      for (int i = 0; i < seg.byteSize(); i++) {
        seg.setByte(i, pattern(i));
      }
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(seg, Map.of(0L, (Object) carrier));
        checkNoCallRefusal("sigprocmask.oldset-lifted-refusal",
            () -> PosixTermOps.sigprocmask(block, null, seg.addr(0)),
            "lifted", seg, DeviceErrno.EPIPE);
      } finally {
        StableTable.RUNTIME.free(carrier.id);
      }
    }
    try (NativeSegment seg = new NativeSegment(nbytes + 16)) {
      for (int i = 0; i < seg.byteSize(); i++) {
        seg.setByte(i, pattern(i));
      }
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(
            seg, Map.of((long) (nbytes - 1), (Object) carrier));
        checkNoCallRefusal("sigprocmask.oldset-lifted-farend-refusal",
            () -> PosixTermOps.sigprocmask(block, null, seg.addr(0)),
            "lifted", seg, DeviceErrno.EPIPE);
      } finally {
        StableTable.RUNTIME.free(carrier.id);
      }
    }
    try (NativeSegment oldseg = new NativeSegment(nbytes)) {
      byte[] zeros = new byte[nbytes];
      NativeSegment roSet = NativeSegment.readOnlyCString(zeros);
      DeviceErrno.set(DeviceErrno.EPIPE);
      int rc = PosixTermOps.sigprocmask(block, roSet.addr(0), oldseg.addr(0));
      check("sigprocmask.readonly-input-legal",
          rc == 0 && DeviceErrno.get() == DeviceErrno.EPIPE,
          "rc=" + rc + " errno=" + DeviceErrno.get());
    }
    try (NativeSegment seg = new NativeSegment(nbytes + 16)) {
      for (int i = 0; i < seg.byteSize(); i++) {
        seg.setByte(i, pattern(i));
      }
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(seg, Map.of((long) nbytes, (Object) carrier));
        DeviceErrno.set(DeviceErrno.EPIPE);
        int rc = PosixTermOps.sigprocmask(block, null, seg.addr(0));
        boolean tailOk = true;
        for (int i = nbytes; i < nbytes + 16; i++) {
          tailOk &= seg.getByte(i) == pattern(i);
        }
        check("sigprocmask.oldset-disjoint-success",
            rc == 0 && DeviceErrno.get() == DeviceErrno.EPIPE && tailOk, "rc=" + rc);
      } finally {
        StableTable.RUNTIME.free(carrier.id);
      }
    }
    // pokeLflag: lifted field guard + disjoint success.
    NativeSegment pokeRo = readOnlyPattern(termiosSize);
    checkNoCallRefusal("pokeLflag.readonly-refusal",
        () -> PosixTermOps.pokeLflag(pokeRo.addr(0), 0x1234L),
        "read-only", pokeRo, DeviceErrno.EIO);
    int lflagOff = PosixTermOps.lflagOff();
    int lflagWidth = PosixTermOps.lflagWidth();
    try (NativeSegment seg = new NativeSegment(termiosSize)) {
      for (int i = 0; i < termiosSize; i++) {
        seg.setByte(i, pattern(i));
      }
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(seg, Map.of((long) lflagOff, (Object) carrier));
        checkNoCallRefusal("pokeLflag.lifted-refusal",
            () -> PosixTermOps.pokeLflag(seg.addr(0), 0L), "lifted", seg, DeviceErrno.EIO);
      } finally {
        StableTable.RUNTIME.free(carrier.id);
      }
    }
    try (NativeSegment seg = new NativeSegment(termiosSize + 16)) {
      for (int i = 0; i < seg.byteSize(); i++) {
        seg.setByte(i, pattern(i));
      }
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(
            seg, Map.of((long) (lflagOff + lflagWidth - 1), (Object) carrier));
        checkNoCallRefusal("pokeLflag.lifted-lastbyte-refusal",
            () -> PosixTermOps.pokeLflag(seg.addr(0), 0L), "lifted", seg, DeviceErrno.EIO);
      } finally {
        StableTable.RUNTIME.free(carrier.id);
      }
    }
    try (NativeSegment seg = new NativeSegment(termiosSize + 16)) {
      for (int i = 0; i < seg.byteSize(); i++) {
        seg.setByte(i, pattern(i));
      }
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(
            seg, Map.of((long) (lflagOff + lflagWidth), (Object) carrier));
        DeviceErrno.set(DeviceErrno.EIO);
        PosixTermOps.pokeLflag(seg.addr(0), 0xA5A5L);
        long mask = lflagWidth == 8 ? 0xFFFFFFFFFFFFFFFFL : 0xFFFFFFFFL;
        check("pokeLflag.adjacent-success",
            PosixTermOps.lflag(seg.addr(0)) == (0xA5A5L & mask)
                && DeviceErrno.get() == DeviceErrno.EIO,
            "lflag=" + PosixTermOps.lflag(seg.addr(0)));
      } finally {
        StableTable.RUNTIME.free(carrier.id);
      }
    }
    try (NativeSegment seg = new NativeSegment(termiosSize)) {
      for (int i = 0; i < termiosSize; i++) {
        seg.setByte(i, pattern(i));
      }
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(seg, Map.of(0L, (Object) carrier));
        DeviceErrno.set(DeviceErrno.EIO);
        PosixTermOps.pokeLflag(seg.addr(0), 0xA5A5L);
        long mask = PosixTermOps.lflagWidth() == 8 ? 0xFFFFFFFFFFFFFFFFL : 0xFFFFFFFFL;
        check("pokeLflag.disjoint-success",
            PosixTermOps.lflag(seg.addr(0)) == (0xA5A5L & mask)
                && DeviceErrno.get() == DeviceErrno.EIO,
            "lflag=" + PosixTermOps.lflag(seg.addr(0)));
      } finally {
        StableTable.RUNTIME.free(carrier.id);
      }
    }
  }

  /** First signal-word of a set, width-aware (u32 Darwin, u64 Linux). */
  private static long word0(NativeSegment seg, boolean darwin) {
    return darwin ? seg.getInt(0) & 0xFFFFFFFFL : seg.getLong(0);
  }

  private static boolean wordsEqual(NativeSegment a, NativeSegment b, int nbytes) {
    for (int i = 0; i < nbytes; i++) {
      if (a.getByte(i) != b.getByte(i)) {
        return false;
      }
    }
    return true;
  }

  /** {@code after} equals {@code before} plus exactly the signo bit. */
  private static boolean wordsEqualPlusBit(
      NativeSegment before, NativeSegment after, int nbytes, int signo, boolean darwin) {
    if (darwin) {
      return after.getInt(0) == (before.getInt(0) | (1 << (signo - 1)));
    }
    if (after.getLong(0) != (before.getLong(0) | (1L << (signo - 1)))) {
      return false;
    }
    for (int w = 1; w < nbytes / 8; w++) {
      if (after.getLong(w * 8L) != before.getLong(w * 8L)) {
        return false;
      }
    }
    return true;
  }
}
