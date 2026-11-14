// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.io.InputStream;
import java.math.BigInteger;
import java.util.HashMap;
import java.util.Map;

/**
 * RTS + {@code boot-archive} training entrypoint for JDK 25 Project Leyden
 * (JEP 483/514/515) shared {@code -XX:AOTCache} builds (Wave 19-5).
 *
 * <p>A Leyden training run executes this main instead of the user program:
 * {@code java -XX:AOTMode=record -XX:AOTConfiguration=<out>.aotconf
 * -cp <shared-rts-boot.jar> ghcjvm.rts.AotWarmupMain [--expect-boot]} (and
 * the same with {@code -XX:AOTMode=create -XX:AOTCache=<out>.aot}).
 * The class lives in the RTS, so it is on the recorded {@code -cp} prefix;
 * downstream programs then run with the appended prefix
 * ({@code -cp <shared-rts-boot.jar>:<program.jar> -Dghcjvm.app.jar=<program.jar>
 * ghcjvm.rts.JarMain}), which HotSpot maps against the same cache with zero
 * per-program training overhead.
 *
 * <p>Training turn (deterministic, side-effect free, well under 200&nbsp;ms
 * of in-JVM work excluding JVM startup):
 * <ol>
 *   <li>RTS bootstrap: {@link RtsSwitchPoints} predicates, a
 *       {@link Capability}, a single-capability {@link Scheduler} (kept
 *       below the second-capability invalidation threshold), and one
 *       block-recursive {@link Dispatcher} turn over a {@link Fiber}.</li>
 *   <li>Closure lanes: {@link Con} ({@code of0}/{@code ofWord1}/{@code
 *       boxInt}/{@code boxChar}), {@link Thunk}, {@link Pap} (seal fence),
 *       {@link ByteArray} (plain + pinned + freeze), and {@link BigNatOps}
 *       round-trips.</li>
 *   <li>Link/load lanes: {@link ImportBootstrap} register/lookup round-trip
 *       (reset afterwards), an empty {@link Linker} construction, and —
 *       only with {@code --expect-boot} or when the resources are visible —
 *       {@link Loader} verify + define of core {@code boot-archive} classes
 *       ({@code GHC.Internal.Base}, {@code GHC.Internal.Arr}), which is the
 *       expensive class-verification/linking work cold programs pay.</li>
 * </ol>
 *
 * <p>Exit 0 with {@code aot-warmup-ok ...} on stdout when every mandatory
 * turn passes. With {@code --expect-boot} a missing {@code boot-archive}
 * (no core classes visible to the loader) is a loud load refusal (exit
 * {@code 5}); without it the boot turn is skipped silently so the entry
 * also runs from bare RTS class directories during development.
 */
public final class AotWarmupMain {
  private AotWarmupMain() {}

  /** Driver exit for a refused training run (mirrors {@link Abi#EXIT_LOAD}). */
  static final int EXIT_LOAD = 5;

  /** Core {@code boot-archive} classes trained when visible, by internal name. */
  static final String[] BOOT_TRAINING_CLASSES = {
    "hs/ghc-internal/GHC/Internal/Base",
    "hs/ghc-internal/GHC/Internal/Arr",
  };

  /** Program iterations for the block-recursive dispatcher turn. */
  static final long WARMUP_N = 20000L;

  public static void main(String[] argv) {
    StartupTimings.startImage();
    int status = run(argv);
    System.out.flush();
    System.err.flush();
    StartupTimings.finish(status);
    System.exit(status);
  }

  static int run(String[] argv) {
    boolean expectBoot = false;
    for (String arg : argv) {
      if ("--expect-boot".equals(arg)) {
        expectBoot = true;
      } else {
        System.err.println("ghc-jvm: aot-warmup refused: unexpected argument: " + arg);
        return EXIT_LOAD;
      }
    }
    try {
      int bootLoaded = trainRts();
      int bootLinked = trainBootArchive(expectBoot);
      long sum = WARMUP_N * (WARMUP_N + 1) / 2;
      System.out.println("aot-warmup-ok rts=1 boot=" + bootLinked + " sum=" + sum);
      if (bootLoaded < 0) {
        throw new IllegalStateException("unreachable");
      }
      return 0;
    } catch (IllegalStateException | Loader.Rejected | Linker.Refused | Json.Refused e) {
      System.err.println("ghc-jvm: aot-warmup refused: " + e.getMessage());
      return EXIT_LOAD;
    } catch (IOException e) {
      System.err.println("ghc-jvm: aot-warmup load failed: " + e.getMessage());
      return EXIT_LOAD;
    } catch (RuntimeException e) {
      System.err.println("ghc-jvm: aot-warmup failed: " + e);
      return EXIT_LOAD;
    }
  }

  /**
   * Mandatory RTS turn: switch points, capability, scheduler, closure lanes,
   * import/bootstrap/link seams, and one dispatcher turn. Returns 1.
   */
  static int trainRts() throws Linker.Refused, Json.Refused {
    // Switch-point predicates (class initialization + volatile reads).
    boolean single = RtsSwitchPoints.isSingleCapability();
    boolean noPin = RtsSwitchPoints.isNoPinOrShrink();
    boolean noCompact = RtsSwitchPoints.isNoCompactRegions();
    boolean noPrompts = RtsSwitchPoints.isNoPrompts();
    boolean noAsync = RtsSwitchPoints.isNoAsyncThrow();
    if (single && noPin && noCompact && noPrompts && noAsync) {
      RtsSwitchPoints.mhSingleCapability();
    }
    // Capability + single-capability scheduler (no second capability, so
    // the single-capability speculation stays valid).
    new Capability(0);
    Scheduler scheduler = new Scheduler(1);
    if (scheduler.caps.size() != 1) {
      throw new IllegalStateException("scheduler published no capabilities");
    }
    // Constructor descriptors + closure lanes.
    Info intCon = Info.constructor("WarmInt", 1, new byte[0]);
    Info charCon = Info.constructor("WarmChar", 2, new byte[0]);
    Con c0 = Con.of0(1);
    Con cw = Con.ofWord1(2, 42L);
    Con cr = Con.ofRef1(3, c0);
    Con bi = Con.boxInt(intCon, 42L);
    Con bc = Con.boxChar(charCon, 65L);
    if (c0 == null || cw == null || cr == null || bi == null || bc == null) {
      throw new IllegalStateException("Con lane produced null");
    }
    // Thunk + Pap lanes.
    WarmCode code = new WarmCode();
    Info entry = Info.blockWithFormal(code, 0, Abi.FUNCTION, "Warm.run", 2, 0, 2, 2, 0);
    code.entry = entry;
    Info thunkInfo = Info.thunk(code, 0, "Warm.thunk");
    Thunk thunk = Thunk.ofWord1(thunkInfo, 9L);
    if (thunk == null) {
      throw new IllegalStateException("Thunk lane produced null");
    }
    Pap.seal();
    // ByteArray lanes (plain + pinned) and BigNat round-trip.
    ByteArray plain = new ByteArray(64);
    ByteArray pinned = new ByteArray(64, true);
    ByteArray frozen = plain.freeze();
    if (frozen == null || pinned == null) {
      throw new IllegalStateException("ByteArray lane produced null");
    }
    ByteArray nat = BigNatOps.fromBigInteger(BigInteger.valueOf(1234567890123456789L));
    BigInteger back = BigNatOps.toBigInteger(nat);
    if (!BigInteger.valueOf(1234567890123456789L).equals(back)) {
      throw new IllegalStateException("BigNatOps round-trip mismatch: " + back);
    }
    // Import/bootstrap seam round-trip (reset afterwards: the training JVM
    // must not leak registrations into any later in-process use).
    ImportBootstrap.register("warmup", "Warm", "sym", entry);
    try {
      Info found = ImportBootstrap.lookup("warmup", "Warm", "sym");
      if (found != entry) {
        throw new IllegalStateException("ImportBootstrap round-trip mismatch");
      }
      if (!ApplyBootstrap.ALLOWED_BOOTSTRAPS.isEmpty()
          && ImportBootstrap.BOOTSTRAP_DESC.isEmpty()) {
        throw new IllegalStateException("bootstrap descriptors missing");
      }
    } finally {
      ImportBootstrap.resetForTests();
    }
    // Empty link union construction (Linker class init + validation path).
    Linker linker = new Linker(Map.of());
    if (linker == null) {
      throw new IllegalStateException("Linker construction produced null");
    }
    // One block-recursive dispatcher turn (Dispatcher/Fiber/Stop/Abi/Code).
    long acc = runWarmEntry(entry, WARMUP_N);
    long want = WARMUP_N * (WARMUP_N + 1) / 2;
    if (acc != want) {
      throw new IllegalStateException("warm dispatcher turn mismatch: " + acc + " want " + want);
    }
    // A second tiny turn so a resumed-fiber path also trains.
    long acc2 = runWarmEntry(entry, 100L);
    if (acc2 != 100L * 101L / 2L) {
      throw new IllegalStateException("warm dispatcher retry mismatch: " + acc2);
    }
    return 1;
  }

  /** Block-recursive countdown: adds {@code n..1} into {@code w[1]}. */
  private static long runWarmEntry(Info entry, long n) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = n;
    f.w[1] = 0;
    f.next = entry;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException("warm entry did not finish DONE, status=" + status);
    }
    return f.w[0];
  }

  /**
   * Optional {@code boot-archive} turn: verifies and defines core
   * {@code boot-archive} classes through the real {@link Loader} path.
   * Returns the number of classes defined, or 0 when no core class is
   * visible and {@code expectBoot} is false. With {@code expectBoot} a
   * missing archive is a loud {@link Loader.Rejected}.
   */
  static int trainBootArchive(boolean expectBoot) throws Loader.Rejected, IOException {
    ClassLoader cl = AotWarmupMain.class.getClassLoader();
    Map<String, byte[]> files = new HashMap<>();
    for (String internal : BOOT_TRAINING_CLASSES) {
      String resource = internal + ".class";
      try (InputStream in = cl.getResourceAsStream(resource)) {
        if (in == null) {
          if (expectBoot) {
            throw new Loader.Rejected("aot-warmup: boot class not visible: " + resource);
          }
          return 0;
        }
        files.put(internal, in.readAllBytes());
      }
    }
    Loader loader = new Loader(files);
    for (String internal : files.keySet()) {
      loader.verify(internal, internal);
    }
    for (String internal : files.keySet()) {
      loader.load(internal, internal);
    }
    return files.size();
  }

  /** Minimal block-recursive {@link Code} for the warm dispatcher turn. */
  static final class WarmCode extends Code {
    Info entry;

    WarmCode() {}

    @Override
    public int run(int label, Fiber f) {
      if (f.w[0] == 0) {
        f.w[0] = f.w[1];
        return Abi.RETURN;
      }
      f.w[1] += f.w[0];
      f.w[0]--;
      f.next = entry;
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }
}
