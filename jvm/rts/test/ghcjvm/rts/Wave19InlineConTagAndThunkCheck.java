// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.management.ManagementFactory;
import java.lang.reflect.Field;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;

/**
 * W19-3 checks: zero-byte inline {@code Con.tag} in 4-byte alignment slack,
 * single-acquire {@code Thunk} WHNF peek, and {@code Thunk} dead-lane pins.
 *
 * <p>Size legs assert the exact {@code -XX:+UseCompactObjectHeaders} object
 * sizes (0 heap bytes added on {@code C0}, {@code W1}, {@code W2}, {@code
 * R2}, {@code R4}, {@code W1R2}, {@code W2R2}, {@code N}; the five
 * no-slack shapes {@code R1}, {@code R3}, {@code W1R1}, {@code W2R1},
 * {@code W2R3} keep their W12 sizes and the {@code info.tag} chase). Tag
 * legs assert inline-tag agreement with {@code info.tag} across every
 * {@code Con} subclass and the {@code INTLIKE}/{@code CHARLIKE} caches.
 * Peek legs assert {@code unwrapWhnfOrNull} routes exactly like the {@code
 * stateAcquire}/{@code payload} pair (sequentially and under concurrent
 * claim/publish races, ADR 0013 L1-L5) and report the tag-switch and
 * evaluated-peek microbenchmarks. Dead-lane legs pin the W14-4 slim {@code
 * Thunk} inventory (no per-subclass array lanes; array constructors and
 * the {@code setEnv*} knot-tying family retained for native-hs/codegen
 * compatibility).
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -XX:+UseCompactObjectHeaders -cp
 * <rts>:<rts-test> ghcjvm.rts.Wave19InlineConTagAndThunkCheck}.
 */
public final class Wave19InlineConTagAndThunkCheck {
  private Wave19InlineConTagAndThunkCheck() {}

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

  private static Info wordInfo(String name, int tag) {
    return Info.constructor(name, tag, new byte[] {Abi.REP_WORD}, new String[] {"word"});
  }

  private static Info refInfo(String name, int tag, int refs) {
    byte[] reps = new byte[refs];
    String[] sem = new String[refs];
    for (int i = 0; i < refs; i++) {
      reps[i] = Abi.REP_REF;
      sem[i] = "lifted";
    }
    return Info.constructor(name, tag, reps, sem);
  }

  private static Info thunkInfo() {
    return Info.thunk(
        new Code() {
          @Override
          public int run(int label, Fiber f) {
            f.r[0] = null;
            return Abi.RETURN;
          }

          @Override
          public Info info(int label) {
            return null;
          }
        },
        0,
        "w19tag");
  }

  private static boolean useCompactObjectHeaders() throws Exception {
    com.sun.management.HotSpotDiagnosticMXBean diag =
        ManagementFactory.getPlatformMXBean(com.sun.management.HotSpotDiagnosticMXBean.class);
    return Boolean.parseBoolean(diag.getVMOption("UseCompactObjectHeaders").getValue());
  }

  private static void reexecWithCompactHeaders() throws Exception {
    String javaBin = System.getProperty("java.home") + java.io.File.separator + "bin"
        + java.io.File.separator + "java";
    List<String> cmd = new ArrayList<>();
    cmd.add(javaBin);
    cmd.add("--enable-native-access=ALL-UNNAMED");
    cmd.add("-XX:+UseCompactObjectHeaders");
    cmd.add("-Xmx1g");
    cmd.add("-Dwave19tag.reexec=1");
    cmd.add("-cp");
    cmd.add(System.getProperty("java.class.path"));
    cmd.add("ghcjvm.rts.Wave19InlineConTagAndThunkCheck");
    System.exit(new ProcessBuilder(cmd).inheritIO().start().waitFor());
    throw new IllegalStateException("re-exec did not transfer");
  }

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

  /** Heap size of {@code cls} from its instance-field inventory (header included). */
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

  private interface ConMaker {
    Con make();
  }

  private static long bytesPerInstance(ConMaker maker, int n) {
    com.sun.management.ThreadMXBean mx =
        (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();
    if (!mx.isThreadAllocatedMemorySupported()) {
      throw new IllegalStateException("thread allocation accounting unsupported");
    }
    if (!mx.isThreadAllocatedMemoryEnabled()) {
      mx.setThreadAllocatedMemoryEnabled(true);
    }
    Con[] warm = new Con[n];
    for (int i = 0; i < n; i++) {
      warm[i] = maker.make();
    }
    int live = 0;
    for (int i = 0; i < n; i++) {
      if (warm[i] != null) {
        live++;
      }
    }
    if (live != n) {
      throw new IllegalStateException("warmup lost instances");
    }
    Con[] hold = new Con[n];
    long before = mx.getThreadAllocatedBytes(Thread.currentThread().threadId());
    for (int i = 0; i < n; i++) {
      hold[i] = maker.make();
    }
    long after = mx.getThreadAllocatedBytes(Thread.currentThread().threadId());
    long checksum = 0;
    for (int i = 0; i < n; i += 1024) {
      checksum += System.identityHashCode(hold[i]);
    }
    if (checksum == 0x12345678L) {
      System.out.println("unreachable");
    }
    return (after - before) / n;
  }

  /** Zero-growth shapes keep their exact W12 sizes; no-slack shapes are unchanged too. */
  private static void sizeLeg() throws Exception {
    com.sun.management.HotSpotDiagnosticMXBean diag =
        ManagementFactory.getPlatformMXBean(com.sun.management.HotSpotDiagnosticMXBean.class);
    boolean compressedOops =
        Boolean.parseBoolean(diag.getVMOption("UseCompressedOops").getValue());
    long header = 8L;
    check("tag.layout-c0", layoutSize(Con.C0.class, header, compressedOops) == 16L,
        "c0=" + layoutSize(Con.C0.class, header, compressedOops));
    check("tag.layout-w1", layoutSize(Con.W1.class, header, compressedOops) == 24L,
        "w1=" + layoutSize(Con.W1.class, header, compressedOops));
    check("tag.layout-w2", layoutSize(Con.W2.class, header, compressedOops) == 32L,
        "w2=" + layoutSize(Con.W2.class, header, compressedOops));
    check("tag.layout-r1", layoutSize(Con.R1.class, header, compressedOops) == 16L,
        "r1=" + layoutSize(Con.R1.class, header, compressedOops));
    check("tag.layout-r2", layoutSize(Con.R2.class, header, compressedOops) == 24L,
        "r2=" + layoutSize(Con.R2.class, header, compressedOops));
    check("tag.layout-r3", layoutSize(Con.R3.class, header, compressedOops) == 24L,
        "r3=" + layoutSize(Con.R3.class, header, compressedOops));
    check("tag.layout-r4", layoutSize(Con.R4.class, header, compressedOops) == 32L,
        "r4=" + layoutSize(Con.R4.class, header, compressedOops));
    check("tag.layout-w1r1", layoutSize(Con.W1R1.class, header, compressedOops) == 24L,
        "w1r1=" + layoutSize(Con.W1R1.class, header, compressedOops));
    check("tag.layout-w1r2", layoutSize(Con.W1R2.class, header, compressedOops) == 32L,
        "w1r2=" + layoutSize(Con.W1R2.class, header, compressedOops));
    check("tag.layout-w2r1", layoutSize(Con.W2R1.class, header, compressedOops) == 32L,
        "w2r1=" + layoutSize(Con.W2R1.class, header, compressedOops));
    check("tag.layout-w2r2", layoutSize(Con.W2R2.class, header, compressedOops) == 40L,
        "w2r2=" + layoutSize(Con.W2R2.class, header, compressedOops));
    check("tag.layout-w2r3", layoutSize(Con.W2R3.class, header, compressedOops) == 40L,
        "w2r3=" + layoutSize(Con.W2R3.class, header, compressedOops));
    check("tag.layout-n", layoutSize(Con.ConN.class, header, compressedOops) == 24L,
        "n=" + layoutSize(Con.ConN.class, header, compressedOops));

    Info wi = wordInfo("W19.Word", 7);
    Info ri = refInfo("W19.Ref", 3, 1);
    Info r2i = refInfo("W19.Ref2", 5, 2);
    int n = 300_000;
    Object payload = new Object();
    check("tag.alloc-c0", bytesPerInstance(() -> new Con.C0(wi), n) == 16L, "c0 grew");
    check("tag.alloc-w1", bytesPerInstance(() -> new Con.W1(wi, 7L), n) == 24L, "w1 grew");
    check("tag.alloc-r1", bytesPerInstance(() -> new Con.R1(ri, payload), n) == 16L,
        "r1 changed");
    check("tag.alloc-r2",
        bytesPerInstance(() -> new Con.R2(r2i, payload, payload), n) == 24L, "r2 grew");
    Info w2i = Info.constructor("W19.W2", 9, new byte[] {Abi.REP_WORD, Abi.REP_WORD},
        new String[] {"word", "word"});
    check("tag.alloc-w2", bytesPerInstance(() -> new Con.W2(w2i, 1L, 2L), n) == 32L, "w2 grew");
    Info w1r2i = Info.constructor("W19.W1R2", 11,
        new byte[] {Abi.REP_REF, Abi.REP_REF, Abi.REP_WORD},
        new String[] {"lifted", "lifted", "word"});
    check("tag.alloc-w1r2",
        bytesPerInstance(() -> new Con.W1R2(w1r2i, 1L, payload, payload), n) == 32L,
        "w1r2 grew");
    Info w2r2i = Info.constructor("W19.W2R3b", 13,
        new byte[] {Abi.REP_REF, Abi.REP_REF, Abi.REP_WORD, Abi.REP_WORD},
        new String[] {"lifted", "lifted", "word", "word"});
    check("tag.alloc-w2r2",
        bytesPerInstance(() -> new Con.W2R2(w2r2i, 1L, 2L, payload, payload), n) == 40L,
        "w2r2 grew");
  }

  /** Inline-tag inventory: which shapes carry the copy, and the base stays clean. */
  private static void tagFieldLeg() throws Exception {
    check("tag.base-clean", hasInstanceField(Con.class, "tag") == null, "base Con gained a field");
    for (Class<?> tagged : new Class<?>[] {Con.C0.class, Con.W1.class, Con.W2.class,
        Con.R2.class, Con.R4.class, Con.W1R2.class, Con.W2R2.class, Con.ConN.class}) {
      Field f = hasInstanceField(tagged, "tag");
      check("tag.field-" + tagged.getSimpleName(), f != null && f.getType() == int.class,
          "missing inline tag");
    }
    for (Class<?> untagged : new Class<?>[] {Con.R1.class, Con.R3.class, Con.W1R1.class,
        Con.W2R1.class, Con.W2R3.class}) {
      check("tag.nofield-" + untagged.getSimpleName(), hasInstanceField(untagged, "tag") == null,
          "no-slack shape gained a field");
    }
  }

  private static Field hasInstanceField(Class<?> cls, String name) {
    for (Field f : cls.getDeclaredFields()) {
      if (!Modifier.isStatic(f.getModifiers()) && f.getName().equals(name)) {
        return f;
      }
    }
    return null;
  }

  /** Every constructor's tag() agrees with info.tag; inline copies read the field. */
  private static void tagAgreementLeg() throws Exception {
    Object p = new Object();
    List<Con> all = new ArrayList<>();
    all.add(Con.of0(3));
    all.add(Con.of0(70));
    all.add(Con.of(9, new Object[0], new long[0]));
    all.add(Con.make(wordInfo("W19.A0", 1), new long[0], new Object[0]));
    all.add(Con.make(wordInfo("W19.A1", 2), new long[] {11L}, new Object[0]));
    all.add(Con.make(wordInfo("W19.A2", 4),
        new long[] {1L, 2L}, new Object[0]));
    all.add(Con.make(refInfo("W19.B1", 1, 1), new long[0], new Object[] {p}));
    all.add(Con.make(refInfo("W19.B2", 2, 2), new long[0], new Object[] {p, p}));
    all.add(Con.make(refInfo("W19.B3", 3, 3), new long[0], new Object[] {p, p, p}));
    all.add(Con.make(refInfo("W19.B4", 5, 4), new long[0], new Object[] {p, p, p, p}));
    all.add(Con.make(Info.constructor("W19.C11", 1,
        new byte[] {Abi.REP_REF, Abi.REP_WORD}, new String[] {"lifted", "word"}),
        new long[] {7L}, new Object[] {p}));
    all.add(Con.make(Info.constructor("W19.C12", 2,
        new byte[] {Abi.REP_REF, Abi.REP_REF, Abi.REP_WORD},
        new String[] {"lifted", "lifted", "word"}),
        new long[] {8L}, new Object[] {p, p}));
    all.add(Con.make(Info.constructor("W19.C21", 3,
        new byte[] {Abi.REP_REF, Abi.REP_WORD, Abi.REP_WORD},
        new String[] {"lifted", "word", "word"}),
        new long[] {1L, 2L}, new Object[] {p}));
    all.add(Con.make(Info.constructor("W19.C22", 6,
        new byte[] {Abi.REP_REF, Abi.REP_REF, Abi.REP_WORD, Abi.REP_WORD},
        new String[] {"lifted", "lifted", "word", "word"}),
        new long[] {3L, 4L}, new Object[] {p, p}));
    all.add(Con.make(Info.constructor("W19.C23", 7,
        new byte[] {Abi.REP_REF, Abi.REP_REF, Abi.REP_REF, Abi.REP_WORD, Abi.REP_WORD},
        new String[] {"lifted", "lifted", "lifted", "word", "word"}),
        new long[] {5L, 6L}, new Object[] {p, p, p}));
    all.add(Con.make(Info.constructor("W19.CN", 8,
        new byte[] {Abi.REP_REF, Abi.REP_WORD, Abi.REP_WORD, Abi.REP_WORD},
        new String[] {"lifted", "word", "word", "word"}),
        new long[] {1L, 2L, 3L}, new Object[] {p}));
    boolean agree = true;
    for (Con c : all) {
      if (c.tag() != c.info.tag) {
        agree = false;
      }
      Field f = hasInstanceField(c.getClass(), "tag");
      if (f != null) {
        f.setAccessible(true);
        if (f.getInt(c) != c.info.tag || f.getInt(c) != c.tag()) {
          agree = false;
        }
      }
    }
    check("tag.agree-all", agree, "inline tag drifted from info.tag");
    check("tag.of0-singleton",
        Con.of(3, new Object[0], new long[0]) == Con.of0(3) && Con.of0(3).tag() == 3,
        "of0 tag drift");

    Info intInfo = Info.constructor(
        "GHC.Internal.Types.I#", 1, new byte[] {Abi.REP_WORD}, new String[] {"word"});
    Info charInfo = Info.constructor(
        "GHC.Internal.Types.C#", 1, new byte[] {Abi.REP_WORD}, new String[] {"word"});
    boolean caches = true;
    for (long v = -129; v <= 257; v++) {
      Con b = Con.boxInt(intInfo, v);
      if (b.tag() != b.info.tag || b.tag() != intInfo.tag) {
        caches = false;
      }
      if (v >= -128 && v <= 255 && b != Con.boxInt(intInfo, v)) {
        caches = false;
      }
    }
    for (long v = -2; v <= 258; v++) {
      Con b = Con.boxChar(charInfo, v);
      if (b.tag() != b.info.tag || b.tag() != charInfo.tag) {
        caches = false;
      }
      if (v >= 0 && v <= 255 && b != Con.boxChar(charInfo, v)) {
        caches = false;
      }
    }
    check("tag.cache-agree", caches, "INTLIKE/CHARLIKE tag drift");
  }

  /**
   * Sequential routing equivalence: {@code unwrapWhnfOrNull} resolves
   * exactly like the {@code stateAcquire}/{@code payload} pair on every
   * slot state (ADR 0013 L1/L2/L4/L5 shapes plus collision carriers).
   */
  private static void unwrapEquivalenceLeg() {
    Info info = thunkInfo();
    Object payload = new Object();
    int bad = 0;

    Thunk uneval = new Thunk(info);
    bad += expectUnwrap(uneval, null);

    Thunk claimed = new Thunk(info);
    Fiber owner = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    bad += (claimed.enter(owner) == Abi.CONTINUE) ? 0 : 1;
    bad += expectUnwrap(claimed, null);
    claimed.revertBlackhole();

    Thunk contended = new Thunk(info);
    contended.tryClaimForTest();
    bad += expectUnwrap(contended, null);

    Info ci = wordInfo("W19.CVal", 2);
    Con value = Con.make(ci, new long[] {9L}, new Object[0]);
    Thunk indirections = Thunk.of0(info);
    indirections.publish(value);
    bad += expectUnwrap(indirections, value);

    Thunk nullPub = Thunk.of0(info);
    nullPub.publish(null);
    bad += expectUnwrap(nullPub, null);

    Thunk fiberPub = Thunk.of0(info);
    Fiber carrier = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    fiberPub.publish(carrier);
    bad += expectUnwrap(fiberPub, carrier);

    Thunk raised = Thunk.of0(info);
    raised.publishRaise(new HsException(HsException.USER, RtsExceptions.nonTermination()));
    Object rp = raised.unwrapWhnfOrNull();
    Object expectedRaise =
        raised.stateAcquire() == Thunk.INDIRECTION ? raised.payload() : null;
    if (rp != expectedRaise || !(rp instanceof Thunk.RaiseClosure)) {
      bad++;
    }

    Thunk chained = Thunk.of0(info);
    Thunk inner = Thunk.of0(info);
    chained.publish(inner);
    Object cu = chained.unwrapWhnfOrNull();
    Object cp = chained.stateAcquire() == Thunk.INDIRECTION ? chained.payload() : null;
    if (cu != cp || cu != inner) {
      bad++;
    }

    check("peek.equiv", bad == 0, bad + " routing mismatches");
    check("peek.static-thunk", Thunk.unwrapWhnf(indirections) == value, "static thunk miss");
    check("peek.static-passthrough",
        Thunk.unwrapWhnf(value) == value && Thunk.unwrapWhnf(payload) == payload
            && Thunk.unwrapWhnf(null) == null,
        "static passthrough miss");
  }

  private static int expectUnwrap(Thunk t, Object want) {
    Object pair = t.stateAcquire() == Thunk.INDIRECTION ? t.payload() : null;
    Object single = t.unwrapWhnfOrNull();
    return (single == want && pair == want) ? 0 : 1;
  }

  /**
   * Concurrent claim/publish stress (ADR 0013 L1-L5): racing claimants see
   * single evaluation, and every non-null single-acquire peek observes the
   * exact winning payload — never a torn pair.
   */
  private static void unwrapRaceLeg() throws Exception {
    Info info = thunkInfo();
    int rounds = 200;
    int contenders = 3;
    int doubleClaim = 0;
    int mismatch = 0;
    for (int round = 0; round < rounds; round++) {
      Thunk t = new Thunk(info);
      Fiber[] fibers = new Fiber[1 + contenders];
      for (int i = 0; i < fibers.length; i++) {
        fibers[i] = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      }
      Object[] mine = new Object[fibers.length];
      for (int i = 0; i < mine.length; i++) {
        mine[i] = new Object();
      }
      int[] status = new int[fibers.length];
      AtomicInteger winners = new AtomicInteger();
      Object[] winnerSlot = new Object[1];
      CountDownLatch gate = new CountDownLatch(1);
      Thread[] racers = new Thread[fibers.length];
      for (int i = 0; i < fibers.length; i++) {
        final int idx = i;
        final Fiber f = fibers[i];
        racers[i] = new Thread(() -> {
          try {
            gate.await();
          } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            return;
          }
          if (!f.reserve(0, 1)) {
            return;
          }
          f.r[0] = t;
          int st = t.enter(f);
          status[idx] = st;
          if (st == Abi.CONTINUE) {
            winners.incrementAndGet();
            synchronized (winnerSlot) {
              if (winnerSlot[0] == null) {
                winnerSlot[0] = mine[idx];
              }
            }
            t.publish(mine[idx]);
          }
        }, "w19-race-" + idx);
      }
      for (Thread th : racers) {
        th.start();
      }
      gate.countDown();
      for (Thread th : racers) {
        th.join();
      }
      if (winners.get() != 1) {
        doubleClaim++;
        continue;
      }
      Object single = t.unwrapWhnfOrNull();
      if (single != winnerSlot[0] || single != t.payload()) {
        mismatch++;
      }
    }
    check("peek.race-single", doubleClaim == 0, "double/no claim in " + doubleClaim + " rounds");
    check("peek.race-exact", mismatch == 0, "peek mismatch in " + mismatch + " rounds");
  }

  /** Torn-read guard: every non-null peek observes a fully published value. */
  private static void unwrapTornLeg() throws Exception {
    Info info = thunkInfo();
    int values = 512;
    Con[] published = new Con[values];
    for (int i = 0; i < values; i++) {
      published[i] = Con.make(wordInfo("W19.Torn" + i, 1000 + i), new long[] {i}, new Object[0]);
    }
    Thunk t = Thunk.of0(info);
    t.publish(published[0]);
    AtomicLong bad = new AtomicLong();
    AtomicLong seen = new AtomicLong();
    CountDownLatch gate = new CountDownLatch(1);
    Thread writer = new Thread(() -> {
      try {
        gate.await();
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        return;
      }
      for (int r = 0; r < 200; r++) {
        for (Con c : published) {
          t.publish(c);
        }
      }
    }, "w19-torn-writer");
    int readers = 3;
    Thread[] rs = new Thread[readers];
    for (int i = 0; i < readers; i++) {
      rs[i] = new Thread(() -> {
        try {
          gate.await();
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
          return;
        }
        for (int k = 0; k < 200_000; k++) {
          Object o = t.unwrapWhnfOrNull();
          if (o != null) {
            seen.incrementAndGet();
            if (!(o instanceof Con c) || c.tag() < 1000 || c.tag() >= 1000 + values) {
              bad.incrementAndGet();
              return;
            }
          }
        }
      }, "w19-torn-reader-" + i);
    }
    writer.start();
    for (Thread r : rs) {
      r.start();
    }
    gate.countDown();
    writer.join();
    for (Thread r : rs) {
      r.join();
    }
    check("peek.torn-clean", bad.get() == 0 && seen.get() > 0,
        "bad=" + bad.get() + " seen=" + seen.get());
  }

  /** Microbenchmarks: inline tag switch and single-acquire evaluated peek. */
  private static void benchLeg() {
    Info w1i = wordInfo("W19.BW1", 1);
    Info r2i = refInfo("W19.BR2", 2, 2);
    Object p = new Object();
    int size = 4096;
    Con[] cons = new Con[size];
    for (int i = 0; i < size; i++) {
      cons[i] = switch (i % 4) {
        case 0 -> Con.make(w1i, new long[] {i}, new Object[0]);
        case 1 -> Con.make(r2i, new long[0], new Object[] {p, p});
        case 2 -> Con.of0(i % 64);
        default -> Con.make(wordInfo("W19.BW2", 3), new long[] {i, i + 1}, new Object[0]);
      };
    }
    int iters = 3000;
    for (int w = 0; w < 500; w++) {
      long s = 0;
      for (Con c : cons) {
        s += c.tag();
      }
      for (Con c : cons) {
        s += c.info.tag;
      }
      if (s == 0x12345678L) {
        System.out.println("unreachable");
      }
    }
    long t0 = System.nanoTime();
    long sumInline = 0;
    for (int i = 0; i < iters; i++) {
      for (Con c : cons) {
        sumInline += c.tag();
      }
    }
    long inlineNs = System.nanoTime() - t0;
    t0 = System.nanoTime();
    long sumChase = 0;
    for (int i = 0; i < iters; i++) {
      for (Con c : cons) {
        sumChase += c.info.tag;
      }
    }
    long chaseNs = System.nanoTime() - t0;
    System.out.println("w19-bench tag inline-ns=" + inlineNs + " chase-ns=" + chaseNs
        + " ratio=" + String.format("%.3f", (double) chaseNs / (double) inlineNs)
        + " chk=" + (sumInline + sumChase));
    check("bench.tag-correct", sumInline == sumChase, "sums differ");
    // Report-only: megamorphic tag() over abstract-Con refs cannot beat the
    // two-load chase (virtual dispatch over nine overrides vs two L1 loads),
    // and no production path calls tag() on mixed Cons — every hot tag read
    // is emitted bytecode (kept as the chase: the fastest unknown-Con form)
    // or a statically-typed field/monomorphic read (measured below). The
    // inline copy exists for those statically-known reads, not this probe.

    Con.W1 mono = (Con.W1) Con.make(w1i, new long[] {42L}, new Object[0]);
    Con.W1[] monos = new Con.W1[size];
    for (int i = 0; i < size; i++) {
      monos[i] = mono;
    }
    for (int w = 0; w < 500; w++) {
      long s = 0;
      for (Con.W1 c : monos) {
        s += c.tag;
      }
      for (Con.W1 c : monos) {
        s += c.info.tag;
      }
      if (s == 0x12345678L) {
        System.out.println("unreachable");
      }
    }
    t0 = System.nanoTime();
    long mInline = 0;
    for (int i = 0; i < iters; i++) {
      for (Con.W1 c : monos) {
        mInline += c.tag;
      }
    }
    long mInlineNs = System.nanoTime() - t0;
    t0 = System.nanoTime();
    long mChase = 0;
    for (int i = 0; i < iters; i++) {
      for (Con.W1 c : monos) {
        mChase += c.info.tag;
      }
    }
    long mChaseNs = System.nanoTime() - t0;
    System.out.println("w19-bench tag-mono inline-ns=" + mInlineNs + " chase-ns=" + mChaseNs
        + " ratio=" + String.format("%.3f", (double) mChaseNs / (double) mInlineNs)
        + " chk=" + (mInline + mChase));
    check("bench.tag-mono-noslower", mInlineNs <= (long) (mChaseNs * 1.25),
        "mono inline " + mInlineNs + "ns vs chase " + mChaseNs + "ns");

    Info ti = thunkInfo();
    Thunk[] thunks = new Thunk[size];
    for (int i = 0; i < size; i++) {
      thunks[i] = Thunk.of0(ti);
      thunks[i].publish(cons[i % cons.length]);
    }
    for (int w = 0; w < 500; w++) {
      long s = 0;
      for (Thunk t : thunks) {
        Object o = t.unwrapWhnfOrNull();
        if (o != null) {
          s += System.identityHashCode(o);
        }
      }
      for (Thunk t : thunks) {
        if (t.stateAcquire() == Thunk.INDIRECTION) {
          Object o = t.payload();
          if (o != null) {
            s += System.identityHashCode(o);
          }
        }
      }
      if (s == 0x12345678L) {
        System.out.println("unreachable");
      }
    }
    t0 = System.nanoTime();
    long pSingle = 0;
    for (int i = 0; i < iters; i++) {
      for (Thunk t : thunks) {
        Object o = t.unwrapWhnfOrNull();
        if (o != null) {
          pSingle += System.identityHashCode(o);
        }
      }
    }
    long singleNs = System.nanoTime() - t0;
    t0 = System.nanoTime();
    long pPair = 0;
    for (int i = 0; i < iters; i++) {
      for (Thunk t : thunks) {
        if (t.stateAcquire() == Thunk.INDIRECTION) {
          Object o = t.payload();
          if (o != null) {
            pPair += System.identityHashCode(o);
          }
        }
      }
    }
    long pairNs = System.nanoTime() - t0;
    System.out.println("w19-bench peek single-ns=" + singleNs + " pair-ns=" + pairNs
        + " ratio=" + String.format("%.3f", (double) pairNs / (double) singleNs)
        + " chk=" + (pSingle + pPair));
    check("bench.peek-correct", pSingle == pPair, "peek sums differ");
    check("bench.peek-noslower", singleNs <= (long) (pairNs * 1.25),
        "single " + singleNs + "ns vs pair " + pairNs + "ns");
  }

  /**
   * ADR 0013 §A2 dead-lane pins: the W14-4 slim hierarchy carries no array
   * lanes on any flat shape (general payloads ride {@code Env}), while the
   * array constructors and the {@code setEnv*} knot-tying family stay for
   * native-hs/codegen compatibility.
   */
  private static void deadLaneLeg() throws Exception {
    check("thunk.base-fields", instanceFields(Thunk.class).equals(
        List.of("info:ghcjvm.rts.Info", "caf:boolean", "stateOrPayload:java.lang.Object",
            "slot0:java.lang.Object")), instanceFields(Thunk.class).toString());
    for (Class<?> sub : new Class<?>[] {Thunk.R1.class, Thunk.R2.class, Thunk.W1.class,
        Thunk.W1R1.class, Thunk.N.class}) {
      List<String> declared = new ArrayList<>();
      for (Field f : sub.getDeclaredFields()) {
        if (!Modifier.isStatic(f.getModifiers())) {
          declared.add(f.getType().getName());
        }
      }
      boolean arrayLane = declared.stream().anyMatch(t -> t.endsWith("[]"));
      check("thunk.noarray-" + sub.getSimpleName(), !arrayLane, declared.toString());
    }
    check("thunk.ctor-arrays",
        Thunk.class.getDeclaredConstructor(Info.class, long[].class, Object[].class) != null,
        "array constructor missing");
    for (String m : new String[] {"setEnv", "setEnvRef1", "setEnvRef2", "setEnvWord1",
        "setEnvWord1Ref1"}) {
      boolean kept;
      try {
        if (m.equals("setEnv")) {
          Thunk.class.getMethod(m, long[].class, Object[].class);
        } else if (m.equals("setEnvRef2")) {
          Thunk.class.getMethod(m, Object.class, Object.class);
        } else if (m.equals("setEnvWord1Ref1")) {
          Thunk.class.getMethod(m, long.class, Object.class);
        } else if (m.equals("setEnvWord1")) {
          Thunk.class.getMethod(m, long.class);
        } else {
          Thunk.class.getMethod(m, Object.class);
        }
        kept = true;
      } catch (NoSuchMethodException e) {
        kept = false;
      }
      check("thunk.keep-" + m, kept, "knot-tying entry missing");
    }
    check("thunk.new-api",
        Thunk.class.getMethod("unwrapWhnfOrNull") != null
            && Thunk.class.getMethod("unwrapWhnf", Object.class) != null,
        "single-acquire API missing");
  }

  private static List<String> instanceFields(Class<?> cls) {
    List<String> out = new ArrayList<>();
    for (Field f : cls.getDeclaredFields()) {
      if (!Modifier.isStatic(f.getModifiers())) {
        out.add(f.getName() + ":" + f.getType().getName());
      }
    }
    return out;
  }

  public static void main(String[] args) throws Exception {
    if (!useCompactObjectHeaders() && !"1".equals(System.getProperty("wave19tag.reexec"))) {
      reexecWithCompactHeaders();
    }
    sizeLeg();
    tagFieldLeg();
    tagAgreementLeg();
    unwrapEquivalenceLeg();
    unwrapRaceLeg();
    unwrapTornLeg();
    benchLeg();
    deadLaneLeg();
    System.out.println("wave19-inline-con-tag-cases " + passed);
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
