// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Focused pins for the RTS static-pointer table ({@code hs_spt_lookup} /
 * {@code hs_spt_key_count} / {@code hs_spt_keys} in {@link MallocOps},
 * populated from {@link Con#noteConstructed}).
 *
 * <p>The legs pin the upstream ({@code rts/StaticPtrTable.c},
 * {@code GHC.Internal.StaticPtr}) contract: a null key pointer misses to
 * {@code NULL}, an unknown fingerprint misses to {@code NULL}, a hit
 * returns the {@link HeapAddrOps#fromValue} identity address so {@code
 * addrToAny#} inverts to the exact registered closure, duplicate
 * registration keeps the first closure, enumeration publishes stable
 * 8-aligned per-key images (see Note [SPT key images] in {@link
 * MallocOps}) that decode back to registered fingerprints, truncation and
 * degenerate arguments fail closed, and concurrent registration stays
 * linearizable with first-wins duplicates.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.StaticPtrTableCheck}. Prints one deterministic summary line.
 */
@SuppressWarnings("restricted")
public final class StaticPtrTableCheck {
  private StaticPtrTableCheck() {}

  private static int checks;

  /** Distinctive fingerprint salt: no other suite mints this lane. */
  private static final long SALT_W0 = 0x5350543135393030L;

  private static final long SALT_W1 = 0x77503135396E6F77L;

  private static final Info SPT_INFO =
      Info.constructor(
          "GHC.Internal.StaticPtr.StaticPtr",
          1,
          new byte[] {Abi.REP_WORD, Abi.REP_WORD, Abi.REP_REF});

  private static final Info SPT_INFO_UNIT_QUALIFIED =
      Info.constructor(
          "ghc-internal:GHC.Internal.StaticPtr.StaticPtr",
          1,
          new byte[] {Abi.REP_WORD, Abi.REP_WORD, Abi.REP_REF});

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("StaticPtrTableCheck: " + name);
    }
    checks++;
  }

  private static Con staticPtr(long w0, long w1, Object payload, Info info) {
    return Con.make(info, new long[] {w0, w1}, new Object[] {payload});
  }

  private static Addr keyAddr(long w0, long w1, java.util.List<Object> keepAlive) {
    NativeSegment seg = new NativeSegment(16);
    seg.setLong(0, w0);
    seg.setLong(8, w1);
    keepAlive.add(seg);
    return Addr.nativeAddr(seg, 0);
  }

  private static Addr lookup(long w0, long w1, java.util.List<Object> keepAlive) {
    Object res =
        MallocOps.invokeForeign("hs_spt_lookup", "addr->addr", new Object[] {keyAddr(w0, w1, keepAlive)});
    check("lookup returns Addr", res instanceof Addr);
    return (Addr) res;
  }

  private static long keyCount() {
    Object res = MallocOps.invokeForeign("hs_spt_key_count", "->int32", new Object[] {});
    check("key_count returns number", res instanceof Number);
    return ((Number) res).longValue();
  }

  private static long[] enumerate(int max, java.util.List<Object> keepAlive) {
    NativeSegment out = new NativeSegment(Math.max(8L, (long) max * 8L));
    keepAlive.add(out);
    Object res =
        MallocOps.invokeForeign(
            "hs_spt_keys", "addr,int32->int32", new Object[] {Addr.nativeAddr(out, 0), max});
    check("keys returns number", res instanceof Number);
    long count = ((Number) res).longValue();
    long[] addrs = new long[(int) count];
    for (int i = 0; i < count; i++) {
      addrs[i] = out.getLong((long) i * 8L);
    }
    return addrs;
  }

  private static long[] readKey(long addr) {
    java.lang.foreign.MemorySegment seg =
        java.lang.foreign.MemorySegment.ofAddress(addr).reinterpret(16);
    return new long[] {
      seg.get(java.lang.foreign.ValueLayout.JAVA_LONG_UNALIGNED, 0),
      seg.get(java.lang.foreign.ValueLayout.JAVA_LONG_UNALIGNED, 8)
    };
  }

  private static void lookupLegs(java.util.List<Object> keepAlive) {
    long base = keyCount();
    Con c0 = staticPtr(SALT_W0, SALT_W1, "spt-payload-0", SPT_INFO);
    Con c1 = staticPtr(SALT_W0 + 1, SALT_W1, "spt-payload-1", SPT_INFO_UNIT_QUALIFIED);
    check("count delta after two registrations", keyCount() == base + 2);

    Addr hit0 = lookup(SALT_W0, SALT_W1, keepAlive);
    check("hit is managed identity", hit0.profile() == Addr.Profile.MANAGED && hit0.token == 0L);
    check("hit inverts to registered closure", HeapAddrOps.toValue(hit0) == c0);

    Addr hit1 = lookup(SALT_W0 + 1, SALT_W1, keepAlive);
    check("unit-qualified registration inverts", HeapAddrOps.toValue(hit1) == c1);

    Addr miss = lookup(0x7E6F5F737563684CL, 0x5F6D697373696E67L, keepAlive);
    check("miss returns nullAddr", miss == Addr.nullAddr());

    Object nullKey =
        MallocOps.invokeForeign(
            "hs_spt_lookup", "addr->addr", new Object[] {Addr.nullAddr()});
    check("null key pointer returns nullAddr", nullKey == Addr.nullAddr());

    Object noArg = MallocOps.invokeForeign("hs_spt_lookup", "addr->addr", new Object[] {});
    check("missing key argument returns nullAddr", noArg == Addr.nullAddr());

    Con rival = staticPtr(SALT_W0, SALT_W1, "spt-payload-rival", SPT_INFO);
    check("duplicate registration keeps first", HeapAddrOps.toValue(lookup(SALT_W0, SALT_W1, keepAlive)) == c0);
    check("duplicate keeps table size", keyCount() == base + 2);
    check("rival closure not stored", rival != c0);
  }

  private static void enumerateLegs(java.util.List<Object> keepAlive) {
    long base = keyCount();
    int fresh = 5;
    for (int i = 0; i < fresh; i++) {
      staticPtr(SALT_W0 + 100 + i, SALT_W1 - i, "spt-enum-" + i, SPT_INFO);
    }
    check("count delta after enum registrations", keyCount() == base + fresh);

    long[] addrs = enumerate((int) (keyCount() + 8), keepAlive);
    check("full enumeration covers table", addrs.length == keyCount());
    java.util.HashSet<String> seen = new java.util.HashSet<>();
    for (long addr : addrs) {
      check("key image 8-aligned", (addr & 7L) == 0L);
      check("key image nonzero", addr != 0L);
      long[] key = readKey(addr);
      seen.add(key[0] + "/" + key[1]);
    }
    for (int i = 0; i < fresh; i++) {
      check("fresh key enumerated", seen.contains((SALT_W0 + 100 + i) + "/" + (SALT_W1 - i)));
    }

    long[] again = enumerate((int) (keyCount() + 8), keepAlive);
    java.util.HashSet<Long> first = new java.util.HashSet<>();
    for (long addr : addrs) {
      first.add(addr);
    }
    check("stable image set across calls", again.length == addrs.length);
    for (long addr : again) {
      check("stable image address across calls", first.contains(addr));
    }

    long[] truncated = enumerate(2, keepAlive);
    check("truncated enumeration honors max", truncated.length == 2);

    Object nullOut =
        MallocOps.invokeForeign(
            "hs_spt_keys", "addr,int32->int32", new Object[] {Addr.nullAddr(), 8});
    check("null out pointer yields 0", ((Number) nullOut).longValue() == 0L);

    Object zeroMax =
        MallocOps.invokeForeign(
            "hs_spt_keys",
            "addr,int32->int32",
            new Object[] {Addr.nativeAddr(new NativeSegment(8), 0), 0});
    check("zero max yields 0", ((Number) zeroMax).longValue() == 0L);

    NativeSegment scratch = new NativeSegment(8);
    keepAlive.add(scratch);
    Object negativeMax =
        MallocOps.invokeForeign(
            "hs_spt_keys",
            "addr,int32->int32",
            new Object[] {Addr.nativeAddr(scratch, 0), -3});
    check("negative max yields 0", ((Number) negativeMax).longValue() == 0L);

    Object missingArgs = MallocOps.invokeForeign("hs_spt_keys", "addr,int32->int32", new Object[] {});
    check("missing keys arguments yield 0", ((Number) missingArgs).longValue() == 0L);
  }

  private static void boundaryLegs(java.util.List<Object> keepAlive) {
    long base = keyCount();
    MallocOps.registerStaticPtr(SALT_W0 + 900, SALT_W1 + 900, null);
    check("null closure registration ignored", keyCount() == base);
    check("null closure key misses", lookup(SALT_W0 + 900, SALT_W1 + 900, keepAlive) == Addr.nullAddr());

    MallocOps.registerStaticPtr(0L, 0L, staticPtr(0L, 0L, "spt-zero", SPT_INFO));
    check("zero fingerprint registers", keyCount() == base + 1);
    check(
        "zero fingerprint roundtrips",
        HeapAddrOps.toValue(lookup(0L, 0L, keepAlive)) instanceof Con);
  }

  private static void refusalLegs(java.util.List<Object> keepAlive) {
    // A MANAGED identity address is not a native key pointer: both entries
    // refuse loudly (REFUSED) instead of misreading it or answering NULL.
    Addr managed =
        HeapAddrOps.fromValue(
            staticPtr(SALT_W0 + 901, SALT_W1 + 901, "spt-managed", SPT_INFO));
    keepAlive.add(managed);
    boolean lookupRefused = false;
    try {
      MallocOps.invokeForeign("hs_spt_lookup", "addr->addr", new Object[] {managed});
    } catch (IllegalStateException e) {
      lookupRefused = e.getMessage() != null && e.getMessage().contains("REFUSED");
    }
    check("managed key carrier refuses", lookupRefused);

    boolean keysRefused = false;
    try {
      MallocOps.invokeForeign(
          "hs_spt_keys", "addr,int32->int32", new Object[] {managed, 4});
    } catch (IllegalStateException e) {
      keysRefused = e.getMessage() != null && e.getMessage().contains("REFUSED");
    }
    check("managed out carrier refuses", keysRefused);
  }

  private static void concurrentLegs() throws InterruptedException {
    long base = keyCount();
    int threads = 8;
    int perThread = 32;
    long dupW0 = SALT_W0 + 700;
    long dupW1 = SALT_W1 + 700;
    java.util.concurrent.ConcurrentLinkedQueue<Con> contenders =
        new java.util.concurrent.ConcurrentLinkedQueue<>();
    java.util.concurrent.CountDownLatch ready = new java.util.concurrent.CountDownLatch(threads);
    java.util.concurrent.CountDownLatch fire = new java.util.concurrent.CountDownLatch(1);
    java.util.concurrent.CountDownLatch done = new java.util.concurrent.CountDownLatch(threads);
    java.util.concurrent.atomic.AtomicReference<Throwable> failure =
        new java.util.concurrent.atomic.AtomicReference<>();
    for (int t = 0; t < threads; t++) {
      final int id = t;
      Thread thread =
          new Thread(
              () -> {
                ready.countDown();
                try {
                  fire.await();
                  for (int i = 0; i < perThread; i++) {
                    long w0 = SALT_W0 + 1000 + (long) id * perThread + i;
                    MallocOps.registerStaticPtr(
                        w0, SALT_W1 + id, staticPtr(w0, SALT_W1 + id, "spt-race", SPT_INFO));
                  }
                  Con contender = staticPtr(dupW0, dupW1, "spt-dup-" + id, SPT_INFO);
                  contenders.add(contender);
                  MallocOps.registerStaticPtr(dupW0, dupW1, contender);
                } catch (Throwable e) {
                  failure.compareAndSet(null, e);
                } finally {
                  done.countDown();
                }
              });
      thread.setDaemon(true);
      thread.start();
    }
    ready.await();
    fire.countDown();
    done.await();
    check("no racy registration failure", failure.get() == null);
    check(
        "concurrent delta is exact",
        keyCount() == base + (long) threads * perThread + 1);

    java.util.List<Object> keepAlive = new java.util.ArrayList<>();
    Object res =
        MallocOps.invokeForeign(
            "hs_spt_lookup", "addr->addr", new Object[] {keyAddr(dupW0, dupW1, keepAlive)});
    check("racy duplicate resolves", res instanceof Addr && res != Addr.nullAddr());
    Object winner = HeapAddrOps.toValue((Addr) res);
    check("racy duplicate is one contender", contenders.contains(winner));
    Object resAgain =
        MallocOps.invokeForeign(
            "hs_spt_lookup", "addr->addr", new Object[] {keyAddr(dupW0, dupW1, keepAlive)});
    check("racy duplicate is stable", HeapAddrOps.toValue((Addr) resAgain) == winner);
    for (int t = 0; t < threads; t++) {
      for (int i = 0; i < perThread; i += 7) {
        long w0 = SALT_W0 + 1000 + (long) t * perThread + i;
        Object slot =
            MallocOps.invokeForeign(
                "hs_spt_lookup", "addr->addr", new Object[] {keyAddr(w0, SALT_W1 + t, keepAlive)});
        check("racy key roundtrips", slot instanceof Addr && HeapAddrOps.toValue((Addr) slot) instanceof Con);
      }
    }
  }

  /** Runs every section; returns the failure count. Callable from {@link SelfCheck}. */
  public static int run() {
    java.util.List<Object> keepAlive = new java.util.ArrayList<>();
    lookupLegs(keepAlive);
    enumerateLegs(keepAlive);
    boundaryLegs(keepAlive);
    refusalLegs(keepAlive);
    try {
      concurrentLegs();
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new AssertionError("StaticPtrTableCheck: concurrent legs interrupted", e);
    }
    java.lang.ref.Reference.reachabilityFence(keepAlive);
    return 0;
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: StaticPtrTableCheck");
    }
    run();
    System.out.println("staticptrtable-cases " + (checks));
  }
}
