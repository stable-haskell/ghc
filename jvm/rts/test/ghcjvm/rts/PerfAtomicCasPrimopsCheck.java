// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * P0 {@code perf-atomic-cas-primops} checks: ticket identity, CAS-miss,
 * holder transparency, word-lane conservation/single-winner, JMM
 * message-passing ordering (INV-RTS-004), owned-guard refusals, and the C2
 * {@code FreqInlineSize} budget table for the owned atomic surface
 * ({@link MutVar#compareAndExchange}, {@link MutVar#casStatus},
 * {@link AddrPointerAtomicOps}, {@link AtomicNandOps},
 * {@link AtomicStorage}).
 *
 * <p>General-purpose and mode-agnostic: synthetic cells and values only, no
 * workload identity, no system properties read (zero flag-sprawl surface).
 * Covers the Raw-Identity CAS fast path (See Note [Raw-Identity CAS Fast
 * Path] in {@link MutVar}) and the monitor-closure decode threading (See
 * Note [Pointer-CAS Monitor Closure] in {@link AddrPointerAtomicOps}):
 * every verdict below must match the pre-slice shape exactly.
 *
 * <p>Run (both modes):
 * {@code java -Xmx384m -Xverify:all --enable-native-access=ALL-UNNAMED -cp
 * <rts>:<rts-test> ghcjvm.rts.PerfAtomicCasPrimopsCheck}, plus the
 * {@code -Xint} variant with the pre-registered user-FFI and RTS-counter
 * diagnostics enabled (the same argv the bench triad assembles from parts).
 */
public final class PerfAtomicCasPrimopsCheck {
  private PerfAtomicCasPrimopsCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      checks++;
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  // ---------------------------------------------------------- ticket identity

  private static void ticketWinIdentity() {
    Object cell = new Object();
    Object update = new Object();
    MutVar mv = new MutVar(cell);
    Object prev = mv.compareAndExchange(cell, update);
    check("ticket-win-identity", prev == cell, String.valueOf(prev));
    check("ticket-win-cell", mv.read() == update, String.valueOf(mv.read()));
  }

  private static void ticketMissIdentity() {
    Object cell = new Object();
    Object other = new Object();
    Object update = new Object();
    MutVar mv = new MutVar(cell);
    Object prev = mv.compareAndExchange(other, update);
    check("ticket-miss-identity", prev == cell, String.valueOf(prev));
    check("ticket-miss-keeps", mv.read() == cell, String.valueOf(mv.read()));
    // A lost race returns the live value and stores nothing; a later
    // correctly-seeded swap still wins.
    Object prev2 = mv.compareAndExchange(cell, update);
    check("ticket-reseed-wins", prev2 == cell && mv.read() == update,
        String.valueOf(mv.read()));
  }

  private static void ticketFlagParity() {
    Object[] cells = {new Object(), new Object(), new Object()};
    Object[] expects = {cells[0], new Object(), cells[2]};
    Object fresh = new Object();
    for (int i = 0; i < cells.length; i++) {
      MutVar a = new MutVar(cells[i]);
      MutVar b = new MutVar(cells[i]);
      Object prev = a.compareAndExchange(expects[i], fresh);
      int flag = b.casStatus(expects[i], fresh);
      boolean hit = (prev == Thunk.derefLinkHolder(expects[i]));
      check("ticket-flag-parity-" + i, (flag == 0) == hit,
          "flag=" + flag + " hit=" + hit);
      check("ticket-flag-cell-" + i, a.read() == b.read());
    }
    // Uncontended status-only hit installs without exposing the witness.
    MutVar mv = new MutVar(fresh);
    Object upd = new Object();
    check("ticket-status-hit", mv.casStatus(fresh, upd) == 0);
    check("ticket-status-cell", mv.read() == upd, String.valueOf(mv.read()));
    check("ticket-status-miss", mv.casStatus(fresh, fresh) == 1);
    check("ticket-status-miss-cell", mv.read() == upd, String.valueOf(mv.read()));
  }

  private static void ticketHolderMatch() {
    Info kInfo = Info.constructor("K", 1, new byte[] {Abi.REP_INT});
    Con payload = Con.make(kInfo, new long[] {1}, new Object[0]);
    Con update = Con.make(kInfo, new long[] {9}, new Object[0]);
    Thunk holder = Thunk.linkHolder();
    holder.publish(payload);
    // Holder-transparent hit: expectation is the linked payload, the cell
    // holding it swaps, and the raw holder rides back as the ticket.
    MutVar mv = new MutVar(holder);
    Object prev = mv.compareAndExchange(payload, update);
    check("ticket-holder-hit", prev == holder && mv.read() == update,
        "prev=" + prev.getClass().getSimpleName());
    // Holder-transparent miss: an unrelated expectation returns the raw
    // cell and stores nothing (raw-identity fast path must not fire).
    Thunk holder2 = Thunk.linkHolder();
    holder2.publish(payload);
    MutVar mv2 = new MutVar(holder2);
    Con alien = Con.make(kInfo, new long[] {7}, new Object[0]);
    Object prev2 = mv2.compareAndExchange(alien, update);
    check("ticket-holder-miss", prev2 == holder2 && mv2.read() == holder2,
        "prev=" + prev2.getClass().getSimpleName());
    check("ticket-holder-status-miss", mv2.casStatus(alien, update) == 1);
  }

  // ---------------------------------------------------------- word lanes

  private static final long[] WITNESS_GRID =
      {0L, 1L, -1L, 7L, 0x123456789ABCDEF0L, Long.MIN_VALUE, Long.MAX_VALUE};

  private static void wordCasWitness() {
    ByteArray a = ByteArrayOps.newByteArray(8);
    for (long v : WITNESS_GRID) {
      a.atomicWriteWord(0, v);
      long wit = a.casWord(0, v, v + 1);
      check("word-cas-win-" + v, wit == v && a.atomicReadWord(0) == v + 1,
          "wit=" + wit + " cell=" + a.atomicReadWord(0));
      long miss = a.casWord(0, v, 0L);
      check("word-cas-miss-" + v, miss == v + 1 && a.atomicReadWord(0) == v + 1,
          "wit=" + miss + " cell=" + a.atomicReadWord(0));
    }
    // Fetch-add wraps mod 2^64 and returns the prior value.
    a.atomicWriteWord(0, -1L);
    check("word-fetchadd-wrap", a.fetchAddWord(0, 1L) == -1L
        && a.atomicReadWord(0) == 0L, "cell=" + a.atomicReadWord(0));
  }

  private static void wordConservation() throws Exception {
    // Four threads share one 8-byte cell: each performs a CAS-loop
    // increment plus a fetch-add per round, the same op mix as the
    // contended atomic-primop workload at small scale (synthetic counts).
    final ByteArray cell = ByteArrayOps.newByteArray(8);
    cell.atomicWriteWord(0, 0L);
    final int workers = 4;
    final int rounds = 250;
    final AtomicReference<Throwable> failure = new AtomicReference<>();
    Thread[] ts = new Thread[workers];
    for (int w = 0; w < workers; w++) {
      ts[w] = new Thread(() -> {
        try {
          for (int k = 0; k < rounds; k++) {
            for (;;) {
              long old = cell.atomicReadWord(0);
              if (cell.casWord(0, old, old + 1) == old) {
                break;
              }
            }
            cell.fetchAddWord(0, 1L);
          }
        } catch (Throwable t) {
          failure.compareAndSet(null, t);
        }
      }, "p0-cons-" + w);
      ts[w].setDaemon(true);
      ts[w].start();
    }
    for (Thread t : ts) {
      t.join(60_000);
      if (t.isAlive()) {
        throw new AssertionError("conservation worker stuck");
      }
    }
    if (failure.get() != null) {
      throw new AssertionError("conservation worker failed", failure.get());
    }
    check("word-conservation", cell.atomicReadWord(0) == 2L * workers * rounds,
        "cell=" + cell.atomicReadWord(0));
  }

  private static void wordSingleWinner() throws Exception {
    final ByteArray cell = ByteArrayOps.newByteArray(8);
    cell.atomicWriteWord(0, 0L);
    final int workers = 4;
    final AtomicInteger wins = new AtomicInteger(0);
    final AtomicReference<Throwable> failure = new AtomicReference<>();
    Thread[] ts = new Thread[workers];
    for (int w = 0; w < workers; w++) {
      final long id = w + 1;
      ts[w] = new Thread(() -> {
        try {
          if (cell.casWord(0, 0L, id) == 0L) {
            wins.incrementAndGet();
          }
        } catch (Throwable t) {
          failure.compareAndSet(null, t);
        }
      }, "p0-winner-" + w);
      ts[w].setDaemon(true);
      ts[w].start();
    }
    for (Thread t : ts) {
      t.join(60_000);
      if (t.isAlive()) {
        throw new AssertionError("single-winner worker stuck");
      }
    }
    if (failure.get() != null) {
      throw new AssertionError("single-winner worker failed", failure.get());
    }
    long v = cell.atomicReadWord(0);
    check("word-single-winner", wins.get() == 1 && v >= 1 && v <= workers,
        "wins=" + wins.get() + " cell=" + v);
  }

  // ---------------------------------------------------------- JMM ordering

  private static void mpMutVar() throws Exception {
    // Message passing through MutVar release/acquire: the payload write
    // precedes the flag release on the writer; the flag acquire precedes
    // the payload read on the reader. Zero forbidden observations.
    final MutVar payload = new MutVar(null);
    final MutVar flag = new MutVar(null);
    final Object token = new Object();
    final int iters = 1000;
    final AtomicReference<Throwable> failure = new AtomicReference<>();
    final AtomicInteger bad = new AtomicInteger(0);
    Thread writer = new Thread(() -> {
      try {
        for (int k = 0; k < iters; k++) {
          Object msg = new Object();
          payload.write(msg);
          flag.write(token);
          while (flag.read() == token) {
            Thread.yield();
          }
          payload.write(null);
        }
      } catch (Throwable t) {
        failure.compareAndSet(null, t);
      }
    }, "p0-mp-writer");
    writer.setDaemon(true);
    Thread reader = new Thread(() -> {
      try {
        for (int k = 0; k < iters; k++) {
          while (flag.read() != token) {
            Thread.yield();
          }
          if (payload.read() == null) {
            bad.incrementAndGet();
          }
          flag.write(null);
        }
      } catch (Throwable t) {
        failure.compareAndSet(null, t);
      }
    }, "p0-mp-reader");
    reader.setDaemon(true);
    writer.start();
    reader.start();
    writer.join(60_000);
    reader.join(60_000);
    if (writer.isAlive() || reader.isAlive()) {
      throw new AssertionError("mp workers stuck");
    }
    if (failure.get() != null) {
      throw new AssertionError("mp worker failed", failure.get());
    }
    check("jmm-mp-mutvar", bad.get() == 0, "bad=" + bad.get());
  }

  private static void mpWordLane() throws Exception {
    // Same message-passing shape over the volatile word lanes: payload
    // lane first, flag lane second; flag acquire first, payload read
    // second. Sequentially-consistent volatile lanes forbid staleness.
    final ByteArray lanes = ByteArrayOps.newByteArray(16);
    lanes.atomicWriteWord(0, 0L);
    lanes.atomicWriteWord(8, 0L);
    final int iters = 1000;
    final AtomicReference<Throwable> failure = new AtomicReference<>();
    final AtomicInteger bad = new AtomicInteger(0);
    Thread writer = new Thread(() -> {
      try {
        for (int k = 1; k <= iters; k++) {
          lanes.atomicWriteWord(0, k);
          lanes.atomicWriteWord(8, k);
          while (lanes.atomicReadWord(8) != 0L) {
            Thread.yield();
          }
        }
      } catch (Throwable t) {
        failure.compareAndSet(null, t);
      }
    }, "p0-mpw-writer");
    writer.setDaemon(true);
    Thread reader = new Thread(() -> {
      try {
        for (int k = 1; k <= iters; k++) {
          long f;
          while ((f = lanes.atomicReadWord(8)) != k) {
            // Only idle (0) or the awaited sequence value is ever
            // visible; anything else is a torn publication.
            if (f != 0L && f != k) {
              bad.incrementAndGet();
            }
            Thread.yield();
          }
          if (lanes.atomicReadWord(0) != k) {
            bad.incrementAndGet();
          }
          lanes.atomicWriteWord(8, 0L);
        }
      } catch (Throwable t) {
        failure.compareAndSet(null, t);
      }
    }, "p0-mpw-reader");
    reader.setDaemon(true);
    writer.start();
    reader.start();
    writer.join(60_000);
    reader.join(60_000);
    if (writer.isAlive() || reader.isAlive()) {
      throw new AssertionError("mpw workers stuck");
    }
    if (failure.get() != null) {
      throw new AssertionError("mpw worker failed", failure.get());
    }
    check("jmm-mp-wordlane", bad.get() == 0, "bad=" + bad.get());
  }

  // ---------------------------------------------------------- owned guards

  private static void refuses(String name, Runnable action,
      Class<? extends Throwable> type, String fragment) {
    try {
      action.run();
    } catch (Throwable t) {
      boolean ok = type.isInstance(t) && t.getMessage() != null
          && t.getMessage().contains(fragment);
      check(name, ok, String.valueOf(t));
      return;
    }
    check(name, false, "admitted");
  }

  private static void ownedRefusals() {
    Object expect = new Object();
    Object update = new Object();
    refuses("refuse-casaddr-null",
        () -> AddrPointerAtomicOps.casAddr(null, null, null),
        IllegalStateException.class, "REFUSED");
    refuses("refuse-exchange-null",
        () -> AddrPointerAtomicOps.exchangeAddr(null, null),
        IllegalStateException.class, "REFUSED");
    refuses("refuse-nand-null",
        () -> AtomicNandOps.addr(null, 1L, 2L),
        IllegalStateException.class, "REFUSED");
    refuses("refuse-nand-array-wrongtype",
        () -> AtomicNandOps.array(expect, 0L, 1L, 2L),
        IllegalArgumentException.class, "not a ByteArray");
    // Wrong profile: a pure address is not a NATIVE lane.
    Addr pure = Addr.nullAddr();
    refuses("refuse-casaddr-profile",
        () -> AddrPointerAtomicOps.casAddr(pure, pure, pure),
        IllegalStateException.class, "REFUSED");
    try (NativeSegment src = new NativeSegment(16)) {
      // Misaligned token: absolute address is 8-misaligned.
      Addr odd = src.addr(1);
      refuses("refuse-casaddr-misaligned",
          () -> AddrPointerAtomicOps.casAddr(odd, pure, pure),
          IndexOutOfBoundsException.class, "aligned");
      // Out-of-span lane.
      Addr far = src.addr(16);
      refuses("refuse-casaddr-span",
          () -> AddrPointerAtomicOps.casAddr(far, pure, pure),
          IndexOutOfBoundsException.class, "span");
    }
    // Read-only NAND pre-check stays loud before any handle op.
    NativeSegment readOnly =
        NativeSegment.readOnlyCString(new byte[] {1, 2, 3, 4, 5, 6, 7, 8});
    refuses("refuse-nand-readonly",
        () -> AtomicNandOps.addr(readOnly.addr(0), 1L, 0L),
        IllegalStateException.class, "REFUSED");
  }

  // ---------------------------------------------------------- budgets

  private static int codeSize(Class<?> c, String method) throws Exception {
    String res = c.getSimpleName() + ".class";
    try (var raw = c.getResourceAsStream(res)) {
      if (raw == null) {
        throw new AssertionError("no class resource " + res);
      }
      byte[] bytes = raw.readAllBytes();
      ClassModel cm = ClassFile.of().parse(bytes);
      for (MethodModel mm : cm.methods()) {
        if (!mm.methodName().stringValue().equals(method)) {
          continue;
        }
        var code = mm.code();
        if (code.isEmpty()) {
          return -1;
        }
        CodeModel cmodel = code.get();
        int sum = 0;
        for (CodeElement e : cmodel) {
          if (e instanceof Instruction i) {
            sum += i.sizeInBytes();
          }
        }
        return sum;
      }
    }
    return -1;
  }

  private static void budget(String label, Class<?> c, String method) throws Exception {
    int size = codeSize(c, method);
    check("budget-present-" + label, size >= 0, "missing " + method);
    check("budget-hot-" + label, size >= 0 && size <= 325,
        c.getSimpleName() + "." + method + "=" + size + "B");
    System.out.println(
        "p0-bytecode " + c.getSimpleName() + "." + method + "=" + size + "B");
  }

  private static void budgets() throws Exception {
    budget("mutvar-cax", MutVar.class, "compareAndExchange");
    budget("mutvar-status", MutVar.class, "casStatus");
    budget("mutvar-read", MutVar.class, "read");
    budget("mutvar-write", MutVar.class, "write");
    budget("mutvar-cas", MutVar.class, "cas");
    budget("mutvar-xchg", MutVar.class, "getAndSet");
    budget("nand-addr", AtomicNandOps.class, "addr");
    budget("nand-array", AtomicNandOps.class, "array");
    budget("ptrcas-cas", AddrPointerAtomicOps.class, "casAddr");
    budget("ptrcas-xchg", AddrPointerAtomicOps.class, "exchangeAddr");
    budget("ptrcas-decode", AddrPointerAtomicOps.class, "decodeWitness");
    budget("ptrcas-bits", AddrPointerAtomicOps.class, "valueBits");
    budget("ptrcas-publish", AddrPointerAtomicOps.class, "publishAfterRmw");
    // The monitor-held RMW step itself is the documented slow path (never
    // an inline candidate): pin that the shells stay tiny instead of
    // asserting a budget the design intentionally exceeds.
    int rmw = codeSize(AddrPointerAtomicOps.class, "rmw");
    check("budget-rmw-outlined", rmw > 325, "rmw=" + rmw + "B");
    System.out.println("p0-bytecode AddrPointerAtomicOps.rmw=" + rmw + "B (slow path)");
  }

  private static void seamDescriptors() throws Exception {
    var cax = MutVar.class.getMethod(
        "compareAndExchange", Object.class, Object.class);
    check("seam-cax", cax.getReturnType() == Object.class
        && java.lang.reflect.Modifier.isPublic(cax.getModifiers()));
    var status = MutVar.class.getMethod("casStatus", Object.class, Object.class);
    check("seam-status", status.getReturnType() == int.class
        && java.lang.reflect.Modifier.isPublic(status.getModifiers()));
    // The monitor-closure threading: decode takes the hoisted owner/token
    // (5 params, no raw Addr re-read).
    var decode = AddrPointerAtomicOps.class.getDeclaredMethod("decodeWitness",
        NativeSegment.class, long.class, long.class,
        NativeSegment.PointerCellTable.class, String.class);
    check("seam-decode-threaded",
        decode.getReturnType() == Addr.class
            && java.lang.reflect.Modifier.isPrivate(decode.getModifiers()));
  }

  public static void main(String[] args) throws Exception {
    seamDescriptors();
    ticketWinIdentity();
    ticketMissIdentity();
    ticketFlagParity();
    ticketHolderMatch();
    wordCasWitness();
    wordConservation();
    wordSingleWinner();
    mpMutVar();
    mpWordLane();
    ownedRefusals();
    budgets();
    if (failures != 0) {
      System.out.println("FAILED perf-atomic-cas-primops: " + failures);
      System.exit(1);
    }
    System.out.println("perf-atomic-cas-primops-cases " + checks);
  }
}
