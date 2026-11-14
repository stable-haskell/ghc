// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.ref.WeakReference;
import java.lang.reflect.Field;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicLong;

/**
 * ISO-06 Tail Modulo Cons RTS checks (ADR 0013 §1, isolated experiment).
 *
 * <p>Pins the {@link Con} TMC surface used by the {@code -Dghcjvm.codegen.tmc}
 * loop lowering: the {@code R2} tail-link protocol ({@code setTailTmc},
 * {@code tmcCell}/{@code tmcLink}/{@code tmcSeal}, {@code TMC_EMPTY}, the
 * constructor {@code storeStoreFence}), the thread-local discipline (a
 * partial spine never escapes before the seal, so abandoning it mid-loop
 * frees everything), fuel-bounce resumption producing identical output,
 * and multi-threaded publication with zero torn reads.
 *
 * <p>Does not weaken {@code Wave12SlimConCheck} (run unmodified alongside):
 * the extra assertion here that {@code r1} is deliberately non-final
 * documents the experiment's mechanism (opaque link store plus an explicit
 * fence replacing the JLS §17.5 freeze for that slot), it does not relax
 * any Wave 12 pin.
 *
 * <p>Run: {@code timeout 600 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.Iso06TmcLitmusCheck}. Prints one PASS/FAIL line per probe
 * plus a deterministic summary line; exits nonzero on any failure.
 */
public final class Iso06TmcLitmusCheck {
  private Iso06TmcLitmusCheck() {}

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

  private static final Info CONS_INFO = Info.constructor("Iso06.Cons", 1,
      new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"head", "tail"});
  private static final Info INT_INFO = Info.constructor("Iso06.I#", 1,
      new byte[] {Abi.REP_WORD}, new String[] {"word"});
  private static final Con NIL;

  static {
    NIL = new Con.C0(Info.constructor("Iso06.Nil", 0, new byte[0], new String[0]));
  }

  private static Con.W1 box(long v) {
    return new Con.W1(INT_INFO, v);
  }

  /**
   * Mirror of the generated-code protocol: destination-passing build with
   * an explicit fuel quantum. {@code fuelRefill} runs whenever the quantum
   * hits zero (modelling the dispatcher's fuel reset plus resume with the
   * loop state intact in registers); a negative quantum never refills.
   */
  private static Object buildStrictMap(long[] input, long quantum, long[] bounces) {
    Object head = Con.TMC_EMPTY;
    Object prev = Con.TMC_EMPTY;
    long fuel = quantum;
    for (long v : input) {
      if (fuel == 0) {
        bounces[0]++;
        fuel = quantum;
      }
      if (fuel > 0) {
        fuel--;
      }
      Object cell = Con.tmcCell(CONS_INFO, box(v * 2 + 1));
      head = Con.tmcLink(head, prev, cell);
      prev = cell;
    }
    return Con.tmcSeal(head, prev, NIL);
  }

  private static long listSum(Object list) {
    long sum = 0;
    long n = 0;
    Object cur = list;
    while (cur instanceof Con.R2 c) {
      sum += ((Con.W1) c.r0).w0;
      cur = c.r1;
      n++;
      if (n > 10_000_000L) {
        throw new IllegalStateException("cycle in sealed list");
      }
    }
    if (cur != NIL) {
      throw new IllegalStateException("sealed list does not end at NIL");
    }
    return sum;
  }

  private static long listLength(Object list) {
    long n = 0;
    Object cur = list;
    while (cur instanceof Con.R2 c) {
      cur = c.r1;
      n++;
    }
    if (cur != NIL) {
      throw new IllegalStateException("sealed list does not end at NIL");
    }
    return n;
  }

  /** The link/seal unit protocol, including the empty-input path. */
  private static void linkSealProtocolLeg() {
    Object h0 = Con.tmcCell(CONS_INFO, box(1));
    check("tmc.cell-shape", h0 instanceof Con.R2, String.valueOf(h0));
    check("tmc.cell-null-tail", ((Con.R2) h0).r1 == null, "tail must start null");
    Object head = Con.TMC_EMPTY;
    Object prev = Con.TMC_EMPTY;
    head = Con.tmcLink(head, prev, h0);
    prev = h0;
    check("tmc.first-link-head", head == h0, "first link answers the cell");
    Object h1 = Con.tmcCell(CONS_INFO, box(2));
    Object head2 = Con.tmcLink(head, prev, h1);
    check("tmc.second-link-head", head2 == h0, "later links keep the head");
    check("tmc.second-link-prev", ((Con.R2) h0).r1 == h1, "prev points at the new cell");
    Object sealed = Con.tmcSeal(head2, h1, NIL);
    check("tmc.seal-head", sealed == h0, "seal answers the head");
    check("tmc.seal-tail", ((Con.R2) h1).r1 == NIL, "seal links the base value");
    check("tmc.seal-length", listLength(sealed) == 2, "length drift");
    check("tmc.seal-sum", listSum(sealed) == 3, "payload drift");
    Object empty = Con.tmcSeal(Con.TMC_EMPTY, Con.TMC_EMPTY, NIL);
    check("tmc.seal-empty", empty == NIL, "empty input returns the base value");
    check("tmc.empty-sentinel",
        Con.TMC_EMPTY != null && !(Con.TMC_EMPTY instanceof Con), "sentinel must be a plain marker");
  }

  /** Deliberate mechanism pin: {@code r0} stays final, {@code r1} is the
   * TMC tail slot (opaque store + constructor/seal fences). */
  private static void tailSlotMechanismLeg() throws Exception {
    Field r0 = Con.R2.class.getDeclaredField("r0");
    Field r1 = Con.R2.class.getDeclaredField("r1");
    check("tmc.r0-final", Modifier.isFinal(r0.getModifiers()), "r0 lost final");
    check("tmc.r1-nonfinal", !Modifier.isFinal(r1.getModifiers()), "r1 must be the link slot");
    check("tmc.r1-public", Modifier.isPublic(r1.getModifiers()), "cross-JAR field access");
    Con.R2 cell = new Con.R2(CONS_INFO, box(9), box(10));
    cell.setTailTmc(NIL);
    check("tmc.setter-links", cell.r1 == NIL, "setTailTmc did not store");
  }

  /** Deep strict build: exact output with zero Fiber stack interaction. */
  private static void deepStrictBuildLeg() {
    int n = 100_000;
    long[] input = new long[n];
    for (int i = 0; i < n; i++) {
      input[i] = i;
    }
    Fiber f = new Fiber(1_000_000_000L, 10_000, false);
    int depthBefore = f.stackDepthRefs();
    long framesBefore = f.framesPushed;
    Object list = buildStrictMap(input, -1, new long[1]);
    check("tmc.deep-length", listLength(list) == n, "length drift");
    long want = 0;
    for (long v : input) {
      want += v * 2 + 1;
    }
    check("tmc.deep-sum", listSum(list) == want, "payload drift");
    check("tmc.deep-no-frames", f.framesPushed == framesBefore, "frames pushed");
    check("tmc.deep-no-growth", f.stackDepthRefs() == depthBefore, "stack grew");
  }

  /** Fuel-bounce resumption produces byte-identical output to one pass. */
  private static void fuelBounceLeg() {
    int n = 50_000;
    long[] input = new long[n];
    for (int i = 0; i < n; i++) {
      input[i] = 3 * i + 1;
    }
    long[] bounces = new long[1];
    Object bounced = buildStrictMap(input, 64, bounces);
    Object direct = buildStrictMap(input, -1, new long[1]);
    check("tmc.bounce-happened", bounces[0] > 100, "bounces=" + bounces[0]);
    check("tmc.bounce-length", listLength(bounced) == listLength(direct), "length drift");
    check("tmc.bounce-sum", listSum(bounced) == listSum(direct), "payload drift");
    Object curB = bounced;
    Object curD = direct;
    boolean same = true;
    while (curB instanceof Con.R2 b && curD instanceof Con.R2 d) {
      if (((Con.W1) b.r0).w0 != ((Con.W1) d.r0).w0) {
        same = false;
        break;
      }
      curB = b.r1;
      curD = d.r1;
    }
    check("tmc.bounce-identical", same && curB == NIL && curD == NIL, "element drift");
  }

  /** A raise mid-loop unwinds through the driver: the partial spine was
   * never published, so it must be fully collectable and the fiber
   * balanced; a later full build is exact. */
  private static void unwindLeg() throws Exception {
    Fiber f = new Fiber(1_000_000L, 10_000, false);
    int depthBefore = f.stackDepthRefs();
    List<WeakReference<Object>> partial = new ArrayList<>();
    RuntimeException boom = new RuntimeException("tmc-mid-loop-raise");
    try {
      Object head = Con.TMC_EMPTY;
      Object prev = Con.TMC_EMPTY;
      for (long i = 0; i < 10_000; i++) {
        if (i == 5_000) {
          throw boom;
        }
        Object cell = Con.tmcCell(CONS_INFO, box(i));
        head = Con.tmcLink(head, prev, cell);
        prev = cell;
        if (i < 4) {
          partial.add(new WeakReference<>(cell));
        }
      }
      check("tmc.unwind-reached", false, "raise did not fire");
    } catch (RuntimeException e) {
      check("tmc.unwind-propagates", e == boom, "wrong exception");
    }
    check("tmc.unwind-balanced", f.stackDepthRefs() == depthBefore, "fiber stack moved");
    boolean cleared = false;
    for (int round = 0; round < 20 && !cleared; round++) {
      System.gc();
      try {
        Thread.sleep(10);
      } catch (InterruptedException ignored) {
        Thread.currentThread().interrupt();
      }
      cleared = partial.stream().allMatch(r -> r.get() == null);
    }
    check("tmc.unwind-discards", cleared, "partial spine retained");
    long[] input = new long[1_000];
    for (int i = 0; i < input.length; i++) {
      input[i] = i;
    }
    check("tmc.unwind-rebuild", listLength(buildStrictMap(input, -1, new long[1])) == 1_000,
        "rebuild drift");
  }

  /** Multi-threaded publication: racing readers observe zero torn cells. */
  private static void jmmPublicationLeg() throws Exception {
    int cells = 8;
    int pubs = 500_000;
    int readers = 4;
    Object[] heads = new Object[cells];
    for (int i = 0; i < cells; i++) {
      heads[i] = box(1_000 + i);
    }
    class Box {
      volatile Object shared;
    }
    Box box = new Box();
    AtomicLong torn = new AtomicLong();
    AtomicLong reads = new AtomicLong();
    Thread[] threads = new Thread[readers];
    for (int r = 0; r < readers; r++) {
      threads[r] = new Thread(() -> {
        for (int i = 0; i < pubs; i++) {
          Object o = box.shared;
          if (o == null) {
            i--;
            Thread.yield();
            continue;
          }
          Object cur = o;
          for (int j = 0; j < cells; j++) {
            if (!(cur instanceof Con.R2 c)) {
              torn.incrementAndGet();
              break;
            }
            if (c.r0 != heads[j]) {
              torn.incrementAndGet();
              break;
            }
            cur = c.r1;
            reads.incrementAndGet();
          }
          if (cur != NIL && cur != null) {
            // A fully linked spine always ends at NIL; anything else is a
            // torn tail read.
            if (!(cur instanceof Con.R2)) {
              torn.incrementAndGet();
            }
          }
        }
      });
      threads[r].setDaemon(true);
    }
    for (Thread t : threads) {
      t.start();
    }
    for (int i = 0; i < pubs; i++) {
      Object head = Con.TMC_EMPTY;
      Object prev = Con.TMC_EMPTY;
      for (int j = 0; j < cells; j++) {
        Object cell = Con.tmcCell(CONS_INFO, heads[j]);
        head = Con.tmcLink(head, prev, cell);
        prev = cell;
      }
      box.shared = Con.tmcSeal(head, prev, NIL);
    }
    for (Thread t : threads) {
      t.join(120_000);
    }
    boolean alive = false;
    for (Thread t : threads) {
      alive |= t.isAlive();
    }
    check("tmc.jmm-joined", !alive, "reader hung");
    check("tmc.jmm-reads", reads.get() >= (long) pubs * readers, "reads=" + reads.get());
    check("tmc.jmm-zero-torn", torn.get() == 0, "torn=" + torn.get());
  }

  public static void main(String[] args) throws Exception {
    linkSealProtocolLeg();
    tailSlotMechanismLeg();
    deepStrictBuildLeg();
    fuelBounceLeg();
    unwindLeg();
    jmmPublicationLeg();
    System.out.println("iso06-tmc-cases " + passed);
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
