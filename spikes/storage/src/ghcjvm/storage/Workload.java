// SPDX-License-Identifier: Apache-2.0
package ghcjvm.storage;

import java.util.ArrayList;
import java.util.List;

/**
 * One measured configuration. Every workload returns a checksum from its timed
 * region and every checksum is compared against {@link #expectedChecksum()}, a
 * value independently derived from the fixture, so a wrong or elided loop is
 * caught by comparison against data the benchmark body never computes.
 *
 * <p>Access checksums are an order-sensitive fold along the pointer chain, not
 * {@code sum(payload)}. A flat array scan of {@code payload[]} therefore cannot
 * satisfy a shuffled chase.
 *
 * <p>Dead-code elimination defences used here, all three of them:
 * <ol>
 *   <li>the timed loop's accumulator is returned, checked against
 *       {@link #expectedChecksum()} on every rep, and stored into
 *       {@link Bench#SINK} and printed;
 *   <li>the allocated structure escapes into an instance field and is walked
 *       afterwards by {@link #verify()} outside the timed region, which counts
 *       the nodes and re-derives the sum, so escape analysis cannot delete the
 *       allocations without failing that check;
 *   <li>the harness's scaling mode re-runs at 2x and 4x the frozen iteration
 *       count and reports the time ratios; a deleted loop body does not scale.
 * </ol>
 */
public abstract class Workload {
  protected final Fixture fx;
  protected final String id;

  protected Workload(String id, Fixture fx) {
    this.id = id;
    this.fx = fx;
  }

  public final String id() {
    return id;
  }

  /** Untimed fixture construction. */
  public void setup() {}

  /** The timed region. Returns a checksum that must equal {@link #expectedChecksum()}. */
  public abstract long timedRun();

  /**
   * Independently known checksum for {@link #timedRun()}. Allocation and write
   * configurations use {@link Fixture#sum()}; access configurations use an
   * order-sensitive fold along the visit order, which a payload-array scan
   * cannot match when the visit order is shuffled.
   */
  public long expectedChecksum() {
    return fx.sum();
  }

  /**
   * Untimed structural check run once after the measured phase. Must throw if
   * the work the timed region claims to have done is not present in memory.
   */
  public abstract void verify();

  protected static void require(boolean ok, String what) {
    if (!ok) {
      throw new AssertionError("structural verification failed: " + what);
    }
  }

  /**
   * Index-order scan of {@code payload[]}. Not a pointer chase. Used only as a
   * negative control: it matches {@link Fixture#sum()} and must not match a
   * shuffled access checksum.
   */
  static long payloadArrayScan(Fixture fx) {
    long acc = 0;
    int[] p = fx.payload();
    for (int i = 0; i < p.length; i++) {
      acc += p[i];
    }
    return acc;
  }

  // ---------------------------------------------------------------- allocation

  /** Allocate a chain of host objects; the chain escapes into a field. */
  public static final class HostAlloc extends Workload {
    private HostNode head;

    public HostAlloc(Fixture fx) {
      super("host/alloc-chain", fx);
    }

    @Override
    public long timedRun() {
      final int[] p = fx.payload();
      final int n = p.length;
      HostNode prev = null;
      long acc = 0;
      for (int i = 0; i < n; i++) {
        HostNode node = new HostNode(p[i], prev);
        acc += node.payload;
        prev = node;
      }
      this.head = prev;
      return acc;
    }

    @Override
    public void verify() {
      long sum = 0;
      int count = 0;
      for (HostNode n = head; n != null; n = n.next) {
        sum += n.payload;
        count++;
      }
      require(count == fx.size(), id + ": chain length " + count + " != " + fx.size());
      require(sum == fx.sum(), id + ": walked sum " + sum + " != " + fx.sum());
    }

    /** Built-but-wrong: off-by-one payload on an already-built chain. */
    void sabotageBuiltPayload() {
      if (head == null) {
        throw new IllegalStateException(id + ": sabotage needs a built chain");
      }
      head.payload++;
    }
  }

  /** Bump-allocate the same chain into one reused slab arena. */
  public static final class SlabAlloc extends Workload {
    private final Slab slab;
    private final boolean freshArena;
    private Slab published;
    private int head = Slab.NIL;

    public SlabAlloc(Fixture fx, boolean freshArena) {
      super(freshArena ? "slab-fresh/alloc-chain" : "slab/alloc-chain", fx);
      this.freshArena = freshArena;
      this.slab = freshArena ? null : new Slab(fx.size());
    }

    @Override
    public long timedRun() {
      final int[] p = fx.payload();
      final int n = p.length;
      Slab s;
      if (freshArena) {
        // Includes the JVM's zeroing of the arena, which is the cost a slab
        // still pays when it cannot reuse a generation in place.
        s = new Slab(n);
      } else {
        s = slab;
        s.reset();
      }
      int prev = Slab.NIL;
      long acc = 0;
      for (int i = 0; i < n; i++) {
        int h = s.alloc(p[i], prev);
        acc += s.words[h];
        prev = h;
      }
      this.head = prev;
      this.published = s;
      return acc;
    }

    @Override
    public void verify() {
      Slab s = published;
      require(s != null, id + ": no arena published");
      require(s.liveNodes() == fx.size(), id + ": cursor holds " + s.liveNodes() + " nodes");
      long sum = 0;
      int count = 0;
      for (int h = head; h != Slab.NIL; h = s.words[h + 1]) {
        sum += s.words[h];
        count++;
      }
      require(count == fx.size(), id + ": chain length " + count + " != " + fx.size());
      require(sum == fx.sum(), id + ": walked sum " + sum + " != " + fx.sum());
    }

    /** Built-but-wrong: break the first link; the arena stays published. */
    void sabotageBuiltShortChain() {
      if (published == null || head == Slab.NIL) {
        throw new IllegalStateException(id + ": sabotage needs a built arena and chain");
      }
      published.words[head + 1] = Slab.NIL;
    }
  }

  // ------------------------------------------------------------------- access

  /** Pointer chase over host objects, in allocation order or shuffled order. */
  public static final class HostAccess extends Workload {
    private final boolean shuffled;
    private HostNode[] nodes;
    private HostNode start;

    public HostAccess(Fixture fx, boolean shuffled) {
      super(shuffled ? "host/access-shuf" : "host/access-seq", fx);
      this.shuffled = shuffled;
    }

    @Override
    public long expectedChecksum() {
      return fx.foldVisit(shuffled);
    }

    @Override
    public void setup() {
      int n = fx.size();
      nodes = new HostNode[n];
      // Allocation order is 0..n-1 for both link orders, so the two variants
      // differ only in traversal order, not in where the nodes live.
      for (int i = 0; i < n; i++) {
        nodes[i] = new HostNode(fx.payload()[i], null);
      }
      int[] order = shuffled ? fx.perm() : null;
      for (int i = 0; i < n - 1; i++) {
        int a = shuffled ? order[i] : i;
        int b = shuffled ? order[i + 1] : i + 1;
        nodes[a].next = nodes[b];
      }
      start = shuffled ? nodes[order[0]] : nodes[0];
    }

    @Override
    public long timedRun() {
      long acc = 0;
      for (HostNode n = start; n != null; n = n.next) {
        acc = acc * 31 + n.payload;
      }
      return acc;
    }

    @Override
    public void verify() {
      int count = 0;
      int[] order = shuffled ? fx.perm() : null;
      for (HostNode n = start; n != null; n = n.next) {
        int idx = shuffled ? order[count] : count;
        require(n == nodes[idx], id + ": visit " + count + " is not the expected node");
        require(n.payload == fx.payload()[idx], id + ": visit " + count + " payload mismatch");
        count++;
      }
      require(count == fx.size(), id + ": traversal visits " + count + " != " + fx.size());
    }

    /** Built-but-wrong: drop the rest of an already-built chase. */
    void sabotageBuiltShortChain() {
      if (start == null || start.next == null) {
        throw new IllegalStateException(id + ": sabotage needs a built chain");
      }
      start.next = null;
    }
  }

  /** The same chase over int handles into a flat arena. */
  public static final class SlabAccess extends Workload {
    private final boolean shuffled;
    private Slab slab;
    private int start;

    public SlabAccess(Fixture fx, boolean shuffled) {
      super(shuffled ? "slab/access-shuf" : "slab/access-seq", fx);
      this.shuffled = shuffled;
    }

    @Override
    public long expectedChecksum() {
      return fx.foldVisit(shuffled);
    }

    @Override
    public void setup() {
      int n = fx.size();
      slab = new Slab(n);
      for (int i = 0; i < n; i++) {
        slab.alloc(fx.payload()[i], Slab.NIL);
      }
      int[] order = shuffled ? fx.perm() : null;
      for (int i = 0; i < n - 1; i++) {
        int a = (shuffled ? order[i] : i) * Slab.STRIDE;
        int b = (shuffled ? order[i + 1] : i + 1) * Slab.STRIDE;
        slab.words[a + 1] = b;
      }
      start = (shuffled ? order[0] : 0) * Slab.STRIDE;
    }

    @Override
    public long timedRun() {
      final int[] w = slab.words;
      long acc = 0;
      for (int h = start; h != Slab.NIL; h = w[h + 1]) {
        acc = acc * 31 + w[h];
      }
      return acc;
    }

    @Override
    public void verify() {
      final int[] w = slab.words;
      int count = 0;
      int[] order = shuffled ? fx.perm() : null;
      for (int h = start; h != Slab.NIL; h = w[h + 1]) {
        int idx = shuffled ? order[count] : count;
        require(h == idx * Slab.STRIDE, id + ": visit " + count + " is not the expected handle");
        require(w[h] == fx.payload()[idx], id + ": visit " + count + " payload mismatch");
        count++;
      }
      require(count == fx.size(), id + ": traversal visits " + count + " != " + fx.size());
    }

    /** Built-but-wrong: drop the rest of an already-built chase. */
    void sabotageBuiltShortChain() {
      if (slab == null || start == Slab.NIL) {
        throw new IllegalStateException(id + ": sabotage needs a built arena and chain");
      }
      slab.words[start + 1] = Slab.NIL;
    }
  }

  // -------------------------------------------------------------------- write

  /** Reference field store into an escaped host object: the write-barrier path. */
  public static final class HostWrite extends Workload {
    private HostNode[] nodes;

    public HostWrite(Fixture fx) {
      super("host/write-ref", fx);
    }

    @Override
    public void setup() {
      int n = fx.size();
      nodes = new HostNode[n];
      for (int i = 0; i < n; i++) {
        nodes[i] = new HostNode(fx.payload()[i], null);
      }
    }

    @Override
    public long timedRun() {
      final HostNode[] a = nodes;
      final int[] perm = fx.perm();
      final int n = a.length;
      long acc = 0;
      for (int i = 0; i < n; i++) {
        HostNode target = a[perm[i]];
        a[i].next = target;
        acc += a[i].next.payload;
      }
      return acc;
    }

    @Override
    public void verify() {
      int[] perm = fx.perm();
      for (int i = 0; i < nodes.length; i++) {
        require(nodes[i].next == nodes[perm[i]], id + ": link " + i + " not stored");
      }
    }

    /** Built-but-wrong: drop one already-stored link. */
    void sabotageBuiltUnstoredLink() {
      if (nodes == null || nodes.length == 0) {
        throw new IllegalStateException(id + ": sabotage needs built nodes");
      }
      nodes[0].next = null;
    }
  }

  /** The same store as a plain int into the arena: no barrier of any kind. */
  public static final class SlabWrite extends Workload {
    private Slab slab;

    public SlabWrite(Fixture fx) {
      super("slab/write-handle", fx);
    }

    @Override
    public void setup() {
      int n = fx.size();
      slab = new Slab(n);
      for (int i = 0; i < n; i++) {
        slab.alloc(fx.payload()[i], Slab.NIL);
      }
    }

    @Override
    public long timedRun() {
      final int[] w = slab.words;
      final int[] perm = fx.perm();
      final int n = perm.length;
      long acc = 0;
      for (int i = 0; i < n; i++) {
        int target = perm[i] * Slab.STRIDE;
        w[i * Slab.STRIDE + 1] = target;
        acc += w[w[i * Slab.STRIDE + 1]];
      }
      return acc;
    }

    @Override
    public void verify() {
      int[] perm = fx.perm();
      final int[] w = slab.words;
      for (int i = 0; i < perm.length; i++) {
        require(w[i * Slab.STRIDE + 1] == perm[i] * Slab.STRIDE, id + ": link " + i + " not stored");
      }
    }

    /** Built-but-wrong: drop one already-stored link. */
    void sabotageBuiltUnstoredLink() {
      if (slab == null || slab.liveNodes() == 0) {
        throw new IllegalStateException(id + ": sabotage needs a built arena");
      }
      slab.words[1] = Slab.NIL;
    }
  }

  /** Every configuration, in a fixed order. */
  public static List<Workload> all(Fixture fx) {
    List<Workload> ws = new ArrayList<>();
    ws.add(new HostAlloc(fx));
    ws.add(new SlabAlloc(fx, false));
    ws.add(new SlabAlloc(fx, true));
    ws.add(new HostAccess(fx, false));
    ws.add(new SlabAccess(fx, false));
    ws.add(new HostAccess(fx, true));
    ws.add(new SlabAccess(fx, true));
    ws.add(new HostWrite(fx));
    ws.add(new SlabWrite(fx));
    return ws;
  }

  public static Workload byId(Fixture fx, String id) {
    for (Workload w : all(fx)) {
      if (w.id().equals(id)) {
        return w;
      }
    }
    throw new IllegalArgumentException("no such configuration: " + id);
  }
}
