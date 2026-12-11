// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.SortedMap;
import java.util.TreeSet;

/**
 * Wave 17-3: resumable multi-function top-level SCC supermethods.
 *
 * <p>This class owns the SCC Tarjan analysis over intra-module known top-level
 * function tail-call edges, the bytecode budget check, the union slot layout,
 * and the synthetic {@code scc$<id>} method shape (name, method type, entry
 * forwarder bodies). {@link Codegen} owns only thin hooks: invoking {@link
 * #maybePlan}, swapping member {@code $direct} bodies for forwarders, emitting
 * the {@code scc$<id>} loop (arm bodies compile through the shared
 * {@code expr} machinery), and diverting member-target tail calls to the
 * intra-method transition.
 *
 * <p>Shape of one admitted plan with members {@code f_0 .. f_{k-1}}:
 *
 * <pre>
 * private int scc$0(Fiber f, long state, long w0..w{W-1}, Object r0..r{R-1}) {
 *   long fuel = f.fuel;          // hoisted once at entry
 * sccLoop:
 *   switch ((int) state) {       // tableswitch
 *     case 0: &lt;body of f_0 with f_i-&gt;f_j tails as goto sccLoop&gt;;
 *     ...
 *   }
 * }
 * </pre>
 *
 * <p>A cross-function tail call {@code f_i -> f_j(args)} evaluates the
 * arguments into temporaries, parallel-moves them into the union slots,
 * polls the hoisted fuel ({@code if (--fuel <= 0)} flush state to
 * {@code f.w[]/f.r[]}, set {@code f.fuel = 0}, point {@code f.next} at
 * {@code f_j}'s block, return {@code Abi.YIELD}), sets {@code state = j},
 * and {@code goto}s the dispatch head: zero {@code Dispatcher} bounce, zero
 * {@code Fiber.w[]/r[]} traffic, zero new Java frame on the fast path.
 *
 * <p>Each member keeps its normal {@code b<N>(Fiber)} and {@code
 * b<N>$direct(Fiber, ...)} ABI entrypoints as three-line forwarders into
 * {@code scc$<id>}, so external callers, {@code Pap}s, {@code Info}
 * entries, and {@code Dispatcher} resume after {@code Abi.YIELD} enter
 * {@code f_i} seamlessly with zero RTS ABI changes.
 *
 * <p>Non-tail calls and suspensions inside an SCC member push their normal
 * {@code RETURN_POINT} (or shadow frame) and return/suspend through
 * {@code Abi} identically to a standalone function: the fast path touches
 * only JVM locals, and every suspending path fully materializes registers
 * plus {@code f.next} first (INV-STACK-001..005 hold by construction).
 *
 * <p>Fail-closed: any shape, saturation, slot, node-count, or estimated-size
 * refusal simply drops the plan and the module compiles exactly as before.
 */
public final class SccSupermethodLowering {
  private SccSupermethodLowering() {}

  // ------------------------------------------------------------- kill switch

  /**
   * Master switch, on by default: {@code -Dghcjvm.sccSupermethod=false} keeps
   * every top-level function on the legacy per-block shape (per-function
   * {@code $direct} bodies, cross-function tails via {@code Dispatcher}).
   * Read dynamically on every compilation (never cached) so harnesses can
   * A/B both modes in one JVM for exact output parity checks.
   */
  public static boolean isEnabled() {
    return Boolean.parseBoolean(System.getProperty("ghcjvm.sccSupermethod", "true"));
  }

  // ---------------------------------------------------------------- budgets

  /** Minimum SCC size: self-recursion already has the {@code selfTailCall} loop. */
  public static final int MIN_MEMBERS = 2;

  /**
   * Maximum SCC member count. Bounds the {@code tableswitch} fan-out and the
   * union frame so the supermethod stays far under HotSpot C2's method-size
   * budget (see {@link #MAX_EST_BYTES}). W279-s2d: widened 8 -&gt; 16 so
   * larger mutually recursive loops keep their cross-member tails as
   * direct intra-method jumps instead of {@code Fiber.next} closure hops
   * through the {@code Dispatcher}; the node and estimated-byte budgets
   * below remain the binding JIT-size gates, so no admitted plan grows
   * past the C2 cliff.
   */
  public static final int MAX_MEMBERS = 16;

  /** Maximum union word (long/double) parameter slots: the JVM frame stays tiny. */
  public static final int MAX_WORD_SLOTS = 12;

  /** Maximum union reference parameter slots: the JVM frame stays tiny. */
  public static final int MAX_REF_SLOTS = 12;

  /** Maximum summed AST node weight of all member bodies in one plan. */
  public static final int MAX_PLAN_NODES = 1500;

  /**
   * Maximum estimated {@code scc$<id>} code size in bytes. Well below
   * HotSpot C2's 8000-byte compilation cliff (and far below
   * {@link ClassLimits#METHOD_CODE_MAX}), so admitted supermethods always
   * JIT-compile in C2/Graal. The stricter inline tier is
   * {@link #MAX_INLINE_EST_BYTES} (see {@link Plan#inlineable()}).
   */
  public static final long MAX_EST_BYTES = 6000;

  /** HotSpot {@code FreqInlineSize}: hot methods up to this bytecode size inline. */
  public static final long HOTSPOT_FREQ_INLINE_BYTES = 325;

  /**
   * Inline budget: 80% of {@link #HOTSPOT_FREQ_INLINE_BYTES} (headroom for
   * the forwarder/call-site frame, mirroring the w280 Apply/Thunk budget).
   * Plans at or under it are {@link Plan#inlineable() inlineable} and may be
   * JIT-inlined into their {@code $direct} forwarder callers once hot;
   * larger admitted plans (up to {@link #MAX_EST_BYTES}) still C2-compile
   * standalone below the 8000-byte huge-method cliff but are never
   * classified inlineable, so no caller pays an inline attempt that
   * HotSpot will refuse.
   */
  public static final long MAX_INLINE_EST_BYTES = 260;

  /** True when an estimated supermethod size fits the HotSpot inline budget. */
  public static boolean withinInlineLimit(long estBytes) {
    return estBytes >= 0 && estBytes <= MAX_INLINE_EST_BYTES;
  }

  /** Bytes charged per AST node by {@link #estimateBytes}; deliberately pessimistic. */
  static final long BYTES_PER_NODE = 16;

  /** Fixed per-plan overhead (prologue, fuel hoist, dispatch head, fault arm). */
  static final long BASE_BYTES = 128;

  /** Per-member overhead (arm label, formal rebinding, fault attribution). */
  static final long BYTES_PER_MEMBER = 64;

  // ------------------------------------------------------------------ plans

  /**
   * One admitted SCC member: its binding key and closure plus the lane
   * counts of its non-void formals. Union slots are positional: the
   * member's k-th word formal rides union word slot k, and likewise refs.
   */
  public record Member(Ident id, Closure closure, int state, int words, int refs) {
    /** Binding key ({@link Ident#key}). */
    public String key() {
      return id.key();
    }
  }

  /**
   * One admitted supermethod: the union slot widths plus the members in
   * dispatch (state) order.
   */
  public record Plan(
      String methodName, List<Member> members, int wordSlots, int refSlots, long estBytes,
      int weight) {
    /** True when this plan fits the HotSpot inline budget (see {@link #MAX_INLINE_EST_BYTES}). */
    public boolean inlineable() {
      return withinInlineLimit(estBytes);
    }

    /**
     * State index of {@code key}, or -1 when it is not a member.
     * Binary search over the members: {@link #admit} preserves the Tarjan
     * sorted-key order, so members are ascending by key and the lookup is
     * O(log k) with zero allocation on every tail-call site Codegen
     * probes (previously an O(k) linear scan per site).
     */
    public int indexOf(String key) {
      int lo = 0;
      int hi = members.size() - 1;
      while (lo <= hi) {
        int mid = (lo + hi) >>> 1;
        int cmp = members.get(mid).key().compareTo(key);
        if (cmp < 0) {
          lo = mid + 1;
        } else if (cmp > 0) {
          hi = mid - 1;
        } else {
          return mid;
        }
      }
      return -1;
    }
  }

  /** Synthetic method name for plan {@code id}. */
  public static String methodName(int id) {
    return "scc$" + id;
  }

  /**
   * See Note [B3 Compiler Lowering Perf] in {@link ColdArmOutlining}:
   * the Fiber descriptor is a class-load constant (the old shape parsed
   * it on every supermethod), and the per-shape method type is memoized
   * per lane signature. Descriptors are immutable, so sharing is sound;
   * the emitted bytes are identical.
   */
  private static final ClassDesc SCC_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");

  /** Memoized supermethod descriptors by lane shape (hit: no allocation). */
  private static final java.util.concurrent.ConcurrentHashMap<Long, MethodTypeDesc>
      SUPERMETHOD_MT_CACHE = new java.util.concurrent.ConcurrentHashMap<>();

  /**
   * Method type of {@code scc$<id>}: {@code (Fiber, long state, long * W,
   * Object * R) -> int}. The state rides the long lane so the whole loop
   * (including the state local) uses only long/reference JVM locals.
   */
  public static MethodTypeDesc supermethodMt(int words, int refs) {
    long key = ((long) words << 32) | (refs & 0xffffffffL);
    MethodTypeDesc hit = SUPERMETHOD_MT_CACHE.get(key);
    if (hit != null) {
      return hit;
    }
    ClassDesc[] params = new ClassDesc[2 + words + refs];
    params[0] = SCC_FIBER;
    params[1] = ConstantDescs.CD_long;
    for (int i = 0; i < words; i++) {
      params[2 + i] = ConstantDescs.CD_long;
    }
    for (int i = 0; i < refs; i++) {
      params[2 + words + i] = ConstantDescs.CD_Object;
    }
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_int, params);
    SUPERMETHOD_MT_CACHE.put(key, mt);
    return mt;
  }

  // ---------------------------------------------------------------- analysis

  /**
   * Analyze one module document for admittable top-level SCC plans.
   *
   * @param doc the module document (provides same-module identity)
   * @param candidates same-module admitted non-thunk top-level FUNCTION
   *     closures by binding key, pre-filtered by the caller to entries that
   *     keep a scalar {@code $direct} body (the forwarder target)
   * @return admitted plans (empty when disabled or when nothing qualifies)
   */
  public static List<Plan> maybePlan(Doc doc, Map<String, Closure> candidates) {
    if (!isEnabled() || candidates.size() < MIN_MEMBERS) {
      return new ArrayList<>();
    }
    Map<String, Set<String>> edges = tailEdges(doc, candidates);
    List<List<String>> sccs = tarjan(edges);
    // See Note [B3 Compiler Lowering Perf]: presized to the proven SCC
    // count (at most one plan per component; no regrow on the plan path).
    List<Plan> out = new ArrayList<>(sccs.size());
    // W279-s2d: the binder index is built at most once per module (lazily,
    // on the first size-eligible SCC) and shared by every admit() below;
    // previously each SCC re-scanned every document binding.
    Map<String, Ident> identByKey = null;
    int id = 0;
    for (List<String> scc : sccs) {
      if (scc.size() >= MIN_MEMBERS && identByKey == null) {
        identByKey = indexIdents(doc);
      }
      Plan p = admit(candidates, scc, id, identByKey);
      if (p != null) {
        out.add(p);
        id++;
      }
    }
    return out;
  }

  /**
   * Intra-module known tail-call edges between candidates: {@code caller ->
   * {callees}} for exactly-saturated same-module applications in tail
   * position (body tail, case-alternative tails, let-body tails; never
   * through closure bodies, scrutinees, arguments, or constructor fields).
   * Argument-count mismatches (under/over-saturation, handled by the Pap
   * and oversaturated paths) never form edges.
   */
  public static Map<String, Set<String>> tailEdges(Doc doc, Map<String, Closure> candidates) {
    // Candidates are pre-filtered by the caller to same-module admitted
    // FUNCTIONs, so intersecting with the candidate keys is the whole
    // same-module gate. Edges whose arity cannot match at the call site are
    // dropped: the emitter only reaches the tail path on exact saturation
    // (undersaturated builds a Pap, oversaturated goes through the
    // oversaturated path).
    // W279-s2d: presized hash collections (tarjan re-sorts roots and
    // successors, so map/set iteration order never reaches the output).
    // collectSaturatedTailApps only adds candidate keys, so the old
    // retainAll intersection was redundant.
    Map<String, Set<String>> edges = new HashMap<>(candidates.size() * 2 + 1);
    for (Map.Entry<String, Closure> e : candidates.entrySet()) {
      Set<String> out = new HashSet<>();
      collectSaturatedTailApps(e.getValue().body(), true, candidates, out);
      edges.put(e.getKey(), out);
    }
    return edges;
  }

  /**
   * Note [Flattened tail-chain peel]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * STG wraps tail positions in long {@link TickE}/{@link LetE} body spines
   * (scc ticks around let-bound mutual calls). The old walk recursed one
   * Java frame per wrapper on every candidate body; this peel is a flat
   * loop: ticks always descend, lets descend only in tail position (a
   * let body inherits the let's tailness exactly, while its binds are
   * never tail — the walk never entered them). The verdicts are identical
   * to the recursive peel; only the per-wrapper frames are gone.
   */
  static Expr flattenTailChain(Expr e, boolean tail) {
    Expr cur = e;
    while (true) {
      if (cur instanceof TickE t) {
        cur = t.body();
      } else if (tail && cur instanceof LetE l) {
        cur = l.body();
      } else {
        return cur;
      }
    }
  }

  private static void collectSaturatedTailApps(
      Expr e, boolean tail, Map<String, Closure> candidates, Set<String> out) {
    e = flattenTailChain(e, tail);
    switch (e) {
      case LitE ignored -> {}
      case App a -> {
        if (tail) {
          Closure target = candidates.get(a.fun().key());
          if (target != null && a.args().size() == target.args().size()) {
            out.add(a.fun().key());
          }
        }
      }
      case OpE ignored -> {}
      case ConE ignored -> {}
      case TickE t -> collectSaturatedTailApps(t.body(), tail, candidates, out);
      case LetE l -> collectSaturatedTailApps(l.body(), tail, candidates, out);
      case CaseE c -> {
        for (Alt a : c.alts()) {
          collectSaturatedTailApps(a.rhs(), tail, candidates, out);
        }
      }
    }
  }

  /**
   * B3: sorted successor list without the TreeSet+ArrayList pair when the
   * node has no successors (leaf methods are common). The returned list is
   * only read (`size`/`get`), never mutated, so the shared empty list is safe.
   *
   * <p>See Note [B3 Compiler Lowering Perf] in {@link ColdArmOutlining}:
   * the remaining nodes sort one presized copy instead of a tree set
   * plus a list (single pass, same order, same determinism).
   */
  private static List<String> sortedSuccs(Set<String> outs) {
    if (outs.isEmpty()) {
      return List.of();
    }
    List<String> sorted = new ArrayList<>(outs);
    sorted.sort(String::compareTo);
    return sorted;
  }

  /** Typed Tarjan work frame: no Object[] carrier, casts, or cursor boxing. */
  private static final class Frame {
    final String v;
    final List<String> succs;
    int i;

    Frame(String v, List<String> succs) {
      this.v = v;
      this.succs = succs;
    }
  }

  /**
   * Iterative Tarjan strongly-connected-components over {@code edges}.
   * Roots and adjacency visit in sorted order, so plans are deterministic
   * across runs (method names are stable for a given module).
   */
  static List<List<String>> tarjan(Map<String, Set<String>> edges) {
    // See Note [B3 Compiler Lowering Perf]: presized to the proven node
    // count (one index/low entry per node at most; no rehash on the
    // module-graph walk).
    List<List<String>> sccs = new ArrayList<>(edges.size());
    Map<String, Integer> index = new HashMap<>(edges.size() * 2 + 1);
    Map<String, Integer> low = new HashMap<>(edges.size() * 2 + 1);
    Deque<String> stack = new ArrayDeque<>(edges.size());
    Set<String> onStack = new HashSet<>(edges.size() * 2 + 1);
    int[] next = {0};
    // SortedMap keys iterate in root order already; only unordered maps
    // (incl. the HashMap built by tailEdges) pay for the sorted root copy.
    Iterable<String> roots =
        edges instanceof SortedMap<?, ?> ? edges.keySet() : new TreeSet<>(edges.keySet());
    for (String root : roots) {
      if (index.containsKey(root)) {
        continue;
      }
      Deque<Frame> work = new ArrayDeque<>();
      work.push(new Frame(root, sortedSuccs(edges.getOrDefault(root, Set.of()))));
      index.put(root, next[0]);
      low.put(root, next[0]);
      next[0]++;
      stack.push(root);
      onStack.add(root);
      while (!work.isEmpty()) {
        Frame frame = work.peek();
        String v = frame.v;
        List<String> succs = frame.succs;
        int i = frame.i;
        if (i < succs.size()) {
          frame.i = i + 1;
          String w = succs.get(i);
          if (!index.containsKey(w)) {
            index.put(w, next[0]);
            low.put(w, next[0]);
            next[0]++;
            stack.push(w);
            onStack.add(w);
            work.push(new Frame(w, sortedSuccs(edges.getOrDefault(w, Set.of()))));
          } else if (onStack.contains(w)) {
            low.put(v, Math.min(low.get(v), index.get(w)));
          }
        } else {
          work.pop();
          if (!work.isEmpty()) {
            String parent = work.peek().v;
            low.put(parent, Math.min(low.get(parent), low.get(v)));
          }
          if (low.get(v).equals(index.get(v))) {
            List<String> scc = new ArrayList<>();
            String w;
            do {
              w = stack.pop();
              onStack.remove(w);
              scc.add(w);
            } while (!w.equals(v));
            scc.sort(String::compareTo);
            sccs.add(scc);
          }
        }
      }
    }
    sccs.sort((a, b) -> a.get(0).compareTo(b.get(0)));
    return sccs;
  }

  /**
   * Admit one Tarjan SCC as a supermethod plan, or return null (fail-closed:
   * the members keep their standalone bodies). Refusals: wrong size,
   * multi-rep or wide formals, non-empty top-level free lists, local
   * known-function bindings inside a member body (those need a per-method
   * {@code LocalFunctions} scope the shared loop cannot provide), node
   * budget, or estimated code size.
   */
  static Plan admit(Doc doc, Map<String, Closure> candidates, List<String> scc, int id) {
    Map<String, Ident> identByKey =
        scc.size() >= MIN_MEMBERS ? indexIdents(doc) : null;
    return admit(candidates, scc, id, identByKey);
  }

  private static Plan admit(
      Map<String, Closure> candidates, List<String> scc, int id,
      Map<String, Ident> identByKey) {
    if (scc.size() < MIN_MEMBERS || scc.size() > MAX_MEMBERS) {
      return null;
    }
    // B3: one pass over the members. The lane counts proven for the budget
    // gate drop straight into the member records (never re-walked), and the
    // binder index is built once per plan instead of scanning the document
    // bindings once per member. Every refusal still yields null and every
    // admission yields the identical plan, so verdicts match the old
    // two-pass shape exactly. W279-s2d: callers with several SCCs share
    // one index built in maybePlan (see there).
    List<Member> members = new ArrayList<>(scc.size());
    int words = 0;
    int refs = 0;
    int weight = 0;
    for (int i = 0; i < scc.size(); i++) {
      Closure cl = candidates.get(scc.get(i));
      if (cl == null || !cl.free().isEmpty()) {
        return null;
      }
      // Packed lanes (see memberLanesPacked): decode in place instead of
      // allocating one int[] carrier per member on the admission path.
      long packed = memberLanesPacked(cl);
      if (packed < 0) {
        return null;
      }
      int laneWords = (int) (packed >>> 32);
      int laneRefs = (int) packed;
      if (hasLocalFunctions(cl.body())) {
        return null;
      }
      int c = Wave9Region.countNodesFull(cl.body(), MAX_PLAN_NODES - weight);
      if (c > MAX_PLAN_NODES - weight) {
        return null;
      }
      weight += c;
      words = Math.max(words, laneWords);
      refs = Math.max(refs, laneRefs);
      if (words > MAX_WORD_SLOTS || refs > MAX_REF_SLOTS) {
        return null;
      }
      Ident ident = identByKey == null ? null : identByKey.get(scc.get(i));
      if (ident == null) {
        return null;
      }
      members.add(new Member(ident, cl, i, laneWords, laneRefs));
    }
    long est = estimateBytes(scc.size(), weight);
    if (est > MAX_EST_BYTES) {
      return null;
    }
    return new Plan(methodName(id), List.copyOf(members), words, refs, est, weight);
  }

  /**
   * B3: one binder index per admitted plan (first binding wins, matching the
   * old per-member linear scan) so member resolution is one map build plus
   * one lookup per member instead of one full document scan per member.
   */
  private static Map<String, Ident> indexIdents(Doc doc) {
    // See Note [B3 Compiler Lowering Perf]: presized from the proven
    // binding-group count (no rehash across module indexes).
    Map<String, Ident> out = new HashMap<>(doc.bindings().size() * 2 + 1);
    for (Item item : doc.bindings()) {
      if (item instanceof Jstg.BindGroup g) {
        for (Bind b : g.binds()) {
          out.putIfAbsent(b.binder().id().key(), b.binder().id());
        }
      }
    }
    return out;
  }

  /**
   * Lane counts of a member's non-void formals, or null when a formal has
   * several representations (no positional union slot exists for it).
   * Delegates to {@link #memberLanesPacked} so both shapes share the one
   * flattened single-lane scan (identical verdicts, one walk).
   */
  static int[] memberLanes(Closure cl) {
    long packed = memberLanesPacked(cl);
    if (packed < 0) {
      return null;
    }
    return new int[] {(int) (packed >>> 32), (int) packed};
  }

  /**
   * Note [Packed member lanes]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Admission walks every candidate formal once; the old shape allocated
   * an {@code int[]} carrier per member and re-read {@code reps()} plus
   * {@code get(0)} up to three times per binder. The packed form holds
   * both counts in one {@code long} ({@code words << 32 | refs}, {@code -1}
   * on the multi-lane/null refusal) with the reps list and its single
   * lane hoisted into locals, so the admission scan is allocation-free
   * and touches each binder's lane exactly once. Void and empty-rep
   * formals ride no slot, exactly as before.
   */
  static long memberLanesPacked(Closure cl) {
    if (cl == null || cl.args() == null) {
      return -1L;
    }
    int w = 0;
    int r = 0;
    for (Binder b : cl.args()) {
      if (b == null) {
        return -1L;
      }
      List<Rep> reps = b.reps();
      if (reps == null || reps.isEmpty()) {
        continue;
      }
      if (reps.size() != 1) {
        return -1L;
      }
      Rep lane = reps.get(0);
      if (lane == null || lane.isVoid()) {
        continue;
      }
      if (lane.isRef()) {
        r++;
      } else {
        w++;
      }
    }
    return ((long) w << 32) | (r & 0xffffffffL);
  }

  /**
   * True when {@code body} binds a local known-function candidate: a
   * non-no-escape {@code let} closure with arguments. Those need a
   * per-method {@code LocalFunctions} scope, so the shared loop refuses them.
   */
  static boolean hasLocalFunctions(Expr body) {
    // Flattened tail spine (see Note [Flattened tail-chain peel]): tick
    // wrappers and let bodies descend in this loop instead of recursing;
    // each let layer still gets its closure scan, and closure bodies
    // themselves recurse as before (they are non-tail).
    Expr cur = body;
    while (cur instanceof TickE || cur instanceof LetE) {
      if (cur instanceof TickE t) {
        cur = t.body();
        continue;
      }
      LetE l = (LetE) cur;
      if (!l.noEscape()) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cl && !cl.args().isEmpty()) {
            return true;
          }
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && hasLocalFunctions(cl.body())) {
          return true;
        }
      }
      cur = l.body();
    }
    switch (cur) {
      case LitE ignored -> {
        return false;
      }
      case App ignored -> {
        return false;
      }
      case OpE ignored -> {
        return false;
      }
      case ConE ignored -> {
        return false;
      }
      case TickE ignored -> {
        return false;
      }
      case LetE ignored -> {
        return false;
      }
      case CaseE c -> {
        if (hasLocalFunctions(c.scrut())) {
          return true;
        }
        for (Alt a : c.alts()) {
          if (hasLocalFunctions(a.rhs())) {
            return true;
          }
        }
        return false;
      }
    }
  }

  /** Pessimistic code-size estimate for budget refusal (fail-closed). */
  static long estimateBytes(int members, int weight) {
    return BASE_BYTES + (long) members * BYTES_PER_MEMBER + (long) weight * BYTES_PER_NODE;
  }

  // ------------------------------------------------------- bytecode shapes

  /**
   * Emit a member {@code b<N>$direct} forwarder body: read this member's
   * scalar parameters, zero-/null-pad them to the union width, and tail-call
   * {@code scc$<id>} with this member's entry state.
   *
   * <p>Stack on entry (instance method): {@code [this, fiber, w0..w{mw-1},
   * r0..r{mr-1}]}. Emitted: {@code this, fiber, state, union words,
   * union refs -> invokevirtual scc$ -> ireturn}.
   */
  public static void emitForwarder(
      CodeBuilder cb,
      ClassDesc thisClass,
      Plan plan,
      int memberIdx,
      int memberWords,
      int memberRefs) {
    Member member = plan.members().get(memberIdx);
    cb.aload(0);
    cb.aload(1);
    // B3: the state rides the long lane, so push it as one long constant
    // instead of an int load plus i2l. States 0/1 (the mutual-recursion
    // entry pair) use the dedicated lconst_0/lconst_1 pushes: no
    // constant-pool entry and no ldc2_w for C2/Graal to resolve on the
    // forwarder fast path; wider states keep the single ldc long.
    switch (member.state()) {
      case 0 -> cb.lconst_0();
      case 1 -> cb.lconst_1();
      default -> cb.ldc((long) member.state());
    }
    int slot = 2;
    for (int i = 0; i < memberWords; i++) {
      cb.lload(slot);
      slot += 2;
    }
    for (int i = memberWords; i < plan.wordSlots(); i++) {
      cb.lconst_0();
    }
    for (int i = 0; i < memberRefs; i++) {
      cb.aload(slot);
      slot += 1;
    }
    for (int i = memberRefs; i < plan.refSlots(); i++) {
      cb.aconst_null();
    }
    cb.invokevirtual(thisClass, plan.methodName(), supermethodMt(plan.wordSlots(), plan.refSlots()));
    cb.ireturn();
  }

  // ------------------------------------------------------- small predicates

  /** Lane of one representation: 0 = word, 1 = reference. */
  public static int laneOf(Rep rep) {
    return rep.isRef() ? 1 : 0;
  }

  /**
   * W21-5: true when an intra-SCC transition source already names the
   * destination union slot (same JVM slot and lane), so the parallel-move
   * copy for that loop-invariant parameter is redundant and elided: no
   * {@code astore}/{@code lstore} and no register shuffle is emitted for
   * it. Loop-invariant dictionary/function references threaded unchanged
   * ({@code arg_i == formal_i}) therefore never touch the union ref slots
   * on the fast path; they stay live in the shared JVM locals, which the
   * fuel-exhaustion spill reads back into the registers plus {@code f.next}
   * exactly like any other live slot (INV-STACK-003 holds by construction).
   * Shadowing is safe by construction: the transition source is the
   * in-scope value at the tail site, which names the union slot exactly
   * when no rebinding intervenes.
   */
  public static boolean isSameSlot(Codegen.Val v, Codegen.Local dst) {
    return v.local() != null && v.local().slot() == dst.slot() && v.local().ref() == dst.ref();
  }

  /** True when the binder carries no payload lane (ADR 0018 §2). */
  public static boolean isVoidBinder(Binder b) {
    return b.reps().isEmpty() || (b.reps().size() == 1 && b.reps().get(0).isVoid());
  }
}
