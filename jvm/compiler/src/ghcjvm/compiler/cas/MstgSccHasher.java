// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.cas;

import ghcjvm.compiler.Jstg;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;

/**
 * Steps 1, 2, &amp; 4 — canonical MSTG SCC hashing.
 *
 * <ol>
 *   <li>Partitions top-level value bindings ({@code BindGroup}s and
 *       {@code StringItem}s of a {@link Jstg.Doc}) into <b>minimal</b> Strongly
 *       Connected Components via Tarjan's algorithm over the true
 *       value-reference dependency graph, so unrelated bindings bundled in one
 *       {@code BindGroup(rec=true, ...)} (or declared in any order) hash
 *       identically.</li>
 *   <li><b>De Bruijn &alpha;-normalization</b>: every local binder
 *       ({@code Closure.args}, local {@code LetE} {@code Bind}s,
 *       {@code CaseE.binder}, {@code Alt.binders}) maps to a scoped index
 *       {@code (depth, slot)} over ordered frames; local
 *       {@code LetE(rec=true)} groups canonicalize via the same SCC orderer,
 *       so renaming any local {@code Id} / {@code ord} / {@code name} yields
 *       the exact same bytes.</li>
 *   <li>External cross-module references encode as
 *       {@code ExtRef(H_dep, projIdx)} for resolved SCCs (accepting an
 *       optional {@code resolvedUpstream} environment so multi-module graphs
 *       hash transitively by {@code H_dep}), falling back to a
 *       domain-separated {@code UnresolvedExt(unit, module, ns, name)} leaf for
 *       primitive/external axioms; constructors encode via {@link TyConHasher}
 *       ({@code AdtConRef(H_adt, tyIdx, conIdx)} with a domain-separated
 *       fallback).</li>
 *   <li>Mutually recursive SCCs ({@code k >= 2}) order canonically by
 *       {@code preHash} with a {@code SelfEdge} sentinel plus 1D
 *       Weisfeiler-Lehman partition refinement on ties, then encode
 *       intra-SCC edges as {@code MutualRef(0..k-1)}. Residual ties after
 *       stabilization are automorphism orbits: any orbit ordering produces the
 *       identical {@code MutualRef} stream.</li>
 * </ol>
 *
 * <p>Source / {@code SourceNote} ticks are stripped (spans go to
 * {@link SymbolSidecar} under the source-tick payload convention
 * {@code source <file>:<sl>:<sc>:<el>:<ec>[:<label>]}); semantic ticks
 * ({@code prof}, {@code hpc}, {@code breakpoint}) are preserved. Closure
 * {@code ccs} labels and binder {@code exported} flags are linkage /
 * profiling metadata and are excluded; closure {@code update} mode,
 * {@code typeReps}, and {@code deadEnd} are semantic and included.
 */
public final class MstgSccHasher {
  private MstgSccHasher() {}

  // Expression / atom tags (fixed-width ints; every var-length field framed).
  private static final int T_APP = 1;
  private static final int T_LIT = 2;
  private static final int T_CON = 3;
  private static final int T_OP = 4;
  private static final int T_CASE = 5;
  private static final int T_LET = 6;
  private static final int T_TICK = 7;
  private static final int R_LOCAL = 11;
  private static final int R_SELF_EDGE = 12;
  private static final int R_MUTUAL = 13;
  private static final int R_EXT = 14;
  private static final int R_UNRESOLVED_EXT = 15;
  private static final int R_ADT_CON = 16;
  private static final int R_ADT_TYPE = 17;
  private static final int R_EXT_CON = 18;
  private static final int R_DANGLING = 19;
  private static final int H_CLOSURE = 21;
  private static final int H_CON_RHS = 22;
  private static final int H_STRING = 23;

  /** Result of hashing one document. */
  public record Result(
      Map<String, SccAddress> addresses,
      Map<Hash256, List<String>> sccMembers,
      TyConHasher.Result adts,
      SymbolSidecar sidecar,
      Set<String> danglingLocalRefs,
      Set<String> unresolvedExternals,
      int componentCount) {
    public Result {
      addresses = Map.copyOf(Objects.requireNonNull(addresses, "addresses"));
      Map<Hash256, List<String>> m = new LinkedHashMap<>();
      Objects.requireNonNull(sccMembers, "sccMembers")
          .forEach((k, v) -> m.put(k, List.copyOf(v)));
      sccMembers = Map.copyOf(m);
      Objects.requireNonNull(adts, "adts");
      Objects.requireNonNull(sidecar, "sidecar");
      danglingLocalRefs =
          Set.copyOf(Objects.requireNonNull(danglingLocalRefs, "danglingLocalRefs"));
      unresolvedExternals =
          Set.copyOf(Objects.requireNonNull(unresolvedExternals, "unresolvedExternals"));
    }

    /** Address of the binder with this identity key, or null. */
    public SccAddress addressOf(String binderKey) {
      return addresses.get(binderKey);
    }
  }

  /** Hashes with no upstream environment and no nominal boundary types. */
  public static Result hashDoc(Jstg.Doc doc) {
    return hashDoc(doc, Map.of(), Set.of());
  }

  /**
   * Hashes {@code doc}.
   *
   * @param resolvedUpstream cross-module environment: binder identity key to
   *     its already-hashed {@link SccAddress}, so downstream modules hash
   *     transitively by {@code H_dep}
   * @param nominalBoundaryTyCons {@code TyCon} identity keys opting into
   *     {@code NominalTag} salting (see {@link TyConHasher})
   */
  public static Result hashDoc(
      Jstg.Doc doc, Map<String, SccAddress> resolvedUpstream, Set<String> nominalBoundaryTyCons) {
    Objects.requireNonNull(doc, "doc");
    return new Job(doc, resolvedUpstream, nominalBoundaryTyCons).run();
  }

  /**
   * Canonical member ordering shared by top-level SCCs and local recursive
   * {@code let} groups: ascending {@code (finalColor, preHash)} where colors
   * refine by 1D Weisfeiler-Lehman until the partition stabilizes.
   *
   * @param preHash pre-hash bytes per member (intra-group edges as
   *     {@code SelfEdge})
   * @param outTargets per member, intra-group target indices in canonical
   *     traversal (visit) order
   * @return permutation of {@code 0..n-1}: canonical slots in order
   */
  static int[] canonicalOrder(List<byte[]> preHash, List<List<Integer>> outTargets) {
    int n = preHash.size();
    if (n <= 1) {
      int[] trivial = new int[n];
      for (int i = 0; i < n; i++) {
        trivial[i] = i;
      }
      return trivial;
    }
    List<Hash256> color = new ArrayList<>(n);
    for (byte[] p : preHash) {
      color.add(Hash256.of(p));
    }
    for (int round = 0; round < 2 * n + 16; round++) {
      List<Hash256> next = new ArrayList<>(n);
      for (int i = 0; i < n; i++) {
        Hash256.Hasher h = Hash256.newHasher("CAS-WL-v1");
        h.mixHash(color.get(i));
        List<Integer> tgts = outTargets.get(i);
        h.mixInt(tgts.size());
        for (int t : tgts) {
          h.mixHash(color.get(t));
        }
        next.add(h.digest());
      }
      if (sameGrouping(color, next)) {
        color = next;
        break;
      }
      color = next;
    }
    List<Hash256> finalColor = color;
    Integer[] perm = new Integer[n];
    for (int i = 0; i < n; i++) {
      perm[i] = i;
    }
    // Stable: residual (automorphism-orbit) ties keep pre-hash encounter
    // order, and any orbit ordering encodes to identical bytes.
    Arrays.sort(
        perm,
        (a, b) -> {
          int c = finalColor.get(a).compareTo(finalColor.get(b));
          if (c != 0) {
            return c;
          }
          return Arrays.compareUnsigned(preHash.get(a), preHash.get(b));
        });
    int[] out = new int[n];
    for (int i = 0; i < n; i++) {
      out[i] = perm[i];
    }
    return out;
  }

  private static boolean sameGrouping(List<Hash256> a, List<Hash256> b) {
    int n = a.size();
    for (int i = 0; i < n; i++) {
      for (int j = 0; j < n; j++) {
        if (a.get(i).equals(a.get(j)) != b.get(i).equals(b.get(j))) {
          return false;
        }
      }
    }
    return true;
  }

  // ------------------------------------------------------------- hashing job

  private static final class Node {
    final String key;
    final Jstg.Binder binder;
    final Jstg.Rhs rhs; // null for StringItem nodes
    final byte[] stringBytes; // non-null only for StringItem nodes

    Node(String key, Jstg.Binder binder, Jstg.Rhs rhs, byte[] stringBytes) {
      this.key = key;
      this.binder = binder;
      this.rhs = rhs;
      this.stringBytes = stringBytes;
    }
  }

  /** A local recursive group currently being pre-hashed (canonical order not yet known). */
  private static final class OpenGroup {
    final Set<String> members;
    final List<String> visitLog = new ArrayList<>();

    OpenGroup(Set<String> members) {
      this.members = members;
    }
  }

  private static final class Job {
    final Jstg.Doc doc;
    final Map<String, SccAddress> upstream;
    final Set<String> nominal;
    final TyConHasher.Result adts;
    final SymbolSidecar sidecar = new SymbolSidecar();
    final Set<String> dangling = new TreeSet<>();
    final Set<String> unresolved = new TreeSet<>();

    final List<Node> nodes = new ArrayList<>();
    final Map<String, Integer> nodeByKey = new HashMap<>();
    List<Set<Integer>> graph;
    final List<List<Integer>> components = new ArrayList<>();
    int[] compOf;
    final Map<Integer, Hash256> compHash = new HashMap<>();
    final Map<Integer, Map<String, Integer>> compSlots = new HashMap<>();
    final Map<Integer, List<Integer>> compMembers = new HashMap<>();

    Job(Jstg.Doc doc, Map<String, SccAddress> resolvedUpstream, Set<String> nominalBoundary) {
      this.doc = doc;
      this.upstream = resolvedUpstream == null ? Map.of() : resolvedUpstream;
      this.nominal = nominalBoundary == null ? Set.of() : Set.copyOf(nominalBoundary);
      this.adts = TyConHasher.hashDoc(doc, this.nominal);
    }

    Result run() {
      collectNodes();
      buildGraph();
      tarjan();
      for (int c = 0; c < components.size(); c++) {
        hashComponent(c);
      }
      Map<String, SccAddress> addresses = new LinkedHashMap<>();
      Map<Hash256, List<String>> members = new LinkedHashMap<>();
      for (int c = 0; c < components.size(); c++) {
        Hash256 h = compHash.get(c);
        Map<String, Integer> slots = compSlots.get(c);
        List<String> keys = new ArrayList<>(slots.keySet());
        keys.sort((a, b) -> Integer.compare(slots.get(a), slots.get(b)));
        for (String key : keys) {
          Node node = nodes.get(nodeByKey.get(key));
          SccAddress addr = new SccAddress(h, slots.get(key));
          addresses.put(key, addr);
          sidecar.publish(
              key,
              node.binder.id().unit() == null ? "" : node.binder.id().unit(),
              node.binder.id().module() == null ? "" : node.binder.id().module(),
              node.binder.id().name() == null ? "" : node.binder.id().name(),
              addr);
        }
        List<String> sorted = new ArrayList<>(keys);
        Collections.sort(sorted);
        members.merge(
            h,
            sorted,
            (x, y) -> {
              Set<String> both = new TreeSet<>(x);
              both.addAll(y);
              return new ArrayList<>(both);
            });
      }
      return new Result(addresses, members, adts, sidecar, dangling, unresolved, components.size());
    }

    void collectNodes() {
      for (Jstg.Item item : doc.bindings()) {
        if (item instanceof Jstg.BindGroup g) {
          for (Jstg.Bind b : g.binds()) {
            addNode(b.binder(), b.rhs(), null);
          }
        } else if (item instanceof Jstg.StringItem s) {
          addNode(s.binder(), null, s.bytes());
        }
      }
    }

    void addNode(Jstg.Binder binder, Jstg.Rhs rhs, byte[] stringBytes) {
      String key = binder.id().key();
      if (nodeByKey.containsKey(key)) {
        return; // first definition wins; duplicates are a frontend concern
      }
      nodeByKey.put(key, nodes.size());
      nodes.add(new Node(key, binder, rhs, stringBytes));
    }

    void buildGraph() {
      int n = nodes.size();
      graph = new ArrayList<>(n);
      for (int i = 0; i < n; i++) {
        graph.add(new HashSet<>());
      }
      for (int i = 0; i < n; i++) {
        Node node = nodes.get(i);
        if (node.rhs == null) {
          continue;
        }
        Set<String> refs = new HashSet<>();
        collectRefs(node.rhs, new ArrayList<>(), refs);
        for (String key : refs) {
          Integer target = nodeByKey.get(key);
          if (target != null) {
            graph.get(i).add(target);
          }
        }
      }
    }

    /**
     * Scope-aware free-reference collection over ordered frames (innermost
     * last); only free identifiers land in {@code out}.
     */
    void collectRefs(Jstg.Rhs rhs, List<List<String>> scope, Set<String> out) {
      if (rhs instanceof Jstg.Closure c) {
        collectRefs(c.body(), pushArgs(scope, c.args()), out);
      } else if (rhs instanceof Jstg.ConRhs c) {
        noteIdent(c.con(), scope, out);
        for (Jstg.Arg a : c.args()) {
          collectArg(a, scope, out);
        }
      }
    }

    void collectArg(Jstg.Arg arg, List<List<String>> scope, Set<String> out) {
      if (arg instanceof Jstg.VarArg v) {
        noteIdent(v.id(), scope, out);
      }
    }

    void noteIdent(Jstg.Ident id, List<List<String>> scope, Set<String> out) {
      if (!isBound(id.key(), scope)) {
        out.add(id.key());
      }
    }

    void collectRefs(Jstg.Expr e, List<List<String>> scope, Set<String> out) {
      if (e instanceof Jstg.App app) {
        noteIdent(app.fun(), scope, out);
        for (Jstg.Arg a : app.args()) {
          collectArg(a, scope, out);
        }
      } else if (e instanceof Jstg.LitE) {
        // no idents
      } else if (e instanceof Jstg.ConE c) {
        noteIdent(c.con(), scope, out);
        for (Jstg.Arg a : c.args()) {
          collectArg(a, scope, out);
        }
      } else if (e instanceof Jstg.OpE op) {
        for (Jstg.Arg a : op.args()) {
          collectArg(a, scope, out);
        }
        if (op.resultTycon() != null) {
          out.add(op.resultTycon().key());
        }
      } else if (e instanceof Jstg.CaseE c) {
        collectRefs(c.scrut(), scope, out);
        if (c.altType().tycon() != null) {
          out.add(c.altType().tycon().key());
        }
        List<List<String>> inner = pushBinder(scope, c.binder());
        for (Jstg.Alt alt : c.alts()) {
          if (alt.con() != null) {
            // Constructor refs are ADT edges, not value edges; still record
            // the key so callers can observe them. The value graph filters
            // by node membership afterwards.
            out.add(alt.con().key());
          }
          List<List<String>> altScope = inner;
          for (Jstg.Binder b : alt.binders()) {
            altScope = pushBinder(altScope, b);
          }
          collectRefs(alt.rhs(), altScope, out);
        }
      } else if (e instanceof Jstg.LetE l) {
        if (l.rec()) {
          List<List<String>> inner = scope;
          for (Jstg.Bind b : l.binds()) {
            inner = pushBinder(inner, b.binder());
          }
          for (Jstg.Bind b : l.binds()) {
            collectRefs(b.rhs(), inner, out);
          }
          collectRefs(l.body(), inner, out);
        } else {
          Jstg.Bind b = l.binds().get(0);
          collectRefs(b.rhs(), scope, out);
          collectRefs(l.body(), pushBinder(scope, b.binder()), out);
        }
      } else if (e instanceof Jstg.TickE t) {
        collectRefs(t.body(), scope, out);
      }
    }

    static boolean isBound(String key, List<List<String>> scope) {
      for (List<String> frame : scope) {
        if (frame.contains(key)) {
          return true;
        }
      }
      return false;
    }

    static List<List<String>> pushBinder(List<List<String>> scope, Jstg.Binder b) {
      List<List<String>> out = new ArrayList<>(scope);
      out.add(List.of(b.id().key()));
      return out;
    }

    static List<List<String>> pushArgs(List<List<String>> scope, List<Jstg.Binder> args) {
      if (args.isEmpty()) {
        return scope;
      }
      List<String> frame = new ArrayList<>();
      for (Jstg.Binder b : args) {
        frame.add(b.id().key());
      }
      List<List<String>> out = new ArrayList<>(scope);
      out.add(List.copyOf(frame));
      return out;
    }

    void tarjan() {
      int n = nodes.size();
      int[] index = new int[n];
      int[] low = new int[n];
      boolean[] onStack = new boolean[n];
      Arrays.fill(index, -1);
      List<Integer> stack = new ArrayList<>();
      int[] next = {0};
      // Visit in sorted-key order for a deterministic component listing.
      List<Integer> order = new ArrayList<>();
      for (int i = 0; i < n; i++) {
        order.add(i);
      }
      order.sort((a, b) -> nodes.get(a).key.compareTo(nodes.get(b).key));
      for (int v : order) {
        if (index[v] < 0) {
          strongconnect(v, index, low, onStack, stack, next);
        }
      }
      compOf = new int[n];
      for (int c = 0; c < components.size(); c++) {
        List<Integer> comp = components.get(c);
        compMembers.put(c, comp);
        for (int v : comp) {
          compOf[v] = c;
        }
      }
    }

    void strongconnect(
        int v, int[] index, int[] low, boolean[] onStack, List<Integer> stack, int[] next) {
      index[v] = next[0];
      low[v] = next[0];
      next[0]++;
      stack.add(v);
      onStack[v] = true;
      List<Integer> succs = new ArrayList<>(graph.get(v));
      succs.sort((a, b) -> nodes.get(a).key.compareTo(nodes.get(b).key));
      for (int w : succs) {
        if (index[w] < 0) {
          strongconnect(w, index, low, onStack, stack, next);
          low[v] = Math.min(low[v], low[w]);
        } else if (onStack[w]) {
          low[v] = Math.min(low[v], index[w]);
        }
      }
      if (low[v] == index[v]) {
        List<Integer> comp = new ArrayList<>();
        int w;
        do {
          w = stack.remove(stack.size() - 1);
          onStack[w] = false;
          comp.add(w);
        } while (w != v);
        comp.sort((a, b) -> nodes.get(a).key.compareTo(nodes.get(b).key));
        components.add(comp);
      }
    }

    // ------------------------------------------------- component hashing

    /** Memoized: hashes dependencies first so cross-SCC refs embed {@code H_dep}. */
    void hashComponent(int comp) {
      if (compHash.containsKey(comp)) {
        return;
      }
      List<Integer> members = compMembers.get(comp);
      // Hash dependency components first.
      TreeSet<Integer> depComps = new TreeSet<>();
      for (int v : members) {
        for (int w : graph.get(v)) {
          int d = compOf[w];
          if (d != comp) {
            depComps.add(d);
          }
        }
      }
      for (int d : depComps) {
        hashComponent(d);
      }

      if (members.size() == 1) {
        int v = members.get(0);
        boolean selfRec = graph.get(v).contains(v);
        Map<String, Integer> slots = Map.of(nodes.get(v).key, 0);
        compSlots.put(comp, slots);
        Ctx ctx =
            new Ctx(
                RefMode.MUTUAL, slots, Set.of(nodes.get(v).key), null, true, nodes.get(v).key);
        byte[] body = encodeNode(nodes.get(v), ctx, new ArrayList<>(), new ArrayList<>());
        Hash256.Hasher h =
            Hash256.newHasher(selfRec ? "CAS-REC-SCC-v1" : "CAS-NONREC-SCC-v1");
        if (selfRec) {
          h.mixInt(1);
        }
        h.mixBytes(body);
        compHash.put(comp, h.digest());
        return;
      }

      // k >= 2: pre-hash with SelfEdge, WL-refine ties, final MutualRef encode.
      List<Integer> ordered = new ArrayList<>(members);
      ordered.sort((a, b) -> nodes.get(a).key.compareTo(nodes.get(b).key));
      int k = ordered.size();
      Set<String> sccKeys = new HashSet<>();
      for (int v : ordered) {
        sccKeys.add(nodes.get(v).key);
      }
      Map<String, Integer> preIndex = new HashMap<>();
      for (int i = 0; i < k; i++) {
        preIndex.put(nodes.get(ordered.get(i)).key, i);
      }
      List<byte[]> pres = new ArrayList<>(k);
      List<List<Integer>> visitLogs = new ArrayList<>(k);
      for (int i = 0; i < k; i++) {
        List<String> log = new ArrayList<>();
        Ctx ctx = new Ctx(RefMode.SELF_EDGE, Map.of(), sccKeys, log, false, nodes.get(ordered.get(i)).key);
        pres.add(encodeNode(nodes.get(ordered.get(i)), ctx, new ArrayList<>(), new ArrayList<>()));
        List<Integer> targets = new ArrayList<>();
        for (String key : log) {
          Integer t = preIndex.get(key);
          if (t != null) {
            targets.add(t);
          }
        }
        visitLogs.add(targets);
      }
      int[] perm = canonicalOrder(pres, visitLogs);
      Map<String, Integer> slots = new HashMap<>();
      for (int slot = 0; slot < k; slot++) {
        slots.put(nodes.get(ordered.get(perm[slot])).key, slot);
      }
      compSlots.put(comp, slots);
      Hash256.Hasher h = Hash256.newHasher("CAS-REC-SCC-v1");
      h.mixInt(k);
      for (int slot = 0; slot < k; slot++) {
        String key = nodes.get(ordered.get(perm[slot])).key;
        Ctx ctx = new Ctx(RefMode.MUTUAL, slots, sccKeys, null, true, key);
        h.mixBytes(encodeNode(nodes.get(nodeByKey.get(key)), ctx, new ArrayList<>(), new ArrayList<>()));
      }
      compHash.put(comp, h.digest());
    }

    enum RefMode {
      SELF_EDGE,
      MUTUAL
    }

    /**
     * Encoding context: how to resolve top-level references plus span
     * recording. {@code slots} / {@code sccKeys} describe the current
     * top-level component; {@code visitLog} collects intra-component targets
     * in traversal order during {@code SELF_EDGE} pre-hashing.
     */
    final class Ctx {
      final RefMode mode;
      final Map<String, Integer> slots;
      final Set<String> sccKeys;
      final List<String> visitLog;
      final boolean recordSpans;
      final String currentKey;

      Ctx(
          RefMode mode,
          Map<String, Integer> slots,
          Set<String> sccKeys,
          List<String> visitLog,
          boolean recordSpans,
          String currentKey) {
        this.mode = mode;
        this.slots = slots;
        this.sccKeys = sccKeys;
        this.visitLog = visitLog;
        this.recordSpans = recordSpans;
        this.currentKey = currentKey;
      }
    }

    // ------------------------------------------------- canonical encoding

    byte[] encodeNode(Node node, Ctx ctx, List<List<String>> scope, List<OpenGroup> open) {
      Hash256.Hasher h = Hash256.newHasher("CAS-NODE-v1");
      encodeBinder(node.binder, h);
      if (node.rhs == null) {
        h.mixInt(H_STRING);
        h.mixBytes(node.stringBytes);
      } else if (node.rhs instanceof Jstg.Closure c) {
        encodeClosure(c, scope, open, h, ctx);
      } else if (node.rhs instanceof Jstg.ConRhs c) {
        encodeConRhs(c, scope, open, h, ctx);
      }
      return h.digest().bytes();
    }

    void encodeBinder(Jstg.Binder binder, Hash256.Hasher h) {
      // Structural: reps only. Human names, ords, and exported flags excluded.
      List<Jstg.Rep> reps = binder.reps();
      h.mixInt(reps.size());
      for (Jstg.Rep rep : reps) {
        h.mixString(rep.name());
      }
    }

    void encodeClosure(
        Jstg.Closure c, List<List<String>> scope, List<OpenGroup> open, Hash256.Hasher h, Ctx ctx) {
      h.mixInt(H_CLOSURE);
      h.mixString(c.update());
      h.mixBool(c.deadEnd());
      if (c.typeReps() == null) {
        h.mixBool(false);
      } else {
        h.mixBool(true);
        h.mixInt(c.typeReps().size());
        for (Jstg.Rep rep : c.typeReps()) {
          h.mixString(rep.name());
        }
      }
      // Free list: canonicalized + sorted, never source identifier strings.
      List<byte[]> frees = new ArrayList<>();
      for (Jstg.Ident f : c.free()) {
        Hash256.Hasher fh = Hash256.newHasher("CAS-FREE-v1");
        encodeIdentRef(f, scope, open, fh, ctx);
        frees.add(fh.digest().bytes());
      }
      frees.sort(Arrays::compareUnsigned);
      h.mixInt(frees.size());
      for (byte[] f : frees) {
        h.mixBytes(f);
      }
      h.mixInt(c.args().size());
      List<List<String>> inner = pushArgs(scope, c.args());
      for (Jstg.Binder b : c.args()) {
        encodeBinder(b, h);
      }
      encodeExpr(c.body(), inner, open, h, ctx);
    }

    void encodeConRhs(
        Jstg.ConRhs c, List<List<String>> scope, List<OpenGroup> open, Hash256.Hasher h, Ctx ctx) {
      h.mixInt(H_CON_RHS);
      encodeConRef(c.con(), h);
      h.mixInt(c.args().size());
      for (Jstg.Arg a : c.args()) {
        encodeArg(a, scope, open, h, ctx);
      }
      h.mixInt(c.ticks().size());
      for (String t : c.ticks()) {
        h.mixString(t);
      }
    }

    void encodeArg(
        Jstg.Arg arg, List<List<String>> scope, List<OpenGroup> open, Hash256.Hasher h, Ctx ctx) {
      if (arg instanceof Jstg.VarArg v) {
        h.mixBool(true);
        encodeIdentRef(v.id(), scope, open, h, ctx);
      } else if (arg instanceof Jstg.LitArg l) {
        h.mixBool(false);
        encodeLit(l.lit(), h);
      }
    }

    /**
     * Resolves an identifier occurrence: local De Bruijn, open local-group
     * edge, intra-SCC edge, cross-SCC {@code ExtRef}, or axiom leaf.
     */
    void encodeIdentRef(
        Jstg.Ident id, List<List<String>> scope, List<OpenGroup> open, Hash256.Hasher h, Ctx ctx) {
      int depth = 0;
      for (int f = scope.size() - 1; f >= 0; f--) {
        List<String> frame = scope.get(f);
        int slot = frame.indexOf(id.key());
        if (slot >= 0) {
          h.mixInt(R_LOCAL);
          h.mixInt(depth);
          h.mixInt(slot);
          return;
        }
        depth++;
      }
      // Open local recursive groups (innermost first): pre-hash phase only.
      for (int g = open.size() - 1; g >= 0; g--) {
        OpenGroup group = open.get(g);
        if (group.members.contains(id.key())) {
          group.visitLog.add(id.key());
          h.mixInt(R_SELF_EDGE);
          return;
        }
      }
      // Top-level intra-component reference.
      if (ctx.sccKeys.contains(id.key())) {
        if (ctx.mode == RefMode.SELF_EDGE) {
          if (ctx.visitLog != null) {
            ctx.visitLog.add(id.key());
          }
          h.mixInt(R_SELF_EDGE);
        } else {
          h.mixInt(R_MUTUAL);
          h.mixInt(ctx.slots.get(id.key()));
        }
        return;
      }
      Integer target = nodeByKey.get(id.key());
      if (target != null) {
        int depComp = compOf[target];
        Hash256 depHash = compHash.get(depComp);
        if (depHash == null) {
          throw new IllegalStateException("dependency component not hashed first");
        }
        int proj = compSlots.get(depComp).get(id.key());
        h.mixInt(R_EXT);
        h.mixHash(depHash);
        h.mixInt(proj);
        return;
      }
      SccAddress up = upstream.get(id.key());
      if (up != null) {
        h.mixInt(R_EXT);
        h.mixHash(up.sccHash());
        h.mixInt(up.projectionIndex());
        return;
      }
      if (doc.constructors().containsKey(id.key())) {
        encodeConRef(id, h);
        return;
      }
      if (doc.externals().containsKey(id.key()) || id.unit() != null || id.module() != null) {
        unresolved.add(id.key());
        h.mixInt(R_UNRESOLVED_EXT);
        h.mixString(id.unit() == null ? "" : id.unit());
        h.mixString(id.module() == null ? "" : id.module());
        h.mixString(id.ns() == null ? "" : id.ns());
        h.mixString(id.name() == null ? "" : id.name());
        return;
      }
      dangling.add(id.key());
      h.mixInt(R_DANGLING);
      h.mixString(id.key());
    }

    void encodeConRef(Jstg.Ident con, Hash256.Hasher h) {
      Jstg.Constructor c = doc.constructors().get(con.key());
      SccAddress.AdtConAddress addr = c == null ? null : adts.conAddress(con.key());
      if (c != null && addr != null) {
        h.mixInt(R_ADT_CON);
        h.mixHash(addr.adtHash());
        h.mixInt(addr.tyConIndex());
        h.mixInt(addr.conIndex());
        return;
      }
      h.mixInt(R_EXT_CON);
      h.mixString(con.unit() == null ? "" : con.unit());
      h.mixString(con.module() == null ? "" : con.module());
      h.mixString(con.name() == null ? "" : con.name());
      h.mixInt(c == null ? -1 : c.tag());
    }

    void encodeTyconRef(Jstg.Ident tycon, Hash256.Hasher h) {
      TyConHasher.AdtComponent comp = adts.componentOfTycon(tycon.key());
      if (comp != null) {
        h.mixInt(R_ADT_TYPE);
        h.mixHash(comp.hash());
        h.mixInt(comp.tyconKeys().indexOf(tycon.key()));
        return;
      }
      h.mixInt(R_UNRESOLVED_EXT);
      h.mixString(tycon.unit() == null ? "" : tycon.unit());
      h.mixString(tycon.module() == null ? "" : tycon.module());
      h.mixString("t");
      h.mixString(tycon.name() == null ? "" : tycon.name());
    }

    void encodeLit(Jstg.Lit lit, Hash256.Hasher h) {
      switch (lit.kind()) {
        case "number" -> {
          h.mixInt(31);
          h.mixString(lit.type());
          h.mixString(lit.value());
        }
        case "char" -> {
          h.mixInt(32);
          h.mixString(lit.value());
        }
        case "float" -> {
          h.mixInt(33);
          h.mixString(lit.bits());
        }
        case "double" -> {
          h.mixInt(34);
          h.mixString(lit.bits());
        }
        case "string" -> {
          h.mixInt(35);
          h.mixBytes(lit.bytes());
        }
        case "null-addr" -> h.mixInt(36);
        case "rubbish" -> {
          h.mixInt(37);
          h.mixInt(lit.rubbishReps().size());
          for (Jstg.Rep rep : lit.rubbishReps()) {
            h.mixString(rep.name());
          }
        }
        case "label" -> {
          h.mixInt(38);
          h.mixString(lit.labelName());
          h.mixString(lit.labelWhat());
        }
        default -> {
          h.mixInt(39);
          h.mixString(lit.kind());
        }
      }
    }

    void encodeExpr(
        Jstg.Expr e, List<List<String>> scope, List<OpenGroup> open, Hash256.Hasher h, Ctx ctx) {
      if (e instanceof Jstg.App app) {
        h.mixInt(T_APP);
        encodeIdentRef(app.fun(), scope, open, h, ctx);
        h.mixInt(app.args().size());
        for (Jstg.Arg a : app.args()) {
          encodeArg(a, scope, open, h, ctx);
        }
      } else if (e instanceof Jstg.LitE l) {
        h.mixInt(T_LIT);
        encodeLit(l.lit(), h);
      } else if (e instanceof Jstg.ConE c) {
        h.mixInt(T_CON);
        encodeConRef(c.con(), h);
        h.mixInt(c.args().size());
        for (Jstg.Arg a : c.args()) {
          encodeArg(a, scope, open, h, ctx);
        }
        h.mixInt(c.argReps().size());
      } else if (e instanceof Jstg.OpE op) {
        h.mixInt(T_OP);
        Jstg.Op o = op.op();
        h.mixString(o.k());
        h.mixString(o.name());
        h.mixString(o.unit() == null ? "" : o.unit());
        h.mixString(o.conv() == null ? "" : o.conv());
        h.mixString(o.safety() == null ? "" : o.safety());
        h.mixString(o.target() == null ? "" : o.target());
        h.mixBool(o.isFunction() != null && o.isFunction());
        h.mixInt(op.args().size());
        for (Jstg.Arg a : op.args()) {
          encodeArg(a, scope, open, h, ctx);
        }
        h.mixInt(op.resultReps().size());
        for (Jstg.Rep rep : op.resultReps()) {
          h.mixString(rep.name());
        }
        h.mixBool(op.resultTycon() != null);
        if (op.resultTycon() != null) {
          encodeTyconRef(op.resultTycon(), h);
        }
      } else if (e instanceof Jstg.CaseE c) {
        h.mixInt(T_CASE);
        encodeExpr(c.scrut(), scope, open, h, ctx);
        encodeBinder(c.binder(), h);
        List<List<String>> inner = pushBinder(scope, c.binder());
        Jstg.AltType at = c.altType();
        h.mixString(at.t());
        h.mixInt(at.arity());
        if (at.tycon() != null) {
          h.mixBool(true);
          encodeTyconRef(at.tycon(), h);
        } else {
          h.mixBool(false);
        }
        h.mixString(at.rep() == null ? "" : at.rep().name());
        // Canonical alt order: default last, the rest sorted by
        // discriminant encoding (dispatch is by tag, order is free).
        List<Jstg.Alt> ordered = new ArrayList<>(c.alts());
        Map<Jstg.Alt, byte[]> disc = new HashMap<>();
        for (Jstg.Alt alt : ordered) {
          Hash256.Hasher dh = Hash256.newHasher("CAS-ALT-DISC-v1");
          dh.mixString(alt.c());
          if (alt.con() != null) {
            encodeConRef(alt.con(), dh);
          }
          if (alt.lit() != null) {
            encodeLit(alt.lit(), dh);
          }
          disc.put(alt, dh.digest().bytes());
        }
        ordered.sort(
            (x, y) -> {
              boolean xd = x.c().equals("default");
              boolean yd = y.c().equals("default");
              if (xd != yd) {
                return xd ? 1 : -1;
              }
              return Arrays.compareUnsigned(disc.get(x), disc.get(y));
            });
        h.mixInt(ordered.size());
        for (Jstg.Alt alt : ordered) {
          h.mixBytes(disc.get(alt));
          h.mixInt(alt.binders().size());
          List<List<String>> altScope = inner;
          for (Jstg.Binder b : alt.binders()) {
            encodeBinder(b, h);
            altScope = pushBinder(altScope, b);
          }
          encodeExpr(alt.rhs(), altScope, open, h, ctx);
        }
      } else if (e instanceof Jstg.LetE l) {
        h.mixInt(T_LET);
        h.mixBool(l.noEscape());
        h.mixBool(l.rec());
        if (l.rec()) {
          encodeRecLet(l, scope, open, h, ctx);
        } else {
          Jstg.Bind b = l.binds().get(0);
          encodeBinder(b.binder(), h);
          encodeRhs(b.rhs(), scope, open, h, ctx);
          encodeExpr(l.body(), pushBinder(scope, b.binder()), open, h, ctx);
        }
      } else if (e instanceof Jstg.TickE t) {
        if (t.tick().startsWith("source")) {
          SymbolSidecar.SourceSpan span = SymbolSidecar.parseSourceTick(t.tick());
          if (span != null && ctx.recordSpans) {
            sidecar.recordSpan(ctx.currentKey, span);
          }
          // Stripped: contributes nothing to the hash.
          encodeExpr(t.body(), scope, open, h, ctx);
        } else {
          h.mixInt(T_TICK);
          h.mixString(t.tick());
          encodeExpr(t.body(), scope, open, h, ctx);
        }
      }
    }

    void encodeRhs(
        Jstg.Rhs rhs, List<List<String>> scope, List<OpenGroup> open, Hash256.Hasher h, Ctx ctx) {
      if (rhs instanceof Jstg.Closure c) {
        encodeClosure(c, scope, open, h, ctx);
      } else if (rhs instanceof Jstg.ConRhs c) {
        encodeConRhs(c, scope, open, h, ctx);
      }
    }

    /**
     * Local recursive group: same SCC canonicalizer as top level. Members
     * order canonically (pre-hash with intra-group {@code SelfEdge} + WL),
     * then bodies encode with the canonical frame pushed, so intra-group refs
     * are ordinary {@code LocalVar(0, slot)} entries.
     */
    void encodeRecLet(
        Jstg.LetE l, List<List<String>> scope, List<OpenGroup> open, Hash256.Hasher h, Ctx ctx) {
      int k = l.binds().size();
      h.mixInt(k);
      List<Jstg.Bind> decl = new ArrayList<>(l.binds());
      Set<String> groupKeys = new HashSet<>();
      for (Jstg.Bind b : decl) {
        groupKeys.add(b.binder().id().key());
      }
      Map<String, Integer> declIndex = new HashMap<>();
      for (int i = 0; i < k; i++) {
        declIndex.put(decl.get(i).binder().id().key(), i);
      }
      OpenGroup group = new OpenGroup(groupKeys);
      List<OpenGroup> inner = new ArrayList<>(open);
      inner.add(group);
      List<byte[]> pres = new ArrayList<>(k);
      List<List<Integer>> visitLogs = new ArrayList<>(k);
      for (int i = 0; i < k; i++) {
        group.visitLog.clear();
        Hash256.Hasher ph = Hash256.newHasher("CAS-LOCAL-LET-v1");
        encodeBinder(decl.get(i).binder(), ph);
        encodeRhs(decl.get(i).rhs(), scope, inner, ph, ctx);
        pres.add(ph.digest().bytes());
        List<Integer> targets = new ArrayList<>();
        for (String key : group.visitLog) {
          Integer t = declIndex.get(key);
          if (t != null) {
            targets.add(t);
          }
        }
        visitLogs.add(targets);
      }
      // The group leaves the open stack before final encoding; afterwards
      // intra-group refs resolve through the canonical scope frame.
      inner.remove(inner.size() - 1);
      int[] perm = canonicalOrder(pres, visitLogs);
      List<String> frame = new ArrayList<>(k);
      for (int s = 0; s < k; s++) {
        frame.add(decl.get(perm[s]).binder().id().key());
      }
      List<List<String>> withFrame = new ArrayList<>(scope);
      withFrame.add(List.copyOf(frame));
      for (int slot = 0; slot < k; slot++) {
        Jstg.Bind b = decl.get(perm[slot]);
        encodeBinder(b.binder(), h);
        encodeRhs(b.rhs(), withFrame, open, h, ctx);
      }
      encodeExpr(l.body(), withFrame, open, h, ctx);
    }
  }
}
