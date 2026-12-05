// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.cas;

import ghcjvm.compiler.Jstg;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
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
 *       identical {@code MutualRef} stream. Every component hash is the plain
 *       SHA-256 of its exact domain-tagged canonical byte stream (see {@link
 *       Result#canonicalBytes}), so the stream re-hashes to {@code H_mstg}.</li>
 * </ol>
 *
 * <p>Source / {@code SourceNote} ticks are stripped (spans go to
 * {@link SymbolSidecar} under the source-tick payload convention
 * {@code source <file>:<sl>:<sc>:<el>:<ec>[:<label>]}); semantic ticks
 * ({@code prof}, {@code hpc}, {@code breakpoint}) are preserved. Closure
 * {@code ccs} labels and binder {@code exported} flags are linkage /
 * profiling metadata and are excluded; closure {@code update} mode,
 * {@code typeReps}, and {@code deadEnd} are semantic and included.
 *
 * <p>See Note [B3 CAS Hash Inline Budget] in Hash256: the per-node hashing
 * paths below reuse every hot scratch structure (comparator, WL working
 * list, scope stack, reference sets) instead of allocating per node. All
 * canonical byte streams are unchanged.
 */
public final class MstgSccHasher {
  private MstgSccHasher() {}

  /**
   * Canonical binder-key order: unsigned lexicographic over UTF-8 bytes.
   * Java {@code String.compareTo} compares UTF-16 code units and Haskell
   * {@code Ord String} compares Unicode code points; they disagree on
   * non-BMP characters. Comparing UTF-8 bytes agrees with the Haskell
   * {@code utf8}-then-{@code compare} order on every input (UTF-8 preserves
   * code-point order) and is declaration independent.
   *
   * <p>Allocation-free: decoded code points compare exactly like their
   * UTF-8 bytes on every well-formed string, so no per-comparison
   * {@code getBytes} arrays are built (see Note [B3 CAS Hash Inline
   * Budget]). The lone-surrogate fallback keeps even malformed inputs
   * byte-identical to the old byte-array comparison.
   */
  static int compareKeys(String a, String b) {
    int an = a.length();
    int bn = b.length();
    int i = 0;
    int j = 0;
    while (i < an && j < bn) {
      char ca = a.charAt(i);
      char cb = b.charAt(j);
      if (ca < 0x80 && cb < 0x80) {
        if (ca != cb) {
          return ca - cb;
        }
        i++;
        j++;
        continue;
      }
      int cpa = a.codePointAt(i);
      int cpb = b.codePointAt(j);
      if ((cpa >= 0xD800 && cpa <= 0xDFFF) || (cpb >= 0xD800 && cpb <= 0xDFFF)) {
        return Arrays.compareUnsigned(
            a.getBytes(StandardCharsets.UTF_8), b.getBytes(StandardCharsets.UTF_8));
      }
      if (cpa != cpb) {
        return Integer.compare(cpa, cpb);
      }
      i += Character.charCount(cpa);
      j += Character.charCount(cpb);
    }
    if (i >= an && j >= bn) {
      return 0;
    }
    return i >= an ? -1 : 1;
  }

  /** Canonical binder-key comparator (unsigned UTF-8 bytes). */
  static final Comparator<String> KEY_ORDER = MstgSccHasher::compareKeys;

  // Pre-encoded ASCII domain tags: avoids re-encoding the tag string on
  // every hasher construction in hot paths. Byte-for-byte identical to
  // Hash256.newHasher(String) over the same spelling.
  private static final byte[] TAG_NODE = ascii("CAS-NODE-v1");
  private static final byte[] TAG_FREE = ascii("CAS-FREE-v1");
  private static final byte[] TAG_ALT_DISC = ascii("CAS-ALT-DISC-v1");
  private static final byte[] TAG_WL = ascii("CAS-WL-v1");
  private static final byte[] TAG_LOCAL_LET = ascii("CAS-LOCAL-LET-v1");
  private static final byte[] TAG_LOCAL_LET_EVAL = ascii("CAS-LOCAL-LET-EVAL-v1");
  private static final byte[] TAG_REC_SCC = ascii("CAS-REC-SCC-v1");
  private static final byte[] TAG_NONREC_SCC = ascii("CAS-NONREC-SCC-v1");

  private static byte[] ascii(String tag) {
    return tag.getBytes(java.nio.charset.StandardCharsets.US_ASCII);
  }

  // Pre-encoded ASCII bytes of every scalar representation name
  // ("LIFTED", "INT", ...): rep names are mixed on every binder, closure
  // type list, constructor field list, op result list, and rubbish literal.
  // Scalar Rep objects are canonical singletons, so one table serves all.
  // US-ASCII bytes of an ASCII name are identical to its UTF-8 bytes.
  private static final byte[][] SCALAR_REP_BYTES = scalarRepBytes();

  private static byte[][] scalarRepBytes() {
    Jstg.Rep.Kind[] kinds = Jstg.Rep.Kind.values();
    byte[][] out = new byte[kinds.length][];
    for (Jstg.Rep.Kind kind : kinds) {
      if (kind != Jstg.Rep.Kind.VEC) {
        out[kind.ordinal()] =
            kind.name().getBytes(java.nio.charset.StandardCharsets.US_ASCII);
      }
    }
    return out;
  }

  /**
   * ASCII bytes of a representation name for framed mixing (identical to
   * {@code rep.name().getBytes(UTF_8)}, without re-encoding scalars).
   */
  static byte[] repNameBytes(Jstg.Rep rep) {
    if (rep.kind() == Jstg.Rep.Kind.VEC) {
      return rep.name().getBytes(java.nio.charset.StandardCharsets.US_ASCII);
    }
    return SCALAR_REP_BYTES[rep.kind().ordinal()];
  }

  /**
   * Mixes a representation name with no temporary array: scalar names reuse
   * the pre-encoded table, anything else frames through the allocation-free
   * ASCII path. Byte-identical to {@code h.mixBytes(repNameBytes(rep))}
   * (See Note [B3 CAS Hash Inline Budget]).
   */
  static void mixRep(Hash256.Hasher h, Jstg.Rep rep) {
    if (rep.kind() == Jstg.Rep.Kind.VEC) {
      h.mixAscii(rep.name());
    } else {
      h.mixBytes(SCALAR_REP_BYTES[rep.kind().ordinal()]);
    }
  }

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
      Map<Hash256, byte[]> canonicalSccBytes,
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
      Map<Hash256, byte[]> c = new LinkedHashMap<>();
      Objects.requireNonNull(canonicalSccBytes, "canonicalSccBytes")
          .forEach((k, v) -> c.put(k, v.clone()));
      canonicalSccBytes = Map.copyOf(c);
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

    /**
     * Canonical normalized SCC byte stream for {@code hMstg}: the exact
     * domain-tagged pre-image whose plain SHA-256 ({@link Hash256#hashRaw})
     * is {@code hMstg}. Suitable as the {@code CasStore} payload keyed by
     * {@code H_mstg}.
     */
    public byte[] canonicalBytes(Hash256 hMstg) {
      byte[] found = canonicalSccBytes.get(Objects.requireNonNull(hMstg, "hMstg"));
      return found == null ? null : found.clone();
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

  /** Canonical ordering plus the stabilized Weisfeiler-Lehman colors. */
  record Canonical(int[] perm, List<Hash256> colors) {
    Canonical {
      perm = perm.clone();
      colors = List.copyOf(colors);
    }
  }

  /**
   * Canonical member ordering shared by top-level SCCs and local recursive
   * {@code let} groups: ascending {@code (finalColor, preHash)} where colors
   * refine by 1D Weisfeiler-Lehman until the partition stabilizes.
   *
   * @param preHash pre-hash bytes per member (intra-group edges as
   *     {@code SelfEdge})
   * @param outTargets per member, intra-group target indices (multiset: visit
   *     order is irrelevant because refinement sorts target colors)
   * @return canonical slots in order, with the stabilized colors
   */
  static Canonical canonicalOrder(List<byte[]> preHash, List<List<Integer>> outTargets) {
    int n = preHash.size();
    if (n <= 1) {
      int[] trivial = new int[n];
      for (int i = 0; i < n; i++) {
        trivial[i] = i;
      }
      List<Hash256> single = new ArrayList<>(n);
      for (byte[] p : preHash) {
        single.add(Hash256.of(p));
      }
      return new Canonical(trivial, single);
    }
    List<Hash256> color = new ArrayList<>(n);
    for (byte[] p : preHash) {
      color.add(Hash256.of(p));
    }
    int[] numCls = new int[1];
    int[] curCls = partitionClasses(color, numCls);
    // One scratch list reused for every (round, member) target-color sort:
    // refinement runs sequentially, so clearing per member removes n*rounds
    // list allocations with identical sort order (see Note [B3 CAS Hash
    // Inline Budget]).
    List<Hash256> targetColors = new ArrayList<>(n);
    for (int round = 0; round < 2 * n + 16; round++) {
      List<Hash256> next = new ArrayList<>(n);
      for (int i = 0; i < n; i++) {
        Hash256.Hasher h = Hash256.newHasher(TAG_WL);
        h.mixHash(color.get(i));
        List<Integer> tgts = outTargets.get(i);
        h.mixInt(tgts.size());
        // Multiset semantics: sort the target COLORS (never raw binder key
        // strings, never traversal order). Classical 1D Weisfeiler-Lehman
        // aggregates neighbor-color multisets, so refinement is independent
        // of binder names and of the order edges were visited in — including
        // edges emitted inside a preHash-tied local Rec block, whose emission
        // order is an automorphism-orbit artifact. Sorting target colors
        // (not key strings) also preserves Java == Haskell byte parity.
        targetColors.clear();
        for (int t : tgts) {
          targetColors.add(color.get(t));
        }
        targetColors.sort(null);
        for (Hash256 c : targetColors) {
          h.mixHash(c);
        }
        next.add(h.digest());
      }
      int[] nextCls = partitionClasses(next, numCls);
      if (Arrays.equals(curCls, nextCls)) {
        color = next;
        break;
      }
      color = next;
      curCls = nextCls;
    }
    List<Hash256> finalColor = color;
    Integer[] perm = new Integer[n];
    for (int i = 0; i < n; i++) {
      perm[i] = i;
    }
    // Stable: residual (automorphism-orbit) ties keep encounter order here.
    // Top-level ties break by key-sorted encounter order, which is already
    // declaration independent; local recursive groups re-canonicalize
    // genuine ties by minimizing the final byte stream (see encodeRecLet).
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
    return new Canonical(out, finalColor);
  }

  /**
   * Assigns canonical first-occurrence partition class ids in {@code O(n)}:
   * equal colors share an id, and the first occurrence of each distinct
   * color takes the next id in encounter order. Two colorings induce the
   * same grouping (the Weisfeiler-Lehman stabilization test) exactly when
   * their class-id vectors are equal.
   */
  static int[] partitionClasses(List<Hash256> colors, int[] outNumClasses) {
    int n = colors.size();
    int[] cls = new int[n];
    Map<Hash256, Integer> seen = new HashMap<>(n * 2);
    int nextId = 0;
    for (int i = 0; i < n; i++) {
      Integer id = seen.putIfAbsent(colors.get(i), nextId);
      if (id == null) {
        cls[i] = nextId++;
      } else {
        cls[i] = id;
      }
    }
    outNumClasses[0] = nextId;
    return cls;
  }

  // ------------------------------------------------------------- hashing job

  /**
   * Ordered binder frames with {@code O(1)} innermost-match lookup.
   *
   * <p>Replaces the previous {@code List<List<String>>} scope plus linear
   * per-frame scan: every {@code VarArg} occurrence resolved in amortized
   * constant time with zero scope-list copies on binder enter. Lookup
   * returns {@code ((long) depth << 32) | (slot & 0xFFFFFFFFL)}, or
   * {@code -1L} when the key is not in scope, where {@code depth} counts
   * frames outward from the innermost (matching the old linear scan) and
   * {@code slot} is the position inside the matched frame (first index wins
   * on duplicate keys inside one frame, matching {@code List.indexOf}).
   */
  static final class ScopeStack {
    private final Map<String, Long> latest = new HashMap<>(64);
    private final List<String> undoKeys = new ArrayList<>(64);
    private final List<Long> undoPrev = new ArrayList<>(64);
    private int numFrames = 0;

    int pushSingle(String key) {
      int mark = undoKeys.size();
      int f = numFrames++;
      Long prev = latest.put(key, ((long) f << 32));
      undoKeys.add(key);
      undoPrev.add(prev);
      return mark;
    }

    int pushFrame(List<String> keys) {
      if (keys.isEmpty()) {
        return -1; // matches pushArgs empty-args no-op
      }
      int mark = undoKeys.size();
      int f = numFrames++;
      // A frame never holds duplicate keys from callers today, but if one
      // ever did, first index wins in List.indexOf; iterating backwards from
      // size - 1 down to 0 guarantees slot 0 wins on ties here too.
      for (int s = keys.size() - 1; s >= 0; s--) {
        String k = keys.get(s);
        Long prev = latest.put(k, ((long) f << 32) | (s & 0xFFFF_FFFFL));
        undoKeys.add(k);
        undoPrev.add(prev);
      }
      return mark;
    }

    void pop(int mark) {
      if (mark < 0) {
        return;
      }
      numFrames--;
      for (int i = undoKeys.size() - 1; i >= mark; i--) {
        String k = undoKeys.remove(i);
        Long p = undoPrev.remove(i);
        if (p == null) {
          latest.remove(k);
        } else {
          latest.put(k, p);
        }
      }
    }

    /**
     * Resets to the freshly-constructed (empty) state so one instance serves
     * every top-level node encode (See Note [B3 CAS Hash Inline Budget]).
     * Encodes are balanced (every push is popped), so a cleared scratch is
     * indistinguishable from a fresh instance.
     */
    void clear() {
      latest.clear();
      undoKeys.clear();
      undoPrev.clear();
      numFrames = 0;
    }

    /** Returns ((long) depth << 32) | (slot & 0xFFFFFFFFL), or -1L if unbound. */
    long lookup(String key) {
      Long v = latest.get(key);
      if (v == null) {
        return -1L;
      }
      int f = (int) (v >>> 32);
      int slot = (int) v.longValue();
      int depth = (numFrames - 1) - f;
      return ((long) depth << 32) | (slot & 0xFFFF_FFFFL);
    }
  }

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
    final Set<String> dangling = new TreeSet<>(KEY_ORDER);
    final Set<String> unresolved = new TreeSet<>(KEY_ORDER);

    final List<Node> nodes = new ArrayList<>();
    final Map<String, Integer> nodeByKey = new HashMap<>();
    List<Set<Integer>> graph;
    final List<List<Integer>> components = new ArrayList<>();
    int[] compOf;
    final Map<Integer, Hash256> compHash = new HashMap<>();
    final Map<Integer, byte[]> compCanonical = new HashMap<>();
    final Map<Integer, Map<String, Integer>> compSlots = new HashMap<>();
    final Map<Integer, List<Integer>> compMembers = new HashMap<>();
    // Hot-path scratch reused across nodes (see Note [B3 CAS Hash Inline
    // Budget]): every use site clears before filling, and no callee retains
    // these structures, so reuse is indistinguishable from fresh instances.
    final ScopeStack scratchScope = new ScopeStack();
    final Map<String, Integer> scratchBound = new HashMap<>();
    final Set<String> scratchRefs = new HashSet<>();
    /** Empty open-group list for top-level encodes (never mutated: only read). */
    final List<OpenGroup> noOpen = List.of();

    /** Cleared empty scope for one top-level node encode. */
    ScopeStack freshScope() {
      scratchScope.clear();
      return scratchScope;
    }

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
      Map<Hash256, byte[]> canonicals = new LinkedHashMap<>();
      for (int c = 0; c < components.size(); c++) {
        Hash256 h = compHash.get(c);
        canonicals.putIfAbsent(h, compCanonical.get(c));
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
        sorted.sort(KEY_ORDER);
        members.merge(
            h,
            sorted,
            (x, y) -> {
              Set<String> both = new TreeSet<>(KEY_ORDER);
              both.addAll(x);
              both.addAll(y);
              return new ArrayList<>(both);
            });
      }
      return new Result(
          addresses, members, canonicals, adts, sidecar, dangling, unresolved, components.size());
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
      // Adjacency as key-ordered sets: successor iteration is already
      // canonical, so Tarjan needs no per-node copy-plus-sort (see Note [B3
      // CAS Hash Inline Budget]). The iteration order is identical to the old
      // copy-then-sort, so discovery and components are unchanged.
      for (int i = 0; i < n; i++) {
        graph.add(new TreeSet<>((a, b) -> compareKeys(nodes.get(a).key, nodes.get(b).key)));
      }
      for (int i = 0; i < n; i++) {
        Node node = nodes.get(i);
        if (node.rhs == null) {
          continue;
        }
        // Reused scratch (cleared per node; collectRefs only adds and is
        // balanced, so reuse is indistinguishable from fresh instances).
        scratchRefs.clear();
        scratchBound.clear();
        collectRefs(node.rhs, scratchBound, scratchRefs);
        for (String key : scratchRefs) {
          Integer target = nodeByKey.get(key);
          if (target != null) {
            graph.get(i).add(target);
          }
        }
      }
      scratchRefs.clear();
      scratchBound.clear();
    }

    static void enterBinder(Map<String, Integer> bound, String key) {
      bound.merge(key, 1, Integer::sum);
    }

    static void exitBinder(Map<String, Integer> bound, String key) {
      int n = bound.getOrDefault(key, 0);
      if (n <= 1) {
        bound.remove(key);
      } else {
        bound.put(key, n - 1);
      }
    }

    static void enterBinders(Map<String, Integer> bound, List<Jstg.Binder> binders) {
      for (Jstg.Binder b : binders) {
        enterBinder(bound, b.id().key());
      }
    }

    static void exitBinders(Map<String, Integer> bound, List<Jstg.Binder> binders) {
      for (int i = binders.size() - 1; i >= 0; i--) {
        exitBinder(bound, binders.get(i).id().key());
      }
    }

    /**
     * Scope-aware free-reference collection over a binder-count map; only
     * free identifiers land in {@code out}. Non-local keys that are not
     * value nodes are skipped up front (the value graph would filter them
     * by node membership afterwards).
     */
    void collectRefs(Jstg.Rhs rhs, Map<String, Integer> bound, Set<String> out) {
      if (rhs instanceof Jstg.Closure c) {
        enterBinders(bound, c.args());
        try {
          collectRefs(c.body(), bound, out);
        } finally {
          exitBinders(bound, c.args());
        }
      } else if (rhs instanceof Jstg.ConRhs c) {
        noteIdent(c.con(), bound, out);
        for (Jstg.Arg a : c.args()) {
          collectArg(a, bound, out);
        }
      }
    }

    void collectArg(Jstg.Arg arg, Map<String, Integer> bound, Set<String> out) {
      if (arg instanceof Jstg.VarArg v) {
        noteIdent(v.id(), bound, out);
      }
    }

    void noteIdent(Jstg.Ident id, Map<String, Integer> bound, Set<String> out) {
      if (!bound.containsKey(id.key()) && nodeByKey.containsKey(id.key())) {
        out.add(id.key());
      }
    }

    void collectRefs(Jstg.Expr e, Map<String, Integer> bound, Set<String> out) {
      if (e instanceof Jstg.App app) {
        noteIdent(app.fun(), bound, out);
        for (Jstg.Arg a : app.args()) {
          collectArg(a, bound, out);
        }
      } else if (e instanceof Jstg.LitE) {
        // no idents
      } else if (e instanceof Jstg.ConE c) {
        noteIdent(c.con(), bound, out);
        for (Jstg.Arg a : c.args()) {
          collectArg(a, bound, out);
        }
      } else if (e instanceof Jstg.OpE op) {
        for (Jstg.Arg a : op.args()) {
          collectArg(a, bound, out);
        }
        if (op.resultTycon() != null) {
          out.add(op.resultTycon().key());
        }
      } else if (e instanceof Jstg.CaseE c) {
        collectRefs(c.scrut(), bound, out);
        if (c.altType().tycon() != null) {
          out.add(c.altType().tycon().key());
        }
        enterBinder(bound, c.binder().id().key());
        try {
          for (Jstg.Alt alt : c.alts()) {
            if (alt.con() != null) {
              // Constructor refs are ADT edges, not value edges; still record
              // the key so callers can observe them. The value graph filters
              // by node membership afterwards.
              out.add(alt.con().key());
            }
            enterBinders(bound, alt.binders());
            try {
              collectRefs(alt.rhs(), bound, out);
            } finally {
              exitBinders(bound, alt.binders());
            }
          }
        } finally {
          exitBinder(bound, c.binder().id().key());
        }
      } else if (e instanceof Jstg.LetE l) {
        if (l.rec()) {
          List<Jstg.Binder> binders = new ArrayList<>(l.binds().size());
          for (Jstg.Bind b : l.binds()) {
            binders.add(b.binder());
          }
          enterBinders(bound, binders);
          try {
            for (Jstg.Bind b : l.binds()) {
              collectRefs(b.rhs(), bound, out);
            }
            collectRefs(l.body(), bound, out);
          } finally {
            exitBinders(bound, binders);
          }
        } else {
          Jstg.Bind b = l.binds().get(0);
          collectRefs(b.rhs(), bound, out);
          enterBinder(bound, b.binder().id().key());
          try {
            collectRefs(l.body(), bound, out);
          } finally {
            exitBinder(bound, b.binder().id().key());
          }
        }
      } else if (e instanceof Jstg.TickE t) {
        collectRefs(t.body(), bound, out);
      }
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
      order.sort((a, b) -> compareKeys(nodes.get(a).key, nodes.get(b).key));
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
      // Already key-ordered (TreeSet at buildGraph): no copy, no sort.
      for (int w : graph.get(v)) {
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
        comp.sort((a, b) -> compareKeys(nodes.get(a).key, nodes.get(b).key));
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
        byte[] body = encodeNodeBytes(nodes.get(v), ctx, freshScope(), noOpen);
        Hash256.Hasher h =
            Hash256.newHasher(selfRec ? TAG_REC_SCC : TAG_NONREC_SCC);
        if (selfRec) {
          h.mixInt(1);
        }
        h.mixBytes(body);
        byte[] canonical = h.byteStream();
        compCanonical.put(comp, canonical);
        compHash.put(comp, Hash256.hashRaw(canonical));
        return;
      }

      // k >= 2: pre-hash with SelfEdge, WL-refine ties, final MutualRef encode.
      List<Integer> ordered = new ArrayList<>(members);
      ordered.sort((a, b) -> compareKeys(nodes.get(a).key, nodes.get(b).key));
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
        // Pre-hash for canonical ordering is the 32-byte SHA-256 of the full
        // node stream; the final encoding below mixes the stream itself.
        // bytesNoCopy: the temp wrapper is discarded, so pres owns the array.
        byte[] nodeBytes = encodeNodeBytes(nodes.get(ordered.get(i)), ctx, freshScope(), noOpen);
        pres.add(Hash256.hashRaw(nodeBytes).bytesNoCopy());
        List<Integer> targets = new ArrayList<>();
        for (String key : log) {
          Integer t = preIndex.get(key);
          if (t != null) {
            targets.add(t);
          }
        }
        visitLogs.add(targets);
      }
      int[] perm = canonicalOrder(pres, visitLogs).perm();
      Map<String, Integer> slots = new HashMap<>();
      for (int slot = 0; slot < k; slot++) {
        slots.put(nodes.get(ordered.get(perm[slot])).key, slot);
      }
      compSlots.put(comp, slots);
      Hash256.Hasher h = Hash256.newHasher(TAG_REC_SCC);
      h.mixInt(k);
      for (int slot = 0; slot < k; slot++) {
        String key = nodes.get(ordered.get(perm[slot])).key;
        Ctx ctx = new Ctx(RefMode.MUTUAL, slots, sccKeys, null, true, key);
        h.mixBytes(
            encodeNodeBytes(nodes.get(nodeByKey.get(key)), ctx, freshScope(), noOpen));
      }
      byte[] canonical = h.byteStream();
      compCanonical.put(comp, canonical);
      compHash.put(comp, Hash256.hashRaw(canonical));
    }

    enum RefMode {
      SELF_EDGE,
      MUTUAL
    }

    /**
     * Encoding context: how to resolve top-level references plus span
     * recording. {@code slots} / {@code sccKeys} describe the current
     * top-level component; {@code visitLog} collects intra-component targets
     * during {@code SELF_EDGE} pre-hashing.
     *
     * <p>Local-group pre-hash probes erase enclosing top-level references to
     * the bare {@code SelfEdge} sentinel (never to identity key strings, so
     * cross-module and top-level renames cannot change the hash); members
     * distinguished only by which top-level binder they call pre-hash
     * identically and order canonically by byte-stream minimization (see
     * {@link #minimizeLetOrder}). The enclosing top-level visit log stays
     * name- and order-free because {@link #canonicalOrder} refines colors
     * over multisets of target colors: visit order never affects the hash,
     * so the final encoding never sorts by binder key strings.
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

    /**
     * Encodes one top-level node to its complete, unambiguous domain-tagged
     * De Bruijn-normalized byte stream. Component hashing mixes these streams
     * (not 32-byte digests) so the canonical SCC bytes are the entire
     * lossless normalized SCC AST stream whose plain SHA-256 is {@code
     * H_mstg}; callers needing a 32-byte pre-hash for {@link
     * #canonicalOrder} hash the stream with {@link Hash256#hashRaw}.
     */
    byte[] encodeNodeBytes(Node node, Ctx ctx, ScopeStack scope, List<OpenGroup> open) {
      Hash256.Hasher h = Hash256.newHasher(TAG_NODE);
      encodeBinder(node.binder, h);
      if (node.rhs == null) {
        h.mixInt(H_STRING);
        h.mixBytes(node.stringBytes);
      } else if (node.rhs instanceof Jstg.Closure c) {
        encodeClosure(c, scope, open, h, ctx);
      } else if (node.rhs instanceof Jstg.ConRhs c) {
        encodeConRhs(c, scope, open, h, ctx);
      }
      return h.byteStream();
    }

    void encodeBinder(Jstg.Binder binder, Hash256.Hasher h) {
      // Structural: reps only. Human names, ords, and exported flags excluded.
      List<Jstg.Rep> reps = binder.reps();
      h.mixInt(reps.size());
      for (Jstg.Rep rep : reps) {
        mixRep(h, rep);
      }
    }

    void encodeClosure(
        Jstg.Closure c, ScopeStack scope, List<OpenGroup> open, Hash256.Hasher h, Ctx ctx) {
      h.mixInt(H_CLOSURE);
      h.mixString(c.update());
      h.mixBool(c.deadEnd());
      if (c.typeReps() == null) {
        h.mixBool(false);
      } else {
        h.mixBool(true);
        h.mixInt(c.typeReps().size());
        for (Jstg.Rep rep : c.typeReps()) {
          mixRep(h, rep);
        }
      }
      // Free list: canonicalized + sorted, never source identifier strings.
      List<byte[]> frees = new ArrayList<>(c.free().size());
      for (Jstg.Ident f : c.free()) {
        Hash256.Hasher fh = Hash256.newHasher(TAG_FREE);
        encodeIdentRef(f, scope, open, fh, ctx);
        frees.add(fh.digestBytes());
      }
      frees.sort(Arrays::compareUnsigned);
      h.mixInt(frees.size());
      for (byte[] f : frees) {
        h.mixBytes(f);
      }
      h.mixInt(c.args().size());
      // Push the argument frame (popped symmetrically below): empty argument
      // lists push no frame, matching the old pushArgs no-op exactly.
      List<String> argFrame = new ArrayList<>(c.args().size());
      for (Jstg.Binder b : c.args()) {
        argFrame.add(b.id().key());
      }
      int argsMark = scope.pushFrame(argFrame);
      try {
        for (Jstg.Binder b : c.args()) {
          encodeBinder(b, h);
        }
        encodeExpr(c.body(), scope, open, h, ctx);
      } finally {
        scope.pop(argsMark);
      }
    }

    void encodeConRhs(
        Jstg.ConRhs c, ScopeStack scope, List<OpenGroup> open, Hash256.Hasher h, Ctx ctx) {
      h.mixInt(H_CON_RHS);
      if (ctx.recordSpans) {
        for (String tick : c.ticks()) {
          sidecar.recordTick(ctx.currentKey, tick);
        }
      }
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
        Jstg.Arg arg, ScopeStack scope, List<OpenGroup> open, Hash256.Hasher h, Ctx ctx) {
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
        Jstg.Ident id, ScopeStack scope, List<OpenGroup> open, Hash256.Hasher h, Ctx ctx) {
      String key = id.key();
      long hit = scope.lookup(key);
      if (hit >= 0) {
        h.mixInt(R_LOCAL);
        h.mixInt((int) (hit >>> 32));
        h.mixInt((int) hit);
        return;
      }
      // Open local recursive groups (innermost first): pre-hash phase only.
      for (int g = open.size() - 1; g >= 0; g--) {
        OpenGroup group = open.get(g);
        if (group.members.contains(key)) {
          group.visitLog.add(key);
          h.mixInt(R_SELF_EDGE);
          return;
        }
      }
      // Top-level intra-component reference. Pre-hash probes erase to the
      // bare SelfEdge sentinel exactly like the observed pass: mixing key
      // strings here would flip pre-hash order per module and top-level
      // binder name and break cross-module dedup.
      if (ctx.sccKeys.contains(key)) {
        if (ctx.mode == RefMode.SELF_EDGE) {
          if (ctx.visitLog != null) {
            ctx.visitLog.add(key);
          }
          h.mixInt(R_SELF_EDGE);
        } else {
          h.mixInt(R_MUTUAL);
          h.mixInt(ctx.slots.get(key));
        }
        return;
      }
      Integer target = nodeByKey.get(key);
      if (target != null) {
        int depComp = compOf[target];
        Hash256 depHash = compHash.get(depComp);
        if (depHash == null) {
          throw new IllegalStateException("dependency component not hashed first");
        }
        int proj = compSlots.get(depComp).get(key);
        h.mixInt(R_EXT);
        h.mixHash(depHash);
        h.mixInt(proj);
        return;
      }
      // The upstream and table maps are usually empty (single-module hashing
      // with no ADTs/externals): skip the probing hash of the long key string.
      if (!upstream.isEmpty()) {
        SccAddress up = upstream.get(key);
        if (up != null) {
          h.mixInt(R_EXT);
          h.mixHash(up.sccHash());
          h.mixInt(up.projectionIndex());
          return;
        }
      }
      Map<String, Jstg.Constructor> constructors = doc.constructors();
      if (!constructors.isEmpty() && constructors.containsKey(key)) {
        encodeConRef(id, h);
        return;
      }
      Map<String, Jstg.External> externals = doc.externals();
      if ((!externals.isEmpty() && externals.containsKey(key))
          || id.unit() != null
          || id.module() != null) {
        unresolved.add(key);
        h.mixInt(R_UNRESOLVED_EXT);
        h.mixString(id.unit() == null ? "" : id.unit());
        h.mixString(id.module() == null ? "" : id.module());
        h.mixString(id.ns() == null ? "" : id.ns());
        h.mixString(id.name() == null ? "" : id.name());
        return;
      }
      dangling.add(key);
      h.mixInt(R_DANGLING);
      h.mixString(key);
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
            mixRep(h, rep);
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
        Jstg.Expr e, ScopeStack scope, List<OpenGroup> open, Hash256.Hasher h, Ctx ctx) {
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
          mixRep(h, rep);
        }
        h.mixBool(op.resultTycon() != null);
        if (op.resultTycon() != null) {
          encodeTyconRef(op.resultTycon(), h);
        }
      } else if (e instanceof Jstg.CaseE c) {
        h.mixInt(T_CASE);
        encodeExpr(c.scrut(), scope, open, h, ctx);
        encodeBinder(c.binder(), h);
        // Push the case-binder frame (popped symmetrically below).
        int caseMark = scope.pushSingle(c.binder().id().key());
        try {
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
          // Discriminants live in a positional array, never in a map keyed
          // by the Alt record: record keys would deep-hash (and deep-equal)
          // whole alt subtrees on every sort comparison.
          List<Jstg.Alt> ordered = new ArrayList<>(c.alts());
          byte[][] disc = new byte[ordered.size()][];
          for (int i = 0; i < ordered.size(); i++) {
            Jstg.Alt alt = ordered.get(i);
            Hash256.Hasher dh = Hash256.newHasher(TAG_ALT_DISC);
            dh.mixString(alt.c());
            if (alt.con() != null) {
              encodeConRef(alt.con(), dh);
            }
            if (alt.lit() != null) {
              encodeLit(alt.lit(), dh);
            }
            disc[i] = dh.digestBytes();
          }
          Integer[] idx = new Integer[ordered.size()];
          for (int i = 0; i < idx.length; i++) {
            idx[i] = i;
          }
          Arrays.sort(
              idx,
              (x, y) -> {
                Jstg.Alt ax = ordered.get(x);
                Jstg.Alt ay = ordered.get(y);
                boolean xd = ax.c().equals("default");
                boolean yd = ay.c().equals("default");
                if (xd != yd) {
                  return xd ? 1 : -1;
                }
                return Arrays.compareUnsigned(disc[x], disc[y]);
              });
          h.mixInt(ordered.size());
          for (int i : idx) {
            Jstg.Alt alt = ordered.get(i);
            h.mixBytes(disc[i]);
            h.mixInt(alt.binders().size());
            // One single-binder frame per alt binder (popped in reverse
            // below): each binder keeps its own (depth, slot) De Bruijn
            // index exactly as before.
            int[] altMarks = new int[alt.binders().size()];
            for (int bi = 0; bi < alt.binders().size(); bi++) {
              Jstg.Binder b = alt.binders().get(bi);
              encodeBinder(b, h);
              altMarks[bi] = scope.pushSingle(b.id().key());
            }
            try {
              encodeExpr(alt.rhs(), scope, open, h, ctx);
            } finally {
              for (int bi = altMarks.length - 1; bi >= 0; bi--) {
                scope.pop(altMarks[bi]);
              }
            }
          }
        } finally {
          scope.pop(caseMark);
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
          int letMark = scope.pushSingle(b.binder().id().key());
          try {
            encodeExpr(l.body(), scope, open, h, ctx);
          } finally {
            scope.pop(letMark);
          }
        }
      } else if (e instanceof Jstg.TickE t) {
        if (t.tick().startsWith("source")) {
          // Every raw tick tag lands in the sidecar (even a bare "source"
          // with no span) so every symbol keeps a deterministic entry;
          // source spans additionally ride along for human lookup.
          if (ctx.recordSpans) {
            sidecar.recordTick(ctx.currentKey, t.tick());
            SymbolSidecar.SourceSpan span = SymbolSidecar.parseSourceTick(t.tick());
            if (span != null) {
              sidecar.recordSpan(ctx.currentKey, span);
            }
          }
          // Stripped: contributes nothing to the hash.
          encodeExpr(t.body(), scope, open, h, ctx);
        } else {
          if (ctx.recordSpans) {
            sidecar.recordTick(ctx.currentKey, t.tick());
          }
          h.mixInt(T_TICK);
          h.mixString(t.tick());
          encodeExpr(t.body(), scope, open, h, ctx);
        }
      }
    }

    void encodeRhs(
        Jstg.Rhs rhs, ScopeStack scope, List<OpenGroup> open, Hash256.Hasher h, Ctx ctx) {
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
        Jstg.LetE l, ScopeStack scope, List<OpenGroup> open, Hash256.Hasher h, Ctx ctx) {
      int k = l.binds().size();
      h.mixInt(k);
      if (k == 1) {
        // Single-member group: the canonical order is trivially [0], so
        // pre-hash probes, Weisfeiler-Lehman refinement, and tie
        // minimization are all no-ops. Encode the member and body directly
        // under the one-slot frame. This avoids the exponential re-encoding
        // that nested single-member groups (e.g. 15-deep tuple workers in
        // GHC.Internal.Ix) otherwise inflict on every probe level, and every
        // other aspect (frame contents, ctx, open stack, sidecar) matches the
        // general path's final encoding exactly.
        Jstg.Bind only = l.binds().get(0);
        int singleMark = scope.pushFrame(List.of(only.binder().id().key()));
        try {
          encodeBinder(only.binder(), h);
          encodeRhs(only.rhs(), scope, open, h, ctx);
          encodeExpr(l.body(), scope, open, h, ctx);
        } finally {
          scope.pop(singleMark);
        }
        return;
      }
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
      // Pre-hash probes must be side-effect free with respect to every
      // declaration-order-sensitive log: the probe context drops the outer
      // top-level visit log (SELF_EDGE mode would otherwise append
      // traversal-order entries that pollute the enclosing SCC's
      // canonical ordering) and suppresses sidecar span recording (spans
      // are recorded exactly once, during the canonical pass below).
      // Enclosing open groups are an exception: probing through them is
      // still observed, so their logs are snapshotted and truncated back
      // after every member probe.
      //
      // The probe erases enclosing top-level references to the bare SelfEdge
      // sentinel (never to identity key strings): members distinguished only
      // by which top-level binder they call pre-hash identically and order
      // by byte-stream minimization below.
      Ctx probe = new Ctx(ctx.mode, ctx.slots, ctx.sccKeys, null, false, ctx.currentKey);
      int[] openBases = new int[open.size()];
      for (int g = 0; g < open.size(); g++) {
        openBases[g] = open.get(g).visitLog.size();
      }
      List<byte[]> pres = new ArrayList<>(k);
      List<List<Integer>> visitLogs = new ArrayList<>(k);
      for (int i = 0; i < k; i++) {
        group.visitLog.clear();
        Hash256.Hasher ph = Hash256.newHasher(TAG_LOCAL_LET);
        encodeBinder(decl.get(i).binder(), ph);
        encodeRhs(decl.get(i).rhs(), scope, inner, ph, probe);
        for (int g = 0; g < open.size(); g++) {
          List<String> log = open.get(g).visitLog;
          while (log.size() > openBases[g]) {
            log.remove(log.size() - 1);
          }
        }
        pres.add(ph.digestBytes());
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
      Canonical canonical = canonicalOrder(pres, visitLogs);
      int[] slotOrder =
          minimizeLetOrder(
              decl, scope, open, ctx, canonical.perm(), canonical.colors(), pres, l.body());
      List<String> frame = new ArrayList<>(k);
      for (int s = 0; s < k; s++) {
        frame.add(decl.get(slotOrder[s]).binder().id().key());
      }
      int recMark = scope.pushFrame(frame);
      try {
        // No sorting of the appended visit-log segment: canonicalOrder
        // refines Weisfeiler-Lehman colors over multisets of target colors,
        // so visit order — including emission order inside a preHash-tied
        // block — cannot affect the hash. Sorting by raw binder key strings
        // here would reintroduce exactly the lexical name dependence this
        // slice removes.
        for (int slot = 0; slot < k; slot++) {
          Jstg.Bind b = decl.get(slotOrder[slot]);
          encodeBinder(b.binder(), h);
          encodeRhs(b.rhs(), scope, open, h, ctx);
        }
        encodeExpr(l.body(), scope, open, h, ctx);
      } finally {
        scope.pop(recMark);
      }
    }

    /**
     * Genuinely tied member blocks: identical Weisfeiler-Lehman color and
     * pre-hash (an automorphism orbit). Used by {@link #minimizeLetOrder} to
     * decide which blocks to byte-minimize.
     */
    static List<List<Integer>> tiedBlocks(List<byte[]> pres, List<Hash256> colors) {
      Map<String, List<Integer>> byTie = new LinkedHashMap<>();
      // Shared formatter (no per-member HexFormat.of()); the key bytes are
      // identical, only the allocation is gone (see Note [B3 CAS Hash Inline
      // Budget]).
      for (int i = 0; i < pres.size(); i++) {
        String tieKey = colors.get(i).toHex() + "/" + Hash256.HEX.formatHex(pres.get(i));
        byTie.computeIfAbsent(tieKey, x -> new ArrayList<>()).add(i);
      }
      List<List<Integer>> out = new ArrayList<>();
      for (List<Integer> block : byTie.values()) {
        if (block.size() > 1) {
          out.add(List.copyOf(block));
        }
      }
      return out;
    }

    /**
     * Chooses the declaration-independent member order for a local recursive
     * group: {@code basePerm} (WL order) except that genuinely tied members
     * (identical WL color and pre-hash, i.e. an automorphism orbit) are
     * arranged to minimize the final byte stream. Without this, the stable
     * sort's declaration-order fallback would leak into De Bruijn slots and
     * the enclosing component hash.
     *
     * <p>Enumeration is bounded ({@value #MAX_TIE_EVALUATIONS} candidate
     * evaluations); beyond that the WL order stands (documented limitation
     * for adversarial inputs with huge identical-member groups).
     */
    int[] minimizeLetOrder(
        List<Jstg.Bind> decl,
        ScopeStack scope,
        List<OpenGroup> open,
        Ctx ctx,
        int[] basePerm,
        List<Hash256> colors,
        List<byte[]> pres,
        Jstg.Expr body) {
      int k = decl.size();
      // Fast path: when no two adjacent base-order members tie (identical WL
      // color and pre-hash), there is no tied block to rearrange, so skip the
      // HexFormat encodings and LinkedHashMap build below.
      boolean anyTie = false;
      for (int s = 0; s + 1 < k; s++) {
        int a = basePerm[s], b = basePerm[s + 1];
        if (colors.get(a).equals(colors.get(b)) && Arrays.equals(pres.get(a), pres.get(b))) {
          anyTie = true;
          break;
        }
      }
      if (!anyTie) {
        return basePerm.clone();
      }
      // Same tie definition as tiedBlocks: identical WL color and pre-hash.
      List<List<Integer>> blocks = tiedBlocks(pres, colors);
      if (blocks.isEmpty()) {
        return basePerm.clone();
      }
      // Slots currently holding each tied block's members.
      List<List<Integer>> blockSlots = new ArrayList<>(blocks.size());
      List<List<int[]>> blockArrangements = new ArrayList<>(blocks.size());
      long total = 1;
      for (List<Integer> block : blocks) {
        List<Integer> slots = new ArrayList<>();
        for (int s = 0; s < k; s++) {
          if (block.contains(basePerm[s])) {
            slots.add(s);
          }
        }
        List<int[]> arrangements = new ArrayList<>();
        // Plain loop: no Stream pipeline, no boxing, no int[] copy.
        int[] blockMembers = new int[block.size()];
        for (int b = 0; b < block.size(); b++) {
          blockMembers[b] = block.get(b);
        }
        permuteInto(blockMembers, 0, arrangements);
        total *= arrangements.size();
        if (total > MAX_TIE_EVALUATIONS) {
          return basePerm.clone();
        }
        blockSlots.add(slots);
        blockArrangements.add(arrangements);
      }
      int[] combo = new int[blocks.size()];
      int[] bestOrder = basePerm.clone();
      byte[] bestBytes = evalLetOrder(decl, scope, open, ctx, bestOrder, body);
      while (nextCombo(combo, blockArrangements)) {
        int[] cand = basePerm.clone();
        for (int j = 0; j < blocks.size(); j++) {
          int[] arrangement = blockArrangements.get(j).get(combo[j]);
          List<Integer> slots = blockSlots.get(j);
          for (int r = 0; r < slots.size(); r++) {
            cand[slots.get(r)] = arrangement[r];
          }
        }
        byte[] candBytes = evalLetOrder(decl, scope, open, ctx, cand, body);
        if (Arrays.compareUnsigned(candBytes, bestBytes) < 0) {
          bestBytes = candBytes;
          bestOrder = cand;
        }
      }
      return bestOrder;
    }

    /** Maximum candidate final-stream evaluations when breaking local ties. */
    static final int MAX_TIE_EVALUATIONS = 1024;

    private static void permuteInto(int[] a, int from, List<int[]> out) {
      if (from == a.length) {
        out.add(a.clone());
        return;
      }
      for (int i = from; i < a.length; i++) {
        int t = a[from];
        a[from] = a[i];
        a[i] = t;
        permuteInto(a, from + 1, out);
        t = a[from];
        a[from] = a[i];
        a[i] = t;
      }
    }

    private static boolean nextCombo(int[] combo, List<List<int[]>> arrangements) {
      for (int j = 0; j < combo.length; j++) {
        combo[j]++;
        if (combo[j] < arrangements.get(j).size()) {
          return true;
        }
        combo[j] = 0;
      }
      return false;
    }

    /**
     * Purely evaluates the exact bytes one local-group slot order would mix:
     * sidecar spans suppressed and every enclosing log restored, so losing
     * candidates leave no trace.
     */
    byte[] evalLetOrder(
        List<Jstg.Bind> decl,
        ScopeStack scope,
        List<OpenGroup> open,
        Ctx ctx,
        int[] slotOrder,
        Jstg.Expr body) {
      Hash256.Hasher eh = Hash256.newHasher(TAG_LOCAL_LET_EVAL);
      eh.mixInt(decl.size());
      List<String> frame = new ArrayList<>(decl.size());
      for (int s = 0; s < decl.size(); s++) {
        frame.add(decl.get(slotOrder[s]).binder().id().key());
      }
      int evalMark = scope.pushFrame(frame);
      try {
        Ctx cand = new Ctx(ctx.mode, ctx.slots, ctx.sccKeys, null, false, ctx.currentKey);
        int[] bases = new int[open.size()];
        for (int g = 0; g < open.size(); g++) {
          bases[g] = open.get(g).visitLog.size();
        }
        for (int slot = 0; slot < decl.size(); slot++) {
          Jstg.Bind b = decl.get(slotOrder[slot]);
          encodeBinder(b.binder(), eh);
          encodeRhs(b.rhs(), scope, open, eh, cand);
        }
        encodeExpr(body, scope, open, eh, cand);
        for (int g = 0; g < open.size(); g++) {
          List<String> log = open.get(g).visitLog;
          while (log.size() > bases[g]) {
            log.remove(log.size() - 1);
          }
        }
      } finally {
        scope.pop(evalMark);
      }
      return eh.byteStream();
    }
  }
}
