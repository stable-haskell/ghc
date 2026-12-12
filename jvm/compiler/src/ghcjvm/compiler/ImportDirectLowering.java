// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.OptFacts;
import ghcjvm.compiler.Jstg.StringItem;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.DirectMethodHandleDesc;
import java.lang.constant.DynamicCallSiteDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.ref.ReferenceQueue;
import java.lang.ref.WeakReference;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicLong;

/**
 * W17-1: the compiler side of {@code jstg-2.3-draft} optimization facts and
 * per-callsite {@code invokedynamic ImportBootstrap} cross-module
 * {@code $direct} calls (ADR 0001/0010/0012 §1c, INV-COMP-001/002).
 *
 * <p>This class owns ~95% of the W17-1 compiler logic; {@link Codegen} holds
 * only minimal delegation hooks (a version/whnf predicate and one
 * {@code invokedynamic} emission branch). Responsibilities:
 *
 * <ul>
 *   <li>Hold the per-document intake ({@link #registerDoc}, filed by
 *       {@link Reader}): the document version plus the per-binder
 *       {@link OptFacts}. The registry is identity-keyed (two equal
 *       documents from different reads keep independent entries) and weak
 *       (documents are collectable). Hand-built documents that never pass
 *       through {@link Reader} have no entry and keep the legacy
 *       {@code Info.invokeDirect*} path and full probes (unless {@code
 *       -Dghcjvm.codegen.importBootstrapForce=true}), so every existing
 *       hand-built fixture keeps its bytecode.
 *   <li>Decide per cross-module call site whether to link through
 *       {@code ImportBootstrap} ({@link #importSite}): live by default on
 *       every {@link Reader}-registered document ({@code 2.0-draft ..
 *       2.3-draft}) via {@link #isImportBootstrapDoc}, so real 2.2-draft
 *       frontend output links through {@code invokedynamic}; hand-built
 *       callers keep the established {@code Info.invokeDirect*} path
 *       byte-identically.
 *   <li>Prove WHNF statically ({@link #isProvablyWhnf}): frontend
 *       {@code tag_sig == "whnf"} facts plus intra-module propagation for
 *       known {@code Con}-bound values and evaluated {@code case}
 *       scrutinee binders (never data-alternative field binders: those
 *       are lazy), so redundant {@code isValue()}/{@code Enter} slow
 *       paths can be elided without changing exact results.
 *   <li>Re-check the 2.3 facts at the model level for {@link Admission}
 *       ({@link #checkOptFacts}): version gate, enum/token validity,
 *       {@code strictness}/{@code one_shot} arity against closure arguments,
 *       closure-only placement.
 * </ul>
 */
public final class ImportDirectLowering {
  private ImportDirectLowering() {}

  /** The 2.3-draft document version. */
  public static final String V23 = "2.3-draft";

  /** The normalized {@code tag_sig} vocabulary (ADR 0001 amendment). */
  public static final Set<String> TAG_SIGS =
      Set.of(
          "unknown",
          "whnf",
          "con_tag_1",
          "con_tag_2",
          "con_tag_3",
          "con_tag_4",
          "con_tag_5",
          "con_tag_6",
          "con_tag_7",
          "con_tag_8");

  /** The normalized {@code cpr} vocabulary. */
  public static final Set<String> CPRS = Set.of("none", "flat_con");

  /** The normalized {@code strictness} tokens. */
  public static final Set<String> STRICTNESS_TOKENS = Set.of("S", "L", "A");

  // ---------------------------------------------------------- BSM constants

  /**
   * The single allowlisted bootstrap method handle (ADR 0012 §1c): owner
   * {@code ghcjvm.rts.ImportBootstrap}, name {@code bootstrap}, descriptor
   * {@code (Lookup, String, MethodType, String, String, String, int)
   * CallSite}. Mirrored by {@code ImportBootstrap.BOOTSTRAP_DESC} and
   * allowlisted in {@code Loader}; the three vocabularies must stay
   * identical.
   *
   * <p>Lazy on purpose: the constant-API factories must not run in this
   * class's initializer, which the linker can first touch while {@code
   * java.lang.constant} itself is still initializing (re-entrant
   * initialization fails closed inside the JDK). First use is always from
   * compiler code paths, long after boot.
   */
  private static final class BsmHolder {
    static final ClassDesc OWNER = ClassDesc.of("ghcjvm.rts.ImportBootstrap");

    /**
     * B3: the per-callsite first-parameter check builds no fresh descriptor.
     * Lazy for the same re-entrancy reason as {@link #OWNER} (constant-API
     * factories must not run in the class initializer).
     */
    static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");

    static final MethodTypeDesc TYPE = MethodTypeDesc.ofDescriptor(
        "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;I)Ljava/lang/invoke/CallSite;");

    static final DirectMethodHandleDesc BSM = java.lang.constant.MethodHandleDesc.ofMethod(
        DirectMethodHandleDesc.Kind.STATIC, OWNER, "bootstrap", TYPE);

    /**
     * W23: the multi-result sibling bootstrap. Same descriptor as {@link
     * #BSM} (the four import coordinates); only the method name differs,
     * so the Loader's bootstrap allowlist distinguishes them while the
     * static-argument check stays shared.
     */
    static final DirectMethodHandleDesc BSM_UNBOXED = java.lang.constant.MethodHandleDesc.ofMethod(
        DirectMethodHandleDesc.Kind.STATIC, OWNER, "bootstrapUnboxed", TYPE);
  }

  // ------------------------------------------------------------ doc registry

  /**
   * Intake for one document: its version plus per-binder 2.3 facts.
   *
   * <p>{@code facts} is keyed by binder key (unambiguous keys, plus the
   * legacy 3-arg {@link #registerDoc} callers). {@code bindFacts} keys the
   * exact same facts by {@code Bind} object identity, so sibling closures
   * reusing a local binder key never overwrite each other. Key-level facts
   * omit collided keys (see {@link Reader}); the identity map holds every
   * filed {@code Bind}.
   */
  private record DocMeta(
      String version, Map<String, OptFacts> facts, Map<Bind, OptFacts> bindFacts,
      boolean hasBindFacts) {}

  /**
   * Identity-keyed intake (equal documents from different reads stay apart).
   *
   * <p>W22B: the registry key holds the document weakly (documents stay
   * collectable) but the key object itself is strongly held by the map — the
   * previous {@code WeakHashMap<DocRef, ...>} keyed on a freshly allocated
   * {@code DocRef} per lookup collected the key on the first minor GC while
   * the document was still live, wiping {@code docVersion} / {@code
   * optFacts} to null. Drained via {@link #DOC_QUEUE} on every access.
   *
   * <p>W23: the same intake is carried across the {@code Doc -> Doc}
   * region-escape rewrite via {@link #propagateDoc} (plus the WHNF cache),
   * so {@code docVersion} stays non-null and {@code $unboxed} workers fire.
   */
  private static final class WeakDocKey extends WeakReference<Doc> {
    final int hash;

    WeakDocKey(Doc doc) {
      super(doc, DOC_QUEUE);
      this.hash = System.identityHashCode(doc);
    }

    @Override
    public int hashCode() {
      return hash;
    }

    @Override
    public boolean equals(Object o) {
      Doc mine = get();
      if (mine == null) {
        return o == this;
      }
      if (o instanceof WeakDocKey other) {
        return mine == other.get();
      }
      if (o instanceof LookupKey lookup) {
        return mine == lookup.doc;
      }
      return false;
    }
  }

  /**
   * Lookup-only key: same identity hash and referent-{@code ==} equality as
   * {@link WeakDocKey} without allocating a {@code WeakReference}. Never
   * stored in the map.
   */
  private static final class LookupKey {
    final Doc doc;
    final int hash;

    LookupKey(Doc doc) {
      this.doc = doc;
      this.hash = System.identityHashCode(doc);
    }

    @Override
    public int hashCode() {
      return hash;
    }

    @Override
    public boolean equals(Object o) {
      if (o instanceof WeakDocKey other) {
        return doc == other.get();
      }
      if (o instanceof LookupKey other) {
        return doc == other.doc;
      }
      return false;
    }
  }

  private static final ReferenceQueue<Doc> DOC_QUEUE = new ReferenceQueue<>();

  private static final Map<Object, DocMeta> METAS = new ConcurrentHashMap<>();

  private static final Map<Object, Set<String>> WHNF_CACHE = new ConcurrentHashMap<>();

  /** Drop entries whose documents were collected since the last access. */
  private static void drainDocQueue() {
    WeakDocKey dead;
    while ((dead = (WeakDocKey) DOC_QUEUE.poll()) != null) {
      METAS.remove(dead);
      WHNF_CACHE.remove(dead);
    }
  }

  /**
   * File one document's intake. Called by {@link Reader} once per read;
   * later reads of equal documents file independent entries.
   */
  public static void registerDoc(Doc doc, String version, Map<String, OptFacts> facts) {
    if (doc == null) {
      return;
    }
    drainDocQueue();
    // B3: Map.copyOf already snapshots; the HashMap round-trip was a second copy.
    Map<String, OptFacts> copy = Map.copyOf(facts);
    METAS.put(new WeakDocKey(doc), new DocMeta(version, copy, Map.of(), false));
    fileKnownCallees(doc, copy, Map.of());
  }

  // --------------------------------------------- w278-s3a known-callee table

  /**
   * w278-s3a: compiled-callee evidence filed from every
   * {@link Reader}-registered document (boot-archive / {@code --ref-doc}
   * callees): the closure arity, one rep per argument binder (null when
   * any binder is multi-rep, i.e. arity-only evidence), and the filed
   * strictness tokens (null when absent). Keyed by the canonical
   * library-family {@code unit\0module\0name} (w279-s3a, see
   * {@link #knownKey}). {@code arity < 0} is the conflict
   * sentinel: two compiled documents filed disagreeing evidence for
   * the same coordinates, so every direct site to that callee fails
   * closed to the legacy path.
   */
  public record KnownCallee(int arity, List<Jstg.Rep> reps, List<String> strictness) {}

  private static final KnownCallee CONFLICT = new KnownCallee(-1, null, null);
  private static final Map<String, KnownCallee> KNOWN = new ConcurrentHashMap<>();

  /**
   * w296-e01: generation counter behind the one-entry known-callee memo
   * in {@link #knownCallee}. Every filing ({@link #registerKnownCallee},
   * {@link #clearKnownForTests}) publishes its {@link #KNOWN} mutation
   * first and increments {@link #KNOWN_GEN} after, so a memo entry
   * tagged with the current generation always reflects a table state
   * that includes every filing up to that generation; a concurrent
   * filing can only leave a stale tag, which the next lookup treats as
   * a miss and recomputes. The memo is keyed by {@link Ident} identity
   * (records are immutable, so identity implies identical coordinates)
   * and holds only the most recent callee per thread: repeated sites
   * to one callee (the divmod/primes helper sites in a hot module)
   * skip the canonical-key string build and the map probe entirely.
   */
  private static final AtomicLong KNOWN_GEN = new AtomicLong();

  private record KnownMemo(long gen, Ident callee, KnownCallee result) {}

  private static final ThreadLocal<KnownMemo> KNOWN_MEMO =
      ThreadLocal.withInitial(() -> new KnownMemo(-1L, null, null));

  private static String knownKey(Ident callee) {
    // w279-s3a: canonical library-family coordinates (see
    // CombinatorSpecializer.canonicalLibraryUnit/canonicalModule):
    // a boot-archive filing under ghc-internal/GHC.Internal.* or a
    // versioned bytestring/containers unit matches a caller naming
    // the same export under base/GHC.* or the bare unit. Non-library
    // coordinates stay verbatim, so unrelated units never collide;
    // disagreeing alias filings share one key and poison it to the
    // conflict sentinel (fail closed, never a guessed worker shape).
    // Only the evidence key canonicalizes -- the minted site still
    // carries the caller's own (unit, module, symbol, arity).
    return CombinatorSpecializer.canonicalLibraryUnit(callee.unit()) + "\0"
        + CombinatorSpecializer.canonicalModule(callee.unit(), callee.module()) + "\0"
        + callee.name();
  }

  /**
   * File (or re-file) one compiled callee's arity/reps/strictness.
   * Malformed coordinates or element lists file the conflict sentinel
   * rather than throwing: auxiliary evidence must never break a
   * compile, and a later disagreement stays fail-closed.
   */
  public static void registerKnownCallee(
      Ident callee, int arity, List<Jstg.Rep> reps, List<String> strictness) {
    if (callee == null || callee.isLocal() || arity < 0
        || callee.unit() == null || callee.unit().isEmpty()
        || callee.module() == null || callee.module().isEmpty()
        || callee.name() == null || callee.name().isEmpty()) {
      return;
    }
    KnownCallee filed;
    try {
      filed = new KnownCallee(arity,
          reps == null ? null : List.copyOf(reps),
          strictness == null ? null : List.copyOf(strictness));
    } catch (RuntimeException e) {
      filed = CONFLICT;
    }
    final KnownCallee evidence = filed;
    KNOWN.compute(knownKey(callee),
        (k, old) -> old == null || old.equals(evidence) ? evidence : CONFLICT);
    // w296-e01: publish-after-mutate (see KNOWN_GEN).
    KNOWN_GEN.incrementAndGet();
  }

  /** The filed compiled-callee evidence for {@code callee}, or null when unknown. */
  public static KnownCallee knownCallee(Ident callee) {
    if (callee == null || callee.isLocal() || callee.unit() == null
        || callee.module() == null || callee.name() == null) {
      return null;
    }
    // w296-e01: identity memo behind the registration generation (see
    // KNOWN_GEN). A hit returns the exact table value: the generation
    // tag proves no filing landed since the entry was computed, and
    // Ident identity proves the coordinates are the same object.
    long gen = KNOWN_GEN.get();
    KnownMemo memo = KNOWN_MEMO.get();
    if (memo.gen() == gen && memo.callee() == callee) {
      return memo.result();
    }
    KnownCallee result = KNOWN.get(knownKey(callee));
    KNOWN_MEMO.set(new KnownMemo(gen, callee, result));
    return result;
  }

  /**
   * w278-s3a: file every top-level closure of a registered document as
   * a known callee for cross-module sites in other documents. Local
   * binds and non-closure RHS carry no direct-site evidence.
   */
  private static void fileKnownCallees(
      Doc doc, Map<String, OptFacts> keyFacts, Map<Bind, OptFacts> bindFacts) {
    for (Item item : doc.bindings()) {
      if (!(item instanceof BindGroup group)) {
        continue;
      }
      for (Bind bind : group.binds()) {
        if (bind.binder() == null || bind.binder().id() == null
            || bind.binder().id().isLocal()
            || !(bind.rhs() instanceof Closure closure)) {
          continue;
        }
        // w280-s3a: a 0-arg thunk whose body applies a global worker is
        // an intermediate Pap wrapper, not an arity-0 callee: filing it
        // at arity 0 would poison the derived remaining shape below to
        // the conflict sentinel. Pass 2 derives (or refuses) it.
        if (closure.args().isEmpty() && closure.body() instanceof App papApp
            && papApp.fun() != null && !papApp.fun().isLocal()
            && papApp.fun() != bind.binder().id()) {
          continue;
        }
        // w288-e11: an arg-taking relay (``wrap y = worker cap y``) is
        // likewise derived in pass 2 from the worker's suffix shape;
        // filing its own formal lanes here would mask the authoritative
        // worker evidence (and a lazy/unknown worker must file nothing).
        if (!closure.args().isEmpty() && isRelayCall(closure, bind)) {
          continue;
        }
        List<Jstg.Rep> reps = new ArrayList<>(closure.args().size());
        for (Binder arg : closure.args()) {
          reps.add(filedBinderRep(arg));
        }
        if (reps.contains(null)) {
          reps = null;
        }
        OptFacts facts = bindFacts.isEmpty() ? null : bindFacts.get(bind);
        if (facts == null && bind.binder().id().key() != null) {
          facts = keyFacts.get(bind.binder().id().key());
        }
        registerKnownCallee(bind.binder().id(), closure.args().size(), reps,
            facts == null ? null : facts.strictness());
      }
    }
    filePapWrapperCallees(doc);
    fileRelayWrapperCallees(doc);
  }

  /**
   * w293-e05: the rep filed for one binder in pass 1. A single-rep binder
   * files its rep; a zero-width formal (null/empty reps, or a single
   * {@code VOID} rep -- the {@code State#} token shape) files {@link
   * Jstg.Rep#VOID} instead of poisoning the whole list to arity-only
   * evidence: {@code lanesBroken} already skips VOID entries (they occupy
   * no lane), and the placeholder keeps the list argument-aligned for
   * {@code remainingReps} slicing, so cross-module scalar sites to
   * state-threaded callees get exact lane evidence instead of the
   * library-boundary lane-count guess. Multi-rep binders and null
   * elements still file null (arity-only, fail closed), never a guess.
   */
  private static Jstg.Rep filedBinderRep(Binder arg) {
    if (arg == null) {
      return null;
    }
    List<Jstg.Rep> reps = arg.reps();
    if (reps == null || reps.isEmpty()) {
      return Jstg.Rep.VOID;
    }
    return reps.size() == 1 ? reps.get(0) : null;
  }

  /**
   * Note [Relay wrapper shape]: a top-level {@code Closure} with at
   * least one argument whose body is exactly {@code App(worker,
   * capturedPrefix ++ ownFormalsInOrder)}, where every prefix argument
   * is a {@code VarArg} naming one of the closure's {@code free}
   * captures (never a formal, never the binder itself) and the worker
   * is a distinct global. Such a wrapper is a direct-worker relay: its
   * callers supply only the suffix, so pass 2 may file it at the
   * wrapper's own arity with the worker's remaining reps/strictness.
   * Any deviation (permuted/duplicated suffix, formal in the prefix,
   * literal prefix, local or self worker) is not a relay and keeps the
   * pass-1 filing unchanged.
   */
  private static boolean isRelayCall(Closure closure, Bind bind) {
    if (!(closure.body() instanceof App app) || app.fun() == null
        || app.fun().isLocal() || bind == null || bind.binder() == null
        || app.fun() == bind.binder().id()) {
      return false;
    }
    List<Arg> call = app.args();
    int own = closure.args().size();
    if (call == null || own == 0 || call.size() < own) {
      return false;
    }
    int prefix = call.size() - own;
    Set<String> formalKeys = new HashSet<>(own * 2 + 1);
    for (Binder formal : closure.args()) {
      if (formal == null || formal.id() == null) {
        return false;
      }
      formalKeys.add(formal.id().key());
    }
    Set<String> freeKeys = new HashSet<>((closure.free() == null ? 0 : closure.free().size()) * 2 + 1);
    if (closure.free() != null) {
      for (Ident free : closure.free()) {
        if (free != null) {
          freeKeys.add(free.key());
        }
      }
    }
    for (int i = 0; i < prefix; i++) {
      if (!(call.get(i) instanceof VarArg captured)
          || !freeKeys.contains(captured.id().key())
          || formalKeys.contains(captured.id().key())) {
        return false;
      }
    }
    for (int i = 0; i < own; i++) {
      if (!(call.get(prefix + i) instanceof VarArg suffix)
          || !suffix.id().key().equals(closure.args().get(i).id().key())) {
        return false;
      }
    }
    return true;
  }

  /**
   * w288-e11: file relay wrappers by their worker suffix. Pass 1
   * skipped every relay-shaped bind (see {@link #isRelayCall}), so a
   * relay whose worker is unknown, lazy in the prefix, arity-mismatched
   * (the call does not exactly saturate the worker), or multi-rep in
   * the suffix files nothing and keeps the legacy path; a relay over a
   * known all-strict-prefix worker files at its own arity with
   * {@code remainingReps}/{@code remainingStrictness} -- the same
   * derivation as the 0-arg Pap wrappers, generalized to wrappers that
   * still take parameters. The minted site keeps the caller's own
   * wrapper coordinates.
   */
  private static void fileRelayWrapperCallees(Doc doc) {
    for (Item item : doc.bindings()) {
      if (!(item instanceof BindGroup group)) {
        continue;
      }
      for (Bind bind : group.binds()) {
        if (bind.binder() == null || bind.binder().id() == null
            || bind.binder().id().isLocal()
            || !(bind.rhs() instanceof Closure closure)
            || closure.args().isEmpty()
            || !isRelayCall(closure, bind)) {
          continue;
        }
        App app = (App) closure.body();
        int prefix = app.args().size() - closure.args().size();
        KnownCallee worker = knownCallee(app.fun());
        if (worker == null || worker.arity() != app.args().size()
            || CombinatorSpecializer.papWrapperBroken(
                worker.arity(), worker.strictness(), prefix)) {
          continue;
        }
        List<Jstg.Rep> remaining = CombinatorSpecializer.remainingReps(worker.reps(), prefix);
        if (remaining != null && remaining.size() != closure.args().size()) {
          continue;
        }
        registerKnownCallee(bind.binder().id(), closure.args().size(), remaining,
            CombinatorSpecializer.remainingStrictness(worker.strictness(), prefix));
      }
    }
  }

  /**
   * w280-s3a: file intermediate {@code Pap} wrappers by their remaining
   * shape. A top-level 0-arg thunk whose body is {@code App(worker,
   * prefix)} partially applies a compiled worker already filed in
   * {@link #KNOWN} (same document's pass 1, or an earlier boot/library
   * document): callers naming the wrapper supply only the remainder,
   * so the wrapper is filed at {@code workerArity - prefix} with the
   * worker's suffix reps/strictness -- but only when the worker is
   * known-all-strict (see {@code CombinatorSpecializer.papWrapperBroken});
   * every other shape (unknown/lazy worker, saturating or
   * oversaturating prefix, self-application) files nothing and keeps
   * the legacy path. The minted site still carries the caller's own
   * wrapper coordinates, so cross-module dispatch names the wrapper's
   * own {@code $direct}, never a guessed worker shape.
   */
  private static void filePapWrapperCallees(Doc doc) {
    for (Item item : doc.bindings()) {
      if (!(item instanceof BindGroup group)) {
        continue;
      }
      for (Bind bind : group.binds()) {
        if (bind.binder() == null || bind.binder().id() == null
            || bind.binder().id().isLocal()
            || !(bind.rhs() instanceof Closure closure)
            || !closure.args().isEmpty()
            || !(closure.body() instanceof App app)
            || app.fun() == null || app.fun().isLocal()
            || app.fun() == bind.binder().id()) {
          continue;
        }
        KnownCallee worker = knownCallee(app.fun());
        int prefix = app.args() == null ? -1 : app.args().size();
        if (worker == null
            || CombinatorSpecializer.papWrapperBroken(
                worker.arity(), worker.strictness(), prefix)) {
          continue;
        }
        registerKnownCallee(bind.binder().id(), worker.arity() - prefix,
            CombinatorSpecializer.remainingReps(worker.reps(), prefix),
            CombinatorSpecializer.remainingStrictness(worker.strictness(), prefix));
      }
    }
  }

  /**
   * w278-s3a: the known-callee gate shared by both import sites. Null
   * when the callee is unknown (established leniency stands) or the
   * evidence admits the site; the broken verdict otherwise. Also
   * admits a hand-built caller document (no {@link Reader} intake)
   * when the compiled evidence exactly admits the site -- that is the
   * cross-boundary direct dispatch this lane exists for.
   */
  private static Boolean knownGate(Ident callee, int arity,
      MethodTypeDesc invokeType) {
    KnownCallee known = knownCallee(callee);
    if (known == null) {
      // w281-s3a, extended w282-s3a: no filed evidence -- a canonical
      // combinator carries its own evidence, so an exactly saturating,
      // lane-exact site links directly even from a hand-built caller
      // document, and every other shape to one fails closed instead of
      // minting a guessed worker. The canonical table now spans the
      // base list/maybe combinators and the strict containers
      // (Data.Map.Strict / Data.IntMap.Strict / Data.Set, IntMap keys
      // on the word lane; the lazy Data.Map/Data.IntMap modules stay
      // excluded). Filed evidence above always wins over the table.
      var combinator = CombinatorSpecializer.knownCombinator(callee);
      if (combinator == null) {
        // w284-s4b: strict boot/container helpers outside the canonical
        // combinator table carry their own saturated evidence here.
        combinator = strictHelper(callee);
        if (combinator == null) {
          return null;
        }
      }
      return CombinatorSpecializer.combinatorSiteBroken(combinator, arity, invokeType)
          ? Boolean.TRUE : Boolean.FALSE;
    }
    boolean broken = CombinatorSpecializer.knownSiteBroken(
        callee, arity, known.arity(), known.reps(), known.strictness(), invokeType);
    return broken ? Boolean.TRUE : Boolean.FALSE;
  }

  /**
   * w284-s4b: canonical evidence for strict boot/container helpers not
   * in {@link CombinatorSpecializer}'s table, or null. Exact canonical
   * family+module only (same canonicalization as the known-callee
   * key): {@code base} list {@code takeWhile}/{@code dropWhile} (all
   * boxed); strict-{@code containers} {@code empty}/{@code singleton}/
   * {@code insertWith}/{@code insertWithKey}/{@code alter}/
   * {@code fromListWith}/{@code fromSet} shapes and {@code keys}/
   * {@code elems}/{@code assocs} projections, {@code Data.Set}
   * {@code singleton}/{@code subsetOf}/{@code isSubsetOf}. Map shapes
   * carry the leading {@code Ord} dictionary boxed lane (IntMap: none,
   * word-lane key first); strict-module key/value insertions are
   * {@code S}. Filed evidence always wins (checked before this table);
   * saturating lane-exact sites link direct, every other shape fails
   * closed via {@code combinatorSiteBroken}. Lazy
   * {@code Data.Map}/{@code Data.IntMap} stay excluded. Test-visible.
   */
  static CombinatorSpecializer.KnownCombinator strictHelper(Ident callee) {
    if (callee == null || callee.isLocal() || callee.name() == null
        || callee.unit() == null || callee.module() == null) {
      return null;
    }
    String family = CombinatorSpecializer.canonicalLibraryUnit(callee.unit());
    String module = CombinatorSpecializer.canonicalModule(callee.unit(), callee.module());
    String name = callee.name();
    if ("base".equals(family) && ("GHC.List".equals(module) || "Data.List".equals(module))) {
      return switch (name) {
        case "takeWhile", "dropWhile" -> helper(name, "L", "L");
        // w288-e11: predicate/list splitters are boxed-lane pairs like
        // takeWhile ((a -> Bool), [a] -> ([a], [a])).
        case "span", "break", "partition" -> helper(name, "L", "L");
        default -> null;
      };
    }
    if (!"containers".equals(family)) {
      return null;
    }
    return switch (module) {
      case "Data.Map.Strict" -> switch (name) {
        case "empty" -> helper(name);
        case "keys", "elems", "assocs" -> helper(name, "L");
        case "singleton" -> helper(name, "L", "S", "S");
        case "alter" -> helper(name, "L", "L", "S", "L");
        case "insertWith", "insertWithKey" -> helper(name, "L", "L", "S", "S", "L");
        // w288-e11: insertLookupWithKey adds the lookup result pair to
        // insertWithKey's shape; fromAscListWith mirrors fromListWith.
        case "insertLookupWithKey" -> helper(name, "L", "L", "S", "S", "L");
        case "fromListWith", "fromAscListWith" -> helper(name, "L", "L", "S");
        case "fromSet" -> helper(name, "L", "L", "S");
        default -> null;
      };
      case "Data.IntMap.Strict" -> switch (name) {
        case "empty" -> helper(name);
        case "keys", "elems", "assocs" -> helper(name, "L");
        case "singleton" -> intHelper(name, "S", "S");
        case "alter" -> intHelper(name, "L", "S", "L");
        case "insertWith", "insertWithKey" -> intHelper(name, "L", "S", "S", "L");
        // w288-e11: IntMap mirror of the strict-Map lookup-insert above.
        case "insertLookupWithKey" -> intHelper(name, "L", "S", "S", "L");
        case "fromListWith", "fromAscListWith" -> helper(name, "L", "S");
        default -> null;
      };
      case "Data.Set" -> switch (name) {
        case "empty" -> helper(name);
        case "singleton" -> helper(name, "S");
        case "subsetOf", "isSubsetOf" -> helper(name, "L", "L", "L");
        // w288-e11: binary Set relations and the ascending-list build
        // carry the same boxed dictionary-first shapes as subsetOf /
        // fromList above.
        case "disjoint", "isProperSubsetOf" -> helper(name, "L", "L", "L");
        case "fromAscList" -> helper(name, "L", "S");
        default -> null;
      };
      default -> null;
    };
  }

  /** An all-boxed-lane strict helper (nullary {@code empty} included). */
  private static CombinatorSpecializer.KnownCombinator helper(String name, String... strict) {
    List<Jstg.Rep> reps = new ArrayList<>(strict.length);
    for (int i = 0; i < strict.length; i++) {
      reps.add(Jstg.Rep.LIFTED);
    }
    return new CombinatorSpecializer.KnownCombinator(name, strict.length,
        List.copyOf(reps), List.of(strict));
  }

  /** An IntMap strict helper: word-lane key second when a function leads. */
  private static CombinatorSpecializer.KnownCombinator intHelper(String name, String... strict) {
    List<Jstg.Rep> reps = new ArrayList<>(strict.length);
    int keyPos = "insertWith".equals(name) || "insertWithKey".equals(name)
        || "insertLookupWithKey".equals(name) || "alter".equals(name) ? 1 : 0;
    for (int i = 0; i < strict.length; i++) {
      reps.add(i == keyPos ? Jstg.Rep.INT : Jstg.Rep.LIFTED);
    }
    return new CombinatorSpecializer.KnownCombinator(name, strict.length,
        List.copyOf(reps), List.of(strict));
  }

  /** Test-observable: drop every filed known callee (probe isolation). */
  static void clearKnownForTests() {
    KNOWN.clear();
    // w296-e01: invalidate every memo entry with the mutation.
    KNOWN_GEN.incrementAndGet();
  }

  /**
   * File one document's intake with identity-keyed per-{@code Bind} facts.
   * The identity map is copied into a fresh {@code IdentityHashMap} (never
   * collides across sibling closures), while the key-level facts keep the
   * unambiguous keys for legacy key-level lookups.
   */
  public static void registerDoc(
      Doc doc, String version, Map<String, OptFacts> facts, Map<Bind, OptFacts> bindFacts) {
    if (doc == null) {
      return;
    }
    drainDocQueue();
    // B3: Map.copyOf already snapshots; the HashMap round-trip was a second copy.
    Map<String, OptFacts> keyCopy = Map.copyOf(facts);
    Map<Bind, OptFacts> bindCopy = bindFacts == null
        ? Map.of()
        : Collections.unmodifiableMap(new IdentityHashMap<>(bindFacts));
    METAS.put(new WeakDocKey(doc), new DocMeta(version, keyCopy, bindCopy, true));
    fileKnownCallees(doc, keyCopy, bindCopy);
  }

  /**
   * Carry a filed intake across a {@code Doc -> Doc} rewrite (region-escape,
   * SrcLoc normalization, cold-arm outlining): the rewritten document links
   * through the same {@code ImportBootstrap} / WHNF intake as its input.
   * Hand-built documents with no intake stay intake-free (null).
   *
   * <p>W23: also carries the computed WHNF binder set, so a rewritten
   * successor keeps the same elision behavior without recompute (and
   * {@code docVersion} stays non-null so {@code $unboxed} workers fire).
   */
  public static void propagateDoc(Doc from, Doc to) {
    if (from == null || to == null || from == to) {
      return;
    }
    drainDocQueue();
    DocMeta meta = METAS.get(new LookupKey(from));
    if (meta != null) {
      METAS.put(new WeakDocKey(to), meta);
    }
    propagateWhnf(from, to);
  }

  private static DocMeta metaFor(Doc doc) {
    if (doc == null) {
      return null;
    }
    drainDocQueue();
    return METAS.get(new LookupKey(doc));
  }

  /** The filed version for a document, or null when it never passed through {@link Reader}. */
  public static String docVersion(Doc doc) {
    DocMeta meta = metaFor(doc);
    return meta == null ? null : meta.version();
  }

  /** True when the caller document is 2.3-draft (gates 2.3 opt-facts intake). */
  public static boolean isV23(Doc doc) {
    return V23.equals(docVersion(doc));
  }

  /**
   * True when the document links through {@code ImportBootstrap} / WHNF elision
   * (W17-int, committed default).
   *
   * <p>Every {@link Reader}-registered document ({@code 2.0-draft ..
   * 2.3-draft}, i.e. {@link #docVersion(Doc)} non-null) links known
   * cross-module {@code $direct} calls through per-callsite {@code
   * invokedynamic ImportBootstrap} and elides provably-WHNF {@code Thunk}
   * probes (frontend {@code tag_sig} facts where present plus intra-module
   * {@code Con}/case propagation). Hand-built documents that never pass
   * through {@link Reader} keep the legacy {@code Info.invokeDirect*}
   * path and full probes unless the opt-in {@code
   * -Dghcjvm.codegen.importBootstrapForce=true} is set: {@link
   * Wave12CodegenAndAllocPerfCheck} pins {@code invokeDirectW2} on
   * hand-built docs, so flipping those by default would weaken that
   * oracle (INV-TEST-003). {@link #checkOptFacts} stays strictly
   * 2.3-gated below; 2.0 .. 2.2 JSON schema rules are unchanged.
   */
  public static boolean isImportBootstrapDoc(Doc doc) {
    if (docVersion(doc) != null) {
      return true;
    }
    return Boolean.getBoolean("ghcjvm.codegen.importBootstrapForce");
  }

  /** The filed 2.3 facts for one binder key, or null when absent/omitted. */
  public static OptFacts optFactsFor(Doc doc, String binderKey) {
    DocMeta meta = metaFor(doc);
    if (meta == null) {
      return null;
    }
    return meta.facts().get(binderKey);
  }

  /**
   * The filed 2.3 facts for one {@code Bind} (exact object identity, never
   * colliding across sibling closures reusing a local binder key), or null
   * when absent/omitted. Documents filed without identity intake fall back
   * to the key-level facts.
   */
  public static OptFacts optFactsFor(Doc doc, Bind bind) {
    if (doc == null || bind == null) {
      return null;
    }
    // B3: share the single-lookup read with checkOptFacts (one drain plus
    // one map probe either way).
    return factsForMeta(metaFor(doc), bind);
  }

  /** True when any 2.3 facts (key-level or per-{@code Bind}) are filed. */
  public static boolean hasAnyOptFacts(Doc doc) {
    DocMeta meta = metaFor(doc);
    return meta != null && (!meta.facts().isEmpty() || !meta.bindFacts().isEmpty());
  }

  // ------------------------------------------------- Admission model re-check

  /**
   * Model-level re-check of one binding's 2.3 facts for {@link Admission}:
   * null when admitted, otherwise the refusal text. {@link Reader} already
   * enforced the same contract on raw JSON; this pass re-establishes it on
   * the model (version gate, value validity, arity, closure placement) so a
   * hand-assembled admission pipeline cannot slip malformed facts past the
   * reader.
   */
  public static String checkOptFacts(Doc doc, Bind bind) {
    // B3: one registry lookup per admission verdict. The old shape paid two
    // (one inside optFactsFor, one inside docVersion), each draining the doc
    // queue and probing the intake map; the fused read below proves the same
    // facts-or-null and version-or-null with identical refusal text. Cold
    // refusal arms live in refuse* helpers so this hot gate stays small.
    if (doc == null || bind == null) {
      return null;
    }
    DocMeta meta = metaFor(doc);
    if (meta == null) {
      return null;
    }
    OptFacts facts = factsForMeta(meta, bind);
    if (facts == null) {
      return null;
    }
    String version = meta.version();
    if (!V23.equals(version)) {
      return refuseVersion(bind, version);
    }
    if (facts.tagSig() != null && !TAG_SIGS.contains(facts.tagSig())) {
      return refuseTagSig(bind, facts);
    }
    if (facts.cpr() != null && !CPRS.contains(facts.cpr())) {
      return refuseCpr(bind, facts);
    }
    if (facts.oneShot() != null || facts.strictness() != null) {
      String arityRefusal = checkArityFacts(bind, facts);
      if (arityRefusal != null) {
        return arityRefusal;
      }
    }
    return null;
  }

  /**
   * B3: the single-lookup facts read shared by {@link #optFactsFor(Doc, Bind)}
   * and {@link #checkOptFacts}: identity-keyed per-{@code Bind} facts when
   * filed, else the key-level facts for unambiguous binder keys. Null when
   * nothing is filed, exactly like the old inline shape.
   */
  private static OptFacts factsForMeta(DocMeta meta, Bind bind) {
    if (meta == null || bind == null) {
      return null;
    }
    if (meta.hasBindFacts()) {
      return meta.bindFacts().get(bind);
    }
    if (bind.binder() != null && bind.binder().id() != null) {
      return meta.facts().get(bind.binder().id().key());
    }
    return null;
  }

  /** B3: cold version-gate refusal text, out of the admission fast path. */
  private static String refuseVersion(Bind bind, String version) {
    return "V-opt: optimization facts on " + bind.binder().id() + " need 2.3-draft, not "
        + version;
  }

  /** B3: cold tag-signature refusal text, out of the admission fast path. */
  private static String refuseTagSig(Bind bind, OptFacts facts) {
    return "V-opt: unknown tag_sig " + facts.tagSig() + " on " + bind.binder().id();
  }

  /** B3: cold cpr refusal text, out of the admission fast path. */
  private static String refuseCpr(Bind bind, OptFacts facts) {
    return "V-opt: unknown cpr " + facts.cpr() + " on " + bind.binder().id();
  }

  /**
   * B3: the one-shot/strictness arity and token re-check, out of the
   * admission fast path. Null when admitted, otherwise the exact refusal
   * text the old inline shape returned.
   */
  private static String checkArityFacts(Bind bind, OptFacts facts) {
    if (!(bind.rhs() instanceof Closure closure)) {
      return "V-opt: one_shot/strictness on " + bind.binder().id() + " need a closure RHS";
    }
    int nargs = closure.args().size();
    if (facts.oneShot() != null && facts.oneShot().size() != nargs) {
      return "V-opt: one_shot has length " + facts.oneShot().size() + " but "
          + bind.binder().id() + " has " + nargs + " closure arguments";
    }
    if (facts.strictness() != null) {
      if (facts.strictness().size() != nargs) {
        return "V-opt: strictness has length " + facts.strictness().size() + " but "
            + bind.binder().id() + " has " + nargs + " closure arguments";
      }
      for (String tok : facts.strictness()) {
        if (!STRICTNESS_TOKENS.contains(tok)) {
          return "V-opt: unknown strictness token " + tok + " on " + bind.binder().id();
        }
      }
    }
    return null;
  }

  // ------------------------------------------------- per-callsite indy shape

  /**
   * Note [Synthetic-only boot callees skip ImportBootstrap]: the exact
   * {@code ghc-internal} identities whose defining module may be absent
   * from a partial boot package -- {@code absentSumFieldError} and the
   * Control.Monad helpers {@code unless}/{@code when} (Admission's
   * synthetic legs) plus {@code forever}/{@code replicateM_} under the
   * same identity shape. Minting an indy site for one would resolve a
   * {@code $direct} the absent module never emitted (Pixel link failure)
   * and bypass Codegen's inline legs; returning null keeps the legacy
   * path, which owns them. Same-named user callees (other module/unit)
   * are unaffected.
   */
  static boolean isSyntheticOnlyCallee(Ident callee) {
    if (Admission.isAbsentSumBottom(callee) || Admission.isApplicativeConditional(callee)) {
      return true;
    }
    return callee != null
        && "binding".equals(callee.entity())
        && Admission.APPLICATIVE_COND_UNIT.equals(callee.unit())
        && Admission.APPLICATIVE_COND_MODULE.equals(callee.module())
        && "v".equals(callee.ns())
        && callee.ord() < 0
        && ("forever".equals(callee.name()) || "replicateM_".equals(callee.name()));
  }

  /**
   * The {@code invokedynamic ImportBootstrap} site for one cross-module
   * direct call, or null when the caller document is not live for
   * {@code ImportBootstrap} (legacy {@code Info.invokeDirect*} path).
   * Live by default on every {@link Reader}-registered document
   * ({@code 2.0-draft .. 2.3-draft}); hand-built documents stay legacy
   * unless {@code -Dghcjvm.codegen.importBootstrapForce=true}. The
   * invocation type is the scalar lane signature the caller already
   * computed (identical to the matching {@code Info.invokeDirect*}
   * trampoline); the static arguments are the callee coordinates
   * {@code (unit, module, symbol, arity)}.
   */
  public static DynamicCallSiteDesc importSite(
      Doc callerDoc, Ident callee, int arity, MethodTypeDesc invokeType) {
    // w278-s3a: a compiled callee (boot-archive / --ref-doc) whose known
    // arity/strictness/lanes exactly admit this site links directly even
    // from a hand-built caller doc; known-but-broken evidence (partial/
    // oversaturated, lane or strictness drift) fails closed to legacy.
    Boolean known = knownGate(callee, arity, invokeType);
    if (Boolean.TRUE.equals(known)) {
      return null;
    }
    if (!isImportBootstrapDoc(callerDoc) && !Boolean.FALSE.equals(known)) {
      return null;
    }
    if (callee == null || callee.isLocal() || invokeType == null || isSyntheticOnlyCallee(callee)) {
      return null;
    }
    if (callee.unit() == null || callee.unit().isEmpty()
        || callee.module() == null || callee.module().isEmpty()
        || callee.name() == null || callee.name().isEmpty()) {
      return null;
    }
    if (arity < 0) {
      return null;
    }
    // w276-s2c: closure imports (containers-0.8/bytestring) exist only at
    // their saturated $direct lane shape; a partial/oversaturated supplied
    // arity would mint a broken direct descriptor and must stay legacy/Pap.
    if (PapSpecializer.directDescriptorBroken(callee, arity, invokeType)) {
      return null;
    }
    // w277-s2c: an UnboxedRet carrier return through the boxed bootstrap
    // names the wrong worker clone (binary/containers HOF clones emit
    // boxed and unboxed workers separately); stay legacy.
    if (PapSpecializer.returnLaneBroken(callee, invokeType, false)) {
      return null;
    }
    // Haskell $direct calling convention (codeGen CCallConv): the site type
    // is the scalar lane signature the caller already computed:
    // a leading Fiber plus only word (long) and reference (Object) lanes.
    // Anything else (empty params, a non-Fiber first lane, or scalar lanes a
    // foreign ccall would carry such as int/float/double) stays on the
    // legacy path instead of minting a mismatched bootstrap: fail closed to
    // legacy, never mislink. Note: arity is deliberately NOT tied to
    // params.size() - 1 here (probe shapes pin wider arities); only the lane
    // convention is gated. Static-linkage coordinates must be non-empty for
    // the same reason (CgStaticPointers): an empty unit/module/symbol would
    // otherwise mint an unresolvable per-callsite bootstrap.
    List<ClassDesc> params = invokeType.parameterList();
    if (params.isEmpty() || !params.get(0).equals(BsmHolder.CD_FIBER)) {
      return null;
    }
    for (int i = 1; i < params.size(); i++) {
      // w277-s2c: lane kinds come from CombinatorSpecializer (word =
      // primitive long descriptor, boxed = Object; anything else is
      // unsupported at a direct site).
      if (CombinatorSpecializer.laneOf(params.get(i))
          == CombinatorSpecializer.Lane.UNSUPPORTED) {
        return null;
      }
    }
    return DynamicCallSiteDesc.of(BsmHolder.BSM, "runDirect", invokeType, callee.unit(),
        callee.module(), callee.name(), arity);
  }

  /**
   * W23: whether a site return type is a pure-{@code <init>} multi-result
   * carrier ({@code ghcjvm/rts/UnboxedRet$<Ret..>}). Only carrier returns
   * link through {@code bootstrapUnboxed}; the base class never appears on
   * a site (workers return the specific carrier so the null bounce stays
   * verifier-clean).
   */
  static boolean isUnboxedCarrierDesc(ClassDesc desc) {
    if (desc == null || !desc.isClassOrInterface()) {
      return false;
    }
    return desc.descriptorString().startsWith("Lghcjvm/rts/UnboxedRet$");
  }

  /**
   * W23: the dynamic call-site descriptor for an exact-typed, saturated
   * cross-module case-of-call to a multi-result callee, or {@code null}
   * when the caller document is not live for {@code ImportBootstrap}
   * (legacy cross-module path, same rule as {@link #importSite}). The site
   * type is {@code (Fiber, formals..) -> UnboxedRet$<Carrier>} and the four
   * import coordinates ride the same BSM static arguments; link-time
   * resolves a bound {@code $unboxed} worker handle or falls back to the
   * eager trampoline.
   */
  public static DynamicCallSiteDesc importSiteUnboxed(
      Doc callerDoc, Ident callee, int arity, MethodTypeDesc invokeType) {
    // w278-s3a: same known-callee gate as importSite (see there).
    Boolean known = knownGate(callee, arity, invokeType);
    if (Boolean.TRUE.equals(known)) {
      return null;
    }
    if (!isImportBootstrapDoc(callerDoc) && !Boolean.FALSE.equals(known)) {
      return null;
    }
    if (callee == null || callee.isLocal() || invokeType == null || isSyntheticOnlyCallee(callee)) {
      return null;
    }
    if (callee.unit() == null || callee.unit().isEmpty()
        || callee.module() == null || callee.module().isEmpty()
        || callee.name() == null || callee.name().isEmpty()) {
      return null;
    }
    if (arity < 0) {
      return null;
    }
    // w276-s2c: same broken-descriptor refusal as the boxed sibling.
    if (PapSpecializer.directDescriptorBroken(callee, arity, invokeType)) {
      return null;
    }
    // w277-s2c: return lane must agree with the unboxed bootstrap.
    if (PapSpecializer.returnLaneBroken(callee, invokeType, true)) {
      return null;
    }
    if (!isUnboxedCarrierDesc(invokeType.returnType())) {
      return null;
    }
    List<ClassDesc> params = invokeType.parameterList();
    if (params.isEmpty() || !params.get(0).equals(BsmHolder.CD_FIBER)) {
      return null;
    }
    for (int i = 1; i < params.size(); i++) {
      // w277-s2c: shared lane-kind classification (see importSite).
      if (CombinatorSpecializer.laneOf(params.get(i))
          == CombinatorSpecializer.Lane.UNSUPPORTED) {
        return null;
      }
    }
    return DynamicCallSiteDesc.of(BsmHolder.BSM_UNBOXED, Codegen.UNBOXED_SITE_NAME, invokeType,
        callee.unit(), callee.module(), callee.name(), arity);
  }

  // ------------------------------------------------------------- WHNF proof

  /**
   * True when the binder is provably already evaluated (WHNF) <em>and</em>
   * the document is live for {@code ImportBootstrap} (every {@link
   * Reader}-registered {@code 2.0-draft .. 2.3-draft} document by default;
   * hand-built documents only with {@code
   * -Dghcjvm.codegen.importBootstrapForce=true}), so a {@code Thunk}
   * probe / {@code Enter} slow path on it can be elided with identical
   * results. Frontend facts apply where present (2.3-draft {@code tag_sig
   * == "whnf"}; older drafts carry no facts so only the intra-module
   * propagation below fires there). Sources, in order:
   *
   * <ol>
   *   <li>Frontend facts: {@code tag_sig == "whnf"} on the binding.
   *   <li>Intra-module constructor values: any binder (top-level or nested)
   *       whose RHS is a {@code ConRhs} is a constructor allocation, hence
   *       WHNF by construction.
   *   <li>Evaluated case scrutinee: a {@code case} binder names the evaluated
   *       scrutinee and is WHNF wherever it is in scope. Data-alternative
   *       binders are NOT included: constructor fields are lazy closures and
   *       may be unevaluated {@code Thunk}s.
   * </ol>
   *
   * <p>Local binder ordinals reset per top-level closure, so equal local keys
   * across sibling closures name distinct occurrences: a key is WHNF only
   * when every same-key use in the document is a WHNF position (W17-HF3).
   */
  public static boolean isProvablyWhnf(Doc doc, String binderKey) {
    if (doc == null || binderKey == null || !isImportBootstrapDoc(doc)) {
      return false;
    }
    return whnfBinders(doc).contains(binderKey);
  }

  /** Carry the computed WHNF binder set across a {@code Doc -> Doc} rewrite. */
  private static void propagateWhnf(Doc oldDoc, Doc newDoc) {
    if (oldDoc == null || newDoc == null || oldDoc == newDoc) {
      return;
    }
    Set<String> hit = WHNF_CACHE.get(new LookupKey(oldDoc));
    if (hit != null) {
      WHNF_CACHE.putIfAbsent(new WeakDocKey(newDoc), hit);
    }
  }

  /** Lazily computed per-document WHNF binder set (identity-keyed cache). */
  private static Set<String> whnfBinders(Doc doc) {
    drainDocQueue();
    LookupKey ref = new LookupKey(doc);
    Set<String> hit = WHNF_CACHE.get(ref);
    if (hit != null) {
      return hit;
    }
    Set<String> frozen = computeWhnfBinders(doc);
    WHNF_CACHE.put(new WeakDocKey(doc), frozen);
    return frozen;
  }

  /**
   * B3 V2: the cold WHNF census, out of the {@link #whnfBinders} cache-hit
   * path so the hot probe stays small (C2 inline budget). Byte-identical
   * frozen set to the old inline shape.
   */
  private static Set<String> computeWhnfBinders(Doc doc) {
    // W17-HF3: local binder ordinals reset to 0 per top-level closure, so a
    // key like the rendering of ("v", "ds", 0) can name a WHNF case binder in
    // one function and a lazy formal in another. Candidates poisoned by any
    // lazy or duplicated use are removed before freezing.
    Set<String> whnfCandidates = new HashSet<>();
    Set<String> nonWhnfBinders = new HashSet<>();
    Set<String> seenLocalBinders = new HashSet<>();
    Set<String> duplicateLocalBinders = new HashSet<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup group) {
        for (Bind bind : group.binds()) {
          collectBindWhnf(doc, bind, whnfCandidates, nonWhnfBinders, seenLocalBinders,
              duplicateLocalBinders);
        }
      } else if (item instanceof StringItem) {
        // String literals are static byte arrays, never entered; nothing to add.
      }
    }
    whnfCandidates.removeAll(nonWhnfBinders);
    whnfCandidates.removeAll(duplicateLocalBinders);
    return Set.copyOf(whnfCandidates);
  }

  private static void recordBindSite(Binder b, Set<String> seenLocalBinders,
      Set<String> duplicateLocalBinders) {
    if (b == null || b.id() == null || !b.id().isLocal()) {
      return;
    }
    String k = b.id().key();
    if (!seenLocalBinders.add(k)) {
      duplicateLocalBinders.add(k);
    }
  }

  private static void collectBindWhnf(Doc doc, Bind bind, Set<String> whnfCandidates,
      Set<String> nonWhnfBinders, Set<String> seenLocalBinders,
      Set<String> duplicateLocalBinders) {
    if (bind == null) {
      return;
    }
    recordBindSite(bind.binder(), seenLocalBinders, duplicateLocalBinders);
    if (bind.binder() != null && bind.binder().id() != null) {
      String k = bind.binder().id().key();
      OptFacts facts = optFactsFor(doc, bind);
      if (bind.rhs() instanceof ConRhs) {
        whnfCandidates.add(k);
      } else if (bind.rhs() instanceof Closure cl) {
        if (cl.args().isEmpty()) {
          // A 0-arg Closure (local Thunk or top-level Caf) is instanceof
          // Thunk until entered: never WHNF, even with a frontend whnf fact.
          nonWhnfBinders.add(k);
        } else if (facts != null && facts.whnf()) {
          // Frontend tag_sig whnf on a function-valued binding (top-level
          // or uniquely-keyed local). Any same-key lazy/duplicate use below
          // poisons this candidate out of the frozen set.
          whnfCandidates.add(k);
        }
        for (Binder arg : cl.args()) {
          recordBindSite(arg, seenLocalBinders, duplicateLocalBinders);
          if (arg != null && arg.id() != null) {
            // Closure formals are lazy until proven otherwise.
            nonWhnfBinders.add(arg.id().key());
          }
        }
      }
    }
    collectExprWhnf(doc, bind.rhs(), whnfCandidates, nonWhnfBinders, seenLocalBinders,
        duplicateLocalBinders);
  }

  private static void collectExprWhnf(Doc doc, Object node, Set<String> whnfCandidates,
      Set<String> nonWhnfBinders, Set<String> seenLocalBinders,
      Set<String> duplicateLocalBinders) {
    switch (node) {
      case Closure cl -> collectExprWhnf(doc, cl.body(), whnfCandidates, nonWhnfBinders,
          seenLocalBinders, duplicateLocalBinders);
      case ConRhs ignored -> {}
      case App ignored -> {}
      case LitE ignored -> {}
      case ConE ignored -> {}
      case OpE ignored -> {}
      case TickE tick -> collectExprWhnf(doc, tick.body(), whnfCandidates, nonWhnfBinders,
          seenLocalBinders, duplicateLocalBinders);
      case LetE let -> {
        for (Bind bind : let.binds()) {
          collectBindWhnf(doc, bind, whnfCandidates, nonWhnfBinders, seenLocalBinders,
              duplicateLocalBinders);
        }
        collectExprWhnf(doc, let.body(), whnfCandidates, nonWhnfBinders, seenLocalBinders,
            duplicateLocalBinders);
      }
      case CaseE c -> {
        // The case binder names the evaluated scrutinee: WHNF in the alts,
        // but only when the case can actually evaluate (non-empty alts).
        // Data-alternative binders are deliberately NOT added: constructor
        // fields are lazy closures and may be unevaluated Thunks (D1).
        recordBindSite(c.binder(), seenLocalBinders, duplicateLocalBinders);
        if (c.binder() != null && c.binder().id() != null) {
          if (c.alts().isEmpty()) {
            nonWhnfBinders.add(c.binder().id().key());
          } else {
            whnfCandidates.add(c.binder().id().key());
          }
        }
        collectExprWhnf(doc, c.scrut(), whnfCandidates, nonWhnfBinders, seenLocalBinders,
            duplicateLocalBinders);
        for (Alt alt : c.alts()) {
          for (Binder ab : alt.binders()) {
            recordBindSite(ab, seenLocalBinders, duplicateLocalBinders);
            if (ab != null && ab.id() != null) {
              nonWhnfBinders.add(ab.id().key());
            }
          }
          collectExprWhnf(doc, alt.rhs(), whnfCandidates, nonWhnfBinders, seenLocalBinders,
              duplicateLocalBinders);
        }
      }
      case Bind bind -> collectBindWhnf(doc, bind, whnfCandidates, nonWhnfBinders,
          seenLocalBinders, duplicateLocalBinders);
      case null -> {}
      default -> {
        // Future expression shapes default to no propagation (sound: the
        // per-bind frontend tag_sig path above still applies).
      }
    }
  }

  /** Test-observable: the filed facts count for a document. */
  static int filedFactsCount(Doc doc) {
    DocMeta meta = metaFor(doc);
    return meta == null ? 0 : (meta.hasBindFacts() ? meta.bindFacts().size() : meta.facts().size());
  }

  /** Test-observable: the cached intra-module WHNF set for a document. */
  static Set<String> whnfBindersForTests(Doc doc) {
    return whnfBinders(doc);
  }

  /** All binder identities in a document (test helper surface). */
  static List<String> allBinderKeys(Doc doc) {
    // B3 V2: size for the group count (binds only grow); capacity never
    // changes behavior.
    List<String> out = new ArrayList<>(doc.bindings().size());
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup group) {
        for (Bind bind : group.binds()) {
          out.add(bind.binder().id().key());
        }
      }
    }
    return List.copyOf(out);
  }
}
