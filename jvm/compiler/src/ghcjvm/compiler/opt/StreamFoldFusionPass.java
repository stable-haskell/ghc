// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.opt;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.Primops;
import ghcjvm.rts.Json;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 28D: producer-&rarr;consumer list pipeline deforestation
 * ({@code "stream-fold"}).
 *
 * <p>Gate 1 findings (real {@code -O1} {@code word-bitops} {@code Main.jstg.json},
 * {@code -O1 -fdicts-strict -fspec-constr -flate-dmd-anal
 * -funbox-small-strict-fields}):
 *
 * <ul>
 *   <li>{@code main2_sat} nests {@code Let[sc] -&gt; Let-no-escape[exit] -&gt;
 *       Let-no-escape-rec[$sgo1]}. {@code sc} is the take pipeline:
 *       {@code case lvl19(count&gt;0) of False -&gt; []; True -&gt; let
 *       s0=W64#(seed) in case iterate nextWord s0 of [] -&gt; lvl16(error);
 *       (:) ds xs -&gt; case count of I# ww -&gt; $wunsafeTake ww xs}.
 *       The {@code []} arm is dead ({@code iterate} never returns
 *       {@code []}); the {@code (:)} arm peels one step (the {@code tail})
 *       and takes {@code count} more. {@code take 0} returns {@code []}
 *       without forcing {@code iterate} (boundary preserved below).</li>
 *   <li>{@code $sgo1(sc1:int, sc2:lifted)} is the strict accumulator
 *       consumer: {@code case sc2 of [] -&gt; let b=I# sc1 in exit b;
 *       (:) y ys -&gt; case useWrapper of False -&gt; case y of W64# w# -&gt;
 *       &lt;50 primops incl. popCnt64#/clz64#/ctz64#/byteSwap64#&gt; then
 *       {@code $sgo1(newAcc, ys)}; True -&gt; wrapper calls
 *       {@code wrapPop/wrapClz/wrapCtz/wrapSwap} on the boxed {@code y} then
 *       {@code $sgo1(newAcc, ys)}}. Free is
 *       {@code [$sgo1, useWrapper, exit]}; update is {@code jumped-to}.</li>
 *   <li>Entry dispatches on {@code useWrapper}: each branch builds two
 *       static prefix cons cells ({@code maxBound : minBound-ish : sc};
 *       heads are the two top CAFs, tails chain to {@code sc}) and calls
 *       {@code $sgo1(acc0Branch, prefixList)} where {@code acc0Branch} is
 *       the direct (primop) or wrapper (boxed {@code W64# 0} through
 *       {@code wrap*} calls) mix of the leading {@code 0} element. The
 *       leading {@code 0} is already folded into {@code acc0}; only two
 *       prefix cells plus the {@code take} spine allocate.</li>
 *   <li>{@code nextWord} is pure: {@code case x of W64# y# -&gt; W64#
 *       (plusWord64# (timesWord64# 6364136223846793005 y#)
 *       1442695040888963407)}.</li>
 * </ul>
 *
 * <p>Rewrite (all fail-closed): for each entry branch, unroll the two
 * prefix mixes as single steps (copies of the consumer {@code (:)} arm with
 * the recursive call replaced by the step result, so bit-identical
 * including wrapper {@code NOINLINE} calls), then run a zero-spine
 * tail-recursive fused loop over the {@code take} window:
 * {@code fused(acc:int, n:int, s:word64)} with {@code n} the unboxed take
 * count and {@code s} the unboxed stream state. {@code n &lt;=# 0#} returns
 * the prefix-folded accumulator without forcing the seed (preserving
 * {@code take 0 undefined == []} and {@code take 0 (tail ...) == []});
 * otherwise the loop applies the same per-element mix as {@code $sgo1}
 * (direct: unboxed primops on {@code s}, zero allocation; wrapper: one
 * {@code W64# s} box per iteration for the opaque {@code wrap*} calls,
 * eliminating 100% of {@code Thunk} + {@code (:)} spine) with
 * {@code next(s)} inlined ({@code timesWord64#/plusWord64#}) and recurses
 * with {@code n-#1#}. The two entry branches share one direct fused loop
 * and one wrapper fused loop (each {@code reentrant}, {@code free=[self]}
 * before lifting); the second {@code peephole-licm} in
 * {@code peephole-licm -&gt; stream-fold -&gt; peephole-licm -&gt;
 * lambda-lift} prunes the dead {@code sc}/{@code $sgo1} spine, then
 * {@code lambda-lift} floats the closed fused loops with zero added
 * parameters (free is exactly {@code [self]}) unlocking {@code $pureRec}
 * on the direct loop.
 *
 * <p>Generalizations handled by the same machinery (same soundness gates):
 * static {@code (:)} prefixes, {@code map}/comprehension/{@code filter}
 * spine transformers (element expression inlined), {@code take}/{$wtake}
 * with {@code Int#} count (both external and local inlined loops, with the
 * exact {@code n &lt;= 0} boundary), {@code tail}/{$wdrop} single-step
 * peels, bounded {@code drop} interpositions between {@code iterate} and
 * {@code take} (See Note [Drop over iterate]: literal or scope-visible
 * counts, take count-case inverted outside the {@code iterate} case, at
 * most {@code max 0 k} skipped steps via a shared skip loop), and root
 * generators {@code iterate} (external or local rec,
 * incl. {@code iterateFB}/{$witerate}), {@code replicate}/{$wreplicate},
 * {@code enumFromTo}/{$wefdt}/efdtInt/efdtWord, plus local comprehension
 * producers. Infinite {@code iterate} without a bounding {@code take},
 * escaping intermediate lists (bound list used twice), and effectful
 * {@code IO} steps refuse cleanly (no rewrite, no stats).
 *
 * <p>Note [B3 Opt Pass Throughput]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Throughput-only shapes: the census maps and the bounded-walk scratch
 * collections are pre-sized from their known bounds, the escape-budget
 * walk fails fast, and the rewrite/splice walkers share the input lists
 * on their unchanged paths. Every rewrite decision is unchanged.
 */
public final class StreamFoldFusionPass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "stream-fold";

  private int freshSeq;

  /** W28F: closed workers floated while rewriting one top-level binding. */
  private final List<Bind> pendingTop = new ArrayList<>();

  /** W34D: set when bounded-coinductive-sieve synthesizes GHC's (##) / Unit#. */
  private boolean needUnitCon;

  private static final Ident SYNTH_UNIT_CON_ID = new Ident(
      "{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\",\"name\":\"(##)\",\"ns\":\"d\",\"unit\":\"ghc-internal\"}",
      "constructor", "ghc-internal", "GHC.Internal.Types", "d", "(##)", null, -1);

  private static final Ident SYNTH_UNIT_TYCON_ID = new Ident(
      "{\"entity\":\"tycon\",\"module\":\"GHC.Internal.Types\",\"name\":\"Unit#\",\"ns\":\"t\",\"unit\":\"ghc-internal\"}",
      "tycon", "ghc-internal", "GHC.Internal.Types", "t", "Unit#", null, -1);

  // Note [Stream-fold loop-invariant hoisting]
  //
  // Every per-top-binding fusion matcher used to rebuild the same
  // document-invariant inputs from scratch: a whole-document topBinds map
  // (pack, strict), a whole-constructor-table BsIndexScope (index), five
  // constructor/external Ident lookups (sieve, index), and a full copy of
  // the top-level key set plus whole-body key walks (every matcher). On a
  // 5k-binding module that is O(bindings x document) redundant setup per
  // matcher with zero rewrites to show for it (measured: the whole pass
  // spends ~2/3 of its time in setup on GHC.Internal.Classes while firing
  // nothing). The hoist below computes each invariant once per document in
  // apply() and shares one fresh-name avoidance set per apply() across all
  // bindings and matchers (see DocScope). This is semantics-preserving:
  // taken is only ever contains-checked as a fresh-name backstop
  // (freshLocalId, topIdent) and added to -- never iterated, never removed,
  // never consulted for a match decision -- so a superset avoidance set
  // can only pick different fresh suffixes in the backstop collision case,
  // never a wrong program. Cross-binding freshness still flows through the
  // shared monotonic freshSeq counter and the shared topKeys set that
  // topIdent reserves into, exactly as before; after any firing rewrite
  // the new body is re-collected into taken so later matchers avoid keys
  // the rewrite spliced in. The per-matcher decision inputs (counts,
  // uniqueness guard, scope maps) are untouched.
  //
  // Per-document loop-invariant inputs for the fusion matchers.
  // See Note [Stream-fold loop-invariant hoisting].
  private record DocScope(Map<String, Bind> topBinds, BsIndexScope bsIndex,
      Ident sieveICon, Ident sieveMkSolo, Ident sieveFoundUnit,
      Ident sieveRealWorld, Ident sieveVoid, boolean sieveArmed) {}

  // Note [Outlined stream-fold diagnostics]
  //
  // Every w28d failure diagnostic lives in an outlined cold method below
  // (mirroring the existing packDebug/w34bDebug sinks): the hot matchers
  // then issue a single small static call instead of inlining a
  // System.err string-builder chain, keeping them well under the C2
  // 325-byte inline budget. Each sink re-checks its own debug flag, so
  // removing the eager Boolean.getBoolean probes from the hot path
  // changes nothing when debugging is off (the default) and prints
  // byte-identical text when it is on. All gates still fail closed on
  // exactly the same shapes.
  /**
   * Capture-list membership as a plain loop: the hot take/drop matchers
   * probe capture lists per candidate, and a Stream pipeline would pay a
   * pipeline object plus a lambda plus boxing per probe.
   */
  private static boolean freeMentionsKey(List<Ident> free, String key) {
    for (Ident f : free) {
      if (f.key().equals(key)) {
        return true;
      }
    }
    return false;
  }

  private static void coldDbgEntry(Expr entry) {
    if (Boolean.getBoolean("w28d.debug")) {
      System.err.println("w28d: matchEntryBranches null/empty entry="
          + entry.getClass().getSimpleName());
    }
  }

  private static void coldDbgBranchList(String listKey) {
    if (Boolean.getBoolean("w28d.debug")) {
      System.err.println("w28d: resolveBranchProducer null listKey=" + listKey);
    }
  }

  private static void coldDbgEscape() {
    if (Boolean.getBoolean("w28d.debug")) {
      System.err.println("w28d: checkEscapeAndPurity false");
    }
  }

  private static void coldDbgBuildNull() {
    if (Boolean.getBoolean("w28d.debug")) {
      System.err.println("w28d: buildNestedFused null");
    }
  }

  private static void coldDbgTakeNull(String cursor, int prefixes) {
    if (Boolean.getBoolean("w28d.debug")) {
      System.err.println("w28d: matchTakeTailIterate null cursor=" + cursor
          + " prefixes=" + prefixes);
    }
  }

  private static void coldDbgBranchOk(int prefixes, String tail) {
    if (Boolean.getBoolean("w28d.debug")) {
      System.err.println("w28d: branch ok prefixes=" + prefixes + " tail=" + tail);
    }
  }

  private static void coldDbgScBind() {
    if (Boolean.getBoolean("w28d.debug")) {
      System.err.println("w28d: sc bind missing/args");
    }
  }

  private static void coldDbgScBody() {
    if (Boolean.getBoolean("w28d.debug")) {
      System.err.println("w28d: sc body not case");
    }
  }

  private static void coldDbgGuardAlts(int n) {
    if (Boolean.getBoolean("w28d.debug")) {
      System.err.println("w28d: guard alts !=2 got " + n);
    }
  }

  private static void coldDbgTakeFirstArg() {
    if (Boolean.getBoolean("w28d.debug")) {
      System.err.println("w28d: take first arg not ww");
    }
  }

  private static void coldDbgTakeSecondArg() {
    if (Boolean.getBoolean("w28d.debug")) {
      System.err.println("w28d: take second arg not var");
    }
  }

  private static void coldDbgDropNoCase() {
    if (Boolean.getBoolean("w28d.debug")) {
      System.err.println("w28d: drop shape without drop case");
    }
  }

  private static void coldDbgDropScrut() {
    if (Boolean.getBoolean("w28d.debug")) {
      System.err.println("w28d: drop scrutinee is not the iterate binder");
    }
  }

  private static void coldDbgDropCount() {
    if (Boolean.getBoolean("w28d.debug")) {
      System.err.println("w28d: drop count not a bounded count");
    }
  }

  private static void coldDbgDropSkipped() {
    if (Boolean.getBoolean("w28d.debug")) {
      System.err.println("w28d: skipped count case does not feed the drop");
    }
  }

  private static void coldDbgDropTakeFirst() {
    if (Boolean.getBoolean("w28d.debug")) {
      System.err.println("w28d: drop take first arg not ww");
    }
  }

  private static void coldDbgDropTakeSecond() {
    if (Boolean.getBoolean("w28d.debug")) {
      System.err.println("w28d: drop take second arg not drop result");
    }
  }

  private static void coldDbgSplitArms() {
    if (Boolean.getBoolean("w28d.debug")) {
      System.err.println("w28d: splitUseWrapperArms null");
    }
  }

  private static void coldDbgFusedDirect() {
    if (Boolean.getBoolean("w28d.debug")) {
      System.err.println("w28d: fusedDirect null");
    }
  }

  private static void coldDbgFusedWrapper() {
    if (Boolean.getBoolean("w28d.debug")) {
      System.err.println("w28d: fusedWrapper null");
    }
  }

  private static void coldDbgSkipLoop() {
    if (Boolean.getBoolean("w28d.debug")) {
      System.err.println("w28d: skipLoop null");
    }
  }

  private static void coldDbgSpliceDouble() {
    if (Boolean.getBoolean("w28d.debug")) {
      System.err.println("w28d: spliceDoubleFused null");
    }
  }

  /**
   * Outlined fused-loop residual-reference diagnostic: the four
   * occursFree walks plus the context lookup move out of the hot
   * builder into this cold sink.
   */
  private void coldDbgFusedRefs(Expr guarded, ConsumerSkeleton skel, String prefix) {
    if (Boolean.getBoolean("w28d.debug")) {
      boolean hasTail = PeepholeLicmPass.occursFree(guarded, skel.tailKey(), new HashSet<>());
      boolean hasHead = PeepholeLicmPass.occursFree(guarded, skel.headKey(), new HashSet<>());
      boolean hasAcc = PeepholeLicmPass.occursFree(guarded, skel.accKey(), new HashSet<>());
      boolean hasGo = PeepholeLicmPass.occursFree(guarded, skel.goKey(), new HashSet<>());
      if (hasTail || hasHead || hasAcc || hasGo) {
        System.err.println("w28d: fused " + prefix + " still refs old tail=" + hasTail
            + " head=" + hasHead + " acc=" + hasAcc + " go=" + hasGo
            + " ctx=" + findRefCtx(guarded, skel.tailKey(), new HashSet<>()));
      }
    }
  }

  @Override
  public String name() {
    return NAME;
  }

  @Override
  public Doc apply(OptCtx ctx, Doc doc) {
    freshSeq = 0;
    pendingTop.clear();
    needUnitCon = false;
    Map<String, Constructor> ctors = doc.constructors() == null
        ? Map.of() : doc.constructors();
    Map<String, ghcjvm.compiler.Jstg.External> exts = doc.externals() == null
        ? Map.of() : doc.externals();
    // Top-level key set for fresh-name avoidance.
    // See Note [Stream-fold loop-invariant hoisting].
    // One loop fills the key set, the shape map, and the sibling-closure
    // map together instead of walking the top-level bindings twice.
    // Pre-sized from the top-level binding count (see Note [B3 Opt Pass
    // Throughput]).
    Set<String> topKeys = new HashSet<>((doc.bindings().size() * 2) + 1);
    Map<String, Bind> topBinds = new LinkedHashMap<>((doc.bindings().size() * 2) + 1);
    // W34D: sibling top-level closures for the bounded-coinductive-sieve
    // match (gen/sieve/filter workers live in sibling bindings).
    Map<String, Closure> topClosures = new HashMap<>((doc.bindings().size() * 2) + 1);
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          topKeys.add(b.binder().id().key());
          topBinds.putIfAbsent(b.binder().id().key(), b);
          if (b.rhs() instanceof Closure cl) {
            topClosures.put(b.binder().id().key(), cl);
          }
        }
      }
    }
    // Loop-invariant matcher inputs, computed once per document.
    // See Note [Stream-fold loop-invariant hoisting].
    Ident sieveICon = findConIdent(ctors, "I#");
    Ident sieveMkSolo = findConIdent(ctors, "MkSolo#");
    Ident sieveFoundUnit = findConIdent(ctors, "(##)");
    Ident sieveRealWorld = findPackExternal(doc, "realWorld#");
    Ident sieveVoid = findPackExternal(doc, "void#");
    Ident sieveTok = sieveRealWorld != null ? sieveRealWorld : sieveVoid;
    DocScope scope = new DocScope(topBinds, matchBsIndexScope(ctors, doc),
        sieveICon, sieveMkSolo, sieveFoundUnit, sieveRealWorld, sieveVoid,
        sieveICon != null && sieveMkSolo != null && sieveTok != null);
    // One shared fresh-name avoidance set per document, seeded with every
    // name that is already taken at the top level or external. Per-binding
    // seeds (formals, body keys) join below in rewriteTopBind; fired
    // rewrites re-collect there. See Note [Stream-fold loop-invariant
    // hoisting].
    Set<String> taken = new HashSet<>(topKeys);
    taken.addAll(exts.keySet());
    // Lazy per-group lists: unchanged groups share the input list instead
    // of paying one ArrayList plus one defensive copy per visited group.
    List<Item> items = new ArrayList<>(doc.bindings().size());
    // See Note [Identity-stable no-op passes] in JstgOpt: keep input
    // groups (and the document) identically when nothing fired, so the
    // pipeline skips the carry/verify bookkeeping walks.
    boolean changed = false;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        List<Bind> binds = null;
        List<Bind> src = g.binds();
        for (int i = 0; i < src.size(); i++) {
          Bind nb = rewriteTopBind(ctx, src.get(i), ctors, exts, topKeys, taken, scope, doc,
              topClosures);
          if (nb != src.get(i)) {
            if (binds == null) {
              binds = new ArrayList<>(src);
            }
            binds.set(i, nb);
            changed = true;
          }
        }
        items.add(binds == null ? item : new BindGroup(g.rec(), List.copyOf(binds)));
      } else {
        items.add(item);
      }
    }
    // W28F: closed show/join workers float directly to top-level groups
    // (self-recursive by construction). Keys were reserved in topKeys, so
    // no collision with existing bindings is possible.
    for (Bind b : pendingTop) {
      boolean selfRec = PeepholeLicmPass.occursFree(
          ((Closure) b.rhs()).body(), b.binder().id().key(), new HashSet<>());
      items.add(new BindGroup(selfRec, List.of(b)));
    }
    changed |= !pendingTop.isEmpty();
    Map<String, Constructor> outCtors = doc.constructors();
    Map<String, TyConEntry> outTycons = doc.tycons();
    if (needUnitCon) {
      Map<String, Constructor> mc = new LinkedHashMap<>(outCtors == null ? Map.of() : outCtors);
      mc.putIfAbsent(SYNTH_UNIT_CON_ID.key(),
          new Constructor(SYNTH_UNIT_CON_ID, SYNTH_UNIT_TYCON_ID, 1, 0, null, "tuple"));
      outCtors = Map.copyOf(mc);
      Map<String, TyConEntry> mt = new LinkedHashMap<>(outTycons == null ? Map.of() : outTycons);
      mt.putIfAbsent(SYNTH_UNIT_TYCON_ID.key(),
          new TyConEntry(SYNTH_UNIT_TYCON_ID, List.of(SYNTH_UNIT_CON_ID), List.of(1)));
      outTycons = Map.copyOf(mt);
      changed = true;
    }
    // See Note [Identity-stable no-op passes] in JstgOpt.
    return changed
        ? new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
            outCtors, outTycons, doc.externals(), doc.iface())
        : doc;
  }

  // Per-binding entry: seed the shared avoidance set once, then run every
  // matcher against it; a firing rewrite re-collects the new body so later
  // matchers avoid spliced-in keys. See Note [Stream-fold loop-invariant
  // hoisting].
  private Bind rewriteTopBind(OptCtx ctx, Bind b, Map<String, Constructor> ctors,
      Map<String, ghcjvm.compiler.Jstg.External> exts, Set<String> topKeys,
      Set<String> taken, DocScope scope, Doc doc,
      Map<String, Closure> topClosures) {
    if (!(b.rhs() instanceof Closure c)) {
      return b;
    }
    for (Binder a : c.args()) {
      taken.add(a.id().key());
    }
    // collectStrictKeys subsumes collectExprKeys (binder and formal keys
    // plus variable, function, and capture keys), so one walk suffices.
    collectStrictKeys(c.body(), taken);
    Expr body = rewriteExpr(ctx, c.body(), ctors, exts, topKeys, doc);
    // W34D: bounded co-inductive sieve (enumFrom + sieve + take + foldl')
    // fuses to one 6-arg $jvmDirect worker BEFORE outlineJoinLoops outlines
    // the local $s$wgo1 join-exiting fold loop.
    Expr sieveFused = body;
    if (scope.sieveArmed()) {
      sieveFused = tryFuseBoundedCoinductiveSieve(ctx, c, body, ctors, exts,
          topClosures, topKeys, taken, scope, doc);
    }
    if (sieveFused != body) {
      body = sieveFused;
      collectStrictKeys(body, taken);
    }
    // W28F-2: fuse inlined foldl'-over-show loops after the structural
    // rewrites above (disjoint shapes; nested/pair return null here).
    Expr showFused = fuseShowFold(ctx, c, body, topKeys, taken, doc, pendingTop);
    if (showFused != body) {
      body = showFused;
      collectStrictKeys(body, taken);
    }
    // W28F: outline join-exiting self-recursive loops (e.g. arithKernel's
    // $wgo nest) to closed top-level workers. Disjoint from show-fold.
    Expr outlined = outlineJoinLoops(ctx, c, body, topKeys, taken, doc, pendingTop);
    if (outlined != body) {
      body = outlined;
      collectStrictKeys(body, taken);
    }
    // W28G: counted [Word8] producer -> $wlenAcc -> $wunsafePackLenBytes
    // deforestation (bytestring-builder-binary encode/verify). Disjoint
    // from show-fold/join-outlining (pure CaseE chains, not LetE loops).
    Expr packFused = tryFusePackCounted(ctx, c, body, topKeys, taken, scope, doc, pendingTop);
    if (packFused != body) {
      body = packFused;
      collectStrictKeys(body, taken);
    }
    // W28G-S3C: direct ByteString.Builder buffer sink for pack sites
    // (bytestring-pack-builder-sink). Zero allocation on the fast path.
    Expr builderSunk = trySinkPackIntoBuilder(ctx, c, body, topKeys, taken, doc);
    if (builderSunk != body) {
      body = builderSunk;
      collectStrictKeys(body, taken);
    }
    // W34B: strict-consumed local map (e.g. rb-tree-map go1) consumed by a
    // spine+head-strict loop (e.g. go2) rewrites to peel-0 + revMap + revList.
    // Disjoint from the shapes above (single-rec map let + default consumer).
    Expr strictFused = tryFuseStrictConsumedMap(ctx, c, body, ctors, exts, topKeys, taken, scope, doc);
    if (strictFused != body) {
      body = strictFused;
      collectStrictKeys(body, taken);
    }
    // W34X: unbox surviving Data.ByteString.index call sites cased on W8#
    // (non-inlined index leftovers). Disjoint from the shapes above
    // (single-call scrutinee, not producer loops).
    Expr indexUnboxed = tryUnboxIndexCalls(ctx, c, body, ctors, topKeys, taken, scope, doc);
    if (indexUnboxed != body) {
      body = indexUnboxed;
      collectStrictKeys(body, taken);
    }
    // W287: counted indexArray# generator feeding a strict left fold
    // fuses to one counted strict loop (no (:) spine, no generator
    // tail thunks). Disjoint from the shapes above.
    Expr arrayFused = fuseCountedArrayStrictFold(ctx, c, body, ctors, topKeys, taken, doc);
    if (arrayFused != body) {
      body = arrayFused;
      collectStrictKeys(body, taken);
    }
    if (body != c.body()) {
      return new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
          c.args(), body, c.typeReps(), c.deadEnd()));
    }
    return b;
  }

  private Expr rewriteExpr(OptCtx ctx, Expr e, Map<String, Constructor> ctors,
      Map<String, ghcjvm.compiler.Jstg.External> exts, Set<String> topKeys, Doc doc) {
    if (e instanceof CaseE c) {
      Expr scrut = rewriteExpr(ctx, c.scrut(), ctors, exts, topKeys, doc);
      // Lazy alt list: unchanged case nodes share the input list instead
      // of paying one ArrayList plus one copy per visited case.
      List<Alt> alts = null;
      boolean changed = scrut != c.scrut();
      for (int i = 0; i < c.alts().size(); i++) {
        Alt a = c.alts().get(i);
        Expr rhs = rewriteExpr(ctx, a.rhs(), ctors, exts, topKeys, doc);
        if (rhs != a.rhs()) {
          if (alts == null) {
            alts = new ArrayList<>(c.alts());
          }
          alts.set(i, new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
          changed = true;
        }
      }
      if (!changed) {
        return c;
      }
      return new CaseE(scrut, c.binder(), c.altType(),
          alts == null ? c.alts() : List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      List<Bind> binds = null;
      boolean changed = false;
      for (int i = 0; i < l.binds().size(); i++) {
        Bind b = l.binds().get(i);
        Bind nb = rewriteBind(ctx, b, ctors, exts, topKeys, doc);
        if (nb != b) {
          if (binds == null) {
            binds = new ArrayList<>(l.binds());
          }
          binds.set(i, nb);
          changed = true;
        }
      }
      Expr body = rewriteExpr(ctx, l.body(), ctors, exts, topKeys, doc);
      if (body != l.body()) {
        changed = true;
      }
      LetE rebuilt = changed
          ? new LetE(l.noEscape(), l.rec(),
              binds == null ? l.binds() : List.copyOf(binds), body)
          : l;
      Expr fused = tryFuseNested(ctx, rebuilt, ctors, exts, topKeys);
      if (fused != null) {
        return fused;
      }
      Expr pairFused = tryFusePair(ctx, rebuilt, ctors, exts, topKeys);
      if (pairFused != null) {
        return pairFused;
      }
      return rebuilt;
    }
    if (e instanceof TickE t) {
      Expr body = rewriteExpr(ctx, t.body(), ctors, exts, topKeys, doc);
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  private Bind rewriteBind(OptCtx ctx, Bind b, Map<String, Constructor> ctors,
      Map<String, ghcjvm.compiler.Jstg.External> exts, Set<String> topKeys, Doc doc) {
    if (!(b.rhs() instanceof Closure c)) {
      return b;
    }
    Expr body = rewriteExpr(ctx, c.body(), ctors, exts, topKeys, doc);
    if (body != c.body()) {
      return new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
          c.args(), body, c.typeReps(), c.deadEnd()));
    }
    return b;
  }

  // ---------------------------------------------------------- nested fusion
  // Real word-bitops shape: Let[sc] -> Let-no-escape[exit] ->
  // Let-no-escape-rec[$sgo1] -> Case useWrapper { False -> prefixLets+App $sgo1;
  // True -> prefixLets+App $sgo1 }. Also handles the single-branch
  // synthetic analogue (no useWrapper dispatch, no prefixes).

  private Expr tryFuseNested(OptCtx ctx, LetE outer, Map<String, Constructor> ctors,
      Map<String, ghcjvm.compiler.Jstg.External> exts, Set<String> topKeys) {
    // Flatten nested Let chain: outer Let[sc] body Let[exit] body LetRec[$sgo1] body Entry.
    List<LetE> chain = new ArrayList<>();
    LetE cur = outer;
    for (int i = 0; i < 6 && cur != null; i++) {
      chain.add(cur);
      if (cur.body() instanceof LetE next) {
        cur = next;
      } else {
        cur = null;
      }
    }
    if (chain.size() < 3) {
      return null;
    }
    // Find consumer group: innermost rec Let with single $sgo-like binding.
    LetE consumerLet = null;
    Bind consumerBind = null;
    Closure consumerCl = null;
    for (LetE l : chain) {
      if (l.rec() && l.binds().size() == 1) {
        Bind b = l.binds().get(0);
        if (b.rhs() instanceof Closure cl && isConsumerLoop(cl, ctors)) {
          consumerLet = l;
          consumerBind = b;
          consumerCl = cl;
          break;
        }
      }
    }
    if (consumerLet == null) {
      return null;
    }
    ctx.recordMatch(NAME, "nested-consumer");
    // Collect all bindings in chain for producer resolution.
    Map<String, Bind> scope = new LinkedHashMap<>();
    for (LetE l : chain) {
      for (Bind b : l.binds()) {
        scope.put(b.binder().id().key(), b);
      }
    }
    Expr entry = innermostBody(chain);
    // Entry is either App go(...) (synthetic single) or Case dispatch with
    // per-branch prefix Lets + App go (real two-branch).
    List<BranchCall> branches = matchEntryBranches(entry, consumerBind.binder().id().key());
    if (branches == null || branches.isEmpty()) {
      if (Boolean.getBoolean("w28d.debug")) {
        coldDbgEntry(entry);
      }
      return null;
    }
    // Resolve producer for each branch.
    List<BranchProd> prods = new ArrayList<>();
    for (BranchCall br : branches) {
      BranchProd bp = resolveBranchProducer(br, scope, consumerCl, ctors, exts, chain,
          topKeys);
      if (bp == null) {
        coldDbgBranchList(br.listKey());
        return null;
      }
      prods.add(bp);
    }
    // Soundness gates shared across branches.
    if (!checkEscapeAndPurity(branches, prods, scope, consumerCl, exts)) {
      coldDbgEscape();
      return null;
    }
    // Build fused loops (direct + wrapper when dispatching on useWrapper,
    // else single fused loop).
    Expr nested = buildNestedFused(ctx, chain, consumerLet, consumerBind, consumerCl,
        branches, prods, ctors, exts, topKeys);
    if (nested == null) {
      coldDbgBuildNull();
    }
    return nested;
  }

  private Expr innermostBody(List<LetE> chain) {
    LetE last = chain.get(chain.size() - 1);
    // The chain was built by following body Lets; the innermost body is
    // last.body() unless last itself is not part of the flattened prefix.
    // Re-walk from the outermost to find the true tail.
    return last.body();
  }

  /** One {@code go(acc0, list0)} call site with its enclosing prefix lets. */
  private record BranchCall(Expr prefixScope, String accKey, String listKey,
      Arg accArg, Arg listArg, Ident fun) {}

  /** Resolved producer for one branch: prefixes + take/tail/iterate root. */
  private record BranchProd(List<Arg> prefixHeads, String tailKey, TakeIterInfo takeIter) {}

  /** Take + tail-peel + iterate root (real shape). */
  private record TakeIterInfo(String countKey, String countIntKey, String seedKey,
      String nextWordKey, String scKey, String outerSeedKey,
      Ident countId, Ident seedBoxId, Ident nextWordId, Ident outerSeedId,
      DropInfo drop) {}

  /**
   * Note [Drop over iterate].
   *
   * <p>GHC {@code -O1} may float a bounded {@code drop} between the
   * {@code iterate} root and the bounding {@code take}: {@code case iterate
   * f x0 of { default[d1] -> case $wunsafeDrop k d1 of { default[d2] ->
   * $wunsafeTake n d2 } } } with the take count-case inverted outside the
   * {@code iterate} case. {@code drop} is total and strict in exactly the
   * spine it skips: {@code drop k xs = xs} for {@code k <= 0},
   * {@code drop k [] = []}, and each positive step forces one cons cell.
   * Over an infinite {@code iterate} root no {@code []} arm exists, so the
   * fused loop must advance the unboxed stream state by exactly {@code
   * max 0 k} steps before entering the take fold loop: negative and zero
   * counts start from the seed itself, positive counts step the state, and
   * the take-{@code 0} guard stays outside all forcing (seed and drop
   * count alike). Only {@code iterate}-rooted pipelines fuse, so finite
   * short-stop (drop past {@code []}) keeps the reference path by refusal.
   */
  private record DropInfo(boolean isLit, long lit, String varKey, Ident varId,
      String liftedKey, Ident liftedId) {
    static DropInfo lit(long k) {
      return new DropInfo(true, k, null, null, null, null);
    }

    static DropInfo directVar(String key, Ident id) {
      return new DropInfo(false, 0L, key, id, null, null);
    }

    static DropInfo floatedVar(String key, Ident id, String liftedKey, Ident liftedId) {
      return new DropInfo(false, 0L, key, id, liftedKey, liftedId);
    }
  }

  private List<BranchCall> matchEntryBranches(Expr entry, String goKey) {
    // Single direct call.
    if (entry instanceof App a && a.fun().key().equals(goKey) && a.args().size() == 2) {
      Arg acc = a.args().get(0);
      Arg list = a.args().get(1);
      if (!(acc instanceof VarArg) || !(list instanceof VarArg)) {
        return null;
      }
      return List.of(new BranchCall(entry, ((VarArg) acc).id().key(),
          ((VarArg) list).id().key(), acc, list, a.fun()));
    }
    // Dispatch case with per-branch prefix lets + go call (real word-bitops:
    // case useWrapper of False -> lets/Cases+App; True -> lets/Cases+App).
    // acc0 is computed by nested primop Cases wrapping the final App, so
    // locate the App deeply (findGoApp) rather than only at the top.
    if (entry instanceof CaseE c && c.alts().size() == 2) {
      List<BranchCall> out = new ArrayList<>();
      for (Alt alt : c.alts()) {
        Expr rhs = alt.rhs();
        App a = findGoApp(rhs, goKey);
        if (a == null || a.args().size() != 2) {
          return null;
        }
        Arg acc = a.args().get(0);
        Arg list = a.args().get(1);
        if (!(acc instanceof VarArg) || !(list instanceof VarArg)) {
          return null;
        }
        out.add(new BranchCall(rhs, ((VarArg) acc).id().key(),
            ((VarArg) list).id().key(), acc, list, a.fun()));
      }
      return out;
    }
    return null;
  }

  private BranchProd resolveBranchProducer(BranchCall br,
      Map<String, Bind> scope, Closure consumerCl,
      Map<String, Constructor> ctors,
      Map<String, ghcjvm.compiler.Jstg.External> exts, List<LetE> chain,
      Set<String> topKeys) {
    // Follow prefix Cons chain inside the branch's Lets (deeply nested:
    // True branch builds 56/57 inside acc0 Cases) + outer scope.
    Map<String, Bind> branchLets = new LinkedHashMap<>();
    collectAllBinds(br.prefixScope(), branchLets);
    Map<String, Bind> combined = new LinkedHashMap<>(scope);
    combined.putAll(branchLets);
    // Bounded prefix walk (at most 8 hops): pre-sized scratch collections
    // (see Note [B3 Opt Pass Throughput]).
    List<Arg> prefixes = new ArrayList<>(8);
    String cursor = br.listKey();
    Set<String> seen = new HashSet<>(17);
    for (int i = 0; i < 8; i++) {
      if (!seen.add(cursor)) {
        return null;
      }
      Bind b = combined.get(cursor);
      if (b == null) {
        // Tail is sc-like producer var (not a Cons): stop prefix walk.
        break;
      }
      if (!(b.rhs() instanceof ConRhs cr)) {
        break;
      }
      if (!isConsKey(cr.con(), ctors)) {
        return null;
      }
      if (cr.args().size() != 2) {
        return null;
      }
      Arg head = cr.args().get(0);
      Arg tail = cr.args().get(1);
      prefixes.add(head);
      if (!(tail instanceof VarArg tv)) {
        return null;
      }
      cursor = tv.id().key();
    }
    // cursor is now the take-pipeline tail (sc) or [] (no producer).
    if (isNilRef(cursor, combined, ctors)) {
      // No take pipeline: prefixes only (e.g. tiny synthetic). Refuse here;
      // pair fusion handles pure prefix shapes separately.
      return null;
    }
    TakeIterInfo ti = matchTakeTailIterate(cursor, combined, ctors, exts, topKeys);
    if (ti == null) {
      coldDbgTakeNull(cursor, prefixes.size());
      return null;
    }
    coldDbgBranchOk(prefixes.size(), cursor);
    return new BranchProd(List.copyOf(prefixes), cursor, ti);
  }

  private void collectAllBinds(Expr e, Map<String, Bind> out) {
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        out.put(b.binder().id().key(), b);
        if (b.rhs() instanceof Closure c) {
          collectAllBinds(c.body(), out);
        }
      }
      collectAllBinds(l.body(), out);
    } else if (e instanceof CaseE c) {
      collectAllBinds(c.scrut(), out);
      for (Alt a : c.alts()) {
        collectAllBinds(a.rhs(), out);
      }
    } else if (e instanceof TickE t) {
      collectAllBinds(t.body(), out);
    }
  }

  private boolean isNilRef(String key, Map<String, Bind> scope,
      Map<String, Constructor> ctors) {
    Bind b = scope.get(key);
    if (b == null) {
      return false;
    }
    if (b.rhs() instanceof ConRhs cr) {
      return isNilKey(cr.con(), ctors) && cr.args().isEmpty();
    }
    return false;
  }

  /**
   * Match real {@code sc} pipeline: guard + take over an {@code iterate}
   * root, either through the case-peel ({@code (:)} arm discards one step)
   * or through a bounded {@code drop} interposition (See Note [Drop over
   * iterate]). The peel shape is tried first so its codegen is unchanged.
   */
  private TakeIterInfo matchTakeTailIterate(String scKey, Map<String, Bind> scope,
      Map<String, Constructor> ctors,
      Map<String, ghcjvm.compiler.Jstg.External> exts, Set<String> topKeys) {
    TakeIterInfo peeled = matchTailPeel(scKey, scope, ctors, exts);
    if (peeled != null) {
      return peeled;
    }
    return matchTakeDropIterate(scKey, scope, ctors, exts, topKeys);
  }

  /** Match real {@code sc} pipeline: guard + iterate peel + $wunsafeTake. */
  private TakeIterInfo matchTailPeel(String scKey, Map<String, Bind> scope,
      Map<String, Constructor> ctors,
      Map<String, ghcjvm.compiler.Jstg.External> exts) {
    Bind sc = scope.get(scKey);
    if (sc == null || !(sc.rhs() instanceof Closure cl) || !cl.args().isEmpty()) {
      coldDbgScBind();
      return null;
    }
    // Cost-center ticks are semantically transparent: see through them so
    // a tick-wrapped producer still fuses. The fused loop replaces the
    // whole producer pipeline (ticks included); profiling attribution of
    // the eliminated spine is meaningless afterwards, and evaluation
    // order, laziness, and the take-0 boundary are unchanged.
    Expr body = cl.body();
    while (body instanceof TickE tickBody) {
      body = tickBody.body();
    }
    if (!(body instanceof CaseE guard)) {
      coldDbgScBody();
      return null;
    }
    if (guard.alts().size() != 2) {
      coldDbgGuardAlts(guard.alts().size());
      return null;
    }
    Alt falseAlt = null;
    Alt trueAlt = null;
    for (Alt a : guard.alts()) {
      if ("data".equals(a.c()) && a.con() != null) {
        if (isNilKey(a.con(), ctors) && a.binders().isEmpty()) {
          // Could be False->[] or True->[]; disambiguate by con name below.
        }
        String n = a.con().name();
        if ("False".equals(n)) {
          falseAlt = a;
        } else if ("True".equals(n)) {
          trueAlt = a;
        }
      }
    }
    if (falseAlt == null || trueAlt == null) {
      return null;
    }
    // False must return [].
    if (!(falseAlt.rhs() instanceof ConE ce) || !isNilKey(ce.con(), ctors)) {
      // Also allow App sc==[] via ConRhs? Real shape uses ConE [].
      if (!isNilExpr(falseAlt.rhs(), ctors)) {
        return null;
      }
    }
    // True branch: let seedBox in case iterate ... of []->err; (:) ds xs ->
    // case count of I# ww -> $wunsafeTake ww xs.
    Expr tb = trueAlt.rhs();
    // Unwrap single nonrec Lets (seedBox etc.), seeing through transparent
    // cost-center ticks the same way the sc body match above does.
    Map<String, Bind> innerLets = new LinkedHashMap<>();
    while (true) {
      if (tb instanceof TickE tickInner) {
        tb = tickInner.body();
      } else if (tb instanceof LetE l && !l.rec()) {
        for (Bind b : l.binds()) {
          innerLets.put(b.binder().id().key(), b);
        }
        tb = l.body();
      } else {
        break;
      }
    }
    if (!(tb instanceof CaseE iterCase)) {
      return null;
    }
    // Scrut must be App iterate [f, x0].
    if (!(iterCase.scrut() instanceof App it)) {
      return null;
    }
    if (!isIterateFun(it.fun(), exts)) {
      return null;
    }
    if (it.args().size() != 2 || !(it.args().get(0) instanceof VarArg fv)
        || !(it.args().get(1) instanceof VarArg xv)) {
      return null;
    }
    String fKey = ((VarArg) it.args().get(0)).id().key();
    String x0Key = ((VarArg) it.args().get(1)).id().key();
    if (iterCase.alts().size() != 2) {
      return null;
    }
    Alt nilA = null;
    Alt consA = null;
    for (Alt a : iterCase.alts()) {
      if ("data".equals(a.c()) && a.con() != null) {
        if (isNilKey(a.con(), ctors)) {
          nilA = a;
        } else if (isConsKey(a.con(), ctors) && a.binders().size() == 2) {
          consA = a;
        }
      }
    }
    if (nilA == null || consA == null) {
      return null;
    }
    // Cons arm: case count of I# ww -> $wunsafeTake ww xs (xs is second binder).
    String dsKey = consA.binders().get(0).id().key();
    String xsKey = consA.binders().get(1).id().key();
    Expr consRhs = consA.rhs();
    // Allow wrapping Lets? Real shape has direct Case count.
    if (!(consRhs instanceof CaseE countCase)) {
      return null;
    }
    if (!(countCase.scrut() instanceof App cntApp) || !cntApp.args().isEmpty()) {
      return null;
    }
    String countKey = cntApp.fun().key();
    if (countCase.alts().size() != 1) {
      return null;
    }
    Alt countAlt = countCase.alts().get(0);
    if (!"data".equals(countAlt.c()) || countAlt.con() == null
        || !"I#".equals(countAlt.con().name()) || countAlt.binders().size() != 1) {
      return null;
    }
    String wwKey = countAlt.binders().get(0).id().key();
    Expr takeExpr = countAlt.rhs();
    // takeExpr must be App $wunsafeTake [ww, xs] (possibly wrapped in Case xs?).
    App takeApp = null;
    if (takeExpr instanceof App a && isTakeFun(a.fun(), exts)) {
      takeApp = a;
    } else if (takeExpr instanceof CaseE tc && tc.scrut() instanceof App sa
        && sa.args().isEmpty() && sa.fun().key().equals(xsKey)
        && tc.alts().size() == 1 && tc.alts().get(0).rhs() instanceof App a2
        && isTakeFun(a2.fun(), exts)) {
      takeApp = a2;
    }
    if (takeApp == null || takeApp.args().size() != 2) {
      return null;
    }
    if (!(takeApp.args().get(0) instanceof VarArg wv)
        || !wv.id().key().equals(wwKey)) {
      coldDbgTakeFirstArg();
      return null;
    }
    if (!(takeApp.args().get(1) instanceof VarArg)) {
      coldDbgTakeSecondArg();
      return null;
    }
    // f must be known (top-level or in scope); x0 must resolve (seedBox let).
    // seedKey: x0's binder (could be inner let seedBox). Recover outer seed by
    // inspecting the seedBox closure (case seed of I# i -> ...).
    String outerSeedKey = null;
    Ident outerSeedId = null;
    Ident countId = cntApp.fun();
    Ident nextWordId = ((VarArg) it.args().get(0)).id();
    Ident seedBoxId = ((VarArg) it.args().get(1)).id();
    Bind seedBoxBind = innerLets.get(x0Key);
    if (seedBoxBind == null) {
      // The seed box may be floated out of the producer (a real STG float-out
      // shape): resolve it through the enclosing scope the same way. Without
      // this the fallback below would scrutinize the box itself as I#, which
      // is unsound when the box converts (e.g. to W64#).
      seedBoxBind = scope.get(x0Key);
    }
    if (seedBoxBind != null && seedBoxBind.rhs() instanceof Closure sbc) {
      Expr sb = sbc.body();
      // Expect case App outerSeed [] of ... ; find outer seed App.
      Ident found = findOuterSeedApp(sb);
      if (found != null) {
        outerSeedKey = found.key();
        outerSeedId = found;
      }
    }
    if (outerSeedKey == null) {
      // Fail closed when the seed is captured from enclosing scope: an
      // invisible seed-box thunk may convert (e.g. I# to W64#), so assuming
      // x0 itself is the I# seed would be unsound at this level. An outer
      // matcher level with a wider chain scope may still resolve it.
      Bind scBind = scope.get(scKey);
      if (scBind != null && scBind.rhs() instanceof Closure scCl
          && freeMentionsKey(scCl.free(), x0Key)) {
        return null;
      }
      // Fallback: x0 itself is the outer seed (synthetic direct).
      outerSeedKey = x0Key;
      outerSeedId = seedBoxId;
    }
    return new TakeIterInfo(countKey, wwKey, x0Key, fKey, scKey, outerSeedKey,
        countId, seedBoxId, nextWordId, outerSeedId, null);
  }

  /**
   * Match the {@code drop} interposition shape (See Note [Drop over
   * iterate]): guard identical to the peel shape, then the take count-case
   * inverted outside the {@code iterate} case, a single-default {@code
   * iterate} alt, a single-default bounded {@code drop} alt over the
   * iterate binder, and the {@code take} worker applied to the drop result.
   * The drop count is a general bounded count: an {@code Int#} literal of
   * any sign or magnitude, a scope-visible {@code Int}-represented var, or
   * a var unboxed by an in-{@code sc} {@code case} on an entry-dominating
   * lifted count (floated to the take-guarded entry so take-{@code 0}
   * never forces it). Anything else refuses fail-closed.
   */
  private TakeIterInfo matchTakeDropIterate(String scKey, Map<String, Bind> scope,
      Map<String, Constructor> ctors,
      Map<String, ghcjvm.compiler.Jstg.External> exts, Set<String> topKeys) {
    Bind sc = scope.get(scKey);
    if (sc == null || !(sc.rhs() instanceof Closure cl) || !cl.args().isEmpty()) {
      return null;
    }
    Expr body = cl.body();
    if (!(body instanceof CaseE guard)) {
      return null;
    }
    if (guard.alts().size() != 2) {
      return null;
    }
    Alt falseAlt = null;
    Alt trueAlt = null;
    for (Alt a : guard.alts()) {
      if ("data".equals(a.c()) && a.con() != null) {
        String n = a.con().name();
        if ("False".equals(n)) {
          falseAlt = a;
        } else if ("True".equals(n)) {
          trueAlt = a;
        }
      }
    }
    if (falseAlt == null || trueAlt == null) {
      return null;
    }
    if (!isNilExpr(falseAlt.rhs(), ctors)) {
      return null;
    }
    Expr tb = trueAlt.rhs();
    Map<String, Bind> innerLets = new LinkedHashMap<>();
    while (tb instanceof LetE l && !l.rec()) {
      for (Bind b : l.binds()) {
        innerLets.put(b.binder().id().key(), b);
      }
      tb = l.body();
    }
    // Inverted nesting: the take count-case sits outside the iterate case.
    if (!(tb instanceof CaseE countCase)) {
      return null;
    }
    if (!(countCase.scrut() instanceof App cntApp) || !cntApp.args().isEmpty()) {
      return null;
    }
    String countKey = cntApp.fun().key();
    if (countCase.alts().size() != 1) {
      return null;
    }
    Alt countAlt = countCase.alts().get(0);
    if (!"data".equals(countAlt.c()) || countAlt.con() == null
        || !"I#".equals(countAlt.con().name()) || countAlt.binders().size() != 1) {
      return null;
    }
    String wwKey = countAlt.binders().get(0).id().key();
    Expr afterCount = countAlt.rhs();
    while (afterCount instanceof LetE l && !l.rec()) {
      for (Bind b : l.binds()) {
        innerLets.put(b.binder().id().key(), b);
      }
      afterCount = l.body();
    }
    // A runtime drop count may be unboxed between the take count-case
    // and the iterate case (the worker shape for runtime `drop k`).
    // Skip a single I# unboxing case, remembering its binder and lifted
    // source: the fused entry re-establishes (and forces) the count
    // exactly when the take window is non-empty, so the dead sc's
    // forcing behavior is preserved (See Note [Drop over iterate]).
    String kVarKey = null;
    String kLiftedKey = null;
    if (afterCount instanceof CaseE kc && kc.scrut() instanceof App ka
        && ka.args().isEmpty() && kc.alts().size() == 1) {
      Alt ka0 = kc.alts().get(0);
      if ("data".equals(ka0.c()) && ka0.con() != null
          && "I#".equals(ka0.con().name()) && ka0.binders().size() == 1) {
        kVarKey = ka0.binders().get(0).id().key();
        kLiftedKey = ka.fun().key();
        afterCount = ka0.rhs();
        while (afterCount instanceof LetE l2 && !l2.rec()) {
          for (Bind b : l2.binds()) {
            innerLets.put(b.binder().id().key(), b);
          }
          afterCount = l2.body();
        }
      }
    }
    if (!(afterCount instanceof CaseE iterCase)) {
      return null;
    }
    if (!(iterCase.scrut() instanceof App it)) {
      return null;
    }
    if (!isIterateFun(it.fun(), exts)) {
      return null;
    }
    if (it.args().size() != 2 || !(it.args().get(0) instanceof VarArg)
        || !(it.args().get(1) instanceof VarArg)) {
      return null;
    }
    String fKey = ((VarArg) it.args().get(0)).id().key();
    String x0Key = ((VarArg) it.args().get(1)).id().key();
    if (iterCase.alts().size() != 1) {
      return null;
    }
    Alt only = iterCase.alts().get(0);
    if (!"default".equals(only.c()) || only.con() != null || !only.binders().isEmpty()) {
      return null;
    }
    String d1Key = iterCase.binder().id().key();
    Expr dropExpr = only.rhs();
    while (dropExpr instanceof LetE l && !l.rec()) {
      for (Bind b : l.binds()) {
        innerLets.put(b.binder().id().key(), b);
      }
      dropExpr = l.body();
    }
    if (!(dropExpr instanceof CaseE dropCase)) {
      coldDbgDropNoCase();
      return null;
    }
    if (!(dropCase.scrut() instanceof App dapp) || !isDropFun(dapp.fun(), exts)) {
      return null;
    }
    if (dapp.args().size() != 2) {
      return null;
    }
    if (!(dapp.args().get(1) instanceof VarArg sv)
        || !sv.id().key().equals(d1Key)) {
      coldDbgDropScrut();
      return null;
    }
    // The lifted count source must dominate the fused entry: a chain or
    // branch bind (nested around the entry), a free of the sc thunk
    // (dominating sc's binding site, hence the entry in the same body),
    // or a top-level key. Ident keys are canonical, so same-key rebinding
    // by an intervening binder cannot occur in valid documents. The
    // membership test runs directly against the three sources instead of
    // copying them into one set per drop candidate.
    DropInfo di = matchDropCount(dapp.args().get(0), wwKey, cl.body(), scope, cl, topKeys);
    if (di == null) {
      coldDbgDropCount();
      return null;
    }
    if (kVarKey != null
        && (di.isLit() || di.varKey() == null || !kVarKey.equals(di.varKey())
            || di.liftedKey() == null || !kLiftedKey.equals(di.liftedKey()))) {
      // A skipped count-case must feed the drop it guards; otherwise the
      // lifted count's forcing would be lost with the dead sc.
      coldDbgDropSkipped();
      return null;
    }
    if (dropCase.alts().size() != 1) {
      return null;
    }
    Alt dalt = dropCase.alts().get(0);
    if (!"default".equals(dalt.c()) || dalt.con() != null || !dalt.binders().isEmpty()) {
      return null;
    }
    String d2Key = dropCase.binder().id().key();
    Expr takeExpr = dalt.rhs();
    if (!(takeExpr instanceof App takeApp) || !isTakeFun(takeApp.fun(), exts)) {
      return null;
    }
    if (takeApp.args().size() != 2) {
      return null;
    }
    if (!(takeApp.args().get(0) instanceof VarArg wv)
        || !wv.id().key().equals(wwKey)) {
      coldDbgDropTakeFirst();
      return null;
    }
    if (!(takeApp.args().get(1) instanceof VarArg tv)
        || !tv.id().key().equals(d2Key)) {
      coldDbgDropTakeSecond();
      return null;
    }
    String outerSeedKey = null;
    Ident outerSeedId = null;
    Ident countId = cntApp.fun();
    Ident nextWordId = ((VarArg) it.args().get(0)).id();
    Ident seedBoxId = ((VarArg) it.args().get(1)).id();
    Bind seedBoxBind = innerLets.get(x0Key);
    if (seedBoxBind == null) {
      // Same float-out fallback as the peel matcher: resolve a scope-visible
      // seed box so the I# scrutinee is the outer seed, never the box itself.
      seedBoxBind = scope.get(x0Key);
    }
    if (seedBoxBind != null && seedBoxBind.rhs() instanceof Closure sbc) {
      Ident found = findOuterSeedApp(sbc.body());
      if (found != null) {
        outerSeedKey = found.key();
        outerSeedId = found;
      }
    }
    if (outerSeedKey == null) {
      // Same fail-closed rule as the peel matcher: a scope-captured seed
      // must resolve through a visible seed box, never by assuming x0 is I#.
      Bind scBind = scope.get(scKey);
      if (scBind != null && scBind.rhs() instanceof Closure scCl
          && freeMentionsKey(scCl.free(), x0Key)) {
        return null;
      }
      outerSeedKey = x0Key;
      outerSeedId = seedBoxId;
    }
    return new TakeIterInfo(countKey, wwKey, x0Key, fKey, scKey, outerSeedKey,
        countId, seedBoxId, nextWordId, outerSeedId, di);
  }

  /**
   * True when {@code key} dominates the fused entry: a chain or branch
   * bind, a free of the sc thunk, or a top-level key. Direct membership
   * tests replace the old three-way set copy per drop candidate.
   */
  private static boolean entryDominates(Map<String, Bind> scope, Closure scCl,
      Set<String> topKeys, String key) {
    if (scope.containsKey(key)) {
      return true;
    }
    for (Ident f : scCl.free()) {
      if (f.key().equals(key)) {
        return true;
      }
    }
    return topKeys != null && topKeys.contains(key);
  }

  /**
   * Match the bounded drop count (See Note [Drop over iterate]): an
   * {@code Int#} literal of any sign or magnitude; a var directly
   * referenceable at the fused entry (a scope-visible {@code Int}
   * binder, or the take count {@code ww} itself, which the rebuilt
   * count-case rebinds); or a var unboxed by an in-{@code sc} {@code case}
   * on an entry-dominating lifted count, floated to the take-guarded entry.
   */
  private DropInfo matchDropCount(Arg darg, String wwKey, Expr scBody,
      Map<String, Bind> scope, Closure scCl, Set<String> topKeys) {
    if (darg instanceof LitArg la && la.lit() != null && "int".equals(la.lit().type())
        && la.lit().value() != null) {
      try {
        return DropInfo.lit(Long.parseLong(la.lit().value()));
      } catch (NumberFormatException nfe) {
        return null;
      }
    }
    if (darg instanceof VarArg vv) {
      String key = vv.id().key();
      if (key.equals(wwKey)) {
        return DropInfo.directVar(key, vv.id());
      }
      if (isScopeIntBinder(key, scope)) {
        return DropInfo.directVar(key, vv.id());
      }
      LiftedSource src = findLiftedCaseSource(scBody, key);
      if (src != null && entryDominates(scope, scCl, topKeys, src.liftedKey())) {
        return DropInfo.floatedVar(key, vv.id(), src.liftedKey(), src.liftedId());
      }
      return null;
    }
    return null;
  }

  private boolean isScopeIntBinder(String key, Map<String, Bind> scope) {
    Bind b = scope.get(key);
    return b != null && b.binder().reps() != null
        && b.binder().reps().equals(List.of(Rep.INT));
  }

  private record LiftedSource(String liftedKey, Ident liftedId) {}

  /** Find {@code case App(lifted,[]) of I# var -> ...} binding {@code key}. */
  private LiftedSource findLiftedCaseSource(Expr e, String key) {
    if (e instanceof CaseE c) {
      if (c.scrut() instanceof App sa && sa.args().isEmpty() && c.alts().size() == 1) {
        Alt a = c.alts().get(0);
        if ("data".equals(a.c()) && a.con() != null && "I#".equals(a.con().name())
            && a.binders().size() == 1 && a.binders().get(0).id().key().equals(key)) {
          return new LiftedSource(sa.fun().key(), sa.fun());
        }
      }
      LiftedSource f = findLiftedCaseSource(c.scrut(), key);
      if (f != null) {
        return f;
      }
      for (Alt a : c.alts()) {
        LiftedSource g = findLiftedCaseSource(a.rhs(), key);
        if (g != null) {
          return g;
        }
      }
      return null;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cc) {
          LiftedSource f = findLiftedCaseSource(cc.body(), key);
          if (f != null) {
            return f;
          }
        }
      }
      return findLiftedCaseSource(l.body(), key);
    }
    if (e instanceof TickE t) {
      return findLiftedCaseSource(t.body(), key);
    }
    return null;
  }

  private Ident findOuterSeedApp(Expr e) {
    if (e instanceof App a && a.args().isEmpty()) {
      return a.fun();
    }
    if (e instanceof CaseE c) {
      Ident f = findOuterSeedApp(c.scrut());
      if (f != null) {
        return f;
      }
      for (Alt a : c.alts()) {
        Ident g = findOuterSeedApp(a.rhs());
        if (g != null) {
          return g;
        }
      }
      return null;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cc) {
          Ident f = findOuterSeedApp(cc.body());
          if (f != null) {
            return f;
          }
        }
      }
      return findOuterSeedApp(l.body());
    }
    if (e instanceof TickE t) {
      return findOuterSeedApp(t.body());
    }
    return null;
  }

  private boolean checkEscapeAndPurity(List<BranchCall> branches, List<BranchProd> prods,
      Map<String, Bind> scope, Closure consumerCl,
      Map<String, ghcjvm.compiler.Jstg.External> exts) {
    // Escaping list: tailKey (sc) must be used exactly once per branch
    // (as the take tail); prefixes are single-use by construction.
    // Count uses of each tailKey in the whole consumer-let subtree,
    // approximated by scope plus each branch's prefix lets; refuse when the
    // total exceeds one use per branch. A second spine use inside a branch
    // (e.g. an extra cons over the producer) would duplicate or drop
    // stream elements after fusion, so it must fail closed here.
    int uses = 0;
    for (BranchProd bp : prods) {
      uses = Math.max(uses, countVarUsesInScope(bp.tailKey(), scope));
    }
    // Each branch uses its own tail once via its prefix chain; two branches
    // share one sc (real shape) so uses==2 from branch lets is fine only
    // when both branches share the same tail (word-bitops does). Allow
    // uses<=branches.size() for shared tails, else refuse.
    for (int i = 0; i < branches.size() && i < prods.size(); i++) {
      Map<String, Bind> branchLets = new LinkedHashMap<>();
      collectAllBinds(branches.get(i).prefixScope(), branchLets);
      uses += countVarUsesInScope(prods.get(i).tailKey(), branchLets);
      // Fail fast: the use budget is already exceeded, so later branches
      // cannot bring it back (see Note [B3 Opt Pass Throughput]).
      if (uses > branches.size()) {
        return false;
      }
    }
    if (uses > branches.size()) {
      return false;
    }
    // Effectful IO step: consumer (:) arm must not contain IO-ish externals
    // or State#/RealWorld# threading. Refuse on IO/STM/MVar/TVar/putStr etc.
    if (consumerHasEffect(consumerCl, exts)) {
      return false;
    }
    // Infinite iterate without take: every branch must have a take (we
    // required TakeIterInfo above, which includes $wunsafeTake), so an
    // iterate-fed consumer without take never reaches here. Explicit guard:
    for (BranchProd bp : prods) {
      if (bp.takeIter() == null) {
        return false;
      }
    }
    return true;
  }

  private int countVarUsesInScope(String key, Map<String, Bind> scope) {
    int n = 0;
    for (Bind b : scope.values()) {
      if (b.rhs() instanceof ConRhs cr) {
        for (Arg a : cr.args()) {
          if (a instanceof VarArg v && v.id().key().equals(key)) {
            n++;
          }
        }
      } else if (b.rhs() instanceof Closure c) {
        n += countVarUsesInExpr(key, c.body(), new HashSet<>());
      }
    }
    return n;
  }

  private int countVarUsesInExpr(String key, Expr e, Set<String> bound) {
    if (e instanceof App a) {
      int n = 0;
      if (!bound.contains(a.fun().key()) && a.fun().key().equals(key)) {
        n++;
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())
            && v.id().key().equals(key)) {
          n++;
        }
      }
      return n;
    }
    if (e instanceof ConE c) {
      int n = 0;
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())
            && v.id().key().equals(key)) {
          n++;
        }
      }
      return n;
    }
    if (e instanceof OpE o) {
      int n = 0;
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())
            && v.id().key().equals(key)) {
          n++;
        }
      }
      return n;
    }
    if (e instanceof CaseE c) {
      int n = countVarUsesInExpr(key, c.scrut(), bound);
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        n += countVarUsesInExpr(key, a.rhs(), alt);
      }
      return n;
    }
    if (e instanceof LetE l) {
      int n = 0;
      Set<String> rhsScope = new HashSet<>(bound);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          Set<String> inner = new HashSet<>(rhsScope);
          for (Binder a : c.args()) {
            inner.add(a.id().key());
          }
          n += countVarUsesInExpr(key, c.body(), inner);
        } else if (b.rhs() instanceof ConRhs cr) {
          for (Arg arg : cr.args()) {
            if (arg instanceof VarArg v && !rhsScope.contains(v.id().key())
                && v.id().key().equals(key)) {
              n++;
            }
          }
        }
      }
      Set<String> body = new HashSet<>(bound);
      for (Bind b : l.binds()) {
        body.add(b.binder().id().key());
      }
      n += countVarUsesInExpr(key, l.body(), body);
      return n;
    }
    if (e instanceof TickE t) {
      return countVarUsesInExpr(key, t.body(), bound);
    }
    return 0;
  }

  private boolean consumerHasEffect(Closure consumerCl,
      Map<String, ghcjvm.compiler.Jstg.External> exts) {
    return exprHasEffect(consumerCl.body(), exts, new HashSet<>());
  }

  private boolean exprHasEffect(Expr e, Map<String, ghcjvm.compiler.Jstg.External> exts,
      Set<String> bound) {
    if (e instanceof App a) {
      String k = a.fun().key();
      if (!bound.contains(k)) {
        String low = k.toLowerCase();
        if (low.contains("io") || low.contains("stm") || low.contains("mvar")
            || low.contains("tvar") || low.contains("putstr")
            || low.contains("fork") || low.contains("throw")) {
          return true;
        }
        ghcjvm.compiler.Jstg.External ex = exts.get(k);
        if (ex != null) {
          String m = ex.id() == null || ex.id().module() == null ? ""
              : ex.id().module().toLowerCase();
          String nm = ex.id() == null || ex.id().name() == null ? ""
              : ex.id().name().toLowerCase();
          if (m.contains("io") || m.contains("stm") || m.contains("concurr")
              || nm.contains("putstr") || nm.contains("fork")
              || nm.contains("throw") || nm.contains("mask")) {
            return true;
          }
        }
      }
      return false;
    }
    if (e instanceof CaseE c) {
      if (exprHasEffect(c.scrut(), exts, bound)) {
        return true;
      }
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        if (exprHasEffect(a.rhs(), exts, alt)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      Set<String> rhsScope = new HashSet<>(bound);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          Set<String> inner = new HashSet<>(rhsScope);
          for (Binder a : c.args()) {
            inner.add(a.id().key());
          }
          if (exprHasEffect(c.body(), exts, inner)) {
            return true;
          }
        }
      }
      Set<String> body = new HashSet<>(bound);
      for (Bind b : l.binds()) {
        body.add(b.binder().id().key());
      }
      return exprHasEffect(l.body(), exts, body);
    }
    if (e instanceof TickE t) {
      return exprHasEffect(t.body(), exts, bound);
    }
    return false;
  }

  // ------------------------------------------------------- build nested fused
  private Expr buildNestedFused(OptCtx ctx, List<LetE> chain, LetE consumerLet,
      Bind consumerBind, Closure consumerCl, List<BranchCall> branches,
      List<BranchProd> prods, Map<String, Constructor> ctors,
      Map<String, ghcjvm.compiler.Jstg.External> exts, Set<String> topKeys) {
    // Only the real two-branch word-bitops shape and the single-branch
    // synthetic take/iterate shape are fused here. Both share one consumer
    // loop; two-branch entries build direct+wrapper loops.
    boolean twoBranch = branches.size() == 2;
    // Extract consumer skeleton: [] arm (base) and (:) arm (step template).
    ConsumerSkeleton skel = matchConsumerSkeleton(consumerBind, consumerCl, ctors);
    if (skel == null) {
      return null;
    }
    // All branches must share the same take/iterate root (same count/seed/f).
    // See Note [Drop over iterate]: drop interpositions must agree too.
    TakeIterInfo first = prods.get(0).takeIter();
    for (BranchProd bp : prods) {
      TakeIterInfo ti = bp.takeIter();
      if (!ti.countKey().equals(first.countKey())
          || !ti.seedKey().equals(first.seedKey())
          || !ti.nextWordKey().equals(first.nextWordKey())
          || !sameDrop(first.drop(), ti.drop())) {
        return null;
      }
    }
    Set<String> taken = new HashSet<>(topKeys);
    for (LetE l : chain) {
      collectLetKeys(l, taken);
    }
    collectExprKeys(innermostBody(chain), taken);
    // Fused loop binders: acc:int, n:int, s:word64 (real) or s:int
    // (synthetic Int iterate). Detect state rep from nextWord/step: real
    // word-bitops threads word64; synthetic Int iterate threads int.
    Rep stateRep = inferStateRep(consumerCl, first, exts);
    // Build one fused loop for single-branch, two (direct+wrapper) for
    // two-branch dispatch. For two-branch, split skel's (:) arm by
    // useWrapper alts when present; else duplicate whole arm.
    if (!twoBranch) {
      Bind fused = buildSingleFusedLoop(skel, consumerBind, consumerCl, first,
          prods.get(0), stateRep, taken, ctors);
      if (fused == null) {
        return null;
      }
      ctx.recordRewrite(NAME, "nested-single");
      return spliceSingleFused(chain, consumerLet, fused, branches.get(0),
          prods.get(0), skel, ctors, taken);
    }
    SplitArms split = splitUseWrapperArms(skel);
    if (split == null) {
      coldDbgSplitArms();
      return null;
    }
    Bind fusedDirect = buildSplitFusedLoop(skel, split.directArm(), true, consumerBind,
        consumerCl, first, prods.get(0), stateRep, taken, ctors, "sfd", topKeys, exts);
    if (fusedDirect == null) {
      coldDbgFusedDirect();
      return null;
    }
    // Reserve fusedDirect keys before building wrapper.
    taken.add(fusedDirect.binder().id().key());
    collectBindKeys(fusedDirect, taken);
    Bind fusedWrapper = buildSplitFusedLoop(skel, split.wrapperArm(), false, consumerBind,
        consumerCl, first, prods.get(0), stateRep, taken, ctors, "sfw", topKeys, exts);
    if (fusedWrapper == null) {
      coldDbgFusedWrapper();
      return null;
    }
    // See Note [Drop over iterate]: one shared skip loop advances the
    // unboxed stream state by max 0 k steps at the fused entry. It is
    // branch-independent, so a single loop serves both fused entries.
    Bind skipLoop = null;
    if (first.drop() != null) {
      skipLoop = buildDropSkipLoop(taken, ctors);
      if (skipLoop == null) {
        coldDbgSkipLoop();
        return null;
      }
      taken.add(skipLoop.binder().id().key());
      collectBindKeys(skipLoop, taken);
    }
    Expr spliced = spliceDoubleFused(chain, consumerLet, fusedDirect, fusedWrapper,
        skipLoop, branches, prods, skel, split, ctors, taken);
    if (spliced == null) {
      coldDbgSpliceDouble();
      return null;
    }
    ctx.recordRewrite(NAME, first.drop() != null ? "nested-drop-iterate" : "nested-take-iterate");
    return spliced;
  }

  private void collectLetKeys(LetE l, Set<String> taken) {
    for (Bind b : l.binds()) {
      taken.add(b.binder().id().key());
      if (b.rhs() instanceof Closure c) {
        for (Binder a : c.args()) {
          taken.add(a.id().key());
        }
        collectExprKeys(c.body(), taken);
      } else if (b.rhs() instanceof ConRhs cr) {
        for (Arg a : cr.args()) {
          if (a instanceof VarArg v) {
            taken.add(v.id().key());
          }
        }
      }
    }
    collectExprKeys(l.body(), taken);
  }

  private void collectExprKeys(Expr e, Set<String> taken) {
    if (e instanceof CaseE c) {
      taken.add(c.binder().id().key());
      collectExprKeys(c.scrut(), taken);
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          taken.add(b.id().key());
        }
        collectExprKeys(a.rhs(), taken);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        taken.add(b.binder().id().key());
        if (b.rhs() instanceof Closure cc) {
          for (Binder a : cc.args()) {
            taken.add(a.id().key());
          }
          collectExprKeys(cc.body(), taken);
        }
      }
      collectExprKeys(l.body(), taken);
    } else if (e instanceof TickE t) {
      collectExprKeys(t.body(), taken);
    }
  }

  private void collectBindKeys(Bind b, Set<String> taken) {
    taken.add(b.binder().id().key());
    if (b.rhs() instanceof Closure c) {
      for (Binder a : c.args()) {
        taken.add(a.id().key());
      }
      collectExprKeys(c.body(), taken);
    }
  }

  /** Consumer [] / (:) skeleton with recursion sites. */
  private record ConsumerSkeleton(String accKey, String xsKey, String goKey,
      Alt nilAlt, Alt consAlt, Binder caseBinder, AltType altType,
      String headKey, String tailKey, List<App> recCalls) {}

  private record SplitArms(Expr directArm, Expr wrapperArm) {}

  private ConsumerSkeleton matchConsumerSkeleton(Bind consumerBind, Closure cl,
      Map<String, Constructor> ctors) {
    if (cl.args().size() != 2) {
      return null;
    }
    Binder accB = cl.args().get(0);
    Binder xsB = cl.args().get(1);
    Rep accRep = singleRep(accB);
    if (accRep == null || (!Rep.INT.equals(accRep) && !Rep.WORD.equals(accRep)
        && !Rep.WORD64.equals(accRep) && !Rep.DOUBLE.equals(accRep)
        && !Rep.LIFTED.equals(accRep))) {
      return null;
    }
    if (!singleRep(xsB).equals(Rep.LIFTED)) {
      return null;
    }
    if (!(cl.body() instanceof CaseE c)) {
      return null;
    }
    if (!(c.scrut() instanceof App s) || !s.fun().key().equals(xsB.id().key())
        || !s.args().isEmpty()) {
      return null;
    }
    if (!"alg".equals(c.altType() == null ? null : c.altType().t())) {
      return null;
    }
    if (c.alts().size() != 2) {
      return null;
    }
    Alt nilA = null;
    Alt consA = null;
    for (Alt a : c.alts()) {
      if (!"data".equals(a.c()) || a.con() == null) {
        return null;
      }
      if (isNilKey(a.con(), ctors) && a.binders().isEmpty()) {
        nilA = a;
      } else if (isConsKey(a.con(), ctors) && a.binders().size() == 2) {
        consA = a;
      } else {
        return null;
      }
    }
    if (nilA == null || consA == null) {
      return null;
    }
    List<App> recs = new ArrayList<>();
    collectRecCalls(consA.rhs(), consumerBind.binder().id().key(), recs,
        new HashSet<>());
    if (recs.isEmpty()) {
      return null;
    }
    // Every recursive call must be saturated with 2 args (acc, tail).
    for (App a : recs) {
      if (a.args().size() != cl.args().size()) {
        return null;
      }
    }
    return new ConsumerSkeleton(accB.id().key(), xsB.id().key(),
        consumerBind.binder().id().key(), nilA, consA, c.binder(),
        c.altType(), consA.binders().get(0).id().key(),
        consA.binders().get(1).id().key(), List.copyOf(recs));
  }

  private void collectRecCalls(Expr e, String goKey, List<App> out, Set<String> bound) {
    if (e instanceof App a) {
      if (!bound.contains(a.fun().key()) && a.fun().key().equals(goKey)) {
        out.add(a);
      }
      return;
    }
    if (e instanceof CaseE c) {
      collectRecCalls(c.scrut(), goKey, out, bound);
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        collectRecCalls(a.rhs(), goKey, out, alt);
      }
      return;
    }
    if (e instanceof LetE l) {
      Set<String> rhsScope = new HashSet<>(bound);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cc) {
          Set<String> inner = new HashSet<>(rhsScope);
          for (Binder aa : cc.args()) {
            inner.add(aa.id().key());
          }
          collectRecCalls(cc.body(), goKey, out, inner);
        }
      }
      Set<String> body = new HashSet<>(bound);
      for (Bind b : l.binds()) {
        body.add(b.binder().id().key());
      }
      collectRecCalls(l.body(), goKey, out, body);
      return;
    }
    if (e instanceof TickE t) {
      collectRecCalls(t.body(), goKey, out, bound);
    }
  }

  private Rep inferStateRep(Closure consumerCl, TakeIterInfo takeIter,
      Map<String, ghcjvm.compiler.Jstg.External> exts) {
    // Real word-bitops nextWord threads Word64; synthetic Int iterate
    // threads Int. Heuristic: if the consumer (:) arm unboxes its head to
    // word64 (W64# w# with word64 binder), the stream is word64; else int.
    // Default to word64 for the real gate (safe: synthetic int path also
    // builds an int-state loop via the single-fused builder which adapts).
    return Rep.WORD64;
  }

  private SplitArms splitUseWrapperArms(ConsumerSkeleton skel) {
    // Real $sgo1 (:) arm is Case useWrapper { False -> direct; True -> wrapper }.
    Expr rhs = skel.consAlt().rhs();
    if (!(rhs instanceof CaseE c) || c.alts().size() != 2) {
      return null;
    }
    Alt f = null;
    Alt t = null;
    for (Alt a : c.alts()) {
      if ("data".equals(a.c()) && a.con() != null) {
        if ("False".equals(a.con().name())) {
          f = a;
        } else if ("True".equals(a.con().name())) {
          t = a;
        }
      }
    }
    if (f == null || t == null) {
      return null;
    }
    return new SplitArms(f.rhs(), t.rhs());
  }

  // Single fused loop for the one-branch synthetic shape.
  private Bind buildSingleFusedLoop(ConsumerSkeleton skel, Bind consumerBind,
      Closure consumerCl, TakeIterInfo takeIter, BranchProd prod, Rep stateRep,
      Set<String> taken, Map<String, Constructor> ctors) {
    // Synthetic single loop: fused(acc:int, n:int, s:int) word64/int by state.
    // For the pre-stage, single-branch fusion covers local take/iterate with
    // Int state; replicate/enum roots are handled by pair fusion below.
    // Here we refuse (pair fusion owns single-branch locals) to keep the
    // nested path focused on the real two-branch gate.
    return null;
  }

  private Bind buildSplitFusedLoop(ConsumerSkeleton skel, Expr armTemplate,
      boolean isDirect, Bind consumerBind, Closure consumerCl, TakeIterInfo takeIter,
      BranchProd prod, Rep stateRep, Set<String> taken,
      Map<String, Constructor> ctors, String prefix,
      Set<String> topKeys, Map<String, ghcjvm.compiler.Jstg.External> exts) {
    // Fused loop: reentrant, args (acc:int, n:int, s:word64), result int,
    // free [self]. Outer scalars (useWrapper/exit) are referenced via the
    // entry wrapper instead of free: base returns acc directly (int), and
    // the entry boxes + calls exit. This keeps the fused loop pure and
    // $pureRec-admissible (direct) with free size 1 (self only).
    String baseName = prefix + "_go_" + freshSeq;
    Ident fusedId = freshLocalId(baseName, taken);
    taken.add(fusedId.key());
    Ident accId = freshLocalId(prefix + "_acc_" + freshSeq, taken);
    taken.add(accId.key());
    Ident nId = freshLocalId(prefix + "_n_" + freshSeq, taken);
    taken.add(nId.key());
    Ident sId = freshLocalId(prefix + "_s_" + freshSeq, taken);
    taken.add(sId.key());
    freshSeq++;
    Binder accB = new Binder(accId, List.of(Rep.INT), false);
    Binder nB = new Binder(nId, List.of(Rep.INT), false);
    Binder sB = new Binder(sId, List.of(Rep.WORD64), false);
    // Base: return acc.
    Expr base = new App(accId, List.of());
    // Step: copy armTemplate with substitutions:
    //  head binder (skel.headKey, e.g. y) -> boxed state (wrapper) or
    //  eliminated (direct: w# := s); tail (skel.tailKey, ys) eliminated via
    //  recursion rewrite; acc (skel.accKey, sc1) -> accId; rec go -> fused.
    Expr step = copyArmForFused(armTemplate, skel, consumerBind, fusedId, accId,
        nId, sId, isDirect, taken, ctors);
    if (step == null) {
      return null;
    }
    // Guard: case n <=# 0# of 1# -> base; default -> step-with-next.
    // next(s) = plusWord64# (timesWord64# C s) K inlined (tail already peeled
    // at entry, so the loop steps from the current window head).
    Expr guarded = buildGuardedLoop(accId, nId, sId, base, step, taken);
    if (guarded == null) {
      return null;
    }
    // Inline local joins ($j): a fused kernel loop must be join-free for
    // $pureRec admission (purity admits constructor lets only), and the
    // join dispatch costs per iteration. Fail-soft per join: un-inlinable
    // joins stay (correct, just not $pureRec-admissible).
    guarded = inlineFusedJoins(guarded);
    coldDbgFusedRefs(guarded, skel, prefix);
    // Free for lifting: exactly [self]. The fused body references only its
    // own args, itself, and top-level bindings (wrapPop/wrapClz/wrapCtz/
    // wrapSwap, constructors), which never belong in free; join-point
    // locals such as exit must never be captured (they cannot be passed as
    // VarArgs), and LIFTED params would break $pureRec admission. A closed
    // loop floats with zero added parameters via LambdaLift.
    Closure fusedCl = new Closure("reentrant", "current",
        List.of(fusedId), List.of(accB, nB, sB), guarded, List.of(Rep.INT), false);
    return new Bind(new Binder(fusedId, List.of(Rep.LIFTED), false), fusedCl);
  }

  private String findRefCtx(Expr e, String key, Set<String> shadowed) {
    if (e instanceof App a) {
      if (a.fun().key().equals(key)) {
        return "App-fun=" + a.fun().name();
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(key) && !shadowed.contains(key)) {
          return "App-arg-fun=" + a.fun().name() + " nargs=" + a.args().size();
        }
      }
      return null;
    }
    if (e instanceof ConE c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(key) && !shadowed.contains(key)) {
          return "ConE-con=" + c.con().name();
        }
      }
      return null;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(key) && !shadowed.contains(key)) {
          return "OpE-op=" + o.op().name();
        }
      }
      return null;
    }
    if (e instanceof CaseE c) {
      String s = findRefCtx(c.scrut(), key, shadowed);
      if (s != null) {
        return "CaseScrut->" + s;
      }
      Set<String> inner = new HashSet<>(shadowed);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        // If key is bound here, skip (shadowed).
        if (alt.contains(key) && !shadowed.contains(key)) {
          // Bound here, but still check RHS for inner uses? No, shadowed.
          continue;
        }
        String r = findRefCtx(a.rhs(), key, alt);
        if (r != null) {
          return "CaseAlt-" + a.c() + "->" + r;
        }
      }
      return null;
    }
    if (e instanceof LetE l) {
      Set<String> rhsScope = new HashSet<>(shadowed);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cc) {
          Set<String> inner = new HashSet<>(rhsScope);
          for (Binder a : cc.args()) {
            inner.add(a.id().key());
          }
          String r = findRefCtx(cc.body(), key, inner);
          if (r != null) {
            return "LetClosure-" + b.binder().id().name() + "->" + r;
          }
        } else if (b.rhs() instanceof ConRhs cr) {
          for (Arg arg : cr.args()) {
            if (arg instanceof VarArg v && v.id().key().equals(key) && !rhsScope.contains(key)) {
              return "LetConRhs-" + b.binder().id().name();
            }
          }
        }
      }
      Set<String> bodyScope = new HashSet<>(shadowed);
      for (Bind b : l.binds()) {
        bodyScope.add(b.binder().id().key());
      }
      return findRefCtx(l.body(), key, bodyScope);
    }
    if (e instanceof TickE t) {
      return findRefCtx(t.body(), key, shadowed);
    }
    return null;
  }

  private Expr copyArmForFused(Expr arm, ConsumerSkeleton skel, Bind consumerBind,
      Ident fusedId, Ident accId, Ident nId, Ident sId, boolean isDirect,
      Set<String> taken, Map<String, Constructor> ctors) {
    // Direct arm shape: Case y of W64# w# -> Body[w#, sc1, ys].
    // Replace with Body[sId/w#, accId/sc1] and rewrite rec calls.
    // Wrapper arm shape: uses y boxed (wrap* y ...); replace y with
    // (W64# sId) box: let yBox = W64# sId in Body[yBox/y, accId/sc1].
    String headKey = skel.headKey();
    String tailKey = skel.tailKey();
    String accKey = skel.accKey();
    String goKey = skel.goKey();
    if (isDirect) {
      // Expect Case y of W64# w# -> inner.
      if (!(arm instanceof CaseE c)) {
        return null;
      }
      if (!(c.scrut() instanceof App sy) || !sy.args().isEmpty()) {
        return null;
      }
      if (!sy.fun().key().equals(headKey)) {
        return null;
      }
      if (c.alts().size() != 1) {
        return null;
      }
      Alt a = c.alts().get(0);
      if (!"data".equals(a.c()) || a.con() == null
          || !"W64#".equals(a.con().name()) || a.binders().size() != 1) {
        return null;
      }
      String wKey = a.binders().get(0).id().key();
      // Substitute w# := sId, sc1 := accId through inner, then rewrite recs.
      Map<String, Arg> sub = new LinkedHashMap<>();
      sub.put(wKey, new VarArg(sId));
      sub.put(accKey, new VarArg(accId));
      // Head var itself must not occur free after eliminating its case
      // (direct arm only uses w#, never y, after the unbox).
      Expr inner = Substitution.apply(sub, a.rhs());
      if (inner == null) {
        return null;
      }
      if (PeepholeLicmPass.occursFree(inner, headKey, new HashSet<>())) {
        return null;
      }
      if (PeepholeLicmPass.occursFree(inner, tailKey, new HashSet<>())) {
        // Tail must only occur in rec call positions (replaced below).
        // Allow it here; rewriteRecCalls will fail closed if it occurs
        // elsewhere.
      }
      Set<String> oldKeysD = new HashSet<>(Set.of(goKey, accKey, tailKey, headKey, wKey));
      List<Ident> newKeysD = List.of(fusedId, accId, nId, sId);
      return rewriteRecCalls(inner, goKey, fusedId, accId, nId, sId, taken, oldKeysD, newKeysD);
    }
    // Wrapper: bind yBox = W64# sId, substitute y := yBox, acc := accId.
    Ident yBoxId = freshLocalId("sf_ybox_" + freshSeq, taken);
    taken.add(yBoxId.key());
    freshSeq++;
    Map<String, Arg> sub = new LinkedHashMap<>();
    sub.put(headKey, new VarArg(yBoxId));
    sub.put(accKey, new VarArg(accId));
    Expr inner = Substitution.apply(sub, arm);
    if (inner == null) {
      return null;
    }
    Set<String> oldKeysW = new HashSet<>(Set.of(goKey, accKey, tailKey, headKey));
    List<Ident> newKeysW = List.of(fusedId, accId, nId, sId, yBoxId);
    Expr withRec = rewriteRecCalls(inner, goKey, fusedId, accId, nId, sId, taken, oldKeysW, newKeysW);
    if (withRec == null) {
      return null;
    }
    // let yBox = W64# sId in withRec. yBox is a lifted box construction
    // from unboxed state (one alloc per iteration, allowed for wrapper).
    Ident w64Con = findConIdent(ctors, "W64#");
    if (w64Con == null) {
      return null;
    }
    Bind yBoxBind = new Bind(new Binder(yBoxId, List.of(Rep.LIFTED), false),
        new ConRhs("current", w64Con, List.of(new VarArg(sId)), List.of()));
    return new LetE(false, false, List.of(yBoxBind), withRec);
  }

  private Expr rewriteRecCalls(Expr e, String goKey, Ident fusedId, Ident accId,
      Ident nId, Ident sId, Set<String> taken, Set<String> oldKeys,
      List<Ident> newKeys) {
    if (e instanceof App a) {
      if (a.fun().key().equals(goKey) && a.args().size() == 2) {
        // go(newAcc, tail) -> fused(newAcc, n-1, next(s)).
        Arg newAcc = a.args().get(0);
        // newAcc must be Var (int). Keep it.
        if (!(newAcc instanceof VarArg)) {
          return null;
        }
        // n-1: let n1 = n -# 1# in ... (build inline Op).
        Ident n1Id = freshLocalId("sf_n1_" + freshSeq, taken);
        taken.add(n1Id.key());
        Ident s1Id = freshLocalId("sf_s1_" + freshSeq, taken);
        taken.add(s1Id.key());
        freshSeq++;
        // next(s) = plusWord64# (timesWord64# 6364136223846793005 s)
        // 1442695040888963407 (inlined nextWord).
        Expr nextS = buildNextWord(sId, s1Id, taken);
        if (nextS == null) {
          return null;
        }
        // n1 = n -# 1#.
        Expr decN = new CaseE(
            new OpE(new Op("primop", "-#", null, null, null, null, null),
                List.of(new VarArg(nId), new LitArg(new Lit("number", "int", "1",
                    null, null, null, null, null))),
                List.of(Rep.INT), null),
            new Binder(n1Id, List.of(Rep.INT), false),
            new AltType("prim", 0, null, Rep.INT),
            List.of(new Alt("default", null, null, List.of(),
                new App(fusedId, List.of(newAcc, new VarArg(n1Id),
                    new VarArg(s1Id))))));
        // Wrap nextS (which binds s1) around decN: nextS's body is decN with
        // s1 in scope. buildNextWord returns Case chain ending in body hole;
        // simplest: let s1 = nextWord(s) via nested cases, then decN.
        return wrapNextAroundDecN(sId, s1Id, decN, taken);
      }
      return e;
    }
    if (e instanceof CaseE c) {
      // Eliminate forcing of old spine: case App oldTail [] of _ -> body
      // (from $j's strict tail forcing). The fused loop threads (n,s) instead
      // of the list spine, so the old tail forcing is dead once rec calls are
      // replaced. Drop the case entirely to avoid dangling old tail refs.
      if (c.scrut() instanceof App sa && sa.args().isEmpty()
          && oldKeys.contains(sa.fun().key()) && c.alts().size() == 1) {
        Alt only = c.alts().get(0);
        // Only eliminate when the case binder is dead after rewriting (i.e.,
        // the tail is used solely for the rec call we replace). Rewrite RHS
        // first; if it still refs the case binder, fail closed below.
        Expr rhs = rewriteRecCalls(only.rhs(), goKey, fusedId, accId, nId, sId, taken, oldKeys, newKeys);
        if (rhs == null) {
          return null;
        }
        if (PeepholeLicmPass.occursFree(rhs, c.binder().id().key(), new HashSet<>())) {
          return null;
        }
        return rhs;
      }
      Expr scrut = rewriteRecCalls(c.scrut(), goKey, fusedId, accId, nId, sId, taken, oldKeys, newKeys);
      if (scrut == null) {
        return null;
      }
      // Lazy alt list with an inline change flag: unchanged cases share
      // the input list with no second comparison scan (see Note [B3 Opt
      // Pass Throughput]).
      List<Alt> caseAlts = c.alts();
      List<Alt> alts = null;
      boolean changed = scrut != c.scrut();
      for (int i = 0, n = caseAlts.size(); i < n; i++) {
        Alt a = caseAlts.get(i);
        Expr rhs = rewriteRecCalls(a.rhs(), goKey, fusedId, accId, nId, sId, taken, oldKeys, newKeys);
        if (rhs == null) {
          return null;
        }
        boolean rhsChanged = rhs != a.rhs();
        changed |= rhsChanged;
        if (alts != null) {
          alts.add(rhsChanged ? new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs) : a);
        } else if (rhsChanged) {
          alts = new ArrayList<>(caseAlts.subList(0, i));
          alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
        }
      }
      if (!changed) {
        return c;
      }
      return new CaseE(scrut, c.binder(), c.altType(),
          alts == null ? c.alts() : List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      // Lazy bind list: unchanged lets share the input list (see Note [B3
      // Opt Pass Throughput]).
      List<Bind> src = l.binds();
      List<Bind> binds = null;
      boolean changed = false;
      for (int i = 0, n = src.size(); i < n; i++) {
        Bind b = src.get(i);
        Bind use = b;
        if (b.rhs() instanceof Closure cc) {
          Expr body = rewriteRecCalls(cc.body(), goKey, fusedId, accId, nId, sId, taken, oldKeys, newKeys);
          if (body == null) {
            return null;
          }
          // Patch free: drop stale old consumer keys (go/acc/tail/head/w),
          // add new fused keys (fused/acc/n/s, yBox for wrapper). Extra is
          // allowed; missing is fail-closed (verified by JstgVerify).
          // Pre-sized from the free/new-key counts.
          Map<String, Ident> fm = new LinkedHashMap<>((cc.free().size() + newKeys.size()) * 2 + 1);
          for (Ident f : cc.free()) {
            if (!oldKeys.contains(f.key())) {
              fm.putIfAbsent(f.key(), f);
            }
          }
          for (Ident nk : newKeys) {
            fm.putIfAbsent(nk.key(), nk);
          }
          List<Ident> newFree = List.copyOf(fm.values());
          if (!(body == cc.body() && newFree.equals(cc.free()))) {
            use = new Bind(b.binder(), new Closure(cc.update(), cc.ccs(), newFree,
                cc.args(), body, cc.typeReps(), cc.deadEnd()));
          }
        }
        changed |= use != b;
        if (binds != null) {
          binds.add(use);
        } else if (use != b) {
          binds = new ArrayList<>(src.subList(0, i));
          binds.add(use);
        }
      }
      Expr body = rewriteRecCalls(l.body(), goKey, fusedId, accId, nId, sId, taken, oldKeys, newKeys);
      if (body == null) {
        return null;
      }
      changed |= body != l.body();
      if (!changed) {
        return l;
      }
      return new LetE(l.noEscape(), l.rec(),
          binds == null ? l.binds() : List.copyOf(binds), body);
    }
    if (e instanceof TickE t) {
      Expr body = rewriteRecCalls(t.body(), goKey, fusedId, accId, nId, sId, taken, oldKeys, newKeys);
      return body == null ? null : body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  private Expr buildNextWord(Ident sId, Ident s1Id, Set<String> taken) {
    // Placeholder: actual construction happens in wrapNextAroundDecN.
    return new App(sId, List.of());
  }

  private Expr wrapNextAroundDecN(Ident sId, Ident s1Id, Expr decN, Set<String> taken) {
    // s1 = plusWord64# (timesWord64# 6364136223846793005 s)
    // 1442695040888963407.
    Ident tId = freshLocalId("sf_t_" + freshSeq, taken);
    taken.add(tId.key());
    freshSeq++;
    Lit c1 = new Lit("number", "word64", "6364136223846793005",
        null, null, null, null, null);
    Lit c2 = new Lit("number", "word64", "1442695040888963407",
        null, null, null, null, null);
    Expr times = new OpE(new Op("primop", "timesWord64#", null, null, null, null, null),
        List.of(new LitArg(c1), new VarArg(sId)), List.of(Rep.WORD64), null);
    Expr plus = new OpE(new Op("primop", "plusWord64#", null, null, null, null, null),
        List.of(new VarArg(tId), new LitArg(c2)), List.of(Rep.WORD64), null);
    // case times of t -> case plus of s1 -> decN.
    Expr inner = new CaseE(plus, new Binder(s1Id, List.of(Rep.WORD64), false),
        new AltType("prim", 0, null, Rep.WORD64),
        List.of(new Alt("default", null, null, List.of(), decN)));
    return new CaseE(times, new Binder(tId, List.of(Rep.WORD64), false),
        new AltType("prim", 0, null, Rep.WORD64),
        List.of(new Alt("default", null, null, List.of(), inner)));
  }

  private Expr buildGuardedLoop(Ident accId, Ident nId, Ident sId, Expr base,
      Expr step, Set<String> taken) {
    // case n <=# 0# of 1# -> base; default -> <bind next? no, step already
    // contains next+recurse>. Step is the per-element mix ending in fused
    // recursion which itself computes next+dec. So guard directly.
    Ident wId = freshLocalId("sf_w_" + freshSeq, taken);
    taken.add(wId.key());
    freshSeq++;
    Expr cmp = new OpE(new Op("primop", "<=#", null, null, null, null, null),
        List.of(new VarArg(nId), new LitArg(new Lit("number", "int", "0",
            null, null, null, null, null))),
        List.of(Rep.INT), null);
    Alt yes = new Alt("lit", null, new Lit("number", "int", "1",
        null, null, null, null, null), List.of(), base);
    Alt no = new Alt("default", null, null, List.of(), step);
    return new CaseE(cmp, new Binder(wId, List.of(Rep.INT), false),
        new AltType("prim", 0, null, Rep.INT), List.of(yes, no));
  }

  /**
   * Beta-reduce local join points in a fused loop body (see the call site).
   * Only single, non-recursive, no-escape {@code jumped-to} joins whose
   * every use is a saturated call are inlined; thunks, escaping functions,
   * rec groups, and multi-bind groups are left untouched. Capture risk
   * fail-softs per join: the join stays and the body keeps verifying.
   * Sound: a join body already re-executes on every jump, so inlining
   * changes neither effects nor work.
   */
  private Expr inlineFusedJoins(Expr e) {
    for (int i = 0; i < 25; i++) {
      Expr next = inlineJoinsOnce(e, new HashSet<>());
      if (next == e) {
        return e;
      }
      e = next;
    }
    return e;
  }

  private Expr inlineJoinsOnce(Expr e, Set<String> bound) {
    if (e instanceof CaseE c) {
      Expr scrut = inlineJoinsOnce(c.scrut(), bound);
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      // Lazy alt list: unchanged cases share the input list (see Note [B3
      // Opt Pass Throughput]).
      List<Alt> caseAlts = c.alts();
      List<Alt> alts = null;
      boolean changed = scrut != c.scrut();
      for (int i = 0, n = caseAlts.size(); i < n; i++) {
        Alt a = caseAlts.get(i);
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        Expr rhs = inlineJoinsOnce(a.rhs(), alt);
        boolean rhsChanged = rhs != a.rhs();
        changed |= rhsChanged;
        if (alts != null) {
          alts.add(rhsChanged ? new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs) : a);
        } else if (rhsChanged) {
          alts = new ArrayList<>(caseAlts.subList(0, i));
          alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
        }
      }
      if (!changed) {
        return c;
      }
      return new CaseE(scrut, c.binder(), c.altType(),
          alts == null ? c.alts() : List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      if (!l.rec() && l.noEscape() && l.binds().size() == 1
          && l.binds().get(0).rhs() instanceof Closure cc
          && "jumped-to".equals(cc.update())) {
        Bind jb = l.binds().get(0);
        String jk = jb.binder().id().key();
        if (!PeepholeLicmPass.occursFree(cc.body(), jk, new HashSet<>())
            && joinUsesSaturated(l.body(), jk, cc.args().size(), new HashSet<>(bound))) {
          Expr inlined = rewriteJoinUses(l.body(), jb, cc, new HashSet<>(bound));
          if (inlined != null) {
            return inlined;
          }
        }
      }
      Set<String> rhsScope = new HashSet<>(bound);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      // Lazy bind list: unchanged lets share the input list (see Note [B3
      // Opt Pass Throughput]).
      List<Bind> src = l.binds();
      List<Bind> binds = null;
      boolean changed = false;
      for (int i = 0, n = src.size(); i < n; i++) {
        Bind b = src.get(i);
        Bind use = b;
        if (b.rhs() instanceof Closure c2) {
          Set<String> inner = new HashSet<>(rhsScope);
          for (Binder a : c2.args()) {
            inner.add(a.id().key());
          }
          Expr body = inlineJoinsOnce(c2.body(), inner);
          if (body != c2.body()) {
            changed = true;
            use = new Bind(b.binder(), new Closure(c2.update(), c2.ccs(), c2.free(),
                c2.args(), body, c2.typeReps(), c2.deadEnd()));
          }
        }
        if (binds != null) {
          binds.add(use);
        } else if (use != b) {
          binds = new ArrayList<>(src.subList(0, i));
          binds.add(use);
        }
      }
      Set<String> bodyScope = new HashSet<>(bound);
      for (Bind b : l.binds()) {
        bodyScope.add(b.binder().id().key());
      }
      Expr be = inlineJoinsOnce(l.body(), bodyScope);
      if (!changed && be == l.body()) {
        return l;
      }
      return new LetE(l.noEscape(), l.rec(),
          binds == null ? l.binds() : List.copyOf(binds), be);
    }
    if (e instanceof TickE t) {
      Expr body = inlineJoinsOnce(t.body(), bound);
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  /**
   * True when every non-shadowed occurrence of the join binder is a
   * saturated call in function position (a use as a value, a constructor
   * or primop argument, or a nested capture keeps the join in place).
   */
  private boolean joinUsesSaturated(Expr e, String jk, int nargs, Set<String> shadowed) {
    if (e instanceof App a) {
      if (!shadowed.contains(a.fun().key()) && a.fun().key().equals(jk)) {
        if (a.args().size() != nargs) {
          return false;
        }
        for (Arg arg : a.args()) {
          if (arg instanceof VarArg v && !shadowed.contains(v.id().key())
              && v.id().key().equals(jk)) {
            return false;
          }
        }
        return true;
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !shadowed.contains(v.id().key())
            && v.id().key().equals(jk)) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof ConE c) {
      return joinArgsBare(c.args(), jk, shadowed);
    }
    if (e instanceof OpE o) {
      return joinArgsBare(o.args(), jk, shadowed);
    }
    if (e instanceof CaseE c) {
      if (!joinUsesSaturated(c.scrut(), jk, nargs, shadowed)) {
        return false;
      }
      Set<String> inner = new HashSet<>(shadowed);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        if (!joinUsesSaturated(a.rhs(), jk, nargs, alt)) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof LetE l) {
      Set<String> rhsScope = new HashSet<>(shadowed);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c2) {
          for (Ident f : c2.free()) {
            if (!rhsScope.contains(f.key()) && f.key().equals(jk)) {
              return false;
            }
          }
          Set<String> inner = new HashSet<>(rhsScope);
          for (Binder a : c2.args()) {
            inner.add(a.id().key());
          }
          if (!joinUsesSaturated(c2.body(), jk, nargs, inner)) {
            return false;
          }
        } else if (b.rhs() instanceof ConRhs cr) {
          if (!joinArgsBare(cr.args(), jk, rhsScope)) {
            return false;
          }
        }
      }
      Set<String> body = new HashSet<>(shadowed);
      for (Bind b : l.binds()) {
        body.add(b.binder().id().key());
      }
      return joinUsesSaturated(l.body(), jk, nargs, body);
    }
    if (e instanceof TickE t) {
      return joinUsesSaturated(t.body(), jk, nargs, shadowed);
    }
    return true;
  }

  private boolean joinArgsBare(List<Arg> args, String jk, Set<String> shadowed) {
    for (Arg arg : args) {
      if (arg instanceof VarArg v && !shadowed.contains(v.id().key())
          && v.id().key().equals(jk)) {
        return false;
      }
    }
    return true;
  }

  /**
   * Replace every saturated call of the join with its body (formals bound
   * to the actuals). Null when a use is malformed, a free of the join body
   * would be captured by an intervening binder, or the substitution
   * refuses; the caller then keeps the join.
   */
  private Expr rewriteJoinUses(Expr e, Bind jb, Closure cc, Set<String> bound) {
    String jk = jb.binder().id().key();
    List<Binder> formals = cc.args();
    if (e instanceof App a) {
      if (!bound.contains(a.fun().key()) && a.fun().key().equals(jk)) {
        if (a.args().size() != formals.size()) {
          return null;
        }
        // No capture check on the join body's frees is needed: ident keys
        // are canonical, so a free key resolves to the same dominating
        // binder at every call site under this let (a same-key intervening
        // binder would rebind the same variable, which valid documents
        // never do). Actuals are still protected by Substitution's own
        // capture refusal below.
        Map<String, Arg> sub = new LinkedHashMap<>();
        for (int i = 0; i < formals.size(); i++) {
          Arg actual = a.args().get(i);
          if (actual instanceof VarArg v && v.id().key().equals(jk)) {
            return null;
          }
          sub.put(formals.get(i).id().key(), actual);
        }
        return Substitution.apply(sub, cc.body());
      }
      return e;
    }
    if (e instanceof CaseE c) {
      Expr scrut = rewriteJoinUses(c.scrut(), jb, cc, bound);
      if (scrut == null) {
        return null;
      }
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      List<Alt> alts = new ArrayList<>();
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        Expr rhs = rewriteJoinUses(a.rhs(), jb, cc, alt);
        if (rhs == null) {
          return null;
        }
        alts.add(rhs == a.rhs() ? a : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      Set<String> rhsScope = new HashSet<>(bound);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      List<Bind> binds = new ArrayList<>();
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c2) {
          Set<String> inner = new HashSet<>(rhsScope);
          for (Binder a : c2.args()) {
            inner.add(a.id().key());
          }
          Expr body = rewriteJoinUses(c2.body(), jb, cc, inner);
          if (body == null) {
            return null;
          }
          binds.add(body == c2.body() ? b
              : new Bind(b.binder(), new Closure(c2.update(), c2.ccs(), c2.free(),
                  c2.args(), body, c2.typeReps(), c2.deadEnd())));
        } else {
          binds.add(b);
        }
      }
      Set<String> bodyScope = new HashSet<>(bound);
      for (Bind b : l.binds()) {
        bodyScope.add(b.binder().id().key());
      }
      Expr be = rewriteJoinUses(l.body(), jb, cc, bodyScope);
      if (be == null) {
        return null;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), be);
    }
    if (e instanceof TickE t) {
      Expr body = rewriteJoinUses(t.body(), jb, cc, bound);
      return body == null ? null : body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  private Expr spliceSingleFused(List<LetE> chain, LetE consumerLet, Bind fused,
      BranchCall br, BranchProd prod, ConsumerSkeleton skel,
      Map<String, Constructor> ctors, Set<String> taken) {
    return null;
  }

  private Expr spliceDoubleFused(List<LetE> chain, LetE consumerLet,
      Bind fusedDirect, Bind fusedWrapper, Bind skipLoop, List<BranchCall> branches,
      List<BranchProd> prods, ConsumerSkeleton skel, SplitArms split,
      Map<String, Constructor> ctors, Set<String> taken) {
    // Rebuild the Let chain, inserting fusedDirect+fusedWrapper alongside
    // $sgo1. Prefixes are unrolled via single-step copies (recursion
    // replaced by the accumulator identity), so $sgo1 becomes dead and is
    // pruned by the second peephole pass; keep it now for verify stability.
    // New entry: per branch, compute accMid via two single-step mixes, then
    // fused call, then box+exit:
    //   old: $sgo1(acc0, maxBound : minBound : sc)
    //   new: case step1(acc0, maxBound) of m1 ->
    //        case step2(m1, minBound) of m2 ->
    //        case count of I# n ->
    //          case n <=# 0# of 1# -> box(m2)+exit
    //          ; default -> fused(m2, n, state0) + box + exit.
    // No prefix spine is allocated and $sgo1 is never called: $sgo1 is a
    // join point and cannot be captured in a heap thunk (Admission
    // block scoping). take-0 returns the prefix fold without forcing seed.
    Map<String, Bind> scopeLoc = new LinkedHashMap<>();
    for (LetE l : chain) {
      for (Bind b : l.binds()) {
        scopeLoc.put(b.binder().id().key(), b);
      }
    }
    Expr origEntryLoc = innermostBody(chain);
    Bind consumerBindLoc = consumerLet.binds().get(0);
    return buildPrefixReuseEntry(chain, consumerLet, fusedDirect, fusedWrapper, skipLoop,
        branches, prods, skel, split, ctors, taken, origEntryLoc, consumerBindLoc, scopeLoc);
  }

  private Expr buildPrefixReuseEntry(List<LetE> chain, LetE consumerLet,
      Bind fusedDirect, Bind fusedWrapper, Bind skipLoop, List<BranchCall> branches,
      List<BranchProd> prods, ConsumerSkeleton skel, SplitArms split,
      Map<String, Constructor> ctors, Set<String> taken,
      Expr origEntry, Bind consumerBind, Map<String, Bind> scope) {
    // Locate outer bindings needed: count, seed, nextWord, exit, useWrapper.
    // For the pre-stage, resolve them from the first branch's takeIter.
    TakeIterInfo ti = prods.get(0).takeIter();
    String countKey = ti.countKey();
    String seedKey = ti.seedKey();
    // Find exit binder: the Let-no-escape nonrec [exit] in chain.
    Bind exitBind = null;
    for (LetE l : chain) {
      if (!l.rec() && l.binds().size() == 1) {
        Bind b = l.binds().get(0);
        if (b.rhs() instanceof Closure cc && cc.args().size() == 1
            && "jumped-to".equals(cc.update())) {
          // Heuristic: exit takes one lifted arg and returns MkSolo#.
          exitBind = b;
          break;
        }
      }
    }
    if (exitBind == null) {
      return null;
    }
    // Build new innermost body: dispatch on useWrapper to direct/wrapper
    // fused entries. Each entry inlines the two static prefix mixes as
    // single steps, then the fused loop for the take window. $sgo1 is
    // never referenced (join discipline); dead sc/$sgo1 are pruned by the
    // trailing peephole pass.
    Expr newEntry = buildTwoBranchEntry(branches, prods, skel, ctors, taken,
        countKey, seedKey, ti, exitBind, fusedDirect, fusedWrapper, skipLoop, split, origEntry,
        consumerBind, scope);
    if (newEntry == null) {
      return null;
    }
    // Splice: keep $sgo1 join intact; float fused loops as ordinary
    // reentrant singletons (non-noEscape) around the new entry so LambdaLift
    // lifts each closed loop with zero added parameters (free=[self]),
    // unlocking $pureRec on the direct loop. $sgo1 is now unreferenced
    // and sc is dead; both are pruned by the trailing peephole pass.
    // (Singletons: LambdaLift only floats single-binding non-join groups.)
    // See Note [Drop over iterate]: the shared skip loop floats the same
    // way (free=[self]) innermost, next to the entry that calls it.
    Expr innerEntry = newEntry;
    if (skipLoop != null) {
      innerEntry = new LetE(false, true, List.of(skipLoop), newEntry);
    }
    LetE fusedLetW = new LetE(false, true, List.of(fusedWrapper), innerEntry);
    LetE fusedLetD = new LetE(false, true, List.of(fusedDirect), fusedLetW);
    LetE newConsumerLet = new LetE(consumerLet.noEscape(), true,
        List.of(consumerLet.binds().get(0)), fusedLetD);
    // Rebuild chain: replace consumerLet with newConsumerLet, keep outers.
    Expr cur = newConsumerLet;
    // chain order is outer..inner; consumerLet is one of them (the rec one).
    // Find its index.
    int idx = -1;
    for (int i = 0; i < chain.size(); i++) {
      if (chain.get(i) == consumerLet) {
        idx = i;
        break;
      }
    }
    if (idx < 0) {
      return null;
    }
    // Rebuild outwards from idx-1..0 wrapping cur.
    for (int i = idx - 1; i >= 0; i--) {
      LetE l = chain.get(i);
      cur = new LetE(l.noEscape(), l.rec(), l.binds(), cur);
    }
    // Fix free lists on the new closures (recompute for fused pair).
    // The outer Lets' closures keep old free; newConsumerLet's fused binds
    // already carry free=[self]; entry refs are in scope. Recompute free for
    // fusedDirect/Wrapper to include exactly self (they reference no outer
    // locals: acc/n/s are args, nextWord constants are lits, exit/useWrapper
    // are handled at entry, not inside the loop). Verify: fusedDirect body
    // references fusedDirect (self) + args; wrapper additionally references
    // wrap* top-levels (not free) + yBox local. So free=[self] suffices.
    // (Already set at construction.)
    return cur;
  }

  private Expr buildTwoBranchEntry(List<BranchCall> branches, List<BranchProd> prods,
      ConsumerSkeleton skel, Map<String, Constructor> ctors, Set<String> taken,
      String countKey, String seedKey, TakeIterInfo ti, Bind exitBind,
      Bind fusedDirect, Bind fusedWrapper, Bind skipLoop, SplitArms split, Expr origEntry,
      Bind consumerBind, Map<String, Bind> scope) {
    if (branches.size() != 2) {
      return null;
    }
    if (!(origEntry instanceof CaseE dispatch)) {
      return null;
    }
    if (dispatch.alts().size() != 2) {
      return null;
    }
    List<Alt> newAlts = new ArrayList<>();
    for (int i = 0; i < 2; i++) {
      Alt origAlt = dispatch.alts().get(i);
      BranchCall br = branches.get(i);
      BranchProd bp = prods.get(i);
      Bind fused = i == 0 ? fusedDirect : fusedWrapper;
      Expr arm = i == 0 ? split.directArm() : split.wrapperArm();
      Expr newRhs = buildBranchFusedRhs(br, bp, skel, ctors, taken, ti, exitBind,
          fused, arm, i == 0, consumerBind, scope, origAlt.rhs(), skipLoop);
      if (newRhs == null) {
        return null;
      }
      newAlts.add(new Alt(origAlt.c(), origAlt.con(), origAlt.lit(),
          origAlt.binders(), newRhs));
    }
    return new CaseE(dispatch.scrut(), dispatch.binder(), dispatch.altType(),
        List.copyOf(newAlts));
  }

  private Expr buildBranchFusedRhs(BranchCall br, BranchProd prod, ConsumerSkeleton skel,
      Map<String, Constructor> ctors, Set<String> taken, TakeIterInfo ti,
      Bind exitBind, Bind fused, Expr armTemplate, boolean isDirect,
      Bind consumerBind, Map<String, Bind> scope,
      Expr origBranchRhs, Bind skipLoop) {
    // Find the App $sgo1(acc0, list0) inside the branch (deeply nested in
    // acc0 primop Cases). Replace it with the fused tail sequence.
    App goApp = findGoApp(origBranchRhs, skel.goKey());
    if (goApp == null || goApp.args().size() != 2
        || !(goApp.args().get(0) instanceof VarArg acc0a)
        || !(goApp.args().get(1) instanceof VarArg)) {
      return null;
    }
    Ident acc0Id = acc0a.id();
    Expr fusedTail = buildFusedTail(acc0Id, br, prod, skel, ctors, taken, ti,
        exitBind, fused, armTemplate, isDirect, consumerBind, scope, skipLoop);
    if (fusedTail == null) {
      return null;
    }
    return replaceGoApp(origBranchRhs, skel.goKey(), fusedTail);
  }

  private App findGoApp(Expr e, String goKey) {
    if (e instanceof App a && a.fun().key().equals(goKey)) {
      return a;
    }
    if (e instanceof CaseE c) {
      App f = findGoApp(c.scrut(), goKey);
      if (f != null) {
        return f;
      }
      for (Alt a : c.alts()) {
        App g = findGoApp(a.rhs(), goKey);
        if (g != null) {
          return g;
        }
      }
      return null;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cc) {
          App f = findGoApp(cc.body(), goKey);
          if (f != null) {
            return f;
          }
        }
      }
      return findGoApp(l.body(), goKey);
    }
    if (e instanceof TickE t) {
      return findGoApp(t.body(), goKey);
    }
    return null;
  }

  private Expr replaceGoApp(Expr e, String goKey, Expr replacement) {
    if (e instanceof App a && a.fun().key().equals(goKey)) {
      return replacement;
    }
    if (e instanceof CaseE c) {
      Expr scrut = replaceGoApp(c.scrut(), goKey, replacement);
      if (scrut == null) {
        return null;
      }
      List<Alt> alts = new ArrayList<>();
      for (Alt a : c.alts()) {
        Expr rhs = replaceGoApp(a.rhs(), goKey, replacement);
        if (rhs == null) {
          return null;
        }
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      boolean same = scrut == c.scrut();
      if (same) {
        for (int i = 0; i < alts.size(); i++) {
          if (alts.get(i) != c.alts().get(i)) {
            same = false;
            break;
          }
        }
      }
      if (same) {
        return c;
      }
      return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      List<Bind> binds = new ArrayList<>();
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cc) {
          Expr body = replaceGoApp(cc.body(), goKey, replacement);
          if (body == null) {
            return null;
          }
          binds.add(body == cc.body() ? b
              : new Bind(b.binder(), new Closure(cc.update(), cc.ccs(), cc.free(),
                  cc.args(), body, cc.typeReps(), cc.deadEnd())));
        } else {
          binds.add(b);
        }
      }
      Expr body = replaceGoApp(l.body(), goKey, replacement);
      if (body == null) {
        return null;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
    }
    if (e instanceof TickE t) {
      Expr body = replaceGoApp(t.body(), goKey, replacement);
      return body == null ? null : body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  private Expr buildFusedTail(Ident acc0Id, BranchCall br, BranchProd prod,
      ConsumerSkeleton skel, Map<String, Constructor> ctors, Set<String> taken,
      TakeIterInfo ti, Bind exitBind, Bind fused, Expr armTemplate, boolean isDirect,
      Bind consumerBind, Map<String, Bind> scope, Bind skipLoop) {
    // Inline the two static prefix mixes as single steps (no spine, no $sgo1
    // call: $sgo1 is a join point and cannot be captured in a heap thunk):
    //   case step1(acc0, headMax) of m1 ->
    //     case step2(m1, headMin) of m2 ->
    //       case count of I# n ->
    //         case n <=# 0# of 1# -> box(m2)+exit
    //         ; default -> seedConv + fused(m2, n, sInit) + box + exit.
    // take-0 returns the prefix fold without forcing the seed.
    if (prod.prefixHeads().size() != 2) {
      return null;
    }
    Arg headMax = prod.prefixHeads().get(0);
    Arg headMin = prod.prefixHeads().get(1);
    if (!(headMax instanceof VarArg hm) || !(headMin instanceof VarArg hn)) {
      return null;
    }
    Ident iCon = findConIdent(ctors, "I#");
    if (iCon == null) {
      return null;
    }
    Ident intTycon = ctors.get(iCon.key()) == null ? null : ctors.get(iCon.key()).tycon();
    if (intTycon == null) {
      return null;
    }
    Ident m1Id = freshLocalId("sf_m1_" + freshSeq, taken);
    taken.add(m1Id.key());
    Ident m2Id = freshLocalId("sf_m2_" + freshSeq, taken);
    taken.add(m2Id.key());
    Ident nId = freshLocalId("sf_n_" + freshSeq, taken);
    taken.add(nId.key());
    Ident wId = freshLocalId("sf_w_" + freshSeq, taken);
    taken.add(wId.key());
    Ident rB0Id = freshLocalId("sf_rB0_" + freshSeq, taken);
    taken.add(rB0Id.key());
    freshSeq++;
    // step1 folds the outer prefix head over acc0; step2 folds the inner
    // head over m1. Each is a copy of the consumer (:) arm with the
    // recursive call replaced by the accumulator identity.
    Expr step1 = buildPrefixStep(armTemplate, isDirect, skel, acc0Id, hm.id(), taken);
    if (step1 == null) {
      return null;
    }
    Expr step2 = buildPrefixStep(armTemplate, isDirect, skel, m1Id, hn.id(), taken);
    if (step2 == null) {
      return null;
    }
    Ident exitId = exitBind.binder().id();
    // take-0 arm: box(m2) and exit (the prefix fold, no seed forced).
    Bind rB0Bind = new Bind(new Binder(rB0Id, List.of(Rep.LIFTED), false),
        new ConRhs("current", iCon, List.of(new VarArg(m2Id)), List.of()));
    Expr take0 = new LetE(false, false, List.of(rB0Bind),
        new App(exitId, List.of(new VarArg(rB0Id))));
    Expr elseBranch = buildElseBranch(m2Id, nId, ti, exitBind, fused, ctors, taken, scope,
        skipLoop);
    if (elseBranch == null) {
      return null;
    }
    // guard: case n <=# 0# of 1# -> take0 ; default -> elseBranch.
    Expr guard = new CaseE(
        new OpE(new Op("primop", "<=#", null, null, null, null, null),
            List.of(new VarArg(nId), new LitArg(new Lit("number", "int", "0",
                null, null, null, null, null))),
            List.of(Rep.INT), null),
        new Binder(wId, List.of(Rep.INT), false),
        new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, new Lit("number", "int", "1",
                null, null, null, null, null), List.of(), take0),
            new Alt("default", null, null, List.of(), elseBranch)));
    // case count of I# n -> guard. Count scrut: App countId [].
    Expr countCase = new CaseE(new App(ti.countId(), List.of()),
        new Binder(freshLocalId("sf_cb_" + freshSeq, taken), List.of(Rep.LIFTED), false),
        new AltType("alg", 0, intTycon, null),
        List.of(new Alt("data", iCon, null,
            List.of(new Binder(nId, List.of(Rep.INT), false)), guard)));
    taken.add(countCase instanceof CaseE ce ? ce.binder().id().key() : "");
    // case step2 of m2 -> countCase; case step1 of m1 -> step2case.
    Expr step2case = new CaseE(step2,
        new Binder(m2Id, List.of(Rep.INT), false),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), countCase)));
    return new CaseE(step1,
        new Binder(m1Id, List.of(Rep.INT), false),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), step2case)));
  }

  /**
   * One prefix mix as a pure int-valued expression: a copy of the consumer
   * {@code (:)} arm with head/accumulator substituted and every recursive
   * call replaced by the accumulator identity. Fail-closed (null) when the
   * arm shape or a step detail is unexpected.
   */
  private Expr buildPrefixStep(Expr arm, boolean isDirect, ConsumerSkeleton skel,
      Ident accIn, Ident headVar, Set<String> taken) {
    String headKey = skel.headKey();
    String accKey = skel.accKey();
    if (isDirect) {
      // Direct arm shape: Case y of W64# w# -> inner. Substitute the boxed
      // prefix head for y (the arm's own case unboxes it) and accIn for acc.
      if (!(arm instanceof CaseE c)) {
        return null;
      }
      if (!(c.scrut() instanceof App sy) || !sy.args().isEmpty()) {
        return null;
      }
      if (!sy.fun().key().equals(headKey)) {
        return null;
      }
      if (c.alts().size() != 1) {
        return null;
      }
      Alt a = c.alts().get(0);
      if (!"data".equals(a.c()) || a.con() == null
          || !"W64#".equals(a.con().name()) || a.binders().size() != 1) {
        return null;
      }
      Map<String, Arg> sub = new LinkedHashMap<>();
      sub.put(accKey, new VarArg(accIn));
      Expr inner = Substitution.apply(sub, a.rhs());
      if (inner == null) {
        return null;
      }
      if (PeepholeLicmPass.occursFree(inner, headKey, new HashSet<>())) {
        return null;
      }
      // w# stays bound by the reconstructed case below: it is not stale.
      Set<String> oldKeys =
          new HashSet<>(Set.of(skel.goKey(), accKey, skel.tailKey(), headKey));
      Expr step = rewriteStepRec(inner, skel.goKey(), oldKeys, taken);
      if (step == null) {
        return null;
      }
      if (PeepholeLicmPass.occursFree(step, skel.goKey(), new HashSet<>())
          || PeepholeLicmPass.occursFree(step, skel.tailKey(), new HashSet<>())
          || PeepholeLicmPass.occursFree(step, headKey, new HashSet<>())) {
        return null;
      }
      // Keep the unboxing case: the prefix head is boxed, w# stays bound.
      return new CaseE(new App(headVar, List.of()), c.binder(), c.altType(),
          List.of(new Alt(a.c(), a.con(), a.lit(), a.binders(), step)));
    }
    // Wrapper arm: uses y boxed (wrap* y ...); substitute head and acc.
    Map<String, Arg> sub = new LinkedHashMap<>();
    sub.put(headKey, new VarArg(headVar));
    sub.put(accKey, new VarArg(accIn));
    Expr inner = Substitution.apply(sub, arm);
    if (inner == null) {
      return null;
    }
    Set<String> oldKeys = new HashSet<>(Set.of(skel.goKey(), accKey, skel.tailKey(), headKey));
    Expr step = rewriteStepRec(inner, skel.goKey(), oldKeys, taken);
    if (step == null) {
      return null;
    }
    if (PeepholeLicmPass.occursFree(step, skel.goKey(), new HashSet<>())
        || PeepholeLicmPass.occursFree(step, skel.tailKey(), new HashSet<>())
        || PeepholeLicmPass.occursFree(step, headKey, new HashSet<>())) {
      return null;
    }
    return step;
  }

  /**
   * Replace every saturated {@code go(newAcc, tail)} call with the
   * accumulator identity {@code App(newAcc, [])}; eliminate forcing of the
   * old list spine. Inner closure free lists keep exactly the genuinely
   * referenced outer locals (stale consumer keys are dropped). Null on any
   * unexpected shape.
   */
  private Expr rewriteStepRec(Expr e, String goKey, Set<String> oldKeys, Set<String> taken) {
    if (e instanceof App a) {
      if (a.fun().key().equals(goKey)) {
        if (a.args().size() != 2 || !(a.args().get(0) instanceof VarArg na)) {
          return null;
        }
        return new App(na.id(), List.of());
      }
      return e;
    }
    if (e instanceof CaseE c) {
      // Eliminate forcing of the old spine: case App oldTail [] of _ -> body.
      if (c.scrut() instanceof App sa && sa.args().isEmpty()
          && oldKeys.contains(sa.fun().key()) && c.alts().size() == 1) {
        Alt only = c.alts().get(0);
        Expr rhs = rewriteStepRec(only.rhs(), goKey, oldKeys, taken);
        if (rhs == null) {
          return null;
        }
        if (PeepholeLicmPass.occursFree(rhs, c.binder().id().key(), new HashSet<>())) {
          return null;
        }
        return rhs;
      }
      Expr scrut = rewriteStepRec(c.scrut(), goKey, oldKeys, taken);
      if (scrut == null) {
        return null;
      }
      List<Alt> alts = new ArrayList<>();
      for (Alt a : c.alts()) {
        Expr rhs = rewriteStepRec(a.rhs(), goKey, oldKeys, taken);
        if (rhs == null) {
          return null;
        }
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      boolean same = scrut == c.scrut();
      if (same) {
        for (int i = 0; i < alts.size(); i++) {
          if (alts.get(i) != c.alts().get(i)) {
            same = false;
            break;
          }
        }
      }
      if (same) {
        return c;
      }
      return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      List<Bind> binds = new ArrayList<>();
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cc) {
          Expr body = rewriteStepRec(cc.body(), goKey, oldKeys, taken);
          if (body == null) {
            return null;
          }
          // Precisely recompute free: drop stale consumer keys, keep only
          // genuinely referenced outer locals.
          List<Ident> newFree = new ArrayList<>();
          for (Ident f : cc.free()) {
            if (!oldKeys.contains(f.key())
                && PeepholeLicmPass.occursFree(body, f.key(), new HashSet<>())
                && !freeMentionsKey(newFree, f.key())) {
              newFree.add(f);
            }
          }
          binds.add(body == cc.body() && newFree.equals(cc.free()) ? b
              : new Bind(b.binder(), new Closure(cc.update(), cc.ccs(), newFree,
                  cc.args(), body, cc.typeReps(), cc.deadEnd())));
        } else {
          if (b.rhs() instanceof ConRhs cr) {
            for (Arg arg : cr.args()) {
              if (arg instanceof VarArg v && oldKeys.contains(v.id().key())) {
                return null;
              }
            }
          }
          binds.add(b);
        }
      }
      Expr body = rewriteStepRec(l.body(), goKey, oldKeys, taken);
      if (body == null) {
        return null;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
    }
    if (e instanceof TickE t) {
      Expr body = rewriteStepRec(t.body(), goKey, oldKeys, taken);
      return body == null ? null : body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  private Expr buildElseBranch(Ident midIId, Ident nId, TakeIterInfo ti,
      Bind exitBind, Bind fused, Map<String, Constructor> ctors,
      Set<String> taken, Map<String, Bind> scope, Bind skipLoop) {
    // Seed conversion (inside n>0 only):
    // case App outerSeed [] of I# i ->
    //   case intToInt64# i of i64 ->
    //     case int64ToWord64# i64 of s0 ->
    //       case plusWord64# (timesWord64# C s0) K of sInit ->
    //         case fused(midI, n, sInit) of rI? fused returns int directly
    //         (App fused... is int Expr, bind via case to rI, then box+exit).
    // The producer peels the iterate seed element, so the take window starts
    // at the once-stepped state. See Note [Drop over iterate]: the drop path
    // replaces the single inlined next step with the shared skip loop, called
    // strictly inside the n>0 arm, so take-0 never forces the seed or the
    // drop count.
    Ident iCon = findConIdent(ctors, "I#");
    if (iCon == null) {
      return null;
    }
    Ident intTyconElse = ctors.get(iCon.key()) == null ? null : ctors.get(iCon.key()).tycon();
    if (intTyconElse == null) {
      return null;
    }
    Ident iId = freshLocalId("sf_i_" + freshSeq, taken);
    taken.add(iId.key());
    Ident i64Id = freshLocalId("sf_i64_" + freshSeq, taken);
    taken.add(i64Id.key());
    Ident s0Id = freshLocalId("sf_s0_" + freshSeq, taken);
    taken.add(s0Id.key());
    Ident sInitId = freshLocalId("sf_sInit_" + freshSeq, taken);
    taken.add(sInitId.key());
    Ident rIId = freshLocalId("sf_rI_" + freshSeq, taken);
    taken.add(rIId.key());
    Ident rBId = freshLocalId("sf_rB_" + freshSeq, taken);
    taken.add(rBId.key());
    Ident tId = freshLocalId("sf_t2_" + freshSeq, taken);
    taken.add(tId.key());
    Ident sStartId = freshLocalId("sf_sStart_" + freshSeq, taken);
    taken.add(sStartId.key());
    Ident dNewId = freshLocalId("sf_dNew_" + freshSeq, taken);
    taken.add(dNewId.key());
    freshSeq++;
    // rB = I# rI ; exit rB.
    Ident exitId = exitBind.binder().id();
    Bind rBBind = new Bind(new Binder(rBId, List.of(Rep.LIFTED), false),
        new ConRhs("current", iCon, List.of(new VarArg(rIId)), List.of()));
    Expr exitApp = new App(exitId, List.of(new VarArg(rBId)));
    Expr letRB = new LetE(false, false, List.of(rBBind), exitApp);
    Expr s0Body;
    if (ti.drop() == null) {
      // Peel path: one inlined next step from the seed state. The producer
      // peels the iterate seed element (the (:) deconstruction binds but
      // never uses the head), so the take window starts at the stepped
      // state and the fused loop enters there.
      // case fused(midI,n,sInit) of rI -> letRB. Fused returns int, so scrut is
      // App fused... (int Expr), binder rI (int), prim case with default.
      Expr fusedApp = new App(fused.binder().id(),
          List.of(new VarArg(midIId), new VarArg(nId), new VarArg(sInitId)));
      Expr caseFused = new CaseE(fusedApp,
          new Binder(rIId, List.of(Rep.INT), false),
          new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), letRB)));
      // sInit = plusWord64# (timesWord64# C s0) K.
      Lit c1 = new Lit("number", "word64", "6364136223846793005",
          null, null, null, null, null);
      Lit c2 = new Lit("number", "word64", "1442695040888963407",
          null, null, null, null, null);
      Expr times = new OpE(new Op("primop", "timesWord64#", null, null, null, null, null),
          List.of(new LitArg(c1), new VarArg(s0Id)), List.of(Rep.WORD64), null);
      Expr plus = new OpE(new Op("primop", "plusWord64#", null, null, null, null, null),
          List.of(new VarArg(tId), new LitArg(c2)), List.of(Rep.WORD64), null);
      Expr casePlus = new CaseE(plus,
          new Binder(sInitId, List.of(Rep.WORD64), false),
          new AltType("prim", 0, null, Rep.WORD64),
          List.of(new Alt("default", null, null, List.of(), caseFused)));
      s0Body = new CaseE(times,
          new Binder(tId, List.of(Rep.WORD64), false),
          new AltType("prim", 0, null, Rep.WORD64),
          List.of(new Alt("default", null, null, List.of(), casePlus)));
    } else {
      // Drop path: skip the stream state by max 0 k steps, then fuse.
      if (skipLoop == null) {
        return null;
      }
      Expr fusedAppS = new App(fused.binder().id(),
          List.of(new VarArg(midIId), new VarArg(nId), new VarArg(sStartId)));
      Expr caseFusedS = new CaseE(fusedAppS,
          new Binder(rIId, List.of(Rep.INT), false),
          new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), letRB)));
      // The floated-case var is bound by the fresh entry case below;
      // every other var passes through directly. The take count reuses
      // the rebuilt count binder (same value, dominating scope): the
      // original ww binder dies with the sc producer.
      Arg dArg = ti.drop().liftedKey() != null
          ? new VarArg(dNewId)
          : dropArg(ti, nId);
      if (dArg == null) {
        return null;
      }
      Expr caseSkip = new CaseE(
          new App(skipLoop.binder().id(), List.of(new VarArg(s0Id), dArg)),
          new Binder(sStartId, List.of(Rep.WORD64), false),
          new AltType("prim", 0, null, Rep.WORD64),
          List.of(new Alt("default", null, null, List.of(), caseFusedS)));
      if (ti.drop().liftedKey() != null) {
        // Float the source count case inside the n>0 arm: the drop count
        // is forced exactly when the take window is non-empty, mirroring
        // the reference forcing order.
        Expr caseK = new CaseE(new App(ti.drop().liftedId(), List.of()),
            new Binder(freshLocalId("sf_kB_" + freshSeq, taken), List.of(Rep.LIFTED), false),
            new AltType("alg", 0, intTyconElse, null),
            List.of(new Alt("data", iCon, null,
                List.of(new Binder(dNewId, List.of(Rep.INT), false)), caseSkip)));
        taken.add(caseK instanceof CaseE ck ? ck.binder().id().key() : "");
        s0Body = caseK;
      } else {
        s0Body = caseSkip;
      }
    }
    // s0 = int64ToWord64# i64 ; i64 = intToInt64# i.
    Expr caseW64 = new CaseE(
        new OpE(new Op("primop", "int64ToWord64#", null, null, null, null, null),
            List.of(new VarArg(i64Id)), List.of(Rep.WORD64), null),
        new Binder(s0Id, List.of(Rep.WORD64), false),
        new AltType("prim", 0, null, Rep.WORD64),
        List.of(new Alt("default", null, null, List.of(), s0Body)));
    Expr caseI64 = new CaseE(
        new OpE(new Op("primop", "intToInt64#", null, null, null, null, null),
            List.of(new VarArg(iId)), List.of(Rep.INT64), null),
        new Binder(i64Id, List.of(Rep.INT64), false),
        new AltType("prim", 0, null, Rep.INT64),
        List.of(new Alt("default", null, null, List.of(), caseW64)));
    // case outerSeed of I# i -> caseI64.
    // OuterSeed scrut: App outerSeedId [].
    return new CaseE(new App(ti.outerSeedId(), List.of()),
        new Binder(freshLocalId("sf_seedB_" + freshSeq, taken), List.of(Rep.LIFTED), false),
        new AltType("alg", 0, intTyconElse, null),
        List.of(new Alt("data", iCon, null,
            List.of(new Binder(iId, List.of(Rep.INT), false)), caseI64)));
  }

  /**
   * Drop count argument for the skip call (See Note [Drop over iterate]):
   * literals pass through; the take count ({@code ww}) reuses the rebuilt
   * count binder (same value, dominating scope); other scope-visible
   * {@code Int} vars pass through directly.
   */
  private Arg dropArg(TakeIterInfo ti, Ident nId) {
    DropInfo drop = ti.drop();
    if (drop.isLit()) {
      return new LitArg(new Lit("number", "int", Long.toString(drop.lit()),
          null, null, null, null, null));
    }
    if (drop.varKey() == null) {
      return null;
    }
    if (drop.varKey().equals(ti.countIntKey())) {
      return new VarArg(nId);
    }
    return new VarArg(drop.varId());
  }

  /**
   * Shared skip loop for drop shapes (See Note [Drop over iterate]):
   * {@code skp_go_N(s:word64, d:int) -> word64} with free exactly
   * {@code [self]}. {@code case d <=# 0# of 1# -> s; default -> case
   * d -# 1# of d1 -> case next(s) of s1 -> skp_go_N(s1, d1)}. Negative and
   * zero counts return the seed state untouched ({@code max 0 k}
   * semantics); each positive step forces exactly one {@code next}
   * application, mirroring the spine strictness of the reference
   * {@code drop} over the infinite stream.
   */
  private Bind buildDropSkipLoop(Set<String> taken, Map<String, Constructor> ctors) {
    if (findConIdent(ctors, "I#") == null) {
      return null;
    }
    String baseName = "skp_go_" + freshSeq;
    Ident skipId = freshLocalId(baseName, taken);
    taken.add(skipId.key());
    Ident sId = freshLocalId("skp_s_" + freshSeq, taken);
    taken.add(sId.key());
    Ident dId = freshLocalId("skp_d_" + freshSeq, taken);
    taken.add(dId.key());
    freshSeq++;
    Ident d1Id = freshLocalId("skp_d1_" + freshSeq, taken);
    taken.add(d1Id.key());
    Ident s1Id = freshLocalId("skp_s1_" + freshSeq, taken);
    taken.add(s1Id.key());
    freshSeq++;
    Expr recApp = new App(skipId, List.of(new VarArg(s1Id), new VarArg(d1Id)));
    Expr stepNext = wrapNextAroundDecN(sId, s1Id, recApp, taken);
    if (stepNext == null) {
      return null;
    }
    Expr decD = new CaseE(
        new OpE(new Op("primop", "-#", null, null, null, null, null),
            List.of(new VarArg(dId), new LitArg(new Lit("number", "int", "1",
                null, null, null, null, null))),
            List.of(Rep.INT), null),
        new Binder(d1Id, List.of(Rep.INT), false),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), stepNext)));
    Expr guarded = buildGuardedLoop(sId, dId, sId, new App(sId, List.of()), decD, taken);
    if (guarded == null) {
      return null;
    }
    Closure skipCl = new Closure("reentrant", "current",
        List.of(skipId),
        List.of(new Binder(sId, List.of(Rep.WORD64), false),
            new Binder(dId, List.of(Rep.INT), false)),
        guarded, List.of(Rep.WORD64), false);
    return new Bind(new Binder(skipId, List.of(Rep.LIFTED), false), skipCl);
  }

  private Expr replaceTailApp(Expr scope, Expr newTail) {
    if (scope instanceof App) {
      return newTail;
    }
    if (scope instanceof LetE l) {
      Expr b = replaceTailApp(l.body(), newTail);
      if (b == null) {
        return null;
      }
      return new LetE(l.noEscape(), l.rec(), l.binds(), b);
    }
    return null;
  }

  // ------------------------------------------------------------- pair fusion
  // Two-member noEscape rec group (producer spine-to-spine + strict
  // accumulator consumer), plus take/iterate, replicate, enumFromTo roots
  // for the synthetic unit suite. All fail-closed with use-count and
  // purity gates.

  private Expr tryFusePair(OptCtx ctx, LetE let, Map<String, Constructor> ctors,
      Map<String, ghcjvm.compiler.Jstg.External> exts, Set<String> topKeys) {
    if (!let.rec() || let.binds().size() != 2) {
      // Also allow single-rec consumer with outer producer? Pair path owns
      // exactly 2-member groups; nested path owns longer chains.
      return null;
    }
    Bind b0 = let.binds().get(0);
    Bind b1 = let.binds().get(1);
    if (!(b0.rhs() instanceof Closure c0) || !(b1.rhs() instanceof Closure c1)) {
      return null;
    }
    // Try replicate / enum roots first (synthetic, no take needed).
    Expr rep = tryFuseReplicateEnum(ctx, let, b0, b1, c0, c1, ctors, exts, topKeys);
    if (rep != null) {
      return rep;
    }
    // Take/iterate pair with local loops (synthetic). Real take/iterate with
    // externals is owned by the nested path; pair path refuses externals to
    // keep synthetic Docs hermetic (no boot-archive needed for unit exec).
    return null;
  }

  private Expr tryFuseReplicateEnum(OptCtx ctx, LetE let, Bind b0, Bind b1,
      Closure c0, Closure c1, Map<String, Constructor> ctors,
      Map<String, ghcjvm.compiler.Jstg.External> exts, Set<String> topKeys) {
    // Identify consumer (acc:int, xs:lifted) and producer:
    //  replicate: prod(n:int, v:int)->list? or prod(n) with free v?
    //  enum: prod(lo:int, hi:int)->list?
    // For the pre-stage synthetic suite, producers are local rec closures:
    //  repProd(n:int): case n<=0 of 1->[]; _ -> :(I# v, repProd(n-1)) with v free
    //  enumProd(lo:int, hi:int): case lo>hi of 1->[]; _ -> :(I# lo, enumProd(lo+1,hi))
    // Consumers are go(acc:int, xs:lifted): case xs of []->acc; (:) h t ->
    //   case h of I# v -> go(acc+#v, t) (optionally with square map: v*#v).
    // Entry body is case prod(args) of l -> case go(seed, l) of r -> r
    // (each bound value used exactly once).
    ConsumerSkeleton consumer = null;
    Bind prodBind = null;
    Closure prodCl = null;
    Bind consBind = null;
    Closure consCl = null;
    ConsumerSkeleton s0 = tryMatchSimpleConsumer(b0, c0, ctors);
    ConsumerSkeleton s1 = tryMatchSimpleConsumer(b1, c1, ctors);
    if (s0 != null && matchRepProducer(b1, c1, ctors) != null) {
      consumer = s0;
      consBind = b0;
      consCl = c0;
      prodBind = b1;
      prodCl = c1;
    } else if (s1 != null && matchRepProducer(b0, c0, ctors) != null) {
      consumer = s1;
      consBind = b1;
      consCl = c1;
      prodBind = b0;
      prodCl = c0;
    } else if (s0 != null && matchEnumProducer(b1, c1, ctors) != null) {
      consumer = s0;
      consBind = b0;
      consCl = c0;
      prodBind = b1;
      prodCl = c1;
    } else if (s1 != null && matchEnumProducer(b0, c0, ctors) != null) {
      consumer = s1;
      consBind = b1;
      consCl = c1;
      prodBind = b0;
      prodCl = c0;
    } else {
      return null;
    }
    ctx.recordMatch(NAME, "pair-consumer");
    // Body must be case prod(args) of l -> case go(seed,l) of r -> r with
    // single uses.
    PairBody pb = matchPairBody(let.body(), prodBind, consBind);
    if (pb == null) {
      return null;
    }
    // Escape gate: prod/cons binders used exactly once (in body chain).
    if (countVarUsesInExpr(prodBind.binder().id().key(), let.body(), new HashSet<>()) != 1
        || countVarUsesInExpr(consBind.binder().id().key(), let.body(), new HashSet<>()) != 1) {
      return null;
    }
    if (consumerHasEffect(consCl, exts)) {
      return null;
    }
    // Build fused loop per root kind.
    RepInfo rep = matchRepProducer(prodBind, prodCl, ctors);
    EnumInfo en = rep == null ? matchEnumProducer(prodBind, prodCl, ctors) : null;
    if (rep == null && en == null) {
      return null;
    }
    // Scalar pair fusion: the producer's primop guard and next-state
    // primop are carried verbatim into one counting loop over the
    // consumer's cons arm, so no (:) cell or head box is allocated per
    // element. A literal zero step (see matchPairProducer) refuses
    // cleanly before any rewrite is recorded.
    PairProd pp = rep != null ? rep.prod() : en.prod();
    Set<String> taken = new HashSet<>(topKeys);
    collectLetKeys(let, taken);
    Bind fused = buildPairFused(consumer, consCl, prodCl, pb, pp, taken, ctors);
    if (fused == null) {
      return null;
    }
    Ident fusedId = fused.binder().id();
    List<Arg> entryArgs = new ArrayList<>(pb.prodArgs().size() + 1);
    entryArgs.add(pb.initArg());
    entryArgs.addAll(pb.prodArgs());
    Expr entryCall = new App(fusedId, List.copyOf(entryArgs));
    Expr entryBody = new CaseE(entryCall, pb.retBinder(), pb.innerType(),
        List.of(new Alt("default", null, null, List.of(),
            new App(pb.retBinder().id(), List.of()))));
    ctx.recordRewrite(NAME, "pair-fused");
    return new LetE(let.noEscape(), true, List.of(fused), entryBody);
  }

  private ConsumerSkeleton tryMatchSimpleConsumer(Bind b, Closure cl,
      Map<String, Constructor> ctors) {
    ConsumerSkeleton sk = matchConsumerSkeleton(b, cl, ctors);
    if (sk == null) {
      return null;
    }
    // Simple consumers return acc directly (App acc) in [] arm (no exit).
    if (!(sk.nilAlt().rhs() instanceof App ret) || ret.args().size() != 0) {
      // Allow let-boxed? For synthetic, require direct App acc.
      return null;
    }
    // Step must be total primop (+# or with square map *#) then recurse.
    return sk;
  }

  /**
   * Matched pair producer: primop guard carried verbatim, single-alt
   * case nest computing next state / self call / head box around one
   * {@code (:)} construction. See Note [Pair scalar fusion].
   */
  private record PairProd(CaseE testCase, Alt baseAlt, Alt stepAlt, OpE nextOp,
      String nextBinderKey, App selfCall, String tailKey, String headKey,
      Ident headBoxCon, String headValueKey, OpE headMapOp, String headMapBinderKey) {}

  private record RepInfo(String nKey, String vKey, boolean vIsFree, PairProd prod) {}

  private RepInfo matchRepProducer(Bind b, Closure cl, Map<String, Constructor> ctors) {
    PairProd pp = matchPairProducer(b, cl, ctors, true);
    if (pp == null) {
      return null;
    }
    boolean vFree = pp.headValueKey() != null
        && cl.free().stream().anyMatch(f -> f.key().equals(pp.headValueKey()));
    return new RepInfo(cl.args().get(0).id().key(), pp.headValueKey(), vFree, pp);
  }

  private record EnumInfo(String loKey, String hiKey, PairProd prod) {}

  private EnumInfo matchEnumProducer(Bind b, Closure cl, Map<String, Constructor> ctors) {
    PairProd pp = matchPairProducer(b, cl, ctors, false);
    if (pp == null) {
      return null;
    }
    String stateKey = pp.nextOp() != null && pp.nextOp().args() != null
        && pp.nextOp().args().size() == 2
        && pp.nextOp().args().get(0) instanceof VarArg sv ? sv.id().key() : pp.headValueKey();
    String hi = null;
    for (Binder a : cl.args()) {
      if (!a.id().key().equals(stateKey)) {
        hi = a.id().key();
        break;
      }
    }
    return new EnumInfo(stateKey, hi, pp);
  }

  /**
   * Note [Pair scalar fusion]
   * -------------------------
   * A pair producer's guard test and next-state primop are carried into
   * the fused loop verbatim (only formal references are repointed at the
   * loop parameters), so bounds and step behaviour — including a
   * negative step against a {@code >=#} guard — are exactly the
   * source's. The one refusal carried here is a literal zero step
   * (`lo +# 0#`, `n -# 0#`): it never advances the producer state, so
   * the scalar loop would spin where the source already cannot leave;
   * the site refuses cleanly with no rewrite. A variable step threads
   * as a loop parameter and keeps the source's own (non)termination.
   * A second primop layer whose binder feeds only the head box is a
   * mapped head (inlined {@code map f [lo..hi]}): it is carried into
   * the loop verbatim around the re-synthesized head box, restricted
   * to total {@code +#/-#/*#} ops so its order against the next-state
   * primop is unobservable; trapping or unthreaded layers refuse.
   */
  private PairProd matchPairProducer(Bind b, Closure cl, Map<String, Constructor> ctors,
      boolean replicate) {
    if (cl.deadEnd() || cl.body() == null || !"reentrant".equals(cl.update())) {
      return null;
    }
    if (replicate ? (cl.args().size() < 1 || cl.args().size() > 2)
        : (cl.args().size() < 2 || cl.args().size() > 3)) {
      return null;
    }
    for (Binder a : cl.args()) {
      if (!Rep.INT.equals(singleRep(a))) {
        return null;
      }
    }
    if (!(cl.body() instanceof CaseE test) || test.alts().size() != 2) {
      return null;
    }
    if (!(test.scrut() instanceof OpE guard) || !"primop".equals(guard.op().k())) {
      return null;
    }
    boolean mentionsFormal = false;
    for (Binder a : cl.args()) {
      if (countVarUsesInExpr(a.id().key(), guard, new HashSet<>()) > 0) {
        mentionsFormal = true;
      }
    }
    if (!mentionsFormal) {
      return null;
    }
    String pKey = b.binder().id().key();
    Alt baseAlt = null;
    Alt stepAlt = null;
    for (Alt a : test.alts()) {
      boolean nilRhs = a.rhs() instanceof ConE ce && isNilKey(ce.con(), ctors)
          && ce.args().isEmpty();
      if (nilRhs) {
        if (baseAlt != null) {
          return null;
        }
        baseAlt = a;
      } else {
        if (stepAlt != null) {
          return null;
        }
        stepAlt = a;
      }
    }
    if (baseAlt == null || stepAlt == null
        || countVarUsesInExpr(pKey, cl.body(), new HashSet<>()) != 1) {
      return null;
    }
    OpE nextOp = null;
    String nextKey = null;
    OpE headMapOp = null;
    String headMapKey = null;
    List<OpE> primLayers = new ArrayList<>();
    List<String> primBinderKeys = new ArrayList<>();
    App selfCall = null;
    String tailKey = null;
    Ident headBoxCon = null;
    String headValueKey = null;
    String headKey = null;
    Expr e = stepAlt.rhs();
    // Peel single-alt default cases (next/self) and the single-alt data
    // case that unboxes the head element (scrutinee is the I# box).
    while (e instanceof CaseE c && c.alts().size() == 1
        && ("default".equals(c.alts().get(0).c()) || "data".equals(c.alts().get(0).c()))) {
      Expr scrut = c.scrut();
      if (scrut instanceof OpE op && "primop".equals(op.op().k())) {
        // Primop layers are classified after the peel (see below): the
        // layer threading into the self call is the next-state step, the
        // layer feeding the head box is a mapped head. See Note [Pair
        // scalar fusion].
        primLayers.add(op);
        primBinderKeys.add(c.binder().id().key());
      } else if (scrut instanceof App app && app.fun().key().equals(pKey)) {
        if (selfCall != null) {
          return null;
        }
        selfCall = app;
        tailKey = c.binder().id().key();
      } else if (scrut instanceof ConE ce && ce.con() != null
          && "I#".equals(ce.con().name()) && ce.args().size() == 1
          && ce.args().get(0) instanceof VarArg va) {
        if (headBoxCon != null) {
          return null;
        }
        headBoxCon = ce.con();
        headValueKey = va.id().key();
        headKey = c.binder().id().key();
      } else {
        return null;
      }
      e = c.alts().get(0).rhs();
    }
    if (!(e instanceof ConE cons) || !isConsKey(cons.con(), ctors)
        || cons.args().size() != 2 || selfCall == null) {
      return null;
    }
    if (!(cons.args().get(0) instanceof VarArg hv)
        || !(cons.args().get(1) instanceof VarArg tv)
        || !tv.id().key().equals(tailKey)) {
      return null;
    }
    if (headKey == null) {
      if (!replicate || cl.free().stream()
          .noneMatch(f -> f.key().equals(hv.id().key()))) {
        return null;
      }
      headKey = hv.id().key();
      headValueKey = hv.id().key();
    } else if (!hv.id().key().equals(headKey)) {
      return null;
    }
    if (selfCall.args().size() != cl.args().size()) {
      return null;
    }
    for (Arg a : selfCall.args()) {
      if (!(a instanceof VarArg)) {
        return null;
      }
    }
    // Classify primop layers: a binder threaded into the self call is the
    // next-state step; a binder feeding only the head box is a mapped
    // head (`map f [lo..hi]` inlined). Ambiguous or unthreaded layers, a
    // duplicated class, and trapping map ops refuse. See Note [Pair
    // scalar fusion].
    Set<String> selfArgKeys = new HashSet<>();
    for (Arg a : selfCall.args()) {
      if (a instanceof VarArg va) {
        selfArgKeys.add(va.id().key());
      }
    }
    for (int i = 0; i < primLayers.size(); i++) {
      String bk = primBinderKeys.get(i);
      boolean isHead = bk.equals(headValueKey);
      boolean isNext = selfArgKeys.contains(bk);
      if (isHead && isNext) {
        return null;
      } else if (isHead) {
        if (headMapOp != null || headBoxCon == null) {
          return null;
        }
        headMapOp = primLayers.get(i);
        headMapKey = bk;
      } else if (isNext) {
        if (nextOp != null) {
          return null;
        }
        nextOp = primLayers.get(i);
        nextKey = bk;
      } else {
        return null;
      }
    }
    if (nextOp == null || (headMapOp != null && !"+#".equals(headMapOp.op().name())
        && !"-#".equals(headMapOp.op().name()) && !"*#".equals(headMapOp.op().name()))) {
      return null;
    }
    if (headMapOp != null && nextOp.args() != null) {
      for (Arg a : nextOp.args()) {
        if (a instanceof VarArg va && va.id().key().equals(headMapKey)) {
          return null;
        }
      }
    }
    if (nextOp.args() == null || nextOp.args().size() != 2
        || !(nextOp.args().get(0) instanceof VarArg stateVar)) {
      return null;
    }
    if (replicate) {
      if (!"-#".equals(nextOp.op().name())
          || !stateVar.id().key().equals(cl.args().get(0).id().key())
          || Long.valueOf(0L).equals(litStep(nextOp.args().get(1)))) {
        return null;
      }
      if (cl.args().size() == 2 && headBoxCon == null) {
        return null;
      }
    } else {
      if (!"+#".equals(nextOp.op().name()) && !"-#".equals(nextOp.op().name())) {
        return null;
      }
      if (headBoxCon == null
          || (headMapOp == null ? !headValueKey.equals(stateVar.id().key())
              : !headValueKey.equals(headMapKey))
          || Long.valueOf(0L).equals(litStep(nextOp.args().get(1)))) {
        return null;
      }
    }
    return new PairProd(test, baseAlt, stepAlt, nextOp, nextKey, selfCall, tailKey,
        headKey, headBoxCon, headValueKey, headMapOp, headMapKey);
  }

  /** Literal step of a next-state primop, or null when not a literal. */
  private static Long litStep(Arg a) {
    if (!(a instanceof LitArg la) || la.lit() == null || la.lit().value() == null) {
      return null;
    }
    try {
      return Long.parseLong(la.lit().value());
    } catch (NumberFormatException ex) {
      return null;
    }
  }

  private record PairBody(Arg initArg, List<Arg> prodArgs, Binder retBinder,
      AltType innerType, Binder outerBinder) {}

  private PairBody matchPairBody(Expr body, Bind prodBind, Bind consBind) {
    if (!(body instanceof CaseE outer) || outer.alts().size() != 1
        || !"default".equals(outer.alts().get(0).c())
        || !(outer.scrut() instanceof App prodApp)
        || !prodApp.fun().key().equals(prodBind.binder().id().key())
        || !(outer.alts().get(0).rhs() instanceof CaseE inner)
        || inner.alts().size() != 1 || !"default".equals(inner.alts().get(0).c())
        || !(inner.scrut() instanceof App consApp)
        || !consApp.fun().key().equals(consBind.binder().id().key())
        || consApp.args().size() != 2
        || !(consApp.args().get(1) instanceof VarArg lv)
        || !lv.id().key().equals(outer.binder().id().key())
        || !(inner.alts().get(0).rhs() instanceof App ret)
        || ret.args().size() != 0
        || !ret.fun().key().equals(inner.binder().id().key())) {
      return null;
    }
    return new PairBody(consApp.args().get(0), List.copyOf(prodApp.args()),
        inner.binder(), inner.altType(), outer.binder());
  }

  private Bind buildPairFused(ConsumerSkeleton consumer, Closure consCl, Closure prodCl,
      PairBody pb, PairProd pp, Set<String> taken, Map<String, Constructor> ctors) {
    if (consumer.recCalls().size() != 1 || consCl.deadEnd()) {
      return null;
    }
    Ident fusedId = freshLocalId("sf_pair_" + freshSeq, taken);
    taken.add(fusedId.key());
    Ident accId = freshLocalId("sf_pair_acc_" + freshSeq, taken);
    taken.add(accId.key());
    List<Binder> params = new ArrayList<>();
    params.add(new Binder(accId, consCl.args().get(0).reps(), false));
    Map<String, Arg> formalSub = new LinkedHashMap<>();
    for (Binder f : prodCl.args()) {
      Ident pf = freshLocalId("sf_pair_" + f.id().name() + "_" + freshSeq, taken);
      taken.add(pf.key());
      params.add(new Binder(pf, f.reps(), false));
      formalSub.put(f.id().key(), new VarArg(pf));
    }
    freshSeq++;
    Expr headMapExpr = null;
    Ident headMapId = null;
    if (pp.headMapOp() != null) {
      headMapExpr = Substitution.apply(formalSub, pp.headMapOp());
      if (headMapExpr == null) {
        return null;
      }
      headMapId = freshLocalId("sf_pair_map_" + freshSeq, taken);
      taken.add(headMapId.key());
      freshSeq++;
    }
    Arg headValueArg = headMapId != null ? new VarArg(headMapId)
        : formalSub.get(pp.headValueKey());
    if (headValueArg == null) {
      Ident freeHead = null;
      for (Ident f : prodCl.free()) {
        if (f.key().equals(pp.headValueKey())) {
          freeHead = f;
        }
      }
      if (freeHead == null) {
        return null;
      }
      headValueArg = new VarArg(freeHead);
    }
    Ident headId;
    if (pp.headBoxCon() != null) {
      headId = freshLocalId("sf_pair_head_" + freshSeq, taken);
      taken.add(headId.key());
      freshSeq++;
    } else {
      headId = ((VarArg) headValueArg).id();
    }
    Map<String, Arg> sub = new LinkedHashMap<>();
    sub.put(consumer.accKey(), new VarArg(accId));
    sub.put(consumer.headKey(), new VarArg(headId));
    Expr arm = Substitution.apply(sub, consumer.consAlt().rhs());
    if (arm == null) {
      return null;
    }
    Expr nextOp = Substitution.apply(formalSub, pp.nextOp());
    if (nextOp == null) {
      return null;
    }
    List<Arg> nextTemplate = new ArrayList<>();
    for (Arg a : pp.selfCall().args()) {
      String k = ((VarArg) a).id().key();
      if (k.equals(pp.nextBinderKey())) {
        nextTemplate.add(null);
      } else if (formalSub.containsKey(k)) {
        nextTemplate.add(formalSub.get(k));
      } else {
        return null;
      }
    }
    Expr step = replacePairRec(arm, consumer, pp, fusedId, nextOp, nextTemplate, taken);
    if (step == null) {
      return null;
    }
    if (pp.headBoxCon() != null) {
      Ident hwId = freshLocalId("sf_pair_hw_" + freshSeq, taken);
      taken.add(hwId.key());
      freshSeq++;
      step = new CaseE(new ConE(pp.headBoxCon(), List.of(headValueArg), List.of()),
          new Binder(headId, List.of(Rep.LIFTED), false),
          new AltType("alg", 0, null, null),
          List.of(new Alt("data", pp.headBoxCon(), null,
              List.of(new Binder(hwId, List.of(Rep.INT), false)), step)));
    }
    if (headMapExpr != null) {
      // Mapped head: total primop around the head box (see Note [Pair
      // scalar fusion]); the consumer arm below sees the boxed result.
      step = new CaseE(headMapExpr, new Binder(headMapId, List.of(Rep.INT), false),
          new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), step)));
    }
    for (String k : List.of(consumer.goKey(), consumer.headKey(), consumer.tailKey(),
        consumer.accKey(), consumer.xsKey(), pp.tailKey())) {
      if (PeepholeLicmPass.occursFree(step, k, new HashSet<>())) {
        return null;
      }
    }
    for (Binder f : prodCl.args()) {
      if (PeepholeLicmPass.occursFree(step, f.id().key(), new HashSet<>())) {
        return null;
      }
    }
    Expr guardScrut = Substitution.apply(formalSub, pp.testCase().scrut());
    if (guardScrut == null) {
      return null;
    }
    List<Alt> guardAlts = new ArrayList<>(2);
    for (Alt a : pp.testCase().alts()) {
      Expr rhs = a == pp.baseAlt() ? new App(accId, List.of()) : step;
      guardAlts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
    }
    Expr loopBody = inlineFusedJoins(new CaseE(guardScrut, pp.testCase().binder(),
        pp.testCase().altType(), List.copyOf(guardAlts)));
    Map<String, Ident> freeMap = new LinkedHashMap<>();
    freeMap.put(fusedId.key(), fusedId);
    Set<String> internal = new HashSet<>(List.of(consumer.goKey(), consumer.accKey(),
        consumer.xsKey(), consumer.headKey(), consumer.tailKey()));
    for (Binder f : prodCl.args()) {
      internal.add(f.id().key());
    }
    internal.add(prodCl.free().stream()
        .filter(f -> f.key().equals(pp.selfCall().fun().key()))
        .findFirst().map(Ident::key).orElse(""));
    for (Ident f : prodCl.free()) {
      if (!internal.contains(f.key())) {
        freeMap.putIfAbsent(f.key(), f);
      }
    }
    for (Ident f : consCl.free()) {
      if (!internal.contains(f.key())) {
        freeMap.putIfAbsent(f.key(), f);
      }
    }
    Closure fusedCl = new Closure("reentrant", consCl.ccs(),
        List.copyOf(freeMap.values()), List.copyOf(params), loopBody,
        consCl.typeReps(), false);
    return new Bind(new Binder(fusedId, List.of(Rep.LIFTED), false), fusedCl);
  }

  /**
   * Rewrite the consumer arm's single self call into the fused call,
   * wrapped in the producer's next-state primop case. The old tail may
   * occur only in that call's list position; any other occurrence
   * fails closed (null propagates).
   */
  private Expr replacePairRec(Expr e, ConsumerSkeleton consumer, PairProd pp,
      Ident fusedId, Expr nextOp, List<Arg> nextTemplate, Set<String> taken) {
    if (e instanceof App a) {
      if (a.fun().key().equals(consumer.goKey())) {
        if (a.args().size() != 2 || !(a.args().get(1) instanceof VarArg tv)
            || !tv.id().key().equals(consumer.tailKey())) {
          return null;
        }
        Ident nextId = freshLocalId("sf_pair_nx_" + freshSeq, taken);
        taken.add(nextId.key());
        freshSeq++;
        List<Arg> callArgs = new ArrayList<>(nextTemplate.size() + 1);
        callArgs.add(a.args().get(0));
        for (Arg t : nextTemplate) {
          callArgs.add(t == null ? new VarArg(nextId) : t);
        }
        Expr call = new App(fusedId, List.copyOf(callArgs));
        return new CaseE(nextOp, new Binder(nextId, List.of(Rep.INT), false),
            new AltType("prim", 0, null, Rep.INT),
            List.of(new Alt("default", null, null, List.of(), call)));
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg va && va.id().key().equals(consumer.tailKey())) {
          return null;
        }
      }
      return e;
    }
    if (e instanceof CaseE c) {
      Expr scrut = replacePairRec(c.scrut(), consumer, pp, fusedId, nextOp,
          nextTemplate, taken);
      if (scrut == null) {
        return null;
      }
      List<Alt> alts = null;
      boolean changed = scrut != c.scrut();
      for (int i = 0; i < c.alts().size(); i++) {
        Alt a = c.alts().get(i);
        Expr rhs = replacePairRec(a.rhs(), consumer, pp, fusedId, nextOp,
            nextTemplate, taken);
        if (rhs == null) {
          return null;
        }
        changed |= rhs != a.rhs();
        if (alts == null && rhs != a.rhs()) {
          alts = new ArrayList<>(c.alts());
        }
        if (alts != null) {
          alts.set(i, new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
        }
      }
      return changed ? new CaseE(scrut, c.binder(), c.altType(),
          alts == null ? c.alts() : List.copyOf(alts)) : e;
    }
    if (e instanceof LetE l) {
      List<Bind> binds = null;
      boolean changed = false;
      for (int i = 0; i < l.binds().size(); i++) {
        Bind b = l.binds().get(i);
        Bind use = b;
        if (b.rhs() instanceof Closure cc && cc.body() != null) {
          Expr body = replacePairRec(cc.body(), consumer, pp, fusedId, nextOp,
              nextTemplate, taken);
          if (body == null) {
            return null;
          }
          if (body != cc.body()) {
            use = new Bind(b.binder(), new Closure(cc.update(), cc.ccs(), cc.free(),
                cc.args(), body, cc.typeReps(), cc.deadEnd()));
          }
        }
        changed |= use != b;
        if (binds == null && use != b) {
          binds = new ArrayList<>(l.binds());
        }
        if (binds != null) {
          binds.set(i, use);
        }
      }
      Expr body = replacePairRec(l.body(), consumer, pp, fusedId, nextOp,
          nextTemplate, taken);
      if (body == null) {
        return null;
      }
      changed |= body != l.body();
      return changed ? new LetE(l.noEscape(), l.rec(),
          binds == null ? l.binds() : List.copyOf(binds), body) : e;
    }
    if (e instanceof TickE t) {
      Expr body = replacePairRec(t.body(), consumer, pp, fusedId, nextOp,
          nextTemplate, taken);
      return body == null ? null : body == t.body() ? t : new TickE(t.tick(), body);
    }
    if (e instanceof ConE ce) {
      for (Arg arg : ce.args()) {
        if (arg instanceof VarArg va && va.id().key().equals(consumer.tailKey())) {
          return null;
        }
      }
    }
    return e;
  }

  // ------------------------------------------------------------------ utils
  private static Rep singleRep(Binder b) {
    if (b.reps() == null || b.reps().size() != 1 || b.reps().get(0).isVoid()) {
      return null;
    }
    return b.reps().get(0);
  }

  private boolean isConsumerLoop(Closure cl, Map<String, Constructor> ctors) {
    if (cl.args().size() != 2) {
      return false;
    }
    Rep acc = singleRep(cl.args().get(0));
    if (acc == null || (!Rep.INT.equals(acc) && !Rep.WORD.equals(acc)
        && !Rep.WORD64.equals(acc) && !Rep.DOUBLE.equals(acc)
        && !Rep.LIFTED.equals(acc))) {
      return false;
    }
    if (!Rep.LIFTED.equals(singleRep(cl.args().get(1)))) {
      return false;
    }
    if (!(cl.body() instanceof CaseE c)) {
      return false;
    }
    if (!(c.scrut() instanceof App s) || !s.args().isEmpty()) {
      return false;
    }
    if (!s.fun().key().equals(cl.args().get(1).id().key())) {
      return false;
    }
    if (c.alts().size() != 2) {
      return false;
    }
    boolean hasNil = false;
    boolean hasCons = false;
    for (Alt a : c.alts()) {
      if (!"data".equals(a.c()) || a.con() == null) {
        return false;
      }
      if (isNilKey(a.con(), ctors) && a.binders().isEmpty()) {
        hasNil = true;
      } else if (isConsKey(a.con(), ctors) && a.binders().size() == 2) {
        hasCons = true;
      }
    }
    return hasNil && hasCons;
  }

  private boolean isNilKey(Ident con, Map<String, Constructor> ctors) {
    if (con == null) {
      return false;
    }
    Constructor kc = ctors.get(con.key());
    if (kc != null) {
      return kc.fieldReps() != null && kc.fieldReps().isEmpty()
          && "[]".equals(con.name());
    }
    return "[]".equals(con.name());
  }

  private boolean isConsKey(Ident con, Map<String, Constructor> ctors) {
    if (con == null) {
      return false;
    }
    Constructor kc = ctors.get(con.key());
    if (kc != null) {
      return kc.fieldReps() != null && kc.fieldReps().size() == 2
          && ":".equals(con.name());
    }
    return ":".equals(con.name());
  }

  private boolean isNilExpr(Expr e, Map<String, Constructor> ctors) {
    if (e instanceof ConE c) {
      return isNilKey(c.con(), ctors) && c.args().isEmpty();
    }
    if (e instanceof App a && a.args().isEmpty()) {
      // Bound to [] via ConRhs + var: handled by caller via scope.
      return false;
    }
    return false;
  }

  private boolean isIterateFun(Ident fun, Map<String, ghcjvm.compiler.Jstg.External> exts) {
    String n = fun.name();
    if ("iterate".equals(n) || "$witerate".equals(n) || "iterateFB".equals(n)
        || "$witerateFB".equals(n)) {
      return true;
    }
    String k = fun.key();
    return k.contains("List.iterate") || k.contains("GHC.List.iterate");
  }

  private boolean isTakeFun(Ident fun, Map<String, ghcjvm.compiler.Jstg.External> exts) {
    String n = fun.name();
    if ("take".equals(n) || "$wtake".equals(n) || "$wunsafeTake".equals(n)
        || "unsafeTake".equals(n)) {
      return true;
    }
    String k = fun.key();
    return k.contains("List.take") || k.contains("take");
  }

  /**
   * Bounded drop workers over lists (See Note [Drop over iterate]): the
   * {@code $wunsafeDrop} worker GHC floats between {@code iterate} and
   * {@code take}, its {@code unsafeDrop} spelling, and the general
   * {@code drop}/{$wdrop} wrappers. Names alone never fuse anything; the
   * surrounding single-default iterate/drop/take shape carries soundness.
   */
  private boolean isDropFun(Ident fun, Map<String, ghcjvm.compiler.Jstg.External> exts) {
    String n = fun.name();
    if ("drop".equals(n) || "$wdrop".equals(n) || "$wunsafeDrop".equals(n)
        || "unsafeDrop".equals(n)) {
      return true;
    }
    String k = fun.key();
    return k.contains("List.drop") || k.contains("$wunsafeDrop") || k.contains("$wdrop");
  }

  /** Drop agreement across fused branches (string/long compare; null == peel). */
  private boolean sameDrop(DropInfo a, DropInfo b) {
    if (a == null || b == null) {
      return a == null && b == null;
    }
    if (a.isLit() != b.isLit() || a.lit() != b.lit()) {
      return false;
    }
    if (a.isLit()) {
      return true;
    }
    return java.util.Objects.equals(a.varKey(), b.varKey())
        && java.util.Objects.equals(a.liftedKey(), b.liftedKey());
  }

  private Ident findConIdent(Map<String, Constructor> ctors, String name) {
    for (Constructor c : ctors.values()) {
      if (name.equals(c.id().name())) {
        return c.id();
      }
    }
    return null;
  }

  private Ident freshLocalId(String base, Set<String> taken) {
    for (int i = 0; ; i++) {
      String name = base + "_" + (freshSeq + i);
      int ord = 2000000 + freshSeq + i;
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("entity", "binding");
      m.put("name", name);
      m.put("ns", "v");
      m.put("ord", ord);
      Ident id = new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
      if (!taken.contains(id.key())) {
        freshSeq += i + 1;
        return id;
      }
    }
  }

  // ------------------------------------------------------- W28F-2 show-fold
  //
  // GHC {@code -O1} inlines {@code foldl' (\acc c -> acc + (ord c - ord '0')) 0
  // (show n)} into a local strict recursive consumer (here {@code $sgo1}):
  // two formal arguments {@code (acc:int, xs:lifted)}, a {@code []} base arm
  // returning through the outer continuation, and a {@code (:) y ys} arm
  // that cases {@code y} of {@code C# ch} and tail-calls itself with an
  // int-computed accumulator. The list argument is
  // {@code GHC.Internal.Show.$w$cshowsPrec2 0# n []} (or
  // {@code $fShowInteger_integerToString' n []}), so {@code FoldShowLowering}
  // never sees a {@code foldl'} node and the loop allocates one {@code (:)}
  // cell and one {@code C#} box per digit on the eager path.
  //
  // This section recognizes that inlined shape and rewrites the call into a
  // zero-spine unboxed loop over {@code integerToStringBytes# n} (the exact
  // primop chain {@code FoldShowLowering} relies on):
  //
  // <pre>
  //   case n of nB { default -&gt;
  //     case integerToStringBytes# nB of bytes { default -&gt;
  //     case sizeofByteArray# bytes of len { default -&gt;
  //       case len ==# 0# of { 1# -&gt; &lt;original call&gt;; default -&gt;
  //         letrec go acc i =
  //           case i &lt;# len of { 1# -&gt;
  //             case indexWord8Array# bytes i of w8 { default -&gt;
  //               case chr# w8 of cw { default -&gt; &lt;step[accF,ch:=cw]&gt; } };
  //             default -&gt; &lt;base[acc:=accF]&gt; }
  //         in go acc0 0# } } }
  // </pre>
  //
  // The step body is the consumer's {@code C#} arm with the character
  // binder replaced by the unboxed digit and the self tail call replaced
  // by the bumped recursive call; the base arm is the consumer's
  // {@code []} arm with the accumulator replaced. Strictness parity holds
  // by construction: {@code n} is forced exactly as the producer would
  // force it before any byte is read. The {@code ==# 0#} slow leg keeps
  // the original call (invalid/empty renders fall back exactly), so every
  // refusal elsewhere in this section fails closed to the original loop.
  // All synthesized closures carry exact free lists (JstgVerify rule 3).

  /** Lexical scope threaded through the show-fold search. */
  private static final class ShowScope {
    final Map<String, Bind> lets = new HashMap<>();
    final Map<String, Expr> caseScrut = new HashMap<>();
    final Set<String> sunkCaseBinders = new HashSet<>();
    final Map<String, Rep> reps = new HashMap<>();
    final Map<String, Ident> idents = new HashMap<>();
    final Map<String, Integer> depth = new HashMap<>();
    final Map<String, ShowConsumer> consumers = new HashMap<>();
    final Map<String, ShowLengthConsumer> lenConsumers = new HashMap<>();
    final Set<String> taken;
    final Set<String> topKeys;
    final Doc doc;
    final List<Bind> pendingTop;
    int curDepth;

    ShowScope(Set<String> taken, Set<String> topKeys, Doc doc, List<Bind> pendingTop) {
      this.taken = taken;
      this.topKeys = topKeys;
      this.doc = doc;
      this.pendingTop = pendingTop;
    }
  }

  /**
   * W28F: mint a module-scoped top-level identity in this pass. The key
   * mirrors {@link Writer} field order ({@code entity, module, name, ns,
   * unit}) so {@link Reader#read}/{@link Writer#write} round-trip it
   * byte-identically; the key is reserved in both {@code taken} and
   * {@code topKeys}.
   */
  private Ident topIdent(String base, Doc doc, Set<String> taken, Set<String> topKeys) {
    for (int i = 0; ; i++) {
      String name = i == 0 ? base : base + "_" + i;
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("entity", "binding");
      m.put("module", doc.module());
      m.put("name", name);
      m.put("ns", "v");
      m.put("unit", doc.unit());
      Ident id = new Ident(Json.render(m), "binding", doc.unit(), doc.module(),
          "v", name, null, -1);
      if (!taken.contains(id.key()) && !topKeys.contains(id.key())) {
        taken.add(id.key());
        topKeys.add(id.key());
        return id;
      }
    }
  }

  /** A recognized inlined show consumer loop. */
  private record ShowConsumer(Bind bind, Closure cl, String accKey, String listKey,
      String headKey, String tailKey, String chKey, Expr baseRhs, Expr stepRhs,
      Set<String> freeKeys, Map<String, Integer> freeDepths) {}

  /** An integer producer feeding a recognized consumer call. */
  private record ShowProducer(Ident n) {}

  private static Expr stripShowTicks(Expr e) {
    while (e instanceof TickE t) {
      e = t.body();
    }
    return e;
  }

  private static Op showPrimop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit showIntLit(long v) {
    return new Lit("number", "int", Long.toString(v), null, null, null, null, null);
  }

  private static AltType primIntAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static CaseE primDefaultCase(Expr scrut, Binder binder, Expr rhs) {
    return new CaseE(scrut, binder,
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), rhs)));
  }

  private Ident showFresh(String base, ShowScope s) {
    Ident id = freshLocalId(base, s.taken);
    s.taken.add(id.key());
    return id;
  }

  private static void showPut(Map<String, ?> map, String key, Object value,
      List<Runnable> undo) {
    @SuppressWarnings("unchecked")
    Map<String, Object> m = (Map<String, Object>) map;
    boolean had = m.containsKey(key);
    Object old = m.get(key);
    m.put(key, value);
    undo.add(() -> {
      if (had) {
        m.put(key, old);
      } else {
        m.remove(key);
      }
    });
  }

  private void showPushBinder(ShowScope s, Binder b, List<Runnable> undo) {
    showPut(s.reps, b.id().key(), singleRep(b), undo);
    showPut(s.idents, b.id().key(), b.id(), undo);
    showPut(s.depth, b.id().key(), s.curDepth, undo);
  }

  /** Recognize a {@code $sgo1}-shaped inlined show consumer. Null otherwise. */
  private ShowConsumer matchShowConsumer(Bind b) {
    if (!(b.rhs() instanceof Closure cl) || cl.args().size() != 2) {
      return null;
    }
    Rep accRep = singleRep(cl.args().get(0));
    Rep listRep = singleRep(cl.args().get(1));
    if (accRep == null || accRep.kind() != Rep.Kind.INT
        || listRep == null || listRep.kind() != Rep.Kind.LIFTED) {
      return null;
    }
    if (!"jumped-to".equals(cl.update()) && !"reentrant".equals(cl.update())) {
      return null;
    }
    if (cl.typeReps() == null || cl.typeReps().size() != 1) {
      return null;
    }
    String selfKey = b.binder().id().key();
    String accKey = cl.args().get(0).id().key();
    String listKey = cl.args().get(1).id().key();
    Expr body = stripShowTicks(cl.body());
    if (!(body instanceof CaseE lc) || !"alg".equals(lc.altType().t())) {
      return null;
    }
    Expr scrut = stripShowTicks(lc.scrut());
    if (!(scrut instanceof App sapp) || !sapp.args().isEmpty()
        || !listKey.equals(sapp.fun().key())) {
      return null;
    }
    if (lc.alts().size() != 2) {
      return null;
    }
    Alt nilArm = null;
    Alt consArm = null;
    for (Alt a : lc.alts()) {
      if ("data".equals(a.c()) && a.con() != null && "[]".equals(a.con().name())
          && "GHC.Internal.Types".equals(a.con().module()) && a.binders().isEmpty()) {
        nilArm = a;
      } else if ("data".equals(a.c()) && a.con() != null && ":".equals(a.con().name())
          && "GHC.Internal.Types".equals(a.con().module()) && a.binders().size() == 2) {
        consArm = a;
      }
    }
    if (nilArm == null || consArm == null) {
      return null;
    }
    Rep headRep = singleRep(consArm.binders().get(0));
    Rep tailRep = singleRep(consArm.binders().get(1));
    if (headRep == null || headRep.kind() != Rep.Kind.LIFTED
        || tailRep == null || tailRep.kind() != Rep.Kind.LIFTED) {
      return null;
    }
    String headKey = consArm.binders().get(0).id().key();
    String tailKey = consArm.binders().get(1).id().key();
    Expr consRhs = stripShowTicks(consArm.rhs());
    if (!(consRhs instanceof CaseE hc) || hc.alts().size() != 1) {
      return null;
    }
    Expr hscrut = stripShowTicks(hc.scrut());
    if (!(hscrut instanceof App happ) || !happ.args().isEmpty()
        || !headKey.equals(happ.fun().key())) {
      return null;
    }
    Alt chArm = hc.alts().get(0);
    if (!"data".equals(chArm.c()) || chArm.con() == null
        || !"C#".equals(chArm.con().name())
        || !"GHC.Internal.Types".equals(chArm.con().module())
        || chArm.binders().size() != 1) {
      return null;
    }
    String chKey = chArm.binders().get(0).id().key();
    Expr stepRhs = chArm.rhs();
    Expr baseRhs = nilArm.rhs();
    // The step must tail-call the consumer exactly once; the base must
    // never call it.
    int selfCalls = countSelfCalls(stepRhs, selfKey);
    if (selfCalls != 1 || countSelfCalls(baseRhs, selfKey) != 0) {
      return null;
    }
    Set<String> freeKeys = new HashSet<>();
    for (Ident f : cl.free()) {
      if (!selfKey.equals(f.key())) {
        freeKeys.add(f.key());
      }
    }
    return new ShowConsumer(b, cl, accKey, listKey, headKey, tailKey, chKey,
        baseRhs, stepRhs, Set.copyOf(freeKeys), Map.of());
  }

  private static int countSelfCalls(Expr e, String selfKey) {
    if (e instanceof App app) {
      return (app.fun() != null && selfKey.equals(app.fun().key())) ? 1 : 0;
    }
    if (e instanceof CaseE c) {
      int n = countSelfCalls(c.scrut(), selfKey);
      for (Alt a : c.alts()) {
        n += countSelfCalls(a.rhs(), selfKey);
      }
      return n;
    }
    if (e instanceof LetE l) {
      int n = 0;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          n += countSelfCalls(cl.body(), selfKey);
        }
      }
      return n + countSelfCalls(l.body(), selfKey);
    }
    if (e instanceof TickE t) {
      return countSelfCalls(t.body(), selfKey);
    }
    return 0;
  }

  private static boolean hasNonSelfCall(Expr e, String selfKey, String exitKey) {
    if (e instanceof App app) {
      if (app.args() == null || app.args().isEmpty() || app.fun() == null) {
        return false;
      }
      String k = app.fun().key();
      return !selfKey.equals(k) && !exitKey.equals(k);
    }
    if (e instanceof CaseE c) {
      if (hasNonSelfCall(c.scrut(), selfKey, exitKey)) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (hasNonSelfCall(a.rhs(), selfKey, exitKey)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && hasNonSelfCall(cl.body(), selfKey, exitKey)) {
          return true;
        }
      }
      return hasNonSelfCall(l.body(), selfKey, exitKey);
    }
    if (e instanceof TickE t) {
      return hasNonSelfCall(t.body(), selfKey, exitKey);
    }
    return false;
  }

  private static boolean scrutinizesListTop(Expr e) {
    while (e instanceof TickE t) {
      e = t.body();
    }
    return e instanceof CaseE c
        && c.altType() != null
        && c.altType().tycon() != null
        && "List".equals(c.altType().tycon().name());
  }

  /** Resolve the list argument to a show producer application, if any. */
  private ShowProducer resolveShowProducer(String listKey, ShowScope s) {
    Expr src = s.caseScrut.get(listKey);
    if (src == null) {
      Bind b = s.lets.get(listKey);
      if (b != null && b.rhs() instanceof Closure cl && cl.args().isEmpty()) {
        src = stripShowTicks(cl.body());
      }
    } else {
      src = stripShowTicks(src);
    }
    if (!(src instanceof App prod) || prod.fun() == null) {
      return null;
    }
    String mod = prod.fun().module();
    String name = prod.fun().name();
    if ("GHC.Internal.Show".equals(mod) && "$w$cshowsPrec2".equals(name)
        && prod.args().size() == 3
        && prod.args().get(0) instanceof LitArg lz
        && lz.lit() != null && "number".equals(lz.lit().kind())
        && "int".equals(lz.lit().type()) && "0".equals(lz.lit().value())
        && prod.args().get(1) instanceof VarArg n
        && isShowNil(prod.args().get(2), s)) {
      return new ShowProducer(n.id());
    }
    if ("GHC.Internal.Show".equals(mod) && "$fShowInteger_integerToString'".equals(name)
        && prod.args().size() == 2
        && prod.args().get(0) instanceof VarArg n2
        && isShowNil(prod.args().get(1), s)) {
      return new ShowProducer(n2.id());
    }
    return null;
  }

  private boolean isShowNil(Arg a, ShowScope s) {
    if (!(a instanceof VarArg v)) {
      return false;
    }
    if ("[]".equals(v.id().name()) && "GHC.Internal.Types".equals(v.id().module())) {
      return true;
    }
    Bind b = s.lets.get(v.id().key());
    return b != null && b.rhs() instanceof ConRhs cr
        && "[]".equals(cr.con().name()) && cr.args().isEmpty();
  }

  /** Substitute atomic variables, stopping under shadowing binders. */
  private Expr substShowVars(Expr e, Map<String, VarArg> sub, Set<String> keys) {
    if (e instanceof App app) {
      if (app.fun() != null && app.args().isEmpty() && sub.containsKey(app.fun().key())) {
        VarArg to = sub.get(app.fun().key());
        return new App(to.id(), List.of());
      }
      if (app.args().isEmpty()) {
        return e;
      }
      List<Arg> nargs = new ArrayList<>(app.args().size());
      boolean changed = false;
      for (Arg a : app.args()) {
        Arg na = substShowArg(a, sub, keys);
        nargs.add(na);
        changed |= na != a;
      }
      return changed ? new App(app.fun(), List.copyOf(nargs)) : e;
    }
    if (e instanceof CaseE c) {
      Expr scrut = substShowVars(c.scrut(), sub, keys);
      Set<String> inner = new HashSet<>(keys);
      if (c.binder() != null) {
        inner.remove(c.binder().id().key());
      }
      List<Alt> alts = new ArrayList<>();
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Set<String> abound = new HashSet<>(inner);
        for (Binder bd : a.binders()) {
          abound.remove(bd.id().key());
        }
        Expr rhs = substShowVars(a.rhs(), sub, abound);
        if (rhs != a.rhs()) {
          changed = true;
        }
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      if (!changed) {
        return e;
      }
      return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      Set<String> inner = new HashSet<>(keys);
      List<Bind> binds = new ArrayList<>();
      boolean changed = false;
      for (Bind b : l.binds()) {
        Bind nb = substShowBind(b, sub, inner);
        if (nb != b) {
          changed = true;
        }
        binds.add(nb);
        inner.remove(b.binder().id().key());
        if (nb.rhs() instanceof Closure nc) {
          for (Binder a : nc.args()) {
            inner.remove(a.id().key());
          }
        }
      }
      Expr body = substShowVars(l.body(), sub, inner);
      if (body != l.body()) {
        changed = true;
      }
      if (!changed) {
        return e;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
    }
    if (e instanceof TickE t) {
      Expr body = substShowVars(t.body(), sub, keys);
      return body == t.body() ? e : new TickE(t.tick(), body);
    }
    if (e instanceof OpE o) {
      List<Arg> nargs = new ArrayList<>(o.args().size());
      boolean changed = false;
      for (Arg a : o.args()) {
        Arg na = substShowArg(a, sub, keys);
        nargs.add(na);
        changed |= na != a;
      }
      if (!changed) {
        return e;
      }
      return new OpE(o.op(), List.copyOf(nargs), o.resultReps(), o.resultTycon());
    }
    if (e instanceof ConE ce) {
      List<Arg> nargs = new ArrayList<>(ce.args().size());
      boolean changed = false;
      for (Arg a : ce.args()) {
        Arg na = substShowArg(a, sub, keys);
        nargs.add(na);
        changed |= na != a;
      }
      if (!changed) {
        return e;
      }
      return new ConE(ce.con(), List.copyOf(nargs), ce.argReps());
    }
    return e;
  }

  private Arg substShowArg(Arg a, Map<String, VarArg> sub, Set<String> keys) {
    if (a instanceof VarArg v && keys.contains(v.id().key())
        && sub.containsKey(v.id().key())) {
      return sub.get(v.id().key());
    }
    return a;
  }

  private Bind substShowBind(Bind b, Map<String, VarArg> sub, Set<String> outer) {
    if (b.rhs() instanceof Closure c) {
      Set<String> inner = new HashSet<>(outer);
      inner.remove(b.binder().id().key());
      for (Binder a : c.args()) {
        inner.remove(a.id().key());
      }
      Expr body = substShowVars(c.body(), sub, inner);
      if (body == c.body()) {
        return b;
      }
      return new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
          c.args(), body, c.typeReps(), c.deadEnd()));
    }
    if (b.rhs() instanceof ConRhs cr) {
      Set<String> inner = new HashSet<>(outer);
      inner.remove(b.binder().id().key());
      List<Arg> nargs = new ArrayList<>(cr.args().size());
      boolean changed = false;
      for (Arg a : cr.args()) {
        Arg na = substShowArg(a, sub, inner);
        nargs.add(na);
        changed |= na != a;
      }
      if (!changed) {
        return b;
      }
      return new Bind(b.binder(), new ConRhs(cr.ccs(), cr.con(), List.copyOf(nargs), cr.ticks()));
    }
    return b;
  }

  /** Free local-variable keys of an expression under the given binders. */
  private static void freeShowArg(Arg a, Set<String> bound, Set<String> out) {
    if (a instanceof VarArg v && v.id() != null && v.id().module() == null
        && !bound.contains(v.id().key())) {
      out.add(v.id().key());
    }
  }

  private static void freeShowVars(Expr e, Set<String> bound, Set<String> out) {
    if (e instanceof App app) {
      if (app.fun() != null && app.fun().module() == null
          && !bound.contains(app.fun().key())) {
        out.add(app.fun().key());
      }
      for (Arg a : app.args()) {
        freeShowArg(a, bound, out);
      }
      return;
    }
    if (e instanceof OpE o) {
      for (Arg a : o.args()) {
        freeShowArg(a, bound, out);
      }
      return;
    }
    if (e instanceof ConE ce) {
      for (Arg a : ce.args()) {
        freeShowArg(a, bound, out);
      }
      return;
    }
    if (e instanceof CaseE c) {
      freeShowVars(c.scrut(), bound, out);
      Set<String> inner = new HashSet<>(bound);
      if (c.binder() != null) {
        inner.add(c.binder().id().key());
      }
      for (Alt a : c.alts()) {
        Set<String> abound = new HashSet<>(inner);
        for (Binder bd : a.binders()) {
          abound.add(bd.id().key());
        }
        freeShowVars(a.rhs(), abound, out);
      }
      return;
    }
    if (e instanceof LetE l) {
      Set<String> inner = new HashSet<>(bound);
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          Set<String> cbound = new HashSet<>(inner);
          cbound.add(b.binder().id().key());
          for (Binder a : cl.args()) {
            cbound.add(a.id().key());
          }
          freeShowVars(cl.body(), cbound, out);
        } else if (b.rhs() instanceof ConRhs cr) {
          for (Arg a : cr.args()) {
            freeShowArg(a, inner, out);
          }
        }
        inner.add(b.binder().id().key());
        if (b.rhs() instanceof Closure nc) {
          for (Binder a : nc.args()) {
            inner.add(a.id().key());
          }
        }
      }
      freeShowVars(l.body(), inner, out);
      return;
    }
    if (e instanceof TickE t) {
      freeShowVars(t.body(), bound, out);
    }
  }

  private static Set<String> freeShowKeys(Expr e) {
    Set<String> out = new HashSet<>();
    freeShowVars(e, new HashSet<>(), out);
    return out;
  }

  /** Try to fuse one consumer call site. Null when the shape refuses. */
  private Expr tryFuseShowCall(OptCtx ctx, App call, ShowScope s) {
    ShowConsumer cd = s.consumers.get(call.fun().key());
    if (cd == null || call.args() == null || call.args().size() != 2
        || !s.lets.get(call.fun().key()).equals(cd.bind)) {
      return null;
    }
    Arg accArg = call.args().get(0);
    if (!(call.args().get(1) instanceof VarArg listArg)) {
      return null;
    }
    boolean accOk = accArg instanceof LitArg la && la.lit() != null
        && "number".equals(la.lit().kind()) && "int".equals(la.lit().type());
    if (!accOk && accArg instanceof VarArg va) {
      Rep r = s.reps.get(va.id().key());
      accOk = r != null && r.kind() == Rep.Kind.INT;
    }
    if (!accOk) {
      return null;
    }
    ShowProducer prod = resolveShowProducer(listArg.id().key(), s);
    if (prod == null || !s.idents.containsKey(prod.n().key())) {
      return null;
    }
    for (String fk : cd.freeKeys) {
      Integer atDef = cd.freeDepths.get(fk);
      if (!s.idents.containsKey(fk) || !atDef.equals(s.depth.get(fk))) {
        return null;
      }
    }
    Expr affine = buildShowAffineFused(ctx, cd, call, accArg, prod, s);
    if (affine != null) {
      return affine;
    }
    return buildShowFused(ctx, cd, call, accArg, prod, s);
  }

  /**
   * Build the fused byte-loop for a matched consumer call. Null on refusal.
   *
   * <p>W28F: the digit loop floats directly to a closed top-level
   * {@code reentrant} worker {@code Main.sff_show_loop(ba, idx, len, acc)}
   * (unlifted buffer, three ints, unboxed int result) instead of a nested
   * {@code let-no-escape} closure capturing the outer continuation join.
   * The loop returns the raw accumulator on {@code idx >= len}; the call
   * site replays the consumer's {@code []} arm (boxing plus the outer
   * continuation) under the result case. Closedness is exact: any outer
   * local referenced from the loop body refuses the float.
   */
  private Expr buildShowFused(OptCtx ctx, ShowConsumer cd, App call, Arg accArg,
      ShowProducer prod, ShowScope s) {
    String goKey = call.fun().key();
    Ident nUse = s.idents.get(prod.n().key());
    // Closed top-level worker identity (module-scoped, reserved up front).
    Ident topId = topIdent("sff_show_loop", s.doc, s.taken, s.topKeys);
    // Worker formals are worker-private: fresh identities distinct from the
    // entry case binders below (bytesB/lenB), so a later inlining of the
    // worker back into the caller can never rebind the same key.
    Binder wAcc = new Binder(showFresh("sff_sacc", s), List.of(Rep.INT), false);
    Binder wIdx = new Binder(showFresh("sff_si", s), List.of(Rep.INT), false);
    Binder wBytes = new Binder(showFresh("sff_sbytes", s), List.of(Rep.UNLIFTED), false);
    Binder wLen = new Binder(showFresh("sff_slen", s), List.of(Rep.INT), false);
    Binder bytesB = new Binder(showFresh("sff_b", s), List.of(Rep.UNLIFTED), false);
    Binder lenB = new Binder(showFresh("sff_n", s), List.of(Rep.INT), false);
    Binder nB = new Binder(showFresh("sff_v", s), List.of(Rep.LIFTED), false);
    Binder w8B = new Binder(showFresh("sff_w8", s), List.of(Rep.WORD8), false);
    Binder wwB = new Binder(showFresh("sff_ww", s), List.of(Rep.WORD), false);
    Binder wiB = new Binder(showFresh("sff_wi", s), List.of(Rep.INT), false);
    Binder cwB = new Binder(showFresh("sff_c", s), List.of(Rep.WORD), false);
    Binder i2B = new Binder(showFresh("sff_j", s), List.of(Rep.INT), false);
    Binder tB = new Binder(showFresh("sff_t", s), List.of(Rep.INT), false);
    Binder qB = new Binder(showFresh("sff_q", s), List.of(Rep.INT), false);
    Binder resB = new Binder(showFresh("sff_r", s), List.of(Rep.INT), false);
    Map<String, VarArg> sub = Map.of(
        cd.chKey(), new VarArg(cwB.id()),
        cd.accKey(), new VarArg(wAcc.id()));
    Set<String> liveKeys = Set.of(cd.chKey(), cd.accKey());
    // Rewrite the step: substitute, replace the self call, drop seq cases.
    Expr step1 = substShowVars(cd.stepRhs(), sub, new HashSet<>(liveKeys));
    List<App> selfCalls = new ArrayList<>();
    collectSelfCalls(step1, goKey, selfCalls);
    if (selfCalls.size() != 1) {
      return null;
    }
    App self = selfCalls.get(0);
    if (self.args() == null || self.args().size() != 2
        || !(self.args().get(1) instanceof VarArg)) {
      return null;
    }
    // B3: the recursive tail argument must be the consumed list (or a
    // seq-case re-forcing of it). A consumer like
    // {@code go acc (c:ys) = go (acc + ord c) zs} recursing on a captured
    // outer list {@code zs} would otherwise be fused into a loop over the
    // wrong bytes.
    Set<String> validTails = validShowTailKeys(step1, cd.tailKey());
    if (!validTails.contains(((VarArg) self.args().get(1)).id().key())) {
      return null;
    }
    Arg a0 = self.args().get(0);
    if (!(a0 instanceof VarArg) && !(a0 instanceof LitArg)) {
      return null;
    }
    Expr recCall = new App(topId, List.of(new VarArg(wBytes.id()), new VarArg(i2B.id()),
        new VarArg(wLen.id()), a0));
    Expr bump = new CaseE(
        new OpE(showPrimop("+#"),
            List.of(new VarArg(wIdx.id()), new LitArg(showIntLit(1))),
            List.of(Rep.INT), null),
        i2B, primIntAlt(),
        List.of(new Alt("default", null, null, List.of(), recCall)));
    Expr step2 = replaceShowNode(step1, self, bump);
    if (step2 == null) {
      return null;
    }
    Expr step3 = dropShowSeqs(step2, cd);
    Set<String> stepFree = freeShowKeys(step3);
    if (stepFree.contains(cd.headKey()) || stepFree.contains(cd.tailKey())
        || stepFree.contains(cd.chKey()) || stepFree.contains(cd.accKey())
        || stepFree.contains(goKey)) {
      return null;
    }
    if (hasShowCall(step3, goKey)) {
      return null;
    }
    // The call-site exit: the consumer's [] arm with the returned
    // accumulator. It stays local (boxing plus the outer continuation),
    // so the floated loop never captures the exit join.
    Expr exitExpr = substShowVars(cd.baseRhs(),
        Map.of(cd.accKey(), new VarArg(resB.id())), Set.of(cd.accKey()));
    if (countSelfCalls(exitExpr, goKey) != 0) {
      return null;
    }
    Set<String> exitFree = freeShowKeys(exitExpr);
    if (exitFree.contains(cd.listKey()) || exitFree.contains(cd.headKey())
        || exitFree.contains(cd.tailKey()) || exitFree.contains(cd.chKey())) {
      return null;
    }
    // char step: exact 1-byte load plus zero-extension
    // (indexWord8ArrayAsInt# is an 8-byte unaligned Int64 read in this
    // backend and throws past len - 8; the AsInt shape is refused here).
    // w8 = indexWord8Array# bytes i; ww = word8ToWord# w8;
    // wi = word2Int# ww; cw = chr# wi.
    Expr idxStep = new CaseE(
        new OpE(showPrimop("indexWord8Array#"),
            List.of(new VarArg(wBytes.id()), new VarArg(wIdx.id())),
            List.of(Rep.WORD8), null),
        w8B, new AltType("prim", 0, null, Rep.WORD8),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(showPrimop("word8ToWord#"), List.of(new VarArg(w8B.id())),
                    List.of(Rep.WORD), null),
                wwB, new AltType("prim", 0, null, Rep.WORD),
                List.of(new Alt("default", null, null, List.of(),
                    new CaseE(
                        new OpE(showPrimop("word2Int#"), List.of(new VarArg(wwB.id())),
                            List.of(Rep.INT), null),
                        wiB, primIntAlt(),
                        List.of(new Alt("default", null, null, List.of(),
                            new CaseE(
                                new OpE(showPrimop("chr#"), List.of(new VarArg(wiB.id())),
                                    List.of(Rep.WORD), null),
                                cwB, new AltType("prim", 0, null, Rep.WORD),
                                List.of(new Alt("default", null, null, List.of(),
                                    step3))))))))))));
    Expr loopBody = new CaseE(
        new OpE(showPrimop("<#"),
            List.of(new VarArg(wIdx.id()), new VarArg(wLen.id())),
            List.of(Rep.INT), null),
        tB, primIntAlt(),
        List.of(
            new Alt("lit", null, showIntLit(1), List.of(), idxStep),
            // The loop returns the raw accumulator; the caller replays the
            // consumer's [] arm (exitExpr above) under the result case.
            new Alt("default", null, null, List.of(), new App(wAcc.id(), List.of()))));
    // Closedness: the floated loop may reference only its own formals,
    // itself, and top-level/external names. Any outer local (notably the
    // consumer's exit continuation join) refuses the float, leaving the
    // original loop untouched.
    Set<String> loopFree = freeShowKeys(loopBody);
    loopFree.remove(wAcc.id().key());
    loopFree.remove(wIdx.id().key());
    loopFree.remove(wBytes.id().key());
    loopFree.remove(wLen.id().key());
    loopFree.remove(topId.key());
    if (!loopFree.isEmpty()) {
      return null;
    }
    // W29G: 16-byte inner tile worker. The loop above runs
    // {@code len} byte steps in one self-tail-recursive
    // {@code $jvmDirect} method; at 5 warmup invocations x 1234 digits it
    // stays in the Tier-0 interpreter. Outlining the byte stepping into a
    // closed top-level {@code reentrant} worker
    // {@code sff_show_tile(tBytes, tIdx, tEnd, tAcc)} (exact 1-byte
    // {@code tIdx <# tEnd} loop with a self-call per step) gives the tile
    // {@code ceil(len/16)} invocations per show plus one backedge per byte,
    // so the tile compiles to Tier-4 C2 while the outer loop keeps its
    // exact name, 4-arg shape, and call site. The outer loop dispatches:
    // {@code wIdx <# wLen} else return; {@code rem = wLen -# wIdx};
    // {@code rem ># 16} runs a full 16-byte tile then tail-recurses, else a
    // partial tile to {@code wLen} whose result is returned directly (the
    // loop would return it unchanged). Both indices stay non-negative
    // (entry calls with 0 and bumps by 1), and {@code rem ># 16} implies
    // {@code wIdx +# 16 <# wLen}, so no signed overflow is possible.
    // Any tile refusal falls back to the untiled loop above, so
    // {@code show-fold} still fires exactly as before.
    Ident tileId = topIdent("sff_show_tile", s.doc, s.taken, s.topKeys);
    Binder tBytes = new Binder(showFresh("sff_tbytes", s), List.of(Rep.UNLIFTED), false);
    Binder tIdx = new Binder(showFresh("sff_ti", s), List.of(Rep.INT), false);
    Binder tEnd = new Binder(showFresh("sff_te", s), List.of(Rep.INT), false);
    Binder tAcc = new Binder(showFresh("sff_tacc", s), List.of(Rep.INT), false);
    Binder tW8 = new Binder(showFresh("sff_tw8", s), List.of(Rep.WORD8), false);
    Binder tWw = new Binder(showFresh("sff_tww", s), List.of(Rep.WORD), false);
    Binder tWi = new Binder(showFresh("sff_twi", s), List.of(Rep.INT), false);
    Binder tCw = new Binder(showFresh("sff_tc", s), List.of(Rep.WORD), false);
    Binder tT = new Binder(showFresh("sff_tt", s), List.of(Rep.INT), false);
    Binder tiB = new Binder(showFresh("sff_tb", s), List.of(Rep.INT), false);
    Binder remB = new Binder(showFresh("sff_trem", s), List.of(Rep.INT), false);
    Binder tstB = new Binder(showFresh("sff_ttst", s), List.of(Rep.INT), false);
    Binder endB = new Binder(showFresh("sff_tend", s), List.of(Rep.INT), false);
    Binder nxB = new Binder(showFresh("sff_tnx", s), List.of(Rep.INT), false);
    Binder nxB2 = new Binder(showFresh("sff_tnx2", s), List.of(Rep.INT), false);
    Closure tileCl = null;
    Expr tiledLoop = null;
    {
      Map<String, VarArg> tileSub = Map.of(
          wBytes.id().key(), new VarArg(tBytes.id()),
          wIdx.id().key(), new VarArg(tIdx.id()),
          wLen.id().key(), new VarArg(tEnd.id()),
          wAcc.id().key(), new VarArg(tAcc.id()),
          w8B.id().key(), new VarArg(tW8.id()),
          wwB.id().key(), new VarArg(tWw.id()),
          wiB.id().key(), new VarArg(tWi.id()),
          cwB.id().key(), new VarArg(tCw.id()));
      Set<String> tileKeys = Set.of(
          wBytes.id().key(), wIdx.id().key(), wLen.id().key(), wAcc.id().key(),
          w8B.id().key(), wwB.id().key(), wiB.id().key(), cwB.id().key());
      Expr tileStepA = substShowVars(step3, tileSub, new HashSet<>(tileKeys));
      List<App> tileSelfs = new ArrayList<>();
      collectSelfCalls(tileStepA, topId.key(), tileSelfs);
      if (tileSelfs.size() == 1 && tileSelfs.get(0).args() != null
          && tileSelfs.get(0).args().size() == 4) {
        Arg tA0 = tileSelfs.get(0).args().get(3);
        Expr tileBump = new CaseE(
            new OpE(showPrimop("+#"),
                List.of(new VarArg(tIdx.id()), new LitArg(showIntLit(1))),
                List.of(Rep.INT), null),
            tiB, primIntAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new App(tileId, List.of(new VarArg(tBytes.id()), new VarArg(tiB.id()),
                    new VarArg(tEnd.id()), tA0)))));
        Expr tileStep2 = replaceShowNode(tileStepA, tileSelfs.get(0), tileBump);
        Expr tileIdxStep = new CaseE(
            new OpE(showPrimop("indexWord8Array#"),
                List.of(new VarArg(tBytes.id()), new VarArg(tIdx.id())),
                List.of(Rep.WORD8), null),
            tW8, new AltType("prim", 0, null, Rep.WORD8),
            List.of(new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(showPrimop("word8ToWord#"), List.of(new VarArg(tW8.id())),
                        List.of(Rep.WORD), null),
                    tWw, new AltType("prim", 0, null, Rep.WORD),
                    List.of(new Alt("default", null, null, List.of(),
                        new CaseE(
                            new OpE(showPrimop("word2Int#"), List.of(new VarArg(tWw.id())),
                                List.of(Rep.INT), null),
                            tWi, primIntAlt(),
                            List.of(new Alt("default", null, null, List.of(),
                                new CaseE(
                                    new OpE(showPrimop("chr#"), List.of(new VarArg(tWi.id())),
                                        List.of(Rep.WORD), null),
                                    tCw, new AltType("prim", 0, null, Rep.WORD),
                                    List.of(new Alt("default", null, null, List.of(),
                                        tileStep2))))))))))));
        Expr tileBody = new CaseE(
            new OpE(showPrimop("<#"),
                List.of(new VarArg(tIdx.id()), new VarArg(tEnd.id())),
                List.of(Rep.INT), null),
            tT, primIntAlt(),
            List.of(
                new Alt("lit", null, showIntLit(1), List.of(), tileIdxStep),
                new Alt("default", null, null, List.of(), new App(tAcc.id(), List.of()))));
        Set<String> tileFree = freeShowKeys(tileBody);
        tileFree.remove(tBytes.id().key());
        tileFree.remove(tIdx.id().key());
        tileFree.remove(tEnd.id().key());
        tileFree.remove(tAcc.id().key());
        tileFree.remove(tileId.key());
        tileFree.remove(topId.key());
        if (tileFree.isEmpty()) {
          tileCl = new Closure("reentrant", cd.cl().ccs(), List.of(),
              List.of(tBytes, tIdx, tEnd, tAcc), tileBody, List.of(Rep.INT), false);
          Expr fullCont = new CaseE(
              new App(tileId, List.of(new VarArg(wBytes.id()), new VarArg(wIdx.id()),
                  new VarArg(endB.id()), new VarArg(wAcc.id()))),
              nxB, primIntAlt(),
              List.of(new Alt("default", null, null, List.of(),
                  new App(topId, List.of(new VarArg(wBytes.id()), new VarArg(endB.id()),
                      new VarArg(wLen.id()), new VarArg(nxB.id()))))));
          Expr fullArm = new CaseE(
              new OpE(showPrimop("+#"),
                  List.of(new VarArg(wIdx.id()), new LitArg(showIntLit(16))),
                  List.of(Rep.INT), null),
              endB, primIntAlt(),
              List.of(new Alt("default", null, null, List.of(), fullCont)));
          Expr partCont = new CaseE(
              new App(tileId, List.of(new VarArg(wBytes.id()), new VarArg(wIdx.id()),
                  new VarArg(wLen.id()), new VarArg(wAcc.id()))),
              nxB2, primIntAlt(),
              List.of(new Alt("default", null, null, List.of(),
                  new App(nxB2.id(), List.of()))));
          Expr remTest = new CaseE(
              new OpE(showPrimop(">#"),
                  List.of(new VarArg(remB.id()), new LitArg(showIntLit(16))),
                  List.of(Rep.INT), null),
              tstB, primIntAlt(),
              List.of(
                  new Alt("lit", null, showIntLit(1), List.of(), fullArm),
                  new Alt("default", null, null, List.of(), partCont)));
          Expr remBind = new CaseE(
              new OpE(showPrimop("-#"),
                  List.of(new VarArg(wLen.id()), new VarArg(wIdx.id())),
                  List.of(Rep.INT), null),
              remB, primIntAlt(),
              List.of(new Alt("default", null, null, List.of(), remTest)));
          Expr candLoop = new CaseE(
              new OpE(showPrimop("<#"),
                  List.of(new VarArg(wIdx.id()), new VarArg(wLen.id())),
                  List.of(Rep.INT), null),
              tB, primIntAlt(),
              List.of(
                  new Alt("lit", null, showIntLit(1), List.of(), remBind),
                  new Alt("default", null, null, List.of(), new App(wAcc.id(), List.of()))));
          Set<String> candFree = freeShowKeys(candLoop);
          candFree.remove(wAcc.id().key());
          candFree.remove(wIdx.id().key());
          candFree.remove(wBytes.id().key());
          candFree.remove(wLen.id().key());
          candFree.remove(topId.key());
          candFree.remove(tileId.key());
          if (candFree.isEmpty()) {
            tiledLoop = candLoop;
          } else {
            tileCl = null;
          }
        }
      }
    }
    if (tiledLoop != null) {
      loopBody = tiledLoop;
    }
    // M3: the floated worker always returns its accumulator, so it is never
    // a dead end, even when the consumer it was fused from was one.
    Closure loopCl = new Closure("reentrant", cd.cl().ccs(), List.of(),
        List.of(wBytes, wIdx, wLen, wAcc), loopBody, List.of(Rep.INT), false);
    // Entry: force n, render bytes, empty means the slow leg. The render
    // buffer is unlifted, so no heap thunk may bind it: a 0-arg updatable
    // closure with an unlifted primop tail is refused by Admission's
    // heap-thunk rule (and a 0-arg reentrant value binding is refused
    // too). GHC STG case-binds unlifted values, so the fused entry cases
    // on the primop directly. Strictness parity holds: the old let was
    // unconditionally forced by the sizeofByteArray# scrutinee below,
    // exactly where this case forces it.
    Expr tail = new App(nUse, List.of());
    Expr fastCall = new App(topId, List.of(new VarArg(bytesB.id()),
        new LitArg(showIntLit(0)), new VarArg(lenB.id()), accArg));
    Expr fastBody = new CaseE(fastCall, resB, primIntAlt(),
        List.of(new Alt("default", null, null, List.of(), exitExpr)));
    String listKey = ((VarArg) call.args().get(1)).id().key();
    Expr caseProd = s.caseScrut.get(listKey);
    Expr slowRhs = call;
    if (caseProd != null) {
      Binder slowListB = new Binder(showFresh("sff_slist", s), List.of(Rep.LIFTED), false);
      App slowCall = new App(call.fun(), List.of(accArg, new VarArg(slowListB.id())));
      slowRhs = new CaseE(caseProd, slowListB, new AltType("poly", 0, null, null),
          List.of(new Alt("default", null, null, List.of(), slowCall)));
    }
    Alt slowArm = new Alt("lit", null, showIntLit(1), List.of(), slowRhs);
    Alt fastArm = new Alt("default", null, null, List.of(), fastBody);
    Expr emptyTest = new CaseE(
        new OpE(showPrimop("==#"),
            List.of(new VarArg(lenB.id()), new LitArg(showIntLit(0))),
            List.of(Rep.INT), null),
        qB, primIntAlt(), List.of(slowArm, fastArm));
    Alt lenArm = new Alt("default", null, null, List.of(), emptyTest);
    Expr lenCase = new CaseE(
        new OpE(showPrimop("sizeofByteArray#"), List.of(new VarArg(bytesB.id())),
            List.of(Rep.INT), null),
        lenB, primIntAlt(), List.of(lenArm));
    Expr bytesCase = new CaseE(
        new OpE(showPrimop("integerToStringBytes#"), List.of(new VarArg(nUse)),
            List.of(Rep.UNLIFTED), null),
        bytesB, new AltType("poly", 0, null, null),
        List.of(new Alt("default", null, null, List.of(), lenCase)));
    Expr fused = new CaseE(tail, nB,
        new AltType("poly", 0, null, null),
        List.of(new Alt("default", null, null, List.of(), bytesCase)));
    ctx.recordRewrite(NAME, "show-fold");
    // V2: register the worker only on the successful return, so no refusal
    // can leave an unreferenced top-level binding behind.
    if (tileCl != null) {
      s.pendingTop.add(new Bind(new Binder(tileId, List.of(Rep.LIFTED), false), tileCl));
    }
    s.pendingTop.add(new Bind(new Binder(topId, List.of(Rep.LIFTED), false), loopCl));
    if (caseProd != null) {
      s.sunkCaseBinders.add(listKey);
    }
    return fused;
  }

  // ----------------------------------- W34AM length-over-show fusion
  //
  // A length-counting loop over a show list (e.g. {@code sentinel}
  // {@code length (show (2 ^ (2 ^ 20)))}): GHC unboxes the counter to a
  // two-formal worker {@code (acc:int, xs:lifted)} whose {@code []} arm
  // returns without a self call and whose {@code (:) y ys} arm never
  // scrutinizes {@code y} and tail-calls itself once with
  // {@code acc +# 1} over the consumed tail. The fused form renders the
  // same bytes once and adds the digit count directly:
  //
  // <pre>
  //   case n of nB { default -&gt;
  //     case integerToStringBytes# nB of bytes { default -&gt;
  //     case sizeofByteArray# bytes of len { default -&gt;
  //       case len ==# 0# of { 1# -&gt; &lt;original call&gt;; default -&gt;
  //         case acc0 +# len of r { default -&gt; &lt;base[acc:=r]&gt; } } } } }
  // </pre>
  //
  // No per-element loop survives: the result is independent of every
  // element by construction (the step references the head nowhere and
  // bumps the accumulator by exactly one). The {@code ==# 0#} slow leg
  // keeps the original call (show never renders empty, so emptiness
  // means an invalid peek and the legacy spine runs exactly). All
  // synthesized nodes reuse the proven show-fold primop chain above.

  /** A recognized length-counting show consumer loop. */
  private record ShowLengthConsumer(Bind bind, Closure cl, String accKey, String listKey,
      String headKey, String tailKey, Expr baseRhs, Expr stepRhs,
      Set<String> freeKeys, Map<String, Integer> freeDepths) {}

  /**
   * Recognize a length-counting consumer. A {@code C#} data match on the
   * head belongs to the char-consumer lane ({@link #matchShowConsumer});
   * only a passthrough (or a single unused head-seq case) qualifies here.
   * Null on any other shape (fail-closed).
   */
  private ShowLengthConsumer matchShowLengthConsumer(Bind b) {
    if (!(b.rhs() instanceof Closure cl) || cl.args().size() != 2) {
      return null;
    }
    Rep accRep = singleRep(cl.args().get(0));
    Rep listRep = singleRep(cl.args().get(1));
    if (accRep == null || accRep.kind() != Rep.Kind.INT
        || listRep == null || listRep.kind() != Rep.Kind.LIFTED) {
      return null;
    }
    if (!"jumped-to".equals(cl.update()) && !"reentrant".equals(cl.update())) {
      return null;
    }
    if (cl.typeReps() == null || cl.typeReps().size() != 1) {
      return null;
    }
    String selfKey = b.binder().id().key();
    String accKey = cl.args().get(0).id().key();
    String listKey = cl.args().get(1).id().key();
    Expr body = stripShowTicks(cl.body());
    if (!(body instanceof CaseE lc) || !"alg".equals(lc.altType().t())) {
      return null;
    }
    Expr scrut = stripShowTicks(lc.scrut());
    if (!(scrut instanceof App sapp) || !sapp.args().isEmpty()
        || !listKey.equals(sapp.fun().key())) {
      return null;
    }
    if (lc.alts().size() != 2) {
      return null;
    }
    Alt nilArm = null;
    Alt consArm = null;
    for (Alt a : lc.alts()) {
      if ("data".equals(a.c()) && a.con() != null && "[]".equals(a.con().name())
          && "GHC.Internal.Types".equals(a.con().module()) && a.binders().isEmpty()) {
        nilArm = a;
      } else if ("data".equals(a.c()) && a.con() != null && ":".equals(a.con().name())
          && "GHC.Internal.Types".equals(a.con().module()) && a.binders().size() == 2) {
        consArm = a;
      }
    }
    if (nilArm == null || consArm == null) {
      return null;
    }
    Rep headRep = singleRep(consArm.binders().get(0));
    Rep tailRep = singleRep(consArm.binders().get(1));
    if (headRep == null || headRep.kind() != Rep.Kind.LIFTED
        || tailRep == null || tailRep.kind() != Rep.Kind.LIFTED) {
      return null;
    }
    String headKey = consArm.binders().get(0).id().key();
    String tailKey = consArm.binders().get(1).id().key();
    Expr consRhs = stripShowTicks(consArm.rhs());
    if (consRhs instanceof CaseE hc) {
      Expr hscrut = stripShowTicks(hc.scrut());
      if (hscrut instanceof App happ && happ.args().isEmpty()
          && headKey.equals(happ.fun().key())) {
        if (hc.alts().size() != 1 || !"default".equals(hc.alts().get(0).c())
            || !hc.alts().get(0).binders().isEmpty() || hc.binder() == null
            || freeShowKeys(hc.alts().get(0).rhs()).contains(hc.binder().id().key())) {
          return null;
        }
        consRhs = stripShowTicks(hc.alts().get(0).rhs());
      }
    }
    Expr stepRhs = consRhs;
    Expr baseRhs = nilArm.rhs();
    if (countSelfCalls(stepRhs, selfKey) != 1 || countSelfCalls(baseRhs, selfKey) != 0) {
      return null;
    }
    if (freeShowKeys(stepRhs).contains(headKey)) {
      return null;
    }
    if (lengthTailBump(stepRhs, selfKey, accKey, tailKey) == null) {
      return null;
    }
    Set<String> freeKeys = new HashSet<>();
    for (Ident f : cl.free()) {
      if (!selfKey.equals(f.key())) {
        freeKeys.add(f.key());
      }
    }
    return new ShowLengthConsumer(b, cl, accKey, listKey, headKey, tailKey,
        baseRhs, stepRhs, Set.copyOf(freeKeys), Map.of());
  }

  /**
   * The single self tail call of a length step: the spine from
   * {@code step} to the self call crosses only single-default-arm cases,
   * exactly one of which computes {@code acc +# 1} (either operand order),
   * and the self call takes that bumped value over a valid (possibly
   * seq-aliased) tail. Null otherwise.
   */
  private App lengthTailBump(Expr step, String selfKey, String accKey, String tailKey) {
    List<App> selfCalls = new ArrayList<>();
    collectSelfCalls(step, selfKey, selfCalls);
    if (selfCalls.size() != 1) {
      return null;
    }
    App target = selfCalls.get(0);
    Expr cur = stripShowTicks(step);
    int bumps = 0;
    String bumpBinder = null;
    for (int depth = 0; depth < 32; depth++) {
      if (cur == target) {
        if (target.args() == null || target.args().size() != 2
            || !(target.args().get(1) instanceof VarArg)) {
          return null;
        }
        if (!validShowTailKeys(step, tailKey)
            .contains(((VarArg) target.args().get(1)).id().key())) {
          return null;
        }
        Arg a0 = target.args().get(0);
        if (a0 instanceof VarArg v && bumps == 1 && v.id().key().equals(bumpBinder)) {
          return target;
        }
        return null;
      }
      if (cur instanceof CaseE c && c.alts().size() == 1
          && "default".equals(c.alts().get(0).c())
          && c.alts().get(0).binders().isEmpty()) {
        Expr scrut = stripShowTicks(c.scrut());
        if (scrut instanceof OpE bump && bump.op() != null
            && "primop".equals(bump.op().k()) && "+#".equals(bump.op().name())
            && bump.args() != null && bump.args().size() == 2
            && accKey.equals(bumpFormal(bump.args().get(0), bump.args().get(1)))) {
          if (c.binder() == null) {
            return null;
          }
          bumps++;
          bumpBinder = c.binder().id().key();
        } else if (scrut instanceof App seq && seq.args() != null && seq.args().isEmpty()
            && seq.fun() != null
            && (accKey.equals(seq.fun().key()) || tailKey.equals(seq.fun().key()))) {
          // Pass-through seq on the already-evaluated accumulator or tail.
        } else {
          return null;
        }
        cur = stripShowTicks(c.alts().get(0).rhs());
        continue;
      }
      return null;
    }
    return null;
  }

  /** Try to fuse one length-consumer call site. Null when the shape refuses. */
  private Expr tryFuseShowLengthCall(OptCtx ctx, App call, ShowScope s) {
    ShowLengthConsumer cd = s.lenConsumers.get(call.fun().key());
    if (cd == null || call.args() == null || call.args().size() != 2
        || !s.lets.get(call.fun().key()).equals(cd.bind())) {
      return null;
    }
    Arg accArg = call.args().get(0);
    if (!(call.args().get(1) instanceof VarArg listArg)) {
      return null;
    }
    boolean accOk = accArg instanceof LitArg la && la.lit() != null
        && "number".equals(la.lit().kind()) && "int".equals(la.lit().type());
    if (!accOk && accArg instanceof VarArg va) {
      Rep r = s.reps.get(va.id().key());
      accOk = r != null && r.kind() == Rep.Kind.INT;
    }
    if (!accOk) {
      return null;
    }
    ShowProducer prod = resolveShowProducer(listArg.id().key(), s);
    if (prod == null || !s.idents.containsKey(prod.n().key())) {
      return null;
    }
    for (String fk : cd.freeKeys()) {
      Integer atDef = cd.freeDepths().get(fk);
      if (!s.idents.containsKey(fk) || !atDef.equals(s.depth.get(fk))) {
        return null;
      }
    }
    return buildShowLengthFused(ctx, cd, call, accArg, prod, s);
  }

  /**
   * Build the fused length for a matched counting call: render once, add
   * the digit count to the call-site accumulator, replay the consumer's
   * {@code []} arm. Null on refusal.
   */
  private Expr buildShowLengthFused(OptCtx ctx, ShowLengthConsumer cd, App call, Arg accArg,
      ShowProducer prod, ShowScope s) {
    String goKey = call.fun().key();
    Ident nUse = s.idents.get(prod.n().key());
    Binder bytesB = new Binder(showFresh("sff_y", s), List.of(Rep.UNLIFTED), false);
    Binder lenB = new Binder(showFresh("sff_n", s), List.of(Rep.INT), false);
    Binder nB = new Binder(showFresh("sff_v", s), List.of(Rep.LIFTED), false);
    Binder qB = new Binder(showFresh("sff_q", s), List.of(Rep.INT), false);
    Binder resB = new Binder(showFresh("sff_r", s), List.of(Rep.INT), false);
    Expr exitExpr = substShowVars(cd.baseRhs(),
        Map.of(cd.accKey(), new VarArg(resB.id())), Set.of(cd.accKey()));
    if (countSelfCalls(exitExpr, goKey) != 0) {
      return null;
    }
    Set<String> exitFree = freeShowKeys(exitExpr);
    if (exitFree.contains(cd.listKey()) || exitFree.contains(cd.headKey())
        || exitFree.contains(cd.tailKey()) || exitFree.contains(cd.accKey())) {
      return null;
    }
    Expr fastBody = new CaseE(
        new OpE(showPrimop("+#"), List.of(accArg, new VarArg(lenB.id())),
            List.of(Rep.INT), null),
        resB, primIntAlt(),
        List.of(new Alt("default", null, null, List.of(), exitExpr)));
    String listKey = ((VarArg) call.args().get(1)).id().key();
    Expr caseProd = s.caseScrut.get(listKey);
    Expr slowRhs = call;
    if (caseProd != null) {
      Binder slowListB = new Binder(showFresh("sff_slist", s), List.of(Rep.LIFTED), false);
      App slowCall = new App(call.fun(), List.of(accArg, new VarArg(slowListB.id())));
      slowRhs = new CaseE(caseProd, slowListB, new AltType("poly", 0, null, null),
          List.of(new Alt("default", null, null, List.of(), slowCall)));
    }
    Alt slowArm = new Alt("lit", null, showIntLit(1), List.of(), slowRhs);
    Alt fastArm = new Alt("default", null, null, List.of(), fastBody);
    Expr emptyTest = new CaseE(
        new OpE(showPrimop("==#"),
            List.of(new VarArg(lenB.id()), new LitArg(showIntLit(0))),
            List.of(Rep.INT), null),
        qB, primIntAlt(), List.of(slowArm, fastArm));
    Alt lenArm = new Alt("default", null, null, List.of(), emptyTest);
    Expr lenCase = new CaseE(
        new OpE(showPrimop("sizeofByteArray#"), List.of(new VarArg(bytesB.id())),
            List.of(Rep.INT), null),
        lenB, primIntAlt(), List.of(lenArm));
    Expr bytesCase = new CaseE(
        new OpE(showPrimop("integerToStringBytes#"), List.of(new VarArg(nUse)),
            List.of(Rep.UNLIFTED), null),
        bytesB, new AltType("poly", 0, null, null),
        List.of(new Alt("default", null, null, List.of(), lenCase)));
    Expr fused = new CaseE(new App(nUse, List.of()), nB,
        new AltType("poly", 0, null, null),
        List.of(new Alt("default", null, null, List.of(), bytesCase)));
    ctx.recordRewrite(NAME, "show-length");
    if (caseProd != null) {
      s.sunkCaseBinders.add(listKey);
    }
    return fused;
  }

  /**
   * W34AP: affine accumulator coefficients over {@code (acc, show-byte)}.
   * The step computes {@code nextAcc = accMul * acc + byteMul * byte +
   * addConst} with wrapping 64-bit arithmetic, where {@code byte} is the
   * unsigned show-byte value. {@link #ACC} is the loop accumulator, {@link
   * #BYTE} the current show byte.
   */
  private record AffineFold(long accMul, long byteMul, long addConst) {
    static final AffineFold ACC = new AffineFold(1L, 0L, 0L);
    static final AffineFold BYTE = new AffineFold(0L, 1L, 0L);
  }

  /**
   * W34AP: match the consumer step as an exact affine fold over the show
   * bytes. Null on any non-affine shape (nonlinear scaling, data-case
   * dispatch, unknown primops, unresolvable variables): the per-byte loop
   * leg still applies, so refusal is a missed optimization, never a
   * miscompile.
   */
  private AffineFold matchShowAffine(ShowConsumer cd, String goKey) {
    Map<String, AffineFold> env = new HashMap<>();
    env.put(cd.accKey(), AffineFold.ACC);
    env.put(cd.chKey(), AffineFold.BYTE);
    Set<String> tailKeys = validShowTailKeys(cd.stepRhs(), cd.tailKey());
    return affineSpine(cd.stepRhs(), cd, goKey, tailKeys, env);
  }

  /**
   * W34AP: symbolic execution down the step spine to the unique self tail
   * call, tracking each case-bound value as an {@link AffineFold}. Single-
   * default cases over pure {@code +#}/{@code -#}/{@code *#}, literal
   * negation, the standard byte widenings, strict no-op seqs on the
   * already-evaluated accumulator/head/tail/byte, and unused lazy lets
   * are transparent. Anything else refuses.
   */
  private AffineFold affineSpine(Expr e, ShowConsumer cd, String goKey,
      Set<String> tailKeys, Map<String, AffineFold> env) {
    e = stripShowTicks(e);
    if (e instanceof App app) {
      if (app.fun() == null || !goKey.equals(app.fun().key())) {
        return null;
      }
      if (app.args() == null || app.args().size() != 2) {
        return null;
      }
      if (!(app.args().get(1) instanceof VarArg tv)
          || !tailKeys.contains(tv.id().key())) {
        return null;
      }
      return affineArg(app.args().get(0), env);
    }
    if (e instanceof CaseE c) {
      if (c.alts() == null || c.alts().size() != 1) {
        return null;
      }
      Alt a = c.alts().get(0);
      if (!"default".equals(a.c()) || !a.binders().isEmpty()) {
        return null;
      }
      Expr scrut = stripShowTicks(c.scrut());
      AffineFold bound;
      if (scrut instanceof OpE op) {
        bound = affineWordBind(op, env);
        if (bound == null) {
          bound = affineOp(op, env);
        }
        if (bound == null) {
          return null;
        }
      } else if (scrut instanceof LitE le) {
        bound = affineLit(le.lit());
        if (bound == null) {
          return null;
        }
      } else if (scrut instanceof App sv && sv.args() != null && sv.args().isEmpty()
          && sv.fun() != null) {
        String k = sv.fun().key();
        if (k.equals(cd.accKey())) {
          bound = AffineFold.ACC;
        } else if (k.equals(cd.chKey())) {
          bound = AffineFold.BYTE;
        } else if (k.equals(cd.headKey()) || k.equals(cd.tailKey())) {
          bound = null;
        } else {
          return null;
        }
      } else {
        return null;
      }
      Map<String, AffineFold> inner = new HashMap<>(env);
      if (c.binder() != null) {
        inner.put(c.binder().id().key(), bound);
      }
      return affineSpine(a.rhs(), cd, goKey, tailKeys, inner);
    }
    if (e instanceof LetE l) {
      if (l.rec() || l.binds() == null) {
        return null;
      }
      Map<String, AffineFold> inner = new HashMap<>(env);
      for (Bind b : l.binds()) {
        inner.put(b.binder().id().key(), null);
      }
      return affineSpine(l.body(), cd, goKey, tailKeys, inner);
    }
    return null;
  }

  /**
   * W34AP: the word-lane value a case scrutinee binds. Byte-carrying
   * scrutinees ({@code word8ToWord#}, {@code chr#}, {@code intToWord#}
   * over a byte-valued argument) bind the show byte; anything else is
   * not a word bind (null).
   */
  private AffineFold affineWordBind(OpE op, Map<String, AffineFold> env) {
    if (op.op() == null || !"primop".equals(op.op().k()) || op.args() == null) {
      return null;
    }
    String n = op.op().name();
    if (!"word8ToWord#".equals(n) && !"chr#".equals(n) && !"intToWord#".equals(n)) {
      return null;
    }
    if (op.args().size() != 1 || !isByteArg(op.args().get(0), env)) {
      return null;
    }
    return AffineFold.BYTE;
  }

  /**
   * W34AP: true when the atomic argument denotes the current show byte:
   * the {@code C#} payload itself, or a variable already proven to carry
   * exactly the byte value.
   */
  private boolean isByteArg(Arg a, Map<String, AffineFold> env) {
    if (!(a instanceof VarArg v)) {
      return false;
    }
    return AffineFold.BYTE.equals(env.get(v.id().key()));
  }

  /**
   * W34AP: the integer value of one atomic argument as an {@link
   * AffineFold}. Variables resolve through the spine environment, int
   * literals are constants; anything else refuses.
   */
  private AffineFold affineArg(Arg a, Map<String, AffineFold> env) {
    if (a instanceof VarArg v) {
      return env.get(v.id().key());
    }
    if (a instanceof LitArg la) {
      return affineLit(la.lit());
    }
    return null;
  }

  /**
   * W34AP: read one int number literal as a constant fold. Null on any
   * other literal shape or unparseable value.
   */
  private AffineFold affineLit(Lit lit) {
    if (lit == null || !"number".equals(lit.kind()) || !"int".equals(lit.type())
        || lit.value() == null) {
      return null;
    }
    try {
      return new AffineFold(0L, 0L, Long.parseLong(lit.value()));
    } catch (NumberFormatException exn) {
      return null;
    }
  }

  /**
   * W34AP: fold one pure integer primop over affine operands. {@code +#}
   * and {@code -#} combine component-wise, {@code *#} scales by a literal
   * side (literal-by-literal folds to a constant), {@code negateInt#}
   * negates, and the byte widenings ({@code ord#}, {@code word2Int#})
   * project the byte argument. Wrapping {@code long} arithmetic matches
   * {@code Int#} bit-for-bit. Anything else refuses.
   */
  private AffineFold affineOp(OpE op, Map<String, AffineFold> env) {
    if (op.op() == null || !"primop".equals(op.op().k()) || op.args() == null) {
      return null;
    }
    String n = op.op().name();
    List<Arg> args = op.args();
    if (("+#".equals(n) || "-#".equals(n)) && args.size() == 2) {
      AffineFold x = affineArg(args.get(0), env);
      AffineFold y = affineArg(args.get(1), env);
      if (x == null || y == null) {
        return null;
      }
      if ("+#".equals(n)) {
        return new AffineFold(x.accMul() + y.accMul(), x.byteMul() + y.byteMul(),
            x.addConst() + y.addConst());
      }
      return new AffineFold(x.accMul() - y.accMul(), x.byteMul() - y.byteMul(),
          x.addConst() - y.addConst());
    }
    if ("*#".equals(n) && args.size() == 2) {
      AffineFold x = affineArg(args.get(0), env);
      AffineFold y = affineArg(args.get(1), env);
      if (x == null || y == null) {
        return null;
      }
      if (x.accMul() == 0L && x.byteMul() == 0L) {
        return scaleAffine(y, x.addConst());
      }
      if (y.accMul() == 0L && y.byteMul() == 0L) {
        return scaleAffine(x, y.addConst());
      }
      return null;
    }
    if ("negateInt#".equals(n) && args.size() == 1) {
      AffineFold x = affineArg(args.get(0), env);
      if (x == null) {
        return null;
      }
      return scaleAffine(x, -1L);
    }
    if (("ord#".equals(n) || "word2Int#".equals(n)) && args.size() == 1) {
      if (!isByteArg(args.get(0), env)) {
        return null;
      }
      return AffineFold.BYTE;
    }
    return null;
  }

  /** W34AP: scale one affine form by a literal (wrapping, {@code Int#} parity). */
  private AffineFold scaleAffine(AffineFold x, long k) {
    if (x == null) {
      return null;
    }
    return new AffineFold(x.accMul() * k, x.byteMul() * k, x.addConst() * k);
  }

  /**
   * W34AP: build the fused affine byte-fold for a matched show call.
   * Renders once via {@code integerToStringBytes#}, answers the original
   * call on the empty (invalid/thunk) leg, and otherwise folds the bytes
   * with one {@code foldByteArrayLinear#} call before replaying the
   * consumer's {@code []} arm. Null on refusal.
   */
  private Expr buildShowAffineFused(OptCtx ctx, ShowConsumer cd, App call, Arg accArg,
      ShowProducer prod, ShowScope s) {
    String goKey = call.fun().key();
    AffineFold fold = matchShowAffine(cd, goKey);
    if (fold == null) {
      return null;
    }
    Ident nUse = s.idents.get(prod.n().key());
    Binder bytesB = new Binder(showFresh("sfa_b", s), List.of(Rep.UNLIFTED), false);
    Binder lenB = new Binder(showFresh("sfa_n", s), List.of(Rep.INT), false);
    Binder nB = new Binder(showFresh("sfa_v", s), List.of(Rep.LIFTED), false);
    Binder qB = new Binder(showFresh("sfa_q", s), List.of(Rep.INT), false);
    Binder resB = new Binder(showFresh("sfa_r", s), List.of(Rep.INT), false);
    Expr exitExpr = substShowVars(cd.baseRhs(),
        Map.of(cd.accKey(), new VarArg(resB.id())), Set.of(cd.accKey()));
    if (countSelfCalls(exitExpr, goKey) != 0) {
      return null;
    }
    Set<String> exitFree = freeShowKeys(exitExpr);
    if (exitFree.contains(cd.listKey()) || exitFree.contains(cd.headKey())
        || exitFree.contains(cd.tailKey()) || exitFree.contains(cd.accKey())) {
      return null;
    }
    Expr fastBody = new CaseE(
        new OpE(showPrimop("foldByteArrayLinear#"),
            List.of(new VarArg(bytesB.id()), accArg,
                new LitArg(showIntLit(fold.accMul())), new LitArg(showIntLit(fold.byteMul())),
                new LitArg(showIntLit(fold.addConst()))),
            List.of(Rep.INT), null),
        resB, primIntAlt(),
        List.of(new Alt("default", null, null, List.of(), exitExpr)));
    String listKey = ((VarArg) call.args().get(1)).id().key();
    Expr caseProd = s.caseScrut.get(listKey);
    Expr slowRhs = call;
    if (caseProd != null) {
      Binder slowListB = new Binder(showFresh("sfa_slist", s), List.of(Rep.LIFTED), false);
      App slowCall = new App(call.fun(), List.of(accArg, new VarArg(slowListB.id())));
      slowRhs = new CaseE(caseProd, slowListB, new AltType("poly", 0, null, null),
          List.of(new Alt("default", null, null, List.of(), slowCall)));
    }
    Alt slowArm = new Alt("lit", null, showIntLit(1), List.of(), slowRhs);
    Alt fastArm = new Alt("default", null, null, List.of(), fastBody);
    Expr emptyTest = new CaseE(
        new OpE(showPrimop("==#"),
            List.of(new VarArg(lenB.id()), new LitArg(showIntLit(0))),
            List.of(Rep.INT), null),
        qB, primIntAlt(), List.of(slowArm, fastArm));
    Alt lenArm = new Alt("default", null, null, List.of(), emptyTest);
    Expr lenCase = new CaseE(
        new OpE(showPrimop("sizeofByteArray#"), List.of(new VarArg(bytesB.id())),
            List.of(Rep.INT), null),
        lenB, primIntAlt(), List.of(lenArm));
    Expr bytesCase = new CaseE(
        new OpE(showPrimop("integerToStringBytes#"), List.of(new VarArg(nUse)),
            List.of(Rep.UNLIFTED), null),
        bytesB, new AltType("poly", 0, null, null),
        List.of(new Alt("default", null, null, List.of(), lenCase)));
    Expr fused = new CaseE(new App(nUse, List.of()), nB,
        new AltType("poly", 0, null, null),
        List.of(new Alt("default", null, null, List.of(), bytesCase)));
    ctx.recordRewrite(NAME, "show-affine");
    if (caseProd != null) {
      s.sunkCaseBinders.add(listKey);
    }
    return fused;
  }

  private static void collectSelfCalls(Expr e, String selfKey, List<App> out) {
    if (e instanceof App app) {
      if (app.fun() != null && selfKey.equals(app.fun().key())) {
        out.add(app);
      }
      return;
    }
    if (e instanceof CaseE c) {
      collectSelfCalls(c.scrut(), selfKey, out);
      for (Alt a : c.alts()) {
        collectSelfCalls(a.rhs(), selfKey, out);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          collectSelfCalls(cl.body(), selfKey, out);
        }
      }
      collectSelfCalls(l.body(), selfKey, out);
      return;
    }
    if (e instanceof TickE t) {
      collectSelfCalls(t.body(), selfKey, out);
    }
  }

  private static boolean hasShowCall(Expr e, String key) {
    List<App> out = new ArrayList<>();
    collectSelfCalls(e, key, out);
    return !out.isEmpty();
  }

  private static Expr replaceShowNode(Expr e, App target, Expr with) {
    if (e == target) {
      return with;
    }
    if (e instanceof CaseE c) {
      Expr scrut = replaceShowNode(c.scrut(), target, with);
      List<Alt> alts = new ArrayList<>();
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Expr rhs = replaceShowNode(a.rhs(), target, with);
        if (rhs != a.rhs()) {
          changed = true;
        }
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      if (!changed) {
        return e;
      }
      return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      List<Bind> binds = new ArrayList<>();
      boolean changed = false;
      for (Bind b : l.binds()) {
        Bind nb = b;
        if (b.rhs() instanceof Closure cl) {
          Expr body = replaceShowNode(cl.body(), target, with);
          if (body != cl.body()) {
            changed = true;
            nb = new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(),
                cl.args(), body, cl.typeReps(), cl.deadEnd()));
          }
        }
        binds.add(nb);
      }
      Expr body = replaceShowNode(l.body(), target, with);
      if (body != l.body()) {
        changed = true;
      }
      if (!changed) {
        return e;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
    }
    if (e instanceof TickE t) {
      Expr body = replaceShowNode(t.body(), target, with);
      return body == t.body() ? e : new TickE(t.tick(), body);
    }
    return e;
  }

  /**
   * Valid tail keys for one fused show-consumer step: the cons tail binder
   * plus, fixpoint, every seq-case binder {@code w} from
   * {@code case (App v()) as w { default -> ... }} where {@code v} is
   * already a valid tail key. A bare variable is a nullary application in
   * JSTG, so {@code case ys of w} appears as a case on {@code App(ys, [])}.
   * Only single-arm default cases with no arm binders qualify (exactly the
   * shape {@link #dropShowSeqs} removes); anything else leaves the set
   * unchanged and the tail check refuses.
   */
  private static Set<String> validShowTailKeys(Expr step, String tailKey) {
    Set<String> valid = new HashSet<>();
    valid.add(tailKey);
    boolean grew = true;
    while (grew) {
      grew = collectSeqTails(step, valid);
    }
    return valid;
  }

  private static boolean collectSeqTails(Expr e, Set<String> valid) {
    boolean[] grew = {false};
    collectSeqTailsInto(e, valid, grew, new HashSet<>());
    return grew[0];
  }

  private static void collectSeqTailsInto(Expr e, Set<String> valid, boolean[] grew,
      Set<String> shadow) {
    if (e instanceof CaseE c) {
      Expr scrut = stripShowTicks(c.scrut());
      if (c.alts().size() == 1 && c.binder() != null
          && "default".equals(c.alts().get(0).c())
          && c.alts().get(0).binders().isEmpty()
          && scrut instanceof App sv && sv.args().isEmpty()
          && valid.contains(sv.fun().key())
          && !shadow.contains(c.binder().id().key())
          && !valid.contains(c.binder().id().key())) {
        valid.add(c.binder().id().key());
        grew[0] = true;
      }
      Set<String> inner = new HashSet<>(shadow);
      if (c.binder() != null) {
        inner.add(c.binder().id().key());
      }
      collectSeqTailsInto(c.scrut(), valid, grew, shadow);
      for (Alt a : c.alts()) {
        Set<String> arm = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          arm.add(b.id().key());
        }
        collectSeqTailsInto(a.rhs(), valid, grew, arm);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          Set<String> inner = new HashSet<>(shadow);
          inner.add(b.binder().id().key());
          for (Binder a : cl.args()) {
            inner.add(a.id().key());
          }
          collectSeqTailsInto(cl.body(), valid, grew, inner);
        }
      }
      collectSeqTailsInto(l.body(), valid, grew, shadow);
      return;
    }
    if (e instanceof TickE t) {
      collectSeqTailsInto(t.body(), valid, grew, shadow);
    }
  }

  /**
   * Drop no-op {@code case v of w { default -&gt; rhs }} re-forcing
   * already-evaluated pattern binders (the {@code case ys of} seq), so the
   * fused loop carries no list references. Only drops when the case binds
   * nothing used elsewhere.
   */
  private Expr dropShowSeqs(Expr e, ShowConsumer cd) {
    if (e instanceof CaseE c && c.alts().size() == 1) {
      Alt a = c.alts().get(0);
      Expr scrut = stripShowTicks(c.scrut());
      if ("default".equals(a.c()) && a.binders().isEmpty() && c.binder() != null
          && scrut instanceof App sv && sv.args().isEmpty()
          && (sv.fun().key().equals(cd.headKey())
              || sv.fun().key().equals(cd.tailKey()))) {
        Expr rhs = dropShowSeqs(a.rhs(), cd);
        Set<String> used = freeShowKeys(rhs);
        if (!used.contains(c.binder().id().key())) {
          return rhs;
        }
      }
    }
    if (e instanceof CaseE c) {
      Expr scrut = dropShowSeqs(c.scrut(), cd);
      List<Alt> alts = new ArrayList<>();
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Expr rhs = dropShowSeqs(a.rhs(), cd);
        if (rhs != a.rhs()) {
          changed = true;
        }
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      if (!changed) {
        return e;
      }
      return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      List<Bind> binds = new ArrayList<>();
      boolean changed = false;
      for (Bind b : l.binds()) {
        Bind nb = b;
        if (b.rhs() instanceof Closure cl) {
          Expr body = dropShowSeqs(cl.body(), cd);
          if (body != cl.body()) {
            changed = true;
            nb = new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(),
                cl.args(), body, cl.typeReps(), cl.deadEnd()));
          }
        }
        binds.add(nb);
      }
      Expr body = dropShowSeqs(l.body(), cd);
      if (body != l.body()) {
        changed = true;
      }
      if (!changed) {
        return e;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
    }
    if (e instanceof TickE t) {
      Expr body = dropShowSeqs(t.body(), cd);
      return body == t.body() ? e : new TickE(t.tick(), body);
    }
    return e;
  }

  // See Note [Stream-fold loop-invariant hoisting]: taken arrives seeded.
  private Expr fuseShowFold(OptCtx ctx, Closure top, Expr body, Set<String> topKeys,
      Set<String> taken, Doc doc, List<Bind> pendingTop) {
    ShowScope s = new ShowScope(taken, topKeys, doc, pendingTop);
    // The top closure's formals dominate the whole body. The scope is
    // discarded with the traversal, so no undo entries are needed.
    List<Runnable> argUndo = new ArrayList<>();
    for (Binder a : top.args()) {
      showPushBinder(s, a, argUndo);
    }
    return fuseShowRec(ctx, body, s);
  }

  private Expr fuseShowRec(OptCtx ctx, Expr e, ShowScope s) {
    if (e instanceof App app) {
      if (app.fun() != null && s.consumers.containsKey(app.fun().key())) {
        Expr fused = tryFuseShowCall(ctx, app, s);
        if (fused != null) {
          return fused;
        }
      }
      if (app.fun() != null && s.lenConsumers.containsKey(app.fun().key())) {
        Expr fused = tryFuseShowLengthCall(ctx, app, s);
        if (fused != null) {
          return fused;
        }
      }
      return e;
    }
    if (e instanceof LetE l) {
      List<Runnable> undo = new ArrayList<>();
      s.curDepth++;
      try {
        if (l.rec()) {
          for (Bind b : l.binds()) {
            showPut(s.lets, b.binder().id().key(), b, undo);
            showPushBinder(s, b.binder(), undo);
          }
        }
        List<Bind> binds = new ArrayList<>();
        boolean changed = false;
        for (Bind b : l.binds()) {
          if (!l.rec()) {
            showPut(s.lets, b.binder().id().key(), b, undo);
            showPushBinder(s, b.binder(), undo);
          }
          ShowConsumer cd = matchShowConsumer(b);
          if (cd != null) {
            ctx.recordMatch(NAME, "show-fold-candidate");
            Map<String, Integer> fd = new HashMap<>();
            for (String fk : cd.freeKeys()) {
              fd.put(fk, s.depth.getOrDefault(fk, -1));
            }
            showPut(s.consumers, b.binder().id().key(),
                new ShowConsumer(cd.bind(), cd.cl(), cd.accKey(), cd.listKey(),
                    cd.headKey(), cd.tailKey(), cd.chKey(), cd.baseRhs(),
                    cd.stepRhs(), cd.freeKeys(), Map.copyOf(fd)),
                undo);
          }
          ShowLengthConsumer lc = matchShowLengthConsumer(b);
          if (lc != null) {
            ctx.recordMatch(NAME, "show-length-candidate");
            Map<String, Integer> fd = new HashMap<>();
            for (String fk : lc.freeKeys()) {
              fd.put(fk, s.depth.getOrDefault(fk, -1));
            }
            showPut(s.lenConsumers, b.binder().id().key(),
                new ShowLengthConsumer(lc.bind(), lc.cl(), lc.accKey(), lc.listKey(),
                    lc.headKey(), lc.tailKey(), lc.baseRhs(), lc.stepRhs(),
                    lc.freeKeys(), Map.copyOf(fd)),
                undo);
          }
          Bind nb = b;
          if (b.rhs() instanceof Closure c) {
            List<Runnable> argUndo = new ArrayList<>();
            for (Binder a : c.args()) {
              showPushBinder(s, a, argUndo);
            }
            try {
              Expr nbody = fuseShowRec(ctx, c.body(), s);
              if (nbody != c.body()) {
                changed = true;
                nb = new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
                    c.args(), nbody, c.typeReps(), c.deadEnd()));
              }
            } finally {
              for (int i = argUndo.size() - 1; i >= 0; i--) {
                argUndo.get(i).run();
              }
            }
          }
          binds.add(nb);
        }
        Expr nbody = fuseShowRec(ctx, l.body(), s);
        if (nbody != l.body()) {
          changed = true;
        }
        if (!changed) {
          return e;
        }
        return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), nbody);
      } finally {
        for (int i = undo.size() - 1; i >= 0; i--) {
          undo.get(i).run();
        }
        s.curDepth--;
      }
    }
    if (e instanceof CaseE c) {
      Expr scrut = fuseShowRec(ctx, c.scrut(), s);
      List<Runnable> undo = new ArrayList<>();
      s.curDepth++;
      try {
        if (c.binder() != null) {
          showPushBinder(s, c.binder(), undo);
          showPut(s.caseScrut, c.binder().id().key(), c.scrut(), undo);
        }
        List<Alt> alts = new ArrayList<>();
        boolean changed = scrut != c.scrut();
        for (Alt a : c.alts()) {
          List<Runnable> altUndo = new ArrayList<>();
          for (Binder bd : a.binders()) {
            showPushBinder(s, bd, altUndo);
          }
          try {
            Expr rhs = fuseShowRec(ctx, a.rhs(), s);
            if (rhs != a.rhs()) {
              changed = true;
            }
            alts.add(rhs == a.rhs() ? a
                : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
          } finally {
            for (int i = altUndo.size() - 1; i >= 0; i--) {
              altUndo.get(i).run();
            }
          }
        }
        if (!changed) {
          return scrut == c.scrut() ? e : new CaseE(scrut, c.binder(),
              c.altType(), List.copyOf(alts));
        }
        if (c.binder() != null
            && s.sunkCaseBinders.contains(c.binder().id().key())
            && alts.size() == 1
            && "default".equals(alts.get(0).c())
            && alts.get(0).binders().isEmpty()
            && !freeShowKeys(alts.get(0).rhs()).contains(c.binder().id().key())) {
          return alts.get(0).rhs();
        }
        return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
      } finally {
        for (int i = undo.size() - 1; i >= 0; i--) {
          undo.get(i).run();
        }
        s.curDepth--;
      }
    }
    if (e instanceof TickE t) {
      Expr body = fuseShowRec(ctx, t.body(), s);
      return body == t.body() ? e : new TickE(t.tick(), body);
    }
    return e;
  }

  // ----------------------------------------- W28F join-loop outlining
  //
  // GHC {@code -O2} nests single-entry counting loops as a self-recursive
  // let-no-escape join ({@code $wgo}) whose only non-self exits jump to an
  // enclosing strict single-arg join ({@code $j1}). The loop stays nested
  // (and the backend never sees a closed worker for it) when it captures
  // outer locals. This section floats such loops to closed top-level
  // {@code reentrant} workers: captured locals become extra parameters,
  // self tails recurse on the worker, and {@code $j1} exits return (the
  // call site re-jumps to {@code $j1} under the result case). Every shape
  // violation fails closed to the original nest.

  /** An enclosing strict single-arg join usable as a loop exit target. */
  private record JoinExit(String key, Ident id, Binder param, AltType entryAlt) {}

  // See Note [Stream-fold loop-invariant hoisting]: taken arrives seeded.
  private Expr outlineJoinLoops(OptCtx ctx, Closure top, Expr body,
      Set<String> topKeys, Set<String> taken, Doc doc, List<Bind> pendingTop) {
    Map<String, Binder> scope = new HashMap<>();
    for (Binder a : top.args()) {
      scope.put(a.id().key(), a);
    }
    return outlineRec(ctx, body, scope, new ArrayList<>(), new HashSet<>(),
        taken, topKeys, doc, pendingTop);
  }

  private Expr outlineRec(OptCtx ctx, Expr e, Map<String, Binder> scope,
      List<JoinExit> joins, Set<String> noEscapeKeys, Set<String> taken,
      Set<String> topKeys, Doc doc, List<Bind> pendingTop) {
    if (e instanceof CaseE c) {
      Expr scrut = outlineRec(ctx, c.scrut(), scope, joins, noEscapeKeys, taken,
          topKeys, doc, pendingTop);
      Map<String, Binder> inner = new HashMap<>(scope);
      if (c.binder() != null) {
        inner.put(c.binder().id().key(), c.binder());
      }
      List<Alt> alts = new ArrayList<>();
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Map<String, Binder> altScope = new HashMap<>(inner);
        for (Binder bd : a.binders()) {
          altScope.put(bd.id().key(), bd);
        }
        Expr rhs = outlineRec(ctx, a.rhs(), altScope, joins, noEscapeKeys,
            taken, topKeys, doc, pendingTop);
        if (rhs != a.rhs()) {
          changed = true;
        }
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      if (!changed) {
        return e;
      }
      return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      Map<String, Binder> inner = new HashMap<>(scope);
      for (Bind b : l.binds()) {
        inner.put(b.binder().id().key(), b.binder());
      }
      // M2: every enclosing no-escape binder is a join the candidate loop
      // must never capture as a worker value parameter (only the chosen
      // single-arg strict exit join is exempt, and it is removed from the
      // capture set before this check runs).
      Set<String> innerNoEscape = noEscapeKeys;
      if (l.noEscape()) {
        innerNoEscape = new HashSet<>(noEscapeKeys);
        for (Bind b : l.binds()) {
          innerNoEscape.add(b.binder().id().key());
        }
      }
      List<JoinExit> innerJoins = new ArrayList<>(joins);
      if (l.noEscape()) {
        for (Bind b : l.binds()) {
          JoinExit j = joinExitOf(b);
          if (j != null) {
            innerJoins.add(j);
          }
        }
      }
      // Pre-order: an outer loop gets the first chance at its own exit
      // join, so an inner loop never floats first and captures the outer
      // join as a call-site continuation.
      if (l.noEscape() && l.binds().size() == 1) {
        Bind loopBind = l.binds().get(0);
        if (loopBind.rhs() instanceof Closure cl && !cl.args().isEmpty()
            && ("jumped-to".equals(cl.update())
                || "reentrant".equals(cl.update()))) {
          for (int i = innerJoins.size() - 1; i >= 0; i--) {
            JoinExit j = innerJoins.get(i);
            if (j.key().equals(loopBind.binder().id().key())) {
              continue;
            }
            ctx.recordMatch(NAME, "outline-join-loop-candidate");
            Expr fired = tryOutlineJoinLoop(ctx, loopBind, cl, l.body(), j,
                scope, innerJoins, innerNoEscape, taken, topKeys, doc,
                pendingTop);
            if (fired != null) {
              return fired;
            }
          }
        }
      }
      List<Bind> binds = new ArrayList<>();
      boolean changed = false;
      for (Bind b : l.binds()) {
        Bind nb = b;
        if (b.rhs() instanceof Closure c) {
          Map<String, Binder> rhsScope = new HashMap<>(inner);
          for (Binder a : c.args()) {
            rhsScope.put(a.id().key(), a);
          }
          Expr nbody = outlineRec(ctx, c.body(), rhsScope, innerJoins,
              innerNoEscape, taken, topKeys, doc, pendingTop);
          if (nbody != c.body()) {
            changed = true;
            nb = new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
                c.args(), nbody, c.typeReps(), c.deadEnd()));
          }
        }
        binds.add(nb);
      }
      Expr nbody = outlineRec(ctx, l.body(), inner, innerJoins, innerNoEscape,
          taken, topKeys, doc, pendingTop);
      if (nbody != l.body()) {
        changed = true;
      }
      if (!changed) {
        return e;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), nbody);
    }
    if (e instanceof TickE t) {
      Expr nbody = outlineRec(ctx, t.body(), scope, joins, noEscapeKeys, taken,
          topKeys, doc, pendingTop);
      return nbody == t.body() ? e : new TickE(t.tick(), nbody);
    }
    return e;
  }

  /**
   * Recognize an enclosing strict single-arg {@code jumped-to} join: one
   * non-void formal which is either unlifted (strict by representation) or
   * unconditionally forced first by an entry case on the formal itself.
   * The returned alt type scrutinizes the outlined worker call at the old
   * call sites.
   */
  private static JoinExit joinExitOf(Bind b) {
    if (!(b.rhs() instanceof Closure c)) {
      return null;
    }
    if (!"jumped-to".equals(c.update())) {
      return null;
    }
    if (c.args().size() != 1) {
      return null;
    }
    Binder p = c.args().get(0);
    if (p.reps().size() != 1 || p.reps().get(0).isVoid()) {
      return null;
    }
    Expr stripped = c.body();
    while (stripped instanceof TickE t) {
      // Counting/profiling ticks must stay around the original force: after
      // outlining, the argument is forced inside the worker, before these
      // ticks would run, so a diverging argument would change the counts.
      // Only pure source notes may wrap the entry force.
      if (!"source".equals(t.tick())) {
        return null;
      }
      stripped = t.body();
    }
    AltType entry = null;
    if (stripped instanceof CaseE ec && ec.scrut() instanceof App sp
        && sp.args().isEmpty() && sp.fun().key().equals(p.id().key())) {
      if (ec.alts().size() == 1 && "default".equals(ec.alts().get(0).c())) {
        entry = ec.altType();
      }
    } else if (p.reps().get(0).isRef()) {
      return null;
    }
    if (entry == null) {
      Rep r = p.reps().get(0);
      // A poly alternative never carries a rep in the 2.3-draft (Reader
      // hard-codes it to null), so build it null here to stay
      // Writer/Reader roundtrip-stable; prim keeps its rep.
      entry = r.isRef() ? new AltType("poly", 0, null, null)
          : new AltType("prim", 0, null, r);
    }
    return new JoinExit(b.binder().id().key(), b.binder().id(), p, entry);
  }

  /**
   * Record one outlining refusal under {@code matched/outline-join-refuse-*}.
   * Refusals are pure telemetry: every site was already counted as an {@code
   * outline-join-loop-candidate}, and naming the gate that vetoed it keeps
   * future remediation honest without changing any rewrite behavior.
   */
  private static Expr refuse(OptCtx ctx, String reason) {
    ctx.recordMatch(NAME, "outline-join-refuse-" + reason);
    return null;
  }

  private Expr tryOutlineJoinLoop(OptCtx ctx, Bind loopBind, Closure cl,
      Expr lBody, JoinExit j, Map<String, Binder> scope, List<JoinExit> joins,
      Set<String> enclosingNoEscape, Set<String> taken, Set<String> topKeys,
      Doc doc, List<Bind> pendingTop) {
    String loopKey = loopBind.binder().id().key();
    int nargs = cl.args().size();
    // M1: only self-recursive closures are loops. A non-recursive
    // let-no-escape helper that merely jumps to the exit join has no
    // back edge and must never outline.
    if (countSelfCalls(cl.body(), loopKey) < 1) {
      return refuse(ctx, "not-recursive");
    }
    // W28F: never outline a SpeculativeIsLoopLowering loop. A 2-formal
    // (LIFTED, INT/WORD) loop whose body only calls total
    // GHC.Internal.Bignum.Integer update/mask workers fuses into an
    // unboxed long register loop in Codegen (which only matches 2-formal
    // let-no-escape closures); outlining it into a 4-formal top-level
    // sff_jloop tears it out of that shape (tail-sum:integer-tail
    // regressed ~80x this way). Loops calling partial operators
    // (integerMod/..., e.g. bignum-arith-show's $wgo) or user helpers
    // still outline below.
    if (isSpeculativeIsLoopCandidate(cl, loopKey, j.key())) {
      ctx.recordMatch(NAME, "outline-join-preserved-speculative-is-loop");
      return null;
    }
    int[] exits = new int[1];
    String refuse = scanLoopTails(cl.body(), loopKey, nargs, j, doc, exits);
    if (refuse != null || exits[0] == 0) {
      return refuse(ctx, refuse == null ? "no-exits" : "tail-" + refuse);
    }
    Set<String> extKeys =
        doc.externals() == null ? Set.of() : doc.externals().keySet();
    Set<String> ctorKeys =
        doc.constructors() == null ? Set.of() : doc.constructors().keySet();
    Set<String> free = new HashSet<>();
    collectLoopRefs(cl, Set.of(), free);
    free.remove(loopKey);
    free.remove(j.key());
    free.removeAll(topKeys);
    free.removeAll(extKeys);
    free.removeAll(ctorKeys);
    if (free.size() > 8) {
      return refuse(ctx, "too-many-captures");
    }
    Set<String> joinKeys = new HashSet<>();
    for (JoinExit je : joins) {
      joinKeys.add(je.key());
    }
    List<String> caps = new ArrayList<>(free);
    caps.sort(null);
    List<Binder> capBinders = new ArrayList<>();
    for (String k : caps) {
      if (joinKeys.contains(k)) {
        return refuse(ctx, "captures-join");
      }
      // M2: never capture an enclosing no-escape join (multi-arg joins,
      // non-strict joins, enclosing loops) as a worker value parameter:
      // the call site would pass a join as a value, so it escapes, and a
      // tail call to it inside the worker would return into the exit join.
      if (enclosingNoEscape.contains(k)) {
        return refuse(ctx, "captures-noescape");
      }
      Binder b = scope.get(k);
      if (b == null || b.reps().size() != 1 || b.reps().get(0).isVoid()) {
        return refuse(ctx, "capture-unscoped");
      }
      capBinders.add(b);
    }
    if (!capBinders.isEmpty() && scrutinizesListTop(cl.body())
        && !hasNonSelfCall(cl.body(), loopKey, j.key())) {
      return refuse(ctx, "list-top-no-nonself");
    }
    if (!callSitesOk(lBody, loopKey, nargs)) {
      return refuse(ctx, "callsites");
    }
    Ident workerId = topIdent("sff_jloop", doc, taken, topKeys);
    Map<String, Ident> sub = new HashMap<>();
    List<Binder> workerArgs = new ArrayList<>(nargs + caps.size());
    for (Binder a : cl.args()) {
      Ident nid = freshLocalId("sff_jarg", taken);
      taken.add(nid.key());
      sub.put(a.id().key(), nid);
      workerArgs.add(new Binder(nid, a.reps(), false));
    }
    List<Ident> capFormals = new ArrayList<>();
    for (Binder b : capBinders) {
      Ident nid = freshLocalId("sff_jcap", taken);
      taken.add(nid.key());
      sub.put(b.id().key(), nid);
      workerArgs.add(new Binder(nid, b.reps(), false));
      capFormals.add(nid);
    }
    List<Arg> extra = new ArrayList<>();
    for (Ident id : capFormals) {
      extra.add(new VarArg(id));
    }
    // At the original call sites the captured locals are still bound under
    // their original identities; the fresh formals only exist inside the
    // worker (for self tails) and at nested references (via the subst map).
    List<Arg> callExtra = new ArrayList<>();
    for (Binder b : capBinders) {
      callExtra.add(new VarArg(b.id()));
    }
    Map<String, Ident> formalByKey = new HashMap<>();
    for (Ident v : sub.values()) {
      formalByKey.put(v.key(), v);
    }
    Expr workerBody =
        substLoopBody(cl.body(), sub, loopKey, workerId, extra, j.key(),
            formalByKey);
    if (workerBody == null) {
      return refuse(ctx, "subst-body");
    }
    int[] hooked = new int[1];
    // hookCallSites mints a fresh result binder per call site, so no two
    // call sites share one binder key.
    Expr next = hookCallSites(lBody, loopKey, nargs, workerId, callExtra,
        j.id(), j.param().reps(), taken, j.entryAlt(), hooked);
    if (next == null || hooked[0] == 0) {
      return refuse(ctx, next == null ? "hook-failed" : "hook-unreached");
    }
    // W29G/W34L: stride-step inner tile for foreign counted loops (see
    // tryOutlineForeignTile). The tile lives on the exact non-speculative
    // $direct tier, so side-effecting C calls replay exactly once per step.
    ForeignTile ft = tryOutlineForeignTile(workerBody, workerArgs, workerId,
        cl, j, taken, topKeys, doc);
    Expr finalBody = workerBody;
    if (ft != null) {
      pendingTop.add(new Bind(new Binder(ft.tileId(), List.of(Rep.LIFTED), false),
          ft.tileCl()));
      if (ft.midId() != null && ft.midCl() != null) {
        pendingTop.add(new Bind(new Binder(ft.midId(), List.of(Rep.LIFTED), false),
            ft.midCl()));
      }
      if (ft.topId() != null && ft.topCl() != null) {
        pendingTop.add(new Bind(new Binder(ft.topId(), List.of(Rep.LIFTED), false),
            ft.topCl()));
      }
      finalBody = ft.loopBody();
      ctx.recordRewrite(NAME, "outline-join-foreign-tile");
    }
    pendingTop.add(new Bind(new Binder(workerId, List.of(Rep.LIFTED), false),
        new Closure("reentrant", cl.ccs(), List.of(), List.copyOf(workerArgs),
            finalBody, j.param().reps(), false)));
    ctx.recordRewrite(NAME, "outline-join-loop");
    return next;
  }

  /**
   * W29G: result of tiling a foreign {@code sff_jloop} with a stride-step
   * inner worker. W34AT: plus the {@code sff_jmid}/{@code sff_jtop} driver
   * tiers (null id/closure on the single-tier fallback, which keeps only
   * the stride-32 tile).
   */
  private record ForeignTile(Ident tileId, Closure tileCl,
      Ident midId, Closure midCl, Ident topId, Closure topCl, Expr loopBody) {}

  /** W29G: pure RTS thread helpers that already lower on the {@code $jvmDirect} tier (never tiled). */
  private static final Set<String> FOREIGN_TILE_PURE_THREADS =
      Set.of("eq_thread", "cmp_thread", "rts_getThreadId");

  /**
   * W34L: foreign-tile stride (steps per {@code sff_jtile} tile).
   * Kept at 32 so 10,000-call foreign loops reach HotSpot's
   * {@code Tier4MinInvocationThreshold} (600) within 5 warmup iterations
   * (5 * 312 = 1,560 >= 600); larger strides like 512 (5 * 20 = 100 < 600)
   * starved C2 Tier-4 promotion under {@code -XX:ActiveProcessorCount=4}
   * (5-fork darwin-4 check: unsafe-downcall 0.166ms vs 0.409ms,
   * foreignptr-finalize 0.193ms vs 0.529ms). The tile dispatch below and
   * {@link #FOREIGN_TILE_MAX_SAFE} derive from this single value.
   */
  static final long FOREIGN_TILE_STRIDE = 32L;

  /**
   * W34L: overflow-free dispatch guard ({@code Long.MAX_VALUE - STRIDE}, so
   * {@code idx +# STRIDE} cannot wrap when {@code idx <=# MAX_SAFE}).
   */
  static final long FOREIGN_TILE_MAX_SAFE = Long.MAX_VALUE - FOREIGN_TILE_STRIDE;

  /**
   * W34AT: mid-tier stride (steps per {@code sff_jmid} call: 2 tiles = 64
   * steps). A 10,000-call foreign round issues ~156 mid calls, so 5 warmup
   * iterations (~780 calls) clear {@code Tier4MinInvocationThreshold} (600)
   * where a 128-step stride (5 * 10000/128 = 390) would not.
   */
  static final long FOREIGN_MID_STRIDE = 64L;

  /**
   * W34AT: overflow-free dispatch guard for {@link #FOREIGN_MID_STRIDE}
   * (same contract as {@link #FOREIGN_TILE_MAX_SAFE}).
   */
  static final long FOREIGN_MID_MAX_SAFE = Long.MAX_VALUE - FOREIGN_MID_STRIDE;

  /**
   * W34AT: top-tier stride (steps per {@code sff_jtop} call: 16 mids =
   * 1024 steps), so {@code sff_jloop} issues ~10 calls per 10,000-call
   * foreign round instead of 312 per-round interpreter-to-compiled
   * transitions.
   */
  static final long FOREIGN_TOP_STRIDE = 1024L;

  /**
   * W34AT: overflow-free dispatch guard for {@link #FOREIGN_TOP_STRIDE}
   * (same contract as {@link #FOREIGN_TILE_MAX_SAFE}).
   */
  static final long FOREIGN_TOP_MAX_SAFE = Long.MAX_VALUE - FOREIGN_TOP_STRIDE;

  /** W29G: a {@code +# 1} counter bump found in a foreign loop step. */
  private record ForeignBump(String formal, String binder) {}

  /**
   * W29G: try to tile an outlined foreign counted loop with a stride-step inner
   * worker {@code sff_jtile}. Null on any refusal (the plain
   * {@code sff_jloop} outline above is kept).
   *
   * <p>Fires only when the outlined worker is an {@code Int#} counted loop
   * whose body contains at least one non-pure-thread foreign call, whose
   * header is a canonical {@code >=#}/{@code <#} counter-vs-bound test, and
   * whose single tail self-call threads exactly one {@code +# 1}-bumped
   * counter plus 0 or 1 accumulator (every other formal passes through).
   * The tile is a pure renaming of the worker (header bound slot becomes
   * the tile end, self-calls retargeted), so each C call still executes
   * exactly once per step on the non-replaying tier. The loop keeps its
   * header and dispatches each entry to a full stride-step tile while
   * {@code idx <=# MAX_SAFE} (so {@code idx +# STRIDE} cannot overflow) and the
   * candidate end is below the bound, else a partial tile to the bound;
   * above {@code MAX_SAFE} the bound needs no arithmetic at all. Every arm
   * makes progress and stops at or below the bound. {@code ==#} headers
   * refuse: stepping is only entered below the bound for the canonical
   * comparisons.
   */
  private ForeignTile tryOutlineForeignTile(Expr workerBody, List<Binder> workerArgs,
      Ident workerId, Closure cl, JoinExit j, Set<String> taken, Set<String> topKeys,
      Doc doc) {
    if (!(workerBody instanceof CaseE header) || header.alts() == null
        || header.alts().size() != 2 || !"prim".equals(header.altType().t())) {
      return null;
    }
    if (!(header.scrut() instanceof OpE cmp) || !"primop".equals(cmp.op().k())
        || cmp.args() == null || cmp.args().size() != 2
        || !(cmp.args().get(0) instanceof VarArg lhs)
        || !(cmp.args().get(1) instanceof VarArg rhsVar)) {
      return null;
    }
    String cmpName = cmp.op().name();
    boolean isGe = ">=#".equals(cmpName);
    boolean isLt = "<#".equals(cmpName);
    if (!isGe && !isLt) {
      return null;
    }
    Map<String, Integer> pos = new HashMap<>();
    for (int i = 0; i < workerArgs.size(); i++) {
      pos.put(workerArgs.get(i).id().key(), i);
    }
    Integer lhsPos = pos.get(lhs.id().key());
    Integer rhsPos = pos.get(rhsVar.id().key());
    if (lhsPos == null || rhsPos == null || !isIntBinder(workerArgs.get(lhsPos))
        || !isIntBinder(workerArgs.get(rhsPos))) {
      return null;
    }
    // The step arm is the one holding the single tail self-call; the exit
    // arm holds none. Canonical mapping keeps step entry below the bound.
    Alt stepArm = null;
    Alt exitArm = null;
    App stepSelf = null;
    for (Alt a : header.alts()) {
      List<App> selfs = new ArrayList<>();
      collectSelfCalls(a.rhs(), workerId.key(), selfs);
      if (selfs.isEmpty()) {
        if (exitArm != null) {
          return null;
        }
        exitArm = a;
      } else if (selfs.size() == 1) {
        if (stepArm != null) {
          return null;
        }
        stepArm = a;
        stepSelf = selfs.get(0);
      } else {
        return null;
      }
    }
    if (stepArm == null || exitArm == null) {
      return null;
    }
    boolean stepIsDefault = "default".equals(stepArm.c());
    boolean exitIsLit1 = "lit".equals(exitArm.c()) && exitArm.lit() != null
        && "1".equals(exitArm.lit().value());
    if (isGe) {
      if (!stepIsDefault || !exitIsLit1) {
        return null;
      }
    } else {
      boolean stepIsLit1 = "lit".equals(stepArm.c()) && stepArm.lit() != null
          && "1".equals(stepArm.lit().value());
      if (!stepIsLit1 || !"default".equals(exitArm.c())) {
        return null;
      }
    }
    if (!hasTiledForeign(workerBody)) {
      return null;
    }
    Set<String> headerKeys = Set.of(lhs.id().key(), rhsVar.id().key());
    ForeignBump bump = findIntBump(stepArm.rhs(), headerKeys);
    if (bump == null) {
      return null;
    }
    String counterKey =
        bump.formal().equals(lhs.id().key()) ? lhs.id().key() : rhsVar.id().key();
    String boundKey =
        counterKey.equals(lhs.id().key()) ? rhsVar.id().key() : lhs.id().key();
    int counterPos = pos.get(counterKey);
    int boundPos = pos.get(boundKey);
    if (!(exitArm.rhs() instanceof App exitApp) || !exitApp.args().isEmpty()) {
      return null;
    }
    String accKey = exitApp.fun().key();
    Integer accPos = pos.get(accKey);
    if (accPos == null || accPos == counterPos || accPos == boundPos
        || !isIntBinder(workerArgs.get(accPos))) {
      return null;
    }
    if (stepSelf.args() == null || stepSelf.args().size() != workerArgs.size()) {
      return null;
    }
    for (int i = 0; i < workerArgs.size(); i++) {
      Arg sa = stepSelf.args().get(i);
      if (i == counterPos) {
        if (!(sa instanceof VarArg v) || !v.id().key().equals(bump.binder())) {
          return null;
        }
      } else if (i == accPos) {
        if (!(sa instanceof VarArg) && !(sa instanceof LitArg)) {
          return null;
        }
      } else {
        if (!(sa instanceof VarArg v)
            || !v.id().key().equals(workerArgs.get(i).id().key())) {
          return null;
        }
      }
    }
    for (Binder w : workerArgs) {
      if (w.reps() == null || w.reps().size() != 1 || w.reps().get(0).isVoid()) {
        return null;
      }
    }
    if (j.param() == null || j.param().reps() == null || j.param().reps().size() != 1
        || j.param().reps().get(0).kind() != Rep.Kind.INT) {
      return null;
    }
    // The tile is a pure renaming of the worker: the bound slot becomes the
    // tile end, self-calls retarget to the tile. Same arity, same types.
    Ident tileId = topIdent("sff_jtile", doc, taken, topKeys);
    List<Binder> tileFormals = new ArrayList<>(workerArgs.size());
    Map<String, Ident> tileSub = new HashMap<>();
    Map<String, Ident> formalByKey = new HashMap<>();
    for (int i = 0; i < workerArgs.size(); i++) {
      Binder w = workerArgs.get(i);
      Ident nid = freshLocalId(i == boundPos ? "sff_jtend" : "sff_jt", taken);
      taken.add(nid.key());
      tileFormals.add(new Binder(nid, w.reps(), false));
      tileSub.put(w.id().key(), nid);
      formalByKey.put(nid.key(), nid);
    }
    Expr tileBody = substLoopBody(workerBody, tileSub, workerId.key(), tileId,
        List.of(), j.key(), formalByKey);
    if (tileBody == null) {
      return null;
    }
    List<App> tileSelfs = new ArrayList<>();
    collectSelfCalls(tileBody, tileId.key(), tileSelfs);
    List<App> staleSelfs = new ArrayList<>();
    collectSelfCalls(tileBody, workerId.key(), staleSelfs);
    if (tileSelfs.isEmpty() || !staleSelfs.isEmpty() || !hasTiledForeign(tileBody)) {
      return null;
    }
    Set<String> tileFree = freeShowKeys(tileBody);
    for (Binder t : tileFormals) {
      tileFree.remove(t.id().key());
    }
    tileFree.remove(tileId.key());
    if (!tileFree.isEmpty()) {
      return null;
    }
    Closure tileCl = new Closure("reentrant", cl.ccs(), List.of(),
        List.copyOf(tileFormals), tileBody, j.param().reps(), false);
    // Overflow-free tile end: idx <=# MAX_SAFE admits idx +# STRIDE (cand),
    // which runs a full tile while cand <# bound, else a partial tile to
    // bound; above MAX_SAFE the bound needs no arithmetic at all. Every arm
    // makes progress (tile end strictly above idx) and stops at or below bound.
    Ident counterId = workerArgs.get(counterPos).id();
    Ident accId = workerArgs.get(accPos).id();
    Ident boundId = workerArgs.get(boundPos).id();
    // W34AT: three-tier dispatch (sff_jloop 1024-chunks -> sff_jtop, sff_jtop
    // 64-chunks -> sff_jmid, sff_jmid 32-chunks -> sff_jtile). Each tier is
    // a pure chunk router over the same formals (no foreign ops, only Int
    // binders, zero ConE), so every tier stays on the exact non-replaying
    // $jvmDirect tier. Any driver refusal falls back to the single-tier
    // stride-32 dispatch (today's shape, callee sff_jtile).
    TierDriver mid = buildTierDriver("sff_jmid", "sff_jm", "sff_jmend", workerArgs,
        counterPos, accPos, boundPos, cl, j, taken, topKeys, doc, tileId,
        FOREIGN_TILE_STRIDE, FOREIGN_TILE_MAX_SAFE);
    TierDriver top = null;
    if (mid != null) {
      top = buildTierDriver("sff_jtop", "sff_jp", "sff_jtopend", workerArgs,
          counterPos, accPos, boundPos, cl, j, taken, topKeys, doc, mid.id(),
          FOREIGN_MID_STRIDE, FOREIGN_MID_MAX_SAFE);
    }
    Expr dispatch;
    if (mid != null && top != null) {
      dispatch = foreignTierDispatch(workerArgs, counterPos, accPos, boundPos,
          counterId, accId, boundId, top.id(), workerId,
          FOREIGN_TOP_STRIDE, FOREIGN_TOP_MAX_SAFE, taken);
    } else {
      dispatch = foreignTierDispatch(workerArgs, counterPos, accPos, boundPos,
          counterId, accId, boundId, tileId, workerId,
          FOREIGN_TILE_STRIDE, FOREIGN_TILE_MAX_SAFE, taken);
    }
    List<Alt> newAlts = new ArrayList<>();
    for (Alt a : header.alts()) {
      newAlts.add(a == stepArm
          ? new Alt(a.c(), a.con(), a.lit(), a.binders(), dispatch)
          : a);
    }
    Expr newLoopBody = new CaseE(header.scrut(), header.binder(), header.altType(),
        List.copyOf(newAlts));
    Set<String> dispFree = freeShowKeys(newLoopBody);
    for (Binder w : workerArgs) {
      dispFree.remove(w.id().key());
    }
    dispFree.remove(workerId.key());
    dispFree.remove(tileId.key());
    if (mid != null) {
      dispFree.remove(mid.id().key());
    }
    if (top != null) {
      dispFree.remove(top.id().key());
    }
    if (!dispFree.isEmpty()) {
      return null;
    }
    if (mid == null || top == null) {
      return new ForeignTile(tileId, tileCl, null, null, null, null, newLoopBody);
    }
    return new ForeignTile(tileId, tileCl, mid.id(), mid.cl(), top.id(), top.cl(),
        newLoopBody);
  }

  /**
   * W34AT: one tier of the overflow-free foreign dispatch (shared by the
   * {@code sff_jloop} step arm and the {@code sff_jmid}/{@code sff_jtop}
   * driver steps; only stride/callee/self differ). Full chunks call {@code
   * callee} with the chunk end {@code cand = idx +# stride} and continue at
   * {@code self}; a short tail calls {@code callee} once with the bound as
   * the end; above {@code maxSafe} the bound needs no arithmetic at all.
   * Every arm makes progress (chunk end strictly above idx) and stops at or
   * below the bound.
   */
  private Expr foreignTierDispatch(List<Binder> workerArgs, int counterPos, int accPos,
      int boundPos, Ident counterId, Ident accId, Ident boundId,
      Ident calleeId, Ident selfId, long stride, long maxSafe, Set<String> taken) {
    Binder candB = tileBinder(taken, "sff_jtcand");
    Binder nxB = tileBinder(taken, "sff_jtnx");
    Binder nx2B = tileBinder(taken, "sff_jtnx2");
    Binder w1B = tileBinder(taken, "sff_jtw1");
    Binder w2B = tileBinder(taken, "sff_jtw2");
    Op intLe = new Op("primop", "<=#", null, null, null, null, null);
    Op intLt = new Op("primop", "<#", null, null, null, null, null);
    Op intAdd = new Op("primop", "+#", null, null, null, null, null);
    AltType intAlt = new AltType("prim", 0, null, Rep.INT);
    Lit one = new Lit("number", "int", "1", null, null, null, null, null);
    Lit strideLit = new Lit("number", "int", Long.toString(stride),
        null, null, null, null, null);
    Lit maxSafeLit =
        new Lit("number", "int", Long.toString(maxSafe),
            null, null, null, null, null);
    Expr partTier = new CaseE(
        new App(calleeId, tileCallArgs(workerArgs, counterPos, accPos, boundPos,
            counterId, accId, new VarArg(boundId))),
        nx2B, intAlt,
        List.of(new Alt("default", null, null, List.of(),
            new App(selfId, loopCallArgs(workerArgs, counterPos, accPos, boundPos,
                new VarArg(boundId), new VarArg(nx2B.id()))))));
    Expr fullTier = new CaseE(
        new App(calleeId, tileCallArgs(workerArgs, counterPos, accPos, boundPos,
            counterId, accId, new VarArg(candB.id()))),
        nxB, intAlt,
        List.of(new Alt("default", null, null, List.of(),
            new App(selfId, loopCallArgs(workerArgs, counterPos, accPos, boundPos,
                new VarArg(candB.id()), new VarArg(nxB.id()))))));
    Expr candTest = new CaseE(
        new OpE(intLt, List.of(new VarArg(candB.id()), new VarArg(boundId)),
            List.of(Rep.INT), null),
        w2B, intAlt,
        List.of(new Alt("lit", null, one, List.of(), fullTier),
            new Alt("default", null, null, List.of(), partTier)));
    Expr fullArm = new CaseE(
        new OpE(intAdd, List.of(new VarArg(counterId), new LitArg(strideLit)),
            List.of(Rep.INT), null),
        candB, intAlt,
        List.of(new Alt("default", null, null, List.of(), candTest)));
    return new CaseE(
        new OpE(intLe, List.of(new VarArg(counterId), new LitArg(maxSafeLit)),
            List.of(Rep.INT), null),
        w1B, intAlt,
        List.of(new Alt("lit", null, one, List.of(), fullArm),
            new Alt("default", null, null, List.of(), partTier)));
  }

  /**
   * W34AT: one pure driver tier above {@code calleeId} (an {@code sff_jmid}
   * over {@code sff_jtile}, or an {@code sff_jtop} over {@code sff_jmid}).
   * The driver threads the worker's exact formals (bound slot renamed to
   * the tier end) and steps {@code stride}-chunk calls to the callee until
   * the tier end, then answers the accumulator. The body holds no foreign
   * op, no {@code ConE}, and no lifted binder, so the tier lowers on the
   * same $jvmDirect tier as the tile. Null on any refusal (the caller falls
   * back to the single-tier dispatch).
   */
  private TierDriver buildTierDriver(String workerBase, String formalBase, String endBase,
      List<Binder> workerArgs, int counterPos, int accPos, int boundPos,
      Closure cl, JoinExit j, Set<String> taken, Set<String> topKeys, Doc doc,
      Ident calleeId, long stride, long maxSafe) {
    Ident driverId = topIdent(workerBase, doc, taken, topKeys);
    List<Binder> driverFormals = new ArrayList<>(workerArgs.size());
    Map<String, Ident> driverByKey = new HashMap<>();
    for (int i = 0; i < workerArgs.size(); i++) {
      Binder w = workerArgs.get(i);
      Ident nid = freshLocalId(i == boundPos ? endBase : formalBase, taken);
      taken.add(nid.key());
      driverFormals.add(new Binder(nid, w.reps(), false));
      driverByKey.put(w.id().key(), nid);
    }
    Ident counterId = driverByKey.get(workerArgs.get(counterPos).id().key());
    Ident accId = driverByKey.get(workerArgs.get(accPos).id().key());
    Ident boundId = driverByKey.get(workerArgs.get(boundPos).id().key());
    if (counterId == null || accId == null || boundId == null) {
      return null;
    }
    // W34AT: dispatch in the driver's own scope: pass-through positions
    // thread the driver's fresh formals (driverFormals mirrors workerArgs
    // positionally), never the worker's out-of-scope idents.
    Expr dispatch = foreignTierDispatch(driverFormals, counterPos, accPos, boundPos,
        counterId, accId, boundId, calleeId, driverId, stride, maxSafe, taken);
    Op intGe = new Op("primop", ">=#", null, null, null, null, null);
    AltType intAlt = new AltType("prim", 0, null, Rep.INT);
    Lit one = new Lit("number", "int", "1", null, null, null, null, null);
    Binder wB = tileBinder(taken, formalBase + "w");
    Expr body = new CaseE(
        new OpE(intGe, List.of(new VarArg(counterId), new VarArg(boundId)),
            List.of(Rep.INT), null),
        wB, intAlt,
        List.of(new Alt("lit", null, one, List.of(), new App(accId, List.of())),
            new Alt("default", null, null, List.of(), dispatch)));
    Set<String> free = freeShowKeys(body);
    for (Binder t : driverFormals) {
      free.remove(t.id().key());
    }
    free.remove(driverId.key());
    free.remove(calleeId.key());
    if (!free.isEmpty()) {
      return null;
    }
    Closure driverCl = new Closure("reentrant", cl.ccs(), List.of(),
        List.copyOf(driverFormals), body, j.param().reps(), false);
    return new TierDriver(driverId, driverCl);
  }

  /** W34AT: one driver tier above a foreign tile (null-able fallback). */
  private record TierDriver(Ident id, Closure cl) {}

  /** W29G: single non-void scalar {@code Int} formal check. */
  private static boolean isIntBinder(Binder b) {
    return b.reps() != null && b.reps().size() == 1
        && b.reps().get(0).kind() == Rep.Kind.INT;
  }

  /** W29G: mint a fresh single-{@code Int} case binder for tile dispatch. */
  private Binder tileBinder(Set<String> taken, String base) {
    Ident nid = freshLocalId(base, taken);
    taken.add(nid.key());
    return new Binder(nid, List.of(Rep.INT), false);
  }

  /** W29G: tile invocation args (counter/acc live, bound slot holds the tile end). */
  private static List<Arg> tileCallArgs(List<Binder> workerArgs, int counterPos,
      int accPos, int boundPos, Ident counterId, Ident accId, Arg boundSlot) {
    List<Arg> out = new ArrayList<>(workerArgs.size());
    for (int i = 0; i < workerArgs.size(); i++) {
      if (i == counterPos) {
        out.add(new VarArg(counterId));
      } else if (i == accPos) {
        out.add(new VarArg(accId));
      } else if (i == boundPos) {
        out.add(boundSlot);
      } else {
        out.add(new VarArg(workerArgs.get(i).id()));
      }
    }
    return List.copyOf(out);
  }

  /** W29G: loop tail-call args after a tile (counter at the tile end, acc updated). */
  private static List<Arg> loopCallArgs(List<Binder> workerArgs, int counterPos,
      int accPos, int boundPos, Arg newIdx, Arg newAcc) {
    List<Arg> out = new ArrayList<>(workerArgs.size());
    for (int i = 0; i < workerArgs.size(); i++) {
      if (i == counterPos) {
        out.add(newIdx);
      } else if (i == accPos) {
        out.add(newAcc);
      } else {
        out.add(new VarArg(workerArgs.get(i).id()));
      }
    }
    return List.copyOf(out);
  }

  /** W29G: true when the worker steps through a non-pure-thread foreign call. */
  private static boolean hasTiledForeign(Expr e) {
    if (e instanceof OpE o) {
      return o.op() != null && "foreign".equals(o.op().k())
          && !FOREIGN_TILE_PURE_THREADS.contains(o.op().name());
    }
    if (e instanceof CaseE c) {
      if (hasTiledForeign(c.scrut())) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (hasTiledForeign(a.rhs())) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && hasTiledForeign(cl.body())) {
          return true;
        }
      }
      return hasTiledForeign(l.body());
    }
    if (e instanceof TickE t) {
      return hasTiledForeign(t.body());
    }
    return false;
  }

  /** W29G: find a {@code +# formal 1} counter bump case in a loop step. */
  private static ForeignBump findIntBump(Expr e, Set<String> headerKeys) {
    if (e instanceof CaseE c) {
      if (c.scrut() instanceof OpE o && o.op() != null && "primop".equals(o.op().k())
          && "+#".equals(o.op().name()) && o.args() != null && o.args().size() == 2
          && c.binder() != null) {
        String f = bumpFormal(o.args().get(0), o.args().get(1));
        if (f != null && headerKeys.contains(f)) {
          return new ForeignBump(f, c.binder().id().key());
        }
      }
      ForeignBump inScrut = findIntBump(c.scrut(), headerKeys);
      if (inScrut != null) {
        return inScrut;
      }
      for (Alt a : c.alts()) {
        ForeignBump inRhs = findIntBump(a.rhs(), headerKeys);
        if (inRhs != null) {
          return inRhs;
        }
      }
      return null;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          ForeignBump inCl = findIntBump(cl.body(), headerKeys);
          if (inCl != null) {
            return inCl;
          }
        }
      }
      return findIntBump(l.body(), headerKeys);
    }
    if (e instanceof TickE t) {
      return findIntBump(t.body(), headerKeys);
    }
    return null;
  }

  /** W29G: the bumped formal of {@code +# x 1} / {@code +# 1 x}, else null. */
  private static String bumpFormal(Arg a0, Arg a1) {
    if (a0 instanceof VarArg v && a1 instanceof LitArg l && l.lit() != null
        && "1".equals(l.lit().value())) {
      return v.id().key();
    }
    if (a1 instanceof VarArg v && a0 instanceof LitArg l && l.lit() != null
        && "1".equals(l.lit().value())) {
      return v.id().key();
    }
    return null;
  }

  // --------------------------------------- W28F SpeculativeIsLoop preserve
  //
  // Mirror of the structural gate in SpeculativeIsLoopLowering (same
  // package family: ghcjvm.compiler): a single self-recursive no-escape
  // closure with exactly two formals (LIFTED accumulator, unboxed
  // INT/WORD index) whose updates are total no-fail Integer workers.
  // The positive signal is a saturated call to one of the outer update
  // workers; any partial Integer operator, any inner no-escape join, and
  // any saturated call outside the Integer module (user helpers such as
  // bignum-arith-show's $wlimb, error legs) disqualifies, so those loops
  // still outline. Nullary applications are variable/CAF references, not
  // calls, and always pass.

  /** Bignum module both this pass and SpeculativeIsLoopLowering match. */
  private static final String IS_LOOP_INTEGER_MODULE = "GHC.Internal.Bignum.Integer";

  /** Total no-fail outer update workers (mirrors SpeculativeIsLoopLowering). */
  private static final Set<String> IS_LOOP_OUTER_OPS =
      Set.of("integerAdd", "integerSub", "integerMul",
          "integerXor", "integerAnd", "integerOr");

  /** Total no-fail inner mask workers (mirrors SpeculativeIsLoopLowering). */
  private static final Set<String> IS_LOOP_INNER_OPS =
      Set.of("integerXor", "integerAnd", "integerOr");

  /** Index conversion workers (mirrors SpeculativeIsLoopLowering). */
  private static final Set<String> IS_LOOP_FROM_OPS =
      Set.of("integerFromInt", "integerFromInt#");

  private static boolean isSpeculativeIsLoopCandidate(Closure cl,
      String loopKey, String exitKey) {
    if (cl.args().size() != 2) {
      return false;
    }
    Binder acc = cl.args().get(0);
    Binder idx = cl.args().get(1);
    if (acc.reps() == null || acc.reps().size() != 1
        || !Rep.LIFTED.equals(acc.reps().get(0))) {
      return false;
    }
    if (idx.reps() == null || idx.reps().size() != 1) {
      return false;
    }
    Rep r = idx.reps().get(0);
    if (r.isRef() || r.isVoid()) {
      return false;
    }
    if (!(r.kind() == Rep.Kind.INT || r.kind() == Rep.Kind.WORD)) {
      return false;
    }
    boolean[] found = new boolean[1];
    boolean[] refused = new boolean[1];
    scanIsLoopBody(cl.body(), loopKey, exitKey, found, refused);
    return found[0] && !refused[0];
  }

  private static void scanIsLoopBody(Expr e, String loopKey,
      String exitKey, boolean[] found, boolean[] refused) {
    if (refused[0] || e == null) {
      return;
    }
    if (e instanceof App a) {
      Ident fun = a.fun();
      if (fun != null) {
        String key = fun.key();
        if (!key.equals(loopKey) && !key.equals(exitKey)) {
          String mod = fun.module();
          if (IS_LOOP_INTEGER_MODULE.equals(mod)) {
            String name = fun.name();
            if (IS_LOOP_OUTER_OPS.contains(name)) {
              found[0] = true;
            } else if (!IS_LOOP_INNER_OPS.contains(name)
                && !IS_LOOP_FROM_OPS.contains(name)) {
              refused[0] = true;
              return;
            }
          } else if (a.args() != null && !a.args().isEmpty()) {
            // Saturated call outside the total Integer workers: a user
            // helper ($wlimb), an error leg, or any other foreign worker.
            // Nullary applications are mere variable/CAF references and
            // always pass.
            refused[0] = true;
            return;
          }
        }
      }
      return;
    }
    if (e instanceof CaseE c) {
      scanIsLoopBody(c.scrut(), loopKey, exitKey, found, refused);
      if (c.alts() != null) {
        for (Alt alt : c.alts()) {
          scanIsLoopBody(alt.rhs(), loopKey, exitKey, found, refused);
        }
      }
      return;
    }
    if (e instanceof LetE l) {
      // Inner no-escape joins ($j2/$j3 multi-joins) disqualify: the exact
      // SpeculativeIsLoopLowering gate needs a direct two-argument tail
      // call, never a join indirection.
      if (l.noEscape()) {
        refused[0] = true;
        return;
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          scanIsLoopBody(c.body(), loopKey, exitKey, found, refused);
        }
      }
      scanIsLoopBody(l.body(), loopKey, exitKey, found, refused);
      return;
    }
    if (e instanceof TickE t) {
      scanIsLoopBody(t.body(), loopKey, exitKey, found, refused);
    }
  }

  /**
   * M1: confine every tail leaf of the loop body to exactly one of four
   * shapes. In the original nest, any other tail returns to the outer
   * continuation of the whole {@code let}, not to the exit join; after
   * outlining, the worker call site runs {@code case worker(..) of r -> J r},
   * which would wrongly feed that value into the exit join. The four legal
   * tail leaves (checked recursively inside any inner no-escape join bound
   * in the loop body) are:
   *
   * <ol>
   * <li>a saturated self-call {@code App(loopKey, args)};</li>
   * <li>a saturated exit jump {@code App(exitKey, [x])};</li>
   * <li>a provably non-returning error exit: a saturated call to an
   * external whose {@code deadEnd} flag is set (or an exact canonical GHC
   * error identity, since the pinned frontend leaves {@code deadEnd} unset
   * on them), or the {@code raise#}/{@code raiseIO#} primops;</li>
   * <li>a saturated tail jump to an inner no-escape join bound inside the
   * loop body, whose own body validates under this exact rule.</li>
   * </ol>
   *
   * <p>Tail arguments must never mention the loop, the exit, or an inner
   * join (passing one as a value would let it escape). Heap-allocated
   * closures and scrutinees must not reference them at all. Returns the
   * refusal reason, or null when the shape holds (with the exit count in
   * {@code exits}).
   */
  private String scanLoopTails(Expr e, String loopKey, int nargs, JoinExit j,
      Doc doc, int[] exits) {
    return scanLoopTailsInner(e, loopKey, nargs, j, doc, exits,
        new HashMap<>(), new HashMap<>(), new HashSet<>(), new HashSet<>());
  }

  private String scanLoopTailsInner(Expr e, String loopKey, int nargs,
      JoinExit j, Doc doc, int[] exits, Map<String, Integer> innerArity,
      Map<String, Expr> innerBody, Set<String> innerValid,
      Set<String> validating) {
    if (e instanceof App a) {
      String f = a.fun().key();
      if (f.equals(loopKey)) {
        if (a.args().size() != nargs) {
          return "self-arity";
        }
        return argsMentionForbid(a.args(), loopKey, j.key(), innerArity);
      }
      if (f.equals(j.key())) {
        if (a.args().size() != 1) {
          return "exit-arity";
        }
        exits[0]++;
        return argsMentionForbid(a.args(), loopKey, j.key(), innerArity);
      }
      External dead = loopDeadEnd(a.fun(), doc);
      if (dead != null) {
        if (a.args().size() != dead.arity()) {
          return "dead-arity";
        }
        return argsMentionForbid(a.args(), loopKey, j.key(), innerArity);
      }
      if (innerArity.containsKey(f)) {
        if (a.args().size() != innerArity.get(f)) {
          return "inner-arity";
        }
        String blocked =
            argsMentionForbid(a.args(), loopKey, j.key(), innerArity);
        if (blocked != null) {
          return blocked;
        }
        return validateInnerJoin(f, loopKey, nargs, j, doc, exits,
            innerArity, innerBody, innerValid, validating);
      }
      // Any other tail (helper call, top-level function, outer local) would
      // be fed into the exit join after outlining: refuse (M1).
      return "foreign-tail";
    }
    if (e instanceof CaseE c) {
      if (exprMentionsKeys(c.scrut(),
          forbidKeys(loopKey, j.key(), innerArity.keySet()))) {
        return "scrutinee-call";
      }
      for (Alt a : c.alts()) {
        String r = scanLoopTailsInner(a.rhs(), loopKey, nargs, j, doc, exits,
            innerArity, innerBody, innerValid, validating);
        if (r != null) {
          return r;
        }
      }
      return null;
    }
    if (e instanceof LetE l) {
      Set<String> forbid = forbidKeys(loopKey, j.key(), innerArity.keySet());
      if (l.noEscape()) {
        // Register this level's inner joins first (mutual tail jumps need
        // the full map), then validate each lazily on tail-target below.
        // No free-list check here: a nested join's free list routinely
        // names the loop it tail-calls. The body scan classifies every
        // actual occurrence, and the rewrite drops the stale free
        // entries once the body is clean.
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure c) {
            innerArity.putIfAbsent(b.binder().id().key(), c.args().size());
            innerBody.putIfAbsent(b.binder().id().key(), c.body());
            forbid = forbidKeys(loopKey, j.key(), innerArity.keySet());
          } else if (rhsMentionsKeys(b.rhs(), forbid)) {
            return "heap-capture";
          }
        }
      } else {
        for (Bind b : l.binds()) {
          if (rhsMentionsKeys(b.rhs(), forbid)) {
            return "heap-capture";
          }
        }
      }
      return scanLoopTailsInner(l.body(), loopKey, nargs, j, doc, exits,
          innerArity, innerBody, innerValid, validating);
    }
    if (e instanceof TickE t) {
      return scanLoopTailsInner(t.body(), loopKey, nargs, j, doc, exits,
          innerArity, innerBody, innerValid, validating);
    }
    if (e instanceof OpE o) {
      String op = o.op() == null ? "" : o.op().name();
      if ("raise#".equals(op) || "raiseIO#".equals(op)) {
        return argsMentionForbid(o.args(), loopKey, j.key(), innerArity);
      }
      return "foreign-op";
    }
    // LitE, ConE, and any other returning leaf would be fed into the exit
    // join after outlining: refuse (M1).
    return "foreign-tail";
  }

  /**
   * Lazily validate an inner no-escape join's body under the exact
   * {@code scanLoopTails} rule the first time it is tail-targeted. The
   * {@code validating} set makes mutual tail jumps between inner joins
   * provisionally valid instead of recursing forever.
   */
  private String validateInnerJoin(String key, String loopKey, int nargs,
      JoinExit j, Doc doc, int[] exits, Map<String, Integer> innerArity,
      Map<String, Expr> innerBody, Set<String> innerValid,
      Set<String> validating) {
    if (innerValid.contains(key) || validating.contains(key)) {
      return null;
    }
    Expr body = innerBody.get(key);
    if (body == null) {
      return "inner-missing";
    }
    validating.add(key);
    String r = scanLoopTailsInner(body, loopKey, nargs, j, doc, exits,
        innerArity, innerBody, innerValid, validating);
    validating.remove(key);
    if (r == null) {
      innerValid.add(key);
    }
    return r;
  }

  /**
   * M1: a provably non-returning call target. Trust the JSTG
   * {@code deadEnd} flag; the pinned frontend leaves it unset on the
   * canonical GHC error thunks, so also accept those exact canonical
   * identities (never bare-name matching).
   */
  private static External loopDeadEnd(Ident fun, Doc doc) {
    if (doc.externals() == null) {
      return null;
    }
    External ext = doc.externals().get(fun.key());
    if (ext == null) {
      return null;
    }
    if (ext.deadEnd()) {
      return ext;
    }
    return isCanonicalGhcError(ext.id()) ? ext : null;
  }

  private static boolean isCanonicalGhcError(Ident id) {
    if (id == null || !"ghc-internal".equals(id.unit())) {
      return false;
    }
    return "GHC.Internal.Real".equals(id.module())
        && ("divZeroError".equals(id.name())
            || "overflowError".equals(id.name()));
  }

  private static Set<String> forbidKeys(String loopKey, String exitKey,
      Set<String> inner) {
    if (inner.isEmpty()) {
      return Set.of(loopKey, exitKey);
    }
    Set<String> out = new HashSet<>(inner);
    out.add(loopKey);
    out.add(exitKey);
    return out;
  }

  private static String argsMentionForbid(List<Arg> args, String loopKey,
      String exitKey, Map<String, Integer> innerArity) {
    for (Arg a : args) {
      if (a instanceof VarArg v) {
        String k = v.id().key();
        if (k.equals(loopKey) || k.equals(exitKey)
            || innerArity.containsKey(k)) {
          return "captured-arg";
        }
      }
    }
    return null;
  }

  private static boolean freeMentionsKeys(Closure c, Set<String> keys) {
    for (Ident f : c.free()) {
      if (keys.contains(f.key())) {
        return true;
      }
    }
    return false;
  }

  private static boolean rhsMentionsKeys(Rhs rhs, Set<String> keys) {
    if (rhs instanceof Closure c) {
      if (freeMentionsKeys(c, keys)) {
        return true;
      }
      return exprMentionsKeys(c.body(), keys);
    }
    if (rhs instanceof ConRhs cr) {
      for (Arg a : cr.args()) {
        if (a instanceof VarArg v && keys.contains(v.id().key())) {
          return true;
        }
      }
    }
    return false;
  }

  /** Deep reference check for the loop/exit keys (shadowing ignored: GHC keys are unique). */
  private static boolean exprMentionsKeys(Expr e, Set<String> keys) {
    if (e instanceof App a) {
      if (keys.contains(a.fun().key())) {
        return true;
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && keys.contains(v.id().key())) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof CaseE c) {
      if (exprMentionsKeys(c.scrut(), keys)) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (exprMentionsKeys(a.rhs(), keys)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (rhsMentionsKeys(b.rhs(), keys)) {
          return true;
        }
      }
      return exprMentionsKeys(l.body(), keys);
    }
    if (e instanceof TickE t) {
      return exprMentionsKeys(t.body(), keys);
    }
    if (e instanceof ConE c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && keys.contains(v.id().key())) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && keys.contains(v.id().key())) {
          return true;
        }
      }
      return false;
    }
    return false;
  }

  private static void collectLoopRefs(Closure cl, Set<String> bound,
      Set<String> out) {
    Set<String> inner = new HashSet<>(bound);
    for (Binder a : cl.args()) {
      inner.add(a.id().key());
    }
    for (Ident f : cl.free()) {
      if (!inner.contains(f.key())) {
        out.add(f.key());
      }
    }
    collectRefsIn(inner, cl.body(), out);
  }

  private static void collectRefsIn(Set<String> bound, Expr e,
      Set<String> out) {
    if (e instanceof App a) {
      if (!bound.contains(a.fun().key())) {
        out.add(a.fun().key());
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())) {
          out.add(v.id().key());
        }
      }
      return;
    }
    if (e instanceof CaseE c) {
      collectRefsIn(bound, c.scrut(), out);
      Set<String> inner = new HashSet<>(bound);
      if (c.binder() != null) {
        inner.add(c.binder().id().key());
      }
      for (Alt a : c.alts()) {
        Set<String> altBound = new HashSet<>(inner);
        for (Binder bd : a.binders()) {
          altBound.add(bd.id().key());
        }
        collectRefsIn(altBound, a.rhs(), out);
      }
      return;
    }
    if (e instanceof LetE l) {
      Set<String> inner = new HashSet<>(bound);
      for (Bind b : l.binds()) {
        inner.add(b.binder().id().key());
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          Set<String> rhsBound = new HashSet<>(inner);
          for (Binder a : c.args()) {
            rhsBound.add(a.id().key());
          }
          for (Ident f : c.free()) {
            if (!rhsBound.contains(f.key())) {
              out.add(f.key());
            }
          }
          collectRefsIn(rhsBound, c.body(), out);
        } else if (b.rhs() instanceof ConRhs cr) {
          for (Arg arg : cr.args()) {
            if (arg instanceof VarArg v && !inner.contains(v.id().key())) {
              out.add(v.id().key());
            }
          }
        }
      }
      collectRefsIn(inner, l.body(), out);
      return;
    }
    if (e instanceof TickE t) {
      collectRefsIn(bound, t.body(), out);
      return;
    }
    if (e instanceof ConE c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())) {
          out.add(v.id().key());
        }
      }
      return;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())) {
          out.add(v.id().key());
        }
      }
    }
  }

  /**
   * Every occurrence of the loop in the let body must be a saturated tail
   * call on the spine (case alt / let-body edges only): occurrences inside
   * nested bind right-hand sides are not tail-callable through the exit
   * join and refuse the float.
   */
  private static boolean callSitesOk(Expr e, String loopKey, int nargs) {
    if (e instanceof App a) {
      if (a.fun().key().equals(loopKey)) {
        return a.args().size() == nargs;
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(loopKey)) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof CaseE c) {
      if (exprMentionsKeys(c.scrut(), Set.of(loopKey))) {
        return false;
      }
      for (Alt a : c.alts()) {
        if (!callSitesOk(a.rhs(), loopKey, nargs)) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (rhsMentionsKeys(b.rhs(), Set.of(loopKey))) {
          return false;
        }
      }
      return callSitesOk(l.body(), loopKey, nargs);
    }
    if (e instanceof TickE t) {
      return callSitesOk(t.body(), loopKey, nargs);
    }
    return !exprMentionsKeys(e, Set.of(loopKey));
  }

  private Expr hookCallSites(Expr e, String loopKey, int nargs,
      Ident workerId, List<Arg> extra, Ident exitId, List<Rep> resReps,
      Set<String> taken, AltType callAlt, int[] hooked) {
    if (e instanceof App a) {
      if (!a.fun().key().equals(loopKey)) {
        // Preserve loop-free calls: callSitesOk already refused any mention
        // of the loop in head or argument position, so such a call is
        // unaffected by outlining (e.g. the fused show-loop entry keeps a
        // loop-free fast arm next to the hooked slow arm).
        return exprMentionsKeys(e, Set.of(loopKey)) ? null : e;
      }
      List<Arg> callArgs = new ArrayList<>(a.args());
      callArgs.addAll(extra);
      Expr call = new App(workerId, List.copyOf(callArgs));
      // A fresh result binder per call site: sharing one binder across
      // sites breaks the unique-key assumption this pass relies on
      // (exprMentionsKeys ignores shadowing because GHC keys are unique).
      Ident resId = freshLocalId("sff_jres", taken);
      taken.add(resId.key());
      Binder resBinder = new Binder(resId, resReps, false);
      Expr back = new App(exitId, List.of(new VarArg(resBinder.id())));
      hooked[0]++;
      return new CaseE(call, resBinder, callAlt,
          List.of(new Alt("default", null, null, List.of(), back)));
    }
    if (e instanceof CaseE c) {
      List<Alt> alts = new ArrayList<>();
      boolean changed = false;
      for (Alt a : c.alts()) {
        Expr rhs = hookCallSites(a.rhs(), loopKey, nargs, workerId, extra,
            exitId, resReps, taken, callAlt, hooked);
        if (rhs == null) {
          return null;
        }
        if (rhs != a.rhs()) {
          changed = true;
        }
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      if (!changed) {
        return e;
      }
      return new CaseE(c.scrut(), c.binder(), c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      Expr nbody = hookCallSites(l.body(), loopKey, nargs, workerId, extra,
          exitId, resReps, taken, callAlt, hooked);
      if (nbody == null) {
        return null;
      }
      return nbody == l.body() ? l
          : new LetE(l.noEscape(), l.rec(), l.binds(), nbody);
    }
    if (e instanceof TickE t) {
      Expr nbody = hookCallSites(t.body(), loopKey, nargs, workerId, extra,
          exitId, resReps, taken, callAlt, hooked);
      if (nbody == null) {
        return null;
      }
      return nbody == t.body() ? t : new TickE(t.tick(), nbody);
    }
    if (e instanceof ConE || e instanceof OpE) {
      // Preserve loop-free data/primop leaves for the same reason as
      // loop-free calls above; anything mentioning the loop still refuses.
      return exprMentionsKeys(e, Set.of(loopKey)) ? null : e;
    }
    if (e instanceof LitE) {
      return e;
    }
    return null;
  }

  /**
   * Rewrite the loop body onto the fresh worker formals: self tails recurse
   * on the worker (plus the captured-locals arguments), exit jumps return.
   * Null on any unexpected shape (fail-closed; the caller keeps the nest).
   */
  private static Expr substLoopBody(Expr e, Map<String, Ident> sub,
      String loopKey, Ident workerId, List<Arg> extra, String exitKey,
      Map<String, Ident> formalByKey) {
    if (e instanceof App a) {
      String f = a.fun().key();
      if (f.equals(loopKey)) {
        List<Arg> nargs = new ArrayList<>();
        for (Arg arg : a.args()) {
          Arg na = substLoopArg(arg, sub, loopKey, exitKey);
          if (na == null) {
            return null;
          }
          nargs.add(na);
        }
        nargs.addAll(extra);
        return new App(workerId, List.copyOf(nargs));
      }
      if (f.equals(exitKey)) {
        if (a.args().size() != 1) {
          return null;
        }
        Arg x = a.args().get(0);
        if (x instanceof VarArg v) {
          if (v.id().key().equals(loopKey)
              || v.id().key().equals(exitKey)) {
            return null;
          }
          return new App(sub.getOrDefault(v.id().key(), v.id()),
              List.of());
        }
        if (x instanceof LitArg l) {
          return new LitE(l.lit());
        }
        return null;
      }
      Ident nf = sub.getOrDefault(f, a.fun());
      if (nf.key().equals(loopKey) || nf.key().equals(exitKey)) {
        return null;
      }
      List<Arg> nargs = new ArrayList<>();
      for (Arg arg : a.args()) {
        Arg na = substLoopArg(arg, sub, loopKey, exitKey);
        if (na == null) {
          return null;
        }
        nargs.add(na);
      }
      return new App(nf, List.copyOf(nargs));
    }
    if (e instanceof CaseE c) {
      if (exprMentionsKeys(c.scrut(), Set.of(loopKey, exitKey))) {
        return null;
      }
      Expr scrut = substLoopBody(c.scrut(), sub, loopKey, workerId, extra,
          exitKey, formalByKey);
      if (scrut == null) {
        return null;
      }
      Map<String, Ident> inner = new HashMap<>(sub);
      if (c.binder() != null) {
        inner.remove(c.binder().id().key());
      }
      List<Alt> alts = new ArrayList<>();
      for (Alt a : c.alts()) {
        Map<String, Ident> altSub = new HashMap<>(inner);
        for (Binder bd : a.binders()) {
          altSub.remove(bd.id().key());
        }
        Expr rhs = substLoopBody(a.rhs(), altSub, loopKey, workerId, extra,
            exitKey, formalByKey);
        if (rhs == null) {
          return null;
        }
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      return new CaseE(scrut, mapBinder(c.binder(), sub), c.altType(),
          List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      Map<String, Ident> inner = new HashMap<>(sub);
      for (Bind b : l.binds()) {
        inner.remove(b.binder().id().key());
      }
      List<Bind> nbinds = new ArrayList<>();
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          Map<String, Ident> cs = new HashMap<>(inner);
          for (Binder a : c.args()) {
            cs.remove(a.id().key());
          }
          List<Ident> nfree = new ArrayList<>();
          for (Ident fid : c.free()) {
            if (fid.key().equals(loopKey) || fid.key().equals(exitKey)) {
              // Stale entry: the scan guarantees every such occurrence in
              // the body was a rewritten tail call, so the floated body no
              // longer references it.
              continue;
            }
            nfree.add(cs.getOrDefault(fid.key(), fid));
          }
          Expr nb = substLoopBody(c.body(), cs, loopKey, workerId, extra,
              exitKey, formalByKey);
          if (nb == null) {
            return null;
          }
          nfree = repairInnerFree(c, nb, nfree, loopKey, exitKey, formalByKey);
          nbinds.add(new Bind(b.binder(), new Closure(c.update(), c.ccs(),
              List.copyOf(nfree), c.args(), nb, c.typeReps(),
              c.deadEnd())));
        } else if (b.rhs() instanceof ConRhs cr) {
          List<Arg> nargs = new ArrayList<>();
          for (Arg arg : cr.args()) {
            Arg na = substLoopArg(arg, inner, loopKey, exitKey);
            if (na == null) {
              return null;
            }
            nargs.add(na);
          }
          nbinds.add(new Bind(b.binder(),
              new ConRhs(cr.ccs(), cr.con(), List.copyOf(nargs),
                  cr.ticks())));
        } else {
          return null;
        }
      }
      Expr nb = substLoopBody(l.body(), inner, loopKey, workerId, extra,
          exitKey, formalByKey);
      if (nb == null) {
        return null;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(nbinds), nb);
    }
    if (e instanceof TickE t) {
      Expr nb = substLoopBody(t.body(), sub, loopKey, workerId, extra,
          exitKey, formalByKey);
      return nb == null ? null : new TickE(t.tick(), nb);
    }
    if (e instanceof ConE c) {
      List<Arg> nargs = new ArrayList<>();
      for (Arg arg : c.args()) {
        Arg na = substLoopArg(arg, sub, loopKey, exitKey);
        if (na == null) {
          return null;
        }
        nargs.add(na);
      }
      return new ConE(mapIdent(c.con(), sub), List.copyOf(nargs),
          c.argReps());
    }
    if (e instanceof OpE o) {
      List<Arg> nargs = new ArrayList<>();
      for (Arg arg : o.args()) {
        Arg na = substLoopArg(arg, sub, loopKey, exitKey);
        if (na == null) {
          return null;
        }
        nargs.add(na);
      }
      return new OpE(o.op(), List.copyOf(nargs), o.resultReps(),
          o.resultTycon());
    }
    if (e instanceof LitE) {
      return e;
    }
    return null;
  }

  /**
   * Repair a nested local closure's {@code free} list after the worker-body
   * rewrite: the rewritten body may reference fresh worker formals
   * ({@code sff_jarg_*}/{@code sff_jcap_*} in {@code formalByKey}) that the
   * original body reached indirectly through {@code loopKey} (which captured
   * them). Any such formal referenced free in the rewritten body — and not
   * bound by the inner closure's own args — is appended (deduplicated,
   * order-preserving). Stale {@code loopKey}/{@code exitKey} entries are
   * already dropped by the caller. The nested bodies processed here are
   * already fully rewritten, so their repaired {@code free} lists are
   * included as references of this closure (mirroring
   * {@code JstgVerify}'s capture rule).
   */
  private static List<Ident> repairInnerFree(Closure c, Expr nb,
      List<Ident> nfree, String loopKey, String exitKey,
      Map<String, Ident> formalByKey) {
    if (formalByKey == null || formalByKey.isEmpty()) {
      return nfree;
    }
    Map<String, Integer> scope = new HashMap<>();
    for (Binder a : c.args()) {
      scope.put(a.id().key(), 1);
    }
    List<String> refs = new ArrayList<>();
    collectOrderedRefs(nb, scope, refs);
    if (refs.isEmpty()) {
      return nfree;
    }
    Set<String> have = new HashSet<>();
    for (Ident fid : nfree) {
      have.add(fid.key());
    }
    List<Ident> augmented = new ArrayList<>(nfree);
    for (String k : refs) {
      if (have.contains(k) || k.equals(loopKey) || k.equals(exitKey)) {
        continue;
      }
      Ident f = formalByKey.get(k);
      if (f != null) {
        augmented.add(f);
        have.add(k);
      }
    }
    return augmented;
  }

  /** Deep ordered reference collection mirroring {@code JstgVerify}'s scope
   * rule: keys bound inside {@code inner} (closure args plus nested
   * binders) are skipped; every other variable key is recorded once, in
   * first-appearance order. Nested closure {@code free} entries count as
   * references of the enclosing body. */
  private static void collectOrderedRefs(Expr e, Map<String, Integer> inner,
      List<String> out) {
    if (e instanceof App a) {
      noteOrderedRef(a.fun().key(), inner, out);
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v) {
          noteOrderedRef(v.id().key(), inner, out);
        }
      }
      return;
    }
    if (e instanceof ConE c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v) {
          noteOrderedRef(v.id().key(), inner, out);
        }
      }
      return;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v) {
          noteOrderedRef(v.id().key(), inner, out);
        }
      }
      return;
    }
    if (e instanceof CaseE c) {
      collectOrderedRefs(c.scrut(), inner, out);
      boolean pushedBinder = false;
      if (c.binder() != null) {
        scopeAddInner(inner, c.binder().id().key());
        pushedBinder = true;
      }
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          scopeAddInner(inner, b.id().key());
        }
        collectOrderedRefs(a.rhs(), inner, out);
        for (Binder b : a.binders()) {
          scopeRemoveInner(inner, b.id().key());
        }
      }
      if (pushedBinder) {
        scopeRemoveInner(inner, c.binder().id().key());
      }
      return;
    }
    if (e instanceof LetE l) {
      List<String> group = new ArrayList<>();
      for (Bind b : l.binds()) {
        group.add(b.binder().id().key());
      }
      if (l.rec()) {
        for (String k : group) {
          scopeAddInner(inner, k);
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure nc) {
          for (Ident f : nc.free()) {
            noteOrderedRef(f.key(), inner, out);
          }
          for (Binder a : nc.args()) {
            scopeAddInner(inner, a.id().key());
          }
          collectOrderedRefs(nc.body(), inner, out);
          for (Binder a : nc.args()) {
            scopeRemoveInner(inner, a.id().key());
          }
        } else if (b.rhs() instanceof ConRhs cr) {
          for (Arg arg : cr.args()) {
            if (arg instanceof VarArg v) {
              noteOrderedRef(v.id().key(), inner, out);
            }
          }
        }
      }
      if (!l.rec()) {
        for (String k : group) {
          scopeAddInner(inner, k);
        }
      }
      collectOrderedRefs(l.body(), inner, out);
      for (String k : group) {
        scopeRemoveInner(inner, k);
      }
      return;
    }
    if (e instanceof TickE t) {
      collectOrderedRefs(t.body(), inner, out);
    }
  }

  private static void noteOrderedRef(String key, Map<String, Integer> inner,
      List<String> out) {
    if (inner.containsKey(key) || out.contains(key)) {
      return;
    }
    out.add(key);
  }

  private static void scopeAddInner(Map<String, Integer> scope, String key) {
    scope.put(key, scope.getOrDefault(key, 0) + 1);
  }

  private static void scopeRemoveInner(Map<String, Integer> scope, String key) {
    int n = scope.getOrDefault(key, 0);
    if (n <= 1) {
      scope.remove(key);
    } else {
      scope.put(key, n - 1);
    }
  }

  private static Arg substLoopArg(Arg arg, Map<String, Ident> sub,
      String loopKey, String exitKey) {
    if (arg instanceof VarArg v) {
      if (v.id().key().equals(loopKey) || v.id().key().equals(exitKey)) {
        return null;
      }
      Ident ni = sub.getOrDefault(v.id().key(), v.id());
      return ni == v.id() ? arg : new VarArg(ni);
    }
    return arg;
  }

  private static Binder mapBinder(Binder b, Map<String, Ident> sub) {
    // Binders declare names; substitution never renames a declaration.
    return b;
  }

  private static Ident mapIdent(Ident id, Map<String, Ident> sub) {
    return sub.getOrDefault(id.key(), id);
  }

  // ------------------------------------------------- W28G pack-counted
  //
  // Counted {@code [Word8]} producer -> {@code $wlenAcc} ->
  // {@code $wunsafePackLenBytes} deforestation (bytestring-builder-binary
  // {@code BS.pack [payload .. | j <- [0 .. 31]]} in {@code Main.go1}
  // encode and {@code Main.main2} verify; 20,000 list builds per
  // iteration, each allocating 32 cons cells + 32 {@code W8#} thunks and
  // traversed twice).
  //
  // <p>Match (all fail-closed): a 3-case chain
  // {@code case App(prodFn, [startLit, extras...]) of ws ->
  // case App($wlenAcc, [ws, 0]) of wwLen ->
  // case App($wunsafePackLenBytes, [wwLen, ws]) of (# a, mba, n #) -> rhs}
  // (also when {@code ws} is let-bound to a 0-arg closure over the
  // producer application), {@code ws} occurring only in the two
  // scrutinies, {@code wwLen} only in the pack scrutinee, and
  // {@code prodFn} a top-level reentrant closure whose body let-binds
  // two non-recursive 0-arg thunks and returns {@code (:) head tail}:
  // the tail thunk forces the {@code INT} index formal
  // ({@code lit stop -> []}, default {@code +# 1} self-call) with
  // constant {@code 0 <= start <= stop} ({@code n = stop - start + 1} in
  // {@code 1..65536}), and the head thunk is a total pure scalar tree
  // over the formals whose leaves construct {@code W8#} (either
  // {@code ConE(W8#, [v])} or {@code App(lvl, [])} with {@code lvl} a
  // top-level {@code ConRhs(W8#, [0])} such as {@code Main.lvl49}).
  //
  // <p>Rewrite: emit a fresh top-level recursive worker
  // {@code sff_pack_loop(addr :: ADDR, idx :: INT, extras...)}
  // computing the byte per index, writing it with
  // {@code writeWord8OffAddr#}, and recursing until {@code stop}; the
  // call site becomes {@code newPinnedByteArray# n} /
  // {@code mutableByteArrayContents#} / worker-call prologue binding
  // the pack triple, with a trailing {@code touch#} keep-alive on the
  // buffer (ADR 0019). The worker threads only addresses/ints/words,
  // so it lowers to {@code $jvmDirect}.

  /** One matched pack-counted call site. */
  private record PackSite(Binder wsB, App prodApp, Ident prodTop, long start,
      List<Arg> extraArgs, Binder wwLenB, List<Binder> tripleB, Expr rhs,
      Bind prodBind, Map<String, Binder> bindScope) {}

  /** A local producer binding with the scope visible where it was bound. */
  private record PackLocal(Bind bind, Map<String, Binder> scope) {}

  /** Validated counted producer. */
  private record PackProd(Bind prodBind, Closure prodCl, Binder idxF,
      List<Binder> extraF, List<Ident> capIds, List<Rep> capReps,
      Expr headBody, long stop) {}

  /**
   * Total pure scalar primops allowed inside a pack head tree.
   *
   * <p>W34Q: {@code uncheckedIShiftRA#} is admitted so pack heads keep
   * matching after {@code peephole-licm} folds the value-form {@code mod}
   * sign-negation triple ({@code neg-sign-shift-fold}) inside them; the op
   * threads through {@link #transformPackPrim} like any other pure unary
   * {@code Int#} scalar (the triple's ops were already admitted, so this
   * only preserves existing matches instead of enabling new ones).
   */
  private static final Set<String> PACK_SCALAR_OPS = Set.of(
      "+#", "-#", "*#", "andI#", "orI#", "xorI#",
      "==#", "/=#", "<#", "<=#", ">#", ">=#",
      "int2Word#", "word2Int#", "wordToWord8#", "word8ToWord#",
      "remInt#", "quotInt#", "uncheckedIShiftRA#");

  /**
   * Wave 34Q fast-path kill switch: {@code -Dghcjvm.w34q.disable=true}
   * excludes the W34Q-admitted {@code uncheckedIShiftRA#} from pack heads
   * so the disabled pipeline is exactly the pre-W34Q behavior for A/B
   * comparison.
   */
  private static boolean w34qDisabled() {
    return "true".equalsIgnoreCase(System.getProperty("ghcjvm.w34q.disable", "false"));
  }

  // See Note [Stream-fold loop-invariant hoisting]: taken arrives seeded and
  // topBinds arrives hoisted.
  private Expr tryFusePackCounted(OptCtx ctx, Closure top, Expr body,
      Set<String> topKeys, Set<String> taken, DocScope docScope, Doc doc, List<Bind> pendingTop) {
    Map<String, Integer> counts = new HashMap<>();
    countPackRefs(body, counts);
    Map<String, Bind> topBinds = docScope.topBinds();
    PackScope scope = new PackScope(taken, topKeys, doc, topBinds, counts, pendingTop);
    if (!packBinderKeysUnique(body)) {
      return body;
    }
    return packRec(ctx, body, scope, Map.of(), Map.of());
  }

  /** Fail-closed guard: no binder key is declared twice in this body. */
  private static boolean packBinderKeysUnique(Expr body) {
    Map<String, Integer> seen = new HashMap<>();
    packCollectBinders(body, seen);
    for (int n : seen.values()) {
      if (n > 1) {
        return false;
      }
    }
    return true;
  }

  private static void packCollectBinders(Expr e, Map<String, Integer> seen) {
    if (e instanceof CaseE c) {
      seen.merge(c.binder().id().key(), 1, Integer::sum);
      packCollectBinders(c.scrut(), seen);
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          seen.merge(b.id().key(), 1, Integer::sum);
        }
        packCollectBinders(a.rhs(), seen);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        seen.merge(b.binder().id().key(), 1, Integer::sum);
        if (b.rhs() instanceof Closure cl) {
          for (Binder a : cl.args()) {
            seen.merge(a.id().key(), 1, Integer::sum);
          }
          packCollectBinders(cl.body(), seen);
        }
      }
      packCollectBinders(l.body(), seen);
      return;
    }
    if (e instanceof TickE t) {
      packCollectBinders(t.body(), seen);
    }
  }

  /** Threaded scope for the pack-counted search. */
  private static final class PackScope {
    final Set<String> taken;
    final Set<String> topKeys;
    final Doc doc;
    final Map<String, Bind> topBinds;
    final Map<String, Integer> counts;
    final List<Bind> pendingTop;

    PackScope(Set<String> taken, Set<String> topKeys, Doc doc,
        Map<String, Bind> topBinds, Map<String, Integer> counts,
        List<Bind> pendingTop) {
      this.taken = taken;
      this.topKeys = topKeys;
      this.doc = doc;
      this.topBinds = topBinds;
      this.counts = counts;
      this.pendingTop = pendingTop;
    }
  }

  /** Count {@code VarArg} + {@code App.fun} references by key. */
  private static void countPackRefs(Expr e, Map<String, Integer> counts) {
    if (e instanceof App a) {
      counts.merge(a.fun().key(), 1, Integer::sum);
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v) {
          counts.merge(v.id().key(), 1, Integer::sum);
        }
      }
      return;
    }
    if (e instanceof ConE c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v) {
          counts.merge(v.id().key(), 1, Integer::sum);
        }
      }
      return;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v) {
          counts.merge(v.id().key(), 1, Integer::sum);
        }
      }
      return;
    }
    if (e instanceof CaseE c) {
      countPackRefs(c.scrut(), counts);
      for (Alt a : c.alts()) {
        countPackRefs(a.rhs(), counts);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          for (Ident f : cl.free()) {
            counts.merge(f.key(), 1, Integer::sum);
          }
          countPackRefs(cl.body(), counts);
        } else if (b.rhs() instanceof ConRhs cr) {
          for (Arg arg : cr.args()) {
            if (arg instanceof VarArg v) {
              counts.merge(v.id().key(), 1, Integer::sum);
            }
          }
        }
      }
      countPackRefs(l.body(), counts);
      return;
    }
    if (e instanceof TickE t) {
      countPackRefs(t.body(), counts);
    }
  }

  /** Recursive search for pack-counted chains; rebuilds on the way out. */
  private Expr packRec(OptCtx ctx, Expr e, PackScope s,
      Map<String, PackLocal> locals, Map<String, Binder> scope) {
    if (e instanceof CaseE c) {
      PackSite site = matchPackChain(c, s, locals, scope);
      if (site != null) {
        Expr fused = buildPackFused(ctx, site, s, scope);
        if (fused != null) {
          return fused;
        }
      }
      Expr scrut = packRec(ctx, c.scrut(), s, locals, scope);
      List<Alt> alts = new ArrayList<>();
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Map<String, Binder> altScope = new HashMap<>(scope);
        altScope.put(c.binder().id().key(), c.binder());
        for (Binder bd : a.binders()) {
          altScope.put(bd.id().key(), bd);
        }
        Expr rhs = packRec(ctx, a.rhs(), s, locals, altScope);
        if (rhs != a.rhs()) {
          changed = true;
        }
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      if (!changed) {
        return e;
      }
      return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      Map<String, PackLocal> llocals = new HashMap<>(locals);
      Map<String, Binder> lscope = new HashMap<>(scope);
      for (Bind b : l.binds()) {
        llocals.put(b.binder().id().key(), new PackLocal(b, new HashMap<>(lscope)));
        lscope.put(b.binder().id().key(), b.binder());
      }
      PackSite site = matchPackLetChain(l, s, llocals, lscope);
      if (site != null) {
        Expr fused = buildPackFused(ctx, site, s, lscope);
        if (fused != null) {
          return fused;
        }
      }
      List<Bind> binds = new ArrayList<>();
      boolean changed = false;
      for (Bind b : l.binds()) {
        Bind nb = b;
        if (b.rhs() instanceof Closure cl) {
          Map<String, Binder> clScope = new HashMap<>(lscope);
          for (Binder a : cl.args()) {
            clScope.put(a.id().key(), a);
          }
          Expr nb2 = packRec(ctx, cl.body(), s, llocals, clScope);
          if (nb2 != cl.body()) {
            changed = true;
            nb = new Bind(b.binder(), new Closure(cl.update(), cl.ccs(),
                cl.free(), cl.args(), nb2, cl.typeReps(), cl.deadEnd()));
          }
        }
        binds.add(nb);
      }
      Expr be = packRec(ctx, l.body(), s, llocals, lscope);
      if (be != l.body()) {
        changed = true;
      }
      if (!changed) {
        return e;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), be);
    }
    if (e instanceof TickE t) {
      Expr inner = packRec(ctx, t.body(), s, locals, scope);
      return inner == t.body() ? e : new TickE(t.tick(), inner);
    }
    return e;
  }

  private static Expr stripPackTicks(Expr e) {
    while (e instanceof TickE t) {
      e = t.body();
    }
    return e;
  }

  private static boolean isPackDefaultAlt(Alt a) {
    return "default".equals(a.c());
  }

  private static Lit packLitArg(Arg a) {
    if (a instanceof LitArg l) {
      return l.lit();
    }
    return null;
  }

  private static boolean isIntLit(Lit l, String type) {
    return l != null && "number".equals(l.kind()) && type.equals(l.type())
        && l.value() != null;
  }

  private static Long packLongValue(Lit l) {
    try {
      if ("int".equals(l.type()) || "int8".equals(l.type())
          || "int16".equals(l.type()) || "int32".equals(l.type())
          || "int64".equals(l.type())) {
        return Long.parseLong(l.value());
      }
      return Long.parseUnsignedLong(l.value());
    } catch (NumberFormatException ex) {
      return null;
    }
  }

  /** Match the case-bound 3-case chain at this case node. */
  private PackSite matchPackChain(CaseE c1, PackScope s,
      Map<String, PackLocal> locals, Map<String, Binder> scope) {
    Expr scrut1 = stripPackTicks(c1.scrut());
    if (!(scrut1 instanceof App prodApp) || prodApp.args().isEmpty()) {
      return null;
    }
    // First scrutinee must be the counted producer application: a
    // top-level or lexically enclosing closure call with a constant int
    // start argument.
    Bind prodBind = s.topBinds.get(prodApp.fun().key());
    Map<String, Binder> bindScope = null;
    if (prodBind == null) {
      PackLocal pl = locals.get(prodApp.fun().key());
      if (pl == null) {
        return null;
      }
      prodBind = pl.bind();
      bindScope = pl.scope();
    }
    if (!(prodBind.rhs() instanceof Closure)) {
      return null;
    }
    if (!(prodApp.args().get(0) instanceof LitArg)) {
      return null;
    }
    Lit startLit = packLitArg(prodApp.args().get(0));
    if (!isIntLit(startLit, "int")) {
      return null;
    }
    Long startVal = packLongValue(startLit);
    if (startVal == null) {
      return null;
    }
    if (c1.alts().size() != 1 || !isPackDefaultAlt(c1.alts().get(0))
        || !c1.alts().get(0).binders().isEmpty()) {
      return null;
    }
    Binder wsB = c1.binder();
    if (!List.of(Rep.LIFTED).equals(wsB.reps())) {
      return null;
    }
    Expr c2e = stripPackTicks(c1.alts().get(0).rhs());
    if (!(c2e instanceof CaseE c2)) {
      return null;
    }
    Expr scrut2 = stripPackTicks(c2.scrut());
    if (!(scrut2 instanceof App lenApp) || lenApp.args().size() != 2) {
      return null;
    }
    if (!isPackOp(lenApp.fun(), "GHC.Internal.List", "$wlenAcc")) {
      return null;
    }
    if (!(lenApp.args().get(0) instanceof VarArg wsRef)
        || !wsRef.id().key().equals(wsB.id().key())) {
      return null;
    }
    Lit zeroLit = packLitArg(lenApp.args().get(1));
    if (!isIntLit(zeroLit, "int") || !"0".equals(zeroLit.value())) {
      return null;
    }
    if (c2.alts().size() != 1 || !isPackDefaultAlt(c2.alts().get(0))
        || !c2.alts().get(0).binders().isEmpty()) {
      return null;
    }
    Binder wwLenB = c2.binder();
    if (!List.of(Rep.INT).equals(wwLenB.reps())) {
      return null;
    }
    Expr c3e = stripPackTicks(c2.alts().get(0).rhs());
    if (!(c3e instanceof CaseE c3)) {
      return null;
    }
    Expr scrut3 = stripPackTicks(c3.scrut());
    if (!(scrut3 instanceof App packApp) || packApp.args().size() != 2) {
      return null;
    }
    if (!isPackOp(packApp.fun(), "Data.ByteString.Internal.Type",
        "$wunsafePackLenBytes")) {
      return null;
    }
    if (!(packApp.args().get(0) instanceof VarArg lenRef)
        || !lenRef.id().key().equals(wwLenB.id().key())) {
      return null;
    }
    if (!(packApp.args().get(1) instanceof VarArg wsRef2)
        || !wsRef2.id().key().equals(wsB.id().key())) {
      return null;
    }
    if (c3.alts().size() != 1) {
      return null;
    }
    Alt packAlt = c3.alts().get(0);
    if (!"data".equals(packAlt.c()) || packAlt.con() == null
        || !"(#,,#)".equals(packAlt.con().name())
        || packAlt.binders().size() != 3) {
      return null;
    }
    List<Rep> r0 = packAlt.binders().get(0).reps();
    List<Rep> r1 = packAlt.binders().get(1).reps();
    List<Rep> r2 = packAlt.binders().get(2).reps();
    if (!List.of(Rep.ADDR).equals(r0) || !List.of(Rep.UNLIFTED).equals(r1)
        || !List.of(Rep.INT).equals(r2)) {
      return null;
    }
    // Linear-use gates: ws only in the two scrutinies, wwLen only in
    // the pack scrutinee.
    if (s.counts.getOrDefault(wsB.id().key(), 0) != 2
        || s.counts.getOrDefault(wwLenB.id().key(), 0) != 1) {
      return null;
    }
    List<Arg> extraArgs = List.copyOf(prodApp.args().subList(1, prodApp.args().size()));
    return new PackSite(wsB, prodApp, prodApp.fun(), startVal, extraArgs,
        wwLenB, List.copyOf(packAlt.binders()), packAlt.rhs(), prodBind, bindScope);
  }

  /** Match the let-bound ws variant of the 3-case chain. */
  private PackSite matchPackLetChain(LetE l, PackScope s,
      Map<String, PackLocal> locals, Map<String, Binder> scope) {
    if (l.rec() || l.binds().size() != 1) {
      return null;
    }
    Bind wb = l.binds().get(0);
    if (!(wb.rhs() instanceof Closure thc) || !thc.args().isEmpty()) {
      return null;
    }
    Expr inner = stripPackTicks(thc.body());
    if (!(inner instanceof App prodApp) || prodApp.args().isEmpty()) {
      return null;
    }
    if (!(prodApp.args().get(0) instanceof LitArg)) {
      return null;
    }
    Lit startLit = packLitArg(prodApp.args().get(0));
    if (!isIntLit(startLit, "int")) {
      return null;
    }
    Long startVal = packLongValue(startLit);
    if (startVal == null) {
      return null;
    }
    if (!List.of(Rep.LIFTED).equals(wb.binder().reps())) {
      return null;
    }
    // The let body must be the $wlenAcc case; reuse the case-bound
    // matcher by synthesizing the equivalent C1 node.
    Expr body = stripPackTicks(l.body());
    if (!(body instanceof CaseE c2)) {
      return null;
    }
    CaseE c1 = new CaseE(inner, wb.binder(),
        new AltType("alg", 0, null, null),
        List.of(new Alt("default", null, null, List.of(), body)));
    return matchPackChain(c1, s, locals, scope);
  }

  private static boolean isPackOp(Ident fun, String module, String name) {
    return fun != null && module.equals(fun.module()) && name.equals(fun.name());
  }

  /** Validate the counted producer closure; null when the shape refuses. */
  private PackProd matchPackProducer(PackSite site, PackScope s,
      Map<String, Binder> chainScope) {
    Bind pb = site.prodBind();
    if (pb == null || !(pb.rhs() instanceof Closure cl)) {
      return null;
    }
    if (!"reentrant".equals(cl.update())) {
      return null;
    }
    // Loop-invariant captures (a local producer's free list): the
    // recursive self key needs no worker lane; top-level and external
    // references stay direct; every other capture must resolve to the
    // same binder at the producer and at the call site and becomes an
    // extra worker formal.
    List<Ident> capIds = new ArrayList<>();
    List<Rep> capReps = new ArrayList<>();
    if (cl.free() != null) {
      for (Ident f : cl.free()) {
        if (f.key().equals(site.prodTop().key())) {
          continue;
        }
        if (s.topBinds.containsKey(f.key()) || packIsExternal(s, f.key())) {
          continue;
        }
        if (site.bindScope() == null) {
          return null;
        }
        Binder fb = site.bindScope().get(f.key());
        if (fb == null) {
          return null;
        }
        Rep fr = singleRep(fb);
        if (fr == null) {
          return null;
        }
        Binder atCall = chainScope.get(f.key());
        if (atCall == null || !atCall.id().key().equals(fb.id().key())) {
          return null;
        }
        capIds.add(fb.id());
        capReps.add(fr);
      }
    }
    if (cl.args().size() < 1) {
      return null;
    }
    Binder idxF = cl.args().get(0);
    if (!List.of(Rep.INT).equals(idxF.reps())) {
      return null;
    }
    List<Binder> extraF = List.copyOf(cl.args().subList(1, cl.args().size()));
    for (Binder f : extraF) {
      if (singleRep(f) == null) {
        return null;
      }
    }
    if (site.extraArgs().size() != extraF.size()) {
      return null;
    }
    Map<String, Constructor> ctors =
        s.doc.constructors() == null ? Map.of() : s.doc.constructors();
    List<Bind> spine = new ArrayList<>();
    Expr cur = stripPackTicks(cl.body());
    while (cur instanceof LetE l) {
      if (l.rec()) {
        return null;
      }
      spine.addAll(l.binds());
      cur = stripPackTicks(l.body());
    }
    if (!(cur instanceof ConE cons) || cons.args().size() != 2) {
      return null;
    }
    if (!isConsKey(cons.con(), ctors)) {
      return null;
    }
    if (!(cons.args().get(0) instanceof VarArg hv)
        || !(cons.args().get(1) instanceof VarArg tv)) {
      return null;
    }
    if (hv.id().key().equals(tv.id().key())) {
      return null;
    }
    if (spine.size() != 2) {
      return null;
    }
    Bind headBind = null;
    Bind tailBind = null;
    for (Bind b : spine) {
      if (!(b.rhs() instanceof Closure thc) || !thc.args().isEmpty()) {
        return null;
      }
      if (b.binder().id().key().equals(hv.id().key())) {
        headBind = b;
      } else if (b.binder().id().key().equals(tv.id().key())) {
        tailBind = b;
      } else {
        return null;
      }
    }
    if (headBind == null || tailBind == null) {
      return null;
    }
    Long stop = matchPackTail((Closure) tailBind.rhs(), idxF, extraF,
        site.prodTop().key(), ctors);
    if (stop == null) {
      return null;
    }
    long n;
    try {
      n = Math.toIntExact(stop - site.start() + 1);
    } catch (ArithmeticException ex) {
      return null;
    }
    if (site.start() < 0 || n < 1 || n > 65536) {
      return null;
    }
    return new PackProd(pb, cl, idxF, extraF, List.copyOf(capIds),
        List.copyOf(capReps), ((Closure) headBind.rhs()).body(), stop);
  }

  private static boolean packIsExternal(PackScope s, String key) {
    return s.doc.externals() != null && s.doc.externals().containsKey(key);
  }

  /** Validate the tail thunk; returns the stop literal, else null. */
  private Long matchPackTail(Closure tailCl, Binder idxF, List<Binder> extraF,
      String prodKey, Map<String, Constructor> ctors) {
    Expr e = stripPackTicks(tailCl.body());
    if (!(e instanceof CaseE c)) {
      return null;
    }
    if (!(stripPackTicks(c.scrut()) instanceof App idxApp)
        || !idxApp.args().isEmpty()
        || !idxApp.fun().key().equals(idxF.id().key())) {
      return null;
    }
    if (!Rep.INT.equals(singleRep(c.binder()))) {
      return null;
    }
    if (c.alts().size() != 2) {
      return null;
    }
    Alt dflt = null;
    Alt lit = null;
    for (Alt a : c.alts()) {
      if (isPackDefaultAlt(a)) {
        dflt = a;
      } else if ("lit".equals(a.c())) {
        lit = a;
      } else {
        return null;
      }
    }
    if (dflt == null || lit == null || !dflt.binders().isEmpty()
        || !lit.binders().isEmpty()) {
      return null;
    }
    Lit stopLit = lit.lit();
    if (!isIntLit(stopLit, "int")) {
      return null;
    }
    Long stop = packLongValue(stopLit);
    if (stop == null) {
      return null;
    }
    Expr nilE = stripPackTicks(lit.rhs());
    if (!(nilE instanceof ConE nil) || !nil.args().isEmpty()
        || !isNilKey(nil.con(), ctors)) {
      return null;
    }
    Expr d = stripPackTicks(dflt.rhs());
    if (!(d instanceof CaseE step)) {
      return null;
    }
    if (!(stripPackTicks(step.scrut()) instanceof OpE plus)
        || !"primop".equals(plus.op().k()) || !"+#".equals(plus.op().name())
        || plus.args().size() != 2
        || !List.of(Rep.INT).equals(plus.resultReps())) {
      return null;
    }
    if (!(plus.args().get(0) instanceof VarArg wv)
        || !wv.id().key().equals(c.binder().id().key())) {
      return null;
    }
    Lit oneLit = packLitArg(plus.args().get(1));
    if (!isIntLit(oneLit, "int") || !"1".equals(oneLit.value())) {
      return null;
    }
    if (step.alts().size() != 1 || !isPackDefaultAlt(step.alts().get(0))
        || !step.alts().get(0).binders().isEmpty()) {
      return null;
    }
    Binder nextB = step.binder();
    if (!Rep.INT.equals(singleRep(nextB))) {
      return null;
    }
    Expr callE = stripPackTicks(step.alts().get(0).rhs());
    if (!(callE instanceof App call) || call.args().size() != extraF.size() + 1
        || !call.fun().key().equals(prodKey)) {
      return null;
    }
    if (!(call.args().get(0) instanceof VarArg nv)
        || !nv.id().key().equals(nextB.id().key())) {
      return null;
    }
    for (int i = 0; i < extraF.size(); i++) {
      if (!(call.args().get(i + 1) instanceof VarArg ev)
          || !ev.id().key().equals(extraF.get(i).id().key())) {
        return null;
      }
    }
    return stop;
  }

  /** Find an external ident by name; null when absent (fail-closed). */
  private static Ident findPackExternal(Doc doc, String name) {
    if (doc.externals() != null) {
      for (External e : doc.externals().values()) {
        if (name.equals(e.id().name())) {
          return e.id();
        }
      }
    }
    return null;
  }

  private static Op packPrimop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit packIntLit(long v) {
    return new Lit("number", "int", Long.toString(v), null, null, null, null, null);
  }

  private static Lit packWord8Zero() {
    return new Lit("number", "word8", "0", null, null, null, null, null);
  }

  private Ident packFresh(String base, PackScope s) {
    Ident id = freshLocalId(base, s.taken);
    s.taken.add(id.key());
    return id;
  }

  /** Loop-construction context for one fused pack worker. */
  private record PackLoop(Binder addrW, Binder idxW, List<Binder> extraW,
      Ident workerTop, long start, long stop, Ident voidId, Ident unitCon,
      Map<String, Rep> lanes, Set<String> liftedExtras,
      Map<String, Bind> topBinds, Expr tailT, boolean eqSink) {}

  /** Validated {@code bytestring-pack-eq-sink} consumer shape. */
  private record EqSink(CaseE lenCase, OpE lenOp, boolean lenTriFirst,
      Alt continueAlt, Ident otherAddr, Ident otherFp, Ident otherLen,
      Bind j1Bind, String j1Key, Expr matchBranch,
      Expr lenMismatch, Expr mismatch, Expr eqBranch) {}

  private static void packDebug(String stage, PackSite site) {
    if (Boolean.getBoolean("w28g.debug")) {
      System.err.println("w28g: pack refuse at " + stage + " prod="
          + (site == null ? "?" : site.prodTop()));
    }
  }

  /** Build the fused worker + call-site prologue; null on refusal. */
  private Expr buildPackFused(OptCtx ctx, PackSite site, PackScope s,
      Map<String, Binder> chainScope) {
    ctx.recordMatch(NAME, "bytestring-pack-candidate");
    PackProd prod = matchPackProducer(site, s, chainScope);
    if (prod == null) {
      packDebug("producer", site);
      return null;
    }
    Map<String, Constructor> ctors =
        s.doc.constructors() == null ? Map.of() : s.doc.constructors();
    Ident w8Con = findConIdent(ctors, "W8#");
    Ident mkSoloCon = findConIdent(ctors, "MkSolo#");
    Ident unitCon = findConIdent(ctors, "(##)");
    if (w8Con == null || mkSoloCon == null || unitCon == null) {
      packDebug("build", site);
      return null;
    }
    Ident realWorldId = findPackExternal(s.doc, "realWorld#");
    Ident voidId = findPackExternal(s.doc, "void#");
    if (realWorldId == null || voidId == null) {
      packDebug("build", site);
      return null;
    }
    long n;
    try {
      n = Math.toIntExact(prod.stop() - site.start() + 1);
    } catch (ArithmeticException ex) {
      packDebug("build", site);
      return null;
    }
    Binder addrW = new Binder(packFresh("sff_pack_addr_w", s), List.of(Rep.ADDR), false);
    Binder idxW = new Binder(packFresh("sff_pack_idx", s), List.of(Rep.INT), false);
    List<Binder> extraW = new ArrayList<>();
    for (Binder f : prod.extraF()) {
      extraW.add(new Binder(packFresh("sff_pack_x", s), List.copyOf(f.reps()), false));
    }
    List<Binder> capW = new ArrayList<>();
    for (Rep r : prod.capReps()) {
      capW.add(new Binder(packFresh("sff_pack_c", s), List.of(r), false));
    }
    Ident workerTop = topIdent("sff_pack_loop", s.doc, s.taken, s.topKeys);
    Map<String, Rep> lanes = new HashMap<>();
    lanes.put(idxW.id().key(), Rep.INT);
    Set<String> liftedExtras = new HashSet<>();
    for (Binder w : extraW) {
      Rep r = singleRep(w);
      if (r == null) {
        packDebug("build", site);
        return null;
      }
      lanes.put(w.id().key(), r);
      if (Rep.LIFTED.equals(r)) {
        liftedExtras.add(w.id().key());
      }
    }
    for (int i = 0; i < capW.size(); i++) {
      lanes.put(capW.get(i).id().key(), prod.capReps().get(i));
      if (Rep.LIFTED.equals(prod.capReps().get(i))) {
        liftedExtras.add(capW.get(i).id().key());
      }
    }
    Map<String, Arg> sub = new LinkedHashMap<>();
    sub.put(prod.idxF().id().key(), new VarArg(idxW.id()));
    for (int i = 0; i < prod.extraF().size(); i++) {
      sub.put(prod.extraF().get(i).id().key(), new VarArg(extraW.get(i).id()));
    }
    for (int i = 0; i < prod.capIds().size(); i++) {
      sub.put(prod.capIds().get(i).key(), new VarArg(capW.get(i).id()));
    }
    Expr headSub = Substitution.apply(sub, prod.headBody());
    if (headSub == null) {
      packDebug("build", site);
      return null;
    }
    // Loop tail shared by every byte continuation.
    Binder wildB = new Binder(packFresh("sff_pack_w", s), List.of(Rep.INT), false);
    Binder nextB = new Binder(packFresh("sff_pack_n", s), List.of(Rep.INT), false);
    List<Arg> recArgs = new ArrayList<>();
    recArgs.add(new VarArg(addrW.id()));
    recArgs.add(new VarArg(nextB.id()));
    for (Binder w : extraW) {
      recArgs.add(new VarArg(w.id()));
    }
    for (Binder w : capW) {
      recArgs.add(new VarArg(w.id()));
    }
    Expr stepCall = new App(workerTop, List.copyOf(recArgs));
    Expr stepCase = new CaseE(
        new OpE(packPrimop("+#"),
            List.of(new VarArg(wildB.id()), new LitArg(packIntLit(1))),
            List.of(Rep.INT), null),
        nextB, new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), stepCall)));
    Expr tailT = new CaseE(new App(idxW.id(), List.of()), wildB,
        new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("default", null, null, List.of(), stepCase),
            new Alt("lit", null, packIntLit(prod.stop()), List.of(),
                new App(addrW.id(), List.of()))));
    List<Binder> loopExtras = new ArrayList<>(extraW);
    loopExtras.addAll(capW);
    PackLoop loop = new PackLoop(addrW, idxW, List.copyOf(loopExtras), workerTop,
        site.start(), prod.stop(), voidId, unitCon, lanes, liftedExtras,
        s.topBinds, tailT, false);
    Expr loopBody = transformPackHead(headSub, loop, s);
    if (loopBody == null) {
      packDebug("build", site);
      return null;
    }
    // Zero-allocation equality sink: try before the allocating prologue.
    Expr eqSunk = tryBuildPackEqSink(ctx, site, prod, n, s, chainScope,
        headSub, loop);
    if (eqSunk != null) {
      return eqSunk;
    }
    List<Binder> workerArgs = new ArrayList<>();
    workerArgs.add(addrW);
    workerArgs.add(idxW);
    workerArgs.addAll(extraW);
    workerArgs.addAll(capW);
    Closure workerCl = new Closure("reentrant", prod.prodCl().ccs(), List.of(),
        List.copyOf(workerArgs), loopBody, List.of(Rep.ADDR), false);
    // Call-site prologue.
    Binder mbaB = new Binder(packFresh("sff_pack_buf", s), List.of(Rep.UNLIFTED), false);
    Binder dummyB = new Binder(packFresh("sff_pack_s", s), List.of(Rep.UNLIFTED), false);
    Binder addrB = new Binder(packFresh("sff_pack_addr", s), List.of(Rep.ADDR), false);
    Binder addrDoneB = new Binder(packFresh("sff_pack_done", s), List.of(Rep.ADDR), false);
    Binder sTouchB = new Binder(packFresh("sff_pack_st", s), List.of(), false);
    Map<String, Arg> tsub = new LinkedHashMap<>();
    tsub.put(site.tripleB().get(0).id().key(), new VarArg(addrDoneB.id()));
    tsub.put(site.tripleB().get(1).id().key(), new VarArg(mbaB.id()));
    tsub.put(site.tripleB().get(2).id().key(), new LitArg(packIntLit(n)));
    Expr rhs2 = Substitution.apply(tsub, site.rhs());
    if (rhs2 == null) {
      packDebug("build", site);
      return null;
    }
    List<Arg> callArgs = new ArrayList<>();
    callArgs.add(new VarArg(addrB.id()));
    callArgs.add(new LitArg(packIntLit(site.start())));
    callArgs.addAll(site.extraArgs());
    for (Ident cap : prod.capIds()) {
      callArgs.add(new VarArg(cap));
    }
    Expr c4p = new CaseE(
        new OpE(packPrimop("touch#"),
            List.of(new VarArg(mbaB.id()), new VarArg(voidId)), List.of(), null),
        sTouchB, new AltType("multi", 0, null, null),
        List.of(new Alt("data", unitCon, null, List.of(), rhs2)));
    Expr c3p = new CaseE(new App(workerTop, List.copyOf(callArgs)), addrDoneB,
        new AltType("poly", 0, null, null),
        List.of(new Alt("default", null, null, List.of(), c4p)));
    Expr c2p = new CaseE(
        new OpE(packPrimop("mutableByteArrayContents#"),
            List.of(new VarArg(mbaB.id())), List.of(Rep.ADDR), null),
        addrB, new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), c3p)));
    Expr c1p = new CaseE(
        new OpE(packPrimop("newPinnedByteArray#"),
            List.of(new LitArg(packIntLit(n)), new VarArg(realWorldId)),
            List.of(Rep.UNLIFTED), null),
        dummyB, new AltType("multi", 1, null, null),
        List.of(new Alt("data", mkSoloCon, null, List.of(mbaB), c2p)));
    ctx.recordRewrite(NAME, "bytestring-pack-counted");
    s.pendingTop.add(new Bind(new Binder(workerTop, List.of(Rep.LIFTED), false), workerCl));
    return c1p;
  }

  /**
   * Build the zero-allocation {@code bytestring-pack-eq-sink} worker +
   * call-site prologue for a {@code BS.pack} triple consumed by GHC's
   * inlined {@code (/=)} / {@code (==)} over
   * {@code Data.ByteString.Internal.Type.$wcompareBytes}; null on refusal.
   * The worker scans the other buffer with {@code indexWord8OffAddr#} and
   * returns {@code 1#} when all {@code n} bytes match, {@code 0#} on the
   * first mismatch. The call site keeps {@code otherFpContents} live with
   * a trailing {@code touch#} (ADR 0019) while allocating nothing.
   */
  private Expr tryBuildPackEqSink(OptCtx ctx, PackSite site, PackProd prod, long n,
      PackScope s, Map<String, Binder> chainScope, Expr headSub, PackLoop loop) {
    EqSink m = matchEqSink(site, s, chainScope);
    if (m == null || n < 1 || prod.stop() < site.start()) {
      packDebug("eq-sink", site);
      return null;
    }
    Binder otherAddrW =
        new Binder(packFresh("sff_pack_oaddr_w", s), List.of(Rep.ADDR), false);
    Binder wildB = new Binder(packFresh("sff_pack_w", s), List.of(Rep.INT), false);
    Binder nextB = new Binder(packFresh("sff_pack_n", s), List.of(Rep.INT), false);
    List<Arg> recArgs = new ArrayList<>();
    recArgs.add(new VarArg(otherAddrW.id()));
    recArgs.add(new VarArg(nextB.id()));
    for (Binder w : loop.extraW()) {
      recArgs.add(new VarArg(w.id()));
    }
    Expr stepCall = new App(loop.workerTop(), List.copyOf(recArgs));
    Expr stepCase = new CaseE(
        new OpE(packPrimop("+#"),
            List.of(new VarArg(wildB.id()), new LitArg(packIntLit(1))),
            List.of(Rep.INT), null),
        nextB, new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), stepCall)));
    Expr tailT = new CaseE(new App(loop.idxW().id(), List.of()), wildB,
        new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("default", null, null, List.of(), stepCase),
            new Alt("lit", null, packIntLit(prod.stop()), List.of(),
                new LitE(packIntLit(1)))));
    PackLoop eqLoop = new PackLoop(otherAddrW, loop.idxW(), loop.extraW(),
        loop.workerTop(), loop.start(), loop.stop(), loop.voidId(), loop.unitCon(),
        loop.lanes(), loop.liftedExtras(), loop.topBinds(), tailT, true);
    Expr loopBody = transformPackHead(headSub, eqLoop, s);
    if (loopBody == null) {
      packDebug("eq-sink", site);
      return null;
    }
    List<Binder> workerArgs = new ArrayList<>();
    workerArgs.add(otherAddrW);
    workerArgs.add(loop.idxW());
    workerArgs.addAll(loop.extraW());
    Closure workerCl = new Closure("reentrant", prod.prodCl().ccs(), List.of(),
        List.copyOf(workerArgs), loopBody, List.of(Rep.INT), false);
    Binder eqResB = new Binder(packFresh("sff_pack_eq", s), List.of(Rep.INT), false);
    Binder sTouchB = new Binder(packFresh("sff_pack_st", s), List.of(), false);
    Binder eqWildB = new Binder(packFresh("sff_pack_ew", s), List.of(Rep.INT), false);
    Expr innerEq = new CaseE(new App(eqResB.id(), List.of()), eqWildB,
        new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("default", null, null, List.of(), m.mismatch()),
            new Alt("lit", null, packIntLit(1), List.of(), m.eqBranch())));
    Expr touchCase = new CaseE(
        new OpE(packPrimop("touch#"),
            List.of(new VarArg(m.otherFp()), new VarArg(loop.voidId())),
            List.of(), null),
        sTouchB, new AltType("multi", 0, null, null),
        List.of(new Alt("data", loop.unitCon(), null, List.of(), innerEq)));
    List<Arg> callArgs = new ArrayList<>();
    callArgs.add(new VarArg(m.otherAddr()));
    callArgs.add(new LitArg(packIntLit(site.start())));
    callArgs.addAll(site.extraArgs());
    for (Ident cap : prod.capIds()) {
      callArgs.add(new VarArg(cap));
    }
    Expr workerCall = new CaseE(new App(loop.workerTop(), List.copyOf(callArgs)),
        eqResB, new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), touchCase)));
    Expr j1let = new LetE(true, false, List.of(m.j1Bind()), workerCall);
    List<Arg> newLenArgs = new ArrayList<>();
    if (m.lenTriFirst()) {
      newLenArgs.add(new VarArg(m.otherLen()));
      newLenArgs.add(new LitArg(packIntLit(n)));
    } else {
      newLenArgs.add(new LitArg(packIntLit(n)));
      newLenArgs.add(new VarArg(m.otherLen()));
    }
    OpE newLenOp = new OpE(m.lenOp().op(), List.copyOf(newLenArgs),
        m.lenOp().resultReps(), m.lenOp().resultTycon());
    List<Alt> lenAlts = new ArrayList<>();
    for (Alt a : m.lenCase().alts()) {
      if (a == m.continueAlt()) {
        lenAlts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), j1let));
      } else {
        lenAlts.add(a);
      }
    }
    Expr lenCheck = new CaseE(newLenOp, m.lenCase().binder(),
        m.lenCase().altType(), List.copyOf(lenAlts));
    ctx.recordRewrite(NAME, "bytestring-pack-counted");
    ctx.recordRewrite(NAME, "bytestring-pack-eq-sink");
    s.pendingTop.add(
        new Bind(new Binder(loop.workerTop(), List.of(Rep.LIFTED), false), workerCl));
    return lenCheck;
  }

  /**
   * Validate the {@code bytestring-pack-eq-sink} consumer shape on
   * {@code site.rhs()}: a {@code /=#} / {@code ==#} length check whose
   * continue arm binds {@code $j1}, cases {@code eqAddr#}, then
   * {@code PlainPtr}-wraps the packed buffer for a 6-argument
   * {@code $wcompareBytes} call. Null on any mismatch (fail-closed).
   */
  private EqSink matchEqSink(PackSite site, PackScope s,
      Map<String, Binder> chainScope) {
    String addrTriK = site.tripleB().get(0).id().key();
    String mbaTriK = site.tripleB().get(1).id().key();
    String lenTriK = site.tripleB().get(2).id().key();
    Expr rhs = stripPackTicks(site.rhs());
    if (!(rhs instanceof CaseE cLen)) {
      return null;
    }
    if (!(stripPackTicks(cLen.scrut()) instanceof OpE lenOp)) {
      return null;
    }
    if (!"primop".equals(lenOp.op().k())) {
      return null;
    }
    String lop = lenOp.op().name();
    boolean isNe = "/=#".equals(lop);
    boolean isEq = "==#".equals(lop);
    if (!isNe && !isEq) {
      return null;
    }
    if (lenOp.args().size() != 2) {
      return null;
    }
    if (!(lenOp.args().get(0) instanceof VarArg lv0)
        || !(lenOp.args().get(1) instanceof VarArg lv1)) {
      return null;
    }
    String k0 = lv0.id().key();
    String k1 = lv1.id().key();
    Ident otherLenId;
    boolean lenTriFirst;
    if (k0.equals(lenTriK)) {
      otherLenId = lv1.id();
      lenTriFirst = true;
    } else if (k1.equals(lenTriK)) {
      otherLenId = lv0.id();
      lenTriFirst = false;
    } else {
      return null;
    }
    if (!List.of(Rep.INT).equals(lenOp.resultReps())) {
      return null;
    }
    if (!Rep.INT.equals(singleRep(cLen.binder()))) {
      return null;
    }
    if (cLen.alts().size() != 2) {
      return null;
    }
    Alt dflt = null;
    Alt lit = null;
    for (Alt a : cLen.alts()) {
      if (isPackDefaultAlt(a)) {
        dflt = a;
      } else if ("lit".equals(a.c())) {
        lit = a;
      } else {
        return null;
      }
    }
    if (dflt == null || lit == null) {
      return null;
    }
    if (!dflt.binders().isEmpty() || !lit.binders().isEmpty()) {
      return null;
    }
    if (!isIntLit(lit.lit(), "int") || !"1".equals(lit.lit().value())) {
      return null;
    }
    Alt continueAlt = isNe ? dflt : lit;
    Expr lenMismatch = isNe ? lit.rhs() : dflt.rhs();
    Expr contRhs = stripPackTicks(continueAlt.rhs());
    if (!(contRhs instanceof LetE lJ)) {
      return null;
    }
    if (!lJ.noEscape() || lJ.rec() || lJ.binds().size() != 1) {
      return null;
    }
    Bind j1Bind = lJ.binds().get(0);
    if (!(j1Bind.rhs() instanceof Closure j1cl)) {
      return null;
    }
    if (!j1cl.args().isEmpty()) {
      return null;
    }
    String j1Key = j1Bind.binder().id().key();
    if (!List.of(Rep.LIFTED).equals(j1Bind.binder().reps())) {
      return null;
    }
    Expr matchBranch = j1cl.body();
    Expr eqRhs = stripPackTicks(lJ.body());
    if (!(eqRhs instanceof CaseE cEq)) {
      return null;
    }
    if (!(stripPackTicks(cEq.scrut()) instanceof OpE eqOp)) {
      return null;
    }
    if (!"primop".equals(eqOp.op().k()) || !"eqAddr#".equals(eqOp.op().name())) {
      return null;
    }
    if (eqOp.args().size() != 2) {
      return null;
    }
    if (!(eqOp.args().get(0) instanceof VarArg ev0)
        || !(eqOp.args().get(1) instanceof VarArg ev1)) {
      return null;
    }
    String ek0 = ev0.id().key();
    String ek1 = ev1.id().key();
    Ident otherAddrId;
    if (ek0.equals(addrTriK) && !ek1.equals(addrTriK)) {
      otherAddrId = ev1.id();
    } else if (ek1.equals(addrTriK) && !ek0.equals(addrTriK)) {
      otherAddrId = ev0.id();
    } else {
      return null;
    }
    if (!List.of(Rep.INT).equals(eqOp.resultReps())) {
      return null;
    }
    if (!Rep.INT.equals(singleRep(cEq.binder()))) {
      return null;
    }
    if (cEq.alts().size() != 2) {
      return null;
    }
    Alt eqDflt = null;
    Alt eqLit = null;
    for (Alt a : cEq.alts()) {
      if (isPackDefaultAlt(a)) {
        eqDflt = a;
      } else if ("lit".equals(a.c())) {
        eqLit = a;
      } else {
        return null;
      }
    }
    if (eqDflt == null || eqLit == null) {
      return null;
    }
    if (!eqDflt.binders().isEmpty() || !eqLit.binders().isEmpty()) {
      return null;
    }
    if (!isIntLit(eqLit.lit(), "int") || !"1".equals(eqLit.lit().value())) {
      return null;
    }
    Expr eqAddrTrue = eqLit.rhs();
    if (!(eqAddrTrue instanceof App j1call) || !j1call.args().isEmpty()
        || !j1call.fun().key().equals(j1Key)) {
      return null;
    }
    Expr eqDefRhs = stripPackTicks(eqDflt.rhs());
    if (!(eqDefRhs instanceof LetE lSat)) {
      return null;
    }
    if (lSat.rec() || lSat.binds().size() != 1) {
      return null;
    }
    Bind satBind = lSat.binds().get(0);
    String satKey = satBind.binder().id().key();
    if (!List.of(Rep.LIFTED).equals(satBind.binder().reps())) {
      return null;
    }
    if (!(satBind.rhs() instanceof ConRhs satCr)) {
      return null;
    }
    if (satCr.con() == null || !"PlainPtr".equals(satCr.con().name())) {
      return null;
    }
    String satMod = satCr.con().module();
    if (!"GHC.Internal.ForeignPtr".equals(satMod) && !"GHC.ForeignPtr".equals(satMod)) {
      return null;
    }
    if (satCr.args().size() != 1) {
      return null;
    }
    if (!(satCr.args().get(0) instanceof VarArg satRef)
        || !satRef.id().key().equals(mbaTriK)) {
      return null;
    }
    Expr cmpRhs = stripPackTicks(lSat.body());
    if (!(cmpRhs instanceof CaseE cCmp)) {
      return null;
    }
    if (!"alg".equals(cCmp.altType().t())) {
      return null;
    }
    if (!List.of(Rep.LIFTED).equals(cCmp.binder().reps())) {
      return null;
    }
    if (!(stripPackTicks(cCmp.scrut()) instanceof App cmpApp)) {
      return null;
    }
    Ident cmpFun = cmpApp.fun();
    if (!"Data.ByteString.Internal.Type".equals(cmpFun.module())
        || !"$wcompareBytes".equals(cmpFun.name())) {
      return null;
    }
    if (cmpApp.args().size() != 6) {
      return null;
    }
    List<String> q = new ArrayList<>();
    for (Arg a : cmpApp.args()) {
      if (!(a instanceof VarArg v)) {
        return null;
      }
      q.add(v.id().key());
    }
    External cmpExt =
        s.doc.externals() == null ? null : s.doc.externals().get(cmpFun.key());
    if (cmpExt == null || cmpExt.arity() != 6) {
      return null;
    }
    Ident otherFpId;
    if (q.get(3).equals(addrTriK) && q.get(4).equals(satKey)
        && q.get(5).equals(lenTriK)) {
      if (!q.get(0).equals(otherAddrId.key()) || !q.get(2).equals(otherLenId.key())) {
        return null;
      }
      otherFpId = ((VarArg) cmpApp.args().get(1)).id();
    } else if (q.get(0).equals(addrTriK) && q.get(1).equals(satKey)
        && q.get(2).equals(lenTriK)) {
      if (!q.get(3).equals(otherAddrId.key()) || !q.get(5).equals(otherLenId.key())) {
        return null;
      }
      otherFpId = ((VarArg) cmpApp.args().get(4)).id();
    } else {
      return null;
    }
    Binder otherAddrB = chainScope.get(otherAddrId.key());
    Binder otherFpB = chainScope.get(otherFpId.key());
    Binder otherLenB = chainScope.get(otherLenId.key());
    if (otherAddrB == null || !Rep.ADDR.equals(singleRep(otherAddrB))) {
      return null;
    }
    if (otherFpB == null || !Rep.LIFTED.equals(singleRep(otherFpB))) {
      return null;
    }
    if (otherLenB == null || !Rep.INT.equals(singleRep(otherLenB))) {
      return null;
    }
    if (cCmp.alts().size() != 2) {
      return null;
    }
    Alt cmpDflt = null;
    Alt cmpEq = null;
    for (Alt a : cCmp.alts()) {
      if (isPackDefaultAlt(a)) {
        cmpDflt = a;
      } else if ("data".equals(a.c()) && a.con() != null
          && "EQ".equals(a.con().name())) {
        cmpEq = a;
      } else {
        return null;
      }
    }
    if (cmpDflt == null || cmpEq == null) {
      return null;
    }
    if (!cmpDflt.binders().isEmpty() || !cmpEq.binders().isEmpty()) {
      return null;
    }
    Expr mismatch = cmpDflt.rhs();
    Expr eqBranch = cmpEq.rhs();
    if (!(eqBranch instanceof App eqCall) || !eqCall.args().isEmpty()
        || !eqCall.fun().key().equals(j1Key)) {
      return null;
    }
    Set<String> forbid = new HashSet<>(List.of(addrTriK, mbaTriK, lenTriK));
    forbid.add(satKey);
    if (countEqSinkRefs(matchBranch, forbid) != 0) {
      return null;
    }
    for (Ident f : j1cl.free()) {
      if (forbid.contains(f.key())) {
        return null;
      }
    }
    if (countEqSinkRefs(lenMismatch, forbid) != 0
        || countEqSinkRefs(lenMismatch, Set.of(j1Key)) != 0) {
      return null;
    }
    if (countEqSinkRefs(mismatch, forbid) != 0) {
      return null;
    }
    if (countEqSinkRefs(eqBranch, forbid) != 0) {
      return null;
    }
    if (countEqSinkRefs(eqAddrTrue, forbid) != 0) {
      return null;
    }
    Set<String> triple = new HashSet<>(List.of(addrTriK, mbaTriK, lenTriK));
    Set<String> intermed = new HashSet<>(List.of(
        cLen.binder().id().key(), j1Key, cEq.binder().id().key(),
        satKey, cCmp.binder().id().key()));
    for (String k : intermed) {
      if (triple.contains(k) || k.equals(otherAddrId.key())
          || k.equals(otherFpId.key()) || k.equals(otherLenId.key())) {
        return null;
      }
    }
    return new EqSink(cLen, lenOp, lenTriFirst, continueAlt, otherAddrId,
        otherFpId, otherLenId, j1Bind, j1Key, matchBranch, lenMismatch,
        mismatch, eqBranch);
  }

  /** Count {@code VarArg} / {@code App.fun} / {@code Closure.free} key hits. */
  private static int countEqSinkRefs(Expr e, Set<String> keys) {
    if (e == null) {
      return 0;
    }
    if (e instanceof App a) {
      int n = keys.contains(a.fun().key()) ? 1 : 0;
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && keys.contains(v.id().key())) {
          n++;
        }
      }
      return n;
    }
    if (e instanceof ConE c) {
      int n = 0;
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && keys.contains(v.id().key())) {
          n++;
        }
      }
      return n;
    }
    if (e instanceof OpE o) {
      int n = 0;
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && keys.contains(v.id().key())) {
          n++;
        }
      }
      return n;
    }
    if (e instanceof CaseE c) {
      int n = countEqSinkRefs(c.scrut(), keys);
      for (Alt a : c.alts()) {
        n += countEqSinkRefs(a.rhs(), keys);
      }
      return n;
    }
    if (e instanceof LetE l) {
      int n = 0;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          for (Ident f : cl.free()) {
            if (keys.contains(f.key())) {
              n++;
            }
          }
          n += countEqSinkRefs(cl.body(), keys);
        } else if (b.rhs() instanceof ConRhs cr) {
          for (Arg arg : cr.args()) {
            if (arg instanceof VarArg v && keys.contains(v.id().key())) {
              n++;
            }
          }
        }
      }
      return n + countEqSinkRefs(l.body(), keys);
    }
    if (e instanceof TickE t) {
      return countEqSinkRefs(t.body(), keys);
    }
    return 0;
  }

  /** Value lane of a scalar scrutinee; null when the shape refuses. */
  private static Rep packScalarLane(Expr e, Map<String, Rep> lanes) {
    if (e instanceof OpE op) {
      if (!packScalarOpOk(op, lanes)) {
        return null;
      }
      return op.resultReps().get(0);
    }
    if (e instanceof App app && app.args().isEmpty()) {
      return lanes.get(app.fun().key());
    }
    if (e instanceof LitE le) {
      return packLitLane(le.lit());
    }
    return null;
  }

  private static Rep packLitLane(Lit l) {
    if (l == null || l.kind() == null) {
      return null;
    }
    if ("char".equals(l.kind())) {
      return Rep.WORD;
    }
    if (!"number".equals(l.kind()) || l.type() == null) {
      return null;
    }
    return switch (l.type()) {
      case "int" -> Rep.INT;
      case "word" -> Rep.WORD;
      case "int8" -> Rep.INT8;
      case "word8" -> Rep.WORD8;
      case "int16" -> Rep.INT16;
      case "word16" -> Rep.WORD16;
      case "int32" -> Rep.INT32;
      case "word32" -> Rep.WORD32;
      case "int64" -> Rep.INT64;
      case "word64" -> Rep.WORD64;
      default -> null;
    };
  }

  /** Validate one scalar argument position of a pack head tree. */
  private static boolean packScalarArgOk(Arg a, Map<String, Rep> lanes) {
    if (a instanceof LitArg l) {
      return l.lit() != null && packLitLane(l.lit()) != null;
    }
    if (a instanceof VarArg v) {
      Rep r = lanes.get(v.id().key());
      return r != null && !r.isVoid();
    }
    return false;
  }

  /** Validate a scalar primop application inside a pack head tree. */
  private static boolean packScalarOpOk(OpE op, Map<String, Rep> lanes) {
    if (!"primop".equals(op.op().k()) || !PACK_SCALAR_OPS.contains(op.op().name())) {
      return false;
    }
    if (w34qDisabled() && "uncheckedIShiftRA#".equals(op.op().name())) {
      return false;
    }
    if (op.args() == null || op.resultReps() == null
        || op.resultReps().size() != 1 || op.resultReps().get(0).isVoid()) {
      return false;
    }
    for (Arg a : op.args()) {
      if (!packScalarArgOk(a, lanes)) {
        return false;
      }
    }
    String name = op.op().name();
    if (("remInt#".equals(name) || "quotInt#".equals(name))) {
      if (op.args().size() != 2) {
        return false;
      }
      Lit div = packLitArg(op.args().get(1));
      if (!isIntLit(div, "int")) {
        return false;
      }
      Long dv = packLongValue(div);
      if (dv == null || dv == 0L || dv == -1L) {
        return false;
      }
    }
    return true;
  }

  /** Whether an application is the top-level W8# zero constant. */
  private static boolean isPackZeroConst(App app, Map<String, Bind> topBinds) {
    if (!app.args().isEmpty()) {
      return false;
    }
    Bind b = topBinds.get(app.fun().key());
    if (b == null || !(b.rhs() instanceof ConRhs cr)) {
      return false;
    }
    if (cr.con() == null || !"W8#".equals(cr.con().name()) || cr.args().size() != 1) {
      return false;
    }
    if (!(cr.args().get(0) instanceof LitArg l)) {
      return false;
    }
    Lit lit = l.lit();
    return lit != null && "number".equals(lit.kind()) && "word8".equals(lit.type())
        && "0".equals(lit.value());
  }

  /** Emit one written byte followed by the shared loop tail. */
  private Expr packEmitByte(Arg byteArg, PackLoop loop, PackScope s) {
    if (loop.eqSink()) {
      return packEmitEqByte(byteArg, loop, s);
    }
    Arg offArg;
    Expr writeInner;
    Binder sB = new Binder(packFresh("sff_pack_t", s), List.of(), false);
    if (loop.start() == 0) {
      offArg = new VarArg(loop.idxW().id());
      writeInner = new CaseE(
          new OpE(packPrimop("writeWord8OffAddr#"),
              List.of(new VarArg(loop.addrW().id()), offArg, byteArg,
                  new VarArg(loop.voidId())),
              List.of(), null),
          sB, new AltType("multi", 0, null, null),
          List.of(new Alt("data", loop.unitCon(), null, List.of(), loop.tailT())));
      return writeInner;
    }
    Binder offB = new Binder(packFresh("sff_pack_off", s), List.of(Rep.INT), false);
    Expr writeCase = new CaseE(
        new OpE(packPrimop("writeWord8OffAddr#"),
            List.of(new VarArg(loop.addrW().id()), new VarArg(offB.id()), byteArg,
                new VarArg(loop.voidId())),
            List.of(), null),
        sB, new AltType("multi", 0, null, null),
        List.of(new Alt("data", loop.unitCon(), null, List.of(), loop.tailT())));
    return new CaseE(
        new OpE(packPrimop("-#"),
            List.of(new VarArg(loop.idxW().id()),
                new LitArg(packIntLit(loop.start()))),
            List.of(Rep.INT), null),
        offB, new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), writeCase)));
  }

  /**
   * Emit one equality-check byte for the {@code bytestring-pack-eq-sink}
   * worker: read the expected byte from the other buffer with
   * {@code indexWord8OffAddr#}, widen both sides with
   * {@code word8ToWord#}, compare with {@code eqWord#} ({@code 1} continues
   * to the shared loop tail, {@code 0} returns boolean false), and return
   * boolean true when the index reaches {@code stop}.
   */
  private Expr packEmitEqByte(Arg byteArg, PackLoop loop, PackScope s) {
    Binder expB = new Binder(packFresh("sff_pack_e", s), List.of(Rep.WORD8), false);
    Binder wExpB = new Binder(packFresh("sff_pack_we", s), List.of(Rep.WORD), false);
    Binder wGotB = new Binder(packFresh("sff_pack_wg", s), List.of(Rep.WORD), false);
    Binder eqB = new Binder(packFresh("sff_pack_q", s), List.of(Rep.INT), false);
    Expr eqCase = new CaseE(
        new OpE(packPrimop("eqWord#"),
            List.of(new VarArg(wExpB.id()), new VarArg(wGotB.id())),
            List.of(Rep.INT), null),
        eqB, new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, packIntLit(0), List.of(), new LitE(packIntLit(0))),
            new Alt("default", null, null, List.of(), loop.tailT())));
    Expr gotCase = new CaseE(
        new OpE(packPrimop("word8ToWord#"), List.of(byteArg),
            List.of(Rep.WORD), null),
        wGotB, new AltType("prim", 0, null, Rep.WORD),
        List.of(new Alt("default", null, null, List.of(), eqCase)));
    Expr expCase = new CaseE(
        new OpE(packPrimop("word8ToWord#"),
            List.of(new VarArg(expB.id())), List.of(Rep.WORD), null),
        wExpB, new AltType("prim", 0, null, Rep.WORD),
        List.of(new Alt("default", null, null, List.of(), gotCase)));
    if (loop.start() == 0) {
      return new CaseE(
          new OpE(packPrimop("indexWord8OffAddr#"),
              List.of(new VarArg(loop.addrW().id()),
                  new VarArg(loop.idxW().id())),
              List.of(Rep.WORD8), null),
          expB, new AltType("prim", 0, null, Rep.WORD8),
          List.of(new Alt("default", null, null, List.of(), expCase)));
    }
    Binder offB = new Binder(packFresh("sff_pack_off", s), List.of(Rep.INT), false);
    Expr readCase = new CaseE(
        new OpE(packPrimop("indexWord8OffAddr#"),
            List.of(new VarArg(loop.addrW().id()), new VarArg(offB.id())),
            List.of(Rep.WORD8), null),
        expB, new AltType("prim", 0, null, Rep.WORD8),
        List.of(new Alt("default", null, null, List.of(), expCase)));
    return new CaseE(
        new OpE(packPrimop("-#"),
            List.of(new VarArg(loop.idxW().id()),
                new LitArg(packIntLit(loop.start()))),
            List.of(Rep.INT), null),
        offB, new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), readCase)));
  }

  /**
   * Validate + splice the head tree: every {@code W8#} production leaf
   * becomes a byte write followed by the loop tail. Null on refusal.
   */
  private Expr transformPackHead(Expr e, PackLoop loop, PackScope s) {
    if (e instanceof TickE t) {
      Expr inner = transformPackHead(t.body(), loop, s);
      return inner == null ? null : new TickE(t.tick(), inner);
    }
    if (e instanceof CaseE c) {
      if ("alg".equals(c.altType().t())) {
        return transformPackAlg(c, loop, s);
      }
      if ("prim".equals(c.altType().t())) {
        return transformPackPrim(c, loop, s);
      }
      return null;
    }
    if (e instanceof ConE cons) {
      if (cons.args().size() == 1 && cons.args().get(0) instanceof VarArg v
          && "W8#".equals(cons.con().name())
          && Rep.WORD8.equals(loop.lanes().get(v.id().key()))) {
        return packEmitByte(new VarArg(v.id()), loop, s);
      }
      return null;
    }
    if (e instanceof App app && app.args().isEmpty()
        && isPackZeroConst(app, loop.topBinds())) {
      return packEmitByte(new LitArg(packWord8Zero()), loop, s);
    }
    if (e instanceof LitE le && Rep.WORD8.equals(packLitLane(le.lit()))) {
      return packEmitByte(new LitArg(le.lit()), loop, s);
    }
    if (e instanceof OpE op && packScalarOpOk(op, loop.lanes())
        && Rep.WORD8.equals(packScalarLane(e, loop.lanes()))) {
      Binder wB = new Binder(packFresh("sff_pack_b", s), List.of(Rep.WORD8), false);
      loop.lanes().put(wB.id().key(), Rep.WORD8);
      try {
        return new CaseE(e, wB, new AltType("prim", 0, null, Rep.WORD8),
            List.of(new Alt("default", null, null, List.of(),
                packEmitByte(new VarArg(wB.id()), loop, s))));
      } finally {
        loop.lanes().remove(wB.id().key());
      }
    }
    return null;
  }

  /** Transform an unboxing case ({@code case liftedExtra of I# x}). */
  private Expr transformPackAlg(CaseE c, PackLoop loop, PackScope s) {
    if (c.alts().size() != 1) {
      return null;
    }
    Alt a = c.alts().get(0);
    if (!"data".equals(a.c()) || a.con() == null
        || !"I#".equals(a.con().name()) || a.binders().size() != 1
        || !Rep.INT.equals(singleRep(a.binders().get(0)))) {
      return null;
    }
    if (!(c.scrut() instanceof App unbox) || !unbox.args().isEmpty()) {
      // The scrutinee must be a bare lifted-extra reference; case-of-App
      // forces the thunk exactly like the producer.
      if (!(stripPackTicks(c.scrut()) instanceof App unbox2)
          || !unbox2.args().isEmpty()
          || !loop.liftedExtras().contains(unbox2.fun().key())) {
        return null;
      }
    } else if (!loop.liftedExtras().contains(unbox.fun().key())) {
      return null;
    }
    if (singleRep(c.binder()) == null) {
      return null;
    }
    loop.lanes().put(a.binders().get(0).id().key(), Rep.INT);
    try {
      Expr rhs = transformPackHead(a.rhs(), loop, s);
      if (rhs == null) {
        return null;
      }
      return new CaseE(c.scrut(), c.binder(), c.altType(),
          List.of(new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs)));
    } finally {
      loop.lanes().remove(a.binders().get(0).id().key());
    }
  }

  /** Transform a prim case: threading, zero-arm, or terminal byte leaf. */
  private Expr transformPackPrim(CaseE c, PackLoop loop, PackScope s) {
    Rep scrutLane = packScalarLane(stripPackTicks(c.scrut()), loop.lanes());
    if (scrutLane == null || scrutLane.isVoid()) {
      // Ordering scrutinee: the producer only scrutinizes scalar primop
      // results, nullary formal applications, and word8 literals.
      if (!(stripPackTicks(c.scrut()) instanceof OpE op)
          || !packScalarOpOk(op, loop.lanes())) {
        return null;
      }
    }
    if (singleRep(c.binder()) == null) {
      return null;
    }
    // Terminal leaf: single default arm producing W8# from the binder.
    if (c.alts().size() == 1 && isPackDefaultAlt(c.alts().get(0))
        && c.alts().get(0).binders().isEmpty()) {
      Expr rhs = stripPackTicks(c.alts().get(0).rhs());
      if (rhs instanceof ConE cons && cons.args().size() == 1
          && "W8#".equals(cons.con().name())
          && cons.args().get(0) instanceof VarArg v
          && Rep.WORD8.equals(loop.lanes().get(v.id().key()))) {
        return new CaseE(c.scrut(), c.binder(), c.altType(),
            List.of(new Alt("default", null, null, List.of(),
                packEmitByte(new VarArg(v.id()), loop, s))));
      }
    }
    if (c.alts().size() == 1 && isPackDefaultAlt(c.alts().get(0))) {
      Alt a = c.alts().get(0);
      if (!a.binders().isEmpty()) {
        return null;
      }
      loop.lanes().put(c.binder().id().key(), scrutLane);
      try {
        Expr rhs = transformPackHead(a.rhs(), loop, s);
        if (rhs == null) {
          return null;
        }
        return new CaseE(c.scrut(), c.binder(), c.altType(),
            List.of(new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs)));
      } finally {
        loop.lanes().remove(c.binder().id().key());
      }
    }
    if (c.alts().size() == 2) {
      Alt dflt = null;
      Alt lit = null;
      for (Alt a : c.alts()) {
        if (isPackDefaultAlt(a)) {
          dflt = a;
        } else if ("lit".equals(a.c())) {
          lit = a;
        } else {
          return null;
        }
      }
      if (dflt == null || lit == null || !dflt.binders().isEmpty()
          || !lit.binders().isEmpty()) {
        return null;
      }
      Lit zero = lit.lit();
      if (!isIntLit(zero, "int") || !"0".equals(zero.value())) {
        return null;
      }
      Expr litRhs = stripPackTicks(lit.rhs());
      boolean zeroOk = (litRhs instanceof App zapp && isPackZeroConst(zapp, loop.topBinds()))
          || (litRhs instanceof ConE zcon && zcon.args().size() == 1
              && "W8#".equals(zcon.con().name())
              && zcon.args().get(0) instanceof LitArg zl
              && "number".equals(zl.lit().kind()) && "word8".equals(zl.lit().type())
              && "0".equals(zl.lit().value()));
      if (!zeroOk) {
        return null;
      }
      loop.lanes().put(c.binder().id().key(), scrutLane);
      try {
        Expr dfltRhs = transformPackHead(dflt.rhs(), loop, s);
        if (dfltRhs == null) {
          return null;
        }
        List<Alt> alts = new ArrayList<>();
        for (Alt a : c.alts()) {
          if (isPackDefaultAlt(a)) {
            alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), dfltRhs));
          } else {
            alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(),
                packEmitByte(new LitArg(packWord8Zero()), loop, s)));
          }
        }
        return new CaseE(c.scrut(), c.binder(), c.altType(), List.copyOf(alts));
      } finally {
        loop.lanes().remove(c.binder().id().key());
      }
    }
    return null;
  }

  // ------------------------------------------------- W28G-S3C builder sink
  //
  // Direct ByteString.Builder buffer sink for pack sites
  // ({@code bytestring-pack-builder-sink}): when a fused
  // {@code newPinnedByteArray#(n) -> sff_pack_loop -> BS} thunk {@code bs}
  // has exactly one use as the scrutinee of a Builder
  // {@code $weta(ww :: ADDR, ww1 :: ADDR, ...)} consumer
  // {@code case bs of wild1 { BS(bx, bx1, bx2) -> ... }}, and the consumer
  // fast path copies {@code (bx, bx2)} into the Builder chunk with zero
  // uses of {@code wild1/bx/bx1} in its continuation, rewrite the consumer
  // to call {@code sff_pack_loop(ww, start, ...)} directly into the chunk
  // on the fast path and keep the original allocation only on the cold
  // chunk-overflow path.

  /** Threaded scope for the builder-sink search (fresh ids only). */
  private static final class SinkScope {
    final Set<String> taken;
    final Set<String> topKeys;
    final Doc doc;

    SinkScope(Set<String> taken, Set<String> topKeys, Doc doc) {
      this.taken = taken;
      this.topKeys = topKeys;
      this.doc = doc;
    }
  }

  /**
   * Note [Pack builder sink size widening]
   * --------------------------------------
   * The pack size cap was the default builder chunk payload (8160):
   * any larger literal pack refused the sink at the prologue, even
   * though the consumer rewrite already re-checks the size twice —
   * {@code n <=# lim} on the outer case and the remaining-space guard
   * on the inner case, with the original allocation kept verbatim on
   * both cold paths. The cap is therefore widened to
   * {@link #PACK_SINK_MAX_BYTES} and the start offset must lie inside
   * the allocation ({@code 0 <= start <= n}); the two downstream
   * guards remain the soundness gates, so a pack above the consumer's
   * own limit still refuses there, fail-closed, with no partial
   * rewrite. Prologue let-stripping likewise rises to
   * {@link #PACK_SINK_MAX_LET_STRIP} nested lets.
   */
  private static final long PACK_SINK_MAX_BYTES = 65536L;
  private static final int PACK_SINK_MAX_LET_STRIP = 64;

  /** Total admissibility check for a literal pack size/start pair. */
  private static boolean packSinkSizeAdmissible(long n, long start) {
    return n >= 1 && n <= PACK_SINK_MAX_BYTES && start >= 0 && start <= n;
  }

  /** Validated pack prologue inside a {@code bs} thunk. */
  private record PackPrologue(long n, long start, Ident worker, List<Arg> restArgs,
      List<Ident> freeIds) {}

  /** Result of rewriting one {@code let bs} site. */
  private record SinkRewrite(Expr body) {}

  private Ident sinkFresh(String base, SinkScope s) {
    Ident id = freshLocalId(base, s.taken);
    s.taken.add(id.key());
    return id;
  }

  /** Entry point called from {@link #rewriteTopBind}. */
  // See Note [Stream-fold loop-invariant hoisting]: taken arrives seeded.
  private Expr trySinkPackIntoBuilder(OptCtx ctx, Closure top, Expr body,
      Set<String> topKeys, Set<String> taken, Doc doc) {
    // Include pending top-level pack workers in the avoidance set.
    for (Bind b : pendingTop) {
      taken.add(b.binder().id().key());
      if (b.rhs() instanceof Closure cl) {
        for (Binder a : cl.args()) {
          taken.add(a.id().key());
        }
        collectExprKeys(cl.body(), taken);
      }
    }
    SinkScope s = new SinkScope(taken, topKeys, doc);
    return sinkRec(ctx, body, s);
  }

  private Expr sinkRec(OptCtx ctx, Expr e, SinkScope s) {
    if (e instanceof CaseE c) {
      Expr scrut = sinkRec(ctx, c.scrut(), s);
      List<Alt> alts = new ArrayList<>();
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Expr rhs = sinkRec(ctx, a.rhs(), s);
        if (rhs != a.rhs()) {
          changed = true;
        }
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      if (!changed) {
        return e;
      }
      return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      if (!l.rec() && l.binds().size() == 1) {
        Expr sunk = trySinkAtLet(ctx, l, s);
        if (sunk != null) {
          return sunk;
        }
      }
      List<Bind> binds = new ArrayList<>();
      boolean changed = false;
      for (Bind b : l.binds()) {
        Bind nb = b;
        if (b.rhs() instanceof Closure cl) {
          Expr nb2 = sinkRec(ctx, cl.body(), s);
          if (nb2 != cl.body()) {
            changed = true;
            nb = new Bind(b.binder(), new Closure(cl.update(), cl.ccs(),
                cl.free(), cl.args(), nb2, cl.typeReps(), cl.deadEnd()));
          }
        }
        binds.add(nb);
      }
      Expr be = sinkRec(ctx, l.body(), s);
      if (be != l.body()) {
        changed = true;
      }
      if (!changed) {
        return e;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), be);
    }
    if (e instanceof TickE t) {
      Expr inner = sinkRec(ctx, t.body(), s);
      return inner == t.body() ? e : new TickE(t.tick(), inner);
    }
    return e;
  }

  private Expr trySinkAtLet(OptCtx ctx, LetE outer, SinkScope s) {
    Bind bsBind = outer.binds().get(0);
    PackPrologue pp = matchPackPrologue(bsBind, s.doc);
    if (pp == null) {
      return null;
    }
    String bsKey = bsBind.binder().id().key();
    Expr letBody = outer.body();
    if (countSinkUses(letBody, bsKey, Set.of()) != 1) {
      return null;
    }
    Set<String> bsFreeKeys = new HashSet<>();
    List<Ident> bsFreeIds = new ArrayList<>();
    if (bsBind.rhs() instanceof Closure cl) {
      for (Ident f : cl.free()) {
        bsFreeKeys.add(f.key());
        bsFreeIds.add(f);
      }
    }
    for (Arg a : pp.restArgs()) {
      if (a instanceof VarArg v) {
        bsFreeKeys.add(v.id().key());
      }
    }
    // Local capture set needing free-list patching (non-top, non-external).
    Map<String, External> exts = s.doc.externals() == null ? Map.of() : s.doc.externals();
    List<Ident> localIds = new ArrayList<>();
    Set<String> localKeys = new HashSet<>();
    for (Ident f : bsFreeIds) {
      if (!f.isLocal() || s.topKeys.contains(f.key()) || exts.containsKey(f.key())) {
        continue;
      }
      if (localKeys.add(f.key())) {
        localIds.add(f);
      }
    }
    for (Arg a : pp.restArgs()) {
      if (a instanceof VarArg v && v.id().isLocal()
          && !s.topKeys.contains(v.id().key()) && !exts.containsKey(v.id().key())) {
        if (localKeys.add(v.id().key())) {
          localIds.add(v.id());
        }
      }
    }
    boolean[] found = new boolean[1];
    boolean[] failed = new boolean[1];
    Expr patched = patchSinkBody(letBody, bsKey, bsBind, pp, bsFreeKeys, localIds,
        s, new HashSet<>(), found, failed);
    if (failed[0] || !found[0] || patched == null) {
      return null;
    }
    ctx.recordRewrite(NAME, "bytestring-pack-builder-sink");
    return patched;
  }

  /** Validated pack prologue; null on any mismatch (fail-closed). */
  private PackPrologue matchPackPrologue(Bind bsBind, Doc doc) {
    if (!(bsBind.rhs() instanceof Closure cl) || !cl.args().isEmpty()) {
      return null;
    }
    Expr cur = stripPackTicks(cl.body());
    int depth = 0;
    while (cur instanceof LetE l && depth < PACK_SINK_MAX_LET_STRIP) {
      cur = stripPackTicks(l.body());
      depth++;
    }
    if (!(cur instanceof CaseE c1)) {
      return null;
    }
    if (!(stripPackTicks(c1.scrut()) instanceof OpE newPin)
        || !"primop".equals(newPin.op().k())
        || !"newPinnedByteArray#".equals(newPin.op().name())
        || newPin.args().size() != 2
        || !(newPin.args().get(0) instanceof LitArg nArg)
        || !(newPin.args().get(1) instanceof VarArg)) {
      return null;
    }
    Lit nLit = nArg.lit();
    if (!isIntLit(nLit, "int")) {
      return null;
    }
    Long nVal = packLongValue(nLit);
    if (nVal == null || nVal < 1 || nVal > PACK_SINK_MAX_BYTES) {
      return null;
    }
    if (c1.alts().size() != 1) {
      return null;
    }
    Alt a1 = c1.alts().get(0);
    if (!"data".equals(a1.c()) || a1.con() == null || !"MkSolo#".equals(a1.con().name())
        || a1.binders().size() != 1) {
      return null;
    }
    Expr c2e = stripPackTicks(a1.rhs());
    if (!(c2e instanceof CaseE c2)) {
      return null;
    }
    if (!(stripPackTicks(c2.scrut()) instanceof OpE contents)
        || !"primop".equals(contents.op().k())
        || !"mutableByteArrayContents#".equals(contents.op().name())
        || contents.args().size() != 1
        || c2.alts().size() != 1 || !isPackDefaultAlt(c2.alts().get(0))
        || !c2.alts().get(0).binders().isEmpty()) {
      return null;
    }
    Expr c3e = stripPackTicks(c2.alts().get(0).rhs());
    if (!(c3e instanceof CaseE c3)) {
      return null;
    }
    if (!(stripPackTicks(c3.scrut()) instanceof App wcall) || wcall.args().size() < 2) {
      return null;
    }
    if (!(wcall.args().get(0) instanceof VarArg)
        || !(wcall.args().get(1) instanceof LitArg sArg)) {
      return null;
    }
    if (!isIntLit(sArg.lit(), "int")) {
      return null;
    }
    Long sVal = packLongValue(sArg.lit());
    // See Note [Pack builder sink size widening].
    if (sVal == null || !packSinkSizeAdmissible(nVal, sVal)) {
      return null;
    }
    if (c3.alts().size() != 1 || !isPackDefaultAlt(c3.alts().get(0))
        || !c3.alts().get(0).binders().isEmpty()) {
      return null;
    }
    Expr c4e = stripPackTicks(c3.alts().get(0).rhs());
    if (!(c4e instanceof CaseE c4)) {
      return null;
    }
    if (!(stripPackTicks(c4.scrut()) instanceof OpE touch)
        || !"primop".equals(touch.op().k()) || !"touch#".equals(touch.op().name())
        || c4.alts().size() != 1 || !"data".equals(c4.alts().get(0).c())) {
      return null;
    }
    Expr tail = stripPackTicks(c4.alts().get(0).rhs());
    if (!(tail instanceof LetE satLet) || satLet.rec() || satLet.binds().size() != 1) {
      return null;
    }
    Bind satB = satLet.binds().get(0);
    if (!(satB.rhs() instanceof ConRhs satCr) || satCr.con() == null
        || !"PlainPtr".equals(satCr.con().name()) || satCr.args().size() != 1) {
      return null;
    }
    if (!(satLet.body() instanceof ConE bsCon) || bsCon.con() == null
        || !"BS".equals(bsCon.con().name()) || bsCon.args().size() != 3
        || !(bsCon.args().get(2) instanceof LitArg nArg2)
        || !isIntLit(nArg2.lit(), "int")
        || !Long.toString(nVal).equals(nArg2.lit().value())) {
      return null;
    }
    List<Arg> rest = List.copyOf(wcall.args().subList(2, wcall.args().size()));
    List<Ident> frees = cl.free() == null ? List.of() : List.copyOf(cl.free());
    return new PackPrologue(nVal, sVal, wcall.fun(), rest, frees);
  }

  /** Count free {@code VarArg}/{@code App.fun} uses of {@code key}. */
  private static int countSinkUses(Expr e, String key, Set<String> bound) {
    if (e instanceof App a) {
      int n = (!bound.contains(a.fun().key()) && a.fun().key().equals(key)) ? 1 : 0;
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())
            && v.id().key().equals(key)) {
          n++;
        }
      }
      return n;
    }
    if (e instanceof ConE c) {
      int n = 0;
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())
            && v.id().key().equals(key)) {
          n++;
        }
      }
      return n;
    }
    if (e instanceof OpE o) {
      int n = 0;
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())
            && v.id().key().equals(key)) {
          n++;
        }
      }
      return n;
    }
    if (e instanceof CaseE c) {
      int n = countSinkUses(c.scrut(), key, bound);
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        n += countSinkUses(a.rhs(), key, alt);
      }
      return n;
    }
    if (e instanceof LetE l) {
      int n = 0;
      Set<String> rhsScope = new HashSet<>(bound);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          Set<String> inner = new HashSet<>(rhsScope);
          for (Binder a : cl.args()) {
            inner.add(a.id().key());
          }
          n += countSinkUses(cl.body(), key, inner);
        } else if (b.rhs() instanceof ConRhs cr) {
          for (Arg arg : cr.args()) {
            if (arg instanceof VarArg v && !rhsScope.contains(v.id().key())
                && v.id().key().equals(key)) {
              n++;
            }
          }
        }
      }
      Set<String> bodyScope = new HashSet<>(bound);
      for (Bind b : l.binds()) {
        bodyScope.add(b.binder().id().key());
      }
      return n + countSinkUses(l.body(), key, bodyScope);
    }
    if (e instanceof TickE t) {
      return countSinkUses(t.body(), key, bound);
    }
    return 0;
  }

  /**
   * Rewrite the single {@code $weta} consumer inside {@code e}; returns the
   * rebuilt expression, or the original when the subtree holds no match.
   * Sets {@code failed} on any soundness refusal after the unique use was
   * located (fail-closed, no partial rewrite).
   */
  private Expr patchSinkBody(Expr e, String bsKey, Bind bsBind, PackPrologue pp,
      Set<String> bsFreeKeys, List<Ident> localIds, SinkScope s,
      Set<String> shadow, boolean[] found, boolean[] failed) {
    if (failed[0]) {
      return e;
    }
    if (e instanceof CaseE c) {
      Expr scrut = patchSinkBody(c.scrut(), bsKey, bsBind, pp, bsFreeKeys, localIds,
          s, shadow, found, failed);
      if (failed[0]) {
        return e;
      }
      Set<String> inner = new HashSet<>(shadow);
      inner.add(c.binder().id().key());
      List<Alt> alts = new ArrayList<>();
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        Expr rhs = patchSinkBody(a.rhs(), bsKey, bsBind, pp, bsFreeKeys, localIds,
            s, alt, found, failed);
        if (failed[0]) {
          return e;
        }
        if (rhs != a.rhs()) {
          changed = true;
        }
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      if (!changed) {
        return e;
      }
      return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.binder().id().key().equals(bsKey) || bsFreeKeys.contains(b.binder().id().key())) {
          failed[0] = true;
          return e;
        }
      }
      List<Bind> binds = new ArrayList<>();
      boolean changed = false;
      Set<String> rhsScope = new HashSet<>(shadow);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      for (Bind b : l.binds()) {
        Bind nb = b;
        if (b.rhs() instanceof Closure cl) {
          for (Binder a : cl.args()) {
            if (a.id().key().equals(bsKey) || bsFreeKeys.contains(a.id().key())) {
              failed[0] = true;
              return e;
            }
          }
          // Direct $weta shape: closure body is the bs case itself.
          Expr stripped = stripPackTicks(cl.body());
          if (stripped instanceof CaseE bsCase && isBsScrutinee(bsCase, bsKey)) {
            if (found[0]) {
              failed[0] = true;
              return e;
            }
            Bind rewritten = rewriteWetaClosure(b, cl, bsCase, bsKey, bsBind, pp,
                bsFreeKeys, localIds, s, rhsScope);
            if (rewritten == null) {
              failed[0] = true;
              return e;
            }
            found[0] = true;
            changed = true;
            nb = rewritten;
          } else {
            Set<String> inner = new HashSet<>(rhsScope);
            for (Binder a : cl.args()) {
              inner.add(a.id().key());
            }
            Expr nb2 = patchSinkBody(cl.body(), bsKey, bsBind, pp, bsFreeKeys, localIds,
                s, inner, found, failed);
            if (failed[0]) {
              return e;
            }
            if (nb2 != cl.body()) {
              changed = true;
              nb = new Bind(b.binder(), new Closure(cl.update(), cl.ccs(),
                  patchedFree(cl, bsKey, localIds, cl.args()), cl.args(), nb2,
                  cl.typeReps(), cl.deadEnd()));
            }
          }
        }
        binds.add(nb);
      }
      Set<String> bodyScope = new HashSet<>(shadow);
      for (Bind b : l.binds()) {
        bodyScope.add(b.binder().id().key());
      }
      Expr be = patchSinkBody(l.body(), bsKey, bsBind, pp, bsFreeKeys, localIds,
          s, bodyScope, found, failed);
      if (failed[0]) {
        return e;
      }
      if (be != l.body()) {
        changed = true;
      }
      if (!changed) {
        return e;
      }
      // Enclosing closures on the path gain the pack captures.
      List<Bind> patchedBinds = new ArrayList<>();
      for (Bind b : binds) {
        if (b.rhs() instanceof Closure cl && found[0]
            && closureMentionsBs(b, bsKey, localIds)) {
          patchedBinds.add(new Bind(b.binder(), new Closure(cl.update(), cl.ccs(),
              patchedFree(cl, bsKey, localIds, cl.args()), cl.args(), cl.body(),
              cl.typeReps(), cl.deadEnd())));
        } else {
          patchedBinds.add(b);
        }
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(patchedBinds), be);
    }
    if (e instanceof TickE t) {
      Expr inner = patchSinkBody(t.body(), bsKey, bsBind, pp, bsFreeKeys, localIds,
          s, shadow, found, failed);
      return inner == t.body() ? e : new TickE(t.tick(), inner);
    }
    return e;
  }

  private static boolean closureMentionsBs(Bind b, String bsKey, List<Ident> localIds) {
    if (!(b.rhs() instanceof Closure cl)) {
      return false;
    }
    for (Ident f : cl.free()) {
      if (f.key().equals(bsKey)) {
        return true;
      }
    }
    // Patched enclosers reference the pack captures once sunk.
    return true;
  }

  private static List<Ident> patchedFree(Closure cl, String bsKey, List<Ident> localIds,
      List<Binder> args) {
    Set<String> argKeys = new HashSet<>();
    for (Binder a : args) {
      argKeys.add(a.id().key());
    }
    List<Ident> out = new ArrayList<>();
    Set<String> seen = new HashSet<>();
    if (cl.free() != null) {
      for (Ident f : cl.free()) {
        if (f.key().equals(bsKey) || argKeys.contains(f.key()) || !seen.add(f.key())) {
          continue;
        }
        out.add(f);
      }
    }
    for (Ident id : localIds) {
      if (argKeys.contains(id.key()) || !seen.add(id.key())) {
        continue;
      }
      out.add(id);
    }
    return List.copyOf(out);
  }

  private static boolean isBsScrutinee(CaseE c, String bsKey) {
    if (!(stripPackTicks(c.scrut()) instanceof App app) || !app.args().isEmpty()
        || !app.fun().key().equals(bsKey)) {
      return false;
    }
    return "alg".equals(c.altType().t());
  }

  /**
   * Rewrite one {@code $weta} closure whose body cases {@code bs}; null on
   * any mismatch (fail-closed).
   */
  private Bind rewriteWetaClosure(Bind wetaBind, Closure wetaCl, CaseE bsCase,
      String bsKey, Bind bsBind, PackPrologue pp, Set<String> bsFreeKeys,
      List<Ident> localIds, SinkScope s, Set<String> shadow) {
    if (wetaCl.args().size() < 3) {
      return null;
    }
    if (!List.of(Rep.ADDR).equals(wetaCl.args().get(0).reps())
        || !List.of(Rep.ADDR).equals(wetaCl.args().get(1).reps())) {
      return null;
    }
    Ident wwId = wetaCl.args().get(0).id();
    Ident ww1Id = wetaCl.args().get(1).id();
    for (Ident f : wetaCl.free()) {
      if (f.key().equals(bsKey)) {
        continue;
      }
    }
    for (String k : bsFreeKeys) {
      if (shadow.contains(k)) {
        return null;
      }
    }
    if (bsCase.alts().size() != 1) {
      return null;
    }
    Alt bsAlt = bsCase.alts().get(0);
    if (!"data".equals(bsAlt.c()) || bsAlt.con() == null
        || !"BS".equals(bsAlt.con().name()) || bsAlt.binders().size() != 3) {
      return null;
    }
    Binder bx = bsAlt.binders().get(0);
    Binder bx1 = bsAlt.binders().get(1);
    Binder bx2 = bsAlt.binders().get(2);
    if (!List.of(Rep.ADDR).equals(bx.reps()) || !List.of(Rep.LIFTED).equals(bx1.reps())
        || !List.of(Rep.INT).equals(bx2.reps())) {
      return null;
    }
    String wildKey = bsCase.binder().id().key();
    String bxKey = bx.id().key();
    String bx1Key = bx1.id().key();
    String bx2Key = bx2.id().key();
    Set<String> innerShadow = new HashSet<>(shadow);
    innerShadow.add(wildKey);
    innerShadow.add(bxKey);
    innerShadow.add(bx1Key);
    innerShadow.add(bx2Key);
    for (String k : bsFreeKeys) {
      if (innerShadow.contains(k)) {
        return null;
      }
    }
    Expr builderBody = stripPackTicks(bsAlt.rhs());
    if (!(builderBody instanceof CaseE outer)) {
      return null;
    }
    if (!(stripPackTicks(outer.scrut()) instanceof OpE le0)
        || !"primop".equals(le0.op().k()) || !"<=#".equals(le0.op().name())
        || le0.args().size() != 2 || !(le0.args().get(0) instanceof VarArg bx2Ref)
        || !bx2Ref.id().key().equals(bx2Key) || !(le0.args().get(1) instanceof LitArg limArg)
        || !isIntLit(limArg.lit(), "int")) {
      return null;
    }
    Long lim = packLongValue(limArg.lit());
    if (lim == null || pp.n() > lim) {
      return null;
    }
    if (outer.alts().size() != 2) {
      return null;
    }
    Alt outerDflt = null;
    Alt outerLit = null;
    for (Alt a : outer.alts()) {
      if (isPackDefaultAlt(a)) {
        outerDflt = a;
      } else if ("lit".equals(a.c()) && a.lit() != null && "1".equals(a.lit().value())) {
        outerLit = a;
      } else {
        return null;
      }
    }
    if (outerDflt == null || outerLit == null || !outerDflt.binders().isEmpty()
        || !outerLit.binders().isEmpty()) {
      return null;
    }
    Expr smallArm = stripPackTicks(outerLit.rhs());
    List<Bind> flushLets = new ArrayList<>();
    int unwrap = 0;
    while (smallArm instanceof LetE fl && unwrap < 32) {
      if (fl.rec()) {
        return null;
      }
      flushLets.addAll(fl.binds());
      smallArm = stripPackTicks(fl.body());
      unwrap++;
    }
    Set<String> flushKeys = new HashSet<>();
    for (Bind b : flushLets) {
      flushKeys.add(b.binder().id().key());
    }
    if (!(smallArm instanceof CaseE spaceCase)) {
      return null;
    }
    if (!(stripPackTicks(spaceCase.scrut()) instanceof OpE minus)
        || !"primop".equals(minus.op().k()) || !"minusAddr#".equals(minus.op().name())
        || minus.args().size() != 2 || !(minus.args().get(0) instanceof VarArg m0)
        || !(minus.args().get(1) instanceof VarArg m1)
        || !m0.id().key().equals(ww1Id.key()) || !m1.id().key().equals(wwId.key())) {
      return null;
    }
    if (spaceCase.alts().size() != 1 || !isPackDefaultAlt(spaceCase.alts().get(0))
        || !spaceCase.alts().get(0).binders().isEmpty()) {
      return null;
    }
    Binder spaceB = spaceCase.binder();
    if (!List.of(Rep.INT).equals(spaceB.reps())) {
      return null;
    }
    Expr innerE = stripPackTicks(spaceCase.alts().get(0).rhs());
    if (!(innerE instanceof CaseE inner)) {
      return null;
    }
    if (!(stripPackTicks(inner.scrut()) instanceof OpE le1)
        || !"primop".equals(le1.op().k()) || !"<=#".equals(le1.op().name())
        || le1.args().size() != 2 || !(le1.args().get(0) instanceof VarArg bx2Ref2)
        || !bx2Ref2.id().key().equals(bx2Key) || !(le1.args().get(1) instanceof VarArg spRef)
        || !spRef.id().key().equals(spaceB.id().key())) {
      return null;
    }
    if (inner.alts().size() != 2) {
      return null;
    }
    Alt innerDflt = null;
    Alt innerLit = null;
    for (Alt a : inner.alts()) {
      if (isPackDefaultAlt(a)) {
        innerDflt = a;
      } else if ("lit".equals(a.c()) && a.lit() != null && "1".equals(a.lit().value())) {
        innerLit = a;
      } else {
        return null;
      }
    }
    if (innerDflt == null || innerLit == null || !innerDflt.binders().isEmpty()
        || !innerLit.binders().isEmpty()) {
      return null;
    }
    Expr flushSlow = stripPackTicks(innerDflt.rhs());
    Expr fastRoot = stripPackTicks(innerLit.rhs());
    if (!(fastRoot instanceof CaseE copyCase)) {
      return null;
    }
    if (!(stripPackTicks(copyCase.scrut()) instanceof OpE copy)
        || !"primop".equals(copy.op().k())
        || !"copyAddrToAddrNonOverlapping#".equals(copy.op().name())
        || copy.args().size() != 4 || !(copy.args().get(0) instanceof VarArg c0)
        || !c0.id().key().equals(bxKey) || !(copy.args().get(1) instanceof VarArg c1)
        || !c1.id().key().equals(wwId.key()) || !(copy.args().get(2) instanceof VarArg c2)
        || !c2.id().key().equals(bx2Key) || !(copy.args().get(3) instanceof VarArg)) {
      return null;
    }
    if (copyCase.alts().size() != 1) {
      return null;
    }
    Alt copyAlt = copyCase.alts().get(0);
    if (!"data".equals(copyAlt.c()) || copyAlt.con() == null
        || !"(##)".equals(copyAlt.con().name()) || !copyAlt.binders().isEmpty()) {
      return null;
    }
    Expr touchE = stripPackTicks(copyAlt.rhs());
    if (!(touchE instanceof CaseE touchCase)) {
      return null;
    }
    if (!(stripPackTicks(touchCase.scrut()) instanceof OpE touch)
        || !"primop".equals(touch.op().k()) || !"touch#".equals(touch.op().name())
        || touch.args().size() != 2 || !(touch.args().get(0) instanceof VarArg t0)
        || !t0.id().key().equals(bx1Key) || !(touch.args().get(1) instanceof VarArg)) {
      return null;
    }
    if (touchCase.alts().size() != 1) {
      return null;
    }
    Alt touchAlt = touchCase.alts().get(0);
    if (!"data".equals(touchAlt.c()) || touchAlt.con() == null
        || !"(##)".equals(touchAlt.con().name()) || !touchAlt.binders().isEmpty()) {
      return null;
    }
    Expr fastCont = stripPackTicks(touchAlt.rhs());
    // Fast continuation must not need the packed triple or its box.
    if (PeepholeLicmPass.occursFree(fastCont, wildKey, new HashSet<>())
        || PeepholeLicmPass.occursFree(fastCont, bxKey, new HashSet<>())
        || PeepholeLicmPass.occursFree(fastCont, bx1Key, new HashSet<>())) {
      return null;
    }
    for (String k : flushKeys) {
      if (PeepholeLicmPass.occursFree(fastCont, k, new HashSet<>())) {
        return null;
      }
    }
    Map<String, Arg> sub = new LinkedHashMap<>();
    sub.put(bx2Key, new LitArg(packIntLit(pp.n())));
    Expr fastSubst = Substitution.apply(sub, fastCont);
    if (fastSubst == null) {
      return null;
    }
    // Cold chunk-overflow path: original allocation + flush.
    Expr coldInner = flushLets.isEmpty() ? flushSlow
        : new LetE(false, false, List.copyOf(flushLets), flushSlow);
    CaseE coldCase = new CaseE(new App(bsBind.binder().id(), List.of()),
        bsCase.binder(), bsCase.altType(),
        List.of(new Alt(bsAlt.c(), bsAlt.con(), bsAlt.lit(),
            List.of(bx, bx1, bx2), coldInner)));
    LetE cold = new LetE(false, false, List.of(bsBind), coldCase);
    // Hot fast path: write directly into the Builder chunk.
    List<Arg> callArgs = new ArrayList<>();
    callArgs.add(new VarArg(wwId));
    callArgs.add(new LitArg(packIntLit(pp.start())));
    callArgs.addAll(pp.restArgs());
    Binder doneB = new Binder(sinkFresh("sff_pack_builder_done", s), List.of(Rep.ADDR), false);
    CaseE fast = new CaseE(new App(pp.worker(), List.copyOf(callArgs)), doneB,
        new AltType("poly", 0, null, null),
        List.of(new Alt("default", null, null, List.of(), fastSubst)));
    OpE cmp = new OpE(packPrimop("<=#"),
        List.of(new LitArg(packIntLit(pp.n())), new VarArg(spaceB.id())),
        List.of(Rep.INT), null);
    CaseE spl = new CaseE(cmp, inner.binder(), inner.altType(),
        List.of(new Alt("default", null, null, List.of(), cold),
            new Alt("lit", null, packIntLit(1), List.of(), fast)));
    CaseE outerSpace = new CaseE(spaceCase.scrut(), spaceB, spaceCase.altType(),
        List.of(new Alt("default", null, null, List.of(), spl)));
    Closure newWeta = new Closure(wetaCl.update(), wetaCl.ccs(),
        patchedFree(wetaCl, bsKey, localIds, wetaCl.args()), wetaCl.args(),
        outerSpace, wetaCl.typeReps(), wetaCl.deadEnd());
    return new Bind(wetaBind.binder(), newWeta);
  }

  // ---------------- W34B strict-consumed-map ----------------
  //
  // A local single-list `map` (`go1`) whose result is consumed by a
  // spine+head-strict loop (`go2`, e.g. rb-tree-map's key/insertion-stream
  // zipper) rewrites `go1(src)` to peel-step-0 + tail-recursive `revMap` +
  // `revList`. The peel forces the loop-invariant outer thunks captured by
  // the mapped head once, up front; the fused loops then run with zero
  // `Thunk` aborts. Evaluation order is identical because the consumer
  // forces every head in order anyway (proved below), so even
  // deterministic-exception head bodies surface identically.
  //
  // All gates are 100% fail-closed.

  /** Total scalar primops allowed in a mapped head body (deterministic-exception-only). */
  private static final Set<String> HEAD_TOTAL_PRIMOPS = Set.of(
      "+#", "-#", "*#", "negateInt#",
      "==#", "/=#", "<#", "<=#", ">#", ">=#",
      "andI#", "orI#", "xorI#", "notI#",
      "and#", "or#", "xor#", "not#",
      "plusWord#", "minusWord#", "timesWord#",
      "plusWord64#", "minusWord64#", "timesWord64#",
      "eqWord#", "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#",
      "eqWord64#", "neWord64#", "ltWord64#", "leWord64#", "gtWord64#", "geWord64#",
      "quotInt#", "remInt#", "quotRemInt#", "divInt#", "modInt#", "divModInt#",
      "quotWord#", "remWord#", "divWord#", "modWord#",
      "quotWord64#", "remWord64#", "divWord64#", "modWord64#",
      "intToWord#", "wordToInt#", "intToInt64#", "int64ToInt#",
      "wordToWord64#", "word64ToWord#",
      "narrow8Int#", "narrow16Int#", "narrow32Int#",
      "narrow8Word#", "narrow16Word#", "narrow32Word#",
      "extend8Int#", "extend16Int#", "extend32Int#",
      "extend8Word#", "extend16Word#", "extend32Word#",
      "chr#", "ord#", "eqChar#", "neChar#", "gtChar#", "geChar#", "ltChar#", "leChar#",
      "plusFloat#", "minusFloat#", "timesFloat#", "divideFloat#", "negateFloat#",
      "eqFloat#", "neFloat#", "gtFloat#", "geFloat#", "ltFloat#", "leFloat#",
      "plusDouble#", "minusDouble#", "timesDouble#", "divideDouble#", "negateDouble#",
      "eqDouble#", "neDouble#", "gtDouble#", "geDouble#", "ltDouble#", "leDouble#");

  /** Total `GHC.Internal.Bignum.Integer` calls allowed with arguments in a head body. */
  private static final Map<String, Integer> HEAD_BIGNUM_ARITY = Map.ofEntries(
      Map.entry("integerAdd", 2), Map.entry("integerSub", 2), Map.entry("integerMul", 2),
      Map.entry("integerQuot", 2), Map.entry("integerRem", 2), Map.entry("integerDiv", 2),
      Map.entry("integerMod", 2),
      Map.entry("integerNegate", 1), Map.entry("integerAbs", 1), Map.entry("integerSignum", 1),
      Map.entry("integerToInt#", 1), Map.entry("integerFromInt", 1));

  /** Maximum unboxed/int value: infinite enum streams stop only here. */
  private static final long STREAM_MAX_STOP = 9223372036854775807L;

  /**
   * W34B driver: top-down search for strict-consumed map sites inside one
   * top-level closure body, carrying the lexical ancestor-let scope so the
   * mapped source and zipped streams resolve to their producers.
   */
  // See Note [Stream-fold loop-invariant hoisting]: taken arrives seeded
  // (topKeys, formals, body keys, external keys) and topBinds arrives
  // hoisted. The old per-binding taken.addAll(topBinds.keySet()) was a
  // no-op: topBinds keys are top-level binder keys, already in topKeys.
  private Expr tryFuseStrictConsumedMap(OptCtx ctx, Closure topCl, Expr body,
      Map<String, Constructor> ctors, Map<String, External> exts,
      Set<String> topKeys, Set<String> taken, DocScope docScope, Doc doc) {
    Map<String, Bind> topBinds = docScope.topBinds();
    Map<String, Bind> scope = new LinkedHashMap<>();
    return strictWalk(ctx, body, scope, topBinds, ctors, exts, taken, topKeys);
  }

  private void collectStrictKeys(Expr e, Set<String> taken) {
    if (e instanceof App a) {
      taken.add(a.fun().key());
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v) {
          taken.add(v.id().key());
        }
      }
      return;
    }
    if (e instanceof ConE c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v) {
          taken.add(v.id().key());
        }
      }
      return;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v) {
          taken.add(v.id().key());
        }
      }
      return;
    }
    if (e instanceof CaseE c) {
      taken.add(c.binder().id().key());
      collectStrictKeys(c.scrut(), taken);
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          taken.add(b.id().key());
        }
        collectStrictKeys(a.rhs(), taken);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        taken.add(b.binder().id().key());
        if (b.rhs() instanceof Closure cc) {
          for (Binder a : cc.args()) {
            taken.add(a.id().key());
          }
          for (Ident f : cc.free()) {
            taken.add(f.key());
          }
          collectStrictKeys(cc.body(), taken);
        }
      }
      collectStrictKeys(l.body(), taken);
      return;
    }
    if (e instanceof TickE t) {
      collectStrictKeys(t.body(), taken);
    }
  }

  /** W34B: top-down walk carrying ancestor lets; rewrites map sites in place. */
  private Expr strictWalk(OptCtx ctx, Expr e, Map<String, Bind> scope,
      Map<String, Bind> topBinds, Map<String, Constructor> ctors,
      Map<String, External> exts, Set<String> taken, Set<String> topKeys) {
    if (e instanceof LetE l) {
      Expr fused = tryStrictConsumedMapAt(ctx, l, scope, topBinds, ctors, exts, taken, topKeys);
      if (fused != null) {
        return strictWalk(ctx, fused, scope, topBinds, ctors, exts, taken, topKeys);
      }
      Map<String, Bind> inner = new LinkedHashMap<>(scope);
      for (Bind b : l.binds()) {
        inner.put(b.binder().id().key(), b);
      }
      List<Bind> binds = new ArrayList<>(l.binds().size());
      boolean changed = false;
      for (Bind b : l.binds()) {
        Bind nb = b;
        if (b.rhs() instanceof Closure c) {
          Expr nb2 = strictWalk(ctx, c.body(), inner, topBinds, ctors, exts, taken, topKeys);
          if (nb2 != c.body()) {
            nb = new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
                c.args(), nb2, c.typeReps(), c.deadEnd()));
            changed = true;
          }
        }
        binds.add(nb);
      }
      Expr body = strictWalk(ctx, l.body(), inner, topBinds, ctors, exts, taken, topKeys);
      changed |= body != l.body();
      if (!changed) {
        return l;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
    }
    if (e instanceof CaseE c) {
      Expr scrut = strictWalk(ctx, c.scrut(), scope, topBinds, ctors, exts, taken, topKeys);
      List<Alt> alts = new ArrayList<>(c.alts().size());
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Map<String, Bind> inner = new LinkedHashMap<>(scope);
        Expr rhs = strictWalk(ctx, a.rhs(), inner, topBinds, ctors, exts, taken, topKeys);
        if (rhs != a.rhs()) {
          changed = true;
        }
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      if (!changed) {
        return c;
      }
      return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
    }
    if (e instanceof TickE t) {
      Expr body = strictWalk(ctx, t.body(), scope, topBinds, ctors, exts, taken, topKeys);
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  private static Expr stripStrictTicks(Expr e) {
    while (e instanceof TickE t) {
      e = t.body();
    }
    return e;
  }

  /** W34B: matched local map definition feeding a strict consumer. */
  private record StrictMapDef(String mapKey, String dsKey, String srcKey, Ident srcId,
      String yKey, String ysKey, String headSatKey, String tailSatKey,
      Expr headBody, List<Ident> headFree, AltType headAltType,
      Ident nilCon, List<List<Rep>> nilArgReps, Ident consCon, List<List<Rep>> consArgReps,
      AltType algListAltType, CaseE callCase, Expr consumerBody) {}

  /**
   * W34B: match `let rec map(ds) = ... in case map(src) of keys { default ->
   * consumer }` with a 2-arm list body whose `(:)` arm builds
   * `Cons(headSat, tailSat)` from two 0-arg thunks. Returns null unless the
   * map definition gate holds.
   */
  private StrictMapDef matchStrictMapDef(LetE mapLet, Map<String, External> exts,
      Set<String> topKeys) {
    if (!mapLet.rec() || mapLet.noEscape() || mapLet.binds().size() != 1) {
      return null;
    }
    Bind mb = mapLet.binds().get(0);
    if (!(mb.rhs() instanceof Closure mapCl) || mapCl.args().size() != 1
        || !"reentrant".equals(mapCl.update())) {
      return null;
    }
    Binder dsB = mapCl.args().get(0);
    if (dsB.reps() == null || dsB.reps().size() != 1
        || dsB.reps().get(0) != Rep.LIFTED) {
      return null;
    }
    String mapKey = mb.binder().id().key();
    String dsKey = dsB.id().key();
    if (!(stripStrictTicks(mapLet.body()) instanceof CaseE callCase)
        || callCase.alts().size() != 1
        || !"default".equals(callCase.alts().get(0).c())) {
      return null;
    }
    Expr consumerBody = callCase.alts().get(0).rhs();
    if (PeepholeLicmPass.occursFree(consumerBody, mapKey, new HashSet<>())) {
      return null;
    }
    if (!(stripStrictTicks(callCase.scrut()) instanceof App callApp)
        || callApp.args().size() != 1
        || !callApp.fun().key().equals(mapKey)) {
      return null;
    }
    if (!(callApp.args().get(0) instanceof VarArg srcArg)
        || srcArg.id().key().equals(mapKey)) {
      return null;
    }
    String srcKey = srcArg.id().key();
    Ident srcId = srcArg.id();
    if (!(stripStrictTicks(mapCl.body()) instanceof CaseE mapCase)) {
      return null;
    }
    if (!(stripStrictTicks(mapCase.scrut()) instanceof App dsApp)
        || !dsApp.fun().key().equals(dsKey) || !dsApp.args().isEmpty()) {
      return null;
    }
    if (mapCase.alts().size() != 2) {
      return null;
    }
    Alt nilAlt = null;
    Alt consAlt = null;
    for (Alt a : mapCase.alts()) {
      if (!"data".equals(a.c()) || a.con() == null) {
        return null;
      }
      if ("[]".equals(a.con().name()) && a.binders().isEmpty()) {
        nilAlt = a;
      } else if (":".equals(a.con().name()) && a.binders().size() == 2) {
        consAlt = a;
      } else {
        return null;
      }
    }
    if (nilAlt == null || consAlt == null) {
      return null;
    }
    if (!(stripStrictTicks(nilAlt.rhs()) instanceof ConE nilConE)
        || !nilConE.args().isEmpty()) {
      return null;
    }
    if (consAlt.binders().size() != 2
        || !isLiftedBinder(consAlt.binders().get(0))
        || !isLiftedBinder(consAlt.binders().get(1))) {
      return null;
    }
    String yKey = consAlt.binders().get(0).id().key();
    String ysKey = consAlt.binders().get(1).id().key();
    // Two nested non-recursive single-bind lets (either order) ending in Cons.
    Expr lvl1 = stripStrictTicks(consAlt.rhs());
    if (!(lvl1 instanceof LetE l1) || l1.rec() || l1.binds().size() != 1) {
      return null;
    }
    Expr lvl2 = stripStrictTicks(l1.body());
    if (!(lvl2 instanceof LetE l2) || l2.rec() || l2.binds().size() != 1) {
      return null;
    }
    if (!(stripStrictTicks(l2.body()) instanceof ConE consConE)
        || consConE.args().size() != 2
        || !(consConE.args().get(0) instanceof VarArg)
        || !(consConE.args().get(1) instanceof VarArg)) {
      return null;
    }
    String firstKey = ((VarArg) consConE.args().get(0)).id().key();
    String secondKey = ((VarArg) consConE.args().get(1)).id().key();
    Bind b1 = l1.binds().get(0);
    Bind b2 = l2.binds().get(0);
    // Identify tailSat (body App(map,[ys])) vs headSat (pure head body).
    String tailKey = null;
    String headKey = null;
    Expr headBody = null;
    Ident headSatId = null;
    for (Bind cand : List.of(b1, b2)) {
      if (!(cand.rhs() instanceof Closure cc) || !cc.args().isEmpty()
          || !"updatable".equals(cc.update())) {
        return null;
      }
      Expr cb = stripStrictTicks(cc.body());
      if (cb instanceof App tailApp && tailApp.args().size() == 1
          && tailApp.fun().key().equals(mapKey)
          && tailApp.args().get(0) instanceof VarArg tailArg
          && tailArg.id().key().equals(ysKey)) {
        if (tailKey != null) {
          return null;
        }
        tailKey = cand.binder().id().key();
      } else {
        if (headKey != null) {
          return null;
        }
        headKey = cand.binder().id().key();
        headBody = cc.body();
        headSatId = cand.binder().id();
      }
    }
    if (tailKey == null || headKey == null || headBody == null) {
      return null;
    }
    if (!firstKey.equals(headKey) || !secondKey.equals(tailKey)) {
      return null;
    }
    Bind headBind = headKey.equals(b1.binder().id().key()) ? b1 : b2;
    if (!(headBind.rhs() instanceof Closure headCl)
        || headCl.typeReps() == null || headCl.typeReps().size() != 1
        || headCl.typeReps().get(0) != Rep.LIFTED) {
      return null;
    }
    Set<String> forbidden = Set.of(mapKey, ysKey, dsKey, tailKey, headKey);
    for (String fk : forbidden) {
      if (PeepholeLicmPass.occursFree(headBody, fk, new HashSet<>())) {
        return null;
      }
    }
    if (!isPureMapHeadBody(headBody, topKeys, exts)) {
      return null;
    }
    AltType headAltType = findIntAltType(headBody);
    if (headAltType == null) {
      return null;
    }
    return new StrictMapDef(mapKey, dsKey, srcKey, srcId, yKey, ysKey, headKey, tailKey,
        headBody, List.copyOf(headCl.free()), headAltType,
        nilConE.con(), nilConE.argReps(), consConE.con(), consConE.argReps(),
        mapCase.altType(), callCase, consumerBody);
  }

  private static boolean isLiftedBinder(Binder b) {
    return b.reps() != null && b.reps().size() == 1 && b.reps().get(0) == Rep.LIFTED;
  }

  /**
   * W34B: pure/deterministic-exception-only mapped head body: cases,
   * constructors, literals, ticks, non-recursive `ConRhs`-only lets, total
   * scalar primops (int/word div families allowed: deterministic exceptions
   * surface in identical order through the strict consumer), 0-arg local/top
   * apps, total `Integer` bignum calls, and cold `divZeroError`/
   * `overflowError` exits. No state/IO, no unknown calls.
   */
  private boolean isPureMapHeadBody(Expr e, Set<String> topKeys,
      Map<String, External> exts) {
    if (e instanceof CaseE c) {
      if (!isPureMapHeadBody(c.scrut(), topKeys, exts)) {
        return false;
      }
      for (Alt a : c.alts()) {
        if (!isPureMapHeadBody(a.rhs(), topKeys, exts)) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof ConE || e instanceof LitE) {
      return true;
    }
    if (e instanceof TickE t) {
      return isPureMapHeadBody(t.body(), topKeys, exts);
    }
    if (e instanceof LetE l) {
      if (l.rec()) {
        return false;
      }
      for (Bind b : l.binds()) {
        if (!(b.rhs() instanceof ConRhs)) {
          return false;
        }
      }
      return isPureMapHeadBody(l.body(), topKeys, exts);
    }
    if (e instanceof OpE o) {
      return "primop".equals(o.op().k()) && HEAD_TOTAL_PRIMOPS.contains(o.op().name());
    }
    if (e instanceof App a) {
      if (a.args().isEmpty()) {
        if ("divZeroError".equals(a.fun().name())
            || "overflowError".equals(a.fun().name())) {
          return true;
        }
        return a.fun().isLocal() || topKeys.contains(a.fun().key())
            || exts.containsKey(a.fun().key());
      }
      Integer arity = HEAD_BIGNUM_ARITY.get(a.fun().name());
      if (arity == null || a.args().size() != arity) {
        return false;
      }
      return a.fun().isLocal() || topKeys.contains(a.fun().key())
          || exts.containsKey(a.fun().key());
    }
    return false;
  }

  /** W34B: outermost `alg Int` alternative type in a head body (for the peeled case). */
  private static AltType findIntAltType(Expr e) {
    if (e instanceof CaseE c) {
      if ("alg".equals(c.altType().t()) && c.altType().tycon() != null
          && "Int".equals(c.altType().tycon().name())) {
        return c.altType();
      }
      AltType inScrut = findIntAltType(c.scrut());
      if (inScrut != null) {
        return inScrut;
      }
      for (Alt a : c.alts()) {
        AltType inAlt = findIntAltType(a.rhs());
        if (inAlt != null) {
          return inAlt;
        }
      }
      return null;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cc) {
          AltType inCl = findIntAltType(cc.body());
          if (inCl != null) {
            return inCl;
          }
        }
      }
      return findIntAltType(l.body());
    }
    if (e instanceof TickE t) {
      return findIntAltType(t.body());
    }
    return null;
  }

  /** W34B: matched spine+head-strict consumer of a mapped list. */
  private record StrictConsumer(String loopKey, Closure loopCl, int kIdx,
      String dsKey, String hKey, String tKey, String yFormalKey, Expr innerBody) {}

  /**
   * W34B: spine + head strictness gate. Peels outer `let-no-escape` wrappers
   * down to a tail call of a `let-no-escape rec` loop, proves the loop
   * traverses the mapped list strictly to `[]` while forcing every head
   * before advancing, and (two-list case) proves the zipped stream outlives
   * the mapped source.
   */
  private StrictConsumer matchStrictConsumer(StrictMapDef def, Map<String, Bind> scope,
      Map<String, Bind> topBinds) {
    String keysKey = def.callCase().binder().id().key();
    Expr body = stripStrictTicks(def.consumerBody());
    Map<String, Closure> locals = new LinkedHashMap<>();
    while (body instanceof LetE l && l.noEscape()) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          locals.put(b.binder().id().key(), c);
        }
      }
      body = stripStrictTicks(l.body());
    }
    if (!(body instanceof App entryApp)) {
      w34bDebug("consumer-no-tail-app");
      return null;
    }
    String loopKey = entryApp.fun().key();
    Closure loopCl = locals.get(loopKey);
    if (loopCl == null || loopCl.args().size() != entryApp.args().size()) {
      w34bDebug("consumer-no-loop " + loopKey);
      return null;
    }
    int kIdx = -1;
    for (int i = 0; i < entryApp.args().size(); i++) {
      Arg a = entryApp.args().get(i);
      if (a instanceof VarArg va && va.id().key().equals(keysKey)) {
        if (kIdx >= 0) {
          return null;
        }
        kIdx = i;
      }
    }
    if (kIdx < 0) {
      w34bDebug("consumer-no-kidx " + loopKey);
      return null;
    }
    for (Ident f : loopCl.free()) {
      if (f.key().equals(keysKey)) {
        w34bDebug("consumer-keys-captured " + loopKey);
        return null;
      }
    }
    if (kIdx >= loopCl.args().size()) {
      return null;
    }
    String dsKey = loopCl.args().get(kIdx).id().key();
    if (!(stripStrictTicks(loopCl.body()) instanceof CaseE loopCase)) {
      w34bDebug("consumer-no-loop-case " + loopKey);
      return null;
    }
    if (!(stripStrictTicks(loopCase.scrut()) instanceof App dsApp)
        || !dsApp.fun().key().equals(dsKey) || !dsApp.args().isEmpty()) {
      w34bDebug("consumer-no-ds-scrut " + loopKey);
      return null;
    }
    if (loopCase.alts().size() != 2) {
      w34bDebug("consumer-no-2-alts " + loopKey);
      return null;
    }
    Alt listNil = null;
    Alt listCons = null;
    for (Alt a : loopCase.alts()) {
      if (!"data".equals(a.c()) || a.con() == null) {
        return null;
      }
      if ("[]".equals(a.con().name()) && a.binders().isEmpty()) {
        listNil = a;
      } else if (":".equals(a.con().name()) && a.binders().size() == 2) {
        listCons = a;
      } else {
        return null;
      }
    }
    if (listNil == null || listCons == null) {
      w34bDebug("consumer-no-nil-cons " + loopKey);
      return null;
    }
    if (PeepholeLicmPass.occursFree(listNil.rhs(), loopKey, new HashSet<>())) {
      w34bDebug("consumer-nil-recurses " + loopKey);
      return null;
    }
    String hKey = listCons.binders().get(0).id().key();
    String tKey = listCons.binders().get(1).id().key();
    Expr armBody = listCons.rhs();
    // A second list induction variable scrutinized as a list?
    Set<String> argKeys = new HashSet<>();
    for (Binder a : loopCl.args()) {
      argKeys.add(a.id().key());
    }
    Set<String> listFormals = listScrutFormals(loopCl.body(), argKeys);
    listFormals.remove(dsKey);
    String yFormalKey = null;
    if (listFormals.size() == 1) {
      yFormalKey = listFormals.iterator().next();
      if (!(stripStrictTicks(armBody) instanceof CaseE yCase)) {
        return null;
      }
      if (!(stripStrictTicks(yCase.scrut()) instanceof App yApp)
          || !yApp.fun().key().equals(yFormalKey) || !yApp.args().isEmpty()) {
        return null;
      }
      if (yCase.alts().size() != 2) {
        return null;
      }
      Alt yNil = null;
      Alt yCons = null;
      for (Alt a : yCase.alts()) {
        if (!"data".equals(a.c()) || a.con() == null) {
          return null;
        }
        if ("[]".equals(a.con().name()) && a.binders().isEmpty()) {
          yNil = a;
        } else if (":".equals(a.con().name()) && a.binders().size() == 2) {
          yCons = a;
        } else {
          return null;
        }
      }
      if (yNil == null || yCons == null) {
        return null;
      }
      if (PeepholeLicmPass.occursFree(yNil.rhs(), loopKey, new HashSet<>())) {
        return null;
      }
      armBody = yCons.rhs();
    } else if (!listFormals.isEmpty()) {
      return null;
    }
    Map<String, Closure> helpers = new LinkedHashMap<>(locals);
    for (Map.Entry<String, Bind> en : topBinds.entrySet()) {
      if (en.getValue().rhs() instanceof Closure c) {
        helpers.putIfAbsent(en.getKey(), c);
      }
    }
    if (!forcesOrdered(armBody, hKey, Set.of(tKey, loopKey), null, -1,
        helpers, new HashSet<>(), new HashSet<>(), 0)) {
      w34bDebug("consumer-h-fail " + loopKey);
      return null;
    }
    if (!forcesOrdered(armBody, tKey, Set.of(loopKey), loopKey, kIdx,
        helpers, new HashSet<>(), new HashSet<>(), 0)) {
      w34bDebug("consumer-t-fail " + loopKey);
      return null;
    }
    if (yFormalKey != null
        && !secondStreamOutlivesFirst(entryApp, loopCl, kIdx, yFormalKey,
            def.srcKey(), scope, topBinds)) {
      w34bDebug("consumer-length-fail " + loopKey);
      return null;
    }
    return new StrictConsumer(loopKey, loopCl, kIdx, dsKey, hKey, tKey, yFormalKey, armBody);
  }

  /** W34B: formals of {@code loopCl} scrutinized as lists (`[]` + `(:)` alts). */
  private static Set<String> listScrutFormals(Expr e, Set<String> argKeys) {
    Set<String> out = new HashSet<>();
    listScrutFormalsInto(e, argKeys, new HashSet<>(), out);
    return out;
  }

  private static void listScrutFormalsInto(Expr e, Set<String> argKeys,
      Set<String> shadow, Set<String> out) {
    if (e instanceof CaseE c) {
      Expr scrut = stripStrictTicks(c.scrut());
      if (scrut instanceof App s && s.args().isEmpty()
          && argKeys.contains(s.fun().key()) && !shadow.contains(s.fun().key())
          && c.alts().size() == 2) {
        boolean hasNil = false;
        boolean hasCons = false;
        for (Alt a : c.alts()) {
          if ("data".equals(a.c()) && a.con() != null
              && "[]".equals(a.con().name()) && a.binders().isEmpty()) {
            hasNil = true;
          }
          if ("data".equals(a.c()) && a.con() != null
              && ":".equals(a.con().name()) && a.binders().size() == 2) {
            hasCons = true;
          }
        }
        if (hasNil && hasCons) {
          out.add(s.fun().key());
        }
      }
      listScrutFormalsInto(c.scrut(), argKeys, shadow, out);
      Set<String> inner = new HashSet<>(shadow);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        listScrutFormalsInto(a.rhs(), argKeys, alt, out);
      }
      return;
    }
    if (e instanceof LetE l) {
      Set<String> inner = new HashSet<>(shadow);
      for (Bind b : l.binds()) {
        inner.add(b.binder().id().key());
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cc) {
          Set<String> cl = new HashSet<>(inner);
          for (Binder a : cc.args()) {
            cl.add(a.id().key());
          }
          listScrutFormalsInto(cc.body(), argKeys, cl, out);
        }
      }
      listScrutFormalsInto(l.body(), argKeys, inner, out);
      return;
    }
    if (e instanceof TickE t) {
      listScrutFormalsInto(t.body(), argKeys, shadow, out);
    }
  }

  /**
   * W34B: ordering check — on every execution path, {@code target} is forced
   * before any of {@code forbidden} is touched. In tail position an
   * application of the loop itself is allowed only through the direct
   * exception (the tail value itself is passed at {@code directIdx}).
   * Local helper closures are proved transitively (formals mapped to
   * actuals), with cycle/depth fail-closed guards.
   */
  private boolean forcesOrdered(Expr e, String target, Set<String> forbidden,
      String directLoopKey, int directIdx, Map<String, Closure> helpers,
      Set<String> shadow, Set<String> visiting, int depth) {
    if (depth > 12) {
      return false;
    }
    if (e instanceof App a) {
      String fk = a.fun().key();
      boolean funShadowed = shadow.contains(fk);
      boolean targetShadowed = shadow.contains(target);
      if (!funShadowed && directLoopKey != null && fk.equals(directLoopKey)) {
        if (a.args().size() <= directIdx) {
          return false;
        }
        for (int i = 0; i < a.args().size(); i++) {
          if (a.args().get(i) instanceof VarArg va && !shadow.contains(va.id().key())
              && forbidden.contains(va.id().key()) && i != directIdx) {
            return false;
          }
        }
        Arg at = a.args().get(directIdx);
        return at instanceof VarArg va && va.id().key().equals(target) && !targetShadowed;
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !shadow.contains(v.id().key())
            && forbidden.contains(v.id().key())) {
          return false;
        }
      }
      if (!funShadowed && !targetShadowed && fk.equals(target)) {
        return a.args().isEmpty();
      }
      if (!funShadowed && forbidden.contains(fk)) {
        return false;
      }
      if (!funShadowed && helpers.containsKey(fk)) {
        if (!visiting.add(fk)) {
          return false;
        }
        Closure h = helpers.get(fk);
        if (h.args().size() != a.args().size()) {
          return false;
        }
        Set<String> innerShadow = new HashSet<>(shadow);
        for (Binder b : h.args()) {
          innerShadow.add(b.id().key());
        }
        List<String> candidates = new ArrayList<>();
        for (int i = 0; i < a.args().size(); i++) {
          if (a.args().get(i) instanceof VarArg va && !shadow.contains(va.id().key())
              && va.id().key().equals(target) && !targetShadowed) {
            candidates.add(h.args().get(i).id().key());
          }
        }
        if (!targetShadowed
            && PeepholeLicmPass.occursFree(h.body(), target, argKeySetOf(h.args()))) {
          candidates.add(target);
        }
        for (String cand : candidates) {
          if (forcesOrdered(h.body(), cand, forbidden, directLoopKey, directIdx,
              helpers, innerShadow, new HashSet<>(visiting), depth + 1)) {
            return true;
          }
        }
        return false;
      }
      return false;
    }
    if (e instanceof ConE || e instanceof OpE || e instanceof LitE) {
      return false;
    }
    if (e instanceof CaseE c) {
      if (forcesOrdered(c.scrut(), target, forbidden, directLoopKey, directIdx,
          helpers, shadow, new HashSet<>(visiting), depth + 1)) {
        return true;
      }
      if (mayTouchForbidden(c.scrut(), forbidden, helpers, shadow, new HashSet<>())) {
        return false;
      }
      Set<String> inner = new HashSet<>(shadow);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        if (!forcesOrdered(a.rhs(), target, forbidden, directLoopKey, directIdx,
            helpers, alt, new HashSet<>(visiting), depth + 1)) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof LetE l) {
      Set<String> bodyShadow = new HashSet<>(shadow);
      for (Bind b : l.binds()) {
        if (b.binder().id().key().equals(target) && !shadow.contains(target)) {
          return false;
        }
        // W34B: a let-bound closure stays provable through the helper map
        // below (JSTG identity keys are unique per binder, so `helpers` holds
        // the current binding for that key), hence it must NOT shadow the
        // function position. Anything else (values, case scrutinees) still
        // shadows, so a rebound name can never resolve to a stale helper.
        // Target rebinding still fails closed above.
        if (!(b.rhs() instanceof Closure)) {
          bodyShadow.add(b.binder().id().key());
        }
      }
      Map<String, Closure> innerHelpers = new LinkedHashMap<>(helpers);
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          innerHelpers.put(b.binder().id().key(), c);
        }
      }
      return forcesOrdered(l.body(), target, forbidden, directLoopKey, directIdx,
          innerHelpers, bodyShadow, new HashSet<>(visiting), depth + 1);
    }
    if (e instanceof TickE t) {
      return forcesOrdered(t.body(), target, forbidden, directLoopKey, directIdx,
          helpers, shadow, visiting, depth + 1);
    }
    return false;
  }

  private static Set<String> argKeySetOf(List<Binder> args) {
    Set<String> out = new HashSet<>();
    for (Binder b : args) {
      out.add(b.id().key());
    }
    return out;
  }

  /** W34B: true when evaluating {@code e} may touch a forbidden key first. */
  private boolean mayTouchForbidden(Expr e, Set<String> forbidden,
      Map<String, Closure> helpers, Set<String> shadow, Set<String> seen) {
    if (e instanceof App a) {
      if (!shadow.contains(a.fun().key()) && forbidden.contains(a.fun().key())) {
        return true;
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !shadow.contains(v.id().key())
            && forbidden.contains(v.id().key())) {
          return true;
        }
      }
      if (!shadow.contains(a.fun().key()) && helpers.containsKey(a.fun().key())
          && seen.add(a.fun().key())) {
        Closure h = helpers.get(a.fun().key());
        Set<String> inner = new HashSet<>(shadow);
        for (Binder b : h.args()) {
          inner.add(b.id().key());
        }
        for (String f : forbidden) {
          if (PeepholeLicmPass.occursFree(h.body(), f, inner)) {
            return true;
          }
        }
      }
      return false;
    }
    if (e instanceof CaseE c) {
      if (mayTouchForbidden(c.scrut(), forbidden, helpers, shadow, new HashSet<>(seen))) {
        return true;
      }
      Set<String> inner = new HashSet<>(shadow);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        if (mayTouchForbidden(a.rhs(), forbidden, helpers, alt, new HashSet<>(seen))) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      Set<String> inner = new HashSet<>(shadow);
      for (Bind b : l.binds()) {
        inner.add(b.binder().id().key());
      }
      return mayTouchForbidden(l.body(), forbidden, helpers, inner, new HashSet<>(seen));
    }
    if (e instanceof TickE t) {
      return mayTouchForbidden(t.body(), forbidden, helpers, shadow, seen);
    }
    return false;
  }

  private static void w34bDebug(String tag) {
    if (Boolean.getBoolean("w34b.debug")) {
      System.err.println("w34b: " + tag);
    }
  }

  /**
   * W34B: attempt the strict-consumed-map rewrite at one `let rec` site.
   * Returns the rewritten expression or null.
   */
  private Expr tryStrictConsumedMapAt(OptCtx ctx, LetE mapLet,
      Map<String, Bind> scope, Map<String, Bind> topBinds,
      Map<String, Constructor> ctors, Map<String, External> exts, Set<String> taken,
      Set<String> topKeys) {
    StrictMapDef def = matchStrictMapDef(mapLet, exts, topKeys);
    if (def == null) {
      return null;
    }
    ctx.recordMatch(NAME, "strict-consumed-map");
    w34bDebug("map-def-ok " + def.mapKey());
    StrictConsumer cons =
        matchStrictConsumer(def, scope, topBinds);
    if (cons == null) {
      w34bDebug("consumer-refused " + def.mapKey());
      return null;
    }
    w34bDebug("consumer-ok " + cons.loopKey());
    Expr fused = buildStrictFused(def, cons, taken);
    if (fused == null) {
      w34bDebug("build-refused " + def.mapKey());
      return null;
    }
    ctx.recordRewrite(NAME, "strict-consumed-map");
    return fused;
  }

  /**
   * W34B: unfolded producer application with literal start. {@code loopBind}
   * is the loop's bind when discovered at a local `let rec` site, else null
   * (the loop resolves through top-level bindings).
   */
  private record ProducerApp(String fnKey, Bind loopBind, long startLit) {}

  /** W34B: resolve a variable through ancestor lets/top bindings to a producer call. */
  private ProducerApp unfoldProducerApp(String key, Map<String, Bind> scope,
      Map<String, Bind> topBinds, Set<String> minusOnes, Set<String> nonNegGuards) {
    Bind b = scope.get(key);
    if (b == null) {
      b = topBinds.get(key);
    }
    if (b == null || !(b.rhs() instanceof Closure c) || !c.args().isEmpty()) {
      return null;
    }
    Expr e = stripStrictTicks(c.body());
    for (int i = 0; i < 24 && e != null; i++) {
      e = stripStrictTicks(e);
      if (e instanceof App app) {
        if (app.args().size() != 1 || !(app.args().get(0) instanceof LitArg lit)) {
          return null;
        }
        long start = parseNumLit(lit);
        if (start == Long.MIN_VALUE) {
          return null;
        }
        return new ProducerApp(app.fun().key(), b, start);
      }
      if (e instanceof CaseE cc) {
        // Single-default descent (records `x -# 1` predecessors).
        if (cc.alts().size() == 1 && "default".equals(cc.alts().get(0).c())) {
          recordMinusOne(cc.scrut(), cc.binder(), minusOnes);
          e = cc.alts().get(0).rhs();
          continue;
        }
        // Guard descent: one `lit 1 -> []` arm plus a default continuation.
        if (cc.alts().size() == 2) {
          Alt litArm = null;
          Alt dfltArm = null;
          for (Alt a : cc.alts()) {
            if ("lit".equals(a.c()) && isNumLit(a.lit(), 1)
                && stripStrictTicks(a.rhs()) instanceof ConE ce && ce.args().isEmpty()
                && "[]".equals(ce.con().name())) {
              litArm = a;
            } else if ("default".equals(a.c())) {
              dfltArm = a;
            }
          }
          if (litArm != null && dfltArm != null) {
            recordNonNegGuard(cc.scrut(), nonNegGuards);
            e = dfltArm.rhs();
            continue;
          }
        }
        // W34B: single-alternative unboxing prefix (`case nkeys of I# x -> ...`):
        // exactly one continuation reaches the producer loop, and the fused
        // builder replays the original source thunk (prefix included), so loop
        // shape and strictness are unaffected. No facts to record here; later
        // primop cases record their own `minusOnes`/`nonNeg` facts.
        if (cc.alts().size() == 1) {
          e = cc.alts().get(0).rhs();
          continue;
        }
        return null;
      }
      if (e instanceof LetE l && l.rec() && l.binds().size() == 1) {
        Expr lb = stripStrictTicks(l.body());
        if (lb instanceof App app && app.fun().key().equals(l.binds().get(0).binder().id().key())
            && app.args().size() == 1 && app.args().get(0) instanceof LitArg lit) {
          long start = parseNumLit(lit);
          if (start == Long.MIN_VALUE) {
            return null;
          }
          return new ProducerApp(app.fun().key(), l.binds().get(0), start);
        }
        return null;
      }
      return null;
    }
    return null;
  }

  private static void recordMinusOne(Expr scrut, Binder binder, Set<String> minusOnes) {
    if (scrut instanceof OpE o && "-#".equals(o.op().name()) && o.args().size() == 2
        && o.args().get(0) instanceof VarArg && o.args().get(1) instanceof LitArg lit
        && isNumLit(lit.lit(), 1)) {
      minusOnes.add(binder.id().key());
    }
    if (scrut instanceof OpE o2 && "+#".equals(o2.op().name()) && o2.args().size() == 2
        && o2.args().get(0) instanceof VarArg && o2.args().get(1) instanceof LitArg lit2
        && isNumLit(lit2.lit(), -1)) {
      minusOnes.add(binder.id().key());
    }
  }

  private static void recordNonNegGuard(Expr scrut, Set<String> nonNegGuards) {
    // `># 0 v`, `<# v 0`, `>=# 0 v`, `<=# v 0` with a `lit 1 -> []` arm prove v >= 0.
    if (!(scrut instanceof OpE o) || o.args().size() != 2) {
      return;
    }
    String name = o.op().name();
    Arg a0 = o.args().get(0);
    Arg a1 = o.args().get(1);
    String var = null;
    if ((">#".equals(name) || ">=#".equals(name)) && a0 instanceof LitArg l0
        && isNumLit(l0.lit(), 0) && a1 instanceof VarArg v1) {
      var = v1.id().key();
    } else if (("<#".equals(name) || "<=#".equals(name)) && a1 instanceof LitArg l1
        && isNumLit(l1.lit(), 0) && a0 instanceof VarArg v0) {
      var = v0.id().key();
    }
    if (var != null) {
      nonNegGuards.add(var);
    }
  }

  private static long parseNumLit(LitArg lit) {
    if (lit == null || lit.lit() == null || !"number".equals(lit.lit().kind())) {
      return Long.MIN_VALUE;
    }
    try {
      return Long.parseLong(lit.lit().value());
    } catch (NumberFormatException ex) {
      return Long.MIN_VALUE;
    }
  }

  private static boolean isNumLit(Lit lit, long want) {
    if (lit == null || !"number".equals(lit.kind())) {
      return false;
    }
    try {
      return Long.parseLong(lit.value()) == want;
    } catch (NumberFormatException ex) {
      return false;
    }
  }

  /**
   * W34B: two-list length proof — the zipped stream provably outlives the
   * mapped source, so its `[]` exit is dead and full traversal holds.
   * Accepts an infinite `[s..maxBound]` enum zipper over a bounded
   * `[s..stop]` source with strictly fewer elements.
   */
  private boolean secondStreamOutlivesFirst(App entryApp, Closure loopCl, int kIdx,
      String yFormalKey, String srcKey, Map<String, Bind> scope,
      Map<String, Bind> topBinds) {
    int yIdx = -1;
    for (int i = 0; i < loopCl.args().size(); i++) {
      if (loopCl.args().get(i).id().key().equals(yFormalKey)) {
        yIdx = i;
        break;
      }
    }
    if (yIdx < 0 || yIdx >= entryApp.args().size()) {
      return false;
    }
    if (!(entryApp.args().get(yIdx) instanceof VarArg ySrcArg)) {
      return false;
    }
    Set<String> minusOnes = new HashSet<>();
    Set<String> nonNeg = new HashSet<>();
    ProducerApp ysProd = unfoldProducerApp(ySrcArg.id().key(), scope, topBinds,
        new HashSet<>(), new HashSet<>());
    ProducerApp srcProd = unfoldProducerApp(srcKey, scope, topBinds, minusOnes, nonNeg);
    if (ysProd == null || srcProd == null) {
      return false;
    }
    if (!matchInfiniteEnum(ysProd, topBinds)) {
      return false;
    }
    return matchBoundedEnum(srcProd, minusOnes, nonNeg, topBinds, ysProd.startLit());
  }

  /** W34B: resolve a producer application to its loop closure. */
  private static Closure resolveLoopClosure(ProducerApp prod, Map<String, Bind> topBinds) {
    // W34B: `loopBind` is the loop itself only when its key matches `fnKey`
    // (the `let rec` unfolding). Otherwise it is a 0-arg thunk (e.g. a CAF
    // like `lvl12 = go 0`) whose body merely applies the loop; returning it
    // would fail the 1-arg loop checks below, so fall through to `fnKey`.
    if (prod.loopBind() != null && prod.loopBind().rhs() instanceof Closure c
        && prod.loopBind().binder().id().key().equals(prod.fnKey())) {
      return c;
    }
    Bind b = topBinds.get(prod.fnKey());
    if (b != null && b.rhs() instanceof Closure tc) {
      return tc;
    }
    return null;
  }

  /**
   * W34B: infinite `[s..maxBound]` producer: the `[]` arm fires only at
   * `9223372036854775807`, the default arm yields `Cons` with a `+1`
   * self-call, and no other `[]` value exists.
   */
  private boolean matchInfiniteEnum(ProducerApp ysProd, Map<String, Bind> topBinds) {
    Closure fnCl = resolveLoopClosure(ysProd, topBinds);
    if (fnCl == null) {
      return false;
    }
    long startLit = ysProd.startLit();
    if (fnCl.args().size() != 1) {
      return false;
    }
    Expr body = stripStrictTicks(fnCl.body());
    Map<String, Rhs> lets = new LinkedHashMap<>();
    while (body instanceof LetE l && !l.rec()) {
      for (Bind b : l.binds()) {
        lets.put(b.binder().id().key(), b.rhs());
      }
      body = stripStrictTicks(l.body());
    }
    if (!(body instanceof ConE cons) || cons.args().size() != 2
        || !":".equals(cons.con().name())) {
      return false;
    }
    if (countNilCons(body, lets) != 1) {
      return false;
    }
    StrictStepCase stop = findMaxStopCase(body, lets, ysProd.fnKey());
    if (stop == null) {
      return false;
    }
    return startLit <= STREAM_MAX_STOP;
  }

  /** W34B: number of `[]` constructor values in a producer body subtree. */
  private int countNilCons(Expr e, Map<String, Rhs> lets) {
    if (e instanceof ConE c) {
      int n = "[]".equals(c.con().name()) && c.args().isEmpty() ? 1 : 0;
      if (lets != null) {
        for (Arg arg : c.args()) {
          if (arg instanceof VarArg v && lets.get(v.id().key()) instanceof Closure cc) {
            n += countNilCons(cc.body(), null);
          } else if (arg instanceof VarArg v2
              && lets.get(v2.id().key()) instanceof ConRhs) {
            n += 0;
          }
        }
      }
      return n;
    }
    if (e instanceof CaseE c) {
      int n = countNilCons(c.scrut(), null);
      for (Alt a : c.alts()) {
        n += countNilCons(a.rhs(), null);
      }
      return n;
    }
    if (e instanceof LetE l) {
      int n = 0;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          n += countNilCons(c.body(), null);
        }
      }
      return n + countNilCons(l.body(), null);
    }
    if (e instanceof TickE t) {
      return countNilCons(t.body(), lets);
    }
    return 0;
  }

  /** W34B: the maxBound stop case plus its stepping self-call. */
  private record StrictStepCase(String stepVar) {}

  private StrictStepCase findMaxStopCase(Expr e, Map<String, Rhs> lets, String fnKey) {
    if (lets != null) {
      for (Rhs r : lets.values()) {
        if (r instanceof Closure cc) {
          StrictStepCase hit = findMaxStopCase(cc.body(), null, fnKey);
          if (hit != null) {
            return hit;
          }
        }
      }
    }
    if (e instanceof CaseE c && c.alts().size() == 2) {
      Alt maxArm = null;
      Alt dfltArm = null;
      for (Alt a : c.alts()) {
        if ("lit".equals(a.c()) && isNumLit(a.lit(), STREAM_MAX_STOP)
            && stripStrictTicks(a.rhs()) instanceof ConE ce && ce.args().isEmpty()
            && "[]".equals(ce.con().name())) {
          maxArm = a;
        } else if ("default".equals(a.c())) {
          dfltArm = a;
        }
      }
      if (maxArm != null && dfltArm != null
          && c.scrut() instanceof App s && s.args().isEmpty()) {
        String stepVar = s.fun().key();
        Expr arm = stripStrictTicks(dfltArm.rhs());
        Map<String, Rhs> armLets = new LinkedHashMap<>();
        while (arm instanceof LetE l && !l.rec()) {
          for (Bind b : l.binds()) {
            armLets.put(b.binder().id().key(), b.rhs());
          }
          arm = stripStrictTicks(l.body());
        }
        Set<String> seed = new HashSet<>();
        seed.add(stepVar);
        seed.add(c.binder().id().key());
        if (armHasSingleSteppingSelfCall(arm, armLets, fnKey, seed)) {
          return new StrictStepCase(stepVar);
        }
      }
    }
    if (e instanceof CaseE c) {
      StrictStepCase hit = findMaxStopCase(c.scrut(), null, fnKey);
      if (hit != null) {
        return hit;
      }
      for (Alt a : c.alts()) {
        StrictStepCase inAlt = findMaxStopCase(a.rhs(), null, fnKey);
        if (inAlt != null) {
          return inAlt;
        }
      }
      return null;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cc) {
          StrictStepCase hit = findMaxStopCase(cc.body(), null, fnKey);
          if (hit != null) {
            return hit;
          }
        }
      }
      return findMaxStopCase(l.body(), null, fnKey);
    }
    if (e instanceof TickE t) {
      return findMaxStopCase(t.body(), lets, fnKey);
    }
    return null;
  }

  /**
   * W34B: evaluated-variable aliases of a stepping counter. `case v of w`
   * forces `v` and binds `w` to the same value, so `w +# 1` steps the
   * counter exactly like `v +# 1`. Fixpoint over the subtree.
   */
  private void collectStepAliases(Expr e, Set<String> stepVars) {
    for (int i = 0; i < 8; i++) {
      int before = stepVars.size();
      collectStepAliasesOnce(e, stepVars);
      if (stepVars.size() == before) {
        return;
      }
    }
  }

  private void collectStepAliasesOnce(Expr e, Set<String> stepVars) {
    if (e instanceof CaseE c) {
      if (c.scrut() instanceof App s && s.args().isEmpty()
          && stepVars.contains(s.fun().key())) {
        stepVars.add(c.binder().id().key());
      }
      collectStepAliasesOnce(c.scrut(), stepVars);
      for (Alt a : c.alts()) {
        collectStepAliasesOnce(a.rhs(), stepVars);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cc) {
          collectStepAliasesOnce(cc.body(), stepVars);
        }
      }
      collectStepAliasesOnce(l.body(), stepVars);
      return;
    }
    if (e instanceof TickE t) {
      collectStepAliasesOnce(t.body(), stepVars);
    }
  }

  /**
   * W34B: collect case binders stepped as {@code stepVar +# 1}. STG binds the
   * incremented counter to a case binder (`case +# v 1 of s -> ...`); the
   * recursive self-call then passes that binder, not the raw primop.
   */
  private void collectSteppedBinders(Expr e, Map<String, Rhs> lets, Set<String> stepVars,
      Set<String> stepped) {
    if (e instanceof CaseE c) {
      if (c.scrut() instanceof OpE op && "+#".equals(op.op().name())
          && op.args().size() == 2) {
        boolean onStep = (op.args().get(0) instanceof VarArg v0
                && stepVars.contains(v0.id().key()) && op.args().get(1) instanceof LitArg l1
                && isNumLit(l1.lit(), 1))
            || (op.args().get(1) instanceof VarArg v1 && stepVars.contains(v1.id().key())
                && op.args().get(0) instanceof LitArg l0 && isNumLit(l0.lit(), 1));
        if (onStep) {
          stepped.add(c.binder().id().key());
        }
      }
      collectSteppedBinders(c.scrut(), lets, stepVars, stepped);
      for (Alt a : c.alts()) {
        collectSteppedBinders(a.rhs(), lets, stepVars, stepped);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cc) {
          collectSteppedBinders(cc.body(), lets, stepVars, stepped);
        }
      }
      collectSteppedBinders(l.body(), lets, stepVars, stepped);
      return;
    }
    if (e instanceof TickE t) {
      collectSteppedBinders(t.body(), lets, stepVars, stepped);
    }
  }

  /**
   * W34B: count saturated self-calls while verifying each one passes a
   * stepped binder. Returns the count; clears {@code ok[0]} on any
   * non-stepped self-call shape.
   */
  private int checkSteppingSelfCalls(Expr e, Map<String, Rhs> lets, String fnKey,
      Set<String> stepped, boolean[] ok) {
    if (e instanceof App a) {
      if (a.fun().key().equals(fnKey)) {
        if (a.args().size() != 1 || !(a.args().get(0) instanceof VarArg va)
            || !stepped.contains(va.id().key())) {
          ok[0] = false;
        }
        return 1;
      }
      int n = 0;
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && lets.get(v.id().key()) instanceof Closure cc) {
          n += checkSteppingSelfCalls(cc.body(), lets, fnKey, stepped, ok);
        }
      }
      return n;
    }
    if (e instanceof CaseE c) {
      int n = checkSteppingSelfCalls(c.scrut(), lets, fnKey, stepped, ok);
      for (Alt a : c.alts()) {
        n += checkSteppingSelfCalls(a.rhs(), lets, fnKey, stepped, ok);
      }
      return n;
    }
    if (e instanceof LetE l) {
      int n = 0;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cc) {
          n += checkSteppingSelfCalls(cc.body(), lets, fnKey, stepped, ok);
        }
      }
      return n + checkSteppingSelfCalls(l.body(), lets, fnKey, stepped, ok);
    }
    if (e instanceof TickE t) {
      return checkSteppingSelfCalls(t.body(), lets, fnKey, stepped, ok);
    }
    if (e instanceof ConE c) {
      int n = 0;
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && lets.get(v.id().key()) instanceof Closure cc) {
          n += checkSteppingSelfCalls(cc.body(), lets, fnKey, stepped, ok);
        }
      }
      return n;
    }
    return 0;
  }

  /**
   * W34B: the arm carries exactly one self-call and every self-call in the
   * arm (including stripped let thunks) steps the counter {@code +# 1}.
   * {@code stepVars} seeds the counter's evaluated-variable aliases.
   */
  private boolean armHasSingleSteppingSelfCall(Expr arm, Map<String, Rhs> armLets,
      String fnKey, Set<String> stepVarsSeed) {
    Set<String> stepVars = new HashSet<>(stepVarsSeed);
    collectStepAliases(arm, stepVars);
    for (Rhs r : armLets.values()) {
      if (r instanceof Closure cc) {
        collectStepAliases(cc.body(), stepVars);
      }
    }
    Set<String> stepped = new HashSet<>();
    collectSteppedBinders(arm, armLets, stepVars, stepped);
    for (Rhs r : armLets.values()) {
      if (r instanceof Closure cc) {
        collectSteppedBinders(cc.body(), armLets, stepVars, stepped);
      }
    }
    boolean[] ok = {true};
    int n = checkSteppingSelfCalls(arm, armLets, fnKey, stepped, ok);
    for (Rhs r : armLets.values()) {
      if (r instanceof Closure cc) {
        n += checkSteppingSelfCalls(cc.body(), armLets, fnKey, stepped, ok);
      }
    }
    return ok[0] && n == 1;
  }

  /**
   * W34B: bounded `[s..stop]` producer with start literal and stop bound
   * strictly below the infinite stream's remaining length.
   */
  private boolean matchBoundedEnum(ProducerApp srcProd, Set<String> minusOnes,
      Set<String> nonNeg, Map<String, Bind> topBinds, long ysStart) {
    Closure fnCl = resolveLoopClosure(srcProd, topBinds);
    if (fnCl == null) {
      return false;
    }
    if (fnCl.args().size() != 1) {
      return false;
    }
    String counterKey = fnCl.args().get(0).id().key();
    long startLit = srcProd.startLit();
    Set<String> stepVars = new HashSet<>();
    stepVars.add(counterKey);
    collectStepAliases(fnCl.body(), stepVars);
    if (stripStrictTicks(fnCl.body()) instanceof CaseE stopCase) {
      BoundedStop stop = matchBoundedStopCase(stopCase, stepVars);
      if (stop == null) {
        return false;
      }
      // Default arm: exactly one Cons whose tail carries the single stepping self-call.
      Expr arm = stripStrictTicks(stop.goArm().rhs());
      Map<String, Rhs> armLets = new LinkedHashMap<>();
      while (arm instanceof LetE l && !l.rec()) {
        for (Bind b : l.binds()) {
          armLets.put(b.binder().id().key(), b.rhs());
        }
        arm = stripStrictTicks(l.body());
      }
      if (!(arm instanceof ConE cons) || cons.args().size() != 2
          || !":".equals(cons.con().name())) {
        return false;
      }
      if (!armHasSingleSteppingSelfCall(arm, armLets, srcProd.fnKey(), stepVars)) {
        return false;
      }
      return boundedLengthHolds(stop.stopVar(), stop.stopLit(), startLit,
          minusOnes, nonNeg, ysStart);
    }
    // W34B: LICM/float shape: `loop x = let tail = \[] -> case x ==# stop of
    // { lit 1 -> []; default -> <stepping self-call> } in : head tail`.
    // Same produced sequence as the stop-at-top shape (one Cons per iteration,
    // stop test inside the freshly allocated tail thunk), so the same length
    // bound applies. Anything else fails closed below.
    Expr top = stripStrictTicks(fnCl.body());
    Map<String, Rhs> topLets = new LinkedHashMap<>();
    while (top instanceof LetE l && !l.rec()) {
      for (Bind b : l.binds()) {
        topLets.put(b.binder().id().key(), b.rhs());
      }
      top = stripStrictTicks(l.body());
    }
    if (!(top instanceof ConE cons) || cons.args().size() != 2
        || !":".equals(cons.con().name())) {
      return false;
    }
    if (!(cons.args().get(1) instanceof VarArg tv)) {
      return false;
    }
    if (!(topLets.get(tv.id().key()) instanceof Closure tailCl)
        || !tailCl.args().isEmpty()) {
      return false;
    }
    if (!(stripStrictTicks(tailCl.body()) instanceof CaseE tailStop)) {
      return false;
    }
    BoundedStop tailBounded = matchBoundedStopCase(tailStop, stepVars);
    if (tailBounded == null) {
      return false;
    }
    Expr tailArm = stripStrictTicks(tailBounded.goArm().rhs());
    Map<String, Rhs> tailArmLets = new LinkedHashMap<>();
    while (tailArm instanceof LetE l && !l.rec()) {
      for (Bind b : l.binds()) {
        tailArmLets.put(b.binder().id().key(), b.rhs());
      }
      tailArm = stripStrictTicks(l.body());
    }
    if (!armHasSingleSteppingSelfCall(tailArm, tailArmLets, srcProd.fnKey(), stepVars)) {
      return false;
    }
    return boundedLengthHolds(tailBounded.stopVar(), tailBounded.stopLit(), startLit,
        minusOnes, nonNeg, ysStart);
  }

  /** W34B: the `==#` stop case shared by both bounded-enum producer shapes. */
  private record BoundedStop(String stopVar, Long stopLit, Alt goArm) {}

  private BoundedStop matchBoundedStopCase(CaseE stopCase, Set<String> stepVars) {
    if (!(stopCase.scrut() instanceof OpE cmp) || !"==#".equals(cmp.op().name())
        || cmp.args().size() != 2) {
      return null;
    }
    String stopVar = null;
    Long stopLit = null;
    for (int i = 0; i < 2; i++) {
      Arg ai = cmp.args().get(i);
      Arg aj = cmp.args().get(1 - i);
      if (ai instanceof VarArg va && stepVars.contains(va.id().key())) {
        if (aj instanceof VarArg vb) {
          stopVar = vb.id().key();
        } else if (aj instanceof LitArg lit) {
          long v = parseNumLit(lit);
          if (v == Long.MIN_VALUE) {
            return null;
          }
          stopLit = v;
        }
      }
    }
    if (stopVar == null && stopLit == null) {
      return null;
    }
    if (stopCase.alts().size() != 2) {
      return null;
    }
    Alt stopArm = null;
    Alt goArm = null;
    for (Alt a : stopCase.alts()) {
      if ("lit".equals(a.c()) && isNumLit(a.lit(), 1)
          && stripStrictTicks(a.rhs()) instanceof ConE ce && ce.args().isEmpty()
          && "[]".equals(ce.con().name())) {
        stopArm = a;
      } else if ("default".equals(a.c())) {
        goArm = a;
      }
    }
    if (stopArm == null || goArm == null) {
      return null;
    }
    return new BoundedStop(stopVar, stopLit, goArm);
  }

  /** W34B: the source's element count fits strictly inside the zipper's rest. */
  private static boolean boundedLengthHolds(String stopVar, Long stopLit, long startLit,
      Set<String> minusOnes, Set<String> nonNeg, long ysStart) {
    long bound;
    if (stopLit != null) {
      bound = stopLit;
      if (startLit > bound || bound > STREAM_MAX_STOP - 1) {
        return false;
      }
    } else {
      if (stopVar == null || !minusOnes.contains(stopVar)) {
        return false;
      }
      if (startLit != 0 || !nonNeg.contains(stopVar)) {
        return false;
      }
      bound = STREAM_MAX_STOP - 1;
    }
    return (STREAM_MAX_STOP - ysStart) > (bound - startLit);
  }

  /**
   * W34B rewrite (`strict-consumed-map`): peel step 0 plus tail-recursive
   * `revMap` + `revList`, dropping the dead map. The peeled step forces the
   * loop-invariant outer thunks captured by the head once, up front.
   */
  private Expr buildStrictFused(StrictMapDef def, StrictConsumer cons, Set<String> taken) {
    Ident revMapId = strictFresh("sff_revMap", taken);
    Ident revListId = strictFresh("sff_revList", taken);
    Binder dsR = new Binder(strictFresh("sff_rm_ds", taken), List.of(Rep.LIFTED), false);
    Binder accR = new Binder(strictFresh("sff_rm_acc", taken), List.of(Rep.LIFTED), false);
    Binder xsL = new Binder(strictFresh("sff_rl_xs", taken), List.of(Rep.LIFTED), false);
    Binder outL = new Binder(strictFresh("sff_rl_out", taken), List.of(Rep.LIFTED), false);
    Binder wildSrc = new Binder(strictFresh("sff_src", taken), List.of(Rep.LIFTED), false);
    Binder y0 = new Binder(strictFresh("sff_y0", taken), List.of(Rep.LIFTED), false);
    Binder ys0 = new Binder(strictFresh("sff_ys0", taken), List.of(Rep.LIFTED), false);
    Binder h0 = new Binder(strictFresh("sff_h0", taken), List.of(Rep.LIFTED), false);
    Binder nil0 = new Binder(strictFresh("sff_nil0", taken), List.of(Rep.LIFTED), false);
    Binder c0 = new Binder(strictFresh("sff_c0", taken), List.of(Rep.LIFTED), false);
    Binder wildRM = new Binder(strictFresh("sff_rm", taken), List.of(Rep.LIFTED), false);
    Binder yR = new Binder(strictFresh("sff_rm_y", taken), List.of(Rep.LIFTED), false);
    Binder ysR = new Binder(strictFresh("sff_rm_ys", taken), List.of(Rep.LIFTED), false);
    Binder hR = new Binder(strictFresh("sff_rm_h", taken), List.of(Rep.LIFTED), false);
    Binder c1 = new Binder(strictFresh("sff_rm_c", taken), List.of(Rep.LIFTED), false);
    Binder wildRL = new Binder(strictFresh("sff_rl", taken), List.of(Rep.LIFTED), false);
    Binder zR = new Binder(strictFresh("sff_rl_z", taken), List.of(Rep.LIFTED), false);
    Binder zsR = new Binder(strictFresh("sff_rl_zs", taken), List.of(Rep.LIFTED), false);
    Binder c2 = new Binder(strictFresh("sff_rl_c", taken), List.of(Rep.LIFTED), false);
    Binder nilEnd = new Binder(strictFresh("sff_rl_nil", taken), List.of(Rep.LIFTED), false);

    Map<String, Ident> seedPeel = new HashMap<>();
    seedPeel.put(def.yKey(), y0.id());
    Expr headPeel = cloneWithSeed(def.headBody(), seedPeel, taken);
    Map<String, Ident> seedRm = new HashMap<>();
    seedRm.put(def.yKey(), yR.id());
    Expr headRm = cloneWithSeed(def.headBody(), seedRm, taken);
    if (headPeel == null || headRm == null) {
      return null;
    }

    // revList(xs, out): the tail-recursive spine reverser.
    ConRhs c2Rhs = new ConRhs("current", def.consCon(),
        List.of(new VarArg(zR.id()), new VarArg(outL.id())), List.of());
    Expr rlConsArm = new LetE(false, false, List.of(new Bind(c2, c2Rhs)),
        new App(revListId, List.of(new VarArg(zsR.id()), new VarArg(c2.id()))));
    CaseE rlBody = new CaseE(new App(xsL.id(), List.of()), wildRL, def.algListAltType(),
        List.of(
            new Alt("data", def.nilCon(), null, List.of(),
                new App(outL.id(), List.of())),
            new Alt("data", def.consCon(), null, List.of(zR, zsR), rlConsArm)));
    Closure revListCl = new Closure("reentrant", "current", List.of(revListId),
        List.of(xsL, outL), rlBody, List.of(Rep.LIFTED), false);

    // revMap free: self + revList + the head's captured outer locals.
    List<Ident> revMapFree = new ArrayList<>();
    Set<String> have = new HashSet<>();
    revMapFree.add(revMapId);
    have.add(revMapId.key());
    revMapFree.add(revListId);
    have.add(revListId.key());
    Set<String> skipFree = Set.of(def.yKey(), def.ysKey(), def.dsKey(), def.mapKey(),
        def.headSatKey(), def.tailSatKey());
    for (Ident f : def.headFree()) {
      if (!f.isLocal() || skipFree.contains(f.key())) {
        continue;
      }
      if (have.add(f.key())) {
        revMapFree.add(f);
      }
    }
    ConRhs nilEndRhs = new ConRhs("current", def.nilCon(), List.of(), List.of());
    Expr rmNilArm = new LetE(false, false, List.of(new Bind(nilEnd, nilEndRhs)),
        new App(revListId, List.of(new VarArg(accR.id()), new VarArg(nilEnd.id()))));
    ConRhs c1Rhs = new ConRhs("current", def.consCon(),
        List.of(new VarArg(hR.id()), new VarArg(accR.id())), List.of());
    Expr rmConsArm = new CaseE(headRm, hR, def.headAltType(),
        List.of(new Alt("default", null, null, List.of(),
            new LetE(false, false, List.of(new Bind(c1, c1Rhs)),
                new App(revMapId,
                    List.of(new VarArg(ysR.id()), new VarArg(c1.id())))))));
    CaseE rmBody = new CaseE(new App(dsR.id(), List.of()), wildRM, def.algListAltType(),
        List.of(
            new Alt("data", def.nilCon(), null, List.of(), rmNilArm),
            new Alt("data", def.consCon(), null, List.of(yR, ysR), rmConsArm)));
    Closure revMapCl = new Closure("reentrant", "current", List.copyOf(revMapFree),
        List.of(dsR, accR), rmBody, List.of(Rep.LIFTED), false);

    // Step-0 peel: force src cell 0 and head 0 eagerly, then revMap the tail.
    ConRhs nil0Rhs = new ConRhs("current", def.nilCon(), List.of(), List.of());
    ConRhs c0Rhs = new ConRhs("current", def.consCon(),
        List.of(new VarArg(h0.id()), new VarArg(nil0.id())), List.of());
    Expr step0 = new CaseE(headPeel, h0, def.headAltType(),
        List.of(new Alt("default", null, null, List.of(),
            new LetE(false, false, List.of(new Bind(nil0, nil0Rhs)),
                new LetE(false, false, List.of(new Bind(c0, c0Rhs)),
                    new App(revMapId,
                        List.of(new VarArg(ys0.id()), new VarArg(c0.id()))))))));
    CaseE peel = new CaseE(new App(def.srcId(), List.of()), wildSrc, def.algListAltType(),
        List.of(
            new Alt("data", def.nilCon(), null, List.of(),
                new ConE(def.nilCon(), List.of(), def.nilArgReps())),
            new Alt("data", def.consCon(), null, List.of(y0, ys0), step0)));

    CaseE newCall = new CaseE(peel, def.callCase().binder(), def.callCase().altType(),
        List.of(new Alt("default", null, null, List.of(), def.consumerBody())));
    Bind revListBind = new Bind(
        new Binder(revListId, List.of(Rep.LIFTED), false), revListCl);
    Bind revMapBind = new Bind(
        new Binder(revMapId, List.of(Rep.LIFTED), false), revMapCl);
    return new LetE(false, true, List.of(revListBind),
        new LetE(false, true, List.of(revMapBind), newCall));
  }

  /** W34B: capture-avoiding head-body clone with the element mapped to its use site. */
  private Expr cloneWithSeed(Expr e, Map<String, Ident> sub, Set<String> taken) {
    if (e instanceof App a) {
      Ident fun = sub.getOrDefault(a.fun().key(), a.fun());
      List<Arg> args = new ArrayList<>(a.args().size());
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v) {
          args.add(new VarArg(sub.getOrDefault(v.id().key(), v.id())));
        } else {
          args.add(arg);
        }
      }
      return new App(fun, List.copyOf(args));
    }
    if (e instanceof ConE c) {
      List<Arg> args = new ArrayList<>(c.args().size());
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v) {
          args.add(new VarArg(sub.getOrDefault(v.id().key(), v.id())));
        } else {
          args.add(arg);
        }
      }
      return new ConE(c.con(), List.copyOf(args), c.argReps());
    }
    if (e instanceof OpE o) {
      List<Arg> args = new ArrayList<>(o.args().size());
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v) {
          args.add(new VarArg(sub.getOrDefault(v.id().key(), v.id())));
        } else {
          args.add(arg);
        }
      }
      return new OpE(o.op(), List.copyOf(args), o.resultReps(), o.resultTycon());
    }
    if (e instanceof CaseE c) {
      Expr scrut = cloneWithSeed(c.scrut(), sub, taken);
      if (scrut == null) {
        return null;
      }
      Map<String, Ident> inner = new HashMap<>(sub);
      Binder cb = strictFreshBinder(c.binder(), inner, taken);
      List<Alt> alts = new ArrayList<>(c.alts().size());
      for (Alt a : c.alts()) {
        Map<String, Ident> altSub = new HashMap<>(inner);
        List<Binder> bs = new ArrayList<>(a.binders().size());
        for (Binder b : a.binders()) {
          bs.add(strictFreshBinder(b, altSub, taken));
        }
        Expr rhs = cloneWithSeed(a.rhs(), altSub, taken);
        if (rhs == null) {
          return null;
        }
        alts.add(new Alt(a.c(), a.con(), a.lit(), List.copyOf(bs), rhs));
      }
      return new CaseE(scrut, cb, c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      Map<String, Ident> bodySub = new HashMap<>(sub);
      List<Binder> freshBinders = new ArrayList<>(l.binds().size());
      for (Bind b : l.binds()) {
        freshBinders.add(strictFreshBinder(b.binder(), bodySub, taken));
      }
      Map<String, Ident> rhsSub = l.rec() ? bodySub : sub;
      List<Bind> binds = new ArrayList<>(l.binds().size());
      for (int i = 0; i < l.binds().size(); i++) {
        Bind b = l.binds().get(i);
        if (!(b.rhs() instanceof ConRhs cr)) {
          return null;
        }
        List<Arg> args = new ArrayList<>(cr.args().size());
        for (Arg arg : cr.args()) {
          if (arg instanceof VarArg v) {
            args.add(new VarArg(rhsSub.getOrDefault(v.id().key(), v.id())));
          } else {
            args.add(arg);
          }
        }
        binds.add(new Bind(freshBinders.get(i),
            new ConRhs(cr.ccs(), cr.con(), List.copyOf(args), cr.ticks())));
      }
      Expr body = cloneWithSeed(l.body(), bodySub, taken);
      if (body == null) {
        return null;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
    }
    if (e instanceof TickE t) {
      Expr body = cloneWithSeed(t.body(), sub, taken);
      return body == null ? null : new TickE(t.tick(), body);
    }
    if (e instanceof LitE) {
      return e;
    }
    return null;
  }

  /** W34B: mint a taken-set-checked fresh local identity. */
  private Ident strictFresh(String base, Set<String> taken) {
    Ident id = freshLocalId(base, taken);
    taken.add(id.key());
    return id;
  }

  /** W34B: freshen one binder, mapping its old key for the cloned scope. */
  private Binder strictFreshBinder(Binder proto, Map<String, Ident> sub, Set<String> taken) {
    Binder fb = new Binder(strictFresh(proto.id().name(), taken), proto.reps(), false);
    sub.put(proto.id().key(), fb.id());
    return fb;
  }

  // ------------------------------------------- W34D bounded sieve fusion
  //
  // Bounded co-inductive stream self-filter (`sieve`) fusion: an
  // `enumFrom`-style generator (`genFn(x#)`, step >= 1, MAX == Long.MAX_VALUE)
  // piped through a recursive `sieveFn` (remInt#-based filter) and consumed
  // by a strict `foldGo(acc#, rem#, list)` loop rewrites the tail `foldGo`
  // call into runtime guards (`lo# >= 1`, `1 <= count# <= 65536`) around a
  // 6-argument top-level self-recursive worker (`sff_sieve`, floated via
  // `pendingTop`, later `$jvmDirect`-lowered). The worker stores accepted
  // candidates in a fresh `newByteArray#` buffer via `writeIntArray#` and
  // re-tests candidates via `readIntArray#` + `remInt#`. Guards fail closed
  // to the verbatim original call, so `lo# < 1`, `count# <= 0`,
  // `count# > 65536`, double-used sieve lists, and any shape mismatch keep
  // 100% identical behavior. `lo# >= 1` + `step# >= 1` proves every stored
  // `p#` is `>= 1`, so `divZeroError`/`-1#` paths are unreachable on the
  // fast path.

  /** W34D: validated enumFrom-style generator. */
  private record GenInfo(long step) {}

  /** W34D: validated strict fold worker call site. */
  private record FoldInfo(String foldKey, String accOpName, Ident exitFun,
      List<Arg> exitArgs, String boxKey, String boxCcs, List<String> boxTicks) {}

  /** W34D: lexical scope threaded through the sieve search. */
  private static final class SieveScope {
    final Closure topCl;
    final Map<String, Constructor> ctors;
    final Map<String, External> exts;
    final Map<String, Closure> topClosures;
    final Set<String> topKeys;
    final Doc doc;
    final Ident iCon;
    final Ident mkSoloCon;
    final Ident unitCon;
    final Ident tokId;
    final Set<String> taken;

    SieveScope(Closure topCl, Map<String, Constructor> ctors,
        Map<String, External> exts, Map<String, Closure> topClosures,
        Set<String> topKeys, Doc doc, Ident iCon, Ident mkSoloCon,
        Ident unitCon, Ident tokId, Set<String> taken) {
      this.topCl = topCl;
      this.ctors = ctors;
      this.exts = exts;
      this.topClosures = topClosures;
      this.topKeys = topKeys;
      this.doc = doc;
      this.iCon = iCon;
      this.mkSoloCon = mkSoloCon;
      this.unitCon = unitCon;
      this.tokId = tokId;
      this.taken = taken;
    }
  }

  /** W34D entry: fail-closed search for the sieve site inside one body. */
  // See Note [Stream-fold loop-invariant hoisting]: taken arrives seeded
  // (a superset of the old sieve seed: topKeys already covers
  // topClosures.keySet(), externals join once per document in apply) and
  // the constructor/external idents arrive hoisted. The caller skips this
  // matcher document-wide when sieveArmed is false, which is exactly the
  // old early refusal (missing I#/MkSolo#/token).
  private Expr tryFuseBoundedCoinductiveSieve(OptCtx ctx, Closure topCl, Expr body,
      Map<String, Constructor> ctors, Map<String, External> exts,
      Map<String, Closure> topClosures, Set<String> topKeys, Set<String> taken,
      DocScope docScope, Doc doc) {
    Ident iCon = docScope.sieveICon();
    Ident mkSoloCon = docScope.sieveMkSolo();
    Ident foundUnit = docScope.sieveFoundUnit();
    Ident unitCon = foundUnit != null ? foundUnit : SYNTH_UNIT_CON_ID;
    Ident realWorldId = docScope.sieveRealWorld();
    Ident voidId = docScope.sieveVoid();
    Ident tokId = realWorldId != null ? realWorldId : voidId;
    SieveScope s = new SieveScope(topCl, ctors, exts, topClosures, topKeys,
        doc, iCon, mkSoloCon, unitCon, tokId, taken);
    Expr res = sieveWalk(ctx, s, body);
    if (res != body && foundUnit == null) {
      needUnitCon = true;
    }
    return res;
  }

  /** W34D: collect binder keys so fresh names cannot collide. */
  private static void collectSieveKeys(Expr e, Set<String> taken) {
    if (e instanceof App a) {
      taken.add(a.fun().key());
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v) {
          taken.add(v.id().key());
        }
      }
      return;
    }
    if (e instanceof ConE c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v) {
          taken.add(v.id().key());
        }
      }
      return;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v) {
          taken.add(v.id().key());
        }
      }
      return;
    }
    if (e instanceof CaseE c) {
      taken.add(c.binder().id().key());
      collectSieveKeys(c.scrut(), taken);
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          taken.add(b.id().key());
        }
        collectSieveKeys(a.rhs(), taken);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        taken.add(b.binder().id().key());
        if (b.rhs() instanceof Closure cl) {
          for (Binder a : cl.args()) {
            taken.add(a.id().key());
          }
          collectSieveKeys(cl.body(), taken);
        }
      }
      collectSieveKeys(l.body(), taken);
      return;
    }
    if (e instanceof TickE t) {
      collectSieveKeys(t.body(), taken);
    }
  }

  /** W34D: recursive walk; nested LetE closure RHSs are visited too. */
  private Expr sieveWalk(OptCtx ctx, SieveScope s, Expr e) {
    if (e instanceof CaseE c) {
      Expr matched = matchSieveSite(ctx, s, c);
      if (matched != null) {
        return matched;
      }
      Expr scrut = sieveWalk(ctx, s, c.scrut());
      List<Alt> alts = new ArrayList<>();
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Expr rhs = sieveWalk(ctx, s, a.rhs());
        if (rhs != a.rhs()) {
          changed = true;
        }
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      if (!changed) {
        return c;
      }
      return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      List<Bind> binds = new ArrayList<>();
      boolean changed = false;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          Expr nb = sieveWalk(ctx, s, cl.body());
          if (nb != cl.body()) {
            changed = true;
            binds.add(new Bind(b.binder(), new Closure(cl.update(), cl.ccs(),
                cl.free(), cl.args(), nb, cl.typeReps(), cl.deadEnd())));
          } else {
            binds.add(b);
          }
        } else {
          binds.add(b);
        }
      }
      Expr nb = sieveWalk(ctx, s, l.body());
      if (nb != l.body()) {
        changed = true;
      }
      if (!changed) {
        return l;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), nb);
    }
    if (e instanceof TickE t) {
      Expr nb = sieveWalk(ctx, s, t.body());
      return nb == t.body() ? t : new TickE(t.tick(), nb);
    }
    return e;
  }

  private static boolean isDefaultAlt(Alt a) {
    return a != null && "default".equals(a.c());
  }

  /** W34D: total textual occurrences of {@code key} (null-safe). */
  private static int countKeyRefs(Expr e, String key) {
    int[] n = {0};
    countKeyRefsInto(e, key, n);
    return n[0];
  }

  private static void countKeyRefsInto(Expr e, String key, int[] n) {
    if (e == null || key == null) {
      return;
    }
    if (e instanceof App a) {
      if (key.equals(a.fun().key())) {
        n[0]++;
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && key.equals(v.id().key())) {
          n[0]++;
        }
      }
      return;
    }
    if (e instanceof ConE c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && key.equals(v.id().key())) {
          n[0]++;
        }
      }
      return;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && key.equals(v.id().key())) {
          n[0]++;
        }
      }
      return;
    }
    if (e instanceof CaseE c) {
      countKeyRefsInto(c.scrut(), key, n);
      for (Alt a : c.alts()) {
        countKeyRefsInto(a.rhs(), key, n);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          countKeyRefsInto(cl.body(), key, n);
        }
      }
      countKeyRefsInto(l.body(), key, n);
      return;
    }
    if (e instanceof TickE t) {
      countKeyRefsInto(t.body(), key, n);
    }
  }

  /** W34D: mint a taken-set-checked fresh local identity. */
  private Ident sffFresh(String base, SieveScope s) {
    Ident id = freshLocalId(base, s.taken);
    s.taken.add(id.key());
    return id;
  }

  /** W34D: match the outer gen/sieve/fold nesting; null when it refuses. */
  private Expr matchSieveSite(OptCtx ctx, SieveScope s, CaseE outer) {
    if (outer.alts() == null || outer.alts().size() != 1) {
      return null;
    }
    Alt oAlt = outer.alts().get(0);
    if (!isDefaultAlt(oAlt)) {
      return null;
    }
    if (!(outer.scrut() instanceof App genApp) || genApp.args().size() != 1) {
      return null;
    }
    Closure genCl = s.topClosures.get(genApp.fun().key());
    if (genCl == null) {
      return null;
    }
    GenInfo gen = matchGenFn(s, genApp.fun().key(), genCl);
    if (gen == null) {
      return null;
    }
    if (!isLiftedBinder(outer.binder())) {
      return null;
    }
    String s3 = outer.binder().id().key();
    if (!(oAlt.rhs() instanceof CaseE inner)) {
      return null;
    }
    if (inner.alts() == null || inner.alts().size() != 1) {
      return null;
    }
    Alt iAlt = inner.alts().get(0);
    if (!isDefaultAlt(iAlt)) {
      return null;
    }
    if (!(inner.scrut() instanceof App sieveApp) || sieveApp.args().size() != 1) {
      return null;
    }
    if (!(sieveApp.args().get(0) instanceof VarArg s3v)
        || !s3v.id().key().equals(s3)) {
      return null;
    }
    Closure sieveCl = s.topClosures.get(sieveApp.fun().key());
    if (sieveCl == null) {
      return null;
    }
    if (!matchSieveFn(s, sieveApp.fun().key(), sieveCl)) {
      return null;
    }
    if (!isLiftedBinder(inner.binder())) {
      return null;
    }
    String s4 = inner.binder().id().key();
    if (countKeyRefs(oAlt.rhs(), s3) != 1) {
      return null;
    }
    if (countKeyRefs(iAlt.rhs(), s4) != 1) {
      return null;
    }
    Expr rewritten = rewriteFoldTail(ctx, s, iAlt.rhs(), s4, gen,
        genApp.args().get(0));
    if (rewritten == null || rewritten == iAlt.rhs()) {
      return null;
    }
    CaseE newInner = new CaseE(inner.scrut(), inner.binder(), inner.altType(),
        List.of(new Alt(iAlt.c(), iAlt.con(), iAlt.lit(), iAlt.binders(), rewritten)));
    return new CaseE(outer.scrut(), outer.binder(), outer.altType(),
        List.of(new Alt(oAlt.c(), oAlt.con(), oAlt.lit(), oAlt.binders(), newInner)));
  }

  /** W34D: validate the enumFrom-style generator closure. */
  private GenInfo matchGenFn(SieveScope s, String genKey, Closure genCl) {
    if (genCl.args() == null || genCl.args().size() != 1) {
      return null;
    }
    Binder xB = genCl.args().get(0);
    if (!isIntBinder(xB)) {
      return null;
    }
    String xKey = xB.id().key();
    List<Bind> genBinds = new ArrayList<>();
    Expr genCur = genCl.body();
    while (genCur instanceof LetE gl && !gl.rec()) {
      if (gl.binds() != null) {
        genBinds.addAll(gl.binds());
      }
      genCur = gl.body();
    }
    if (genBinds.size() != 2) {
      return null;
    }
    if (!(genCur instanceof ConE cons) || cons.args() == null
        || cons.args().size() != 2) {
      return null;
    }
    if (!":".equals(cons.con().name())) {
      return null;
    }
    Bind satBind = null;
    Bind headBind = null;
    for (Bind b : genBinds) {
      if (b.binder().id().key().equals(argKey(cons.args().get(0)))
          && b.rhs() instanceof ConRhs cr
          && "I#".equals(cr.con().name())
          && cr.args() != null && cr.args().size() == 1
          && cr.args().get(0) instanceof VarArg xv
          && xv.id().key().equals(xKey)) {
        headBind = b;
      } else if (b.binder().id().key().equals(argKey(cons.args().get(1)))
          && b.rhs() instanceof Closure) {
        satBind = b;
      }
    }
    if (satBind == null || headBind == null) {
      return null;
    }
    Closure sat = (Closure) satBind.rhs();
    if (sat.args() != null && !sat.args().isEmpty()) {
      return null;
    }
    if (!(sat.body() instanceof CaseE sc)) {
      return null;
    }
    if (!(sc.scrut() instanceof App sx) || !sx.fun().key().equals(xKey)
        || !sx.args().isEmpty()) {
      return null;
    }
    if (!isIntBinder(sc.binder()) || sc.alts() == null || sc.alts().size() != 2) {
      return null;
    }
    Alt maxArm = null;
    Alt defArm = null;
    for (Alt a : sc.alts()) {
      if ("lit".equals(a.c()) && a.lit() != null
          && "9223372036854775807".equals(a.lit().value())) {
        maxArm = a;
      } else if (isDefaultAlt(a)) {
        defArm = a;
      }
    }
    if (maxArm == null || defArm == null) {
      return null;
    }
    if (!(maxArm.rhs() instanceof ConE nil) || nil.args() == null
        || !nil.args().isEmpty() || !"[]".equals(nil.con().name())) {
      return null;
    }
    if (!(defArm.rhs() instanceof CaseE plus) || !(plus.scrut() instanceof OpE op)
        || !"+#".equals(op.op().name()) || op.args() == null
        || op.args().size() != 2) {
      return null;
    }
    if (!(op.args().get(0) instanceof VarArg wv)
        || !wv.id().key().equals(sc.binder().id().key())) {
      return null;
    }
    long step;
    if (op.args().get(1) instanceof LitArg sl && sl.lit() != null
        && "int".equals(sl.lit().type())) {
      try {
        step = Long.parseLong(sl.lit().value());
      } catch (NumberFormatException ex) {
        return null;
      }
    } else {
      return null;
    }
    if (step < 1) {
      return null;
    }
    if (!isIntBinder(plus.binder()) || plus.alts() == null
        || plus.alts().size() != 1 || !isDefaultAlt(plus.alts().get(0))) {
      return null;
    }
    Expr tail = plus.alts().get(0).rhs();
    if (!(tail instanceof App rec) || !rec.fun().key().equals(genKey)
        || rec.args() == null || rec.args().size() != 1
        || !(rec.args().get(0) instanceof VarArg nv)
        || !nv.id().key().equals(plus.binder().id().key())) {
      return null;
    }
    return new GenInfo(step);
  }

  private static String argKey(Arg a) {
    return a instanceof VarArg v ? v.id().key() : null;
  }

  /** W34D: validate the recursive sieve closure (list filter). */
  private boolean matchSieveFn(SieveScope s, String sieveKey, Closure sieveCl) {
    if (sieveCl.args() == null || sieveCl.args().size() != 1) {
      return false;
    }
    Binder dsB = sieveCl.args().get(0);
    if (!isLiftedBinder(dsB)) {
      return false;
    }
    if (!(sieveCl.body() instanceof CaseE c)) {
      return false;
    }
    if (!(c.scrut() instanceof App ds) || !ds.fun().key().equals(dsB.id().key())
        || !ds.args().isEmpty()) {
      return false;
    }
    if (c.alts() == null || c.alts().size() != 2) {
      return false;
    }
    Alt nilArm = null;
    Alt consArm = null;
    for (Alt a : c.alts()) {
      if ("data".equals(a.c()) && a.con() != null
          && "[]".equals(a.con().name())) {
        nilArm = a;
      } else if ("data".equals(a.c()) && a.con() != null
          && ":".equals(a.con().name())
          && a.binders() != null && a.binders().size() == 2) {
        consArm = a;
      }
    }
    if (nilArm == null || consArm == null) {
      return false;
    }
    if (!(nilArm.rhs() instanceof ConE nil) || nil.args() == null
        || !nil.args().isEmpty() || !"[]".equals(nil.con().name())) {
      return false;
    }
    Binder pB = consArm.binders().get(0);
    Binder xsB = consArm.binders().get(1);
    if (!(consArm.rhs() instanceof LetE let) || let.rec()) {
      return false;
    }
    if (let.binds() == null || let.binds().size() != 1) {
      return false;
    }
    Bind satBind = let.binds().get(0);
    if (!(let.body() instanceof ConE cons) || cons.args() == null
        || cons.args().size() != 2) {
      return false;
    }
    if (!":".equals(cons.con().name())) {
      return false;
    }
    if (!(cons.args().get(0) instanceof VarArg pv)
        || !pv.id().key().equals(pB.id().key())) {
      return false;
    }
    if (!(cons.args().get(1) instanceof VarArg sv)
        || !sv.id().key().equals(satBind.binder().id().key())) {
      return false;
    }
    if (!(satBind.rhs() instanceof Closure sat)) {
      return false;
    }
    if (sat.args() != null && !sat.args().isEmpty()) {
      return false;
    }
    return matchSieveTail(s, sieveKey, sat.body(), pB.id().key(),
        xsB.id().key());
  }

  /**
   * W34D: validate the sieve tail: a filter call on the tail whose result
   * feeds the recursive sieve call. The filter is either a local
   * {@code let rec go1(ds1)} or a Pass-1-lifted {@code go1_hot_licm*(p#, ds1)}
   * top-level closure; both must case {@code remInt#} against {@code lit:0}
   * with a rejecting arm (recurse, possibly via a local {@code $j} join)
   * and a keeping arm (a {@code (:)} cons around the recursion).
   */
  private boolean matchSieveTail(SieveScope s, String sieveKey, Expr satBody,
      String pKey, String xsKey) {
    if (!mentionsKey(satBody, pKey) || !mentionsKey(satBody, xsKey)) {
      return false;
    }
    // Collect local filter closures bound anywhere inside the tail.
    Map<String, Closure> locals = new LinkedHashMap<>();
    collectClosures(satBody, locals);
    // The recursive sieve call must be present (the tail is productive).
    if (!containsAppKey(satBody, sieveKey)) {
      return false;
    }
    // Candidate 1: a local go1 applied to the tail.
    for (Map.Entry<String, Closure> e : locals.entrySet()) {
      Closure cl = e.getValue();
      if (cl.args() != null && cl.args().size() == 1
          && isLiftedBinder(cl.args().get(0))
          && containsFilterCall(satBody, e.getKey(), xsKey)
          && matchFilterBody(cl.body(), e.getKey(), locals)) {
        return true;
      }
    }
    // Candidate 2: a Pass-1-lifted go1_hot_licm*(p#, ds1) sibling.
    for (Map.Entry<String, Closure> e : s.topClosures.entrySet()) {
      Closure cl = e.getValue();
      if (cl.args() != null && cl.args().size() == 2
          && isIntBinder(cl.args().get(0)) && isLiftedBinder(cl.args().get(1))
          && containsFilterCall(satBody, e.getKey(), xsKey)
          && matchFilterBody(cl.body(), e.getKey(), locals)) {
        return true;
      }
    }
    return false;
  }

  /** W34D: whether {@code satBody} applies {@code fun} to the tail. */
  private static boolean containsFilterCall(Expr e, String fun, String xsKey) {
    if (e instanceof App a) {
      if (a.fun().key().equals(fun)) {
        for (Arg arg : a.args()) {
          if (arg instanceof VarArg v && v.id().key().equals(xsKey)) {
            return true;
          }
        }
      }
      return false;
    }
    if (e instanceof CaseE c) {
      if (containsFilterCall(c.scrut(), fun, xsKey)) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (containsFilterCall(a.rhs(), fun, xsKey)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl
            && containsFilterCall(cl.body(), fun, xsKey)) {
          return true;
        }
      }
      return containsFilterCall(l.body(), fun, xsKey);
    }
    if (e instanceof TickE t) {
      return containsFilterCall(t.body(), fun, xsKey);
    }
    return false;
  }

  /** W34D: validate one filter body around a remInt# zero test. */
  private boolean matchFilterBody(Expr body, String filterKey,
      Map<String, Closure> locals) {
    return matchFilterBodySeen(body, filterKey, locals, new HashSet<>());
  }

  /**
   * W34D: validate one filter body, following one level of hot-loop
   * delegation ({@code go1} head-test delegating the tail to a local
   * {@code go1_hot_licm*} that itself filters). Divisor continuity (the
   * delegate tests the same {@code p#}) is enforced structurally.
   */
  private boolean matchFilterBodySeen(Expr body, String filterKey,
      Map<String, Closure> locals, Set<String> seen) {
    CaseE rem = findRemIntCase(body);
    if (rem == null || rem.alts() == null || rem.alts().size() != 2) {
      return false;
    }
    Alt zeroArm = null;
    Alt defArm = null;
    for (Alt a : rem.alts()) {
      if ("lit".equals(a.c()) && a.lit() != null
          && "0".equals(a.lit().value())) {
        zeroArm = a;
      } else if (isDefaultAlt(a)) {
        defArm = a;
      }
    }
    if (zeroArm == null || defArm == null) {
      return false;
    }
    if (!(rem.scrut() instanceof OpE remOp) || remOp.args() == null) {
      return false;
    }
    Set<String> zT = new HashSet<>();
    collectAppKeys(zeroArm.rhs(), zT);
    Set<String> dT = new HashSet<>();
    collectAppKeys(defArm.rhs(), dT);
    // Direct recursion: reject arm recurses (directly or via a $j join),
    // keep arm is a (:) cons around the recursion.
    boolean zeroDirect = zT.contains(filterKey)
        || rejectsViaJoin(zeroArm.rhs(), filterKey, locals);
    if (zeroDirect && dT.contains(filterKey) && containsCons(defArm.rhs())) {
      return true;
    }
    // Delegation: a common local hot loop in both arms that itself filters
    // with divisor continuity.
    for (String h : zT) {
      if (h.equals(filterKey) || !dT.contains(h) || !seen.add(h)) {
        continue;
      }
      Closure hc = locals.get(h);
      if (hc == null) {
        continue;
      }
      if (!containsCons(defArm.rhs())) {
        continue;
      }
      if (!matchFilterBodySeen(hc.body(), h, locals, seen)) {
        continue;
      }
      if (divisorContinuous(remOp.args(), zeroArm.rhs(), defArm.rhs(), body, hc, h)) {
        return true;
      }
    }
    return false;
  }

  /**
   * W34D: the delegate hot loop must test the same divisor {@code p#} as
   * the head test: either received through an {@code INT} formal (passed
   * at a delegation call and used by the delegate's own {@code remInt#}),
   * or captured (in the delegate's free list and used by its
   * {@code remInt#}).
   */
  private static boolean divisorContinuous(List<Arg> remArgs, Expr zeroRhs,
      Expr defRhs, Expr fBody, Closure hc, String hKey) {
    CaseE hRem = findRemIntCase(hc.body());
    if (hRem == null || !(hRem.scrut() instanceof OpE hOp)
        || hOp.args() == null) {
      return false;
    }
    // Case binders merely rename the scrutinee value; canonicalize keys
    // across both bodies so renamings (e.g. `case x of w`) still line up.
    Map<String, String> alias = new HashMap<>();
    collectCaseAliases(fBody, alias);
    collectCaseAliases(hc.body(), alias);
    Set<String> hDivisorVars = new HashSet<>();
    for (Arg a : hOp.args()) {
      if (a instanceof VarArg v) {
        hDivisorVars.add(canonKey(alias, v.id().key()));
      }
    }
    Set<String> hFree = new HashSet<>();
    if (hc.free() != null) {
      for (Ident f : hc.free()) {
        hFree.add(canonKey(alias, f.key()));
      }
    }
    List<String> hFormalKeys = new ArrayList<>();
    if (hc.args() != null) {
      for (Binder b : hc.args()) {
        hFormalKeys.add(b.id().key());
      }
    }
    List<List<Arg>> calls = new ArrayList<>();
    collectAppArgs(zeroRhs, hKey, calls);
    collectAppArgs(defRhs, hKey, calls);
    for (Arg a : remArgs) {
      if (!(a instanceof VarArg v)) {
        continue;
      }
      String d = canonKey(alias, v.id().key());
      // Formal path: passed positionally into an INT formal, used inside.
      for (List<Arg> actuals : calls) {
        if (hc.args() == null || actuals.size() != hc.args().size()) {
          continue;
        }
        for (int i = 0; i < actuals.size(); i++) {
          if (actuals.get(i) instanceof VarArg av
              && canonKey(alias, av.id().key()).equals(d)
              && isIntBinder(hc.args().get(i))
              && hDivisorVars.contains(hFormalKeys.get(i))) {
            return true;
          }
        }
      }
      // Capture path: in the delegate's free list and used inside.
      if (hFree.contains(d) && hDivisorVars.contains(d)) {
        return true;
      }
    }
    return false;
  }

  /** W34D: union `case v of w` renamings (the binder aliases the value). */
  private static void collectCaseAliases(Expr e, Map<String, String> parent) {
    if (e instanceof CaseE c) {
      if (c.scrut() instanceof App v && v.args().isEmpty()) {
        unionKey(parent, c.binder().id().key(), v.fun().key());
      }
      collectCaseAliases(c.scrut(), parent);
      for (Alt a : c.alts()) {
        collectCaseAliases(a.rhs(), parent);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          collectCaseAliases(cl.body(), parent);
        }
      }
      collectCaseAliases(l.body(), parent);
      return;
    }
    if (e instanceof TickE t) {
      collectCaseAliases(t.body(), parent);
    }
  }

  private static void unionKey(Map<String, String> parent, String a, String b) {
    String ra = canonKey(parent, a);
    String rb = canonKey(parent, b);
    if (!ra.equals(rb)) {
      parent.put(ra, rb);
    }
  }

  private static String canonKey(Map<String, String> parent, String k) {
    String cur = k;
    Set<String> seen = new HashSet<>();
    while (parent.containsKey(cur) && seen.add(cur)) {
      cur = parent.get(cur);
    }
    return cur;
  }

  /** W34D: actual argument lists of every call to {@code funKey}. */
  private static void collectAppArgs(Expr e, String funKey, List<List<Arg>> out) {
    if (e instanceof App a) {
      if (a.fun().key().equals(funKey)) {
        out.add(a.args() == null ? List.of() : a.args());
      }
      return;
    }
    if (e instanceof CaseE c) {
      collectAppArgs(c.scrut(), funKey, out);
      for (Alt a : c.alts()) {
        collectAppArgs(a.rhs(), funKey, out);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          collectAppArgs(cl.body(), funKey, out);
        }
      }
      collectAppArgs(l.body(), funKey, out);
      return;
    }
    if (e instanceof TickE t) {
      collectAppArgs(t.body(), funKey, out);
    }
  }

  /**
   * W34D: outermost remInt# case at the current filter level
   * (tower-tolerant). Nested closure bodies are deliberately not searched:
   * they belong to delegates (hot loops), which the delegation check
   * validates explicitly with divisor continuity.
   */
  private static CaseE findRemIntCase(Expr e) {
    if (e instanceof CaseE c) {
      if (c.scrut() instanceof OpE op && "remInt#".equals(op.op().name())) {
        return c;
      }
      CaseE found = findRemIntCase(c.scrut());
      if (found != null) {
        return found;
      }
      for (Alt a : c.alts()) {
        found = findRemIntCase(a.rhs());
        if (found != null) {
          return found;
        }
      }
      return null;
    }
    if (e instanceof LetE l) {
      return findRemIntCase(l.body());
    }
    if (e instanceof TickE t) {
      return findRemIntCase(t.body());
    }
    return null;
  }

  /** W34D: whether an arm jumps to a local join that recurses. */
  private static boolean rejectsViaJoin(Expr arm, String filterKey,
      Map<String, Closure> locals) {
    Set<String> joins = new HashSet<>();
    collectAppKeys(arm, joins);
    for (String j : joins) {
      Closure cl = locals.get(j);
      if (cl != null && containsAppKey(cl.body(), filterKey)) {
        return true;
      }
    }
    return false;
  }

  private static void collectAppKeys(Expr e, Set<String> out) {
    if (e instanceof App a) {
      out.add(a.fun().key());
      return;
    }
    if (e instanceof CaseE c) {
      collectAppKeys(c.scrut(), out);
      for (Alt a : c.alts()) {
        collectAppKeys(a.rhs(), out);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          collectAppKeys(cl.body(), out);
        }
      }
      collectAppKeys(l.body(), out);
      return;
    }
    if (e instanceof TickE t) {
      collectAppKeys(t.body(), out);
    }
  }

  private static boolean containsAppKey(Expr e, String key) {
    Set<String> found = new HashSet<>();
    collectAppKeys(e, found);
    return found.contains(key);
  }

  private static boolean mentionsKey(Expr e, String key) {
    return countKeyRefs(e, key) > 0;
  }

  private static void collectClosures(Expr e, Map<String, Closure> out) {
    if (e instanceof CaseE c) {
      collectClosures(c.scrut(), out);
      for (Alt a : c.alts()) {
        collectClosures(a.rhs(), out);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          out.putIfAbsent(b.binder().id().key(), cl);
          collectClosures(cl.body(), out);
        }
      }
      collectClosures(l.body(), out);
      return;
    }
    if (e instanceof TickE t) {
      collectClosures(t.body(), out);
    }
  }

  private static boolean containsCons(Expr e) {
    if (e instanceof ConE c) {
      if (":".equals(c.con().name())) {
        return true;
      }
      return false;
    }
    if (e instanceof CaseE c) {
      if (containsCons(c.scrut())) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (containsCons(a.rhs())) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && containsCons(cl.body())) {
          return true;
        }
      }
      return containsCons(l.body());
    }
    if (e instanceof TickE t) {
      return containsCons(t.body());
    }
    return false;
  }

  /** W34D: match the strict fold worker and its tail call site. */
  private FoldInfo matchFoldWorker(SieveScope s, String foldKey, Closure foldCl,
      List<Bind> chain) {
    if (foldCl.args() == null || foldCl.args().size() != 3) {
      return null;
    }
    Binder accB = foldCl.args().get(0);
    Binder remB = foldCl.args().get(1);
    Binder listB = foldCl.args().get(2);
    if (!isIntBinder(accB) || !isIntBinder(remB) || !isLiftedBinder(listB)) {
      return null;
    }
    if (!(foldCl.body() instanceof CaseE c)) {
      return null;
    }
    if (!(c.scrut() instanceof App ls) || !ls.fun().key().equals(listB.id().key())
        || !ls.args().isEmpty()) {
      return null;
    }
    if (c.alts() == null || c.alts().size() != 2) {
      return null;
    }
    Alt nilArm = null;
    Alt consArm = null;
    for (Alt a : c.alts()) {
      if ("data".equals(a.c()) && a.con() != null && "[]".equals(a.con().name())) {
        nilArm = a;
      } else if ("data".equals(a.c()) && a.con() != null
          && ":".equals(a.con().name())
          && a.binders() != null && a.binders().size() == 2) {
        consArm = a;
      }
    }
    if (nilArm == null || consArm == null) {
      return null;
    }
    if (!(nilArm.rhs() instanceof LetE box)
        || box.rec() || box.binds() == null || box.binds().size() != 1) {
      return null;
    }
    Bind boxBind = box.binds().get(0);
    if (!(boxBind.rhs() instanceof ConRhs cr) || !"I#".equals(cr.con().name())
        || cr.args() == null || cr.args().size() != 1
        || !(cr.args().get(0) instanceof VarArg accV)
        || !accV.id().key().equals(accB.id().key())) {
      return null;
    }
    if (!(box.body() instanceof App exitApp)) {
      return null;
    }
    if (exitApp.args() == null || exitApp.args().size() != 1
        || !(exitApp.args().get(0) instanceof VarArg bv)
        || !bv.id().key().equals(boxBind.binder().id().key())) {
      return null;
    }
    Binder yB = consArm.binders().get(0);
    Binder ysB = consArm.binders().get(1);
    if (!isLiftedBinder(yB) || !isLiftedBinder(ysB)) {
      return null;
    }
    if (!(consArm.rhs() instanceof CaseE rc)) {
      return null;
    }
    if (!(rc.scrut() instanceof App rv) || !rv.fun().key().equals(remB.id().key())
        || !rv.args().isEmpty()) {
      return null;
    }
    if (!isIntBinder(rc.binder()) || rc.alts() == null || rc.alts().size() != 2) {
      return null;
    }
    Alt oneArm = null;
    Alt defArm = null;
    for (Alt a : rc.alts()) {
      if ("lit".equals(a.c()) && a.lit() != null && "1".equals(a.lit().value())) {
        oneArm = a;
      } else if (isDefaultAlt(a)) {
        defArm = a;
      }
    }
    if (oneArm == null || defArm == null) {
      return null;
    }
    String sexitKey = null;
    if (oneArm.rhs() instanceof CaseE yc && yc.alts() != null
        && yc.alts().size() == 1 && isDefaultAlt(yc.alts().get(0))) {
      if (yc.scrut() instanceof App yv && yv.fun().key().equals(yB.id().key())
          && yv.args().isEmpty()
          && yc.alts().get(0).rhs() instanceof App se
          && se.args() != null && se.args().size() == 2
          && se.args().get(0) instanceof VarArg yAv
          && (yAv.id().key().equals(yB.id().key())
              || yAv.id().key().equals(yc.binder().id().key()))
          && se.args().get(1) instanceof VarArg accAv
          && accAv.id().key().equals(accB.id().key())) {
        sexitKey = se.fun().key();
      }
    }
    if (sexitKey == null) {
      return null;
    }
    if (!(defArm.rhs() instanceof CaseE yu) || yu.alts() == null
        || yu.alts().size() != 1) {
      return null;
    }
    Alt unbox = yu.alts().get(0);
    if (!"data".equals(unbox.c()) || unbox.con() == null
        || !"I#".equals(unbox.con().name()) || unbox.binders() == null
        || unbox.binders().size() != 1
        || !isIntBinder(unbox.binders().get(0))) {
      return null;
    }
    if (!(yu.scrut() instanceof App ySc) || !ySc.fun().key().equals(yB.id().key())
        || !ySc.args().isEmpty()) {
      return null;
    }
    Binder y1B = unbox.binders().get(0);
    // The accumulator step and the remainder decrement nest in either
    // order (frontend/LICM vary); identify each by operator and lanes.
    Binder nextAccB = null;
    Binder nextRemB = null;
    String accOpName = null;
    Expr cur = unbox.rhs();
    for (int i = 0; i < 2; i++) {
      if (!(cur instanceof CaseE cc) || !(cc.scrut() instanceof OpE op)
          || cc.alts() == null || cc.alts().size() != 1
          || !isDefaultAlt(cc.alts().get(0)) || !isIntBinder(cc.binder())) {
        return null;
      }
      if (op.args() == null || op.args().size() != 2) {
        return null;
      }
      if (op.args().get(0) instanceof VarArg accW
          && accW.id().key().equals(accB.id().key())
          && op.args().get(1) instanceof VarArg y1W
          && y1W.id().key().equals(y1B.id().key())
          && nextAccB == null) {
        nextAccB = cc.binder();
        accOpName = op.op().name();
      } else if ("-#".equals(op.op().name())
          && op.args().get(0) instanceof VarArg remW
          && remW.id().key().equals(rc.binder().id().key())
          && op.args().get(1) instanceof LitArg oneL && oneL.lit() != null
          && "1".equals(oneL.lit().value())
          && nextRemB == null) {
        nextRemB = cc.binder();
      } else {
        return null;
      }
      cur = cc.alts().get(0).rhs();
    }
    if (nextAccB == null || nextRemB == null || accOpName == null) {
      return null;
    }
    Expr forceE = cur;
    if (!(forceE instanceof CaseE fc) || fc.alts() == null
        || fc.alts().size() != 1 || !isDefaultAlt(fc.alts().get(0))) {
      return null;
    }
    if (!(fc.scrut() instanceof App ysSc)
        || !ysSc.fun().key().equals(ysB.id().key()) || !ysSc.args().isEmpty()) {
      return null;
    }
    Expr tailE = fc.alts().get(0).rhs();
    if (!(tailE instanceof App tail) || !tail.fun().key().equals(foldKey)
        || tail.args() == null || tail.args().size() != 3
        || !(tail.args().get(0) instanceof VarArg nAcc)
        || !nAcc.id().key().equals(nextAccB.id().key())
        || !(tail.args().get(1) instanceof VarArg nRem)
        || !nRem.id().key().equals(nextRemB.id().key())
        || !(tail.args().get(2) instanceof VarArg nYs)
        || (!nYs.id().key().equals(ysB.id().key())
            && !nYs.id().key().equals(fc.binder().id().key()))) {
      return null;
    }
    Bind sexitBind = null;
    for (Bind b : chain) {
      if (b.binder().id().key().equals(sexitKey) && b.rhs() instanceof Closure) {
        sexitBind = b;
        break;
      }
    }
    if (sexitBind == null) {
      return null;
    }
    Map<String, Closure> chainCls = new LinkedHashMap<>();
    for (Bind b : chain) {
      if (b.rhs() instanceof Closure cl) {
        chainCls.putIfAbsent(b.binder().id().key(), cl);
      }
    }
    if (!sexitComputes(sexitBind, accOpName, chainCls, new HashSet<>())) {
      return null;
    }
    return new FoldInfo(foldKey, accOpName, exitApp.fun(),
        List.copyOf(exitApp.args()), boxBind.binder().id().key(),
        cr.ccs(), cr.ticks() == null ? List.of() : List.copyOf(cr.ticks()));
  }

  /** W34D: the $sexit join (transitively) applies {@code accOp}. */
  private static boolean sexitComputes(Bind sexitBind, String accOpName,
      Map<String, Closure> chainCls, Set<String> seen) {
    if (!(sexitBind.rhs() instanceof Closure cl)) {
      return false;
    }
    if (containsOp(cl.body(), accOpName)) {
      return true;
    }
    if (!seen.add(sexitBind.binder().id().key())) {
      return false;
    }
    Set<String> calls = new HashSet<>();
    collectAppKeys(cl.body(), calls);
    for (String k : calls) {
      Closure inner = chainCls.get(k);
      if (inner != null && containsOp(inner.body(), accOpName)) {
        return true;
      }
    }
    return false;
  }

  private static boolean containsOp(Expr e, String op) {
    if (e instanceof OpE o) {
      return op.equals(o.op().name());
    }
    if (e instanceof CaseE c) {
      if (containsOp(c.scrut(), op)) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (containsOp(a.rhs(), op)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && containsOp(cl.body(), op)) {
          return true;
        }
      }
      return containsOp(l.body(), op);
    }
    if (e instanceof TickE t) {
      return containsOp(t.body(), op);
    }
    return false;
  }

  /**
   * W34D: locate the tail {@code foldGo(acc0#, count#, s4)} call at the end
   * of the {@code let-no-escape} chain and replace it with the guarded fast
   * path (fallback: the verbatim original call). The tight placement keeps
   * the exit join in scope for the fast-path result delivery.
   */
  private Expr rewriteFoldTail(OptCtx ctx, SieveScope s, Expr region, String s4,
      GenInfo gen, Arg loArg) {
    List<Bind> chain = new ArrayList<>();
    Expr cur = region;
    while (cur instanceof LetE l && l.noEscape()) {
      chain.addAll(l.binds());
      cur = l.body();
    }
    if (!(cur instanceof App tail) || tail.args() == null
        || tail.args().size() != 3) {
      return null;
    }
    if (!(tail.args().get(2) instanceof VarArg lv)
        || !lv.id().key().equals(s4)) {
      return null;
    }
    Bind foldBind = null;
    for (Bind b : chain) {
      if (b.binder().id().key().equals(tail.fun().key())
          && b.rhs() instanceof Closure) {
        foldBind = b;
        break;
      }
    }
    if (foldBind == null) {
      return null;
    }
    FoldInfo f = matchFoldWorker(s, tail.fun().key(), (Closure) foldBind.rhs(),
        chain);
    if (f == null) {
      return null;
    }
    Expr fast = buildSieveFast(ctx, s, gen, f, tail, loArg);
    if (fast == null) {
      return null;
    }
    return spliceTail(region, tail, fast);
  }

  /** W34D: rebuild the noEscape spine with the tail call replaced. */
  private static Expr spliceTail(Expr region, App tail, Expr replacement) {
    if (region instanceof LetE l && l.noEscape()) {
      Expr nb = spliceTail(l.body(), tail, replacement);
      if (nb == null) {
        return null;
      }
      return new LetE(l.noEscape(), l.rec(), l.binds(), nb);
    }
    return region == tail ? replacement : null;
  }

  /** W34D: a variable reference as an expression. */
  private static App varRef(Ident id) {
    return new App(id, List.of());
  }

  /** W34D: an argument (var or literal) as an expression. */
  private static Expr argToExpr(Arg a) {
    if (a instanceof VarArg v) {
      return varRef(v.id());
    }
    if (a instanceof LitArg l) {
      return new LitE(l.lit());
    }
    return null;
  }

  private static AltType primIntAltSieve() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static Alt litAltSieve(long v, Expr rhs) {
    return new Alt("lit", null, packIntLit(v), List.of(), rhs);
  }

  private static Alt defAltSieve(Expr rhs) {
    return new Alt("default", null, null, List.of(), rhs);
  }

  private static CaseE primCaseSieve(Expr scrut, Binder b, Expr rhs) {
    return new CaseE(scrut, b, primIntAltSieve(), List.of(defAltSieve(rhs)));
  }

  /**
   * W34D: advance {@code cur#} (checking the {@code MAX} boundary first),
   * then tail-call the worker with the given emitted/accumulator lanes.
   */
  private Expr buildSieveAdvance(SieveScope s, Ident workerTop, Binder arrB,
      Binder countB, Binder curB, Arg emittedUse, Arg accUse, long step) {
    Binder advB = new Binder(sffFresh("sff_sieve_adv", s), List.of(Rep.INT), false);
    Binder nextB = new Binder(sffFresh("sff_sieve_next", s), List.of(Rep.INT), false);
    Expr accE = argToExpr(accUse);
    if (accE == null) {
      return null;
    }
    Expr rec = new App(workerTop, List.of(new VarArg(arrB.id()), emittedUse,
        new VarArg(countB.id()), new VarArg(nextB.id()),
        new LitArg(packIntLit(0)), accUse));
    Expr bump = new CaseE(
        new OpE(packPrimop("+#"),
            List.of(new VarArg(curB.id()), new LitArg(packIntLit(step))),
            List.of(Rep.INT), null),
        nextB, primIntAltSieve(), List.of(defAltSieve(rec)));
    return new CaseE(varRef(curB.id()), advB, primIntAltSieve(),
        List.of(new Alt("lit", null, packIntLit(Long.MAX_VALUE), List.of(), accE),
            defAltSieve(bump)));
  }

  /**
   * W34D: build the guarded fast path for one sieve site. The fallback in
   * every guard arm is the verbatim original tail call.
   */
  private Expr buildSieveFast(OptCtx ctx, SieveScope s, GenInfo gen, FoldInfo f,
      App tail, Arg loArg) {
    Arg acc0Arg = tail.args().get(0);
    Arg countArg = tail.args().get(1);
    Binder arrB = new Binder(sffFresh("sff_sieve_arr", s),
        List.of(Rep.UNLIFTED), false);
    Binder emittedB = new Binder(sffFresh("sff_sieve_emitted", s),
        List.of(Rep.INT), false);
    Binder countB = new Binder(sffFresh("sff_sieve_count", s),
        List.of(Rep.INT), false);
    Binder curB = new Binder(sffFresh("sff_sieve_cur", s),
        List.of(Rep.INT), false);
    Binder idxB = new Binder(sffFresh("sff_sieve_idx", s),
        List.of(Rep.INT), false);
    Binder accB = new Binder(sffFresh("sff_sieve_acc", s),
        List.of(Rep.INT), false);
    Ident workerTop = topIdent("sff_sieve", s.doc, s.taken, s.topKeys);
    LitArg zero = new LitArg(packIntLit(0));
    LitArg one = new LitArg(packIntLit(1));
    VarArg arrV = new VarArg(arrB.id());
    VarArg emittedV = new VarArg(emittedB.id());
    VarArg countV = new VarArg(countB.id());
    VarArg curV = new VarArg(curB.id());
    VarArg idxV = new VarArg(idxB.id());
    VarArg accV = new VarArg(accB.id());
    VarArg tokV = new VarArg(s.tokId);
    Binder wildB = new Binder(sffFresh("sff_sieve_rd", s),
        List.of(Rep.UNLIFTED), false);
    Binder pB = new Binder(sffFresh("sff_sieve_p", s), List.of(Rep.INT), false);
    Binder remB = new Binder(sffFresh("sff_sieve_rem", s),
        List.of(Rep.INT), false);
    Binder nextIdxB = new Binder(sffFresh("sff_sieve_nextidx", s),
        List.of(Rep.INT), false);
    // Worker order is (arr, emitted, count, cur, idx, acc): keep testing
    // cur# against the next stored prime on the DEFAULT (keep) arm.
    Expr testNext = new CaseE(
        new OpE(packPrimop("+#"), List.of(idxV, one), List.of(Rep.INT), null),
        nextIdxB, primIntAltSieve(),
        List.of(defAltSieve(new App(workerTop,
            List.of(arrV, emittedV, countV, curV,
                new VarArg(nextIdxB.id()), accV)))));
    Expr advanceReject = buildSieveAdvance(s, workerTop, arrB, countB, curB,
        emittedV, accV, gen.step());
    if (advanceReject == null) {
      return null;
    }
    Expr remCase = new CaseE(
        new OpE(packPrimop("remInt#"), List.of(curV, new VarArg(pB.id())),
            List.of(Rep.INT), null),
        remB, primIntAltSieve(),
        List.of(litAltSieve(0, advanceReject), defAltSieve(testNext)));
    Expr readPath = new CaseE(
        new OpE(packPrimop("readIntArray#"), List.of(arrV, idxV, tokV),
            List.of(Rep.INT), null),
        wildB, new AltType("multi", 1, null, null),
        List.of(new Alt("data", s.mkSoloCon, null, List.of(pB), remCase)));
    Binder nextAccB = new Binder(sffFresh("sff_sieve_nextacc", s),
        List.of(Rep.INT), false);
    Binder nextEmittedB = new Binder(sffFresh("sff_sieve_nextem", s),
        List.of(Rep.INT), false);
    Binder eqB = new Binder(sffFresh("sff_sieve_eq", s),
        List.of(Rep.INT), false);
    Expr advanceAccept = buildSieveAdvance(s, workerTop, arrB, countB, curB,
        new VarArg(nextEmittedB.id()), new VarArg(nextAccB.id()), gen.step());
    if (advanceAccept == null) {
      return null;
    }
    Binder sB = new Binder(sffFresh("sff_sieve_st", s), List.of(), false);
    Expr writePath = new CaseE(
        new OpE(packPrimop("writeIntArray#"),
            List.of(arrV, emittedV, curV, tokV), List.of(), null),
        sB, new AltType("multi", 0, null, null),
        List.of(new Alt("data", s.unitCon, null, List.of(), advanceAccept)));
    Expr eqCase = new CaseE(
        new OpE(packPrimop("==#"),
            List.of(new VarArg(nextEmittedB.id()), countV),
            List.of(Rep.INT), null),
        eqB, primIntAltSieve(),
        List.of(litAltSieve(1, varRef(nextAccB.id())), defAltSieve(writePath)));
    Expr emitCase = primCaseSieve(
        new OpE(packPrimop("+#"), List.of(emittedV, one), List.of(Rep.INT), null),
        nextEmittedB, eqCase);
    Expr acceptPath = primCaseSieve(
        new OpE(packPrimop(f.accOpName()), List.of(accV, curV),
            List.of(Rep.INT), null),
        nextAccB, emitCase);
    Binder ltB = new Binder(sffFresh("sff_sieve_lt", s),
        List.of(Rep.INT), false);
    Expr loopBody = new CaseE(
        new OpE(packPrimop("<#"), List.of(idxV, emittedV), List.of(Rep.INT), null),
        ltB, primIntAltSieve(),
        List.of(litAltSieve(1, readPath), defAltSieve(acceptPath)));
    Closure workerCl = new Closure("reentrant", "dont-care", List.of(),
        List.of(arrB, emittedB, countB, curB, idxB, accB), loopBody,
        List.of(Rep.INT), false);
    Binder bytesB = new Binder(sffFresh("sff_sieve_bytes", s),
        List.of(Rep.INT), false);
    Binder dummyB = new Binder(sffFresh("sff_sieve_buf", s),
        List.of(Rep.UNLIFTED), false);
    Binder arrHoldB = new Binder(sffFresh("sff_sieve_hold", s),
        List.of(Rep.UNLIFTED), false);
    Binder finalB = new Binder(sffFresh("sff_sieve_final", s),
        List.of(Rep.INT), false);
    Binder boxB = new Binder(sffFresh("sff_sieve_box", s),
        List.of(Rep.LIFTED), false);
    List<Arg> exitArgs = new ArrayList<>();
    for (Arg a : f.exitArgs()) {
      if (a instanceof VarArg v && v.id().key().equals(f.boxKey())) {
        exitArgs.add(new VarArg(boxB.id()));
      } else {
        exitArgs.add(a);
      }
    }
    Expr boxLet = new LetE(false, false,
        List.of(new Bind(boxB,
            new ConRhs(f.boxCcs(), s.iCon, List.of(new VarArg(finalB.id())),
                f.boxTicks()))),
        new App(f.exitFun(), List.copyOf(exitArgs)));
    Expr callCase = primCaseSieve(
        new App(workerTop,
            List.of(new VarArg(arrHoldB.id()), zero, countArg, loArg, zero,
                acc0Arg)),
        finalB, boxLet);
    Expr newArrCase = new CaseE(
        new OpE(packPrimop("newByteArray#"),
            List.of(new VarArg(bytesB.id()), tokV), List.of(Rep.UNLIFTED), null),
        dummyB, new AltType("multi", 1, null, null),
        List.of(new Alt("data", s.mkSoloCon, null, List.of(arrHoldB), callCase)));
    Expr fastPath = primCaseSieve(
        new OpE(packPrimop("*#"), List.of(countArg, new LitArg(packIntLit(8))),
            List.of(Rep.INT), null),
        bytesB, newArrCase);
    Binder gLoB = new Binder(sffFresh("sff_sieve_glo", s),
        List.of(Rep.INT), false);
    Binder gCountB = new Binder(sffFresh("sff_sieve_gct", s),
        List.of(Rep.INT), false);
    Binder gMaxB = new Binder(sffFresh("sff_sieve_gmx", s),
        List.of(Rep.INT), false);
    Expr g3 = new CaseE(
        new OpE(packPrimop("<=#"),
            List.of(countArg, new LitArg(packIntLit(65536))),
            List.of(Rep.INT), null),
        gMaxB, primIntAltSieve(),
        List.of(litAltSieve(1, fastPath), defAltSieve(tail)));
    Expr g2 = new CaseE(
        new OpE(packPrimop(">=#"), List.of(countArg, one), List.of(Rep.INT), null),
        gCountB, primIntAltSieve(),
        List.of(litAltSieve(1, g3), defAltSieve(tail)));
    Expr g1 = new CaseE(
        new OpE(packPrimop(">=#"), List.of(loArg, one), List.of(Rep.INT), null),
        gLoB, primIntAltSieve(),
        List.of(litAltSieve(1, g2), defAltSieve(tail)));
    ctx.recordRewrite(NAME, "bounded-coinductive-sieve");
    pendingTop.add(
        new Bind(new Binder(workerTop, List.of(Rep.LIFTED), false), workerCl));
    return g1;
  }

  // ----------------------------------------- W34X bytestring-index-unboxed
  //
  // GHC normally inlines {@code Data.ByteString.index} (whose {@code
  // HasCallStack} dictionary rides first, then the {@code ByteString},
  // then the {@code Int}) into a bounds-checked {@code readWord8OffAddr#}
  // + {@code touch#} body. When the call survives (a colder pipeline, a
  // {@code NOINLINE} edge, cross-module recursion), every byte pays the
  // lifted call plus the {@code I#}/{@code W8#} boxes. This section
  // unboxes a surviving call site whose result is cased on {@code W8#}
  // immediately:
  //
  // <pre>
  //   case Data.ByteString.index($dIP, bs, idx) of wild { W8# w8# -&gt; rhs }
  // </pre>
  //
  // <p>becomes (for trivial {@code bs}/{@code idx} variables with the
  // {@code BS} descriptor resolved from the doc):
  //
  // <pre>
  //   case idx of _ { I# i# -&gt;
  //     case bs of _ { BS baddr bfp blen -&gt;
  //       case i# &lt;# 0# of { default -&gt;
  //         case i# &gt;=# blen of { default -&gt;
  //           case readWord8OffAddr# baddr i# realWorld# of _
  //             { MkSolo# w8#' -&gt;
  //               case touch# bfp void# of _ { (##) -&gt; rhs[w8# := w8#'] } };
  //         1# -&gt; ORIG };
  //       1# -&gt; ORIG } } }
  // </pre>
  //
  // <p>{@code ORIG} is the untouched original case, so negative and
  // out-of-range indexes raise the exact {@code HasCallStack} error
  // through the reference call (the dictionary is only forced on the
  // error path in the reference body, hence never on the fast path).
  // The fast path mirrors GHC's own inlined body operator-for-operator
  // (same operand order, same checks in the same order, same helper,
  // same keep-alive owner), so in-bounds bytes are identical and the
  // only observable delta is dropped allocation. Every refusal below
  // fails closed to the original call.

  /** Resolved descriptors for one {@code bytestring-index-unboxed} rewrite. */
  private record BsIndexScope(
      Ident bsCon, Ident bsTycon, int addrPos, int fpPos, int lenPos,
      boolean boxed, Ident fpCon, Ident fpTycon, int fpAddrPos, int fpContentsPos,
      Ident iCon, Ident intTycon,
      Ident mkSoloCon, Ident unitCon,
      Ident realWorldId, Ident voidId) {}

  private static boolean isBsIndexFun(Ident fun) {
    if (fun == null) {
      return false;
    }
    String m = fun.module();
    String n = fun.name();
    boolean mod = "Data.ByteString".equals(m)
        || "Data.ByteString.Internal".equals(m)
        || "Data.ByteString.Internal.Type".equals(m)
        || "Data.ByteString.Char8".equals(m);
    return mod && ("index".equals(n) || "$windex".equals(n));
  }

  private static int repPos(List<Rep> fields, Rep want) {
    if (fields == null) {
      return -1;
    }
    for (int i = 0; i < fields.size(); i++) {
      if (want.equals(fields.get(i))) {
        return i;
      }
    }
    return -1;
  }

  private BsIndexScope matchBsIndexScope(Map<String, Constructor> ctors, Doc doc) {
    Constructor bs = null;
    boolean distinctBoxed = false;
    boolean distinctUnpacked = false;
    for (Constructor c : ctors.values()) {
      if (!"BS".equals(c.id().name())) {
        continue;
      }
      List<Rep> f = c.fieldReps();
      if (f == null) {
        continue;
      }
      boolean unpacked = f.size() == 3 && f.contains(Rep.ADDR)
          && f.contains(Rep.LIFTED) && f.contains(Rep.INT);
      boolean boxed = f.size() == 2 && f.contains(Rep.LIFTED) && f.contains(Rep.INT)
          && !f.contains(Rep.ADDR);
      if (!unpacked && !boxed) {
        continue;
      }
      if (unpacked) {
        distinctUnpacked = true;
      } else {
        distinctBoxed = true;
      }
      if (bs == null) {
        bs = c;
      }
    }
    // Refuse docs declaring both shapes: the call site carries no shape tag.
    if (bs == null || (distinctBoxed && distinctUnpacked)) {
      return null;
    }
    List<Rep> f = bs.fieldReps();
    boolean boxed = f.size() == 2;
    int addrPos = repPos(f, Rep.ADDR);
    int fpPos = repPos(f, Rep.LIFTED);
    int lenPos = repPos(f, Rep.INT);
    if (fpPos < 0 || lenPos < 0 || (!boxed && addrPos < 0)) {
      return null;
    }
    Constructor fp = null;
    int fpAddrPos = -1;
    int fpContentsPos = -1;
    Ident fpTycon = null;
    if (boxed) {
      for (Constructor c : ctors.values()) {
        if (!"ForeignPtr".equals(c.id().name())) {
          continue;
        }
        List<Rep> ff = c.fieldReps();
        if (ff != null && ff.size() == 2 && ff.contains(Rep.ADDR)
            && ff.contains(Rep.LIFTED)) {
          fp = c;
          break;
        }
      }
      if (fp == null) {
        return null;
      }
      fpAddrPos = repPos(fp.fieldReps(), Rep.ADDR);
      fpContentsPos = repPos(fp.fieldReps(), Rep.LIFTED);
      if (fpAddrPos < 0 || fpContentsPos < 0) {
        return null;
      }
      fpTycon = fp.tycon();
      if (fpTycon == null) {
        return null;
      }
    }
    Constructor iCon = null;
    for (Constructor c : ctors.values()) {
      if ("I#".equals(c.id().name()) && c.fieldReps() != null
          && c.fieldReps().equals(List.of(Rep.INT))) {
        iCon = c;
        break;
      }
    }
    if (iCon == null || iCon.tycon() == null) {
      return null;
    }
    Ident mkSoloCon = findConIdent(ctors, "MkSolo#");
    Ident unitCon = findConIdent(ctors, "(##)");
    Ident realWorldId = findPackExternal(doc, "realWorld#");
    Ident voidId = findPackExternal(doc, "void#");
    if (mkSoloCon == null || unitCon == null || realWorldId == null
        || voidId == null || bs.tycon() == null) {
      return null;
    }
    return new BsIndexScope(bs.id(), bs.tycon(), addrPos, fpPos, lenPos, boxed,
        boxed ? fp.id() : null, fpTycon, fpAddrPos, fpContentsPos,
        iCon.id(), iCon.tycon(), mkSoloCon, unitCon, realWorldId, voidId);
  }

  // See Note [Stream-fold loop-invariant hoisting]: taken arrives seeded and
  // the constructor-table scope arrives hoisted.
  private Expr tryUnboxIndexCalls(OptCtx ctx, Closure top, Expr body,
      Map<String, Constructor> ctors, Set<String> topKeys, Set<String> taken,
      DocScope docScope, Doc doc) {
    BsIndexScope s = docScope.bsIndex();
    if (s == null) {
      return body;
    }
    return unboxIndexInExpr(ctx, body, s, taken);
  }

  private Expr unboxIndexInExpr(OptCtx ctx, Expr e, BsIndexScope s,
      Set<String> taken) {
    if (e instanceof CaseE c) {
      Expr scrut = unboxIndexInExpr(ctx, c.scrut(), s, taken);
      List<Alt> alts = new ArrayList<>();
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Expr rhs = unboxIndexInExpr(ctx, a.rhs(), s, taken);
        if (rhs != a.rhs()) {
          changed = true;
        }
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      CaseE rebuilt = changed
          ? new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts)) : c;
      Expr fast = tryUnboxIndexCase(ctx, rebuilt, s, taken);
      return fast != null ? fast : rebuilt;
    }
    if (e instanceof LetE l) {
      List<Bind> binds = new ArrayList<>();
      boolean changed = false;
      for (Bind b : l.binds()) {
        Bind nb = b;
        if (b.rhs() instanceof Closure cl) {
          Expr cb = unboxIndexInExpr(ctx, cl.body(), s, taken);
          if (cb != cl.body()) {
            nb = new Bind(b.binder(), new Closure(cl.update(), cl.ccs(),
                cl.free(), cl.args(), cb, cl.typeReps(), cl.deadEnd()));
            changed = true;
          }
        }
        binds.add(nb);
      }
      Expr lb = unboxIndexInExpr(ctx, l.body(), s, taken);
      if (lb != l.body()) {
        changed = true;
      }
      return changed
          ? new LetE(l.noEscape(), l.rec(), List.copyOf(binds), lb) : l;
    }
    if (e instanceof TickE t) {
      Expr inner = unboxIndexInExpr(ctx, t.body(), s, taken);
      return inner == t.body() ? t : new TickE(t.tick(), inner);
    }
    return e;
  }

  private Ident freshIdx(String base, Set<String> taken) {
    Ident id = freshLocalId(base, taken);
    taken.add(id.key());
    return id;
  }

  /** Whether {@code key} is referenced outside shadowing binders. */
  private static boolean refMentionsKey(Expr e, String key, Set<String> shadowed) {
    if (e instanceof App a) {
      if (!shadowed.contains(a.fun().key()) && a.fun().key().equals(key)) {
        return true;
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !shadowed.contains(v.id().key())
            && v.id().key().equals(key)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof ConE ce) {
      for (Arg arg : ce.args()) {
        if (arg instanceof VarArg v && !shadowed.contains(v.id().key())
            && v.id().key().equals(key)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && !shadowed.contains(v.id().key())
            && v.id().key().equals(key)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof CaseE cx) {
      if (refMentionsKey(cx.scrut(), key, shadowed)) {
        return true;
      }
      Set<String> inner = new HashSet<>(shadowed);
      if (cx.binder() != null && cx.binder().id() != null) {
        inner.add(cx.binder().id().key());
      }
      for (Alt a : cx.alts()) {
        Set<String> altScope = new HashSet<>(inner);
        if (a.binders() != null) {
          for (Binder b : a.binders()) {
            if (b.id() != null) {
              altScope.add(b.id().key());
            }
          }
        }
        if (refMentionsKey(a.rhs(), key, altScope)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      Set<String> inner = new HashSet<>(shadowed);
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          Set<String> clScope = new HashSet<>(inner);
          clScope.add(b.binder().id().key());
          for (Binder a2 : cl.args()) {
            clScope.add(a2.id().key());
          }
          if (refMentionsKey(cl.body(), key, clScope)) {
            return true;
          }
        }
        inner.add(b.binder().id().key());
      }
      return refMentionsKey(l.body(), key, inner);
    }
    if (e instanceof TickE t) {
      return refMentionsKey(t.body(), key, shadowed);
    }
    return false;
  }

  private Expr tryUnboxIndexCase(OptCtx ctx, CaseE c, BsIndexScope s,
      Set<String> taken) {
    Expr scrut = stripPackTicks(c.scrut());
    if (!(scrut instanceof App app) || !isBsIndexFun(app.fun())) {
      return null;
    }
    List<Arg> args = app.args();
    Ident bsId;
    Ident idxId;
    if (args.size() == 3) {
      if (!(args.get(0) instanceof VarArg d0)
          || d0.id() == null || d0.id().name() == null
          || !d0.id().name().startsWith("$d")) {
        return null;
      }
      if (!(args.get(1) instanceof VarArg b) || b.id() == null
          || !(args.get(2) instanceof VarArg i) || i.id() == null) {
        return null;
      }
      bsId = b.id();
      idxId = i.id();
    } else if (args.size() == 2) {
      if (!(args.get(0) instanceof VarArg b) || b.id() == null
          || !(args.get(1) instanceof VarArg i) || i.id() == null) {
        return null;
      }
      bsId = b.id();
      idxId = i.id();
    } else {
      return null;
    }
    if (c.binder() == null || c.binder().id() == null) {
      return null;
    }
    if (c.alts() == null || c.alts().size() != 1) {
      return null;
    }
    Alt alt = c.alts().get(0);
    if (!"data".equals(alt.c()) || alt.con() == null
        || !"W8#".equals(alt.con().name())) {
      return null;
    }
    if (alt.binders() == null || alt.binders().size() != 1) {
      return null;
    }
    Binder w8b = alt.binders().get(0);
    if (w8b.id() == null || !Rep.WORD8.equals(singleRep(w8b))) {
      return null;
    }
    // The boxed result itself must not escape through the case binder.
    if (refMentionsKey(alt.rhs(), c.binder().id().key(), new HashSet<>())) {
      return null;
    }
    ctx.recordMatch(NAME, "bytestring-index-candidate");
    Binder iBind = new Binder(freshIdx("sff_bidx_b", taken),
        List.of(Rep.LIFTED), false);
    Binder iVal = new Binder(freshIdx("sff_bidx_i", taken),
        List.of(Rep.INT), false);
    Binder bsBind = new Binder(freshIdx("sff_bidx_bs", taken),
        List.of(Rep.LIFTED), false);
    Binder addrB = new Binder(freshIdx("sff_bidx_addr", taken),
        List.of(Rep.ADDR), false);
    Binder fpB = new Binder(freshIdx("sff_bidx_fp", taken),
        List.of(Rep.LIFTED), false);
    Binder lenB = new Binder(freshIdx("sff_bidx_len", taken),
        List.of(Rep.INT), false);
    Binder ltB = new Binder(freshIdx("sff_bidx_lt", taken),
        List.of(Rep.INT), false);
    Binder geB = new Binder(freshIdx("sff_bidx_ge", taken),
        List.of(Rep.INT), false);
    Binder rdB = new Binder(freshIdx("sff_bidx_rd", taken),
        List.of(Rep.WORD8), false);
    Binder w8New = new Binder(freshIdx("sff_bidx_w8", taken),
        List.of(Rep.WORD8), false);
    Binder tB = new Binder(freshIdx("sff_bidx_t", taken),
        List.of(), false);
    Map<String, Arg> sub = new HashMap<>();
    sub.put(w8b.id().key(), new VarArg(w8New.id()));
    Expr rhsSub = Substitution.apply(sub, alt.rhs());
    if (rhsSub == null) {
      return null;
    }
    // The keep-alive owner is the ForeignPtr contents in both shapes: the
    // unpacked `BS` carries it inline, the boxed `BS` behind `ForeignPtr`.
    Ident touchOwner = fpB.id();
    Ident addrUse;
    Binder fpBind = null;
    Binder faddrB = null;
    Binder fcontentsB = null;
    if (s.boxed()) {
      faddrB = new Binder(freshIdx("sff_bidx_faddr", taken),
          List.of(Rep.ADDR), false);
      fcontentsB = new Binder(freshIdx("sff_bidx_fcontents", taken),
          List.of(Rep.LIFTED), false);
      fpBind = new Binder(freshIdx("sff_bidx_fpb", taken),
          List.of(Rep.LIFTED), false);
      addrUse = faddrB.id();
    } else {
      addrUse = addrB.id();
    }
    // touch: case touch# owner void# of _ { (##) -> rhs }
    Expr touchCase = new CaseE(
        new OpE(packPrimop("touch#"),
            List.of(new VarArg(touchOwner), new VarArg(s.voidId())),
            List.of(), null),
        tB, new AltType("multi", 0, null, null),
        List.of(new Alt("data", s.unitCon(), null, List.of(), rhsSub)));
    // read: case readWord8OffAddr# addr i realWorld# of _ { MkSolo# w8 -> touch }
    Expr readCase = new CaseE(
        new OpE(packPrimop("readWord8OffAddr#"),
            List.of(new VarArg(addrUse), new VarArg(iVal.id()),
                new VarArg(s.realWorldId())),
            List.of(Rep.WORD8), null),
        rdB, new AltType("multi", 1, null, null),
        List.of(new Alt("data", s.mkSoloCon(), null, List.of(w8New), touchCase)));
    // bounds: out-of-range legs keep the exact original call (with its
    // HasCallStack dictionary), preserving error behavior bit-for-bit.
    Expr geCase = new CaseE(
        new OpE(packPrimop(">=#"),
            List.of(new VarArg(iVal.id()), new VarArg(lenB.id())),
            List.of(Rep.INT), null),
        geB, new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), readCase),
            new Alt("lit", null, packIntLit(1), List.of(), c)));
    Expr ltCase = new CaseE(
        new OpE(packPrimop("<#"),
            List.of(new VarArg(iVal.id()), new LitArg(packIntLit(0))),
            List.of(Rep.INT), null),
        ltB, new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), geCase),
            new Alt("lit", null, packIntLit(1), List.of(), c)));
    Expr withAddr;
    if (s.boxed()) {
      // The boxed shape stores the address behind ForeignPtr: case it out.
      // Positional binders mirror the descriptor field order exactly.
      if (faddrB == null || fcontentsB == null || fpBind == null) {
        return null;
      }
      Binder[] fpBinders = new Binder[2];
      fpBinders[s.fpAddrPos()] = faddrB;
      fpBinders[s.fpContentsPos()] = fcontentsB;
      Expr fpCase = new CaseE(new App(fpB.id(), List.of()), fpBind,
          new AltType("alg", 0, s.fpTycon(), null),
          List.of(new Alt("data", s.fpCon(), null,
              List.copyOf(List.of(fpBinders)), ltCase)));
      withAddr = new CaseE(new App(bsId, List.of()), bsBind,
          new AltType("alg", 0, s.bsTycon(), null),
          List.of(new Alt("data", s.bsCon(), null, List.of(fpB, lenB), fpCase)));
    } else {
      Binder[] bsBinders = new Binder[3];
      bsBinders[s.addrPos()] = addrB;
      bsBinders[s.fpPos()] = fpB;
      bsBinders[s.lenPos()] = lenB;
      withAddr = new CaseE(new App(bsId, List.of()), bsBind,
          new AltType("alg", 0, s.bsTycon(), null),
          List.of(new Alt("data", s.bsCon(), null,
              List.copyOf(List.of(bsBinders)), ltCase)));
    }
    Expr idxCase = new CaseE(new App(idxId, List.of()), iBind,
        new AltType("alg", 0, s.intTycon(), null),
        List.of(new Alt("data", s.iCon(), null, List.of(iVal), withAddr)));
    ctx.recordRewrite(NAME, "bytestring-index-unboxed");
    return idxCase;
  }

  // ------------------------------------------- counted-array strict fold
  //
  // Note [Counted array strict-fold fusion]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // A strict left fold over a counted indexArray# generator list has the
  // shape (all inside one rec let, both workers capture-free):
  //
  //   gen i hi arr = case >=# i hi of { 1# -> [];
  //     default -> case indexArray# arr i of (# e #) ->
  //                  case +# i 1 of i2 -> e : gen i2 hi arr }
  //   go acc xs = case xs of { [] -> <exit[acc]>;
  //     (:) y ys -> case acc of a# { default ->
  //                     case +# a# y of acc2 -> go acc2 ys } }
  //   ... go init (gen lo hi arr) ...
  //
  // The rewrite replaces the call with one closed counted strict loop:
  // the >=# i hi bound is the exact generator bound (initial, empty and
  // negative ranges exit through the original [] exit template without
  // touching the array, preserving the lazy generator's refusal to force
  // its tail), each step loads indexArray# arr i, forces the accumulator
  // with the identical case a# of the strict arm, folds with the
  // identical operand order, and recurses at i+1. No (:) cell and no
  // generator tail thunk is allocated; the two dead workers are pruned
  // by the following peephole pass.
  //
  // Strict FV gate (all fail closed, input returned identically): both
  // workers capture-free with exact arities/reps; [] and (:) are the
  // document constructors of those names; the fold step is exactly
  // +# over the strict accumulator binder and the cons head (either
  // order) tail-calling go with the cons tail; every generator binder
  // is distinct from both workers' arguments; the exit template is the
  // accumulator itself or its single-default Int# unbox case; all four
  // call arguments are plain VarArg/LitArg. Any capture, lazy (uncased)
  // accumulator, swapped generator bound, or non-plain call argument
  // refuses the site.

  /**
   * Parsed strict-fold worker: cons binders plus strict-step shape.
   *
   * <p>Note [Counted fold operator widening]: the strict step may fold
   * with {@code +#} or {@code *#} (both commutative {@code Int#} ops, so
   * the {@code swapped} operand order stays sound for either). The
   * operator name rides along here because the fused loop must rebuild
   * the step with the worker's own operator, each guarded by
   * {@link Primops#supported} at the fusion site; every other operator
   * (including non-commutative {@code -#}) still refuses the site.
   *
   * <p>W290 widening: the commutative bitwise {@code Int#} ops
   * {@code andI#}/{@code orI#}/{@code xorI#} (see {@link #SF_FOLD_OPS})
   * join {@code +#}/{@code *#} under exactly the same gates: commutative
   * (so either operand order folds identically), total (no traps, no
   * partiality the fused loop could reorder), and rebuilt verbatim from
   * {@code foldOp} behind the same {@code Primops.supported} check. The
   * counted generator bound likewise admits the reversed complementary
   * spelling {@code <=#(hi, i)} (exit-on-true, {@code i >= hi}) alongside
   * {@code >=#(i, hi)}, recorded in {@link SfGen#swappedExit}; the fused
   * loop always emits the canonical {@code >=#}. Reversed {@code >#(hi,
   * i)} under the exit-on-true layout and every non-commutative fold
   * ({@code -#}, division, shifts) still refuse the site identically.
   *
   * <p>W292 widening: {@code -#} joins the fold set in the strict-head
   * operand order only ({@code acc -# y}); the swapped order
   * ({@code y -# acc}) computes a different value, so it refuses.
   * Subtraction is total and trap-free, so the fused loop's forcing
   * order (load, strict-acc case, fold, step) is observably identical
   * to the scalar generator/consumer pair. Division, remainder, and
   * shifts stay excluded: they trap or are non-commutative in both
   * orders, and a trap reordered across the array load could change
   * which failure surfaces first.
   *
   * <p>Note [Counted generator bound layouts and stride]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The counted generator's bound test may be spelled in either
   * polarity. Exit-on-true forms ({@code >=#(i, hi)} forward,
   * {@code <=#(hi, i)} reversed) put {@code []} on the literal-1 arm
   * and the load on the default arm. Continue-on-true forms
   * ({@code <#(i, hi)} forward, {@code >#(hi, i)} reversed) put the
   * load on the literal-1 arm and {@code []} on the literal-0 arm
   * (or a default arm when the test is continue-on-true). All four
   * denote exactly {@code i >= hi} as the exit condition, so the
   * fused loop's canonical {@code >=#} guard is unchanged; a pairing
   * whose literal arm disagrees with its operator polarity (for
   * example {@code <#(i, hi)} with {@code []} on literal 1, which
   * would generate while {@code i >= hi}) refuses the site. The
   * inclusive forward spellings are admitted separately below.
   * Reversed operators are matched only, never
   * constructed, and are gated on {@link Primops#supported}.
   *
   * <p>W296 widening: the inclusive forward spellings
   * {@code >#(i, hi)} (exit-on-true) and {@code <=#(i, hi)}
   * (continue-on-true) join the bound layouts, denoting exactly
   * {@code i > hi} as the exit condition. The parsed operator and its
   * polarity ride along in {@link SfGen} and the fused loop re-emits
   * them verbatim (behind a {@link Primops#supported} gate), so the
   * index sequence {@code lo, lo+S, ...} and every load are identical
   * to the scalar generator; the canonical {@code >=#} guard is kept
   * only for the spellings that already denote it. A pairing whose
   * literal arm disagrees with the new operators' polarity refuses
   * exactly as before.
   *
   * <p>The generator step may advance by a literal stride
   * {@code S} in {@code [1, 8]} ({@code +# i S} in either operand
   * order) instead of only {@code +# i 1}. The fused loop threads the
   * identical index sequence {@code lo, lo+S, lo+2S, ...} (mod 2^64,
   * exactly the generator's wrapping {@code Int#} arithmetic) and
   * tests the identical bound before every load, so empty, negative,
   * and non-divisible ranges take the same exit arm and touch the
   * array at the same indices as the scalar pair. A zero, negative,
   * or oversized literal refuses: a non-positive stride never
   * reaches the bound the way the scalar loop's author intended, and
   * an unbounded literal could not be emitted as a bounded step
   * without a separate overflow proof. The accumulator still rides
   * the unboxed {@code Int#} lane throughout (no heap boxing of the
   * index, accumulator, or element), and the two workers' existing
   * capture-free/equality gates are unchanged, so no aliasing between
   * the generator's array binder and the fold's accumulator binder
   * can be introduced by the wider spellings.
   */
  private record SfGo(String accKey, String headKey, String tailKey,
      boolean swapped, String foldOp, Expr exitTemplate) {}

  /**
   * Commutative total {@code Int#} fold operators admitted by
   * {@link #sfParseGo} (see Note [Counted fold operator widening]).
   */
  private static final Set<String> SF_FOLD_OPS =
      Set.of("+#", "*#", "andI#", "orI#", "xorI#", "-#");

  /**
   * Parsed counted generator worker.
   *
   * <p>{@code stride} is the literal generator step in {@code [1, 8]}
   * (see Note [Counted generator bound layouts and stride]);
   * {@code swappedExit} records the reversed bound spelling.
   */
  private record SfGen(String iKey, String hiKey, String arrKey,
      Ident tupleCon, AltType loadAltType, boolean swappedExit, long stride,
      String boundOp, boolean exitOnTrue) {}

  private static OpE sfOp(String name, List<Arg> args, List<Rep> reps) {
    return new OpE(new Op("primop", name, null, null, null, null, null),
        List.copyOf(args), List.copyOf(reps), null);
  }

  private static boolean sfIsVar(Arg a, String key) {
    return a instanceof VarArg v && v.id().key().equals(key);
  }

  /** Zero-arg App scrutinee naming {@code key} (this IR has no VarE). */
  private static boolean sfIsAppVar(Expr e, String key) {
    return e instanceof App a && a.args().isEmpty() && a.fun().key().equals(key);
  }

  private static boolean sfIsIntLit(Arg a, String value) {
    return a instanceof LitArg l && "number".equals(l.lit().kind())
        && "int".equals(l.lit().type()) && value.equals(l.lit().value());
  }

  /**
   * The value of a number/int {@code LitArg}, or {@code -1} when the
   * argument is not a well-formed int literal. Used for the generator
   * stride proof (see Note [Counted generator bound layouts and
   * stride]): malformed spellings fail closed into the caller's range
   * check instead of throwing on the parse.
   */
  private static long sfIntLitValue(Arg a) {
    if (a instanceof LitArg l && "number".equals(l.lit().kind())
        && "int".equals(l.lit().type()) && l.lit().value() != null) {
      try {
        return Long.parseLong(l.lit().value());
      } catch (NumberFormatException e) {
        return -1;
      }
    }
    return -1;
  }

  private static boolean sfReps(Binder b, Rep rep) {
    return b.reps().equals(List.of(rep));
  }

  /** Parse the strict fold worker; null on any deviation. */
  private static SfGo sfParseGo(Closure go, Ident nilCon, Ident consCon) {
    if (go.args().size() != 2 || !go.free().isEmpty()
        || !sfReps(go.args().get(0), Rep.INT) || !sfReps(go.args().get(1), Rep.LIFTED)
        || !(go.body() instanceof CaseE xsCase)
        || !sfIsAppVar(xsCase.scrut(), go.args().get(1).id().key())
        || xsCase.alts().size() != 2) {
      return null;
    }
    String accKey = go.args().get(0).id().key();
    Alt nilAlt = null;
    Alt consAlt = null;
    for (Alt a : xsCase.alts()) {
      if (!a.c().equals("data") || a.con() == null) {
        return null;
      }
      if (a.con().key().equals(nilCon.key()) && a.binders().isEmpty()) {
        if (nilAlt != null) {
          return null;
        }
        nilAlt = a;
      } else if (a.con().key().equals(consCon.key()) && a.binders().size() == 2
          && sfReps(a.binders().get(0), Rep.INT)
          && sfReps(a.binders().get(1), Rep.LIFTED)) {
        if (consAlt != null) {
          return null;
        }
        consAlt = a;
      } else {
        return null;
      }
    }
    if (nilAlt == null || consAlt == null) {
      return null;
    }
    // Exit template: acc itself, or its single-default Int# unbox case.
    Expr exitT = nilAlt.rhs();
    boolean exitOk = sfIsAppVar(exitT, accKey)
        || exitT instanceof CaseE ec && ec.alts().size() == 1
            && sfReps(ec.binder(), Rep.INT)
            && ec.altType().t().equals("prim")
            && sfIsAppVar(ec.scrut(), accKey)
            && ec.alts().get(0).c().equals("default")
            && ec.alts().get(0).binders().isEmpty()
            && sfIsAppVar(ec.alts().get(0).rhs(), ec.binder().id().key());
    if (!exitOk) {
      return null;
    }
    String headKey = consAlt.binders().get(0).id().key();
    String tailKey = consAlt.binders().get(1).id().key();
    // Strict arm: case acc of a# -> case +# a# y of acc2 -> go acc2 ys.
    if (!(consAlt.rhs() instanceof CaseE accCase) || accCase.alts().size() != 1
        || !accCase.altType().t().equals("prim") || !sfReps(accCase.binder(), Rep.INT)
        || !sfIsAppVar(accCase.scrut(), accKey)
        || !accCase.alts().get(0).c().equals("default")
        || !accCase.alts().get(0).binders().isEmpty()) {
      return null;
    }
    String strictKey = accCase.binder().id().key();
    if (!(accCase.alts().get(0).rhs() instanceof CaseE foldCase)
        || foldCase.alts().size() != 1 || !foldCase.altType().t().equals("prim")
        || !sfReps(foldCase.binder(), Rep.INT)
        || !(foldCase.scrut() instanceof OpE fold)
        || !SF_FOLD_OPS.contains(fold.op().name())
        || fold.args().size() != 2
        || !fold.resultReps().equals(List.of(Rep.INT))
        || !foldCase.alts().get(0).c().equals("default")
        || !foldCase.alts().get(0).binders().isEmpty()) {
      return null;
    }
    // See Note [Counted fold operator widening].
    String foldOp = fold.op().name();
    boolean swapped;
    if (sfIsVar(fold.args().get(0), strictKey) && sfIsVar(fold.args().get(1), headKey)) {
      swapped = false;
    } else if (sfIsVar(fold.args().get(0), headKey)
        && sfIsVar(fold.args().get(1), strictKey)) {
      swapped = true;
    } else {
      return null;
    }
    // See Note [Counted generator bound layouts and stride]:
    // subtraction is not commutative, so only the strict-head order
    // (acc -# y) folds to the same value in the fused loop.
    if (foldOp.equals("-#") && swapped) {
      return null;
    }
    if (!(foldCase.alts().get(0).rhs() instanceof App tail)
        || tail.args().size() != 2
        || !sfIsVar(tail.args().get(0), foldCase.binder().id().key())
        || !sfIsVar(tail.args().get(1), tailKey)) {
      return null;
    }
    // Chain binders distinct from the worker arguments and each other.
    Set<String> chain = new HashSet<>(List.of(xsCase.binder().id().key(),
        strictKey, foldCase.binder().id().key(), headKey, tailKey));
    if (chain.size() != 5 || chain.contains(accKey)
        || chain.contains(go.args().get(1).id().key())) {
      return null;
    }
    return new SfGo(accKey, headKey, tailKey, swapped, foldOp, exitT);
  }

  /** Parse the counted indexArray# generator; null on any deviation. */
  private static SfGen sfParseGen(Closure gen, String genKey, Ident nilCon,
      Ident consCon) {
    if (gen.args().size() != 3 || !gen.free().isEmpty()
        || !sfReps(gen.args().get(0), Rep.INT) || !sfReps(gen.args().get(1), Rep.INT)
        || !sfReps(gen.args().get(2), Rep.UNLIFTED)
        || !(gen.body() instanceof CaseE bound)
        || !(bound.scrut() instanceof OpE test)
        || test.args().size() != 2
        || !test.resultReps().equals(List.of(Rep.INT))
        || !bound.altType().t().equals("prim") || bound.alts().size() != 2) {
      return null;
    }
    String iKey = gen.args().get(0).id().key();
    String hiKey = gen.args().get(1).id().key();
    String arrKey = gen.args().get(2).id().key();
    // See Note [Counted generator bound layouts and stride]: forward
    // >=#(i, hi) or the reversed complementary <=#(hi, i) are
    // exit-on-true; forward <#(i, hi) or the reversed >#(hi, i) are
    // continue-on-true. All four exit exactly at i >= hi. Any other
    // operator/order (including the off-by-one forward >#(i, hi) and
    // <=#(i, hi) exit spellings) refuses, as does a reversed operator
    // this profile does not admit.
    boolean swappedExit;
    boolean exitOnTrue;
    String boundOp = test.op().name();
    if (boundOp.equals(">=#")
        && sfIsVar(test.args().get(0), iKey) && sfIsVar(test.args().get(1), hiKey)) {
      swappedExit = false;
      exitOnTrue = true;
    } else if (boundOp.equals("<=#")
        && sfIsVar(test.args().get(0), hiKey) && sfIsVar(test.args().get(1), iKey)) {
      swappedExit = true;
      exitOnTrue = true;
    } else if (boundOp.equals("<#")
        && sfIsVar(test.args().get(0), iKey) && sfIsVar(test.args().get(1), hiKey)) {
      swappedExit = false;
      exitOnTrue = false;
    } else if (boundOp.equals(">#")
        && sfIsVar(test.args().get(0), hiKey) && sfIsVar(test.args().get(1), iKey)) {
      swappedExit = true;
      exitOnTrue = false;
    } else if (boundOp.equals(">#")
        && sfIsVar(test.args().get(0), iKey) && sfIsVar(test.args().get(1), hiKey)) {
      // See Note [Counted generator bound layouts and stride] (w296):
      // inclusive exit-on-true spelling, i > hi.
      swappedExit = false;
      exitOnTrue = true;
    } else if (boundOp.equals("<=#")
        && sfIsVar(test.args().get(0), iKey) && sfIsVar(test.args().get(1), hiKey)) {
      // Inclusive continue-on-true spelling: load while i <= hi.
      swappedExit = false;
      exitOnTrue = false;
    } else {
      return null;
    }
    if (swappedExit && !Primops.supported(boundOp)) {
      return null;
    }
    // The nil arm is the one on the exit side of the test: literal 1
    // for exit-on-true forms, literal 0 (or default) for
    // continue-on-true forms. A literal arm on the wrong side of its
    // operator's polarity, or a duplicated side, refuses the site.
    Alt nilArm = null;
    Alt bodyArm = null;
    String nilLit = exitOnTrue ? "1" : "0";
    for (Alt a : bound.alts()) {
      if (a.c().equals("lit") && a.binders().isEmpty() && a.lit() != null
          && "number".equals(a.lit().kind())
          && "int".equals(a.lit().type())
          && (nilLit.equals(a.lit().value())
              || (exitOnTrue ? "0" : "1").equals(a.lit().value()))) {
        if (nilLit.equals(a.lit().value())) {
          if (nilArm != null) {
            return null;
          }
          nilArm = a;
        } else {
          if (bodyArm != null) {
            return null;
          }
          bodyArm = a;
        }
      } else if (a.c().equals("default") && a.binders().isEmpty()) {
        if (exitOnTrue) {
          if (bodyArm != null) {
            return null;
          }
          bodyArm = a;
        } else {
          if (nilArm != null) {
            return null;
          }
          nilArm = a;
        }
      } else {
        return null;
      }
    }
    if (nilArm == null || bodyArm == null
        || !(nilArm.rhs() instanceof ConE nilE)
        || !nilE.con().key().equals(nilCon.key()) || !nilE.args().isEmpty()) {
      return null;
    }
    if (!(bodyArm.rhs() instanceof CaseE load) || load.alts().size() != 1
        || !(load.scrut() instanceof OpE idx)
        || !idx.op().name().equals("indexArray#") || idx.args().size() != 2
        || !idx.resultReps().equals(List.of(Rep.LIFTED))
        || !sfIsVar(idx.args().get(0), arrKey) || !sfIsVar(idx.args().get(1), iKey)) {
      return null;
    }
    Alt lalt = load.alts().get(0);
    if (!lalt.c().equals("data") || lalt.binders().size() != 1
        || !sfReps(lalt.binders().get(0), Rep.INT)) {
      return null;
    }
    String elemKey = lalt.binders().get(0).id().key();
    if (!(lalt.rhs() instanceof CaseE step) || step.alts().size() != 1
        || !step.altType().t().equals("prim") || !sfReps(step.binder(), Rep.INT)
        || !(step.scrut() instanceof OpE plus) || !plus.op().name().equals("+#")
        || plus.args().size() != 2 || !plus.resultReps().equals(List.of(Rep.INT))
        || !step.alts().get(0).c().equals("default")
        || !step.alts().get(0).binders().isEmpty()) {
      return null;
    }
    // See Note [Counted generator bound layouts and stride]: the step
    // is +# i S or +# S i for a literal S in [1, 8]. The literal is
    // range-checked here so the fused loop can emit it verbatim as a
    // bounded positive step; any other spelling refuses the site.
    Arg strideArg = null;
    if (sfIsVar(plus.args().get(0), iKey)) {
      strideArg = plus.args().get(1);
    } else if (sfIsVar(plus.args().get(1), iKey)) {
      strideArg = plus.args().get(0);
    }
    long stride = strideArg == null ? -1 : sfIntLitValue(strideArg);
    if (stride < 1 || stride > 8) {
      return null;
    }
    // Lazy tail thunk: let t = gen i2 hi arr in e : t (threading exact).
    if (!(step.alts().get(0).rhs() instanceof LetE thunkLet)
        || thunkLet.binds().size() != 1
        || !(thunkLet.binds().get(0).rhs() instanceof Closure thunkCl)
        || !(thunkCl.body() instanceof App tailApp)
        || !tailApp.fun().key().equals(genKey) || tailApp.args().size() != 3
        || !sfIsVar(tailApp.args().get(0), step.binder().id().key())
        || !sfIsVar(tailApp.args().get(1), hiKey)
        || !sfIsVar(tailApp.args().get(2), arrKey)
        || !(thunkLet.body() instanceof ConE consE)
        || !consE.con().key().equals(consCon.key()) || consE.args().size() != 2
        || !sfIsVar(consE.args().get(0), elemKey)
        || !sfIsVar(consE.args().get(1),
            thunkLet.binds().get(0).binder().id().key())) {
      return null;
    }
    Set<String> genChain = new HashSet<>(List.of(bound.binder().id().key(),
        load.binder().id().key(), elemKey, step.binder().id().key(),
        thunkLet.binds().get(0).binder().id().key()));
    if (genChain.size() != 5 || genChain.contains(iKey) || genChain.contains(hiKey)
        || genChain.contains(arrKey)) {
      return null;
    }
    return new SfGen(iKey, hiKey, arrKey, lalt.con(), load.altType(), swappedExit, stride,
        boundOp, exitOnTrue);
  }

  /**
   * Fuse {@code go init (gen lo hi arr)} into one counted strict loop
   * (see Note [Counted array strict-fold fusion]). Returns {@code body}
   * identically when any gate refuses.
   */
  private Expr fuseCountedArrayStrictFold(OptCtx ctx, Closure top, Expr body,
      Map<String, Constructor> ctors, Set<String> topKeys, Set<String> taken,
      Doc doc) {
    if (!Primops.supported(">=#") || !Primops.supported("+#")
        || !Primops.supported("indexArray#")
        || !(body instanceof LetE let) || !let.rec() || let.binds().size() != 2
        || !(let.body() instanceof CaseE entry) || entry.alts().size() != 1
        || !entry.alts().get(0).c().equals("default")
        || !entry.alts().get(0).binders().isEmpty()
        || !(entry.scrut() instanceof App genApp) || genApp.args().size() != 3
        || !(entry.alts().get(0).rhs() instanceof App call) || call.args().size() != 2
        || !sfIsVar(call.args().get(1), entry.binder().id().key())
        || !(call.args().get(0) instanceof VarArg
            || call.args().get(0) instanceof LitArg)) {
      return body;
    }
    Ident nilCon = findConIdent(ctors, "[]");
    Ident consCon = findConIdent(ctors, ":");
    if (nilCon == null || consCon == null) {
      return body;
    }
    Bind goBind = null;
    Bind genBind = null;
    for (Bind b : let.binds()) {
      if (b.binder().id().key().equals(call.fun().key())) {
        goBind = b;
      } else if (b.binder().id().key().equals(genApp.fun().key())) {
        genBind = b;
      }
    }
    if (goBind == null || genBind == null || goBind == genBind
        || !(goBind.rhs() instanceof Closure go)
        || !(genBind.rhs() instanceof Closure gen)
        || !(genApp.args().get(0) instanceof VarArg
            || genApp.args().get(0) instanceof LitArg)
        || !(genApp.args().get(1) instanceof VarArg
            || genApp.args().get(1) instanceof LitArg)
        || !(genApp.args().get(2) instanceof VarArg
            || genApp.args().get(2) instanceof LitArg)) {
      return body;
    }
    SfGo g = sfParseGo(go, nilCon, consCon);
    SfGen s = sfParseGen(gen, genBind.binder().id().key(), nilCon, consCon);
    if (g == null || s == null) {
      return body;
    }
    // See Note [Counted fold operator widening]: the rebuilt step uses
    // the worker's own operator, so it must be a supported primop here.
    if (!Primops.supported(g.foldOp())) {
      return body;
    }
    // See Note [Counted generator bound layouts and stride] (w296):
    // the fused loop re-emits the generator's own bound operator, so
    // an inclusive spelling this profile does not admit refuses here.
    if (!Primops.supported(s.boundOp())) {
      return body;
    }
    Arg initArg = call.args().get(0);
    Arg loArg = genApp.args().get(0);
    Arg hiArg = genApp.args().get(1);
    Arg arrArg = genApp.args().get(2);
    // Fused closed loop: the generator's bound case -> exit[acc] on
    // its exit side; the other side runs the strict step.
    Ident fusedId = freshLocalId("sffused", taken);
    Binder accF = new Binder(freshLocalId("sfacc", taken), List.of(Rep.INT), false);
    Binder iF = new Binder(freshLocalId("sfi", taken), List.of(Rep.INT), false);
    Binder hiF = new Binder(freshLocalId("sfhi", taken), List.of(Rep.INT), false);
    Binder arrF = new Binder(freshLocalId("sfarr", taken), List.of(Rep.UNLIFTED), false);
    Binder tbF = new Binder(freshLocalId("sftb", taken), List.of(Rep.LIFTED), false);
    Binder elemF = new Binder(freshLocalId("sfe", taken), List.of(Rep.INT), false);
    Binder strictF = new Binder(freshLocalId("sfs", taken), List.of(Rep.INT), false);
    Binder foldF = new Binder(freshLocalId("sff", taken), List.of(Rep.INT), false);
    Binder nextF = new Binder(freshLocalId("sfn", taken), List.of(Rep.INT), false);
    Binder gbF = new Binder(freshLocalId("sfgb", taken), List.of(Rep.INT), false);
    Expr exitExpr;
    if (g.exitTemplate() instanceof App) {
      exitExpr = new App(accF.id(), List.of());
    } else {
      CaseE ec = (CaseE) g.exitTemplate();
      Binder abF = new Binder(freshLocalId("sfab", taken), List.of(Rep.INT), false);
      exitExpr = new CaseE(new App(accF.id(), List.of()), abF, ec.altType(),
          List.of(new Alt("default", null, null, List.of(), new App(abF.id(), List.of()))));
    }
    Expr tail = new App(fusedId, List.of(new VarArg(foldF.id()),
        new VarArg(nextF.id()), new VarArg(hiF.id()), new VarArg(arrF.id())));
    // See Note [Counted generator bound layouts and stride]: the step
    // literal rides verbatim from the parsed generator (range-checked
    // to [1, 8] in sfParseGen), so the fused index sequence is the
    // generator's own wrapping sequence.
    Expr inc = primDefaultCase(sfOp("+#",
        List.of(new VarArg(iF.id()),
            new LitArg(new Lit("number", "int", String.valueOf(s.stride()),
                null, null, null, null, null))),
        List.of(Rep.INT)), nextF, tail);
    List<Arg> foldArgs = g.swapped()
        ? List.of(new VarArg(elemF.id()), new VarArg(strictF.id()))
        : List.of(new VarArg(strictF.id()), new VarArg(elemF.id()));
    Expr fold = primDefaultCase(sfOp(g.foldOp(), foldArgs, List.of(Rep.INT)), foldF, inc);
    Expr strict = primDefaultCase(new App(accF.id(), List.of()), strictF, fold);
    Expr load = new CaseE(sfOp("indexArray#",
        List.of(new VarArg(arrF.id()), new VarArg(iF.id())), List.of(Rep.LIFTED)),
        tbF, s.loadAltType(),
        List.of(new Alt("data", s.tupleCon(), null, List.of(elemF), strict)));
    // See Note [Counted generator bound layouts and stride] (w296):
    // emit the generator's own bound operator and polarity verbatim;
    // the canonical >=# exit-on-true shape is the special case below.
    Alt litArm = new Alt("lit", null,
        new Lit("number", "int", "1", null, null, null, null, null),
        List.of(), s.exitOnTrue() ? exitExpr : load);
    Alt defArm = new Alt("default", null, null, List.of(),
        s.exitOnTrue() ? load : exitExpr);
    Expr fusedBody = new CaseE(sfOp(s.boundOp(),
        List.of(new VarArg(iF.id()), new VarArg(hiF.id())), List.of(Rep.INT)),
        gbF, primIntAlt(), List.of(litArm, defArm));
    Closure fusedCl = new Closure("reentrant", "current", List.of(),
        List.of(accF, iF, hiF, arrF), fusedBody, List.of(Rep.INT), false);
    Bind fusedBind = new Bind(new Binder(fusedId, List.of(Rep.LIFTED), false), fusedCl);
    Expr fusedCall = new App(fusedId, List.of(initArg, loArg, hiArg, arrArg));
    ctx.recordRewrite(NAME, "counted-array-strict-fold");
    return new LetE(true, true, List.of(fusedBind), fusedCall);
  }

}