// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.opt;

import ghcjvm.compiler.Jstg.Alt;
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
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.StringItem;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Json;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 28E: {@code [Char]} append/escape/builder sinking
 * ({@code "char-builder-sink"}).
 *
 * <p>Gate 1 findings (real {@code -O1 -fdicts-strict -fspec-constr
 * -flate-dmd-danal -funbox-small-strict-fields} {@code json-parse-render}
 * {@code Main.jstg.json} / {@code Jstg.Json.jstg.json}): the renderer
 * allocates millions of transient {@code (:)} / {@code Thunk} cells through
 * three structural shapes, all matched here by shape (never by benchmark
 * module or binder names):
 *
 * <ul>
 *   <li>Short ASCII static strings ( {@code ","}, {@code "["}, {@code "]"},
 *       {@code "{"}, {@code "}"}, {@code "\""}, {@code "null"},
 *       {@code "true"}, {@code "false"}, {@code "\\n"}, ... ) sit behind
 *       top-level {@code StringItem} bytes and reach the heap only through
 *       {@code unpackCString#} / {@code unpackAppendCString#} helper calls
 *       ({@code 17 + 18} sites in {@code Main}, {@code 21 + 37} in
 *       {@code Jstg.Json}).</li>
 *   <li>{@code [] ++ ys} / {@code xs ++ []} identity appends ({@code [] ++
 *       lvl29}, {@code sc2 ++ []}, ...).</li>
 *   <li>Left-nested {@code (xs ++ ys) ++ zs} through single-use lets, which
 *       copy {@code xs} twice per nesting level.</li>
 * </ul>
 *
 * <p>Rules (all fail-closed; every gate below refuses the site when it does
 * not hold):
 *
 * <ol>
 *   <li><b>{@code append-assoc}.</b> {@code let t = x ++ y in (... t ++ z ...)}
 *       with exactly one use of {@code t}, in first-argument position, no
 *       closure boundary and no shadowing of {@code x}/{@code y} on the path,
 *       rewrites to {@code let f = y ++ z in (... x ++ f ...)} with the dead
 *       {@code t} binding dropped. Denotationally identical on all inputs
 *       including {@code _|_}; forcing order ({@code x} spine, then
 *       {@code y}, then {@code z}) is unchanged.</li>
 *   <li><b>{@code append-nil-left}.</b> {@code [] ++ ys -> ys}.</li>
 *   <li><b>{@code append-nil-right}.</b> {@code xs ++ [] -> xs}.</li>
 *   <li><b>{@code unpack-cstring}.</b> {@code unpackCString# s} with
 *       {@code s} resolving to short printable-ASCII bytes ({@code len <= 16},
 *       no NUL, no bytes {@code >= 0x80}) unrolls to a direct {@code (:)} /
 *       {@code C#} chain ending in {@code []}. Laziness-equivalent: the tail
 *       is not forced until the last cons cell is demanded.</li>
 *   <li><b>{@code unpack-append}.</b> {@code unpackAppendCString# s rest}
 *       unrolls the same way with tail {@code rest}.</li>
 * </ol>
 *
 * <p>Function identity is structural: {@code ++} is an application whose
 * function is named {@code ++} and declared in {@code doc.externals()} with
 * arity 2 (likewise {@code unpackCString#}/1,
 * {@code unpackAppendCString#}/2, and the {@code []} value external with
 * arity 0); constructor shapes ({@code :} with 2 fields, {@code []} with 0,
 * {@code C#} with 1) are confirmed against {@code doc.constructors()}.
 * Builder identity is structural too: a builder is any top-level closure
 * applied (fully, to atomic arguments, with all-{@code LIFTED} parameters)
 * in head position of {@code ++}; no function or module name is ever
 * consulted.
 *
 * <ol>
 *   <li value="6"><b>{@code builder-sink}.</b> {@code let h = f(args) in
 *       (... h ++ t ...)} (single use, head position, no closure boundary,
 *       no shadowing on the path) and the top-level-thunk equivalent
 *       {@code hv ++ t} with {@code hv = f(args)} rewrite to
 *       {@code f_sink(args..., t)}, where the synthesized top-level
 *       {@code f_sink(params..., tail)} is {@code f}'s body with
 *       {@code ++ tail} pushed into every return position: self-calls become
 *       {@code f_sink} calls, {@code []} becomes {@code tail},
 *       {@code x:[]} becomes {@code x:tail}, nested appends
 *       re-associate, pure {@code (:)} cells thread the tail through, and a
 *       cold non-sinkable call floats over the tail
 *       ({@code let w = call in w ++ tail}); anything else (primops,
 *       literals, non-{@code :} constructors) refuses the site. The worker lands in
 *       the builder's group (marked recursive) and shares the builder's
 *       update/ccs/free/reps. Case-bound builder results
 *       ({@code case (f x) of w -> ... w ++ t ...}) are left alone: dropping
 *       the case would change what is forced, so that shape stays a
 *       follow-up.</li>
 *   <li value="7"><b>{@code builder-sink} unpack tails.</b> A builder return
 *       of {@code unpackCString# s} unrolls directly onto {@code tail} (See
 *       Note [Unpack-append fusion] for the non-static fusion and the
 *       name-precise guards), and
 *       {@code unpackAppendCString# s rest} unrolls its static prefix onto a
 *       fresh {@code w = rest ++ tail} thunk (or directly onto
 *       {@code tail} when {@code rest} is {@code []}). When the prefix is
 *       not a short printable-ASCII static, the tail still threads through:
 *       {@code unpackAppendCString# s rest ++ tail} becomes
 *       {@code let w = rest ++ tail in unpackAppendCString# s w}. Every
 *       variant is denotationally {@code R ++ tail} with the head cells
 *       demanded before {@code tail}, never after.</li>
 *   <li value="8"><b>{@code builder-sink} cross-builder.</b> A builder
 *       return of {@code g(gargs)} where {@code g} is another sinkable
 *       top-level builder (reentrant, all-{@code LIFTED} parameters, empty
 *       capture, exact arity) becomes {@code g_sink(gargs..., tail)}.
 *       Workers pre-register their {@code _sink} ident before pushing, so
 *       mutual recursion ({@code render}-like loops calling each other)
 *       sinks on both edges instead of refusing the cycle; a failed attempt
 *       rolls back every worker minted during it, so no dangling worker
 *       reference can survive.</li>
 *   <li value="9"><b>{@code builder-sink} deep-sink.</b> After pushing
 *       {@code tail} into a non-recursive {@code let} body, a nested
 *       {@code let w = v ++ tail in ...} whose {@code v} is bound in the
 *       same group to a single-use builder call {@code v = g(gargs)} (no
 *       self-reference, no other use, {@code tail} unshadowed on the path)
 *       rewrites the bind to {@code v = g_sink(gargs..., tail)} and inlines
 *       {@code w := v}. This turns one-copy-per-level compositions into
 *       zero-copy tail threading without changing forcing order: both the
 *       old thunk and the new one demand the builder spine before
 *       {@code tail}.</li>
 * </ol>
 *
 * <ol>
 *   <li value="10"><b>{@code builder-sink} through thunks.</b> The single-use
 *       search also descends into nested non-recursive
 *       {@code updatable}/{@code single-entry} thunk bodies: a use
 *       {@code h ++ t} inside {@code let w = h ++ t in ...} sinks exactly
 *       like a direct use (the worker replaces the append in {@code w}'s
 *       body and {@code w}'s {@code free} list is repaired). This composes
 *       with {@code cons-append}: a builder result flowing into a cons cell
 *       that is then appended sinks through the minted tail thunk with no
 *       copy. Evaluation order is unchanged (the updatable/single-entry
 *       thunk is entered at most once, and the worker demands the builder
 *       spine before the tail exactly like the original append).</li>
 *   <li value="11"><b>{@code take-eq-prefix}.</b> {@code case ($w...take ww
 *       s) of p -> case (eqString p needle) of {True -> A; False -> B}} with
 *       {@code needle} resolving through top-level statics (string items,
 *       {@code unpackCString#}, {@code unpackAppendCString#}, {@code (:)}
 *       chains of character literals) to ASCII bytes of length {@code k}
 *       ({@code 0 <= k <= 16}) and {@code ww} statically equal to
 *       {@code k} becomes an inline unrolled prefix match on {@code s}
 *       (nested {@code (:)} / {@code C#} cases with one {@code ord#} +
 *       literal-alt case per character), returning {@code A} after
 *       {@code k} matches and {@code B} on any mismatch or short spine.
 *       Zero {@code (:)} cells are allocated. When {@code ww} is statically
 *       below {@code k} the whole expression is constantly {@code B}.
 *       Guards (fail-closed): single-default-alt outer case, exact
 *       {@code True}/{@code False} inner alts, {@code p} and the inner
 *       binder unreferenced in {@code A}/{@code B}, statically terminating
 *       {@code ww}, fully static ASCII needle. When the needle or the
 *       length is dynamic (such as the benchmark's computed replacement
 *       text), the same shape instead calls the shared module-level
 *       recursive worker {@code cbs_eqTakePrefix} (an exact denotational
 *       match for {@code eqString ($wunsafeTake ww s) needle}, including
 *       its whole-list behavior for short lengths) and cases on the
 *       result. Guards: integer or variable length, variable list and
 *       needle, {@code p} absent from the call. A single-use {@code
 *       let t = $wunsafeTake ww xs in ... eqString t ys ...} (or the
 *       flipped {@code eqString ys t}) with no closure boundary and no
 *       shadowing on the path rewrites the single {@code eqString} call
 *       to the shared worker ({@code cbs_eqTakePrefixR} for the flipped
 *       order, which forces {@code ys} first exactly like {@code
 *       eqString}). The whole family is committed on (Wave 34M graduate).
 *       </li>
 *   <li value="12"><b>{@code elem-static}.</b> {@code elem dict x xs} with
 *       the standard character-equality dictionary, {@code x} a variable,
 *       and {@code xs} resolving through the same static chain to
 *       {@code k} ASCII bytes ({@code 0 <= k <= 16}) becomes an inline
 *       {@code C#} + {@code ord#} literal cascade returning
 *       {@code True}/{@code False} constructor values, with no list spine,
 *       dictionary dispatch, or per-element method call. Guards: the
 *       dictionary is the imported character-equality dictionary, the list
 *       is fully static ASCII, and the element is atomic.</li>
 * </ol>
 *
 * <p>All matching stays structural: no benchmark module, binder, or
 * function name is ever consulted (library shapes such as {@code ++},
 * {@code unpackCString#}, {@code eqString}, the list/boolean/character
 * constructors, and the character-equality dictionary are identified by
 * declaration-table shape, never by benchmark origin). New rewrites reuse
 * the existing {@code builder-sink} counters (thunk descent is a sub-step
 * of the enclosing site, counted once at that site); the prefix rules carry
 * their own {@code take-eq-prefix} / {@code elem-static} counters.
 *
 * <ol>
 *   <li value="13"><b>{@code span-strict}.</b> {@code case ($wspan p xs) of
 *       (# ys, zs #) -> rhs} where the suffix {@code zs} (the second binder)
 *       is syntactically strictly demanded on every non-raising path of
 *       {@code rhs} (immediate case scrutiny, case on the prefix with a
 *       demanding cons arm, or a helper call that immediately scrutinizes the
 *       argument) rewrites to {@code case (cbs_spanStrict p xs []) of
 *       (ys, zs) -> rhs}. The shared closed worker accumulates the prefix
 *       strictly with zero selector thunks. Shapes that return the pair
 *       without forcing the suffix (such as a bare {@code Right (ys, zs)}
 *       wrap) or that ignore the suffix (such as {@code fst} projections
 *       over infinite lists) are refused.</li>
 *   <li value="14"><b>{@code finite-acc-reverse}.</b> In a self-recursive
 *       function {@code f(..., acc)} with a provably finite accumulator
 *       (every call-site argument is {@code []}, a threaded formal, a
 *       cons-built spine, or a case-bound sub-spine), {@code let t =
 *       updatable (reverse acc) in body} (or the {@code reverse1 acc []}
 *       variant) rewrites to {@code case cbs_rev acc [] of t -> body},
 *       removing the heap thunk and the updatable {@code LetE} blocking
 *       {@code $jvmDirect} admission.</li>
 * </ol>
 *
 * <p>Note [B3 Opt Pass Throughput]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Throughput-only shapes: the sweep list and the merge/scratch
 * collections are pre-sized from their known bounds, the nil-scope walk
 * is fused to one pass, and the splice search shares the input lists on
 * its miss path. Every rewrite decision is unchanged.
 */
public final class CharBuilderSinkPass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "char-builder-sink";

  /*
   * Note [Static unroll widening]
   * ------------------------------
   * The static-unroll cap rises {@code 8 -> 16} bytes. Every consumer of
   * {@link #MAX_UNROLL} is length-generic: {@link #buildChain} mints one
   * interned {@code C#} head plus one {@code (:)} cell per byte (nested
   * lets for {@code n > 1}), {@link #buildPrefixMatch} and
   * {@link #buildElemTest} recurse once per needle/entry byte, and the
   * static resolvers ({@link #checkedBytes}, {@link #concatChecked},
   * {@code consChainBytes}) only measure the resolved length. No site
   * assumes a fixed width, so 9..16-byte statics (punctuation runs,
   * keywords, short format strings) now sink exactly like 8-byte ones,
   * while the printable-ASCII alphabet of {@link #validBytes}, the
   * {@link #MAX_STATIC_LINKS} builder cap, and the separate UTF-8 caps
   * are unchanged. Statics above 16 bytes still refuse fail-closed and
   * keep the {@code unpackCString#} call, so the widening is bounded by
   * the same cost model (one interned head per distinct character,
   * shared across sites) with no new allocation shape.
   */
  /** Longest static byte string unrolled into a cons chain. */
  private static final int MAX_UNROLL = 16;

  /**
   * Note [UTF-8 builder sink widening]
   * -----------------------------------
   * The {@code Utf8} unpack siblings ({@code unpackCStringUtf8#} /
   * {@code unpackAppendCStringUtf8#}) previously unrolled only when every
   * static byte was printable ASCII, because {@link #validBytes} rejects
   * bytes {@code >= 0x80} and a byte-at-a-time unroll would then mint
   * Latin-1 characters instead of the UTF-8 decoding the primop performs.
   * The widening below decodes the static bytes strictly (see
   * {@link #decodeUtf8Strict}) into Unicode code points and unrolls one
   * {@code C#} cell per code point, so a static {@code "héllo→"} prefix
   * sinks onto its tail with no unpack call and no spine copy. The
   * non-{@code Utf8} primops keep the byte-exact ASCII rule unchanged:
   * {@code unpackCString#} bytes denote characters only in the ASCII
   * range this pass already validates. Bounds stay fail-closed and
   * total: at most {@link #MAX_UTF8_BYTES} static bytes and
   * {@link #MAX_UTF8_CODEPOINTS} code points per site, and any malformed
   * sequence (truncation, stray continuation, overlong form, surrogate,
   * or value above U+10FFFF) refuses the site exactly like a non-static
   * argument does.
   */
  private static final int MAX_UTF8_BYTES = 32;
  private static final int MAX_UTF8_CODEPOINTS = 16;

  /**
   * Strictly decode static UTF-8 bytes into code points, or return
   * {@code null} fail-closed on any malformed input. Mirrors the
   * control-character bar of {@link #validBytes}: tab, LF and CR pass,
   * other code points below {@code 0x20} and {@code 0x7F} refuse.
   */
  private static int[] decodeUtf8Strict(byte[] bytes) {
    if (bytes == null || bytes.length == 0 || bytes.length > MAX_UTF8_BYTES) {
      return null;
    }
    int[] out = new int[MAX_UTF8_CODEPOINTS];
    int n = 0;
    int i = 0;
    while (i < bytes.length) {
      if (n >= MAX_UTF8_CODEPOINTS) {
        return null;
      }
      int b0 = bytes[i] & 0xFF;
      int cp;
      int len;
      if (b0 < 0x80) {
        cp = b0;
        len = 1;
      } else if (b0 >= 0xC2 && b0 <= 0xDF) {
        cp = b0 & 0x1F;
        len = 2;
      } else if (b0 >= 0xE0 && b0 <= 0xEF) {
        cp = b0 & 0x0F;
        len = 3;
      } else if (b0 >= 0xF0 && b0 <= 0xF4) {
        cp = b0 & 0x07;
        len = 4;
      } else {
        // 0x80..0xC1 (stray continuation / overlong lead) and 0xF5..0xFF.
        return null;
      }
      if (i + len > bytes.length) {
        return null;
      }
      for (int j = 1; j < len; j++) {
        int bx = bytes[i + j] & 0xFF;
        if (bx < 0x80 || bx > 0xBF) {
          return null;
        }
        cp = (cp << 6) | (bx & 0x3F);
      }
      // Overlong, surrogate and range checks per sequence length: the
      // minima below are the smallest value each length may encode, and
      // the lead-byte ranges above already exclude the C0/C1 overlongs.
      int min = switch (len) {
        case 2 -> 0x80;
        case 3 -> 0x800;
        case 4 -> 0x10000;
        default -> 0;
      };
      if (cp < min || cp > 0x10FFFF || (cp >= 0xD800 && cp <= 0xDFFF)) {
        return null;
      }
      if ((cp < 0x20 && cp != 0x09 && cp != 0x0A && cp != 0x0D) || cp == 0x7F) {
        return null;
      }
      out[n++] = cp;
      i += len;
    }
    return Arrays.copyOf(out, n);
  }

  /** {@link #buildChain} over decoded code points (see the widening note). */
  private Expr buildChainCodePoints(int[] codePoints, Arg tail) {
    if (!(tail instanceof VarArg tv)) {
      return null;
    }
    int n = codePoints.length;
    if (n == 0) {
      return new App(tv.id(), List.of());
    }
    if (consColon == null || conChar == null) {
      return null;
    }
    List<Arg> eff = new ArrayList<>(n);
    for (int cp : codePoints) {
      Ident cell = internCharLit(charLitOf(cp));
      if (cell == null) {
        return null;
      }
      eff.add(new VarArg(cell));
    }
    if (n == 1) {
      return new ConE(consColon, List.of(eff.get(0), new VarArg(tv.id())), List.of());
    }
    List<Ident> cells = new ArrayList<>(n);
    for (int i = 0; i < n; i++) {
      cells.add(freshLocal("cbs_c"));
    }
    Expr body = new App(cells.get(0), List.of());
    for (int i = 0; i < n; i++) {
      Arg next = (i == n - 1) ? new VarArg(tv.id()) : new VarArg(cells.get(i + 1));
      Bind cell = new Bind(new Binder(cells.get(i), List.of(Rep.LIFTED), false),
          new ConRhs("current", consColon, List.of(eff.get(i), next), List.of()));
      body = new LetE(false, false, List.of(cell), body);
    }
    return body;
  }

  private int freshSeq;
  private Set<String> taken;
  private Map<String, byte[]> strings;
  private Map<String, Constructor> ctors;
  private Map<String, External> exts;
  /**
   * First-wins name indexes over {@link #ctors}/{@link #tycons}, built
   * once per {@code applyOnce} (see Note [Scoped-set free-variable
   * walk] sibling shapes): {@code findCon}/{@code findTycon} were nine
   * linear scans over every constructor/tycon entry per document.
   * Iteration order matches the old scans, so first-match answers are
   * identical.
   */
  private Map<String, Ident> conByNameFields;
  private Map<String, Ident> tyconByName;
  private Ident consColon;
  private Ident consNilCon;
  private Ident conChar;
  private Ident nilValue;
  private boolean canUnroll;
  /** Nullary/leaf constructors and types for the prefix-match rules. */
  private Ident conTrue;
  private Ident conFalse;
  private Ident conCharU;
  private Ident conIntBox;
  private Ident tyChar;
  private Ident tyList;
  private Map<String, TyConEntry> tycons;
  /** Pre-pass snapshot of every top-level bind, by key. */
  private Map<String, Bind> topBinds;
  /** Pre-pass group index (into the rebuilt item list) per top-level key. */
  private Map<String, Integer> topGroupIdx;
  /** Rewritten top-level binds, filled as groups are processed. */
  private Map<String, Bind> rewrittenTop;
  /** Synthesized tail-specialized builders, by source builder key. */
  private Map<String, Ident> sinks;
  /** Keys of synthesized workers: never re-sink a sink. */
  private Set<String> sinkKeys;
  /** New binds appended to their source group after traversal. */
  private List<PendingSink> pendingSinks;
  /** Wave 34N: per-module interned static C# constructor bindings, by char value. */
  private final Map<String, Ident> internedCharIds = new LinkedHashMap<>();
  /** Wave 34N: newly minted interned C# binds, prepended to outItems. */
  private final List<Bind> internedCharBinds = new ArrayList<>();
  /** Dynamic prefix-match worker, minted once per module (see below). */
  private Ident eqTakeWorker;
  /** Flipped-argument prefix-match worker, minted once per module (see below). */
  private Ident eqTakeRWorker;
  /** Wave 34P: substring prefix-replace worker, minted once per module (see below). */
  private Ident prefixReplaceWorker;
  /** Wave 34P: eq-take worker the prefix-replace worker was minted for. */
  private Ident prefixReplaceEqFun;
  /** Wave 34P: drop worker applied by the prefix-replace worker. */
  private Ident prefixReplaceDropFun;
  /** Wave 34P: append function applied by the prefix-replace worker. */
  private Ident prefixReplaceAppendFun;
  /** Wave 34P: eq-take worker installed by the dynamic take-eq-prefix rewrite. */
  private Ident lastDynamicEqTakeFun;
  /** Monomorphic dropWhile-elem workers, keyed by predicate binding key. */
  private Map<String, Ident> dropWhileWorkers;
  /** Slice A: strict-suffix span worker, minted once per module (see below). */
  private Ident spanStrictWorker;
  /** Slice A: finite-accumulator reverse worker, minted once per module. */
  private Ident revWorker;
  /** Slice A: Bool tycon for the predicate-result case in cbs_spanStrict. */
  private Ident tyBool;
  /** Slice A: boxed pair constructor/tycon for cbs_spanStrict results. */
  private Ident pairCon;
  private Ident pairTycon;
  /** W28E S3B: strict {@code Either err ([Char],[Char])} span clones, by source key. */
  private Map<String, Ident> strictEitherSpanClones;
  /** W28E S3B: sources that failed strict-clone synthesis (do not retry). */
  private Set<String> strictCloneFailed;
  /** W28E S3B: sources with synthesis in flight (cycle guard). */
  private Set<String> strictCloneActive;
  /** W28E S3B: remaining single-use join beta-specializations this pass. */
  private int joinInlineBudget;
  /** Module-top-level worker binds appended as one trailing group. */
  private List<Bind> pendingTopWorkers;
  /** Owning document identity: synthesized top-level workers need global idents. */
  private String docModule;
  private String docUnit;
  /** Enclosing top-level bind (and its group) currently under traversal. */
  private String curGroupKey;
  private int curGroupIdx = -1;

  private record PendingSink(int groupIdx, Bind bind) {}

  @Override
  public String name() {
    return NAME;
  }

  @Override
  public Doc apply(OptCtx ctx, Doc doc) {
    Set<String> persistentSinks = new LinkedHashSet<>();
    int seqSeed = 0;
    long interBefore = ctx.statsFor(NAME).counters()
        .getOrDefault("rewrote/intercalate-map-sink", 0L);
    Doc cur = applyOnce(ctx, doc, persistentSinks, seqSeed);
    seqSeed = freshSeq;
    long interAfter = ctx.statsFor(NAME).counters()
        .getOrDefault("rewrote/intercalate-map-sink", 0L);
    if (interAfter > interBefore) {
      for (int round = 0; round < 3; round++) {
        long beforeAll = ctx.statsFor(NAME).rewrittenSites();
        Doc next = applyOnce(ctx, cur, persistentSinks, seqSeed);
        seqSeed = freshSeq;
        cur = next;
        if (ctx.statsFor(NAME).rewrittenSites() == beforeAll) {
          break;
        }
      }
    }
    return cur;
  }

  private Doc applyOnce(OptCtx ctx, Doc doc, Set<String> persistentSinks, int seqSeed) {
    docModule = doc.module();
    docUnit = doc.unit();
    tycons = doc.tycons() == null ? Map.of() : doc.tycons();
    freshSeq = seqSeed;
    ctors = doc.constructors() == null ? Map.of() : doc.constructors();
    exts = doc.externals() == null ? Map.of() : doc.externals();
    // Census pass over the item list only (no bodies): pre-sizes every
    // per-document map below so a large module pays no rehash growth.
    // See Note [Scoped-set free-variable walk] sibling shapes.
    int topBindCount = 0;
    int stringCount = 0;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        topBindCount += g.binds().size();
      } else if (item instanceof StringItem) {
        stringCount++;
      }
    }
    int takenCap = (int) Math.min(1L << 17,
        Math.max(64L, ((long) topBindCount + stringCount + ctors.size() + exts.size()) * 2L + 1));
    int topCap = (int) Math.min(1L << 17, Math.max(16L, (long) topBindCount * 2L + 1));
    taken = new LinkedHashSet<>(takenCap);
    // Static bytes are shared by reference, not cloned per item: every
    // consumer only reads them ({@code checkedBytes} clones on use,
    // {@code decodeUtf8Strict} reads), mirroring the {@code LitArg}
    // string path in {@code resolveBytes}.
    strings = new LinkedHashMap<>(Math.max(16, stringCount * 2 + 1));
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          taken.add(b.binder().id().key());
        }
      } else if (item instanceof StringItem s) {
        taken.add(s.binder().id().key());
        strings.put(s.binder().id().key(), s.bytes());
      }
    }
    // First-wins name indexes for findCon/findTycon (see field note):
    // one pass over the declaration tables replaces nine linear scans.
    conByNameFields = new LinkedHashMap<>((ctors.size() * 2) + 1);
    for (Constructor c : ctors.values()) {
      if (c.fieldReps() != null) {
        conByNameFields.putIfAbsent(c.id().name() + "\0" + c.fieldReps().size(), c.id());
      }
    }
    tyconByName = new LinkedHashMap<>((tycons.size() * 2) + 1);
    for (TyConEntry t : tycons.values()) {
      tyconByName.putIfAbsent(t.id().name(), t.id());
    }
    for (String k : ctors.keySet()) {
      taken.add(k);
    }
    for (String k : exts.keySet()) {
      taken.add(k);
    }
    topBinds = new LinkedHashMap<>(topCap);
    topGroupIdx = new LinkedHashMap<>(topCap);
    rewrittenTop = new LinkedHashMap<>(topCap);
    internedCharIds.clear();
    internedCharBinds.clear();
    sinks = new LinkedHashMap<>();
    sinkKeys = new LinkedHashSet<>(persistentSinks);
    pendingSinks = new ArrayList<>();
    eqTakeWorker = null;
    eqTakeRWorker = null;
    prefixReplaceWorker = null;
    prefixReplaceEqFun = null;
    prefixReplaceDropFun = null;
    prefixReplaceAppendFun = null;
    lastDynamicEqTakeFun = null;
    dropWhileWorkers = new LinkedHashMap<>();
    spanStrictWorker = null;
    revWorker = null;
    strictEitherSpanClones = new LinkedHashMap<>();
    strictCloneFailed = new LinkedHashSet<>();
    strictCloneActive = new LinkedHashSet<>();
    joinInlineBudget = 512;
    tyBool = findTycon("Bool");
    pairCon = findCon("(,)", 2);
    pairTycon = null;
    if (pairCon != null) {
      Constructor pc = ctors.get(pairCon.key());
      if (pc != null) {
        pairTycon = pc.tycon();
      }
    }
    pendingTopWorkers = new ArrayList<>();
    consColon = findCon(":", 2);
    consNilCon = findCon("[]", 0);
    conChar = findCon("C#", 1);
    conTrue = findCon("True", 0);
    conFalse = findCon("False", 0);
    conCharU = findCon("C#", 1);
    conIntBox = findCon("I#", 1);
    tyChar = findTycon("Char");
    tyList = findTycon("List");
    nilValue = findNilValue();
    canUnroll = consColon != null && consNilCon != null && conChar != null && nilValue != null;
    Set<String> nilVars = new LinkedHashSet<>();
    if (nilValue != null) {
      nilVars.add(nilValue.key());
    }
    // Cold scope indexing lives out of line so the hot entry stays small
    // enough to inline (see the C2 budget pins in
    // PerfOptCseSimplB3Check).
    indexTopLevel(doc, nilVars);
    // See Note [Identity-stable no-op passes] in JstgOpt: keep the input
    // group (and the document) identically when nothing fired, so the
    // pipeline skips the carry/verify bookkeeping walks. rewriteTopBind
    // returns the input bind identically on a no-fire bind, and every
    // structural site below (sink merge, worker append, char prepend)
    // only triggers on a real rewrite, so reference comparison is exact.
    /*
     * Note [Lazy group rebuild cse-simpl-b3]
     * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
     * The top-level walk used to allocate a fresh bind list per group even
     * when the rewrite came back identical, so a sink-free document paid
     * one backing array per group per compiler round. The walk now reuses
     * the input bind list until the first rewritten bind and copies only
     * then; reference comparison stays exact and every rewrite decision
     * is unchanged.
     */
    // Pre-sized sweep list; per-group bind lists are already lazy
    // prefix-copies (see Note [B3 Opt Pass Throughput]).
    List<Item> items = new ArrayList<>(doc.bindings().size());
    boolean changed = false;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        // See Note [Lazy group rebuild cse-simpl-b3].
        List<Bind> binds = null;
        boolean groupChanged = false;
        List<Bind> src = g.binds();
        for (int i = 0; i < src.size(); i++) {
          Bind b = src.get(i);
          Bind nb = rewriteTopBind(ctx, b, nilVars);
          if (nb != b && binds == null) {
            binds = new ArrayList<>(src.subList(0, i));
          }
          if (binds != null) {
            binds.add(nb);
          }
          groupChanged |= nb != b;
        }
        items.add(groupChanged ? new BindGroup(g.rec(), List.copyOf(binds)) : item);
        changed |= groupChanged;
      } else {
        items.add(item);
      }
    }
    if (!pendingSinks.isEmpty()) {
      // Cold merge lives out of line so the hot entry stays small enough
      // to inline (see the C2 budget pins in PerfOptCseSimplB3Check).
      changed = true;
      items = mergePendingSinks(items);
    }
    for (Bind w : pendingTopWorkers) {
      items.add(new BindGroup(true, List.of(w)));
    }
    if (!pendingTopWorkers.isEmpty()) {
      changed = true;
    }
    // Wave 34N: prepend newly interned C# binds as non-recursive groups so
    // every module-wide reference is in scope before all user BindGroups.
    if (!internedCharBinds.isEmpty()) {
      List<Item> withChars = new ArrayList<>(internedCharBinds.size() + items.size());
      for (Bind b : internedCharBinds) {
        withChars.add(new BindGroup(false, List.of(b)));
      }
      withChars.addAll(items);
      items = withChars;
      changed = true;
    }
    persistentSinks.addAll(sinkKeys);
    // See Note [Identity-stable no-op passes] in JstgOpt.
    if (!changed) {
      return doc;
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  /**
   * Cold pending-sink merge of {@link #applyOnce}: pure move, no decision
   * change. Buckets the sinks by group index once and answers every
   * mutual-recursion query from one use histogram per body (see Note
   * [Fused sink-use histogram cse-simpl-b3]).
   */
  private List<Item> mergePendingSinks(List<Item> items) {
    // See Note [Fused sink-use histogram cse-simpl-b3]: bucket the
    // pending sinks by group once instead of filtering all sinks per
    // document item.
    Map<Integer, List<PendingSink>> sinksByGroup = new LinkedHashMap<>();
    for (PendingSink p : pendingSinks) {
      sinksByGroup.computeIfAbsent(p.groupIdx(), k -> new ArrayList<>()).add(p);
    }
    // Pre-sized from the item/sink counts (see Note [B3 Opt Pass
    // Throughput]).
    List<Item> grown = new ArrayList<>(items.size());
    for (int itemIdx = 0; itemIdx < items.size(); itemIdx++) {
      Item item = items.get(itemIdx);
      if (item instanceof BindGroup g) {
        List<PendingSink> groupSinks =
            sinksByGroup.getOrDefault(itemIdx, List.of());
        Set<String> groupSinkKeys = new LinkedHashSet<>((groupSinks.size() * 2) + 1);
        for (PendingSink p : groupSinks) {
          groupSinkKeys.add(p.bind().binder().id().key());
        }
        if (groupSinks.isEmpty()) {
          grown.add(g);
        } else {
          List<Bind> merged = new ArrayList<>(g.binds());
          boolean rec = g.rec();
          List<Bind> standalone = new ArrayList<>(groupSinks.size());
          // See Note [Fused sink-use histogram cse-simpl-b3]: one use
          // histogram per body replaces the per-pair full scans.
          Map<String, Map<String, Integer>> hists =
              new LinkedHashMap<>(((g.binds().size() + groupSinks.size()) * 2) + 1);
          for (Bind gb : g.binds()) {
            hists.put(gb.binder().id().key(), histUsesOf(gb.rhs()));
          }
          for (PendingSink p : groupSinks) {
            hists.put(p.bind().binder().id().key(), histUsesOf(p.bind().rhs()));
          }
          for (PendingSink p : groupSinks) {
            String pk = p.bind().binder().id().key();
            boolean mutual = false;
            for (Bind gb : g.binds()) {
              if (gb.rhs() instanceof Closure
                  && hists.get(gb.binder().id().key()).getOrDefault(pk, 0) > 0) {
                mutual = true;
                break;
              }
            }
            if (!mutual && p.bind().rhs() instanceof Closure) {
              Map<String, Integer> ph = hists.get(pk);
              for (String sk : groupSinkKeys) {
                if (!sk.equals(pk) && ph.getOrDefault(sk, 0) > 0) {
                  mutual = true;
                  break;
                }
              }
            }
            if (!mutual) {
              for (PendingSink q : groupSinks) {
                String qk = q.bind().binder().id().key();
                if (!qk.equals(pk) && q.bind().rhs() instanceof Closure
                    && hists.get(qk).getOrDefault(pk, 0) > 0) {
                  mutual = true;
                  break;
                }
              }
            }
            if (mutual) {
              merged.add(p.bind());
              rec = true;
            } else {
              standalone.add(p.bind());
            }
          }
          grown.add(new BindGroup(rec, List.copyOf(merged)));
          for (Bind sb : standalone) {
            grown.add(new BindGroup(true, List.of(sb)));
          }
        }
      } else {
        grown.add(item);
      }
    }
    return grown;
  }

  /**
   * Cold scope indexing of {@link #applyOnce}: pure move, no decision
   * change.
   */
  private void indexTopLevel(Doc doc, Set<String> nilVars) {
    // One loop fills the taken set, interned strings, top-level shape maps,
    // nil vars, and interned char boxes together: the four walks above
    // visited the same bindings independently, and every accumulation is
    // order-independent (sets, maps, and per-key recursion).
    int groupIdx = 0;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          taken.add(b.binder().id().key());
          topBinds.put(b.binder().id().key(), b);
          topGroupIdx.put(b.binder().id().key(), groupIdx);
          collectTakenBinders(b.rhs());
          if (b.rhs() instanceof ConRhs c && isNilCon(c.con()) && c.args().isEmpty()) {
            nilVars.add(b.binder().id().key());
          }
          // Wave 34N: reuse prior-round (or user) top-level C# char boxes
          // so a multi-round apply() never mints duplicates for the same
          // character.
          if (conChar != null && b.rhs() instanceof ConRhs cr
              && cr.con().key().equals(conChar.key())
              && cr.args().size() == 1 && cr.args().get(0) instanceof LitArg la
              && la.lit() != null && "char".equals(la.lit().kind())) {
            internedCharIds.putIfAbsent(la.lit().value(), b.binder().id());
          }
        }
      } else if (item instanceof StringItem s) {
        taken.add(s.binder().id().key());
        strings.put(s.binder().id().key(), s.bytes().clone());
      }
      groupIdx++;
    }
  }

  /** Every binder key declared inside {@code rhs} (args, lets, cases). */
  private void collectTakenBinders(Rhs rhs) {
    if (rhs instanceof Closure c) {
      for (Binder a : c.args()) {
        taken.add(a.id().key());
      }
      collectTakenExpr(c.body());
    } else if (rhs instanceof ConRhs c) {
      for (Arg a : c.args()) {
        if (a instanceof VarArg v) {
          taken.add(v.id().key());
        }
      }
    }
  }

  private void collectTakenExpr(Expr e) {
    if (e instanceof CaseE c) {
      collectTakenExpr(c.scrut());
      taken.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          taken.add(b.id().key());
        }
        collectTakenExpr(a.rhs());
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        taken.add(b.binder().id().key());
        collectTakenBinders(b.rhs());
      }
      collectTakenExpr(l.body());
    } else if (e instanceof TickE t) {
      collectTakenExpr(t.body());
    }
  }

  private static Set<String> withoutBinders(Set<String> vars, List<Binder> binders) {
    if (vars.isEmpty() || binders.isEmpty()) {
      return vars;
    }
    Set<String> out = null;
    for (Binder b : binders) {
      String k = b.id().key();
      if (vars.contains(k)) {
        if (out == null) {
          out = new LinkedHashSet<>(vars);
        }
        out.remove(k);
      }
    }
    return out == null ? vars : out;
  }

  private Bind rewriteTopBind(OptCtx ctx, Bind b, Set<String> nilVars) {
    curGroupKey = b.binder().id().key();
    Integer gi = topGroupIdx.get(curGroupKey);
    curGroupIdx = gi == null ? -1 : gi;
    if (b.rhs() instanceof Closure c) {
      Set<String> scopeNil = withoutBinders(nilVars, c.args());
      Expr body = rewriteExpr(ctx, c.body(), scopeNil);
      Bind out;
      if (body != c.body()) {
        out = new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
            c.args(), body, c.typeReps(), c.deadEnd()));
      } else {
        out = b;
      }
      out = finishTopFun(ctx, out);
      rewrittenTop.put(b.binder().id().key(), out);
      return out;
    }
    rewrittenTop.put(b.binder().id().key(), b);
    return b;
  }

  private Bind rewriteBind(OptCtx ctx, Bind b, Set<String> nilVars) {
    if (b.rhs() instanceof Closure c) {
      Set<String> scopeNil = withoutBinders(nilVars, c.args());
      Expr body = rewriteExpr(ctx, c.body(), scopeNil);
      if (body != c.body()) {
        return new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
            c.args(), body, c.typeReps(), c.deadEnd()));
      }
    }
    return b;
  }

  private Expr rewriteExpr(OptCtx ctx, Expr e, Set<String> nilVars) {
    if (e instanceof CaseE c) {
      // Cold case arm lives out of line so the hot walker stays small
      // enough to inline (see the C2 budget pins in
      // PerfOptCseSimplB3Check).
      return rewriteCaseExpr(ctx, c, nilVars);
    }
    if (e instanceof LetE l) {
      // Cold let arm lives out of line for the same reason.
      return rewriteLetExpr(ctx, l, nilVars);
    }
    if (e instanceof TickE t) {
      Expr body = rewriteExpr(ctx, t.body(), nilVars);
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    if (e instanceof App a) {
      return tryAppRules(ctx, a, nilVars);
    }
    return e;
  }

  /**
   * Cold {@code CaseE} arm of {@link #rewriteExpr}: pure move, except the
   * alternative list is now materialized lazily (see Note [Lazy group
   * rebuild cse-simpl-b3]); every rewrite decision is unchanged.
   */
  private Expr rewriteCaseExpr(OptCtx ctx, CaseE c, Set<String> nilVars) {
    Expr scrut = rewriteExpr(ctx, c.scrut(), nilVars);
    Set<String> afterScrut = withoutBinders(nilVars, List.of(c.binder()));
    // See Note [Lazy group rebuild cse-simpl-b3].
    List<Alt> alts = null;
    boolean changed = scrut != c.scrut();
    List<Alt> src = c.alts();
    for (int i = 0; i < src.size(); i++) {
      Alt a = src.get(i);
      Set<String> altNil = withoutBinders(afterScrut, a.binders());
      Expr rhs = rewriteExpr(ctx, a.rhs(), altNil);
      if (rhs != a.rhs()) {
        changed = true;
        if (alts == null) {
          alts = new ArrayList<>(src.subList(0, i));
        }
      }
      if (alts != null) {
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
    }
    CaseE out = !changed ? c
        : new CaseE(scrut, c.binder(), c.altType(),
            alts == null ? c.alts() : List.copyOf(alts));
    Expr pre = tryTakeEqPrefix(ctx, out);
    if (pre != null) {
      return pre;
    }
    Expr assoc = tryCaseAssoc(ctx, out);
    if (assoc != null) {
      return assoc;
    }
    Expr sink = tryCaseSink(ctx, out);
    if (sink != null) {
      return sink;
    }
    Expr inter = tryIntercalateMapSink(ctx, out);
    if (inter != null) {
      return inter;
    }
    Expr span = trySpanStrict(ctx, out);
    if (span != null) {
      return span;
    }
    Expr eitherStrict = tryEitherPairSpanStrict(ctx, out);
    if (eitherStrict != null) {
      return eitherStrict;
    }
    return out;
  }

  /**
   * Cold {@code LetE} arm of {@link #rewriteExpr}: pure move, except the
   * bind list is now materialized lazily (see Note [Lazy group rebuild
   * cse-simpl-b3]); every rewrite decision is unchanged.
   */
  private Expr rewriteLetExpr(OptCtx ctx, LetE l, Set<String> nilVars) {
    // Fused single walk: the old pair visited the same binds twice (once
    // to hide the group keys, once to re-add the nil-shaped ones), and a
    // per-bind remove-then-maybe-add answers both identically (see Note
    // [B3 Opt Pass Throughput]).
    Set<String> inner = new LinkedHashSet<>(nilVars);
    for (Bind b : l.binds()) {
      inner.remove(b.binder().id().key());
      if (b.rhs() instanceof ConRhs cr && isNilCon(cr.con()) && cr.args().isEmpty()) {
        inner.add(b.binder().id().key());
      } else if (b.rhs() instanceof Closure cl && cl.args().isEmpty()
          && cl.body() instanceof App a && a.args().isEmpty()
          && nilValue != null && a.fun().key().equals(nilValue.key())) {
        inner.add(b.binder().id().key());
      }
    }
    // See Note [Lazy group rebuild cse-simpl-b3].
    List<Bind> binds = null;
    boolean changed = false;
    List<Bind> src = l.binds();
    for (int i = 0; i < src.size(); i++) {
      Bind b = src.get(i);
      Bind nb = rewriteBind(ctx, b, l.rec() ? inner : nilVars);
      if (nb != b) {
        changed = true;
        if (binds == null) {
          binds = new ArrayList<>(src.subList(0, i));
        }
      }
      if (binds != null) {
        binds.add(nb);
      }
    }
    // W28E S3B: forward nil-valued rewritten binds (e.g. a thunk whose
    // body simplified to `[]`) into the body's nil set, so `xs ++ nil`
    // fires `append-nil-right` transitively. Denotationally `xs ++ []`
    // is identical to `xs` on every `[a]` value, so this only widens the
    // existing rule to provable aliases. Scope-correct: only let-bound
    // keys of this group are added, and nested shadowing is still
    // honored by the existing `withoutBinders` machinery downstream.
    // On the no-change path `binds` is null, so the fixpoint observes
    // the input binds, exactly as before.
    List<Bind> fixed = binds == null ? l.binds() : binds;
    Set<String> bodyNil = new LinkedHashSet<>(inner);
    boolean grew = true;
    while (grew) {
      grew = false;
      for (Bind b : fixed) {
        String k = b.binder().id().key();
        if (!bodyNil.contains(k) && isNilRhs(b.rhs(), bodyNil)) {
          bodyNil.add(k);
          grew = true;
        }
      }
    }
    Expr body = rewriteExpr(ctx, l.body(), bodyNil);
    if (body != l.body()) {
      changed = true;
    }
    LetE rebuilt = changed
        ? new LetE(l.noEscape(), l.rec(),
            binds == null ? l.binds() : List.copyOf(binds), body)
        : l;
    Expr assoc = tryAssocLet(ctx, rebuilt);
    if (assoc != null) {
      return assoc;
    }
    Expr consAppend = tryConsAppendLet(ctx, rebuilt);
    if (consAppend != null) {
      return consAppend;
    }
    Expr sink = trySinkLet(ctx, rebuilt, nilVars);
    if (sink != null) {
      return sink;
    }
    Expr inline = tryLocalInline(ctx, rebuilt, nilVars);
    if (inline != null) {
      return inline;
    }
    Expr takeEq = tryTakeEqPrefixLet(ctx, rebuilt, nilVars);
    if (takeEq != null) {
      return takeEq;
    }
    Expr prefixLift = tryPrefixReplaceLift(ctx, rebuilt);
    if (prefixLift != null) {
      return prefixLift;
    }
    return rebuilt;
  }

  // ------------------------------------------------------------ rule: assoc
  private Expr tryAssocLet(OptCtx ctx, LetE l) {
    if (l.rec() || l.noEscape()) {
      return null;
    }
    for (Bind t : l.binds()) {
      Expr r = tryAssocOne(ctx, l, t);
      if (r != null) {
        return r;
      }
    }
    return null;
  }

  private Expr tryAssocOne(OptCtx ctx, LetE l, Bind t) {
    if (!(t.rhs() instanceof Closure tc) || !tc.args().isEmpty()) {
      return null;
    }
    if (!(tc.body() instanceof App plus) || !isAppendFun(plus) || plus.args().size() != 2) {
      return null;
    }
    if (!(plus.args().get(0) instanceof VarArg xa)
        || !(plus.args().get(1) instanceof VarArg ya)) {
      return null;
    }
    String tk = t.binder().id().key();
    String xk = xa.id().key();
    String yk = ya.id().key();
    if (tk.equals(xk) || tk.equals(yk)) {
      return null;
    }
    for (Bind s : l.binds()) {
      if (s == t) {
        continue;
      }
      String sk = s.binder().id().key();
      if (sk.equals(xk) || sk.equals(yk)) {
        return null;
      }
      if (countUses(s.rhs(), tk) != 0) {
        return null;
      }
    }
    if (countUses(tc.body(), tk) != 0) {
      return null;
    }
    ctx.recordMatch(NAME, "append-assoc");
    if (countUses(l.body(), tk) != 1) {
      return null;
    }
    UseSite use = findUse(l.body(), tk);
    if (use == null || use.inClosure() || use.binders().contains(tk)) {
      return null;
    }
    if (!(use.node() instanceof App ua) || !isAppendFun(ua) || ua.args().size() != 2) {
      return null;
    }
    if (!ua.fun().key().equals(plus.fun().key())) {
      return null;
    }
    if (!(ua.args().get(0) instanceof VarArg ut)
        || !ut.id().key().equals(tk)
        || !(ua.args().get(1) instanceof VarArg za)) {
      return null;
    }
    if (use.binders().contains(xk) || use.binders().contains(yk)) {
      return null;
    }
    Ident y = ya.id();
    Ident z = za.id();
    Ident f = freshLocal("cbs_append");
    Closure fCl = new Closure(tc.update(), tc.ccs(), captureFor(List.of(y, z)), List.of(),
        new App(plus.fun(), List.of(new VarArg(y), new VarArg(z))),
        tc.typeReps(), tc.deadEnd());
    Expr inner = new App(plus.fun(),
        List.of(new VarArg(xa.id()), new VarArg(f)));
    Expr wrapped = new LetE(false, false,
        List.of(new Bind(new Binder(f, List.of(Rep.LIFTED), false), fCl)), inner);
    Expr body = replaceAt(l.body(), use.path(), wrapped, tk);
    if (body == null) {
      return null;
    }
    List<Bind> binds = new ArrayList<>();
    for (Bind b : l.binds()) {
      if (b != t) {
        binds.add(b);
      }
    }
    ctx.recordRewrite(NAME, "append-assoc");
    if (binds.isEmpty()) {
      return body;
    }
    return new LetE(l.noEscape(), false, List.copyOf(binds), body);
  }

  // --------------------------------------- rule: assoc (CaseE form, W28E)
  //
  // <p>{@code case (x ++ r) of w { _DEFAULT -> w ++ z }} with a single
  // binderless default alternative, where {@code w} occurs only as the left
  // argument of the body's append, rewrites to {@code let f = r ++ z in
  // x ++ f} with the dead case binding dropped. Denotationally and
  // operationally identical to the {@link #tryAssocOne let form} (and to
  // lazy Haskell evaluation) on all inputs including {@code _|_}: forcing
  // order ({@code x} spine, then {@code r}, then {@code z}) is unchanged,
  // and the strict case only ever demanded {@code x ++ r} to WHNF, which
  // the outer {@code ++} re-demands identically.
  private Expr tryCaseAssoc(OptCtx ctx, CaseE c) {
    if (!(c.scrut() instanceof App s) || !isAppendFun(s) || s.args().size() != 2) {
      return null;
    }
    if (!(s.args().get(0) instanceof VarArg xa) || !(s.args().get(1) instanceof VarArg ya)) {
      return null;
    }
    if (c.alts().size() != 1) {
      return null;
    }
    Alt a = c.alts().get(0);
    if (!"default".equals(a.c()) || !a.binders().isEmpty() || a.lit() != null
        || a.con() != null) {
      return null;
    }
    if (!(a.rhs() instanceof App b) || !isAppendFun(b) || b.args().size() != 2) {
      return null;
    }
    if (!b.fun().key().equals(s.fun().key())) {
      return null;
    }
    if (!(b.args().get(0) instanceof VarArg wa)
        || !wa.id().key().equals(c.binder().id().key())) {
      return null;
    }
    if (!(b.args().get(1) instanceof VarArg za)) {
      return null;
    }
    String wk = c.binder().id().key();
    if (za.id().key().equals(wk)) {
      return null;
    }
    ctx.recordMatch(NAME, "append-assoc");
    Ident f = freshLocal("cbs_append");
    Closure fCl = new Closure("single-entry", "current",
        captureFor(List.of(ya.id(), za.id())), List.of(),
        new App(s.fun(), List.of(new VarArg(ya.id()), new VarArg(za.id()))),
        List.of(Rep.LIFTED), false);
    Expr inner = new App(s.fun(),
        List.of(new VarArg(xa.id()), new VarArg(f)));
    ctx.recordRewrite(NAME, "append-assoc");
    return new LetE(false, false,
        List.of(new Bind(new Binder(f, List.of(Rep.LIFTED), false), fCl)), inner);
  }

  // --------------------------------- rule: builder-sink (CaseE form, W28E)
  //
  // <p>{@code case (f args) of w { _DEFAULT -> w ++ tail }} with a single
  // binderless default alternative, where {@code w} occurs only as the left
  // argument of the body's append, rewrites to {@code f_sink(args...,
  // tail)}. The case already forces {@code f args} to WHNF and {@code ++}
  // immediately forces its left argument the same way, so pushing
  // {@code tail} into the builder (exactly like {@link #trySinkOne}) is
  // strictness-identical. Refuses fail-closed when {@code f} is not a
  // sinkable builder.
  private Expr tryCaseSink(OptCtx ctx, CaseE c) {
    if (!(c.scrut() instanceof App call)) {
      return null;
    }
    if (c.alts().size() != 1) {
      return null;
    }
    Alt a = c.alts().get(0);
    if (!"default".equals(a.c()) || !a.binders().isEmpty() || a.lit() != null
        || a.con() != null) {
      return null;
    }
    if (!(a.rhs() instanceof App b) || !isAppendFun(b) || b.args().size() != 2) {
      return null;
    }
    if (!(b.args().get(0) instanceof VarArg wa)
        || !wa.id().key().equals(c.binder().id().key())) {
      return null;
    }
    if (!(b.args().get(1) instanceof VarArg ta)) {
      return null;
    }
    if (ta.id().key().equals(c.binder().id().key())) {
      return null;
    }
    ctx.recordMatch(NAME, "builder-sink");
    Ident sink = ensureSink(call, b.fun());
    if (sink == null) {
      return null;
    }
    List<Arg> nargs = new ArrayList<>(call.args());
    nargs.add(new VarArg(ta.id()));
    ctx.recordRewrite(NAME, "builder-sink");
    return new App(sink, List.copyOf(nargs));
  }

  // ---------------------------------- rule: intercalate-map-sink (W28E P8)
  //
  // <p>Fuses {@code [c] ++ intercalate [sep] (map elemFn xs) ++ [c']} and the
  // in-module one-argument list-mapper equivalent: a {@code Case} over a
  // produced list whose nil arm returns a static tail, whose singleton arm
  // appends the head element to that tail, and whose cons-cons arm appends
  // the head to a separator-then-recurse combination built from a
  // {@code commas}-shaped two-argument join. The rewrite cases directly on
  // the input list and recurses through a fresh top-level
  // {@code cbs_intercalate} worker, dropping the intermediate mapped list,
  // the per-level separator thunks, and the quadratic append nesting. Every
  // match step is fail-closed; denotation and forcing order are unchanged
  // (see the per-step notes below).
  private static final int PROD_MAP = 1;
  private static final int PROD_LISTMAP = 2;

  /** Classified list producer behind an intercalation site scrutinee. */
  private record ProdInfo(int form, Ident xs, Ident elemFn, Ident prodFn) {}

  /** Matched nil/singleton/cons-cons arms of an intercalation site. */
  private record AltInfo(Ident endTail, Ident appendFun, String xKey, String ds1Key,
      String ipvKey, String ipv1Key, Expr multiArm) {}

  /** A flattened non-recursive let nest: binds by key plus final body. */
  private record Nest(Map<String, Bind> byKey, Expr body) {}

  /** A cons-chain spine: materializable heads plus the tail thunk key. */
  private record ChainTail(List<Arg> heads, String tailKey) {}

  /** A separator plus the case-cascade body behind its tail thunk. */
  private record SepInfo(List<Arg> heads, Expr recBody) {}

  private Nest flattenNest(Expr e) {
    Map<String, Bind> byKey = new LinkedHashMap<>();
    Expr cur = e;
    int levels = 0;
    while (cur instanceof LetE nl) {
      if (nl.rec() || nl.noEscape()) {
        return null;
      }
      if (++levels > 2 * MAX_STATIC_LINKS + 2) {
        return null;
      }
      for (Bind b : nl.binds()) {
        if (byKey.put(b.binder().id().key(), b) != null) {
          return null;
        }
      }
      cur = nl.body();
    }
    return new Nest(byKey, cur);
  }

  /** A one-argument element function: top-level closure or external. */
  private boolean isElemFn(Ident f) {
    Bind fb = topBinds.get(f.key());
    if (fb != null && fb.rhs() instanceof Closure cl && cl.args().size() == 1
        && cl.args().get(0).reps().equals(List.of(Rep.LIFTED))) {
      return true;
    }
    External e = exts.get(f.key());
    return e != null && e.arity() == 1;
  }

  /**
   * Classify the scrutinee of a candidate intercalation site: either
   * {@code map elemFn xs} (by name and home module, applied to two atomic
   * arguments) or a one-argument in-module list producer applied to the
   * element list. Returns {@code null} fail-closed on any other shape.
   */
  private ProdInfo matchListProd(Expr scrut) {
    if (!(scrut instanceof App p)) {
      return null;
    }
    if (p.args().size() == 2 && p.args().get(0) instanceof VarArg f
        && p.args().get(1) instanceof VarArg xs && "map".equals(p.fun().name())
        && ("GHC.Internal.Base".equals(p.fun().module())
            || "GHC.Base".equals(p.fun().module()))) {
      External me = exts.get(p.fun().key());
      if (me != null && me.arity() != 2) {
        return null;
      }
      if (!isElemFn(f.id())) {
        return null;
      }
      return new ProdInfo(PROD_MAP, xs.id(), f.id(), null);
    }
    if (p.args().size() == 1 && p.args().get(0) instanceof VarArg xs1) {
      if (exts.containsKey(p.fun().key()) || !topBinds.containsKey(p.fun().key())) {
        return null;
      }
      Bind fb = currentTop(p.fun().key());
      if (fb == null || !(fb.rhs() instanceof Closure cl) || cl.args().size() != 1
          || !"reentrant".equals(cl.update()) || !cl.free().isEmpty()
          || !cl.args().get(0).reps().equals(List.of(Rep.LIFTED))) {
        return null;
      }
      return new ProdInfo(PROD_LISTMAP, xs1.id(), null, p.fun());
    }
    return null;
  }

  /**
   * Match the two arms of an intercalation site: a nil arm returning the
   * static tail, a singleton arm appending the head to that tail, and a
   * cons-cons arm over the mapped tail. Verifies the case binders are
   * unused and the head/tail variables occur exactly where the pattern
   * consumes them, so dropping the scrutinee and binders is sound.
   */
  private AltInfo matchIntercalateAlts(CaseE c) {
    if (consColon == null || consNilCon == null) {
      return null;
    }
    if (c.alts().size() != 2) {
      return null;
    }
    Alt nilAlt = null;
    Alt consAlt = null;
    for (Alt a : c.alts()) {
      if (!"data".equals(a.c()) || a.con() == null) {
        return null;
      }
      if (isNilCon(a.con())) {
        if (nilAlt != null || !a.binders().isEmpty()) {
          return null;
        }
        nilAlt = a;
      } else if (consColon != null && a.con().key().equals(consColon.key())) {
        if (consAlt != null || a.binders().size() != 2) {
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
    Ident endTail;
    if (nilAlt.rhs() instanceof App e && e.args().isEmpty()) {
      endTail = e.fun();
    } else if (nilAlt.rhs() instanceof App e2 && isAppendFun(e2) && e2.args().size() == 2
        && e2.args().get(0) instanceof VarArg n0 && isNilRef(n0.id().key())
        && e2.args().get(1) instanceof VarArg n1) {
      endTail = n1.id();
    } else {
      return null;
    }
    String xKey = consAlt.binders().get(0).id().key();
    String ds1Key = consAlt.binders().get(1).id().key();
    if (!(consAlt.rhs() instanceof CaseE inner) || inner.alts().size() != 2) {
      return null;
    }
    if (!(inner.scrut() instanceof App ds) || !ds.args().isEmpty()
        || !ds.fun().key().equals(ds1Key)) {
      return null;
    }
    Alt singAlt = null;
    Alt multiAlt = null;
    for (Alt a : inner.alts()) {
      if (!"data".equals(a.c()) || a.con() == null) {
        return null;
      }
      if (isNilCon(a.con())) {
        if (singAlt != null || !a.binders().isEmpty()) {
          return null;
        }
        singAlt = a;
      } else if (a.con().key().equals(consColon.key())) {
        if (multiAlt != null || a.binders().size() != 2) {
          return null;
        }
        multiAlt = a;
      } else {
        return null;
      }
    }
    if (singAlt == null || multiAlt == null) {
      return null;
    }
    if (!(singAlt.rhs() instanceof App se) || !isAppendFun(se) || se.args().size() != 2
        || !(se.args().get(0) instanceof VarArg sx) || !sx.id().key().equals(xKey)
        || !(se.args().get(1) instanceof VarArg st) || !st.id().key().equals(endTail.key())) {
      return null;
    }
    if (countUses(c, c.binder().id().key()) != 0
        || countUses(inner, inner.binder().id().key()) != 0) {
      return null;
    }
    if (countUses(multiAlt.rhs(), xKey) != 1
        || countUses(multiAlt.rhs(), ds1Key) != 0) {
      return null;
    }
    return new AltInfo(endTail, se.fun(), xKey, ds1Key,
        multiAlt.binders().get(0).id().key(), multiAlt.binders().get(1).id().key(),
        multiAlt.rhs());
  }

  /**
   * A resolved zero-argument thunk: the bind plus the closure body behind
   * any nesting of lets. Follows only single-use 0-argument
   * {@link Closure} binds (by key, depth-capped); anything else refuses.
   */
  private Closure resolveTailThunk(Map<String, Bind> byKey, Expr scope, String key) {
    Bind b = byKey.get(key);
    if (b == null || !(b.rhs() instanceof Closure cl) || !cl.args().isEmpty()) {
      return null;
    }
    if (countUses(scope, key) != 1) {
      return null;
    }
    return cl;
  }

  /**
   * Match a separator chain ending on a tail thunk: a
   * {@link #buildChain}-style nest of {@code C#}-boxed character literals
   * and {@code (:)} links (or a single {@code unpackAppendCString#}
   * application over static bytes) whose tail names a zero-argument thunk.
   * Returns the separator heads and the tail thunk key; the caller resolves
   * the tail body. Fail-closed on any other shape.
   */
  private ChainTail matchChainTail(Nest n) {
    if (consColon == null) {
      return null;
    }
    List<Arg> heads = new ArrayList<>();
    String cur;
    Expr body = n.body();
    if (body instanceof App a && a.args().isEmpty()) {
      if (isNilRef(a.fun().key())) {
        return null;
      }
      cur = a.fun().key();
    } else if (body instanceof ConE c && c.con().key().equals(consColon.key())
        && c.args().size() == 2 && resolveChainHead(n.byKey(), c.args().get(0)) != null
        && c.args().get(1) instanceof VarArg nv && !isNilRef(nv.id().key())) {
      heads.add(resolveChainHead(n.byKey(), c.args().get(0)));
      cur = nv.id().key();
    } else {
      return null;
    }
    Set<String> seen = new LinkedHashSet<>();
    seen.add(cur);
    while (true) {
      if (heads.size() >= MAX_STATIC_LINKS) {
        return null;
      }
      Bind b = n.byKey().get(cur);
      if (b == null) {
        return null;
      }
      if (b.rhs() instanceof ConRhs cr && cr.con().key().equals(consColon.key())
          && cr.args().size() == 2 && cr.args().get(1) instanceof VarArg nx
          && !isNilRef(nx.id().key())) {
        Arg head = resolveChainHead(n.byKey(), cr.args().get(0));
        if (head == null) {
          return null;
        }
        heads.add(head);
        if (!seen.add(nx.id().key())) {
          return null;
        }
        cur = nx.id().key();
        continue;
      }
      if (b.rhs() instanceof Closure cl && cl.args().isEmpty()) {
        return new ChainTail(List.copyOf(heads), cur);
      }
      return null;
    }
  }

  /** Head-by-head separator equality (literals by value, vars by key). */
  private static boolean headsEqual(List<Arg> a, List<Arg> b) {
    if (a.size() != b.size()) {
      return false;
    }
    for (int i = 0; i < a.size(); i++) {
      Arg x = a.get(i);
      Arg y = b.get(i);
      if (x instanceof LitArg lx && y instanceof LitArg ly) {
        if (!lx.lit().equals(ly.lit())) {
          return false;
        }
      } else if (x instanceof VarArg vx && y instanceof VarArg vy) {
        if (!vx.id().key().equals(vy.id().key())) {
          return false;
        }
      } else {
        return false;
      }
    }
    return true;
  }

  private static boolean sepsEqual(SepInfo a, SepInfo b) {
    return headsEqual(a.heads(), b.heads());
  }

  /** A commas-shaped join call: callee plus its two element arguments. */
  private record CommasCall(Ident fun, Ident arg0, Ident arg1) {}

  /**
   * Match {@code Case (App(ipv, [])) -> Case (App(ipv1, [])) ->
   * App(commasFn, [.., ..])} (or a direct {@code App(commasFn, [ipv, ipv1])}):
   * descend single-alternative cases recording the forced scrutinee
   * variables, ending at a two-argument application whose arguments are
   * bound by the descended cases (or the element variables themselves).
   */
  private CommasCall matchCommasCall(Expr e, String elem0Key, String elem1Key) {
    Set<String> scruts = new LinkedHashSet<>();
    String bound0 = elem0Key;
    String bound1 = elem1Key;
    Expr cur = e;
    int depth = 0;
    while (cur instanceof CaseE k) {
      if (k.alts().size() != 1 || depth++ > 8) {
        return null;
      }
      Alt a = k.alts().get(0);
      if (!"default".equals(a.c()) || !a.binders().isEmpty()) {
        return null;
      }
      if (!(k.scrut() instanceof App s) || !s.args().isEmpty() || !s.fun().isLocal()) {
        return null;
      }
      String sk = s.fun().key();
      if (sk.equals(bound0)) {
        bound0 = k.binder().id().key();
        scruts.add(elem0Key);
      } else if (sk.equals(bound1)) {
        bound1 = k.binder().id().key();
        scruts.add(elem1Key);
      } else {
        return null;
      }
      cur = a.rhs();
    }
    if (!(cur instanceof App g) || g.args().size() != 2
        || !(g.args().get(0) instanceof VarArg u) || !(g.args().get(1) instanceof VarArg v)) {
      return null;
    }
    if (!scruts.isEmpty()
        && (scruts.size() != 2 || !scruts.contains(elem0Key) || !scruts.contains(elem1Key))) {
      return null;
    }
    if (!u.id().key().equals(bound0) || !v.id().key().equals(bound1)) {
      return null;
    }
    return new CommasCall(g.fun(), u.id(), v.id());
  }

  /**
   * Validate a {@code commas}-shaped two-argument join: a top-level
   * reentrant {@code free=[]} closure casing on its second argument with a
   * nil arm returning the first and a cons arm computing
   * {@code sc ++ (sep ++ commasFn(p, ps))} for the same separator and the
   * same append function, with the recursive call reaching the callee
   * itself. The match is the associativity proof the worker relies on.
   */
  private boolean validateCommas(Ident commasKey, SepInfo sep, Ident appendFun) {
    Bind fb = currentTop(commasKey.key());
    if (fb == null || !(fb.rhs() instanceof Closure f) || f.args().size() != 2
        || !"reentrant".equals(f.update()) || !f.free().isEmpty()
        || !f.args().get(0).reps().equals(List.of(Rep.LIFTED))
        || !f.args().get(1).reps().equals(List.of(Rep.LIFTED))) {
      return false;
    }
    if (!(f.body() instanceof CaseE c) || c.alts().size() != 2) {
      return false;
    }
    String scKey = f.args().get(0).id().key();
    String sc1Key = f.args().get(1).id().key();
    if (!(c.scrut() instanceof App s) || !s.args().isEmpty()
        || !s.fun().key().equals(sc1Key)) {
      return false;
    }
    Alt nilAlt = null;
    Alt consAlt = null;
    for (Alt a : c.alts()) {
      if (!"data".equals(a.c()) || a.con() == null) {
        return false;
      }
      if (isNilCon(a.con())) {
        if (nilAlt != null || !a.binders().isEmpty()) {
          return false;
        }
        nilAlt = a;
      } else if (a.con().key().equals(consColon.key())) {
        if (consAlt != null || a.binders().size() != 2) {
          return false;
        }
        consAlt = a;
      } else {
        return false;
      }
    }
    if (nilAlt == null || consAlt == null) {
      return false;
    }
    if (!(nilAlt.rhs() instanceof App n) || !n.args().isEmpty()
        || !n.fun().key().equals(scKey)) {
      return false;
    }
    String pKey = consAlt.binders().get(0).id().key();
    String psKey = consAlt.binders().get(1).id().key();
    Nest nest = flattenNest(consAlt.rhs());
    if (nest == null) {
      return false;
    }
    if (!(nest.body() instanceof App o) || !isAppendFun(o) || o.args().size() != 2
        || !o.fun().key().equals(appendFun.key())
        || !(o.args().get(0) instanceof VarArg h) || !h.id().key().equals(scKey)
        || !(o.args().get(1) instanceof VarArg t)) {
      return false;
    }
    Closure rest = resolveTailThunk(nest.byKey(), consAlt.rhs(), t.id().key());
    if (rest == null) {
      return false;
    }
    // The rest body is either a direct chain head or a further let nest
    // (flattenNest passes non-let bodies through with an empty bind map).
    Nest inner = flattenNest(rest.body());
    if (inner == null) {
      return false;
    }
    Map<String, Bind> both = new LinkedHashMap<>(nest.byKey());
    for (Map.Entry<String, Bind> e : inner.byKey().entrySet()) {
      if (both.put(e.getKey(), e.getValue()) != null) {
        return false;
      }
    }
    ChainTail tail = matchChainTail(new Nest(both, inner.body()));
    if (tail == null) {
      return false;
    }
    return checkCommasTail(both, tail, sep, appendFun, commasKey, pKey, psKey);
  }

  /**
   * Check the tail of a commas separator chain: the same separator heads,
   * ending at a thunk whose case cascade reaches the join itself.
   */
  private boolean checkCommasTail(Map<String, Bind> byKey, ChainTail tail, SepInfo sep,
      Ident appendFun, Ident commasKey, String pKey, String psKey) {
    if (!sepsEqual(new SepInfo(tail.heads(), null), sep)) {
      return false;
    }
    Bind tb = byKey.get(tail.tailKey());
    if (tb == null || !(tb.rhs() instanceof Closure tc) || !tc.args().isEmpty()) {
      return false;
    }
    CommasCall back = matchCommasCall(tc.body(), pKey, psKey);
    return back != null && back.fun().key().equals(commasKey.key());
  }

  /** Matched 1-arg in-module list-mapper body (0-level or 1-level head unpack). */
  private record ListMapSpec(AltType unpackAltType, Ident unpackCon, List<Binder> elemFormals,
      Expr elemBody) {}

  private static Binder liftedBinder(Ident id) {
    return new Binder(id, List.of(Rep.LIFTED), false);
  }

  private ListMapSpec matchListMapper(Ident prodFn) {
    Bind fb = currentTop(prodFn.key());
    if (fb == null || !(fb.rhs() instanceof Closure cl) || cl.args().size() != 1
        || !"reentrant".equals(cl.update()) || !cl.free().isEmpty()
        || !cl.args().get(0).reps().equals(List.of(Rep.LIFTED))) {
      return null;
    }
    String dsKey = cl.args().get(0).id().key();
    if (!(cl.body() instanceof CaseE lc) || lc.alts().size() != 2) {
      return null;
    }
    if (!(lc.scrut() instanceof App ls) || !ls.args().isEmpty()
        || !ls.fun().key().equals(dsKey)) {
      return null;
    }
    if (countUses(lc, lc.binder().id().key()) != 0) {
      return null;
    }
    Alt nilAlt = null;
    Alt consAlt = null;
    for (Alt a : lc.alts()) {
      if (!"data".equals(a.c()) || a.con() == null) {
        return null;
      }
      if (isNilCon(a.con())) {
        if (nilAlt != null || !a.binders().isEmpty()) {
          return null;
        }
        nilAlt = a;
      } else if (a.con().key().equals(consColon.key())) {
        if (consAlt != null || a.binders().size() != 2) {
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
    boolean validNil = (nilAlt.rhs() instanceof ConE nc && isNilCon(nc.con())
        && nc.args().isEmpty())
        || (nilAlt.rhs() instanceof App na && na.args().isEmpty()
            && isNilRef(na.fun().key()));
    if (!validNil) {
      return null;
    }
    Binder yBinder = consAlt.binders().get(0);
    Binder ysBinder = consAlt.binders().get(1);
    if (!yBinder.reps().equals(List.of(Rep.LIFTED))
        || !ysBinder.reps().equals(List.of(Rep.LIFTED))) {
      return null;
    }
    String yKey = yBinder.id().key();
    String ysKey = ysBinder.id().key();
    AltType unpackAltType = null;
    Ident unpackCon = null;
    List<Binder> elemFormals;
    Expr leaf = consAlt.rhs();
    if (leaf instanceof CaseE uc && uc.alts().size() == 1
        && uc.scrut() instanceof App us && us.args().isEmpty()
        && us.fun().key().equals(yKey)) {
      Alt ua = uc.alts().get(0);
      if (!"data".equals(ua.c()) || ua.con() == null || ua.binders().isEmpty()) {
        return null;
      }
      for (Binder b : ua.binders()) {
        if (!b.reps().equals(List.of(Rep.LIFTED))
            || b.id().key().equals(ysKey) || b.id().key().equals(dsKey)) {
          return null;
        }
      }
      if (countUses(ua.rhs(), uc.binder().id().key()) != 0
          || countUses(ua.rhs(), yKey) != 0) {
        return null;
      }
      unpackAltType = uc.altType();
      unpackCon = ua.con();
      elemFormals = List.copyOf(ua.binders());
      leaf = ua.rhs();
    } else {
      elemFormals = List.of(yBinder);
    }
    if (countUses(leaf, dsKey) != 0 || countUses(leaf, ysKey) != 1) {
      return null;
    }
    Nest nest = flattenNest(leaf);
    if (nest == null || !(nest.body() instanceof ConE ce)
        || !ce.con().key().equals(consColon.key()) || ce.args().size() != 2
        || !(ce.args().get(0) instanceof VarArg elemVar)
        || !(ce.args().get(1) instanceof VarArg recVar)) {
      return null;
    }
    String recKey = recVar.id().key();
    Bind recBind = nest.byKey().get(recKey);
    if (recBind == null || !(recBind.rhs() instanceof Closure rc) || !isTransparentThunk(rc)
        || !(rc.body() instanceof App recApp) || !recApp.fun().key().equals(prodFn.key())
        || recApp.args().size() != 1
        || !(recApp.args().get(0) instanceof VarArg rva)
        || !rva.id().key().equals(ysKey)) {
      return null;
    }
    if (countUses(leaf, recKey) != 1) {
      return null;
    }
    List<Bind> elemBinds = new ArrayList<>();
    for (Map.Entry<String, Bind> e : nest.byKey().entrySet()) {
      if (!e.getKey().equals(recKey)) {
        elemBinds.add(e.getValue());
      }
    }
    Expr elemBody;
    if (elemBinds.size() == 1
        && elemBinds.get(0).binder().id().key().equals(elemVar.id().key())
        && elemBinds.get(0).rhs() instanceof Closure ec && isTransparentThunk(ec)
        && countUses(ec.body(), elemVar.id().key()) == 0) {
      elemBody = ec.body();
    } else {
      elemBody = new App(elemVar.id(), List.of());
      for (int i = elemBinds.size() - 1; i >= 0; i--) {
        elemBody = new LetE(false, false, List.of(elemBinds.get(i)), elemBody);
      }
    }
    Set<String> allowedLocals = new LinkedHashSet<>();
    for (Binder b : elemFormals) {
      allowedLocals.add(b.id().key());
    }
    for (Ident fid : freeIdents(elemBody)) {
      if (fid.module() == null && !topBinds.containsKey(fid.key())
          && !exts.containsKey(fid.key()) && !allowedLocals.contains(fid.key())) {
        return null;
      }
    }
    return new ListMapSpec(unpackAltType, unpackCon, elemFormals, elemBody);
  }

  private Expr tryIntercalateMapSink(OptCtx ctx, CaseE c) {
    if (curGroupIdx < 0 || consColon == null || consNilCon == null || tyList == null) {
      return null;
    }
    ProdInfo prod = matchListProd(c.scrut());
    if (prod == null) {
      return null;
    }
    AltInfo alts = matchIntercalateAlts(c);
    if (alts == null) {
      return null;
    }
    String endKey = alts.endTail().key();
    if (endKey.equals(c.binder().id().key()) || endKey.equals(alts.xKey())
        || endKey.equals(alts.ds1Key()) || endKey.equals(alts.ipvKey())
        || endKey.equals(alts.ipv1Key())) {
      return null;
    }
    Nest outer = flattenNest(alts.multiArm());
    if (outer == null || !(outer.body() instanceof App outerPlus)
        || !isAppendFun(outerPlus) || outerPlus.args().size() != 2
        || !outerPlus.fun().key().equals(alts.appendFun().key())
        || !(outerPlus.args().get(0) instanceof VarArg ox)
        || !ox.id().key().equals(alts.xKey())
        || !(outerPlus.args().get(1) instanceof VarArg orhs)) {
      return null;
    }
    Closure rhsCl = resolveTailThunk(outer.byKey(), alts.multiArm(), orhs.id().key());
    if (rhsCl == null) {
      return null;
    }
    Closure sepRestCl;
    if (rhsCl.body() instanceof App innerPlus && isAppendFun(innerPlus)
        && innerPlus.args().size() == 2
        && innerPlus.fun().key().equals(alts.appendFun().key())
        && innerPlus.args().get(0) instanceof VarArg sr
        && innerPlus.args().get(1) instanceof VarArg et
        && et.id().key().equals(endKey)) {
      sepRestCl = resolveTailThunk(outer.byKey(), alts.multiArm(), sr.id().key());
    } else if (isNilRef(endKey)) {
      sepRestCl = rhsCl;
    } else {
      return null;
    }
    if (sepRestCl == null) {
      return null;
    }
    Nest sepNest = flattenNest(sepRestCl.body());
    if (sepNest == null) {
      return null;
    }
    // Pre-sized for the concatenation (see Note [B3 Opt Pass Throughput]).
    Map<String, Bind> allBinds = new LinkedHashMap<>(
        (outer.byKey().size() + sepNest.byKey().size()) * 2 + 1);
    allBinds.putAll(outer.byKey());
    for (Map.Entry<String, Bind> e : sepNest.byKey().entrySet()) {
      if (allBinds.put(e.getKey(), e.getValue()) != null) {
        return null;
      }
    }
    ChainTail sepChain = matchChainTail(new Nest(allBinds, sepNest.body()));
    if (sepChain == null) {
      return null;
    }
    Closure tailCl = resolveTailThunk(allBinds, sepRestCl.body(), sepChain.tailKey());
    if (tailCl == null) {
      return null;
    }
    CommasCall cc = matchCommasCall(tailCl.body(), alts.ipvKey(), alts.ipv1Key());
    if (cc == null) {
      return null;
    }
    SepInfo sep = new SepInfo(sepChain.heads(), tailCl.body());
    if (!validateCommas(cc.fun(), sep, alts.appendFun())) {
      return null;
    }
    ctx.recordMatch(NAME, "intercalate-map-sink");
    ListMapSpec listMap = null;
    if (prod.form() == PROD_LISTMAP) {
      listMap = matchListMapper(prod.prodFn());
      if (listMap == null) {
        return null;
      }
    }
    int elemArity = (listMap != null) ? listMap.elemFormals().size() : 1;
    List<Ident> pIds = new ArrayList<>(elemArity);
    List<Binder> workerArgs = new ArrayList<>(elemArity + 2);
    for (int i = 0; i < elemArity; i++) {
      Ident pi = freshLocal("cbs_ip");
      pIds.add(pi);
      workerArgs.add(liftedBinder(pi));
    }
    Ident ysP = freshLocal("cbs_iys");
    Ident endTailP = freshLocal("cbs_itail");
    workerArgs.add(liftedBinder(ysP));
    workerArgs.add(liftedBinder(endTailP));

    Ident nextId = freshLocal("cbs_inext");
    Ident sepW = freshLocal("cbs_isep");
    StaticStr sepSt = new StaticStr(null, sep.heads());

    Ident elemFnId;
    if (listMap != null) {
      elemFnId = freshTop("cbs_elem");
      Closure elemCl = new Closure("reentrant", "current", List.of(),
          listMap.elemFormals(), listMap.elemBody(), List.of(Rep.LIFTED), false);
      Bind elemBind = new Bind(liftedBinder(elemFnId), elemCl);
      topBinds.put(elemFnId.key(), elemBind);
      topGroupIdx.put(elemFnId.key(), curGroupIdx);
      rewrittenTop.put(elemFnId.key(), elemBind);
      pendingSinks.add(new PendingSink(curGroupIdx, elemBind));
    } else {
      elemFnId = prod.elemFn();
    }

    Ident workerId = freshTop("cbs_intercalate");
    List<Arg> elemCallArgs = new ArrayList<>(elemArity);
    List<Ident> elemRefs = new ArrayList<>(elemArity + 1);
    for (Ident pi : pIds) {
      elemCallArgs.add(new VarArg(pi));
      elemRefs.add(pi);
    }
    elemRefs.add(elemFnId);
    List<Ident> elemFree = captureFor(elemRefs);

    Ident e1 = freshLocal("cbs_ie");
    Bind eb1 = new Bind(liftedBinder(e1),
        new Closure("single-entry", "current", elemFree, List.of(),
            new App(elemFnId, List.copyOf(elemCallArgs)), List.of(Rep.LIFTED), false));
    Expr singRhs = new LetE(false, false, List.of(eb1),
        new App(alts.appendFun(), List.of(new VarArg(e1), new VarArg(endTailP))));

    Ident y2 = freshLocal("cbs_iy");
    Ident ys2 = freshLocal("cbs_iys");
    Ident e2 = freshLocal("cbs_ie");
    Bind eb2 = new Bind(liftedBinder(e2),
        new Closure("single-entry", "current", elemFree, List.of(),
            new App(elemFnId, List.copyOf(elemCallArgs)), List.of(Rep.LIFTED), false));

    Expr multiRhs;
    if (listMap != null && listMap.unpackCon() != null) {
      List<Ident> qIds = new ArrayList<>(elemArity);
      List<Binder> qBinders = new ArrayList<>(elemArity);
      List<Arg> recArgs = new ArrayList<>(elemArity + 2);
      List<Ident> recRefs = new ArrayList<>(elemArity + 2);
      for (int i = 0; i < elemArity; i++) {
        Ident qi = freshLocal("cbs_iq");
        qIds.add(qi);
        qBinders.add(liftedBinder(qi));
        recArgs.add(new VarArg(qi));
        recRefs.add(qi);
      }
      recArgs.add(new VarArg(ys2));
      recArgs.add(new VarArg(endTailP));
      recRefs.add(ys2);
      recRefs.add(endTailP);
      Bind nextBind = new Bind(liftedBinder(nextId),
          new Closure("single-entry", "current", captureFor(recRefs), List.of(),
              new App(workerId, List.copyOf(recArgs)), List.of(Rep.LIFTED), false));
      // Wave 34N: fresh sep binds per arm (only this arm is built here, but
      // a shared list would alias Binds across AST positions if both were).
      List<Bind> sepBindsA = staticBindsForTail(sepW, sepSt, nextId);
      if (sepBindsA == null) {
        return null;
      }
      Expr innerMulti = new LetE(false, false, List.of(nextBind),
          wrapNonRecLets(sepBindsA,
              new LetE(false, false, List.of(eb2),
                  new App(alts.appendFun(),
                      List.of(new VarArg(e2), new VarArg(sepW))))));
      Ident uw2 = freshLocal("cbs_uw");
      multiRhs = new CaseE(new App(y2, List.of()), liftedBinder(uw2),
          listMap.unpackAltType(),
          List.of(new Alt("data", listMap.unpackCon(), null,
              List.copyOf(qBinders), innerMulti)));
    } else {
      List<Arg> recArgs = List.of(new VarArg(y2), new VarArg(ys2), new VarArg(endTailP));
      List<Ident> recRefs = List.of(y2, ys2, endTailP);
      Bind nextBind = new Bind(liftedBinder(nextId),
          new Closure("single-entry", "current", captureFor(recRefs), List.of(),
              new App(workerId, recArgs), List.of(Rep.LIFTED), false));
      // Wave 34N: fresh sep binds per arm (see above).
      List<Bind> sepBindsB = staticBindsForTail(sepW, sepSt, nextId);
      if (sepBindsB == null) {
        return null;
      }
      multiRhs = new LetE(false, false, List.of(nextBind),
          wrapNonRecLets(sepBindsB,
              new LetE(false, false, List.of(eb2),
                  new App(alts.appendFun(),
                      List.of(new VarArg(e2), new VarArg(sepW))))));
    }

    Ident iw = freshLocal("cbs_iw");
    Expr workerBody = new CaseE(new App(ysP, List.of()), liftedBinder(iw),
        algAlt(tyList),
        List.of(
            new Alt("data", consNilCon, null, List.of(), singRhs),
            new Alt("data", consColon, null,
                List.of(liftedBinder(y2), liftedBinder(ys2)), multiRhs)));
    Closure workerCl = new Closure("reentrant", "current", List.of(),
        List.copyOf(workerArgs), workerBody, List.of(Rep.LIFTED), false);
    Bind workerBind = new Bind(liftedBinder(workerId), workerCl);
    sinkKeys.add(workerId.key());
    topBinds.put(workerId.key(), workerBind);
    topGroupIdx.put(workerId.key(), curGroupIdx);
    rewrittenTop.put(workerId.key(), workerBind);
    pendingSinks.add(new PendingSink(curGroupIdx, workerBind));

    Ident w0 = freshLocal("cbs_iw");
    Ident y1 = freshLocal("cbs_iy");
    Ident ys1 = freshLocal("cbs_iys");
    Expr entryConsRhs;
    if (listMap != null && listMap.unpackCon() != null) {
      List<Binder> f1Binders = new ArrayList<>(elemArity);
      List<Arg> entryArgs = new ArrayList<>(elemArity + 2);
      for (int i = 0; i < elemArity; i++) {
        Ident fi = freshLocal("cbs_if");
        f1Binders.add(liftedBinder(fi));
        entryArgs.add(new VarArg(fi));
      }
      entryArgs.add(new VarArg(ys1));
      entryArgs.add(new VarArg(alts.endTail()));
      Ident uw1 = freshLocal("cbs_uw");
      entryConsRhs = new CaseE(new App(y1, List.of()), liftedBinder(uw1),
          listMap.unpackAltType(),
          List.of(new Alt("data", listMap.unpackCon(), null,
              List.copyOf(f1Binders),
              new App(workerId, List.copyOf(entryArgs)))));
    } else {
      entryConsRhs = new App(workerId,
          List.of(new VarArg(y1), new VarArg(ys1), new VarArg(alts.endTail())));
    }
    ctx.recordRewrite(NAME, "intercalate-map-sink");
    return new CaseE(new App(prod.xs(), List.of()), liftedBinder(w0),
        algAlt(tyList),
        List.of(
            new Alt("data", consNilCon, null, List.of(),
                new App(alts.endTail(), List.of())),
            new Alt("data", consColon, null,
                List.of(liftedBinder(y1), liftedBinder(ys1)), entryConsRhs)));
  }

  // --------------------------------------------- rule: cons-append (W28E JFR)
  //
  // <p>Local single-use {@code (h : t) ++ rhs}: when a non-recursive
  // {@code LetE} binds {@code c = (:) h t} (a {@link ConRhs} cons cell) used
  // exactly once, in head position of {@code ++}, with no closure boundary
  // and no shadowing of the cell's head/tail on the path, rewrite to
  // {@code let w = t ++ rhs in (:) h w} and drop {@code c}. Denotationally
  // {@code (h : t) ++ rhs === h : (t ++ rhs)} on all inputs including
  // {@code _|_} (neither side forces {@code h}, {@code t} or {@code rhs}
  // before producing the head cons), and the new {@code t ++ rhs} append
  // is immediately visible to {@code builder-sink} in the next rewrite
  // pass.
  private Expr tryConsAppendLet(OptCtx ctx, LetE l) {
    if (l.rec() || l.noEscape() || consColon == null) {
      return null;
    }
    for (Bind c : l.binds()) {
      Expr r = tryConsAppendOne(ctx, l, c);
      if (r != null) {
        return r;
      }
    }
    return null;
  }

  private Expr tryConsAppendOne(OptCtx ctx, LetE l, Bind c) {
    if (!(c.rhs() instanceof ConRhs cr) || !cr.con().key().equals(consColon.key())
        || cr.args().size() != 2 || !(cr.args().get(1) instanceof VarArg t)) {
      return null;
    }
    Arg h = cr.args().get(0);
    String ck = c.binder().id().key();
    String tk = t.id().key();
    if (ck.equals(tk)) {
      return null;
    }
    String hk = h instanceof VarArg hv ? hv.id().key() : null;
    if (ck.equals(hk)) {
      return null;
    }
    for (Bind s : l.binds()) {
      if (s == c) {
        continue;
      }
      // A sibling binding either side of the cell would be captured
      // wrongly when the head/tail references move to the use site
      // (non-recursive lets scope every bind in the body).
      String sk = s.binder().id().key();
      if (sk.equals(ck) || sk.equals(tk) || sk.equals(hk)) {
        return null;
      }
      if (countUses(s.rhs(), ck) != 0) {
        return null;
      }
    }
    if (countUses(cr, ck) != 0) {
      return null;
    }
    ctx.recordMatch(NAME, "cons-append");
    if (countUses(l.body(), ck) != 1) {
      return null;
    }
    UseSite use = findUse(l.body(), ck);
    if (use == null || use.inClosure() || use.binders().contains(ck)) {
      return null;
    }
    if (!(use.node() instanceof App ua) || !isAppendFun(ua) || ua.args().size() != 2) {
      return null;
    }
    if (!(ua.args().get(0) instanceof VarArg uc) || !uc.id().key().equals(ck)
        || !(ua.args().get(1) instanceof VarArg rhs)) {
      return null;
    }
    // The head/tail references move from the bind scope to the use site:
    // refuse when the path rebinds them. (The rhs stays at its own site.)
    if (use.binders().contains(tk)
        || (hk != null && use.binders().contains(hk))) {
      return null;
    }
    Constructor colon = ctors.get(consColon.key());
    if (colon == null || colon.fieldReps() == null || colon.fieldReps().size() != 2) {
      return null;
    }
    Ident w = freshLocal("cbs_ca");
    Closure wc = new Closure("updatable", "current",
        captureFor(List.of(t.id(), rhs.id())),
        List.of(),
        new App(ua.fun(), List.of(new VarArg(t.id()), new VarArg(rhs.id()))),
        List.of(Rep.LIFTED), false);
    Expr inner = new ConE(cr.con(), List.of(h, new VarArg(w)), List.of());
    Expr wrapped = new LetE(false, false,
        List.of(new Bind(new Binder(w, List.of(Rep.LIFTED), false), wc)), inner);
    Expr body = replaceAt(l.body(), use.path(), wrapped, ck);
    if (body == null) {
      return null;
    }
    List<Bind> binds = new ArrayList<>();
    for (Bind b : l.binds()) {
      if (b != c) {
        binds.add(b);
      }
    }
    ctx.recordRewrite(NAME, "cons-append");
    if (binds.isEmpty()) {
      return body;
    }
    return new LetE(l.noEscape(), false, List.copyOf(binds), body);
  }

  /*
   * Note [Fused sink-use histogram cse-simpl-b3]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Merging the synthesized tail-specialized builders back into their
   * source groups used to test mutual recursion with one full {@code
   * countUses} body scan per (sink, group bind), (sink, sink key), and
   * (sink, sink) pair, plus a full filter over every pending sink per
   * document item: O(sinks * (binds + sinks)) whole-body walks for a
   * group. The merge now walks each body once into a raw occurrence
   * histogram ({@link #histUsesOf}, which counts exactly what {@link
   * #countUses} counts: function and variable argument keys with no
   * scope tracking) and answers every pair query by map lookup, while
   * the sinks are bucketed by group index once up front. The mutual /
   * standalone placement of every worker is unchanged.
   */
  /**
   * Raw occurrence histogram of one right-hand side: for every binder
   * key, exactly the value {@link #countUses(Rhs, String)} would return.
   * See Note [Fused sink-use histogram cse-simpl-b3].
   */
  private static Map<String, Integer> histUsesOf(Rhs rhs) {
    Map<String, Integer> out = new LinkedHashMap<>();
    histUsesIntoRhs(rhs, out);
    return out;
  }

  private static void histUsesIntoRhs(Rhs rhs, Map<String, Integer> out) {
    if (rhs instanceof Closure c) {
      histUsesInto(c.body(), out);
    } else if (rhs instanceof ConRhs cr) {
      for (Arg a : cr.args()) {
        if (a instanceof VarArg v) {
          out.merge(v.id().key(), 1, Integer::sum);
        }
      }
    }
  }

  private static void histUsesInto(Expr e, Map<String, Integer> out) {
    if (e instanceof App a) {
      out.merge(a.fun().key(), 1, Integer::sum);
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v) {
          out.merge(v.id().key(), 1, Integer::sum);
        }
      }
    } else if (e instanceof ConE c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v) {
          out.merge(v.id().key(), 1, Integer::sum);
        }
      }
    } else if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v) {
          out.merge(v.id().key(), 1, Integer::sum);
        }
      }
    } else if (e instanceof CaseE c) {
      histUsesInto(c.scrut(), out);
      for (Alt a : c.alts()) {
        histUsesInto(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        histUsesIntoRhs(b.rhs(), out);
      }
      histUsesInto(l.body(), out);
    } else if (e instanceof TickE t) {
      histUsesInto(t.body(), out);
    }
  }

  private int countUses(Rhs rhs, String key) {
    if (rhs instanceof Closure c) {
      return countUses(c.body(), key);
    }
    if (rhs instanceof ConRhs c) {
      int n = 0;
      for (Arg a : c.args()) {
        if (a instanceof VarArg v && v.id().key().equals(key)) {
          n++;
        }
      }
      return n;
    }
    return 0;
  }

  private int countUses(Expr e, String key) {
    if (e instanceof App a) {
      int n = a.fun().key().equals(key) ? 1 : 0;
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(key)) {
          n++;
        }
      }
      return n;
    }
    if (e instanceof ConE c) {
      int n = 0;
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(key)) {
          n++;
        }
      }
      return n;
    }
    if (e instanceof OpE o) {
      int n = 0;
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(key)) {
          n++;
        }
      }
      return n;
    }
    if (e instanceof CaseE c) {
      int n = countUses(c.scrut(), key);
      for (Alt a : c.alts()) {
        n += countUses(a.rhs(), key);
      }
      return n;
    }
    if (e instanceof LetE l) {
      int n = 0;
      for (Bind b : l.binds()) {
        n += countUses(b.rhs(), key);
      }
      return n + countUses(l.body(), key);
    }
    if (e instanceof TickE t) {
      return countUses(t.body(), key);
    }
    return 0;
  }

  private record UseSite(Expr node, List<Step> path, Set<String> binders, boolean inClosure) {}

  private record Step(int kind, int index) {}

  private static final int SCRUT = 0;
  private static final int ALT = 1;
  private static final int LET_BODY = 2;
  private static final int TICK_BODY = 3;
  /** Descend into binds[i]'s empty-argument thunk body. */
  private static final int BIND_BODY = 4;

  private UseSite findUse(Expr root, String key) {
    List<Step> path = new ArrayList<>();
    Set<String> binders = new LinkedHashSet<>();
    return findUse(root, key, path, binders, false);
  }

  private UseSite findUse(Expr e, String key, List<Step> path, Set<String> binders,
      boolean inClosure) {
    if (e instanceof App a) {
      boolean hit = a.fun().key().equals(key);
      if (!hit) {
        for (Arg arg : a.args()) {
          if (arg instanceof VarArg v && v.id().key().equals(key)) {
            hit = true;
            break;
          }
        }
      }
      if (hit) {
        return new UseSite(e, List.copyOf(path), Set.copyOf(binders), inClosure);
      }
      return null;
    }
    if (e instanceof CaseE c) {
      path.add(new Step(SCRUT, -1));
      UseSite s = findUse(c.scrut(), key, path, binders, inClosure);
      path.remove(path.size() - 1);
      if (s != null) {
        return s;
      }
      binders.add(c.binder().id().key());
      for (int i = 0; i < c.alts().size(); i++) {
        Alt a = c.alts().get(i);
        // Pre-sized from the alternative binder count (see Note [B3 Opt
        // Pass Throughput]).
        List<String> added = new ArrayList<>(a.binders().size());
        for (Binder b : a.binders()) {
          if (binders.add(b.id().key())) {
            added.add(b.id().key());
          }
        }
        path.add(new Step(ALT, i));
        UseSite r = findUse(a.rhs(), key, path, binders, inClosure);
        path.remove(path.size() - 1);
        binders.removeAll(added);
        if (r != null) {
          return r;
        }
      }
      binders.remove(c.binder().id().key());
      return null;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        binders.add(b.binder().id().key());
      }
      // A use inside a nested at-most-once thunk body is transparent to
      // sinking (the thunk is entered at most once, so pushing the append
      // into it changes neither demand order nor sharing). Function bodies
      // (non-empty arguments) and other re-enterable closures stay an
      // opaque closure boundary, as before.
      UseSite thru = null;
      boolean abort = false;
      for (int i = 0; i < l.binds().size(); i++) {
        Bind b = l.binds().get(i);
        if (!(b.rhs() instanceof Closure cl)) {
          continue;
        }
        if (!cl.args().isEmpty() || !isTransparentThunk(cl)) {
          if (findUse(cl.body(), key, path, binders, true) != null) {
            abort = true;
            break;
          }
          continue;
        }
        path.add(new Step(BIND_BODY, i));
        UseSite s = findUse(cl.body(), key, path, binders, inClosure);
        path.remove(path.size() - 1);
        if (s != null) {
          if (thru != null) {
            thru = null;
            abort = true;
            break;
          }
          thru = s;
        }
      }
      UseSite found = null;
      if (!abort && thru == null) {
        path.add(new Step(LET_BODY, -1));
        found = findUse(l.body(), key, path, binders, inClosure);
        path.remove(path.size() - 1);
      }
      for (Bind b : l.binds()) {
        binders.remove(b.binder().id().key());
      }
      if (abort) {
        return null;
      }
      return thru != null ? thru : found;
    }
    if (e instanceof TickE t) {
      path.add(new Step(TICK_BODY, -1));
      UseSite s = findUse(t.body(), key, path, binders, inClosure);
      path.remove(path.size() - 1);
      return s;
    }
    return null;
  }

  /**
   * Binds entered through a {@link #BIND_BODY} step have their {@code free}
   * list recomputed from the new body (dropping {@code droppedKey}, the
   * sunk binding); other steps never enter a bind and ignore it.
   */
  private Expr replaceAt(Expr e, List<Step> path, Expr replacement) {
    return replaceAt(e, path, replacement, null);
  }

  private Expr replaceAt(Expr e, List<Step> path, Expr replacement,
      String droppedKey) {
    if (path.isEmpty()) {
      return replacement;
    }
    Step s = path.get(0);
    List<Step> rest = path.subList(1, path.size());
    if (e instanceof CaseE c) {
      if (s.kind() == SCRUT) {
        Expr scrut = replaceAt(c.scrut(), rest, replacement, droppedKey);
        if (scrut == null) {
          return null;
        }
        return new CaseE(scrut, c.binder(), c.altType(), c.alts());
      }
      if (s.kind() == ALT && s.index() >= 0 && s.index() < c.alts().size()) {
        // Lazy alt list: unchanged arms share the input list (see Note
        // [B3 Opt Pass Throughput]).
        List<Alt> caseAlts = c.alts();
        List<Alt> alts = null;
        for (int i = 0, n = caseAlts.size(); i < n; i++) {
          Alt a = caseAlts.get(i);
          if (i == s.index()) {
            Expr rhs = replaceAt(a.rhs(), rest, replacement, droppedKey);
            if (rhs == null) {
              return null;
            }
            if (rhs != a.rhs()) {
              alts = new ArrayList<>(caseAlts.subList(0, i));
              alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
            } else if (alts != null) {
              alts.add(a);
            }
          } else if (alts != null) {
            alts.add(a);
          }
        }
        return new CaseE(c.scrut(), c.binder(), c.altType(),
            alts == null ? c.alts() : List.copyOf(alts));
      }
      return null;
    }
    if (e instanceof LetE l) {
      if (s.kind() == LET_BODY) {
        Expr body = replaceAt(l.body(), rest, replacement, droppedKey);
        if (body == null) {
          return null;
        }
        return new LetE(l.noEscape(), l.rec(), l.binds(), body);
      }
      if (s.kind() == BIND_BODY && s.index() >= 0 && s.index() < l.binds().size()) {
        List<Bind> binds = new ArrayList<>();
        for (int i = 0; i < l.binds().size(); i++) {
          Bind b = l.binds().get(i);
          if (i != s.index()) {
            binds.add(b);
            continue;
          }
          if (!(b.rhs() instanceof Closure cl) || !cl.args().isEmpty()
              || !isTransparentThunk(cl)) {
            return null;
          }
          Expr nb = replaceAt(cl.body(), rest, replacement, droppedKey);
          if (nb == null) {
            return null;
          }
          List<Ident> free = repairedFree(cl, nb, droppedKey);
          binds.add(new Bind(b.binder(),
              new Closure(cl.update(), cl.ccs(), free, cl.args(), nb,
                  cl.typeReps(), cl.deadEnd())));
        }
        return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), l.body());
      }
      return null;
    }
    if (e instanceof TickE t) {
      if (s.kind() == TICK_BODY) {
        Expr body = replaceAt(t.body(), rest, replacement, droppedKey);
        if (body == null) {
          return null;
        }
        return new TickE(t.tick(), body);
      }
      return null;
    }
    return null;
  }

  /** An at-most-once thunk body is transparent to single-use sinking. */
  private static boolean isTransparentThunk(Closure cl) {
    return cl.args().isEmpty()
        && ("updatable".equals(cl.update()) || "single-entry".equals(cl.update()));
  }

  /**
   * Recompute a thunk's {@code free} list after a replacement landed inside
   * its body: keep surviving entries in order, drop {@code droppedKey}, and
   * add genuinely free identifiers of the new body (locals only, no
   * duplicates, no top-level or external entries).
   */
  private List<Ident> repairedFree(Closure cl, Expr nb, String droppedKey) {
    // Pre-sized from the formal/free counts (see Note [B3 Opt Pass
    // Throughput]).
    Set<String> formalKeys = new LinkedHashSet<>((cl.args().size() * 2) + 1);
    for (Binder a : cl.args()) {
      formalKeys.add(a.id().key());
    }
    LinkedHashSet<String> seen = new LinkedHashSet<>((cl.free().size() * 2) + 1);
    List<Ident> out = new ArrayList<>(cl.free().size());
    for (Ident id : cl.free()) {
      if (!formalKeys.contains(id.key())
          && (droppedKey == null || !id.key().equals(droppedKey))
          && seen.add(id.key())) {
        out.add(id);
      }
    }
    for (Ident id : captureFor(freeIdents(nb))) {
      if (!formalKeys.contains(id.key())
          && (droppedKey == null || !id.key().equals(droppedKey))
          && seen.add(id.key())) {
        out.add(id);
      }
    }
    return List.copyOf(out);
  }

  /*
   * Note [Scoped-set free-variable walk]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * {@link #freeIdents} feeds capture repair and elem-static gating on
   * every sink candidate. The old walk copied the bound set at every
   * case alternative, let, and closure (one {@code LinkedHashSet} plus
   * entries per scope node). Bound membership is now one depth-counted
   * map mutated in place: binders add on entry and remove on exit
   * (restoring any shadowed outer binding exactly), so the walk
   * allocates no scope sets at all. Membership answers match the
   * copied sets on every path, including the let-group scope that
   * binds every group key in right-hand sides and body alike.
   */

  /** Identifiers occurring free in {@code e} (binder-aware). */
  private static List<Ident> freeIdents(Expr e) {
    List<Ident> out = new ArrayList<>();
    collectFree(e, new LinkedHashMap<>(), out);
    return out;
  }

  private static void boundAdd(Map<String, Integer> bound, String key) {
    bound.put(key, bound.getOrDefault(key, 0) + 1);
  }

  private static void boundRemove(Map<String, Integer> bound, String key) {
    int n = bound.getOrDefault(key, 0);
    if (n <= 1) {
      bound.remove(key);
    } else {
      bound.put(key, n - 1);
    }
  }

  private static void collectFree(Expr e, Map<String, Integer> bound, List<Ident> out) {
    if (e instanceof App a) {
      if (!bound.containsKey(a.fun().key())) {
        out.add(a.fun());
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !bound.containsKey(v.id().key())) {
          out.add(v.id());
        }
      }
      return;
    }
    if (e instanceof ConE c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && !bound.containsKey(v.id().key())) {
          out.add(v.id());
        }
      }
      return;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && !bound.containsKey(v.id().key())) {
          out.add(v.id());
        }
      }
      return;
    }
    if (e instanceof LitE) {
      return;
    }
    if (e instanceof CaseE c) {
      collectFree(c.scrut(), bound, out);
      boundAdd(bound, c.binder().id().key());
      try {
        for (Alt a : c.alts()) {
          for (Binder b : a.binders()) {
            boundAdd(bound, b.id().key());
          }
          try {
            collectFree(a.rhs(), bound, out);
          } finally {
            for (Binder b : a.binders()) {
              boundRemove(bound, b.id().key());
            }
          }
        }
      } finally {
        boundRemove(bound, c.binder().id().key());
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        boundAdd(bound, b.binder().id().key());
      }
      try {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cl) {
            for (Binder p : cl.args()) {
              boundAdd(bound, p.id().key());
            }
            try {
              collectFree(cl.body(), bound, out);
            } finally {
              for (Binder p : cl.args()) {
                boundRemove(bound, p.id().key());
              }
            }
          } else if (b.rhs() instanceof ConRhs cr) {
            for (Arg arg : cr.args()) {
              if (arg instanceof VarArg v && !bound.containsKey(v.id().key())) {
                out.add(v.id());
              }
            }
          }
        }
        collectFree(l.body(), bound, out);
      } finally {
        for (Bind b : l.binds()) {
          boundRemove(bound, b.binder().id().key());
        }
      }
      return;
    }
    if (e instanceof TickE t) {
      collectFree(t.body(), bound, out);
    }
  }

  // --------------------------------------------- rule: builder-sink (let)
  private Expr trySinkLet(OptCtx ctx, LetE l, Set<String> nilVars) {
    if (l.rec() || l.noEscape()) {
      return null;
    }
    for (Bind h : l.binds()) {
      Expr r = trySinkOne(ctx, l, h, nilVars);
      if (r != null) {
        return r;
      }
    }
    return null;
  }

  private Expr trySinkOne(OptCtx ctx, LetE l, Bind h, Set<String> nilVars) {
    if (!(h.rhs() instanceof Closure hc) || !hc.args().isEmpty()) {
      return null;
    }
    if (!(hc.body() instanceof App call)) {
      return null;
    }
    String tk = h.binder().id().key();
    if (call.fun().key().equals(tk)) {
      return null;
    }
    for (Bind s : l.binds()) {
      if (s == h) {
        continue;
      }
      String sk = s.binder().id().key();
      if (sk.equals(call.fun().key())) {
        return null;
      }
      for (Arg fa : call.args()) {
        if (fa instanceof VarArg v && v.id().key().equals(sk)) {
          return null;
        }
      }
      if (countUses(s.rhs(), tk) != 0) {
        return null;
      }
    }
    if (countUses(hc.body(), tk) != 0) {
      return null;
    }
    ctx.recordMatch(NAME, "builder-sink");
    if (countUses(l.body(), tk) != 1) {
      return null;
    }
    UseSite use = findUse(l.body(), tk);
    if (use == null || use.inClosure() || use.binders().contains(tk)) {
      return null;
    }
    if (!(use.node() instanceof App ua) || !isAppendFun(ua) || ua.args().size() != 2) {
      return null;
    }
    if (!(ua.args().get(0) instanceof VarArg uh) || !uh.id().key().equals(tk)) {
      return null;
    }
    if (!(ua.args().get(1) instanceof VarArg tv)) {
      return null;
    }
    Set<String> pathBinders = use.binders();
    for (Arg fa : call.args()) {
      if (fa instanceof VarArg v && pathBinders.contains(v.id().key())) {
        return null;
      }
    }
    if (pathBinders.contains(tv.id().key()) || pathBinders.contains(call.fun().key())) {
      return null;
    }
    Expr rep;
    if (sinkKeys.contains(call.fun().key()) && !call.args().isEmpty()
        && call.args().get(call.args().size() - 1) instanceof VarArg innerTail) {
      // The bound value is already a tail composition: thread the use-site
      // tail through the worker's own tail continuation instead of sinking.
      rep = composeSinkTail(call, innerTail.id(), tv.id(), ua.fun());
      if (rep == null) {
        return null;
      }
    } else if (!sinkKeys.contains(call.fun().key())) {
      Ident sink = ensureSink(call, ua.fun());
      if (sink == null) {
        return null;
      }
      List<Arg> nargs = new ArrayList<>(call.args());
      nargs.add(new VarArg(tv.id()));
      rep = new App(sink, List.copyOf(nargs));
    } else {
      return null;
    }
    Expr body = replaceAt(l.body(), use.path(), rep, tk);
    if (body == null) {
      return null;
    }
    List<Bind> binds = new ArrayList<>();
    for (Bind b : l.binds()) {
      if (b != h) {
        binds.add(b);
      }
    }
    ctx.recordRewrite(NAME, "builder-sink");
    if (binds.isEmpty()) {
      return body;
    }
    return new LetE(l.noEscape(), false, List.copyOf(binds), body);
  }

  /** Newest rewritten (or snapshot) top-level bind for {@code key}. */
  private Bind currentTop(String key) {
    Bind b = rewrittenTop.get(key);
    if (b != null) {
      return b;
    }
    return topBinds.get(key);
  }

  /**
   * Return the tail-specialized worker for the builder applied by
   * {@code call}, synthesizing {@code f_sink(params..., cbs_tail)} on first use.
   *
   * <p>CRITICAL: the extra tail formal MUST be a fresh local {@link Ident}
   * ({@code module == null}), never the call-site argument {@code tv} (which
   * may be a top-level CAF or external {@code Ident} with {@code module != null},
   * causing {@link #captureFor} to drop {@code tail} from nested thunks'
   * {@code free()} lists and shadowing the top-level symbol across reused call
   * sites).
   */
  private Ident ensureSink(App call, Ident appendFun) {
    String fKey = call.fun().key();
    Ident known = sinks.get(fKey);
    if (known != null) {
      return known;
    }
    if (sinkKeys.contains(fKey)) {
      return null;
    }
    Bind fb = topBinds.get(fKey);
    if (fb == null || !(fb.rhs() instanceof Closure f)) {
      return null;
    }
    Bind fresh = currentTop(fKey);
    Closure src = (fresh != null && fresh.rhs() instanceof Closure c) ? c : f;
    if (src.args().isEmpty() || !"reentrant".equals(src.update()) || !src.free().isEmpty()) {
      return null;
    }
    if (call.args().size() != src.args().size()) {
      return null;
    }
    for (Binder p : src.args()) {
      if (!p.reps().equals(List.of(Rep.LIFTED))) {
        return null;
      }
    }
    Ident tail = freshLocal("cbs_tail");
    // The worker is appended as a top-level bind, so it needs a global
    // (module-qualified) ident: backend admission resolves same-document
    // calls through the program scope, which never sees local idents.
    Ident sink = freshTop("cbs_sink");
    // Pre-register before pushing so mutual recursion resolves on both
    // edges: a nested reference to this builder (or any builder whose
    // synthesis is already in flight) sees the worker ident instead of
    // recursing forever. A failed attempt rolls everything minted during
    // it back, so no dangling worker reference can survive.
    Set<String> before = new LinkedHashSet<>(sinks.keySet());
    int mark = pendingSinks.size();
    sinks.put(fKey, sink);
    Expr pushed = pushTail(src.body(), tail, appendFun, fKey, src.args().size(),
        sink);
    if (pushed == null) {
      sinks.keySet().retainAll(before);
      while (pendingSinks.size() > mark) {
        pendingSinks.remove(pendingSinks.size() - 1);
      }
      return null;
    }
    List<Binder> sargs = new ArrayList<>(src.args());
    sargs.add(new Binder(tail, List.of(Rep.LIFTED), false));
    Closure sc = new Closure("reentrant", src.ccs(), List.of(),
        List.copyOf(sargs), pushed, src.typeReps(), src.deadEnd());
    Bind sb = new Bind(new Binder(sink, fb.binder().reps(), false), sc);
    Integer gi = topGroupIdx.get(fKey);
    if (gi == null) {
      sinks.keySet().retainAll(before);
      while (pendingSinks.size() > mark) {
        pendingSinks.remove(pendingSinks.size() - 1);
      }
      return null;
    }
    pendingSinks.add(new PendingSink(gi, sb));
    sinkKeys.add(sink.key());
    taken.add(sink.key());
    return sink;
  }

  /**
   * Every referenced key that is neither top-level nor external must be
   * listed in a nested closure's {@code free} (heap-capture soundness).
   */
  private List<Ident> captureFor(List<Ident> refs) {
    // S2: deduplicate (y == z, or the same local twice) and drop
    // top-level/external idents so Closure.free() never holds duplicate or
    // non-local entries (JstgVerify rule 3).
    LinkedHashSet<String> seen = new LinkedHashSet<>();
    List<Ident> out = new ArrayList<>();
    for (Ident id : refs) {
      if (id.module() == null && !topBinds.containsKey(id.key()) && !exts.containsKey(id.key())
          && seen.add(id.key())) {
        out.add(id);
      }
    }
    return List.copyOf(out);
  }

  /**
   * A closed static string behind a top-level 0-argument closure: either raw
   * static {@code bytes} (an {@code unpackCString#} /
   * {@code unpackCStringUtf8#} body, needing {@code C#} boxing when
   * materialized) or already-typed cons-cell {@code heads} (a {@code (:)} /
   * {@code ConRhs} chain whose heads are literals or top-level/external
   * references, reusable verbatim).
   */
  private record StaticStr(byte[] bytes, List<Arg> heads) {
    int size() {
      return bytes != null ? bytes.length : heads.size();
    }
  }

  /** Longest static chain accepted by {@link #extractClosedStaticChars}. */
  private static final int MAX_STATIC_LINKS = 64;

  /**
   * Static bytes behind an argument: printable ASCII only (same alphabet as
   * {@link #validBytes}), but chains up to {@link #MAX_STATIC_LINKS} bytes
   * (the multi-character closed-string CAF case, which materializes through
   * {@link #buildChain} with the same per-character cost model).
   */
  private static boolean validStaticBytes(byte[] bytes) {
    if (bytes == null || bytes.length > MAX_STATIC_LINKS) {
      return false;
    }
    for (byte b : bytes) {
      int u = b & 0xFF;
      if (u == 0x09 || u == 0x0A || u == 0x0D) {
        continue;
      }
      if (u < 0x20 || u > 0x7E) {
        return false;
      }
    }
    return true;
  }

  /**
   * Closed static characters behind {@code id}: a top-level 0-argument
   * closure with empty {@code free} whose body is an
   * {@code unpackCString#} / {@code unpackCStringUtf8#} application on
   * static bytes (at most {@link #MAX_STATIC_LINKS}), a bare-variable
   * redirection to another such closure (depth-capped), a {@code (:)}
   * {@link ConE} cell, or a non-recursive {@link LetE} of {@code (:)}
   * {@link ConRhs} cells ending in a nil reference, where every head is a
   * {@link LitArg} or a top-level/external {@link VarArg} (no local
   * captures). Returns {@code null} fail-closed on any other shape.
   */
  private StaticStr extractClosedStaticChars(Ident id) {
    return extractClosedStaticChars(id, 0);
  }

  private StaticStr extractClosedStaticChars(Ident id, int depth) {
    if (id == null || depth > 8) {
      return null;
    }
    Bind b = currentTop(id.key());
    if (b == null || !(b.rhs() instanceof Closure zc) || !zc.args().isEmpty()
        || !zc.free().isEmpty()) {
      return null;
    }
    Expr body = zc.body();
    if (body instanceof App u && u.args().size() == 1
        && ("unpackCString#".equals(u.fun().name())
            || "unpackCStringUtf8#".equals(u.fun().name()))) {
      External eu = exts.get(u.fun().key());
      if (eu == null || eu.arity() != 1) {
        return null;
      }
      byte[] bytes = resolveBytes(u.args().get(0));
      if (bytes != null && validStaticBytes(bytes)) {
        return new StaticStr(bytes.clone(), null);
      }
      return null;
    }
    if (body instanceof App v && v.args().isEmpty()
        && !v.fun().key().equals(id.key())) {
      return extractClosedStaticChars(v.fun(), depth + 1);
    }
    if (body instanceof ConE c && consColon != null
        && c.con().key().equals(consColon.key()) && c.args().size() == 2
        && c.args().get(1) instanceof VarArg tl
        && isNilRef(tl.id().key()) && checkStaticHead(c.args().get(0))) {
      return new StaticStr(null, List.of(c.args().get(0)));
    }
    if (body instanceof LetE l && !l.rec()) {
      List<Arg> heads = chainHeadsFromLet(l);
      if (heads != null) {
        return new StaticStr(null, heads);
      }
    }
    return null;
  }

  /** A chain head reusable verbatim: literal, or top-level/external. */
  private boolean checkStaticHead(Arg h) {
    if (h instanceof LitArg) {
      return true;
    }
    if (h instanceof VarArg v) {
      return topBinds.containsKey(v.id().key()) || exts.containsKey(v.id().key());
    }
    return false;
  }

  /**
   * A {@code (:)} link head reusable for materialization: either an argument
   * satisfying {@link #checkStaticHead} (a literal or a top-level/external
   * reference, reusable verbatim), or a {@code C#} char-box cell bound in the
   * same let nest whose single argument is a {@code char} {@link LitArg}
   * (a {@link #buildChain} {@code cbs_h} bind, whose literal is extracted so
   * {@link #buildArgChain} can mint a fresh box). Returns {@code null}
   * fail-closed on any other shape.
   */
  private Arg resolveChainHead(Map<String, Bind> byKey, Arg h) {
    if (checkStaticHead(h)) {
      return h;
    }
    if (h instanceof VarArg v && conChar != null) {
      Bind hb = byKey.get(v.id().key());
      if (hb != null && hb.rhs() instanceof ConRhs hr
          && hr.con().key().equals(conChar.key()) && hr.args().size() == 1
          && hr.args().get(0) instanceof LitArg lit
          && "char".equals(lit.lit().kind())) {
        return hr.args().get(0);
      }
    }
    return null;
  }

  /**
   * Ordered heads of a non-recursive {@link LetE} nest of {@code (:)}
   * {@link ConRhs} cells ending in a nil reference (at most
   * {@link #MAX_STATIC_LINKS} links), or a singleton {@code (:)}
   * {@link ConE} body over such cells. Nested single-bind {@link LetE}
   * levels (the {@link #buildChain} {@code cbs_h}/{@code cbs_c} shape, whose
   * body is {@code App(headCell, [])} rather than a {@code ConE}) are
   * flattened first; every link head must satisfy {@link #resolveChainHead}
   * (verbatim heads or {@code C#}-boxed character literals). Returns
   * {@code null} fail-closed on any other shape (duplicate binders, local
   * captures, cycles, over-long chains, recursive or escaping levels).
   */
  private List<Arg> chainHeadsFromLet(LetE l) {
    if (consColon == null) {
      return null;
    }
    Map<String, Bind> byKey = new LinkedHashMap<>();
    Expr body = l;
    int levels = 0;
    while (body instanceof LetE nl) {
      if (nl.rec() || nl.noEscape()) {
        return null;
      }
      if (++levels > 2 * MAX_STATIC_LINKS + 1) {
        return null;
      }
      for (Bind b : nl.binds()) {
        if (byKey.put(b.binder().id().key(), b) != null) {
          return null;
        }
      }
      body = nl.body();
    }
    List<Arg> heads = new ArrayList<>();
    String cur;
    if (body instanceof App a && a.args().isEmpty()) {
      if (isNilRef(a.fun().key())) {
        return List.of();
      }
      cur = a.fun().key();
    } else if (body instanceof ConE c && c.con().key().equals(consColon.key())
        && c.args().size() == 2 && resolveChainHead(byKey, c.args().get(0)) != null
        && c.args().get(1) instanceof VarArg nv) {
      heads.add(resolveChainHead(byKey, c.args().get(0)));
      if (isNilRef(nv.id().key())) {
        return List.copyOf(heads);
      }
      cur = nv.id().key();
    } else {
      return null;
    }
    Set<String> seen = new LinkedHashSet<>();
    seen.add(cur);
    while (true) {
      if (heads.size() >= MAX_STATIC_LINKS) {
        return null;
      }
      Bind b = byKey.get(cur);
      if (b == null || !(b.rhs() instanceof ConRhs cr)
          || !cr.con().key().equals(consColon.key()) || cr.args().size() != 2
          || !(cr.args().get(1) instanceof VarArg nx)) {
        return null;
      }
      Arg head = resolveChainHead(byKey, cr.args().get(0));
      if (head == null) {
        return null;
      }
      heads.add(head);
      String nk = nx.id().key();
      if (isNilRef(nk)) {
        return List.copyOf(heads);
      }
      if (!seen.add(nk)) {
        return null;
      }
      cur = nk;
    }
  }

  /**
   * A cons chain over already-typed {@code heads} ending on {@code tail}
   * (the {@link #buildChain} analogue for {@link StaticStr} head lists).
   * Verbatim heads (literals of other kinds, top-level/external references)
   * are reused as-is so no re-typing judgment is needed; {@code char}
   * {@link LitArg} heads (extracted from {@code C#} box binds by
   * {@link #resolveChainHead}) reuse the module-interned {@code C#} box via
   * {@link #internCharLit}, since a {@code (:)} cell over {@code [Char]}
   * takes a boxed {@code Char} head, never a raw literal.
   */
  private Expr buildArgChain(List<Arg> heads, VarArg tail) {
    int n = heads.size();
    if (n == 0) {
      return new App(tail.id(), List.of());
    }
    if (consColon == null) {
      return null;
    }
    List<Arg> eff = new ArrayList<>(n);
    for (Arg h : heads) {
      if (h instanceof LitArg la && "char".equals(la.lit().kind())) {
        if (conChar == null) {
          return null;
        }
        eff.add(new VarArg(internCharLit(la.lit())));
      } else {
        eff.add(h);
      }
    }
    Expr out;
    if (n == 1) {
      out = new ConE(consColon, List.of(eff.get(0), new VarArg(tail.id())),
          List.of());
    } else {
      List<Ident> cells = new ArrayList<>(n);
      for (int i = 0; i < n; i++) {
        cells.add(freshLocal("cbs_c"));
      }
      out = new App(cells.get(0), List.of());
      for (int i = 0; i < n; i++) {
        Arg next = (i == n - 1) ? new VarArg(tail.id()) : new VarArg(cells.get(i + 1));
        Bind cell = new Bind(new Binder(cells.get(i), List.of(Rep.LIFTED), false),
            new ConRhs("current", consColon, List.of(eff.get(i), next), List.of()));
        out = new LetE(false, false, List.of(cell), out);
      }
    }
    return out;
  }

  /**
   * Binds for {@code w} as a closed static string ending on {@code tail}: a
   * pure {@link ConRhs} {@code (:)} cons-cell chain (zero {@link Closure} /
   * {@code Thunk}) whenever {@link #consColon} is present and every head is
   * an atomic {@link Arg} (a {@code char} {@link LitArg} via {@link
   * #internCharLit}, raw {@code bytes}, another literal verbatim, or a
   * top-level/external reference verbatim). Ordered tail-most-cell first so
   * {@link #wrapNonRecLets} nests every {@link VarArg} strictly in scope.
   * Returns {@code null} fail-closed (caller keeps the single-entry {@link
   * Closure} fallback) when either constructor is missing, the string is
   * empty, or a head is non-atomic.
   */
  private List<Bind> staticBindsForTail(Ident w, StaticStr st, Ident tail) {
    if (consColon == null || conChar == null) {
      return null;
    }
    List<Arg> heads = new ArrayList<>();
    if (st.bytes() != null) {
      for (byte b : st.bytes()) {
        heads.add(new VarArg(internCharLit(charLitOf(b & 0xFF))));
      }
    } else if (st.heads() != null) {
      for (Arg h : st.heads()) {
        if (h instanceof LitArg la && "char".equals(la.lit().kind())) {
          heads.add(new VarArg(internCharLit(la.lit())));
        } else if (h instanceof LitArg) {
          heads.add(h);
        } else if (h instanceof VarArg v
            && (topBinds.containsKey(v.id().key()) || exts.containsKey(v.id().key()))) {
          heads.add(h);
        } else {
          return null;
        }
      }
    } else {
      return null;
    }
    int m = heads.size();
    if (m < 1) {
      return null;
    }
    List<Bind> binds = new ArrayList<>(m);
    if (m == 1) {
      binds.add(new Bind(liftedBinder(w),
          new ConRhs("current", consColon,
              List.of(heads.get(0), new VarArg(tail)), List.of())));
      return binds;
    }
    List<Ident> cells = new ArrayList<>(m - 1);
    for (int i = 1; i < m; i++) {
      cells.add(freshLocal("cbs_c"));
    }
    binds.add(new Bind(liftedBinder(cells.get(m - 2)),
        new ConRhs("current", consColon,
            List.of(heads.get(m - 1), new VarArg(tail)), List.of())));
    for (int i = m - 2; i >= 1; i--) {
      binds.add(new Bind(liftedBinder(cells.get(i - 1)),
          new ConRhs("current", consColon,
              List.of(heads.get(i), new VarArg(cells.get(i))), List.of())));
    }
    binds.add(new Bind(liftedBinder(w),
        new ConRhs("current", consColon,
            List.of(heads.get(0), new VarArg(cells.get(0))), List.of())));
    return binds;
  }

  /**
   * Wrap {@code body} in one non-recursive {@link LetE} per bind so {@code
   * binds.get(0)} is outermost and {@code binds.get(binds.size() - 1)} is
   * innermost around {@code body}.
   */
  private static Expr wrapNonRecLets(List<Bind> binds, Expr body) {
    Expr out = body;
    for (int i = binds.size() - 1; i >= 0; i--) {
      out = new LetE(false, false, List.of(binds.get(i)), out);
    }
    return out;
  }

  /**
   * Compose an outer {@code tail} through a sink-worker call
   * {@code s(a_1, ..., a_{k-1}, innerTail)}: nil threads directly, a closed
   * static inner tail unrolls onto the outer tail with zero appends, and any
   * other inner tail floats one single-entry {@code ++} thunk over the
   * worker call. Returns {@code null} fail-closed when the tail already
   * occurs in the call (no threading is sound there) or when no composition
   * applies.
   */
  private Expr composeSinkTail(App a, Ident innerTail, Ident tail, Ident appendFun) {
    if (a.fun().key().equals(tail.key())) {
      return null;
    }
    for (Arg fa : a.args()) {
      if (fa instanceof VarArg v && v.id().key().equals(tail.key())) {
        return null;
      }
    }
    List<Arg> prefix = new ArrayList<>(a.args().subList(0, a.args().size() - 1));
    if (isNilRef(innerTail.key())) {
      List<Arg> nargs = new ArrayList<>(prefix);
      nargs.add(new VarArg(tail));
      return new App(a.fun(), List.copyOf(nargs));
    }
    Ident w = freshLocal("cbs_w");
    List<Bind> wb;
    StaticStr st = extractClosedStaticChars(innerTail);
    if (st != null) {
      // Wave 34N: pure ConRhs cons-cell chain (zero Closure/Thunk).
      wb = staticBindsForTail(w, st, tail);
      if (wb == null) {
        // Legacy single-entry Closure fallback, kept only for a missing
        // constructor; any other refusal stays a refusal.
        if (consColon != null && conChar != null) {
          return null;
        }
        Expr chain = st.bytes() != null ? buildChain(st.bytes(), new VarArg(tail))
            : buildArgChain(st.heads(), new VarArg(tail));
        if (chain == null) {
          return null;
        }
        List<Ident> free = new ArrayList<>();
        free.add(tail);
        if (st.heads() != null) {
          for (Arg h : st.heads()) {
            if (h instanceof VarArg v) {
              free.add(v.id());
            }
          }
        }
        Closure wc = new Closure("single-entry", "current", captureFor(free), List.of(),
            chain, List.of(Rep.LIFTED), false);
        wb = List.of(new Bind(new Binder(w, List.of(Rep.LIFTED), false), wc));
      }
    } else {
      Closure wc = new Closure("single-entry", "current",
          captureFor(List.of(innerTail, tail)), List.of(),
          new App(appendFun,
              List.of(new VarArg(innerTail), new VarArg(tail))),
          List.of(Rep.LIFTED), false);
      wb = List.of(new Bind(new Binder(w, List.of(Rep.LIFTED), false), wc));
    }
    List<Arg> nargs = new ArrayList<>(prefix);
    nargs.add(new VarArg(w));
    return wrapNonRecLets(wb, new App(a.fun(), List.copyOf(nargs)));
  }

  /**
   * Push a trailing {@code ++ tail} into a builder return position, so the
   * synthesized worker computes {@code R ++ tail} with no outer spine copy.
   * Returns {@code null} fail-closed on any unhandled shape.
   *
   * <p>Note [Unpack-append fusion]
   *
   * <p>The arity-only {@code isUnpackFun} test also matches arbitrary
   * imported functions, so both unpack arms below are restricted to the
   * genuine unpack primop names: {@code unpackCString#} /
   * {@code unpackCStringUtf8#} (1 argument) and
   * {@code unpackAppendCString#} / {@code unpackAppendCStringUtf8#}
   * (2 arguments). Anything else falls through to the cross-builder edge
   * and, when that refuses, to the cold-arm float
   * ({@code let w = a in w ++ tail}), which denotes {@code a ++ tail} for
   * any {@code a}. This matters in both directions: a non-append
   * 1-argument import in a return position used to veto the whole worker,
   * and a non-append 2-argument import (such as a mapped list producer)
   * used to have the tail threaded through its second argument, which is
   * unsound outside the append primops.
   *
   * <p>A non-static 1-argument unpack leaf fuses into its sibling append
   * primop: {@code unpackCString# s ++ tail} is by definition
   * {@code unpackAppendCString# s tail} (likewise {@code Utf8}), with the
   * tail passed unevaluated exactly as the 2-argument arm threads it, so
   * forcing order is unchanged (the unpacked spine is demanded before the
   * tail, never after). When the sibling is absent from this module the
   * arm falls through to the cold float instead of refusing.
   */
  private static boolean isUnpackCStringName(String name) {
    return "unpackCString#".equals(name) || "unpackCStringUtf8#".equals(name);
  }

  private static boolean isUnpackAppendName(String name) {
    return "unpackAppendCString#".equals(name) || "unpackAppendCStringUtf8#".equals(name);
  }

  /**
   * The 2-argument append sibling of a 1-argument unpack primop in this
   * module ({@code unpackCString#} to {@code unpackAppendCString#},
   * {@code unpackCStringUtf8#} to {@code unpackAppendCStringUtf8#}), or
   * {@code null} when the module never imports it. See Note [Unpack-append
   * fusion].
   */
  private Ident findUnpackAppendSibling(String unpack1Name) {
    String want = "unpackCStringUtf8#".equals(unpack1Name)
        ? "unpackAppendCStringUtf8#"
        : "unpackAppendCString#";
    for (External e : exts.values()) {
      if (want.equals(e.id().name()) && e.arity() == 2) {
        return e.id();
      }
    }
    return null;
  }

  private Expr pushTail(Expr r, Ident tail, Ident appendFun, String fKey,
      int arity, Ident sink) {
    return pushTail(r, tail, appendFun, fKey, arity, sink, Map.of());
  }

  private Expr pushTail(Expr r, Ident tail, Ident appendFun, String fKey,
      int arity, Ident sink, Map<String, Integer> noEscapeArity) {
    if (r instanceof App a) {
      Integer joinArity = noEscapeArity.get(a.fun().key());
      if (joinArity != null) {
        if (a.args().size() != joinArity) {
          return null;
        }
        for (Arg fa : a.args()) {
          if (fa instanceof VarArg v && noEscapeArity.containsKey(v.id().key())) {
            return null;
          }
        }
        return a;
      }
      for (Arg fa : a.args()) {
        if (fa instanceof VarArg v && noEscapeArity.containsKey(v.id().key())) {
          return null;
        }
      }
      if (a.args().isEmpty()) {
        // A bare variable return is a nullary application in JSTG.
        if (isNilRef(a.fun().key())) {
          return new App(tail, List.of());
        }
        // (a) The variable names a closed static string (a 1-char
        // {@code z = ch : []} cell, a multi-character unpack CAF such as
        // {@code "null"} / {@code "false"} / {@code "true"}, or a
        // {@code (:)} chain over literals and top-level references): unroll
        // it directly onto {@code tail} with no intermediate cell for the
        // singleton case and no append in any case.
        StaticStr st = extractClosedStaticChars(a.fun());
        if (st != null) {
          Expr chain = st.bytes() != null ? buildChain(st.bytes(), new VarArg(tail))
              : buildArgChain(st.heads(), new VarArg(tail));
          if (chain != null) {
            return chain;
          }
        }
        return new App(appendFun,
            List.of(new VarArg(a.fun()), new VarArg(tail)));
      }
      if (a.fun().key().equals(fKey) && a.args().size() == arity) {
        List<Arg> nargs = new ArrayList<>(a.args());
        nargs.add(new VarArg(tail));
        return new App(sink, List.copyOf(nargs));
      }
      if (isAppendFun(a) && a.args().size() == 2
          && a.args().get(0) instanceof VarArg p
          && a.args().get(1) instanceof VarArg q) {
        if (isNilRef(p.id().key())) {
          return new App(appendFun, List.of(new VarArg(q.id()), new VarArg(tail)));
        }
        if (isNilRef(q.id().key())) {
          return new App(appendFun, List.of(new VarArg(p.id()), new VarArg(tail)));
        }
        Ident w = freshLocal("cbs_w");
        Closure wc = new Closure("updatable", "current",
            captureFor(List.of(q.id(), tail)),
            List.of(),
            new App(appendFun, List.of(new VarArg(q.id()), new VarArg(tail))),
            List.of(Rep.LIFTED), false);
        Bind wb = new Bind(new Binder(w, List.of(Rep.LIFTED), false), wc);
        Expr inner = new App(appendFun,
            List.of(new VarArg(p.id()), new VarArg(w)));
        return new LetE(false, false, List.of(wb), inner);
      }
      // See Note [Unpack-append fusion].
      if (isUnpackFun(a, 1) && a.args().size() == 1
          && isUnpackCStringName(a.fun().name())) {
        // A static-string leaf unrolls directly onto the tail: the prefix
        // cells are allocated once, already threaded, with no outer copy.
        byte[] bytes = resolveBytes(a.args().get(0));
        if (bytes != null && validBytes(bytes)) {
          Expr chain = buildChain(bytes, new VarArg(tail));
          if (chain != null) {
            return chain;
          }
        }
        // See Note [UTF-8 builder sink widening]: a strictly valid UTF-8
        // static under the Utf8 primop unrolls per code point directly
        // onto the tail, ahead of the append-sibling fusion below.
        if ("unpackCStringUtf8#".equals(a.fun().name())) {
          int[] cps = decodeUtf8Strict(bytes);
          if (cps != null) {
            Expr chain = buildChainCodePoints(cps, new VarArg(tail));
            if (chain != null) {
              return chain;
            }
          }
        }
        // A non-static leaf fuses into the sibling append primop, which is
        // denotationally the outer append already:
        // `unpackCString# s ++ tail` is `unpackAppendCString# s tail`
        // (likewise `Utf8`), with the tail passed unevaluated exactly like
        // the 2-argument arm threads it. Without a sibling in this module
        // the arm falls through to the cross-builder/cold-float path below
        // instead of vetoing the whole worker.
        Ident append2 = findUnpackAppendSibling(a.fun().name());
        if (append2 != null) {
          return new App(append2, List.of(a.args().get(0), new VarArg(tail)));
        }
      }
      if (isUnpackFun(a, 2) && a.args().size() == 2
          && isUnpackAppendName(a.fun().name())
          && a.args().get(1) instanceof VarArg rest) {
        // Prefix cells unrolled onto (rest ++ tail); the fresh thunk keeps
        // laziness (rest is untouched until the prefix is consumed) while
        // the deep-sink step below folds it away when rest is a builder.
        byte[] bytes = resolveBytes(a.args().get(0));
        if (bytes != null && validBytes(bytes) && consColon != null && conChar != null) {
          if (isNilRef(rest.id().key())
              || rest.id().key().equals(tail.key())) {
            return buildChain(bytes, new VarArg(tail));
          }
          Ident w = freshLocal("cbs_w");
          Closure wc = new Closure("updatable", "current",
              captureFor(List.of(rest.id(), tail)),
              List.of(),
              new App(appendFun,
                  List.of(new VarArg(rest.id()), new VarArg(tail))),
              List.of(Rep.LIFTED), false);
          Bind wb = new Bind(new Binder(w, List.of(Rep.LIFTED), false), wc);
          return new LetE(false, false, List.of(wb),
              buildChain(bytes, new VarArg(w)));
        }
        // See Note [UTF-8 builder sink widening]: same per-code-point
        // unroll for a strictly valid UTF-8 prefix under the Utf8 primop.
        if ("unpackAppendCStringUtf8#".equals(a.fun().name())
            && consColon != null && conChar != null) {
          int[] cps = decodeUtf8Strict(bytes);
          if (cps != null) {
            if (isNilRef(rest.id().key())
                || rest.id().key().equals(tail.key())) {
              return buildChainCodePoints(cps, new VarArg(tail));
            }
            Ident w = freshLocal("cbs_w");
            Closure wc = new Closure("updatable", "current",
                captureFor(List.of(rest.id(), tail)),
                List.of(),
                new App(appendFun,
                    List.of(new VarArg(rest.id()), new VarArg(tail))),
                List.of(Rep.LIFTED), false);
            Bind wb = new Bind(new Binder(w, List.of(Rep.LIFTED), false), wc);
            return new LetE(false, false, List.of(wb),
                buildChainCodePoints(cps, new VarArg(w)));
          }
        }
        // Non-static prefix: still thread the tail through the rest, so
        // the outer copy disappears even though the prefix stays packed.
        if (isNilRef(rest.id().key())) {
          return new App(a.fun(), List.of(a.args().get(0), new VarArg(tail)));
        }
        Ident w = freshLocal("cbs_w");
        Closure wc = new Closure("updatable", "current",
            captureFor(List.of(rest.id(), tail)),
            List.of(),
            new App(appendFun,
                List.of(new VarArg(rest.id()), new VarArg(tail))),
            List.of(Rep.LIFTED), false);
        Bind wb = new Bind(new Binder(w, List.of(Rep.LIFTED), false), wc);
        return new LetE(false, false, List.of(wb),
            new App(a.fun(), List.of(a.args().get(0), new VarArg(w))));
      }
      if (!a.fun().key().equals(fKey) || a.args().size() != arity) {
        // Cross-builder edge: another sinkable builder's result appended
        // to this tail is that builder's worker applied to the tail.
        // Pre-registration in ensureSink resolves mutual recursion; the
        // tail ident itself is never sunk through (it is already a tail).
        boolean hitsTail = false;
        for (Arg fa : a.args()) {
          if (fa instanceof VarArg v && v.id().key().equals(tail.key())) {
            hitsTail = true;
            break;
          }
        }
        if (!hitsTail) {
          Ident gs = ensureSink(a, appendFun);
          if (gs != null) {
            List<Arg> nargs = new ArrayList<>(a.args());
            nargs.add(new VarArg(tail));
            return new App(gs, List.copyOf(nargs));
          }
        }
      }
      // Tail composition through an already-synthesized sink worker: a call
      // {@code s(a_1, ..., a_{k-1}, innerTail)} whose last parameter is the
      // worker's explicit tail continuation threads the outer tail through
      // that continuation, so {@code s(..., innerTail) ++ tail} denotes
      // {@code s(..., w)} with {@code w = innerTail ++ tail}. A nil inner
      // tail threads directly; a closed static inner tail (such as
      // {@code "]"} or {@code "}"}) unrolls onto the outer tail with zero
      // appends; anything else floats one {@code ++} thunk that the
      // deep-sink step folds away when the inner tail is itself a builder.
      if (sinkKeys.contains(a.fun().key()) && !a.args().isEmpty()
          && a.args().get(a.args().size() - 1) instanceof VarArg innerTail) {
        Expr composed = composeSinkTail(a, innerTail.id(), tail, appendFun);
        if (composed != null) {
          return composed;
        }
      }
      // Cold-arm fallback: a fully applied foreign call, primop wrapper, or
      // external helper returning {@code [Char]} cannot sink, but must not
      // veto the whole builder. Float it over the tail instead:
      // {@code let w = a in w ++ tail} denotes {@code a ++ tail} exactly
      // (the updatable thunk is forced immediately by {@code ++}, before
      // the tail is ever demanded), so hot arms still sink with zero copies.
      boolean hitsTailArg = a.fun().key().equals(tail.key());
      if (!hitsTailArg) {
        for (Arg fa : a.args()) {
          if (fa instanceof VarArg v && v.id().key().equals(tail.key())) {
            hitsTailArg = true;
            break;
          }
        }
      }
      if (hitsTailArg) {
        return null;
      }
      Ident w = freshLocal("cbs_w");
      List<Ident> refs = new ArrayList<>();
      refs.add(a.fun());
      for (Arg fa : a.args()) {
        if (fa instanceof VarArg v) {
          refs.add(v.id());
        }
      }
      Closure wc = new Closure("updatable", "current", captureFor(refs), List.of(), a,
          List.of(Rep.LIFTED), false);
      Bind wb = new Bind(new Binder(w, List.of(Rep.LIFTED), false), wc);
      return new LetE(false, false, List.of(wb),
          new App(appendFun, List.of(new VarArg(w), new VarArg(tail))));
    }
    if (r instanceof ConE c) {
      // A nil base case returns with the tail directly: {@code [] ++ tail}
      // is exactly {@code tail} (no forcing either way). This must precede
      // the cons check: a {@code []} constructor is not a {@code :} cell.
      if (isNilCon(c.con()) && c.args().isEmpty()) {
        return new App(tail, List.of());
      }
      if (consColon == null || !c.con().key().equals(consColon.key())
          || c.args().size() != 2 || !(c.args().get(1) instanceof VarArg tl)) {
        return null;
      }
      for (Arg ca : c.args()) {
        if (ca instanceof VarArg v && noEscapeArity.containsKey(v.id().key())) {
          return null;
        }
      }
      if (isNilRef(tl.id().key())) {
        return new ConE(c.con(),
            List.of(c.args().get(0), new VarArg(tail)), c.argReps());
      }
      Ident w = freshLocal("cbs_w");
      Closure wc = new Closure("updatable", "current",
          captureFor(List.of(tl.id(), tail)),
          List.of(),
          new App(appendFun, List.of(new VarArg(tl.id()), new VarArg(tail))),
          List.of(Rep.LIFTED), false);
      Bind wb = new Bind(new Binder(w, List.of(Rep.LIFTED), false), wc);
      Expr inner = new ConE(c.con(), List.of(c.args().get(0), new VarArg(w)),
          c.argReps());
      return new LetE(false, false, List.of(wb), inner);
    }
    if (r instanceof CaseE c) {
      String cbKey = c.binder().id().key();
      if (cbKey.equals(tail.key()) || cbKey.equals(fKey) || noEscapeArity.containsKey(cbKey)) {
        return null;
      }
      List<Alt> alts = new ArrayList<>();
      for (Alt a : c.alts()) {
        for (Binder bd : a.binders()) {
          String bdk = bd.id().key();
          if (bdk.equals(tail.key()) || bdk.equals(fKey) || noEscapeArity.containsKey(bdk)) {
            return null;
          }
        }
        Expr pr = pushTail(a.rhs(), tail, appendFun, fKey, arity, sink, noEscapeArity);
        if (pr == null) {
          return null;
        }
        alts.add(pr == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), pr));
      }
      return new CaseE(c.scrut(), c.binder(), c.altType(), List.copyOf(alts));
    }
    if (r instanceof LetE l) {
      if (l.noEscape()) {
        Map<String, Integer> bodyNoEscape = new LinkedHashMap<>(noEscapeArity);
        for (Bind jb : l.binds()) {
          String jbk = jb.binder().id().key();
          if (jbk.equals(tail.key()) || jbk.equals(fKey) || noEscapeArity.containsKey(jbk)) {
            return null;
          }
          if (!(jb.rhs() instanceof Closure jc) || !"jumped-to".equals(jc.update())) {
            return null;
          }
          for (Binder p : jc.args()) {
            String pk = p.id().key();
            if (pk.equals(tail.key()) || pk.equals(fKey) || noEscapeArity.containsKey(pk)) {
              return null;
            }
          }
          bodyNoEscape.put(jbk, jc.args().size());
        }
        Map<String, Integer> rhsNoEscape = l.rec() ? bodyNoEscape : noEscapeArity;
        List<Bind> newBinds = new ArrayList<>(l.binds().size());
        for (Bind jb : l.binds()) {
          Closure jc = (Closure) jb.rhs();
          for (Binder p : jc.args()) {
            if (rhsNoEscape.containsKey(p.id().key())) {
              return null;
            }
          }
          Expr pjb = pushTail(jc.body(), tail, appendFun, fKey, arity, sink, rhsNoEscape);
          if (pjb == null) {
            return null;
          }
          List<Ident> jFree = new ArrayList<>(jc.free());
          jFree.add(tail);
          newBinds.add(new Bind(jb.binder(),
              new Closure(jc.update(), jc.ccs(), captureFor(jFree), jc.args(), pjb,
                  jc.typeReps(), jc.deadEnd())));
        }
        Expr pb = pushTail(l.body(), tail, appendFun, fKey, arity, sink, bodyNoEscape);
        if (pb == null) {
          return null;
        }
        return new LetE(true, l.rec(), List.copyOf(newBinds), pb);
      }
      for (Bind sb : l.binds()) {
        String sbk = sb.binder().id().key();
        if (sbk.equals(tail.key()) || sbk.equals(fKey) || noEscapeArity.containsKey(sbk)) {
          return null;
        }
      }
      Expr rec = tryPushTailConsRec(l, tail, fKey, arity, sink);
      if (rec != null) {
        return rec;
      }
      Expr pb = pushTail(l.body(), tail, appendFun, fKey, arity, sink, noEscapeArity);
      if (pb == null) {
        return null;
      }
      if (pb == l.body()) {
        return l;
      }
      LetE rebuilt = new LetE(l.noEscape(), l.rec(), l.binds(), pb);
      if (l.rec()) {
        return rebuilt;
      }
      return deepSinkLets(rebuilt, tail, appendFun);
    }
    if (r instanceof TickE t) {
      Expr pb = pushTail(t.body(), tail, appendFun, fKey, arity, sink, noEscapeArity);
      if (pb == null) {
        return null;
      }
      return new TickE(t.tick(), pb);
    }
    return null;
  }

  /**
   * (b) Recursive cons-tail: when a builder body is a non-recursive let
   * (possibly a nest of them, as {@link #buildChain} emits) whose body is a
   * pure chain of {@code (:)} cells (a {@link ConE} head link, or an
   * {@code App(headCell, [])} head link bound in the nest, then
   * {@link ConRhs} links through the binds) ending in a variable bound to a
   * 0-arg {@code f(recArgs)} tail call, rewrite that tail bind to
   * {@code f_sink(recArgs..., tail)}. Auxiliary {@code C#} char-box binds
   * stay untouched. Semantics:
   * {@code (h1 : ... : f(ys)) ++ tail === h1 : ... : f_sink(ys, tail)} —
   * lazy and bottom-preserving with zero {@code ++} spine copy.
   */
  private Expr tryPushTailConsRec(LetE l, Ident tail, String fKey, int arity,
      Ident sink) {
    if (l.noEscape() || l.rec() || consColon == null) {
      return null;
    }
    // Flatten the buildChain nest: every level must be non-recursive and
    // non-escaping; duplicate binders refuse the site.
    Map<String, Bind> byKey = new LinkedHashMap<>();
    Expr finalBody = l;
    int levels = 0;
    while (finalBody instanceof LetE nl) {
      if (nl.rec() || nl.noEscape()) {
        return null;
      }
      if (++levels > 2 * MAX_STATIC_LINKS + 2) {
        return null;
      }
      for (Bind b : nl.binds()) {
        if (byKey.put(b.binder().id().key(), b) != null) {
          return null;
        }
      }
      finalBody = nl.body();
    }
    // The new tail parameter must not be captured by the let, and the
    // builder key must resolve to the builder itself, not a local shadow.
    for (String sk : byKey.keySet()) {
      if (sk.equals(tail.key()) || sk.equals(fKey)) {
        return null;
      }
    }
    String need;
    List<String> links = new ArrayList<>();
    Set<String> seen = new LinkedHashSet<>();
    if (finalBody instanceof ConE head && head.con().key().equals(consColon.key())
        && head.args().size() == 2 && head.args().get(1) instanceof VarArg ht) {
      seen.add(head.args().get(0) instanceof VarArg hv ? hv.id().key() : "");
      need = ht.id().key();
    } else if (finalBody instanceof App bodyApp && bodyApp.args().isEmpty()
        && !isNilRef(bodyApp.fun().key())) {
      // A buildChain head cell: the body names the first (:) link.
      need = bodyApp.fun().key();
    } else {
      return null;
    }
    while (true) {
      if (!seen.add(need)) {
        return null;
      }
      Bind b = byKey.get(need);
      if (b == null) {
        return null;
      }
      if (b.rhs() instanceof ConRhs cr && cr.con().key().equals(consColon.key())
          && cr.args().size() == 2 && cr.args().get(1) instanceof VarArg nx) {
        links.add(need);
        need = nx.id().key();
        continue;
      }
      if (b.rhs() instanceof Closure cl && cl.args().isEmpty()
          && cl.body() instanceof App f && f.fun().key().equals(fKey)
          && f.args().size() == arity) {
        // Every chain link is used exactly once (as the previous link's
        // tail); the recursive tail the same. Anything else means the
        // chain shares structure the rewrite would duplicate or corrupt.
        // The whole nest is one expression, so count over it directly.
        List<String> chain = new ArrayList<>(links);
        chain.add(need);
        for (String k : chain) {
          if (countUses((Expr) l, k) != 1) {
            return null;
          }
        }
        List<Ident> free = new ArrayList<>(cl.free());
        free.add(tail);
        List<Arg> nargs = new ArrayList<>(f.args());
        nargs.add(new VarArg(tail));
        Closure sunk = new Closure(cl.update(), cl.ccs(),
            captureFor(free), List.of(),
            new App(sink, List.copyOf(nargs)), cl.typeReps(), cl.deadEnd());
        return rebuildNestedTailSunk(l, need, new Bind(b.binder(), sunk));
      }
      return null;
    }
  }

  /**
   * Rebuild a (possibly nested) non-recursive {@link LetE} with the bind
   * named {@code tailKey} replaced by {@code sunk}, preserving every
   * nesting level and all untouched binds (including auxiliary {@code C#}
   * char-box cells) verbatim.
   */
  private Expr rebuildNestedTailSunk(Expr e, String tailKey, Bind sunk) {
    if (e instanceof LetE l) {
      List<Bind> binds = new ArrayList<>();
      for (Bind s : l.binds()) {
        binds.add(s.binder().id().key().equals(tailKey) ? sunk : s);
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds),
          rebuildNestedTailSunk(l.body(), tailKey, sunk));
    }
    return e;
  }

  /**
   * Fold nested {@code let w = v ++ tail in inner} thunks (minted by the
   * append/cons/unpack arms above) into same-group builder binds
   * {@code v = g(gargs)}: the bind becomes {@code g_sink(gargs..., tail)}
   * and {@code w} inlines to {@code v}. Fail-closed on every hazard (other
   * uses of {@code v}, self-reference, shadowing of {@code v} or
   * {@code tail} on the path, unsinkable {@code g}).
   */
  private Expr deepSinkLets(LetE l, Ident tail, Ident appendFun) {
    if (l.noEscape()) {
      return l;
    }
    List<Bind> binds = new ArrayList<>(l.binds());
    for (Bind sb : binds) {
      if (sb.binder().id().key().equals(tail.key())) {
        return l;
      }
    }
    Expr origBody = l.body();
    Expr body = origBody;
    boolean wrappedDirectAppend = false;
    if (origBody instanceof App ua && isAppendFun(ua) && ua.args().size() == 2
        && ua.fun().key().equals(appendFun.key())
        && ua.args().get(0) instanceof VarArg uh
        && ua.args().get(1) instanceof VarArg ut
        && ut.id().key().equals(tail.key())) {
      for (Bind sb : binds) {
        if (sb.binder().id().key().equals(uh.id().key())) {
          Ident wTmp = freshLocal("cbs_w");
          Bind wBind = new Bind(liftedBinder(wTmp),
              new Closure("updatable", "current",
                  captureFor(List.of(uh.id(), tail)), List.of(), ua,
                  List.of(Rep.LIFTED), false));
          body = new LetE(false, false, List.of(wBind), new App(wTmp, List.of()));
          wrappedDirectAppend = true;
          break;
        }
      }
    }
    boolean anyFolded = false;
    // Phase A: cons-cell passthrough (see tryFoldConsCell). A
    // {@code w = s2 ++ tail} sitting over a single-use {@code (:)} cell
    // {@code s2} becomes a tail thunk over the cell tail plus a cell over
    // that thunk, which phase B then folds into the cell tail's builder.
    int guardA = binds.size() + 4;
    boolean changedA = true;
    while (changedA && guardA-- > 0) {
      changedA = false;
      for (int i = 0; i < binds.size(); i++) {
        Expr next = tryFoldConsCell(binds, i, body, tail, appendFun);
        if (next != null) {
          body = next;
          changedA = true;
          anyFolded = true;
          break;
        }
      }
    }
    int guard = binds.size() + 4;
    boolean changed = true;
    while (changed && guard-- > 0) {
      changed = false;
      for (int i = 0; i < binds.size(); i++) {
        Bind b = binds.get(i);
        if (!(b.rhs() instanceof Closure bc) || !bc.args().isEmpty()) {
          continue;
        }
        String vk = b.binder().id().key();
        if (vk.equals(tail.key())) {
          continue;
        }
        if (countUses(bc.body(), vk) != 0) {
          continue;
        }
        int uses = countUses(body, vk);
        for (int j = 0; j < binds.size(); j++) {
          if (j != i) {
            uses += countUses(binds.get(j).rhs(), vk);
          }
        }
        if (uses != 1) {
          continue;
        }
        TailThunk found = findTailThunk(body, vk, tail, appendFun, true);
        if (found == null) {
          continue;
        }
        Set<String> before = new LinkedHashSet<>(sinks.keySet());
        int mark = pendingSinks.size();
        Expr sunkBody = trySunkBody(bc, tail, appendFun);
        if (sunkBody == null) {
          continue;
        }
        Closure sunk = new Closure(bc.update(), bc.ccs(),
            repairedFree(bc, sunkBody, null), List.of(),
            sunkBody, bc.typeReps(), bc.deadEnd());
        binds.set(i, new Bind(b.binder(), sunk));
        Expr inlined = substVar(found.inner(), found.wKey(), b.binder().id());
        if (inlined == null) {
          binds.set(i, b);
          sinks.keySet().retainAll(before);
          while (pendingSinks.size() > mark) {
            pendingSinks.remove(pendingSinks.size() - 1);
          }
          continue;
        }
        Expr rep = replaceAt(body, found.path(), inlined, found.wKey());
        if (rep == null) {
          binds.set(i, b);
          sinks.keySet().retainAll(before);
          while (pendingSinks.size() > mark) {
            pendingSinks.remove(pendingSinks.size() - 1);
          }
          continue;
        }
        // Drop the now-unused alias bind (its other binds stay put).
        body = rep;
        changed = true;
        anyFolded = true;
        break;
      }
    }
    Expr bareFolded = foldBareAppends(binds, body, tail, appendFun);
    if (bareFolded != body) {
      body = bareFolded;
      anyFolded = true;
    }
    if (wrappedDirectAppend && !anyFolded) {
      return l;
    }
    if (binds.isEmpty()) {
      return body;
    }
    return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
  }

  /**
   * Compute the sunk body for a same-group builder bind: a sink-worker
   * call over the builder-call arguments plus the sink tail, tail
   * composition through an already-synthesized worker, or the pushed body
   * of a transparent thunk. Returns null when the bind cannot sink,
   * rolling back any workers minted during the failed attempt. Shared by
   * the deep-sink step above and the bare-append fold below.
   */
  private Expr trySunkBody(Closure bc, Ident tail, Ident appendFun) {
    Set<String> before = new LinkedHashSet<>(sinks.keySet());
    int mark = pendingSinks.size();
    Expr sunkBody = null;
    if (bc.body() instanceof App call) {
      if (sinkKeys.contains(call.fun().key()) && !call.args().isEmpty()
          && call.args().get(call.args().size() - 1) instanceof VarArg innerTail) {
        sunkBody = composeSinkTail(call, innerTail.id(), tail, appendFun);
      } else {
        Ident gs = ensureSink(call, appendFun);
        if (gs != null) {
          List<Arg> nargs = new ArrayList<>(call.args());
          nargs.add(new VarArg(tail));
          sunkBody = new App(gs, List.copyOf(nargs));
        }
      }
    } else if (isTransparentThunk(bc)) {
      sunkBody = pushTail(bc.body(), tail, appendFun, "", -1, null);
    }
    if (sunkBody == null) {
      sinks.keySet().retainAll(before);
      while (pendingSinks.size() > mark) {
        pendingSinks.remove(pendingSinks.size() - 1);
      }
    }
    return sunkBody;
  }

  /**
   * Fold a bare {@code v ++ tail} return position (a case alternative, a
   * tick body, or a transparent-thunk body — never a scrutinee and never
   * under a general closure) into the sunk call for a same-group builder
   * bind {@code v = g(gargs)} with no other use: the bind becomes {@code
   * g_sink(gargs..., tail)} and the append is replaced by the sunk call
   * in place. The deep-sink step above only folds the
   * {@code let w = v ++ tail} thunk shape minted by the push arms; a bare
   * append in an alternative arises from the same push (the nil arm
   * threads the tail directly instead of minting a thunk) and denotes
   * the same value, so the same soundness argument applies: {@code v} is
   * single-use overall, the path is unshadowed, and the bind is sunk by
   * the shared {@link #trySunkBody} computation. Fail-closed on every
   * hazard (other uses of {@code v}, self-reference, shadowing of {@code
   * v} or {@code tail} on the path, unsinkable {@code g}, scrutinee and
   * general-closure positions).
   */
  private Expr foldBareAppends(List<Bind> binds, Expr body, Ident tail,
      Ident appendFun) {
    int guard = binds.size() + 4;
    boolean changed = true;
    while (changed && guard-- > 0) {
      changed = false;
      for (int i = 0; i < binds.size(); i++) {
        Bind b = binds.get(i);
        if (!(b.rhs() instanceof Closure bc) || !bc.args().isEmpty()) {
          continue;
        }
        String vk = b.binder().id().key();
        if (vk.equals(tail.key())) {
          continue;
        }
        if (countUses(bc.body(), vk) != 0) {
          continue;
        }
        int uses = countUses(body, vk);
        for (int j = 0; j < binds.size(); j++) {
          if (j != i) {
            uses += countUses(binds.get(j).rhs(), vk);
          }
        }
        if (uses != 1) {
          continue;
        }
        BareApp found = findBareAppend(body, vk, tail, appendFun,
            new ArrayList<>(), new LinkedHashSet<>());
        if (found == null) {
          continue;
        }
        Set<String> before = new LinkedHashSet<>(sinks.keySet());
        int mark = pendingSinks.size();
        Expr sunkBody = trySunkBody(bc, tail, appendFun);
        if (sunkBody == null) {
          continue;
        }
        Closure sunk = new Closure(bc.update(), bc.ccs(),
            repairedFree(bc, sunkBody, null), List.of(),
            sunkBody, bc.typeReps(), bc.deadEnd());
        binds.set(i, new Bind(b.binder(), sunk));
        Expr rep = replaceAt(body, found.path(), sunkBody, vk);
        if (rep == null) {
          binds.set(i, b);
          sinks.keySet().retainAll(before);
          while (pendingSinks.size() > mark) {
            pendingSinks.remove(pendingSinks.size() - 1);
          }
          continue;
        }
        body = rep;
        // The replaced append was the bind's only observation: when the
        // sunk call mentions it nowhere else the bind is dead, so drop it
        // instead of stranding an unused thunk.
        int left = countUses(rep, vk);
        for (int j = 0; j < binds.size(); j++) {
          if (j != i) {
            left += countUses(binds.get(j).rhs(), vk);
          }
        }
        if (left == 0 && !b.binder().exported()) {
          binds.remove(i);
        }
        changed = true;
        break;
      }
    }
    return body;
  }

  /** A bare {@code v ++ tail} return position plus its path from the body. */
  private record BareApp(List<Step> path) {}

  /**
   * Locate a bare {@code v ++ tail} append in return positions (case
   * alternatives, tick bodies, transparent-thunk bodies, and the let-body
   * spine). Never enters scrutinees, general closure bodies, or
   * constructor/primop arguments; application arguments are atomic by
   * grammar, so an {@link App} node itself is only ever the match. Paths
   * use the same {@link Step} vocabulary as {@link #replaceAt}.
   * Returns null when {@code v} or {@code tail} is rebound on the path.
   */
  private BareApp findBareAppend(Expr e, String vKey, Ident tail, Ident appendFun,
      List<Step> path, Set<String> binders) {
    if (e instanceof App ua) {
      if (isAppendFun(ua) && ua.args().size() == 2
          && ua.fun().key().equals(appendFun.key())
          && ua.args().get(0) instanceof VarArg uh && uh.id().key().equals(vKey)
          && ua.args().get(1) instanceof VarArg ut
          && ut.id().key().equals(tail.key())
          && !binders.contains(vKey) && !binders.contains(tail.key())) {
        return new BareApp(List.copyOf(path));
      }
      return null;
    }
    if (e instanceof LetE l) {
      if (!l.rec() && !l.noEscape()) {
        for (int bi = 0; bi < l.binds().size(); bi++) {
          Bind b = l.binds().get(bi);
          if (b.rhs() instanceof Closure bc && isTransparentThunk(bc)) {
            path.add(new Step(BIND_BODY, bi));
            BareApp inBind = findBareAppend(bc.body(), vKey, tail, appendFun, path, binders);
            path.remove(path.size() - 1);
            if (inBind != null) {
              return inBind;
            }
          }
        }
      }
      List<String> added = new ArrayList<>();
      for (Bind b : l.binds()) {
        if (binders.add(b.binder().id().key())) {
          added.add(b.binder().id().key());
        }
      }
      path.add(new Step(LET_BODY, -1));
      BareApp found = findBareAppend(l.body(), vKey, tail, appendFun, path, binders);
      path.remove(path.size() - 1);
      binders.removeAll(added);
      return found;
    }
    if (e instanceof CaseE c) {
      // Scrutinees stay unfolded (fail closed): only alternative bodies,
      // tick bodies, and the let-body spine complete here.
      boolean addedCb = binders.add(c.binder().id().key());
      for (int i = 0; i < c.alts().size(); i++) {
        Alt a = c.alts().get(i);
        List<String> added = new ArrayList<>();
        for (Binder bd : a.binders()) {
          if (binders.add(bd.id().key())) {
            added.add(bd.id().key());
          }
        }
        path.add(new Step(ALT, i));
        BareApp r = findBareAppend(a.rhs(), vKey, tail, appendFun, path, binders);
        path.remove(path.size() - 1);
        binders.removeAll(added);
        if (r != null) {
          if (addedCb) {
            binders.remove(c.binder().id().key());
          }
          return r;
        }
      }
      if (addedCb) {
        binders.remove(c.binder().id().key());
      }
      return null;
    }
    if (e instanceof TickE t) {
      path.add(new Step(TICK_BODY, -1));
      BareApp s = findBareAppend(t.body(), vKey, tail, appendFun, path, binders);
      path.remove(path.size() - 1);
      return s;
    }
    return null;
  }

  /**
   * Cons-cell passthrough for {@link #deepSinkLets} phase A: when a pushed
   * {@code w = s2 ++ tail} thunk sits over a single-use bind {@code s2}
   * whose right-hand side is a {@code (:)} cell with tail {@code s1} — either
   * a {@link ConRhs} value cell or a thunk {@link Closure} returning a
   * {@link ConE} cell — push the append through the cell:
   * {@code (ch : s1) ++ tail === ch : (s1 ++ tail)}. A fresh
   * {@code w1 = s1 ++ tail} thunk is minted and the cell rebuilt over
   * {@code w1}; the existing builder-call fold then sinks {@code w1} into
   * {@code s1}'s builder. Returns the new body, or null when no fold applies.
   * Fail-closed on every hazard (other uses, self-reference, shadowing of
   * the cell tail or head on the path to the use).
   */
  private Expr tryFoldConsCell(List<Bind> binds, int i, Expr body, Ident tail,
      Ident appendFun) {
    if (consColon == null) {
      return null;
    }
    Bind b = binds.get(i);
    String vk = b.binder().id().key();
    if (vk.equals(tail.key())) {
      return null;
    }
    // Cell shape: head argument, {@code (:)} constructor, tail variable.
    Arg headArg;
    Ident cellCon;
    String cellCcs;
    List<String> cellTicks;
    boolean inPlace;
    Rhs rhs = b.rhs();
    if (rhs instanceof ConRhs cr) {
      if (!cr.con().key().equals(consColon.key()) || cr.args().size() != 2
          || !(cr.args().get(1) instanceof VarArg)) {
        return null;
      }
      headArg = cr.args().get(0);
      cellCon = cr.con();
      cellCcs = cr.ccs();
      cellTicks = cr.ticks();
      inPlace = false;
    } else if (rhs instanceof Closure bc && bc.args().isEmpty()
        && bc.body() instanceof ConE ce && ce.con().key().equals(consColon.key())
        && ce.args().size() == 2 && ce.args().get(1) instanceof VarArg) {
      headArg = ce.args().get(0);
      cellCon = ce.con();
      cellCcs = bc.ccs();
      cellTicks = List.of();
      inPlace = true;
    } else {
      return null;
    }
    VarArg s1 = (VarArg) (rhs instanceof ConRhs cr2 ? cr2.args().get(1)
        : ((ConE) ((Closure) rhs).body()).args().get(1));
    String s1Key = s1.id().key();
    if (s1Key.equals(vk)) {
      return null;
    }
    if (headArg instanceof VarArg hv && hv.id().key().equals(vk)) {
      return null;
    }
    if (countUses(b.rhs(), vk) != 0) {
      return null;
    }
    int uses = countUses(body, vk);
    for (int j = 0; j < binds.size(); j++) {
      if (j != i) {
        uses += countUses(binds.get(j).rhs(), vk);
      }
    }
    if (uses != 1) {
      return null;
    }
    // Thunk bodies count as nested binds too: a single-use tail thunk
    // built in body position inside a transparent thunk folds exactly
    // like one on the direct body spine (the cons-cell use below, like
    // the builder-call use in the deep-sink step, is the thunk's only
    // observation of the cell).
    TailThunk found = findTailThunk(body, vk, tail, appendFun, true);
    if (found == null) {
      return null;
    }
    // The new thunk and rebuilt cell sit at the use site: the cell tail
    // and a variable head must not be rebound on the path there (a top-level
    // or literal head is immune by construction).
    if (found.binders().contains(s1Key)) {
      return null;
    }
    if (headArg instanceof VarArg hv2 && found.binders().contains(hv2.id().key())) {
      return null;
    }
    if (inPlace) {
      return foldConsCellInPlace(binds, i, body, tail, appendFun, found, s1, headArg,
          cellCon, cellCcs);
    }
    return foldConsCellNested(binds, i, body, tail, appendFun, found, s1, headArg,
        cellCon, cellCcs, cellTicks);
  }

  /** Mint {@code w1 = s1 ++ tail} (updatable, capturing only {@code s1}). */
  private Bind mintTailThunk(Ident w1, VarArg s1, Ident tail, Ident appendFun, String ccs) {
    Closure w1c = new Closure("updatable", ccs,
        captureFor(List.of(s1.id(), tail)),
        List.of(),
        new App(appendFun, List.of(new VarArg(s1.id()), new VarArg(tail))),
        List.of(Rep.LIFTED), false);
    return new Bind(new Binder(w1, List.of(Rep.LIFTED), false), w1c);
  }

  /**
   * ConRhs variant: remove the cell bind from the group and re-establish it
   * (over the fresh tail thunk) in a nested let at the use site, where the
   * tail thunk's right-hand side can see the same scope the cell did.
   */
  private Expr foldConsCellNested(List<Bind> binds, int i, Expr body, Ident tail,
      Ident appendFun, TailThunk found, VarArg s1, Arg headArg, Ident cellCon,
      String cellCcs, List<String> cellTicks) {
    Bind b = binds.get(i);
    Expr inlined = substVar(found.inner(), found.wKey(), b.binder().id());
    if (inlined == null) {
      return null;
    }
    Ident w1 = freshLocal("cbs_w");
    Bind w1b = mintTailThunk(w1, s1, tail, appendFun, cellCcs);
    Bind s2b = new Bind(b.binder(),
        new ConRhs(cellCcs, cellCon, List.of(headArg, new VarArg(w1)), cellTicks));
    Expr nested = new LetE(false, false, List.of(w1b),
        new LetE(false, false, List.of(s2b), inlined));
    Expr rep = replaceAt(body, found.path(), nested);
    if (rep == null) {
      return null;
    }
    binds.remove(i);
    return rep;
  }

  /**
   * Closure variant: rewrite the thunk body in place to build the cell over
   * the fresh tail thunk. The tail becomes reachable from the closure, so it
   * joins the closure's {@code free} list (as every other tail threading
   * does).
   */
  private Expr foldConsCellInPlace(List<Bind> binds, int i, Expr body, Ident tail,
      Ident appendFun, TailThunk found, VarArg s1, Arg headArg, Ident cellCon,
      String cellCcs) {
    Bind b = binds.get(i);
    Closure bc = (Closure) b.rhs();
    ConE ce = (ConE) bc.body();
    Expr inlined = substVar(found.inner(), found.wKey(), b.binder().id());
    if (inlined == null) {
      return null;
    }
    Ident w1 = freshLocal("cbs_w");
    Bind w1b = mintTailThunk(w1, s1, tail, appendFun, cellCcs);
    Expr cellBody = new LetE(false, false, List.of(w1b),
        new ConE(cellCon, List.of(headArg, new VarArg(w1)), ce.argReps()));
    List<Ident> free = new ArrayList<>(bc.free());
    free.add(tail);
    Closure sunk = new Closure(bc.update(), bc.ccs(), captureFor(free), bc.args(),
        cellBody, bc.typeReps(), bc.deadEnd());
    binds.set(i, new Bind(b.binder(), sunk));
    Expr rep = replaceAt(body, found.path(), inlined);
    if (rep == null) {
      binds.set(i, b);
      return null;
    }
    return rep;
  }

  /** A nested single-bind {@code let w = v ++ tail in inner} use site. */
  private record TailThunk(List<Step> path, String wKey, Expr inner, Set<String> binders) {}

  /**
   * Locate a nested {@code let w = v ++ tail in inner} in body positions
   * (lets, case scrutinees/alts, ticks). Never descends into bind right-hand
   * sides: the alias thunks this folds are always built in body position.
   * Returns null when {@code v} or {@code tail} is rebound on the path.
   */
  private TailThunk findTailThunk(Expr e, String vKey, Ident tail, Ident appendFun) {
    return findTailThunk(e, vKey, tail, appendFun, false);
  }

  private TailThunk findTailThunk(Expr e, String vKey, Ident tail, Ident appendFun,
      boolean allowBindBody) {
    return findTailThunk(e, vKey, tail, appendFun, allowBindBody,
        new ArrayList<>(), new LinkedHashSet<>());
  }

  private TailThunk findTailThunk(Expr e, String vKey, Ident tail, Ident appendFun,
      boolean allowBindBody, List<Step> path, Set<String> binders) {
    if (e instanceof LetE l) {
      if (!l.rec() && !l.noEscape() && l.binds().size() == 1) {
        Bind w = l.binds().get(0);
        if (w.rhs() instanceof Closure wc && wc.args().isEmpty()
            && wc.body() instanceof App ua && isAppendFun(ua) && ua.args().size() == 2
            && ua.args().get(0) instanceof VarArg uh && uh.id().key().equals(vKey)
            && ua.args().get(1) instanceof VarArg ut
            && ut.id().key().equals(tail.key())
            && ua.fun().key().equals(appendFun.key())
            && !binders.contains(vKey) && !binders.contains(tail.key())) {
          return new TailThunk(List.copyOf(path), w.binder().id().key(), l.body(),
              Set.copyOf(binders));
        }
      }
      // A multi-bind group (always recursive under V6.5) never holds a
      // `w = v ++ tail` member over the sink tail: members are never
      // pushed (only bodies, alternatives, and no-escape members are), and
      // source code cannot name the fresh sink ident. Only single-bind
      // groups — minted by the push arms above — match, so no member
      // loop is needed here.
      if (allowBindBody && !l.rec() && !l.noEscape()) {
        for (int bi = 0; bi < l.binds().size(); bi++) {
          Bind b = l.binds().get(bi);
          if (b.rhs() instanceof Closure bc && isTransparentThunk(bc)) {
            path.add(new Step(BIND_BODY, bi));
            TailThunk inBind = findTailThunk(bc.body(), vKey, tail, appendFun,
                allowBindBody, path, binders);
            path.remove(path.size() - 1);
            if (inBind != null) {
              return inBind;
            }
          }
        }
      }
      List<String> added = new ArrayList<>();
      for (Bind b : l.binds()) {
        if (binders.add(b.binder().id().key())) {
          added.add(b.binder().id().key());
        }
      }
      path.add(new Step(LET_BODY, -1));
      TailThunk found = findTailThunk(l.body(), vKey, tail, appendFun,
          allowBindBody, path, binders);
      path.remove(path.size() - 1);
      binders.removeAll(added);
      return found;
    }
    if (e instanceof CaseE c) {
      path.add(new Step(SCRUT, -1));
      TailThunk s = findTailThunk(c.scrut(), vKey, tail, appendFun,
          allowBindBody, path, binders);
      path.remove(path.size() - 1);
      if (s != null) {
        return s;
      }
      boolean addedCb = binders.add(c.binder().id().key());
      for (int i = 0; i < c.alts().size(); i++) {
        Alt a = c.alts().get(i);
        List<String> added = new ArrayList<>();
        for (Binder bd : a.binders()) {
          if (binders.add(bd.id().key())) {
            added.add(bd.id().key());
          }
        }
        path.add(new Step(ALT, i));
        TailThunk r = findTailThunk(a.rhs(), vKey, tail, appendFun,
            allowBindBody, path, binders);
        path.remove(path.size() - 1);
        binders.removeAll(added);
        if (r != null) {
          if (addedCb) {
            binders.remove(c.binder().id().key());
          }
          return r;
        }
      }
      if (addedCb) {
        binders.remove(c.binder().id().key());
      }
      return null;
    }
    if (e instanceof TickE t) {
      path.add(new Step(TICK_BODY, -1));
      TailThunk s = findTailThunk(t.body(), vKey, tail, appendFun,
          allowBindBody, path, binders);
      path.remove(path.size() - 1);
      return s;
    }
    return null;
  }

  /**
   * Substitute {@code VarArg(wKey)} with {@code v} everywhere in
   * {@code e}. Shadowing-aware: returns null (fail-closed) when a use sits
   * under a rebinder for {@code v}'s key. {@code wKey} is always a freshly
   * minted ident, so it can never be rebound.
   */
  private Expr substVar(Expr e, String wKey, Ident v) {
    // Lazy argument lists: unchanged nodes share the input list instead
    // of paying one ArrayList plus one copy per visited node.
    if (e instanceof App a) {
      List<Arg> out = null;
      for (int i = 0; i < a.args().size(); i++) {
        Arg arg = a.args().get(i);
        if (arg instanceof VarArg x && x.id().key().equals(wKey)) {
          if (out == null) {
            out = new ArrayList<>(a.args());
          }
          out.set(i, new VarArg(v));
        }
      }
      Ident fun = a.fun().key().equals(wKey) ? v : a.fun();
      if (out == null && fun == a.fun()) {
        return a;
      }
      return new App(fun, out == null ? a.args() : List.copyOf(out));
    }
    if (e instanceof ConE c) {
      List<Arg> out = null;
      for (int i = 0; i < c.args().size(); i++) {
        Arg arg = c.args().get(i);
        if (arg instanceof VarArg x && x.id().key().equals(wKey)) {
          if (out == null) {
            out = new ArrayList<>(c.args());
          }
          out.set(i, new VarArg(v));
        }
      }
      return out == null ? c : new ConE(c.con(), List.copyOf(out), c.argReps());
    }
    if (e instanceof OpE o) {
      List<Arg> out = null;
      for (int i = 0; i < o.args().size(); i++) {
        Arg arg = o.args().get(i);
        if (arg instanceof VarArg x && x.id().key().equals(wKey)) {
          if (out == null) {
            out = new ArrayList<>(o.args());
          }
          out.set(i, new VarArg(v));
        }
      }
      return out == null ? o
          : new OpE(o.op(), List.copyOf(out), o.resultReps(), o.resultTycon());
    }
    if (e instanceof CaseE c) {
      Expr scrut = substVar(c.scrut(), wKey, v);
      if (scrut == null) {
        return null;
      }
      if (c.binder().id().key().equals(v.key())) {
        return scrut == c.scrut() ? c : new CaseE(scrut, c.binder(), c.altType(), c.alts());
      }
      List<Alt> alts = null;
      boolean same = scrut == c.scrut();
      for (int ai = 0; ai < c.alts().size(); ai++) {
        Alt a = c.alts().get(ai);
        boolean shadow = false;
        for (Binder bd : a.binders()) {
          if (bd.id().key().equals(v.key())) {
            shadow = true;
            break;
          }
        }
        if (shadow) {
          if (countUses(a.rhs(), wKey) != 0) {
            return null;
          }
          continue;
        }
        Expr rhs = substVar(a.rhs(), wKey, v);
        if (rhs == null) {
          return null;
        }
        if (rhs != a.rhs()) {
          if (alts == null) {
            alts = new ArrayList<>(c.alts());
          }
          alts.set(ai, new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
          same = false;
        }
      }
      if (same) {
        return c;
      }
      return new CaseE(scrut, c.binder(), c.altType(),
          alts == null ? c.alts() : List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      // Fail-closed shadowing rule: any rebinder for v in this let while w
      // is used anywhere under it aborts the substitution. (w is freshly
      // minted, so it can never be rebound; v may shadow.)
      boolean rebindsV = false;
      for (Bind b : l.binds()) {
        if (b.binder().id().key().equals(v.key())) {
          rebindsV = true;
          break;
        }
      }
      if (rebindsV) {
        if (countUses(l, wKey) != 0) {
          return null;
        }
        return l;
      }
      List<Bind> binds = null;
      boolean same = true;
      for (int bi = 0; bi < l.binds().size(); bi++) {
        Bind b = l.binds().get(bi);
        Rhs rhs = substVarRhs(b.rhs(), wKey, v);
        if (rhs == null) {
          return null;
        }
        if (rhs != b.rhs()) {
          if (binds == null) {
            binds = new ArrayList<>(l.binds());
          }
          binds.set(bi, new Bind(b.binder(), rhs));
          same = false;
        }
      }
      Expr body = substVar(l.body(), wKey, v);
      if (body == null) {
        return null;
      }
      same = same && body == l.body();
      if (same) {
        return l;
      }
      return new LetE(l.noEscape(), l.rec(),
          binds == null ? l.binds() : List.copyOf(binds), body);
    }
    if (e instanceof TickE t) {
      Expr body = substVar(t.body(), wKey, v);
      if (body == null) {
        return null;
      }
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  private Rhs substVarRhs(Rhs rhs, String wKey, Ident v) {
    if (rhs instanceof Closure c) {
      for (Binder a : c.args()) {
        if (a.id().key().equals(v.key())) {
          if (countUses(c.body(), wKey) != 0) {
            return null;
          }
          return c;
        }
      }
      Expr body = substVar(c.body(), wKey, v);
      if (body == null) {
        return null;
      }
      if (body == c.body()) {
        return c;
      }
      List<Ident> free = new ArrayList<>(c.free());
      boolean mentionsV = false;
      for (Ident id : free) {
        if (id.key().equals(v.key())) {
          mentionsV = true;
          break;
        }
      }
      if (!mentionsV && countUses(body, v.key()) != 0) {
        free.add(v);
      }
      return new Closure(c.update(), c.ccs(), captureFor(free), c.args(),
          body, c.typeReps(), c.deadEnd());
    }
    if (rhs instanceof ConRhs c) {
      List<Arg> out = null;
      for (int i = 0; i < c.args().size(); i++) {
        Arg arg = c.args().get(i);
        if (arg instanceof VarArg x && x.id().key().equals(wKey)) {
          if (out == null) {
            out = new ArrayList<>(c.args());
          }
          out.set(i, new VarArg(v));
        }
      }
      return out == null ? c : new ConRhs(c.ccs(), c.con(), List.copyOf(out), c.ticks());
    }
    return rhs;
  }

  // -------------------------------------------- rules: prefix matches
  //
  // <p>Both rules replace per-character list allocation and traversal with
  // an inline unrolled matcher built only from shapes the backend already
  // admits elsewhere in real documents: {@code (:)} / {@code C#} data
  // cases, a direct {@code ord#} scrutinee, and {@code lit} alternatives on
  // the primitive result (all attested in the wild). No benchmark module,
  // binder, or function name is consulted.

  private boolean isTakeFun(App a) {
    if (a.args().size() != 2 || !a.fun().name().endsWith("unsafeTake")) {
      return false;
    }
    External e = exts.get(a.fun().key());
    return e != null && e.arity() == 2;
  }

  private boolean isEqStringFun(App a) {
    if (a.args().size() != 2 || !"eqString".equals(a.fun().name())) {
      return false;
    }
    External e = exts.get(a.fun().key());
    return e != null && e.arity() == 2;
  }

  private boolean isElemFun(App a) {
    if (a.args().size() != 3 || !"elem".equals(a.fun().name())) {
      return false;
    }
    External e = exts.get(a.fun().key());
    return e != null && e.arity() == 3;
  }

  private boolean isDropWhileFun(App a) {
    if (a.args().size() != 2 || !"dropWhile".equals(a.fun().name())) {
      return false;
    }
    External e = exts.get(a.fun().key());
    if (e == null || e.arity() != 2) {
      return false;
    }
    String mod = e.id().module();
    return "GHC.Internal.List".equals(mod) || "GHC.List".equals(mod)
        || "Data.OldList".equals(mod);
  }

  /** The compiler-known character-equality dictionary (imported, never local). */
  private boolean isCharEqDict(Arg a) {
    return a instanceof VarArg v && "$fEqChar".equals(v.id().name())
        && v.id().module() != null;
  }

  private Ident findTycon(String name) {
    // Indexed first-wins lookup (see Note [Scoped-set free-variable
    // walk] sibling shapes); identical answer to the old linear scan.
    return tyconByName == null ? null : tyconByName.get(name);
  }

  private static byte[] checkedBytes(byte[] b) {
    if (b == null || b.length > MAX_UNROLL) {
      return null;
    }
    byte[] out = b.clone();
    return validBytes(out) ? out : null;
  }

  private static byte[] concatChecked(byte[] h, byte[] t) {
    if (h == null || t == null || h.length + t.length > MAX_UNROLL) {
      return null;
    }
    byte[] out = new byte[h.length + t.length];
    System.arraycopy(h, 0, out, 0, h.length);
    System.arraycopy(t, 0, out, h.length, t.length);
    return validBytes(out) ? out : null;
  }

  /**
   * Static ASCII bytes behind an argument: string literals, string items,
   * and {@code (:)} chains of character literals over
   * {@code unpackCString#} / {@code unpackAppendCString#} statics (and the
   * {@code Utf8} siblings, which agree with them on ASCII bytes), all
   * through non-recursive top-level links. Anything dynamic yields null.
   * See Note [Unpack-append fusion]: the unpack arms below are restricted
   * to the genuine primop names, never arity alone.
   */
  private byte[] resolveStaticBytes(Arg a) {
    return resolveStaticBytes(a, 0);
  }

  private byte[] resolveStaticBytes(Arg a, int depth) {
    if (depth > 6) {
      return null;
    }
    if (a instanceof LitArg l && "string".equals(l.lit().kind())
        && l.lit().bytes() != null) {
      return checkedBytes(l.lit().bytes());
    }
    if (!(a instanceof VarArg v)) {
      return null;
    }
    byte[] direct = strings.get(v.id().key());
    if (direct != null) {
      return checkedBytes(direct);
    }
    // Snapshot first: the pass's own unpack rules may already have unrolled
    // this thunk in `rewrittenTop`; the pre-pass body still denotes the same
    // static bytes (all rewrites are meaning-preserving).
    Bind b = topBinds.get(v.id().key());
    if (b == null) {
      b = currentTop(v.id().key());
    }
    if (b == null || b.rhs() == null) {
      return null;
    }
    if (b.rhs() instanceof ConRhs cr) {
      return consChainBytes(cr.con(), cr.args(), depth);
    }
    if (b.rhs() instanceof Closure cl && cl.args().isEmpty()) {
      if (cl.body() instanceof App app) {
        // See Note [Unpack-append fusion]: arity alone also matches
        // arbitrary imports (e.g. a mapped-list producer), which must never
        // resolve as static unpack bytes.
        if (isUnpackFun(app, 1) && app.args().size() == 1
            && isUnpackCStringName(app.fun().name())) {
          return resolveStaticBytes(app.args().get(0), depth + 1);
        }
        if (isUnpackFun(app, 2) && app.args().size() == 2
            && isUnpackAppendName(app.fun().name())) {
          return concatChecked(
              resolveStaticBytes(app.args().get(0), depth + 1),
              resolveStaticBytes(app.args().get(1), depth + 1));
        }
        return null;
      }
      if (cl.body() instanceof ConE ce) {
        return consChainBytes(ce.con(), ce.args(), depth);
      }
    }
    return null;
  }

  /** A {@code (:)} chain of character literals ending in a static tail. */
  private byte[] consChainBytes(Ident con, List<Arg> args, int depth) {
    List<Byte> out = new ArrayList<>();
    Ident curCon = con;
    List<Arg> cur = args;
    while (true) {
      if (depth > 6 || out.size() > MAX_UNROLL) {
        return null;
      }
      if (consColon == null || !curCon.key().equals(consColon.key())
          || cur.size() != 2) {
        return null;
      }
      if (!(cur.get(0) instanceof LitArg lh) || !"char".equals(lh.lit().kind())
          || lh.lit().value() == null) {
        return null;
      }
      int cp;
      try {
        cp = Integer.parseInt(lh.lit().value());
      } catch (NumberFormatException ex) {
        return null;
      }
      if (cp < 0 || cp > 255) {
        return null;
      }
      out.add((byte) cp);
      Arg tail = cur.get(1);
      if (tail instanceof VarArg vt && isNilRef(vt.id().key())) {
        break;
      }
      if (!(tail instanceof VarArg)) {
        return null;
      }
      byte[] rest = resolveStaticBytes(tail, depth + 1);
      if (rest == null) {
        return null;
      }
      for (byte x : rest) {
        out.add(x);
      }
      break;
    }
    if (out.size() > MAX_UNROLL) {
      return null;
    }
    byte[] res = new byte[out.size()];
    for (int i = 0; i < out.size(); i++) {
      res[i] = out.get(i);
    }
    return validBytes(res) ? res : null;
  }

  /**
   * A statically known take length: a numeric literal, or a top-level
   * {@code I# k} value (the boxed length the frontend threads into the
   * worker). Anything dynamic yields null.
   */
  private Integer resolveStaticInt(Arg a) {
    if (a instanceof LitArg l && "number".equals(l.lit().kind())
        && l.lit().value() != null) {
      try {
        return Integer.valueOf(l.lit().value());
      } catch (NumberFormatException ex) {
        return null;
      }
    }
    if (a instanceof VarArg v && conIntBox != null) {
      Bind b = topBinds.get(v.id().key());
      if (b == null) {
        b = currentTop(v.id().key());
      }
      if (b == null || b.rhs() == null) {
        return null;
      }
      Ident con = null;
      List<Arg> args = null;
      if (b.rhs() instanceof ConRhs cr) {
        con = cr.con();
        args = cr.args();
      } else if (b.rhs() instanceof Closure cl && cl.args().isEmpty()
          && cl.body() instanceof ConE ce) {
        con = ce.con();
        args = ce.args();
      }
      if (con != null && con.key().equals(conIntBox.key()) && args.size() == 1
          && args.get(0) instanceof LitArg l2 && "number".equals(l2.lit().kind())
          && l2.lit().value() != null) {
        try {
          return Integer.valueOf(l2.lit().value());
        } catch (NumberFormatException ex) {
          return null;
        }
      }
    }
    return null;
  }

  private static Lit intLit(int value) {
    return new Lit("number", "int", Integer.toString(value),
        null, null, null, null, null);
  }

  private static Op ordOp() {
    return new Op("primop", "ord#", null, null, null, null, null);
  }

  private AltType primIntAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private AltType algAlt(Ident tycon) {
    return new AltType("alg", 0, tycon, null);
  }



  /**
   * {@code case (take# ww s) of p -> case (eqString p needle) of
   * {True -> hit; False -> miss}} with a fully static needle of length
   * {@code k} and a statically known {@code ww}: for {@code ww == k} an
   * inline k-prefix match on {@code s}; for {@code ww < k} constantly
   * {@code miss} (the taken prefix can never be that long). A longer
   * {@code ww} refuses the site: the taken prefix could exceed the needle.
   */
  private Expr tryTakeEqPrefix(OptCtx ctx, CaseE c) {
    if (!(c.scrut() instanceof App take) || !isTakeFun(take)) {
      return null;
    }
    if (!(take.args().get(1) instanceof VarArg s)) {
      return null;
    }
    if (c.alts().size() != 1) {
      return null;
    }
    Alt outer = c.alts().get(0);
    if (!"default".equals(outer.c()) || !outer.binders().isEmpty()) {
      return null;
    }
    String pKey = c.binder().id().key();
    if (!(outer.rhs() instanceof CaseE inner)) {
      return null;
    }
    if (!(inner.scrut() instanceof App eq) || !isEqStringFun(eq)) {
      return null;
    }
    if (!(eq.args().get(0) instanceof VarArg p)
        || !p.id().key().equals(pKey)) {
      return null;
    }
    if (!(eq.args().get(1) instanceof VarArg)) {
      return null;
    }
    if (inner.alts().size() != 2) {
      return null;
    }
    Expr hit = null;
    Expr miss = null;
    for (Alt a : inner.alts()) {
      if (!"data".equals(a.c()) || a.con() == null || !a.binders().isEmpty()) {
        return null;
      }
      if (conTrue != null && a.con().key().equals(conTrue.key())) {
        if (hit != null) {
          return null;
        }
        hit = a.rhs();
      } else if (conFalse != null && a.con().key().equals(conFalse.key())) {
        if (miss != null) {
          return null;
        }
        miss = a.rhs();
      } else {
        return null;
      }
    }
    if (hit == null || miss == null) {
      return null;
    }
    String wKey = inner.binder().id().key();
    if (countUses(hit, pKey) != 0 || countUses(miss, pKey) != 0
        || countUses(hit, wKey) != 0 || countUses(miss, wKey) != 0) {
      return null;
    }
    byte[] needle = resolveStaticBytes(eq.args().get(1));
    Integer w = resolveStaticInt(take.args().get(0));
    if (tyList == null || tyChar == null || conCharU == null) {
      return null;
    }
    if (needle != null && needle.length <= MAX_UNROLL && w != null && w >= 0) {
      // Fast path: fully static needle of length k with a statically known
      // take length. Unchanged from the original rule.
      ctx.recordMatch(NAME, "take-eq-prefix");
      if (w < needle.length) {
        ctx.recordRewrite(NAME, "take-eq-prefix");
        return miss;
      }
      if (w != needle.length) {
        return null;
      }
      ctx.recordRewrite(NAME, "take-eq-prefix");
      boolean missTrivial =
          miss instanceof App || miss instanceof ConE || miss instanceof LitE;
      if (missTrivial) {
        return buildPrefixMatch(s.id(), needle, hit, miss);
      }
      if (conTrue == null || conFalse == null) {
        return null;
      }
      Expr boolExpr = buildPrefixMatch(s.id(), needle,
          new ConE(conTrue, List.of(), List.of()),
          new ConE(conFalse, List.of(), List.of()));
      return new CaseE(boolExpr, inner.binder(), inner.altType(), inner.alts());
    }
    // Dynamic path: the needle or the take length (or both) is computed at
    // run time, so no inline unrolling applies. Synthesize the shared
    // recursive worker instead (see ensureEqTakePrefixWorker).
    return tryTakeEqPrefixDynamic(ctx, take, s, eq, pKey, inner, hit, miss);
  }

  /**
   * Dynamic {@code take-eq-prefix}: the needle or the take length (or both)
   * is computed at run time. Rewrites
   * {@code case ($wunsafeTake ww s) of p -> case (eqString p needle)
   * of {True -> hit; False -> miss}} to a call of the shared module-level
   * worker {@code cbs_eqTakePrefix ww s needle} (minted once per module),
   * cased on with the original inner binder and alts. Guards (fail-closed):
   * the take length is a variable (an {@code Int#} local in a verified
   * document) or an integer literal, the scrutinee list and the needle are
   * variables, {@code p} and the inner binder are unused in
   * {@code hit}/{@code miss} (checked by the caller), and none of the three
   * call arguments is {@code p} itself (the outer binder disappears).
   * The new scrutinee sits exactly where the old one did, so no binder on
   * any path can change meaning.
   */
  private Expr tryTakeEqPrefixDynamic(OptCtx ctx, App take, VarArg s, App eq,
      String pKey, CaseE inner, Expr hit, Expr miss) {
    if (!(eq.args().get(1) instanceof VarArg needleVar)) {
      return null;
    }
    Arg wArg = take.args().get(0);
    String wKey;
    if (wArg instanceof VarArg v) {
      wKey = v.id().key();
    } else if (wArg instanceof LitArg l && "number".equals(l.lit().kind())) {
      wKey = null;
    } else {
      return null;
    }
    if ((wKey != null && wKey.equals(pKey)) || s.id().key().equals(pKey)
        || needleVar.id().key().equals(pKey)) {
      return null;
    }
    if (conTrue == null || conFalse == null || consColon == null || consNilCon == null) {
      return null;
    }
    ctx.recordMatch(NAME, "take-eq-prefix");
    Ident worker = ensureEqTakePrefixWorker();
    if (worker == null) {
      return null;
    }
    lastDynamicEqTakeFun = worker;
    ctx.recordRewrite(NAME, "take-eq-prefix");
    // Wave 34M: the dynamic worker path is the eq-take-prefix fusion family
    // (zero-allocation recursive worker for a computed needle/length), so it
    // also carries the eq-take-prefix stat observed by the Wave 34M check.
    ctx.recordMatch(NAME, "eq-take-prefix");
    ctx.recordRewrite(NAME, "eq-take-prefix");
    Expr call = new App(worker, List.of(wArg, s, needleVar));
    return new CaseE(call, inner.binder(), inner.altType(), List.of(
        new Alt("data", conTrue, null, List.of(), hit),
        new Alt("data", conFalse, null, List.of(), miss)));
  }

  /**
   * Wave 34M {@code eq-take-prefix} through a single-use thunk: {@code
   * let t = $wunsafeTake ww xs in body} where {@code body} uses {@code t}
   * exactly once, as one argument of an {@code eqString} application (either
   * argument order), with no closure boundary ({@link #BIND_BODY} steps
   * refused) and no shadowing of {@code t}, {@code ww}, {@code xs} or {@code
   * ys} on the path to the use. The single {@code eqString} application is
   * replaced by a call of the shared module-level worker ({@code
   * cbs_eqTakePrefix} for {@code eqString t ys}, {@code cbs_eqTakePrefixR}
   * for the flipped {@code eqString ys t}) and the thunk is dropped.
   *
   * <p>Denotational exactness: the worker denotes {@code eqString
   * ($wunsafeTake ww xs) ys} (respectively {@code eqString ys ($wunsafeTake
   * ww xs)}) value-for-value, including bottoms, because it performs exactly
   * the same observations in the same order (see {@link
   * #ensureEqTakePrefixWorker} and {@link #ensureEqTakePrefixRWorker}): the
   * taken list's spine first for the unflipped worker (the taken list is
   * {@code eqString}'s first argument there), the needle's spine first for
   * the flipped worker, then the paired characters, then {@code ww}. A
   * single use under a lazy thunk is value-identical to the call, and the
   * path guards rule out capture, so no binder on any path changes meaning.
   * Refuses cleanly when any constructor, tycon, or worker is absent.
   */
  private Expr tryTakeEqPrefixLet(OptCtx ctx, LetE l, Set<String> nilVars) {
    if (l.rec()) {
      return null;
    }
    for (Bind tb : l.binds()) {
      if (!(tb.rhs() instanceof Closure tc) || !tc.args().isEmpty()) {
        continue;
      }
      Expr takeBody = unwrapTick(tc.body());
      if (!(takeBody instanceof App take) || !isTakeFun(take)) {
        continue;
      }
      if (take.args().size() != 2 || !(take.args().get(1) instanceof VarArg xs)) {
        continue;
      }
      Arg wArg = take.args().get(0);
      String wKey;
      if (wArg instanceof VarArg wv) {
        wKey = wv.id().key();
      } else if (wArg instanceof LitArg wl && "number".equals(wl.lit().kind())) {
        wKey = null;
      } else {
        continue;
      }
      String tKey = tb.binder().id().key();
      if (wKey != null && wKey.equals(tKey)) {
        continue;
      }
      if (countUses(tc.body(), tKey) != 0) {
        continue;
      }
      boolean sibUse = false;
      for (Bind s : l.binds()) {
        if (s != tb && countUses(s.rhs(), tKey) != 0) {
          sibUse = true;
          break;
        }
      }
      if (sibUse || countUses(l.body(), tKey) != 1) {
        continue;
      }
      UseSite site = findUse(l.body(), tKey);
      if (site == null || !(site.node() instanceof App eq) || !isEqStringFun(eq)) {
        continue;
      }
      for (Step st : site.path()) {
        if (st.kind() == BIND_BODY) {
          site = null;
          break;
        }
      }
      if (site == null) {
        continue;
      }
      int tIdx = -1;
      for (int i = 0; i < eq.args().size(); i++) {
        if (eq.args().get(i) instanceof VarArg v && v.id().key().equals(tKey)) {
          if (tIdx != -1) {
            tIdx = -2;
            break;
          }
          tIdx = i;
        }
      }
      if (tIdx != 0 && tIdx != 1) {
        continue;
      }
      if (!(eq.args().get(1 - tIdx) instanceof VarArg ys)) {
        continue;
      }
      Set<String> onPath = site.binders();
      if (onPath.contains(tKey)
          || onPath.contains(xs.id().key())
          || onPath.contains(ys.id().key())
          || (wKey != null && onPath.contains(wKey))
          || tKey.equals(xs.id().key())
          || tKey.equals(ys.id().key())) {
        continue;
      }
      if (conTrue == null || conFalse == null || consColon == null || consNilCon == null
          || conCharU == null || tyChar == null || tyList == null) {
        continue;
      }
      boolean flipped = (tIdx == 1);
      Ident worker = flipped ? ensureEqTakePrefixRWorker() : ensureEqTakePrefixWorker();
      if (worker == null) {
        continue;
      }
      ctx.recordMatch(NAME, "eq-take-prefix");
      ctx.recordRewrite(NAME, "eq-take-prefix");
      Expr call = new App(worker, List.of(wArg, new VarArg(xs.id()), new VarArg(ys.id())));
      Expr newBody = replaceAt(l.body(), site.path(), call);
      if (newBody == null) {
        continue;
      }
      List<Bind> rest = new ArrayList<>();
      for (Bind b : l.binds()) {
        if (b != tb) {
          rest.add(b);
        }
      }
      Expr out = rest.isEmpty()
          ? newBody
          : new LetE(l.noEscape(), false, List.copyOf(rest), newBody);
      return rewriteExpr(ctx, out, nilVars);
    }
    return null;
  }

  // --------------------------------------- rule: prefix-replace lift (W34P)
  //
  // <p>Structural prefix-replace lambda-lifting. GHC derives a local
  // recursive pair from {@code replace s@(c : cs) | take n s == needle =
  // replacement ++ replace (drop n s) | otherwise = c : replace cs}: {@code
  // replace(ds)} (one {@code LIFTED} argument) plus the cons-specialized
  // {@code $sreplace(c, cs)} (two {@code LIFTED} arguments) in the same
  // recursive group. After the dynamic take-eq-prefix rule has rewritten the
  // guard to a shared {@code cbs_eqTakePrefix} worker call, the cons arm has
  // this shape (single-use jumped-to joins collect the two outcomes):
  // <ul>
  // <li>scrutinee {@code ds} cased on {@code []} (returns {@code []}) and
  // {@code c : cs};</li>
  // <li>{@code $j1 = let next = replace(cs) in ':' c next} (the {@code
  // False} outcome);</li>
  // <li>{@code $j2 = let rest = case lvl42 of {False -> case n of {I# ww ->
  // replace($w$s$wunsafeDrop(cs, ww))}; True -> $sreplace(c, cs)} in
  // ++ replacement rest} (the {@code True} outcome);</li>
  // <li>dispatch {@code case lvl43 of {False -> case lvl49 of {False -> $j1;
  // True -> $j2}; True -> case n of {I# ww -> case cbs_eqTakePrefix(ww,
  // dsVal, needle) of {True -> $j2; False -> $j1}}}}.</li>
  // </ul>
  // <p>On an exact structural match this mints the closed top-level
  // recursive worker {@code cbs_replacePrefix(len :: Int#, needle,
  // replacement, ds)} with the reference body {@code case ds of {[] -> [];
  // c : cs -> case cbs_eqTakePrefix len ds needle of {True -> let dropped =
  // single-entry ($wunsafeDrop len ds); rest = updatable
  // (cbs_replacePrefix len needle replacement dropped) in ++ replacement
  // rest; False -> let next = updatable (cbs_replacePrefix len needle
  // replacement cs) in ':' c next}}} and rewrites the locals to plain
  // forwards. Matching is purely structural (constructor/primop/external
  // identities, arities, binder roles); no binder or source function name is
  // consulted, except this pass's own minted worker and the unflipped
  // eq-take worker recorded in {@link #lastDynamicEqTakeFun} (which only the
  // dynamic take-eq-prefix rewrite sets, so the flipped worker can never be
  // confused for it).
  //
  // <p>Fail-closed: any deviation (extra binds, missing layers, unexpected
  // arities or reps, an unresolvable drop worker, inconsistent statics
  // across the pair) refuses the rewrite.
  private Expr tryPrefixReplaceLift(OptCtx ctx, LetE l) {
    if (!l.rec() || (l.binds().size() != 1 && l.binds().size() != 2)) {
      return null;
    }
    if (consColon == null || consNilCon == null || conTrue == null || conFalse == null
        || conIntBox == null || tyList == null || tyBool == null) {
      return null;
    }
    if (lastDynamicEqTakeFun == null) {
      return null;
    }
    PrefixReplaceMatch m = matchPrefixReplaceGroup(l);
    if (m == null) {
      return null;
    }
    Ident worker = ensurePrefixReplaceWorker(m.eqFun(), m.dropInnerFun(), m.appendFun());
    if (worker == null) {
      return null;
    }
    List<Bind> out = new ArrayList<>();
    for (Bind b : l.binds()) {
      Bind nb = b.binder().id().key().equals(m.rKey())
          ? forwardReplaceBind(m, b, worker)
          : forwardSpecializedBind(m, b, worker);
      if (nb == null) {
        return null;
      }
      out.add(nb);
    }
    ctx.recordMatch(NAME, "prefix-replace-lift");
    ctx.recordRewrite(NAME, "prefix-replace-lift");
    return new LetE(l.noEscape(), l.rec(), List.copyOf(out), l.body());
  }

  /** Flattened single-bind non-recursive lets around a trailing expression. */
  private record FlatLets(List<Bind> lets, Expr rest) {}

  /** Collect leading single-bind non-recursive lets, outermost first. */
  private FlatLets flattenLets(Expr e) {
    List<Bind> lets = new ArrayList<>();
    Expr cur = unwrapTick(e);
    while (cur instanceof LetE l && !l.rec() && l.binds().size() == 1) {
      lets.add(l.binds().get(0));
      cur = unwrapTick(l.body());
    }
    return new FlatLets(List.copyOf(lets), cur);
  }

  /** Drop tail {@code case (force tail) of _ -> rKey(dropped)} with its worker. */
  private record DropSeq(Ident droppedVar, Ident dropInner) {}

  /** Unboxed-length case {@code case nFun of {I# ww -> cont}}. */
  private record NCase(Ident nFun, Binder wild, AltType altType, Ident wwVar, Expr cont) {}

  /** Append outcome: {@code let r = core in ++ repl r}. */
  private record AppendStep(Ident replVar, Ident appendFun, Ident ref42, NCase nCase,
      DropSeq dropSeq) {}

  /** Direct eq-take dispatch with its scrutinee identities. */
  private record DispatchInfo(Ident eqFun, Ident needleVar, NCase nCase, Ident dsValVar,
      Ident ref43, Ident ref49) {}

  /** One matched cons-arm (post-ds-case remainder for R, whole body for S). */
  private record PrefixReplaceArm(DispatchInfo dispatch, AppendStep append) {}

  /** Whole matched local replace group. */
  private record PrefixReplaceMatch(
      String rKey, Binder dsBinder,
      String sKey, Binder scBinder, Binder scTailBinder,
      PrefixReplaceArm rArm, PrefixReplaceArm sArm,
      Ident eqFun, Ident dropInnerFun, Ident appendFun,
      List<Rep> nWildReps, AltType nAltType, Ident nFun,
      Ident soloLenVar) {}

  /** Classify the binds of a recursive group into replace / cons-specialized. */
  private PrefixReplaceMatch matchPrefixReplaceGroup(LetE l) {
    Bind rBind = null;
    Bind sBind = null;
    for (Bind b : l.binds()) {
      if (!(b.rhs() instanceof Closure c)) {
        return null;
      }
      boolean allLifted = true;
      for (Binder a : c.args()) {
        if (!a.reps().equals(List.of(Rep.LIFTED))) {
          allLifted = false;
          break;
        }
      }
      if (!allLifted) {
        return null;
      }
      if (c.args().size() == 1) {
        if (rBind != null) {
          return null;
        }
        rBind = b;
      } else if (c.args().size() == 2) {
        if (sBind != null) {
          return null;
        }
        sBind = b;
      } else {
        return null;
      }
    }
    if (rBind == null) {
      return null;
    }
    Closure rc = (Closure) rBind.rhs();
    String rKey = rBind.binder().id().key();
    if (sBind == null) {
      return matchSoloGroup(rc, rKey);
    }
    Closure sc = (Closure) sBind.rhs();
    String sKey = sBind.binder().id().key();
    PrefixReplaceArm rArm = matchRArm(rc, rKey, sKey);
    if (rArm == null) {
      return null;
    }
    PrefixReplaceArm sArm = matchSArm(sc, rKey, sKey);
    if (sArm == null) {
      return null;
    }
    if (!rArm.append().dropSeq().dropInner().key()
        .equals(sArm.append().dropSeq().dropInner().key())) {
      return null;
    }
    if (!rArm.append().appendFun().key().equals(sArm.append().appendFun().key())) {
      return null;
    }
    if (!rArm.append().nCase().nFun().key().equals(sArm.append().nCase().nFun().key())) {
      return null;
    }
    if (!rArm.append().ref42().key().equals(sArm.append().ref42().key())) {
      return null;
    }
    if (!rArm.dispatch().ref43().key().equals(sArm.dispatch().ref43().key())) {
      return null;
    }
    if (!rArm.dispatch().ref49().key().equals(sArm.dispatch().ref49().key())) {
      return null;
    }
    if (!rArm.append().replVar().key().equals(sArm.append().replVar().key())) {
      return null;
    }
    if (!rArm.dispatch().needleVar().key().equals(sArm.dispatch().needleVar().key())) {
      return null;
    }
    if (!rArm.dispatch().nCase().nFun().key().equals(rArm.append().nCase().nFun().key())) {
      return null;
    }
    if (!sArm.dispatch().nCase().nFun().key().equals(sArm.append().nCase().nFun().key())) {
      return null;
    }
    NCase nCase = rArm.dispatch().nCase();
    return new PrefixReplaceMatch(rKey, rc.args().get(0), sKey, sc.args().get(0),
        sc.args().get(1), rArm, sArm, rArm.dispatch().eqFun(),
        rArm.append().dropSeq().dropInner(), rArm.append().appendFun(),
        List.copyOf(nCase.wild().reps()), nCase.altType(), nCase.nFun(), null);
  }

  /** Ds-case wrapper: {@code case ds of {[] -> []; c : cs -> arm}}. */
  private record DsCase(String dsParam, CaseE dsCase, Alt nilAlt, Alt consAlt) {}

  /** Match the ds-case wrapper shared by the replace closure shapes. */
  private DsCase matchDsCase(Closure c) {
    if (c.args().size() != 1
        || !c.args().get(0).reps().equals(List.of(Rep.LIFTED))) {
      return null;
    }
    String dsParam = c.args().get(0).id().key();
    if (!(unwrapTick(c.body()) instanceof CaseE dsCase)) {
      return null;
    }
    if (!(unwrapTick(dsCase.scrut()) instanceof App s) || !s.args().isEmpty()
        || !s.fun().key().equals(dsParam)) {
      return null;
    }
    if (!dsCase.binder().reps().equals(List.of(Rep.LIFTED))) {
      return null;
    }
    Alt nilAlt = null;
    Alt consAlt = null;
    for (Alt a : dsCase.alts()) {
      if (!"data".equals(a.c()) || a.con() == null) {
        return null;
      }
      if (isNilCon(a.con())) {
        if (nilAlt != null || !a.binders().isEmpty()) {
          return null;
        }
        nilAlt = a;
      } else if (a.con().key().equals(consColon.key())) {
        if (consAlt != null || a.binders().size() != 2) {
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
    if (!isNilExpr(unwrapTick(nilAlt.rhs()))) {
      return null;
    }
    if (!consAlt.binders().get(0).reps().equals(List.of(Rep.LIFTED))
        || !consAlt.binders().get(1).reps().equals(List.of(Rep.LIFTED))) {
      return null;
    }
    return new DsCase(dsParam, dsCase, nilAlt, consAlt);
  }

  /** Match the one-argument replace closure (ds-case wrapper + cons arm). */
  private PrefixReplaceArm matchRArm(Closure c, String rKey, String sKey) {
    DsCase dc = matchDsCase(c);
    if (dc == null) {
      return null;
    }
    PrefixReplaceArm arm = matchPairedArmRest(unwrapTick(dc.consAlt().rhs()), rKey, sKey,
        dc.consAlt().binders().get(0).id().key(),
        dc.consAlt().binders().get(1).id().key(), dc.dsCase().binder().id(), false);
    if (arm == null) {
      return null;
    }
    Set<String> bound = new LinkedHashSet<>();
    bound.add(dc.dsParam());
    armBinderKeys(c.body(), bound);
    if (bound.contains(arm.append().replVar().key())
        || bound.contains(arm.dispatch().needleVar().key())) {
      return null;
    }
    return arm;
  }

  /** Match the two-argument cons-specialized closure (direct cons arm). */
  private PrefixReplaceArm matchSArm(Closure c, String rKey, String sKey) {
    if (c.args().size() != 2
        || !c.args().get(0).reps().equals(List.of(Rep.LIFTED))
        || !c.args().get(1).reps().equals(List.of(Rep.LIFTED))) {
      return null;
    }
    PrefixReplaceArm arm = matchPairedArmRest(unwrapTick(c.body()), rKey, sKey,
        c.args().get(0).id().key(), c.args().get(1).id().key(), null, true);
    if (arm == null) {
      return null;
    }
    Set<String> bound = new LinkedHashSet<>();
    armBinderKeys(c.body(), bound);
    if (bound.contains(arm.append().replVar().key())
        || bound.contains(arm.dispatch().needleVar().key())) {
      return null;
    }
    return arm;
  }

  /**
   * Match one paired cons-arm remainder: exactly two single-bind
   * non-recursive join lets (one cons-step, one append-step) around the
   * level dispatch.
   */
  private PrefixReplaceArm matchPairedArmRest(Expr rest, String rKey, String sKey,
      String headKey, String tailKey, Ident dsValKnown, boolean needConsTmp) {
    FlatLets fl = flattenLets(rest);
    if (fl.lets().size() != 2) {
      return null;
    }
    String consKey = null;
    String appendKey = null;
    AppendStep append = null;
    for (Bind j : fl.lets()) {
      if (!(j.rhs() instanceof Closure jc) || !jc.args().isEmpty()) {
        return null;
      }
      if (matchConsStep(jc.body(), headKey, tailKey, rKey)) {
        if (consKey != null) {
          return null;
        }
        consKey = j.binder().id().key();
      } else {
        AppendStep st = matchAppendStep(jc.body(), headKey, tailKey, rKey, sKey, true,
            null, dsValKnown == null ? null : dsValKnown.key());
        if (st == null || append != null) {
          return null;
        }
        append = st;
        appendKey = j.binder().id().key();
      }
    }
    if (consKey == null || append == null) {
      return null;
    }
    DispatchInfo d = matchPairedDispatch(fl.rest(), consKey, appendKey, headKey, tailKey,
        dsValKnown, needConsTmp);
    if (d == null) {
      return null;
    }
    if (!d.nCase().nFun().key().equals(append.nCase().nFun().key())) {
      return null;
    }
    return new PrefixReplaceArm(d, append);
  }

  /** Cons outcome: {@code let next = rKey(tail) in ':' head next}. */
  private boolean matchConsStep(Expr body, String headKey, String tailKey, String rKey) {
    if (!(unwrapTick(body) instanceof LetE le) || le.rec() || le.binds().size() != 1) {
      return false;
    }
    Bind sat = le.binds().get(0);
    if (!(sat.rhs() instanceof Closure sc) || !sc.args().isEmpty()
        || !isTransparentThunk(sc)) {
      return false;
    }
    if (!(unwrapTick(sc.body()) instanceof App rec) || rec.args().size() != 1) {
      return false;
    }
    if (!rec.fun().key().equals(rKey)) {
      return false;
    }
    if (!(rec.args().get(0) instanceof VarArg tv) || !tv.id().key().equals(tailKey)) {
      return false;
    }
    if (!(unwrapTick(le.body()) instanceof ConE ce) || ce.con() == null
        || !ce.con().key().equals(consColon.key())) {
      return false;
    }
    if (ce.args().size() != 2) {
      return false;
    }
    if (!(ce.args().get(0) instanceof VarArg hv) || !hv.id().key().equals(headKey)) {
      return false;
    }
    if (!(ce.args().get(1) instanceof VarArg sv)
        || !sv.id().key().equals(sat.binder().id().key())) {
      return false;
    }
    return true;
  }

  /**
   * Append outcome: {@code let r = core in ++ repl r} where {@code core} is
   * either the level-42 dispatch (paired) or a bare drop sequence (solo).
   */
  private AppendStep matchAppendStep(Expr body, String headKey, String tailKey, String rKey,
      String specKey, boolean needLvl42, String lenKey, String dsValKey) {
    if (!(unwrapTick(body) instanceof LetE le) || le.rec() || le.binds().size() != 1) {
      return null;
    }
    Bind r = le.binds().get(0);
    if (!(r.rhs() instanceof Closure rc) || !rc.args().isEmpty()) {
      return null;
    }
    if (!(unwrapTick(le.body()) instanceof App plus) || plus.args().size() != 2) {
      return null;
    }
    if (!isAppendFun(plus)) {
      return null;
    }
    if (!(plus.args().get(0) instanceof VarArg rp)) {
      return null;
    }
    if (!(plus.args().get(1) instanceof VarArg rv)
        || !rv.id().key().equals(r.binder().id().key())) {
      return null;
    }
    Expr core = unwrapTick(rc.body());
    if (!needLvl42) {
      DropSeq ds = matchDropSeq(core, tailKey, rKey, lenKey, dsValKey);
      if (ds == null) {
        return null;
      }
      return new AppendStep(rp.id(), plus.fun(), null, null, ds);
    }
    if (specKey == null || !(core instanceof CaseE lvl)) {
      return null;
    }
    if (!(unwrapTick(lvl.scrut()) instanceof App s42) || !s42.args().isEmpty()) {
      return null;
    }
    if (lvl.alts().size() != 2) {
      return null;
    }
    Alt f = null;
    Alt t = null;
    for (Alt a : lvl.alts()) {
      if (!"data".equals(a.c()) || a.con() == null || !a.binders().isEmpty()) {
        return null;
      }
      if (a.con().key().equals(conFalse.key())) {
        if (f != null) {
          return null;
        }
        f = a;
      } else if (a.con().key().equals(conTrue.key())) {
        if (t != null) {
          return null;
        }
        t = a;
      } else {
        return null;
      }
    }
    if (f == null || t == null) {
      return null;
    }
    if (!(unwrapTick(t.rhs()) instanceof App spec) || spec.args().size() != 2) {
      return null;
    }
    if (!spec.fun().key().equals(specKey)) {
      return null;
    }
    if (!(spec.args().get(0) instanceof VarArg h0) || !h0.id().key().equals(headKey)) {
      return null;
    }
    if (!(spec.args().get(1) instanceof VarArg t0) || !t0.id().key().equals(tailKey)) {
      return null;
    }
    NCase nCase = matchNCase(f.rhs());
    if (nCase == null) {
      return null;
    }
    DropSeq ds = matchDropSeq(nCase.cont(), tailKey, rKey, nCase.wwVar().key(), dsValKey);
    if (ds == null) {
      return null;
    }
    return new AppendStep(rp.id(), plus.fun(), s42.fun(), nCase, ds);
  }

  /** Unboxed-length case {@code case nFun of {I# ww -> cont}}. */
  private NCase matchNCase(Expr e) {
    if (!(unwrapTick(e) instanceof CaseE nCase)) {
      return null;
    }
    if (!(unwrapTick(nCase.scrut()) instanceof App s) || !s.args().isEmpty()) {
      return null;
    }
    if (nCase.alts().size() != 1) {
      return null;
    }
    Alt a = nCase.alts().get(0);
    if (!"data".equals(a.c()) || a.con() == null
        || !a.con().key().equals(conIntBox.key())) {
      return null;
    }
    if (a.binders().size() != 1
        || !a.binders().get(0).reps().equals(List.of(Rep.INT))) {
      return null;
    }
    return new NCase(s.fun(), nCase.binder(), nCase.altType(), a.binders().get(0).id(),
        a.rhs());
  }

  /**
   * Drop sequence {@code case (case tail of _ -> dropF(..)) of dropped ->
   * rKey(dropped)} with a single default alt at each level.
   */
  private DropSeq matchDropSeq(Expr e, String tailKey, String rKey, String lenKey,
      String dsValKey) {
    if (!(unwrapTick(e) instanceof CaseE outer)) {
      return null;
    }
    if (outer.alts().size() != 1) {
      return null;
    }
    Alt a = outer.alts().get(0);
    if (!"default".equals(a.c()) || a.con() != null || !a.binders().isEmpty()) {
      return null;
    }
    if (!(unwrapTick(a.rhs()) instanceof App rec) || rec.args().size() != 1) {
      return null;
    }
    if (!rec.fun().key().equals(rKey)) {
      return null;
    }
    if (!(rec.args().get(0) instanceof VarArg dv)
        || !dv.id().key().equals(outer.binder().id().key())) {
      return null;
    }
    if (!outer.binder().reps().equals(List.of(Rep.LIFTED))) {
      return null;
    }
    if (!(unwrapTick(outer.scrut()) instanceof CaseE inner)) {
      return null;
    }
    if (!(unwrapTick(inner.scrut()) instanceof App f) || !f.args().isEmpty()) {
      return null;
    }
    // The force case pins the forced value to the cons tail (the $w$s$
    // form drops the forced tail) or to the whole list (a direct worker
    // call drops the scrutinee value itself).
    if (!f.fun().key().equals(tailKey)
        && (dsValKey == null || !f.fun().key().equals(dsValKey))) {
      return null;
    }
    if (!inner.binder().reps().equals(List.of(Rep.LIFTED))) {
      return null;
    }
    if (inner.alts().size() != 1) {
      return null;
    }
    Alt ia = inner.alts().get(0);
    if (!"default".equals(ia.c()) || ia.con() != null || !ia.binders().isEmpty()) {
      return null;
    }
    if (!(unwrapTick(ia.rhs()) instanceof App dropApp)) {
      return null;
    }
    // The drop consumes the forced value (the inner case binder). The $w$s$
    // form additionally requires that value to be the cons tail (only then
    // does it denote the whole-list drop).
    Ident spec = matchDropSpec(dropApp, lenKey, inner.binder().id().key(),
        f.fun().key().equals(tailKey), dsValKey);
    if (spec == null) {
      return null;
    }
    return new DropSeq(outer.binder().id(), spec);
  }

  /**
   * Resolve the drop call to the plain {@code (Int#, [Char])} worker the
   * synthesized worker applies to {@code (len, ds)}: either a direct call of
   * such a worker on {@code (lenKey, dsValKey)}, or a call of a
   * {@code $w$s$}-shaped specialization on the forced tail value (allowed
   * only when the force case pinned that value to the cons tail, in which
   * case it denotes the same whole-list drop and unwraps to the same plain
   * worker).
   */
  private Ident matchDropSpec(App dropApp, String lenKey, String forcedKey,
      boolean forcedIsTail, String dsValKey) {
    if (dropApp.args().size() != 2) {
      return null;
    }
    if (!(dropApp.args().get(0) instanceof VarArg a0)
        || !(dropApp.args().get(1) instanceof VarArg a1)) {
      return null;
    }
    if (lenKey != null && forcedIsTail && a0.id().key().equals(forcedKey)
        && a1.id().key().equals(lenKey)) {
      return unwrapDropWrapper(dropApp.fun());
    }
    if (lenKey != null && dsValKey != null && a0.id().key().equals(lenKey)
        && a1.id().key().equals(dsValKey) && isDirectDropWorker(dropApp.fun())) {
      return dropApp.fun();
    }
    return null;
  }

  /**
   * Unwrap a {@code $w$s$}-shaped drop specialization {@code (xs :: [Char],
   * n :: Int#)} whose body is {@code case n of {1# -> xs; _ -> inner (n -#
   * 1#) xs}} to the plain worker {@code inner}.
   */
  private Ident unwrapDropWrapper(Ident wrapper) {
    Bind b = currentTop(wrapper.key());
    if (b == null || !(b.rhs() instanceof Closure c) || c.args().size() != 2) {
      return null;
    }
    if (!c.args().get(0).reps().equals(List.of(Rep.LIFTED))
        || !c.args().get(1).reps().equals(List.of(Rep.INT))) {
      return null;
    }
    Ident xsVar = c.args().get(0).id();
    Ident nVar = c.args().get(1).id();
    if (!(unwrapTick(c.body()) instanceof CaseE kase)) {
      return null;
    }
    if (!(unwrapTick(kase.scrut()) instanceof App s) || !s.args().isEmpty()
        || !s.fun().key().equals(nVar.key())) {
      return null;
    }
    if (kase.alts().size() != 2) {
      return null;
    }
    Alt litAlt = null;
    Alt defAlt = null;
    for (Alt a : kase.alts()) {
      if ("lit".equals(a.c()) && a.binders().isEmpty() && a.lit() != null
          && "1".equals(a.lit().value())) {
        if (litAlt != null) {
          return null;
        }
        litAlt = a;
      } else if ("default".equals(a.c()) && a.binders().isEmpty() && a.con() == null) {
        if (defAlt != null) {
          return null;
        }
        defAlt = a;
      } else {
        return null;
      }
    }
    if (litAlt == null || defAlt == null) {
      return null;
    }
    if (!(unwrapTick(litAlt.rhs()) instanceof App hit) || !hit.args().isEmpty()
        || !hit.fun().key().equals(xsVar.key())) {
      return null;
    }
    // JSTG binds unboxed primops via a single-default-alt CaseE
    // ({@code case -# n 1# of d -> inner d xs}); also accept LetE for
    // synthetic tests.
    Expr defBody = unwrapTick(defAlt.rhs());
    String decKey = null;
    if (defBody instanceof CaseE dc && dc.alts().size() == 1
        && "default".equals(dc.alts().get(0).c())
        && dc.alts().get(0).binders().isEmpty()
        && unwrapTick(dc.scrut()) instanceof OpE dec
        && "primop".equals(dec.op().k()) && "-#".equals(dec.op().name())
        && dec.args().size() == 2
        && dec.args().get(0) instanceof VarArg nv
        && (nv.id().key().equals(kase.binder().id().key())
            || nv.id().key().equals(nVar.key()))
        && dec.args().get(1) instanceof LitArg one && one.lit() != null
        && "1".equals(one.lit().value())) {
      decKey = dc.binder().id().key();
      defBody = unwrapTick(dc.alts().get(0).rhs());
    } else if (defBody instanceof LetE dl && !dl.rec() && dl.binds().size() == 1) {
      Bind db = dl.binds().get(0);
      if (db.rhs() instanceof Closure dc && dc.args().isEmpty()
          && unwrapTick(dc.body()) instanceof OpE dec
          && "primop".equals(dec.op().k()) && "-#".equals(dec.op().name())
          && dec.args().size() == 2
          && dec.args().get(0) instanceof VarArg nv
          && (nv.id().key().equals(kase.binder().id().key())
              || nv.id().key().equals(nVar.key()))
          && dec.args().get(1) instanceof LitArg one && one.lit() != null
          && "1".equals(one.lit().value())) {
        decKey = db.binder().id().key();
        defBody = unwrapTick(dl.body());
      }
    }
    if (decKey == null) {
      return null;
    }
    if (!(defBody instanceof App rec) || rec.args().size() != 2) {
      return null;
    }
    Ident inner = rec.fun();
    if (!(rec.args().get(1) instanceof VarArg xv) || !xv.id().key().equals(xsVar.key())) {
      return null;
    }
    if (!(rec.args().get(0) instanceof VarArg dv) || !dv.id().key().equals(decKey)) {
      return null;
    }
    if (!isDirectDropWorker(inner)) {
      return null;
    }
    return inner;
  }

  /** Plain drop worker: closed two-argument {@code (Int#, [Char])} list consumer. */
  private boolean isDirectDropWorker(Ident fun) {
    Bind b = currentTop(fun.key());
    if (b == null || !(b.rhs() instanceof Closure c) || c.args().size() != 2) {
      return false;
    }
    if (!c.args().get(0).reps().equals(List.of(Rep.INT))
        || !c.args().get(1).reps().equals(List.of(Rep.LIFTED))) {
      return false;
    }
    Ident listVar = c.args().get(1).id();
    if (!(unwrapTick(c.body()) instanceof CaseE kase)) {
      return false;
    }
    if (!(unwrapTick(kase.scrut()) instanceof App s) || !s.args().isEmpty()
        || !s.fun().key().equals(listVar.key())) {
      return false;
    }
    if (kase.alts().size() != 2) {
      return false;
    }
    boolean nil = false;
    boolean cons = false;
    for (Alt a : kase.alts()) {
      if (!"data".equals(a.c()) || a.con() == null) {
        return false;
      }
      if (isNilCon(a.con()) && a.binders().isEmpty()) {
        nil = true;
      } else if (a.con().key().equals(consColon.key()) && a.binders().size() == 2) {
        cons = true;
      } else {
        return false;
      }
    }
    return nil && cons;
  }

  /**
   * Level dispatch {@code case lvl43 of {False -> case lvl49 of
   * {False -> cons; True -> append}; True -> case n of {I# ww -> [let dsTmp
   * = ':' head tail in] case eqTake(ww, dsVal, needle) of {False -> cons;
   * True -> append}}}}.
   */
  private DispatchInfo matchPairedDispatch(Expr dispatch, String consKey, String appendKey,
      String headKey, String tailKey, Ident dsValKnown, boolean needConsTmp) {
    if (!(unwrapTick(dispatch) instanceof CaseE d43)) {
      return null;
    }
    if (!(unwrapTick(d43.scrut()) instanceof App s43) || !s43.args().isEmpty()) {
      return null;
    }
    Alt f43 = null;
    Alt t43 = null;
    for (Alt a : d43.alts()) {
      if (!"data".equals(a.c()) || a.con() == null || !a.binders().isEmpty()) {
        return null;
      }
      if (a.con().key().equals(conFalse.key())) {
        if (f43 != null) {
          return null;
        }
        f43 = a;
      } else if (a.con().key().equals(conTrue.key())) {
        if (t43 != null) {
          return null;
        }
        t43 = a;
      } else {
        return null;
      }
    }
    if (f43 == null || t43 == null) {
      return null;
    }
    if (!(unwrapTick(f43.rhs()) instanceof CaseE d49)) {
      return null;
    }
    if (!(unwrapTick(d49.scrut()) instanceof App s49) || !s49.args().isEmpty()) {
      return null;
    }
    if (!checkJoinCall(d49, consKey, appendKey)) {
      return null;
    }
    NCase nCase = matchNCase(t43.rhs());
    if (nCase == null) {
      return null;
    }
    Expr cont = nCase.cont();
    Ident dsVal;
    Expr eqRhs;
    if (needConsTmp) {
      if (!(unwrapTick(cont) instanceof LetE tle) || tle.rec() || tle.binds().size() != 1) {
        return null;
      }
      Bind tmp = tle.binds().get(0);
      if (!(tmp.rhs() instanceof ConRhs cr) || cr.con() == null
          || !cr.con().key().equals(consColon.key())) {
        return null;
      }
      if (cr.args().size() != 2) {
        return null;
      }
      if (!(cr.args().get(0) instanceof VarArg h0) || !h0.id().key().equals(headKey)) {
        return null;
      }
      if (!(cr.args().get(1) instanceof VarArg t0) || !t0.id().key().equals(tailKey)) {
        return null;
      }
      dsVal = tmp.binder().id();
      eqRhs = tle.body();
    } else {
      if (dsValKnown == null) {
        return null;
      }
      dsVal = dsValKnown;
      eqRhs = cont;
    }
    if (!(unwrapTick(eqRhs) instanceof CaseE eq)) {
      return null;
    }
    if (!(unwrapTick(eq.scrut()) instanceof App call) || call.args().size() != 3) {
      return null;
    }
    if (!call.fun().key().equals(lastDynamicEqTakeFun.key())) {
      return null;
    }
    if (!(call.args().get(0) instanceof VarArg w0)
        || !w0.id().key().equals(nCase.wwVar().key())) {
      return null;
    }
    if (!(call.args().get(1) instanceof VarArg d0) || !d0.id().key().equals(dsVal.key())) {
      return null;
    }
    if (!(call.args().get(2) instanceof VarArg n0)) {
      return null;
    }
    if (!checkJoinCall(eq, consKey, appendKey)) {
      return null;
    }
    if (countUses(dispatch, consKey) != 2 || countUses(dispatch, appendKey) != 2) {
      return null;
    }
    return new DispatchInfo(call.fun(), n0.id(), nCase, dsVal, s43.fun(), s49.fun());
  }

  /** Both Bool arms jump to the expected 0-argument joins. */
  private boolean checkJoinCall(Expr e, String falseKey, String trueKey) {
    if (!(unwrapTick(e) instanceof CaseE c)) {
      return false;
    }
    if (c.alts().size() != 2) {
      return false;
    }
    boolean f = false;
    boolean t = false;
    for (Alt a : c.alts()) {
      if (!"data".equals(a.c()) || a.con() == null || !a.binders().isEmpty()) {
        return false;
      }
      if (!(unwrapTick(a.rhs()) instanceof App u) || !u.args().isEmpty()) {
        return false;
      }
      if (a.con().key().equals(conFalse.key())) {
        if (f || !u.fun().key().equals(falseKey)) {
          return false;
        }
        f = true;
      } else if (a.con().key().equals(conTrue.key())) {
        if (t || !u.fun().key().equals(trueKey)) {
          return false;
        }
        t = true;
      } else {
        return false;
      }
    }
    return f && t;
  }

  /** Nil test for the empty-list arm result. */
  private boolean isNilExpr(Expr e) {
    if (e instanceof ConE ce) {
      return isNilCon(ce.con()) && ce.args().isEmpty();
    }
    if (e instanceof App a) {
      return a.args().isEmpty() && isNilRef(a.fun().key());
    }
    return false;
  }

  /** Every binder key declared inside an arm expression. */
  private static void armBinderKeys(Expr e, Set<String> out) {
    if (e instanceof CaseE c) {
      armBinderKeys(c.scrut(), out);
      out.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          out.add(b.id().key());
        }
        armBinderKeys(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        out.add(b.binder().id().key());
        if (b.rhs() instanceof Closure cl) {
          for (Binder p : cl.args()) {
            out.add(p.id().key());
          }
          armBinderKeys(cl.body(), out);
        }
      }
      armBinderKeys(l.body(), out);
    } else if (e instanceof TickE t) {
      armBinderKeys(t.body(), out);
    }
  }

  /**
   * Solo replace group (no cons-specialized companion): the cons arm
   * dispatches directly on the eq-take worker, without the static-Bool level
   * scaffolding. Each outcome may be a single-use join or inline.
   */
  private PrefixReplaceMatch matchSoloGroup(Closure c, String rKey) {
    DsCase dc = matchDsCase(c);
    if (dc == null) {
      return null;
    }
    String headKey = dc.consAlt().binders().get(0).id().key();
    String tailKey = dc.consAlt().binders().get(1).id().key();
    String dsWildKey = dc.dsCase().binder().id().key();
    FlatLets fl = flattenLets(unwrapTick(dc.consAlt().rhs()));
    if (fl.lets().size() > 2) {
      return null;
    }
    if (!(unwrapTick(fl.rest()) instanceof CaseE eq)) {
      return null;
    }
    if (!(unwrapTick(eq.scrut()) instanceof App call) || call.args().size() != 3) {
      return null;
    }
    if (!call.fun().key().equals(lastDynamicEqTakeFun.key())) {
      return null;
    }
    if (!(call.args().get(0) instanceof VarArg w0)
        || !(call.args().get(1) instanceof VarArg d0)
        || !(call.args().get(2) instanceof VarArg n0)) {
      return null;
    }
    if (!d0.id().key().equals(dsWildKey)) {
      return null;
    }
    String lenKey = w0.id().key();
    Alt fAlt = null;
    Alt tAlt = null;
    for (Alt a : eq.alts()) {
      if (!"data".equals(a.c()) || a.con() == null || !a.binders().isEmpty()) {
        return null;
      }
      if (a.con().key().equals(conFalse.key())) {
        if (fAlt != null) {
          return null;
        }
        fAlt = a;
      } else if (a.con().key().equals(conTrue.key())) {
        if (tAlt != null) {
          return null;
        }
        tAlt = a;
      } else {
        return null;
      }
    }
    if (fAlt == null || tAlt == null) {
      return null;
    }
    String consKey = null;
    String appendKey = null;
    AppendStep append = null;
    for (Bind j : fl.lets()) {
      if (!(j.rhs() instanceof Closure jc) || !jc.args().isEmpty()) {
        return null;
      }
      if (matchConsStep(jc.body(), headKey, tailKey, rKey)) {
        if (consKey != null) {
          return null;
        }
        consKey = j.binder().id().key();
      } else {
        AppendStep st = matchAppendStep(jc.body(), headKey, tailKey, rKey, null, false,
            lenKey, dsWildKey);
        if (st == null || append != null) {
          return null;
        }
        append = st;
        appendKey = j.binder().id().key();
      }
    }
    if (unwrapTick(fAlt.rhs()) instanceof App fj && fj.args().isEmpty()) {
      if (consKey == null || !fj.fun().key().equals(consKey)) {
        return null;
      }
    } else if (matchConsStep(fAlt.rhs(), headKey, tailKey, rKey)) {
      if (consKey != null) {
        return null;
      }
    } else {
      return null;
    }
    AppendStep tAppend;
    if (unwrapTick(tAlt.rhs()) instanceof App tj && tj.args().isEmpty()) {
      if (append == null || !tj.fun().key().equals(appendKey)) {
        return null;
      }
      tAppend = append;
    } else {
      tAppend = matchAppendStep(tAlt.rhs(), headKey, tailKey, rKey, null, false, lenKey,
          dsWildKey);
      if (tAppend == null || append != null) {
        return null;
      }
    }
    if (consKey != null && countUses(eq, consKey) != 1) {
      return null;
    }
    if (appendKey != null && countUses(eq, appendKey) != 1) {
      return null;
    }
    Set<String> bound = new LinkedHashSet<>();
    bound.add(dc.dsParam());
    armBinderKeys(c.body(), bound);
    if (bound.contains(lenKey) || bound.contains(n0.id().key())
        || bound.contains(tAppend.replVar().key())) {
      return null;
    }
    DispatchInfo d = new DispatchInfo(call.fun(), n0.id(), null, d0.id(), null, null);
    PrefixReplaceArm arm = new PrefixReplaceArm(d, tAppend);
    return new PrefixReplaceMatch(rKey, c.args().get(0), null, null, null, arm, null,
        call.fun(), tAppend.dropSeq().dropInner(), tAppend.appendFun(), null, null, null,
        w0.id());
  }

  /**
   * Mint (once per module) the closed recursive worker {@code
   * cbs_replacePrefix(len :: Int#, needle, replacement, ds)}, denoting
   * {@code replace} on an evaluated spine: {@code []} maps to {@code []}; a
   * cons cell whose {@code len}-prefix equals {@code needle} maps to {@code
   * replacement ++ rec(drop len ds)}; any other cons cell {@code c : cs}
   * maps to {@code ':' c (rec cs)}. Closed and reentrant, so direct lowering
   * admits it without allocation.
   */
  private Ident ensurePrefixReplaceWorker(Ident eqFun, Ident dropInner, Ident appendFun) {
    if (prefixReplaceWorker != null) {
      if (eqFun.key().equals(prefixReplaceEqFun.key())
          && dropInner.key().equals(prefixReplaceDropFun.key())
          && appendFun.key().equals(prefixReplaceAppendFun.key())) {
        return prefixReplaceWorker;
      }
      return null;
    }
    if (consColon == null || consNilCon == null || conTrue == null || conFalse == null
        || tyList == null || tyBool == null) {
      return null;
    }
    Ident worker = freshTop("cbs_replacePrefix");
    Binder lenB = new Binder(freshLocal("cbs_rpLen"), List.of(Rep.INT), false);
    Binder needleB = new Binder(freshLocal("cbs_rpNeedle"), List.of(Rep.LIFTED), false);
    Binder replB = new Binder(freshLocal("cbs_rpRepl"), List.of(Rep.LIFTED), false);
    Binder dsB = new Binder(freshLocal("cbs_rpDs"), List.of(Rep.LIFTED), false);
    Expr body = buildPrefixReplaceBody(worker, lenB.id(), needleB.id(), replB.id(),
        dsB.id(), eqFun, dropInner, appendFun);
    Closure cl = new Closure("reentrant", "current", List.of(),
        List.of(lenB, needleB, replB, dsB), body, List.of(Rep.LIFTED), false);
    pendingTopWorkers.add(new Bind(new Binder(worker, List.of(Rep.LIFTED), false), cl));
    prefixReplaceWorker = worker;
    prefixReplaceEqFun = eqFun;
    prefixReplaceDropFun = dropInner;
    prefixReplaceAppendFun = appendFun;
    return worker;
  }

  /**
   * Reference STG body for {@link #ensurePrefixReplaceWorker}: {@code case
   * ds of {[] -> []; c : cs -> case cbs_eqTakePrefix len ds needle of {True
   * -> let dropped = single-entry ($wunsafeDrop len ds); rest = updatable
   * (cbs_replacePrefix len needle replacement dropped) in ++ replacement
   * rest; False -> let next = updatable (cbs_replacePrefix len needle
   * replacement cs) in ':' c next}}}.
   */
  private Expr buildPrefixReplaceBody(Ident worker, Ident len, Ident needle, Ident repl,
      Ident ds, Ident eqFun, Ident dropInner, Ident appendFun) {
    List<Rep> lifted = List.of(Rep.LIFTED);
    Ident wildDs = freshLocal("cbs_rpW");
    Ident cB = freshLocal("cbs_rpC");
    Ident csB = freshLocal("cbs_rpCs");
    Ident wildEq = freshLocal("cbs_rpW");
    Ident nextB = freshLocal("cbs_rpNext");
    Ident dropB = freshLocal("cbs_rpDrop");
    Ident restB = freshLocal("cbs_rpRest");
    Expr recCs = new App(worker, List.of(new VarArg(len), new VarArg(needle),
        new VarArg(repl), new VarArg(csB)));
    Closure nextCl = new Closure("updatable", "current",
        captureFor(List.of(len, needle, repl, csB)), List.of(), recCs, lifted, false);
    Expr falseArm = new LetE(false, false,
        List.of(new Bind(new Binder(nextB, lifted, false), nextCl)),
        new ConE(consColon, List.of(new VarArg(cB), new VarArg(nextB)), List.of()));
    Expr recDrop = new App(worker, List.of(new VarArg(len), new VarArg(needle),
        new VarArg(repl), new VarArg(dropB)));
    Closure dropCl = new Closure("single-entry", "current", captureFor(List.of(len, ds)),
        List.of(), new App(dropInner, List.of(new VarArg(len), new VarArg(ds))),
        lifted, false);
    Closure restCl = new Closure("updatable", "current",
        captureFor(List.of(len, needle, repl, dropB)), List.of(), recDrop, lifted, false);
    Expr trueArm = new LetE(false, false,
        List.of(new Bind(new Binder(dropB, lifted, false), dropCl)),
        new LetE(false, false, List.of(new Bind(new Binder(restB, lifted, false), restCl)),
            new App(appendFun, List.of(new VarArg(repl), new VarArg(restB)))));
    Expr eqCase = new CaseE(
        new App(eqFun, List.of(new VarArg(len), new VarArg(ds), new VarArg(needle))),
        new Binder(wildEq, lifted, false), algAlt(tyBool),
        List.of(new Alt("data", conTrue, null, List.of(), trueArm),
            new Alt("data", conFalse, null, List.of(), falseArm)));
    return new CaseE(new App(ds, List.of()), new Binder(wildDs, lifted, false),
        algAlt(tyList),
        List.of(new Alt("data", consNilCon, null, List.of(),
            new ConE(consNilCon, List.of(), List.of())),
            new Alt("data", consColon, null,
                List.of(new Binder(cB, lifted, false), new Binder(csB, lifted, false)),
                eqCase)));
  }

  /** Rewrite the replace body to forward to the worker (unboxing n first). */
  private Bind forwardReplaceBind(PrefixReplaceMatch m, Bind b, Ident worker) {
    if (!(b.rhs() instanceof Closure c) || c.args().size() != 1) {
      return null;
    }
    Binder dsBinder = c.args().get(0);
    Ident needle = m.rArm().dispatch().needleVar();
    Ident repl = m.rArm().append().replVar();
    Expr call;
    if (m.soloLenVar() != null) {
      call = new App(worker, List.of(new VarArg(m.soloLenVar()), new VarArg(needle),
          new VarArg(repl), new VarArg(dsBinder.id())));
    } else {
      Ident ww = freshLocal("cbs_rpW");
      call = new CaseE(new App(m.nFun(), List.of()),
          new Binder(freshLocal("cbs_rpW"), m.nWildReps(), false), m.nAltType(),
          List.of(new Alt("data", conIntBox, null,
              List.of(new Binder(ww, List.of(Rep.INT), false)),
              new App(worker, List.of(new VarArg(ww), new VarArg(needle),
                  new VarArg(repl), new VarArg(dsBinder.id()))))));
    }
    List<Ident> free = new ArrayList<>();
    for (Ident id : freeIdents(call)) {
      if (!id.key().equals(dsBinder.id().key())) {
        free.add(id);
      }
    }
    Closure nc = new Closure(c.update(), c.ccs(), captureFor(free), List.copyOf(c.args()),
        call, c.typeReps(), c.deadEnd());
    return new Bind(b.binder(), nc);
  }

  /**
   * Rewrite the cons-specialized body to rebuild {@code ':' c cs} and forward
   * to the worker (unboxing n first).
   */
  private Bind forwardSpecializedBind(PrefixReplaceMatch m, Bind b, Ident worker) {
    if (m.sKey() == null || m.soloLenVar() != null) {
      return null;
    }
    if (!(b.rhs() instanceof Closure c) || c.args().size() != 2) {
      return null;
    }
    Binder scB = c.args().get(0);
    Binder scTailB = c.args().get(1);
    Ident needle = m.sArm().dispatch().needleVar();
    Ident repl = m.sArm().append().replVar();
    Ident tmp = freshLocal("cbs_rpDs");
    Ident ww = freshLocal("cbs_rpW");
    Expr call = new CaseE(new App(m.nFun(), List.of()),
        new Binder(freshLocal("cbs_rpW"), m.nWildReps(), false), m.nAltType(),
        List.of(new Alt("data", conIntBox, null,
            List.of(new Binder(ww, List.of(Rep.INT), false)),
            new App(worker, List.of(new VarArg(ww), new VarArg(needle), new VarArg(repl),
                new VarArg(tmp))))));
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(tmp, List.of(Rep.LIFTED), false),
            new ConRhs("current", consColon,
                List.of(new VarArg(scB.id()), new VarArg(scTailB.id())), List.of()))),
        call);
    List<Ident> free = new ArrayList<>();
    for (Ident id : freeIdents(body)) {
      if (!id.key().equals(scB.id().key()) && !id.key().equals(scTailB.id().key())) {
        free.add(id);
      }
    }
    Closure nc = new Closure(c.update(), c.ccs(), captureFor(free), List.copyOf(c.args()),
        body, c.typeReps(), c.deadEnd());
    return new Bind(b.binder(), nc);
  }

  /**
   * Mint (once per module) the shared recursive worker {@code
   * cbs_eqTakePrefixR(ww :: Int#, xs :: [Char], ys :: [Char])}, denoting
   * {@code eqString ys ($wunsafeTake ww xs)} exactly: the spine of {@code
   * ys} ({@code eqString}'s first argument) is forced first, then the spine
   * of {@code xs}, then each character pair (needle character first, taken
   * character second) is unboxed and compared with {@code eqChar#}; on
   * equality with {@code ww ==# 1#} only a null taken tail still matches
   * (the taken tail is never forced), otherwise the worker recurses on
   * {@code ww -# 1#}. Closed, reentrant, and emitted into the same recursive
   * top-level group as {@link #ensureEqTakePrefixWorker}, so {@code
   * JvmDirectWorkerLowering} lowers it to a zero-allocation loop.
   */
  private Ident ensureEqTakePrefixRWorker() {
    if (eqTakeRWorker != null) {
      return eqTakeRWorker;
    }
    if (consColon == null || consNilCon == null || conCharU == null
        || conTrue == null || conFalse == null || tyList == null || tyChar == null) {
      return null;
    }
    Ident worker = freshTop("cbs_eqTakePrefixR");
    Binder wwB = new Binder(freshLocal("cbs_eqW"), List.of(Rep.INT), false);
    Binder xsB = new Binder(freshLocal("cbs_eqDs"), List.of(Rep.LIFTED), false);
    Binder ysB = new Binder(freshLocal("cbs_eqNeedle"), List.of(Rep.LIFTED), false);
    Expr body = buildEqTakeRBody(worker, wwB.id(), xsB.id(), ysB.id());
    Closure cl = new Closure("reentrant", "current", List.of(),
        List.of(wwB, xsB, ysB), body, List.of(Rep.LIFTED), false);
    pendingTopWorkers.add(new Bind(new Binder(worker, List.of(Rep.LIFTED), false), cl));
    eqTakeRWorker = worker;
    return worker;
  }

  /** Flipped worker body for {@link #ensureEqTakePrefixRWorker} (see its contract). */
  private Expr buildEqTakeRBody(Ident worker, Ident ww, Ident xs, Ident ys) {
    List<Rep> lifted = List.of(Rep.LIFTED);
    List<Rep> ints = List.of(Rep.INT);
    List<Rep> words = List.of(Rep.WORD);
    Expr hit = new ConE(conTrue, List.of(), List.of());
    Expr miss = new ConE(conFalse, List.of(), List.of());
    Ident ysW = freshLocal("cbs_eqW");
    Ident xW1 = freshLocal("cbs_eqW");
    Ident dB = freshLocal("cbs_eqC");
    Ident dsB = freshLocal("cbs_eqCs");
    Ident xW2 = freshLocal("cbs_eqW");
    Ident cB = freshLocal("cbs_eqD");
    Ident csB = freshLocal("cbs_eqNs");
    Ident yW = freshLocal("cbs_eqW");
    Ident yhB = freshLocal("cbs_eqCh");
    Ident cW = freshLocal("cbs_eqW");
    Ident chB = freshLocal("cbs_eqCh");
    Ident eW = freshLocal("cbs_eqW");
    Ident wwW = freshLocal("cbs_eqW");
    Ident ww1B = freshLocal("cbs_eqN");
    Ident dsW = freshLocal("cbs_eqW");
    Ident u1 = freshLocal("cbs_eqU");
    Ident u2 = freshLocal("cbs_eqU");
    Ident u3 = freshLocal("cbs_eqU");
    Ident u4 = freshLocal("cbs_eqU");
    // Innermost first: the ww ==# 1# base case (a null taken tail still
    // matches without forcing the taken spine) and its decrement step.
    Expr dsCase = new CaseE(new App(dsB, List.of()),
        new Binder(dsW, lifted, false), algAlt(tyList),
        List.of(
            new Alt("data", consNilCon, null, List.of(), hit),
            new Alt("data", consColon, null,
                List.of(new Binder(u1, lifted, false), new Binder(u2, lifted, false)),
                miss)));
    Expr recCall = new App(worker,
        List.of(new VarArg(ww1B), new VarArg(csB), new VarArg(dsB)));
    Expr decCase = new CaseE(
        new OpE(minusOp(), List.of(new VarArg(ww), new LitArg(intLit(1))), ints, null),
        new Binder(ww1B, ints, false), primIntAlt(),
        List.of(new Alt("default", null, null, List.of(), recCall)));
    Expr wwCase = new CaseE(new App(ww, List.of()),
        new Binder(wwW, ints, false), primIntAlt(),
        List.of(
            new Alt("lit", null, intLit(1), List.of(), dsCase),
            new Alt("default", null, null, List.of(), decCase)));
    Expr eqCase = new CaseE(
        new OpE(eqCharOp(), List.of(new VarArg(yhB), new VarArg(chB)), ints, null),
        new Binder(eW, ints, false), primIntAlt(),
        List.of(
            new Alt("lit", null, intLit(1), List.of(), wwCase),
            new Alt("default", null, null, List.of(), miss)));
    Expr cCase = new CaseE(new App(cB, List.of()),
        new Binder(cW, lifted, false), algAlt(tyChar),
        List.of(
            new Alt("data", conCharU, null, List.of(new Binder(chB, words, false)), eqCase),
            new Alt("default", null, null, List.of(), miss)));
    Expr dCase = new CaseE(new App(dB, List.of()),
        new Binder(yW, lifted, false), algAlt(tyChar),
        List.of(
            new Alt("data", conCharU, null, List.of(new Binder(yhB, words, false)), cCase),
            new Alt("default", null, null, List.of(), miss)));
    Expr xsCons = new CaseE(new App(xs, List.of()),
        new Binder(xW2, lifted, false), algAlt(tyList),
        List.of(
            new Alt("data", consNilCon, null, List.of(), miss),
            new Alt("data", consColon, null,
                List.of(new Binder(cB, lifted, false), new Binder(csB, lifted, false)),
                dCase)));
    Expr xsEmpty = new CaseE(new App(xs, List.of()),
        new Binder(xW1, lifted, false), algAlt(tyList),
        List.of(
            new Alt("data", consNilCon, null, List.of(), hit),
            new Alt("data", consColon, null,
                List.of(new Binder(u3, lifted, false), new Binder(u4, lifted, false)),
                miss)));
    return new CaseE(new App(ys, List.of()),
        new Binder(ysW, lifted, false), algAlt(tyList),
        List.of(
            new Alt("data", consNilCon, null, List.of(), xsEmpty),
            new Alt("data", consColon, null,
                List.of(new Binder(dB, lifted, false), new Binder(dsB, lifted, false)),
                xsCons)));
  }

  /**
   * Mint (once per module) the shared recursive worker
   * {@code cbs_eqTakePrefix(ww :: Int#, ds :: [Char], needle :: [Char])},
   * denoting {@code eqString ($wunsafeTake ww ds) needle} exactly:
   * the spine of {@code ds} is forced first, then the spine of
   * {@code needle}, then each character pair is unboxed and compared with
   * {@code eqChar#}; on equality with {@code ww ==# 1#} only a null tail
   * still matches, otherwise the worker recurses on {@code ww -# 1#}.
   * This mirrors {@code unsafeTake} bit-for-bit — including its whole-list
   * behavior for {@code ww <= 0} (which falls out of the recursion with no
   * special arm) — while allocating zero {@code (:)} cells itself.
   */
  private Ident ensureEqTakePrefixWorker() {
    if (eqTakeWorker != null) {
      return eqTakeWorker;
    }
    if (consColon == null || consNilCon == null || conCharU == null
        || conTrue == null || conFalse == null || tyList == null || tyChar == null) {
      return null;
    }
    Ident worker = freshTop("cbs_eqTakePrefix");
    Binder wwB = new Binder(freshLocal("cbs_eqW"), List.of(Rep.INT), false);
    Binder dsB = new Binder(freshLocal("cbs_eqDs"), List.of(Rep.LIFTED), false);
    Binder ndB = new Binder(freshLocal("cbs_eqNeedle"), List.of(Rep.LIFTED), false);
    Expr body = buildEqTakeBody(worker, wwB.id(), dsB.id(), ndB.id());
    Closure cl = new Closure("reentrant", "current", List.of(),
        List.of(wwB, dsB, ndB), body, List.of(Rep.LIFTED), false);
    pendingTopWorkers.add(new Bind(new Binder(worker, List.of(Rep.LIFTED), false), cl));
    eqTakeWorker = worker;
    return worker;
  }

  private Op eqCharOp() {
    return new Op("primop", "eqChar#", null, null, null, null, null);
  }

  private Op minusOp() {
    return new Op("primop", "-#", null, null, null, null, null);
  }

  /** Worker body for {@link #ensureEqTakePrefixWorker} (see its contract). */
  private Expr buildEqTakeBody(Ident worker, Ident ww, Ident ds, Ident needle) {
    List<Rep> lifted = List.of(Rep.LIFTED);
    List<Rep> ints = List.of(Rep.INT);
    List<Rep> words = List.of(Rep.WORD);
    Expr hit = new ConE(conTrue, List.of(), List.of());
    Expr miss = new ConE(conFalse, List.of(), List.of());
    // Fresh binders for every case/alt position (Verify + round-trip need
    // globally unique locals).
    Ident dsW = freshLocal("cbs_eqW");
    Ident nW1 = freshLocal("cbs_eqW");
    Ident cB = freshLocal("cbs_eqC");
    Ident csB = freshLocal("cbs_eqCs");
    Ident nW2 = freshLocal("cbs_eqW");
    Ident dB = freshLocal("cbs_eqD");
    Ident nsB = freshLocal("cbs_eqNs");
    Ident cW = freshLocal("cbs_eqW");
    Ident chB = freshLocal("cbs_eqCh");
    Ident dW = freshLocal("cbs_eqW");
    Ident dhB = freshLocal("cbs_eqCh");
    Ident eW = freshLocal("cbs_eqW");
    Ident wwW = freshLocal("cbs_eqW");
    Ident ww1B = freshLocal("cbs_eqN");
    Ident nsW = freshLocal("cbs_eqW");
    Ident u1 = freshLocal("cbs_eqU");
    Ident u2 = freshLocal("cbs_eqU");
    Ident u3 = freshLocal("cbs_eqU");
    Ident u4 = freshLocal("cbs_eqU");
    // Innermost first: the ww ==# 1# base case and its decrement step.
    Expr nsCase = new CaseE(new App(nsB, List.of()),
        new Binder(nsW, lifted, false), algAlt(tyList),
        List.of(
            new Alt("data", consNilCon, null, List.of(), hit),
            new Alt("data", consColon, null,
                List.of(new Binder(u1, lifted, false), new Binder(u2, lifted, false)),
                miss)));
    Expr recCall = new App(worker,
        List.of(new VarArg(ww1B), new VarArg(csB), new VarArg(nsB)));
    Expr decCase = new CaseE(
        new OpE(minusOp(), List.of(new VarArg(ww), new LitArg(intLit(1))), ints, null),
        new Binder(ww1B, ints, false), primIntAlt(),
        List.of(new Alt("default", null, null, List.of(), recCall)));
    Expr wwCase = new CaseE(new App(ww, List.of()),
        new Binder(wwW, ints, false), primIntAlt(),
        List.of(
            new Alt("lit", null, intLit(1), List.of(), nsCase),
            new Alt("default", null, null, List.of(), decCase)));
    Expr eqCase = new CaseE(
        new OpE(eqCharOp(), List.of(new VarArg(chB), new VarArg(dhB)), ints, null),
        new Binder(eW, ints, false), primIntAlt(),
        List.of(
            new Alt("lit", null, intLit(1), List.of(), wwCase),
            new Alt("default", null, null, List.of(), miss)));
    Expr dCase = new CaseE(new App(dB, List.of()),
        new Binder(dW, lifted, false), algAlt(tyChar),
        List.of(
            new Alt("data", conCharU, null, List.of(new Binder(dhB, words, false)), eqCase),
            new Alt("default", null, null, List.of(), miss)));
    Expr cCase = new CaseE(new App(cB, List.of()),
        new Binder(cW, lifted, false), algAlt(tyChar),
        List.of(
            new Alt("data", conCharU, null, List.of(new Binder(chB, words, false)), dCase),
            new Alt("default", null, null, List.of(), miss)));
    Expr needleCons = new CaseE(new App(needle, List.of()),
        new Binder(nW2, lifted, false), algAlt(tyList),
        List.of(
            new Alt("data", consNilCon, null, List.of(), miss),
            new Alt("data", consColon, null,
                List.of(new Binder(dB, lifted, false), new Binder(nsB, lifted, false)),
                cCase)));
    Expr needleEmpty = new CaseE(new App(needle, List.of()),
        new Binder(nW1, lifted, false), algAlt(tyList),
        List.of(
            new Alt("data", consNilCon, null, List.of(), hit),
            new Alt("data", consColon, null,
                List.of(new Binder(u3, lifted, false), new Binder(u4, lifted, false)),
                miss)));
    return new CaseE(new App(ds, List.of()),
        new Binder(dsW, lifted, false), algAlt(tyList),
        List.of(
            new Alt("data", consNilCon, null, List.of(), needleEmpty),
            new Alt("data", consColon, null,
                List.of(new Binder(cB, lifted, false), new Binder(csB, lifted, false)),
                needleCons)));
  }

  /**
   * Inline k-prefix match on the list variable {@code s}: nested
   * {@code (:)} / {@code C#} cases with one {@code ord#} literal-alt case
   * per character, returning {@code hit} after {@code k} matches and
   * {@code miss} on any mismatch or short spine. Zero allocation.
   */
  private Expr buildPrefixMatch(Ident s, byte[] needle, Expr hit, Expr miss) {
    Ident[] rests = new Ident[needle.length + 1];
    rests[0] = s;
    for (int i = 1; i <= needle.length; i++) {
      rests[i] = freshLocal("w28_r");
    }
    Expr out = hit;
    for (int i = needle.length - 1; i >= 0; i--) {
      int b = needle[i] & 0xFF;
      Ident ci = freshLocal("w28_c");
      Ident ri = rests[i + 1];
      Ident hi = freshLocal("w28_h");
      Ident ow = freshLocal("w28_ow");
      Ident cw = freshLocal("w28_cw");
      Ident sw = freshLocal("w28_sw");
      Expr ordCase = new CaseE(
          new OpE(ordOp(), List.of(new VarArg(hi)), List.of(Rep.INT), null),
          new Binder(ow, List.of(Rep.INT), false),
          primIntAlt(),
          List.of(
              new Alt("lit", null, intLit(b), List.of(), out),
              new Alt("default", null, null, List.of(), miss)));
      Expr charCase = new CaseE(new App(ci, List.of()),
          new Binder(cw, List.of(Rep.LIFTED), false),
          algAlt(tyChar),
          List.of(
              new Alt("data", conCharU, null,
                  List.of(new Binder(hi, List.of(Rep.WORD), false)), ordCase),
              new Alt("default", null, null, List.of(), miss)));
      out = new CaseE(new App(rests[i], List.of()),
          new Binder(sw, List.of(Rep.LIFTED), false),
          algAlt(tyList),
          List.of(
              new Alt("data", consColon, null,
                  List.of(new Binder(ci, List.of(Rep.LIFTED), false),
                      new Binder(ri, List.of(Rep.LIFTED), false)),
                  charCase),
              new Alt("default", null, null, List.of(), miss)));
    }
    return out;
  }

  /**
   * {@code elem dict x xs} with the character-equality dictionary and a
   * fully static ASCII list: an inline {@code C#} + {@code ord#} literal
   * cascade over {@code x} returning constructor {@code True}/{@code False}
   * values, with no spine, dictionary, or per-element call.
   */
  private Expr tryElemStatic(OptCtx ctx, App a) {
    if (!isElemFun(a)) {
      return null;
    }
    if (!isCharEqDict(a.args().get(0))) {
      return null;
    }
    if (!(a.args().get(1) instanceof VarArg x)) {
      return null;
    }
    byte[] bytes = resolveStaticBytes(a.args().get(2));
    if (bytes == null || bytes.length > MAX_UNROLL) {
      return null;
    }
    if (tyChar == null || conCharU == null || conTrue == null
        || conFalse == null) {
      return null;
    }
    ctx.recordMatch(NAME, "elem-static");
    Expr hit = new ConE(conTrue, List.of(), List.of());
    Expr miss = new ConE(conFalse, List.of(), List.of());
    ctx.recordRewrite(NAME, "elem-static");
    return buildElemTest(x.id(), bytes, hit, miss);
  }

  /** Inline character-membership cascade over {@code x} (see above). */
  private Expr buildElemTest(Ident x, byte[] bytes, Expr hit, Expr miss) {
    Ident cw = freshLocal("w28_ew");
    Ident hi = freshLocal("w28_eh");
    Expr chain = miss;
    for (int i = bytes.length - 1; i >= 0; i--) {
      int b = bytes[i] & 0xFF;
      Ident ow = freshLocal("w28_eow");
      chain = new CaseE(
          new OpE(ordOp(), List.of(new VarArg(hi)), List.of(Rep.INT), null),
          new Binder(ow, List.of(Rep.INT), false),
          primIntAlt(),
          List.of(
              new Alt("lit", null, intLit(b), List.of(), hit),
              new Alt("default", null, null, List.of(), chain)));
    }
    return new CaseE(new App(x, List.of()),
        new Binder(cw, List.of(Rep.LIFTED), false),
        algAlt(tyChar),
        List.of(
            new Alt("data", conCharU, null,
                List.of(new Binder(hi, List.of(Rep.WORD), false)), chain),
            new Alt("default", null, null, List.of(), miss)));
  }

  // --------------------------------------------- Slice A: span-strict ($wspan)
  //
  // <p>JFR on {@code json-parse-render} shows
  // {@code GHC.Internal.List.$wspan} plus selector thunks among the top JVM
  // allocators. {@code $wspan} is the strict worker behind {@code span}: it
  // walks the list while the predicate holds. The stock compilation builds
  // the taken prefix through lazy selector thunks ({@code Thunk.ofRef2} /
  // {@code Thunk.selector}). When the case continuation strictly demands the
  // suffix on every non-raising path, the whole walk is forced anyway, so
  // the lazy walk is replaced with a closed strict worker that accumulates
  // the prefix in a local reversed buffer (zero thunks) and reverses it once
  // at the end:
  //
  // <pre>
  //   case ($wspan p xs) of (# ys, zs #) -&gt; rhs   (zs strictly demanded)
  //     =&gt;
  //   case (cbs_spanStrict p xs []) of (ys, zs) -&gt; rhs
  // </pre>
  //
  // <p>{@code cbs_spanStrict} returns a strict boxed pair (single
  // {@code LIFTED} result, all-{@code LIFTED} parameters, reentrant, no free
  // variables), which is directly {@code $jvmDirect}-admissible. The worker
  // forces no more than the lazy program would under a strictly-demanding
  // continuation (see {@link #demandedStrictly}), so laziness is preserved;
  // in particular the shape {@code take 2 (fst (span (const True) infinite))}
  // is refused because the suffix binder is unused.

  /** Enclosing function context for the finite-accumulator walk. */
  private record FunScope(String key, List<Binder> formals, Expr body) {}

  private static int formalIndex(FunScope scope, String key) {
    List<Binder> fs = scope.formals();
    for (int i = 0; i < fs.size(); i++) {
      if (fs.get(i).id().key().equals(key)) {
        return i;
      }
    }
    return -1;
  }

  private static FunScope lookupScope(ArrayDeque<FunScope> stack, String key) {
    for (FunScope s : stack) {
      if (formalIndex(s, key) >= 0) {
        return s;
      }
    }
    return null;
  }

  private static boolean isLiftedBinder(Binder b) {
    return b.reps() != null && b.reps().equals(List.of(Rep.LIFTED));
  }

  private boolean isWspanFun(App a) {
    if (!"$wspan".equals(a.fun().name()) || a.args().size() != 2) {
      return false;
    }
    External e = exts.get(a.fun().key());
    if (e == null || e.arity() != 2) {
      return false;
    }
    String mod = a.fun().module();
    return "GHC.Internal.List".equals(mod) || "GHC.List".equals(mod)
        || "Data.OldList".equals(mod);
  }

  private boolean isReverseFun(App a) {
    if (!"reverse".equals(a.fun().name()) || a.args().size() != 1) {
      return false;
    }
    External e = exts.get(a.fun().key());
    if (e == null || e.arity() != 1) {
      return false;
    }
    String mod = a.fun().module();
    return "GHC.Internal.List".equals(mod) || "GHC.List".equals(mod)
        || "Data.OldList".equals(mod);
  }

  private boolean isReverse1Fun(App a) {
    if (!"reverse1".equals(a.fun().name()) || a.args().size() != 2) {
      return false;
    }
    External e = exts.get(a.fun().key());
    if (e == null || e.arity() != 2) {
      return false;
    }
    String mod = a.fun().module();
    return "GHC.Internal.List".equals(mod) || "GHC.List".equals(mod)
        || "Data.OldList".equals(mod);
  }

  private boolean isConsCon(Ident con) {
    return con != null && consColon != null && con.key().equals(consColon.key());
  }

  /** Case scrutinee with tick wrappers removed. */
  private static Expr unwrapTick(Expr e) {
    while (e instanceof TickE t) {
      e = t.body();
    }
    return e;
  }

  private Expr trySpanStrict(OptCtx ctx, CaseE c) {
    CaseE innerPrefix = null;
    Expr rawScrut = unwrapTick(c.scrut());
    if (rawScrut instanceof CaseE inner
        && inner.alts().size() == 1
        && inner.alts().get(0).con() == null
        && inner.alts().get(0).lit() == null
        && inner.alts().get(0).binders().isEmpty()) {
      innerPrefix = inner;
      rawScrut = unwrapTick(inner.alts().get(0).rhs());
    }
    if (!(rawScrut instanceof App wspan)) {
      return null;
    }
    if (!isWspanFun(wspan)) {
      return null;
    }
    if (!(wspan.args().get(0) instanceof VarArg pred)
        || !(wspan.args().get(1) instanceof VarArg xs)) {
      return null;
    }
    if (c.alts().size() != 1) {
      return null;
    }
    Alt a = c.alts().get(0);
    if (a.binders().size() != 2) {
      return null;
    }
    if (a.con() == null || !"(#,#)".equals(a.con().name())) {
      return null;
    }
    Binder ysB = a.binders().get(0);
    Binder zsB = a.binders().get(1);
    if (!isLiftedBinder(ysB) || !isLiftedBinder(zsB)) {
      return null;
    }
    String ysK = ysB.id().key();
    String zsK = zsB.id().key();
    if (ysK.equals(zsK)) {
      return null;
    }
    // The old binder scrutinized an unboxed tuple; the new binder a boxed
    // pair. If the continuation mentions the old binder, the values differ.
    if (c.binder() != null && countUses(a.rhs(), c.binder().id().key()) > 0) {
      return null;
    }
    // Shadow guard: rebound predicate/list names would be captured.
    if (bindsKey(a.rhs(), pred.id().key()) || bindsKey(a.rhs(), xs.id().key())) {
      return null;
    }
    if (innerPrefix != null && innerPrefix.binder() != null) {
      String bk = innerPrefix.binder().id().key();
      if (bk.equals(ysK) || bk.equals(zsK)
          || (c.binder() != null && bk.equals(c.binder().id().key()))
          || countUses(a.rhs(), bk) > 0
          || bindsKey(a.rhs(), bk)) {
        return null;
      }
    }
    ctx.recordMatch(NAME, "span-strict");
    if (!demandedStrictly(a.rhs(), ysK, zsK, 0)) {
      return null;
    }
    Ident worker = ensureSpanStrictWorker();
    if (worker == null) {
      return null;
    }
    Binder pairBinder = new Binder(
        c.binder() != null ? c.binder().id() : freshLocal("cbs_ssPair"),
        List.of(Rep.LIFTED), false);
    CaseE out = new CaseE(
        new App(worker, List.of(new VarArg(pred.id()), new VarArg(xs.id()),
            new VarArg(nilValue))),
        pairBinder, algAlt(pairTycon),
        List.of(new Alt("data", pairCon, null, List.of(ysB, zsB), a.rhs())));
    Expr res = out;
    if (innerPrefix != null) {
      Alt ia = innerPrefix.alts().get(0);
      res = new CaseE(innerPrefix.scrut(), innerPrefix.binder(),
          innerPrefix.altType(),
          List.of(new Alt(ia.c(), ia.con(), ia.lit(), ia.binders(), out)));
    }
    ctx.recordRewrite(NAME, "span-strict");
    return res;
  }

  /**
   * True when {@code rhs} strictly demands the suffix {@code zs} on every
   * non-raising path. {@code ysK} is the taken-prefix binder (nullable once
   * the prefix has been opened: only the suffix still matters).
   */
  private boolean demandedStrictly(Expr e, String ysK, String zsK, int depth) {
    if (depth > 8 || e == null) {
      return false;
    }
    if (e instanceof CaseE c) {
      Expr scrut = unwrapTick(c.scrut());
      if (scrut instanceof App s && s.args().isEmpty()) {
        String sk = s.fun().key();
        if (sk.equals(zsK)) {
          return true;
        }
        if (ysK != null && sk.equals(ysK)) {
          for (Alt a : c.alts()) {
            if (a.con() != null && isConsCon(a.con()) && a.binders().size() == 2) {
              if (!demandedStrictly(a.rhs(), null, zsK, depth + 1)) {
                return false;
              }
            } else if (a.con() != null && consNilCon != null
                && a.con().key().equals(consNilCon.key())) {
              // [] arm: the prefix is empty, so the worker forced nothing
              // beyond the first cell; any arm (error or const) is safe.
              continue;
            } else if (a.con() == null && a.lit() == null) {
              if (!demandedStrictly(a.rhs(), null, zsK, depth + 1)) {
                return false;
              }
            } else {
              return false;
            }
          }
          return true;
        }
      }
      boolean live = false;
      for (Alt a : c.alts()) {
        if (isRaising(a.rhs())) {
          continue;
        }
        live = true;
        for (Binder x : a.binders()) {
          if (x.id().key().equals(zsK)
              || (ysK != null && x.id().key().equals(ysK))) {
            return false;
          }
        }
        if (c.binder() != null && (c.binder().id().key().equals(zsK)
            || (ysK != null && c.binder().id().key().equals(ysK)))) {
          return false;
        }
        if (!demandedStrictly(a.rhs(), ysK, zsK, depth + 1)) {
          return false;
        }
      }
      return live;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.binder().id().key().equals(zsK)
            || (ysK != null && b.binder().id().key().equals(ysK))) {
          return false;
        }
      }
      return demandedStrictly(l.body(), ysK, zsK, depth + 1);
    }
    if (e instanceof TickE t) {
      return demandedStrictly(t.body(), ysK, zsK, depth + 1);
    }
    if (e instanceof App app) {
      Bind hb = currentTop(app.fun().key());
      if (hb == null || !(hb.rhs() instanceof Closure h) || h.args().isEmpty()) {
        return false;
      }
      if (app.args().size() != h.args().size()) {
        return false;
      }
      for (int i = 0; i < app.args().size(); i++) {
        if (!(app.args().get(i) instanceof VarArg v)) {
          continue;
        }
        if (v.id().key().equals(zsK)) {
          return immediatelyScrutinizes(h.body(), h.args().get(i).id().key());
        }
        if (ysK != null && v.id().key().equals(ysK)) {
          String zFormal = null;
          for (int j = 0; j < app.args().size(); j++) {
            if (app.args().get(j) instanceof VarArg w
                && w.id().key().equals(zsK)) {
              zFormal = h.args().get(j).id().key();
            }
          }
          if (zFormal == null) {
            return false;
          }
          return helperScrutinizesPrefix(h.body(),
              h.args().get(i).id().key(), zFormal, depth + 1);
        }
      }
      return false;
    }
    return false;
  }

  /** Helper body is (modulo ticks) a case directly on the formal. */
  private static boolean immediatelyScrutinizes(Expr body, String formalK) {
    Expr b = unwrapTick(body);
    if (!(b instanceof CaseE c)) {
      return false;
    }
    Expr scrut = unwrapTick(c.scrut());
    return scrut instanceof App s && s.args().isEmpty()
        && s.fun().key().equals(formalK);
  }

  /**
   * Helper body cases directly on the prefix formal; every cons/default arm
   * strictly demands the suffix formal (nil arms are safe: an empty prefix
   * forced nothing beyond the first cell).
   */
  private boolean helperScrutinizesPrefix(Expr body, String yFormal,
      String zFormal, int depth) {
    Expr b = unwrapTick(body);
    if (!(b instanceof CaseE c)) {
      return false;
    }
    Expr scrut = unwrapTick(c.scrut());
    if (!(scrut instanceof App s) || !s.args().isEmpty()
        || !s.fun().key().equals(yFormal)) {
      return false;
    }
    for (Alt a : c.alts()) {
      if (a.con() != null && isConsCon(a.con()) && a.binders().size() == 2) {
        if (!demandedStrictly(a.rhs(), null, zFormal, depth)) {
          return false;
        }
      } else if (a.con() != null && consNilCon != null
          && a.con().key().equals(consNilCon.key())) {
        continue;
      } else if (a.con() == null && a.lit() == null) {
        if (!demandedStrictly(a.rhs(), null, zFormal, depth)) {
          return false;
        }
      } else {
        return false;
      }
    }
    return true;
  }

  /** Calls to error-like bottoms (error/undefined/patError/throw/...). */
  private static boolean isRaising(Expr e) {
    e = unwrapTick(e);
    if (e instanceof App a) {
      String n = a.fun().name();
      return n.contains("error") || n.contains("Error")
          || n.contains("undefined") || n.contains("panic")
          || n.contains("throw") || n.equals("raise#") || n.equals("raiseIO#");
    }
    return false;
  }

  /**
   * Mint (once per module) the shared strict worker
   * {@code cbs_spanStrict(pred :: *, xs :: [*], acc :: [*])}: while
   * {@code pred x} holds, accumulate {@code x} onto the reversed buffer
   * {@code acc} with zero thunks; at the end (or at the first miss) reverse
   * {@code acc} once via {@link #ensureRevWorker} and return the strict
   * boxed pair {@code (ys, zs)}. Denotationally exactly {@code $wspan}
   * followed by pair construction.
   */
  private Ident ensureSpanStrictWorker() {
    if (spanStrictWorker != null) {
      return spanStrictWorker;
    }
    if (consColon == null || consNilCon == null || conTrue == null
        || conFalse == null || tyList == null || tyBool == null
        || pairCon == null || pairTycon == null || nilValue == null) {
      return null;
    }
    if (ensureRevWorker() == null) {
      return null;
    }
    List<Rep> lifted = List.of(Rep.LIFTED);
    Ident worker = freshTop("cbs_spanStrict");
    Binder predB = new Binder(freshLocal("cbs_ssPred"), lifted, false);
    Binder xsB = new Binder(freshLocal("cbs_ssXs"), lifted, false);
    Binder accB = new Binder(freshLocal("cbs_ssAcc"), lifted, false);
    Ident wXs = freshLocal("cbs_ssW");
    Ident xB = freshLocal("cbs_ssX");
    Ident xtB = freshLocal("cbs_ssXt");
    Ident wP = freshLocal("cbs_ssP");
    Ident wR1 = freshLocal("cbs_ssR");
    Ident wR2 = freshLocal("cbs_ssR");
    Ident acc2B = freshLocal("cbs_ssAcc2");
    Expr epiNil = new CaseE(
        new App(revWorker,
            List.of(new VarArg(accB.id()), new VarArg(nilValue))),
        new Binder(wR1, lifted, false), algAlt(tyList),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(pairCon,
                List.of(new VarArg(wR1), new VarArg(nilValue)), List.of()))));
    Expr epiMiss = new CaseE(
        new App(revWorker,
            List.of(new VarArg(accB.id()), new VarArg(nilValue))),
        new Binder(wR2, lifted, false), algAlt(tyList),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(pairCon,
                List.of(new VarArg(wR2), new VarArg(wXs)), List.of()))));
    Expr goOn = new LetE(false, false,
        List.of(new Bind(new Binder(acc2B, lifted, false),
            new ConRhs("current", consColon,
                List.of(new VarArg(xB), new VarArg(accB.id())), List.of()))),
        new App(worker, List.of(new VarArg(predB.id()), new VarArg(xtB),
            new VarArg(acc2B))));
    Expr consArm = new CaseE(
        new App(predB.id(), List.of(new VarArg(xB))),
        new Binder(wP, lifted, false), algAlt(tyBool),
        List.of(
            new Alt("data", conTrue, null, List.of(), goOn),
            new Alt("data", conFalse, null, List.of(), epiMiss)));
    Expr body = new CaseE(new App(xsB.id(), List.of()),
        new Binder(wXs, lifted, false), algAlt(tyList),
        List.of(
            new Alt("data", consNilCon, null, List.of(), epiNil),
            new Alt("data", consColon, null,
                List.of(new Binder(xB, lifted, false),
                    new Binder(xtB, lifted, false)),
                consArm)));
    Closure cl = new Closure("reentrant", "current", List.of(),
        List.of(predB, xsB, accB), body, List.of(Rep.LIFTED), false);
    pendingTopWorkers.add(
        new Bind(new Binder(worker, List.of(Rep.LIFTED), false), cl));
    spanStrictWorker = worker;
    return worker;
  }

  /**
   * Mint (once per module) {@code cbs_rev(xs :: [*], acc :: [*])}: the
   * closed strict tail-recursive reversal used by both Slice A rules.
   * Single {@code LIFTED} result, all-{@code LIFTED} parameters, reentrant,
   * no free variables: {@code $jvmDirect}-admissible.
   */
  private Ident ensureRevWorker() {
    if (revWorker != null) {
      return revWorker;
    }
    if (consColon == null || consNilCon == null || tyList == null) {
      return null;
    }
    List<Rep> lifted = List.of(Rep.LIFTED);
    Ident worker = freshTop("cbs_rev");
    Binder xsB = new Binder(freshLocal("cbs_revXs"), lifted, false);
    Binder accB = new Binder(freshLocal("cbs_revAcc"), lifted, false);
    Ident wB = freshLocal("cbs_revW");
    Ident yB = freshLocal("cbs_revY");
    Ident ysB = freshLocal("cbs_revYs");
    Ident acc2B = freshLocal("cbs_revAcc2");
    Expr rec = new App(worker,
        List.of(new VarArg(ysB), new VarArg(acc2B)));
    Expr consBody = new LetE(false, false,
        List.of(new Bind(new Binder(acc2B, lifted, false),
            new ConRhs("current", consColon,
                List.of(new VarArg(yB), new VarArg(accB.id())), List.of()))),
        rec);
    Expr body = new CaseE(new App(xsB.id(), List.of()),
        new Binder(wB, lifted, false), algAlt(tyList),
        List.of(
            new Alt("data", consNilCon, null, List.of(),
                new App(accB.id(), List.of())),
            new Alt("data", consColon, null,
                List.of(new Binder(yB, lifted, false),
                    new Binder(ysB, lifted, false)),
                consBody)));
    Closure cl = new Closure("reentrant", "current", List.of(),
        List.of(xsB, accB), body, List.of(Rep.LIFTED), false);
    pendingTopWorkers.add(
        new Bind(new Binder(worker, List.of(Rep.LIFTED), false), cl));
    revWorker = worker;
    return worker;
  }

  // ----------------------- W28E S3B: either-pair-span-strict (Rule 1)
  //
  // <p>Call-site strict specialization of {@code Either err ([Char],[Char])}
  // span helpers (such as {@code parseIntPart} / {@code $sparseIntPart}).
  // The helpers themselves must stay lazy (an external caller may inspect
  // {@code Right _} without demanding the suffix), so the earlier
  // {@code span-strict} rule soundly refuses to rewrite inside them.
  // However, a call site of the general form
  // {@code case f(args) of { Left l -> ...; Right r -> case r of
  // (ys,zs) -> tupRhs }} with {@code demandedStrictly(tupRhs, ys, zs)}
  // observes the pair strictly on every non-raising path. Such a site may
  // call a strict clone {@code cbs_strictEitherSpan_f} whose lazy
  // {@code $wspan} + selector thunks are replaced by a direct strict
  // {@code cbs_spanStrict} case. The clone is denotationally equal to the
  // original under any strictly-demanding context (same control flow, same
  // {@code Left} leaves, same pair values, strictly computed), while the
  // exported original is left 100% untouched for lazy callers.

  /** Destructured strict {@code Either}-then-pair call site. */
  private record EitherPairSite(App call, Alt leftAlt, Alt rightAlt, Binder rB,
      CaseE tupCase, Alt pairAlt, Binder ysB, Binder zsB, Expr tupRhs) {}

  private EitherPairSite matchEitherPairSite(CaseE c) {
    Expr rawScrut = unwrapTick(c.scrut());
    if (!(rawScrut instanceof App call)) {
      return null;
    }
    if (c.alts().size() != 2) {
      return null;
    }
    Alt leftAlt = null;
    Alt rightAlt = null;
    for (Alt a : c.alts()) {
      if (a.con() == null || a.lit() != null || a.binders().size() != 1) {
        return null;
      }
      if ("Left".equals(a.con().name())) {
        if (leftAlt != null) {
          return null;
        }
        leftAlt = a;
      } else if ("Right".equals(a.con().name())) {
        if (rightAlt != null) {
          return null;
        }
        rightAlt = a;
      } else {
        return null;
      }
    }
    if (leftAlt == null || rightAlt == null) {
      return null;
    }
    Ident leftCon = findCon("Left", 1);
    Ident rightCon = findCon("Right", 1);
    if (leftCon == null || rightCon == null
        || !leftAlt.con().key().equals(leftCon.key())
        || !rightAlt.con().key().equals(rightCon.key())) {
      return null;
    }
    if (pairCon == null) {
      return null;
    }
    Binder rB = rightAlt.binders().get(0);
    Expr tupCase = unwrapTick(rightAlt.rhs());
    if (!(tupCase instanceof CaseE tc)) {
      return null;
    }
    Expr tupScrut = unwrapTick(tc.scrut());
    if (!(tupScrut instanceof App rv) || !rv.args().isEmpty()
        || !rv.fun().key().equals(rB.id().key())) {
      return null;
    }
    if (tc.alts().size() != 1) {
      return null;
    }
    Alt pair = tc.alts().get(0);
    if (pair.con() == null || !pair.con().key().equals(pairCon.key())) {
      return null;
    }
    if (pair.binders().size() != 2) {
      return null;
    }
    Binder ysB = pair.binders().get(0);
    Binder zsB = pair.binders().get(1);
    if (!isLiftedBinder(ysB) || !isLiftedBinder(zsB)) {
      return null;
    }
    if (ysB.id().key().equals(zsB.id().key())) {
      return null;
    }
    Expr tupRhs = pair.rhs();
    if (countUses(tupRhs, rB.id().key()) != 0) {
      return null;
    }
    if (tc.binder() != null
        && countUses(tupRhs, tc.binder().id().key()) != 0) {
      return null;
    }
    if (c.binder() != null
        && countUses(tupRhs, c.binder().id().key()) != 0) {
      return null;
    }
    return new EitherPairSite(call, leftAlt, rightAlt, rB, tc, pair, ysB, zsB,
        tupRhs);
  }

  private Expr tryEitherPairSpanStrict(OptCtx ctx, CaseE c) {
    EitherPairSite s = matchEitherPairSite(c);
    if (s == null) {
      return null;
    }
    ctx.recordMatch(NAME, "either-pair-span-strict");
    if (!demandedStrictly(s.tupRhs(), s.ysB().id().key(),
        s.zsB().id().key(), 0)) {
      return null;
    }
    Bind fb = currentTop(s.call().fun().key());
    if (fb == null || !(fb.rhs() instanceof Closure fc)) {
      return null;
    }
    if (fc.args().size() != s.call().args().size()) {
      return null;
    }
    Ident clone = ensureStrictEitherSpanClone(s.call().fun());
    if (clone == null) {
      return null;
    }
    ctx.recordRewrite(NAME, "either-pair-span-strict");
    return new CaseE(new App(clone, List.copyOf(s.call().args())), c.binder(),
        c.altType(), c.alts());
  }

  /**
   * Mint (once per source key) the strict clone
   * {@code cbs_strictEitherSpan_<f>} of a top-level reentrant zero-free-var
   * helper whose {@code Right} leaves build {@code (prefix, suffix)} from
   * lazy {@code $wspan} span-pair thunks. Every lazy span leaf is replaced
   * by a direct strict {@code cbs_spanStrict} case; the {@code '-'}
   * negative arm keeps its strict unpack but runs it directly on a
   * recursive strict-clone call with zero thunks. Returns null (fail-closed)
   * unless the finished clone contains zero {@code $wspan} calls and zero
   * empty-argument closures.
   */
  private Ident ensureStrictEitherSpanClone(Ident fId) {
    String fKey = fId.key();
    Ident known = strictEitherSpanClones.get(fKey);
    if (known != null) {
      return known;
    }
    if (strictCloneFailed.contains(fKey) || strictCloneActive.contains(fKey)) {
      return null;
    }
    if (fId.name() != null && fId.name().startsWith("cbs_strictEitherSpan")) {
      return null;
    }
    Bind fb = currentTop(fKey);
    if (fb == null || !(fb.rhs() instanceof Closure fc)) {
      return null;
    }
    if (!"reentrant".equals(fc.update()) || !fc.free().isEmpty()) {
      return null;
    }
    if (pairCon == null || pairTycon == null || nilValue == null) {
      return null;
    }
    Ident rightCon = findCon("Right", 1);
    if (rightCon == null || findCon("Left", 1) == null) {
      return null;
    }
    if (ensureSpanStrictWorker() == null) {
      return null;
    }
    Set<String> before = new LinkedHashSet<>(strictEitherSpanClones.keySet());
    int mark = pendingTopWorkers.size();
    Ident clone = freshTop("cbs_strictEitherSpan_" + fId.name());
    strictEitherSpanClones.put(fKey, clone);
    strictCloneActive.add(fKey);
    Expr nb = strictEitherSpanBody(((Closure) fb.rhs()).body(), rightCon);
    boolean ok = nb != null && cloneIsClean(nb);
    strictCloneActive.remove(fKey);
    if (!ok) {
      strictEitherSpanClones.keySet().retainAll(before);
      while (pendingTopWorkers.size() > mark) {
        pendingTopWorkers.remove(pendingTopWorkers.size() - 1);
      }
      strictCloneFailed.add(fKey);
      strictCloneFailed.addAll(strictCloneActive);
      return null;
    }
    Closure sc = new Closure("reentrant", fc.ccs(), List.of(),
        List.copyOf(fc.args()), nb, fc.typeReps(), fc.deadEnd());
    pendingTopWorkers.add(
        new Bind(new Binder(clone, fb.binder().reps(), false), sc));
    return clone;
  }

  /**
   * Rewrite a helper body into its strict clone. Returns null on any
   * refusal. Bare applications are never re-pointed (only
   * {@code Either}-scrutinee positions at strict sites switch to the
   * clone); everything else recurs structurally.
   */
  private Expr strictEitherSpanBody(Expr e, Ident rightCon) {
    if (e instanceof LetE l) {
      Expr leaf = tryStrictSpanLeaf(l, rightCon);
      if (leaf != null) {
        return leaf;
      }
      List<Bind> binds = new ArrayList<>();
      boolean changed = false;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          Expr nb = strictEitherSpanBody(c.body(), rightCon);
          if (nb == null) {
            return null;
          }
          if (nb != c.body()) {
            binds.add(new Bind(b.binder(), new Closure(c.update(), c.ccs(),
                c.free(), c.args(), nb, c.typeReps(), c.deadEnd())));
            changed = true;
          } else {
            binds.add(b);
          }
        } else {
          binds.add(b);
        }
      }
      Expr nb = strictEitherSpanBody(l.body(), rightCon);
      if (nb == null) {
        return null;
      }
      if (!changed && nb == l.body()) {
        return l;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), nb);
    }
    if (e instanceof CaseE c) {
      EitherPairSite s = matchEitherPairSite(c);
      if (s != null && demandedStrictly(s.tupRhs(), s.ysB().id().key(),
          s.zsB().id().key(), 0)) {
        Bind fb = currentTop(s.call().fun().key());
        if (fb == null || !(fb.rhs() instanceof Closure fc)
            || fc.args().size() != s.call().args().size()) {
          return null;
        }
        Ident cl = ensureStrictEitherSpanClone(s.call().fun());
        if (cl == null) {
          return null;
        }
        Expr rhs2 = strictEitherSpanBody(s.tupRhs(), rightCon);
        if (rhs2 == null) {
          return null;
        }
        Alt newPair = new Alt(s.pairAlt().c(), s.pairAlt().con(),
            s.pairAlt().lit(), s.pairAlt().binders(), rhs2);
        CaseE newTup = new CaseE(s.tupCase().scrut(), s.tupCase().binder(),
            s.tupCase().altType(), List.of(newPair));
        Alt newRight = new Alt(s.rightAlt().c(), s.rightAlt().con(),
            s.rightAlt().lit(), s.rightAlt().binders(), newTup);
        List<Alt> alts = new ArrayList<>();
        for (Alt a : c.alts()) {
          alts.add(a == s.rightAlt() ? newRight : a);
        }
        return new CaseE(new App(cl, List.copyOf(s.call().args())), c.binder(),
            c.altType(), List.copyOf(alts));
      }
      Expr neg = tryStrictNegArm(c, rightCon);
      if (neg != null) {
        return neg;
      }
      Expr scrut = strictEitherSpanBody(c.scrut(), rightCon);
      if (scrut == null) {
        return null;
      }
      List<Alt> alts = new ArrayList<>();
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Expr r = strictEitherSpanBody(a.rhs(), rightCon);
        if (r == null) {
          return null;
        }
        if (r != a.rhs()) {
          changed = true;
        }
        alts.add(r == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), r));
      }
      if (!changed) {
        return c;
      }
      return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
    }
    if (e instanceof TickE t) {
      Expr b = strictEitherSpanBody(t.body(), rightCon);
      if (b == null) {
        return null;
      }
      return b == t.body() ? t : new TickE(t.tick(), b);
    }
    return e;
  }

  /**
   * Digit leaf: a flattened chain of exactly four single non-recursive
   * lets ending in {@code ConE Right [pair]} where the binds are one
   * {@code $wspan} thunk (directly, or behind {@code ConRhs}-value lets),
   * a prefix selector, a suffix selector, and the {@code (,)} pair. The
   * replacement is a direct strict {@code cbs_spanStrict} case building
   * the same pair with zero thunks. Returns null when the shape differs
   * in any detail.
   */
  private Expr tryStrictSpanLeaf(LetE l, Ident rightCon) {
    List<Bind> chain = new ArrayList<>();
    Expr cur = l;
    while (cur instanceof LetE le && !le.rec() && le.binds().size() == 1) {
      chain.add(le.binds().get(0));
      cur = le.body();
    }
    if (chain.size() != 4) {
      return null;
    }
    if (!(cur instanceof ConE rc) || rc.con() == null
        || !rc.con().key().equals(rightCon.key())) {
      return null;
    }
    if (rc.args().size() != 1 || !(rc.args().get(0) instanceof VarArg rv)) {
      return null;
    }
    Bind dBind = null;
    Bind preSel = null;
    Bind sufSel = null;
    Bind pairBind = null;
    for (Bind b : chain) {
      boolean isPair = b.rhs() instanceof ConRhs pr && pr.con() != null
          && pairCon != null && pr.con().key().equals(pairCon.key())
          && pr.args().size() == 2 && pr.args().get(0) instanceof VarArg
          && pr.args().get(1) instanceof VarArg;
      boolean isClosure = b.rhs() instanceof Closure cl && cl.args().isEmpty();
      if (isPair && pairBind == null && !isClosure) {
        pairBind = b;
      } else if (isClosure && dBind == null && !isPair) {
        dBind = b;
      } else if (isClosure && !isPair) {
        if (preSel == null) {
          preSel = b;
        } else if (sufSel == null) {
          sufSel = b;
        } else {
          return null;
        }
      } else {
        return null;
      }
    }
    if (dBind == null || preSel == null || sufSel == null || pairBind == null) {
      return null;
    }
    // The $wspan thunk: directly, or behind ConRhs-value lets.
    Expr dBody = unwrapTick(((Closure) dBind.rhs()).body());
    List<Bind> prelude = new ArrayList<>();
    Expr spanTop = dBody;
    if (spanTop instanceof LetE) {
      Expr icur = spanTop;
      while (icur instanceof LetE ile && !ile.rec()
          && ile.binds().size() == 1) {
        Bind ib = ile.binds().get(0);
        if (!(ib.rhs() instanceof ConRhs)) {
          return null;
        }
        prelude.add(ib);
        icur = ile.body();
      }
      spanTop = icur;
    }
    if (!(spanTop instanceof CaseE sc)) {
      return null;
    }
    Expr spanScrut = unwrapTick(sc.scrut());
    if (!(spanScrut instanceof App wspan) || !isWspanFun(wspan)
        || !(wspan.args().get(0) instanceof VarArg pred)
        || !(wspan.args().get(1) instanceof VarArg xs)) {
      return null;
    }
    if (sc.alts().size() != 1) {
      return null;
    }
    Alt sa = sc.alts().get(0);
    if (sa.con() == null || !"(#,#)".equals(sa.con().name())
        || sa.binders().size() != 2) {
      return null;
    }
    if (!(sa.rhs() instanceof ConE boxed) || boxed.con() == null
        || pairCon == null || !boxed.con().key().equals(pairCon.key())
        || boxed.args().size() != 2
        || !(boxed.args().get(0) instanceof VarArg bw)
        || !(boxed.args().get(1) instanceof VarArg bw1)
        || !((VarArg) boxed.args().get(0)).id().key().equals(
            sa.binders().get(0).id().key())
        || !((VarArg) boxed.args().get(1)).id().key().equals(
            sa.binders().get(1).id().key())) {
      return null;
    }
    if (!prelude.isEmpty()) {
      boolean inPrelude = false;
      for (Bind pb : prelude) {
        if (pb.binder().id().key().equals(xs.id().key())) {
          inPrelude = true;
        }
      }
      if (!inPrelude) {
        return null;
      }
    }
    String dKey = dBind.binder().id().key();
    String preKey = selectorTarget(preSel, dKey, true);
    String sufKey = selectorTarget(sufSel, dKey, false);
    if (preKey == null || sufKey == null) {
      // Allow either order of the two selector binds.
      preKey = selectorTarget(sufSel, dKey, true);
      sufKey = selectorTarget(preSel, dKey, false);
      if (preKey == null || sufKey == null) {
        return null;
      }
      Bind t = preSel;
      preSel = sufSel;
      sufSel = t;
    }
    ConRhs pr = (ConRhs) pairBind.rhs();
    if (!((VarArg) pr.args().get(0)).id().key().equals(
        preSel.binder().id().key())
        || !((VarArg) pr.args().get(1)).id().key().equals(
            sufSel.binder().id().key())) {
      return null;
    }
    if (!rv.id().key().equals(pairBind.binder().id().key())) {
      return null;
    }
    if (spanStrictWorker == null || nilValue == null || pairTycon == null) {
      return null;
    }
    Ident wwN = freshLocal("cbs_eepW");
    Ident ww1N = freshLocal("cbs_eepW");
    Bind newPair = new Bind(pairBind.binder(), new ConRhs(pr.ccs(), pairCon,
        List.of(new VarArg(wwN), new VarArg(ww1N)), pr.ticks()));
    Expr then = new LetE(false, false, List.of(newPair), new ConE(rc.con(),
        List.of(new VarArg(pairBind.binder().id())), rc.argReps()));
    CaseE strict = new CaseE(
        new App(spanStrictWorker, List.of(new VarArg(pred.id()),
            new VarArg(xs.id()), new VarArg(nilValue))),
        new Binder(freshLocal("cbs_eepP"), List.of(Rep.LIFTED), false),
        algAlt(pairTycon),
        List.of(new Alt("data", pairCon, null,
            List.of(new Binder(wwN, List.of(Rep.LIFTED), false),
                new Binder(ww1N, List.of(Rep.LIFTED), false)),
            then)));
    Expr out = strict;
    for (int i = prelude.size() - 1; i >= 0; i--) {
      out = new LetE(false, false, List.of(prelude.get(i)), out);
    }
    return out;
  }

  /**
   * Classify a {@code $wspan}-pair selector: a zero-argument closure casing
   * {@code dsKey} with a single {@code (,)} alternative that returns one of
   * the two components. When {@code wantFirst}, the returned component must
   * be the first binder. Returns the selector's own key, or null.
   */
  private String selectorTarget(Bind b, String dsKey, boolean wantFirst) {
    if (!(b.rhs() instanceof Closure c) || !c.args().isEmpty()) {
      return null;
    }
    Expr ub = unwrapTick(c.body());
    if (!(ub instanceof CaseE sc)) {
      return null;
    }
    Expr sscr = unwrapTick(sc.scrut());
    if (!(sscr instanceof App v) || !v.args().isEmpty()
        || !v.fun().key().equals(dsKey)) {
      return null;
    }
    if (sc.alts().size() != 1) {
      return null;
    }
    Alt a = sc.alts().get(0);
    if (a.con() == null || pairCon == null
        || !a.con().key().equals(pairCon.key())
        || a.binders().size() != 2) {
      return null;
    }
    if (!(a.rhs() instanceof App r) || !r.args().isEmpty()) {
      return null;
    }
    String rk = r.fun().key();
    String first = a.binders().get(0).id().key();
    String second = a.binders().get(1).id().key();
    if (wantFirst && rk.equals(first) && !rk.equals(second)) {
      return b.binder().id().key();
    }
    if (!wantFirst && rk.equals(second) && !rk.equals(first)) {
      return b.binder().id().key();
    }
    return null;
  }

  /**
   * Negative arm: {@code case g(r) of { Left x -> ...; Right y -> let s =
   * <thunk casing y with a single pair alternative whose ConRhs-only body
   * ends in ConE (,)> in Right s }}. Rewrites to the same {@code Either}
   * case on the strict clone with the pair case lifted out of the thunk,
   * so no updatable closure remains. Returns null on any shape mismatch
   * (the caller then recurs verbatim, and the clone post-check refuses).
   */
  private Expr tryStrictNegArm(CaseE c, Ident rightCon) {
    Expr rawScrut = unwrapTick(c.scrut());
    if (!(rawScrut instanceof App g)) {
      return null;
    }
    if (c.alts().size() != 2) {
      return null;
    }
    Alt leftAlt = null;
    Alt rightAlt = null;
    for (Alt a : c.alts()) {
      if (a.con() == null || a.lit() != null || a.binders().size() != 1) {
        return null;
      }
      if ("Left".equals(a.con().name())) {
        if (leftAlt != null) {
          return null;
        }
        leftAlt = a;
      } else if ("Right".equals(a.con().name())) {
        if (rightAlt != null) {
          return null;
        }
        rightAlt = a;
      } else {
        return null;
      }
    }
    if (leftAlt == null || rightAlt == null || pairCon == null) {
      return null;
    }
    Ident leftCon = findCon("Left", 1);
    if (leftCon == null || !leftAlt.con().key().equals(leftCon.key())
        || !rightAlt.con().key().equals(rightCon.key())) {
      return null;
    }
    String yKey = rightAlt.binders().get(0).id().key();
    Expr r = unwrapTick(rightAlt.rhs());
    if (!(r instanceof LetE rl) || rl.rec() || rl.binds().size() != 1) {
      return null;
    }
    Bind s6 = rl.binds().get(0);
    if (!(s6.rhs() instanceof Closure th) || !th.args().isEmpty()) {
      return null;
    }
    if (!(rl.body() instanceof ConE fin) || fin.con() == null
        || !fin.con().key().equals(rightCon.key()) || fin.args().size() != 1
        || !(fin.args().get(0) instanceof VarArg fv)
        || !fv.id().key().equals(s6.binder().id().key())) {
      return null;
    }
    Expr tb = unwrapTick(th.body());
    if (!(tb instanceof CaseE yc)) {
      return null;
    }
    Expr yscr = unwrapTick(yc.scrut());
    if (!(yscr instanceof App yv) || !yv.args().isEmpty()
        || !yv.fun().key().equals(yKey)) {
      return null;
    }
    if (yc.alts().size() != 1) {
      return null;
    }
    Alt pa = yc.alts().get(0);
    if (pa.con() == null || !pa.con().key().equals(pairCon.key())
        || pa.binders().size() != 2
        || !isLiftedBinder(pa.binders().get(0))
        || !isLiftedBinder(pa.binders().get(1))) {
      return null;
    }
    List<Bind> ibinds = new ArrayList<>();
    Expr icur = pa.rhs();
    while (icur instanceof LetE ile && !ile.rec()
        && ile.binds().size() == 1) {
      ibinds.add(ile.binds().get(0));
      icur = ile.body();
    }
    if (!(icur instanceof ConE ip) || ip.con() == null
        || !ip.con().key().equals(pairCon.key()) || ip.args().size() != 2) {
      return null;
    }
    for (Bind b : ibinds) {
      if (!(b.rhs() instanceof ConRhs)) {
        return null;
      }
    }
    if (countUses(pa.rhs(), s6.binder().id().key()) != 0) {
      return null;
    }
    Bind fb = currentTop(g.fun().key());
    if (fb == null || !(fb.rhs() instanceof Closure fc)
        || fc.args().size() != g.args().size()) {
      return null;
    }
    Ident cl = ensureStrictEitherSpanClone(g.fun());
    if (cl == null) {
      return null;
    }
    Ident pairId = freshLocal("cbs_eepP");
    Bind pairB = new Bind(new Binder(pairId, List.of(Rep.LIFTED), false),
        new ConRhs("current", pairCon, List.copyOf(ip.args()), List.of()));
    Expr inner = pa.rhs();
    // Rebuild the ConRhs-only prefix around the new pair bind, preserving order.
    List<Bind> tail = new ArrayList<>(ibinds);
    tail.add(pairB);
    Expr rebuiltInner = new ConE(fin.con(),
        List.of(new VarArg(pairId)), fin.argReps());
    for (int i = tail.size() - 1; i >= 0; i--) {
      rebuiltInner = new LetE(false, false, List.of(tail.get(i)), rebuiltInner);
    }
    Alt newPa = new Alt(pa.c(), pa.con(), pa.lit(), pa.binders(), rebuiltInner);
    CaseE newY = new CaseE(yc.scrut(), yc.binder(), yc.altType(),
        List.of(newPa));
    Alt newRight = new Alt(rightAlt.c(), rightAlt.con(), rightAlt.lit(),
        rightAlt.binders(), newY);
    List<Alt> alts = new ArrayList<>();
    for (Alt a : c.alts()) {
      alts.add(a == rightAlt ? newRight : a);
    }
    return new CaseE(new App(cl, List.copyOf(g.args())), c.binder(),
        c.altType(), List.copyOf(alts));
  }

  /** True when the expression contains no {@code $wspan} call and no
   *  empty-argument closure (thunk) anywhere. */
  private boolean cloneIsClean(Expr e) {
    if (e instanceof App a) {
      return !isWspanFun(a);
    }
    if (e instanceof CaseE c) {
      if (!cloneIsClean(c.scrut())) {
        return false;
      }
      for (Alt a : c.alts()) {
        if (!cloneIsClean(a.rhs())) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (!cloneIsCleanRhs(b.rhs())) {
          return false;
        }
      }
      return cloneIsClean(l.body());
    }
    if (e instanceof TickE t) {
      return cloneIsClean(t.body());
    }
    return true;
  }

  private boolean cloneIsCleanRhs(Rhs r) {
    if (r instanceof Closure c) {
      if (c.args().isEmpty()) {
        return false;
      }
      return cloneIsClean(c.body());
    }
    return true;
  }

  // ----------------- W28E S3B: nil forwarding + join-argument cleanup
  // (Rule 2)
  //
  // <p>{@code xs ++ []} is denotationally identical to {@code xs} on every
  // list value, so the existing {@code append-nil-right} rule only needs to
  // know that the right argument is nil. The nil set is therefore extended
  // (see the {@code LetE} case in {@link #rewriteExpr}) with let-bound
  // keys whose rewritten right-hand side is provably nil, which covers
  // chains such as {@code let sat = [] ++ [] in intPart ++ sat}.
  //
  // <p>On top of that, three single-use local cleanups remove the
  // remaining integer-fast-path thunks: dropping dead nil-valued thunk
  // binds ({@code dead-nil-let}), inlining single-use forwarder thunks
  // ({@code forwarder-inline}), and beta-specializing a single-use local
  // join applied to closed (top-level/external) actuals
  // ({@code join-inline}, e.g. {@code $s$w$j([])}). Every variant removes
  // exactly one bind per step and re-runs the rewriter on the result, so
  // cascades (inline, then nil-forward, then drop) settle in one pass.

  private boolean isNilRhs(Rhs rhs, Set<String> nils) {
    if (rhs instanceof ConRhs c) {
      return isNilCon(c.con()) && c.args().isEmpty();
    }
    if (rhs instanceof Closure c) {
      if (!c.args().isEmpty()) {
        return false;
      }
      return isNilExpr(c.body(), nils);
    }
    return false;
  }

  private boolean isNilExpr(Expr e, Set<String> nils) {
    e = unwrapTick(e);
    if (e instanceof App a && a.args().isEmpty()) {
      return isNilRef(a.fun().key()) || nils.contains(a.fun().key());
    }
    if (e instanceof ConE c && c.args().isEmpty()) {
      return isNilCon(c.con());
    }
    return false;
  }

  private Expr tryLocalInline(OptCtx ctx, LetE l, Set<String> nilVars) {
    // NOTE: no-escape join lets are the primary target (e.g. inlining
    // `$s$w$j([])`); the transforms preserve scope (single use stays in the
    // same group scope, one bind removed per step), so the marker stays
    // valid on the rebuilt group.
    if (l.rec()) {
      return null;
    }
    for (Bind g : l.binds()) {
      if (!(g.rhs() instanceof Closure c)) {
        continue;
      }
      String gk = g.binder().id().key();
      if (countUses(c.body(), gk) != 0) {
        continue;
      }
      boolean sibUse = false;
      for (Bind s : l.binds()) {
        if (s != g && countUses(s.rhs(), gk) != 0) {
          sibUse = true;
          break;
        }
      }
      if (sibUse) {
        continue;
      }
      long uses = countUses(l.body(), gk);
      if (uses == 0) {
        // Dead nil-valued thunk: never forced, and nil cannot raise.
        if (!c.args().isEmpty() || !isNilRhs(g.rhs(), Set.of())) {
          continue;
        }
        ctx.recordMatch(NAME, "dead-nil-let");
        List<Bind> rest = new ArrayList<>();
        for (Bind b : l.binds()) {
          if (b != g) {
            rest.add(b);
          }
        }
        ctx.recordRewrite(NAME, "dead-nil-let");
        Expr rebuilt =
            rest.isEmpty() ? l.body() : new LetE(l.noEscape(), false,
                List.copyOf(rest), l.body());
        return rewriteExpr(ctx, rebuilt, nilVars);
      }
      if (uses != 1) {
        continue;
      }
      if (c.args().isEmpty()) {
        Expr ub = unwrapTick(c.body());
        if (!(ub instanceof App v) || !v.args().isEmpty()) {
          continue;
        }
        Expr sub = substVar(l.body(), gk, v.fun());
        if (sub == null) {
          continue;
        }
        sub = stripFreeKeyExpr(sub, gk);
        ctx.recordMatch(NAME, "forwarder-inline");
        List<Bind> rest = new ArrayList<>();
        for (Bind b : l.binds()) {
          if (b != g) {
            rest.add(b);
          }
        }
        ctx.recordRewrite(NAME, "forwarder-inline");
        Expr rebuilt = rest.isEmpty() ? sub : new LetE(l.noEscape(), false,
            List.copyOf(rest), sub);
        return rewriteExpr(ctx, rebuilt, nilVars);
      }
      boolean allLifted = true;
      for (Binder p : c.args()) {
        if (!isLiftedBinder(p)) {
          allLifted = false;
          break;
        }
      }
      if (!allLifted) {
        continue;
      }
      UseSite use = findUse(l.body(), gk);
      if (use == null || use.inClosure()) {
        continue;
      }
      if (use.binders().contains(gk)) {
        continue;
      }
      if (hasBindBodyStep(use.path())) {
        continue;
      }
      if (!(use.node() instanceof App ua) || !ua.fun().key().equals(gk)) {
        continue;
      }
      if (ua.args().size() != c.args().size()) {
        continue;
      }
      Map<String, Ident> subMap = new LinkedHashMap<>();
      boolean ok = true;
      for (int i = 0; i < c.args().size(); i++) {
        Arg a = ua.args().get(i);
        if (!(a instanceof VarArg vv) || vv.id().module() == null) {
          ok = false;
          break;
        }
        String pk = c.args().get(i).id().key();
        if (use.binders().contains(pk)) {
          ok = false;
          break;
        }
        subMap.put(pk, vv.id());
      }
      if (!ok) {
        continue;
      }
      if (nodeCountE(c.body(), 300) < 0) {
        continue;
      }
      if (joinInlineBudget <= 0) {
        continue;
      }
      Expr inlined = c.body();
      for (Map.Entry<String, Ident> se : subMap.entrySet()) {
        inlined = substVar(inlined, se.getKey(), se.getValue());
        if (inlined == null) {
          ok = false;
          break;
        }
      }
      if (!ok) {
        continue;
      }
      for (String pk : subMap.keySet()) {
        inlined = stripFreeKeyExpr(inlined, pk);
      }
      ctx.recordMatch(NAME, "join-inline");
      Expr placed = replaceAt(l.body(), use.path(), inlined);
      if (placed == null) {
        continue;
      }
      joinInlineBudget--;
      List<Bind> rest = new ArrayList<>();
      for (Bind b : l.binds()) {
        if (b != g) {
          rest.add(b);
        }
      }
      ctx.recordRewrite(NAME, "join-inline");
      Expr rebuilt = rest.isEmpty() ? placed : new LetE(l.noEscape(), false,
          List.copyOf(rest), placed);
      return rewriteExpr(ctx, rebuilt, nilVars);
    }
    return null;
  }

  private static boolean hasBindBodyStep(List<Step> path) {
    for (Step s : path) {
      if (s.kind() == BIND_BODY) {
        return true;
      }
    }
    return false;
  }

  /** Drop {@code droppedKey} from every nested closure {@code free} list,
   *  repairing with genuinely-free locals of the new bodies. */
  private Expr stripFreeKeyExpr(Expr e, String droppedKey) {
    if (e instanceof CaseE c) {
      Expr scrut = stripFreeKeyExpr(c.scrut(), droppedKey);
      List<Alt> alts = new ArrayList<>();
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Expr rhs = stripFreeKeyExpr(a.rhs(), droppedKey);
        if (rhs != a.rhs()) {
          changed = true;
        }
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      return !changed ? c
          : new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      List<Bind> binds = new ArrayList<>();
      boolean changed = false;
      for (Bind b : l.binds()) {
        Rhs nr = stripFreeKeyRhs(b.rhs(), droppedKey);
        if (nr != b.rhs()) {
          changed = true;
        }
        binds.add(nr == b.rhs() ? b : new Bind(b.binder(), nr));
      }
      Expr body = stripFreeKeyExpr(l.body(), droppedKey);
      if (body != l.body()) {
        changed = true;
      }
      return !changed ? l
          : new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
    }
    if (e instanceof TickE t) {
      Expr b = stripFreeKeyExpr(t.body(), droppedKey);
      return b == t.body() ? t : new TickE(t.tick(), b);
    }
    return e;
  }

  private Rhs stripFreeKeyRhs(Rhs r, String droppedKey) {
    if (r instanceof Closure c) {
      Expr nb = stripFreeKeyExpr(c.body(), droppedKey);
      List<Ident> free = repairedFree(c, nb, droppedKey);
      if (nb == c.body() && free.equals(c.free())) {
        return r;
      }
      return new Closure(c.update(), c.ccs(), free, c.args(), nb,
          c.typeReps(), c.deadEnd());
    }
    return r;
  }

  /** Remaining node budget after counting {@code e} (negative = over). */
  private static int nodeCountE(Expr e, int budget) {
    if (budget < 0) {
      return -1;
    }
    budget--;
    if (e instanceof CaseE c) {
      budget = nodeCountE(c.scrut(), budget);
      if (budget < 0) {
        return -1;
      }
      for (Alt a : c.alts()) {
        budget = nodeCountE(a.rhs(), budget);
        if (budget < 0) {
          return -1;
        }
      }
      return budget;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        budget = nodeCountR(b.rhs(), budget);
        if (budget < 0) {
          return -1;
        }
      }
      return nodeCountE(l.body(), budget);
    }
    if (e instanceof TickE t) {
      return nodeCountE(t.body(), budget);
    }
    return budget;
  }

  private static int nodeCountR(Rhs r, int budget) {
    if (budget < 0) {
      return -1;
    }
    budget--;
    if (r instanceof Closure c) {
      return nodeCountE(c.body(), budget);
    }
    return budget;
  }

  // --------------------------------------- Slice A: finite-accumulator walk

  /**
   * Post-pass over one finished top-level closure body. Every
   * {@code let t = updatable (reverse acc) in body} with a provably finite
   * accumulator becomes {@code case cbs_rev acc [] of t -> body}, so no
   * heap {@code Thunk} is allocated and no updatable {@code LetE} blocks
   * {@code $jvmDirect} admission.
   */
  private Bind finishTopFun(OptCtx ctx, Bind b) {
    if (!(b.rhs() instanceof Closure c) || c.args().isEmpty()) {
      return b;
    }
    if (!containsApp(c.body(), b.binder().id().key())) {
      return b;
    }
    ArrayDeque<FunScope> stack = new ArrayDeque<>();
    stack.push(new FunScope(b.binder().id().key(), List.copyOf(c.args()),
        c.body()));
    Expr body2 = finiteAccWalk(ctx, c.body(), stack, new LinkedHashSet<>());
    if (body2 == c.body()) {
      return b;
    }
    return new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
        c.args(), body2, c.typeReps(), c.deadEnd()));
  }

  private Expr finiteAccWalk(OptCtx ctx, Expr e, ArrayDeque<FunScope> stack,
      Set<String> bound) {
    if (e instanceof CaseE c) {
      Expr scrut = finiteAccWalk(ctx, c.scrut(), stack, bound);
      Set<String> inner = new LinkedHashSet<>(bound);
      inner.add(c.binder().id().key());
      List<Alt> alts = new ArrayList<>();
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Set<String> altBound = new LinkedHashSet<>(inner);
        for (Binder x : a.binders()) {
          altBound.add(x.id().key());
        }
        Expr rhs = finiteAccWalk(ctx, a.rhs(), stack, altBound);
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
      Expr trial = tryFiniteAccLet(ctx, l, stack, bound);
      if (trial != null) {
        return finiteAccWalk(ctx, trial, stack, bound);
      }
      Set<String> bb = new LinkedHashSet<>(bound);
      for (Bind b : l.binds()) {
        bb.add(b.binder().id().key());
      }
      List<Bind> binds = new ArrayList<>();
      boolean changed = false;
      for (Bind b : l.binds()) {
        Bind nb = b;
        if (b.rhs() instanceof Closure c && !c.args().isEmpty()) {
          Set<String> cb = new LinkedHashSet<>(bb);
          for (Binder p : c.args()) {
            cb.add(p.id().key());
          }
          if (containsApp(c.body(), b.binder().id().key())) {
            stack.push(new FunScope(b.binder().id().key(),
                List.copyOf(c.args()), c.body()));
            Expr nbBody = finiteAccWalk(ctx, c.body(), stack, cb);
            stack.pop();
            if (nbBody != c.body()) {
              nb = new Bind(b.binder(), new Closure(c.update(), c.ccs(),
                  c.free(), c.args(), nbBody, c.typeReps(), c.deadEnd()));
            }
          } else {
            Expr nbBody = finiteAccWalk(ctx, c.body(), stack, cb);
            if (nbBody != c.body()) {
              nb = new Bind(b.binder(), new Closure(c.update(), c.ccs(),
                  c.free(), c.args(), nbBody, c.typeReps(), c.deadEnd()));
            }
          }
        } else if (b.rhs() instanceof Closure c) {
          Expr nbBody = finiteAccWalk(ctx, c.body(), stack, bb);
          if (nbBody != c.body()) {
            nb = new Bind(b.binder(), new Closure(c.update(), c.ccs(),
                c.free(), c.args(), nbBody, c.typeReps(), c.deadEnd()));
          }
        }
        if (nb != b) {
          changed = true;
        }
        binds.add(nb);
      }
      Expr body = finiteAccWalk(ctx, l.body(), stack, bb);
      if (body != l.body()) {
        changed = true;
      }
      if (!changed) {
        return l;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
    }
    if (e instanceof TickE t) {
      Expr inner = finiteAccWalk(ctx, t.body(), stack, bound);
      if (inner == t.body()) {
        return t;
      }
      return new TickE(t.tick(), inner);
    }
    return e;
  }

  /**
   * Rewrite one {@code let t = updatable (reverse acc) in body} (or the
   * {@code reverse1 acc []} variant) into
   * {@code case cbs_rev acc [] of t -> body}. Fail-closed: the accumulator
   * must be a {@code LIFTED} formal of the innermost enclosing function, the
   * function must be self-recursive, every call site must provably carry a
   * finite spine (see {@link #isFiniteAcc}), and the bound value must be
   * used.
   */
  private Expr tryFiniteAccLet(OptCtx ctx, LetE l, ArrayDeque<FunScope> stack,
      Set<String> bound) {
    if (l.rec() || stack.isEmpty()) {
      return null;
    }
    if (tyList == null || nilValue == null || consColon == null
        || consNilCon == null) {
      return null;
    }
    for (int i = 0; i < l.binds().size(); i++) {
      Bind b = l.binds().get(i);
      if (!(b.rhs() instanceof Closure c) || !c.args().isEmpty()) {
        continue;
      }
      if (!"updatable".equals(c.update())) {
        continue;
      }
      if (!(c.body() instanceof App rev)) {
        continue;
      }
      Arg accArg = null;
      if (isReverseFun(rev) && rev.args().get(0) instanceof VarArg) {
        accArg = rev.args().get(0);
      } else if (isReverse1Fun(rev) && rev.args().get(0) instanceof VarArg
          && rev.args().get(1) instanceof VarArg tail
          && isNilRef(tail.id().key())) {
        accArg = rev.args().get(0);
      } else {
        continue;
      }
      String accKey = ((VarArg) accArg).id().key();
      String tKey = b.binder().id().key();
      if (bound.contains(accKey) || bound.contains(tKey)) {
        continue;
      }
      FunScope scope = lookupScope(stack, accKey);
      if (scope == null) {
        continue;
      }
      int pos = formalIndex(scope, accKey);
      Binder formal = scope.formals().get(pos);
      if (!isLiftedBinder(formal)) {
        continue;
      }
      if (!containsApp(scope.body(), scope.key())) {
        continue;
      }
      ctx.recordMatch(NAME, "finite-acc-reverse");
      if (!isFiniteAcc(scope, pos)) {
        continue;
      }
      Ident revW = ensureRevWorker();
      if (revW == null) {
        continue;
      }
      List<Bind> rest = new ArrayList<>(l.binds());
      rest.remove(i);
      Expr tail = l.body();
      if (!rest.isEmpty()) {
        tail = new LetE(l.noEscape(), false, List.copyOf(rest), tail);
      }
      if (countUses(tail, tKey) < 1) {
        continue;
      }
      CaseE out = new CaseE(
          new App(revW, List.of(accArg, new VarArg(nilValue))),
          b.binder(), algAlt(tyList),
          List.of(new Alt("default", null, null, List.of(), tail)));
      ctx.recordRewrite(NAME, "finite-acc-reverse");
      return out;
    }
    return null;
  }

  // --------------------------------- Slice A: finiteness proof + Expr walks

  /**
   * Every value ever bound to formal {@code pos} of {@code scope} is a finite
   * list spine: external call sites pass {@code []} or finite-built values,
   * self-recursive sites thread the formal or extend it with cons cells, and
   * case-bound sub-spines of finite values stay finite. Scans the pre-pass
   * snapshot (a superset of current call sites: this pass only removes or
   * renames call sites, never creates new argument vectors), so a pass here
   * stays valid after rewriting.
   */
  private boolean isFiniteAcc(FunScope scope, int pos) {
    int arity = scope.formals().size();
    List<List<Arg>> selfArgs = new ArrayList<>();
    if (!collectCalls(scope.body(), scope.key(), arity, selfArgs)) {
      return false;
    }
    List<List<Arg>> extArgs = new ArrayList<>();
    if (!collectExternalCalls(scope.key(), arity, extArgs)) {
      return false;
    }
    if (selfArgs.isEmpty() && extArgs.isEmpty()) {
      return false;
    }
    Map<String, Arg> tails = new LinkedHashMap<>();
    Map<String, String> scruts = new LinkedHashMap<>();
    collectConsFacts(scope.body(), tails, scruts);
    Set<String> visiting = new LinkedHashSet<>();
    for (List<Arg> a : extArgs) {
      if (!isFiniteArg(a.get(pos), scope, selfArgs, extArgs, tails, scruts, 0,
          visiting)) {
        return false;
      }
    }
    for (List<Arg> a : selfArgs) {
      if (!isFiniteArg(a.get(pos), scope, selfArgs, extArgs, tails, scruts, 0,
          visiting)) {
        return false;
      }
    }
    return true;
  }

  private boolean isFiniteArg(Arg a, FunScope scope, List<List<Arg>> selfArgs,
      List<List<Arg>> extArgs, Map<String, Arg> tails,
      Map<String, String> scruts, int depth, Set<String> visiting) {
    if (depth > 12 || !(a instanceof VarArg v)) {
      return false;
    }
    return isFiniteVar(v.id().key(), scope, selfArgs, extArgs, tails, scruts,
        depth, visiting);
  }

  private boolean isFiniteVar(String k, FunScope scope,
      List<List<Arg>> selfArgs, List<List<Arg>> extArgs,
      Map<String, Arg> tails, Map<String, String> scruts, int depth,
      Set<String> visiting) {
    if (depth > 12) {
      return false;
    }
    if (isNilRef(k)) {
      return true;
    }
    int fj = formalIndex(scope, k);
    if (fj >= 0) {
      if (!visiting.add(scope.key() + "#" + fj)) {
        return true;
      }
      for (List<Arg> s : selfArgs) {
        if (!isFiniteArg(s.get(fj), scope, selfArgs, extArgs, tails, scruts,
            depth + 1, visiting)) {
          return false;
        }
      }
      for (List<Arg> s : extArgs) {
        if (!isFiniteArg(s.get(fj), scope, selfArgs, extArgs, tails, scruts,
            depth + 1, visiting)) {
          return false;
        }
      }
      return true;
    }
    Arg tail = tails.get(k);
    if (tail != null) {
      return isFiniteArg(tail, scope, selfArgs, extArgs, tails, scruts,
          depth + 1, visiting);
    }
    String scrut = scruts.get(k);
    if (scrut != null) {
      return isFiniteVar(scrut, scope, selfArgs, extArgs, tails, scruts,
          depth + 1, visiting);
    }
    Bind tb = topBinds.get(k);
    if (tb != null && tb.rhs() instanceof ConRhs cr && isConsCon(cr.con())
        && cr.args().size() == 2) {
      return isFiniteArg(cr.args().get(1), scope, selfArgs, extArgs, tails,
          scruts, depth + 1, visiting);
    }
    return false;
  }

  /**
   * Collect every application of {@code fKey} with exactly {@code arity}
   * arguments. Refuses (returns false) on arity mismatch or on any bare
   * {@code VarArg} escape, so unseen call shapes can never slip through.
   */
  private boolean collectCalls(Expr e, String fKey, int arity,
      List<List<Arg>> out) {
    if (e instanceof CaseE c) {
      if (!collectCalls(c.scrut(), fKey, arity, out)) {
        return false;
      }
      for (Alt a : c.alts()) {
        if (!collectCalls(a.rhs(), fKey, arity, out)) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          if (!collectCalls(cl.body(), fKey, arity, out)) {
            return false;
          }
        } else if (b.rhs() instanceof ConRhs cr) {
          if (!collectArgsEscape(cr.args(), fKey)) {
            return false;
          }
        }
      }
      return collectCalls(l.body(), fKey, arity, out);
    }
    if (e instanceof TickE t) {
      return collectCalls(t.body(), fKey, arity, out);
    }
    if (e instanceof App a) {
      if (a.fun().key().equals(fKey)) {
        if (a.args().size() != arity) {
          return false;
        }
        out.add(List.copyOf(a.args()));
      }
      return collectArgsEscape(a.args(), fKey);
    }
    if (e instanceof ConE ce) {
      return collectArgsEscape(ce.args(), fKey);
    }
    if (e instanceof OpE op) {
      return collectArgsEscape(op.args(), fKey);
    }
    return true;
  }

  private static boolean collectArgsEscape(List<Arg> args, String fKey) {
    for (Arg a : args) {
      if (a instanceof VarArg v && v.id().key().equals(fKey)) {
        return false;
      }
    }
    return true;
  }

  /**
   * Finite-construction facts inside one function body: {@code let}-bound
   * cons tails and case-bound sub-spines (cons-alt binders and default-alt
   * aliases of the scrutinee).
   */
  private void collectConsFacts(Expr e, Map<String, Arg> tails,
      Map<String, String> scruts) {
    if (e instanceof CaseE c) {
      collectConsFacts(c.scrut(), tails, scruts);
      String scrutVar = null;
      Expr s = unwrapTick(c.scrut());
      if (s instanceof App app && app.args().isEmpty()) {
        scrutVar = app.fun().key();
      }
      for (Alt a : c.alts()) {
        if (scrutVar != null && a.con() != null && isConsCon(a.con())) {
          for (Binder x : a.binders()) {
            scruts.putIfAbsent(x.id().key(), scrutVar);
          }
        } else if (scrutVar != null && a.con() == null && a.lit() == null) {
          for (Binder x : a.binders()) {
            scruts.putIfAbsent(x.id().key(), scrutVar);
          }
        }
        collectConsFacts(a.rhs(), tails, scruts);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          collectConsFacts(cl.body(), tails, scruts);
        } else if (b.rhs() instanceof ConRhs cr && isConsCon(cr.con())
            && cr.args().size() == 2) {
          tails.putIfAbsent(b.binder().id().key(), cr.args().get(1));
        }
      }
      collectConsFacts(l.body(), tails, scruts);
      return;
    }
    if (e instanceof TickE t) {
      collectConsFacts(t.body(), tails, scruts);
      return;
    }
    if (e instanceof App a) {
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg) {
          continue;
        }
      }
    }
  }

  /**
   * External call sites of {@code fKey}: every top-level closure body from
   * the pre-pass snapshot (a superset of current sites for top-level
   * functions), or the enclosing top bind for local functions, plus workers
   * minted so far (closed by construction, scanned for uniformity).
   */
  private boolean collectExternalCalls(String fKey, int arity,
      List<List<Arg>> out) {
    if (topBinds.containsKey(fKey)) {
      for (String k : topBinds.keySet()) {
        Bind b = currentTop(k);
        if (b != null && b.rhs() instanceof Closure c) {
          if (!collectCalls(c.body(), fKey, arity, out)) {
            return false;
          }
        }
      }
    } else {
      Bind enc = currentTop(curGroupKey);
      if (enc == null) {
        enc = topBinds.get(curGroupKey);
      }
      if (enc != null && enc.rhs() instanceof Closure c) {
        if (!collectCalls(c.body(), fKey, arity, out)) {
          return false;
        }
      }
    }
    for (Bind b : pendingTopWorkers) {
      if (b.rhs() instanceof Closure c) {
        if (!collectCalls(c.body(), fKey, arity, out)) {
          return false;
        }
      }
    }
    for (PendingSink p : pendingSinks) {
      if (p.bind().rhs() instanceof Closure c) {
        if (!collectCalls(c.body(), fKey, arity, out)) {
          return false;
        }
      }
    }
    return true;
  }

  /** Any application of the variable {@code key} (self-recursion check). */
  private static boolean containsApp(Expr e, String key) {
    if (e instanceof CaseE c) {
      if (containsApp(c.scrut(), key)) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (containsApp(a.rhs(), key)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && containsApp(cl.body(), key)) {
          return true;
        }
      }
      return containsApp(l.body(), key);
    }
    if (e instanceof TickE t) {
      return containsApp(t.body(), key);
    }
    if (e instanceof App a) {
      return a.fun().key().equals(key);
    }
    return false;
  }

  /** Any binder in the expression tree claiming {@code key}. */
  private static boolean bindsKey(Expr e, String key) {
    if (e instanceof CaseE c) {
      if (c.binder().id().key().equals(key)) {
        return true;
      }
      if (bindsKey(c.scrut(), key)) {
        return true;
      }
      for (Alt a : c.alts()) {
        for (Binder x : a.binders()) {
          if (x.id().key().equals(key)) {
            return true;
          }
        }
        if (bindsKey(a.rhs(), key)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.binder().id().key().equals(key)) {
          return true;
        }
        if (b.rhs() instanceof Closure cl) {
          for (Binder p : cl.args()) {
            if (p.id().key().equals(key)) {
              return true;
            }
          }
          if (bindsKey(cl.body(), key)) {
            return true;
          }
        }
      }
      return bindsKey(l.body(), key);
    }
    if (e instanceof TickE t) {
      return bindsKey(t.body(), key);
    }
    return false;
  }

  // ------------------------------------------------------- rules: app sites
  private Expr tryDropWhileElemStatic(OptCtx ctx, App a) {
    if (!isDropWhileFun(a)) {
      return null;
    }
    if (!(a.args().get(0) instanceof VarArg predArg)
        || !(a.args().get(1) instanceof VarArg listArg)) {
      return null;
    }
    if (consColon == null || consNilCon == null || conCharU == null
        || tyList == null || tyChar == null) {
      return null;
    }
    String predKey = predArg.id().key();
    Ident existing = dropWhileWorkers.get(predKey);
    if (existing != null) {
      ctx.recordMatch(NAME, "dropwhile-elem-static");
      ctx.recordRewrite(NAME, "dropwhile-elem-static");
      return new App(existing, List.of(listArg));
    }
    Bind pb = topBinds.get(predKey);
    if (pb == null || !(pb.rhs() instanceof Closure pc)
        || !pc.free().isEmpty() || pc.args().size() != 1) {
      return null;
    }
    Binder param = pc.args().get(0);
    if (param.reps() == null || !param.reps().equals(List.of(Rep.LIFTED))) {
      return null;
    }
    if (!(pc.body() instanceof App elemApp) || !isElemFun(elemApp)
        || !isCharEqDict(elemApp.args().get(0))
        || !(elemApp.args().get(1) instanceof VarArg elemX)
        || !elemX.id().key().equals(param.id().key())) {
      return null;
    }
    byte[] bytes = resolveStaticBytes(elemApp.args().get(2));
    if (bytes == null || bytes.length > MAX_UNROLL) {
      return null;
    }
    ctx.recordMatch(NAME, "dropwhile-elem-static");
    Ident worker = freshTop("cbs_dropWhile");
    Ident s = freshLocal("cbs_dwS");
    Ident wList = freshLocal("cbs_dwW");
    Ident c = freshLocal("cbs_dwC");
    Ident cs = freshLocal("cbs_dwCs");
    Expr hit = new App(worker, List.of(new VarArg(cs)));
    Expr miss = new App(wList, List.of());
    Expr elemBranch = buildElemTest(c, bytes, hit, miss);
    Expr body = new CaseE(
        new App(s, List.of()),
        new Binder(wList, List.of(Rep.LIFTED), false),
        algAlt(tyList),
        List.of(
            new Alt("data", consNilCon, null, List.of(),
                new ConE(consNilCon, List.of(), List.of())),
            new Alt("data", consColon, null,
                List.of(new Binder(c, List.of(Rep.LIFTED), false),
                    new Binder(cs, List.of(Rep.LIFTED), false)),
                elemBranch)));
    Closure cl = new Closure("reentrant", "current", List.of(),
        List.of(new Binder(s, List.of(Rep.LIFTED), false)), body,
        List.of(Rep.LIFTED), false);
    pendingTopWorkers.add(new Bind(new Binder(worker, List.of(Rep.LIFTED), false), cl));
    dropWhileWorkers.put(predKey, worker);
    ctx.recordRewrite(NAME, "dropwhile-elem-static");
    return new App(worker, List.of(listArg));
  }

  private Expr tryAppRules(OptCtx ctx, App a, Set<String> nilVars) {
    Expr elem = tryElemStatic(ctx, a);
    if (elem != null) {
      return elem;
    }
    Expr dw = tryDropWhileElemStatic(ctx, a);
    if (dw != null) {
      return dw;
    }
    if (isAppendFun(a) && a.args().size() == 2
        && a.args().get(0) instanceof VarArg && a.args().get(1) instanceof VarArg) {
      String lk = ((VarArg) a.args().get(0)).id().key();
      String rk = ((VarArg) a.args().get(1)).id().key();
      if (isNilRef(lk) || nilVars.contains(lk)) {
        ctx.recordMatch(NAME, "append-nil-left");
        ctx.recordRewrite(NAME, "append-nil-left");
        return new App(((VarArg) a.args().get(1)).id(), List.of());
      }
      if (isNilRef(rk) || nilVars.contains(rk)) {
        ctx.recordMatch(NAME, "append-nil-right");
        ctx.recordRewrite(NAME, "append-nil-right");
        return new App(((VarArg) a.args().get(0)).id(), List.of());
      }
      Ident hv = ((VarArg) a.args().get(0)).id();
      Ident tv = ((VarArg) a.args().get(1)).id();
      Bind hb = currentTop(hv.key());
      // S1: never duplicate a top-level "updatable" CAF across call sites.
      // Rewriting hv ++ tv with a shared CAF hv would sink a private tail
      // into shared code (or duplicate the CAF body per use); only
      // "single-entry" top-level closures may sink here. Local single-use
      // let thunks keep flowing through trySinkOne below.
      if (hb != null && hb.rhs() instanceof Closure hc && hc.args().isEmpty()
          && !"updatable".equals(hc.update())
          && hc.body() instanceof App call && !call.fun().key().equals(hv.key())) {
        ctx.recordMatch(NAME, "builder-sink");
        Ident sink = ensureSink(call, a.fun());
        if (sink != null) {
          List<Arg> nargs = new ArrayList<>(call.args());
          nargs.add(new VarArg(tv));
          ctx.recordRewrite(NAME, "builder-sink");
          return new App(sink, List.copyOf(nargs));
        }
      }
    }
    if (canUnroll && a.fun().name().equals("unpackCString#") && a.args().size() == 1
        && isUnpackFun(a, 1)) {
      ctx.recordMatch(NAME, "unpack-cstring");
      byte[] bytes = resolveBytes(a.args().get(0));
      if (bytes != null && validBytes(bytes)) {
        Expr chain = buildChain(bytes, new VarArg(nilValue));
        if (chain != null) {
          ctx.recordRewrite(NAME, "unpack-cstring");
          return chain;
        }
      }
      return a;
    }
    if (canUnroll && a.fun().name().equals("unpackAppendCString#") && a.args().size() == 2
        && isUnpackFun(a, 2)) {
      ctx.recordMatch(NAME, "unpack-append");
      byte[] bytes = resolveBytes(a.args().get(0));
      if (bytes != null && validBytes(bytes)) {
        Expr chain = buildChain(bytes, a.args().get(1));
        if (chain != null) {
          ctx.recordRewrite(NAME, "unpack-append");
          return chain;
        }
      }
      return a;
    }
    // See Note [UTF-8 builder sink widening]: the Utf8 siblings decode
    // the static bytes as UTF-8, so a strictly valid multi-byte static
    // unrolls per code point; malformed bytes keep the call untouched.
    if (canUnroll && a.fun().name().equals("unpackCStringUtf8#") && a.args().size() == 1
        && isUnpackFun(a, 1)) {
      ctx.recordMatch(NAME, "unpack-cstring-utf8");
      int[] cps = decodeUtf8Strict(resolveBytes(a.args().get(0)));
      if (cps != null) {
        Expr chain = buildChainCodePoints(cps, new VarArg(nilValue));
        if (chain != null) {
          ctx.recordRewrite(NAME, "unpack-cstring-utf8");
          return chain;
        }
      }
      return a;
    }
    if (canUnroll && a.fun().name().equals("unpackAppendCStringUtf8#")
        && a.args().size() == 2 && isUnpackFun(a, 2)) {
      ctx.recordMatch(NAME, "unpack-append-utf8");
      int[] cps = decodeUtf8Strict(resolveBytes(a.args().get(0)));
      if (cps != null) {
        Expr chain = buildChainCodePoints(cps, a.args().get(1));
        if (chain != null) {
          ctx.recordRewrite(NAME, "unpack-append-utf8");
          return chain;
        }
      }
      return a;
    }
    return a;
  }

  private boolean isAppendFun(App a) {
    if (!"++".equals(a.fun().name())) {
      return false;
    }
    External e = exts.get(a.fun().key());
    return e != null && e.arity() == 2;
  }

  private boolean isUnpackFun(App a, int arity) {
    External e = exts.get(a.fun().key());
    return e != null && e.arity() == arity;
  }

  private boolean isNilRef(String key) {
    External e = exts.get(key);
    if (e != null && "[]".equals(e.id().name()) && e.arity() == 0) {
      return true;
    }
    Constructor c = ctors.get(key);
    return c != null && "[]".equals(c.id().name())
        && c.fieldReps() != null && c.fieldReps().isEmpty();
  }

  private boolean isNilCon(Ident con) {
    if (con == null) {
      return false;
    }
    Constructor c = ctors.get(con.key());
    if (c != null) {
      return "[]".equals(con.name()) && c.fieldReps() != null && c.fieldReps().isEmpty();
    }
    return "[]".equals(con.name());
  }

  private Ident findCon(String name, int fields) {
    // Indexed first-wins lookup (see Note [Scoped-set free-variable
    // walk] sibling shapes); identical answer to the old linear scan.
    return conByNameFields == null ? null : conByNameFields.get(name + "\0" + fields);
  }

  private Ident findNilValue() {
    for (External e : exts.values()) {
      if ("[]".equals(e.id().name()) && e.arity() == 0) {
        return e.id();
      }
    }
    return null;
  }

  private byte[] resolveBytes(Arg a) {
    if (a instanceof VarArg v) {
      return strings.get(v.id().key());
    }
    if (a instanceof LitArg l && "string".equals(l.lit().kind())) {
      return l.lit().bytes();
    }
    return null;
  }

  private static boolean validBytes(byte[] bytes) {
    if (bytes == null || bytes.length > MAX_UNROLL) {
      return false;
    }
    for (byte b : bytes) {
      int u = b & 0xFF;
      if (u == 0x09 || u == 0x0A || u == 0x0D) {
        continue;
      }
      if (u < 0x20 || u > 0x7E) {
        return false;
      }
    }
    return true;
  }

  /**
   * Wave 34N: a {@code char} literal for interning (same shape as the
   * frontend-emitted {@code C#} box literals).
   */
  private static Lit charLitOf(int code) {
    return new Lit("char", null, Integer.toString(code), null, null, null, null, null);
  }

  /**
   * Wave 34N: the cached top-level {@link Ident} for a {@code char} literal,
   * minting one interned {@code C#} {@link ConRhs} binding per distinct
   * character (emitted before all user groups, registered in {@link
   * #topBinds} so later rules treat it as a top-level {@link ConRhs}).
   * Returns {@code null} fail-closed when {@link #conChar} is missing or the
   * literal is not a {@code char}.
   */
  private Ident internCharLit(Lit charLit) {
    if (conChar == null || charLit == null || !"char".equals(charLit.kind())) {
      return null;
    }
    Ident known = internedCharIds.get(charLit.value());
    if (known != null) {
      return known;
    }
    Ident id = freshTop("cbs_ch");
    Bind b = new Bind(liftedBinder(id),
        new ConRhs("dont-care", conChar, List.of(new LitArg(charLit)), List.of()));
    topBinds.put(id.key(), b);
    rewrittenTop.put(id.key(), b);
    internedCharIds.put(charLit.value(), id);
    internedCharBinds.add(b);
    return id;
  }

  private Expr buildChain(byte[] bytes, Arg tail) {
    if (!(tail instanceof VarArg tv)) {
      return null;
    }
    int n = bytes.length;
    if (n == 0) {
      return new App(tv.id(), List.of());
    }
    if (consColon == null || conChar == null) {
      return null;
    }
    // Wave 34N: heads are module-interned top-level C# boxes (no per-site
    // cbs_h locals); only the (:) cells stay local.
    List<Arg> eff = new ArrayList<>(n);
    for (byte b : bytes) {
      eff.add(new VarArg(internCharLit(charLitOf(b & 0xFF))));
    }
    if (n == 1) {
      return new ConE(consColon, List.of(eff.get(0), new VarArg(tv.id())), List.of());
    }
    List<Ident> cells = new ArrayList<>(n);
    for (int i = 0; i < n; i++) {
      cells.add(freshLocal("cbs_c"));
    }
    // Innermost first: wrapping iteration i adds lets inside the lets for
    // j > i, so cell i (depending on cell i+1) ends up deeper than cell
    // i+1. The final tree reads let c_{n-1} in ... in let c_0 in c_0,
    // where every ConRhs mentions only outer-scope variables (never a
    // same-group sibling), exactly like frontend-emitted unpack nests.
    Expr body = new App(cells.get(0), List.of());
    for (int i = 0; i < n; i++) {
      Arg next = (i == n - 1) ? new VarArg(tv.id()) : new VarArg(cells.get(i + 1));
      Bind cell = new Bind(new Binder(cells.get(i), List.of(Rep.LIFTED), false),
          new ConRhs("current", consColon, List.of(eff.get(i), next), List.of()));
      body = new LetE(false, false, List.of(cell), body);
    }
    return body;
  }

  /**
   * Mint a fresh top-level ident in the owning document's namespace.
   * Shares the {@link #freshSeq} counter with {@link #freshLocal} so the
   * numeric suffixes stay unique across both namespaces.
   */
  private Ident freshTop(String base) {
    for (int i = 0; ; i++) {
      String name = base + "_" + (freshSeq + i);
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("entity", "binding");
      m.put("module", docModule);
      m.put("name", name);
      m.put("ns", "v");
      m.put("unit", docUnit);
      Ident id = new Ident(Json.render(m), "binding", docUnit, docModule, "v", name, null, -1);
      if (taken.add(id.key())) {
        freshSeq += i + 1;
        return id;
      }
    }
  }

  private Ident freshLocal(String base) {
    for (int i = 0; ; i++) {
      String name = base + "_" + (freshSeq + i);
      int ord = 1000000 + freshSeq + i;
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("entity", "binding");
      m.put("name", name);
      m.put("ns", "v");
      m.put("ord", ord);
      Ident id = new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
      if (taken.add(id.key())) {
        freshSeq += i + 1;
        return id;
      }
    }
  }
}
