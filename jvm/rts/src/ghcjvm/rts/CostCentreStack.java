// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.ConcurrentHashMap;

/**
 * Slice-1 cost-centre stacks (CCS) for JVM profiling.
 *
 * <p>Note [Cost-Centre Stacks and -xc Exception Traces]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * GHC attributes execution costs to a dynamic stack of cost centres
 * (module + label pairs); {@code +RTS -xc} prints that stack when a
 * Haskell exception is raised, and {@code +RTS -p} writes a {@code .prof}
 * summary. This class is the Slice-1 RTS carrier for both, under
 * INV-STACK-001..005 and INV-RTS-001..004:
 *
 * <ul>
 *   <li>A {@link CostCentre} is an immutable, flyweight (interned)
 *       module/label pair. A {@link CostCentreStack} is an immutable linked
 *       chain of centres; pushing allocates one node, attribution snapshots
 *       share structure, and no per-thunk or per-closure header grows
 *       (INV-HEAP-001).</li>
 *   <li>The <em>current</em> CCS lives on the explicit Haskell stack, never
 *       on the Java stack (INV-STACK-002): {@link Fiber#currentCcs} is the
 *       per-fiber carrier, and every change goes through an explicit
 *       {@link SetCcsFrame} pushed on {@link Fiber} so normal return
 *       ({@link SetCcsFrame#run}) and exceptional unwind
 *       ({@link SetCcsFrame#unwind}) both restore the enclosing CCS. No Java
 *       local, parameter, or exception handler carries live Haskell
 *       profiling state across a safe point (INV-STACK-003).</li>
 *   <li>Everything is gated by {@link RtsSwitchPoints#isProfilingEnabled()}
 *       (and {@link RtsSwitchPoints#isXcEnabled()} for traces). When
 *       profiling is OFF the helpers return early without touching the
 *       fiber stack, and no {@code Thunk}/{@code Pap} hot method names this
 *       class, so non-profiling execution pays zero overhead and zero
 *       bytecode bloat. {@link SetCcsFrame} is a direct {@code return}/
 *       {@code unwind} override with no allocation, masking, scheduling,
 *       or JMM side effect beyond the single carrier store.</li>
 *   <li>Codegen emission of {@code scc} attribution as {@code SetCcsFrame}
 *       pushes (including {@code -prof} / {@code -fprof-auto} frontend
 *       flags) is Slice 2: top-level entry blocks push their auto-SCC
 *       behind the compile-time gate ({@code -Dghcjvm.codegen.prof},
 *       armed from the frontend flags by the driver hook), and stay
 *       byte-identical when it is off. Slice 1 covers the RTS carrier,
 *       the {@code +RTS -p} / {@code +RTS -xc} runtime gating
 *       ({@link ProfReportEmitter#parseRtsArgs}), thunk-entry restoration
 *       ({@link #enterThunk}), {@code -xc} formatting, and the {@code .prof}
 *       writer. The Slice-2 entry attribution itself is documented in
 *       the compiler's {@code Codegen}.</li>
 *   <li>Slice 3 wires CAF and PAP entry attribution plus cross-module
 *       inheritance and the live report pipeline: top-level CAF bodies
 *       push the shared per-module {@code (module, CAF)} centre (first
 *       entry; re-entries restore via {@link #enterCaf}); PAP entries
 *       inherit via {@link #enterPap} (creation-site CCS appended over
 *       the caller's); every push/install records one entry-sampled
 *       tick into {@link ProfReportEmitter}'s live counters
 *       ({@link #CCS_NODE_ALLOC_BYTES} per allocated node), feeding the
 *       deterministic {@code +RTS -p} report
 *       ({@link ProfReportEmitter#writeLiveProfReport}) and the
 *       {@code +RTS -xc} stderr seam
 *       ({@link ProfReportEmitter#emitUncaughtToStderr}). Ticks are
 *       entry-sampled, never wall-clock sampled.</li>
 *   <li>Slice 4 snapshots the raise site onto the carrier itself
 *       ({@link #stampRaiseSite}): the raising fiber's CCS plus its live
 *       Haskell frame names, once per raise (re-raises refresh, async
 *       delivery stamps the target), so {@code +RTS -xc} renders where
 *       the exception was raised even after the unwind restores every
 *       enclosing CCS. Upstream prints at raise time; we keep the
 *       uncaught-only policy and render the same site.</li>
 *   <li>Slice 5 attributes allocation bytes to the current head centre
 *       ({@link #noteAlloc}, no tick/entry/frame) from compiler-emitted
 *       allocation sites behind the compile-time gate, so per-centre and
 *       {@code TOTAL alloc} are genuine attributed estimates; the live
 *       {@code .prof} writer sorts top cost-centres first. Every
 *       top-level entry push satisfies {@code -fprof-auto-top} by
 *       construction (each push site <em>is</em> a top-level binding, as
 *       documented in the compiler's {@code Codegen}); nested-tick scoping
 *       awaits frontend {@code ProfNote} identity and is unchanged.</li>
 *   <li>Slice 6 keeps the CCS exact across asynchronous unwinds
 *       (INV-STACK-002): both {@link AsyncUnwind} walks route
 *       {@link SetCcsFrame} through {@link #unwindAsyncStep}, which pops
 *       the frame, validates the saved CCS, and restores it on the live
 *       carrier — the generic {@code popFrame}/{@code snapAndPop} path
 *       would drop the slots without restoring, leaking the raised
 *       region's CCS across {@code throwTo} delivery, STM abort/retry
 *       unwind, and masked/unmasked handler installs. The capturing walk
 *       additionally snapshots the frame into the suspended computation
 *       (mirroring {@code MaskFrame}: the exceptional continuation is
 *       restored immediately, the suspension keeps the frame for resume).
 *       Every push/install ({@link #pushCcs}, {@link #enterThunk},
 *       {@link #enterCaf}, {@link #enterPap}) also records one path tick
 *       for the resulting CCS ({@link ProfReportEmitter#notePathEntry}),
 *       so the live call-graph report renders indented, per-path
 *       {@code %TIME}/{@code %ALLOC} rows. Truncated frames (fewer than
 *       two live ref slots under the top {@code Info}) fail closed with
 *       a fiber fault instead of an array-index throw, in every
 *       return/unwind/async leg.</li>
 *   <li>Slice 7 bounds deep recursion and profiling memory (budget):
 *       stacks deeper than {@link #MAX_PATH_DEPTH} record their
 *       {@link #compressedPath} in the per-path counters instead of a
 *       raw multi-thousand-section key — self-recursion collapses to
 *       one section, mutual recursion to its cycle core plus
 *       {@code " (recursive)"} — while the flat per-centre counters
 *       stay depth-free and shallow stacks record raw paths exactly as
 *       in Slice 6. The live maps refuse new keys past
 *       {@link ProfReportEmitter#MAX_LIVE_CENTRES} /
 *       {@link ProfReportEmitter#MAX_LIVE_PATHS} (existing keys still
 *       update), and {@code -xc} renders at most
 *       {@link ProfReportEmitter#MAX_XC_FRAMES} frames. {@code mask} /
 *       {@code uninterruptibleMask} delivery keeps the handler-time CCS
 *       exactly like Slice 6; the uninterruptible leg is covered too.</li>
 * </ul>
 *
 * <p>Fail-closed rules: null fibers, null centres, and null stacks make the
 * push/enter helpers return {@code false} (or {@link #EMPTY}) without
 * touching the fiber; {@link CostCentre#intern} rejects null/empty inputs
 * loudly. A corrupt frame slot (non-{@link CostCentreStack} residue) faults
 * the fiber instead of installing a bogus CCS.
 */
public final class CostCentreStack {
  /**
   * An interned cost-centre identity: the owning module plus the centre
   * label (GHC {@code CostCentre}). Immutable; identity-comparable within
   * one JVM via {@link #intern}.
   */
  public record CostCentre(String module, String name) {
    /** Canonical empty centre used for runtime frames with no attribution. */
    public static final CostCentre IDLE = new CostCentre("GHC", "IDLE");

    /**
     * Flyweight constructor. Rejects null or empty inputs loudly: a centre
     * identity is load-bearing attribution, never silently defaulted.
     */
    public CostCentre {
      if (module == null || module.isEmpty() || name == null || name.isEmpty()) {
        throw new IllegalArgumentException("cost centre needs module and name");
      }
    }

    /**
     * Intern key (See Note [B3 Compact Cont Inline Budget] in {@link HsHandle}): a structural
     * pair instead of a concatenated {@code module + "\0" + name} string, so every `intern`
     * skips one string-builder plus one char-array allocation. Canonicalization is unchanged
     * (equal pairs share one centre); as a bonus, pairs containing embedded NULs can no longer
     * collide the way the old join key could.
     */
    private record CcsKey(String module, String name) {}

    private static final ConcurrentHashMap<CcsKey, CostCentre> INTERN = new ConcurrentHashMap<>();

    /**
     * Interned centre for {@code (module, name)}. Returns the canonical
     * instance, so reference equality is valid. Rejects null/empty inputs.
     */
    public static CostCentre intern(String module, String name) {
      if (module == null || module.isEmpty() || name == null || name.isEmpty()) {
        throw new IllegalArgumentException("cost centre needs module and name");
      }
      CcsKey key = new CcsKey(module, name);
      CostCentre hit = INTERN.get(key);
      if (hit != null) {
        return hit;
      }
      CostCentre fresh = new CostCentre(module, name);
      CostCentre prev = INTERN.putIfAbsent(key, fresh);
      return prev != null ? prev : fresh;
    }

    /** Stable rendering used by {@code -xc} traces and {@code .prof} rows. */
    public String display() {
      return module + "." + name;
    }
  }

  /** The empty stack: no attribution. Head is null, depth is 0. */
  public static final CostCentreStack EMPTY = new CostCentreStack(null, null, 0);

  /**
   * Slice-3 attributed allocation per pushed CCS node: pushing one centre
   * allocates exactly one {@link CostCentreStack} node, and the live
   * counters ({@link ProfReportEmitter#noteEntry}) attribute this many
   * bytes to the pushed centre. Installs ({@link #enterThunk},
   * {@link #enterCaf}) allocate no heap nodes and attribute 0; appends
   * ({@link #enterPap}) attribute one node per inherited centre.
   */
  public static final long CCS_NODE_ALLOC_BYTES = 16L;

  /**
   * Slice-7 deep-recursion budget: per-path counter keys switch from the
   * raw path to {@link #compressedPath} once a stack grows past this many
   * centres, so a 10,000-deep recursive stack occupies one short key
   * instead of a 10,000-section string. The flat per-centre counters are
   * depth-free and unaffected; shallow stacks (the whole Slice-6 surface)
   * keep recording raw paths. See Note [Cost-Centre Stacks and -xc
   * Exception Traces].
   */
  public static final int MAX_PATH_DEPTH = 512;

  private final CostCentre head;
  private final CostCentreStack parent;
  private final int depth;

  private CostCentreStack(CostCentre head, CostCentreStack parent, int depth) {
    this.head = head;
    this.parent = parent;
    this.depth = depth;
  }

  /** Innermost (most recently pushed) centre, or null when {@link #EMPTY}. */
  public CostCentre head() {
    return head;
  }

  /** The enclosing stack, or null when {@link #EMPTY}. */
  public CostCentreStack parent() {
    return parent;
  }

  /** Number of centres on this stack; 0 for {@link #EMPTY}. */
  public int depth() {
    return depth;
  }

  /** True only for {@link #EMPTY}. */
  public boolean isEmpty() {
    return depth == 0;
  }

  /**
   * Push one centre. Null input returns this stack unchanged (fail-closed,
   * no throw): callers that cannot name a centre keep the enclosing one.
   */
  public CostCentreStack push(CostCentre cc) {
    if (cc == null) {
      return this;
    }
    return new CostCentreStack(cc, this, depth + 1);
  }

  /**
   * Append another stack on top of this one: the result names {@code top}'s
   * centres innermost, preserving their order. Null or empty input returns
   * this stack unchanged.
   */
  public CostCentreStack append(CostCentreStack top) {
    if (top == null || top.isEmpty()) {
      return this;
    }
    CostCentreStack out = this;
    CostCentre[] chain = new CostCentre[top.depth];
    CostCentreStack cur = top;
    for (int i = top.depth - 1; i >= 0; i--) {
      chain[i] = cur.head;
      cur = cur.parent;
    }
    for (CostCentre cc : chain) {
      out = new CostCentreStack(cc, out, out.depth + 1);
    }
    return out;
  }

  /** True when this stack names {@code cc} anywhere (reference equality). */
  public boolean contains(CostCentre cc) {
    for (CostCentreStack cur = this; cur != null && !cur.isEmpty(); cur = cur.parent) {
      if (cur.head == cc) {
        return true;
      }
    }
    return false;
  }

  /**
   * Deterministic innermost-first path ({@code "M.f:M.g"}), or
   * {@code "<no-ccs>"} for {@link #EMPTY}. No hashes, no addresses.
   */
  public String ccsPath() {
    if (isEmpty()) {
      return "<no-ccs>";
    }
    String[] parts = new String[depth];
    CostCentreStack cur = this;
    for (int i = depth - 1; i >= 0; i--) {
      parts[i] = cur.head.display();
      cur = cur.parent;
    }
    StringBuilder sb = new StringBuilder();
    for (int i = depth - 1; i >= 0; i--) {
      if (sb.length() > 0) {
        sb.append(':');
      }
      sb.append(parts[i]);
    }
    return sb.toString();
  }

  @Override
  public String toString() {
    return ccsPath();
  }

  /**
   * Deterministic cycle compression of one innermost-first CCS path
   * string (sections split on {@code ':'}): collapse consecutive
   * duplicate sections (self-recursion {@code M.f:M.f:...} becomes
   * {@code M.f}), then, when the innermost section repeats later in the
   * chain (mutual recursion {@code E.even:O.odd:E.even:...}), truncate at
   * its second occurrence and append {@code " (recursive)"}. Paths with
   * no repeat compress to themselves (idempotent: compressing an already
   * compressed path is a fixed point, since the marker section never
   * equals a plain section). {@code "<no-ccs>"} compresses to itself.
   * Null or empty input fails closed loudly.
   *
   * <p>See Note [Cost-Centre Stacks and -xc Exception Traces].
   */
  public static String compressCcsPath(String path) {
    if (path == null || path.isEmpty()) {
      throw new IllegalArgumentException("cycle compression needs a path");
    }
    if ("<no-ccs>".equals(path)) {
      return path;
    }
    return compressSections(Arrays.asList(path.split(":", -1)));
  }

  /**
   * This stack's cycle-compressed path: {@link #compressCcsPath} applied
   * to this stack without first materializing the raw multi-thousand
   * character string, so deep recursion compresses in linear time. The
   * empty stack renders {@code "<no-ccs>"}.
   *
   * <p>See Note [Cost-Centre Stacks and -xc Exception Traces].
   */
  public String compressedPath() {
    if (isEmpty()) {
      return "<no-ccs>";
    }
    List<String> sections = new ArrayList<>(depth);
    for (CostCentreStack cur = this; cur != null && !cur.isEmpty(); cur = cur.parent) {
      sections.add(cur.head.display());
    }
    return compressSections(sections);
  }

  /**
   * Section count of a compressed path ({@link #compressCcsPath} output):
   * one per {@code ':'}-separated core section; the {@code " (recursive)"}
   * marker carries no section, and {@code "<no-ccs>"} counts 1. Null or
   * empty input fails closed loudly.
   *
   * <p>See Note [Cost-Centre Stacks and -xc Exception Traces].
   */
  public static int compressedDepth(String compressed) {
    if (compressed == null || compressed.isEmpty()) {
      throw new IllegalArgumentException("compressed path needs a value");
    }
    String core = compressed;
    int marker = core.indexOf(" (recursive)");
    if (marker >= 0) {
      core = core.substring(0, marker);
    }
    if (core.isEmpty()) {
      throw new IllegalArgumentException("compressed path needs a core");
    }
    int depth = 1;
    for (int i = 0; i < core.length(); i++) {
      if (core.charAt(i) == ':') {
        depth++;
      }
    }
    return depth;
  }

  /** Shared core: dedupe consecutive repeats, then truncate cycles. */
  private static String compressSections(List<String> innermostFirst) {
    List<String> dedup = new ArrayList<>(innermostFirst.size());
    for (String s : innermostFirst) {
      if (dedup.isEmpty() || !dedup.get(dedup.size() - 1).equals(s)) {
        dedup.add(s);
      }
    }
    for (int j = 1; j < dedup.size(); j++) {
      if (dedup.get(j).equals(dedup.get(0))) {
        return String.join(":", dedup.subList(0, j)) + " (recursive)";
      }
    }
    return String.join(":", dedup);
  }

  /** Master profiling gate: false unless {@code +RTS -p} (or tests) armed it. */
  public static boolean isEnabled() {
    return RtsSwitchPoints.isProfilingEnabled();
  }

  /**
   * This fiber's current CCS, or {@link #EMPTY} for a null fiber or a null
   * carrier. Never throws.
   */
  public static CostCentreStack currentOf(Fiber f) {
    if (f == null || f.currentCcs == null) {
      return EMPTY;
    }
    return f.currentCcs;
  }

  /**
   * Upstream {@code ccsToStrings} / {@code currentCallStack} formatting
   * (W305): one {@code "Module.label"} string per centre, outermost-first —
   * the reverse of {@link #ccsPath}'s innermost-first {@code ':'} join,
   * matching pinned GHC 9.14 {@code GHC.Internal.Stack.CCS.ccsToStrings},
   * which prepends each head walking to the parent so the accumulator ends
   * outermost-first ({@code renderStack} reverses again only for display).
   * The {@code ("MAIN", "MAIN")} sentinel centre is skipped exactly like
   * upstream; source spans are not carried by {@link CostCentre}, so no
   * {@code " (loc)"} suffix is fabricated. {@link #EMPTY} yields an empty
   * list. The returned list is a fresh copy.
   *
   * <p>See Note [Cost-Centre Stacks and -xc Exception Traces].
   */
  public List<String> currentCallStack() {
    if (isEmpty()) {
      return List.of();
    }
    List<String> out = new ArrayList<>(depth);
    for (CostCentreStack cur = this; cur != null && !cur.isEmpty(); cur = cur.parent) {
      CostCentre cc = cur.head;
      if (cc != null && !("MAIN".equals(cc.module()) && "MAIN".equals(cc.name()))) {
        out.add(cc.display());
      }
    }
    java.util.Collections.reverse(out);
    return out;
  }

  /**
   * {@link #currentCallStack()} of {@code f}'s current CCS (upstream
   * {@code currentCallStack}); a null fiber yields an empty list. Never
   * throws.
   *
   * <p>See Note [Cost-Centre Stacks and -xc Exception Traces].
   */
  public static List<String> currentCallStackOf(Fiber f) {
    return currentOf(f).currentCallStack();
  }

  /**
   * Upstream {@code clearCCS} / {@code stg_clearCCSzh} carrier leg (W305):
   * run the enclosed computation with an empty CCS behind an explicit
   * {@link SetCcsFrame} carrying the enclosing stack, so normal return and
   * exceptional unwind both restore it (INV-STACK-002). Unlike the gated
   * push/enter helpers this clear is not runtime-gate dependent: upstream
   * gates {@code clearCCS##} at compile time ({@code PROFILING}), and in
   * this RTS the carrier exists either way — clearing an already-empty CCS
   * is the only reachable shape with profiling OFF. Null fiber or a refused
   * reserve returns {@code false} without touching the fiber; no live tick
   * is recorded (a clear attributes nothing).
   *
   * <p>See Note [Cost-Centre Stacks and -xc Exception Traces].
   */
  public static boolean clearCcs(Fiber f) {
    if (f == null) {
      return false;
    }
    CostCentreStack prev = f.currentCcs == null ? EMPTY : f.currentCcs;
    if (!SetCcsFrame.push(f, prev)) {
      return false;
    }
    f.currentCcs = EMPTY;
    return true;
  }

  /**
   * Thunk-entry CCS restoration (INV-STACK-002): install {@code ccs} as the
   * fiber's current CCS behind an explicit {@link SetCcsFrame}, so the
   * enclosing CCS returns on body completion or unwind. Strictly gated:
   * with profiling OFF (or null inputs) this touches nothing and returns
   * {@code false}. Returns {@code false} as well when the reserve refuses
   * (raised is set); {@code true} only after the frame is pushed. On
   * success the installed head centre records one live entry
   * (Slice 3; 0 attributed bytes — installs allocate no heap nodes).
   */
  public static boolean enterThunk(Fiber f, CostCentreStack ccs) {
    if (!RtsSwitchPoints.isProfilingEnabled() || f == null || ccs == null) {
      return false;
    }
    CostCentreStack prev = f.currentCcs == null ? EMPTY : f.currentCcs;
    if (!SetCcsFrame.push(f, prev)) {
      return false;
    }
    f.currentCcs = ccs;
    ProfReportEmitter.noteEntry(ccs.head(), 0);
    if (!ccs.isEmpty()) {
      ProfReportEmitter.notePathEntry(ccs, 0);
    }
    return true;
  }

  /**
   * CAF-entry CCS restoration (Slice 3): a CAF re-entered under profiling
   * installs its saved CCS exactly like {@link #enterThunk} (same
   * {@link SetCcsFrame} LIFO discipline, same gating, same fail-closed
   * rules). The named seam exists so CAF re-entry paths read as CAF
   * attribution at call sites, matching the shared per-module
   * {@code (module, CAF)} centre the code generator pushes on first
   * CAF-body entry (see Note [Profiling Attribution in Codegen] in the
   * compiler's {@code Codegen}). On success the installed head centre
   * records one live entry.
   */
  public static boolean enterCaf(Fiber f, CostCentreStack ccs) {
    return enterThunk(f, ccs);
  }

  /**
   * PAP-entry CCS inheritance (Slice 3, cross-module): append
   * {@code papCcs} (the PAP's saved creation-site CCS) on top of the
   * fiber's current CCS behind an explicit {@link SetCcsFrame}, so the
   * caller's CCS stays below and the PAP's own centres nest innermost —
   * a PAP created in {@code Lib} and entered from {@code Main} attributes
   * as {@code Lib...:Main...}. Same gating and fail-closed rules as
   * {@link #enterThunk}, plus refusal on an empty {@code papCcs}
   * (nothing to inherit). On success the PAP's head centre records one
   * live entry with one node per inherited centre attributed. Generated
   * code needs no call: entering the PAP's function dispatches to the
   * generated entry, which pushes the callee's own auto-SCC on top of
   * whatever the PAP entry installed, so attribution composes.
   */
  public static boolean enterPap(Fiber f, CostCentreStack papCcs) {
    if (!RtsSwitchPoints.isProfilingEnabled() || f == null || papCcs == null || papCcs.isEmpty()) {
      return false;
    }
    CostCentreStack prev = f.currentCcs == null ? EMPTY : f.currentCcs;
    if (!SetCcsFrame.push(f, prev)) {
      return false;
    }
    f.currentCcs = prev.append(papCcs);
    ProfReportEmitter.noteEntry(papCcs.head(), CCS_NODE_ALLOC_BYTES * papCcs.depth());
    ProfReportEmitter.notePathEntry(f.currentCcs, CCS_NODE_ALLOC_BYTES * papCcs.depth());
    return true;
  }

  /**
   * Slice-5 allocation-site attribution: add {@code bytes} to the live
   * counters of the fiber's <em>current</em> head centre (no tick, no
   * entry, no frame — allocation is not an entry), plus the same bytes to
   * the current path's alloc lane (Slice 6, {@link
   * ProfReportEmitter#notePathAlloc}, likewise tick/entry-free). Fed by
   * compiler-emitted allocation sites behind the compile-time profiling
   * gate, so per-centre and {@code TOTAL alloc} in the {@code .prof}
   * report are genuine attributed estimates. Strictly gated: with
   * profiling OFF (or a null fiber, a null/empty current CCS, or a
   * non-positive size) this touches nothing and returns {@code false};
   * {@code true} only after the bytes land in {@link
   * ProfReportEmitter#noteAlloc}.
   */
  public static boolean noteAlloc(Fiber f, long bytes) {
    if (!RtsSwitchPoints.isProfilingEnabled() || f == null || bytes <= 0) {
      return false;
    }
    CostCentreStack cur = f.currentCcs;
    if (cur == null || cur.isEmpty() || cur.head == null) {
      return false;
    }
    ProfReportEmitter.noteAlloc(cur.head, bytes);
    ProfReportEmitter.notePathAlloc(cur, bytes);
    return true;
  }

  /**
   * Push a single centre onto the fiber's current CCS behind an explicit
   * {@link SetCcsFrame}. Same gating and fail-closed rules as
   * {@link #enterThunk}. On success the fiber's current CCS is the pushed
   * child (one live entry and one attributed node,
   * {@link #CCS_NODE_ALLOC_BYTES}); popping (or unwinding) the frame
   * restores the enclosing CCS. Cross-module inheritance falls out of the
   * push: the callee's centre nests on top of the caller's CCS whatever
   * module each names.
   */
  public static boolean pushCcs(Fiber f, CostCentre cc) {
    if (!RtsSwitchPoints.isProfilingEnabled() || f == null || cc == null) {
      return false;
    }
    CostCentreStack prev = f.currentCcs == null ? EMPTY : f.currentCcs;
    if (!SetCcsFrame.push(f, prev)) {
      return false;
    }
    f.currentCcs = prev.push(cc);
    ProfReportEmitter.noteEntry(cc, CCS_NODE_ALLOC_BYTES);
    ProfReportEmitter.notePathEntry(f.currentCcs, CCS_NODE_ALLOC_BYTES);
    return true;
  }

  /**
   * Slice-4 raise-site stamp for {@code +RTS -xc}
   * (See Note [Cost-Centre Stacks and -xc Exception Traces]).
   *
   * <p>Upstream GHC prints the CCS at raise time, before unwinding
   * ({@code stg_raisezh} / {@code raiseAsync} snapshot the raising TSO's
   * CCS); stamping here reproduces that site while keeping our deliberate
   * uncaught-only policy (upstream prints on every raise, even caught —
   * its own ToDo calls that a hack; we render the snapshot only for the
   * uncaught report). Call once per raise, before the unwind starts, with
   * the raising (sync) or target (async delivery) fiber: sync
   * ({@link Fiber#raise}), async target delivery (dispatcher and async
   * harness install sites), and the reserve-fail overflow install. A
   * re-raise stamps again, so the latest site wins.
   *
   * <p>Strictly gated: with profiling and {@code -xc} both OFF (or a null
   * carrier) this returns without touching the fiber or the carrier — the
   * raise path keeps exactly one volatile gate read and zero allocation.
   * The shared {@link HsException#STM_RETRY_SHARED} control carrier is
   * never stamped (a per-fiber site on a cross-fiber shared instance would
   * be wrong and racy). Null fiber CCS stamps {@link #EMPTY}.
   */
  public static void stampRaiseSite(Fiber f, HsException ex) {
    if ((!RtsSwitchPoints.isProfilingEnabled() && !RtsSwitchPoints.isXcEnabled())
        || ex == null
        // STM retry is control transfer, never an -xc report: stamping a
        // per-fiber site onto a carrier the transaction machinery reuses
        // (including the cross-fiber shared instance) would be wrong.
        || HsException.STM_RETRY.equals(ex.tag())) {
      return;
    }
    CostCentreStack ccs = (f == null || f.currentCcs == null) ? EMPTY : f.currentCcs;
    ex.stampRaiseSite(ccs, ProfReportEmitter.liveFrameNames(f));
  }

  /**
   * Pop one {@link SetCcsFrame} and restore the saved enclosing CCS onto
   * the fiber (Slice 6, INV-STACK-002). Shared by {@link SetCcsFrame#run},
   * {@link SetCcsFrame#unwind}, and {@link #unwindAsyncStep}: every leg
   * validates before mutating, so a corrupt residue faults the fiber
   * instead of installing a bogus CCS, and a truncated frame (fewer than
   * two live ref slots — the top {@code Info} plus the saved stack) fails
   * closed with a fiber fault instead of an array-index throw.
   *
   * @param where the leg name for fault text ({@code "return"},
   *     {@code "unwind"}, or {@code "async unwind"})
   * @param okStatus the status to return after a successful restore
   */
  private static int restoreSaved(Fiber f, String where, int okStatus) {
    if (f.rsp < 2) {
      return restoreFault(f, where, 0);
    }
    Object raw = f.popR(); // Info
    if (!(raw instanceof Info)) {
      return restoreFault(f, where, 1);
    }
    Object prev = f.popR(); // enclosing CCS
    if (!(prev instanceof CostCentreStack)) {
      return restoreFault(f, where, 2);
    }
    f.currentCcs = (CostCentreStack) prev;
    return okStatus;
  }

  /**
   * Outlined restore refusal (See Note [B3 Compact Cont Inline Budget] in {@link HsHandle}):
   * the three `SETCCS <where> ...` diagnostics live here, so `restoreSaved` (which runs on
   * every `SetCcsFrame` return/unwind/async-unwind) pays branches plus one call and no string
   * concatenation. Messages are verbatim; only the formatting moved.
   */
  private static int restoreFault(Fiber f, String where, int kind) {
    String detail = kind == 0 ? " truncated" : kind == 1 ? " without its Info"
        : " without a CostCentreStack";
    return f.fault("SETCCS " + where + detail);
  }

  /**
   * Slice-6 async-unwind step for one {@link SetCcsFrame} (INV-STACK-002).
   * Both {@code AsyncUnwind} walks call this instead of the generic
   * {@code popFrame}/{@code snapAndPop} path, which would drop the saved
   * slot without restoring it and leak the raised region's CCS across
   * {@code throwTo} delivery, STM abort/retry unwind, and masked/unmasked
   * handler installs. The live carrier is always restored immediately;
   * when {@code capture} is non-null (the capturing walk) the frame is
   * additionally snapshotted into the suspended computation — mirroring
   * {@code MaskFrame}, whose restore is likewise applied and captured.
   * A corrupt residue or a truncated frame faults the fiber (fail-closed,
   * INV-QUAL-003); the caller must have {@link SetCcsFrame#frame()} on top.
   *
   * @param capture the capturing walk's accumulator, or null for the
   *     zero-allocation walk (the frame is then dropped after restoring)
   * @return {@link Abi#RAISE} to continue the walk, {@link Abi#FAULT} when
   *     the frame was corrupt or truncated
   */
  static int unwindAsyncStep(Fiber f, List<ApStack.FrameSnap> capture) {
    if (f.rsp < 2) {
      return f.fault("SETCCS async unwind truncated");
    }
    Object prev;
    if (capture != null) {
      ApStack.FrameSnap snap = f.snapAndPop(SetCcsFrame.frame());
      capture.add(snap);
      prev = snap.refs.length == 0 ? null : snap.refs[0];
    } else {
      Object raw = f.popR(); // Info
      if (!(raw instanceof Info)) {
        return f.fault("SETCCS async unwind without its Info");
      }
      prev = f.popR(); // enclosing CCS
    }
    if (!(prev instanceof CostCentreStack)) {
      return f.fault("SETCCS async unwind without a CostCentreStack");
    }
    f.currentCcs = (CostCentreStack) prev;
    return Abi.RAISE;
  }

  /**
   * Explicit Haskell-stack frame carrying the enclosing CCS
   * (INV-STACK-002). The reference slot under the Info is the previous
   * {@link CostCentreStack} (never null: {@link #EMPTY} stands in). Both
   * normal return and exceptional unwind restore it, so the carrier can
   * never leak across the frame. Result-transparent: registers pass
   * through untouched, mirroring {@link ProfileFrame}.
   *
   * <p>See Note [Cost-Centre Stacks and -xc Exception Traces].
   */
  public static final class SetCcsFrame extends Code {
    private SetCcsFrame() {}

    private static final SetCcsFrame CODE = new SetCcsFrame();
    private static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<set-ccs>", 0, 0, 0, 1);

    /** This frame's descriptor (reference equality is valid). */
    public static Info frame() {
      return FRAME;
    }

    /**
     * Push the frame carrying {@code prev} as the CCS to restore. Null
     * {@code prev} is stored as {@link #EMPTY}. Returns false when reserve
     * fails (raised is set), like every other frame push.
     */
    public static boolean push(Fiber f, CostCentreStack prev) {
      Objects.requireNonNull(f, "fiber");
      if (!f.reserve(0, 2)) {
        return false;
      }
      f.pushR(prev == null ? EMPTY : prev);
      f.pushInfo(FRAME);
      return true;
    }

    @Override
    public int run(int label, Fiber f) {
      return restoreSaved(f, "return", Abi.RETURN);
    }

    @Override
    public int unwind(Fiber f) {
      return restoreSaved(f, "unwind", Abi.RAISE);
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }
}
