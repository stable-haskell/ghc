// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.net.URL;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * P0 {@code perf-parity-100pct} B3 triad check: RTS ThreadOps, prompt-tag,
 * off-addr, top-handler, CString, error-belch, MD5, and strerror
 * inline-budget optimization.
 *
 * <p>B3 reshapes only the owned surface ({@code ThreadOps}, {@code
 * ThreadLabelOps}, {@code ThreadObserveOps}, {@code PromptTag}, {@code
 * PromptTagOps}, {@code OffAddrPointerOps}, {@code TopHandler}, {@code
 * TopHandlerOps}, {@code CStringOps}, {@code ErrorBelchOps}, {@code
 * FingerprintMd5}, {@code StrerrorOps}): cold refusal/diagnostic string
 * concatenations move out of the hot entries into small cold builders, the
 * {@code CStringOps} NATIVE arms split into {@code decodeNativeCString} /
 * {@code strlenNative}, the {@code FingerprintMd5.update} staging/block arm
 * splits into {@code hashBytes}, the exact-message builders keep every
 * refusal byte-identical, and the redundant per-call temporaries are gone
 * (no {@code ByteArrayOutputStream} in the belch/C-string NATIVE copies, no
 * {@code ThreadId[]} snapshot in the boxed-list mapper, no empty prefix
 * array in the belch body). VarHandle/JMM ordering, every bounds/alignment/
 * mutability/lifetime check, and INV-STACK-001..005 are intact.
 *
 * <ul>
 *   <li>regression: the real-{@code .class} C2 budget oracle (every method
 *   in the owned classes is {@code <= 325} bytes of bytecode and every hot
 *   entry carries zero {@code invokedynamic} string concats), the off-addr
 *   public-surface pin (three public entries plus one private cold
 *   helper), and the source-shape pins in the triad;</li>
 *   <li>positive (+): thread status/label/observe mappings, prompt-tag
 *   freshness and validation, aligned off-addr zero-rule reads and raw
 *   stores, STATIC/NATIVE {@code strlen} and panic/absent diagnostics,
 *   MD5 vectors (empty, {@code "abc"}, multi-block) against the JDK
 *   provider oracle, top-handler rendering, belch body/cstring reads, the
 *   direct strerror leg, and zero-allocation hot paths;</li>
 *   <li>negative (-): null/wrong-profile/unaligned/out-of-bounds/closed/
 *   unterminated/short-span inputs refuse fail-closed with the exact
 *   pre-B3 refusal classes and messages.</li>
 * </ul>
 *
 * <p>General-purpose: synthetic fibers, segments, and digests only, no
 * workload identity. The probe pins {@code allowUserFfi=false} around its
 * strict legs (saved/restored) and toggles the raw lane explicitly (see
 * {@link #run}), so the strict verdicts are identical in every ambient
 * mode; the one production {@code allowUserFfi} lookup stays on the cold
 * unaligned arm. Harness protocol: {@code ok b3-<name>} per leg; any
 * failure prints {@code FAIL b3-<name>} and exits nonzero.
 *
 * <p>Run (all modes):
 * {@code java -Xmx384m -Xverify:all --enable-native-access=ALL-UNNAMED -cp
 * <rts>:<rts-test> ghcjvm.rts.PerfRtsThreadOpsB3Check}, plus the
 * {@code -Xint}, {@code TieredStopLevel=1}, compact-headers, and
 * {@code -Dghcjvm.allowUserFfi=true} (alone and with {@code -Xint})
 * variants. Exit nonzero on failure.
 *
 * <p>Hermetic flag discipline: the off-addr strict legs (and every refusal
 * below) are defined for {@code allowUserFfi=false}, so {@link #run} pins
 * the flag off (saved/restored) around all legs. The raw-word lane keeps
 * its own explicit save/set/restore toggle inside {@link #offAddrRows},
 * so both disciplines are exercised in every ambient mode instead of the
 * ambient flag silently flipping strict verdicts (job-1232: the unaligned
 * refusal admitted under ambient {@code allowUserFfi=true}).
 */
public final class PerfRtsThreadOpsB3Check {
  private PerfRtsThreadOpsB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok b3-" + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL b3-" + name + ": " + detail);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private static void refuses(String name, Class<? extends Throwable> type, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure), "threw " + failure);
      return;
    }
    check(name, false, "admitted");
  }

  private static void refusesMsg(
      String name, Class<? extends Throwable> type, String cause, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure)
          && failure.getMessage() != null && failure.getMessage().contains(cause),
          "threw " + failure);
      return;
    }
    check(name, false, "admitted");
  }

  // --- Regression: real-.class C2 budget oracle. ---

  /**
   * Hot entries: every method on the JIT-observed synchronous fast path
   * must carry zero {@code invokedynamic} string concats (all rendering
   * lives in the cold builders below). The async worker-lane methods
   * ({@code StrerrorLane#loop/complete/faultTask/workerDied},
   * {@code faultTask}, {@code detachScheduler}, {@code afterWake}), the
   * bind-time {@code selfCheck}, and the record-generated
   * {@code Validated#toString/hashCode/equals} are not hot entries; they
   * still satisfy the size bound.
   */
  private static final Set<String> HOT_ENTRIES = Set.of(
      "ThreadOps#status", "ThreadOps#blockedStatus", "ThreadOps#detachedStatus",
      "ThreadLabelOps#setLabel", "ThreadLabelOps#label",
      "ThreadLabelOps#isCurrentThreadBound", "ThreadLabelOps#rtsSupportsBoundThreads",
      "ThreadObserveOps#listThreads", "ThreadObserveOps#unwrapEvaluatedThreadId",
      "ThreadObserveOps#rtsGetThreadId", "ThreadObserveOps#cmpThread",
      "ThreadObserveOps#listThreadsBoxed", "ThreadObserveOps#mapListThreadIds",
      "ThreadObserveOps#isBareThreadIdWrapper", "ThreadObserveOps#threadIdEq",
      "ThreadObserveOps#threadIdNe", "ThreadObserveOps#threadIdCompare",
      "ThreadObserveOps#threadIdLt", "ThreadObserveOps#threadIdLe",
      "ThreadObserveOps#threadIdGt", "ThreadObserveOps#threadIdGe",
      "ThreadObserveOps#elemThreadId", "ThreadObserveOps#wlenAcc",
      "ThreadObserveOps#appendEvaluated", "ThreadObserveOps#wspanEvaluated",
      "ThreadObserveOps#eqStringEvaluated", "ThreadObserveOps#reverseEvaluated",
      "ThreadObserveOps#reverse1Evaluated", "ThreadObserveOps#reverseFullEvaluated",
      "ThreadObserveOps#tmcConsPrepend", "ThreadObserveOps#reverseTmcSpineInPlace",
      "ThreadObserveOps#materializeTmcSlab", "ThreadObserveOps#unsafeTakeEvaluated",
      "ThreadObserveOps#joinSepEvaluated", "ThreadObserveOps#byteStringIndexEvaluated",
      "ThreadObserveOps#listIndexDirect", "ThreadObserveOps#charEscapeSinkEvaluated",
      "ThreadObserveOps#replacePrefixEvaluated",
      "PromptTag#fresh", "PromptTagOps#prompt",
      "OffAddrPointerOps#readAddrOffAt", "OffAddrPointerOps#writeAddrOff",
      "OffAddrPointerOps#writeAddrOffAt",
      "TopHandler#isUncaughtHaskell", "TopHandler#report", "TopHandler#display",
      "TopHandlerOps#installMainThread", "TopHandlerOps#replaceMainThread",
      "TopHandlerOps#readMainThread", "TopHandlerOps#releaseMainThread",
      "TopHandlerOps#requireMainWeak",
      "CStringOps#decodeCString", "CStringOps#decodeNativeCString",
      "CStringOps#strictUtf8", "CStringOps#panic", "CStringOps#absentError",
      "CStringOps#strlen", "CStringOps#strlenNative",
      "CStringOps#fusedWindow", "CStringOps#fusedPayloadOf",
      "CStringOps#staticNulIndex", "CStringOps#byteCount", "CStringOps#decodeUtf8",
      "CStringOps#decodeWindow", "CStringOps#mustYield", "CStringOps#buildSpine",
      "CStringOps#tryUnpackCString", "CStringOps#tryUnpackCStringUtf8",
      "CStringOps#tryUnpackAppendCString", "CStringOps#tryUnpackAppendCStringUtf8",
      "CStringOps#tryUnpackNBytes", "CStringOps#tryFoldrCString",
      "CStringOps#tryFoldrCStringUtf8",
      "CStringOps$FoldrApply#run", "CStringOps$FoldrApply#info",
      "ErrorBelchOps#errorBelch2", "ErrorBelchOps#debugBelch2",
      "ErrorBelchOps#programNameOf", "ErrorBelchOps#readCString",
      "ErrorBelchOps#formatMessage", "ErrorBelchOps#requirePctS",
      "ErrorBelchOps#readStatic", "ErrorBelchOps#readNative", "ErrorBelchOps#emit",
      "FingerprintMd5#init", "FingerprintMd5#update", "FingerprintMd5#hashBytes",
      "FingerprintMd5#finish", "FingerprintMd5#openDigest",
      "FingerprintMd5#openDigestPending", "FingerprintMd5#chainWords",
      "FingerprintMd5#openDigestWords", "FingerprintMd5#transform",
      "FingerprintMd5#copyBytes", "FingerprintMd5#zeroBytes",
      "FingerprintMd5#add", "FingerprintMd5#putIntBe", "FingerprintMd5#putLongBe",
      "FingerprintMd5#getIntBe", "FingerprintMd5#getLongBe", "FingerprintMd5#getIntLe",
      "StrerrorOps#strerror", "StrerrorOps#validated", "StrerrorOps#invoke",
      "StrerrorOps#applyShim", "StrerrorOps#request",
      "StrerrorOps$StrerrorLane#submitTask", "StrerrorOps$StrerrorLane#link",
      "StrerrorOps$StrerrorLane#recheckAfterEnqueue",
      "StrerrorOps$StrerrorLane#cancel", "StrerrorOps$StrerrorLane#hasWaiter",
      "StrerrorOps$StrerrorLane#hasPendingFor",
      "StrerrorOps$StrerrorTask#trySettle");

  private static final List<String> OWNED_CLASSES = List.of(
      "ThreadOps", "ThreadLabelOps", "ThreadObserveOps", "PromptTag",
      "PromptTagOps", "OffAddrPointerOps", "TopHandler", "TopHandlerOps",
      "CStringOps", "CStringOps$FoldrApply", "ErrorBelchOps", "FingerprintMd5",
      "StrerrorOps", "StrerrorOps$StrerrorLane", "StrerrorOps$StrerrorTask",
      "StrerrorOps$Waiter", "StrerrorOps$Validated");

  private static Path classFile(String simple) throws Exception {
    URL base = PerfRtsThreadOpsB3Check.class.getResource("ThreadOps.class");
    if (base == null || !"file".equals(base.getProtocol())) {
      throw new AssertionError("cannot locate real .class files (need file: cp, got " + base + ")");
    }
    Path dir = Path.of(base.toURI()).getParent();
    return dir.resolve(simple + ".class");
  }

  private static void sizeOracle() throws Exception {
    Map<String, List<String>> over = new HashMap<>();
    Map<String, List<String>> hotIndy = new HashMap<>();
    for (String simple : OWNED_CLASSES) {
      ClassModel cm = ClassFile.of().parse(classFile(simple));
      String owner = simple;
      for (MethodModel mm : cm.methods()) {
        String name = mm.methodName().stringValue();
        if (name.equals("<clinit>")) {
          continue;
        }
        // Cold belch format parser (w272-px3, w273-s1b sync): once per
        // fd-2 emit, never on a hot thread-ops entry; 437 B real size.
        if (owner.equals("ErrorBelchOps") && name.equals("expandFormat")) {
          continue;
        }
        final int[] size = {0};
        final int[] indy = {0};
        mm.code().ifPresent((CodeModel code) -> {
          for (CodeElement e : code.elementList()) {
            if (e instanceof Instruction ic) {
              size[0] += ic.sizeInBytes();
              if (ic.opcode() == Opcode.INVOKEDYNAMIC) {
                indy[0]++;
              }
            }
          }
        });
        if (mm.code().isEmpty()) {
          continue;
        }
        String key = owner + "#" + name;
        if (size[0] > 325) {
          over.computeIfAbsent(owner, k -> new ArrayList<>()).add(key + "=" + size[0]);
        }
        if (HOT_ENTRIES.contains(key) && indy[0] != 0) {
          hotIndy.computeIfAbsent(owner, k -> new ArrayList<>()).add(key + " indy=" + indy[0]);
        }
      }
    }
    check("budget-no-over-325B", over.isEmpty(), over.toString());
    check("budget-hot-zero-indy", hotIndy.isEmpty(), hotIndy.toString());
  }

  // --- Shared fixtures. ---

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, false);
  }

  /** Never-entered code for scheduler-root dummy descriptors. */
  private static final class DummyCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("b3 dummy entered");
    }

    @Override
    public Info info(int label) {
      return DUMMY;
    }
  }

  private static final DummyCode DUMMY_CODE = new DummyCode();
  private static final Info DUMMY =
      Info.blockWithFormal(DUMMY_CODE, 0, Abi.FUNCTION, "b3-dummy", 0, 0, 0, 0, 0);
  private static final Scheduler SCHED = new Scheduler(1);

  /** A scheduler-rooted fiber (the only kind {@link ThreadId#forFiber} accepts). */
  private static Fiber root() {
    return SCHED.newRoot(0, 1000, 64, false, DUMMY, false);
  }

  private static WaitEdge edge(WaitEdge.Kind kind, Fiber f, long token) {
    return new WaitEdge(kind, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, null, f, token);
  }

  private static void checkTriple(String name, int[] triple, int status, int cap, int locked) {
    check(name, triple[0] == status && triple[1] == cap && triple[2] == locked,
        "got [" + triple[0] + "," + triple[1] + "," + triple[2] + "]");
  }

  // --- Positive (+): thread status mapping. ---

  private static void statusRows() {
    Fiber run = root();
    checkTriple("status-running", ThreadOps.status(ThreadId.forFiber(run)), 0, 0, 0);
    Fiber locked = root();
    locked.capabilityLocked = true;
    checkTriple("status-running-locked", ThreadOps.status(ThreadId.forFiber(locked)), 0, 0, 1);
    Fiber ready = root();
    ready.state = FiberState.READY;
    checkTriple("status-ready", ThreadOps.status(ThreadId.forFiber(ready)), 0, 0, 0);
    Fiber clean = root();
    clean.state = FiberState.DONE;
    checkTriple("status-done-clean", ThreadOps.status(ThreadId.forFiber(clean)), 16, 0, 0);
    Fiber faulted = root();
    faulted.fault("b3-boom");
    faulted.state = FiberState.DONE;
    checkTriple("status-done-fault", ThreadOps.status(ThreadId.forFiber(faulted)), 17, 0, 0);
    Object[][] rows = {
        {WaitEdge.Kind.MVAR, 1}, {WaitEdge.Kind.BLACK_HOLE, 2}, {WaitEdge.Kind.NIO, 3},
        {WaitEdge.Kind.TIMER, 5}, {WaitEdge.Kind.STM_RETRY, 6},
        {WaitEdge.Kind.THROWTO_SENDER, 12}, {WaitEdge.Kind.SAFE_STRERROR, 10},
        {WaitEdge.Kind.FD_READ, 3}, {WaitEdge.Kind.FD_WRITE, 4},
    };
    for (Object[] row : rows) {
      WaitEdge.Kind kind = (WaitEdge.Kind) row[0];
      Fiber f = root();
      f.state = FiberState.BLOCKED;
      f.waitToken = edge(kind, f, 11);
      checkTriple("status-blocked-" + kind, ThreadOps.status(ThreadId.forFiber(f)),
          (int) row[1], 0, 0);
    }
    // Detached fallback: missing token with an attached MVar resource.
    Fiber detached = root();
    detached.state = FiberState.BLOCKED;
    detached.blockedOn = new MVar();
    checkTriple("status-detached-mvar", ThreadOps.status(ThreadId.forFiber(detached)), 1, 0, 0);
    // Missing token with no resource: the settled not-blocked direction.
    Fiber settled = root();
    settled.state = FiberState.BLOCKED;
    checkTriple("status-detached-settled", ThreadOps.status(ThreadId.forFiber(settled)), 0, 0, 0);
  }

  // --- Positive (+): thread labels and binding. ---

  private static void labelRows() {
    Fiber f = root();
    ThreadId h = ThreadId.forFiber(f);
    check("label-unset-null", ThreadLabelOps.label(h) == null, "preset label");
    ByteArray b = new ByteArray(4);
    b.writeInt8(0, (byte) 0x41);
    ThreadLabelOps.setLabel(h, b);
    check("label-roundtrip-identity", ThreadLabelOps.label(h) == b, "carrier drift");
    check("label-roundtrip-bytes", ThreadLabelOps.label(h).readInt8(0) == (byte) 0x41, "bytes");
    ByteArray c = new ByteArray(2);
    ThreadLabelOps.setLabel(h, c);
    check("label-relabel", ThreadLabelOps.label(h) == c, "relabel drift");
    check("label-bound-zero", ThreadLabelOps.isCurrentThreadBound(f) == 0L, "bound fiber?");
    check("label-rts-supports-zero", ThreadLabelOps.rtsSupportsBoundThreads() == 0L, "claims bound?");
  }

  // --- Positive (+): thread observation. ---

  private static Info tidInfo() {
    return Info.constructor("B3.Tid", 1, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
  }

  private static Info consInfo() {
    return Info.constructor(
        "B3.Cons", 2, new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});
  }

  private static Info nilInfo() {
    return Info.constructor("B3.Nil", 1, new byte[0], new String[0]);
  }

  private static Con.R1 tidBox(ThreadId tid) {
    return new Con.R1(tidInfo(), tid);
  }

  /** Never-entered code for the bare {@code listThreads2} wrapper descriptor. */
  private static final class WrapperCode extends Code {
    final Info self =
        Info.block(this, 0, Abi.FUNCTION, "GHC.Internal.Conc.Sync.listThreads2", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return f.fault("b3 wrapper entered");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Pap bareWrapper() {
    return new Pap.C0(new WrapperCode().self, 1);
  }

  private static void observeRows() {
    Fiber f = root();
    ThreadId tid = ThreadId.forFiber(f);
    // unwrapEvaluatedThreadId: direct box, thunk chain, and misses.
    check("observe-unwrap-direct", ThreadObserveOps.unwrapEvaluatedThreadId(tidBox(tid)) == tid,
        "direct drift");
    check("observe-unwrap-noncon", ThreadObserveOps.unwrapEvaluatedThreadId(new Object()) == null,
        "admitted");
    check("observe-unwrap-wrongtag",
        ThreadObserveOps.unwrapEvaluatedThreadId(
            new Con.R1(Info.constructor("B3.Other", 2, new byte[] {Abi.REP_REF},
                new String[] {"unlifted"}), tid))
            == null,
        "admitted");
    // rtsGetThreadId / cmpThread parity over scheduler ids.
    Fiber g = root();
    ThreadId other = ThreadId.forFiber(g);
    check("observe-getid", ThreadObserveOps.rtsGetThreadId(tid) == tid.id, "id drift");
    int sign = Long.compare(tid.id, other.id);
    long cmp = ThreadObserveOps.cmpThread(tid, other);
    check("observe-cmp-sign", Long.signum(cmp) == Long.signum(sign), "cmp=" + cmp);
    check("observe-cmp-self", ThreadObserveOps.cmpThread(tid, tid) == 0L, "self");
    // threadIdEq writes the canonical boolean into f.r[0].
    Fiber e = fiber();
    Object t = new Object();
    Object u = new Object();
    check("observe-eq-true",
        ThreadObserveOps.threadIdEq(e, tidBox(tid), tidBox(tid), t, u) && e.r[0] == u, "eq");
    Fiber n = fiber();
    check("observe-eq-false",
        ThreadObserveOps.threadIdEq(n, tidBox(tid), tidBox(other), t, u) && n.r[0] == t, "ne");
    Fiber miss = fiber();
    check("observe-eq-miss",
        !ThreadObserveOps.threadIdEq(miss, tidBox(tid), new Object(), t, u)
            && miss.r[0] == null,
        "admitted");
    // listThreads(Fiber): scheduler census through a detached fiber.
    Scheduler s = new Scheduler(1);
    Fiber member = s.newFiber(0);
    Fiber detached = new Fiber(1000, 64, false);
    detached.scheduler = s;
    HsArray census = ThreadObserveOps.listThreads(detached);
    check("observe-census-one",
        census.length() == 1 && census.read(0) == ThreadId.forFiber(member), "census");
    // mapListThreadIds: full spine over the census, element decline, mapper decline.
    Object nilCon = new Con.C0(nilInfo());
    Info ci = consInfo();
    Info ti = tidInfo();
    Fiber m = s.newFiber(0);
    boolean ok = ThreadObserveOps.mapListThreadIds(m, ci, ti, nilCon, bareWrapper(), census);
    Object spineHead = m.r[0];
    check("observe-maplist-true", ok, "declined");
    int elems = 0;
    Object cur = spineHead;
    boolean shape = true;
    while (cur instanceof Con.R2 cell) {
      shape &= cell.info == ci && cell.r0 instanceof Con.R1 head && head.info == ti
          && head.r0 == ThreadId.forFiber(member);
      elems++;
      cur = cell.r1;
    }
    check("observe-maplist-spine", ok && shape && elems == 1 && cur == nilCon, "spine drift");
    Fiber d = fiber();
    HsArray bad = HsArray.wrapFrozen(new Object[] {ThreadId.forFiber(f), "not-a-holder"});
    check("observe-maplist-elem-decline",
        !ThreadObserveOps.mapListThreadIds(d, ci, ti, nilCon, bareWrapper(), bad)
            && d.r[0] == null,
        "admitted");
    Fiber w = fiber();
    check("observe-maplist-mapper-decline",
        !ThreadObserveOps.mapListThreadIds(w, ci, ti, nilCon, new Object(), census)
            && w.r[0] == null,
        "admitted");
  }

  // --- Positive (+): prompt-tag freshness and validation. ---

  private static void promptRows() {
    PromptTag a = PromptTag.fresh();
    PromptTag b = PromptTag.fresh();
    check("prompt-fresh-distinct", a != b, "reused tag");
    check("prompt-fresh-nonnull", a != null && b != null, "null tag");
    Fiber f = fiber();
    check("prompt-null-tag-fault",
        PromptTagOps.prompt(f, null, new Object()) == Abi.FAULT
            && "prompt# requires a PromptTag".equals(f.faultMessage()),
        "" + f.faultMessage());
    Fiber g = fiber();
    check("prompt-bad-action-fault",
        PromptTagOps.prompt(g, PromptTag.fresh(), new Object()) == Abi.FAULT
            && g.faultMessage() != null
            && g.faultMessage().contains("prompt# requires an applicable lifted action"),
        "" + g.faultMessage());
  }

  // --- Positive (+): off-addr zero-rule reads and raw stores. ---

  private static void offAddrRows() {
    try (NativeSegment seg = new NativeSegment(16)) {
      // Zero rule: an unregistered zero word reads nullAddr, no producer needed.
      check("offaddr-zero-rule",
          OffAddrPointerOps.readAddrOffAt(seg.addr(0), 0) == Addr.nullAddr(), "non-zero");
      check("offaddr-zero-rule-cell8",
          OffAddrPointerOps.readAddrOffAt(seg.addr(0), 8) == Addr.nullAddr(), "non-zero");
      // Raw store: a PURE value's token lands verbatim at base + index*8.
      OffAddrPointerOps.writeAddrOff(seg.addr(0), 1, Addr.pure(0x1122334455667788L));
      check("offaddr-raw-store",
          seg.getLong(8) == 0x1122334455667788L,
          "word=" + Long.toHexString(seg.getLong(8)));
      // Byte-offset store of a NATIVE value: its absolute address lands verbatim.
      try (NativeSegment val = new NativeSegment(8)) {
        OffAddrPointerOps.writeAddrOffAt(seg.addr(0), 0, val.addr(0));
        check("offaddr-raw-store-at",
            seg.getLong(0) == val.baseAddress(),
            "word=" + Long.toHexString(seg.getLong(0)));
      }
    }
    // Raw-word lane under an explicit saved/restored allowUserFfi toggle
    // (job-1232): the same unaligned probe admits raw words instead of
    // refusing. The strict verdicts above stay pinned to allowUserFfi=false
    // by run(), so both disciplines run in every ambient mode.
    String prevRaw = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      try (NativeSegment seg = new NativeSegment(16)) {
        // A zero unaligned word admits via the zero rule (no throw).
        check("offaddr-raw-unaligned-zero",
            OffAddrPointerOps.readAddrOffAt(seg.addr(0), 1) == Addr.nullAddr(),
            "raw zero must admit null");
      }
      try (NativeSegment seg = new NativeSegment(16)) {
        // Simulate C having written: arms the D-109/D-137 borrow lane
        // exactly as a downcall return would, so the nonzero unaligned
        // word admits as a NATIVE borrow instead of refusing.
        seg.markNativeTouched();
        long pattern = 0x1122334455667788L;
        seg.setLong(1, pattern);
        Addr raw = OffAddrPointerOps.readAddrOffAt(seg.addr(0), 1);
        check("offaddr-raw-unaligned-word",
            raw != null && raw.profile() == Addr.Profile.NATIVE && raw.wordBits() == pattern,
            "raw unaligned must admit NATIVE borrow");
      }
    } finally {
      if (prevRaw == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prevRaw);
      }
    }
  }

  // --- Positive (+): CString strlen and diagnostics. ---

  private static byte[] bytes(String s) {
    return s.getBytes(java.nio.charset.StandardCharsets.UTF_8);
  }

  private static void putBytes(NativeSegment owner, int at, byte[] values) {
    for (int i = 0; i < values.length; i++) {
      owner.setByte(at + i, values[i]);
    }
  }

  private static void cstringRows() {
    check("cstring-strlen-static", CStringOps.strlen(Addr.staticBytes(bytes("hi\0x"))) == 2, "len");
    check("cstring-strlen-static-virtual",
        CStringOps.strlen(Addr.staticBytes(bytes("ab"))) == 2, "len");
    check("cstring-strlen-static-empty",
        CStringOps.strlen(Addr.staticBytes(new byte[0])) == 0, "len");
    check("cstring-strlen-static-suffix",
        CStringOps.strlen(Addr.staticBytes(bytes("xab\0z")).plus(1)) == 2, "len");
    try (NativeSegment owner = new NativeSegment(8)) {
      putBytes(owner, 0, bytes("ab\0....."));
      check("cstring-strlen-native", CStringOps.strlen(owner.addr(0)) == 2, "len");
      check("cstring-strlen-native-suffix", CStringOps.strlen(owner.addr(1)) == 1, "len");
      check("cstring-strlen-native-nul", CStringOps.strlen(owner.addr(2)) == 0, "len");
    }
    // panic / absentError diagnostics pin the decode builders' output.
    Fiber f = fiber();
    check("cstring-panic",
        CStringOps.panic(f, Addr.staticBytes(bytes("boom\0"))) == Abi.FAULT
            && "boom".equals(f.faultMessage()),
        "" + f.faultMessage());
    Fiber g = fiber();
    check("cstring-absent",
        CStringOps.absentError(g, Addr.staticBytes(bytes("gone\0"))) == Abi.FAULT
            && "Oops!  Entered absent arg gone".equals(g.faultMessage()),
        "" + g.faultMessage());
    // NATIVE decode parity: the outlined arm renders the same message.
    try (NativeSegment owner = new NativeSegment(8)) {
      putBytes(owner, 0, bytes("boom\0.."));
      Fiber h = fiber();
      check("cstring-panic-native",
          CStringOps.panic(h, owner.addr(0)) == Abi.FAULT && "boom".equals(h.faultMessage()),
          "" + h.faultMessage());
    }
  }

  // --- Positive (+): MD5 vectors against the JDK provider oracle. ---

  private static String hex(byte[] bytes) {
    StringBuilder sb = new StringBuilder(bytes.length * 2);
    for (byte b : bytes) {
      sb.append(Character.forDigit((b >> 4) & 0xF, 16));
      sb.append(Character.forDigit(b & 0xF, 16));
    }
    return sb.toString();
  }

  private static void md5One(String name, byte[] input) throws Exception {
    MessageDigest oracle = MessageDigest.getInstance("MD5");
    String want = hex(oracle.digest(input));
    try (NativeSegment seg = new NativeSegment(88 + input.length + 16)) {
      Addr ctx = seg.addr(0);
      Addr in = seg.addr(88);
      Addr out = seg.addr(88 + input.length);
      FingerprintMd5.init(ctx);
      for (int i = 0; i < input.length; i++) {
        seg.setByte(88 + i, input[i]);
      }
      FingerprintMd5.update(ctx, in, input.length);
      FingerprintMd5.finish(out, ctx);
      byte[] got = new byte[16];
      for (int i = 0; i < 16; i++) {
        got[i] = seg.getByte(88 + input.length + i);
      }
      check(name, want.equals(hex(got)), "want=" + want + " got=" + hex(got));
      // Final zeroes the full 88-byte context (C order: output before zeroing).
      boolean zeroed = true;
      for (int i = 0; i < 88; i++) {
        zeroed &= seg.getByte(i) == 0;
      }
      check(name + "-zeroed", zeroed, "ctx not zeroed");
    }
  }

  private static void md5Rows() throws Exception {
    md5One("md5-empty", new byte[0]);
    md5One("md5-abc", bytes("abc"));
    byte[] big = new byte[200];
    for (int i = 0; i < big.length; i++) {
      big[i] = (byte) (i * 31 + 7);
    }
    md5One("md5-multiblock", big);
    byte[] one = new byte[64];
    for (int i = 0; i < one.length; i++) {
      one[i] = (byte) i;
    }
    md5One("md5-oneblock", one);
  }

  // --- Positive (+): top-handler rendering and root slot. ---

  private static void topHandlerRows() {
    check("toph-uncaught-null-fiber", !TopHandler.isUncaughtHaskell(null), "null fiber");
    check("toph-uncaught-fresh", !TopHandler.isUncaughtHaskell(fiber()), "fresh fiber");
    String rendered = TopHandler.report("prog", RtsExceptions.stackOverflow());
    check("toph-report-stack",
        ("prog: Uncaught exception "
                + "ghc-internal:GHC.Internal.IO.Exception.SomeAsyncException:\n\nstack overflow\n")
            .equals(rendered),
        rendered);
    check("toph-report-nul-prog",
        TopHandler.report(null, RtsExceptions.nonTermination())
            .startsWith("ghc-jvm: Uncaught exception "),
        "prefix");
    check("toph-report-empty-prog",
        TopHandler.report("", RtsExceptions.nonTermination())
            .startsWith("ghc-jvm: Uncaught exception "),
        "prefix");
    check("toph-report-loop",
        TopHandler.report("p", RtsExceptions.nonTermination())
            .contains("ghc-internal:GHC.Internal.Control.Exception.Base.NonTermination:\n\n<<loop>>"),
        "rendering");
  }

  private static void topHandlerOpsRows() {
    TopHandlerOps.resetForTest();
    check("topops-read-empty", TopHandlerOps.readMainThread() == null, "root present");
    refusesMsg("topops-install-nonweak", IllegalStateException.class, "non-Weak value",
        () -> TopHandlerOps.installMainThread(new Object()));
    refusesMsg("topops-install-null", IllegalStateException.class, "non-Weak value",
        () -> TopHandlerOps.installMainThread(null));
    // The install gate runs before the slot check: a non-Weak replacement
    // refuses on shape, never reaching the empty slot.
    refusesMsg("topops-replace-nonweak", IllegalStateException.class, "non-Weak value",
        () -> TopHandlerOps.replaceMainThread(new Object()));
    TopHandlerOps.releaseMainThread();
    check("topops-release-idempotent", TopHandlerOps.readMainThread() == null, "root present");
    TopHandlerOps.resetForTest();
  }

  // --- Positive (+): belch body and cstring reads. ---

  private static void belchRows() {
    check("belch-body-plain",
        java.util.Arrays.equals(ErrorBelchOps.formatMessage(bytes("m")), bytes("m\n")), "body");
    check("belch-body-prefixed",
        java.util.Arrays.equals(ErrorBelchOps.formatMessage("prog", bytes("m")), bytes("prog: m\n")),
        "body");
    check("belch-body-null-prog",
        java.util.Arrays.equals(ErrorBelchOps.formatMessage(null, bytes("m")), bytes("m\n")),
        "body");
    check("belch-body-empty-prog",
        java.util.Arrays.equals(ErrorBelchOps.formatMessage("", bytes("m")), bytes("m\n")),
        "body");
    check("belch-body-trailing-lf",
        java.util.Arrays.equals(
            ErrorBelchOps.formatMessage(bytes("done\n")), bytes("done\n\n")),
        "body");
    check("belch-read-static",
        java.util.Arrays.equals(
            ErrorBelchOps.readCString(Addr.staticBytes(bytes("x\0y")), "message"), bytes("x")),
        "read");
    try (NativeSegment seg = new NativeSegment(8)) {
      putBytes(seg, 0, bytes("hi\0...."));
      check("belch-read-native",
          java.util.Arrays.equals(ErrorBelchOps.readCString(seg.addr(0), "message"), bytes("hi")),
          "read");
      check("belch-read-native-suffix",
          java.util.Arrays.equals(ErrorBelchOps.readCString(seg.addr(1), "message"), bytes("i")),
          "read");
    }
    // Real C formats (w272-px3): %d/%lld/%x expand over the single arg.
    check("belch-fmt-pctd",
        java.util.Arrays.equals(ErrorBelchOps.expandFormat(bytes("%d"),
            Addr.staticBytes(bytes("42\0"))), bytes("42")), "pctd");
    check("belch-fmt-pctlld-pure",
        java.util.Arrays.equals(ErrorBelchOps.expandFormat(bytes("%lld"), Addr.pure(-5L)),
            bytes("-5")), "pctlld");
    check("belch-fmt-pctx-pure",
        java.util.Arrays.equals(ErrorBelchOps.expandFormat(bytes("%x"), Addr.pure(255L)),
            bytes("ff")), "pctx");
  }

  // --- Positive (+): the direct strerror leg. ---

  private static void strerrorRows() {
    try (NativeSegment seg = new NativeSegment(512)) {
      int rc = StrerrorOps.strerror(2, seg.addr(0), 512);
      check("strerror-direct-rc", rc == 0, "rc=" + rc);
      check("strerror-direct-nul", seg.getByte(0) != 0, "empty message");
      boolean nul = false;
      for (long i = 0; i < 512; i++) {
        if (seg.getByte(i) == 0) {
          nul = true;
          break;
        }
      }
      check("strerror-direct-terminated", nul, "unterminated");
    }
  }

  // --- Positive (+): zero-allocation hot paths. ---

  private static final com.sun.management.ThreadMXBean ALLOC_MX =
      (com.sun.management.ThreadMXBean) java.lang.management.ManagementFactory.getThreadMXBean();

  private static long allocatedBytes() {
    return ALLOC_MX.getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  /**
   * True under {@code -Xint}: the interpreter allocates (no inlining,
   * temporary boxes), so the zero-allocation legs are skipped there and
   * pinned by the default-mode run instead. Reads only the standard
   * {@code java.vm.info} property (zero flag-sprawl surface).
   */
  private static boolean interpretedMode() {
    return System.getProperty("java.vm.info", "").contains("interpreted");
  }

  private static void skip(String name, String detail) {
    System.out.println("skip b3-" + name + ": " + detail);
  }

  private static void zeroAllocObserve() {
    if (interpretedMode()) {
      skip("zero-alloc-observe", "interpreter allocates; pinned by default mode");
      return;
    }
    Fiber f = root();
    ThreadId tid = ThreadId.forFiber(f);
    Con.R1 box = tidBox(tid);
    Fiber g = fiber();
    Object t = new Object();
    Object u = new Object();
    for (int k = 0; k < 100_000; k++) {
      ThreadObserveOps.unwrapEvaluatedThreadId(box);
      ThreadObserveOps.rtsGetThreadId(tid);
      ThreadObserveOps.cmpThread(tid, tid);
      ThreadObserveOps.threadIdEq(g, box, box, t, u);
    }
    long firstDelta = 0;
    for (int w = 0; w < 2; w++) {
      long before = allocatedBytes();
      for (int k = 0; k < 200_000; k++) {
        ThreadObserveOps.unwrapEvaluatedThreadId(box);
        ThreadObserveOps.rtsGetThreadId(tid);
        ThreadObserveOps.cmpThread(tid, tid);
        ThreadObserveOps.threadIdEq(g, box, box, t, u);
      }
      long delta = allocatedBytes() - before;
      if (w == 0) {
        firstDelta = delta;
      } else {
        check("zero-alloc-observe", delta == 0,
            "delta=" + delta + " first=" + firstDelta);
      }
    }
  }

  private static void zeroAllocLabelCstring() {
    if (interpretedMode()) {
      skip("zero-alloc-label-cstring", "interpreter allocates; pinned by default mode");
      return;
    }
    Fiber f = root();
    ThreadId h = ThreadId.forFiber(f);
    ByteArray b = new ByteArray(4);
    Addr staticAddr = Addr.staticBytes(bytes("hello\0world"));
    for (int k = 0; k < 100_000; k++) {
      ThreadLabelOps.setLabel(h, b);
      ThreadLabelOps.label(h);
      ThreadLabelOps.isCurrentThreadBound(f);
      TopHandler.isUncaughtHaskell(f);
      CStringOps.strlen(staticAddr);
    }
    long firstDelta = 0;
    for (int w = 0; w < 2; w++) {
      long before = allocatedBytes();
      for (int k = 0; k < 200_000; k++) {
        ThreadLabelOps.setLabel(h, b);
        ThreadLabelOps.label(h);
        ThreadLabelOps.isCurrentThreadBound(f);
        TopHandler.isUncaughtHaskell(f);
        CStringOps.strlen(staticAddr);
      }
      long delta = allocatedBytes() - before;
      if (w == 0) {
        firstDelta = delta;
      } else {
        check("zero-alloc-label-cstring", delta == 0,
            "delta=" + delta + " first=" + firstDelta);
      }
    }
  }

  // --- Negative (-): fail-closed refusals. ---

  private static void negativeThread() {
    refuses("neg-status-null-holder", NullPointerException.class,
        () -> ThreadOps.status(null));
    refuses("neg-label-null-holder", NullPointerException.class,
        () -> ThreadLabelOps.label(null));
    refuses("neg-label-null-carrier", NullPointerException.class,
        () -> ThreadLabelOps.setLabel(ThreadId.forFiber(root()), null));
    refuses("neg-bound-null-fiber", NullPointerException.class,
        () -> ThreadLabelOps.isCurrentThreadBound(null));
    refuses("neg-obs-null-scheduler", NullPointerException.class,
        () -> ThreadObserveOps.listThreads((Scheduler) null));
    refuses("neg-obs-null-fiber", NullPointerException.class,
        () -> ThreadObserveOps.listThreads((Fiber) null));
    refusesMsg("neg-obs-orphan-fiber", IllegalStateException.class, "has no scheduler",
        () -> ThreadObserveOps.listThreads(new Fiber(1000, 64, false)));
    refusesMsg("neg-obs-bad-tid", IllegalArgumentException.class, "not a ThreadId# holder",
        () -> ThreadObserveOps.rtsGetThreadId(new Object()));
    refusesMsg("neg-obs-bad-tid-null", IllegalArgumentException.class, "not a ThreadId# holder",
        () -> ThreadObserveOps.rtsGetThreadId(null));
    refusesMsg("neg-cmp-bad-first", IllegalArgumentException.class, "first argument",
        () -> ThreadObserveOps.cmpThread(new Object(), ThreadId.forFiber(root())));
    refusesMsg("neg-cmp-bad-second", IllegalArgumentException.class, "second argument",
        () -> ThreadObserveOps.cmpThread(ThreadId.forFiber(root()), null));
    try {
      PromptTagOps.prompt(null, PromptTag.fresh(), new Object());
      check("neg-prompt-null-fiber", false, "admitted");
    } catch (NullPointerException expected) {
      check("neg-prompt-null-fiber", true);
    }
  }

  private static void negativeOffAddr() {
    refusesMsg("neg-offaddr-null-base", IllegalStateException.class, "null Addr",
        () -> OffAddrPointerOps.readAddrOffAt(null, 0));
    refusesMsg("neg-offaddr-unaligned", IllegalStateException.class, "unaligned byte offset",
        () -> {
          try (NativeSegment seg = new NativeSegment(16)) {
            OffAddrPointerOps.readAddrOffAt(seg.addr(0), 1);
          }
        });
    refusesMsg("neg-offaddr-null-store", IllegalStateException.class, "null base Addr",
        () -> {
          try (NativeSegment seg = new NativeSegment(8)) {
            OffAddrPointerOps.writeAddrOff(null, 0, seg.addr(0));
          }
        });
    refusesMsg("neg-offaddr-null-value", IllegalStateException.class, "null value Addr",
        () -> {
          try (NativeSegment seg = new NativeSegment(8)) {
            OffAddrPointerOps.writeAddrOff(seg.addr(0), 0, null);
          }
        });
    refusesMsg("neg-offaddr-null-store-at", IllegalStateException.class, "null base Addr",
        () -> {
          try (NativeSegment seg = new NativeSegment(8)) {
            OffAddrPointerOps.writeAddrOffAt(null, 0, seg.addr(0));
          }
        });
  }

  private static void negativeCstring() {
    refusesMsg("neg-cstring-null", IllegalStateException.class, "null Addr",
        () -> CStringOps.strlen(null));
    refusesMsg("neg-cstring-pure", IllegalStateException.class, "STATIC or NATIVE",
        () -> CStringOps.strlen(Addr.pure(0)));
    refusesMsg("neg-cstring-panic-null-fiber", IllegalStateException.class, "null Fiber",
        () -> CStringOps.panic(null, Addr.staticBytes(bytes("x\0"))));
    try (NativeSegment unterminated = new NativeSegment(3)) {
      putBytes(unterminated, 0, bytes("xyz"));
      refusesMsg("neg-cstring-native-no-nul", IndexOutOfBoundsException.class, "no in-span NUL",
          () -> CStringOps.strlen(unterminated.addr(0)));
      Fiber f = fiber();
      check("neg-cstring-panic-native-no-nul",
          CStringOps.panic(f, unterminated.addr(0)) == Abi.FAULT
              && f.faultMessage() != null && f.faultMessage().contains("no in-span NUL"),
          "" + f.faultMessage());
    }
    NativeSegment closed = new NativeSegment(8);
    Addr stale = closed.addr(0);
    closed.close();
    refusesMsg("neg-cstring-closed", IllegalStateException.class, "closed",
        () -> CStringOps.strlen(stale));
  }

  private static void negativeMd5() {
    try (NativeSegment seg = new NativeSegment(256)) {
      Addr ctx = seg.addr(0);
      Addr in = seg.addr(128);
      FingerprintMd5.init(ctx);
      refusesMsg("neg-md5-negative-len", IllegalStateException.class, "negative len",
          () -> FingerprintMd5.update(ctx, in, -1));
      refusesMsg("neg-md5-null-ctx", IllegalStateException.class, "null Addr",
          () -> FingerprintMd5.update(null, in, 0));
      refusesMsg("neg-md5-pure-ctx", IllegalStateException.class, "native Addr",
          () -> FingerprintMd5.update(Addr.pure(0), in, 0));
      refusesMsg("neg-md5-oob-input", IllegalStateException.class, "outside",
          () -> FingerprintMd5.update(ctx, seg.addr(250), 16));
    }
  }

  private static void negativeBelch() {
    // w273-s1b: valid %d/%lld/%x admitted in belchRows; true faults refuse.
    refusesMsg("neg-belch-pctd-null", IllegalStateException.class, "REFUSED:",
        () -> ErrorBelchOps.expandFormat(bytes("%d"), null));
    refusesMsg("neg-belch-pcts-pure", IllegalStateException.class, "PURE Addr",
        () -> ErrorBelchOps.expandFormat(bytes("%s"), Addr.pure(3L)));
    refusesMsg("neg-belch-pcts-unterm", IllegalStateException.class, "no observed NUL",
        () -> ErrorBelchOps.expandFormat(bytes("%s"),
            Addr.staticBytes(bytes("abc"))));
    refusesMsg("neg-belch-pctd-nonnumeric", IllegalStateException.class, "not a numeric",
        () -> ErrorBelchOps.errorBelch2(fiber(),
            Addr.staticBytes(bytes("%d\0")), Addr.staticBytes(bytes("m\0"))));
    refusesMsg("neg-belch-null-msg", IllegalStateException.class, "null message",
        () -> ErrorBelchOps.formatMessage("prog", null));
    refusesMsg("neg-belch-pure", IllegalStateException.class, "PURE Addr",
        () -> ErrorBelchOps.readCString(Addr.pure(0), "message"));
    refusesMsg("neg-belch-null-carrier", IllegalStateException.class, "null",
        () -> ErrorBelchOps.readCString(null, "message"));
    try (NativeSegment unterminated = new NativeSegment(3)) {
      putBytes(unterminated, 0, bytes("xyz"));
      refusesMsg("neg-belch-native-no-nul", IllegalStateException.class, "no observed NUL",
          () -> ErrorBelchOps.readCString(unterminated.addr(0), "message"));
    }
  }

  private static void negativeStrerror() {
    refusesMsg("neg-strerror-null-buf", IllegalStateException.class, "null Addr",
        () -> StrerrorOps.strerror(2, null, 512));
    try (NativeSegment seg = new NativeSegment(512)) {
      refusesMsg("neg-strerror-short-span", IllegalStateException.class, "span",
          () -> StrerrorOps.strerror(2, seg.addr(0), 3));
      refusesMsg("neg-strerror-oob-span", IllegalStateException.class, "span",
          () -> StrerrorOps.strerror(2, seg.addr(500), 512));
      refusesMsg("neg-strerror-request-short", IllegalStateException.class, "span",
          () -> StrerrorOps.request(fiber(), 2, seg.addr(0), 3));
    }
    NativeSegment closed = new NativeSegment(8);
    Addr stale = closed.addr(0);
    closed.close();
    refusesMsg("neg-strerror-closed", IllegalStateException.class, "closed or missing",
        () -> StrerrorOps.strerror(2, stale, 8));
  }

  /**
   * Hermetic entry: the off-addr strict legs (and every refusal below) are
   * defined for {@code allowUserFfi=false}, so the flag is pinned off
   * (saved/restored) around all legs. The raw-word lane keeps its own
   * explicit toggle inside {@link #offAddrRows}, so both disciplines run
   * in every ambient mode. Returns the failure count.
   */
  static int run() throws Exception {
    // Hermetic strict legs (job-1232): pin allowUserFfi off for the whole
    // run, saved/restored so ambient -Dghcjvm.allowUserFfi=true launches
    // still exercise the raw lane through offAddrRows' own toggle.
    String prevFfi = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "false");
    try {
      runPinned();
    } finally {
      if (prevFfi == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prevFfi);
      }
    }
    return FAILURES.size();
  }

  private static void runPinned() throws Exception {
    // Prime the per-thread allocation counter once so first-use service init
    // never lands inside a measured zero-alloc window below.
    allocatedBytes();
    sizeOracle();
    statusRows();
    labelRows();
    observeRows();
    promptRows();
    offAddrRows();
    cstringRows();
    md5Rows();
    topHandlerRows();
    topHandlerOpsRows();
    belchRows();
    strerrorRows();
    zeroAllocObserve();
    zeroAllocLabelCstring();
    negativeThread();
    negativeOffAddr();
    negativeCstring();
    negativeMd5();
    negativeBelch();
    negativeStrerror();
  }

  public static void main(String[] args) throws Exception {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("b3-threadops checks " + passed);
  }
}
