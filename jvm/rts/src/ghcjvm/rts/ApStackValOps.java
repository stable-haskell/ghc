// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;

/**
 * Partial {@code getApStackVal#} (Goal 0028 apstack-val slice).
 *
 * <p>Pinned shape ({@code primops.txt.pp}: {@code a -> Int# -> (# Int#, b #)},
 * {@code out_of_line}, no {@code State#}): one lev-polymorphic reference
 * operand plus one {@code Int#} offset, one {@code Int#} flag plus one lifted
 * value. The entry is {@link #get}: {@link Abi#RETURN} delivers the flag in
 * {@code f.w[0]} and the value in {@code f.r[0]}; {@link Abi#FAULT} carries a
 * {@code REFUSED} diagnostic naming the primop.
 *
 * <p>ARM 1 — miss (pinned-exact): a non-{@link ApStack} input yields {@code
 * (0, input)}. The input closure is echoed identically in the value slot and
 * the offset is never read. The header check is exactly {@code instanceof
 * ApStack} — the whole check, the only check: the arm never enters, forces,
 * or chases the input (no state read, not even a {@link Thunk} state probe;
 * native {@code PrimOps.cmm} miss arm, {@code par#} non-forcing precedent).
 * In particular a {@link Thunk} in {@link Thunk#INDIRECTION} over an {@link
 * ApStack} still echoes {@code (0, thunk)}: its header is THUNK, not
 * AP_STACK. Observing through the indirection is owed debugger work, not a
 * silent chase here.
 *
 * <p>ARM 1b — entered miss (pinned-exact): an ENTERED {@link ApStack} yields
 * {@code (0, ap)} identically, the offset never read. Native entry overwrites
 * the AP_STACK header with WHITEHOLE/BLACKHOLE (pinned {@code Apply.cmm:
 * 690-698}), so the header check takes the miss arm and echoes the original
 * (pinned {@code PrimOps.cmm:2486-2490}). Observed through the volatile
 * single-publication seam {@link ApStack#isEntered}: entry publishes once
 * (second entry faults), and this read is the acquire side. No offset is
 * inspected, no frame is walked, nothing is forced.
 *
 * <p>ARM 2 — hit (target-defined, producer-backed only): a direct, UN-ENTERED
 * {@link ApStack} carrier yields {@code (1, value)} for in-mapping offsets
 * holding genuine lifted closures (below), and faults closed for everything
 * else. Native out-of-bounds is UB; ours refuses loudly, never {@code (0, .)}
 * and never a fabricated value.
 *
 * <p>FLAT INDEX SPACE (target-defined v1, pinned by {@code ApStackValCheck};
 * decided against the {@link StackDecodeItbl} word-offset discipline — direct
 * reuse was rejected because the carrier differs (a bottom-first {@code
 * List<FrameSnap>} of dual-lane snapshots, not a contiguous {@code Segment}
 * chunk) and the purpose differs (slot-granular value reads, not frame-start
 * itable resolution), so offsets and images never cross between the two; only
 * the {@code 1 + words + refs} run geometry and the top-first direction are
 * shared by deliberate analogy):
 *
 * <ul>
 *   <li>Frame order is TOP-FIRST over the bottom-first capture list:
 *       top-first frame {@code t} (0-based) is {@code frames.get(n-1-t)}.
 *       Index 0 is the top frame's header slot.
 *   <li>Each frame occupies one contiguous run: {@code 1} header slot, then
 *       the word lane in array order ({@code words[0]} first), then the ref
 *       lane in array order ({@code refs[0]} first). Run size {@code s(t) =
 *       1 + words.length + refs.length}; run {@code t} starts at the sum of
 *       the sizes of runs {@code 0..t-1}; the capture extent {@code E} is the
 *       sum of all run sizes (an empty capture has extent 0).
 *   <li>An index addresses one slot. Only a slot holding a genuine lifted
 *       Haskell closure yields {@code (1, ref)} — the stored reference
 *       itself, never a copy or a box: {@link Con} (CONSTR), {@link Thunk} in
 *       any state (the THUNK family; the read never forces, so blackholed and
 *       indirection thunks read as themselves), {@link Pap} (PAP), or an
 *       {@link Info} of kind {@link Abi#FUNCTION} with positive {@link
 *       Info#formalArity} (a saturated function value; production descriptors
 *       carry explicit arity per ADR 0018 R-6, and arity 0 means "entered,
 *       never a value" per R-7). Every other slot faults closed, writing
 *       nothing but the fault record — the fiber and the capture are
 *       untouched before the decision: the header slot ({@link Info} metadata
 *       never leaks as a value — geometric discrimination, slot 0 of each
 *       run), word-lane slots (a {@code long} never fabricates a reference),
 *       null ref slots (a dead register/slot has no lifted value),
 *       non-function or entered-only {@link Info} (constructor / thunk / pap
 *       / return-point / join-point / stop / blackhole / indirection metadata
 *       and entered-only function labels — this is what makes the {@code
 *       resumeSnap} receiver slot unmappable without any frame-identity
 *       special case), unlifted payload carriers ({@code Addr#}, vectors,
 *       {@code ByteArray#}, the {@code Array#} family, {@code MutVar#} /
 *       {@code MVar#} / {@code TVar#} / STM transaction, {@code Weak#}, {@code BCO#}, {@code
 *       ThreadId#}, {@code PromptTag#}, {@code Compact#}, {@code StablePtr#} —
 *       {@code resumeSnap} copies the whole REF bank, so these fault precisely
 *       instead of leaking out as lifted {@code b}), suspended {@link ApStack}
 *       payloads (captured suspensions are never resolved here), and anything
 *       unclassified (fail closed with the Java class named).
 *   <li>Negative offsets fault (negative needle); offsets at or past {@code
 *       E} fault (out-of-bounds needle with the extent). The mapping is
 *       bounded by construction: every run length comes from its snapshot's
 *       array lengths and the walk touches each frame once.
 * </ul>
 *
 * <p>Covered producers (the only provenance ARM 2 pins): {@link AsyncUnwind}
 * frames-above-update chunks, {@code StmCatchOps} restart chunks (including
 * the {@code R0Seed} and {@code <enter-updatee>} seeds, whose single ref
 * slots are ordinary mappable refs), and the {@link Fiber#resumeSnap} /
 * {@link Fiber#snapAndPop} snapshots they are built from. Hand-built captures
 * follow the same slot rules mechanically, but only real-producer captures
 * pin values. Broader debugger semantics (thunk-indirection chase, BRK_FUN
 * producers, a NOUPD analog, GHCi) stay owed.
 *
 * <p>Effects: a {@code RETURN} writes exactly {@code f.w[0]} and {@code
 * f.r[0]} — all other registers, both explicit stacks, the mask, {@code
 * next}, and the fault record are preserved, so the echo arm adds no
 * retention beyond the mandated result slots. A {@code FAULT} writes nothing
 * except the fault record. The read never enters, forces, or mutates the
 * capture: the entered check is a volatile acquire of single-publication
 * entry state, and the slot walk touches only the immutable capture list. A
 * null fiber or a null closure is a host bug and throws {@link
 * NullPointerException} naming the primop (a null is never echoed as a lifted
 * value).
 */
public final class ApStackValOps {
  private ApStackValOps() {}

  /**
   * {@code getApStackVal#} over one heap value and one flat word offset.
   *
   * @param f the running fiber; non-null
   * @param closure the value to inspect; a direct un-entered {@link ApStack}
   *     reads the flat slot space, anything else (including an entered
   *     capture) echoes with flag 0
   * @param offset the flat slot index; read only on the un-entered {@link
   *     ApStack} arm
   * @return {@link Abi#RETURN} with the flag in {@code f.w[0]} and the value
   *     in {@code f.r[0]}, or {@link Abi#FAULT} with a {@code REFUSED}
   *     diagnostic (un-entered ApStack arm only)
   * @throws NullPointerException when {@code f} or {@code closure} is null
   */
  public static int get(Fiber f, Object closure, long offset) {
    if (f == null) {
      throw new NullPointerException("getApStackVal# fiber");
    }
    if (closure == null) {
      throw new NullPointerException("getApStackVal# closure");
    }
    if (!(closure instanceof ApStack ap)) {
      f.w[0] = 0;
      f.r[0] = closure;
      return Abi.RETURN;
    }
    if (ap.isEntered()) {
      // Pinned native header semantics (Apply.cmm:690-698 entry whiteholes /
      // blackholes the AP_STACK header; PrimOps.cmm:2486-2490 miss arm): a
      // post-entry query misses and echoes the original. The volatile read
      // is the acquire side of the single entry publication; the offset is
      // never inspected.
      f.w[0] = 0;
      f.r[0] = closure;
      return Abi.RETURN;
    }
    if (offset < 0) {
      return faultNegative(f, offset);
    }
    List<ApStack.FrameSnap> frames = ap.frames();
    long cursor = 0;
    // Tight top-first walk (w290): the capture list is bottom-first, so
    // top-first frame order is a plain descending index -- no per-frame
    // (n-1-t) arithmetic and no iterator allocation. frames() is the
    // immutable List.copyOf snapshot, so indexed access stays O(1).
    int i = frames.size();
    while (i > 0) {
      ApStack.FrameSnap snap = frames.get(--i);
      long run = 1L + snap.words.length + snap.refs.length;
      if (offset < cursor + run) {
        return probeFrame(f, snap, offset - cursor, offset);
      }
      cursor += run;
    }
    return faultOutOfBounds(f, offset, cursor);
  }

  /**
   * Per-frame slot dispatch (B3 inline-budget outlining): the single
   * in-mapping frame's slot discrimination lives here so {@link #get} stays
   * a small guards-plus-walk entry; C2 inlines this single-call-site helper
   * on the hot path. Hit arms store flag/value directly; every refusal
   * delegates to the cold fault builders below with no string allocation
   * on the walk.
   */
  private static int probeFrame(Fiber f, ApStack.FrameSnap snap, long slot, long offset) {
    // B3 + w290: the frame/offset rendering is cold-only (built inside
    // the fault helpers below); the hot dispatch keeps no string
    // allocation and does not even load snap.info.name on a hit. The
    // word-lane length is loaded once into a local instead of re-read
    // through the array header on every comparison.
    int wordLen = snap.words.length;
    if (slot == 0) {
      return faultHeaderSlot(f, offset, snap);
    }
    if (slot <= wordLen) {
      return faultWordLane(f, offset, snap);
    }
    Object value = snap.refs[(int) (slot - 1 - wordLen)];
    if (value == null) {
      return faultNullRef(f, offset, snap);
    }
    if (value instanceof Info info) {
      if (info.kind == Abi.FUNCTION && info.formalArity > 0) {
        f.w[0] = 1;
        f.r[0] = value;
        return Abi.RETURN;
      }
      if (info.kind == Abi.FUNCTION) {
        return faultEnteredFunction(f, offset, snap);
      }
      return faultInfoKind(f, offset, snap, info.kind);
    }
    if (value instanceof Con || value instanceof Thunk || value instanceof Pap) {
      f.w[0] = 1;
      f.r[0] = value;
      return Abi.RETURN;
    }
    if (value instanceof ApStack) {
      return faultSuspended(f, offset, snap);
    }
    String carrier = unliftedKind(value);
    if (carrier != null) {
      return faultUnlifted(f, offset, snap, carrier);
    }
    return faultUnclassified(f, offset, snap, value.getClass().getName());
  }

  /**
   * Cold fault builders (B3 inline-budget outlining): every refusal string
   * lives here, never on the hot walk above, so {@link #get}/{@link
   * #probeFrame} carry zero string concatenation. Each message is a single
   * {@code +} expression (one invokedynamic-sized allocation) instead of a
   * {@code .concat} chain that materialized an intermediate String per
   * link; messages are byte-identical to the former concat chains.
   */
  private static int faultNegative(Fiber f, long offset) {
    return f.fault(
        "REFUSED: getApStackVal# offset " + offset
            + " is negative (flat index space starts at 0)");
  }

  private static int faultHeaderSlot(Fiber f, long offset, ApStack.FrameSnap snap) {
    return f.fault(
        "REFUSED: getApStackVal# header slot offset " + offset
            + " in frame " + snap.info.name
            + " (Info metadata never leaks as a value)");
  }

  private static int faultWordLane(Fiber f, long offset, ApStack.FrameSnap snap) {
    return f.fault(
        "REFUSED: getApStackVal# word-lane slot offset " + offset
            + " in frame " + snap.info.name
            + " (longs never fabricate references)");
  }

  private static int faultNullRef(Fiber f, long offset, ApStack.FrameSnap snap) {
    return f.fault(
        "REFUSED: getApStackVal# null ref slot offset " + offset
            + " in frame " + snap.info.name
            + " (dead register/slot has no lifted value)");
  }

  private static int faultEnteredFunction(Fiber f, long offset, ApStack.FrameSnap snap) {
    return f.fault(
        "REFUSED: getApStackVal# Info ref slot offset " + offset
            + " in frame " + snap.info.name
            + " (entered-only function label never leaks as a value)");
  }

  private static int faultInfoKind(Fiber f, long offset, ApStack.FrameSnap snap, int kind) {
    return f.fault(
        "REFUSED: getApStackVal# Info ref slot offset " + offset
            + " in frame " + snap.info.name
            + " (" + infoKindName(kind)
            + " metadata never leaks as a value)");
  }

  private static int faultSuspended(Fiber f, long offset, ApStack.FrameSnap snap) {
    return f.fault(
        "REFUSED: getApStackVal# suspended ApStack ref slot offset " + offset
            + " in frame " + snap.info.name
            + " (captured suspensions never read as values)");
  }

  private static int faultUnlifted(Fiber f, long offset, ApStack.FrameSnap snap, String carrier) {
    return f.fault(
        "REFUSED: getApStackVal# unlifted " + carrier
            + " ref slot offset " + offset
            + " in frame " + snap.info.name
            + " (unlifted payload carriers never read as lifted values)");
  }

  private static int faultUnclassified(Fiber f, long offset, ApStack.FrameSnap snap, String javaClass) {
    return f.fault(
        "REFUSED: getApStackVal# unclassified ref payload offset " + offset
            + " in frame " + snap.info.name
            + " (" + javaClass
            + " is not a lifted Haskell closure)");
  }

  private static int faultOutOfBounds(Fiber f, long offset, long extent) {
    return f.fault(
        "REFUSED: getApStackVal# offset " + offset
            + " out of bounds (capture extent " + extent
            + " slots)");
  }

  /** Diagnostic name for an {@link Info} kind that never reads as a value. */
  private static String infoKindName(int kind) {
    return switch (kind) {
      case Abi.FUNCTION -> "function";
      case Abi.RETURN_POINT -> "return-point";
      case Abi.JOIN -> "join-point";
      case Abi.CONSTRUCTOR -> "constructor";
      case Abi.STOP -> "stop-frame";
      case Abi.THUNK -> "thunk";
      case Abi.PAP -> "pap";
      case Abi.BLACKHOLE -> "blackhole";
      case Abi.INDIRECTION -> "indirection";
      default -> "kind-" + kind;
    };
  }

  /**
   * The Haskell kind of a known unlifted payload carrier, or null when the
   * value is not a classified carrier (the caller fails closed with the Java
   * class named). Every named kind has a retained probe in {@code
   * ApStackValCheck}; anything else — including future carriers — refuses via
   * the unclassified arm, never via a silent accept.
   */
  private static String unliftedKind(Object value) {
    // Single type-pattern dispatch (w290): one switch replaces the
    // former 13-deep instanceof ladder; the default arm stays fail-closed
    // (null -> the caller refuses as unclassified, naming the Java class),
    // so future carriers can never slip through as lifted values.
    return switch (value) {
      case Addr a -> "Addr#";
      case VecCarrier v -> "vector";
      case ByteArray b -> "ByteArray#";
      case HsArray h -> "Array#";
      case MutVar m -> "MutVar#";
      case MVar m -> "MVar#";
      case TVar t -> "TVar#";
      // W301: captured catchSTM#/catchRetry frames carry their parent
      // StmTxn in a ref slot (see StmCatchOps.restartOuter): name the STM
      // transaction carrier precisely instead of the unclassified Java-class
      // arm a stack-decode reader cannot map back to a Haskell carrier.
      case StmTxn t -> "STM transaction#";
      case Weak w -> "Weak#";
      case Bco b -> "BCO#";
      case ThreadId t -> "ThreadId#";
      case PromptTag p -> "PromptTag#";
      case CompactRegion c -> "Compact#";
      case StableTable.StablePtr s -> "StablePtr#";
      default -> null;
    };
  }
}
