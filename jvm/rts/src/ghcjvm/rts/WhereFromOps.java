// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * {@code whereFrom#} (Goal 0028 wherefrom slice, constructor domain only).
 *
 * <p>Pinned contract (pinned {@code primops/vendor/primops.txt.pp} row 714,
 * {@code WhereFromOp}): {@code a -> Addr# -> State# s -> (# State# s, Int#
 * #)} — fills the buffer with the {@code InfoProvEnt} for the info table of
 * the given object, {@code 1#} on success, {@code 0#} otherwise. Physical
 * shape: 2 REF args (closure, out buffer) plus VOID; result 1 word.
 *
 * <p>Native semantics (pinned GHC rev {@code 2c2ebfa8}, {@code
 * PrimOps.cmm:2264-2270}): inspect the CURRENT info pointer only — never
 * enter, never force, never chase indirections — then {@code lookupIPE}
 * fills the 72-byte buffer on a hit; a MISS leaves the buffer bytes
 * untouched.
 *
 * <p>Accepted carriers: {@link Con} (evaluated constructors) whose {@link
 * Info#kind} is {@link Abi#CONSTRUCTOR} and whose {@link Info#heapInfo} is
 * present (Linker-attached); dynamic UNEVALUATED non-CAF {@link Thunk}
 * closures (Goal 0024 THUNK/PAP seam: validated, lazily attached, and
 * published on first observation); {@link Pap} values (shared canonical
 * image plus the fixed generic entry, trust-exempt); bare FUNCTION
 * entries with Linker-attached heap info (wave 303); and the
 * cell/array/weak/BCO carriers plus the synthetic AP thunk (wave 303),
 * whose canonical synthetic images carry no published IPE entry and so
 * inspect as genuine lookup misses. The lookup key is the
 * CURRENT key address; the call below is a pure inspection: no enter, no
 * {@link Thunk#touch}, no state change on the closure. Every other carrier
 * (BLACKHOLE/INDIRECTION thunks, CAF/static thunks, untrusted or drifted
 * thunks, cells, administrative handles, JDK values, null, a {@code Con} of
 * a non-constructor kind, a constructor without heap info) is LOUDLY
 * REFUSED with a named {@code REFUSED} fiber fault — never a faked native
 * miss.
 *
 * <p>Miss-before-output-validation order is retained exactly: {@link
 * IpeOps#lookup} runs first, so a miss returns {@link Abi#RETURN} with
 * {@code w[0]=0} without even validating {@code out} (a miss with a null,
 * foreign-profile, closed, or short buffer is still a clean miss, never a
 * fault). Only the hit path validates the buffer: a bad {@code out} there
 * (null, non-NATIVE, closed, short) becomes a named {@code REFUSED} fiber
 * fault, never an uncaught Java exception. Success paths publish {@code
 * w[0]} (hit 1 / miss 0) and clear the stale reference lanes.
 */
public final class WhereFromOps {
  private WhereFromOps() {}

  /**
   * {@code whereFrom#}: inspect the closure's current info pointer and fill
   * {@code out} via {@link IpeOps#lookup}.
   *
   * @return {@link Abi#RETURN} with {@code w[0]} set to 1 (hit) or 0
   *     (miss, buffer untouched), or {@link Abi#FAULT} with a named {@code
   *     REFUSED} fault on an unsupported carrier, missing heap info, or a
   *     bad hit-path buffer.
   */
  public static int whereFrom(Fiber f, Object closure, Addr out) {
    if (f == null) {
      throw new NullPointerException("whereFrom# fiber");
    }
    if (closure instanceof Thunk thunk) {
      return whereFromThunk(f, thunk, out);
    }
    if (closure instanceof Pap) {
      return whereFromPap(f, out);
    }
    // Wave 303: bare FUNCTION entries and the ghc-heap cell/array/weak
    // carriers inspect through their canonical carrier keys. No IPE
    // entry is published for the synthetic static-kind images, so the
    // shared lookup is a genuine miss (buffer untouched, never faked);
    // a bare FUNCTION without Linker-attached heap info refuses named.
    // See Note [Wave 303 ghc-heap Carrier Unpack] in UnpackClosureOps.
    int carrier = whereFromCarrier(f, closure, out);
    if (carrier >= 0) {
      return carrier;
    }
    // B3: the carrier gate carries no string-concat sites; every refusal
    // shape is outlined cold below (messages byte-identical).
    // See Note [B3 RTS Stack-Ops Inline Budget] in StackOverflowReportOps.
    if (!(closure instanceof Con con)) {
      return refuseNonCon(f, closure);
    }
    if (con.info == null || con.info.kind != Abi.CONSTRUCTOR) {
      return refuseBadKind(f, con.info);
    }
    Info.HeapInfo heap = con.info.heapInfo();
    if (heap == null) {
      return refuseNoHeap(f, con.info);
    }
    return lookupAndFill(f, heap.keyAddr(), out);
  }

  /**
   * {@code whereFrom#} over a THUNK carrier: full no-force validation,
   * then lazy attach plus entry publish on first observation, then the
   * shared lookup. Every valid observation hits.
   */
  private static int whereFromThunk(Fiber f, Thunk thunk, Addr out) {
    if (thunk.info == BcoOps.ap0Info()) {
      // Synthetic AP info: generic static-kind image, no IPE entry
      // published — a genuine lookup miss on the current info pointer.
      return lookupAndFill(f, UnpackClosureOps.carrierKeyAddr(24, 0, 0, 0), out);
    }
    StackDecodeItbl.ThunkObservation obs;
    try {
      obs = StackDecodeItbl.validateThunk(thunk, "whereFrom#");
    } catch (StackDecodeItbl.ThunkGateRefusal refused) {
      return refuseThunkGate(f, refused);
    }
    Info.HeapInfo heap;
    try {
      heap = StackDecodeItbl.attachThunkInfo(thunk.info, obs.ptrs, obs.nonptrs);
    } catch (StackClone.CloneFailedException
        | IllegalStateException
        | IllegalArgumentException attachFailed) {
      // IllegalArgumentException covers a hostile descriptor name the IPE
      // encoder refuses (e.g. an unpaired surrogate): fail closed with a
      // named fault, never an uncaught throw. The record stays null: the
      // publish precedes the attach, so nothing is half-published.
      return refuseThunkAttach(f, attachFailed);
    }
    return lookupAndFill(f, heap.keyAddr(), out);
  }

  /**
   * {@code whereFrom#} over a PAP carrier: the ONE shared canonical image
   * plus the fixed generic entry, published lazily (trust-exempt: PAP
   * descriptors are per-value). Bare-FUN values observe identically
   * (target-defined). Every valid observation hits.
   */
  private static int whereFromPap(Fiber f, Addr out) {
    Addr key;
    try {
      key = StackDecodeItbl.papKeyAddr();
    } catch (StackClone.CloneFailedException | IllegalStateException attachFailed) {
      return refusePapAttach(f, attachFailed);
    }
    return lookupAndFill(f, key, out);
  }

  /**
   * Cold refusal constructors, outlined (See Note [B3 RTS Stack-Ops Inline
   * Budget] in {@link StackOverflowReportOps}): the hot carrier gates
   * keep only type tests and null checks, with byte-identical
   * diagnostics on every refusal path.
   */
  private static int refuseNonCon(Fiber f, Object closure) {
    return f.fault("REFUSED: whereFrom# on a non-constructor value"
        + (closure == null ? " (null)" : " (" + closure.getClass().getName() + ")"));
  }

  /** Cold non-constructor-kind refusal, outlined (see {@link #refuseNonCon}). */
  private static int refuseBadKind(Fiber f, Info info) {
    return f.fault("REFUSED: whereFrom# needs a CONSTRUCTOR carrier, got "
        + (info == null ? "null info" : "kind " + info.kind + " " + info.name));
  }

  /** Cold missing-heap-info refusal, outlined (see {@link #refuseNonCon}). */
  private static int refuseNoHeap(Fiber f, Info info) {
    return f.fault(
        "REFUSED: whereFrom# needs Linker-attached heap info for " + info.name);
  }

  /** Cold thunk-gate refusal mapping, outlined (see {@link #refuseNonCon}). */
  private static int refuseThunkGate(Fiber f, StackDecodeItbl.ThunkGateRefusal refused) {
    return f.fault(refused.getMessage());
  }

  /** Cold thunk-attach refusal, outlined (see {@link #refuseNonCon}). */
  private static int refuseThunkAttach(Fiber f, Exception attachFailed) {
    return f.fault("REFUSED: whereFrom# on a THUNK: attach failed (" + attachFailed.getMessage()
        + ")");
  }

  /** Cold PAP-attach refusal, outlined (see {@link #refuseNonCon}). */
  private static int refusePapAttach(Fiber f, Exception attachFailed) {
    return f.fault(
        "REFUSED: whereFrom# on a PAP: attach failed (" + attachFailed.getMessage() + ")");
  }

  /**
   * Wave-303 carrier dispatch for {@link #whereFrom}: bare FUNCTION
   * entries (Linker heap-info key, or a named no-heap refusal) and the
   * cell/array/weak/BCO carriers (synthetic canonical keys; genuine
   * IPE miss). Returns the dispatch status, or {@code -1} for the
   * constructor arm below.
   */
  private static int whereFromCarrier(Fiber f, Object closure, Addr out) {
    if (closure instanceof Info info && info.kind == Abi.FUNCTION && info.code != null) {
      Info.HeapInfo heap = info.heapInfo();
      if (heap == null) {
        return refuseFunNoHeap(f, info);
      }
      return lookupAndFill(f, heap.keyAddr(), out);
    }
    if (closure instanceof ByteArray) {
      return lookupAndFill(f, UnpackClosureOps.carrierKeyAddr(42, 0, 0, 0), out);
    }
    if (closure instanceof HsArray) {
      return lookupAndFill(f, UnpackClosureOps.carrierKeyAddr(44, 0, 0, 0), out);
    }
    if (closure instanceof MutVar) {
      return lookupAndFill(f, UnpackClosureOps.carrierKeyAddr(48, 1, 0, 0), out);
    }
    if (closure instanceof MVar) {
      return lookupAndFill(f, UnpackClosureOps.carrierKeyAddr(40, 3, 0, 0), out);
    }
    if (closure instanceof TVar) {
      return lookupAndFill(f, UnpackClosureOps.carrierKeyAddr(41, 2, 1, 0), out);
    }
    if (closure instanceof Weak) {
      return lookupAndFill(f, UnpackClosureOps.carrierKeyAddr(49, 5, 0, 0), out);
    }
    if (closure instanceof Bco) {
      return lookupAndFill(f, UnpackClosureOps.carrierKeyAddr(23, 4, 0, 0), out);
    }
    return -1;
  }

  /** Cold bare-FUNCTION no-heap refusal, outlined (see {@link #refuseNonCon}). */
  private static int refuseFunNoHeap(Fiber f, Info info) {
    return f.fault("REFUSED: whereFrom# needs Linker-attached heap info for FUNCTION "
        + info.name);
  }

  /** Cold hit-path buffer refusal mapping, outlined (see {@link #refuseNonCon}). */
  private static int refuseBadOut(Fiber f, RuntimeException badOut) {
    return f.fault("REFUSED: whereFrom# out buffer refused: " + badOut.getMessage());
  }

  /**
   * Shared hit path: miss-before-output lookup, then hit-path buffer
   * validation, then flag publish with cleared reference lanes.
   */
  private static int lookupAndFill(Fiber f, Addr key, Addr out) {
    boolean hit;
    try {
      hit = IpeOps.lookup(key, out);
    } catch (NullPointerException | IllegalStateException | IndexOutOfBoundsException badOut) {
      // Hit-path buffer validation only (IpeOps.lookup never throws on a
      // miss): convert to a named fiber fault, never an uncaught throw.
      return refuseBadOut(f, badOut);
    }
    f.w[0] = hit ? 1 : 0;
    // B3: cache the reference lane out of the per-slot clear (one field
    // load, one bounds check) — identical publish, no stale lanes.
    // See Note [B3 RTS Stack-Ops Inline Budget] in StackOverflowReportOps.
    Object[] r = f.r;
    for (int i = 0; i < r.length; i++) {
      r[i] = null;
    }
    return Abi.RETURN;
  }
}
