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
 * present (Linker-attached). The lookup key is the CURRENT {@code
 * heapInfo.keyAddr()}; the call below is a pure inspection: no enter, no
 * {@link Thunk#touch}, no state change on the closure. Every other carrier
 * (thunks, PAPs, cells, administrative handles, JDK values, null, a {@code
 * Con} of a non-constructor kind, a constructor without heap info) is
 * LOUDLY REFUSED with a named {@code REFUSED} fiber fault — never a faked
 * native miss.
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
    if (!(closure instanceof Con con)) {
      return f.fault("REFUSED: whereFrom# on a non-constructor value"
          + (closure == null ? " (null)" : " (" + closure.getClass().getName() + ")"));
    }
    if (con.info == null || con.info.kind != Abi.CONSTRUCTOR) {
      return f.fault("REFUSED: whereFrom# needs a CONSTRUCTOR carrier, got "
          + (con.info == null ? "null info" : "kind " + con.info.kind + " " + con.info.name));
    }
    Info.HeapInfo heap = con.info.heapInfo();
    if (heap == null) {
      return f.fault(
          "REFUSED: whereFrom# needs Linker-attached heap info for " + con.info.name);
    }
    boolean hit;
    try {
      hit = IpeOps.lookup(heap.keyAddr(), out);
    } catch (NullPointerException | IllegalStateException | IndexOutOfBoundsException badOut) {
      // Hit-path buffer validation only (IpeOps.lookup never throws on a
      // miss): convert to a named fiber fault, never an uncaught throw.
      return f.fault("REFUSED: whereFrom# out buffer refused: " + badOut.getMessage());
    }
    f.w[0] = hit ? 1 : 0;
    for (int i = 0; i < f.r.length; i++) {
      f.r[i] = null;
    }
    return Abi.RETURN;
  }
}
