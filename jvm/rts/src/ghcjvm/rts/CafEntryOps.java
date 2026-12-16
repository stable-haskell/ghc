// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Genuine O0 CAF-root executable entry (Goal 0028 standalone packaging).
 *
 * <p>An O0 program root such as {@code :Main.main} is a genuine updatable CAF
 * whose body is {@code runMainIO} applied to {@code Main.main} — not a
 * function. The {@link Linker} resolves the exact recorded root identity plus
 * owning module, runs the same union plan/instantiate/fill pass as function
 * roots, and takes the canonical registry cell; this adapter turns that cell
 * into an executable startup {@link Info} with honest explicit-stack,
 * update-frame, and apply semantics:
 *
 * <ol>
 *   <li>The entry block pushes the guard return point and {@link Abi#ENTER}s
 *       the registry cell. The cell is never entered by direct-calling its
 *       THUNK {@link Info}, and no duplicate cell is allocated: the registry
 *       resident is canonical, so evaluation-once is shared with every other
 *       reference to this CAF.
 *   <li>Forcing runs under the standard UPDATE frame ({@link Thunk#enter}):
 *       the body runs at most once; a published value is shared; a synchronous
 *       body failure is cached as a re-raise closure (W7-3); a blackholed cell
 *       parks and wakes like any other CAF.
 *   <li>The guard then void-applies the forced value with {@link
 *       Apply#applyVoid} — the {@code stg_ap_v} analogue — after an
 *       exact-shape check (below). The forced IO action therefore runs on
 *       every root run while the CAF body runs once.
 * </ol>
 *
 * <p>Stack order for an unevaluated root is STOP / guard / UPDATE / body —
 * the same shape as {@link Apply#applyVoid} on a thunk (STOP / APPLY-VOID /
 * UPDATE): the guard takes the APPLY-VOID slot so the exact-capture check
 * below runs before every void application. {@link Pap#enter} checks register
 * capacity only, so a malformed PAP (fewer or more captured lanes than the
 * function's physical lanes) would otherwise silently mis-enter with zeroed
 * or dropped arguments. The guard accepts exactly:
 *
 * <ul>
 *   <li>a bare {@link Abi#FUNCTION} of formal arity 1 with 0 physical lanes;
 *   <li>a {@link Pap} with {@code arityLeft == 1} whose captured words/refs
 *       are exactly {@code fun.wordArgs}/{@code fun.refArgs}.
 * </ul>
 *
 * <p>Anything else — malformed PAP, wrong-arity function, constructor, null —
 * is a loud fault, never a silent mis-enter. A forced value that is itself a
 * thunk is transparently re-forced under this same guard (re-push and ENTER),
 * so nested values keep update semantics and the shape check still guards the
 * eventual void application.
 *
 * <p>Claim-before-UPDATE safety: both the entry and the guard re-push reserve
 * the guard frame plus the UPDATE pair (3 ref slots) <em>before</em> entering
 * a possibly-unevaluated thunk. {@link Thunk#enter} wins its claim CAS before
 * {@code beginEvaluation} reserves the UPDATE pair, so entering on a tiny
 * stack without headroom would strand the cell BLACKHOLE with no UPDATE frame
 * to revert it (no sweep finds it: the sweep looks for UPDATE frames). The
 * pre-reserve makes a tiny stack refuse loudly before the claim CAS, leaving
 * the cell UNEVALUATED so a retry with room succeeds.
 */
public final class CafEntryOps {
  private CafEntryOps() {}

  /**
   * Ref slots reserved before entering the root cell: the guard frame plus the
   * UPDATE pair {@link Thunk#enter} installs after a won claim.
   */
  static final int ENTRY_RESERVE_REFS = 3;

  /**
   * A startup {@link Info} that forces {@code cafCell} and void-applies the
   * resulting IO action. The cell must be the canonical registry resident (a
   * {@link Thunk}); anything else is a loud link-time refusal, never a
   * silent mis-enter.
   */
  public static Info entry(Object cafCell, String rootName) {
    if (!(cafCell instanceof Thunk)) {
      throw refuseNonThunkCell(cafCell);
    }
    return new Entry((Thunk) cafCell, rootName).self;
  }

  /** Cold refusal builder (See Note [Caf Entry Cold Fault Outlining]). */
  private static IllegalArgumentException refuseNonThunkCell(Object cafCell) {
    return new IllegalArgumentException(
        "CAF-root entry requires the registry Thunk cell, not "
            + (cafCell == null ? "null" : cafCell.getClass().getName()));
  }

  /** Entry block: push the guard, then ENTER the registry cell. */
  private static final class Entry extends Code {
    private final Thunk cell;
    private final Info self;

    Entry(Thunk cell, String rootName) {
      this.cell = cell;
      this.self = Info.blockWithFormal(
          this, 0, Abi.FUNCTION, "<caf-entry " + rootName + ">", 0, 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      if (!f.reserve(0, ENTRY_RESERVE_REFS)) {
        return f.reserveFailed();
      }
      f.pushInfo(Guard.FRAME);
      f.r[0] = cell;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Post-force guard plus void-apply return point (0 slots; reads the forced
   * value from {@code r[0]} like the {@code <apply/v>} frame). Unwind is the
   * default: pop this frame and keep unwinding (a body failure already
   * published its re-raise closure from the UPDATE frame below).
   */
  private static final class Guard extends Code {
    private Guard() {}

    private static final Guard CODE = new Guard();
    static final Info FRAME =
        Info.block(CODE, 0, Abi.RETURN_POINT, "<caf-entry/apply>", 0, 1, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      Object v = f.r[0];
      f.popR(); // this Info
      if (v instanceof Thunk inner) {
        if (!f.reserve(0, ENTRY_RESERVE_REFS)) {
          return f.reserveFailed();
        }
        f.pushInfo(FRAME);
        f.r[0] = inner;
        return Abi.ENTER;
      }
      return guardedApply(f, v);
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  /*
   * Note [Caf Entry Cold Fault Outlining]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The hot path below is one shape check plus `Apply.applyVoid`; the
   * loud fault strings (long concatenations) live in cold builders so the
   * hot method stays compact and inlinable. Messages and verdicts are
   * byte-identical to the old inline shape; only code layout changed.
   */
  /**
   * Shape-check the forced value, then void-apply it. Accepts exactly the
   * IO-action shapes (bare formal-1/0-lane FUNCTION, or arityLeft-1 PAP with
   * exactly the function's physical lanes captured); anything else faults
   * loudly with the observed shape. See Note [Caf Entry Cold Fault Outlining].
   */
  private static int guardedApply(Fiber f, Object v) {
    if (v instanceof Info info) {
      if (info.kind == Abi.FUNCTION
          && info.formalArity == 1
          && info.wordArgs == 0
          && info.refArgs == 0) {
        return Apply.applyVoid(f, v);
      }
      return f.fault(nonActionFunctionMessage(info));
    }
    if (v instanceof Pap pap) {
      // Resolve like every Apply path: a PAP built over a lazy import proxy
      // carries the proxy's lanes, not the real entry's; checking the raw
      // `fun` would fault a valid action (or accept a malformed one whose
      // proxy lanes happen to match). INV-RTS-003: the shape check must run
      // against the entry that will actually execute.
      Info fun = pap.resolvedFun();
      if (fun == null) {
        return f.fault(nonActionValueMessage(pap));
      }
      if (fun.kind == Abi.FUNCTION
          && pap.arityLeft == 1
          && pap.wordCount() == fun.wordArgs
          && pap.refCount() == fun.refArgs) {
        return Apply.applyVoid(f, v);
      }
      return f.fault(malformedPapMessage(pap, fun));
    }
    return f.fault(nonActionValueMessage(v));
  }

  /** Cold fault builder (See Note [Caf Entry Cold Fault Outlining]). */
  private static String nonActionFunctionMessage(Info info) {
    return "CAF root evaluated to a non-action function: "
        + info.name
        + " (kind "
        + info.kind
        + ", formal arity "
        + info.formalArity
        + ", "
        + info.wordArgs
        + " word + "
        + info.refArgs
        + " ref lanes; an IO action is formal arity 1 with 0 lanes)";
  }

  /** Cold fault builder (See Note [Caf Entry Cold Fault Outlining]). */
  private static String malformedPapMessage(Pap pap, Info fun) {
    return "CAF root evaluated to a malformed PAP action: arityLeft "
        + pap.arityLeft
        + ", captured "
        + pap.wordCount()
        + " word + "
        + pap.refCount()
        + " ref, function "
        + fun.name
        + " ("
        + fun.wordArgs
        + " word + "
        + fun.refArgs
        + " ref lanes); an IO action PAP needs arityLeft 1 with exactly"
        + " the function's lanes captured";
  }

  /** Cold fault builder (See Note [Caf Entry Cold Fault Outlining]). */
  private static String nonActionValueMessage(Object v) {
    return "CAF root evaluated to a non-action value: "
        + (v == null ? "null" : v.getClass().getName());
  }
}
