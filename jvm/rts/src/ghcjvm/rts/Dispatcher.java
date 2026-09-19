// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * The dispatcher loop (ADR 0012 section 2).
 *
 * <p>Between two blocks is the only semantic safe point of this ABI version.
 * The Java stack below a block is this loop, {@link Code#run} and the block,
 * so its depth does not grow with Haskell recursion (section 4).
 */
public final class Dispatcher {
  private Dispatcher() {}

  /** Run until the fiber is done or faults. Returns DONE or FAULT. */
  public static int run(Fiber f) {
    int status = Abi.CONTINUE;
    while (true) {
      switch (status) {
        case Abi.CONTINUE -> {
          Info i = f.next;
          if (f.checking) {
            String violation = f.liveExtentViolation(i);
            if (violation != null) {
              return f.fault("live extent: " + violation);
            }
          }
          status = i.code.run(i.label, f);
        }
        case Abi.RETURN -> {
          f.next = f.topInfo();
          status = Abi.CONTINUE;
        }
        case Abi.YIELD -> {
          // The scheduler of this version resumes the same fiber.
          f.yields++;
          f.resetFuel();
          status = Abi.CONTINUE;
        }
        case Abi.ENTER -> {
          Object target = f.r[0];
          if (target instanceof Thunk thunk) {
            status = thunk.enter(f);
          } else if (target instanceof Pap || target instanceof Con) {
            // PAP and constructor values are already evaluated; return them.
            status = Abi.RETURN;
          } else {
            return f.fault("ENTER of non-closure: " + (target == null ? "null" : target.getClass().getName()));
          }
        }
        case Abi.BLOCK -> {
          // Fiber parked (black-hole wait). The Goal 0006 harness / later
          // scheduler resumes it; this run returns BLOCK.
          return Abi.BLOCK;
        }
        case Abi.DONE -> {
          return Abi.DONE;
        }
        case Abi.FAULT -> {
          return Abi.FAULT;
        }
        case Abi.RAISE -> {
          if (f.stackDepthRefs() == 0) {
            return f.uncaught();
          }
          status = f.topInfo().code.unwind(f);
        }
        default -> {
          return f.fault("status " + status + " is not implemented by this ABI version");
        }
      }
    }
  }
}
