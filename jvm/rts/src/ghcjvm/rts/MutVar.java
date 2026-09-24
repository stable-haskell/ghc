// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;

/** Mutable cell (Goal 0011). Published by {@link VarHandle}, not a monitor. */
public final class MutVar {
  private static final VarHandle VALUE;

  static {
    try {
      VALUE = MethodHandles.lookup().findVarHandle(MutVar.class, "value", Object.class);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  private Object value;

  public MutVar(Object initial) {
    this.value = initial;
  }

  public Object read() {
    return VALUE.getAcquire(this);
  }

  public void write(Object v) {
    VALUE.setRelease(this, v);
  }

  public boolean cas(Object expect, Object update) {
    return VALUE.compareAndSet(this, expect, update);
  }

  /**
   * Atomic compare-and-exchange (casMutVar#). Returns the previous cell value.
   * Caller maps {@code prev == expect} to GHC success flag {@code 0#}, else {@code 1#}.
   */
  public Object compareAndExchange(Object expect, Object update) {
    return VALUE.compareAndExchange(this, expect, update);
  }

  /** Atomic swap (atomicSwapMutVar#). Returns the previous cell value. */
  public Object getAndSet(Object v) {
    return VALUE.getAndSet(this, v);
  }
}
