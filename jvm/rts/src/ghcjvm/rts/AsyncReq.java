// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * One pending asynchronous exception request (Goal 0008).
 *
 * <p>Ordering is FIFO on the target {@link Fiber}'s pending queue. Delivery
 * pops exactly once; a second delivery of the same request is a fault.
 */
public final class AsyncReq {
  public final long seq;
  public final HsException exception;
  public final String source;
  /** Throwing fiber when known (Scheduler {@code throwTo}); else null. */
  public final Fiber sender;

  private boolean delivered;

  public AsyncReq(long seq, HsException exception, String source) {
    this(seq, exception, source, null);
  }

  public AsyncReq(long seq, HsException exception, String source, Fiber sender) {
    if (exception == null) {
      throw new IllegalArgumentException("async exception");
    }
    this.seq = seq;
    this.exception = exception;
    this.source = source == null ? "" : source;
    this.sender = sender;
  }

  public boolean delivered() {
    return delivered;
  }

  /** Mark delivered. Returns false if already delivered. */
  boolean markDelivered() {
    if (delivered) {
      return false;
    }
    delivered = true;
    return true;
  }

  @Override
  public String toString() {
    return "#" + seq + " " + exception.tag() + " from " + source;
  }
}
