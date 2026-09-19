// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * A Haskell exception value (Goal 0007). Not a {@link Throwable}.
 *
 * <p>The payload is a closure reference. The tag is a freeze pin:
 * {@link #STACK_OVERFLOW} or {@link #USER}.
 */
public final class HsException {
  public static final String STACK_OVERFLOW = "stackOverflow";
  public static final String USER = "user";

  private final String tag;
  private final Object payload;

  public HsException(String tag, Object payload) {
    if (tag == null || tag.isEmpty()) {
      throw new IllegalArgumentException("exception tag");
    }
    this.tag = tag;
    this.payload = payload;
  }

  public String tag() {
    return tag;
  }

  public Object payload() {
    return payload;
  }
}
