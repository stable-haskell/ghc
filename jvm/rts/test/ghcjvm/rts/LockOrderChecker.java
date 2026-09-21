// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.List;

/**
 * Lock-order checker residual {@code W1.1-lock-order-checker} (design-r2 R6).
 *
 * <p><b>DEFERRED</b> for first W1.1 integrate: not wired to real acquisitions
 * and not a gate obligation. Kept so a later WP can call {@link #ok()} at the
 * end of every scenario without inventing a new type.
 */
public final class LockOrderChecker {
  private final ArrayDeque<Integer> stack = new ArrayDeque<>();
  private final List<String> violations = new ArrayList<>();
  private int readyUnderLock;
  private int postUnderLock;

  public void acquire(int lockId) {
    if (!stack.isEmpty()) {
      int top = stack.peekLast();
      if (lockId == top) {
        violations.add("reentry:" + lockId);
      } else if (lockId < top) {
        violations.add("decreasing:" + top + "->" + lockId);
      }
    }
    stack.addLast(lockId);
  }

  public void release(int lockId) {
    if (stack.isEmpty() || stack.peekLast() != lockId) {
      violations.add("release-mismatch:" + lockId);
      return;
    }
    stack.removeLast();
  }

  public void noteReady() {
    if (!stack.isEmpty()) {
      readyUnderLock++;
    }
  }

  public void notePostToOwner() {
    if (!stack.isEmpty()) {
      postUnderLock++;
    }
  }

  public boolean ok() {
    return violations.isEmpty() && readyUnderLock == 0 && postUnderLock == 0;
  }

  public List<String> violations() {
    return List.copyOf(violations);
  }

  public void reset() {
    stack.clear();
    violations.clear();
    readyUnderLock = 0;
    postUnderLock = 0;
  }
}
