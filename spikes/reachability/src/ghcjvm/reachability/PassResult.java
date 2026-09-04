// SPDX-License-Identifier: Apache-2.0
// SPDX-License-Identifier: Apache-2.0
package ghcjvm.reachability;

import java.util.Collections;
import java.util.Set;

public final class PassResult {
  private final Set<HeapObject> marked;
  private final int rounds;

  public PassResult(Set<HeapObject> marked, int rounds) {
    this.marked = marked;
    this.rounds = rounds;
  }

  public boolean marked(HeapObject o) {
    return marked.contains(o);
  }

  public Set<HeapObject> markedSet() {
    return Collections.unmodifiableSet(marked);
  }

  public int rounds() {
    return rounds;
  }
}
