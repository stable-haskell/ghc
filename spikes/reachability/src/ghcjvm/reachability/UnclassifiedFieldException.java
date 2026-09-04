// SPDX-License-Identifier: Apache-2.0
// SPDX-License-Identifier: Apache-2.0
package ghcjvm.reachability;

public final class UnclassifiedFieldException extends RuntimeException {
  public UnclassifiedFieldException(HeapObject owner, HeapObject.Edge edge) {
    super("HRP-010 unclassified field on " + owner.id() + " -> " + edge.target().id());
  }
}
