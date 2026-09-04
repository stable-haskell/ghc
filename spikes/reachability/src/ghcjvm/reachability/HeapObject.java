// SPDX-License-Identifier: Apache-2.0
package ghcjvm.reachability;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

/**
 * Ordinary Java object standing in for a Haskell closure. Fields are
 * ordinary Java references (host storage) plus an explicit edge class.
 */
public final class HeapObject {
  private final String id;
  private final List<Edge> edges = new ArrayList<>();

  public HeapObject(String id) {
    this.id = id;
  }

  public String id() {
    return id;
  }

  public void addEdge(EdgeKind kind, HeapObject target) {
    edges.add(new Edge(kind, target));
  }

  public List<Edge> edges() {
    return Collections.unmodifiableList(edges);
  }

  public record Edge(EdgeKind kind, HeapObject target) {}
}
