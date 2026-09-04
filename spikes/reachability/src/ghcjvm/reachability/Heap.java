// SPDX-License-Identifier: Apache-2.0
package ghcjvm.reachability;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

/**
 * Controlled object graph. {@code registry} is the administrative Java
 * root that keeps every classified object physically reachable.
 */
public final class Heap {
  private final List<HeapObject> registry = new ArrayList<>();
  private final List<HeapObject> semanticRoots = new ArrayList<>();
  private final List<WeakRecord> weaks = new ArrayList<>();

  public HeapObject object(String id) {
    HeapObject o = new HeapObject(id);
    registry.add(o);
    return o;
  }

  public void addSemanticRoot(HeapObject o) {
    semanticRoots.add(o);
  }

  public void removeSemanticRoot(HeapObject o) {
    semanticRoots.remove(o);
  }

  public WeakRecord weak(String id, HeapObject key, HeapObject value, HeapObject finalizer) {
    WeakRecord w = new WeakRecord(id, key, value, finalizer);
    weaks.add(w);
    return w;
  }

  public List<HeapObject> registry() {
    return Collections.unmodifiableList(registry);
  }

  public List<HeapObject> semanticRoots() {
    return Collections.unmodifiableList(semanticRoots);
  }

  public List<WeakRecord> weaks() {
    return Collections.unmodifiableList(weaks);
  }

  /** Physical admin roots: the registry plus every weak-record field. */
  public List<HeapObject> adminRetained() {
    List<HeapObject> out = new ArrayList<>(registry);
    for (WeakRecord w : weaks) {
      out.add(w.key());
      out.add(w.value());
      if (w.finalizer() != null) {
        out.add(w.finalizer());
      }
    }
    return out;
  }
}
