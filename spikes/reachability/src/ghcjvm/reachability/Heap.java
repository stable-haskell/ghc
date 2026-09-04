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
  private final List<HeapObject> adminRoots = new ArrayList<>();
  private boolean adminRetentionDropped = false;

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

  /**
   * Declare {@code o} an ADMINISTRATIVE physical root of
   * REACHABILITY-AND-GC.md section 3: the runtime holds it strongly, and it is
   * NOT inserted into the initial semantic mark set. Reaching a heap object
   * from here is only possible over an {@link EdgeKind#ADMIN_ONLY} edge, which
   * the pass does not follow.
   */
  public void addAdminRoot(HeapObject o) {
    adminRoots.add(o);
  }

  public List<HeapObject> adminRoots() {
    return Collections.unmodifiableList(adminRoots);
  }

  /**
   * R7 defect for HRP-007 / HRP-008: stop administratively retaining anything.
   * The registry and the weak list go empty, as they would if the runtime had
   * never held these objects.
   *
   * <p>HONEST BOUND, repeated here because it is easy to misread the control it
   * enables: this MODELS the absence of administrative retention. It is not the
   * host collector reclaiming a strongly held object, and no assertion built on
   * it may be read as evidence about what the host collector can do.
   */
  public void dropAdminRetentionForR7() {
    adminRetentionDropped = true;
  }

  public WeakRecord weak(String id, HeapObject key, HeapObject value, HeapObject finalizer) {
    WeakRecord w = new WeakRecord(id, key, value, finalizer);
    weaks.add(w);
    return w;
  }

  public List<HeapObject> registry() {
    return adminRetentionDropped ? List.of() : Collections.unmodifiableList(registry);
  }

  public List<HeapObject> semanticRoots() {
    return Collections.unmodifiableList(semanticRoots);
  }

  public List<WeakRecord> weaks() {
    return adminRetentionDropped ? List.of() : Collections.unmodifiableList(weaks);
  }

  /** Physical admin roots: the registry plus every weak-record field. */
  public List<HeapObject> adminRetained() {
    if (adminRetentionDropped) {
      return List.of();
    }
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
