// SPDX-License-Identifier: Apache-2.0
package ghcjvm.deadlock;

import ghcjvm.reachability.EdgeKind;
import ghcjvm.reachability.Heap;
import ghcjvm.reachability.HeapObject;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

/**
 * Heap plus wait-resource and native-frame tables. Reuses reachability
 * types; does not modify them.
 */
public final class World {
  private final Heap heap = new Heap();
  private final List<WaitRecord> waits = new ArrayList<>();
  private final List<NativeFrame> natives = new ArrayList<>();

  public Heap heap() {
    return heap;
  }

  public HeapObject object(String id) {
    return heap.object(id);
  }

  public void addSemanticRoot(HeapObject o) {
    heap.addSemanticRoot(o);
  }

  /**
   * Block {@code fiber} on {@code resource}. The continuation's physical
   * Java field to the resource is {@link EdgeKind#ADMIN_ONLY}: it must not
   * justify independent liveness (DEAD-001). The fiber has a STRONG edge
   * to the continuation so a wait-edge mark of the waiter keeps the
   * continuation semantically live (DEAD-003).
   */
  public WaitRecord block(
      String id,
      HeapObject resource,
      HeapObject fiber,
      HeapObject continuation,
      Delivery delivery) {
    return block(id, resource, fiber, continuation, delivery, new WaitState());
  }

  public WaitRecord block(
      String id,
      HeapObject resource,
      HeapObject fiber,
      HeapObject continuation,
      Delivery delivery,
      WaitState waitState) {
    fiber.addEdge(EdgeKind.STRONG, continuation);
    continuation.addEdge(EdgeKind.ADMIN_ONLY, resource);
    WaitRecord w = new WaitRecord(id, resource, fiber, continuation, delivery, waitState);
    waits.add(w);
    return w;
  }

  /**
   * Register a native/callback frame as a true semantic root with a STRONG
   * (foreign-owner) edge to the referenced resource. Enumeration = this list.
   */
  public NativeFrame registerNative(String id, HeapObject resource) {
    HeapObject frame = heap.object(id);
    frame.addEdge(EdgeKind.STRONG, resource);
    NativeFrame n = new NativeFrame(id, frame, resource);
    natives.add(n);
    return n;
  }

  public List<WaitRecord> waits() {
    return Collections.unmodifiableList(waits);
  }

  public List<NativeFrame> natives() {
    return Collections.unmodifiableList(natives);
  }
}
