// SPDX-License-Identifier: Apache-2.0
package ghcjvm.deadlock;

import ghcjvm.reachability.HeapObject;

/**
 * Registered foreign/callback root. Enumeration is a walk of this table,
 * not JNI, Unsafe, or Java-stack inspection (DEAD-008).
 */
public final class NativeFrame {
  private final String id;
  private final HeapObject frame;
  private final HeapObject resource;

  public NativeFrame(String id, HeapObject frame, HeapObject resource) {
    this.id = id;
    this.frame = frame;
    this.resource = resource;
  }

  public String id() {
    return id;
  }

  public HeapObject frame() {
    return frame;
  }

  public HeapObject resource() {
    return resource;
  }
}
