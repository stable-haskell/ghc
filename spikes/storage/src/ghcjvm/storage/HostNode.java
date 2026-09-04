// SPDX-License-Identifier: Apache-2.0
package ghcjvm.storage;

/**
 * The host-object representation under measurement: an ordinary Java object
 * with an object header, one int payload word and one ordinary Java reference
 * field. This is the same shape the reachability spike uses for a closure
 * (see {@code spikes/reachability/.../HeapObject.java}), reduced to the two
 * fields a storage microbenchmark needs.
 *
 * <p>Fields are not final: a real closure is updated (thunk update), and the
 * write workload measures exactly that reference store, including whatever
 * GC write barrier the collector emits for it.
 */
public final class HostNode {
  public int payload;
  public HostNode next;

  public HostNode(int payload, HostNode next) {
    this.payload = payload;
    this.next = next;
  }
}
