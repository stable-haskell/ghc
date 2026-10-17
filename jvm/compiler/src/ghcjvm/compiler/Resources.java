// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;

/**
 * Immutable resource bindings for one driver run: exact frontend, JDK,
 * compiler, RTS, dependency, native-asset, license, bootlib-index and
 * profile identities plus a content snapshot hash per binding.
 *
 * <p>Discovered automatically from the accepted install layout (installed
 * bootlib index + hashes); never assembled from manual environment
 * variables. Snapshots are immutable once validated.
 */
public final class Resources {
  private final Map<String, String> bindings;
  private final Map<String, String> snapshot;

  public Resources(Map<String, String> bindings, Map<String, String> snapshot) {
    this.bindings = Collections.unmodifiableMap(
        new LinkedHashMap<>(Objects.requireNonNull(bindings, "bindings")));
    this.snapshot = Collections.unmodifiableMap(
        new LinkedHashMap<>(Objects.requireNonNull(snapshot, "snapshot")));
  }

  /** Exact tool/resource identity per key, insertion-ordered. */
  public Map<String, String> bindings() {
    return bindings;
  }

  /** Content snapshot hash per binding key, insertion-ordered. */
  public Map<String, String> snapshot() {
    return snapshot;
  }
}
