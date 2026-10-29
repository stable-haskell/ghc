// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import java.util.List;
import java.util.Objects;

/** Source identity and lexical placement for a non-public finished info block. */
public record PrivateInfoContext(
    FinishedModuleReplay.Binding owner,
    LocalKey local,
    List<Integer> path,
    int label,
    int infoIndex) {

  /** Local source binding identity; unit and module are inherited from {@code owner}. */
  public record LocalKey(String entity, String ns, String name, Integer ord, String parent) {
    public LocalKey {
      Objects.requireNonNull(entity, "privateInfo.local.entity");
      Objects.requireNonNull(ns, "privateInfo.local.ns");
      Objects.requireNonNull(name, "privateInfo.local.name");
      Objects.requireNonNull(ord, "privateInfo.local.ord");
      if (!entity.equals("binding") || !ns.equals("v") || name.isBlank() || ord < 0
          || (parent != null && parent.isBlank())) {
        throw new FinishedModuleReplay.FinishedRefused(
            "private-info local key is not a local value-binding identity");
      }
    }
  }

  public PrivateInfoContext {
    Objects.requireNonNull(owner, "privateInfo.owner");
    Objects.requireNonNull(local, "privateInfo.local");
    Objects.requireNonNull(path, "privateInfo.path");
    if (!owner.entity().equals("binding") || !owner.ns().equals("v")
        || owner.unit().isBlank() || owner.module().isBlank() || owner.name().isBlank()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "private-info owner is not a full public value-binding identity");
    }
    path = List.copyOf(path);
    if (path.isEmpty() || path.stream().anyMatch(index -> index == null || index < 0)
        || label < 0 || infoIndex < 0 || label != infoIndex) {
      throw new FinishedModuleReplay.FinishedRefused(
          "private-info path or label/index is invalid");
    }
  }

  /** The full method identity recorded on the finished private method. */
  public FinishedModuleReplay.Binding methodBinding() {
    return new FinishedModuleReplay.Binding(local.entity(), owner.unit(), owner.module(),
        local.name(), local.ns(), local.ord(), local.parent());
  }
}
