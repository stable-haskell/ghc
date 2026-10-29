// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import java.util.List;
import java.util.Objects;

/** One constructor-table row retaining source field representations in table order. */
public record ConstructorLayoutContext(
    FinishedModuleReplay.Binding identity, int tag, List<String> fieldReps) {
  public ConstructorLayoutContext {
    Objects.requireNonNull(identity, "constructorLayout.identity");
    Objects.requireNonNull(fieldReps, "constructorLayout.fieldReps");
    fieldReps = List.copyOf(fieldReps);
    if (!identity.entity().equals("constructor") || !identity.ns().equals("d")
        || identity.unit().isBlank() || identity.module().isBlank() || identity.name().isBlank()
        || (identity.ord() != null && identity.ord() < 0)
        || (identity.parent() != null && identity.parent().isBlank()) || tag < 0
        || fieldReps.stream().anyMatch(rep -> rep == null || rep.isBlank())) {
      throw new FinishedModuleReplay.FinishedRefused(
          "constructor layout has an invalid identity, tag, or field representation");
    }
  }

  /** Physical word slots in the current constructor-array profile. */
  public int wordFields() {
    return (int) fieldReps.stream().filter("int"::equals).count();
  }

  /** Physical reference slots in the current constructor-array profile. */
  public int referenceFields() {
    return (int) fieldReps.stream().filter("lifted"::equals).count();
  }

  /** Refuses representations outside the currently emitted array banks. */
  public void requireArrayRepresentable() {
    if (fieldReps.stream().anyMatch(rep -> !rep.equals("int") && !rep.equals("lifted"))
        || wordFields() > 64 || referenceFields() > 64) {
      throw new FinishedModuleReplay.FinishedRefused(
          "constructor layout exceeds the lexical array representation or bank bounds");
    }
  }
}
