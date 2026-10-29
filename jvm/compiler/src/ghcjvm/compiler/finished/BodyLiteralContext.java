// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * Typed pool row for source literals read by finished physical methods.
 *
 * <p>This pool interns expression literals by payload bytes within one module. It is a separate
 * namespace from legacy address/static literals, even when payload bytes happen to be equal.
 */
public record BodyLiteralContext(int index, String bytes, List<Use> uses) {

  /**
   * One physical source method and AST location that reads a pool row. Here {@code entryLabel}
   * names the physical Info method (public, lexical thunk, or resume) that performs the read.
   * {@link LexicalInfoContext.Resume#entryLabel()} instead names the containing logical function
   * or thunk whose execution owns a resume.
   */
  public record Use(FinishedModuleReplay.Binding owner, int entryLabel, List<Integer> path) {
    public Use {
      Objects.requireNonNull(owner, "bodyLiteral.use.owner");
      Objects.requireNonNull(path, "bodyLiteral.use.path");
      if (!owner.entity().equals("binding") || !owner.ns().equals("v")
          || owner.unit().isBlank() || owner.module().isBlank() || owner.name().isBlank()
          || (owner.ord() != null && owner.ord() < 0)
          || (owner.parent() != null && owner.parent().isBlank())) {
        throw new FinishedModuleReplay.FinishedRefused(
            "body literal use owner is not a full public value-binding identity");
      }
      path = List.copyOf(path);
      if (entryLabel < 0 || path.stream().anyMatch(i -> i == null || (i != 0 && i != 1))) {
        throw new FinishedModuleReplay.FinishedRefused(
            "body literal use has an invalid physical entry label or source path");
      }
    }
  }

  public BodyLiteralContext {
    Objects.requireNonNull(bytes, "bodyLiteral.bytes");
    Objects.requireNonNull(uses, "bodyLiteral.uses");
    if (index < 0 || !canonicalHex(bytes)) {
      throw new FinishedModuleReplay.FinishedRefused(
          "body literal index or canonical lowercase hex bytes are invalid");
    }
    uses = List.copyOf(uses);
    Set<Use> seen = new HashSet<>();
    for (Use use : uses) {
      if (!seen.add(use)) {
        throw new FinishedModuleReplay.FinishedRefused("body literal use is duplicated");
      }
    }
  }

  /** Parse the frozen body_literals wire rows with exact keys and canonical payload hex. */
  public static List<BodyLiteralContext> parse(Object value) {
    List<Object> rows = ModuleEnvelopeMain.EnvelopeJson.arr(value, "body_literals");
    List<BodyLiteralContext> literals = new ArrayList<>(rows.size());
    Set<String> payloads = new HashSet<>();
    for (int i = 0; i < rows.size(); i++) {
      String where = "body_literals[" + i + "]";
      Map<String, Object> row = ModuleEnvelopeMain.EnvelopeJson.obj(rows.get(i), where);
      ModuleEnvelopeMain.EnvelopeJson.exactKeys(row,
          List.of("index", "bytes", "uses"), where);
      int index = ModuleEnvelopeMain.EnvelopeJson.num(row.get("index"), where + ".index");
      if (index != i) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + ".index must be dense and match source pool order");
      }
      String bytes = ModuleEnvelopeMain.EnvelopeJson.str(row.get("bytes"), where + ".bytes");
      if (!canonicalHex(bytes)) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + ".bytes must be even-length lowercase hexadecimal");
      }
      if (!payloads.add(bytes)) {
        throw new FinishedModuleReplay.FinishedRefused(
            "body literal payload bytes are not interned uniquely");
      }
      List<Object> rawUses = ModuleEnvelopeMain.EnvelopeJson.arr(row.get("uses"), where + ".uses");
      List<Use> uses = new ArrayList<>(rawUses.size());
      for (int j = 0; j < rawUses.size(); j++) {
        String at = where + ".uses[" + j + "]";
        Map<String, Object> use = ModuleEnvelopeMain.EnvelopeJson.obj(rawUses.get(j), at);
        ModuleEnvelopeMain.EnvelopeJson.exactKeys(use,
            List.of("owner", "entry_label", "path"), at);
        FinishedModuleReplay.Binding owner = LexicalInfoContext.parseBindingIdentity(
            use.get("owner"), at + ".owner");
        int entryLabel = ModuleEnvelopeMain.EnvelopeJson.num(
            use.get("entry_label"), at + ".entry_label");
        List<Integer> path = LexicalInfoContext.parseBinaryPath(use.get("path"), at + ".path");
        uses.add(new Use(owner, entryLabel, path));
      }
      literals.add(new BodyLiteralContext(index, bytes, uses));
    }
    return List.copyOf(literals);
  }

  /** Ensure each literal use names a physical method in this owner's complete info inventory. */
  public static void validatePhysicalMethods(
      List<BodyLiteralContext> literals,
      Map<FinishedModuleReplay.Binding, Set<Integer>> methodLabelsByOwner) {
    Objects.requireNonNull(literals, "bodyLiteral.literals");
    Objects.requireNonNull(methodLabelsByOwner, "bodyLiteral.methodLabelsByOwner");
    for (BodyLiteralContext literal : literals) {
      for (Use use : literal.uses()) {
        Set<Integer> labels = methodLabelsByOwner.get(use.owner());
        if (labels == null || !labels.contains(use.entryLabel())) {
          throw new FinishedModuleReplay.FinishedRefused(
              "body literal use entry_label does not name an owner method");
        }
      }
    }
  }

  /** Reconstruct the source request's flattened body literal pool from body-alt literal_uses. */
  public static List<BodyLiteralContext> sourceProjection(Object bodyAltsValue) {
    List<Object> bodyAlts = ModuleEnvelopeMain.EnvelopeJson.arr(bodyAltsValue, "body_alts");
    Map<Integer, Projection> byIndex = new LinkedHashMap<>();
    for (int i = 0; i < bodyAlts.size(); i++) {
      String where = "body_alts[" + i + "]";
      Map<String, Object> alt = ModuleEnvelopeMain.EnvelopeJson.obj(bodyAlts.get(i), where);
      if (!alt.containsKey("literal_uses")) continue;
      FinishedModuleReplay.Binding owner = LexicalInfoContext.parseBindingIdentity(
          alt.get("id"), where + ".id");
      List<Object> uses = ModuleEnvelopeMain.EnvelopeJson.arr(
          alt.get("literal_uses"), where + ".literal_uses");
      for (int j = 0; j < uses.size(); j++) {
        String at = where + ".literal_uses[" + j + "]";
        Map<String, Object> row = ModuleEnvelopeMain.EnvelopeJson.obj(uses.get(j), at);
        ModuleEnvelopeMain.EnvelopeJson.exactKeys(row,
            List.of("bytes", "entry_label", "index", "path"), at);
        String bytes = ModuleEnvelopeMain.EnvelopeJson.str(row.get("bytes"), at + ".bytes");
        int index = ModuleEnvelopeMain.EnvelopeJson.num(row.get("index"), at + ".index");
        int entryLabel = ModuleEnvelopeMain.EnvelopeJson.num(
            row.get("entry_label"), at + ".entry_label");
        List<Integer> path = LexicalInfoContext.parseBinaryPath(row.get("path"), at + ".path");
        Projection projection = byIndex.computeIfAbsent(index, ignored -> new Projection(bytes));
        if (!projection.bytes.equals(bytes)) {
          throw new FinishedModuleReplay.FinishedRefused(
              "source body literal index maps to inconsistent bytes");
        }
        projection.uses.add(new Use(owner, entryLabel, path));
      }
    }
    List<BodyLiteralContext> out = new ArrayList<>(byIndex.size());
    Set<String> payloads = new HashSet<>();
    for (int i = 0; i < byIndex.size(); i++) {
      Projection projection = byIndex.get(i);
      if (projection == null) {
        throw new FinishedModuleReplay.FinishedRefused("source body literal indices are not dense");
      }
      if (!payloads.add(projection.bytes)) {
        throw new FinishedModuleReplay.FinishedRefused(
            "source body literal payload bytes are not interned uniquely");
      }
      out.add(new BodyLiteralContext(i, projection.bytes, projection.uses));
    }
    return List.copyOf(out);
  }

  /** Compare the output pool rows with the exact flattened source use projection. */
  public static void validateSourceProjection(
      List<BodyLiteralContext> literals, Object bodyAltsValue) {
    List<BodyLiteralContext> expected = sourceProjection(bodyAltsValue);
    if (!literals.equals(expected)) {
      throw new FinishedModuleReplay.FinishedRefused(
          "body_literals do not match flattened source literal_uses");
    }
  }

  private static boolean canonicalHex(String value) {
    if ((value.length() & 1) != 0) return false;
    for (int i = 0; i < value.length(); i++) {
      char c = value.charAt(i);
      if (!((c >= '0' && c <= '9') || (c >= 'a' && c <= 'f'))) return false;
    }
    return true;
  }

  private static final class Projection {
    final String bytes;
    final List<Use> uses = new ArrayList<>();

    Projection(String bytes) { this.bytes = bytes; }
  }
}
