// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/** Focused parsing and source-projection controls for the literal-only body pool. */
public final class BodyLiteralContextCheck {
  private BodyLiteralContextCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) throw new AssertionError("FAIL " + name);
  }

  private static void refused(String name, Object rows) {
    checks++;
    try {
      BodyLiteralContext.parse(rows);
      throw new AssertionError("FAIL " + name + ": accepted malformed body_literals");
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      System.out.println("PASS " + name + " (" + expected.getMessage() + ")");
    }
  }

  private static void projectionRefused(String name, Object alts) {
    checks++;
    try {
      BodyLiteralContext.sourceProjection(alts);
      throw new AssertionError("FAIL " + name + ": accepted malformed literal_uses");
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      System.out.println("PASS " + name + " (" + expected.getMessage() + ")");
    }
  }

  private static void physicalRefused(String name, List<BodyLiteralContext> literals,
      Map<FinishedModuleReplay.Binding, Set<Integer>> labels) {
    checks++;
    try {
      BodyLiteralContext.validatePhysicalMethods(literals, labels);
      throw new AssertionError("FAIL " + name + ": accepted a non-method literal use");
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      System.out.println("PASS " + name + " (" + expected.getMessage() + ")");
    }
  }

  private static Map<String, Object> ownerJson(String module, String name) {
    return Map.of("entity", "binding", "unit", "main", "module", module,
        "name", name, "ns", "v");
  }

  private static FinishedModuleReplay.Binding owner(String module, String name) {
    return new FinishedModuleReplay.Binding("binding", "main", module, name, "v", null, null);
  }

  private static Map<String, Object> use(String module, String name, int label,
      List<Integer> path) {
    return Map.of("owner", ownerJson(module, name), "entry_label", label, "path", path);
  }

  private static Map<String, Object> literal(int index, String bytes, List<Object> uses) {
    return Map.of("index", index, "bytes", bytes, "uses", uses);
  }

  private static Map<String, Object> sourceUse(int index, String bytes, int label,
      List<Integer> path) {
    return Map.of("index", index, "bytes", bytes, "entry_label", label, "path", path);
  }

  private static Map<String, Object> bodyAlt(String module, String name, int label,
      List<Object> uses) {
    return Map.of("id", ownerJson(module, name), "literal_uses", uses);
  }

  private static Map<FinishedModuleReplay.Binding, Set<Integer>> physicalLabels() {
    return Map.of(owner("Main", "main"), Set.of(0, 4, 8));
  }

  private static void refusalControls() {
    List<Object> validWire = List.of(literal(0, "", List.of(use("Main", "main", 4, List.of(1)))));
    List<BodyLiteralContext> emptyPayload = BodyLiteralContext.parse(validWire);
    check("empty bytes is a valid even-length lowercase hex payload",
        emptyPayload.get(0).bytes().isEmpty());
    BodyLiteralContext.validatePhysicalMethods(emptyPayload, physicalLabels());
    check("literal use may be read by a RETURN_POINT physical method", true);

    List<Object> twoUses = List.of(literal(0, "00aa", List.of(
        use("Main", "main", 0, List.of()), use("Main", "main", 4, List.of(1)),
        use("Main", "main", 8, List.of(0, 0)))));
    List<BodyLiteralContext> sameInterned = BodyLiteralContext.parse(twoUses);
    BodyLiteralContext.validatePhysicalMethods(sameInterned, physicalLabels());
    check("literal use accepts public, resume and private-thunk physical methods",
        sameInterned.get(0).uses().size() == 3);
    BodyLiteralContext.validateSourceProjection(sameInterned, List.of(
        bodyAlt("Main", "main", 0, List.of(
            sourceUse(0, "00aa", 0, List.of()),
            sourceUse(0, "00aa", 4, List.of(1)),
            sourceUse(0, "00aa", 8, List.of(0, 0))))));
    check("body literal pool exactly matches flattened request uses", true);

    refused("missing uses key refuses", List.of(Map.of("index", 0, "bytes", "00")));
    refused("unknown body literal row key refuses", List.of(Map.of(
        "index", 0, "bytes", "00", "uses", List.of(), "addr_literals", List.of())));
    refused("out-of-order body literal index refuses", List.of(literal(1, "00", List.of())));
    refused("uppercase hex refuses", List.of(literal(0, "0A", List.of())));
    refused("odd-length hex refuses", List.of(literal(0, "abc", List.of())));
    refused("non-hex payload refuses", List.of(literal(0, "gg", List.of())));
    refused("duplicate payload bytes refuse interning", List.of(
        literal(0, "00", List.of()), literal(1, "00", List.of())));
    refused("duplicate body literal use refuses", List.of(literal(0, "00", List.of(
        use("Main", "main", 4, List.of(1)), use("Main", "main", 4, List.of(1))))));
    refused("literal use unknown key refuses", List.of(literal(0, "00", List.of(Map.of(
        "owner", ownerJson("Main", "main"), "entry_label", 4, "path", List.of(1),
        "static_literal", 0)))));
    refused("literal use path must be binary", List.of(literal(0, "00", List.of(
        use("Main", "main", 4, List.of(3))))));
    refused("negative literal reader label refuses", List.of(literal(0, "00", List.of(
        use("Main", "main", -1, List.of(1))))));
    physicalRefused("literal use label must name some owner method", emptyPayload, Map.of(
        owner("Main", "main"), Set.of(0, 8)));
    projectionRefused("same source index cannot map to different payload bytes", List.of(
        bodyAlt("Main", "main", 0, List.of(
            sourceUse(0, "00", 4, List.of(1)), sourceUse(0, "01", 8, List.of(0, 0))))));
    projectionRefused("source literal indices must be dense", List.of(
        bodyAlt("Main", "main", 0, List.of(sourceUse(1, "00", 4, List.of(1))))));
  }

  private static String sha256(byte[] bytes) throws Exception {
    return java.util.HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes));
  }

  private static Map<String, Object> object(Object value, String where) {
    return ModuleEnvelopeMain.EnvelopeJson.obj(value, where);
  }

  private static List<Object> array(Object value, String where) {
    return ModuleEnvelopeMain.EnvelopeJson.arr(value, where);
  }

  private static void actualT7689(Path path) throws Exception {
    byte[] bytes = Files.readAllBytes(path);
    check("actual T7689 literal request SHA is pinned", sha256(bytes).equals(
        "67fd064bd51b0e0f62db3ce84181b15ba245dcc633b8ffa7920cc441c36784dd"));
    Map<String, Object> request = object(ModuleEnvelopeMain.EnvelopeJson.parse(
        new String(bytes, StandardCharsets.UTF_8)), "request");
    check("actual body literal projection binds captured T7689 source and doc",
        ModuleEnvelopeMain.EnvelopeJson.str(request.get("source_sha256"), "source_sha256").equals(
            "cc07739aba6202cb797398c249fa5f092c41c456d9b85e98ce06cbc3cfe54c5e")
            && ModuleEnvelopeMain.EnvelopeJson.str(request.get("doc_sha256"), "doc_sha256").equals(
                "947936e97c4be60c90c4cde5bd53b2730753ba39052667ddd962e58f3567bf42"));
    List<Object> bodyAlts = array(request.get("body_alts"), "body_alts");
    List<BodyLiteralContext> projection = BodyLiteralContext.sourceProjection(bodyAlts);
    check("actual T7689 source literal projection has four interned entries",
        projection.size() == 4);
    Set<Integer> indices = new HashSet<>();
    Set<Integer> readerLabels = new HashSet<>();
    for (BodyLiteralContext literal : projection) {
      indices.add(literal.index());
      for (BodyLiteralContext.Use use : literal.uses()) readerLabels.add(use.entryLabel());
    }
    check("actual source literal indices are exactly 0 through 3",
        indices.equals(Set.of(0, 1, 2, 3)));
    check("four actual literals are read by four distinct private physical labels",
        readerLabels.equals(Set.of(9, 10, 11, 12)));

    Map<FinishedModuleReplay.Binding, Set<Integer>> methodLabels = new HashMap<>();
    Map<Integer, LexicalInfoContext> lexicalByLabel = new HashMap<>();
    for (int i = 0; i < bodyAlts.size(); i++) {
      Map<String, Object> alt = object(bodyAlts.get(i), "body_alts[" + i + "]");
      FinishedModuleReplay.Binding owner = LexicalInfoContext.parseBindingIdentity(
          alt.get("id"), "body_alts[" + i + "].id");
      int label = ModuleEnvelopeMain.EnvelopeJson.num(
          alt.get("info_index"), "body_alts[" + i + "].info_index");
      methodLabels.computeIfAbsent(owner, ignored -> new HashSet<>()).add(label);
      if (alt.containsKey("lexical_infos")) {
        for (LexicalInfoContext context : LexicalInfoContext.parse(alt.get("lexical_infos"))) {
          methodLabels.get(owner).add(context.infoIndex());
          lexicalByLabel.put(context.infoIndex(), context);
        }
      }
    }
    BodyLiteralContext.validatePhysicalMethods(projection, methodLabels);
    check("all four T7689 literal readers are private thunk methods", readerLabels.stream()
        .allMatch(label -> lexicalByLabel.get(label) != null
            && lexicalByLabel.get(label).role() instanceof LexicalInfoContext.Thunk));
    System.out.println("PASS actual T7689 source literal projection: 4 payloads, readers "
        + readerLabels + " (no envelope claim)");
  }

  public static void main(String[] args) throws Exception {
    refusalControls();
    if (args.length == 2 && args[0].equals("--actual-request")) {
      actualT7689(Path.of(args[1]));
    } else if (args.length != 0) {
      throw new IllegalArgumentException(
          "usage: BodyLiteralContextCheck [--actual-request REQUEST.json]");
    }
    System.out.println("PASS " + checks + " body literal context checks");
  }
}
