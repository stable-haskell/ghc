// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import ghcjvm.rts.Json;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/** Replays a source-projected method stream through the algebraic physical-method gate. */
public final class AlgebraicFinishedChecksCheck {
  private static final String DOC_SHA256 = "6fdc9b819d573cbbddadf614a1ea2a857d746c3db3a91163dd570412c6986c5e";
  private static final String SOURCE_SHA256 = "99229ba801a294e7d60b05f07480219f4f7859e57f9ff7bbfd89a2f8a492aeb6";
  private AlgebraicFinishedChecksCheck() {}

  public static void main(String[] args) throws IOException {
    if (args.length != 2) {
      throw new IllegalArgumentException("usage: AlgebraicFinishedChecksCheck methods.json request.json");
    }
    List<AlgebraicInfoContext> contexts = AlgebraicInfoContext.parse(
        ModuleEnvelopeMain.EnvelopeJson.parse(Files.readString(
            Path.of("tests/e2e/fixtures/upstream-cgrun007/algebraic-infos.json"))));
    Object parsed = ModuleEnvelopeMain.EnvelopeJson.parse(Files.readString(Path.of(args[0])));
    List<Object> rows = ModuleEnvelopeMain.EnvelopeJson.arr(parsed, "methods");
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(rows.size());
    for (Object row : rows) {
      FinishedModuleReplay.FinishedMethod method = FinishedModuleReplay.decode(Json.render(row));
      require(method.docHash().equals(DOC_SHA256) && method.srcHash().equals(SOURCE_SHA256),
          "actual method stream provenance is not bound to the pinned cgrun007 inputs");
      methods.add(method);
    }
    Map<String, Object> request = ModuleEnvelopeMain.EnvelopeJson.obj(
        ModuleEnvelopeMain.EnvelopeJson.parse(Files.readString(Path.of(args[1]))), "request");
    require(DOC_SHA256.equals(request.get("doc_sha256"))
            && SOURCE_SHA256.equals(request.get("source_sha256")),
        "actual native request is not bound to the pinned cgrun007 source and JSTG");
    List<ConstructorLayoutContext> layouts = constructorLayouts(request.get("constructors"));
    AlgebraicFinishedChecks.verifyModule(methods, contexts, layouts);
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      FinishedModuleReplay.verify(method, methods, List.of(), List.of(), List.of(), layouts, contexts);
    }
    refuseMutation(methods, contexts, 1, op -> op instanceof FinishedModuleReplay.LdcIntOp ldc
        && ldc.value() == 4, new FinishedModuleReplay.LdcIntOp(3),
        "branch reservation refuses a reduced root budget");
    refuseMutation(methods, contexts, 2, op -> op instanceof FinishedModuleReplay.LdcIntOp ldc
        && ldc.value() == 5, new FinishedModuleReplay.LdcIntOp(6),
        "local thunk allocation refuses a substituted private Info");
    System.out.println("PASS source-owned algebraic method checks and 2 negative controls");
  }

  private static List<ConstructorLayoutContext> constructorLayouts(Object value) {
    List<Object> rows = ModuleEnvelopeMain.EnvelopeJson.arr(value, "request.constructors");
    List<ConstructorLayoutContext> layouts = new ArrayList<>(rows.size());
    for (int i = 0; i < rows.size(); i++) {
      String where = "request.constructors[" + i + "]";
      Map<String, Object> row = ModuleEnvelopeMain.EnvelopeJson.obj(rows.get(i), where);
      Map<String, Object> rawId = ModuleEnvelopeMain.EnvelopeJson.obj(row.get("id"), where + ".id");
      FinishedModuleReplay.Binding id = new FinishedModuleReplay.Binding(
          ModuleEnvelopeMain.EnvelopeJson.str(rawId.get("entity"), where + ".id.entity"),
          ModuleEnvelopeMain.EnvelopeJson.str(rawId.get("unit"), where + ".id.unit"),
          ModuleEnvelopeMain.EnvelopeJson.str(rawId.get("module"), where + ".id.module"),
          ModuleEnvelopeMain.EnvelopeJson.str(rawId.get("name"), where + ".id.name"),
          ModuleEnvelopeMain.EnvelopeJson.str(rawId.get("ns"), where + ".id.ns"),
          rawId.containsKey("ord")
              ? ModuleEnvelopeMain.EnvelopeJson.num(rawId.get("ord"), where + ".id.ord") : null,
          rawId.containsKey("parent")
              ? ModuleEnvelopeMain.EnvelopeJson.str(rawId.get("parent"), where + ".id.parent") : null);
      List<String> fieldReps = ModuleEnvelopeMain.EnvelopeJson.arr(
          row.get("field_reps"), where + ".field_reps").stream()
          .map(rep -> ModuleEnvelopeMain.EnvelopeJson.str(rep, where + ".field_reps[]"))
          .toList();
      layouts.add(new ConstructorLayoutContext(id,
          ModuleEnvelopeMain.EnvelopeJson.num(row.get("tag"), where + ".tag"), fieldReps));
    }
    return List.copyOf(layouts);
  }

  private static void refuseMutation(List<FinishedModuleReplay.FinishedMethod> methods,
      List<AlgebraicInfoContext> contexts, int methodPosition,
      java.util.function.Predicate<FinishedModuleReplay.Op> match,
      FinishedModuleReplay.Op replacement, String label) {
    FinishedModuleReplay.FinishedMethod original = methods.get(methodPosition);
    List<FinishedModuleReplay.Op> code = new ArrayList<>(original.code());
    int at = -1;
    for (int i = 0; i < code.size(); i++) {
      if (match.test(code.get(i))) { at = i; break; }
    }
    require(at >= 0, "negative control target is absent: " + label);
    code.set(at, replacement);
    List<FinishedModuleReplay.FinishedMethod> changed = new ArrayList<>(methods);
    changed.set(methodPosition, new FinishedModuleReplay.FinishedMethod(original.binding(),
        original.owner(), original.name(), original.descriptor(), original.docHash(),
        original.srcHash(), original.maxLocals(), original.infos(), code));
    boolean refused = false;
    try {
      AlgebraicFinishedChecks.verifyModule(changed, contexts);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      refused = true;
    }
    require(refused, label);
  }

  private static void require(boolean condition, String message) {
    if (!condition) throw new AssertionError(message);
  }
}
