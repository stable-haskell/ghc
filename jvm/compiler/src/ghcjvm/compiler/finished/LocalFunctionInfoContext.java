// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/** Typed source-owned placement and capture geometry for local Function Infos. */
public record LocalFunctionInfoContext(
    FinishedModuleReplay.Binding owner,
    PrivateInfoContext.LocalKey id,
    List<PathStep> path,
    int label,
    int infoIndex,
    int formalArity,
    List<String> formalReps,
    List<String> resultReps,
    List<PrivateInfoContext.LocalKey> sourceCaptures,
    List<CaptureMap> captureMap,
    List<PhysicalCapture> physicalCaptures,
    int incomingW,
    int incomingR) {

  /** One source AST edge identifying the body that owns a local function. */
  public record PathStep(String kind, PrivateInfoContext.LocalKey id, Integer index) {
    public PathStep {
      Objects.requireNonNull(kind, "localFunction.path.kind");
      boolean closureBody = kind.equals("closure_body");
      boolean alternative = kind.equals("case_alternative");
      if (closureBody != (id != null) || alternative != (index != null)
          || (alternative && index < 0)
          || !(closureBody || alternative || kind.equals("let_body")
              || kind.equals("case_scrutinee") || kind.equals("tick_body"))) {
        throw refused("local function path step has an unsupported key or index");
      }
    }
  }

  /** One source capture and its target-specific materialized capture identities. */
  public record CaptureMap(PrivateInfoContext.LocalKey source,
      List<PrivateInfoContext.LocalKey> physical) {
    public CaptureMap {
      Objects.requireNonNull(source, "localFunction.captureMap.source");
      Objects.requireNonNull(physical, "localFunction.captureMap.physical");
      physical = List.copyOf(physical);
    }
  }

  /** One source-ordered slot in a Function Info's physical capture environment. */
  public record PhysicalCapture(PrivateInfoContext.LocalKey id, String rep) {
    public PhysicalCapture {
      Objects.requireNonNull(id, "localFunction.physicalCapture.id");
      Objects.requireNonNull(rep, "localFunction.physicalCapture.rep");
      if (!rep.equals("int") && !rep.equals("lifted") && !rep.equals("unlifted")) {
        throw refused("local function physical capture representation is unsupported");
      }
    }
  }

  /**
   * A parked private sat action: its single formal is the erased VOID
   * application, so it carries no physical formal reps. Lexical rows
   * always carry at least one lifted formal, so this shape is
   * unambiguous and never loosens the lexical contract. Only call on
   * fully constructed records: compact-constructor bodies must test
   * the parameters directly.
   */
  public boolean isParkedPrivate() {
    return formalReps.isEmpty() && formalArity == 1;
  }

  public LocalFunctionInfoContext {
    Objects.requireNonNull(owner, "localFunction.owner");
    Objects.requireNonNull(id, "localFunction.id");
    Objects.requireNonNull(path, "localFunction.path");
    Objects.requireNonNull(formalReps, "localFunction.formalReps");
    Objects.requireNonNull(resultReps, "localFunction.resultReps");
    Objects.requireNonNull(sourceCaptures, "localFunction.sourceCaptures");
    Objects.requireNonNull(captureMap, "localFunction.captureMap");
    Objects.requireNonNull(physicalCaptures, "localFunction.physicalCaptures");
    if (!owner.entity().equals("binding") || !owner.ns().equals("v")
        || owner.unit().isBlank() || owner.module().isBlank() || owner.name().isBlank()
        || (owner.ord() != null && owner.ord() < 0)
        || (owner.parent() != null && owner.parent().isBlank())) {
      throw refused("local function owner is not a full public value-binding identity");
    }
    path = List.copyOf(path);
    formalReps = List.copyOf(formalReps);
    resultReps = List.copyOf(resultReps);
    sourceCaptures = List.copyOf(sourceCaptures);
    captureMap = List.copyOf(captureMap);
    physicalCaptures = List.copyOf(physicalCaptures);
    // Note [Single-pass capture census]: the gates below used to stream
    // `physicalCaptures` once per question (duplicate ids, unlifted
    // scan, word count, ref count, id list, id set: six passes). One
    // loop here answers all six together; every comparison below is
    // unchanged.
    Set<PrivateInfoContext.LocalKey> physicalIds =
        new LinkedHashSet<>(physicalCaptures.size() * 2 + 1);
    List<PrivateInfoContext.LocalKey> physicalIdOrder =
        new ArrayList<>(physicalCaptures.size());
    int captureWords = 0;
    int captureRefs = 0;
    boolean hasUnlifted = false;
    boolean dupPhysical = false;
    for (PhysicalCapture capture : physicalCaptures) {
      if (!physicalIds.add(capture.id())) dupPhysical = true;
      physicalIdOrder.add(capture.id());
      if (capture.rep().equals("int")) captureWords++;
      else if (capture.rep().equals("lifted") || capture.rep().equals("unlifted")) {
        captureRefs++;
        if (capture.rep().equals("unlifted")) hasUnlifted = true;
      }
    }
    if (label < 0 || infoIndex < 0 || label != infoIndex || path.isEmpty()
        || formalArity < 1 || formalArity > 64
        || incomingW < 0 || incomingR < 0
        || incomingW > 64 || incomingR > 64
        || new HashSet<>(sourceCaptures).size() != sourceCaptures.size()
        || dupPhysical) {
      throw refused("local Function Info has invalid label, path, or bank geometry");
    }
    // Compact-constructor parameters are locals until the implicit
    // field assignment completes, so the parked shape is tested on
    // the parameters here; the isParkedPrivate accessor below serves
    // fully constructed records only.
    boolean parkedPrivate = formalReps.isEmpty() && formalArity == 1;
    if (parkedPrivate) {
      // A parked private sat action rides the same wire shape with a
      // narrower contract: the erased VOID formal contributes no
      // physical reps, the result rides the word bank, and captures
      // ride their banks by rep. The lexical lifted-only contract
      // below is untouched.
      if (!resultReps.equals(List.of("int"))) {
        throw refused("parked private Function result is not the word-bank int");
      }
    } else if (formalArity != formalReps.size()
        || formalReps.stream().anyMatch(rep -> !rep.equals("lifted"))
        || !resultReps.equals(List.of("lifted"))
        || hasUnlifted) {
      throw refused("local Function Info has invalid lifted formal/result");
    }
    // See Note [Single-pass capture census].
    int expectedW = captureWords;
    int expectedR = (parkedPrivate ? 0 : formalArity) + captureRefs;
    if (incomingW != expectedW || incomingR != expectedR) {
      throw refused("local Function Info incoming banks disagree with formals and physical captures");
    }
    if (sourceCaptures.size() != captureMap.size()) {
      throw refused("local Function source captures and capture map have different lengths");
    }
    for (int i = 0; i < sourceCaptures.size(); i++) {
      CaptureMap row = captureMap.get(i);
      if (!sourceCaptures.get(i).equals(row.source())
          || !physicalIds.containsAll(row.physical())) {
        throw refused("local Function capture map is not source-ordered or refers to absent physical slots");
      }
    }
    List<PrivateInfoContext.LocalKey> firstUseOrder = new ArrayList<>(physicalCaptures.size());
    Set<PrivateInfoContext.LocalKey> seenPhysical =
        new LinkedHashSet<>(physicalCaptures.size() * 2 + 1);
    for (CaptureMap mapping : captureMap) {
      for (PrivateInfoContext.LocalKey physical : mapping.physical()) {
        if (seenPhysical.add(physical)) firstUseOrder.add(physical);
      }
    }
    // See Note [Single-pass capture census]: `physicalIdOrder` is the
    // same source-ordered id list the old stream rebuilt here.
    if (!firstUseOrder.equals(physicalIdOrder)) {
      throw refused("local Function physical captures are not the stable first-use projection of capture_map");
    }
  }

  /**
   * Exact key sets for the local-function row parser. The old code
   * allocated these lists per row for a read-only membership test; the
   * constants below answer the same test with no per-row allocation.
   */
  private static final List<String> ROW_REQUIRED =
      List.of("owner", "id", "path", "label", "info_index", "formal_arity",
          "formal_reps", "result_reps", "source_captures", "capture_map",
          "physical_captures", "incoming_w", "incoming_r");
  private static final List<String> CLOSURE_BODY_KEYS = List.of("kind", "id");
  private static final List<String> CASE_ALTERNATIVE_KEYS = List.of("kind", "index");
  private static final List<String> KIND_ONLY_KEYS = List.of("kind");
  private static final List<String> CAPTURE_MAP_KEYS = List.of("source", "physical");
  private static final List<String> PHYSICAL_KEYS = List.of("id", "rep");
  private static final List<String> LOCAL_KEY_REQUIRED =
      List.of("entity", "name", "ns", "ord");
  private static final List<String> LOCAL_KEY_ALLOWED =
      List.of("entity", "name", "ns", "ord", "parent");

  /** Strict parser for the optional nonempty envelope array. */
  public static List<LocalFunctionInfoContext> parse(Object value) {
    List<Object> rows = ModuleEnvelopeMain.EnvelopeJson.arr(value, "local_function_infos");
    if (rows.isEmpty()) throw refused("local_function_infos must be omitted when empty");
    List<LocalFunctionInfoContext> contexts = new ArrayList<>(rows.size());
    Set<Integer> labels = new HashSet<>(rows.size() * 2 + 1);
    Set<OwnerLocal> localIds = new HashSet<>(rows.size() * 2 + 1);
    Set<OwnerPath> sourcePaths = new HashSet<>(rows.size() * 2 + 1);
    Map<FinishedModuleReplay.Binding, Integer> lastLabel = new LinkedHashMap<>(rows.size() * 2 + 1);
    Map<FinishedModuleReplay.Binding, Integer> ownerCounts = new LinkedHashMap<>(rows.size() * 2 + 1);
    for (int i = 0; i < rows.size(); i++) {
      String where = "local_function_infos[" + i + "]";
      Map<String, Object> row = ModuleEnvelopeMain.EnvelopeJson.obj(rows.get(i), where);
      ModuleEnvelopeMain.EnvelopeJson.exactKeys(row, ROW_REQUIRED, where);
      FinishedModuleReplay.Binding owner = binding(row.get("owner"), where + ".owner");
      PrivateInfoContext.LocalKey id = localKey(row.get("id"), where + ".id");
      List<PathStep> path = path(row.get("path"), where + ".path");
      int label = ModuleEnvelopeMain.EnvelopeJson.num(row.get("label"), where + ".label");
      int infoIndex = ModuleEnvelopeMain.EnvelopeJson.num(row.get("info_index"), where + ".info_index");
      int formalArity = ModuleEnvelopeMain.EnvelopeJson.num(row.get("formal_arity"), where + ".formal_arity");
      List<String> formalReps = strings(row.get("formal_reps"), where + ".formal_reps");
      List<String> resultReps = strings(row.get("result_reps"), where + ".result_reps");
      List<PrivateInfoContext.LocalKey> sourceCaptures = localIds(row.get("source_captures"),
          where + ".source_captures");
      List<CaptureMap> captureMap = captureMap(row.get("capture_map"), where + ".capture_map");
      List<PhysicalCapture> physical = physicalCaptures(row.get("physical_captures"),
          where + ".physical_captures");
      int incomingW = ModuleEnvelopeMain.EnvelopeJson.num(row.get("incoming_w"), where + ".incoming_w");
      int incomingR = ModuleEnvelopeMain.EnvelopeJson.num(row.get("incoming_r"), where + ".incoming_r");
      LocalFunctionInfoContext context = new LocalFunctionInfoContext(owner, id, path, label,
          infoIndex, formalArity, formalReps, resultReps, sourceCaptures, captureMap,
          physical, incomingW, incomingR);
      if (!labels.add(label)) throw refused("local Function Info labels are duplicated");
      if (!localIds.add(new OwnerLocal(owner, id))) throw refused("local Function local IDs are duplicated");
      if (!sourcePaths.add(new OwnerPath(owner, path))) throw refused("local Function source path is duplicated");
      Integer previous = lastLabel.put(owner, label);
      int ownerCount = ownerCounts.merge(owner, 1, Integer::sum);
      if (ownerCount > 256) throw refused("local function owner exceeds 256 source rows");
      if (previous != null && label <= previous) {
        throw refused("local Function labels do not follow strict source preorder");
      }
      contexts.add(context);
    }
    return List.copyOf(contexts);
  }

  private static List<PathStep> path(Object value, String where) {
    List<Object> raw = ModuleEnvelopeMain.EnvelopeJson.arr(value, where);
    List<PathStep> out = new ArrayList<>(raw.size());
    for (int i = 0; i < raw.size(); i++) {
      String at = where + "[" + i + "]";
      Map<String, Object> row = ModuleEnvelopeMain.EnvelopeJson.obj(raw.get(i), at);
      String kind = ModuleEnvelopeMain.EnvelopeJson.str(
          ModuleEnvelopeMain.EnvelopeJson.req(row, "kind", at), at + ".kind");
      if (kind.equals("closure_body")) {
        ModuleEnvelopeMain.EnvelopeJson.exactKeys(row, CLOSURE_BODY_KEYS, at);
        out.add(new PathStep(kind, localKey(row.get("id"), at + ".id"), null));
      } else if (kind.equals("case_alternative")) {
        ModuleEnvelopeMain.EnvelopeJson.exactKeys(row, CASE_ALTERNATIVE_KEYS, at);
        out.add(new PathStep(kind, null,
            ModuleEnvelopeMain.EnvelopeJson.num(row.get("index"), at + ".index")));
      } else {
        ModuleEnvelopeMain.EnvelopeJson.exactKeys(row, KIND_ONLY_KEYS, at);
        out.add(new PathStep(kind, null, null));
      }
    }
    return List.copyOf(out);
  }

  private static List<CaptureMap> captureMap(Object value, String where) {
    List<Object> raw = ModuleEnvelopeMain.EnvelopeJson.arr(value, where);
    List<CaptureMap> out = new ArrayList<>(raw.size());
    for (int i = 0; i < raw.size(); i++) {
      String at = where + "[" + i + "]";
      Map<String, Object> row = ModuleEnvelopeMain.EnvelopeJson.obj(raw.get(i), at);
      ModuleEnvelopeMain.EnvelopeJson.exactKeys(row, CAPTURE_MAP_KEYS, at);
      out.add(new CaptureMap(localKey(row.get("source"), at + ".source"),
          localIds(row.get("physical"), at + ".physical")));
    }
    return List.copyOf(out);
  }

  private static List<PhysicalCapture> physicalCaptures(Object value, String where) {
    List<Object> raw = ModuleEnvelopeMain.EnvelopeJson.arr(value, where);
    List<PhysicalCapture> out = new ArrayList<>(raw.size());
    for (int i = 0; i < raw.size(); i++) {
      String at = where + "[" + i + "]";
      Map<String, Object> row = ModuleEnvelopeMain.EnvelopeJson.obj(raw.get(i), at);
      ModuleEnvelopeMain.EnvelopeJson.exactKeys(row, PHYSICAL_KEYS, at);
      out.add(new PhysicalCapture(localKey(row.get("id"), at + ".id"),
          ModuleEnvelopeMain.EnvelopeJson.str(row.get("rep"), at + ".rep")));
    }
    return List.copyOf(out);
  }

  private static List<PrivateInfoContext.LocalKey> localIds(Object value, String where) {
    List<Object> raw = ModuleEnvelopeMain.EnvelopeJson.arr(value, where);
    List<PrivateInfoContext.LocalKey> out = new ArrayList<>(raw.size());
    for (int i = 0; i < raw.size(); i++) out.add(localKey(raw.get(i), where + "[" + i + "]"));
    return List.copyOf(out);
  }

  private static List<String> strings(Object value, String where) {
    List<Object> raw = ModuleEnvelopeMain.EnvelopeJson.arr(value, where);
    return raw.stream().map(item -> ModuleEnvelopeMain.EnvelopeJson.str(item, where + "[]")).toList();
  }

  private static PrivateInfoContext.LocalKey localKey(Object value, String where) {
    Map<String, Object> raw = ModuleEnvelopeMain.EnvelopeJson.obj(value, where);
    ModuleEnvelopeMain.EnvelopeJson.exactKeys(raw, LOCAL_KEY_REQUIRED, where,
        LOCAL_KEY_ALLOWED);
    return new PrivateInfoContext.LocalKey(
        ModuleEnvelopeMain.EnvelopeJson.str(raw.get("entity"), where + ".entity"),
        ModuleEnvelopeMain.EnvelopeJson.str(raw.get("ns"), where + ".ns"),
        ModuleEnvelopeMain.EnvelopeJson.str(raw.get("name"), where + ".name"),
        ModuleEnvelopeMain.EnvelopeJson.num(raw.get("ord"), where + ".ord"),
        raw.containsKey("parent")
            ? ModuleEnvelopeMain.EnvelopeJson.str(raw.get("parent"), where + ".parent") : null);
  }

  private static FinishedModuleReplay.Binding binding(Object value, String where) {
    return LexicalInfoContext.parseBindingIdentity(value, where);
  }

  private record OwnerLocal(FinishedModuleReplay.Binding owner, PrivateInfoContext.LocalKey local) {}
  private record OwnerPath(FinishedModuleReplay.Binding owner, List<PathStep> path) {}

  private static FinishedModuleReplay.FinishedRefused refused(String message) {
    return new FinishedModuleReplay.FinishedRefused(message);
  }
}
