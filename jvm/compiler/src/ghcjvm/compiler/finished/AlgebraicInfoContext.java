// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/** Typed source ownership and path metadata for the bounded algebraic Function profile. */
public record AlgebraicInfoContext(
    FinishedModuleReplay.Binding owner,
    int label,
    int infoIndex,
    List<PathStep> path,
    Role role) {

  /** Typed AST path edge; case-alternative edges carry their source-list index. */
  public record PathStep(String kind, Integer index) {
    public PathStep {
      Objects.requireNonNull(kind, "algebraicInfo.path.kind");
      boolean alternative = kind.equals("case_alternative");
      if (alternative != (index != null)
          || (alternative && (index < 0 || index > 1))
          || !(kind.equals("let_rhs") || kind.equals("let_tail")
              || kind.equals("case_scrutinee") || alternative)) {
        throw refused("algebraic path step has an unsupported kind or index");
      }
    }
  }

  /** One captured lifted source local. */
  public record Capture(PrivateInfoContext.LocalKey id, String rep) {
    public Capture {
      Objects.requireNonNull(id, "algebraicInfo.capture.id");
      Objects.requireNonNull(rep, "algebraicInfo.capture.rep");
      if (!rep.equals("lifted")) throw refused("algebraic constructor thunk capture must be lifted");
    }
  }

  /** Algebraic local thunk or the owner's one case resume point. */
  public sealed interface Role permits Thunk, Resume {}

  /** A source local thunk; source arity is zero, with captured lifted refs in its runtime Info. */
  public record Thunk(
      PrivateInfoContext.LocalKey local,
      int sourceArity,
      List<Capture> captures) implements Role {
    public Thunk {
      Objects.requireNonNull(local, "algebraicInfo.thunk.local");
      Objects.requireNonNull(captures, "algebraicInfo.thunk.captures");
      captures = List.copyOf(captures);
      if (sourceArity != 0 || captures.isEmpty() || captures.size() > 2) {
        throw refused("algebraic thunk requires source arity zero and one or two captures");
      }
      Set<PrivateInfoContext.LocalKey> distinct = new HashSet<>();
      for (Capture capture : captures) {
        if (capture.id().equals(local) || !distinct.add(capture.id())) {
          throw refused("algebraic thunk captures its binder or repeats a local");
        }
      }
    }

    public int captureRefs() { return captures.size(); }
  }

  /** A nested algebraic case continuation with one lifted incoming result and no saved locals. */
  public record Resume(int entryLabel, List<String> incoming, List<String> saved) implements Role {
    public Resume {
      Objects.requireNonNull(incoming, "algebraicInfo.resume.incoming");
      Objects.requireNonNull(saved, "algebraicInfo.resume.saved");
      incoming = List.copyOf(incoming);
      saved = List.copyOf(saved);
      if (entryLabel < 0 || !incoming.equals(List.of("lifted")) || !saved.isEmpty()) {
        throw refused("algebraic resume requires one lifted input and no saved locals");
      }
    }
  }

  public AlgebraicInfoContext {
    Objects.requireNonNull(owner, "algebraicInfo.owner");
    Objects.requireNonNull(path, "algebraicInfo.path");
    Objects.requireNonNull(role, "algebraicInfo.role");
    if (!owner.entity().equals("binding") || !owner.ns().equals("v")
        || owner.unit().isBlank() || owner.module().isBlank() || owner.name().isBlank()
        || (owner.ord() != null && owner.ord() < 0)
        || (owner.parent() != null && owner.parent().isBlank())) {
      throw refused("algebraic info owner is not a full public value-binding identity");
    }
    path = List.copyOf(path);
    if (path.stream().anyMatch(Objects::isNull) || label < 0 || infoIndex < 0 || label != infoIndex) {
      throw refused("algebraic info path or label/index is invalid");
    }
  }

  /** Parses the nonempty, exact-key envelope rows for this context profile. */
  public static List<AlgebraicInfoContext> parse(Object value) {
    List<Object> rows = ModuleEnvelopeMain.EnvelopeJson.arr(value, "algebraic_infos");
    if (rows.isEmpty()) throw refused("algebraic_infos must be nonempty when selected");
    List<AlgebraicInfoContext> contexts = new ArrayList<>(rows.size());
    Set<Integer> labels = new HashSet<>();
    Set<OwnerPath> paths = new HashSet<>();
    Set<OwnerLocal> locals = new HashSet<>();
    for (int i = 0; i < rows.size(); i++) {
      String where = "algebraic_infos[" + i + "]";
      Map<String, Object> row = ModuleEnvelopeMain.EnvelopeJson.obj(rows.get(i), where);
      String role = ModuleEnvelopeMain.EnvelopeJson.str(
          ModuleEnvelopeMain.EnvelopeJson.req(row, "role", where), where + ".role");
      Role parsedRole;
      switch (role) {
        case "thunk" -> {
          exactKeys(row, List.of("owner", "label", "info_index", "path", "role",
              "local", "source_arity", "captures"), where);
          PrivateInfoContext.LocalKey local = localKey(row.get("local"), where + ".local");
          int sourceArity = ModuleEnvelopeMain.EnvelopeJson.num(row.get("source_arity"), where + ".source_arity");
          List<Capture> captures = captures(row.get("captures"), where + ".captures");
          parsedRole = new Thunk(local, sourceArity, captures);
        }
        case "resume" -> {
          exactKeys(row, List.of("owner", "label", "info_index", "path", "role",
              "entry_label", "incoming", "saved"), where);
          int entryLabel = ModuleEnvelopeMain.EnvelopeJson.num(row.get("entry_label"), where + ".entry_label");
          List<String> incoming = strings(row.get("incoming"), where + ".incoming");
          List<String> saved = strings(row.get("saved"), where + ".saved");
          parsedRole = new Resume(entryLabel, incoming, saved);
        }
        default -> throw refused(where + ".role is unsupported: " + role);
      }
      FinishedModuleReplay.Binding owner = binding(row.get("owner"), where + ".owner");
      List<PathStep> path = path(row.get("path"), where + ".path");
      int label = ModuleEnvelopeMain.EnvelopeJson.num(row.get("label"), where + ".label");
      int infoIndex = ModuleEnvelopeMain.EnvelopeJson.num(row.get("info_index"), where + ".info_index");
      AlgebraicInfoContext context = new AlgebraicInfoContext(owner, label, infoIndex, path, parsedRole);
      if (!labels.add(label)) throw refused("algebraic info labels are duplicated");
      if (!paths.add(new OwnerPath(owner, path))) throw refused("algebraic owner/path is duplicated");
      if (parsedRole instanceof Thunk thunk && !locals.add(new OwnerLocal(owner, thunk.local()))) {
        throw refused("algebraic thunk local binder is duplicated for its owner");
      }
      contexts.add(context);
    }
    return List.copyOf(contexts);
  }

  /** Checks source preorder, one public FUNCTION owner, and private label placement. */
  public static void validatePlacement(
      List<AlgebraicInfoContext> contexts,
      Map<FinishedModuleReplay.Binding, Integer> publicEntryIndices) {
    Objects.requireNonNull(contexts, "algebraicInfo.contexts");
    Objects.requireNonNull(publicEntryIndices, "algebraicInfo.publicEntryIndices");
    if (contexts.isEmpty()) throw refused("algebraic_infos must be nonempty when selected");
    Map<FinishedModuleReplay.Binding, Integer> owners = new LinkedHashMap<>(publicEntryIndices);
    if (owners.size() != 1) throw refused("algebraic profile requires exactly one public FUNCTION owner");
    var owner = owners.entrySet().iterator().next();
    FinishedModuleReplay.Binding binding = owner.getKey();
    int publicLabel = owner.getValue();
    if (publicLabel < 0) throw refused("algebraic public entry label is negative");
    List<AlgebraicInfoContext> expected = contexts.stream()
        .sorted((left, right) -> comparePaths(left.path(), right.path())).toList();
    if (!contexts.equals(expected)) throw refused("algebraic infos are not in source preorder");
    for (AlgebraicInfoContext context : contexts) {
      if (!context.owner().equals(binding)) throw refused("algebraic context has a foreign owner");
    }
    if (contexts.size() != 4 || !(contexts.get(0).role() instanceof Resume resume)
        || !contexts.get(0).path().isEmpty() || resume.entryLabel() != publicLabel) {
      throw refused("algebraic Function profile requires its public-entry case resume");
    }
    List<AlgebraicInfoContext> thunks = contexts.stream()
        .filter(context -> context.role() instanceof Thunk).toList();
    if (thunks.size() != 3 || thunks.stream().filter(c -> ((Thunk) c.role()).captureRefs() == 2).count() != 1
        || thunks.stream().filter(c -> ((Thunk) c.role()).captureRefs() == 1).count() != 2) {
      throw refused("algebraic Function profile requires one R2 and two R1 local thunks");
    }
    for (int i = 0; i < contexts.size(); i++) {
      if (contexts.get(i).label() != publicLabel + i + 1) {
        throw refused("algebraic private labels must follow the owner entry in dense source order");
      }
    }
  }

  /** Derives the one public entry from supplied methods, excluding private algebraic labels. */
  public static Map<FinishedModuleReplay.Binding, Integer> publicEntryIndices(
      List<AlgebraicInfoContext> contexts,
      List<FinishedModuleReplay.FinishedMethod> methods) {
    Map<FinishedModuleReplay.Binding, Set<Integer>> privateLabels = new LinkedHashMap<>();
    for (AlgebraicInfoContext context : contexts) {
      privateLabels.computeIfAbsent(context.owner(), ignored -> new HashSet<>()).add(context.label());
    }
    Map<FinishedModuleReplay.Binding, Integer> result = new LinkedHashMap<>();
    for (FinishedModuleReplay.Binding owner : privateLabels.keySet()) {
      List<FinishedModuleReplay.MethodInfo> publicInfos = methods.stream()
          .filter(method -> method.binding().equals(owner))
          .flatMap(method -> method.infos().stream())
          .filter(info -> !privateLabels.get(owner).contains(info.index()))
          .toList();
      if (publicInfos.size() != 1) throw refused("algebraic owner needs one public lifted FUNCTION entry");
      FinishedModuleReplay.MethodInfo info = publicInfos.getFirst();
      if (info.kind() != FinishedModuleReplay.InfoKind.FUNCTION || info.formalArity() != 1
          || info.incomingW() != 0 || info.incomingR() != 1 || info.savedW() != 0
          || info.savedR() != 0 || info.captureWordsFullWidth()) {
        throw refused("algebraic public owner must be a one-reference FUNCTION entry");
      }
      result.put(owner, info.index());
    }
    return Map.copyOf(result);
  }

  /** Finds every source-owned algebraic method; each row must match one singleton Info method. */
  public static Set<Integer> methodPositions(List<AlgebraicInfoContext> contexts,
      List<FinishedModuleReplay.FinishedMethod> methods) {
    Set<Integer> positions = new HashSet<>();
    for (AlgebraicInfoContext context : contexts) {
      int found = -1;
      for (int i = 0; i < methods.size(); i++) {
        FinishedModuleReplay.FinishedMethod method = methods.get(i);
        if (method.binding().equals(context.owner())
            && method.name().equals("b" + context.label())
            && method.infos().size() == 1
            && method.infos().getFirst().index() == context.infoIndex()) {
          if (found >= 0) throw refused("algebraic Info method is ambiguous at label " + context.label());
          found = i;
        }
      }
      if (found < 0 || !positions.add(found)) {
        throw refused("algebraic Info method is missing or duplicated at label " + context.label());
      }
    }
    return Set.copyOf(positions);
  }

  static int comparePaths(List<PathStep> left, List<PathStep> right) {
    int shared = Math.min(left.size(), right.size());
    for (int i = 0; i < shared; i++) {
      PathStep a = left.get(i), b = right.get(i);
      int rank = Integer.compare(rank(a.kind()), rank(b.kind()));
      if (rank != 0) return rank;
      int index = Integer.compare(a.index() == null ? -1 : a.index(), b.index() == null ? -1 : b.index());
      if (index != 0) return index;
    }
    return Integer.compare(left.size(), right.size());
  }

  private static int rank(String kind) {
    return switch (kind) {
      case "case_scrutinee" -> 0;
      case "case_alternative" -> 1;
      case "let_rhs" -> 2;
      case "let_tail" -> 3;
      default -> throw refused("unsupported algebraic path step " + kind);
    };
  }

  private static List<Capture> captures(Object value, String where) {
    List<Object> rows = ModuleEnvelopeMain.EnvelopeJson.arr(value, where);
    List<Capture> captures = new ArrayList<>(rows.size());
    for (int i = 0; i < rows.size(); i++) {
      String at = where + "[" + i + "]";
      Map<String, Object> row = ModuleEnvelopeMain.EnvelopeJson.obj(rows.get(i), at);
      exactKeys(row, List.of("id", "rep"), at);
      captures.add(new Capture(localKey(row.get("id"), at + ".id"),
          ModuleEnvelopeMain.EnvelopeJson.str(row.get("rep"), at + ".rep")));
    }
    return List.copyOf(captures);
  }

  private static PrivateInfoContext.LocalKey localKey(Object value, String where) {
    Map<String, Object> row = ModuleEnvelopeMain.EnvelopeJson.obj(value, where);
    exactKeys(row, List.of("entity", "name", "ns", "ord"), where,
        List.of("entity", "name", "ns", "ord", "parent"));
    String parent = row.containsKey("parent")
        ? ModuleEnvelopeMain.EnvelopeJson.nonEmpty(
            ModuleEnvelopeMain.EnvelopeJson.str(row.get("parent"), where + ".parent"), where + ".parent")
        : null;
    return new PrivateInfoContext.LocalKey(
        ModuleEnvelopeMain.EnvelopeJson.nonEmpty(ModuleEnvelopeMain.EnvelopeJson.str(row.get("entity"), where + ".entity"), where + ".entity"),
        ModuleEnvelopeMain.EnvelopeJson.nonEmpty(ModuleEnvelopeMain.EnvelopeJson.str(row.get("ns"), where + ".ns"), where + ".ns"),
        ModuleEnvelopeMain.EnvelopeJson.nonEmpty(ModuleEnvelopeMain.EnvelopeJson.str(row.get("name"), where + ".name"), where + ".name"),
        ModuleEnvelopeMain.EnvelopeJson.num(row.get("ord"), where + ".ord"), parent);
  }

  private static FinishedModuleReplay.Binding binding(Object value, String where) {
    Map<String, Object> row = ModuleEnvelopeMain.EnvelopeJson.obj(value, where);
    ModuleEnvelopeMain.EnvelopeJson.exactKeys(row,
        List.of("entity", "module", "name", "ns", "unit"), where,
        List.of("entity", "module", "name", "ns", "ord", "parent", "unit"));
    Integer ordinal = row.containsKey("ord")
        ? ModuleEnvelopeMain.EnvelopeJson.num(row.get("ord"), where + ".ord") : null;
    String parent = row.containsKey("parent")
        ? ModuleEnvelopeMain.EnvelopeJson.str(row.get("parent"), where + ".parent") : null;
    FinishedModuleReplay.Binding id = new FinishedModuleReplay.Binding(
        ModuleEnvelopeMain.EnvelopeJson.nonEmpty(ModuleEnvelopeMain.EnvelopeJson.str(row.get("entity"), where + ".entity"), where + ".entity"),
        ModuleEnvelopeMain.EnvelopeJson.nonEmpty(ModuleEnvelopeMain.EnvelopeJson.str(row.get("unit"), where + ".unit"), where + ".unit"),
        ModuleEnvelopeMain.EnvelopeJson.nonEmpty(ModuleEnvelopeMain.EnvelopeJson.str(row.get("module"), where + ".module"), where + ".module"),
        ModuleEnvelopeMain.EnvelopeJson.nonEmpty(ModuleEnvelopeMain.EnvelopeJson.str(row.get("name"), where + ".name"), where + ".name"),
        ModuleEnvelopeMain.EnvelopeJson.nonEmpty(ModuleEnvelopeMain.EnvelopeJson.str(row.get("ns"), where + ".ns"), where + ".ns"),
        ordinal, parent);
    if (!id.entity().equals("binding") || !id.ns().equals("v")) {
      throw refused(where + " is not a full public value-binding identity");
    }
    return id;
  }

  private static List<PathStep> path(Object value, String where) {
    List<Object> rows = ModuleEnvelopeMain.EnvelopeJson.arr(value, where);
    List<PathStep> path = new ArrayList<>(rows.size());
    for (int i = 0; i < rows.size(); i++) {
      String at = where + "[" + i + "]";
      Map<String, Object> row = ModuleEnvelopeMain.EnvelopeJson.obj(rows.get(i), at);
      String kind = ModuleEnvelopeMain.EnvelopeJson.str(
          ModuleEnvelopeMain.EnvelopeJson.req(row, "kind", at), at + ".kind");
      if (kind.equals("case_alternative")) {
        exactKeys(row, List.of("kind", "index"), at);
        path.add(new PathStep(kind, ModuleEnvelopeMain.EnvelopeJson.num(row.get("index"), at + ".index")));
      } else {
        exactKeys(row, List.of("kind"), at);
        path.add(new PathStep(kind, null));
      }
    }
    return List.copyOf(path);
  }

  private static List<String> strings(Object value, String where) {
    List<Object> rows = ModuleEnvelopeMain.EnvelopeJson.arr(value, where);
    List<String> values = new ArrayList<>(rows.size());
    for (int i = 0; i < rows.size(); i++) {
      values.add(ModuleEnvelopeMain.EnvelopeJson.str(rows.get(i), where + "[" + i + "]"));
    }
    return List.copyOf(values);
  }

  private static void exactKeys(Map<String, Object> row, List<String> required, String where) {
    ModuleEnvelopeMain.EnvelopeJson.exactKeys(row, required, where);
  }

  private static void exactKeys(Map<String, Object> row, List<String> required,
      String where, List<String> optional) {
    ModuleEnvelopeMain.EnvelopeJson.exactKeys(row, required, where, optional);
  }

  private static FinishedModuleReplay.FinishedRefused refused(String message) {
    return new FinishedModuleReplay.FinishedRefused(message);
  }

  private record OwnerPath(FinishedModuleReplay.Binding owner, List<PathStep> path) {}
  private record OwnerLocal(FinishedModuleReplay.Binding owner, PrivateInfoContext.LocalKey local) {}
}
