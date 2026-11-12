// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/** Typed source identity, placement, and stack geometry for lexical finished infos. */
public record LexicalInfoContext(
    FinishedModuleReplay.Binding owner,
    List<Integer> path,
    int label,
    int infoIndex,
    Role role,
    PrivateInfoContext.LocalKey functionId) {

  /** Exact local representation vocabulary carried by lexical context rows. */
  public enum Rep {
    INT("int"), LIFTED("lifted");

    private final String wireName;

    Rep(String wireName) { this.wireName = wireName; }

    public String wireName() { return wireName; }

    static Rep parse(Object value, String where) {
      String name = ModuleEnvelopeMain.EnvelopeJson.str(value, where);
      return switch (name) {
        case "int" -> INT;
        case "lifted" -> LIFTED;
        default -> throw refused(where + " has unsupported representation " + name);
      };
    }
  }

  /** One source local and its compiler-recorded representation. */
  public record Slot(PrivateInfoContext.LocalKey id, Rep rep) {
    public Slot {
      Objects.requireNonNull(id, "lexicalInfo.slot.id");
      Objects.requireNonNull(rep, "lexicalInfo.slot.rep");
    }
  }

  /** Role-specific validated geometry. */
  public sealed interface Role permits Thunk, Resume {}

  /** A local thunk entry; source arity is zero, factory arity comes from its captures. */
  public record Thunk(
      PrivateInfoContext.LocalKey local,
      int sourceArity,
      List<Slot> captures) implements Role {
    public Thunk {
      Objects.requireNonNull(local, "lexicalInfo.thunk.local");
      Objects.requireNonNull(captures, "lexicalInfo.thunk.captures");
      captures = List.copyOf(captures);
      if (sourceArity != 0) throw refused("lexical thunk source_arity must be zero");
      checkSlots(captures, "lexical thunk captures");
    }

    /** Runtime thunk factory formal arity is the number of captured lanes. */
    public int factoryFormalArity() { return captures.size(); }

    public int captureWords() { return count(captures, Rep.INT); }

    public int captureRefs() { return count(captures, Rep.LIFTED); }
  }

  /**
   * A nested case resume entry with one lifted incoming result. Its {@code entryLabel} names the
   * containing logical function or thunk, not necessarily this resume's physical Info label.
   */
  public record Resume(
      int entryLabel,
      List<Rep> incoming,
      List<Slot> saved) implements Role {
    public Resume {
      Objects.requireNonNull(incoming, "lexicalInfo.resume.incoming");
      Objects.requireNonNull(saved, "lexicalInfo.resume.saved");
      incoming = List.copyOf(incoming);
      saved = List.copyOf(saved);
      if (entryLabel < 0) throw refused("lexical resume entry_label is negative");
      if (!incoming.equals(List.of(Rep.LIFTED))) {
        throw refused("lexical resume incoming must be exactly one lifted value");
      }
      checkSlots(saved, "lexical resume saved values");
    }

    public int incomingWords() { return 0; }

    public int incomingRefs() { return 1; }

    public int savedWords() { return count(saved, Rep.INT); }

    public int savedRefs() { return count(saved, Rep.LIFTED); }
  }

  public LexicalInfoContext {
    Objects.requireNonNull(owner, "lexicalInfo.owner");
    Objects.requireNonNull(path, "lexicalInfo.path");
    Objects.requireNonNull(role, "lexicalInfo.role");
    if (functionId != null && (!functionId.entity().equals("binding")
        || !functionId.ns().equals("v"))) {
      throw refused("lexical info function_id is not a local value-binding identity");
    }
    if (!owner.entity().equals("binding") || !owner.ns().equals("v")
        || owner.unit().isBlank() || owner.module().isBlank() || owner.name().isBlank()
        || (owner.ord() != null && owner.ord() < 0)
        || (owner.parent() != null && owner.parent().isBlank())) {
      throw refused("lexical info owner is not a full public value-binding identity");
    }
    path = List.copyOf(path);
    if (path.stream().anyMatch(index -> index == null || (index != 0 && index != 1))) {
      throw refused("lexical info path must contain only binary child indices");
    }
    if (label < 0 || infoIndex < 0 || label != infoIndex) {
      throw refused("lexical info label and info_index must be equal nonnegative integers");
    }
  }

  /** Parse nonempty role-tagged lexical_infos using the native codec's exact key sets. */
  public static List<LexicalInfoContext> parse(Object value) {
    List<Object> rows = ModuleEnvelopeMain.EnvelopeJson.arr(value, "lexical_infos");
    if (rows.isEmpty()) throw refused("lexical_infos must be nonempty when selected");
    List<LexicalInfoContext> contexts = new ArrayList<>(rows.size());
    Set<Integer> labels = new HashSet<>();
    Set<SourcePath> sourcePaths = new HashSet<>();
    Set<OwnerLocal> localBinders = new HashSet<>();
    for (int i = 0; i < rows.size(); i++) {
      String where = "lexical_infos[" + i + "]";
      Map<String, Object> row = ModuleEnvelopeMain.EnvelopeJson.obj(rows.get(i), where);
      String roleName = ModuleEnvelopeMain.EnvelopeJson.str(
          ModuleEnvelopeMain.EnvelopeJson.req(row, "role", where), where + ".role");
      Role role;
      List<String> allowed = new ArrayList<>(List.of("owner", "label", "info_index", "path",
          "role", "function_id"));
      switch (roleName) {
        case "thunk" -> {
          exactKeys(row,
              List.of("owner", "label", "info_index", "path", "role", "local",
                  "source_arity", "captures"), where, allowedWith(allowed,
                  "local", "source_arity", "captures"));
          PrivateInfoContext.LocalKey local = localKey(row.get("local"), where + ".local");
          int sourceArity = ModuleEnvelopeMain.EnvelopeJson.num(row.get("source_arity"),
              where + ".source_arity");
          List<Slot> captures = slots(row.get("captures"), where + ".captures");
          role = new Thunk(local, sourceArity, captures);
        }
        case "resume" -> {
          exactKeys(row,
              List.of("owner", "label", "info_index", "path", "role", "entry_label",
                  "incoming", "saved"), where, allowedWith(allowed,
                  "entry_label", "incoming", "saved"));
          int entryLabel = ModuleEnvelopeMain.EnvelopeJson.num(row.get("entry_label"),
              where + ".entry_label");
          List<Rep> incoming = reps(row.get("incoming"), where + ".incoming");
          List<Slot> saved = slots(row.get("saved"), where + ".saved");
          role = new Resume(entryLabel, incoming, saved);
        }
        default -> throw refused(where + ".role is unsupported: " + roleName);
      }
      FinishedModuleReplay.Binding owner = binding(row.get("owner"), where + ".owner");
      List<Integer> path = path(row.get("path"), where + ".path");
      int label = ModuleEnvelopeMain.EnvelopeJson.num(row.get("label"), where + ".label");
      int infoIndex = ModuleEnvelopeMain.EnvelopeJson.num(
          row.get("info_index"), where + ".info_index");
      PrivateInfoContext.LocalKey functionId = row.containsKey("function_id")
          ? localKey(row.get("function_id"), where + ".function_id") : null;
      LexicalInfoContext context =
          new LexicalInfoContext(owner, path, label, infoIndex, role, functionId);
      if (!labels.add(label)) throw refused("lexical info labels are duplicated");
      if (!sourcePaths.add(new SourcePath(owner, functionId, path))) {
        throw refused("lexical info source owner/function/path is duplicated");
      }
      if (role instanceof Thunk thunk
          && !localBinders.add(new OwnerLocal(owner, functionId, thunk.local()))) {
        throw refused("lexical thunk local binder is duplicated for its owner and function");
      }
      contexts.add(context);
    }
    return List.copyOf(contexts);
  }

  private static List<String> allowedWith(List<String> allowed, String... extra) {
    List<String> out = new ArrayList<>(allowed);
    out.addAll(List.of(extra));
    return List.copyOf(out);
  }

  static String anchorKey(PrivateInfoContext.LocalKey functionId) {
    if (functionId == null) return "";
    return "binding/v/" + functionId.name() + "/" + functionId.ord() + "/"
        + (functionId.parent() == null ? "" : functionId.parent());
  }

  /** Cross-check source preorder, dense placement, and each resume's owning entry. */
  public static void validatePlacement(
      List<LexicalInfoContext> contexts,
      Map<FinishedModuleReplay.Binding, Integer> publicEntryIndices) {
    validatePlacement(contexts, publicEntryIndices, Map.of());
  }

  /**
   * Placement with validated local-function labels reserved per owner. The
   * lexical label vector skips exactly the supplied same-owner local labels:
   * locals sit dense after the owner's unanchored lexical range and anchored
   * member rows follow the locals. Callers pass labels already validated by
   * {@code LocalFunctionFinishedChecks}; arbitrary holes are still refused.
   */
  public static void validatePlacement(
      List<LexicalInfoContext> contexts,
      Map<FinishedModuleReplay.Binding, Integer> publicEntryIndices,
      Map<FinishedModuleReplay.Binding, Set<Integer>> localFunctionLabelsByOwner) {
    Objects.requireNonNull(contexts, "lexicalInfo.contexts");
    Objects.requireNonNull(publicEntryIndices, "lexicalInfo.publicEntryIndices");
    Objects.requireNonNull(localFunctionLabelsByOwner, "lexicalInfo.localFunctionLabels");
    if (contexts.isEmpty()) throw refused("lexical_infos must be nonempty when selected");
    Map<FinishedModuleReplay.Binding, Integer> ownerOrder = new LinkedHashMap<>();
    Set<Integer> publicLabels = new HashSet<>();
    for (var entry : publicEntryIndices.entrySet()) {
      FinishedModuleReplay.Binding owner = Objects.requireNonNull(entry.getKey(), "public owner");
      Integer index = Objects.requireNonNull(entry.getValue(), "public info index");
      if (index < 0 || !publicLabels.add(index)) {
        throw refused("public entry labels are negative or duplicated");
      }
      ownerOrder.put(owner, index);
    }
    for (LexicalInfoContext context : contexts) {
      if (!ownerOrder.containsKey(context.owner())) {
        throw refused("lexical info owner is absent from public entry inventory");
      }
    }
    List<LexicalInfoContext> expectedOrder = contexts.stream()
        .sorted(Comparator.comparingInt((LexicalInfoContext c) -> ownerOrder.get(c.owner()))
            .thenComparing(c -> anchorKey(c.functionId()))
            .thenComparing(LexicalInfoContext::path, LexicalInfoContext::comparePaths))
        .toList();
    if (!contexts.equals(expectedOrder)) {
      throw refused("lexical infos are not in public-owner source preorder");
    }
    Map<FinishedModuleReplay.Binding, List<LexicalInfoContext>> byOwner = new LinkedHashMap<>();
    for (LexicalInfoContext context : contexts) {
      byOwner.computeIfAbsent(context.owner(), ignored -> new ArrayList<>()).add(context);
    }
    List<Map.Entry<FinishedModuleReplay.Binding, Integer>> orderedOwners = ownerOrder.entrySet()
        .stream().sorted(Map.Entry.comparingByValue()).toList();
    for (int ownerAt = 0; ownerAt < orderedOwners.size(); ownerAt++) {
      var ownerEntry = orderedOwners.get(ownerAt);
      List<LexicalInfoContext> ownerRows = byOwner.getOrDefault(ownerEntry.getKey(), List.of());
      if (ownerRows.isEmpty()) continue;
      int expectedLabel = ownerEntry.getValue() + 1;
      Set<Integer> reservedLocals =
          localFunctionLabelsByOwner.getOrDefault(ownerEntry.getKey(), Set.of());
      for (LexicalInfoContext context : ownerRows) {
        while (reservedLocals.contains(expectedLabel)) expectedLabel++;
        if (context.label() != expectedLabel++) {
          throw refused("lexical info labels are not dense after their public owner entry");
        }
        if (context.role() instanceof Resume resume) {
          int parentLabel = ownerEntry.getValue();
          int parentPathLength = -1;
          for (LexicalInfoContext candidate : ownerRows) {
            if (candidate.role() instanceof Thunk
                && Objects.equals(candidate.functionId(), context.functionId())
                && isInThunkRhs(candidate.path(), context.path())
                && candidate.path().size() > parentPathLength) {
              parentPathLength = candidate.path().size();
              parentLabel = candidate.infoIndex();
            }
          }
          if (parentPathLength < 0 && context.functionId() != null) {
            // A function-owned resume with no in-thunk parent still names
            // a declared dispatch target for its owner: the owner entry
            // itself, or a reserved member-function label. Anything else
            // is a dangling reference to a foreign entry.
            if (resume.entryLabel() != parentLabel
                && !reservedLocals.contains(resume.entryLabel())) {
              throw refused("lexical resume entry_label does not name its containing entry");
            }
            continue;
          }
          if (resume.entryLabel() != parentLabel) {
            throw refused("lexical resume entry_label does not name its containing entry");
          }
        }
      }
      if (ownerAt + 1 < orderedOwners.size()) {
        int nextPublicIndex = orderedOwners.get(ownerAt + 1).getValue();
        if (expectedLabel > nextPublicIndex) {
          throw refused("lexical info block collides with the next public entry");
        }
      }
    }
  }

  /** Locate exact lexical methods and derive each owner's remaining public entry method. */
  public static Map<FinishedModuleReplay.Binding, Integer> publicEntryIndices(
      List<LexicalInfoContext> contexts,
      List<FinishedModuleReplay.FinishedMethod> methods) {
    return publicEntryIndices(contexts, methods, List.of());
  }

  /**
   * Public-entry discovery with validated local-function labels reserved per owner. The
   * declared local FUNCTION rows are exact typed source rows, not inferred entries: they
   * sit dense after the owner's lexical range and must not resolve as public entries.
   * An empty local list behaves exactly like the two-argument discovery.
   */
  public static Map<FinishedModuleReplay.Binding, Integer> publicEntryIndices(
      List<LexicalInfoContext> contexts,
      List<FinishedModuleReplay.FinishedMethod> methods,
      List<LocalFunctionInfoContext> localFunctions) {
    Objects.requireNonNull(localFunctions, "lexicalInfo.localFunctions");
    Map<FinishedModuleReplay.Binding, Set<Integer>> privateByOwner = new LinkedHashMap<>();
    for (LexicalInfoContext context : contexts) {
      privateByOwner.computeIfAbsent(context.owner(), ignored -> new HashSet<>())
          .add(context.label());
    }
    for (LocalFunctionInfoContext local : localFunctions) {
      Objects.requireNonNull(local, "lexicalInfo.localFunction");
      privateByOwner.computeIfAbsent(local.owner(), ignored -> new HashSet<>())
          .add(local.label());
    }
    methodPositions(contexts, methods);
    // A Java record is not proof that its private role matches a physical method.
    // Validate owner, FUNCTION kind, arity, capture banks and placement before hiding it.
    LocalFunctionFinishedChecks.validate(methods, localFunctions, contexts);
    Map<FinishedModuleReplay.Binding, Integer> publicEntries = new LinkedHashMap<>();
    for (FinishedModuleReplay.Binding owner : privateByOwner.keySet()) {
      Integer entry = null;
      for (FinishedModuleReplay.FinishedMethod method : methods) {
        if (!method.binding().equals(owner) || method.infos().size() != 1) continue;
        FinishedModuleReplay.MethodInfo info = method.infos().get(0);
        if (privateByOwner.get(owner).contains(info.index())) continue;
        if (info.kind() != FinishedModuleReplay.InfoKind.FUNCTION
            && info.kind() != FinishedModuleReplay.InfoKind.THUNK) continue;
        if (entry != null) {
          throw refused("lexical owner does not have one unambiguous public entry method");
        }
        entry = info.index();
      }
      if (entry == null) throw refused("lexical owner has no public entry method");
      publicEntries.put(owner, entry);
    }
    return Map.copyOf(publicEntries);
  }

  /** Resolve every lexical row to exactly one method position in envelope order. */
  public static Set<Integer> methodPositions(
      List<LexicalInfoContext> contexts,
      List<FinishedModuleReplay.FinishedMethod> methods) {
    Set<Integer> positions = new HashSet<>();
    Set<Integer> lexicalLabels = new HashSet<>();
    for (LexicalInfoContext context : contexts) {
      if (!lexicalLabels.add(context.label())) {
        throw refused("lexical method labels are duplicated");
      }
      int found = -1;
      for (int i = 0; i < methods.size(); i++) {
        FinishedModuleReplay.FinishedMethod method = methods.get(i);
        if (method.binding().equals(context.owner())
            && method.name().equals("b" + context.label())
            && method.infos().size() == 1
            && method.infos().get(0).index() == context.infoIndex()) {
          if (found >= 0) throw refused("lexical method placement is ambiguous");
          found = i;
        }
      }
      if (found < 0 || !positions.add(found)) {
        throw refused("lexical method placement is missing or duplicated");
      }
    }
    return Set.copyOf(positions);
  }

  private static int comparePaths(List<Integer> left, List<Integer> right) {
    int common = Math.min(left.size(), right.size());
    for (int i = 0; i < common; i++) {
      int order = Integer.compare(left.get(i), right.get(i));
      if (order != 0) return order;
    }
    return Integer.compare(left.size(), right.size());
  }

  private static boolean isInThunkRhs(List<Integer> letPath, List<Integer> path) {
    return path.size() > letPath.size()
        && path.subList(0, letPath.size()).equals(letPath)
        && path.get(letPath.size()) == 0;
  }

  private static List<Slot> slots(Object value, String where) {
    List<Object> raw = ModuleEnvelopeMain.EnvelopeJson.arr(value, where);
    List<Slot> slots = new ArrayList<>(raw.size());
    for (int i = 0; i < raw.size(); i++) {
      String at = where + "[" + i + "]";
      Map<String, Object> row = ModuleEnvelopeMain.EnvelopeJson.obj(raw.get(i), at);
      exactKeys(row, List.of("id", "rep"), at);
      slots.add(new Slot(localKey(row.get("id"), at + ".id"),
          Rep.parse(row.get("rep"), at + ".rep")));
    }
    return List.copyOf(slots);
  }

  private static List<Rep> reps(Object value, String where) {
    List<Object> raw = ModuleEnvelopeMain.EnvelopeJson.arr(value, where);
    List<Rep> reps = new ArrayList<>(raw.size());
    for (int i = 0; i < raw.size(); i++) reps.add(Rep.parse(raw.get(i), where + "[" + i + "]"));
    return List.copyOf(reps);
  }

  private static List<Integer> path(Object value, String where) {
    List<Object> raw = ModuleEnvelopeMain.EnvelopeJson.arr(value, where);
    List<Integer> path = new ArrayList<>(raw.size());
    for (int i = 0; i < raw.size(); i++) {
      int index = ModuleEnvelopeMain.EnvelopeJson.num(raw.get(i), where + "[" + i + "]");
      if (index < 0 || index > 1) throw refused(where + " entries must be 0 or 1");
      path.add(index);
    }
    return List.copyOf(path);
  }

  static FinishedModuleReplay.Binding parseBindingIdentity(Object value, String where) {
    return binding(value, where);
  }

  static List<Integer> parseBinaryPath(Object value, String where) {
    return path(value, where);
  }

  private static FinishedModuleReplay.Binding binding(Object value, String where) {
    Map<String, Object> row = ModuleEnvelopeMain.EnvelopeJson.obj(value, where);
    exactKeys(row, List.of("entity", "unit", "module", "name", "ns"), where,
        List.of("entity", "unit", "module", "name", "ns", "ord", "parent"));
    String entity = nonEmpty(row, "entity", where);
    String unit = nonEmpty(row, "unit", where);
    String module = nonEmpty(row, "module", where);
    String name = nonEmpty(row, "name", where);
    String ns = nonEmpty(row, "ns", where);
    Integer ord = row.containsKey("ord") ? nonnegative(row.get("ord"), where + ".ord") : null;
    String parent = row.containsKey("parent") ? nonEmpty(row, "parent", where) : null;
    return new FinishedModuleReplay.Binding(entity, unit, module, name, ns, ord, parent);
  }

  private static PrivateInfoContext.LocalKey localKey(Object value, String where) {
    Map<String, Object> row = ModuleEnvelopeMain.EnvelopeJson.obj(value, where);
    exactKeys(row, List.of("entity", "name", "ns", "ord"), where,
        List.of("entity", "name", "ns", "ord", "parent"));
    String entity = nonEmpty(row, "entity", where);
    String name = nonEmpty(row, "name", where);
    String ns = nonEmpty(row, "ns", where);
    int ord = nonnegative(row.get("ord"), where + ".ord");
    String parent = row.containsKey("parent") ? nonEmpty(row, "parent", where) : null;
    return new PrivateInfoContext.LocalKey(entity, ns, name, ord, parent);
  }

  private static String nonEmpty(Map<String, Object> row, String key, String where) {
    return ModuleEnvelopeMain.EnvelopeJson.nonEmpty(
        ModuleEnvelopeMain.EnvelopeJson.str(row.get(key), where + "." + key), where + "." + key);
  }

  private static int nonnegative(Object value, String where) {
    int number = ModuleEnvelopeMain.EnvelopeJson.num(value, where);
    if (number < 0) throw refused(where + " is negative");
    return number;
  }

  private static void exactKeys(
      Map<String, Object> map, List<String> required, String where) {
    ModuleEnvelopeMain.EnvelopeJson.exactKeys(map, required, where);
  }

  private static void exactKeys(
      Map<String, Object> map, List<String> required, String where, List<String> allowed) {
    ModuleEnvelopeMain.EnvelopeJson.exactKeys(map, required, where, allowed);
  }

  private static void checkSlots(List<Slot> slots, String where) {
    int words = 0;
    int refs = 0;
    Set<PrivateInfoContext.LocalKey> seen = new HashSet<>();
    for (Slot slot : slots) {
      if (!seen.add(slot.id())) throw refused(where + " duplicates a source local");
      if (slot.rep() == Rep.INT) words++;
      else refs++;
    }
    if (words > 64 || refs > 64) throw refused(where + " exceeds a 64-slot source bank");
  }

  private static int count(List<Slot> slots, Rep rep) {
    return (int) slots.stream().filter(slot -> slot.rep() == rep).count();
  }

  private record SourcePath(FinishedModuleReplay.Binding owner,
      PrivateInfoContext.LocalKey functionId, List<Integer> path) {}

  private record OwnerLocal(
      FinishedModuleReplay.Binding owner, PrivateInfoContext.LocalKey functionId,
      PrivateInfoContext.LocalKey local) {}

  private static FinishedModuleReplay.FinishedRefused refused(String message) {
    return new FinishedModuleReplay.FinishedRefused(message);
  }
}
