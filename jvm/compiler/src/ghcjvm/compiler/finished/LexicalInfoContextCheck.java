// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;

/** Focused typed and refusal controls for additive lexical info metadata. */
public final class LexicalInfoContextCheck {
  private LexicalInfoContextCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) throw new AssertionError("FAIL " + name);
  }

  private static Map<String, Object> owner() {
    return Map.of("entity", "binding", "unit", "main", "module", "Main",
        "name", "main", "ns", "v");
  }

  private static Map<String, Object> local(String name, int ord) {
    return Map.of("entity", "binding", "name", name, "ns", "v", "ord", ord);
  }

  private static Map<String, Object> slot(String name, int ord, String rep) {
    return Map.of("id", local(name, ord), "rep", rep);
  }

  private static Map<String, Object> thunk(List<Integer> path, int label,
      String name, int ord, List<Object> captures) {
    return Map.of("owner", owner(), "label", label, "info_index", label, "path", path,
        "role", "thunk", "local", local(name, ord), "source_arity", 0,
        "captures", captures);
  }

  private static Map<String, Object> resume(List<Integer> path, int label,
      int entry, List<Object> saved) {
    return Map.of("owner", owner(), "label", label, "info_index", label, "path", path,
        "role", "resume", "entry_label", entry, "incoming", List.of("lifted"),
        "saved", saved);
  }

  private static List<Object> fourByFour() {
    List<Object> slots = new ArrayList<>();
    for (int i = 0; i < 4; i++) slots.add(slot("w" + i, i, "int"));
    for (int i = 0; i < 4; i++) slots.add(slot("r" + i, i + 4, "lifted"));
    return List.copyOf(slots);
  }

  private static void refused(String name, Object rows) {
    checks++;
    try {
      LexicalInfoContext.parse(rows);
      throw new AssertionError("FAIL " + name + ": accepted malformed lexical_infos");
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      System.out.println("PASS " + name + " (" + expected.getMessage() + ")");
    }
  }

  private static void placementRefused(String name,
      List<LexicalInfoContext> rows, Map<FinishedModuleReplay.Binding, Integer> entries) {
    checks++;
    try {
      LexicalInfoContext.validatePlacement(rows, entries);
      throw new AssertionError("FAIL " + name + ": accepted invalid lexical placement");
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      System.out.println("PASS " + name + " (" + expected.getMessage() + ")");
    }
  }

  private static Map<String, Object> copy(Map<String, Object> row) {
    return new HashMap<>(row);
  }

  private static List<LexicalInfoContext> parse(List<Object> rows) {
    return LexicalInfoContext.parse(rows);
  }

  private static FinishedModuleReplay.Binding binding() {
    return new FinishedModuleReplay.Binding("binding", "main", "Main", "main", "v",
        null, null);
  }

  private static String hash(byte[] bytes) throws Exception {
    return java.util.HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes));
  }

  private static Map<String, Object> object(Object value, String where) {
    return ModuleEnvelopeMain.EnvelopeJson.obj(value, where);
  }

  private static List<Object> array(Object value, String where) {
    return ModuleEnvelopeMain.EnvelopeJson.arr(value, where);
  }

  private static int number(Object value, String where) {
    return ModuleEnvelopeMain.EnvelopeJson.num(value, where);
  }

  private static String string(Object value, String where) {
    return ModuleEnvelopeMain.EnvelopeJson.str(value, where);
  }

  private static void actualT7689(Path path) throws Exception {
    byte[] bytes = Files.readAllBytes(path);
    check("actual T7689 native request SHA is pinned",
        hash(bytes).equals("67fd064bd51b0e0f62db3ce84181b15ba245dcc633b8ffa7920cc441c36784dd"));
    Map<String, Object> request = object(ModuleEnvelopeMain.EnvelopeJson.parse(
        new String(bytes, StandardCharsets.UTF_8)), "request");
    check("actual native request binds T7689 source and frontend document",
        string(request.get("source_sha256"), "request.source_sha256").equals(
            "cc07739aba6202cb797398c249fa5f092c41c456d9b85e98ce06cbc3cfe54c5e")
            && string(request.get("doc_sha256"), "request.doc_sha256").equals(
                "947936e97c4be60c90c4cde5bd53b2730753ba39052667ddd962e58f3567bf42"));
    List<Object> bodyAlts = array(request.get("body_alts"), "request.body_alts");
    Map<FinishedModuleReplay.Binding, Integer> publicIndices = new LinkedHashMap<>();
    for (int i = 0; i < bodyAlts.size(); i++) {
      String where = "request.body_alts[" + i + "]";
      Map<String, Object> alt = object(bodyAlts.get(i), where);
      FinishedModuleReplay.Binding id = LexicalInfoContext.parseBindingIdentity(
          alt.get("id"), where + ".id");
      int label = number(alt.get("label"), where + ".label");
      int infoIndex = number(alt.get("info_index"), where + ".info_index");
      check("public body-alt label agrees with info index " + i, label == infoIndex);
      if (publicIndices.put(id, infoIndex) != null) {
        throw new AssertionError("duplicate public body-alt binding identity");
      }
    }
    FinishedModuleReplay.Binding main = new FinishedModuleReplay.Binding(
        "binding", "main", "Main", "main", "v", null, null);
    FinishedModuleReplay.Binding wrapper = new FinishedModuleReplay.Binding(
        "binding", "main", ":Main", "main", "v", null, null);
    check("T7689 public info placement is interleaved with its lexical block",
        publicIndices.get(main) == 0 && publicIndices.get(wrapper) == 141);
    Map<String, Object> ownerAlt = object(bodyAlts.get(0), "request.body_alts[0]");
    List<LexicalInfoContext> contexts = LexicalInfoContext.parse(
        ownerAlt.get("lexical_infos"));
    LexicalInfoContext.validatePlacement(contexts, publicIndices);
    long thunks = contexts.stream().filter(c -> c.role() instanceof LexicalInfoContext.Thunk).count();
    long resumes = contexts.stream().filter(c -> c.role() instanceof LexicalInfoContext.Resume).count();
    check("actual T7689 contains 136 local thunks and four resume infos",
        contexts.size() == 140 && thunks == 136 && resumes == 4);
    long eightCaptureThunks = contexts.stream().filter(c -> c.role() instanceof LexicalInfoContext.Thunk t
        && t.captureWords() == 4 && t.captureRefs() == 4).count();
    check("actual T7689 has 24 ordered 4W/4R local thunk environments",
        eightCaptureThunks == 24);
    LexicalInfoContext.Thunk eightCapture = contexts.stream()
        .filter(c -> c.label() == 23 && c.role() instanceof LexicalInfoContext.Thunk)
        .map(c -> (LexicalInfoContext.Thunk) c.role()).findFirst()
        .orElseThrow(() -> new AssertionError("T7689 4W/4R sample label 23 missing"));
    check("sample capture retains exact source order and reps",
        eightCapture.captures().stream().map(s -> s.id().name()).toList().equals(List.of(
            "x2", "x3", "minI", "x", "maxI", "x1", "wild2", "wild3"))
            && eightCapture.captures().stream().map(s -> s.rep().wireName()).toList().equals(List.of(
                "int", "int", "lifted", "int", "lifted", "int", "lifted", "lifted")));
    Set<String> savedShapes = new TreeSet<>();
    for (LexicalInfoContext context : contexts) {
      if (context.role() instanceof LexicalInfoContext.Resume resume) {
        savedShapes.add(resume.savedWords() + "/" + resume.savedRefs());
        check("T7689 resume stays under public main entry", resume.entryLabel() == 0);
      }
    }
    check("actual T7689 saved vectors cover 0/0, 1/0, 2/3 and 3/3",
        savedShapes.equals(Set.of("0/0", "1/0", "2/3", "3/3")));
    System.out.println("PASS actual T7689 request: " + contexts.size()
        + " typed lexical contexts (source shape only)");
  }

  public static void main(String[] args) throws Exception {
    Map<String, Object> localThunk = thunk(List.of(0), 1, "local#1", 1, fourByFour());
    List<Object> saved = List.of(slot("x#2", 2, "int"), slot("y#3", 3, "int"),
        slot("z#4", 4, "int"), slot("p#5", 5, "lifted"),
        slot("q#6", 6, "lifted"), slot("s#7", 7, "lifted"));
    Map<String, Object> nestedResume = resume(List.of(0, 0), 2, 1, saved);
    Map<String, Object> publicResume = resume(List.of(1), 3, 0, List.of());
    List<LexicalInfoContext> valid = parse(List.of(localThunk, nestedResume, publicResume));
    check("thunk preserves source arity and derives factory geometry",
        valid.get(0).role() instanceof LexicalInfoContext.Thunk thunk
            && thunk.sourceArity() == 0 && thunk.factoryFormalArity() == 8
            && thunk.captureWords() == 4 && thunk.captureRefs() == 4);
    check("resume preserves lifted incoming and mixed saved geometry",
        valid.get(1).role() instanceof LexicalInfoContext.Resume resume
            && resume.entryLabel() == 1 && resume.incomingWords() == 0
            && resume.incomingRefs() == 1 && resume.savedWords() == 3
            && resume.savedRefs() == 3);
    check("paths and the owner identity remain exact source records",
        valid.get(0).path().equals(List.of(0)) && valid.get(1).path().equals(List.of(0, 0))
            && valid.get(0).owner().equals(binding()));
    Map<FinishedModuleReplay.Binding, Integer> publicEntries = Map.of(binding(), 0);
    LexicalInfoContext.validatePlacement(valid, publicEntries);
    check("valid source preorder and public/private resume parents validate", true);

    List<Object> nestedLetRows = List.of(
        thunk(List.of(), 1, "outer#1", 1, List.of()),
        thunk(List.of(0, 0), 2, "inner#2", 2, List.of()),
        resume(List.of(0, 0, 0, 1), 3, 2, List.of()),
        resume(List.of(0, 1), 4, 1, List.of()),
        resume(List.of(1), 5, 0, List.of()));
    List<LexicalInfoContext> nestedLets = parse(nestedLetRows);
    LexicalInfoContext.validatePlacement(nestedLets, publicEntries);
    check("let RHS resumes bind to nearest lexical thunk and let tails keep outer owner",
        true);

    Map<String, Object> laterOwner = Map.of("entity", "binding", "unit", "main",
        "module", "Main", "name", "aaa", "ns", "v");
    Map<String, Object> earlierOwner = Map.of("entity", "binding", "unit", "main",
        "module", "Main", "name", "zzz", "ns", "v");
    Map<String, Object> firstBySourceOrder = new HashMap<>(publicResume);
    firstBySourceOrder.put("owner", earlierOwner);
    firstBySourceOrder.put("label", 1);
    firstBySourceOrder.put("info_index", 1);
    Map<String, Object> secondBySourceOrder = new HashMap<>(publicResume);
    secondBySourceOrder.put("owner", laterOwner);
    secondBySourceOrder.put("label", 4);
    secondBySourceOrder.put("info_index", 4);
    secondBySourceOrder.put("entry_label", 3);
    List<LexicalInfoContext> sourceOwnerOrder = parse(
        List.of(firstBySourceOrder, secondBySourceOrder));
    LexicalInfoContext.validatePlacement(sourceOwnerOrder, Map.of(
        new FinishedModuleReplay.Binding("binding", "main", "Main", "zzz", "v", null, null), 0,
        new FinishedModuleReplay.Binding("binding", "main", "Main", "aaa", "v", null, null), 3));
    check("owner order follows public source labels, not identity spelling", true);

    FinishedModuleReplay.Binding colonMain = new FinishedModuleReplay.Binding(
        "binding", "main", ":Main", "main", "v", null, null);
    List<LexicalInfoContext> interleavedPublic = parse(List.of(
        thunk(List.of(0), 1, "local#1", 1, List.of()),
        resume(List.of(0, 0), 2, 1, List.of())));
    LexicalInfoContext.validatePlacement(interleavedPublic, Map.of(binding(), 0, colonMain, 3));
    check("owner-local labels 1 and 2 may precede public label 3", true);
    placementRefused("lexical block may not collide with next public entry",
        interleavedPublic, Map.of(binding(), 0, colonMain, 2));
    Map<String, Object> laterOwnerResume = new HashMap<>(publicResume);
    laterOwnerResume.put("owner", Map.of("entity", "binding", "unit", "main",
        "module", ":Main", "name", "main", "ns", "v"));
    laterOwnerResume.put("label", 5);
    laterOwnerResume.put("info_index", 5);
    laterOwnerResume.put("entry_label", 3);
    List<LexicalInfoContext> wrongOwnerBlock = parse(List.of(
        thunk(List.of(0), 1, "local#1", 1, List.of()), laterOwnerResume));
    placementRefused("later owner block begins after its own public entry",
        wrongOwnerBlock, Map.of(binding(), 0, colonMain, 3));
    List<LexicalInfoContext> allPublicFirst = parse(List.of(
        thunk(List.of(0), 4, "local#1", 1, List.of())));
    placementRefused("lexical labels are allocated within each owner block",
        allPublicFirst, Map.of(binding(), 0, colonMain, 3));

    refused("empty selected lexical infos refuse", List.of());
    Map<String, Object> badExtra = copy(localThunk);
    badExtra.put("manufactured", true);
    refused("unknown thunk row key refuses", List.of(badExtra));
    Map<String, Object> badRoleKey = copy(localThunk);
    badRoleKey.put("entry_label", 0);
    refused("role-incompatible extra key refuses", List.of(badRoleKey));
    Map<String, Object> badOwner = copy(localThunk);
    Map<String, Object> ownerWithExtra = new HashMap<>(owner());
    ownerWithExtra.put("surrogate", 9);
    badOwner.put("owner", ownerWithExtra);
    refused("unknown owner identity key refuses", List.of(badOwner));
    Map<String, Object> badLocal = copy(localThunk);
    Map<String, Object> localWithModule = new HashMap<>(local("local#1", 1));
    localWithModule.put("unit", "main");
    badLocal.put("local", localWithModule);
    refused("local binding key refuses invented unit/module", List.of(badLocal));
    Map<String, Object> badPath = copy(localThunk);
    badPath.put("path", List.of(2));
    refused("nonbinary source path refuses", List.of(badPath));
    Map<String, Object> badLabel = copy(localThunk);
    badLabel.put("info_index", 99);
    refused("label/index mismatch refuses", List.of(badLabel));
    Map<String, Object> negativeLabel = copy(localThunk);
    negativeLabel.put("label", -1);
    negativeLabel.put("info_index", -1);
    refused("negative lexical label refuses", List.of(negativeLabel));
    Map<String, Object> outOfRangeLabel = copy(localThunk);
    outOfRangeLabel.put("label", (long) Integer.MAX_VALUE + 1L);
    refused("out-of-range label refuses", List.of(outOfRangeLabel));
    Map<String, Object> negativeOrdinal = copy(localThunk);
    negativeOrdinal.put("local", local("bad#ordinal", -1));
    refused("negative local ordinal refuses", List.of(negativeOrdinal));
    Map<String, Object> badSourceArity = copy(localThunk);
    badSourceArity.put("source_arity", 1);
    refused("nonzero thunk source arity refuses", List.of(badSourceArity));
    Map<String, Object> badRep = copy(localThunk);
    badRep.put("captures", List.of(slot("x", 1, "word")));
    refused("unadmitted capture representation refuses", List.of(badRep));
    Map<String, Object> duplicateCapture = copy(localThunk);
    duplicateCapture.put("captures", List.of(slot("x", 1, "int"), slot("x", 1, "int")));
    refused("duplicate capture local refuses", List.of(duplicateCapture));
    List<Object> tooManyWords = new ArrayList<>();
    for (int i = 0; i < 65; i++) tooManyWords.add(slot("w" + i, i, "int"));
    Map<String, Object> overwide = copy(localThunk);
    overwide.put("captures", tooManyWords);
    refused("capture word bank over 64 refuses", List.of(overwide));
    List<Object> tooManyRefs = new ArrayList<>();
    for (int i = 0; i < 65; i++) tooManyRefs.add(slot("r" + i, i, "lifted"));
    Map<String, Object> overwideRefs = copy(localThunk);
    overwideRefs.put("captures", tooManyRefs);
    refused("capture reference bank over 64 refuses", List.of(overwideRefs));
    Map<String, Object> badIncoming = copy(nestedResume);
    badIncoming.put("incoming", List.of("int"));
    refused("resume incoming must be one lifted value", List.of(badIncoming));
    Map<String, Object> duplicateIncoming = copy(nestedResume);
    duplicateIncoming.put("incoming", List.of("lifted", "lifted"));
    refused("resume refuses more than one incoming reference", List.of(duplicateIncoming));
    Map<String, Object> badResumeEntry = copy(nestedResume);
    badResumeEntry.put("entry_label", -1);
    refused("negative resume entry refuses", List.of(badResumeEntry));
    Map<String, Object> outOfRangeResumeEntry = copy(nestedResume);
    outOfRangeResumeEntry.put("entry_label", (long) Integer.MAX_VALUE + 1L);
    refused("out-of-range resume entry refuses", List.of(outOfRangeResumeEntry));
    Map<String, Object> badSaved = copy(nestedResume);
    badSaved.put("saved", List.of(slot("x", 1, "double")));
    refused("unadmitted saved representation refuses", List.of(badSaved));
    List<Object> tooManySavedRefs = new ArrayList<>();
    for (int i = 0; i < 65; i++) tooManySavedRefs.add(slot("r" + i, i, "lifted"));
    Map<String, Object> overwideSavedRefs = copy(nestedResume);
    overwideSavedRefs.put("saved", tooManySavedRefs);
    refused("saved reference bank over 64 refuses", List.of(overwideSavedRefs));
    List<Object> tooManySavedWords = new ArrayList<>();
    for (int i = 0; i < 65; i++) tooManySavedWords.add(slot("w" + i, i, "int"));
    Map<String, Object> overwideSavedWords = copy(nestedResume);
    overwideSavedWords.put("saved", tooManySavedWords);
    refused("saved word bank over 64 refuses", List.of(overwideSavedWords));
    Map<String, Object> duplicateIndex = copy(publicResume);
    duplicateIndex.put("label", 2);
    duplicateIndex.put("info_index", 2);
    duplicateIndex.put("path", List.of(0, 1));
    refused("duplicate global lexical label refuses", List.of(nestedResume, duplicateIndex));
    Map<String, Object> duplicateSourcePath = copy(nestedResume);
    duplicateSourcePath.put("label", 4);
    duplicateSourcePath.put("info_index", 4);
    refused("duplicate owner/source path refuses", List.of(nestedResume, duplicateSourcePath));
    Map<String, Object> duplicateLocal = copy(localThunk);
    duplicateLocal.put("path", List.of(0, 1));
    duplicateLocal.put("label", 4);
    duplicateLocal.put("info_index", 4);
    refused("duplicate source local binder refuses", List.of(localThunk, duplicateLocal));
    Map<String, Object> wrongRole = copy(localThunk);
    wrongRole.put("role", "case");
    refused("unknown lexical role refuses", List.of(wrongRole));

    List<LexicalInfoContext> wrongOrder = parse(List.of(publicResume, localThunk, nestedResume));
    placementRefused("preorder row order is checked", wrongOrder, publicEntries);
    List<LexicalInfoContext> wrongParent = parse(List.of(localThunk,
        resume(List.of(0, 0), 2, 0, saved), publicResume));
    placementRefused("nested resume must name nearest lexical thunk", wrongParent, publicEntries);
    List<LexicalInfoContext> wrongLetTailParent = parse(List.of(
        thunk(List.of(), 1, "outer#1", 1, List.of()),
        resume(List.of(1), 2, 1, List.of())));
    placementRefused("let tail resume remains in public containing entry",
        wrongLetTailParent, publicEntries);
    List<LexicalInfoContext> wrongNestedRhsParent = parse(List.of(
        thunk(List.of(), 1, "outer#1", 1, List.of()),
        thunk(List.of(0, 0), 2, "inner#2", 2, List.of()),
        resume(List.of(0, 0, 0, 1), 3, 1, List.of())));
    placementRefused("nested let RHS resume names its inner thunk", wrongNestedRhsParent,
        publicEntries);
    List<LexicalInfoContext> labelHole = parse(List.of(localThunk,
        resume(List.of(0, 0), 3, 1, saved), resume(List.of(1), 4, 0, List.of())));
    placementRefused("lexical labels must remain dense", labelHole, publicEntries);
    placementRefused("owner must join public entry inventory", valid, Map.of());

    Map<String, Object> anchoredThunk = copy(localThunk);
    anchoredThunk.put("function_id", local("ds", 0));
    anchoredThunk.put("label", 4);
    anchoredThunk.put("info_index", 4);
    List<LexicalInfoContext> anchored = parse(List.of(localThunk, nestedResume, publicResume,
        anchoredThunk));
    check("absent anchor keeps the public-body numeric path",
        anchored.get(0).functionId() == null);
    check("present anchor names the local function body",
        anchored.get(3).functionId() != null
            && anchored.get(3).functionId().name().equals("ds"));
    LexicalInfoContext.validatePlacement(anchored, publicEntries);
    check("anchored rows ride the dense label range after the public body", true);

    Map<String, Object> memberThunk = copy(anchoredThunk);
    memberThunk.put("label", 5);
    memberThunk.put("info_index", 5);
    memberThunk.put("path", List.of(0, 1));
    memberThunk.put("local", local("inner#2", 2));
    List<LexicalInfoContext> skipped = parse(List.of(localThunk, nestedResume, publicResume,
        memberThunk));
    LexicalInfoContext.validatePlacement(skipped, publicEntries,
        Map.of(binding(), Set.of(4)));
    check("anchored member rows follow the reserved local label", true);
    placementRefused("unreserved label holes still refuse with locals present",
        skipped, publicEntries);

    Map<String, Object> samePathOtherAnchor = copy(anchoredThunk);
    samePathOtherAnchor.put("function_id", local("ds5", 1));
    samePathOtherAnchor.put("label", 5);
    samePathOtherAnchor.put("info_index", 5);
    List<LexicalInfoContext> shared = parse(List.of(localThunk, nestedResume, publicResume,
        anchoredThunk, samePathOtherAnchor));
    check("distinct anchors may share the numeric path", shared.size() == 5);

    Map<String, Object> duplicateAnchorPath = copy(anchoredThunk);
    refused("duplicate anchor and path refuses",
        List.of(localThunk, anchoredThunk, duplicateAnchorPath));
    Map<String, Object> duplicateAnchorLocal = copy(anchoredThunk);
    duplicateAnchorLocal.put("path", List.of(0, 1));
    duplicateAnchorLocal.put("label", 5);
    duplicateAnchorLocal.put("info_index", 5);
    refused("duplicate anchor and local binder refuses",
        List.of(localThunk, anchoredThunk, duplicateAnchorLocal));
    Map<String, Object> badAnchorEntity = copy(anchoredThunk);
    badAnchorEntity.put("function_id",
        Map.of("entity", "constructor", "name", "ds", "ns", "d", "ord", 0));
    refused("anchor must be a local value-binding identity", List.of(badAnchorEntity));
    Map<String, Object> missingAnchorOrd = copy(anchoredThunk);
    missingAnchorOrd.put("function_id", Map.of("entity", "binding", "name", "ds", "ns", "v"));
    refused("anchor without ordinal refuses", List.of(missingAnchorOrd));

    if (args.length == 2 && args[0].equals("--actual-request")) {
      actualT7689(Path.of(args[1]));
    } else if (args.length != 0) {
      throw new IllegalArgumentException(
          "usage: LexicalInfoContextCheck [--actual-request REQUEST.json]");
    }
    System.out.println("PASS " + checks + " lexical-info context checks");
  }
}
