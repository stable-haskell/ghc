// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler;

import ghcjvm.rts.Json;
import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.function.Consumer;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;
import java.util.jar.JarOutputStream;

/**
 * TEST ONLY: real-archive controls for {@link AutoArchiveCheck#run(String[])}.
 *
 * <p>Run: {@code java -cp CHECK_CLASSES:COMPILER_CP
 * ghcjvm.compiler.AutoArchiveCheckTest RECORD_FILE ORDINARY_JAR ABSENT_OWNED_DIR}.
 * All arguments are absolute. Supply a caller-bound, valid bounded record and
 * matching REAL compiled ordinary JAR, with entry metadata, at least one
 * non-root ns=v parent-absent value row (first eligible in recorded order
 * is the mutation target), its actual class/link binding,
 * another compiled class, and an original
 * unrelated link manifest larger than 1MiB. Every mutant targets that same
 * value row by full identity; the compiler-recorded entry root is never
 * mutated. No source/record or
 * archive is generated to stand in for that baseline. Only owned copies mutate.
 * Inputs, original/copy hashes, raw results and all mutant files are retained.
 *
 * <p>Compile this ONE file against the integrated helper with
 * {@code javac --release 25 -Xlint:all -Werror -cp COMPILER_CP -d CHECK_CLASSES
 * <this-file>}. SOURCE ONLY until strict build and actual check. No child JVM,
 * System.exit, Python, production compiler pipeline or generated-code execution.
 * The caller owns the single-threaded JVM, strict sandbox and CPU/wall/RSS/
 * output/process limits. Streams restore in finally. Each diagnostic must be
 * nonempty on refusal and at most 64KiB; stdout is always empty.
 *
 * <p>No consumed JSTG/source bytes are available to this API: a well-formed
 * doc_sha256 alone is NOT independently verified. Boundary payloads at the
 * exact class/link byte caps are deliberately malformed (content3); one byte
 * over is IO4, distinguishing a size guard from a parser failure. This does not
 * claim successful valid class/link payloads at those exact maximum lengths.
 */
public final class AutoArchiveCheckTest {
  private AutoArchiveCheckTest() {}

  private static final String ENTRY = "META-INF/ghcjvm/entry.json";
  private static final int RECORD_CAP = 1048576;
  private static final int LINK_CAP = 1048576;
  private static final int CLASS_CAP = 16 * 1048576;
  private static int checks;

  private record Result(int status, byte[] out, byte[] err) {}
  private record Link(String entry, Map<String, Object> value) {}

  private static void check(String label, boolean ok) {
    if (!ok) {
      throw new AssertionError(label);
    }
    checks++;
  }

  private static Map<String, Object> object(Object value) throws Json.Refused {
    return Json.obj(value, "archive check fixture object");
  }

  private static List<Object> array(Object value) throws Json.Refused {
    return Json.arr(value, "archive check fixture array");
  }

  private static String string(Object value) throws Json.Refused {
    return Json.str(value, "archive check fixture string");
  }

  private static byte[] json(Object value) {
    return Json.render(value).getBytes(StandardCharsets.UTF_8);
  }

  // The production parser deliberately returns immutable maps/lists. Mutants
  // need exclusively owned containers, not mutations of those parsed views.
  private static Object mutableCopy(Object value) throws Json.Refused {
    if (value instanceof Map<?, ?>) {
      Map<String, Object> copy = new LinkedHashMap<>();
      for (var entry : object(value).entrySet()) {
        copy.put(entry.getKey(), mutableCopy(entry.getValue()));
      }
      return copy;
    }
    if (value instanceof List<?> values) {
      List<Object> copy = new ArrayList<>();
      for (Object item : values) {
        copy.add(mutableCopy(item));
      }
      return copy;
    }
    return value;
  }

  private static Map<String, Object> parse(byte[] bytes) throws Json.Refused {
    return object(mutableCopy(Json.parse(bytes, 128)));
  }

  private static String sha(byte[] bytes) throws Exception {
    return HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes));
  }

  private static Result run(Path owned, String name, int expected, String... args)
      throws Exception {
    Path log = Files.createDirectory(owned.resolve(name));
    Files.write(log.resolve("argv.json"), json(List.of(args)));
    ByteArrayOutputStream outBytes = new ByteArrayOutputStream();
    ByteArrayOutputStream errBytes = new ByteArrayOutputStream();
    PrintStream oldOut = System.out;
    PrintStream oldErr = System.err;
    int status = -999;
    try (PrintStream out = new PrintStream(outBytes, true, StandardCharsets.UTF_8);
         PrintStream err = new PrintStream(errBytes, true, StandardCharsets.UTF_8)) {
      System.setOut(out);
      System.setErr(err);
      status = AutoArchiveCheck.run(args);
    } finally {
      System.setOut(oldOut);
      System.setErr(oldErr);
      Files.write(log.resolve("stdout.bin"), outBytes.toByteArray());
      Files.write(log.resolve("stderr.bin"), errBytes.toByteArray());
      Files.writeString(log.resolve("status.txt"), Integer.toString(status));
    }
    Result result = new Result(status, outBytes.toByteArray(), errBytes.toByteArray());
    check(name + " exact status " + expected, status == expected);
    check(name + " always empty stdout", result.out().length == 0);
    check(name + " bounded meaningful stderr", expected == 0 ? result.err().length == 0
        : result.err().length > 0 && result.err().length <= 65536);
    return result;
  }

  private static Path record(Path owned, String name, Object value) throws Exception {
    Path path = owned.resolve(name + ".json");
    Files.write(path, json(value));
    return path;
  }

  // The compiler-recorded entry root is never a mutation target: field
  // mutants on the root remove its admitted root and old matched pairs fail
  // root checks instead of the rule under test. Select the first eligible
  // row in recorded order: any ns=v parent-absent worker that is not the
  // exact compiler-recorded root identity from the actual JAR ENTRY.
  // At least one eligible row is required (explicit UNRUN if none); the
  // selected FULL identity must then match exactly one row via mutateRow.
  private static Map<String, Object> selectValueRow(Map<String, Object> record,
      Map<String, Object> rootId) throws Exception {
    List<Object> rows = array(record.get("targets"));
    for (Object item : rows) {
      Map<String, Object> row = object(item);
      Map<String, Object> id = object(row.get("worker"));
      if (rootId.equals(id)) {
        continue;
      }
      if (!"v".equals(id.get("ns")) || id.containsKey("parent")) {
        continue;
      }
      return row;
    }
    throw new IllegalArgumentException("UNRUN: fixture record has no eligible non-root ns=v parent-absent value row");
  }

  // Every mutant targets the SAME selected full-identity row: the key must
  // match exactly one row, never targets[0] and never a guessed row name.
  private static Map<String, Object> mutateRow(byte[] base, String key,
      Consumer<Map<String, Object>> edit) throws Exception {
    Map<String, Object> copy = parse(base);
    Map<String, Object> target = null;
    for (Object item : array(copy.get("targets"))) {
      Map<String, Object> row = object(item);
      if (key.equals(Json.render(object(row.get("worker"))))) {
        if (target != null) {
          throw new IllegalArgumentException("UNRUN: selected worker key matches more than one row");
        }
        target = row;
      }
    }
    if (target == null) {
      throw new IllegalArgumentException("UNRUN: selected worker key matches no row");
    }
    edit.accept(target);
    return copy;
  }

  // Exact-once raw byte replacement, loud if the canonical rendering
  // ever stops composing nested values verbatim.
  private static byte[] rawReplaceOnce(byte[] base, byte[] needle, byte[] replacement,
      String what) {
    int first = -1;
    for (int i = 0; i + needle.length <= base.length; i++) {
      boolean hit = true;
      for (int j = 0; j < needle.length; j++) {
        if (base[i + j] != needle[j]) {
          hit = false;
          break;
        }
      }
      if (hit) {
        if (first != -1) {
          throw new IllegalArgumentException("UNRUN: " + what + " matches more than once");
        }
        first = i;
      }
    }
    if (first == -1) {
      throw new IllegalArgumentException("UNRUN: " + what + " matches no bytes");
    }
    byte[] out = new byte[base.length - needle.length + replacement.length];
    System.arraycopy(base, 0, out, 0, first);
    System.arraycopy(replacement, 0, out, first, replacement.length);
    System.arraycopy(base, first + needle.length, out, first + replacement.length,
        base.length - first - needle.length);
    return out;
  }

  // Raw negative-ordinal boundary: the selected worker forced to ord 0
  // renders canonically, then exactly those ord bytes become -1 raw.
  private static byte[] rawNegativeOrd(byte[] base, Map<String, Object> id) throws Exception {
    Map<String, Object> withOrd = new LinkedHashMap<>(id);
    withOrd.put("ord", 0);
    String needle = Json.render(withOrd);
    String edited = needle.replaceFirst("\"ord\":\\s*0(?![0-9])", "\"ord\":-1");
    if (edited.equals(needle)) {
      throw new IllegalArgumentException("UNRUN: selected worker renders no ord span");
    }
    return rawReplaceOnce(base, needle.getBytes(StandardCharsets.UTF_8),
        edited.getBytes(StandardCharsets.UTF_8), "selected worker ord bytes");
  }

  private static byte[] entryBytes(JarFile jar, String name) throws Exception {
    JarEntry entry = jar.getJarEntry(name);
    if (entry == null || entry.isDirectory()) {
      throw new IllegalArgumentException("UNRUN: actual archive lacks " + name);
    }
    try (var input = jar.getInputStream(entry)) {
      return input.readAllBytes();
    }
  }

  private static Path jar(Path owned, String name, Path base,
      Map<String, byte[]> replacements, Set<String> removed) throws Exception {
    Path path = owned.resolve(name + ".jar");
    try (JarFile original = new JarFile(base.toFile());
         JarOutputStream output = new JarOutputStream(Files.newOutputStream(path))) {
      var entries = original.entries();
      while (entries.hasMoreElements()) {
        JarEntry entry = entries.nextElement();
        if (removed.contains(entry.getName()) || replacements.containsKey(entry.getName())) {
          continue;
        }
        output.putNextEntry(new JarEntry(entry.getName()));
        try (var input = original.getInputStream(entry)) {
          input.transferTo(output);
        }
        output.closeEntry();
      }
      for (var replacement : replacements.entrySet()) {
        output.putNextEntry(new JarEntry(replacement.getKey()));
        output.write(replacement.getValue());
        output.closeEntry();
      }
    }
    return path;
  }

  private static void recordCase(Path owned, String name, Path baseJar, Object mutated)
      throws Exception {
    run(owned, name, 3, record(owned, name, mutated).toString(), baseJar.toString());
  }

  private static void jarCase(Path owned, String name, int status, Path record, Path base,
      Map<String, byte[]> replacements, Set<String> removed) throws Exception {
    run(owned, name, status, record.toString(), jar(owned, name, base, replacements, removed).toString());
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 3 || Arrays.stream(args).anyMatch(arg -> !Path.of(arg).isAbsolute())) {
      throw new IllegalArgumentException("UNRUN: expected absolute RECORD_FILE ORDINARY_JAR ABSENT_OWNED_DIR");
    }
    Path sourceRecord = Path.of(args[0]);
    Path sourceJar = Path.of(args[1]);
    Path owned = Files.createDirectory(Path.of(args[2]));
    byte[] originalRecord = Files.readAllBytes(sourceRecord);
    String jarHash = sha(Files.readAllBytes(sourceJar));
    check("bounded actual record", originalRecord.length > 0 && originalRecord.length <= RECORD_CAP);
    Path baseRecord = Files.copy(sourceRecord, owned.resolve("original-record.json"));
    Path baseJar = Files.copy(sourceJar, owned.resolve("original-program.jar"));
    Files.writeString(owned.resolve("input-bindings.before.txt"), sourceRecord + " "
        + sha(originalRecord) + "\n" + sourceJar + " " + jarHash + "\n");
    run(owned, "baseline-real-pair", 0, baseRecord.toString(), baseJar.toString());
    Map<String, Object> base = parse(originalRecord);
    Map<String, Object> entryMeta;
    try (JarFile archive = new JarFile(baseJar.toFile())) {
      entryMeta = parse(entryBytes(archive, ENTRY));
    }
    Map<String, Object> row = selectValueRow(base, object(entryMeta.get("entry")));
    Map<String, Object> worker = object(row.get("worker"));
    String selectedKey = Json.render(worker);
    String owner = string(row.get("owner"));
    String classEntry = string(row.get("class"));
    Set<String> selectedOwners = new java.util.HashSet<>();
    Set<String> selectedLinks = new java.util.HashSet<>();
    for (Object item : array(base.get("targets"))) {
      String selectedOwner = string(object(item).get("owner"));
      selectedOwners.add(selectedOwner);
      selectedLinks.add(selectedOwner + ".link.json");
    }
    String otherClass = null;
    String unrelatedEntry = null;
    byte[] unrelatedBytes = null;
    Link link;
    byte[] classBytes;
    byte[] entryBytes;
    try (JarFile archive = new JarFile(baseJar.toFile())) {
      classBytes = entryBytes(archive, classEntry);
      entryBytes = entryBytes(archive, ENTRY);
      // The producer freezes this manifest key independently of row.class.
      String linkEntry = owner + ".link.json";
      Map<String, Object> selected = parse(entryBytes(archive, linkEntry));
      check("selected manifest has exact recorded owner", owner.equals(selected.get("class")));
      link = new Link(linkEntry, selected);
      var entries = archive.entries();
      while (entries.hasMoreElements()) {
        JarEntry archiveEntry = entries.nextElement();
        String name = archiveEntry.getName();
        if (name.endsWith(".class") && !name.equals(classEntry)) {
          otherClass = name;
        }
        if (unrelatedBytes == null && name.endsWith(".link.json")
            && archiveEntry.getSize() > LINK_CAP && !selectedLinks.contains(name)) {
          byte[] bytes = entryBytes(archive, name);
          Map<String, Object> metadata = parse(bytes);
          if (!selectedOwners.contains(metadata.get("class"))
              && !base.get("entry_doc").equals(metadata.get("module"))) {
            unrelatedEntry = name;
            unrelatedBytes = bytes;
          }
        }
      }
    }
    if (otherClass == null || unrelatedEntry == null || unrelatedBytes == null) {
      throw new IllegalArgumentException("UNRUN: supply a real pair with another class, unrelated original link metadata over 1MiB, and at least one non-root ns=v parent-absent value row");
    }
    check("original unrelated manifest exceeds selected-link cap", unrelatedBytes.length > LINK_CAP);
    // Reinsert the ORIGINAL legitimate payload, not malformed padding or a
    // guessed metadata fixture; selected class/link/entry bytes stay intact.
    jarCase(owned, "unrelated-large-link-success", 0, baseRecord, baseJar,
        Map.of(unrelatedEntry, unrelatedBytes), Set.of());
    run(owned, "usage-argc", 2);
    run(owned, "usage-relative", 2, "relative-record.json", baseJar.toString());
    run(owned, "usage-relative-jar", 2, baseRecord.toString(), "relative-program.jar");
    run(owned, "missing-record", 4, owned.resolve("absent.json").toString(), baseJar.toString());
    run(owned, "missing-jar", 4, baseRecord.toString(), owned.resolve("absent.jar").toString());
    Path malformed = owned.resolve("malformed.json");
    Files.writeString(malformed, "{");
    run(owned, "malformed-record", 3, malformed.toString(), baseJar.toString());
    Path duplicate = owned.resolve("duplicate-key.json");
    String text = new String(originalRecord, StandardCharsets.UTF_8);
    Files.writeString(duplicate, text.substring(0, text.length() - 1) + ",\"plan_targets_v\":1}");
    run(owned, "duplicate-record-key", 3, duplicate.toString(), baseJar.toString());
    Map<String, Object> changed = parse(originalRecord);
    changed.put("plan_targets_v", 3);
    recordCase(owned, "version", baseJar, changed);
    // Schema 2 is valid with or without a worker parent; schema 1 stays
    // decodable. The baseline record keeps its original version.
    changed = parse(originalRecord);
    changed.put("plan_targets_v", 2);
    run(owned, "version-2-accept", 0, record(owned, "version-2-accept", changed).toString(),
        baseJar.toString());
    changed = parse(originalRecord);
    changed.remove("targets");
    changed.put("outside_auto_budget", true);
    recordCase(owned, "budget-marker", baseJar, changed);
    changed = parse(originalRecord);
    changed.put("targets", List.of());
    recordCase(owned, "empty-rows", baseJar, changed);
    changed = parse(originalRecord);
    List<Object> duplicated = new ArrayList<>(array(changed.get("targets")));
    duplicated.add(duplicated.get(0));
    changed.put("targets", duplicated);
    recordCase(owned, "duplicate-row", baseJar, changed);
    Set<String> actualIds = new java.util.HashSet<>();
    for (Object item : array(link.value().get("bindings"))) {
      actualIds.add(Json.render(object(item).get("id")));
    }
    Map<String, Object> ghost = new LinkedHashMap<>(worker);
    String ghostName = string(worker.get("name")) + "_missing_archive_binding";
    do {
      ghost.put("name", ghostName);
      ghostName += "_x";
    } while (actualIds.contains(Json.render(ghost)));
    recordCase(owned, "ghost-row", baseJar, mutateRow(originalRecord, selectedKey, r -> r.put("worker", ghost)));
    Map<String, Object> ordinalGhost = new LinkedHashMap<>(worker);
    int ordinal = 0;
    do {
      ordinalGhost.put("ord", ordinal++);
    } while (actualIds.contains(Json.render(ordinalGhost)));
    recordCase(owned, "full-ordinal-identity", baseJar,
        mutateRow(originalRecord, selectedKey, r -> r.put("worker", ordinalGhost)));
    // A parent participates in link-map equality: a parented worker that
    // matches no actual link binding refuses like any other ghost.
    Map<String, Object> parented = new LinkedHashMap<>(worker);
    String missingParent = "test-only-missing-parent";
    do {
      parented.put("parent", missingParent);
      missingParent += "_x";
    } while (actualIds.contains(Json.render(parented)));
    recordCase(owned, "parent-mismatch", baseJar,
        mutateRow(originalRecord, selectedKey, r -> r.put("worker", parented)));
    Map<String, Object> badParent = new LinkedHashMap<>(worker);
    badParent.put("parent", 7);
    recordCase(owned, "parent-not-string", baseJar,
        mutateRow(originalRecord, selectedKey, r -> r.put("worker", badParent)));
    Map<String, Object> fieldWorker = new LinkedHashMap<>(worker);
    fieldWorker.put("ns", "f");
    fieldWorker.put("parent", "test-only-field-parent");
    // Matched link mutants below: record AND link identities agree, so
    // each refusal below must come from the rule itself — the previous
    // buggy checker accepts the matched value-parent pair and the
    // matched v1 pairs, which the fixed checker refuses.
    Map<String, Object> parentLink = parse(json(link.value()));
    int parentedMatching = 0;
    for (Object item : array(parentLink.get("bindings"))) {
      Map<String, Object> binding = object(item);
      if (worker.equals(binding.get("id"))) {
        Map<String, Object> id = new LinkedHashMap<>(object(binding.get("id")));
        id.put("parent", "test-only-archive-parent");
        binding.put("id", id);
        parentedMatching++;
      }
    }
    check("actual full-identity link row exists exactly once", parentedMatching == 1);
    Path parentJar = jar(owned, "parent-link", baseJar,
        Map.of(link.entry(), json(parentLink)), Set.of());
    Map<String, Object> parentedWorker = new LinkedHashMap<>(worker);
    parentedWorker.put("parent", "test-only-archive-parent");
    // Schema 2 keeps the parentRule: ns=v+parent on both sides refuses —
    // exact map equality cannot make an invalid identity valid.
    Map<String, Object> v2valueParent = mutateRow(originalRecord, selectedKey, r -> r.put("worker", parentedWorker));
    v2valueParent.put("plan_targets_v", 2);
    Path valueParentRecord = record(owned, "value-parent-row", v2valueParent);
    run(owned, "value-parent-refuses", 3, valueParentRecord.toString(), parentJar.toString());
    // A field namespace without its required parent refuses on both sides.
    Map<String, Object> noParentLink = parse(json(link.value()));
    int noParentMatching = 0;
    for (Object item : array(noParentLink.get("bindings"))) {
      Map<String, Object> binding = object(item);
      if (worker.equals(binding.get("id"))) {
        Map<String, Object> id = new LinkedHashMap<>(object(binding.get("id")));
        id.put("ns", "f");
        binding.put("id", id);
        noParentMatching++;
      }
    }
    check("actual full-identity link row exists exactly once", noParentMatching == 1);
    Path noParentJar = jar(owned, "no-parent-link", baseJar,
        Map.of(link.entry(), json(noParentLink)), Set.of());
    Map<String, Object> noParent = new LinkedHashMap<>(worker);
    noParent.put("ns", "f");
    Map<String, Object> missingFieldParent = mutateRow(originalRecord, selectedKey, r -> r.put("worker", noParent));
    missingFieldParent.put("plan_targets_v", 2);
    Path missingFieldRecord = record(owned, "field-missing-parent-row", missingFieldParent);
    run(owned, "field-missing-parent", 3, missingFieldRecord.toString(), noParentJar.toString());
    // Schema 1 stays value-only: the valid matched v2 field pair refuses
    // with ONLY the version flipped to 1.
    Map<String, Object> v1parent = mutateRow(originalRecord, selectedKey, r -> r.put("worker", parentedWorker));
    v1parent.put("plan_targets_v", 1);
    Path v1parentRecord = record(owned, "v1-parent-row", v1parent);
    run(owned, "v1-parent", 3, v1parentRecord.toString(), parentJar.toString());
    // A field-selector row (non-v namespace with parent) that matches its
    // link binding exactly validates: general raw identity admits any
    // stable ns form, and selected-worker admission stays plan-gated.
    // Mutants below force schema 2 so they hold for any baseline version.
    Map<String, Object> fieldLink = parse(json(link.value()));
    int fieldMatching = 0;
    for (Object item : array(fieldLink.get("bindings"))) {
      Map<String, Object> binding = object(item);
      if (worker.equals(binding.get("id"))) {
        Map<String, Object> id = new LinkedHashMap<>(object(binding.get("id")));
        id.put("ns", "f");
        id.put("parent", "test-only-field-parent");
        binding.put("id", id);
        fieldMatching++;
      }
    }
    check("actual full-identity link row exists exactly once", fieldMatching == 1);
    Path fieldJar = jar(owned, "field-link", baseJar,
        Map.of(link.entry(), json(fieldLink)), Set.of());
    Map<String, Object> fieldMutant = mutateRow(originalRecord, selectedKey, r -> r.put("worker", fieldWorker));
    fieldMutant.put("plan_targets_v", 2);
    Path fieldRecord = record(owned, "field-row", fieldMutant);
    run(owned, "field-row-success", 0, fieldRecord.toString(), fieldJar.toString());
    // A different VALID field parent on the record side alone refuses on the
    // same actual field JAR: both identities are well-formed field rows, so
    // only full-identity link equality distinguishes them. The existing
    // parent-mismatch leg uses ns=v+parent and refuses at shape parse.
    Map<String, Object> wrongParentWorker = new LinkedHashMap<>(worker);
    wrongParentWorker.put("ns", "f");
    wrongParentWorker.put("parent", "test-only-field-parent-other");
    Map<String, Object> wrongParentMutant = mutateRow(originalRecord, selectedKey, r -> r.put("worker", wrongParentWorker));
    wrongParentMutant.put("plan_targets_v", 2);
    Path wrongParentRecord = record(owned, "field-wrong-parent-row", wrongParentMutant);
    run(owned, "field-wrong-parent", 3, wrongParentRecord.toString(), fieldJar.toString());
    // The same valid matched pair refuses with ONLY the version flipped
    // to 1: schema 1 stays value-only even for the field shape.
    Map<String, Object> v1fieldOnly = parse(Files.readAllBytes(fieldRecord));
    v1fieldOnly.put("plan_targets_v", 1);
    Path v1fieldRecord = record(owned, "v1-field-row", v1fieldOnly);
    run(owned, "v1-field", 3, v1fieldRecord.toString(), fieldJar.toString());
    // A negative ordinal is canonical-unreachable: render rejects
    // negative Integer and the public parser takes only 0..9, so no
    // matched pair can discriminate the nat0 guard and no false-accept
    // claim is made for it. Both checkers refuse these malformed raw
    // bytes; the boundary below preserves exactly that raw refusal with
    // entry/root/caller files intact.
    Map<String, Object> rawOrdLink = parse(json(link.value()));
    int rawOrdMatching = 0;
    for (Object item : array(rawOrdLink.get("bindings"))) {
      Map<String, Object> binding = object(item);
      if (worker.equals(binding.get("id"))) {
        Map<String, Object> id = new LinkedHashMap<>(object(binding.get("id")));
        id.put("ord", 0);
        binding.put("id", id);
        rawOrdMatching++;
      }
    }
    check("actual full-identity link row exists exactly once", rawOrdMatching == 1);
    Path negJar = jar(owned, "neg-ord-link", baseJar,
        Map.of(link.entry(), rawNegativeOrd(json(rawOrdLink), worker)), Set.of());
    Map<String, Object> negOrdWorker = new LinkedHashMap<>(worker);
    negOrdWorker.put("ord", 0);
    Map<String, Object> negCanonical =
        mutateRow(originalRecord, selectedKey, r -> r.put("worker", negOrdWorker));
    negCanonical.put("plan_targets_v", 2);
    Path negRecord = owned.resolve("neg-ord-row.json");
    Files.write(negRecord, rawNegativeOrd(json(negCanonical), worker));
    run(owned, "negative-ord", 3, negRecord.toString(), negJar.toString());
    // A field with the valid empty parent string validates the same way.
    Map<String, Object> emptyLink = parse(json(link.value()));
    int emptyMatching = 0;
    for (Object item : array(emptyLink.get("bindings"))) {
      Map<String, Object> binding = object(item);
      if (worker.equals(binding.get("id"))) {
        Map<String, Object> id = new LinkedHashMap<>(object(binding.get("id")));
        id.put("ns", "f");
        id.put("parent", "");
        binding.put("id", id);
        emptyMatching++;
      }
    }
    check("actual full-identity link row exists exactly once", emptyMatching == 1);
    Path emptyJar = jar(owned, "empty-parent-link", baseJar,
        Map.of(link.entry(), json(emptyLink)), Set.of());
    Map<String, Object> emptyWorker = new LinkedHashMap<>(worker);
    emptyWorker.put("ns", "f");
    emptyWorker.put("parent", "");
    Map<String, Object> emptyMutant = mutateRow(originalRecord, selectedKey, r -> r.put("worker", emptyWorker));
    emptyMutant.put("plan_targets_v", 2);
    Path emptyRecord = record(owned, "empty-parent-row", emptyMutant);
    run(owned, "field-empty-parent-success", 0, emptyRecord.toString(), emptyJar.toString());
    Map<String, Object> unknownNs = new LinkedHashMap<>(worker);
    unknownNs.put("ns", "q");
    recordCase(owned, "unknown-ns", baseJar,
        mutateRow(originalRecord, selectedKey, r -> r.put("worker", unknownNs)));
    recordCase(owned, "stale-owner", baseJar, mutateRow(originalRecord, selectedKey, r -> r.put("owner", owner + "/MissingOwner")));
    String staleMethod = "b2147483647".equals(row.get("method")) ? "b2147483646" : "b2147483647";
    recordCase(owned, "stale-method", baseJar, mutateRow(originalRecord, selectedKey, r -> r.put("method", staleMethod)));
    String staleClass = otherClass;
    recordCase(owned, "stale-class", baseJar, mutateRow(originalRecord, selectedKey, r -> r.put("class", staleClass)));
    recordCase(owned, "wrong-bank-x", baseJar, mutateRow(originalRecord, selectedKey, r -> r.put("bank_x", 1)));
    recordCase(owned, "wrong-bank-y", baseJar, mutateRow(originalRecord, selectedKey, r -> r.put("bank_y", 0)));
    jarCase(owned, "missing-class", 3, baseRecord, baseJar, Map.of(), Set.of(classEntry));
    jarCase(owned, "missing-link", 3, baseRecord, baseJar, Map.of(), Set.of(link.entry()));
    jarCase(owned, "missing-entry", 3, baseRecord, baseJar, Map.of(), Set.of(ENTRY));
    Map<String, Object> metadata = parse(json(link.value()));
    int matching = 0;
    for (Object item : array(metadata.get("bindings"))) {
      Map<String, Object> binding = object(item);
      if (worker.equals(binding.get("id"))) {
        int old = Json.num(binding.get("label"), "actual label");
        binding.put("label", old == 0 ? 1 : 0);
        matching++;
      }
    }
    check("actual full-identity link row exists exactly once", matching == 1);
    jarCase(owned, "changed-link-label", 3, baseRecord, baseJar, Map.of(link.entry(), json(metadata)), Set.of());
    Map<String, Object> entry = parse(entryBytes);
    entry.put("io", false);
    jarCase(owned, "entry-not-io", 3, baseRecord, baseJar, Map.of(ENTRY, json(entry)), Set.of());
    entry = parse(entryBytes);
    entry.put("declaring_module", string(entry.get("declaring_module")) + "_not_recorded");
    jarCase(owned, "entry-module", 3, baseRecord, baseJar, Map.of(ENTRY, json(entry)), Set.of());
    Path atCap = owned.resolve("record-at-cap.json");
    Files.write(atCap, new byte[RECORD_CAP]);
    run(owned, "record-at-cap-malformed", 3, atCap.toString(), baseJar.toString());
    Path oversized = owned.resolve("oversized-record.json");
    Files.write(oversized, new byte[RECORD_CAP + 1]);
    run(owned, "oversized-record", 4, oversized.toString(), baseJar.toString());
    jarCase(owned, "class-at-cap-malformed", 3, baseRecord, baseJar, Map.of(classEntry, new byte[CLASS_CAP]), Set.of());
    jarCase(owned, "class-over-cap", 4, baseRecord, baseJar, Map.of(classEntry, new byte[CLASS_CAP + 1]), Set.of());
    jarCase(owned, "link-at-cap-malformed", 3, baseRecord, baseJar, Map.of(link.entry(), new byte[LINK_CAP]), Set.of());
    jarCase(owned, "link-over-cap", 4, baseRecord, baseJar, Map.of(link.entry(), new byte[LINK_CAP + 1]), Set.of());
    // A different ZIP key is valid when its actual class owner and link binding
    // agree. Never force classEntry == owner + ".class".
    String alternateEntry = "test-only relocated/Actual Class.class";
    Map<String, Object> moved = parse(originalRecord);
    for (Object item : array(moved.get("targets"))) {
      Map<String, Object> r = object(item);
      if (classEntry.equals(r.get("class"))) {
        r.put("class", alternateEntry);
      }
    }
    Path movedRecord = record(owned, "independent-class-key", moved);
    Path movedJar = jar(owned, "independent-class-key", baseJar, Map.of(alternateEntry, classBytes), Set.of(classEntry));
    run(owned, "independent-class-key-success", 0, movedRecord.toString(), movedJar.toString());
    check("original record unchanged", Arrays.equals(originalRecord, Files.readAllBytes(sourceRecord)));
    check("original JAR unchanged", jarHash.equals(sha(Files.readAllBytes(sourceJar))));
    check("baseline owned record unchanged", Arrays.equals(originalRecord, Files.readAllBytes(baseRecord)));
    check("baseline owned JAR unchanged", jarHash.equals(sha(Files.readAllBytes(baseJar))));
    Files.writeString(owned.resolve("input-bindings.after.txt"), sourceRecord + " "
        + sha(Files.readAllBytes(sourceRecord)) + "\n" + sourceJar + " " + sha(Files.readAllBytes(sourceJar)) + "\n");
    System.out.println("AutoArchiveCheckTest: " + checks + " checks passed over supplied real archive/record");
  }
}
