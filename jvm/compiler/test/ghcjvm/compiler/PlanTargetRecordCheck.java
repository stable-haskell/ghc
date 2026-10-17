// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler;

import ghcjvm.rts.Json;
import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.lang.classfile.ClassFile;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashSet;
import java.util.HexFormat;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.jar.JarFile;

/**
 * TEST ONLY: the actual compiler's default-off structured target-record seam.
 *
 * <p>Run with the built compiler/RTS/BC classpath:
 * {@code java -cp CHECK_CLASSES:COMPILER_CP ghcjvm.compiler.PlanTargetRecordCheck
 * ABSENT_OWNED_DIR ENTRY.jstg.json DEPENDENCY.jstg.json [DEPENDENCY...] }.
 * All paths must be absolute. Inputs must be caller-bound, independently
 * validated REAL pinned-producer documents forming one executable program,
 * with no plan/lowering sidecars. The first document must own its recorded
 * entry; the final dependency must declare a different module. A bounded entry
 * with at least one target row is required, rather than a fabricated fixture.
 *
 * <p>This calls package {@link Main#run(String[])} in-process; the caller owns
 * the single-threaded JVM, strict filesystem/network sandbox and complete-tree
 * CPU/wall/RSS/process/output limits. It compiles four complete programs plus
 * nine early-refusal controls. No generated class or Haskell code is executed.
 * All copied inputs, original hashes, argv, raw diagnostics and products are
 * retained in the exclusively created directory. Nothing is deleted. Atomic
 * move unsupported behavior is UNTESTED: this check installs no provider/hook.
 *
 * <p>Focused selector {@code --jar-write-only ABSENT_OWNED_DIR BASELINE_RECORD
 * BASELINE_JAR ENTRY.jstg.json DEPENDENCY...} revalidates the caller-bound
 * real existing baseline record against the exact entry/JAR, copies record and
 * documents into the exclusive owned workdir, then reruns only the two final
 * JAR-write refusal probes (fresh absent vs copied prior record plus sentinel
 * preserved). No success recompilation; same assertions and retention
 * contract; default mode is unchanged when the token is absent.
 *
 * <p>Compile this ONE file with {@code javac --release 25 -Xlint:all -Werror
 * -cp COMPILER_CP -d CHECK_CLASSES <this-file>}. Source-only until that strict
 * build and the actual supplied-document check have run under an owned lease.
 */
public final class PlanTargetRecordCheck {
  private PlanTargetRecordCheck() {}

  private record Result(int status, byte[] out, byte[] err) {}
  private record Manifest(Map<String, Object> value) {}
  private static int checks;

  private static void check(String label, boolean ok) {
    if (!ok) {
      throw new AssertionError(label);
    }
    checks++;
  }

  private static String sha(byte[] bytes) throws Exception {
    return HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes));
  }

  private static Map<String, Object> object(Object value) throws Json.Refused {
    return Json.obj(value, "target-record check object");
  }

  private static List<Object> array(Object value) throws Json.Refused {
    return Json.arr(value, "target-record check array");
  }

  private static String string(Object value) throws Json.Refused {
    return Json.str(value, "target-record check string");
  }

  private static Map<String, Object> parse(byte[] bytes) throws Json.Refused {
    return object(Json.parse(bytes, 128));
  }

  private static String module(Path path) throws Exception {
    return string(object(object(Json.parse(Files.readAllBytes(path))).get("module")).get("name"));
  }

  private static Set<String> binders(Path path) throws Exception {
    Set<String> result = new HashSet<>();
    for (Object item : array(object(Json.parse(Files.readAllBytes(path))).get("bindings"))) {
      Map<String, Object> group = object(item);
      List<Object> entries = group.containsKey("binds") ? array(group.get("binds"))
          : group.containsKey("binder") ? List.of(item) : List.of();
      for (Object entry : entries) {
        Map<String, Object> id = object(object(object(entry).get("binder")).get("id"));
        check("original top-level full identities are unique", result.add(Json.render(id)));
      }
    }
    return result;
  }

  private static List<String> command(Path jar, Path record, List<Path> docs) {
    List<String> args = new ArrayList<>(List.of("--require-entry", "--jar", jar.toString()));
    if (record != null) {
      args.add("--record-targets=" + record);
    }
    docs.forEach(path -> args.add(path.toString()));
    return args;
  }

  private static Result run(Path owned, String name, List<String> args) throws Exception {
    Path log = Files.createDirectory(owned.resolve(name));
    Files.writeString(log.resolve("argv.json"), Json.render(args), StandardCharsets.UTF_8);
    ByteArrayOutputStream outBytes = new ByteArrayOutputStream();
    ByteArrayOutputStream errBytes = new ByteArrayOutputStream();
    PrintStream savedOut = System.out;
    PrintStream savedErr = System.err;
    int status = -999;
    try (PrintStream out = new PrintStream(outBytes, true, StandardCharsets.UTF_8);
         PrintStream err = new PrintStream(errBytes, true, StandardCharsets.UTF_8)) {
      System.setOut(out);
      System.setErr(err);
      status = Main.run(args.toArray(String[]::new));
    } finally {
      System.setOut(savedOut);
      System.setErr(savedErr);
      Files.write(log.resolve("stdout.bin"), outBytes.toByteArray());
      Files.write(log.resolve("stderr.bin"), errBytes.toByteArray());
      Files.writeString(log.resolve("status.txt"), Integer.toString(status));
    }
    return new Result(status, outBytes.toByteArray(), errBytes.toByteArray());
  }

  private static void success(Result result) {
    check("actual compiler succeeds with empty stdout", result.status() == 0
        && result.out().length == 0);
  }

  private static byte[] zipBytes(JarFile jar, String name) throws Exception {
    var entry = jar.getJarEntry(name);
    check("actual ZIP entry exists: " + name, entry != null && !entry.isDirectory());
    try (var input = jar.getInputStream(entry)) {
      return input.readAllBytes();
    }
  }

  private static void validateRecord(Path recordPath, Path jarPath, Path entryDoc)
      throws Exception {
    byte[] bytes = Files.readAllBytes(recordPath);
    check("record is nonempty and within 1MiB", bytes.length > 0 && bytes.length <= 1048576);
    Map<String, Object> record = parse(bytes);
    check("exact record version", Integer.valueOf(2).equals(record.get("plan_targets_v")));
    check("SHA binds EXACT entry input bytes", sha(Files.readAllBytes(entryDoc)).equals(record.get("doc_sha256")));
    try (JarFile jar = new JarFile(jarPath.toFile())) {
      Map<String, Object> entry = parse(zipBytes(jar, "META-INF/ghcjvm/entry.json"));
      check("entry is an IO entry", Boolean.TRUE.equals(entry.get("io")));
      check("record uses compiler-recorded declaring module", entry.get("declaring_module").equals(record.get("entry_doc")));
      check("first actual document owns recorded entry", module(entryDoc).equals(record.get("entry_doc")));
      if (Boolean.TRUE.equals(record.get("outside_auto_budget"))) {
        check("exact out-of-budget marker shape", record.keySet().equals(Set.of(
            "plan_targets_v", "entry_doc", "doc_sha256", "outside_auto_budget")));
        throw new IllegalArgumentException("UNRUN: supplied real entry exceeds auto budget; row controls require a bounded actual entry");
      }
      check("exact ordinary record shape", record.keySet().equals(Set.of(
          "plan_targets_v", "entry_doc", "doc_sha256", "targets")));
      List<Object> rows = array(record.get("targets"));
      check("bounded nonempty actual target rows", !rows.isEmpty() && rows.size() <= 1024);
      Set<String> original = binders(entryDoc);
      Set<String> identities = new HashSet<>();
      Set<List<String>> methods = new HashSet<>();
      List<Manifest> manifests = new ArrayList<>();
      Set<String> zipNames = new HashSet<>();
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        var item = entries.nextElement();
        check("no duplicate ZIP entries", zipNames.add(item.getName()));
        if (item.getName().endsWith(".link.json")) {
          manifests.add(new Manifest(parse(zipBytes(jar, item.getName()))));
        }
      }
      for (Object value : rows) {
        Map<String, Object> row = object(value);
        check("exact row keys", row.keySet().equals(Set.of("worker", "owner", "method", "class", "bank_x", "bank_y")));
        Map<String, Object> worker = object(row.get("worker"));
        Set<String> keys = new HashSet<>(Set.of("entity", "unit", "module", "name", "ns"));
        if (worker.containsKey("ord")) {
          keys.add("ord");
        }
        if (worker.containsKey("parent")) {
          keys.add("parent");
        }
        check("exact full identity including optional ord/parent", worker.keySet().equals(keys));
        if (worker.containsKey("parent")) {
          check("parent is preserved exactly as a string", worker.get("parent") instanceof String);
        }
        String id = Json.render(worker);
        check("no duplicate or ghost full identities", identities.add(id) && original.contains(id));
        String owner = string(row.get("owner"));
        String method = string(row.get("method"));
        String classEntry = string(row.get("class"));
        check("canonical b<label>", method.matches("b(?:0|[1-9][0-9]*)"));
        check("fixed bank protocol", Integer.valueOf(0).equals(row.get("bank_x")) && Integer.valueOf(1).equals(row.get("bank_y")));
        check("unique owner/method", methods.add(List.of(owner, method)));
        // Bind independent record strings against ACTUAL class bytes, never
        // derive an archive entry from owner or document spelling.
        var model = ClassFile.of().parse(zipBytes(jar, classEntry));
        check("recorded owner is actual emitted class", model.thisClass().asInternalName().equals(owner));
        check("actual b(Fiber)I exists", model.methods().stream().anyMatch(m ->
            m.methodName().stringValue().equals(method)
                && m.methodType().stringValue().equals("(Lghcjvm/rts/Fiber;)I")));
        int hits = 0;
        for (Manifest manifest : manifests) {
          if (!owner.equals(manifest.value().get("class"))) {
            continue;
          }
          for (Object binding : array(manifest.value().get("bindings"))) {
            Map<String, Object> b = object(binding);
            if (id.equals(Json.render(b.get("id")))) {
              check("target has admitted callable link binding", Set.of("function", "caf").contains(b.get("kind")) && !b.containsKey("refusal"));
              check("method equals actual link label", ("b" + b.get("label")).equals(method));
              hits++;
            }
          }
        }
        check("one actual matching link binding", hits == 1);
      }
    }
  }

  private static void failure(Path owned, String name, Path jar, Path record,
      List<Path> docs, int status, byte[] preserved) throws Exception {
    Result result = run(owned, name, command(jar, record, docs));
    check(name + " actual refusal status", result.status() == status);
    check(name + " meaningful diagnostic", result.err().length != 0 && result.out().length == 0);
    if (preserved == null) {
      check(name + " publishes NO success record", !Files.exists(record, LinkOption.NOFOLLOW_LINKS));
    } else {
      check(name + " preserves prior successful record", Arrays.equals(preserved, Files.readAllBytes(record)));
    }
  }

  private static void aliasRefusal(Path owned, String name, Path jar, Path record,
      List<Path> docs, Path input, byte[] originalInput) throws Exception {
    Result result = run(owned, name, command(jar, record, docs));
    check(name + " is an early usage refusal", result.status() == 2);
    check(name + " has a record diagnostic", result.out().length == 0
        && new String(result.err(), StandardCharsets.UTF_8).contains("record"));
    check(name + " leaves no fresh JAR", !Files.exists(jar, LinkOption.NOFOLLOW_LINKS));
    check(name + " preserves supplied input copy", Arrays.equals(originalInput, Files.readAllBytes(input)));
  }

  private static void jarWriteOnly(String[] args) throws Exception {
    if (args.length < 6) {
      throw new IllegalArgumentException("UNRUN: expected --jar-write-only ABSENT_OWNED_DIR BASELINE_RECORD BASELINE_JAR ENTRY_DOC DEPENDENCY_DOC [DEPENDENCY...]");
    }
    for (int i = 1; i < args.length; i++) {
      if (!Path.of(args[i]).isAbsolute()) {
        throw new IllegalArgumentException("UNRUN: all paths must be absolute");
      }
    }
    Path owned = Files.createDirectory(Path.of(args[1]));
    Path baselineRecord = Path.of(args[2]);
    Path baselineJar = Path.of(args[3]);
    check("real baseline record", Files.isRegularFile(baselineRecord));
    check("real baseline recorded JAR", Files.isRegularFile(baselineJar));
    byte[] baselineRecordBytes = Files.readAllBytes(baselineRecord);
    byte[] baselineJarBytes = Files.readAllBytes(baselineJar);
    Path inputDir = Files.createDirectory(owned.resolve("exact supplied documents"));
    List<Path> docs = new ArrayList<>();
    List<String> bindings = new ArrayList<>();
    for (int i = 4; i < args.length; i++) {
      Path input = Path.of(args[i]);
      check("real input file", Files.isRegularFile(input));
      check("no caller plan sidecar", !Files.exists(PlanBridge.sidecarFor(input), LinkOption.NOFOLLOW_LINKS));
      byte[] bytes = Files.readAllBytes(input);
      Path copy = inputDir.resolve("D" + (i - 3) + ".jstg.json");
      Files.write(copy, bytes);
      docs.add(copy);
      bindings.add(input + " " + sha(bytes));
    }
    Files.writeString(owned.resolve("input-bindings.before.txt"), String.join("\n", bindings) + "\n");
    Path entry = docs.get(0);
    check("entry is NOT the last supplied document", !module(entry).equals(module(docs.get(docs.size() - 1))));
    Path record = owned.resolve("targets.json");
    Files.write(record, baselineRecordBytes);
    byte[] originalRecord = Files.readAllBytes(record);
    Path sentinel = owned.resolve("owned-temp-sentinel.txt");
    byte[] sentinelBytes = "preserve existing temp target\n".getBytes(StandardCharsets.UTF_8);
    Files.write(sentinel, sentinelBytes);
    Path fixedTemp = Files.createSymbolicLink(owned.resolve("targets.json.new"), sentinel);
    validateRecord(record, baselineJar, entry);
    Path impossibleJar = Files.createDirectory(owned.resolve("occupied.jar"));
    Files.writeString(impossibleJar.resolve("unowned-by-compiler.txt"), "preserve me\n");
    failure(owned, "jar-write-fresh", impossibleJar, owned.resolve("jar-failure.json"), docs, 4, null);
    failure(owned, "jar-write-preserve", impossibleJar, record, docs, 4, originalRecord);
    check("failed JAR output preserves existing data", Files.readString(impossibleJar.resolve("unowned-by-compiler.txt")).equals("preserve me\n"));
    check("preexisting record temp symlink survives", Files.isSymbolicLink(fixedTemp)
        && Files.readSymbolicLink(fixedTemp).equals(sentinel));
    check("preexisting temp target bytes survive", Arrays.equals(sentinelBytes, Files.readAllBytes(sentinel)));
    List<String> after = new ArrayList<>();
    for (int i = 4; i < args.length; i++) {
      after.add(Path.of(args[i]) + " " + sha(Files.readAllBytes(Path.of(args[i]))));
    }
    Files.writeString(owned.resolve("input-bindings.after.txt"), String.join("\n", after) + "\n");
    check("supplied actual documents unchanged", bindings.equals(after));
    check("caller baseline record stable", Arrays.equals(baselineRecordBytes, Files.readAllBytes(baselineRecord)));
    check("caller baseline JAR stable", Arrays.equals(baselineJarBytes, Files.readAllBytes(baselineJar)));
    System.out.println("PlanTargetRecordCheck: " + checks + " checks passed over supplied real documents");
  }

  public static void main(String[] args) throws Exception {
    if (args.length > 0 && args[0].equals("--jar-write-only")) {
      jarWriteOnly(args);
      return;
    }
    if (args.length < 3) {
      throw new IllegalArgumentException("UNRUN: expected ABSENT_OWNED_DIR ENTRY_DOC DEPENDENCY_DOC [DEPENDENCY...]");
    }
    for (String arg : args) {
      if (!Path.of(arg).isAbsolute()) {
        throw new IllegalArgumentException("UNRUN: all paths must be absolute");
      }
    }
    Path owned = Files.createDirectory(Path.of(args[0]));
    Path inputDir = Files.createDirectory(owned.resolve("exact supplied documents"));
    List<Path> docs = new ArrayList<>();
    List<String> bindings = new ArrayList<>();
    for (int i = 1; i < args.length; i++) {
      Path input = Path.of(args[i]);
      check("real input file", Files.isRegularFile(input));
      check("no caller plan sidecar", !Files.exists(PlanBridge.sidecarFor(input), LinkOption.NOFOLLOW_LINKS));
      byte[] bytes = Files.readAllBytes(input);
      Path copy = inputDir.resolve("D" + i + ".jstg.json");
      Files.write(copy, bytes);
      docs.add(copy);
      bindings.add(input + " " + sha(bytes));
    }
    Files.writeString(owned.resolve("input-bindings.before.txt"), String.join("\n", bindings) + "\n");
    Path entry = docs.get(0);
    check("entry is NOT the last supplied document", !module(entry).equals(module(docs.get(docs.size() - 1))));
    Path ordinary = owned.resolve("ordinary.jar");
    Path recorded = owned.resolve("recorded.jar");
    Path record = owned.resolve("targets.json");
    Result defaultOff = run(owned, "default-off", command(ordinary, null, docs));
    success(defaultOff);
    check("default off creates no record", !Files.exists(record));
    try (var children = Files.list(owned)) {
      check("default off creates only normal outputs", children.map(path -> path.getFileName().toString()).collect(java.util.stream.Collectors.toSet())
          .equals(Set.of("exact supplied documents", "input-bindings.before.txt", "default-off", "ordinary.jar")));
    }
    byte[] aliasInput = Files.readAllBytes(entry);
    Path sameJarRecord = owned.resolve("same-jar-and-record.jar");
    aliasRefusal(owned, "record-is-jar", sameJarRecord, sameJarRecord, docs, entry, aliasInput);
    aliasRefusal(owned, "record-is-input", owned.resolve("input-alias-output.jar"), entry, docs, entry, aliasInput);
    Path inputAlias = Files.createSymbolicLink(owned.resolve("record-input-alias.json"), entry);
    aliasRefusal(owned, "record-symlinks-input", owned.resolve("symlink-alias-output.jar"), inputAlias, docs, entry, aliasInput);
    check("input alias itself survives", Files.isSymbolicLink(inputAlias) && Files.readSymbolicLink(inputAlias).equals(entry));
    Path realDir = Files.createDirectory(owned.resolve("real output parent"));
    Path aliasParent = Files.createSymbolicLink(owned.resolve("aliased output parent"), realDir);
    aliasRefusal(owned, "record-parent-symlinks-jar-parent", realDir.resolve("X.jar"),
        aliasParent.resolve("X.jar"), docs, entry, aliasInput);
    check("output parent alias itself survives", Files.isSymbolicLink(aliasParent)
        && Files.readSymbolicLink(aliasParent).equals(realDir));
    Path dotBase = Files.createDirectory(owned.resolve("dotdot base"));
    Path realChild = Files.createDirectory(realDir.resolve("child"));
    Path dotLink = Files.createSymbolicLink(dotBase.resolve("link"), realChild);
    aliasRefusal(owned, "record-parent-symlink-dotdot", realDir.resolve("X.jar"),
        dotLink.resolve("..").resolve("X.jar"), docs, entry, aliasInput);
    check("dotdot parent alias itself survives", Files.isSymbolicLink(dotLink)
        && Files.readSymbolicLink(dotLink).equals(realChild));
    Path sentinel = owned.resolve("owned-temp-sentinel.txt");
    byte[] sentinelBytes = "preserve existing temp target\n".getBytes(StandardCharsets.UTF_8);
    Files.write(sentinel, sentinelBytes);
    Path fixedTemp = Files.createSymbolicLink(owned.resolve("targets.json.new"), sentinel);
    Result recordOn = run(owned, "record-on", command(recorded, record, docs));
    success(recordOn);
    // Binding refusals can be diagnostic on an otherwise successful whole
    // program. Keep all raw bytes and prove recording changes none of them.
    check("record flag never changes compiler diagnostics", Arrays.equals(defaultOff.err(), recordOn.err()));
    check("preexisting record temp symlink survives", Files.isSymbolicLink(fixedTemp)
        && Files.readSymbolicLink(fixedTemp).equals(sentinel));
    check("preexisting temp target bytes survive", Arrays.equals(sentinelBytes, Files.readAllBytes(sentinel)));
    check("record flag never changes program JAR bytes", Arrays.equals(Files.readAllBytes(ordinary), Files.readAllBytes(recorded)));
    validateRecord(record, recorded, entry);
    byte[] originalRecord = Files.readAllBytes(record);
    Path missing = inputDir.resolve("missing.jstg.json");
    Path malformed = inputDir.resolve("malformed.jstg.json");
    byte[] entryBytes = Files.readAllBytes(entry);
    byte[] broken = Arrays.copyOf(entryBytes, entryBytes.length + 1);
    broken[broken.length - 1] = '\n'; // Real canonical-reader refusal, no model substitute.
    Files.write(malformed, broken);
    for (Path bad : List.of(missing, malformed)) {
      List<Path> badDocs = new ArrayList<>(docs);
      badDocs.set(0, bad);
      String name = bad.getFileName().toString();
      int status = bad.equals(missing) ? 4 : 3;
      failure(owned, name + "-fresh", owned.resolve(name + ".jar"), owned.resolve(name + ".json"), badDocs, status, null);
      failure(owned, name + "-preserve", owned.resolve(name + "-preserved.jar"), record, badDocs, status, originalRecord);
    }
    Path impossibleJar = Files.createDirectory(owned.resolve("occupied.jar"));
    Files.writeString(impossibleJar.resolve("unowned-by-compiler.txt"), "preserve me\n");
    failure(owned, "jar-write-fresh", impossibleJar, owned.resolve("jar-failure.json"), docs, 4, null);
    failure(owned, "jar-write-preserve", impossibleJar, record, docs, 4, originalRecord);
    check("failed JAR output preserves existing data", Files.readString(impossibleJar.resolve("unowned-by-compiler.txt")).equals("preserve me\n"));
    List<String> after = new ArrayList<>();
    for (int i = 1; i < args.length; i++) {
      after.add(Path.of(args[i]) + " " + sha(Files.readAllBytes(Path.of(args[i]))));
    }
    Files.writeString(owned.resolve("input-bindings.after.txt"), String.join("\n", after) + "\n");
    check("supplied actual documents unchanged", bindings.equals(after));
    System.out.println("PlanTargetRecordCheck: " + checks + " checks passed over supplied real documents");
  }
}
