// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.io.ByteArrayOutputStream;
import java.io.DataOutputStream;
import java.io.IOException;
import java.lang.classfile.ClassFile;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HexFormat;
import java.util.List;
import java.util.Map;
import java.util.zip.ZipEntry;
import java.util.zip.ZipFile;
import java.util.zip.ZipOutputStream;

/**
 * Contract checks for {@link EntryRecord} and {@link JarAsm}: frozen
 * entry.json bytes, write/read roundtrips, root Ident exactness (entity,
 * unit, module, ns, name, no ord, no target), every read/assemble refusal,
 * byte-identical rebuilds, manifest and timestamp pins, opaque passthrough
 * of link, native, dep, and asset bytes, and the real pinned dependency
 * (multi-release merge, signature/module stripping, and an MD5 run through
 * the assembled jar).
 *
 * <pre>
 * java -cp ... ghcjvm.compiler.JarAsmCheck [fixtures/jarasm [depJar]]
 * </pre>
 *
 * <p>The real-dependency leg reads the pinned Bouncy Castle jar from an
 * explicit {@code depJar} argument when given, else from
 * {@code $BUILD_ROOT/deps} (or {@code .build/deps} when unset). The jar
 * is a build input, not a source fixture: it must never be copied into
 * {@code fixtures/jarasm}. When the jar is absent the leg skips loudly
 * instead of passing silently.
 */
final class JarAsmCheck {
  private static int checks;

  private JarAsmCheck() {}

  /** Frozen example bytes, pinned byte-exactly (root Ident, no ord, no target). */
  private static final String GOOD_JSON =
      "{\"declaring_module\":\"Main\",\"entry\":{\"entity\":\"binding\",\"module\":\":Main\","
          + "\"name\":\"main\",\"ns\":\"v\",\"unit\":\"main\"},\"io\":true,\"schema\":1}";

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
  }

  private interface Throwing {
    void run() throws Exception;
  }

  private static void expectState(String name, Throwing body, String fragment) {
    try {
      body.run();
    } catch (IllegalStateException e) {
      check(name + " refuses", e.getMessage() != null && e.getMessage().contains(fragment));
      check(name + " names entry.json/jarasm", e.getMessage().startsWith("entry.json: ")
          || e.getMessage().startsWith("jarasm: "));
      return;
    } catch (Exception e) {
      throw new AssertionError(name + " threw " + e);
    }
    throw new AssertionError(name + " accepted");
  }

  private static void expectIo(String name, Throwing body, String fragment) {
    try {
      body.run();
    } catch (IOException e) {
      check(name + " refuses", e.getMessage() != null && e.getMessage().contains(fragment));
      return;
    } catch (Exception e) {
      throw new AssertionError(name + " threw " + e);
    }
    throw new AssertionError(name + " accepted");
  }

  private static void expectArg(String name, Throwing body, String fragment) {
    try {
      body.run();
    } catch (IllegalArgumentException e) {
      check(name + " refuses", e.getMessage() != null && e.getMessage().contains(fragment));
      return;
    } catch (Exception e) {
      throw new AssertionError(name + " threw " + e);
    }
    throw new AssertionError(name + " accepted");
  }

  // ============================================================== scaffolding

  private static Path stage(String prefix) throws IOException {
    return Files.createTempDirectory(prefix);
  }

  /**
   * D-050: no leftover publish temps beside {@code outJar}. Temps are
   * unique ({@code <name>.<random>.tmp}), so the check matches the
   * whole family, not one fixed name: a leftover from a concurrent
   * build or a retried publish would match too.
   */
  private static boolean noTmpSiblings(Path dir, String prefix) throws IOException {
    try (var stream = Files.list(dir)) {
      return stream.map(p -> p.getFileName().toString())
          .noneMatch(n -> n.startsWith(prefix) && n.endsWith(".tmp"));
    }
  }

  private static void writeFile(Path file, byte[] bytes) throws IOException {
    if (file.getParent() != null) {
      Files.createDirectories(file.getParent());
    }
    Files.write(file, bytes);
  }

  private static byte[] fixture(Path fixtures, String name) throws IOException {
    return Files.readAllBytes(fixtures.resolve(name));
  }

  /** Stage a fixture as the entry resource and read it back as a record. */
  private static EntryRecord readFixture(Path fixtures, String name) throws IOException {
    Path dir = stage("jarasm-entry-");
    writeFile(dir.resolve(EntryRecord.ENTRY_PATH), fixture(fixtures, name));
    return EntryRecord.read(dir);
  }

  private static void expectBadFixture(Path fixtures, String name, String fragment) {
    expectState(name, () -> readFixture(fixtures, name), fragment);
  }

  /** A tiny valid class: this name, super java/lang/Object, no members. */
  private static byte[] tinyClass(String internalName) throws IOException {
    ByteArrayOutputStream bytes = new ByteArrayOutputStream();
    DataOutputStream out = new DataOutputStream(bytes);
    out.writeInt(0xCAFEBABE);
    out.writeShort(0);
    out.writeShort(65);
    out.writeShort(5);
    out.writeByte(1);
    out.writeUTF(internalName);
    out.writeByte(7);
    out.writeShort(1);
    out.writeByte(1);
    out.writeUTF("java/lang/Object");
    out.writeByte(7);
    out.writeShort(3);
    out.writeShort(0x0021);
    out.writeShort(2);
    out.writeShort(4);
    out.writeShort(0);
    out.writeShort(0);
    out.writeShort(0);
    out.writeShort(0);
    out.flush();
    return bytes.toByteArray();
  }

  /** Opaque dropped-metadata bytes (strip rules are name-based). */
  private static byte[] sigBytes() {
    return "stripped".getBytes(StandardCharsets.UTF_8);
  }

  private static byte[] jarBytes(Path jar, String name) throws IOException {
    try (ZipFile zip = new ZipFile(jar.toFile())) {
      ZipEntry found = zip.getEntry(name);
      if (found == null) {
        throw new IOException("missing jar entry " + name);
      }
      return zip.getInputStream(found).readAllBytes();
    }
  }

  private static List<String> jarOrder(Path jar) throws IOException {
    List<String> names = new ArrayList<>();
    try (ZipFile zip = new ZipFile(jar.toFile())) {
      var entries = zip.entries();
      while (entries.hasMoreElements()) {
        names.add(entries.nextElement().getName());
      }
    }
    return names;
  }

  private static String sha256(Path file) throws Exception {
    return sha256Bytes(Files.readAllBytes(file));
  }

  private static String sha256Bytes(byte[] bytes) throws Exception {
    return HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes));
  }

  /** Build a synthetic dependency jar from entry name to bytes. */
  private static Path makeDep(Path dir, String file, Map<String, byte[]> entries) throws IOException {
    Path dep = dir.resolve(file);
    try (ZipOutputStream zip = new ZipOutputStream(Files.newOutputStream(dep))) {
      for (Map.Entry<String, byte[]> e : entries.entrySet()) {
        zip.putNextEntry(new ZipEntry(e.getKey()));
        zip.write(e.getValue());
        zip.closeEntry();
      }
    }
    return dep;
  }

  // =================================================================== entry

  private static void entryModel(Path fixtures) throws Exception {
    check("good fixture is the frozen bytes", Arrays.equals(fixture(fixtures, "entry.good.json"),
        GOOD_JSON.getBytes(StandardCharsets.UTF_8)));

    EntryRecord good = readFixture(fixtures, "entry.good.json");
    check("good unit", good.unit().equals("main"));
    check("good module", good.module().equals(":Main"));
    check("good name", good.name().equals("main"));
    check("good declaringModule", good.declaringModule().equals("Main"));
    check("good io", good.io());
    check("good bytes carry no ord", !GOOD_JSON.contains("ord"));
    check("good bytes carry no target", !GOOD_JSON.contains("target"));

    Path round = stage("jarasm-round-");
    EntryRecord.write(round, good);
    check("write is byte-exact incl key order", Arrays.equals(
        Files.readAllBytes(round.resolve(EntryRecord.ENTRY_PATH)),
        GOOD_JSON.getBytes(StandardCharsets.UTF_8)));
    check("write/read roundtrip", EntryRecord.read(round).equals(good));

    EntryRecord mainis = readFixture(fixtures, "entry.mainis.json");
    check("mainis declaringModule", mainis.declaringModule().equals("Other"));
    check("mainis io", !mainis.io());
    check("mainis keeps root ident",
        mainis.unit().equals("main")
            && mainis.module().equals(":Main")
            && mainis.name().equals("main"));
    check("mainis roundtrip",
        EntryRecord.forMain("Other", false).equals(mainis)
            && mainis.toJson().contains("\"declaring_module\":\"Other\""));

    check("forMain builds the frozen record", EntryRecord.forMain("Main", true).equals(good));
  }

  private static void entryNegatives(Path fixtures) throws Exception {
    expectBadFixture(fixtures, "entry.bad.corrupt.json", "not canonical JSON");
    expectBadFixture(fixtures, "entry.bad.schema.json", "\"schema\" must be 1");
    expectBadFixture(fixtures, "entry.bad.unknown.json", "unknown top-level key \"zzz\"");
    expectBadFixture(fixtures, "entry.bad.ord.json", "must not carry \"ord\"");
    expectBadFixture(fixtures, "entry.bad.empty.json", "must be a non-empty string");
    expectBadFixture(fixtures, "entry.bad.ns.json", "entry \"ns\" must be \"v\"");
    expectBadFixture(fixtures, "entry.bad.entity.json", "entry \"entity\" must be \"binding\"");
    expectBadFixture(fixtures, "entry.bad.unit.json", "entry \"unit\" must be \"main\"");
    expectBadFixture(fixtures, "entry.bad.target.json", "unknown top-level key \"target\"");

    Path empty = stage("jarasm-noentry-");
    expectIo("missing entry in dir", () -> EntryRecord.read(empty), "missing");
    expectIo("missing input path",
        () -> EntryRecord.read(empty.resolve("no-such.jar")), "missing input");
    Path bare = stage("jarasm-bare-");
    Path bareJar = bare.resolve("bare.jar");
    try (ZipOutputStream zip = new ZipOutputStream(Files.newOutputStream(bareJar))) {
      zip.putNextEntry(new ZipEntry("filler.txt"));
      zip.write(new byte[] {1});
      zip.closeEntry();
    }
    expectIo("jar without entry", () -> EntryRecord.read(bareJar), "missing from jar");

    expectArg("root unit pinned", () -> new EntryRecord("other", ":Main", "main", "Main", true),
        "entry \"unit\" must be \"main\"");
    expectArg("root module pinned", () -> new EntryRecord("main", "Main", "main", "Main", true),
        "entry \"module\" must be \":Main\"");
    expectArg("root name pinned", () -> new EntryRecord("main", ":Main", "run", "Main", true),
        "entry \"name\" must be \"main\"");
    expectArg("empty declaringModule",
        () -> new EntryRecord("main", ":Main", "main", "", true), "must be a non-empty string");
    expectArg("empty root name",
        () -> new EntryRecord("main", ":Main", "", "Main", true), "must be a non-empty string");
  }

  // ================================================================ assemble

  private record Program(Path classes, Path rts, Path dep, Path nativeDir, EntryRecord entry) {}

  private static Program program(Path fixtures) throws Exception {
    Path root = stage("jarasm-prog-");
    Path classes = root.resolve("classes");
    writeFile(classes.resolve("ghcjvm/out/Main.class"), tinyClass("ghcjvm/out/Main"));
    writeFile(classes.resolve("ghcjvm/out/Main.link.json"), fixture(fixtures, "link.sample.json"));
    Path rts = root.resolve("rts");
    writeFile(rts.resolve("ghcjvm/rts/RT.class"), tinyClass("ghcjvm/rts/RT"));
    Path dep = root.resolve("dep.jar");
    try (ZipOutputStream zip = new ZipOutputStream(Files.newOutputStream(dep))) {
      zip.putNextEntry(new ZipEntry("dep/"));
      zip.closeEntry();
      zip.putNextEntry(new ZipEntry("META-INF/MANIFEST.MF"));
      zip.write("Manifest-Version: 1.0\nBogus: yes\n".getBytes(StandardCharsets.UTF_8));
      zip.closeEntry();
      zip.putNextEntry(new ZipEntry("dep/Sub.class"));
      zip.write(tinyClass("dep/Sub"));
      zip.closeEntry();
      zip.putNextEntry(new ZipEntry("dep/data.txt"));
      zip.write("dep-data".getBytes(StandardCharsets.UTF_8));
      zip.closeEntry();
    }
    Path nativeDir = root.resolve("native");
    writeFile(nativeDir.resolve("native.json"), fixture(fixtures, "native.sample.json"));
    writeFile(nativeDir.resolve("asset.txt"), fixture(fixtures, "asset.txt"));
    byte[] blob = new byte[512];
    for (int i = 0; i < blob.length; i++) {
      blob[i] = (byte) (i * 31 + 7);
    }
    writeFile(nativeDir.resolve("blob.bin"), blob);
    writeFile(nativeDir.resolve("sub/nested.txt"), "nested".getBytes(StandardCharsets.UTF_8));
    EntryRecord entry = EntryRecord.forMain("Main", true);
    return new Program(classes, rts, dep, nativeDir, entry);
  }

  private static void assembleHappy(Path fixtures) throws Exception {
    Program p = program(fixtures);
    Path out = p.classes().getParent().resolve("out.jar");
    JarAsm.assemble(p.classes(), p.rts(), List.of(p.dep()), p.entry(), p.nativeDir(), out);

    List<String> names = JarAsm.verify(out);
    List<String> want = new ArrayList<>(List.of("META-INF/MANIFEST.MF", "META-INF/ghcjvm/entry.json",
        "META-INF/ghcjvm/native.json", "NATIVE/asset.txt", "NATIVE/blob.bin", "NATIVE/sub/nested.txt",
        "dep/Sub.class", "dep/data.txt", "ghcjvm/out/Main.class", "ghcjvm/out/Main.link.json",
        "ghcjvm/rts/RT.class"));
    want.sort(String::compareTo);
    check("verify lists the exact entry set", names.equals(want));
    check("dep MANIFEST.MF replaced, not duplicated",
        names.stream().filter(n -> n.equals("META-INF/MANIFEST.MF")).count() == 1);
    check("dep dir entry skipped", names.stream().noneMatch(n -> n.equals("dep/")));

    check("entry.json bytes exact", Arrays.equals(
        jarBytes(out, EntryRecord.ENTRY_PATH), GOOD_JSON.getBytes(StandardCharsets.UTF_8)));
    check("entry reads back from jar", EntryRecord.read(out).equals(p.entry()));
    check("link.json passthrough exact", Arrays.equals(jarBytes(out, "ghcjvm/out/Main.link.json"),
        fixture(fixtures, "link.sample.json")));
    check("native.json passthrough exact", Arrays.equals(jarBytes(out, "META-INF/ghcjvm/native.json"),
        fixture(fixtures, "native.sample.json")));
    check("asset passthrough exact incl newline", Arrays.equals(jarBytes(out, "NATIVE/asset.txt"),
        fixture(fixtures, "asset.txt")));
    byte[] blob = Files.readAllBytes(p.nativeDir().resolve("blob.bin"));
    check("binary asset passthrough exact", Arrays.equals(jarBytes(out, "NATIVE/blob.bin"), blob));
    check("nested native maps under NATIVE/",
        new String(jarBytes(out, "NATIVE/sub/nested.txt"), StandardCharsets.UTF_8).equals("nested"));
    check("dep class merged",
        Arrays.equals(jarBytes(out, "dep/Sub.class"), tinyClass("dep/Sub")));
    check("dep resource merged",
        new String(jarBytes(out, "dep/data.txt"), StandardCharsets.UTF_8).equals("dep-data"));

    byte[] manifest = jarBytes(out, JarAsm.MANIFEST_PATH);
    check("manifest bytes exact", Arrays.equals(manifest, JarAsm.manifestBytes()));
    String text = new String(manifest, StandardCharsets.UTF_8);
    check("manifest Main-Class pinned", text.contains("Main-Class: ghcjvm.rts.JarMain\r\n"));
    check("manifest native access pinned",
        text.contains("Enable-Native-Access: ALL-UNNAMED\r\n"));
    check("manifest multi-release pinned", text.contains("Multi-Release: true\r\n"));
    check("manifest spec version pinned", text.contains("Specification-Version: 0.1\r\n"));
    check("manifest created-by pinned", text.contains("Created-By: ghcjvm JarAsm\r\n"));
    try (java.util.jar.JarFile jar = new java.util.jar.JarFile(out.toFile())) {
      var attrs = jar.getManifest().getMainAttributes();
      check("manifest parses: Main-Class",
          "ghcjvm.rts.JarMain".equals(attrs.getValue("Main-Class")));
      check("manifest parses: Enable-Native-Access",
          "ALL-UNNAMED".equals(attrs.getValue("Enable-Native-Access")));
      check("manifest parses: Multi-Release", "true".equals(attrs.getValue("Multi-Release")));
    }

    try (ZipFile zip = new ZipFile(out.toFile())) {
      var entries = zip.entries();
      boolean any = false;
      while (entries.hasMoreElements()) {
        any = true;
        ZipEntry e = entries.nextElement();
        if (!JarAsm.ENTRY_TIME.equals(e.getTimeLocal())) {
          throw new AssertionError(
              "timestamp drift on " + e.getName() + ": " + e.getTimeLocal());
        }
      }
      check("every entry carries the fixed timestamp", any);
    }
    check("fixed DOS time is 2000-01-01T00:00",
        JarAsm.ENTRY_TIME.equals(java.time.LocalDateTime.of(2000, 1, 1, 0, 0)));
    List<String> order = jarOrder(out);
    check("manifest written first", order.get(0).equals(JarAsm.MANIFEST_PATH));
    check("entries after the manifest sorted",
        order.subList(1, order.size()).equals(want.stream()
            .filter(n -> !n.equals(JarAsm.MANIFEST_PATH)).sorted().toList()));

    byte[] cls = jarBytes(out, "ghcjvm/out/Main.class");
    check("class magic", cls[0] == (byte) 0xCA && cls[1] == (byte) 0xFE && cls[2] == (byte) 0xBA
        && cls[3] == (byte) 0xBE);
    check("class parses",
        ClassFile.of().parse(cls).thisClass().asInternalName().equals("ghcjvm/out/Main"));
    check("rts class parses",
        ClassFile.of().parse(jarBytes(out, "ghcjvm/rts/RT.class")).thisClass().asInternalName()
            .equals("ghcjvm/rts/RT"));

    check("no sibling temp left behind", noTmpSiblings(out.getParent(), "out.jar."));

    Path bare = p.classes().getParent().resolve("bare.jar");
    JarAsm.assemble(p.classes(), p.rts(), null, p.entry(), null, bare);
    check("null deps and null native accepted",
        JarAsm.verify(bare).equals(List.of("META-INF/MANIFEST.MF", "META-INF/ghcjvm/entry.json",
            "ghcjvm/out/Main.class", "ghcjvm/out/Main.link.json", "ghcjvm/rts/RT.class")));
  }

  private static void rebuildIdentical(Path fixtures) throws Exception {
    Program p = program(fixtures);
    Path first = p.classes().getParent().resolve("first.jar");
    Path second = p.classes().getParent().resolve("second.jar");
    // Rebuild across timezones: entry timestamps must not convert.
    java.util.TimeZone saved = java.util.TimeZone.getDefault();
    try {
      java.util.TimeZone.setDefault(java.util.TimeZone.getTimeZone("Pacific/Kiritimati"));
      JarAsm.assemble(p.classes(), p.rts(), List.of(p.dep()), p.entry(), p.nativeDir(), first);
      java.util.TimeZone.setDefault(java.util.TimeZone.getTimeZone("America/New_York"));
      JarAsm.assemble(p.classes(), p.rts(), List.of(p.dep()), p.entry(), p.nativeDir(), second);
    } finally {
      java.util.TimeZone.setDefault(saved);
    }
    String a = sha256(first);
    String b = sha256(second);
    check("byte-identical rebuild across timezones (SHA-256)", a.equals(b));
    check("byte-identical rebuild across timezones (bytes)",
        Arrays.equals(Files.readAllBytes(first), Files.readAllBytes(second)));
    System.out.println("JarAsmCheck rebuild sha256=" + a);
  }

  private static void assembleNegatives(Path fixtures) throws Exception {
    Program p = program(fixtures);
    Path root = p.classes().getParent();
    Path out = root.resolve("neg.jar");

    expectState("missing classes dir",
        () -> JarAsm.assemble(root.resolve("nope"), p.rts(), List.of(), p.entry(), null, out),
        "classes dir is missing");
    expectState("classes path not a dir",
        () -> JarAsm.assemble(p.dep(), p.rts(), List.of(), p.entry(), null, out),
        "classes dir is not a directory");
    Path emptyClasses = root.resolve("empty-classes");
    Files.createDirectories(emptyClasses);
    expectState("empty classes dir",
        () -> JarAsm.assemble(emptyClasses, p.rts(), List.of(), p.entry(), null, out),
        "empty class set");
    Path linkOnly = root.resolve("link-only");
    writeFile(linkOnly.resolve("ghcjvm/out/Main.link.json"), fixture(fixtures, "link.sample.json"));
    expectState("classes dir without .class",
        () -> JarAsm.assemble(linkOnly, p.rts(), List.of(), p.entry(), null, out), "empty class set");
    expectState("missing rts dir",
        () -> JarAsm.assemble(p.classes(), root.resolve("nope"), List.of(), p.entry(), null, out),
        "rts dir is missing");
    Path emptyRts = root.resolve("empty-rts");
    writeFile(emptyRts.resolve("note.txt"), "x".getBytes(StandardCharsets.UTF_8));
    expectState("rts dir without classes",
        () -> JarAsm.assemble(p.classes(), emptyRts, List.of(), p.entry(), null, out),
        "contributes no classes");

    Path clash = root.resolve("clash-rts");
    writeFile(clash.resolve("ghcjvm/out/Main.class"), tinyClass("ghcjvm/out/Main"));
    expectState("duplicate classes-vs-rts",
        () -> JarAsm.assemble(p.classes(), clash, List.of(), p.entry(), null, out),
        "duplicate zip entry \"ghcjvm/out/Main.class\"");
    Path dupDep = root.resolve("dup.jar");
    try (ZipOutputStream zip = new ZipOutputStream(Files.newOutputStream(dupDep))) {
      zip.putNextEntry(new ZipEntry("ghcjvm/rts/RT.class"));
      zip.write(tinyClass("ghcjvm/rts/RT"));
      zip.closeEntry();
    }
    expectState("duplicate dep-vs-rts",
        () -> JarAsm.assemble(p.classes(), p.rts(), List.of(dupDep), p.entry(), null, out),
        "duplicate zip entry \"ghcjvm/rts/RT.class\"");
    // D-051: two spellings of one dep path refuse as duplicates on the
    // normalized identity instead of silently aliasing last-bytes-wins.
    Path aliasDep = root.resolve("alias.jar");
    try (ZipOutputStream zip = new ZipOutputStream(Files.newOutputStream(aliasDep))) {
      zip.putNextEntry(new ZipEntry("dep/Aliased.class"));
      zip.write(tinyClass("dep/Aliased"));
      zip.closeEntry();
      zip.putNextEntry(new ZipEntry("dep/./Aliased.class"));
      zip.write(tinyClass("dep/Aliased"));
      zip.closeEntry();
    }
    expectState("normalized alias pair refuses as duplicate",
        () -> JarAsm.assemble(p.classes(), p.rts(), List.of(aliasDep), p.entry(), null, out),
        "duplicate zip entry \"dep/Aliased.class\" (twice from dep jar");
    Path stagedManifest = root.resolve("staged-manifest");
    writeFile(stagedManifest.resolve("ghcjvm/out/Main.class"), tinyClass("ghcjvm/out/Main"));
    writeFile(stagedManifest.resolve("META-INF/MANIFEST.MF"),
        "Manifest-Version: 1.0\n".getBytes(StandardCharsets.UTF_8));
    expectState("staged manifest refused",
        () -> JarAsm.assemble(stagedManifest, p.rts(), List.of(), p.entry(), null, out),
        "duplicate zip entry \"META-INF/MANIFEST.MF\"");
    Path stagedEntry = root.resolve("staged-entry");
    writeFile(stagedEntry.resolve("ghcjvm/out/Main.class"), tinyClass("ghcjvm/out/Main"));
    writeFile(stagedEntry.resolve(EntryRecord.ENTRY_PATH),
        GOOD_JSON.getBytes(StandardCharsets.UTF_8));
    expectState("staged entry.json refused",
        () -> JarAsm.assemble(stagedEntry, p.rts(), List.of(), p.entry(), null, out),
        "duplicate zip entry \"" + EntryRecord.ENTRY_PATH + "\"");

    Path textDep = root.resolve("text.jar");
    writeFile(textDep, "not a jar".getBytes(StandardCharsets.UTF_8));
    expectState("unreadable dep jar",
        () -> JarAsm.assemble(p.classes(), p.rts(), List.of(textDep), p.entry(), null, out),
        "unreadable dep jar");
    expectState("missing dep jar",
        () -> JarAsm.assemble(p.classes(), p.rts(), List.of(root.resolve("nope.jar")), p.entry(),
            null, out),
        "unreadable dep jar");
    expectState("dep jar is a directory",
        () -> JarAsm.assemble(p.classes(), p.rts(), List.of(emptyClasses), p.entry(), null, out),
        "unreadable dep jar");
    // D-050: publish failure cleans the unique temp. A non-empty
    // directory at the output path passes every validation, so the
    // temp is fully written and only the atomic move fails; the temp
    // must not survive the failure.
    Path blocked = root.resolve("blocked.jar");
    Files.createDirectories(blocked);
    writeFile(blocked.resolve("keep.txt"), "x".getBytes(StandardCharsets.UTF_8));
    expectIo("publish onto non-empty dir fails",
        () -> JarAsm.assemble(p.classes(), p.rts(), List.of(), p.entry(), null, blocked),
        "blocked.jar");
    check("failed publish leaves no temp siblings", noTmpSiblings(root, "blocked.jar."));
    List<Path> nullDep = new ArrayList<>();
    nullDep.add(null);
    expectState("null dep element",
        () -> JarAsm.assemble(p.classes(), p.rts(), nullDep, p.entry(), null, out), "missing path");

    Path emptyNative = root.resolve("empty-native");
    Files.createDirectories(emptyNative);
    expectState("native present-but-empty",
        () -> JarAsm.assemble(p.classes(), p.rts(), List.of(), p.entry(), emptyNative, out),
        "present but empty");
    expectState("native path missing",
        () -> JarAsm.assemble(p.classes(), p.rts(), List.of(), p.entry(), root.resolve("nope"), out),
        "native dir is missing");
    Path evilNative = root.resolve("evil-native");
    writeFile(evilNative.resolve("native.json"), fixture(fixtures, "native.sample.json"));
    writeFile(evilNative.resolve("evil.class"), tinyClass("evil"));
    expectState("native .class refused",
        () -> JarAsm.assemble(p.classes(), p.rts(), List.of(), p.entry(), evilNative, out),
        ".class outside the rooted class tree");

    Path metaDep = makeDep(root, "meta.jar",
        Map.of("dep/Sub.class", tinyClass("dep/Sub"), "META-INF/Top.class", tinyClass("Top")));
    expectState("META-INF top-level .class refused",
        () -> JarAsm.assemble(p.classes(), p.rts(), List.of(metaDep), p.entry(), null, out),
        ".class outside the rooted class tree");
    Path badVerDep = makeDep(root, "badver.jar",
        Map.of("dep/Sub.class", tinyClass("dep/Sub"), "META-INF/versions/x/dep/Sub.class",
            tinyClass("dep/Sub")));
    expectState("non-numeric versions refused",
        () -> JarAsm.assemble(p.classes(), p.rts(), List.of(badVerDep), p.entry(), null, out),
        ".class outside the rooted class tree");
    Path oldVerDep = makeDep(root, "oldver.jar",
        Map.of("dep/Sub.class", tinyClass("dep/Sub"), "META-INF/versions/8/dep/Sub.class",
            tinyClass("dep/Sub")));
    expectState("versions below 9 refused",
        () -> JarAsm.assemble(p.classes(), p.rts(), List.of(oldVerDep), p.entry(), null, out),
        ".class outside the rooted class tree");

    Path sigDep = makeDep(root, "sig.jar",
        Map.of("dep/Sub.class", tinyClass("dep/Sub"), "META-INF/A.SF", sigBytes(),
            "META-INF/B.DSA", sigBytes(), "META-INF/C.RSA", sigBytes(), "META-INF/D.EC", sigBytes(),
            "META-INF/e.sf", sigBytes(), "META-INF/services/x", "svc".getBytes(StandardCharsets.UTF_8),
            "META-INF/versions/9/dep/Sub.class", tinyClass("dep/Sub"), "module-info.class",
            sigBytes(), "META-INF/versions/9/module-info.class", sigBytes()));
    Path sigOut = root.resolve("sig.jar");
    JarAsm.assemble(p.classes(), p.rts(), List.of(sigDep), p.entry(), null, sigOut);
    List<String> sigNames = JarAsm.verify(sigOut);
    check("signatures stripped incl lowercase",
        sigNames.stream().noneMatch(n -> n.startsWith("META-INF/")
            && n.matches("(?i).*\\.(SF|DSA|RSA|EC)$")));
    check("dep module-info stripped",
        sigNames.stream().noneMatch(n -> n.equals("module-info.class")
            || n.endsWith("/module-info.class")));
    check("dep versioned class admitted", sigNames.contains("META-INF/versions/9/dep/Sub.class"));
    check("dep service kept", sigNames.contains("META-INF/services/x"));

    Path stagedMod = root.resolve("staged-mod");
    writeFile(stagedMod.resolve("ghcjvm/out/Main.class"), tinyClass("ghcjvm/out/Main"));
    writeFile(stagedMod.resolve("module-info.class"), "staged".getBytes(StandardCharsets.UTF_8));
    Path modOut = root.resolve("mod.jar");
    JarAsm.assemble(stagedMod, p.rts(), List.of(), p.entry(), null, modOut);
    check("staged module-info passes through (integrator territory)",
        JarAsm.verify(modOut).contains("module-info.class"));

    expectState("entry required",
        () -> JarAsm.assemble(p.classes(), p.rts(), List.of(), null, null, out), "entry is missing");
    expectState("outJar required",
        () -> JarAsm.assemble(p.classes(), p.rts(), List.of(), p.entry(), null, null),
        "output jar path is missing");
  }

  // ======================================================== real dependency

  /** Pinned dependency: org.bouncycastle:bcprov-jdk18on:1.83 (see fixtures/jarasm/README.md). */
  private static final String BC_JAR = "bcprov-jdk18on-1.83.jar";

  private static final String BC_SHA256 =
      "82cf3a2af766c3bc874f6d36b9f20a8b99a8f09762dc776e8a227a45d8daaafb";

  private static final long BC_SIZE = 8492458L;

  private static final int BC_CLASSES = 5824;

  private static final int BC_VERSIONED_CLASSES = 1240;

  private static final String BC_MD5 = "org/bouncycastle/crypto/digests/MD5Digest.class";

  private static final String BC_LICENSE = "org/bouncycastle/LICENSE.class";

  private static final String BC_VERSIONED =
      "META-INF/versions/9/org/bouncycastle/asn1/DERFactory.class";

  private static final String BC_SERVICE = "META-INF/services/java.security.Provider";

  private static final String BC_NESTED_MANIFEST = "META-INF/versions/9/OSGI-INF/MANIFEST.MF";

  private static final String MD5_HELLO = "MD5(Hello)=8b1a9953c4611296a827abf8c47804d7";

  private static final String PROBE_SRC = """
      package probe;
      import java.nio.charset.StandardCharsets;
      import org.bouncycastle.crypto.digests.MD5Digest;
      public final class Md5Probe {
        public static void main(String[] args) {
          byte[] msg = "Hello".getBytes(StandardCharsets.UTF_8);
          MD5Digest digest = new MD5Digest();
          digest.update(msg, 0, msg.length);
          byte[] out = new byte[digest.getDigestSize()];
          digest.doFinal(out, 0);
          StringBuilder hex = new StringBuilder(out.length * 2);
          for (byte b : out) {
            hex.append(Character.forDigit((b >> 4) & 0xF, 16));
            hex.append(Character.forDigit(b & 0xF, 16));
          }
          System.out.println("MD5(Hello)=" + hex);
        }
      }
      """;

  /** Resolve the pinned dep jar: explicit arg, else $BUILD_ROOT/deps, else .build/deps. */
  private static Path resolveDepJar(Path explicitOrNull) {
    if (explicitOrNull != null) {
      return explicitOrNull;
    }
    String root = System.getenv("BUILD_ROOT");
    Path deps = root == null || root.isBlank()
        ? Path.of(".build", "deps")
        : Path.of(root, "deps");
    return deps.resolve(BC_JAR);
  }

  private static void realDep(Path fixtures, Path explicitDepOrNull) throws Exception {
    Path bc = resolveDepJar(explicitDepOrNull);
    if (!Files.isRegularFile(bc)) {
      System.out.println(
          "JarAsmCheck SKIP real-dep: pinned jar absent at " + bc.toAbsolutePath()
              + " (expected " + BC_JAR + " sha256 " + BC_SHA256 + "); "
              + "seed $BUILD_ROOT/deps or pass an explicit depJar path");
      return;
    }
    byte[] raw = Files.readAllBytes(bc);
    check("pinned dep size", raw.length == BC_SIZE);
    check("pinned dep hash", sha256Bytes(raw).equals(BC_SHA256));
    int sourceClasses = 0;
    int sourceVersioned = 0;
    int sourceModuleInfos = 0;
    int sourceVersionedModuleInfos = 0;
    try (ZipFile zip = new ZipFile(bc.toFile())) {
      var entries = zip.entries();
      while (entries.hasMoreElements()) {
        String name = entries.nextElement().getName();
        if (name.endsWith(".class")) {
          sourceClasses++;
        }
        if (name.startsWith("META-INF/versions/") && name.endsWith(".class")) {
          sourceVersioned++;
        }
        if (name.equals("module-info.class") || name.endsWith("/module-info.class")) {
          sourceModuleInfos++;
          if (name.startsWith("META-INF/versions/")) {
            sourceVersionedModuleInfos++;
          }
        }
      }
    }
    check("pinned dep class count", sourceClasses == BC_CLASSES);
    check("pinned dep versioned count", sourceVersioned == BC_VERSIONED_CLASSES);
    check("pinned dep module-info count", sourceModuleInfos == 1);

    Path root = stage("jarasm-bc-");
    Path classes = root.resolve("classes");
    Path src = root.resolve("src/probe/Md5Probe.java");
    writeFile(src, PROBE_SRC.getBytes(StandardCharsets.UTF_8));
    compileProbe(src, bc, classes);
    writeFile(classes.resolve("ghcjvm/out/Main.link.json"), fixture(fixtures, "link.sample.json"));
    Path rts = root.resolve("rts");
    writeFile(rts.resolve("ghcjvm/rts/RT.class"), tinyClass("ghcjvm/rts/RT"));
    EntryRecord entry = EntryRecord.forMain("Main", true);
    Path first = root.resolve("bc1.jar");
    Path second = root.resolve("bc2.jar");
    JarAsm.assemble(classes, rts, List.of(bc), entry, null, first);
    JarAsm.assemble(classes, rts, List.of(bc), entry, null, second);
    check("real dep rebuild identical", sha256(first).equals(sha256(second)));

    List<String> names = JarAsm.verify(first);
    check("dep MD5Digest merged", names.contains(BC_MD5));
    check("dep LICENSE.class merged", names.contains(BC_LICENSE));
    check("dep versioned class merged", names.contains(BC_VERSIONED));
    check("dep service file merged", names.contains(BC_SERVICE));
    check("dep nested manifest merged", names.contains(BC_NESTED_MANIFEST));
    check("MD5Digest bytes exact", Arrays.equals(jarBytes(first, BC_MD5), jarBytes(bc, BC_MD5)));
    check("LICENSE bytes exact",
        Arrays.equals(jarBytes(first, BC_LICENSE), jarBytes(bc, BC_LICENSE)));
    check("versioned bytes exact",
        Arrays.equals(jarBytes(first, BC_VERSIONED), jarBytes(bc, BC_VERSIONED)));
    check("service bytes exact",
        Arrays.equals(jarBytes(first, BC_SERVICE), jarBytes(bc, BC_SERVICE)));
    long versioned = names.stream()
        .filter(n -> n.startsWith("META-INF/versions/") && n.endsWith(".class"))
        .count();
    check("all versioned classes admitted save stripped module descriptors",
        versioned == BC_VERSIONED_CLASSES - sourceVersionedModuleInfos);
    long merged = names.stream().filter(n -> n.endsWith(".class")).count();
    check("merged class count pins the rules",
        merged == BC_CLASSES - sourceModuleInfos + 2);
    check("no stale signatures", names.stream().noneMatch(
        n -> n.startsWith("META-INF/") && n.matches("(?i).*\\.(SF|DSA|RSA|EC)$")));
    check("BC signatures gone", !names.contains("META-INF/BC2048KE.SF")
        && !names.contains("META-INF/BC2048KE.DSA"));
    check("no module-info anywhere", names.stream().noneMatch(
        n -> n.equals("module-info.class") || n.endsWith("/module-info.class")));
    check("dep manifest replaced",
        Arrays.equals(jarBytes(first, JarAsm.MANIFEST_PATH), JarAsm.manifestBytes()));

    check("MD5(Hello) through the assembled jar", runJava(first, "probe.Md5Probe").equals(MD5_HELLO));

    String launch = runJavaJar(first);
    check("launch fails on unwired JarMain", launch.contains("ghcjvm.rts.JarMain"));
    check("launch shows no module failure", !launch.contains("FindException")
        && !launch.contains("LayerInstantiationException"));
  }

  /** Compile the MD5 probe against the pinned jar into the stage dir. */
  private static void compileProbe(Path src, Path bc, Path dest) throws IOException {
    javax.tools.JavaCompiler javac = javax.tools.ToolProvider.getSystemJavaCompiler();
    if (javac == null) {
      throw new AssertionError("probe needs a JDK (no system compiler)");
    }
    Files.createDirectories(dest);
    ByteArrayOutputStream log = new ByteArrayOutputStream();
    int rc = javac.run(null, log, log, "--release", "25", "-cp", bc.toString(), "-d",
        dest.toString(), src.toString());
    if (rc != 0) {
      throw new AssertionError(
          "probe compile failed: " + log.toString(StandardCharsets.UTF_8));
    }
    if (!Files.isRegularFile(dest.resolve("probe/Md5Probe.class"))) {
      throw new AssertionError("probe class missing after compile");
    }
  }

  /** Run a driver from the jar on the classpath (the multi-release-aware app loader). */
  private static String runJava(Path jar, String main) throws Exception {
    Path javaBin = Path.of(System.getProperty("java.home"), "bin", "java");
    Process proc = new ProcessBuilder(javaBin.toString(), "-cp", jar.toString(), main)
        .redirectErrorStream(true)
        .start();
    String out = new String(proc.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
    if (!proc.waitFor(120, java.util.concurrent.TimeUnit.SECONDS)) {
      proc.destroyForcibly();
      throw new AssertionError("probe timed out");
    }
    if (proc.exitValue() != 0) {
      throw new AssertionError("probe failed: " + out);
    }
    return out.trim();
  }

  /** Launch-path tripwire: without JarMain this must fail only on the missing launcher. */
  private static String runJavaJar(Path jar) throws Exception {
    Path javaBin = Path.of(System.getProperty("java.home"), "bin", "java");
    Process proc = new ProcessBuilder(javaBin.toString(), "-jar", jar.toString())
        .redirectErrorStream(true)
        .start();
    String out = new String(proc.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
    if (!proc.waitFor(120, java.util.concurrent.TimeUnit.SECONDS)) {
      proc.destroyForcibly();
      throw new AssertionError("launch probe timed out");
    }
    check("launch exits nonzero without JarMain", proc.exitValue() != 0);
    return out;
  }

  // ==================================================================== main

  public static void main(String[] args) throws Exception {
    if (args.length > 2) {
      throw new IllegalArgumentException("usage: JarAsmCheck [fixtures/jarasm [depJar]]");
    }
    Path fixtures = args.length >= 1
        ? Path.of(args[0])
        : Path.of("jvm/compiler/test/ghcjvm/compiler/fixtures/jarasm");
    if (!Files.isDirectory(fixtures)) {
      throw new IllegalArgumentException("jarasm fixtures missing: " + fixtures);
    }
    Path explicitDep = args.length == 2 ? Path.of(args[1]) : null;
    entryModel(fixtures);
    entryNegatives(fixtures);
    assembleHappy(fixtures);
    rebuildIdentical(fixtures);
    realDep(fixtures, explicitDep);
    assembleNegatives(fixtures);
    System.out.println("JarAsmCheck entry.json=" + GOOD_JSON);
    System.out.println("JarAsmCheck PASS " + checks);
  }
}
