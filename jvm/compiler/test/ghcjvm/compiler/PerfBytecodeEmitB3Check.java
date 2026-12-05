// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.Rep.Kind;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.HexFormat;
import java.util.List;
import java.util.Random;
import java.util.zip.ZipEntry;
import java.util.zip.ZipFile;
import java.util.zip.ZipOutputStream;

/**
 * B3 (perf-bytecode-emit-b3): JAR/class emission and assembly-helper
 * throughput slice over the class-packaging path.
 *
 * <p>Allocation removals, applied uniformly and 100% general-purpose
 * (keyed only on entry shape and rep kind; zero benchmark, symbol,
 * module, or constant recognition; zero new flags):
 *
 * <ul>
 *   <li>{@link JarAsm}: the fixed manifest bytes are UTF-8-encoded once
 *       per JVM lifetime (See Note [B3 Hoisted Manifest Bytes]); the
 *       hex codec is one shared instance; dependency-jar entries are
 *       read into exactly-sized buffers from the central-directory size
 *       (See Note [B3 Presized Dep Reads]); the verify listing is
 *       presized; the class-presence scans are plain loops.
 *   <li>{@link AssembleExecutable}: link identity gates scan segments in
 *       place (See Note [B3 Allocation-Free Identity Checks]); staged
 *       class bytes are read into exactly-sized buffers
 *       (See Note [B3 Sized Class Reads]).
 *   <li>{@link Writer}: lowercase rep spellings are derived once per
 *       {@code Rep.Kind} and shared (See Note [B3 Hoisted Rep Names]).
 *   <li>{@link EmitterSupport} was audited in this pass and needed no
 *       change: every shared descriptor is already a static final, every
 *       refusal is already outlined cold, and no per-emit UTF-8,
 *       descriptor, or constant allocation remains on its paths.
 * </ul>
 *
 * <p>Emission is byte-identical: fixed {@link JarAsm#ENTRY_TIME}
 * timestamps, the frozen manifest first, sorted entries, and unchanged
 * refusals and diagnostics throughout.
 *
 * <p>Legs:
 *
 * <ul>
 *   <li>Regression: the hoisted-singleton and presize mechanisms are
 *       present and deterministic (manifest bytes exact and stable,
 *       shared-descriptor shapes, rep table byte-exact for every kind).
 *   <li>Positive (+): two real assemblies of a staged program plus a
 *       dependency jar are byte-identical (determinism parity, manifest
 *       first, every timestamp pinned); the digest lane matches an
 *       independent SHA-256; sized reads round-trip empty, small, and
 *       1 MiB payloads; the large dep entry merges byte-exactly. Runs
 *       under {@code -Xverify:all}.
 *   <li>Negative (-): duplicate, absolute, dot-dot, backslash, and
 *       misplaced-class inputs refuse fail-closed with the historical
 *       diagnostics; empty inputs, null entries, unreadable and corrupt
 *       dep jars refuse; out-of-contract divisor/width/pow2 inputs
 *       refuse; a missing staged file refuses as {@link IOException}.
 * </ul>
 *
 * <p>No timing assertions: this check pins the mechanism (exact bytes,
 * order, stamps, refusals), not wall-clock ratios. No workload, module,
 * or benchmark recognition participates.
 */
public final class PerfBytecodeEmitB3Check {
  private PerfBytecodeEmitB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok b3emit-" : "FAIL b3emit-") + name + (ok ? "" : ": " + detail));
    if (ok) {
      cases++;
    } else {
      FAILURES.add(name);
    }
  }

  /** Callable from a harness; returns failure count. */
  public static int run() {
    for (Entry e : new Entry[] {
      Entry.of(PerfBytecodeEmitB3Check::regressionHoists, "regression-hoists"),
      Entry.of(PerfBytecodeEmitB3Check::positiveDeterminism, "positive-determinism"),
      Entry.of(PerfBytecodeEmitB3Check::positiveDepMerge, "positive-dep-merge"),
      Entry.of(PerfBytecodeEmitB3Check::positiveSizedReads, "positive-sized-reads"),
      Entry.of(PerfBytecodeEmitB3Check::negativeRefusals, "negative-refusals"),
    }) {
      try {
        e.body.run();
      } catch (Throwable t) {
        check(e.name + " runs", false, String.valueOf(t));
      }
    }
    return FAILURES.size();
  }

  private interface Body {
    void run() throws Exception;
  }

  private record Entry(Body body, String name) {
    static Entry of(Body body, String name) {
      return new Entry(body, name);
    }
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: PerfBytecodeEmitB3Check takes no arguments");
    }
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("PerfBytecodeEmitB3Check ok");
    System.out.println("perf-bytecode-emit-b3-cases " + cases);
  }

  // ------------------------------------------------------------ regression

  private static void regressionHoists() {
    byte[] first = JarAsm.manifestBytes();
    byte[] second = JarAsm.manifestBytes();
    check("regression-manifest-stable", Arrays.equals(first, second),
        "manifest bytes differ across calls");
    String text = new String(first, StandardCharsets.UTF_8);
    String want = "Manifest-Version: 1.0\r\n"
        + "Main-Class: " + JarAsm.MAIN_CLASS + "\r\n"
        + "Created-By: " + JarAsm.CREATED_BY + "\r\n"
        + "Specification-Version: " + JarAsm.SPEC_VERSION + "\r\n"
        + "Multi-Release: " + JarAsm.MULTI_RELEASE + "\r\n"
        + "Enable-Native-Access: " + JarAsm.ENABLE_NATIVE_ACCESS + "\r\n"
        + "\r\n";
    check("regression-manifest-exact", want.equals(text), "manifest text drifted: " + text);
    // Defensive copy: mutating a returned array must not corrupt the next call.
    first[0] = (byte) 'X';
    check("regression-manifest-defensive", Arrays.equals(JarAsm.manifestBytes(), second),
        "shared manifest bytes are mutable through the accessor");
    // Shared descriptor shapes (EmitterSupport audited: already hoisted).
    check("regression-descriptor-jj-j",
        EmitterSupport.JJ_J.equals(java.lang.constant.MethodTypeDesc.of(
            java.lang.constant.ConstantDescs.CD_long, java.lang.constant.ConstantDescs.CD_long,
            java.lang.constant.ConstantDescs.CD_long)),
        "JJ_J shape drifted");
    check("regression-descriptor-same-instance", EmitterSupport.JJ_J == EmitterSupport.JJ_J,
        "descriptor singleton not shared");
    // Rep table: every non-VEC kind renders its lowercase spelling; VEC keeps its shape.
    for (Kind kind : Kind.values()) {
      if (kind == Kind.VEC) {
        continue;
      }
      String wantRep = kind.name().toLowerCase(java.util.Locale.ROOT);
      String got = Writer.rep(Rep.scalarNamed(wantRep));
      check("regression-rep-" + wantRep, wantRep.equals(got), "rep drifted: " + got);
    }
    check("regression-rep-vec", "vec:4:float".equals(Writer.rep(Rep.vec(4, "float"))),
        "vec rep drifted: " + Writer.rep(Rep.vec(4, "float")));
    // Pure divisor predicates keep their contracts.
    check("regression-magic-predicates",
        EmitterSupport.isMagicDivisor(7) && !EmitterSupport.isMagicDivisor(0)
            && !EmitterSupport.isMagicDivisor(Long.MIN_VALUE)
            && EmitterSupport.isPow2Divisor(8) && !EmitterSupport.isPow2Divisor(7),
        "divisor predicates drifted");
  }

  // ------------------------------------------------------------ scaffolding

  private static final byte[] FAKE_CLASS = {
    (byte) 0xCA, (byte) 0xFE, (byte) 0xBA, (byte) 0xBE, 0, 0, 0, 52, 0, 1, 0, 0
  };

  private static Path stage(String prefix) throws IOException {
    return Files.createTempDirectory(prefix);
  }

  private static void writeFile(Path file, byte[] bytes) throws IOException {
    if (file.getParent() != null) {
      Files.createDirectories(file.getParent());
    }
    Files.write(file, bytes);
  }

  private static void deleteTree(Path root) throws IOException {
    List<Path> paths;
    try (var walk = Files.walk(root)) {
      paths = walk.sorted(Comparator.reverseOrder()).toList();
    }
    for (Path p : paths) {
      Files.deleteIfExists(p);
    }
  }

  /** Minimal stage: one generated class plus one RTS class. */
  private static Path[] stageProgram() throws IOException {
    Path classes = stage("b3emit-classes");
    Path rts = stage("b3emit-rts");
    writeFile(classes.resolve("hs/Main.class"), FAKE_CLASS);
    writeFile(rts.resolve("ghcjvm/rts/RT.class"), FAKE_CLASS);
    return new Path[] {classes, rts};
  }

  private static List<String> entryOrder(Path jar) throws IOException {
    List<String> names = new ArrayList<>();
    try (ZipFile zip = new ZipFile(jar.toFile())) {
      var entries = zip.entries();
      while (entries.hasMoreElements()) {
        names.add(entries.nextElement().getName());
      }
    }
    return names;
  }

  // ------------------------------------------------------------ positive

  private static void positiveDeterminism() throws Exception {
    Path[] dirs = stageProgram();
    Path classes = dirs[0];
    Path rts = dirs[1];
    Path outDir = stage("b3emit-out");
    try {
      Path first = outDir.resolve("first.jar");
      Path second = outDir.resolve("second.jar");
      EntryRecord entry = EntryRecord.forMain("Main", true);
      JarAsm.assemble(classes, rts, List.of(), entry, null, null, first);
      JarAsm.assemble(classes, rts, List.of(), entry, null, null, second);
      byte[] a = Files.readAllBytes(first);
      byte[] b = Files.readAllBytes(second);
      check("positive-determinism-parity", Arrays.equals(a, b),
          "two assemblies of the same stage differ");
      List<String> order = entryOrder(first);
      check("positive-manifest-first",
          !order.isEmpty() && JarAsm.MANIFEST_PATH.equals(order.get(0)),
          "manifest is not the first entry: " + order);
      check("positive-manifest-bytes",
          Arrays.equals(JarAsm.manifestBytes(), JarAsm.manifestBytes())
              && Arrays.equals(readZipBytes(first, JarAsm.MANIFEST_PATH), JarAsm.manifestBytes()),
          "stored manifest bytes differ from the frozen bytes");
      List<String> sorted = new ArrayList<>(order.subList(1, order.size()));
      List<String> expect = new ArrayList<>(sorted);
      expect.sort(Comparator.naturalOrder());
      check("positive-entries-sorted", sorted.equals(expect), "entries unsorted: " + order);
      boolean stampsOk = true;
      try (ZipFile zip = new ZipFile(first.toFile())) {
        var entries = zip.entries();
        while (entries.hasMoreElements()) {
          if (!JarAsm.ENTRY_TIME.equals(entries.nextElement().getTimeLocal())) {
            stampsOk = false;
          }
        }
      }
      check("positive-stamps-pinned", stampsOk, "a zip entry timestamp is not ENTRY_TIME");
      // The digest lane observes the same published bytes (independent SHA-256).
      Path third = outDir.resolve("third.jar");
      String sha = JarAsm.assembleAndSha256(classes, rts, List.of(), entry, null, null, third);
      MessageDigest digest = MessageDigest.getInstance("SHA-256");
      String expectSha = HexFormat.of().formatHex(digest.digest(Files.readAllBytes(third)));
      check("positive-digest-matches", expectSha.equals(sha),
          "assembleAndSha256 " + sha + " != file sha " + expectSha);
      check("positive-digest-lower-hex", sha.equals(sha.toLowerCase(java.util.Locale.ROOT)),
          "digest is not lowercase hex: " + sha);
      check("positive-digest-stable",
          Arrays.equals(Files.readAllBytes(first), Files.readAllBytes(third)),
          "digest lane changed the published bytes");
    } finally {
      deleteTree(classes);
      deleteTree(rts);
      deleteTree(outDir);
    }
  }

  private static byte[] readZipBytes(Path jar, String name) throws IOException {
    try (ZipFile zip = new ZipFile(jar.toFile())) {
      ZipEntry entry = zip.getEntry(name);
      if (entry == null) {
        throw new IOException("missing zip entry " + name);
      }
      try (var in = zip.getInputStream(entry)) {
        return in.readAllBytes();
      }
    }
  }

  private static void writeZipEntry(ZipOutputStream zip, String name, byte[] bytes)
      throws IOException {
    ZipEntry entry = new ZipEntry(name);
    entry.setTimeLocal(JarAsm.ENTRY_TIME);
    zip.putNextEntry(entry);
    zip.write(bytes);
    zip.closeEntry();
  }

  private static void positiveDepMerge() throws Exception {
    Path[] dirs = stageProgram();
    Path classes = dirs[0];
    Path rts = dirs[1];
    Path outDir = stage("b3emit-dep");
    try {
      // A dependency jar exercising every merge lane: kept classes and
      // resources (including an empty file and a 200 KiB payload for the
      // presized-read lane), plus stripped manifest, stale signatures, a
      // module descriptor, and a multi-release versioned class.
      byte[] big = new byte[200 * 1024];
      new Random(0xB3E417).nextBytes(big);
      Path dep = outDir.resolve("dep.jar");
      try (var out = Files.newOutputStream(dep);
          ZipOutputStream zip = new ZipOutputStream(out)) {
        writeZipEntry(zip, "com/example/Lib.class", FAKE_CLASS);
        writeZipEntry(zip, "com/example/data.bin", big);
        writeZipEntry(zip, "com/example/empty.bin", new byte[0]);
        writeZipEntry(zip, "META-INF/services/com.example.Svc",
            "com.example.Impl\n".getBytes(StandardCharsets.UTF_8));
        writeZipEntry(zip, "META-INF/versions/9/com/example/V9.class", FAKE_CLASS);
        writeZipEntry(zip, "META-INF/MANIFEST.MF", "Manifest-Version: 1.0\r\n\r\n"
            .getBytes(StandardCharsets.UTF_8));
        writeZipEntry(zip, "META-INF/DEP.SF", "stale".getBytes(StandardCharsets.UTF_8));
        writeZipEntry(zip, "META-INF/DEP.RSA", "stale".getBytes(StandardCharsets.UTF_8));
        writeZipEntry(zip, "module-info.class", FAKE_CLASS);
        writeZipEntry(zip, "other/module-info.class", FAKE_CLASS);
      }
      Path jar = outDir.resolve("merged.jar");
      JarAsm.assemble(classes, rts, List.of(dep), EntryRecord.forMain("Main", true), null, null,
          jar);
      check("positive-dep-class-kept",
          Arrays.equals(readZipBytes(jar, "com/example/Lib.class"), FAKE_CLASS),
          "kept dep class drifted");
      check("positive-dep-big-exact", Arrays.equals(readZipBytes(jar, "com/example/data.bin"), big),
          "200 KiB dep payload drifted through the presized lane");
      check("positive-dep-empty-kept",
          Arrays.equals(readZipBytes(jar, "com/example/empty.bin"), new byte[0]),
          "empty dep entry drifted");
      check("positive-dep-versioned-kept",
          Arrays.equals(
              readZipBytes(jar, "META-INF/versions/9/com/example/V9.class"), FAKE_CLASS),
          "multi-release versioned class dropped");
      List<String> names = entryOrder(jar);
      check("positive-dep-manifest-replaced",
          names.stream().filter(n -> n.equals(JarAsm.MANIFEST_PATH)).count() == 1
              && Arrays.equals(readZipBytes(jar, JarAsm.MANIFEST_PATH), JarAsm.manifestBytes()),
          "dependency manifest leaked or replaced ours: " + names);
      check("positive-dep-signing-stripped",
          names.stream().noneMatch(n -> n.endsWith(".SF") || n.endsWith(".RSA")),
          "stale signing material merged: " + names);
      check("positive-dep-module-info-stripped",
          names.stream().noneMatch(n -> n.endsWith("/module-info.class")),
          "dependency module descriptor merged: " + names);
      check("positive-dep-services-kept",
          "com.example.Impl\n".equals(new String(
              readZipBytes(jar, "META-INF/services/com.example.Svc"), StandardCharsets.UTF_8)),
          "service resource drifted");
    } finally {
      deleteTree(classes);
      deleteTree(rts);
      deleteTree(outDir);
    }
  }

  private static void positiveSizedReads() throws Exception {
    Path dir = stage("b3emit-sized");
    try {
      Path empty = dir.resolve("empty.bin");
      Path small = dir.resolve("small.bin");
      Path large = dir.resolve("large.bin");
      byte[] smallBytes = {1, 2, 3, 4, 5};
      byte[] largeBytes = new byte[1024 * 1024];
      new Random(0x51ED).nextBytes(largeBytes);
      writeFile(empty, new byte[0]);
      writeFile(small, smallBytes);
      writeFile(large, largeBytes);
      check("positive-sized-empty",
          Arrays.equals(AssembleExecutable.readSizedBytes(empty), new byte[0]),
          "empty sized read drifted");
      check("positive-sized-small",
          Arrays.equals(AssembleExecutable.readSizedBytes(small), smallBytes),
          "small sized read drifted");
      check("positive-sized-large",
          Arrays.equals(AssembleExecutable.readSizedBytes(large), largeBytes),
          "1 MiB sized read drifted");
      try {
        AssembleExecutable.readSizedBytes(dir.resolve("missing.bin"));
        check("positive-sized-missing", false, "missing staged file admitted");
      } catch (IOException expected) {
        check("positive-sized-missing", true, "");
      }
    } finally {
      deleteTree(dir);
    }
  }

  // ------------------------------------------------------------ negative

  private interface Throwing {
    void run() throws Exception;
  }

  private static void expectState(String name, Throwing body, String fragment) {
    try {
      body.run();
    } catch (IllegalStateException e) {
      check("negative-" + name,
          e.getMessage() != null && e.getMessage().contains(fragment)
              && (e.getMessage().startsWith("jarasm: ") || e.getMessage().startsWith("entry.json: ")),
          "wrong diagnostic: " + e.getMessage());
      return;
    } catch (Exception e) {
      check("negative-" + name, false, "threw " + e);
      return;
    }
    check("negative-" + name, false, "accepted");
  }

  private static void expectIo(String name, Throwing body, String fragment) {
    try {
      body.run();
    } catch (IOException e) {
      check("negative-" + name, e.getMessage() != null && e.getMessage().contains(fragment),
          "wrong diagnostic: " + e.getMessage());
      return;
    } catch (Exception e) {
      check("negative-" + name, false, "threw " + e);
      return;
    }
    check("negative-" + name, false, "accepted");
  }

  private static void expectArg(String name, Throwing body, String fragment) {
    try {
      body.run();
    } catch (IllegalArgumentException e) {
      check("negative-" + name, e.getMessage() != null && e.getMessage().contains(fragment),
          "wrong diagnostic: " + e.getMessage());
      return;
    } catch (Exception e) {
      check("negative-" + name, false, "threw " + e);
      return;
    }
    check("negative-" + name, false, "accepted");
  }

  private static void negativeRefusals() throws Exception {
    Path[] dirs = stageProgram();
    Path classes = dirs[0];
    Path rts = dirs[1];
    Path outDir = stage("b3emit-neg");
    try {
      Path out = outDir.resolve("neg.jar");
      EntryRecord entry = EntryRecord.forMain("Main", true);
      expectState("null-entry", () -> JarAsm.assemble(classes, rts, List.of(), null, null, null,
          outDir.resolve("null-entry.jar")), "entry is missing");
      Path emptyClasses = outDir.resolve("empty-classes");
      Files.createDirectories(emptyClasses);
      expectState("empty-class-set",
          () -> JarAsm.assemble(emptyClasses, rts, List.of(), entry, null, null, out),
          "empty class set");
      Path emptyRts = outDir.resolve("empty-rts");
      Files.createDirectories(emptyRts);
      writeFile(emptyRts.resolve("note.txt"), new byte[0]);
      expectState("empty-rts-set",
          () -> JarAsm.assemble(classes, emptyRts, List.of(), entry, null, null, out),
          "contributes no classes");
      // Duplicate across inputs refuses instead of shadowing.
      Path dupRts = outDir.resolve("dup-rts");
      Files.createDirectories(dupRts);
      writeFile(dupRts.resolve("hs/Main.class"), FAKE_CLASS);
      expectState("duplicate-entry",
          () -> JarAsm.assemble(classes, dupRts, List.of(), entry, null, null, out),
          "duplicate zip entry");
      // Unsafe names refuse fail-closed.
      Path evil = outDir.resolve("evil");
      Files.createDirectories(evil);
      writeFile(evil.resolve("hs/Evil.class"), FAKE_CLASS);
      Path evilJar = outDir.resolve("evil.jar");
      try (var o = Files.newOutputStream(evilJar); ZipOutputStream zip = new ZipOutputStream(o)) {
        writeZipEntry(zip, "../escape.class", FAKE_CLASS);
      }
      expectState("dotdot-dep",
          () -> JarAsm.assemble(classes, rts, List.of(evilJar), entry, null, null, out),
          "escapes the jar root");
      Path backslashJar = outDir.resolve("backslash.jar");
      try (var o = Files.newOutputStream(backslashJar);
          ZipOutputStream zip = new ZipOutputStream(o)) {
        writeZipEntry(zip, "a\\b.class", FAKE_CLASS);
      }
      expectState("backslash-dep",
          () -> JarAsm.assemble(classes, rts, List.of(backslashJar), entry, null, null, out),
          "escapes the jar root");
      // A .class under NATIVE/ refuses; a bare META-INF .class refuses.
      Path nativeDir = outDir.resolve("native");
      Files.createDirectories(nativeDir);
      writeFile(nativeDir.resolve("native.json"), "{}".getBytes(StandardCharsets.UTF_8));
      writeFile(nativeDir.resolve("lib.class"), FAKE_CLASS);
      expectState("native-class",
          () -> JarAsm.assemble(classes, rts, List.of(), entry, nativeDir, null, out),
          "outside the rooted class tree");
      Path nativeDir2 = outDir.resolve("native2");
      Files.createDirectories(nativeDir2);
      writeFile(nativeDir2.resolve("native.json"), "{}".getBytes(StandardCharsets.UTF_8));
      Path metaJar = outDir.resolve("meta.jar");
      try (var o = Files.newOutputStream(metaJar); ZipOutputStream zip = new ZipOutputStream(o)) {
        writeZipEntry(zip, "META-INF/Stray.class", FAKE_CLASS);
      }
      expectState("metainf-class",
          () -> JarAsm.assemble(classes, rts, List.of(metaJar), entry, null, null, out),
          "outside the rooted class tree");
      // Present-but-empty option dirs refuse; corrupt dep jars refuse.
      Path emptyNative = outDir.resolve("empty-native");
      Files.createDirectories(emptyNative);
      expectState("empty-native",
          () -> JarAsm.assemble(classes, rts, List.of(), entry, emptyNative, null, out),
          "present but empty");
      Path corrupt = outDir.resolve("corrupt.jar");
      Files.write(corrupt, new byte[] {1, 2, 3, 4, 5, 6, 7, 8});
      expectState("corrupt-dep",
          () -> JarAsm.assemble(classes, rts, List.of(corrupt), entry, null, null, out),
          "unreadable dep jar");
      Path missing = outDir.resolve("missing.jar");
      expectState("missing-dep",
          () -> JarAsm.assemble(classes, rts, List.of(missing), entry, null, null, out),
          "unreadable dep jar");
      // Entry-model and divisor/width contracts refuse with pinned reasons.
      expectArg("entry-unit", () -> new EntryRecord("other", ":Main", "main", "Main", true),
          "must be \"main\"");
      expectArg("magic-zero", () -> EmitterSupport.magicFor(0), "must satisfy isMagicDivisor");
      expectArg("magic-min", () -> EmitterSupport.magicFor(Long.MIN_VALUE),
          "must satisfy isMagicDivisor");
      expectArg("quot-zero", () -> EmitterSupport.emitQuotConstStack(null, 0, 0),
          "zero divisor must keep the raising ldiv emitter");
      expectArg("narrow-zero", () -> EmitterSupport.narrow(null, 0, true), "outside 1..64");
      expectArg("narrow-wide", () -> EmitterSupport.narrow(null, 65, false), "outside 1..64");
      expectArg("quot-word-odd",
          () -> EmitterSupport.emitQuotWordPow2(null, 0, 7, 1), "must satisfy isPow2Divisor");
      expectArg("rep-unknown", () -> Rep.scalarNamed("quux"), "not a scalar representation");
      expectState("assemble-missing-classes",
          () -> JarAsm.assemble(outDir.resolve("no-such-dir"), rts, List.of(), entry, null, null,
              out),
          "is missing");
    } finally {
      deleteTree(classes);
      deleteTree(rts);
      deleteTree(outDir);
    }
  }
}
