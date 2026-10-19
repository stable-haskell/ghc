// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Comparator;

/**
 * Focused refusal checks for the Goal29 v1.11 frame selection bridge
 * ({@link FrameBridge}), against the stable selection contract only:
 * sidecar path naming, caller-identity matching, and fail-closed
 * selection (absent sidecar takes the reference route; any present but
 * unreadable or undecodable sidecar fails the module loudly). Never
 * interprets JSTG and never touches pair internals: those belong to
 * the boundary and entry-consumer checks.
 */
public final class FrameBridgeCheck {
  private FrameBridgeCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.err.println("FAIL " + name);
    } else {
      System.out.println("PASS " + name);
    }
  }

  private static Jstg.Ident ident(String unit, String module, String name, String ns) {
    return new Jstg.Ident(unit + ":" + module + ":" + name + ":" + ns,
        "binding", unit, module, ns, name, null, -1);
  }

  /** Caller-identity matching: all four fields must agree. */
  private static void matchesIdentity() {
    // A caller worker assembled without a decoded pair: matching is a
    // pure identity function over the four caller fields.
    FrameBridge.Selected sel = new FrameBridge.Selected(null,
        new ghcjvm.compiler.plan.Plan.Worker("main", "Main", "caller", "v"),
        new byte[0], "d".repeat(64), "e".repeat(64), new byte[0]);
    check("matches the exact caller identity",
        FrameBridge.matches(sel, ident("main", "Main", "caller", "v")));
    check("rejects a wrong unit",
        !FrameBridge.matches(sel, ident("other", "Main", "caller", "v")));
    check("rejects a wrong module",
        !FrameBridge.matches(sel, ident("main", "Other", "caller", "v")));
    check("rejects a wrong name",
        !FrameBridge.matches(sel, ident("main", "Main", "intruder", "v")));
    check("rejects a wrong namespace",
        !FrameBridge.matches(sel, ident("main", "Main", "caller", "w")));
    check("rejects a null selection",
        !FrameBridge.matches(null, ident("main", "Main", "caller", "v")));
  }

  /** Sidecar path naming: suffix strip plus plain-append, parent kept. */
  private static void sidecarNaming() {
    check("strips a .jstg.json suffix",
        FrameBridge.sidecarFor(Path.of("/tmp/mod.jstg.json"))
            .equals(Path.of("/tmp/mod.frame.json")));
    check("appends to a plain document name",
        FrameBridge.sidecarFor(Path.of("/tmp/mod.json"))
            .equals(Path.of("/tmp/mod.json.frame.json")));
    check("keeps a nested parent",
        FrameBridge.sidecarFor(Path.of("/a/b/c.jstg.json"))
            .equals(Path.of("/a/b/c.frame.json")));
  }

  /** Absent sidecar selects the reference route (null, no failure). */
  private static void absentSidecar() throws Exception {
    Path dir = Files.createTempDirectory("framebridge-absent");
    try {
      Path doc = dir.resolve("mod.jstg.json");
      Files.write(doc, "{}".getBytes(StandardCharsets.UTF_8));
      check("absent sidecar returns null",
          FrameBridge.select(doc, "{}".getBytes(StandardCharsets.UTF_8)) == null);
    } finally {
      deleteRecursively(dir);
    }
  }

  /** Present-but-garbage sidecars fail closed. */
  private static void garbageSidecar() throws Exception {
    Path dir = Files.createTempDirectory("framebridge-garbage");
    try {
      Path doc = dir.resolve("mod.jstg.json");
      byte[] docBytes = "{}".getBytes(StandardCharsets.UTF_8);
      Files.write(doc, docBytes);
      Files.write(dir.resolve("mod.frame.json"),
          "not json".getBytes(StandardCharsets.UTF_8));
      String refusal = selectRefusal(doc, docBytes);
      check("garbage sidecar refuses",
          refusal != null && refusal.contains("frame sidecar"));
    } finally {
      deleteRecursively(dir);
    }
  }

  /** A directory at the sidecar path is presence, not absence: refuse. */
  private static void directorySidecar() throws Exception {
    Path dir = Files.createTempDirectory("framebridge-dir");
    try {
      Path doc = dir.resolve("mod.jstg.json");
      byte[] docBytes = "{}".getBytes(StandardCharsets.UTF_8);
      Files.write(doc, docBytes);
      Files.createDirectory(dir.resolve("mod.frame.json"));
      String refusal = selectRefusal(doc, docBytes);
      check("directory sidecar refuses",
          refusal != null && refusal.contains("frame sidecar"));
    } finally {
      deleteRecursively(dir);
    }
  }

  private static String selectRefusal(Path doc, byte[] docBytes) {
    try {
      FrameBridge.select(doc, docBytes);
    } catch (Codegen.Failure f) {
      return f.getMessage();
    }
    return null;
  }

  private static void deleteRecursively(Path dir) throws Exception {
    try (var walk = Files.walk(dir)) {
      for (Path p : walk.sorted(Comparator.reverseOrder()).toList()) {
        Files.deleteIfExists(p);
      }
    }
  }

  public static void main(String[] args) throws Exception {
    matchesIdentity();
    sidecarNaming();
    absentSidecar();
    garbageSidecar();
    directorySidecar();

    System.out.println("checks=" + checks + " failures=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
  }
}
