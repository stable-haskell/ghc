// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import ghcjvm.rts.Json;
import ghcjvm.rts.Loader;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.MethodModel;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

/**
 * ByteArray-generic envelope probe: reads ONE actual native envelope JSON
 * file given as its file argv, assembles it through the production envelope
 * path only, loads every built class with the production Loader, and reports
 * the class count and the method count. When the envelope carries an entry
 * label, it additionally reports whether the ByteArray lifecycle worker
 * method {@code b<label>} is present by name in the built class (and the
 * manifest row kind recorded for that label).
 *
 * <p>Production methods used, and nothing else, for assembly and loading:
 * {@link ModuleEnvelopeMain#buildEntries(byte[])} decodes the envelope,
 * replays it through the collection path, and returns the owned entries;
 * {@link Loader#verify(String, String)} and {@link Loader#load(String,
 * String)} check and define each built class. No envelope bytes are ever
 * handcrafted here: without an envelope file the probe prints usage and
 * fails, and a refused envelope fails loudly instead of passing on a
 * synthesized fixture. Method-name and manifest inspection below is
 * reporting only, via the Class-File API and {@link Json}, exactly as
 * {@code ModuleEnvelopeMainCheck} reports on built entries.
 *
 * <p>The probe is ByteArray-generic: it pins no unit, module, method count,
 * hash, or representation, and it performs no Haskell execution and needs
 * no JVM installation. The ByteArray family has no local functions, so no
 * local-function specifics appear here.
 *
 * <p>Run from the worktree root (no JVM executes in the authoring
 * sandbox; Root compiles and runs):
 * {@code javac --release 25 -Xlint:all -Werror -cp $RTS_CLASSES -d /tmp/balec
 * jvm/compiler/src/ghcjvm/compiler/finished/FinishedModuleReplay.java
 * jvm/compiler/src/ghcjvm/compiler/finished/ModuleCodeWriter.java
 * jvm/compiler/src/ghcjvm/compiler/finished/ModuleEnvelopeMain.java
 * jvm/compiler/src/ghcjvm/compiler/finished/ByteArrayLifecycleEnvelopeCheck.java}
 * then {@code java -cp $RTS_CLASSES:/tmp/balec
 * ghcjvm.compiler.finished.ByteArrayLifecycleEnvelopeCheck ENVELOPE.json}.
 */
public final class ByteArrayLifecycleEnvelopeCheck {
  private ByteArrayLifecycleEnvelopeCheck() {}

  private static int checks;
  private static int failures;

  /** Counts one named check, echoing the plan check idiom. */
  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
    }
    System.out.println((ok ? "PASS " : "FAIL ") + name);
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 1) {
      System.err.println(
          "usage: ghcjvm.compiler.finished.ByteArrayLifecycleEnvelopeCheck ENVELOPE.json");
      System.exit(2);
      return;
    }
    Path envelopePath = Path.of(args[0]);
    if (!Files.isRegularFile(envelopePath)) {
      System.err.println(
          "ghcjvm.compiler.finished.ByteArrayLifecycleEnvelopeCheck: not a regular file: "
              + envelopePath);
      System.err.println(
          "usage: ghcjvm.compiler.finished.ByteArrayLifecycleEnvelopeCheck ENVELOPE.json");
      System.exit(2);
      return;
    }
    byte[] envelopeBytes = Files.readAllBytes(envelopePath);

    Map<String, byte[]> entries;
    try {
      entries = ModuleEnvelopeMain.buildEntries(envelopeBytes);
    } catch (FinishedModuleReplay.FinishedRefused e) {
      check("production ModuleEnvelopeMain.buildEntries accepts the envelope", false);
      System.out.println("  build refused: " + e.getMessage());
      throw new AssertionError(
          failures + " of " + checks + " bytearray lifecycle envelope checks failed");
    }
    check("production ModuleEnvelopeMain.buildEntries accepts the envelope", true);

    Map<String, byte[]> classes = new TreeMap<>();
    for (Map.Entry<String, byte[]> entry : entries.entrySet()) {
      if (entry.getKey().endsWith(".class")) {
        String internal = entry.getKey().substring(0, entry.getKey().length() - 6);
        check("production builder emits no duplicate class resource " + internal,
            classes.put(internal, entry.getValue()) == null);
      }
    }
    System.out.println("ByteArrayLifecycleEnvelopeCheck: classes=" + classes.size());
    check("envelope builds at least one class", !classes.isEmpty());
    if (classes.isEmpty()) {
      throw new AssertionError(
          failures + " of " + checks + " bytearray lifecycle envelope checks failed");
    }

    Loader loader = new Loader(Map.copyOf(classes));
    Map<String, Class<?>> loaded = new LinkedHashMap<>();
    for (String internal : classes.keySet()) {
      try {
        loader.verify(internal, internal);
      } catch (Loader.Rejected e) {
        check("production Loader.verify accepts " + internal, false);
        System.out.println("  verify rejected: " + e.getMessage());
        continue;
      }
      check("production Loader.verify accepts " + internal, true);
      Class<?> defined;
      try {
        defined = loader.load(internal, internal);
      } catch (Loader.Rejected e) {
        check("production Loader.load defines " + internal, false);
        System.out.println("  load rejected: " + e.getMessage());
        continue;
      }
      boolean named = internal.replace('/', '.').equals(defined.getName())
          && defined.getClassLoader() == loader;
      check("production Loader.load defines " + internal, named);
      if (named) {
        loaded.put(internal, defined);
      }
    }

    int methods = 0;
    List<String> names = new ArrayList<>();
    for (Map.Entry<String, byte[]> built : classes.entrySet()) {
      ClassModel model = ClassFile.of().parse(built.getValue());
      for (MethodModel method : model.methods()) {
        methods++;
        names.add(built.getKey() + "#" + method.methodName().stringValue());
      }
    }
    System.out.println("ByteArrayLifecycleEnvelopeCheck: methods=" + methods);
    for (String name : names) {
      System.out.println("  method " + name);
    }
    check("built classes declare at least one method", methods > 0);

    Integer entryLabel = readEntryLabel(envelopeBytes);
    if (entryLabel == null) {
      System.out.println(
          "ByteArrayLifecycleEnvelopeCheck: envelope carries no entry_label;"
              + " worker presence check skipped");
    } else {
      String worker = "b" + entryLabel;
      boolean present = false;
      for (Map.Entry<String, byte[]> built : classes.entrySet()) {
        ClassModel model = ClassFile.of().parse(built.getValue());
        for (MethodModel method : model.methods()) {
          if (method.methodName().equalsString(worker)) {
            present = true;
          }
        }
      }
      System.out.println("ByteArrayLifecycleEnvelopeCheck: worker " + worker
          + " present=" + present + " kind=" + manifestKind(entries, entryLabel));
      check("ByteArray lifecycle worker method " + worker + " present by name", present);
    }

    if (failures != 0) {
      throw new AssertionError(
          failures + " of " + checks + " bytearray lifecycle envelope checks failed");
    }
    System.out.println("ByteArrayLifecycleEnvelopeCheck: " + checks + " checks passed");
  }

  /** Reads the envelope entry label, or null for an entryless envelope. */
  private static Integer readEntryLabel(byte[] envelopeBytes) {
    Map<String, Object> env;
    try {
      env = ModuleEnvelopeMain.EnvelopeJson.obj(
          ModuleEnvelopeMain.EnvelopeJson.parse(
              new String(envelopeBytes, StandardCharsets.UTF_8)),
          "envelope");
    } catch (RuntimeException e) {
      System.out.println("  envelope entry label unreadable: " + e.getMessage());
      return null;
    }
    if (!env.containsKey("entry_label")) {
      return null;
    }
    try {
      return ModuleEnvelopeMain.EnvelopeJson.num(
          env.get("entry_label"), "envelope.entry_label");
    } catch (RuntimeException e) {
      System.out.println("  envelope entry label unreadable: " + e.getMessage());
      return null;
    }
  }

  /** Reports the manifest row kind recorded for a label, or "unknown". */
  private static String manifestKind(Map<String, byte[]> entries, int label) {
    for (Map.Entry<String, byte[]> entry : entries.entrySet()) {
      if (!entry.getKey().endsWith(".link.json")) {
        continue;
      }
      try {
        Map<String, Object> manifest =
            Json.obj(Json.parse(entry.getValue()), "manifest");
        List<Object> bindings = Json.arr(manifest.get("bindings"), "bindings");
        for (Object box : bindings) {
          Map<String, Object> row = Json.obj(box, "bindings[]");
          if (Json.num(row.get("label"), "label") == label) {
            return Json.str(row.get("kind"), "kind");
          }
        }
      } catch (RuntimeException | Json.Refused e) {
        return "unknown (" + e.getMessage() + ")";
      }
    }
    return "unknown (no manifest row at label " + label + ")";
  }
}
