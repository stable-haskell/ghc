// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.StringItem;
import ghcjvm.rts.Json;
import java.io.IOException;
import java.io.OutputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.LocalDateTime;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;
import java.util.zip.ZipEntry;
import java.util.zip.ZipOutputStream;

/**
 * The JSTG v2 to classfile compiler (ADR 0011).
 *
 * <pre>
 * java -cp ghc-jvm-compiler.jar ghcjvm.compiler.Main --jar OUT.jar DOC.jstg.json...
 * </pre>
 *
 * <p>All documents form one program, with distinct module names across units.
 * Every binding gets an
 * admission verdict; refused bindings emit no code and are recorded in the
 * module's link manifest, and the linker refuses the program only if one is
 * reachable (ADR 0012 section 8). The JAR holds one class and one
 * {@code .link.json} manifest per module and is byte-identical for identical
 * inputs.
 *
 * <p>Exit status: 0 success; 2 usage; 3 a document was refused, documents
 * contradict each other (a call's argument representations differ from its
 * callee's, or a document was compiled against another version of a module it
 * imports), or a module could not be emitted; 4 an I/O error.
 */
public final class Main {
  private Main() {}

  /** Fixed JAR entry time, so repeated builds are byte-identical. */
  static final LocalDateTime ENTRY_TIME = LocalDateTime.of(2000, 1, 1, 0, 0);

  public static void main(String[] argv) {
    System.exit(run(argv));
  }

  static int run(String[] argv) {
    Path jar = null;
    List<Path> docs = new ArrayList<>();
    for (int i = 0; i < argv.length; i++) {
      if (argv[i].equals("--jar") && i + 1 < argv.length) {
        jar = Path.of(argv[++i]);
      } else if (argv[i].startsWith("--")) {
        return usage("unknown option " + argv[i]);
      } else {
        docs.add(Path.of(argv[i]));
      }
    }
    if (jar == null || docs.isEmpty()) {
      return usage("--jar and at least one document are required");
    }
    try {
      Map<String, byte[]> out = compile(docs);
      writeJar(jar, out);
      return 0;
    } catch (Json.Refused | Codegen.Failure | Admission.Inconsistent e) {
      System.err.println("ghc-jvm-compiler: " + e.getMessage());
      return 3;
    } catch (IOException e) {
      System.err.println("ghc-jvm-compiler: " + e);
      return 4;
    } catch (StackOverflowError e) {
      // The reader and the passes recurse on expression depth (review AC13, F5).
      System.err.println("ghc-jvm-compiler: " + TOO_DEEP);
      return 3;
    }
  }

  private static int usage(String message) {
    System.err.println("ghc-jvm-compiler: " + message);
    System.err.println("usage: ghcjvm.compiler.Main --jar OUT.jar DOC.jstg.json...");
    return 2;
  }

  /** Compile documents to JAR entries: entry name to bytes. */
  static Map<String, byte[]> compile(List<Path> paths) throws IOException, Json.Refused, Codegen.Failure {
    Map<String, Doc> program = new LinkedHashMap<>();
    for (Path p : paths) {
      Doc d;
      try {
        d = Reader.read(Files.readAllBytes(p));
      } catch (Json.Refused e) {
        throw new Json.Refused(p.getFileName() + ": " + e.getMessage());
      } catch (StackOverflowError e) {
        // The reader recurses on expression depth (review AC13, F5): name the input.
        throw new Json.Refused(p.getFileName() + ": " + TOO_DEEP);
      }
      if (program.put(d.module(), d) != null) {
        throw new Json.Refused(p.getFileName() + ": module " + d.module() + " given twice");
      }
    }
    Admission admission = new Admission(program);
    Map<String, byte[]> entries = new TreeMap<>();
    for (Doc d : program.values()) {
      try {
        Map<String, byte[]> emitted = compileModule(admission, d);
        // Raw unit/module spellings can share a class path even when their
        // module names differ (u/A:B and u:A.B). Refuse before merging bytes.
        for (String name : emitted.keySet()) {
          if (entries.containsKey(name)) {
            throw new Json.Refused(d.module() + ": duplicate emitted entry " + name);
          }
        }
        entries.putAll(emitted);
      } catch (StackOverflowError e) {
        // Admission and code generation recurse on expression depth: name the module.
        throw new Json.Refused(d.module() + ": " + TOO_DEEP);
      }
    }
    agree(program);
    return entries;
  }

  /**
   * Every home-unit import a document records (spec V2.7) names the version of
   * the module that the input documents hold. These names do not qualify a
   * foreign unit, so a supplied document in another unit is not that import.
   * A document compiled against another version
   * is refused, naming the module and both hashes (Goal 0005 review round A2,
   * finding 3). It runs after admission, so a mismatch that admission can name
   * more precisely keeps that diagnostic.
   */
  static void agree(Map<String, Doc> program) {
    for (Doc d : program.values()) {
      for (Map.Entry<String, String> imp : new TreeMap<>(d.iface().imports()).entrySet()) {
        Doc dep = program.get(imp.getKey());
        if (dep != null && dep.unit().equals(d.unit()) && !dep.iface().hash().equals(imp.getValue())) {
          throw new Admission.Inconsistent(d.module() + ": compiled against another version of module " + imp.getKey()
              + " (its document records interface " + imp.getValue() + ", and " + imp.getKey() + "'s document has "
              + dep.iface().hash() + ")");
        }
      }
    }
  }

  /** The refusal for a document too deep to compile; Goal 0005's N11DeepDocument matches it. */
  static final String TOO_DEEP = "a document nests too deeply to compile";

  /** Admit and emit one module: its class and its link manifest. */
  private static Map<String, byte[]> compileModule(Admission admission, Doc d) throws Codegen.Failure {
    Map<String, byte[]> entries = new TreeMap<>();
    Map<String, Verdict> verdicts = new HashMap<>();
    List<Verdict> order = new ArrayList<>();
    for (Item item : d.bindings()) {
      switch (item) {
        case BindGroup g -> {
          for (Bind b : g.binds()) {
            Verdict v = admission.admitBind(d, b);
            verdicts.put(v.id().key(), v);
            order.add(v);
          }
        }
        case StringItem s -> {
          Verdict v = admission.admit(d, s);
          verdicts.put(v.id().key(), v);
          order.add(v);
        }
      }
    }
    for (Verdict v : order) {
      if (v.refusal() != null) {
        System.err.println("ghc-jvm-compiler: " + d.module() + ": refused " + v.id().pretty() + ": " + v.refusal());
      }
    }
    // A failure owned by one binding refuses that binding, which is recorded
    // in the manifest, and the module is emitted again (F4). Each round
    // refuses one more binding, so this ends.
    Codegen cg;
    byte[] cls;
    while (true) {
      cg = new Codegen(admission, d, verdicts);
      try {
        cls = cg.compile();
        break;
      } catch (Codegen.Failure f) {
        Verdict v = f.owner() == null ? null : verdicts.get(f.owner().key());
        if (v == null || v.refusal() != null) {
          throw f;
        }
        Verdict refused = new Verdict(v.id(), f.getMessage(), v.refs());
        verdicts.put(v.id().key(), refused);
        order.set(order.indexOf(v), refused);
        System.err.println("ghc-jvm-compiler: " + d.module() + ": refused " + v.id().pretty() + ": " + f.getMessage());
      }
    }
    entries.put(cg.className + ".class", cls);
    entries.put(cg.className + ".link.json", cg.manifest(order).getBytes(StandardCharsets.UTF_8));
    return entries;
  }

  /** A JAR whose bytes depend only on its entries: sorted, fixed times, no manifest. */
  static void writeJar(Path jar, Map<String, byte[]> entries) throws IOException {
    Path parent = jar.toAbsolutePath().getParent();
    if (parent != null) {
      Files.createDirectories(parent);
    }
    Path tmp = jar.resolveSibling(jar.getFileName() + ".tmp");
    try (OutputStream os = Files.newOutputStream(tmp);
        ZipOutputStream zip = new ZipOutputStream(os)) {
      for (Map.Entry<String, byte[]> e : new TreeMap<>(entries).entrySet()) {
        ZipEntry z = new ZipEntry(e.getKey());
        z.setTimeLocal(ENTRY_TIME);
        zip.putNextEntry(z);
        zip.write(e.getValue());
        zip.closeEntry();
      }
    }
    Files.move(tmp, jar, java.nio.file.StandardCopyOption.REPLACE_EXISTING, java.nio.file.StandardCopyOption.ATOMIC_MOVE);
  }
}
