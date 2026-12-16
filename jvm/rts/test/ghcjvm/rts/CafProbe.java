// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.util.Enumeration;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;

/**
 * CAF-XMOD test probe: link a program and report one CAF's registry cell.
 *
 * <p>Test-only (rts-test, never on the production path). Links {@code
 * PROGRAM.jar} at {@code Module.entry} without running any block, then prints
 * the {@link CafRegistry} cell for the named CAF and whether every linked
 * module slot that names the CAF aliases that same cell:
 *
 * <pre>
 * key &lt;registry key&gt;
 * cell &lt;cell class, or null&gt;
 * slots &lt;checked&gt; aliased &lt;same-as-cell&gt; nulled &lt;null slots&gt;
 * alias &lt;true|false|n/a&gt;
 * </pre>
 *
 * <p>{@code alias} is {@code n/a} when no cell is registered; otherwise true
 * exactly when every slot naming the CAF holds the registered cell. Exit
 * status mirrors the launcher: 0 linked, 2 usage, 3 link refused, 5 load
 * failure.
 */
public final class CafProbe {
  private CafProbe() {}

  public static void main(String[] argv) {
    System.exit(run(argv));
  }

  static int run(String[] argv) {
    if (argv.length != 4) {
      System.err.println("usage: ghcjvm.rts.CafProbe PROGRAM.jar Module.entry CAF-module CAF-name");
      return Abi.EXIT_USAGE;
    }
    String jar = argv[0];
    int dot = argv[1].lastIndexOf('.');
    if (dot <= 0 || dot == argv[1].length() - 1) {
      System.err.println("ghc-jvm: entry must be Module.name");
      return Abi.EXIT_USAGE;
    }
    Map<String, byte[]> files;
    try (JarFile jf = new JarFile(jar)) {
      files = new HashMap<>();
      Enumeration<JarEntry> entries = jf.entries();
      while (entries.hasMoreElements()) {
        JarEntry e = entries.nextElement();
        if (!e.isDirectory()) {
          try (var in = jf.getInputStream(e)) {
            files.put(e.getName(), in.readAllBytes());
          }
        }
      }
    } catch (Exception e) {
      System.err.println("ghc-jvm: load failed: " + e.getMessage());
      return Abi.EXIT_LOAD;
    }
    Map<String, Object> cafManifest = null;
    Map<String, Object> cafId = null;
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (!e.getKey().endsWith(".link.json")) {
        continue;
      }
      Map<String, Object> m;
      try {
        m = Json.obj(Json.parse(e.getValue(), Json.MAX_MANIFEST_DEPTH), e.getKey());
      } catch (Json.Refused r) {
        System.err.println("ghc-jvm: load failed: " + e.getKey() + ": " + r.getMessage());
        return Abi.EXIT_LOAD;
      }
      if (!argv[2].equals(m.get("module"))) {
        continue;
      }
      cafManifest = m;
      try {
        for (Object b : Json.arr(m.get("bindings"), "bindings")) {
          Map<String, Object> bm = Json.obj(b, "binding");
          if (!"caf".equals(bm.get("kind"))) {
            continue;
          }
          Map<String, Object> id = Json.obj(bm.get("id"), "id");
          if (argv[3].equals(id.get("name")) && argv[2].equals(id.get("module"))) {
            if (cafId != null) {
              System.err.println("ghc-jvm: ambiguous CAF " + argv[2] + "." + argv[3]);
              return Abi.EXIT_USAGE;
            }
            cafId = id;
          }
        }
      } catch (Json.Refused r) {
        System.err.println("ghc-jvm: load failed: caf scan: " + r.getMessage());
        return Abi.EXIT_LOAD;
      }
    }
    if (cafManifest == null || cafId == null) {
      System.err.println("ghc-jvm: no CAF binding " + argv[2] + "." + argv[3] + " in " + jar);
      return Abi.EXIT_USAGE;
    }
    String cafKey = Json.render(cafId);
    Linker linker;
    try {
      linker = new Linker(files);
      linker.link(argv[1].substring(0, dot), argv[1].substring(dot + 1), 1, List.of("int"), List.of("int"));
    } catch (Linker.Refused e) {
      System.err.println("ghc-jvm: link refused: " + e.getMessage());
      return Abi.EXIT_LINK;
    } catch (Exception e) {
      System.err.println("ghc-jvm: load failed: " + e);
      return Abi.EXIT_LOAD;
    }
    String registryKey = argv[2] + "." + cafKey;
    Object cell = CafRegistry.RUNTIME.get(registryKey);
    System.out.println("key " + registryKey);
    System.out.println("cell " + (cell == null ? "null" : cell.getClass().getName()));
    int checked = 0;
    int aliased = 0;
    int nulled = 0;
    try {
      Field instancesField = Linker.class.getDeclaredField("instances");
      instancesField.setAccessible(true);
      @SuppressWarnings("unchecked")
      Map<String, Code> instances = (Map<String, Code>) instancesField.get(linker);
      for (Map.Entry<String, byte[]> e : files.entrySet()) {
        if (!e.getKey().endsWith(".link.json")) {
          continue;
        }
        Map<String, Object> m = Json.obj(Json.parse(e.getValue(), Json.MAX_MANIFEST_DEPTH), e.getKey());
        Code code = instances.get(m.get("module"));
        if (code == null) {
          for (Map.Entry<String, Code> ie : instances.entrySet()) {
            if (ie.getKey().startsWith(String.valueOf(m.get("module")) + "\u0000")) { code = ie.getValue(); break; }
          }
        }
        if (code == null) {
          continue;
        }
        List<Object> statics = Json.arr(m.get("statics"), "statics");
        Field staticsField = code.getClass().getDeclaredField("statics");
        staticsField.setAccessible(true);
        Object[] slots = (Object[]) staticsField.get(code);
        for (int i = 0; i < statics.size(); i++) {
          Map<String, Object> sm = Json.obj(statics.get(i), "static");
          if (!"caf".equals(sm.get("kind")) || !cafKey.equals(Json.render(sm.get("id")))) {
            continue;
          }
          checked++;
          if (slots[i] == null) {
            nulled++;
          } else if (slots[i] == cell) {
            aliased++;
          }
        }
      }
    } catch (ReflectiveOperationException | Json.Refused e) {
      System.err.println("ghc-jvm: load failed: probe: " + e);
      return Abi.EXIT_LOAD;
    }
    System.out.println("slots " + checked + " aliased " + aliased + " nulled " + nulled);
    System.out.println("alias " + (cell == null ? "n/a" : (checked > 0 && aliased == checked)));
    return Abi.EXIT_OK;
  }
}
