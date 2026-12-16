// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.Enumeration;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;

/**
 * X-statics test probe: link a program and report the linked statics graph.
 *
 * <p>Test-only (rts-test, never on the production path). Links {@code
 * PROGRAM.jar} at {@code Module.entry} without running any block, then prints
 * a deterministic census (no identity hashes, sorted where order is not
 * already fixed):
 *
 * <pre>
 * registry-size &lt;n&gt;
 * registry-key &lt;key&gt; ... (sorted)
 * slot &lt;module&gt;.&lt;name&gt; &lt;slot class&gt; ... (modules sorted, then slot order)
 * con &lt;info name&gt; &lt;ref field classes...&gt; ... (breadth-first from slots)
 * holder &lt;state&gt; &lt;payload class&gt; ... (breadth-first)
 * distinct-cons &lt;module&gt;.&lt;name&gt; &lt;n&gt; ... (sorted by static; one Con per build)
 * </pre>
 *
 * <p>Each {@code distinct-cons} line counts the distinct {@code Con} objects
 * built for one static key: every {@code buildOrder} occurrence runs {@code
 * buildStatic} exactly once, and every run allocates exactly one {@code Con}
 * via {@code Con.make}. A count above one is a double build (XC-1): the
 * first object stays in every static built between the two builds while the
 * second overwrites the slots, so pointer identity diverges.
 *
 * <p>Exit status mirrors the launcher: 0 linked, 2 usage, 3 link refused, 5
 * load failure.
 */
public final class XsProbe {
  private XsProbe() {}

  public static void main(String[] argv) {
    System.exit(run(argv));
  }

  static int run(String[] argv) {
    if (argv.length != 2) {
      System.err.println("usage: ghcjvm.rts.XsProbe PROGRAM.jar Module.entry");
      return Abi.EXIT_USAGE;
    }
    int dot = argv[1].lastIndexOf('.');
    if (dot <= 0 || dot == argv[1].length() - 1) {
      System.err.println("ghc-jvm: entry must be Module.name");
      return Abi.EXIT_USAGE;
    }
    Map<String, byte[]> files;
    try (JarFile jf = new JarFile(argv[0])) {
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
    try {
      report(linker, files);
    } catch (ReflectiveOperationException | Json.Refused e) {
      System.err.println("ghc-jvm: load failed: probe: " + e);
      return Abi.EXIT_LOAD;
    }
    return Abi.EXIT_OK;
  }

  private static void report(Linker linker, Map<String, byte[]> files)
      throws ReflectiveOperationException, Json.Refused {
    Field instancesField = Linker.class.getDeclaredField("instances");
    instancesField.setAccessible(true);
    @SuppressWarnings("unchecked")
    Map<String, Code> instances = (Map<String, Code>) instancesField.get(linker);
    Field cellsField = CafRegistry.class.getDeclaredField("cells");
    cellsField.setAccessible(true);
    @SuppressWarnings("unchecked")
    Map<String, Object> cells = (Map<String, Object>) cellsField.get(CafRegistry.RUNTIME);
    System.out.println("registry-size " + cells.size());
    for (String key : new java.util.TreeSet<>(cells.keySet())) {
      System.out.println("registry-key " + key);
    }
    Map<String, Object> manifests = new TreeMap<>();
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (e.getKey().endsWith(".link.json")) {
        Map<String, Object> m = Json.obj(Json.parse(e.getValue(), Json.MAX_MANIFEST_DEPTH), e.getKey());
        manifests.put((String) m.get("module"), m);
      }
    }
    Set<Object> seen = new HashSet<>();
    Deque<Object> work = new ArrayDeque<>();
    for (Map.Entry<String, Object> e : manifests.entrySet()) {
      @SuppressWarnings("unchecked")
      Map<String, Object> m = (Map<String, Object>) e.getValue();
      Code code = instances.get(e.getKey());
      if (code == null) {
        for (Map.Entry<String, Code> ie : instances.entrySet()) {
          if (ie.getKey().startsWith(e.getKey() + "\u0000")) { code = ie.getValue(); break; }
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
        Map<String, Object> id = Json.obj(sm.get("id"), "id");
        Object slot = slots[i];
        System.out.println("slot " + id.get("module") + "." + id.get("name") + " " + cls(slot));
        if (slot != null && seen.add(slot)) {
          work.add(slot);
        }
      }
    }
    while (!work.isEmpty()) {
      Object o = work.removeFirst();
      if (o instanceof Thunk t) {
        if (!Thunk.isLinkHolder(t)) {
          System.out.println("thunk user state=" + t.stateAcquire() + " payload=" + cls(t.payload()));
          continue;
        }
        System.out.println("holder state=" + t.stateAcquire() + " payload=" + cls(t.payload()));
        if (t.payload() != null && seen.add(t.payload())) {
          work.add(t.payload());
        }
        continue;
      }
      if (o instanceof Con c) {
        List<Object> refs = conRefs(c);
        StringBuilder sb = new StringBuilder("con " + c.info.name);
        for (Object r : refs) {
          sb.append(' ').append(cls(r));
          if (r != null && seen.add(r)) {
            work.add(r);
          }
        }
        System.out.println(sb);
      }
    }
    Field buildOrderField = Linker.class.getDeclaredField("buildOrder");
    buildOrderField.setAccessible(true);
    @SuppressWarnings("unchecked")
    List<List<String>> buildOrder = (List<List<String>>) buildOrderField.get(linker);
    Method prettyKey = Linker.class.getDeclaredMethod("prettyKey", String.class);
    prettyKey.setAccessible(true);
    Map<String, Integer> builds = new TreeMap<>();
    for (List<String> group : buildOrder) {
      for (String key : group) {
        String name = (String) prettyKey.invoke(null, key);
        builds.merge(name, 1, Integer::sum);
      }
    }
    for (Map.Entry<String, Integer> e : builds.entrySet()) {
      System.out.println("distinct-cons " + e.getKey() + " " + e.getValue());
    }
  }

  private static String cls(Object o) {
    if (o == null) {
      return "null";
    }
    if (o instanceof Thunk t && Thunk.isLinkHolder(t)) {
      return "holder";
    }
    String name = o.getClass().getName();
    return name.substring(name.lastIndexOf('.') + 1);
  }

  /** Reference fields of a constructor in field order. */
  private static List<Object> conRefs(Con c) throws ReflectiveOperationException {
    if (c instanceof Con.C0 || c instanceof Con.W1 || c instanceof Con.W2
        || c instanceof Con.W3 || c instanceof Con.W4) {
      return List.of();
    }
    if (c instanceof Con.R1 r) {
      return List.of(r.r0);
    }
    if (c instanceof Con.R2 r) {
      return List.of(r.r0, r.r1);
    }
    if (c instanceof Con.W1R1 r) {
      return List.of(r.r0);
    }
    if (c instanceof Con.R3 r) {
      return List.of(r.r0, r.r1, r.r2);
    }
    if (c instanceof Con.R4 r) {
      return List.of(r.r0, r.r1, r.r2, r.r3);
    }
    if (c instanceof Con.W1R2 r) {
      return List.of(r.r0, r.r1);
    }
    if (c instanceof Con.W1R3 r) {
      return List.of(r.r0, r.r1, r.r2);
    }
    if (c instanceof Con.W1R4 r) {
      return List.of(r.r0, r.r1, r.r2, r.r3);
    }
    if (c instanceof Con.W2R1 r) {
      return List.of(r.r0);
    }
    if (c instanceof Con.W2R2 r) {
      return List.of(r.r0, r.r1);
    }
    if (c instanceof Con.W2R3 r) {
      return List.of(r.r0, r.r1, r.r2);
    }
    if (c instanceof Con.ConN n) {
      List<Object> out = new ArrayList<>();
      Field r = Con.ConN.class.getDeclaredField("r");
      r.setAccessible(true);
      for (Object o : (Object[]) r.get(n)) {
        out.add(o);
      }
      return out;
    }
    throw new IllegalStateException("unknown Con shape " + c.getClass());
  }
}
