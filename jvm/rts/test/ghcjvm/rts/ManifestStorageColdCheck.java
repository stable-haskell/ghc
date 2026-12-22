// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.zip.ZipFile;

/**
 * Check detached rows, insertion order, null values and every immutable
 * map view. A bare AbstractMap can silently accept removeIf on a predicate
 * that matches nothing, so include no-op updates as well as real writes.
 * An optional boot JAR exercises generic and manifest parsing on identical bytes.
 */
public final class ManifestStorageColdCheck {
  private ManifestStorageColdCheck() {}
  private static int checks;
  private static void check(String name, boolean ok) {
    if (!ok) throw new AssertionError(name);
    checks++;
  }
  private static boolean unsupported(Runnable r) {
    try { r.run(); return false; } catch (UnsupportedOperationException e) { return true; }
  }
  private static byte[] bytes(String s) { return s.getBytes(StandardCharsets.UTF_8); }
  private static Map<String, Object> obj(Object v) throws Json.Refused { return Json.obj(v, "test"); }
  private static List<Object> arr(Object v) throws Json.Refused { return Json.arr(v, "test"); }

  private static void frozenRow() {
    ManifestStorage st = new ManifestStorage(1024);
    Object[] row = {"a", 1, "b", null, "c", "x"};
    Map<String, Object> m = st.freezeRow(row, 6);
    row[0] = "zz"; row[1] = 99; // snapshot must be detached under row reuse
    Map<String, Object> expect = new LinkedHashMap<>();
    expect.put("a", 1); expect.put("b", null); expect.put("c", "x");
    // Wrapper removal: freezeRow returns the bare Row itself, not an
    // unmodifiable-map wrapper around it.
    check("row-bare-not-wrapper", m.getClass().getName().equals("ghcjvm.rts.ManifestStorage$Row")
        && m.getClass().getSuperclass() == java.util.AbstractMap.class
        && !m.getClass().getName().contains("Unmodifiable"));
    check("row-bare-removeIf-false-negative",
        unsupported(() -> m.entrySet().removeIf(x -> false))
            && unsupported(() -> m.keySet().removeIf(k -> false))
            && unsupported(() -> m.values().removeIf(v -> false)));
    check("row-positive", m.size() == 3 && Integer.valueOf(1).equals(m.get("a"))
        && m.containsKey("b") && m.get("b") == null && "x".equals(m.get("c"))
        && List.copyOf(m.keySet()).equals(List.of("a", "b", "c"))
        && m.equals(expect) && expect.equals(m) && m.hashCode() == expect.hashCode()
        && m.get(null) == null && !m.containsKey(null) && !m.containsKey("zz"));
    // (-) map mutators: unconditional, incl. absent keys/empty args.
    check("row-put", unsupported(() -> m.put("a", 9)) && unsupported(() -> m.put("zz", 9)));
    check("row-putAll", unsupported(() -> m.putAll(Map.of())) && unsupported(() -> m.putAll(expect)));
    check("row-remove", unsupported(() -> m.remove("a")) && unsupported(() -> m.remove("zz"))
        && unsupported(() -> m.remove("a", 1)) && unsupported(() -> m.remove("zz", 9)));
    check("row-clear", unsupported(m::clear));
    check("row-defaults", unsupported(() -> m.putIfAbsent("a", 9))
        && unsupported(() -> m.putIfAbsent("zz", 9))
        && unsupported(() -> m.replace("a", 9)) && unsupported(() -> m.replace("a", 1, 9))
        && unsupported(() -> m.replace("zz", 1, 9))
        && unsupported(() -> m.replaceAll((k, v) -> v))
        && unsupported(() -> m.computeIfAbsent("a", k -> 9))
        && unsupported(() -> m.computeIfAbsent("zz", k -> 9))
        && unsupported(() -> m.computeIfPresent("a", (k, v) -> 9))
        && unsupported(() -> m.compute("a", (k, v) -> 9))
        && unsupported(() -> m.merge("a", 9, (x, y) -> y))
        && unsupported(() -> m.merge("b", 9, (x, y) -> y)));
    // (-) view mutators: unconditional, incl. no-match removeIf.
    Map.Entry<String, Object> e = m.entrySet().iterator().next();
    check("row-entry", e.getKey().equals("a") && Integer.valueOf(1).equals(e.getValue())
        && unsupported(() -> e.setValue(9)));
    check("row-entrySet-mutators", unsupported(() -> m.entrySet().add(Map.entry("z", 9)))
        && unsupported(() -> m.entrySet().addAll(List.of()))
        && unsupported(() -> m.entrySet().remove(e)) && unsupported(() -> m.entrySet().remove("zz"))
        && unsupported(() -> m.entrySet().removeAll(List.of()))
        && unsupported(() -> m.entrySet().retainAll(List.of()))
        && unsupported(m.entrySet()::clear));
    check("row-entrySet-removeIf", unsupported(() -> m.entrySet().removeIf(x -> false))
        && unsupported(() -> m.entrySet().removeIf(x -> true)));
    var it = m.entrySet().iterator(); it.next();
    check("row-entry-iter-remove", unsupported(it::remove));
    check("row-keySet-mutators", unsupported(() -> m.keySet().add("z"))
        && unsupported(() -> m.keySet().addAll(List.of()))
        && unsupported(() -> m.keySet().remove("a")) && unsupported(() -> m.keySet().remove("zz"))
        && unsupported(() -> m.keySet().removeAll(List.of()))
        && unsupported(() -> m.keySet().retainAll(List.of()))
        && unsupported(() -> m.keySet().removeIf(k -> false))
        && unsupported(m.keySet()::clear));
    var kit = m.keySet().iterator(); kit.next();
    check("row-key-iter-remove", unsupported(kit::remove));
    check("row-values-mutators", unsupported(() -> m.values().add(9))
        && unsupported(() -> m.values().addAll(List.of()))
        && unsupported(() -> m.values().remove(1)) && unsupported(() -> m.values().remove("zz"))
        && unsupported(() -> m.values().removeAll(List.of()))
        && unsupported(() -> m.values().retainAll(List.of()))
        && unsupported(() -> m.values().removeIf(v -> false))
        && unsupported(m.values()::clear));
    var vit = m.values().iterator(); vit.next();
    check("row-value-iter-remove", unsupported(vit::remove));
    check("row-still-intact", m.equals(expect));
  }

  private static void freezePaths() {
    ManifestStorage st = new ManifestStorage(1024);
    Map<String, Object> expect = new LinkedHashMap<>();
    expect.put("a", 1); expect.put("b", null);
    Map<String, Object> f = st.freeze(expect);
    expect.put("a", 42); // freeze(Map) copies; later caller edits stay out
    check("freeze-small", Integer.valueOf(1).equals(f.get("a")) && f.containsKey("b")
        && unsupported(() -> f.put("a", 9))
        && unsupported(() -> f.keySet().removeIf(k -> false))
        && unsupported(() -> f.entrySet().removeIf(x -> false)));
    Map<String, Object> wide = new LinkedHashMap<>();
    for (int i = 0; i < 17; i++) wide.put("k" + i, i);
    Map<String, Object> wf = st.freeze(wide);
    wide.put("k0", 99);
    check("freeze-wide", wf.size() == 17 && Integer.valueOf(0).equals(wf.get("k0"))
        && unsupported(() -> wf.put("k0", 9)) && unsupported(() -> wf.remove("zz"))
        && unsupported(() -> wf.keySet().removeIf(k -> false))
        && unsupported(() -> wf.entrySet().removeIf(x -> false)));
    check("freeze-empty", st.freeze(Map.of()).isEmpty()
        && unsupported(() -> st.freeze(Map.of()).put("a", 1)));
  }

  private static void realRows() throws Exception {
    // (+) Original intern preserved: hash-colliding distinct strings
    // never merge; repeats canonicalize on both materialized and
    // plain-slice paths.
    ManifestStorage st = new ManifestStorage(4096);
    check("collide-classic", "Aa".hashCode() == "BB".hashCode());
    String a1 = st.share(new String("Aa")), b1 = st.share(new String("BB"));
    String src = "Aa|BB|Aa|BB";
    String a2 = st.shareSlice(src, 0, 2), b2 = st.shareSlice(src, 3, 5);
    check("intern-identity", a1 == st.share(new String("Aa")) && a1 == a2
        && b1 == st.share(new String("BB")) && b1 == b2 && a1 != b1
        && a1.equals("Aa") && b1.equals("BB"));
    // (+) Real parser-shaped rows: repeated cycles share canonical
    // keys/values, and the parsed row itself is the frozen row.
    StringBuilder cyc = new StringBuilder("[");
    for (int i = 0; i < 3; i++) {
      if (i > 0) cyc.append(',');
      cyc.append("{\"bytes\":\"617272617920\",\"id\":{\"entity\":\"binding\"");
      cyc.append(",\"module\":\"GHC.Internal.Arr\",\"name\":\"lvl").append(i);
      cyc.append("\",\"ns\":\"v\",\"unit\":\"ghc-internal\"},\"kind\":\"addr\",\"refs\":[]}");
    }
    cyc.append(']');
    List<Object> rows = arr(Json.parseManifest(bytes(cyc.toString())));
    String bytesKey = obj(rows.get(0)).keySet().iterator().next();
    Object unitVal = obj(obj(rows.get(0)).get("id")).get("unit");
    Object moduleVal = obj(obj(rows.get(0)).get("id")).get("module");
    boolean ok = true;
    for (Object r : rows) {
      Map<String, Object> rm = obj(r);
      Map<String, Object> id = obj(rm.get("id"));
      ok &= rm.keySet().iterator().next() == bytesKey
          && id.get("unit") == unitVal && id.get("module") == moduleVal
          && unsupported(() -> rm.put("zz", 9))
          && unsupported(() -> rm.entrySet().removeIf(x -> false))
          && unsupported(() -> id.keySet().removeIf(k -> false));
    }
    check("real-rows-canonical-frozen", ok);
    List<Object> esc = arr(Json.parseManifest(bytes("[\"\\u0001x\",\"\\u0001x\"]")));
    check("escape-share", esc.get(0) == esc.get(1) && esc.get(0).equals("\u0001x"));
  }

  public static void main(String[] args) throws Exception {
    frozenRow();
    freezePaths();
    realRows();
    if (args.length > 0 && Files.isRegularFile(Path.of(args[0]))) {
      try (ZipFile zip = new ZipFile(args[0])) {
        var entry = zip.stream().filter(e -> !e.isDirectory()
            && e.getName().endsWith(".link.json")).findFirst();
        check("real-entry", entry.isPresent());
        byte[] manifest;
        try (InputStream in = zip.getInputStream(entry.get())) { manifest = in.readAllBytes(); }
        Object c = Json.parseManifest(manifest), p = Json.parse(manifest);
        check("real-eq", c.equals(p) && c.hashCode() == p.hashCode()
            && Json.render(c).equals(Json.render(p)));
      }
    }
    System.out.println("manifest-storage-cold-checks " + checks);
  }
}
