// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.zip.ZipFile;
/**
 * Compact-manifest parity: Json.parseManifest (ManifestStorage shared strings,
 * small-map Row freeze, depth cap 128) vs public Json.parse on identical bytes:
 * equal values/hashes, identical renders and refusals, except the depth cap.
 * The 1.35M-entry heap regression lives in the separate IO test. Optional argv[0]
 * jar leg uses its first .link.json entry when present; never required.
 * Run: java -cp <rts>:<rts-test> ghcjvm.rts.ManifestStorageCheck [jar]
 */
public final class ManifestStorageCheck {
  private ManifestStorageCheck() {}
  private static int checks;
  private static void check(String name, boolean ok) {
    if (!ok) throw new AssertionError(name);
    checks++;
  }
  private static byte[] bytes(String s) { return s.getBytes(StandardCharsets.UTF_8); }
  private static boolean unsupported(Runnable r) {
    try { r.run(); return false; } catch (UnsupportedOperationException e) { return true; }
  }
  private static Map<String, Object> obj(Object v) throws Json.Refused {
    return Json.obj(v, "test");
  }
  private static List<Object> arr(Object v) throws Json.Refused { return Json.arr(v, "test"); }
  private static void immutableMap(Map<String, Object> m) {
    check("map-put", unsupported(() -> m.put("zz", 1)));
    if (m.isEmpty()) return;
    Map.Entry<String, Object> e = m.entrySet().iterator().next();
    check("entry-setValue", unsupported(() -> e.setValue(1)));
    check("key-remove", unsupported(() -> m.keySet().remove(e.getKey())));
    var it = m.entrySet().iterator(); it.next();
    check("entry-iter-remove", unsupported(it::remove));
  }
  private static void immutableList(List<Object> xs) {
    check("list-add", unsupported(() -> xs.add(1)));
    if (!xs.isEmpty()) {
      check("list-set", unsupported(() -> xs.set(0, 1)));
      check("list-remove", unsupported(() -> xs.remove(0)));
    }
  }
  private static String refused(byte[] b, boolean manifest) {
    try { if (manifest) Json.parseManifest(b); else Json.parse(b); return null; }
    catch (Json.Refused e) { return e.getMessage(); }
  }
  private static String bothRefuse(byte[] b) {
    String m = refused(b, true), p = refused(b, false);
    check("both-refuse-same", m != null && m.equals(p));
    return m;
  }
  private static void parity(String doc) throws Exception {
    Object c = Json.parseManifest(bytes(doc)), p = Json.parse(bytes(doc));
    check("eq", c.equals(p) && p.equals(c));
    check("hash", c.hashCode() == p.hashCode());
    check("render", Json.render(c).equals(doc) && Json.render(p).equals(doc));
  }
  private static String wideDoc(int n) {
    StringBuilder sb = new StringBuilder("{");
    for (int i = 0; i < n; i++) {
      if (i > 0) sb.append(',');
      sb.append("\"k").append(i < 10 ? "0" : "").append(i).append("\":").append(i);
    }
    return sb.append('}').toString();
  }
  private static void rowReuse() throws Exception {
    // All three siblings use the same depth. Finish a nested value while
    // the enclosing row is partially full, then overwrite the same slots.
    String nested = "{\"a\":1,\"b\":" + wideDoc(16) + ",\"c\":2}";
    String doc = "[" + nested + "," + wideDoc(17) + ",{\"x\":3}]";
    parity(doc);
    List<Object> rows = arr(Json.parseManifest(bytes(doc)));
    Map<String, Object> first = obj(rows.get(0));
    check("sibling-snapshot", first.size() == 3 && first.get("a").equals(1)
        && first.get("c").equals(2) && obj(first.get("b")).get("k15").equals(15));
    immutableMap(first);
    immutableMap(obj(first.get("b")));
    immutableMap(obj(rows.get(1)));
    String deepest = "[".repeat(127) + wideDoc(16) + "]".repeat(127);
    parity(deepest);
    // A malformed key must fail at the same offset on either side of
    // promotion, before the parser attempts to consume the bad value.
    for (int n : new int[] {16, 17}) {
      String prefix = wideDoc(n);
      prefix = prefix.substring(0, prefix.length() - 1);
      check("duplicate-at-" + n, bothRefuse(bytes(prefix + ",\"k" + (n - 1) + "\":?}"))
          .contains("duplicate key"));
      check("unsorted-at-" + n, bothRefuse(bytes(prefix + ",\"a\":?}"))
          .contains("keys not sorted"));
    }
    // A separate parser cache must respect the same limit. A full table
    // must leave repeated, previously unseen keys unshared as well.
    StringBuilder full = new StringBuilder("[");
    for (int i = 0; i < 8192; i++) full.append("\"s").append(i).append("\",");
    full.append("{\"fresh\":1},{\"fresh\":2}]");
    List<Object> capped = arr(Json.parseManifest(bytes(full.toString())));
    String k1 = obj(capped.get(8192)).keySet().iterator().next();
    String k2 = obj(capped.get(8193)).keySet().iterator().next();
    check("share-cap-key-miss", k1.equals(k2) && k1 != k2);
  }

  public static void main(String[] args) throws Exception {
    rowReuse();
    String doc = "{\"a\":[1,true,\"x\",[],{}],\"b\":{\"c\":false,\"d\":0},\"e\":\"x\"}";
    parity(doc);
    Map<String, Object> top = obj(Json.parseManifest(bytes(doc)));
    check("get", "x".equals(Json.get(top, "e", "doc")) && Json.get(top, "b", "doc") != null);
    check("contains", top.containsKey("a") && top.containsKey("e") && !top.containsKey("zz"));
    String missing = null;
    try { Json.get(top, "zz", "doc"); } catch (Json.Refused e) { missing = e.getMessage(); }
    check("missing-msg", "doc: missing key \"zz\"".equals(missing));
    immutableMap(top);
    immutableMap(obj(top.get("b")));
    immutableList(arr(top.get("a")));
    immutableList(arr(arr(top.get("a")).get(3)));
    immutableMap(obj(arr(top.get("a")).get(4)));
    // Code-point order: U+FFFD before U+10000, reverse of UTF-16 unit order.
    String bmp = "\uFFFD", supp = "\uD800\uDC00";
    check("cp-order", Json.compareCodePoints(bmp, supp) < 0
        && Json.compareCodePoints(supp, bmp) > 0 && supp.compareTo(bmp) < 0);
    String suppDoc = "{\"" + bmp + "\":1,\"" + supp + "\":2}";
    parity(suppDoc);
    Map<String, Object> sm = obj(Json.parseManifest(bytes(suppDoc)));
    check("cp-key-order", List.copyOf(sm.keySet()).equals(List.of(bmp, supp)));
    check("cp-reversed", bothRefuse(bytes("{\"" + supp + "\":2,\"" + bmp + "\":1}"))
        .contains("keys not sorted"));
    for (int n : new int[] {16, 17}) { // 16 = row freeze, 17 = hash-backed
      parity(wideDoc(n));
      Map<String, Object> wm = obj(Json.parseManifest(bytes(wideDoc(n))));
      String last = "k" + (n - 1 < 10 ? "0" : "") + (n - 1);
      check("wide-" + n, wm.size() == n && wm.containsKey("k00")
          && Integer.valueOf(n - 1).equals(wm.get(last)) && wm.containsKey(last));
      immutableMap(wm);
    }
    for (String d : new String[] {"{}", "[]", "{\"a\":{},\"b\":[]}"}) parity(d);
    Map<String, Object> em = obj(Json.parseManifest(bytes("{}")));
    check("empty-map", em.isEmpty() && em.hashCode() == 0 && !em.containsKey("a"));
    immutableMap(em);
    immutableList(arr(Json.parseManifest(bytes("[]"))));
    // Shared strings (<=128 chars, first 8192 distinct): identity on repeats.
    Map<String, Object> sh = obj(Json.parseManifest(bytes("{\"x\":\"x\",\"y\":[\"x\",\"x\"]}")));
    Map.Entry<String, Object> first = sh.entrySet().iterator().next();
    check("share-key-value", first.getKey() == first.getValue());
    List<Object> sharedList = arr(sh.get("y"));
    check("share-repeat", sharedList.get(0) == sharedList.get(1)
        && sharedList.get(0) == first.getValue());
    String longStr = "y".repeat(129);
    Map<String, Object> lm = obj(Json.parseManifest(
        bytes("{\"a\":\"" + longStr + "\",\"b\":\"" + longStr + "\"}")));
    check("no-share-long", lm.get("a").equals(lm.get("b")) && lm.get("a") != lm.get("b"));
    StringBuilder cap = new StringBuilder("[");
    for (int i = 0; i < 8192; i++) cap.append("\"s").append(i).append("\",");
    cap.append("\"s0\",\"s8192\",\"s8192\"]");
    List<Object> capped = arr(Json.parseManifest(bytes(cap.toString())));
    check("share-cap-hit", capped.get(0) == capped.get(8192));
    check("share-cap-miss", capped.get(8193).equals(capped.get(8194))
        && capped.get(8193) != capped.get(8194));
    // Refusals: identical messages from both entry points.
    check("null", bothRefuse(bytes("null")).contains("unexpected character 'n'"));
    check("null-value", bothRefuse(bytes("{\"a\":null}")).contains("unexpected character 'n'"));
    check("duplicate", bothRefuse(bytes("{\"a\":1,\"a\":2}")).contains("duplicate key \"a\""));
    check("utf8", bothRefuse(new byte[] {(byte) 0xFF}).equals("V1.1: not valid UTF-8"));
    check("empty-input", bothRefuse(new byte[0]).contains("unexpected end of input"));
    // Depth: 128 accepted by both; 129 refused only by parseManifest.
    String deep128 = "[".repeat(128) + "1" + "]".repeat(128);
    parity(deep128);
    String deep129 = "[".repeat(129) + "1" + "]".repeat(129);
    check("depth129-manifest", refused(bytes(deep129), true).contains("nesting deeper than 128"));
    check("depth129-parse", Json.render(Json.parse(bytes(deep129))).equals(deep129));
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
        immutableMap(obj(c));
      }
    }
    System.out.println("manifest-storage-checks " + checks);
  }
}
