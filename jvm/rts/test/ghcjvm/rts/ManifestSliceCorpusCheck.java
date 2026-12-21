// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.HashMap;
import java.util.Iterator;
import java.util.List;
import java.util.Map;
import java.util.zip.ZipEntry;
import java.util.zip.ZipFile;
/**
 * Every .link.json entry of argv[0]'s jar (installed boot.jar: 207 boot
 * modules plus Prim.Panic, 208 entries): Json.parseManifest (ManifestStorage
 * sharing, depth cap 128) vs bounded Json.parse(bytes, MAX_MANIFEST_DEPTH).
 * Small manifests compare by exact ordered deep equality; large ones parse
 * one graph at a time, each rendering exactly to the stripped wire text,
 * fitting -Xmx384m. Sharing is identity-only per ManifestStorage.share:
 * repeats share iff length <= 128 within the first 8192 distinct strings;
 * longer or post-cap repeats never share (never assumed same).
 * Run: java -Xmx384m -cp <rts>:<rts-test> ghcjvm.rts.ManifestSliceCorpusCheck <boot.jar>
 */
public final class ManifestSliceCorpusCheck {
  private ManifestSliceCorpusCheck() {}
  private static int checks, corpusEntries;
  private static long corpusBytes;
  private static boolean sawPanic;
  private static void check(String n, boolean ok) {
    if (!ok) throw new AssertionError(n);
    checks++;
  }
  private static byte[] bytes(String s) { return s.getBytes(StandardCharsets.UTF_8); }
  private static Map<String, Object> obj(Object v) throws Json.Refused { return Json.obj(v, "test"); }
  private static List<Object> arr(Object v) throws Json.Refused { return Json.arr(v, "test"); }
  private static String refused(byte[] b, boolean mf) {
    try {
      if (mf) Json.parseManifest(b); else Json.parse(b, Json.MAX_MANIFEST_DEPTH);
      return null;
    } catch (Json.Refused e) { return e.getMessage(); }
  }
  private static String bothRefuse(byte[] b) {
    String m = refused(b, true), p = refused(b, false);
    check("both-refuse", m != null && m.equals(p));
    return m;
  }
  private static void parity(String doc) throws Exception {
    Object c = Json.parseManifest(bytes(doc)), p = Json.parse(bytes(doc), Json.MAX_MANIFEST_DEPTH);
    check("eq", c.equals(p) && p.equals(c));
    check("hash", c.hashCode() == p.hashCode());
    check("deep-eq", deepEq(c, p));
    check("render", Json.render(c).equals(doc) && Json.render(p).equals(doc));
  }
  /** Exact ordered equality: map keys must match in iteration order. */
  private static boolean deepEq(Object a, Object b) {
    if (a instanceof List<?> xs && b instanceof List<?> ys) {
      if (xs.size() != ys.size()) return false;
      for (int i = 0; i < xs.size(); i++) if (!deepEq(xs.get(i), ys.get(i))) return false;
      return true;
    }
    if (a instanceof Map<?, ?> ma && b instanceof Map<?, ?> mb) {
      if (ma.size() != mb.size()) return false;
      Iterator<? extends Map.Entry<?, ?>> ia = ma.entrySet().iterator();
      Iterator<? extends Map.Entry<?, ?>> ib = mb.entrySet().iterator();
      while (ia.hasNext()) {
        Map.Entry<?, ?> ea = ia.next(), eb = ib.next();
        if (!ea.getKey().equals(eb.getKey())) return false;
        if (!deepEq(ea.getValue(), eb.getValue())) return false;
      }
      return true;
    }
    return a != null && a.equals(b);
  }
  /**
   * Key-order and fresh-string lookup per map; when tracking (manifest
   * parse) also sharing identity, bounded at 8192 distinct per class.
   */
  private static final class Walk {
    private final boolean track;
    private final HashMap<String, String> canon = new HashMap<>(), post = new HashMap<>(), longSeen = new HashMap<>();
    Walk(boolean t) { track = t; }
    private void share(String s) {
      if (s.length() > 128) {
        String prior = longSeen.get(s);
        if (prior != null) check("share-long-not-shared", s != prior);
        else if (longSeen.size() < 8192) longSeen.put(s, s);
        return;
      }
      String shared = canon.get(s);
      if (shared != null) { check("share-hit", s == shared); return; }
      String unseen = post.get(s);
      if (unseen != null) { check("share-post-cap-not-shared", s != unseen); return; }
      if (canon.size() < 8192) canon.put(s, s);
      else if (post.size() < 8192) post.put(s, s);
    }
    void walk(Object v) {
      if (v instanceof String s) { if (track) share(s); }
      else if (v instanceof Integer || v instanceof Boolean) { /* no obligation */ }
      else if (v instanceof List<?> xs) { for (Object e : xs) walk(e); }
      else if (v instanceof Map<?, ?> m) walkMap(m);
      else throw new AssertionError("walk-type");
    }
    @SuppressWarnings("unchecked") private void walkMap(Map<?, ?> raw) {
      Map<String, Object> m = (Map<String, Object>) raw;
      String prev = null; boolean probed = false;
      for (Map.Entry<String, Object> e : m.entrySet()) {
        String k = e.getKey();
        if (track) share(k);
        check("key-order", prev == null || Json.compareCodePoints(prev, k) < 0);
        if (!probed && k.length() <= 256) {
          String probe = new String(k);
          check("lookup", m.get(probe) == e.getValue() && m.containsKey(probe));
          probed = true;
        }
        walk(e.getValue()); prev = k;
      }
    }
  }
  private static void synthetic() throws Exception {
    String q = "\"", bs = "\\", ctrl1 = "a" + (char) 1 + "b";
    String doc = "{\"a\":[1,true,\"x\",[],{}],\"b\":{\"c\":false,\"d\":0},\"e\":\"x\"}";
    parity(doc);
    Map<String, Object> top = obj(Json.parseManifest(bytes(doc)));
    check("get", "x".equals(Json.get(top, "e", "doc")) && Json.get(top, "b", "doc") != null);
    String missing = null;
    try { Json.get(top, "zz", "doc"); } catch (Json.Refused e) { missing = e.getMessage(); }
    check("get-missing", "doc: missing key \"zz\"".equals(missing));
    parity("[".repeat(128) + "1" + "]".repeat(128));
    check("depth129", bothRefuse(bytes("[".repeat(129) + "1" + "]".repeat(129))).contains("nesting deeper than 128"));
    // Escaped and plain forms share by decoded value, in either order.
    String plain = q + "a" + q, ctrl = q + "a" + bs + "u0001b" + q;
    String quote = q + "a" + bs + q + "b" + q, back = q + "a" + bs + bs + "b" + q;
    String esc = "[" + plain + "," + ctrl + "," + plain + "," + ctrl + "," + quote + "," + back + "," + quote + "]";
    parity(esc);
    List<Object> xs = arr(Json.parseManifest(bytes(esc)));
    check("escaped-values", xs.get(1).equals(ctrl1) && xs.get(4).equals("a\"b") && xs.get(5).equals("a\\b"));
    check("escaped-share", xs.get(0) == xs.get(2) && xs.get(1) == xs.get(3) && xs.get(4) == xs.get(6));
    check("escaped-distinct", !xs.get(0).equals(xs.get(1)) && xs.get(0) != xs.get(1)
        && xs.get(1) != xs.get(4) && xs.get(4) != xs.get(5) && xs.get(0) != xs.get(4));
    String rev = "[" + ctrl + "," + plain + "," + ctrl + "," + plain + "]";
    parity(rev);
    List<Object> ys = arr(Json.parseManifest(bytes(rev)));
    check("escaped-first", ys.get(0).equals(ctrl1) && ys.get(0) != ys.get(1)
        && ys.get(0) == ys.get(2) && ys.get(1) == ys.get(3));
    // Equal-hash keys/values remain distinct and lookup-exact.
    check("collision-pair", "Aa".hashCode() == "BB".hashCode());
    String cdoc = "{\"Aa\":\"BB\",\"BB\":\"Aa\",\"x\":[\"Aa\",\"BB\",\"Aa\",\"BB\"]}";
    parity(cdoc);
    Map<String, Object> cm = obj(Json.parseManifest(bytes(cdoc)));
    List<Object> cs = arr(cm.get("x"));
    check("collision-values", "BB".equals(cm.get("Aa")) && "Aa".equals(cm.get("BB")));
    check("collision-lookup", "BB".equals(cm.get(new String("Aa"))) && cm.containsKey(new String("BB")));
    check("collision-share", cs.get(0) == cs.get(2) && cs.get(1) == cs.get(3) && cs.get(0) != cs.get(1));
    Map.Entry<String, Object> e0 = cm.entrySet().iterator().next();
    check("collision-key-share", e0.getKey() == cs.get(0) && e0.getValue() == cs.get(1));
    StringBuilder wide = new StringBuilder("{\"Aa\":0,\"BB\":1");
    for (int i = 0; i < 15; i++) wide.append(",\"k").append(i < 10 ? "0" : "").append(i).append("\":").append(i + 2);
    wide.append('}'); parity(wide.toString());
    Map<String, Object> wm = obj(Json.parseManifest(bytes(wide.toString())));
    check("collision-wide", wm.size() == 17 && Integer.valueOf(0).equals(wm.get(new String("Aa")))
        && Integer.valueOf(1).equals(wm.get("BB")) && Integer.valueOf(16).equals(wm.get("k14")));
    // Decoded code-point order governs sortedness and duplicates.
    String ctrlKey = q + "a" + bs + "u0001" + q, spaceKey = q + "a " + q;
    parity("{" + ctrlKey + ":1," + spaceKey + ":2}");
    Map<String, Object> lm = obj(Json.parseManifest(bytes("{" + ctrlKey + ":1," + spaceKey + ":2}")));
    check("lexical-order", List.copyOf(lm.keySet()).equals(List.of("a" + (char) 1, "a ")));
    check("lexical-unsorted", bothRefuse(bytes("{" + spaceKey + ":2," + ctrlKey + ":1}")).contains("keys not sorted"));
    check("lexical-duplicate", bothRefuse(bytes("{" + ctrlKey + ":1," + ctrlKey + ":2}")).contains("duplicate key"));
    String quoteKey = q + "a" + bs + q + q, backKey = q + "a" + bs + bs + q;
    parity("{" + quoteKey + ":1," + backKey + ":2}");
    check("lexical-quote-order", bothRefuse(bytes("{" + backKey + ":2," + quoteKey + ":1}")).contains("keys not sorted"));
    check("lexical-plain-duplicate", bothRefuse(bytes("{\"a\":1,\"a\":2}")).contains("duplicate key \"a\""));
    // Length 128 shares; 129 repeats are equal but never identical.
    String s128 = "z".repeat(128), s129 = "y".repeat(129);
    String shareDoc = "{\"a\":\"" + s128 + "\",\"b\":\"" + s128 + "\",\"c\":\"" + s129 + "\",\"d\":\"" + s129 + "\"}";
    Map<String, Object> sm = obj(Json.parseManifest(bytes(shareDoc)));
    check("share-128", sm.get("a") == sm.get("b"));
    check("share-129", sm.get("c").equals(sm.get("d")) && sm.get("c") != sm.get("d"));
    StringBuilder cap = new StringBuilder("[");
    for (int i = 0; i < 8192; i++) cap.append("\"s").append(i).append("\",");
    cap.append("\"s0\",\"s8192\",\"s8192\"]");
    List<Object> capped = arr(Json.parseManifest(bytes(cap.toString())));
    check("share-cap-hit", capped.get(0) == capped.get(8192));
    check("share-cap-miss", capped.get(8193).equals(capped.get(8194)) && capped.get(8193) != capped.get(8194));
    check("null-refused", bothRefuse(bytes("null")).contains("unexpected character 'n'"));
    check("trailing-refused", bothRefuse(bytes("{} ")).contains("trailing input"));
    check("utf8-refused", bothRefuse(new byte[] {(byte) 0xFF}).equals("V1.1: not valid UTF-8"));
    check("empty-refused", bothRefuse(new byte[0]).contains("unexpected end of input"));
  }
  /** Strip trailing ASCII whitespace like WiredImage's entry.json reader. */
  private static byte[] stripped(byte[] raw) {
    int end = raw.length;
    while (end > 0 && (raw[end - 1] == ' ' || raw[end - 1] == '\t' || raw[end - 1] == '\n' || raw[end - 1] == '\r')) end--;
    return end == raw.length ? raw : Arrays.copyOf(raw, end);
  }
  private static void corpus(String[] args) throws Exception {
    check("usage", args.length >= 1);
    Path jar = Path.of(args[0]);
    check("jar", Files.isRegularFile(jar));
    try (ZipFile zip = new ZipFile(jar.toFile())) {
      var entries = zip.entries();
      while (entries.hasMoreElements()) {
        ZipEntry entry = entries.nextElement();
        if (entry.isDirectory() || !entry.getName().endsWith(".link.json")) continue;
        byte[] raw;
        try (InputStream in = zip.getInputStream(entry)) { raw = in.readAllBytes(); }
        corpusEntries++; corpusBytes += raw.length;
        if (entry.getName().endsWith("Prim/Panic.link.json")) sawPanic = true;
        byte[] wire = stripped(raw);
        String expected = new String(wire, StandardCharsets.UTF_8);
        Object man = Json.parseManifest(wire);
        new Walk(true).walk(man);
        check("corpus-manifest-render", Json.render(man).equals(expected));
        int manHash = man.hashCode();
        Object plain;
        if (wire.length <= 65536) {
          plain = Json.parse(wire, Json.MAX_MANIFEST_DEPTH);
          check("corpus-eq", man.equals(plain) && plain.equals(man));
          check("corpus-deep-eq", deepEq(man, plain));
        } else {
          man = null;
          plain = Json.parse(wire, Json.MAX_MANIFEST_DEPTH);
        }
        new Walk(false).walk(plain);
        check("corpus-plain-render", Json.render(plain).equals(expected));
        check("corpus-hash", plain.hashCode() == manHash);
      }
    }
    check("corpus-entries", corpusEntries == 208 && sawPanic);
    check("corpus-bytes", corpusBytes > 0);
  }
  public static void main(String[] args) throws Exception {
    synthetic(); corpus(args);
    System.out.println("manifest-slice-corpus-checks " + checks + " entries=" + corpusEntries + " bytes=" + corpusBytes);
  }
}
