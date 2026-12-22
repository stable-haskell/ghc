// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.Map;
/**
 * Plain-slice sharing in Json.parseManifest: repeated plain strings are the
 * canonical instance (checked by content before any substring copy), escaped
 * strings keep sharing through ManifestStorage.share, the ASCII byte lane
 * (shareAsciiSlice) canonicalizes with both, and generic Json.parse never
 * shares. Too-long values and misses at the 8192 cap stay unshared.
 * Run: java -cp <rts>:<rts-test> ghcjvm.rts.ManifestSliceCheck
 */
public final class ManifestSliceCheck {
  private ManifestSliceCheck() {}
  private static int checks;
  private static void check(String name, boolean ok) {
    if (!ok) throw new AssertionError(name);
    checks++;
  }
  private static byte[] bytes(String s) { return s.getBytes(StandardCharsets.UTF_8); }
  private static int asciiHash(byte[] b, int s, int e) {
    int h = 0;
    for (int i = s; i < e; i++) h = 31 * h + (b[i] & 0xff);
    return h;
  }
  private static String ascii(ManifestStorage st, String v) {
    byte[] b = v.getBytes(StandardCharsets.US_ASCII);
    return st.shareAsciiSlice(b, 0, b.length, asciiHash(b, 0, b.length));
  }
  private static String asciiSlice(ManifestStorage st, byte[] b, int s, int e) {
    return st.shareAsciiSlice(b, s, e, asciiHash(b, s, e));
  }
  private static boolean throwsType(Runnable r, Class<? extends Throwable> t) {
    try { r.run(); return false; } catch (Throwable e) { return t.isInstance(e); }
  }
  private static List<Object> arr(Object v) throws Json.Refused { return Json.arr(v, "test"); }
  private static Map<String, Object> obj(Object v) throws Json.Refused {
    return Json.obj(v, "test");
  }
  private static String keyOf(Map<String, Object> m) { return m.keySet().iterator().next(); }
  private static String refused(byte[] b, boolean manifest) {
    try { if (manifest) Json.parseManifest(b); else Json.parse(b); return null; }
    catch (Json.Refused e) { return e.getMessage(); }
  }
  private static String bothRefuse(byte[] b) {
    String m = refused(b, true), p = refused(b, false);
    check("both-refuse-same", m != null && m.equals(p));
    return m;
  }
  private static Object fld(Object o, String n) throws Exception {
    java.lang.reflect.Field f = ManifestStorage.class.getDeclaredField(n);
    f.setAccessible(true); return f.get(o); }
  @SuppressWarnings("unchecked")
  private static void invariant(ManifestStorage st) throws Exception {
    String[] sl = (String[]) fld(st, "slices"); Map<String, String> ov = (Map<String, String>) fld(st, "overflow");
    int budget = (Integer) fld(null, "SLICE_PROBE_BUDGET"), mask = sl.length - 1, front = 0;
    check("probe-budget-6", budget == 6);
    for (int i = 0; i < sl.length; i++) {
      if (sl[i] == null) continue;
      front++; int home = (sl[i].hashCode() ^ (sl[i].hashCode() >>> 16)) & mask;
      check("front-within-budget", ((i - home) & mask) < budget);
      check("front-not-in-overflow", ov == null || !ov.containsKey(sl[i])); }
    if (ov != null) for (String k : ov.keySet()) {
      check("overflow-identity", ov.get(k) == k);
      int home = (k.hashCode() ^ (k.hashCode() >>> 16)) & mask;
      for (int j = 0; j < budget; j++) check("overflow-full-window", sl[(home + j) & mask] != null);
    }
    int count = (Integer) fld(st, "sliceCount"); check("shared-cap", front + (ov == null ? 0 : ov.size()) == count && count <= 8192);
  }

  public static void main(String[] args) throws Exception {
    // Regression (+): early identity for plain slices, keys and values alike.
    String doc = "{\"x\":\"x\",\"y\":[\"x\",\"dup\",\"dup\"]}";
    Object parsed = Json.parseManifest(bytes(doc));
    check("render", Json.render(parsed).equals(doc));
    Map<String, Object> top = obj(parsed);
    List<Object> y = arr(top.get("y"));
    check("key-value-identity", top.keySet().iterator().next() == top.get("x"));
    check("repeat-identity", y.get(0) == top.get("x") && y.get(1) == y.get(2));
    check("distinct-not-shared", y.get(0) != y.get(1) && !y.get(0).equals(y.get(1)));
    // Hash collision ("Aa"/"BB" share a hashCode): exact content decides.
    List<Object> col = arr(Json.parseManifest(bytes("[\"Aa\",\"BB\",\"Aa\",\"BB\"]")));
    check("collision-hit", col.get(0) == col.get(2) && col.get(1) == col.get(3));
    check("collision-distinct", col.get(0) != col.get(1) && !col.get(0).equals(col.get(1)));
    // Supplementary characters slice and share by UTF-16 content.
    String supp = "\uD800\uDC00";
    List<Object> sup = arr(Json.parseManifest(bytes("[\"" + supp + "\",\"" + supp + "\"]")));
    check("supplementary", sup.get(0) == sup.get(1) && sup.get(0).equals(supp));
    // Escaped values still share, with their decoded content.
    String bs = "\\";
    String esc = "[\"" + bs + "\"\",\"" + bs + "\"\",\"" + bs + bs + "\",\""
        + bs + bs + "\",\"" + bs + "u0001\",\"" + bs + "u0001\"]";
    List<Object> ev = arr(Json.parseManifest(bytes(esc)));
    check("escape-quote", ev.get(0) == ev.get(1) && ev.get(0).equals("\""));
    check("escape-backslash", ev.get(2) == ev.get(3) && ev.get(2).equals(bs));
    check("escape-control", ev.get(4) == ev.get(5) && ev.get(4).equals("\u0001"));
    // Length boundary: 128 shared, 129 never shared.
    String s128 = "a".repeat(128), s129 = "b".repeat(129);
    List<Object> len = arr(Json.parseManifest(
        bytes("[\"" + s128 + "\",\"" + s128 + "\",\"" + s129 + "\",\"" + s129 + "\"]")));
    check("len128-shared", len.get(0) == len.get(1));
    check("len129-unshared", len.get(2).equals(len.get(3)) && len.get(2) != len.get(3));
    // Cap: a hit still canonicalizes; a miss is shared nowhere, keys included.
    StringBuilder cap = new StringBuilder("[");
    for (int i = 0; i < 8192; i++) cap.append("\"s").append(i).append("\",");
    cap.append("\"s0\",\"fresh\",\"fresh\",{\"fresh\":1},{\"fresh\":2}]");
    List<Object> capped = arr(Json.parseManifest(bytes(cap.toString())));
    check("cap-hit", capped.get(8192) == capped.get(0));
    check("cap-miss-value", capped.get(8193).equals(capped.get(8194))
        && capped.get(8193) != capped.get(8194));
    String k1 = keyOf(obj(capped.get(8195))), k2 = keyOf(obj(capped.get(8196)));
    check("cap-miss-key", k1.equals(k2) && k1 != k2 && k1 != capped.get(8193));
    // Overflow (+): 16 same-hash plain variants (Aa/BB blocks hash alike).
    StringBuilder ob = new StringBuilder("[");
    String[] ov16 = new String[16];
    for (int i = 0; i < 16; i++) {
      StringBuilder v = new StringBuilder();
      for (int b = 0; b < 4; b++) v.append(((i >> b) & 1) == 0 ? "Aa" : "BB");
      ov16[i] = v.toString(); ob.append('"').append(ov16[i]).append("\","); }
    for (int i = 0; i < 16; i++) ob.append('"').append(ov16[i]).append(i == 15 ? "\"]" : "\",");
    List<Object> ovl = arr(Json.parseManifest(bytes(ob.toString())));
    for (int i = 0; i < 16; i++) check("overflow-slice-hit",
        ovl.get(i + 16) == ovl.get(i) && ovl.get(i).equals(ov16[i]));
    check("overflow-distinct", ovl.get(6) != ovl.get(7) && !ovl.get(6).equals(ovl.get(7)));
    // Regression (-): 8192 same-hash strings fill the shared cap; hits
    // canonicalize, a colliding miss stays unshared and bounded (invariant).
    ManifestStorage st = new ManifestStorage(1024);
    check("tiny-front", ((String[]) fld(st, "slices")).length < 16384);
    String[] first = new String[8192];
    for (int i = 0; i < 8192; i++) {
      StringBuilder v = new StringBuilder();
      for (int b = 0; b < 13; b++) v.append(((i >> b) & 1) == 0 ? "Aa" : "BB");
      first[i] = st.share(v.toString()); }
    invariant(st);
    check("cap-overflow-hit", st.share(new String(first[8191])) == first[8191]);
    check("cap-front-hit", st.share(new String(first[0])) == first[0]);
    String miss = "C#".repeat(13), m1 = new String(miss), m2 = new String(miss);
    check("cap-colliding-miss", st.share(m1) == m1 && st.share(m2) == m2 && m1 != m2);
    String md = "\"" + miss + "\"";
    Object s1 = st.shareSlice(md, 1, 1 + miss.length()), s2 = st.shareSlice(md, 1, 1 + miss.length());
    check("cap-slice-miss", s1.equals(miss) && s2.equals(miss) && s1 != s2 && s1 != m1);
    invariant(st);
    // Byte lane (+): ascii slices canonicalize with the materialized
    // (share/escaped) and String-slice lanes in both directions.
    ManifestStorage asciiStore = new ManifestStorage(4096);
    String plain = ascii(asciiStore, "hello");
    check("ascii-first-hit", plain.equals("hello") && plain == ascii(asciiStore, "hello"));
    check("ascii-vs-share", plain == asciiStore.share(new String("hello")));
    String viaShare = asciiStore.share(new String("world"));
    check("share-vs-ascii", viaShare == ascii(asciiStore, "world"));
    byte[] padded = "xxworldyy".getBytes(StandardCharsets.US_ASCII);
    check("share-vs-ascii-offset", viaShare == asciiSlice(asciiStore, padded, 2, 7));
    check("ascii-vs-string-slice", plain == asciiStore.shareSlice("say hello!", 4, 9));
    check("ascii-empty", ascii(asciiStore, "").equals("") && ascii(asciiStore, "") == asciiStore.share(""));
    String aa = ascii(asciiStore, "Aa"), bb = ascii(asciiStore, "BB");
    check("ascii-collision", aa != bb && aa.equals("Aa") && bb.equals("BB")
        && aa == ascii(asciiStore, "Aa") && bb == ascii(asciiStore, "BB")
        && aa == asciiStore.share(new String("Aa")) && bb == asciiStore.share(new String("BB")));
    check("ascii-len128-shared", ascii(asciiStore, s128) == ascii(asciiStore, s128));
    String a129a = ascii(asciiStore, s129), a129b = ascii(asciiStore, s129);
    check("ascii-len129-unshared", a129a.equals(a129b) && a129a != a129b);
    invariant(asciiStore);
    // Byte lane overflow (+): colliding variants spill to the same
    // overflow and stay canonical across the ascii and share lanes.
    ManifestStorage os = new ManifestStorage(1024);
    String[] ovFirst = new String[16];
    for (int i = 0; i < 16; i++) {
      StringBuilder v = new StringBuilder();
      for (int b = 0; b < 4; b++) v.append(((i >> b) & 1) == 0 ? "Aa" : "BB");
      ovFirst[i] = ascii(os, v.toString());
    }
    for (int i = 0; i < 16; i++) {
      check("ascii-overflow-hit", ascii(os, ovFirst[i]) == ovFirst[i]
          && os.share(new String(ovFirst[i])) == ovFirst[i]);
    }
    check("ascii-overflow-distinct", ovFirst[6] != ovFirst[7]
        && !ovFirst[6].equals(ovFirst[7]));
    invariant(os);
    // Byte lane at the cap: hits canonicalize, misses stay unshared.
    check("ascii-cap-hit", ascii(st, first[0]) == first[0]);
    String capMiss1 = ascii(st, miss), capMiss2 = ascii(st, miss);
    check("ascii-cap-miss", capMiss1.equals(miss) && capMiss2.equals(miss)
        && capMiss1 != capMiss2 && capMiss1 != m1);
    invariant(st);
    // Byte lane negatives (-): exact refusals insert nothing.
    ManifestStorage ns = new ManifestStorage(1024);
    ascii(ns, "keep");
    int beforeCount = (Integer) fld(ns, "sliceCount");
    byte[] some = "abc".getBytes(StandardCharsets.US_ASCII);
    check("ascii-null-bytes", throwsType(
        () -> ns.shareAsciiSlice(null, 0, 0, 0), NullPointerException.class));
    check("ascii-oob-start", throwsType(
        () -> ns.shareAsciiSlice(some, -1, 1, 0), IndexOutOfBoundsException.class));
    check("ascii-oob-reversed", throwsType(
        () -> ns.shareAsciiSlice(some, 2, 1, 0), IndexOutOfBoundsException.class));
    check("ascii-oob-end", throwsType(
        () -> ns.shareAsciiSlice(some, 0, 4, 0), IndexOutOfBoundsException.class));
    check("ascii-negative-no-insert",
        (Integer) fld(ns, "sliceCount") == beforeCount && ascii(ns, "keep").equals("keep"));
    invariant(ns);
    // Parser-local: a second parseManifest shares nothing with the first.
    List<Object> again = arr(Json.parseManifest(bytes("[\"dup\"]")));
    check("parser-local", again.get(0).equals(y.get(1)) && again.get(0) != y.get(1));
    // Generic parse is unaffected: no sharing there at all.
    List<Object> gen = arr(Json.parse(bytes("[\"dup\",\"dup\"]")));
    check("generic-unshared", gen.get(0).equals(gen.get(1)) && gen.get(0) != gen.get(1));
    // Negative (-): refusals identical on both entry points.
    check("raw-control", bothRefuse(bytes("[\"a" + (char) 1 + "b\"]"))
        .contains("raw control character"));
    check("bad-escape", bothRefuse(bytes("[\"a" + bs + "nb\"]"))
        .contains("non-canonical escape"));
    check("escape-noncontrol", bothRefuse(bytes("[\"" + bs + "u0061\"]"))
        .contains("not a control character"));
    check("unterminated", bothRefuse(bytes("[\"abc")).contains("unterminated string"));
    check("duplicate-key", bothRefuse(bytes("{\"a\":1,\"a\":2}")).contains("duplicate key"));
    String bmp = "\uFFFD";
    check("supp-unsorted", bothRefuse(bytes("{\"" + supp + "\":2,\"" + bmp + "\":1}"))
        .contains("keys not sorted"));
    check("utf8", bothRefuse(new byte[] {(byte) 0xFF}).equals("V1.1: not valid UTF-8"));
    check("trailing", bothRefuse(bytes("[]x")).contains("trailing input"));
    System.out.println("manifest-slice-checks " + checks);
  }
}
