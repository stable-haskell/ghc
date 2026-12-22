// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.management.ManagementFactory;
import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.Map;

/**
 * Compare manifest parsing with generic JSON parsing on ASCII, Unicode and
 * malformed input. The long-string allocation check detects a redundant
 * whole-document copy even when the two results are otherwise identical.
 */
public final class JsonManifestDecodeCheck {
  private JsonManifestDecodeCheck() {}
  private static int checks;
  private static void check(String name, boolean ok) {
    if (!ok) throw new AssertionError(name);
    checks++;
  }
  private static byte[] bytes(String s) { return s.getBytes(StandardCharsets.UTF_8); }
  private static List<Object> arr(Object v) throws Json.Refused { return Json.arr(v, "test"); }
  private static Map<String, Object> obj(Object v) throws Json.Refused {
    return Json.obj(v, "test");
  }
  private static String manifestRefusal(byte[] b) {
    try { Json.parseManifest(b); return null; }
    catch (Json.Refused e) { return e.getMessage(); }
  }
  private static String genericRefusal(byte[] b) {
    try { Json.parse(b); return null; }
    catch (Json.Refused e) { return e.getMessage(); }
  }
  private static String bothRefuse(byte[] b, String needle) {
    String m = manifestRefusal(b), p = genericRefusal(b);
    check("both-refuse-same:" + needle, m != null && m.equals(p) && m.contains(needle));
    return m;
  }
  private static void roundTrip(String doc) throws Exception {
    Object v = Json.parseManifest(bytes(doc));
    check("roundtrip:" + doc, Json.render(v).equals(doc));
    check("oracle-render:" + doc, Json.render(v).equals(Json.render(Json.parse(bytes(doc)))));
  }

  public static void main(String[] args) throws Exception {
    // Positive (+): ASCII round-trips, numbers, literals, nesting, escapes.
    roundTrip("{}");
    roundTrip("[]");
    roundTrip("{\"a\":1,\"b\":[true,false],\"c\":\"x\"}");
    roundTrip("[[[[1]]],2147483647,0,\"s0\"]");
    roundTrip("[\"\\\"\",\"\\\\\",\"\\u0001\\u001f\"]");
    String s128 = "a".repeat(128), s129 = "b".repeat(129);
    roundTrip("[\"" + s129 + "\"]");
    String deep = "[".repeat(128) + "]".repeat(128);
    check("depth-128", Json.render(Json.parseManifest(bytes(deep))).equals(deep));
    // Positive (+): plain-slice sharing identities (keys, values, nested).
    Map<String, Object> top = obj(Json.parseManifest(
        bytes("{\"a\":\"k\",\"b\":{\"a\":1},\"c\":[\"k\",\"a\",\"dup\",\"dup\"]}")));
    List<Object> c = arr(top.get("c"));
    check("value-repeat", c.get(0) == top.get("a") && c.get(1) == top.keySet().iterator().next());
    check("nested-key-repeat", obj(top.get("b")).keySet().iterator().next() == c.get(1));
    check("dup-repeat", c.get(2) == c.get(3) && c.get(2) != c.get(0));
    List<Object> len = arr(Json.parseManifest(
        bytes("[\"" + s128 + "\",\"" + s128 + "\",\"" + s129 + "\",\"" + s129 + "\"]")));
    check("len128-shared", len.get(0) == len.get(1));
    check("len129-unshared", len.get(2).equals(len.get(3)) && len.get(2) != len.get(3));
    // Positive (+): cap semantics through the byte lane mirror.
    StringBuilder cap = new StringBuilder("[");
    for (int i = 0; i < 8192; i++) cap.append("\"s").append(i).append("\",");
    cap.append("\"s0\",\"fresh\",\"fresh\",{\"fresh\":1},{\"fresh\":2}]");
    List<Object> capped = arr(Json.parseManifest(bytes(cap.toString())));
    check("cap-hit", capped.get(8192) == capped.get(0));
    check("cap-miss-value", capped.get(8193).equals(capped.get(8194))
        && capped.get(8193) != capped.get(8194));
    check("cap-miss-key", obj(capped.get(8195)).keySet().iterator().next()
        .equals(obj(capped.get(8196)).keySet().iterator().next())
        && obj(capped.get(8195)).keySet().iterator().next()
        != obj(capped.get(8196)).keySet().iterator().next());
    // Regression (+): a high byte after 8192 byte-lane inserts abandons
    // that storage; the fresh String replay must reach the same cap
    // verdicts (hit canonicalizes, miss at the cap stays unshared) and
    // still parse the non-ASCII tail. Sharing state from the abandoned
    // attempt must not leak into the replayed graph.
    StringBuilder replay = new StringBuilder("[");
    for (int i = 0; i < 8192; i++) replay.append("\"s").append(i).append("\",");
    replay.append("\"s0\",\"fresh\",\"fresh\",\"caf\u00e9\"]");
    List<Object> replayed = arr(Json.parseManifest(bytes(replay.toString())));
    check("replay-cap-hit", replayed.get(8192) == replayed.get(0));
    check("replay-cap-miss", replayed.get(8193).equals(replayed.get(8194))
        && replayed.get(8193) != replayed.get(8194));
    check("replay-nonascii", replayed.get(8195).equals("caf\u00e9"));
    // Positive (+): escaped strings share through share() on the byte lane.
    List<Object> esc = arr(Json.parseManifest(bytes("[\"\\u0001\",\"\\u0001\"]")));
    check("escaped-shared", esc.get(0) == esc.get(1));
    // Positive (+): valid non-ASCII falls back and parses identically.
    String bmp = "caf\u00e9", supp = "\uD800\uDC00";
    roundTrip("[\"" + bmp + "\",\"" + supp + "\",\"plain\"]");
    Object again = Json.parseManifest(bytes("[\"dup\",\"dup\"]"));
    Object twice = Json.parseManifest(bytes("[\"dup\",\"dup\"]"));
    check("parser-local", arr(again).get(0) != arr(twice).get(0));
    List<Object> generic = arr(Json.parse(bytes("[\"dup\",\"dup\"]")));
    check("generic-unshared", generic.get(0).equals(generic.get(1)) && generic.get(0) != generic.get(1));
    // Regression: no whole-document copy for one long plain string. The
    // String lane allocates the decoded text plus this substring (>1.2 MB
    // here); the byte lane allocates the substring and bounded tables only.
    byte[] big = bytes("\"" + "a".repeat(600_000) + "\"");
    check("big-value", ((String) Json.parseManifest(big)).length() == 600_000);
    Json.parseManifest(big); // warm classes and JIT before measuring
    try {
      com.sun.management.ThreadMXBean mx =
          (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();
      long tid = Thread.currentThread().threadId();
      long before = mx.getThreadAllocatedBytes(tid);
      Json.parseManifest(big);
      long delta = mx.getThreadAllocatedBytes(tid) - before;
      if (before >= 0) {
        check("alloc-bound:" + delta, delta < 1_000_000);
        System.out.println("manifest-decode-alloc-bytes " + delta);
      }
    } catch (ClassCastException | UnsupportedOperationException unavailable) {
      System.out.println("alloc-bound skipped: " + unavailable);
    }
    // Negative (-): exact refusal parity with the generic String lane.
    String bs = "\\";
    bothRefuse(bytes("[\"a" + (char) 1 + "b\"]"), "raw control character");
    bothRefuse(bytes("[\"a" + bs + "nb\"]"), "non-canonical escape");
    bothRefuse(bytes("[\"" + bs + "u0061\"]"), "not a control character");
    bothRefuse(bytes("[\"" + bs + "u00AB\"]"), "escape hex must be lowercase");
    bothRefuse(bytes("[\"abc"), "unterminated string");
    bothRefuse(bytes("[\"abc" + bs), "unterminated escape");
    bothRefuse(bytes("{\"a\":1,\"a\":2}"), "duplicate key");
    bothRefuse(bytes("{\"b\":1,\"a\":2}"), "keys not sorted");
    bothRefuse(bytes("[01]"), "leading zero");
    bothRefuse(bytes("[1.5]"), "fraction or exponent");
    bothRefuse(bytes("[1e3]"), "fraction or exponent");
    bothRefuse(bytes("[2147483648]"), "number out of range");
    bothRefuse(bytes("[tru]"), "bad literal");
    bothRefuse(bytes("[x]"), "unexpected character");
    bothRefuse(bytes("[]x"), "trailing input at offset 2");
    bothRefuse(bytes(""), "unexpected end of input");
    bothRefuse(bytes(" []"), "unexpected character");
    bothRefuse(bytes("{]"), "expected a key");
    bothRefuse(bytes("{\"a\" 1}"), "expected ':'");
    bothRefuse(bytes("[1 2]"), "expected ',' or ']'");
    bothRefuse(bytes("{\"a\":1 \"b\":2}"), "expected ',' or '}'");
    // Negative (-): invalid UTF-8 anywhere wins over any parse refusal,
    // and the BOM keeps its own refusal; both via the String lane.
    check("utf8-alone", bothRefuse(new byte[] {(byte) 0xFF}, "not valid UTF-8")
        .equals("V1.1: not valid UTF-8"));
    check("utf8-after-error", manifestRefusal(new byte[] {'[', '1', ' ', (byte) 0xFF, ']'})
        .equals("V1.1: not valid UTF-8"));
    check("utf8-trailing", manifestRefusal(new byte[] {'[', ']', (byte) 0xFF})
        .equals("V1.1: not valid UTF-8"));
    check("utf8-truncated", manifestRefusal(new byte[] {'[', '"', (byte) 0xC3, '"', ']'})
        .equals("V1.1: not valid UTF-8"));
    // UTF-8 precedence holds even when the byte lane would refuse earlier
    // (leading zero, bad literal) before ever reaching the invalid tail:
    // whole-input validation on the replayed String lane decides first.
    check("utf8-over-leading-zero", manifestRefusal(
        new byte[] {'[', '0', '1', ',', (byte) 0xFF, ']'})
        .equals("V1.1: not valid UTF-8"));
    check("utf8-over-bad-literal", manifestRefusal(
        new byte[] {'[', 't', 'r', 'u', (byte) 0xFF, ']'})
        .equals("V1.1: not valid UTF-8"));
    // Trailing valid non-ASCII is a trailing-input refusal, not UTF-8.
    bothRefuse(bytes("[]caf\u00e9"), "trailing input at offset 2");
    // A high byte inside an escape tail falls back to the String lane,
    // which keeps its exact refusal for the decoded character.
    bothRefuse(bytes("[\"" + bs + "u00\u00e9\"]"), "escape hex must be lowercase");
    check("bom", manifestRefusal(new byte[] {(byte) 0xEF, (byte) 0xBB, (byte) 0xBF, '[', ']'})
        .equals("V1.1: byte-order mark"));
    // Negative (-): manifest depth bound only; generic parse accepts.
    String tooDeep = "[".repeat(129) + "]".repeat(129);
    check("depth-129-manifest", manifestRefusal(bytes(tooDeep)).contains("nesting deeper than 128"));
    check("depth-129-generic-ok", genericRefusal(bytes(tooDeep)) == null);
    System.out.println("json-manifest-decode-checks " + checks);
  }
}
