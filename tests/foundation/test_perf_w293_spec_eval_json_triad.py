#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w293-e07: Json + speculative/shadow fast paths.
Regression: number rescan, double peek, per-char code-point walks, char-at-a-time string render, two-pass map render, double-lookup get/memo, repeat-consume site lookup. (+): round-trips/escapes/code-point order incl. supplementary/settled peeks/shadow memo. (-): dup/unsorted keys, leading-zero/fraction/range/trailing, raw-control/bad-escape/depth/UTF-8 refusals, bad renders, missing key, aborts, fence, null wake.
"""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "jvm/rts/src/ghcjvm/rts"
JSON_J = SRC / "Json.java"; SHADOW_J = SRC / "ShadowEvalContext.java"
SPEC_J = SRC / "SpeculativeEvalBootstrap.java"
RTS_CP = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.util.*;
public final class W293SpecEvalJsonCheck {
  private static final class DoneCode extends Code {
    private final Info self;
    DoneCode(String n) { self = Info.block(this, 0, Abi.FUNCTION, n, 0, 0, 0, 0); }
    @Override public int run(int l, Fiber f) { return Abi.DONE; }
    @Override public Info info(int l) { return self; }
  }
  private static Info thunkInfo(String n) { return Info.thunk(new DoneCode(n), 0, n); }
  private static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n);
    if (!b) throw new AssertionError(n);
  }
  private interface Run { void run() throws Exception; }
  private static String msg(Run r) {
    try { r.run(); return "<none>"; } catch (Exception e) { return String.valueOf(e.getMessage()); }
  }
  private static byte[] utf8(String s) { return s.getBytes(StandardCharsets.UTF_8); }
  private static boolean aborted(Run r) {
    try { r.run(); return false; }
    catch (SpeculationProfiler.SpeculativeAbort e) { return true; } catch (Exception e) { return false; }
  }
  public static void main(String[] a) throws Exception {
    String doc = "{\"a\":[1,true,\"x\"],\"b\":{\"c\":42}}";
    ok("p-json-roundtrip", Json.render(Json.parse(utf8(doc))).equals(doc));
    String esc = "\"a\\\"b\\\\c\\u0001d\"";
    ok("p-json-escapes", Json.render(Json.parse(utf8(esc))).equals(esc));
    ok("p-json-maxnum", Json.parse(utf8("2147483647")).equals(2147483647));
    ok("p-cmp", Json.compareCodePoints("abc", "abd") < 0 && Json.compareCodePoints("ab", "abc") < 0
        && Json.compareCodePoints("x", "x") == 0 && Json.compareCodePoints("", "a") < 0
        && Json.compareCodePoints("\uD800\uDC00", "\uFFFD") > 0
        && Json.compareCodePoints("\uFFFD", "\uD800\uDC00") < 0);
    Map<String, Object> nullVal = new LinkedHashMap<>(); nullVal.put("k", null);
    Map<String, Object> unsorted = new LinkedHashMap<>(); unsorted.put("b", 2); unsorted.put("a", 1);
    ok("p-json-get-render", Json.get(nullVal, "k", "doc") == null
        && Json.render(unsorted).equals("{\"a\":1,\"b\":2}"));
    Info box = Info.constructor("Int", 0, new byte[] {Abi.REP_INT});
    ShadowEvalContext ctx = new ShadowEvalContext(7L);
    Thunk tu = Thunk.of0(thunkInfo("u"));
    Thunk te = Thunk.of0(thunkInfo("e")); te.publish(new Con.W1(box, 3L));
    ok("p-shadow", ctx.resolveShadow(null) == null && ctx.resolveShadow(tu) == tu
        && ctx.resolveShadow(tu) == tu && ctx.memoSize() == 1
        && new ShadowEvalContext(8L).resolveShadow(te) instanceof Con.W1
        && "hi".equals(ShadowEvalContext.peekStatic("hi"))
        && "null".equals(ShadowEvalContext.peekStatic(null))
        && ShadowEvalContext.peekStatic(new Con.W1(box, 7L)).equals("Int(7)"));
    ctx.discard(); ok("p-shadow-discard", ctx.memoSize() == 0);
    Thunk tp = Thunk.of0(thunkInfo("p")); tp.publish(new Con.W1(box, 9L));
    Object[] plain = {"r", 45}; Object[] mix = {"r", tp, 46};
    Object[] peeked = SpeculativeEvalBootstrap.peekAll(mix);
    ok("p-peekall", SpeculativeEvalBootstrap.peekAll(plain) == plain
        && peeked[0] == mix[0] && peeked[1] instanceof Con.W1 && peeked[2].equals(46)
        && mix[1] == tp);
    SpeculativeEvalBootstrap.ProbeBox done = new SpeculativeEvalBootstrap.ProbeBox(9999, "pay");
    done.consumed.set(true);
    ok("r-consume-repeat", "pay".equals(SpeculativeEvalBootstrap.consumeProbe(done)));
    ok("n-json-keys", msg(() -> Json.parse(utf8("{\"a\":1,\"a\":2}"))).contains("duplicate key")
        && msg(() -> Json.parse(utf8("{\"b\":1,\"a\":2}"))).contains("keys not sorted"));
    ok("n-json-numbers", msg(() -> Json.parse(utf8("01"))).contains("leading zero")
        && msg(() -> Json.parse(utf8("1.5"))).contains("fraction")
        && msg(() -> Json.parse(utf8("2147483648"))).contains("number out of range")
        && msg(() -> Json.parse(utf8("1x"))).contains("trailing input"));
    ok("n-json-strings", msg(() -> Json.parse(utf8("\"a\u0001b\""))).contains("raw control")
        && msg(() -> Json.parse(utf8("\"a\\nb\""))).contains("non-canonical escape")
        && msg(() -> Json.parse(utf8("\"abc"))).contains("unterminated"));
    ok("n-json-depth-utf8", msg(() -> Json.parse(utf8("[[[1]]]"), 2)).contains("nesting deeper")
        && msg(() -> Json.parse(new byte[] {(byte) 0xFF})).contains("not valid UTF-8"));
    ok("n-json-render", msg(() -> Json.render(-1)).contains("non-negative")
        && msg(() -> Json.render(1.5)).contains("not a canonical")
        && msg(() -> Json.render(null)).contains("not a canonical"));
    ok("n-json-access", msg(() -> Json.get(nullVal, "zz", "doc")).contains("missing key")
        && msg(() -> Json.num("s", "doc")).contains("expected a number")
        && msg(() -> Json.obj(List.of(), "doc")).contains("expected an object"));
    ok("n-spec-abort", aborted(() -> SpeculativeEvalBootstrap.peekOrAbort(tu))
        && aborted(() -> SpeculativeEvalBootstrap.peekAll(new Object[] {"r", tu})));
    ok("n-shadow-fence", msg(() -> ctx.fenceMutating("writeMutVar#", "s:1")).contains("writeMutVar#"));
    ok("n-wake-nulls", "target".equals(msg(() -> new MessageBlackHoleWake(null, "t")))
        && "token".equals(msg(() -> new MessageBlackHoleWake(new Fiber(1L, 1000, false), null))));
    System.out.println("w293 all cases passed");
  }
}
"""


class W293SpecEvalJsonTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls_file = RTS_CP / "ghcjvm/rts/Json.class"
        stale = not cls_file.is_file() or any(
            s.stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9
            for s in (JSON_J, SHADOW_J, SPEC_J))
        if stale:
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w293e07-")
        cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W293SpecEvalJsonCheck.java"
        src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])

    def test_regression_shapes(self) -> None:
        js, sh, sp = (p.read_text(encoding="utf-8") for p in (JSON_J, SHADOW_J, SPEC_J))
        self.assertIn("renderSortedMap", js)
        self.assertIn("append(s, run, i)", js)
        self.assertIn("NULL_RESULT", sh)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-cp", f"{self.cp}{os.pathsep}{RTS_CP}", "ghcjvm.rts.W293SpecEvalJsonCheck"],
                           capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for m in ("ok p-json-roundtrip", "ok p-json-escapes", "ok p-json-maxnum", "ok p-cmp",
                  "ok p-json-get-render", "ok p-shadow", "ok p-shadow-discard", "ok p-peekall",
                  "ok r-consume-repeat", "ok n-json-keys", "ok n-json-numbers", "ok n-json-strings",
                  "ok n-json-depth-utf8", "ok n-json-render", "ok n-json-access", "ok n-spec-abort",
                  "ok n-shadow-fence", "ok n-wake-nulls", "w293 all cases passed"):
            self.assertIn(m, p.stdout)


if __name__ == "__main__":
    unittest.main()
