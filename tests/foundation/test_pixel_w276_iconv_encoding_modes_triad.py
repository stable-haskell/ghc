#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w276-s3b: iconv encoding modes + handle flush.

Regression: DeviceLocale accepted only UTF-8, IconvOps had no mode-aware
pure transcoding (strict/replace/transliterate/ignore for UTF-8/UTF-16/
Latin1/ASCII), and HsHandle had no encoded-output buffer to flush when
hSetEncoding switches encoding (hGetContents/withFile encoding cluster).
+: alias canonicalisation, UTF-8<->UTF-16 roundtrip incl. astral code
points and BOM, Latin1 decode, transliteration, HsHandle flush-on-switch.
-: malformed UTF-8/UTF-16/ASCII, unmappable-in-Latin1 under STRICT, bogus
codesets/suffixes/nulls, and corrupt locale names all refuse closed.
Legacy guard: DeviceLocale.decodeCodeset still accepts only UTF-8.
"""
from __future__ import annotations
import functools, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, resolve_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
SRCS = [RTS / n for n in ("IconvOps.java", "DeviceLocale.java", "HsHandle.java")]
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.util.*;
public final class W276Probe {
  static final class PCode extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "w276-pc", 0, 0, 0, 0);
    public int run(int l, Fiber f) { return Abi.RETURN; }
    public Info info(int l) { return self; } }
  static int fails = 0;
  static byte[] u(String s) { return s.getBytes(StandardCharsets.UTF_8); }
  static byte[] z(String s) { return Arrays.copyOf(u(s), u(s).length + 1); }
  static void ck(String n, boolean ok) {
    System.out.println((ok ? "PASS " : "FAIL ") + n); if (!ok) fails++; }
  static void eqs(String n, byte[] got, byte[] want) {
    ck(n, Arrays.equals(got, want)); }
  static void rf(String n, Runnable r) {
    try { r.run(); System.out.println("FAIL " + n + " accepted"); fails++; }
    catch (IllegalStateException e) {
      boolean ok = e.getMessage() != null && e.getMessage().startsWith("REFUSED:");
      System.out.println((ok ? "PASS " : "FAIL ") + n); if (!ok) fails++; }
    catch (Throwable t) { System.out.println("FAIL " + n + " wrong " + t); fails++; } }
  static byte[] tc(byte[] in, String f, String t) {
    return IconvOps.transcode(in, f, t, IconvOps.ErrorMode.STRICT); }
  public static void main(String[] a) {
    String hello = "héllo😀";
    ck("canon-alias", IconvOps.canonicalCodeset("utf8").equals("UTF-8")
        && IconvOps.canonicalCodeset("latin1").equals("ISO-8859-1")
        && IconvOps.canonicalCodeset("UTF_16LE".replace('_', '-')).equals("UTF-16LE"));
    eqs("u8-u16le-roundtrip", tc(tc(u(hello), "UTF-8", "UTF-16LE"), "UTF-16LE", "UTF-8"), u(hello));
    byte[] g16 = tc(u(hello), "UTF-8", "UTF-16");
    ck("u16-bom", g16[0] == (byte) 0xFF && g16[1] == (byte) 0xFE);
    eqs("u16-roundtrip", tc(g16, "UTF-16", "UTF-8"), u(hello));
    eqs("latin1-decode", tc(new byte[] {(byte) 0xE9}, "ISO-8859-1", "UTF-8"),
        new byte[] {(byte) 0xC3, (byte) 0xA9});
    eqs("translit-euro", IconvOps.transcode(u("€é"), "UTF-8", "ISO-8859-1",
        IconvOps.ErrorMode.TRANSLITERATE), new byte[] {'E', 'U', 'R', (byte) 0xE9});
    eqs("translit-ascii", IconvOps.transcode(u("éü"), "UTF-8", "US-ASCII",
        IconvOps.ErrorMode.TRANSLITERATE), u("eu"));
    eqs("replace-euro", IconvOps.transcode(u("€"), "UTF-8", "ISO-8859-1",
        IconvOps.ErrorMode.REPLACE), u("?"));
    eqs("ignore-euro", IconvOps.transcode(u("a€b"), "UTF-8", "ISO-8859-1",
        IconvOps.ErrorMode.IGNORE), u("ab"));
    ck("iconv-suffix", IconvOps.iconvCodeset("latin1", IconvOps.ErrorMode.TRANSLITERATE)
        .equals("ISO-8859-1//TRANSLIT")
        && IconvOps.parseEncoding("UTF-8//IGNORE").mode() == IconvOps.ErrorMode.IGNORE);
    ck("locale-handle", DeviceLocale.decodeHandleEncoding(z("latin1")).equals("ISO-8859-1")
        && DeviceLocale.decodeCodeset(z("UTF-8")).equals("UTF-8"));
    PCode pc = new PCode();
    HsHandle hh = HsHandle.export(Pap.ofN(Info.block(pc, 0, Abi.PAP, "w276", 0, 0, 0, 0),
        pc.self, new long[0], new Object[0], new byte[0], 1));
    hh.bufferEncoded(u("abc"));
    eqs("flush-on-setencoding", hh.setEncoding("ISO-8859-1//TRANSLIT"), u("abc"));
    ck("flush-state", hh.pendingEncoded().length == 0
        && hh.encoding().equals("ISO-8859-1")
        && hh.encodingMode() == IconvOps.ErrorMode.TRANSLITERATE);
    hh.bufferEncoded(u("xy"));
    eqs("flush-explicit", hh.flushEncodingBuffer(), u("xy"));
    hh.close();
    // Regression: malformed inputs refused under STRICT (were: no pure gate).
    rf("bad-utf8-strict", () -> tc(new byte[] {(byte) 0xFF}, "UTF-8", "UTF-16LE"));
    rf("bad-utf16-lone", () -> tc(new byte[] {0x00, (byte) 0xD8}, "UTF-16LE", "UTF-8"));
    rf("bad-utf16-odd", () -> tc(new byte[] {0x41}, "UTF-16LE", "UTF-8"));
    rf("bad-ascii-strict", () -> tc(new byte[] {(byte) 0x80}, "US-ASCII", "UTF-8"));
    rf("unmappable-strict", () -> tc(u("€"), "UTF-8", "ISO-8859-1"));
    eqs("bad-utf8-replace", IconvOps.transcode(new byte[] {(byte) 0xFF}, "UTF-8", "UTF-8",
        IconvOps.ErrorMode.REPLACE), u("�"));
    eqs("bad-utf8-ignore", IconvOps.transcode(new byte[] {(byte) 0xFF, 'a'}, "UTF-8", "UTF-8",
        IconvOps.ErrorMode.IGNORE), u("a"));
    rf("bogus-codeset", () -> IconvOps.canonicalCodeset("KOI8-BOGUS"));
    rf("bogus-suffix", () -> IconvOps.parseEncoding("UTF-8//FROB"));
    rf("null-input", () -> IconvOps.transcode(null, "UTF-8", "UTF-8", IconvOps.ErrorMode.STRICT));
    rf("null-mode", () -> IconvOps.transcode(u("a"), "UTF-8", "UTF-8", null));
    rf("locale-embedded-nul", () -> DeviceLocale.decodeHandleEncoding(new byte[] {'U', 0, 0}));
    rf("locale-still-utf8-only", () -> DeviceLocale.decodeCodeset(z("ISO-8859-1")));
    rf("buffer-after-close", () -> hh.bufferEncoded(u("z")));
    if (fails > 0) { System.out.println("PROBE-FAILURES=" + fails); System.exit(1); }
    System.out.println("PROBE-OK");
  }
}
"""
@functools.lru_cache(maxsize=1)
def _probe() -> dict:
    out = {}
    with tempfile.TemporaryDirectory(prefix="w276s3b-") as tmp:
        src = Path(tmp) / "W276Probe.java"; src.write_text(PROBE, encoding="utf-8")
        classes = cached_javac([*SRCS, src], classpath=[RTS_CLASSES], javac_bin=resolve_javac())
        java = str(Path(resolve_javac()).parent / "java")
        run = subprocess.run([java, "--enable-native-access=ALL-UNNAMED",
                              "-cp", f"{classes}:{RTS_CLASSES}", "ghcjvm.rts.W276Probe"],
                             capture_output=True, timeout=120, check=False)
        assert run.returncode == 0, run.stdout[-1500:] + run.stderr[-1500:]
        for line in run.stdout.decode().splitlines():
            if line.startswith(("PASS ", "FAIL ")):
                out[line.split()[1]] = line.startswith("PASS")
    return out
class Triad(unittest.TestCase):
    def need(self, *names):
        out = _probe()
        for n in names: self.assertTrue(out.get(n), n)
    def test_regression(self): self.need("bad-utf8-strict", "bad-utf16-lone", "unmappable-strict")
    def test_positive(self):
        self.need("canon-alias", "u8-u16le-roundtrip", "u16-roundtrip", "latin1-decode",
                  "translit-euro", "translit-ascii", "iconv-suffix", "locale-handle",
                  "flush-on-setencoding", "flush-state", "flush-explicit")
    def test_negative(self):
        self.need("bad-utf8-replace", "bad-utf8-ignore", "bad-utf16-odd", "bad-ascii-strict",
                  "replace-euro", "ignore-euro", "bogus-codeset", "bogus-suffix",
                  "null-input", "null-mode", "locale-embedded-nul",
                  "locale-still-utf8-only", "buffer-after-close")
    def test_source_pins(self):
        for f, sigs in (("IconvOps.java", ("transcode", "TRANSLITERATE", "canonicalCodeset")),
                        ("DeviceLocale.java", ("decodeHandleEncoding",)),
                        ("HsHandle.java", ("flushEncodingBuffer", "setEncoding"))):
            text = (RTS / f).read_text(encoding="utf-8")
            for sig in sigs: self.assertIn(sig, text, sig)
if __name__ == "__main__":
    unittest.main()
