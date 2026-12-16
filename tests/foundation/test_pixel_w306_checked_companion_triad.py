#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w306): CheckedCompanion HS/Java/Py + StaticCLeafVerifier.

Regression: the three manifest readers disagreed on the pinned schema --
Python accepted non-Nix-base32 store hashes, unbounded library/source
counts, duplicate image/sha256/.c sets, >255 symbols/names and
underscore-first names; Java accepted any plain-basename spelling;
Haskell imposed no count bound or exactly-one-symbol schema at decode.
StaticCLeafVerifier cached by (path, symbol) only, so a rebuilt binary
inherited a stale leaf verdict.  Positive (+): canonical manifests and
the maximal legal 255-char-symbol binding validate; a real cc leaf
verifies.  Negative (-): every divergence above refuses fail-closed.
"""
from __future__ import annotations
import importlib.util, json, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))
from tests.foundation._jvm_test_cache import cached_javac
def _load(name, rel):
    s = importlib.util.spec_from_file_location(name, ROOT / rel)
    m = importlib.util.module_from_spec(s); s.loader.exec_module(m); return m
CC = _load("w306_checked_c", "scripts/checked_c_companion.py")
SHA = "a" * 64; SHA2 = "b" * 64
def _lib(**kw):
    lib = {"image": "libx.dylib", "sha256": SHA, "sources": {"x.c": SHA},
           "symbols": {"f": "int32->void"}}
    lib.update(kw); return lib
def _manifest(libs):
    return json.dumps({"version": 1, "libraries": libs}, sort_keys=True,
                      separators=(",", ":"), ensure_ascii=True).encode()
def _refused(libs):
    try:
        CC.parse_index(_manifest(libs))
    except CC.CheckedCError:
        return True
    return False
class PythonSchemaTest(unittest.TestCase):
    def test_regression_store_hash_is_nix_base32(self):
        # HS/Java alphabets exclude e,o,t,u; Python [0-9a-z] accepted them.
        for ch in "eotu":
            self.assertIsNone(CC._STORE_DIR_RE.fullmatch(
                ch * 32 + "-ghc-jvm-pixel-c-companions"), ch)
        self.assertIsNotNone(CC._STORE_DIR_RE.fullmatch(
            "0123456789abcdfghijklmnpqrsvwxyz"[:32] + "-ghc-jvm-pixel-c-companions"))
    def test_positive_canonical_manifest_and_max_symbol_binding(self):
        libs = CC.parse_index(_manifest([_lib()]))
        self.assertEqual(CC.validate_binding(
            "%s:%s:%s" % (SHA, "s" * 255, ",".join(["uint32"] * 10) + "->uint32"))[1], "s" * 255)
        self.assertEqual(len(libs), 1)
    def test_negative_bounds_uniqueness_and_plain_names(self):
        many = [_lib(sha256="%064x" % i, image="lib%d.dylib" % i,
                     sources={"x%d.c" % i: SHA}) for i in range(129)]
        cases = [
            many,                                                    # >128 libraries
            [_lib(sources={"x.c": SHA, **{"h%d.h" % i: SHA for i in range(64)}})],  # 65 sources
            [_lib(), _lib(sources={"y.c": SHA})],                    # duplicate sha256+image
            [_lib(sha256=SHA2), _lib()],                             # duplicate image
            [_lib(sha256=SHA2, image="liby.dylib"), _lib()],         # duplicate .c name
            [_lib(symbols={"s" * 256: "int32->void"})],              # symbol >255
            [_lib(sources={"_x.c": SHA})],                           # underscore-first
            [_lib(sources={"a" * 254 + ".c": SHA})],                 # name 256 chars
            [_lib(image="_libx.dylib")],                             # underscore-first image
        ]
        for i, libs in enumerate(cases):
            self.assertTrue(_refused(libs), i)
PROBE = r'''
package ghcjvm.rts;
public final class W306Probe {
  static String manifest(String src) {
    String sha = "a".repeat(64);
    return "{\"libraries\":[{\"image\":\"libx.dylib\",\"sha256\":\"" + sha
      + "\",\"sources\":{\"" + src + "\":\"" + sha
      + "\"},\"symbols\":{\"f\":\"int32->void\"}}],\"version\":1}";
  }
  public static void main(String[] a) {
    String sha = "a".repeat(64);
    for (String src : new String[] {"x.c", "-x.c", "_x.c", "x y.c", "a".repeat(254) + ".c"}) {
      try {
        CheckedCompanion.parseManifest(manifest(src).getBytes(java.nio.charset.StandardCharsets.US_ASCII), sha, "f", "int32->void");
        System.out.println("ACCEPT " + src);
      } catch (IllegalStateException e) {
        System.out.println("REFUSE " + src);
      }
    }
    System.out.println("LEAF " + StaticCLeafVerifier.isVerifiedErrnoFreeLeaf(java.nio.file.Path.of(a[0]), "leaf"));
  }
}
'''
def _env():
    return {k: v for k, v in os.environ.items()
            if not k.startswith("GHC_JVM_") and k != "GHCRTS"}
class JavaLegTest(unittest.TestCase):
    def _probe_out(self, td):
        rts = ROOT / ".build" / "jvm" / "rts"
        if not rts.is_dir():
            self.skipTest("rts classes unavailable (run make rts-build-fast)")
        src = Path(td) / "W306Probe.java"; src.write_text(PROBE)
        classes = cached_javac([src], classpath=[rts])
        return classes, rts
    def test_positive_and_negative_java_plain_names(self):
        with tempfile.TemporaryDirectory() as td:
            classes, rts = self._probe_out(td)
            p = subprocess.run(["java", "-cp", "%s:%s" % (rts, classes),
                                "ghcjvm.rts.W306Probe", "/nonexistent.w306"],
                               capture_output=True, text=True, timeout=120, env=_env())
            self.assertEqual(p.returncode, 0, p.stderr)
            lines = p.stdout.splitlines()
            self.assertIn("ACCEPT x.c", lines)
            for bad in ("-x.c", "_x.c", "x y.c", "a" * 254 + ".c"):
                self.assertIn("REFUSE " + bad, lines, lines)
    def test_regression_leaf_cache_revalidates_rebuilt_binary(self):
        cc = shutil.which("cc")
        if not cc:
            self.skipTest("cc unavailable")
        with tempfile.TemporaryDirectory() as td:
            root = Path(td); classes, rts = self._probe_out(td)
            lib = root / "libx.dylib"
            def build(body):
                (root / "leaf.c").write_text(body)
                cmd = [cc, "-shared", "-O2", "-o", str(lib), str(root / "leaf.c")]
                if sys.platform == "darwin":
                    cmd.insert(len(cmd) - 1, "-Wl,-undefined,dynamic_lookup")
                r = subprocess.run(cmd, capture_output=True, text=True, timeout=120)
                self.assertEqual(r.returncode, 0, r.stderr)
                st = lib.stat(); os.utime(lib, ns=(st.st_atime_ns, st.st_mtime_ns + 2_000_000_000))
            def verdict():
                p = subprocess.run(["java", "-cp", "%s:%s" % (rts, classes),
                                    "ghcjvm.rts.W306Probe", str(lib)],
                                   capture_output=True, text=True, timeout=120, env=_env())
                self.assertEqual(p.returncode, 0, p.stderr)
                return [l for l in p.stdout.splitlines() if l.startswith("LEAF")][0]
            build("int leaf(int x) { return x + 1; }\n")
            self.assertEqual(verdict(), "LEAF true")
            build("extern int other(void);\nint leaf(void) { return other(); }\n")
            self.assertEqual(verdict(), "LEAF false")
if __name__ == "__main__":
    unittest.main()
