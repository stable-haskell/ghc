#!/usr/bin/env python3
"""Check ownership, identity and bounds at the pinned C manifest gate."""
import hashlib, json, os, stat, sys, tempfile, types, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import checked_c_companion as cc  # noqa: E402
H23034_C = "cb95a961590fdd4033946c240832541ea5671e345d7148101124ae98c7f8c953"
H23034_H = "c6307a84a7602b3aded17f12b81e03e91b45067b8031222d656f7b17b843657c"
H22012_C = "728c7c70faf90bb594b116d7a072354259d5b66df678dac880080a197768d637"
SIG23034, SIG22012 = "int64,int32,int16,int8->void", "void->void"
REAL_PINNED = os.environ.get("GHC_JVM_TEST_C_INDEX", "")
def sha(data: bytes) -> str: return hashlib.sha256(data).hexdigest()
def librow(sources, image, symbols):
    return {"sources": sources, "image": image, "sha256": "0" * 64, "symbols": symbols}
def manifest(rows) -> bytes:
    return json.dumps({"version": 1, "libraries": rows}, sort_keys=True, separators=(",", ":")).encode()
def real_rows():
    return [librow({"T23034_c.c": H23034_C, "T23034.h": H23034_H}, "T23034_c.dylib", {"t_printf": SIG23034}),
            librow({"T22012_c.c": H22012_C}, "T22012_c.dylib", {"test": SIG22012})]
def fakeinfo(mode, uid=0): return types.SimpleNamespace(st_mode=mode, st_uid=uid)
class CIndex229Test(unittest.TestCase):
    def test_regression_nonroot_readonly_entries_refused(self):
        # Failed before cindex229: read-only, non-symlink, regular passed
        # the old load_index stat checks although the owner was not root.
        with self.assertRaises(cc.CheckedCError): cc._check_store_entry(fakeinfo(stat.S_IFREG | 0o444, 501), False, "manifest")
        with self.assertRaises(cc.CheckedCError): cc._check_store_entry(fakeinfo(stat.S_IFDIR | 0o555, 501), True, "store directory")
        with tempfile.TemporaryDirectory() as td:
            m = Path(td) / "manifest.json"; m.write_bytes(manifest(real_rows())); m.chmod(0o444)
            with self.assertRaises(cc.CheckedCError): cc._read_pinned_manifest(Path(td))
    def test_positive_root_owned_predicate_and_staged_symlink(self):
        cc._check_store_entry(fakeinfo(stat.S_IFREG | 0o444, 0), False, "manifest")
        cc._check_store_entry(fakeinfo(stat.S_IFDIR | 0o555, 0), True, "store directory")
        img = sha(b"image"); row = librow({"T22012_c.c": sha(b"c12")}, "T22012_c.dylib", {"test": SIG22012}); row["sha256"] = img
        parsed = cc.parse_index(manifest([row]))
        with tempfile.TemporaryDirectory() as td:
            (Path(td) / "payload").write_bytes(b"c12"); (Path(td) / "T22012_c.c").symlink_to(Path(td) / "payload")
            cwd = os.getcwd()
            try:
                os.chdir(td)  # staged symlink preserved; no image file exists or is opened
                self.assertEqual(cc.binding_for_libraries(parsed, "T22012_c.c"), f"{img}:test:void->void")
            finally: os.chdir(cwd)
    @unittest.skipUnless(REAL_PINNED, "requires real pinned manifest")
    def test_positive_real_pinned_manifest_loads(self):
        loaded = cc.load_index(REAL_PINNED)
        # Original two fixtures must remain with exact signatures; the
        # pinned index may legitimately grow (e.g. integer-returning
        # companions), so membership, not exact count, is asserted.
        self.assertIn({"t_printf": SIG23034}, [r["symbols"] for r in loaded])
        self.assertIn({"test": SIG22012}, [r["symbols"] for r in loaded])
        self.assertEqual(cc._read_pinned_manifest(Path(REAL_PINNED).parent), Path(REAL_PINNED).read_bytes())
    def test_negative_store_entry_matrix_and_temp_trees_refused(self):
        bad = [(stat.S_IFREG | 0o644, 0, False), (stat.S_IFLNK | 0o444, 0, False), (stat.S_IFIFO | 0o444, 0, False),
               (stat.S_IFDIR | 0o555, 0, False), (stat.S_IFREG | 0o444, 0, True), (stat.S_IFDIR | 0o775, 0, True)]
        for mode, uid, isdir in bad:
            with self.subTest(mode=oct(mode), uid=uid, dir=isdir), self.assertRaises(cc.CheckedCError):
                cc._check_store_entry(fakeinfo(mode, uid), isdir, "manifest")
        def make(kind, td):
            m = Path(td) / "manifest.json"
            if kind == "symlink": (Path(td) / "target.json").write_bytes(manifest(real_rows())); m.symlink_to(Path(td) / "target.json")
            elif kind == "dir": m.mkdir()
            elif kind == "fifo": os.mkfifo(m)
            elif kind == "writable": m.write_bytes(manifest(real_rows())); m.chmod(0o644)
            elif kind == "oversize":
                with open(m, "wb") as fh: fh.truncate(cc.MAX_INDEX_BYTES + 1)
        for kind in ("symlink", "dir", "fifo", "writable", "oversize"):
            with tempfile.TemporaryDirectory() as td, self.subTest(kind=kind), self.assertRaises(cc.CheckedCError):
                make(kind, td); cc._read_pinned_manifest(Path(td))
        with self.assertRaises(cc.CheckedCError):  # pinned-form but absent/untrusted: refuses, no /nix write
            cc.load_index("/nix/store/" + "a" * 32 + "-ghc-jvm-pixel-c-companions/manifest.json")
