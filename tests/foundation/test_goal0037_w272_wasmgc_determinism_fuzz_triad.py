#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w273-s6b: deterministic .wasm + corrupt-MSTG refusal triad.
Regression: WasmGcDriverMain refused -O0/-O1/-O2 (and -O,
--opt-mstg[=none|all]) as "unknown flag", breaking pipe chains that
carry a level on every stage; no test pinned byte-identical emission.
Positive (+): canonical WasmGcPrograms module (real MstgCodec freeze)
emits byte-identical .wasm at every accepted level spelling (off
group, on group, legacy --opt-mstg 0|6|all), 3 repeats each, stdin
and -o file, \\x00asm magic.
Negative (-): truncated/trailing/bad-magic/bad-version/bad-length/
bitflip/empty/garbage/text-as-.bmstg and trailing-garbage .mstg,
plus -O3/-O9/-Ox/--opt-mstg=bogus/--opt-mstg=, fail closed (empty
stdout, no output file). Pure Haskell emitter: no Java (n/a)."""
from __future__ import annotations
import hashlib, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; DRIVER = ROOT / "native-hs/wasmgc/WasmGcDriverMain.hs"
BASE = ROOT / ".build/w273-s6b"
BIN, OBJ, PBIN, POBJ = BASE / "bin/mstg-wasmgc", BASE / "obj", BASE / "bin/producer", BASE / "producer-obj"
PRODUCER = ('module Main where\nimport qualified Data.ByteString as BS\n'
            'import MstgCodec (freezeBinary, freezeText)\n'
            'import WasmGcPrograms (canonicalPrograms, wpModule)\n'
            'import System.Environment (getArgs)\nmain :: IO ()\nmain = do\n'
            '  [b, t] <- getArgs\n  case canonicalPrograms of\n'
            '    (p:_) -> BS.writeFile b (freezeBinary (wpModule p)) >> BS.writeFile t (freezeText (wpModule p))\n'
            '    [] -> error "no canonical programs"\n')
INCS = [f"-i{ROOT/'native-hs'/d}" for d in ("wasmgc", "mstg", "jstg")]
PKGS = [x for p in ("base", "bytestring", "containers", "directory", "filepath") for x in ("-package", p)]
WARN = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
def run(cmd, data=None, timeout=600):
    return subprocess.run(cmd, input=data, capture_output=True, timeout=timeout, cwd=str(ROOT))
def build(ghc, src, outdir, out, stamp):
    key = BASE / (stamp + ".sha256"); digest = hashlib.sha256(DRIVER.read_bytes() + src.read_bytes()).hexdigest()
    if out.is_file() and key.is_file() and key.read_text().strip() == digest: return
    outdir.mkdir(parents=True, exist_ok=True); out.parent.mkdir(parents=True, exist_ok=True)
    r = run([ghc, "--make", "-O1", *WARN, "-threaded", "-rtsopts", "-hide-all-packages", *PKGS, *INCS,
             "-main-is", "Main", str(src), "-outputdir", str(outdir), "-o", str(out)], timeout=1800)
    assert r.returncode == 0, r.stderr.decode(errors="ignore")[-3000:]
    key.write_text(digest + "\n", encoding="utf-8")
def sha(b): return hashlib.sha256(b).hexdigest()
class WasmGcDeterminismFuzzTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = shutil.which("ghc"); assert ghc, "ghc not found (pinned fast PATH)"
        cls.tmp = Path(tempfile.mkdtemp(prefix="w273-s6b-")); cls.addClassCleanup(shutil.rmtree, cls.tmp, True)
        (cls.tmp / "Producer.hs").write_text(PRODUCER, encoding="utf-8")
        build(ghc, DRIVER, OBJ, BIN, "driver"); build(ghc, cls.tmp / "Producer.hs", POBJ, PBIN, "producer")
        cls.bm, cls.tx = cls.tmp / "prog.bmstg", cls.tmp / "prog.mstg"
        r = run([str(PBIN), str(cls.bm), str(cls.tx)], timeout=120); assert r.returncode == 0, r.stderr[-500:]
        cls.bm_bytes, cls.tx_bytes = cls.bm.read_bytes(), cls.tx.read_bytes(); assert cls.bm_bytes[:5] == b"BMSTG"
    def emit(self, args, data=None): return run([str(BIN), *args], data=data, timeout=120)
    def test_regression_opt_level_flags_accepted(self):
        src = DRIVER.read_text(encoding="utf-8")
        for needle in ('"-O0"', '"-O1"', '"-O2"', "Note [W273 driver -O level spellings]"):
            self.assertIn(needle, src)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_byte_identical_across_levels_and_repeats(self):
        bm = str(self.bm)
        groups = {"off": [["-O0"], ["--opt-mstg=none"], ["--opt-mstg=0"], ["--opt-mstg", "0"], ["--opt-mstg", "0", "-O0"]],
                  "on": [[], ["-O"], ["-O1"], ["-O2"], ["--opt-mstg"], ["--opt-mstg=all"], ["--opt-mstg=6"],
                         ["--opt-mstg", "6"], ["--opt-mstg", "all"], ["-O0", "-O2"]]}
        hashes = {}
        for name, forms in groups.items():
            seen = set()
            for form in forms:
                for _ in range(3):
                    r = self.emit([*form, "--from-mstg", "-"], self.bm_bytes)
                    self.assertEqual(r.returncode, 0, (form, r.stderr[-400:])); self.assertEqual(r.stdout[:4], b"\x00asm", form)
                    seen.add(sha(r.stdout))
                r = self.emit([*form, bm]); self.assertEqual(r.returncode, 0, (form, r.stderr[-400:])); seen.add(sha(r.stdout))
            self.assertEqual(len(seen), 1, (name, seen)); hashes[name] = seen.pop()
        self.assertEqual(hashes["off"], hashes["on"], "levels disagree")
        outp = self.tmp / "level.wasm"; r = self.emit(["-O2", bm, "-o", str(outp)])
        self.assertEqual(r.returncode, 0, r.stderr[-400:]); self.assertEqual(sha(outp.read_bytes()), hashes["on"])
        r = self.emit(["-O1", str(self.tx)]); self.assertEqual(r.returncode, 0, r.stderr[-400:])
        self.assertEqual(sha(r.stdout), hashes["on"])
    def test_negative_corrupt_mstg_fail_closed(self):
        b = self.bm_bytes; flip = bytearray(b); flip[8] ^= 0xFF
        bad = {"trunc": b[:len(b)//2], "trail": b + b"\x00", "badmagic": b"XMSTG" + b[5:],
               "badver": b[:5] + b"\x09" + b[6:], "badlen": b[:7] + bytes([b[7] ^ 0x7F]) + b[8:],
               "bitflip": bytes(flip), "empty": b"", "garbage": b"not an mstg module at all", "textasbin": self.tx_bytes}
        for name, data in bad.items():
            for suffix in (".bmstg", ".mstg"):
                if name == "textasbin" and suffix == ".mstg": continue  # valid text there
                p, outp = self.tmp / f"bad-{name}{suffix}", self.tmp / f"bad-{name}.wasm"; p.write_bytes(data)
                r = self.emit([str(p), "-o", str(outp)])
                self.assertNotEqual(r.returncode, 0, (name, suffix)); self.assertEqual(r.stdout, b"", (name, suffix))
                self.assertFalse(outp.exists(), (name, suffix))
            if name == "textasbin": continue  # valid text stream; .bmstg-suffix leg above refuses it
            r = self.emit(["-O1", "--from-mstg", "-"], data)
            self.assertNotEqual(r.returncode, 0, name); self.assertEqual(r.stdout, b"", name)
        for name, data in {"trailtok": self.tx_bytes + b" junk", "trunctex": self.tx_bytes[:20]}.items():
            p = self.tmp / f"bad-{name}.mstg"; p.write_bytes(data); r = self.emit([str(p)])
            self.assertNotEqual(r.returncode, 0, name); self.assertEqual(r.stdout, b"", name)
    def test_negative_bad_opt_levels_fail_closed(self):
        bm = str(self.bm)
        for args in (["-O3", bm], ["-O9", bm], ["-Ox", bm], ["-O2x", bm],
                     ["--opt-mstg=bogus", bm], ["--opt-mstg=", bm], ["--opt-mstg=3", bm], ["-O3", "--from-mstg", "-"]):
            r = self.emit(args, self.bm_bytes); self.assertNotEqual(r.returncode, 0, args); self.assertEqual(r.stdout, b"", args)
if __name__ == "__main__":
    unittest.main()
