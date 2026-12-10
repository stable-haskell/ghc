#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w271-s6d: mstg-wasmgc resumable --from-mstg / .bmstg triad.

Regression: --from-mstg (every spelling) and a bare "-" stdin operand
were refused as "unknown flag" by WasmGcDriverMain before this slice.
Positive: the first canonical WasmGcPrograms module, frozen by the
real MstgCodec (producer), emits byte-identical .wasm via positional
.bmstg/.mstg, --from-mstg=, --from-mstg <path>, --from-mstg - (binary
and text streams), bare --from-mstg, "-" and implicit stdin; a second
run and an -o file match the stdout bytes exactly (deterministic).
Negative: truncated/trailing/bad-magic/bad-version/empty/text-as-
.bmstg inputs and flag abuse (empty =, duplicate source, positional
conflict, missing file) fail closed with empty stdout and no output
file. No Java is compiled here (pure Haskell emitter): n/a.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "native-hs/wasmgc/WasmGcDriverMain.hs"
BASE = ROOT / ".build/w271-s6d"
BIN, OBJ, PBIN, POBJ = (BASE / "bin/mstg-wasmgc", BASE / "obj",
                        BASE / "bin/producer", BASE / "producer-obj")
PRODUCER = ('module Main where\nimport qualified Data.ByteString as BS\n'
            'import MstgCodec (freezeBinary, freezeText)\n'
            'import WasmGcPrograms (canonicalPrograms, wpModule)\n'
            'import System.Environment (getArgs)\n'
            'main :: IO ()\nmain = do\n  [binp, txp] <- getArgs\n'
            '  case canonicalPrograms of\n'
            '    (p:_) -> do BS.writeFile binp (freezeBinary (wpModule p))\n'
            '                BS.writeFile txp (freezeText (wpModule p))\n'
            '    [] -> error "no canonical programs"\n')
INCS = [f"-i{ROOT/'native-hs'/d}" for d in ("wasmgc", "mstg", "jstg")]
PKGS = ["-package", "base", "-package", "bytestring", "-package",
        "containers", "-package", "directory", "-package", "filepath"]
WARN = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
        "-Wincomplete-record-updates"]


def run(cmd, data=None, timeout=600):
    return subprocess.run(cmd, input=data, capture_output=True,
                          timeout=timeout, cwd=str(ROOT))


def build(ghc, src, outdir, out, extra):
    if out.is_file() and out.stat().st_mtime >= max(
            src.stat().st_mtime, DRIVER.stat().st_mtime):
        return
    outdir.mkdir(parents=True, exist_ok=True)
    out.parent.mkdir(parents=True, exist_ok=True)
    r = run([ghc, "--make", "-O1", *WARN, "-threaded", "-rtsopts",
             "-hide-all-packages", *PKGS, *INCS, *extra, "-main-is",
             "Main", str(src), "-outputdir", str(outdir), "-o", str(out)],
            timeout=1500)
    assert r.returncode == 0, r.stderr.decode(errors="ignore")[-3000:]


class WasmGcFromMstgTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = shutil.which("ghc")
        assert ghc, "ghc not found (use the pinned fast PATH)"
        cls.tmp = Path(tempfile.mkdtemp(prefix="w271-s6d-"))
        (cls.tmp / "Producer.hs").write_text(PRODUCER, encoding="utf-8")
        build(ghc, DRIVER, OBJ, BIN, [])
        build(ghc, cls.tmp / "Producer.hs", POBJ, PBIN, [])
        cls.bm, cls.tx = cls.tmp / "fib.bmstg", cls.tmp / "fib.mstg"
        r = run([str(PBIN), str(cls.bm), str(cls.tx)], timeout=120)
        assert r.returncode == 0, r.stderr[-500:]
        cls.bm_bytes, cls.tx_bytes = cls.bm.read_bytes(), cls.tx.read_bytes()
        assert cls.bm_bytes[:5] == b"BMSTG"

    def emit(self, args, data=None):
        return run([str(BIN), *args], data=data, timeout=120)

    def test_regression_from_mstg_accepted(self):
        self.assertIn("--from-mstg", DRIVER.read_text(encoding="utf-8"))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_positive_all_forms_byte_identical_deterministic(self):
        bm, tx = str(self.bm), str(self.tx)
        forms = [([bm], None), ([tx], None), ([f"--from-mstg={bm}"], None),
                 (["--from-mstg", bm], None), ([f"--from-mstg={tx}"], None),
                 (["--from-mstg", "-"], self.bm_bytes),
                 (["--from-mstg", "-"], self.tx_bytes),
                 (["--from-mstg"], self.bm_bytes), (["-"], self.bm_bytes),
                 ([], self.tx_bytes)]
        outs = []
        for args, data in forms:
            r = self.emit(args, data)
            self.assertEqual(r.returncode, 0, (args, r.stderr[-400:]))
            self.assertEqual(r.stdout[:4], b"\x00asm", args)
            outs.append(r.stdout)
        self.assertEqual(len(set(outs)), 1, "forms disagree")
        again = self.emit([f"--from-mstg={bm}"])
        self.assertEqual(again.stdout, outs[0], "nondeterministic")
        outp = self.tmp / "bare.wasm"
        r = self.emit(["--from-mstg", "-o", str(outp)], self.bm_bytes)
        self.assertEqual(r.returncode, 0, r.stderr[-400:])
        self.assertEqual(outp.read_bytes(), outs[0])

    def test_negative_corrupt_bmstg_fail_closed(self):
        b = self.bm_bytes
        bad = {"trunc": b[:len(b) // 2], "trail": b + b"\x00",
               "badmagic": b"XMSTG" + b[5:], "badver": b[:5] + b"\x09" + b[6:],
               "empty": b"", "text": self.tx_bytes}
        for name, data in bad.items():
            p, outp = self.tmp / f"bad-{name}.bmstg", self.tmp / "bad.wasm"
            p.write_bytes(data)
            r = self.emit([str(p), "-o", str(outp)])
            self.assertNotEqual(r.returncode, 0, name)
            self.assertEqual(r.stdout, b"", name)
            self.assertFalse(outp.exists(), name)
        for name in ("trunc", "trail", "badver"):
            r = self.emit(["--from-mstg", "-"], bad[name])
            self.assertNotEqual(r.returncode, 0, name)
            self.assertEqual(r.stdout, b"", name)

    def test_negative_flag_abuse_fail_closed(self):
        bm = str(self.bm)
        cases = [["--from-mstg="], [f"--from-mstg={bm}", f"--from-mstg={bm}"],
                 ["--from-mstg", bm, "--from-mstg", "-"],
                 [f"--from-mstg={bm}", str(self.tx)],
                 [str(self.tx), f"--from-mstg={bm}"], ["--bogus"],
                 ["--from-mstg=/nonexistent-w271s6d.bmstg"]]
        for args in cases:
            r = self.emit(args, self.bm_bytes)
            self.assertNotEqual(r.returncode, 0, args)
            self.assertEqual(r.stdout, b"", args)


if __name__ == "__main__":
    unittest.main()
