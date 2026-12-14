#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Exercise pinned GHC's handling of source bytes through the installed compiler.

Keep Unicode binders intact across an ill-encoded comment, refuse invalid
tokens and damaged binary input, and distinguish raw bytes in the warm cache.
"""
from __future__ import annotations
import hashlib
import os
import select
import subprocess
import time
import unittest

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

# Pinned haddockC011 comment bytes, with a runnable Main header.
F6_COMMENT = (
    b"module Main where\n"
    b"-- aslkdjasldkjasldkaj\n"
    b"-- | awlkdajsads\n"
    b"---asdas\xf6dlklas\n"
    b"--------------- qww\n"
    b'main = putStr "bytes295-f6"\n'
)
UTF_COMMENT = (
    b"module Main where\n"
    b"-- two-byte \xc3\xb6 four-byte \xf0\x9f\x98\x80\n"
    b'main = putStr "bytes295-utf"\n'
)
BAD_TOKEN = b"module Main where\nmain = \xf6\n"
REFUSAL = b"invalid UTF-8 continuation in .bmstg"
MOD, BIND = "Mix", "m\u00f6d"  # 0xF6 before the header; 0xF0 lead at EOF
MOD_HS = (
    b"-- unrelated \xf6\n" + f"module {MOD} where\n".encode()
    + f'{BIND} = "bytes295-mod"\n'.encode() + b"-- eof\xf0"
)
MAIN_HS = f"module Main where\nimport {MOD}\nmain = putStr {BIND}\n".encode()
WARM = (
    "{-# LANGUAGE MagicHash #-}\nmodule WarmSafe where\n"
    "import GHC.Exts (Int(I#))\n{-# NOINLINE entry #-}\n"
    "entry :: Int\nentry = I# 1#\n-- o"
)


class CommentBytes(InstalledCompilerFixture):
    def compile_hs(self, name, filename, body, ok=True):
        land = self.workdir(name)
        (land / "Hello.hs").unlink()
        (land / filename).write_bytes(body)
        args = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar",
                str(self.libexec / "boot.jar"), "--entry", "main",
                "-hidir", "hi", filename, "-o", "app.jar"]
        return land, self.compile(self.ghc, args, "app.jar", land, ok=ok)

    def test_regression_comment_byte_reaches_ghc(self):
        land, res = self.compile_hs("f6", "Stem.hs", F6_COMMENT)
        self.assertNotIn(REFUSAL, res.stderr)
        self.assertIn(b"\xf6", (land / "Stem.hs").read_bytes())
        self.assertIn(b"module: Main\n", (land / "hi" / "Main.hi").read_bytes())
        self.assertFalse((land / "hi" / "Stem.hi").exists())
        ran = self.run_jar(land / "app.jar")
        self.assertEqual((ran.returncode, ran.stdout), (0, b"bytes295-f6"), ran.stderr[-800:])

    def test_regression_unicode_binder_with_bad_comment(self):
        land = self.workdir("uni")
        (land / "Hello.hs").unlink()
        (land / f"{MOD}.hs").write_bytes(MOD_HS)
        (land / "Main.hs").write_bytes(MAIN_HS)
        args = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar",
                str(self.libexec / "boot.jar"), "--entry", "main", "-hidir", "hi",
                "Main.hs", f"{MOD}.hs", "-o", "app.jar"]
        res = self.compile(self.ghc, args, "app.jar", land)
        self.assertNotIn(REFUSAL, res.stderr)
        raw = (land / f"{MOD}.hs").read_bytes()
        self.assertEqual((raw.count(b"\xf6"), raw[-1:]), (1, b"\xf0"))
        hi_path = land / "hi" / f"{MOD}.hi"
        self.assertTrue(hi_path.is_file(), [p.name for p in (land / "hi").iterdir()])
        self.assert_interface(land, hi_path)
        ran = self.run_jar(land / "app.jar")
        self.assertEqual((ran.returncode, ran.stdout), (0, b"bytes295-mod"), ran.stderr[-800:])

    def assert_interface(self, land, hi_path):
        data = hi_path.read_bytes()
        header, separator, digest = data.rpartition(b"abi-hash: ")
        self.assertEqual(separator, b"abi-hash: ")
        self.assertIn(f"binders: {BIND}\n".encode(), header)
        self.assertEqual(digest, hashlib.sha256(header).hexdigest().encode() + b"\n")

        def show(raw):
            check = land / "check.hi"
            check.write_bytes(raw)
            return subprocess.run([str(self.ghc), "--show-iface", str(check)],
                                  cwd=land, timeout=60, capture_output=True, env=self.child)

        shown = show(data)
        self.assertEqual((shown.returncode, shown.stdout, shown.stderr), (0, data, b""))
        for bad in (data.replace(BIND.encode(), b"m\xf6d"),
                    data.replace(BIND.encode(), b"mad")):
            refused = show(bad)
            self.assertNotEqual(refused.returncode, 0)
            self.assertEqual(refused.stdout, b"")
            self.assertIn(b"--show-iface", refused.stderr)

    def test_regression_show_iface_unicode_roundtrip(self):
        # Reproduce the independent failure with fully valid UTF-8.
        land = self.workdir("roundtrip")
        (land / f"{MOD}.hs").write_bytes(f'module {MOD} where\n{BIND} = "bytes295-mod"\n'.encode())
        (land / "Main.hs").write_bytes(MAIN_HS)
        self.compile(self.ghc, ["--make", "--target=jvm", "--rts-abi=production",
                                "--boot-jar", str(self.libexec / "boot.jar"),
                                "--entry", "main", "-hidir", "hi", "Main.hs",
                                f"{MOD}.hs", "-o", "app.jar"], "app.jar", land)
        self.assert_interface(land, land / "hi" / f"{MOD}.hi")

    def test_positive_strict_utf8_comment(self):
        land, res = self.compile_hs("utf", "Stem.hs", UTF_COMMENT)
        self.assertNotIn(REFUSAL, res.stderr)
        self.assertIn(b"\xc3\xb6", (land / "Stem.hs").read_bytes())
        self.assertIn(b"\xf0\x9f\x98\x80", (land / "Stem.hs").read_bytes())
        self.assertIn(b"module: Main\n", (land / "hi" / "Main.hi").read_bytes())
        ran = self.run_jar(land / "app.jar")
        self.assertEqual((ran.returncode, ran.stdout), (0, b"bytes295-utf"), ran.stderr[-800:])

    def test_negative_token_and_corrupt_bmstg(self):
        _land, res = self.compile_hs("tok", "Stem.hs", BAD_TOKEN, ok=False)
        self.assertIn(b"lexical error (UTF-8 decoding error)", res.stderr)
        self.assertNotIn(REFUSAL, res.stderr)
        land = self.workdir("bmstg")
        (land / "bad.bmstg").write_bytes(b"not-a-bmstg-stream")
        bad = self.compile(
            self.ghc, ["--from-bmstg=bad.bmstg", "--to-target=jvm"],
            "nope.jar", land, ok=False)
        self.assertIn(b"bmstg pipe: --from-bmstg requires a BMSTG stream", bad.stderr)
        self.assertNotIn(b"bytes295", bad.stdout)

    def test_warm_raw_byte_is_not_utf8_cache_key(self):
        land = self.workdir("warm")
        src = land / "WarmSafe.hs"
        src.write_bytes(WARM.encode() + b"\xc3\xb6\n")
        err = open(land / "daemon.stderr", "wb")
        proc = subprocess.Popen(
            [str(self.ghc), "--daemon"], cwd=land, env=self.child,
            stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=err)
        self.addCleanup(err.close)
        self.addCleanup(self._stop, proc)

        def ask(line, want, timeout=600):
            proc.stdin.write((line + "\n").encode())
            proc.stdin.flush()
            buf, fd = getattr(proc, "_buf", b""), proc.stdout.fileno()
            deadline = time.monotonic() + timeout
            while buf.count(b"\n") < want:
                ready, _, _ = select.select([fd], [], [], max(0, deadline - time.monotonic()))
                self.assertTrue(ready, f"daemon silent after {line!r}; buf={buf!r}")
                chunk = os.read(fd, 4096)
                self.assertTrue(chunk, f"daemon EOF after {line!r}; buf={buf!r}")
                buf += chunk
                if buf.startswith(b"error:") and b"\n" in buf: break
            lines = buf.split(b"\n"); proc._buf = b"\n".join(lines[want:])
            return [ln.decode() for ln in lines[:want]]

        self.assertEqual(ask("compile WarmSafe.hs", 2), ["compiled: WarmSafe", "cached: -"])
        self.assertEqual(ask("compile WarmSafe.hs", 2), ["compiled: -", "cached: WarmSafe"])
        # Both invalid sequences decode to the same hint character.
        # Each edit must still invalidate the raw content key.
        for byte in (b"\xf6", b"\xf0"):
            src.write_bytes(WARM.encode() + byte + b"\n")
            self.assertEqual(ask("compile WarmSafe.hs", 2), ["compiled: WarmSafe", "cached: -"])
            self.assertEqual(ask("compile WarmSafe.hs", 2), ["compiled: -", "cached: WarmSafe"])

    @staticmethod
    def _stop(proc):
        proc.stdin.close()
        try: proc.wait(timeout=15)
        except subprocess.TimeoutExpired: proc.kill(); proc.wait(timeout=15)
        proc.stdout.close()

if __name__ == "__main__":
    unittest.main()
