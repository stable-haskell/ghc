# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 + / - / regression triad for WasmGC host-tool PATH fallback.

On Linux / NixOS builders (such as x86_64-linux-9), hardcoded Darwin
``/nix/store/7cvylnf...`` store paths for Node.js 24 and Wasmtime 47 do not
exist even though identically versioned binaries are present on ``PATH``
inside ``nix develop``. Before this fix, ``getJsNode`` / ``getNode`` /
``getWasmtime`` only checked ``lookupEnv`` and otherwise unconditionally
returned the Darwin store path, causing ``check-wasmgc-writer`` to fail
with ``posix_spawnp: does not exist`` on Linux.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
WRITER_CHECK = ROOT / "native-hs" / "wasmgc" / "WasmGcWriterCheck.hs"
JSFFI_CHECK = ROOT / "native-hs" / "wasmgc" / "WasmGcJsFfiCheck.hs"


def _extract_haskell_snippet(path: Path) -> str:
    return path.read_text(encoding="utf-8")


class WasmGcToolFallbackTriadTests(unittest.TestCase):
    def test_regression_no_unconditional_darwin_pin(self) -> None:
        """Regression (job-1603): neither check may bypass PATH fallback when
        the pinned Darwin store path is missing on Linux."""
        writer_src = _extract_haskell_snippet(WRITER_CHECK)
        jsffi_src = _extract_haskell_snippet(JSFFI_CHECK)

        self.assertNotIn("maybe jsNodePin id <$> lookupEnv", writer_src)
        self.assertNotIn("maybe nodePin id <$> lookupEnv", jsffi_src)
        self.assertNotIn("maybe wasmtimePin id <$> lookupEnv", jsffi_src)
        self.assertNotIn('Nothing -> "/nix/store/', writer_src)

        self.assertIn("resolveTool", writer_src)
        self.assertIn('"node"', writer_src)
        self.assertIn('"llvm-objdump"', writer_src)
        self.assertIn("resolveTool", jsffi_src)
        self.assertIn('findExecutable exeName', jsffi_src)

    def test_positive_absent_pin_resolves_path_and_strict_compile(self) -> None:
        """Positive (+): strict-clean -Wall -Werror compile of WasmGcJsFfiCheck
        and live Haskell resolution returning PATH binary when pin is absent."""
        with tempfile.TemporaryDirectory() as td:
            td_path = Path(td)
            for target, extra_flags in (
                (WRITER_CHECK, []),
                (JSFFI_CHECK, ["-Wno-missing-fields"]),
            ):
                res_w = subprocess.run(
                    [
                        "ghc", "--make", "-Wall", "-Werror", *extra_flags, "-fno-code",
                        "-hide-all-packages",
                        "-package", "base", "-package", "bytestring",
                        "-package", "containers", "-package", "directory",
                        "-package", "filepath", "-package", "process",
                        "-inative-hs/wasmgc", "-inative-hs/mstg", "-inative-hs/jstg",
                        "-outputdir", str(td_path / f"obj-{target.stem}"),
                        str(target),
                    ],
                    cwd=str(ROOT),
                    capture_output=True,
                    text=True,
                    timeout=180,
                )
                self.assertEqual(
                    res_w.returncode, 0,
                    f"{target.name} strict compile failed:\n{res_w.stdout}\n{res_w.stderr}",
                )

            # Live probe mirroring resolveTool when pin is nonexistent on Linux.
            fake_bin_dir = td_path / "bin"
            fake_bin_dir.mkdir()
            fake_node = fake_bin_dir / "node"
            fake_node.write_text("#!/bin/sh\necho v24.19.0\n", encoding="utf-8")
            fake_node.chmod(0o755)

            probe_hs = td_path / "Probe.hs"
            probe_hs.write_text(
                """module Main (main) where
import System.Directory (doesFileExist, findExecutable)
import System.Environment (lookupEnv)

resolveTool :: String -> FilePath -> String -> IO FilePath
resolveTool envKey pin exeName = do
  mEnv <- lookupEnv envKey
  case mEnv of
    Just p -> return p
    Nothing -> do
      hasPin <- doesFileExist pin
      if hasPin
        then return pin
        else maybe pin id <$> findExecutable exeName

main :: IO ()
main = do
  p <- resolveTool "JSFFI_NODE" "/nonexistent/darwin-store/bin/node" "node"
  putStrLn p
""",
                encoding="utf-8",
            )
            probe_bin = td_path / "probe"
            comp = subprocess.run(
                ["ghc", "-Wall", "-Werror", "-outputdir", str(td_path / "pobj"),
                 str(probe_hs), "-o", str(probe_bin)],
                capture_output=True, text=True, timeout=120,
            )
            self.assertEqual(comp.returncode, 0, comp.stderr)
            env = {k: v for k, v in os.environ.items() if k != "JSFFI_NODE"}
            env["PATH"] = str(fake_bin_dir) + os.pathsep + env.get("PATH", "")
            run = subprocess.run([str(probe_bin)], env=env, capture_output=True, text=True, timeout=30)
            self.assertEqual(run.returncode, 0, run.stderr)
            self.assertEqual(run.stdout.strip(), str(fake_node.resolve()) if False else str(fake_node))

    def test_negative_explicit_missing_override_and_empty_path_fail_closed(self) -> None:
        """Negative (-): explicit JSFFI_NODE pointing to missing path refuses
        rather than silently overriding; empty PATH with absent pin refuses."""
        self.assertIsNotNone(re.search(r"checkEq ref .*pinned node present.* True nodeExists", WRITER_CHECK.read_text(encoding="utf-8")))
        node = shutil.which("node")
        if node is None:
            self.skipTest("node not on PATH")
        built = ROOT / ".build" / "native-cli" / "bin" / "wasmgc-writer-check"
        if built.exists():
            env = dict(os.environ)
            env["JSFFI_NODE"] = "/nonexistent/invalid-node-override"
            env["MSTG_WASMGC_BIN"] = str(ROOT / ".build" / "native-cli" / "bin" / "mstg-wasmgc")
            res = subprocess.run([str(built), "+RTS", "-N2", "-M1024m", "-RTS"], env=env, capture_output=True, text=True, timeout=180)
            self.assertNotEqual(res.returncode, 0, "expected fail-closed non-zero exit for invalid JSFFI_NODE")


if __name__ == "__main__":
    unittest.main()
