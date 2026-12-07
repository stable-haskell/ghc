# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for PureCompilerDaemon cold-start socket wait (w180).

Defect: ``connectOrSpawnDaemon`` polled ``waitForDaemonSocket`` for only 1200
25 ms steps (30s), causing cold daemon preloads of ``boot-links-stored.jar``
(~50s under contended multi-worker host load) to fail with
``timed out waiting for compiler daemon socket``; ``waitForDaemonSocket``
matched only ``0`` instead of ``<= 0``.

Fix: raise ``daemonSocketWaitAttempts`` to 7200 (180s) and fail closed on
``attemptsLeft <= 0`` (See Note [Cold-start boot preload socket wait] in
``native-hs/codegen/PureCompilerDaemon.hs``).
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DAEMON_HS = ROOT / "native-hs" / "codegen" / "PureCompilerDaemon.hs"
PINNED_GHC = os.environ.get(
    "PINNED_GHC",
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc",
)

HARNESS_HS = r"""{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import qualified Control.Concurrent as C
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..))
import PureCompilerDaemon (daemonSocketWaitAttempts, waitForDaemonSocket)
import System.Environment (getArgs)
import System.Exit (exitFailure)

foreign import ccall unsafe "ghcd_unix_listen"
  c_listen :: CString -> CInt -> IO CInt

foreign import ccall unsafe "ghcd_close_fd"
  c_close :: CInt -> IO ()

main :: IO ()
main = do
  [mode, sockPath] <- getArgs
  case mode of
    "regression" -> do
      if daemonSocketWaitAttempts >= 7200
        then putStrLn ("REG_OK:" ++ show daemonSocketWaitAttempts)
        else exitFailure
    "positive_ready" -> do
      lfd <- withCString sockPath (\cs -> c_listen cs 4)
      if lfd < 0 then exitFailure else pure ()
      res <- waitForDaemonSocket sockPath 4
      c_close lfd
      case res of
        Right fd -> do
          c_close fd
          putStrLn "POS_READY_OK"
        Left err -> putStrLn err >> exitFailure
    "positive_async" -> do
      _ <- C.forkIO $ do
        C.threadDelay 60000
        lfd <- withCString sockPath (\cs -> c_listen cs 4)
        C.threadDelay 300000
        if lfd >= 0 then c_close lfd else pure ()
      res <- waitForDaemonSocket sockPath 40
      case res of
        Right fd -> do
          c_close fd
          putStrLn "POS_ASYNC_OK"
        Left err -> putStrLn err >> exitFailure
    "negative_zero" -> do
      res <- waitForDaemonSocket sockPath 0
      case res of
        Left msg -> putStrLn ("NEG_ZERO:" ++ msg)
        Right _ -> exitFailure
    "negative_neg" -> do
      res <- waitForDaemonSocket sockPath (-3)
      case res of
        Left msg -> putStrLn ("NEG_NEG:" ++ msg)
        Right _ -> exitFailure
    _ -> exitFailure
"""


class PureCompilerDaemonWaitTriad(unittest.TestCase):
    """+ / - / regression triad for cold-start daemon socket wait budget."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory(prefix="w180-daemon-wait-")
        cls.work = Path(cls._tmp.name)
        cls.exe = cls.work / "daemon_wait_probe"
        main_hs = cls.work / "Main.hs"
        main_hs.write_text(HARNESS_HS, encoding="utf-8")
        prebuilt_obj = ROOT / ".build" / "native-cli" / "classfilewritercheck-obj"
        obj_dir = cls.work / "obj"
        if (prebuilt_obj / "PureCompilerDaemon.o").is_file():
            subprocess.run(["/bin/cp", "-Rc", str(prebuilt_obj), str(obj_dir)], check=True)
        else:
            obj_dir.mkdir(parents=True, exist_ok=True)
        cmd = [
            PINNED_GHC,
            "--make",
            "-Wall",
            "-Werror",
            "-Wcompat",
            "-Wincomplete-patterns",
            "-Wincomplete-uni-patterns",
            "-Wincomplete-record-updates",
            "-Widentities",
            "-Wredundant-constraints",
            "-threaded",
            "-rtsopts",
            "-hide-all-packages",
            "-package", "base",
            "-package", "bytestring",
            "-package", "containers",
            "-package", "directory",
            "-package", "filepath",
            "-package", "process",
            "-package", "unix",
            f"-i{ROOT / 'native-hs' / 'codegen'}",
            f"-i{ROOT / 'native-hs' / 'driver'}",
            f"-i{ROOT / 'native-hs' / 'mstg'}",
            f"-i{ROOT / 'native-hs' / 'plan'}",
            f"-i{ROOT / 'native-hs' / 'jstg'}",
            "-j4",
            str(ROOT / "native-hs" / "codegen" / "ghcd_posix_ipc.c"),
            str(main_hs),
            "-outputdir",
            str(obj_dir),
            "-o",
            str(cls.exe),
        ]
        res = subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True, timeout=600)
        if res.returncode != 0:
            raise AssertionError(
                f"Failed to compile PureCompilerDaemon probe:\nSTDOUT:\n{res.stdout}\nSTDERR:\n{res.stderr}"
            )

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _run(self, mode: str, sock: Path) -> str:
        res = subprocess.run(
            [str(self.exe), mode, str(sock)],
            cwd=str(self.work),
            capture_output=True,
            text=True,
            timeout=30,
        )
        self.assertEqual(res.returncode, 0, msg=f"{mode} failed: {res.stdout}\n{res.stderr}")
        return res.stdout.strip()

    def test_regression_wait_budget_and_note(self) -> None:
        src = DAEMON_HS.read_text(encoding="utf-8")
        self.assertIn("Note [Cold-start boot preload socket wait]", src)
        out = self._run("regression", self.work / "unused.sock")
        self.assertTrue(out.startswith("REG_OK:"), out)

    def test_positive_ready_and_async_bind(self) -> None:
        with tempfile.TemporaryDirectory(prefix="sock-pos-") as td:
            out1 = self._run("positive_ready", Path(td) / "ready.sock")
            self.assertEqual(out1, "POS_READY_OK")
            out2 = self._run("positive_async", Path(td) / "async.sock")
            self.assertEqual(out2, "POS_ASYNC_OK")

    def test_negative_nonpositive_attempts_fail_closed(self) -> None:
        missing = self.work / "never-bound.sock"
        out0 = self._run("negative_zero", missing)
        self.assertIn("timed out waiting for compiler daemon socket", out0)
        outn = self._run("negative_neg", missing)
        self.assertIn("timed out waiting for compiler daemon socket", outn)


if __name__ == "__main__":
    unittest.main()
