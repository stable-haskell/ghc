# SPDX-License-Identifier: Apache-2.0
"""Goal 0032 & Goal 0034 Stage B: JSTG round-trip, UNIX pipe, path-traversal
refusal, and zero-Python native Haskell/C `ghcd` daemon tests (`INV-COMP-006`).
"""

from __future__ import annotations

from concurrent.futures import ThreadPoolExecutor
import json
import os
from pathlib import Path
import stat
import subprocess
import tempfile
import unittest


REPO_ROOT = Path(__file__).resolve().parents[2]
NATIVE_GHC = REPO_ROOT / ".build" / "native-cli" / "bin" / "jvm-unknown-java25-ghc"

FRESH_GREETING = (
    "module Main where\n"
    "main :: IO ()\n"
    'main = putStrLn "Hello JVM!"\n'
)


def _make_failing_shims(shim_dir: Path) -> Path:
    shim_dir.mkdir(parents=True, exist_ok=True)
    log_file = shim_dir / "invocations.log"
    log_file.write_text("", encoding="utf-8")
    for tool in ("python", "python3", "java", "javac", "jar"):
        shim = shim_dir / tool
        shim.write_text(
            "#!/bin/sh\n"
            f'echo "{tool}" >> "{log_file}"\n'
            f'echo "ghc-jvm-native: {tool} is unavailable" >&2\n'
            "exit 97\n",
            encoding="utf-8",
        )
        shim.chmod(shim.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return log_file


class JstgRoundTripAndNativeDaemonTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not NATIVE_GHC.is_file():
            raise unittest.SkipTest(f"native compiler binary not built at {NATIVE_GHC}")

    def _run_cli(
        self,
        args: list[str],
        cwd: Path,
        env: dict[str, str],
        stdin_bytes: bytes | None = None,
    ) -> subprocess.CompletedProcess[bytes]:
        return subprocess.run(
            [str(NATIVE_GHC), "--repo-root", str(REPO_ROOT), *args],
            cwd=str(cwd),
            env=env,
            input=stdin_bytes,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=120,
            check=False,
        )

    def test_jstg_file_pipe_ddump_and_traversal_refusal(self) -> None:
        with tempfile.TemporaryDirectory(prefix="ghc-jvm-jstg-rt-") as tmp:
            work = Path(tmp)
            shim_dir = work / "shims"
            log_file = _make_failing_shims(shim_dir)
            env = {"PATH": str(shim_dir)}

            src_hs = work / "Main.hs"
            src_hs.write_text(FRESH_GREETING, encoding="utf-8")

            direct_jar = work / "Direct.jar"
            res_direct = self._run_cli(["-o", str(direct_jar), str(src_hs)], work, env)
            self.assertEqual(res_direct.returncode, 0, res_direct.stderr.decode("utf-8", "replace"))
            direct_bytes = direct_jar.read_bytes()
            self.assertGreater(len(direct_bytes), 1_000_000)

            # 1. --jstg-out <dir> and .jstg.json / .jstg file round-trip
            jstg_dir = work / "jstg-out"
            res_emit = self._run_cli(["--jstg-out", str(jstg_dir), str(src_hs)], work, env)
            self.assertEqual(res_emit.returncode, 0, res_emit.stderr.decode("utf-8", "replace"))
            emitted_doc = jstg_dir / "Main.jstg.json"
            self.assertTrue(emitted_doc.is_file())
            self.assertFalse((work / "Main.jar").exists())

            from_file_jar = work / "FromFile.jar"
            res_file = self._run_cli(["-o", str(from_file_jar), str(emitted_doc)], work, env)
            self.assertEqual(res_file.returncode, 0, res_file.stderr.decode("utf-8", "replace"))
            self.assertEqual(from_file_jar.read_bytes(), direct_bytes)

            short_ext_doc = work / "Short.jstg"
            short_ext_doc.write_bytes(emitted_doc.read_bytes())
            res_short = self._run_cli([str(short_ext_doc)], work, env)
            self.assertEqual(res_short.returncode, 0, res_short.stderr.decode("utf-8", "replace"))
            self.assertEqual((work / "Short.jar").read_bytes(), direct_bytes)

            # 2. --jstg-out - and `-` stdin UNIX pipe round-trip
            res_pipe_out = self._run_cli(["--jstg-out", "-", str(src_hs)], work, env)
            self.assertEqual(res_pipe_out.returncode, 0, res_pipe_out.stderr.decode("utf-8", "replace"))
            self.assertTrue(res_pipe_out.stdout.endswith(b"\n"))

            from_pipe_jar = work / "FromPipe.jar"
            res_pipe_in = self._run_cli(
                ["-o", str(from_pipe_jar), "-"],
                work,
                env,
                stdin_bytes=res_pipe_out.stdout,
            )
            self.assertEqual(res_pipe_in.returncode, 0, res_pipe_in.stderr.decode("utf-8", "replace"))
            self.assertEqual(from_pipe_jar.read_bytes(), direct_bytes)

            # 3. -ddump-jstg writes <Module>.jstg.json alongside the output .jar
            dump_dir = work / "dump-out"
            dump_jar = dump_dir / "Dumped.jar"
            res_dump = self._run_cli(["-ddump-jstg", "-o", str(dump_jar), str(src_hs)], work, env)
            self.assertEqual(res_dump.returncode, 0, res_dump.stderr.decode("utf-8", "replace"))
            self.assertEqual(dump_jar.read_bytes(), direct_bytes)
            self.assertTrue((dump_dir / "Main.jstg.json").is_file())

            # 4. Path-traversal and absolute-path module names are refused
            doc_obj = json.loads(res_pipe_out.stdout.decode("utf-8"))
            doc_obj["module"]["name"] = "../Escaped"
            evil_traversal = json.dumps(doc_obj).encode("utf-8")
            res_evil1 = self._run_cli(
                ["-o", str(work / "Evil1.jar"), "-"],
                work,
                env,
                stdin_bytes=evil_traversal,
            )
            self.assertNotEqual(res_evil1.returncode, 0)
            self.assertIn("invalid module name", res_evil1.stderr.decode("utf-8", "replace"))
            self.assertFalse((work.parent / "Escaped.jstg.json").exists())

            doc_obj["module"]["name"] = "/tmp/AbsLeak"
            evil_abs = json.dumps(doc_obj).encode("utf-8")
            res_evil2 = self._run_cli(
                ["-o", str(work / "Evil2.jar"), "-"],
                work,
                env,
                stdin_bytes=evil_abs,
            )
            self.assertNotEqual(res_evil2.returncode, 0)
            self.assertIn("invalid module name", res_evil2.stderr.decode("utf-8", "replace"))
            self.assertFalse(Path("/tmp/AbsLeak.jstg.json").exists())

            self.assertEqual(log_file.read_text(encoding="utf-8"), "")

    def test_zero_python_native_ghcd_daemon_concurrent_and_warm_cache(self) -> None:
        with tempfile.TemporaryDirectory(prefix="ghc-jvm-ghcd-") as tmp:
            work = Path(tmp)
            shim_dir = work / "shims"
            log_file = _make_failing_shims(shim_dir)
            env = {"PATH": str(shim_dir)}
            sock_path = work / "ghcd.sock"

            src_hs = work / "Main.hs"
            src_hs.write_text(FRESH_GREETING, encoding="utf-8")

            baseline_jar = work / "Baseline.jar"
            res_base = self._run_cli(
                ["--no-daemon", "-o", str(baseline_jar), str(src_hs)],
                work,
                env,
            )
            self.assertEqual(res_base.returncode, 0, res_base.stderr.decode("utf-8", "replace"))
            baseline_bytes = baseline_jar.read_bytes()

            try:
                def compile_one(idx: int) -> tuple[int, bytes, str]:
                    out_jar = work / f"DaemonOut{idx}.jar"
                    proc = self._run_cli(
                        [
                            "--daemon",
                            "--socket",
                            str(sock_path),
                            "--daemon-cores",
                            "2",
                            "-j8",
                            "-o",
                            str(out_jar),
                            str(src_hs),
                        ],
                        work,
                        env,
                    )
                    data = out_jar.read_bytes() if out_jar.is_file() else b""
                    return proc.returncode, data, proc.stderr.decode("utf-8", "replace")

                with ThreadPoolExecutor(max_workers=6) as pool:
                    futures = [pool.submit(compile_one, i) for i in range(6)]
                    results = [f.result(timeout=120) for f in futures]

                for rc, jar_bytes, err_text in results:
                    self.assertEqual(rc, 0, err_text)
                    self.assertEqual(jar_bytes, baseline_bytes)

                res_status = self._run_cli(
                    ["--daemon-status", "--socket", str(sock_path)],
                    work,
                    env,
                )
                self.assertEqual(res_status.returncode, 0, res_status.stderr.decode("utf-8", "replace"))
                status = json.loads(res_status.stdout.decode("utf-8"))
                self.assertEqual(status["status"], "ok")
                self.assertEqual(status["max_jobs"], 2)
                self.assertGreaterEqual(status["peak_active_jobs"], 1)
                self.assertLessEqual(status["peak_active_jobs"], 2)
                self.assertGreaterEqual(status["completed_jobs"], 6)
                self.assertGreaterEqual(status["cache_hits"], 6)
                self.assertGreater(status["warm_boot_entries"], 200)

                # Piped stdin through the daemon
                res_pipe_emit = self._run_cli(
                    ["--daemon", "--socket", str(sock_path), "--jstg-out", "-", str(src_hs)],
                    work,
                    env,
                )
                self.assertEqual(res_pipe_emit.returncode, 0, res_pipe_emit.stderr.decode("utf-8", "replace"))
                pipe_jar = work / "DaemonPipe.jar"
                res_pipe_compile = self._run_cli(
                    ["--daemon", "--socket", str(sock_path), "-o", str(pipe_jar), "-"],
                    work,
                    env,
                    stdin_bytes=res_pipe_emit.stdout,
                )
                self.assertEqual(
                    res_pipe_compile.returncode,
                    0,
                    res_pipe_compile.stderr.decode("utf-8", "replace"),
                )
                self.assertEqual(pipe_jar.read_bytes(), baseline_bytes)
            finally:
                res_stop = self._run_cli(
                    ["--daemon-stop", "--socket", str(sock_path)],
                    work,
                    env,
                )
                self.assertEqual(res_stop.returncode, 0, res_stop.stderr.decode("utf-8", "replace"))

            self.assertEqual(log_file.read_text(encoding="utf-8"), "")


if __name__ == "__main__":
    unittest.main()
