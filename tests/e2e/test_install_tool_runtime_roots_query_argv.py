# SPDX-License-Identifier: Apache-2.0
"""Regression for the explicit, offline local-store Nix query argv.

The fake Nix command records its exact argv and emits the store roots it was
asked to query. No real Nix, compiler, or Java process is run. Store-backed
tool paths come from the existing failure fixture so the Make recipe must
reach the query rather than refuse its seed paths first.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
REFERENCE_PATH = ROOT / "tests/e2e/test_install_tool_runtime_roots_failure.py"
_SPEC = importlib.util.spec_from_file_location(
    "install_tool_runtime_roots_failure_reference", REFERENCE_PATH)
if _SPEC is None or _SPEC.loader is None:
    raise RuntimeError(f"cannot load fixture helpers from {REFERENCE_PATH}")
_REFERENCE = importlib.util.module_from_spec(_SPEC)
_SPEC.loader.exec_module(_REFERENCE)

TAG = "[install-tool-runtime-roots-query-argv]"
SENTINEL_ROOTS = b"query-argv prior roots v1\n"
SENTINEL_SEEDS = b"query-argv prior seeds v1\n"
EXPECTED_NIX_PREFIX = [
    "--store", "local?read-only=true",
    "--extra-experimental-features", "nix-command read-only-local-store",
    "path-info", "--recursive", "--offline",
]


def _fake_nix_source(marker: Path, result: str, status: int) -> str:
    """Record exact argv, then return valid roots or a partial failure."""
    return f'''#!{sys.executable}
import json
import os
import sys
from pathlib import Path

Path({str(marker)!r}).write_text(json.dumps({{
    "argv": sys.argv[1:],
    "nix_config_present": "NIX_CONFIG" in os.environ,
    "nix_remote_present": "NIX_REMOTE" in os.environ,
}}), encoding="utf-8")
args = sys.argv[1:]
roots = sorted({{arg for arg in args if arg.startswith("/nix/store/")}})
if {result!r} == "success":
    print("\\n".join(roots))
else:
    print(roots[0] if roots else "/nix/store/00000000000000000000000000000000-partial")
raise SystemExit({status})
'''


class InstallToolRuntimeRootsQueryArgv(unittest.TestCase):
    def _fixture(self, tmp: str) -> tuple[str, list[str], Path, Path, Path, str]:
        tools_dir, sha_bin, jdk_home = _REFERENCE._ambient_fixture()
        grep_bin = _REFERENCE._resolve_store_executable("grep")
        prefix = Path(tmp) / "prefix"
        libexec = prefix / "libexec/ghc-jvm"
        libexec.mkdir(parents=True)
        (libexec / "jdk-home.txt").write_text(jdk_home + "\n", encoding="utf-8")
        (libexec / "sha256sum-path.txt").write_text(sha_bin + "\n", encoding="utf-8")
        (libexec / "frontend-tools-path.txt").write_text(
            tools_dir + "\n", encoding="utf-8")

        tool_paths = [sha_bin, str(Path(jdk_home) / "bin/java")]
        tool_paths.extend(
            str(path) for path in Path(tools_dir).iterdir()
            if path.is_file() and os.access(path, os.X_OK))
        seed_roots = sorted({
            "/nix/store/" + path.split("/nix/store/", 1)[1].split("/", 1)[0]
            for path in tool_paths
        })
        self.assertTrue(seed_roots)
        self.assertTrue(all(root.startswith("/nix/store/") for root in seed_roots))

        roots_record = libexec / "tool-runtime-read-roots.txt"
        seeds_record = libexec / "tool-runtime-read-seeds.txt"
        roots_record.write_bytes(SENTINEL_ROOTS)
        seeds_record.write_bytes(SENTINEL_SEEDS)
        frontend = libexec / "frontend" / "bin" / "ghc-jvm-frontend"
        frontend.parent.mkdir(parents=True)
        frontend.write_bytes(b"inert-fixture-frontend\n")
        os.chmod(frontend, 0o755)
        frontend_sha = hashlib.sha256(b"inert-fixture-frontend\n").hexdigest()
        (libexec / "frontend-producer-seeds.txt").write_text(
            f"frontend {frontend_sha}\n{seed_roots[0]}\n", encoding="utf-8")
        recipe_path = os.pathsep.join(dict.fromkeys((
            os.path.dirname(sha_bin), os.path.dirname(grep_bin),
            "/usr/bin", "/bin",
        )))
        return str(prefix), seed_roots, roots_record, seeds_record, libexec, recipe_path

    def _run_recipe(self, tmp: str, mode: str, status: int):
        make = shutil.which("make")
        if make is None:
            _REFERENCE._loud_skip(self, "make not found on PATH")
        try:
            prefix, seed_roots, roots_record, seeds_record, libexec, recipe_path = \
                self._fixture(tmp)
        except _REFERENCE._FixtureSkip as exc:
            _REFERENCE._loud_skip(self, str(exc))
        marker = Path(tmp) / "fake-nix-argv.json"
        fake_nix = Path(tmp) / "fake-nix"
        fake_nix.write_text(_fake_nix_source(marker, mode, status), encoding="utf-8")
        fake_nix.chmod(0o755)
        home = Path(tmp) / "home"
        home.mkdir()
        env = {
            "PATH": recipe_path,
            "HOME": str(home),
            "TMPDIR": tmp,
            "LC_ALL": "C",
        }
        argv = [
            make, "install-tool-runtime-roots", f"PREFIX={prefix}",
            f"TOOL_RUNTIME_NIX={fake_nix}",
        ]
        proc = subprocess.run(
            argv, cwd=ROOT, env=env, stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=30)
        self.assertTrue(marker.is_file(), "fake Nix was not reached")
        record = json.loads(marker.read_text(encoding="utf-8"))
        return proc, record, seed_roots, roots_record, seeds_record, libexec

    def test_query_uses_explicit_read_only_local_store_and_features(self) -> None:
        with tempfile.TemporaryDirectory(prefix="runtime-root-query-argv-") as tmp:
            proc, record, roots, roots_record, seeds_record, libexec = \
                self._run_recipe(tmp, "success", 0)
            self.assertFalse(record["nix_config_present"])
            self.assertFalse(record["nix_remote_present"])
            self.assertEqual(
                record["argv"], EXPECTED_NIX_PREFIX + roots,
                "Nix query argv must explicitly select the read-only local store, "
                "both required features, recursive offline path-info, and the "
                "complete derived seed-root list")
            self.assertEqual(proc.returncode, 0,
                             f"stdout={proc.stdout!r} stderr={proc.stderr!r}")
            self.assertEqual(roots_record.read_text(encoding="utf-8"),
                             "\n".join(roots) + "\n")
            self.assertEqual(seeds_record.read_text(encoding="utf-8"),
                             "\n".join(roots) + "\n")
            for leftover in ("tool-runtime-read-roots.txt.raw",
                             "tool-runtime-read-roots.txt.new",
                             "tool-runtime-read-seeds.txt.new"):
                self.assertFalse((libexec / leftover).exists(), leftover)

    def test_query_failure_preserves_existing_records_and_cleans_temps(self) -> None:
        with tempfile.TemporaryDirectory(prefix="runtime-root-query-failure-") as tmp:
            proc, record, _roots, roots_record, seeds_record, libexec = \
                self._run_recipe(tmp, "partial", 1)
            self.assertEqual(proc.returncode, 2,
                             f"stdout={proc.stdout!r} stderr={proc.stderr!r}")
            self.assertIn("closure query failed", proc.stderr)
            self.assertEqual(roots_record.read_bytes(), SENTINEL_ROOTS)
            self.assertEqual(seeds_record.read_bytes(), SENTINEL_SEEDS)
            self.assertTrue(record["argv"],
                            "query marker proved invocation but argv was empty")
            for leftover in ("tool-runtime-read-roots.txt.raw",
                             "tool-runtime-read-roots.txt.new",
                             "tool-runtime-read-seeds.txt.new"):
                self.assertFalse((libexec / leftover).exists(), leftover)


if __name__ == "__main__":
    unittest.main()
