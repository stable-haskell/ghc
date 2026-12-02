# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: fail-closed boot-archive script audit.

Covers ``scripts/refresh_boot_archive.py``,
``scripts/check_manifest_fresh.py`` and ``scripts/boot_archive_stamp.py``:

- Regression: every defect found in the fail-closed audit (unbounded
  subprocesses, index path traversal, raw tracebacks on corrupt
  JSON/jars/git) now raises ``SystemExit``/``StampError`` or returns
  FAIL instead of hanging or leaking a traceback.
- Positive (+): valid inputs keep working — relative index paths
  resolve, stored-links jars round-trip deterministically, stamp/check
  cycles report fresh, hash-only MANIFEST commits stay OK.
- Negative (-): timeouts, corrupt jars, malformed manifests, content
  drift and malformed stems all fail closed deterministically.
"""
from __future__ import annotations

import importlib.util
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name: str):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / f"{name}.py")
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


rba = _load("refresh_boot_archive")
cmf = _load("check_manifest_fresh")
bas = _load("boot_archive_stamp")


def _git(repo: Path, *args: str) -> subprocess.CompletedProcess[str]:
    env = {"GIT_CONFIG_NOSYSTEM": "1", "HOME": str(repo)}
    return subprocess.run(
        ["git", *args],
        cwd=repo,
        text=True,
        capture_output=True,
        timeout=60,
        env={
            **{
                k: v
                for k, v in __import__("os").environ.items()
                if k not in ("GIT_DIR", "GIT_WORK_TREE")
            },
            **env,
            "GIT_AUTHOR_NAME": "t",
            "GIT_AUTHOR_EMAIL": "t@t",
            "GIT_COMMITTER_NAME": "t",
            "GIT_COMMITTER_EMAIL": "t@t",
        },
    )


def _init_repo(repo: Path) -> None:
    proc = _git(repo, "init", "-q")
    assert proc.returncode == 0, proc.stderr
    _git(repo, "config", "user.name", "t")
    _git(repo, "config", "user.email", "t@t")
    _git(repo, "config", "commit.gpgsign", "false")


class SubprocessCeilings(unittest.TestCase):
    """Positive: every child process has a bounded fail-closed ceiling."""

    def test_timeouts_are_positive_ints(self) -> None:
        for name in (
            "FRONTEND_EXPORT_TIMEOUT_S",
            "REEXPORT_TIMEOUT_S",
            "JAR_BUILD_TIMEOUT_S",
            "STAMP_TIMEOUT_S",
            "EMIT_TIMEOUT_S",
            "JAVA_VERSION_TIMEOUT_S",
        ):
            self.assertIsInstance(getattr(rba, name), int)
            self.assertGreater(getattr(rba, name), 0)
        self.assertIsInstance(cmf.GIT_TIMEOUT_S, int)
        self.assertGreater(cmf.GIT_TIMEOUT_S, 0)


class RefreshPaths(unittest.TestCase):
    """Positive (+) and regression index-path handling."""

    def test_positive_relative_doc_resolves_inside_boot_dir(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            boot = Path(tmp) / "boot-archive"
            boot.mkdir()
            got = rba._resolve_index_doc(boot, "docs/Foo.jstg.json")
            self.assertEqual(got, boot / "docs/Foo.jstg.json")

    def test_regression_absolute_doc_path_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaises(SystemExit) as ctx:
                rba._resolve_index_doc(Path(tmp), "/etc/passwd")
            self.assertIn("absolute", str(ctx.exception))

    def test_regression_parent_traversal_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaises(SystemExit) as ctx:
                rba._resolve_index_doc(Path(tmp) / "boot", "../evil.json")
            self.assertIn("escapes", str(ctx.exception))

    def test_regression_non_string_doc_path_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaises(SystemExit):
                rba._resolve_index_doc(Path(tmp), None)

    def test_regression_malformed_json_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            bad = Path(tmp) / "index.json"
            bad.write_text("{not json", encoding="utf-8")
            with self.assertRaises(SystemExit) as ctx:
                rba._load_json_object(bad, "bootlib.index.json")
            self.assertIn("not JSON", str(ctx.exception))

    def test_regression_non_object_json_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            bad = Path(tmp) / "index.json"
            bad.write_text("[1, 2]", encoding="utf-8")
            with self.assertRaises(SystemExit):
                rba._load_json_object(bad, "bootlib.index.json")

    def test_negative_manifest_missing_keys_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            boot = root / ".build" / "boot-archive"
            boot.mkdir(parents=True)
            (boot / "bootlib.index.json").write_text(
                '{"docs": [{"path": "docs/Foo.jstg.json", "sha256": "x"}]}',
                encoding="utf-8",
            )
            (boot / "boot-archive-manifest.json").write_text(
                '{"profile": {}, "producer": {}}', encoding="utf-8"
            )
            (boot / "docs").mkdir()
            (boot / "docs" / "Foo.jstg.json").write_text("{}", encoding="utf-8")
            (boot / "licenses").mkdir()
            for name in (
                "ghc-jvm-compiler.jar",
                "ghc-jvm-rts.jar",
            ):
                (root / ".build" / "jvm").mkdir(parents=True, exist_ok=True)
                (root / ".build" / "jvm" / name).write_bytes(b"x")
            (root / ".build" / "deps").mkdir(parents=True, exist_ok=True)
            (root / ".build" / "deps" / "bcprov-jdk18on-1.83.jar").write_bytes(
                b"x"
            )
            with self.assertRaises(SystemExit) as ctx:
                rba.refresh(root)
            self.assertIn("missing required key", str(ctx.exception))


class StoredLinksJar(unittest.TestCase):
    """Positive (+) and regression stored-links jar rebuild."""

    def _jar_with(self, path: Path, entries: dict[str, bytes]) -> None:
        with zipfile.ZipFile(path, "w") as jar:
            for name, payload in entries.items():
                jar.writestr(name, payload)

    def test_positive_roundtrip_is_deterministic_stored(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "boot.jar"
            dst = Path(tmp) / "stored.jar"
            self._jar_with(
                src,
                {
                    "A.link.json": b'{"m":1}',
                    "other.txt": b"ignored",
                },
            )
            count = rba.build_stored_links_jar(src, dst)
            self.assertEqual(count, 1)
            with zipfile.ZipFile(dst) as jar:
                infos = jar.infolist()
                self.assertEqual(len(infos), 1)
                self.assertEqual(infos[0].filename, "A.link.json")
                self.assertEqual(infos[0].compress_type, zipfile.ZIP_STORED)
                self.assertEqual(
                    infos[0].date_time, (1980, 1, 1, 0, 0, 0)
                )
                self.assertEqual(jar.read("A.link.json"), b'{"m":1}')

    def test_regression_corrupt_jar_raises_system_exit(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "boot.jar"
            src.write_bytes(b"this is not a zip")
            with self.assertRaises(SystemExit) as ctx:
                rba.build_stored_links_jar(src, Path(tmp) / "out.jar")
            self.assertIn("corrupt", str(ctx.exception))


class RefreshTimeouts(unittest.TestCase):
    """Negative (-): hung child processes fail closed, never wedge."""

    def _reexport_fixture(self, tmp: str):
        root = Path(tmp)
        ghc_root = root / "ghc"
        src_dir = ghc_root / "libraries" / "base"
        src_dir.mkdir(parents=True)
        (src_dir / "Foo.hs").write_text("module Foo where\n", encoding="utf-8")
        doc = root / "Foo.jstg.json"
        doc.write_text("{}", encoding="utf-8")
        log_dir = root / "logs"
        log_dir.mkdir()
        return doc, ghc_root, log_dir

    def test_negative_reexport_timeout_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            doc, ghc_root, log_dir = self._reexport_fixture(tmp)
            with mock.patch.object(
                rba.subprocess,
                "run",
                side_effect=subprocess.TimeoutExpired(cmd="ghc", timeout=1),
            ):
                with self.assertRaises(SystemExit) as ctx:
                    rba.reexport_docs(
                        [doc],
                        ghc_exe=Path("/fake/ghc"),
                        ghc_root=ghc_root,
                        cotune=False,
                        log_dir=log_dir,
                    )
            self.assertIn("timed out", str(ctx.exception))


class ManifestFreshCheck(unittest.TestCase):
    """Positive (+), regression and negative manifest-freshness checks."""

    def test_positive_hash_only_commits_stay_ok(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp)
            _init_repo(repo)
            (repo / "MANIFEST.json").write_text("{}\n", encoding="utf-8")
            (repo / "a.txt").write_text("a", encoding="utf-8")
            _git(repo, "add", ".")
            _git(repo, "commit", "-qm", "refresh MANIFEST")
            (repo / "SHA256SUMS").write_text("x\n", encoding="utf-8")
            _git(repo, "add", "SHA256SUMS")
            _git(repo, "commit", "-qm", "hashes")
            self.assertEqual(cmf.check(repo), 0)

    def test_negative_content_drift_after_manifest_tip_fails(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp)
            _init_repo(repo)
            (repo / "MANIFEST.json").write_text("{}\n", encoding="utf-8")
            _git(repo, "add", ".")
            _git(repo, "commit", "-qm", "refresh MANIFEST")
            (repo / "feature.txt").write_text("new", encoding="utf-8")
            _git(repo, "add", ".")
            _git(repo, "commit", "-qm", "add feature")
            self.assertEqual(cmf.check(repo), 1)

    def test_regression_broken_git_probe_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            with mock.patch.object(
                cmf.subprocess,
                "run",
                side_effect=FileNotFoundError("no git here"),
            ):
                self.assertEqual(cmf.check(Path(tmp)), 1)

    def test_regression_hung_git_probe_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            with mock.patch.object(
                cmf.subprocess,
                "run",
                side_effect=subprocess.TimeoutExpired(cmd="git", timeout=1),
            ):
                self.assertEqual(cmf.check(Path(tmp)), 1)

    def test_positive_not_a_repo_stays_ok(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            self.assertEqual(cmf.check(Path(tmp)), 0)


class StampCheck(unittest.TestCase):
    """Positive (+), regression and negative stamp/check behavior."""

    def _root_with_sources(self, tmp: str) -> Path:
        root = Path(tmp)
        src = root / "jvm" / "compiler" / "src"
        src.mkdir(parents=True)
        (src / "Main.java").write_text("class Main {}\n", encoding="utf-8")
        rts = root / "jvm" / "rts" / "src"
        rts.mkdir(parents=True)
        (rts / "Rts.java").write_text("class Rts {}\n", encoding="utf-8")
        return root

    def test_positive_stamp_then_check_is_fresh(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = self._root_with_sources(tmp)
            evidence = root / "producer-evidence.txt"
            evidence.write_text("producer reference\n", encoding="utf-8")
            digests = bas.stamp(evidence, root)
            report = bas.check(evidence, root)
            self.assertEqual(report["status"], bas.STATUS_FRESH)
            self.assertEqual(
                report["recorded"][bas.SOURCE_SHA_KEY],
                digests[bas.SOURCE_SHA_KEY],
            )
            # Idempotent: stamping twice changes nothing.
            bas.stamp(evidence, root)
            self.assertEqual(bas.check(evidence, root)["status"], "fresh")

    def test_negative_tampered_source_is_stale(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = self._root_with_sources(tmp)
            evidence = root / "producer-evidence.txt"
            evidence.write_text("producer reference\n", encoding="utf-8")
            bas.stamp(evidence, root)
            (root / "jvm" / "compiler" / "src" / "Main.java").write_text(
                "class Main { int x; }\n", encoding="utf-8"
            )
            report = bas.check(evidence, root)
            self.assertEqual(report["status"], bas.STATUS_STALE)

    def test_regression_unreadable_evidence_is_unstamped(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = self._root_with_sources(tmp)
            evidence = root / "producer-evidence.txt"
            evidence.write_text("producer reference\n", encoding="utf-8")
            with mock.patch.object(
                Path, "read_text", side_effect=OSError("denied")
            ):
                report = bas.check(evidence, root)
            self.assertEqual(report["status"], bas.STATUS_UNSTAMPED)

    def test_negative_corrupt_jar_raises_stamp_error(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = self._root_with_sources(tmp)
            jar_dir = root / ".build" / "jvm"
            jar_dir.mkdir(parents=True)
            (jar_dir / "ghc-jvm-compiler.jar").write_bytes(b"not a zip")
            with self.assertRaises(bas.StampError) as ctx:
                bas.compute_digests(root)
            self.assertIn("corrupt", str(ctx.exception))

    def test_negative_missing_sources_raise_stamp_error(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaises(bas.StampError):
                bas.compute_digests(Path(tmp))

    def test_negative_malformed_stem_refused(self) -> None:
        with self.assertRaises(SystemExit):
            rba.check_module_stem("not a module!!!", "--stage-module")


if __name__ == "__main__":
    unittest.main()
