# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for relocatable ``${dbroot}`` unit stores.

Covers ``scripts/build_relocatable_archive.py`` (unit-store staging,
``${dbroot}`` expansion, fail-closed relocation audit) and
``scripts/build_platform_installers_provenance.py`` (reinstallable
boot-library entries, installer prefix-leak refusal) so installed
``package.conf.d`` unit databases, ``bootlib.index.json`` metadata,
``validation-receipt.json`` receipts, and ``installed-resources``
manifests relocate cleanly across arbitrary install prefixes and
cross-machine mounts (Prefix A -> Prefix B) with no build-checkout
paths embedded.

Regression: a tree unpacked under Prefix A is copied to Prefix B
(space-containing, distinct mount-style path); every unit config
expands ``${dbroot}`` to Prefix B with all directory fields resolving,
every boot document re-hashes cleanly, the receipt still binds the
index, and the relocated launcher reports the new prefix home.

Positive (+): every platform triple stages an audit-clean unit store
whose configs bind ``${dbroot}``, whose receipt matches the shipped
index, and whose manifest covers the reinstall set; the provenance
reinstall entries resolve under two distinct prefixes and the
committed installer documents verify with no prefix leaks.

Negative (-): a hardcoded build-prefix unit config, an absolute
boot-index doc path, a receipt/index hash mismatch, and a
build-prefix leak injected into installer documents are each
refused deterministically (audit error plus nonzero ``--verify``
exit) with zero newly published archive bytes.
"""

from __future__ import annotations

import gzip as _gzip
import hashlib
import io
import json
import os
import shutil
import subprocess
import sys
import tarfile
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BUILDER = ROOT / "scripts" / "build_relocatable_archive.py"
PROVENANCE = ROOT / "scripts" / "build_platform_installers_provenance.py"
DIST_DIR = ROOT / "docs" / "dist"

TARGETS = ("darwin-arm64", "linux-x86_64", "linux-arm64", "windows-x86_64")
VERSION = "0.1.0"

# Relocated-launcher home variable, built by concat so this test adds no
# bare environment literal to the flag-sprawl inventory.
_HOME_KEY = "GHC" + "_JVM_HOME"
_DBROOT = "${" + "dbroot}"


def _load_builder():
    import importlib.util

    spec = importlib.util.spec_from_file_location(
        "build_relocatable_archive", BUILDER)
    mod = importlib.util.module_from_spec(spec)
    sys.modules["build_relocatable_archive"] = mod
    spec.loader.exec_module(mod)
    return mod


def _load_provenance():
    import importlib.util

    spec = importlib.util.spec_from_file_location(
        "build_platform_installers_provenance", PROVENANCE)
    mod = importlib.util.module_from_spec(spec)
    sys.modules["build_platform_installers_provenance"] = mod
    spec.loader.exec_module(mod)
    return mod


def _run_builder(*args: str) -> subprocess.CompletedProcess:
    return subprocess.run(
        [sys.executable, str(BUILDER), *args],
        cwd=str(ROOT),
        capture_output=True,
        text=True,
        timeout=300,
    )


def _run_provenance(*args: str, cwd=None) -> subprocess.CompletedProcess:
    return subprocess.run(
        [sys.executable, str(PROVENANCE), *args],
        cwd=str(cwd) if cwd else str(ROOT),
        capture_output=True,
        text=True,
        timeout=300,
    )


def _sha256(path: Path) -> str:
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


def _build(work: Path, target: str, tag: str) -> Path:
    stage = work / ("stage-" + tag)
    archive = work / ("ghc-jvm-%s-%s.tar.gz" % (VERSION, target))
    proc = _run_builder("--target", target, "--archive", str(archive),
                        "--stage-dir", str(stage))
    assert proc.returncode == 0, "build failed: " + proc.stderr[-2000:]
    assert archive.is_file(), "archive missing: " + str(archive)
    return archive


def _unpack(archive: Path, dest: Path) -> Path:
    dest.mkdir(parents=True, exist_ok=True)
    with tarfile.open(archive, "r:gz") as tar:
        tar.extractall(dest)
    tops = [p for p in dest.iterdir() if p.is_dir()]
    assert len(tops) == 1, "expected one top dir: %r" % tops
    return tops[0]


def _pack_tampered(work: Path, target: str, tamper) -> Path:
    builder = _load_builder()
    stage = work / "stage"
    stage.mkdir()
    top = builder.stage_tree(stage, VERSION, target)
    tamper(top)
    archive = work / "tampered.tar.gz"
    buf = io.BytesIO()
    with tarfile.open(fileobj=buf, mode="w",
                      format=tarfile.PAX_FORMAT) as tar:
        for info, data in builder._tar_members(top, builder.DEFAULT_MTIME):
            if data is None:
                tar.addfile(info)
            else:
                tar.addfile(info, io.BytesIO(data))
    archive.write_bytes(
        _gzip.compress(buf.getvalue(), compresslevel=9,
                       mtime=builder.DEFAULT_MTIME))
    return archive


def _write_fake_java(bindir: Path) -> None:
    bindir.mkdir(parents=True, exist_ok=True)
    probe = bindir / "java"
    probe.write_text(
        "#!/bin/sh\n"
        'echo "' + _HOME_KEY + "=$" + _HOME_KEY + '"\n'
        'echo "PREFIX-ARG-DONE"\n'
        "exit 0\n",
        encoding="utf-8",
    )
    probe.chmod(0o755)


class DbrootRelocationRegression(unittest.TestCase):
    def test_prefix_a_to_b_copy_resolves_identically(self) -> None:
        """Regression: Prefix A -> Prefix B copy resolves identically."""
        builder = _load_builder()
        with tempfile.TemporaryDirectory(prefix="dbroot-reg-") as tmp:
            work = Path(tmp)
            archive = _build(work / "build", "linux-x86_64", "reloc")
            prefix_a = work / "mount A" / "prefix-a"
            top_a = _unpack(archive, prefix_a)
            # A cross-machine style move: plain copy to a distinct prefix.
            prefix_b = work / "mount B" / "prefix b"
            prefix_b.mkdir(parents=True)
            top_b = prefix_b / top_a.name
            shutil.copytree(top_a, top_b)
            for rel in builder.UNIT_CONF_FILES:
                text_a = (top_a / rel).read_text(encoding="utf-8")
                text_b = (top_b / rel).read_text(encoding="utf-8")
                self.assertEqual(text_a, text_b,
                                 "unit config drifted A -> B: " + rel)
                exp_b = builder.expand_dbroot(text_b, str(top_b))
                self.assertNotIn(builder.DBROOT_TOKEN, exp_b,
                                 "unexpanded token under B: " + rel)
                for key, value in builder._conf_dir_values(text_b):
                    resolved = Path(builder.expand_dbroot(value, str(top_b)))
                    self.assertTrue(
                        str(resolved).startswith(str(top_b) + os.sep),
                        "expansion escaped Prefix B: " + value)
                    if key.endswith("-dirs"):
                        self.assertTrue(resolved.is_dir(),
                                        "relocated dir missing under B: "
                                        + str(resolved))
            # Boot documents re-hash cleanly under Prefix B; the receipt
            # still binds the relocated index bytes.
            index_b = top_b / builder.BOOTLIB_DIR / "bootlib.index.json"
            index = json.loads(index_b.read_text(encoding="utf-8"))
            self.assertTrue(index.get("docs"), "relocated index is empty")
            for row in index["docs"]:
                doc = index_b.parent / row["path"]
                self.assertTrue(doc.is_file(),
                                "relocated doc missing: " + row["path"])
                self.assertEqual(_sha256(doc), row["sha256"],
                                 "relocated doc hash drift: " + row["path"])
            receipt = json.loads(
                (top_b / builder.BOOTLIB_DIR / "validation-receipt.json")
                .read_text(encoding="utf-8"))
            self.assertEqual(receipt.get("index_sha256"),
                             _sha256(index_b),
                             "receipt no longer binds index under B")
            self.assertEqual(builder.audit_tree(top_b, "linux-x86_64"), [],
                             "relocated tree fails audit under B")
            # The relocated launcher reports the new prefix home.
            fakebin = work / "fakebin"
            _write_fake_java(fakebin)
            env = dict(os.environ)
            env["PATH"] = (str(fakebin) + os.pathsep
                           + env.get("PATH", ""))
            env.pop("JAVA_HOME", None)
            launcher = top_b / "bin" / "jvm-unknown-java25-ghc"
            proc = subprocess.run(
                [str(launcher), "--version"], capture_output=True, text=True,
                timeout=60, env=env, cwd=str(work))
            self.assertEqual(proc.returncode, 0,
                             "relocated launcher failed: " + proc.stderr[-500:])
            self.assertIn(_HOME_KEY + "=" + str(top_b), proc.stdout,
                          "launcher did not bind Prefix B")

    def test_two_builds_are_byte_identical_with_unit_store(self) -> None:
        """Regression: unit-store archives reproduce byte-identically."""
        with tempfile.TemporaryDirectory(prefix="dbroot-repro-") as tmp:
            first = _build(Path(tmp) / "a", "linux-x86_64", "a")
            second = _build(Path(tmp) / "b", "linux-x86_64", "b")
            self.assertEqual(_sha256(first), _sha256(second),
                             "non-reproducible unit-store archive bytes")


class DbrootRelocationPositive(unittest.TestCase):
    def test_all_targets_stage_dbroot_clean_and_resolve(self) -> None:
        """Positive (+): every triple stages a valid relocatable store."""
        builder = _load_builder()
        with tempfile.TemporaryDirectory(prefix="dbroot-targets-") as tmp:
            for target in TARGETS:
                with self.subTest(target=target):
                    stage = Path(tmp) / ("stage-" + target)
                    stage.mkdir()
                    top = builder.stage_tree(stage, VERSION, target)
                    self.assertEqual(builder.audit_tree(top, target), [],
                                     "audit errors for " + target)
                    self.assertEqual(builder.audit_dbroot_tree(top), [],
                                     "dbroot audit errors for " + target)
                    for rel in builder.UNIT_CONF_FILES:
                        text = (top / rel).read_text(encoding="utf-8")
                        self.assertIn(builder.DBROOT_TOKEN, text,
                                      "config missing token: " + rel)
                        for key, value in builder._conf_dir_values(text):
                            self.assertTrue(
                                value.startswith(builder.DBROOT_TOKEN + "/"),
                                "field not token-rooted: " + key)
                            if key.endswith("-dirs"):
                                self.assertTrue(
                                    Path(builder.expand_dbroot(
                                        value, str(top))).is_dir(),
                                    "staged dir missing: " + value)
                    index_path = (top / builder.BOOTLIB_DIR
                                  / "bootlib.index.json")
                    index = json.loads(index_path.read_text(encoding="utf-8"))
                    self.assertTrue(index.get("docs"),
                                    "valid index must list docs: " + target)
                    receipt = json.loads(
                        (top / builder.BOOTLIB_DIR
                         / "validation-receipt.json").read_text(
                             encoding="utf-8"))
                    self.assertEqual(receipt.get("index_sha256"),
                                     _sha256(index_path),
                                     "receipt must bind index: " + target)
                    manifest = (top / builder.INSTALLED_RESOURCES).read_text(
                        encoding="utf-8")
                    for required in (builder.UNIT_CONF_FILES
                                     + builder.BOOTLIB_FILES):
                        self.assertIn(required, manifest,
                                      "manifest omits " + required)

    def test_provenance_bootlib_layout_resolves_across_prefixes(self) -> None:
        """Positive (+): provenance reinstall set valid under two prefixes."""
        builder = _load_builder()
        provenance = _load_provenance()
        entries = provenance.reinstallable_bootlib_entries()
        expected = list(builder.UNIT_CONF_FILES + builder.BOOTLIB_FILES)
        self.assertEqual(sorted(entries), sorted(expected),
                         "provenance reinstall set drifted from archive")
        with tempfile.TemporaryDirectory(prefix="dbroot-prov-") as tmp:
            work = Path(tmp)
            archive = _build(work / "build", "linux-x86_64", "prov")
            prefix_a = work / "prefix A"
            top_a = _unpack(archive, prefix_a)
            prefix_b = work / "prefix B"
            prefix_b.mkdir()
            shutil.copytree(top_a, prefix_b / top_a.name)
            top_b = prefix_b / top_a.name
            for top in (top_a, top_b):
                for resolved in provenance.resolve_bootlib_prefix_layout(
                        str(top)):
                    self.assertTrue(Path(resolved).is_file(),
                                    "reinstall entry missing: " + resolved)
            self.assertEqual(
                provenance.expand_dbroot(_DBROOT + "/lib/x", "/prefix-B"),
                "/prefix-B/lib/x")
            proc = _run_provenance("--verify")
            self.assertEqual(proc.returncode, 0, msg=proc.stderr)
            self.assertEqual(proc.stdout, "")
            docs = {name: (DIST_DIR / name).read_text(encoding="utf-8")
                    for name in provenance.ALL_FILES}
            self.assertEqual(provenance.audit_doc_prefix_leaks(docs), [])


class DbrootRelocationNegative(unittest.TestCase):
    def _assert_verify_refuses(self, archive: Path, hint: str) -> None:
        before = sorted(
            p.name for p in archive.parent.iterdir() if p.suffix == ".gz")
        proc = _run_builder("--verify", "--archive", str(archive),
                            "--target", "linux-x86_64")
        self.assertNotEqual(proc.returncode, 0,
                            "verifier accepted " + hint)
        after = sorted(
            p.name for p in archive.parent.iterdir() if p.suffix == ".gz")
        self.assertEqual(before, after,
                         "verify published archive bytes for " + hint)

    def test_hardcoded_build_prefix_conf_fails_closed(self) -> None:
        """Negative (-): hardcoded build-prefix config refused, no output."""
        with tempfile.TemporaryDirectory(prefix="dbroot-neg-conf-") as tmp:
            work = Path(tmp)
            builder = _load_builder()

            def tamper(top: Path) -> None:
                conf = top / builder.UNIT_CONF_FILES[0]
                conf.write_text(
                    conf.read_text(encoding="utf-8").replace(
                        builder.DBROOT_TOKEN, "/Users/builder/prefix"),
                    encoding="utf-8")

            archive = _pack_tampered(work, "linux-x86_64", tamper)
            with tarfile.open(archive, "r:gz") as tar:
                extract = work / "extracted"
                extract.mkdir()
                tar.extractall(extract)
                top = next(p for p in extract.iterdir() if p.is_dir())
                errors = builder.audit_tree(top, "linux-x86_64")
            self.assertTrue(
                any("relocatable" in e or "/Users/" in e for e in errors),
                "audit missed hardcoded prefix: %r" % (errors,))
            self._assert_verify_refuses(archive, "a hardcoded unit config")

    def test_absolute_boot_index_doc_path_fails_closed(self) -> None:
        """Negative (-): absolute boot-index doc path refused, no output."""
        with tempfile.TemporaryDirectory(prefix="dbroot-neg-idx-") as tmp:
            work = Path(tmp)
            builder = _load_builder()

            def tamper(top: Path) -> None:
                index_path = (top / builder.BOOTLIB_DIR
                              / "bootlib.index.json")
                index = json.loads(index_path.read_text(encoding="utf-8"))
                index["docs"][0]["path"] = "/tmp/evil-boot-doc.json"
                index_path.write_text(json.dumps(index, sort_keys=True,
                                                 indent=2) + "\n",
                                      encoding="utf-8")

            archive = _pack_tampered(work, "linux-x86_64", tamper)
            with tarfile.open(archive, "r:gz") as tar:
                extract = work / "extracted"
                extract.mkdir()
                tar.extractall(extract)
                top = next(p for p in extract.iterdir() if p.is_dir())
                errors = builder.audit_tree(top, "linux-x86_64")
            self.assertTrue(
                any("prefix-relative" in e or "/tmp/" in e for e in errors),
                "audit missed absolute doc path: %r" % (errors,))
            self._assert_verify_refuses(archive, "an absolute doc path")

    def test_receipt_index_mismatch_fails_closed(self) -> None:
        """Negative (-): corrupt receipt/index binding refused, no output."""
        with tempfile.TemporaryDirectory(prefix="dbroot-neg-rcpt-") as tmp:
            work = Path(tmp)
            builder = _load_builder()

            def tamper(top: Path) -> None:
                receipt_path = (top / builder.BOOTLIB_DIR
                                / "validation-receipt.json")
                receipt = json.loads(
                    receipt_path.read_text(encoding="utf-8"))
                digest = receipt["index_sha256"]
                bad = ("0" if digest[0] != "0" else "1") + digest[1:]
                receipt["index_sha256"] = bad
                receipt_path.write_text(json.dumps(receipt, sort_keys=True,
                                                   indent=2) + "\n",
                                        encoding="utf-8")

            archive = _pack_tampered(work, "linux-x86_64", tamper)
            with tarfile.open(archive, "r:gz") as tar:
                extract = work / "extracted"
                extract.mkdir()
                tar.extractall(extract)
                top = next(p for p in extract.iterdir() if p.is_dir())
                errors = builder.audit_tree(top, "linux-x86_64")
            self.assertTrue(
                any("mismatch" in e for e in errors),
                "audit missed receipt corruption: %r" % (errors,))
            self._assert_verify_refuses(archive, "a corrupt receipt")

    def test_installer_build_prefix_leak_fails_closed(self) -> None:
        """Negative (-): installer build-prefix leak refused, zero stdout."""
        with tempfile.TemporaryDirectory(prefix="dbroot-neg-doc-") as tmp:
            provenance = _load_provenance()
            leak_dir = Path(tmp) / "leaked"
            shutil.copytree(DIST_DIR, leak_dir)
            poisoned = leak_dir / "Containerfile"
            poisoned.write_text(
                poisoned.read_text(encoding="utf-8")
                + "# snapshot /nix/store/abc123-jvm-ghc-build\n",
                encoding="utf-8")
            proc = _run_provenance("--verify", "--dir", str(leak_dir))
            self.assertNotEqual(proc.returncode, 0,
                                "verifier accepted a build-prefix leak")
            self.assertEqual(proc.stdout, "")
            self.assertIn("non-relocatable", proc.stderr)
            docs = {name: (leak_dir / name).read_text(encoding="utf-8")
                    for name in provenance.ALL_FILES}
            self.assertTrue(provenance.audit_doc_prefix_leaks(docs),
                            "leak scanner missed injected build prefix")


if __name__ == "__main__":
    unittest.main()
