#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Java pruner regression/parity tests (tests only, no product edits).

The Java port under ``jvm/compiler/src/ghcjvm/compiler/prune/`` and the
Python oracle ``scripts/prune_executable_metadata.py`` are read-only here:
this module synthesizes its own fixture JARs under ``/tmp``, prunes them
with both implementations, and compares outcomes. The Java side runs only
against freshly compiled classes of the already-built prune sources via the
``Pruner`` CLI (bounded: ``timeout 300``, ``-Xmx2g``, ``/tmp`` scratch only,
no network). No repository suites, no installs, no Haskell replay (the
fresh-pruned-JAR replay stays integrator-owned under the heavy batch).
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import shutil
import struct
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "prune_executable_metadata.py"
SPEC = importlib.util.spec_from_file_location("prune_executable_metadata", SCRIPT)
assert SPEC is not None and SPEC.loader is not None
pruner = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = pruner
SPEC.loader.exec_module(pruner)

PRUNE_SRC = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "prune"

RTS_ABI = "ghc-jvm-rts-0.4-draft"
ENTRY = {
    "declaring_module": "Main",
    "entry": {"entity": "binding", "module": ":Main", "name": "main",
              "ns": "v", "unit": "main"},
    "io": True,
    "schema": 1,
}

JAVA_TIMEOUT = 300
JAVA_HEAP = "-Xmx2g"


def ident(module: str, name: str, *, unit: str = "main",
          ordinal: int | None = None) -> dict[str, object]:
    value: dict[str, object] = {
        "entity": "binding", "module": module, "name": name,
        "ns": "v", "unit": unit,
    }
    if ordinal is not None:
        value["ord"] = ordinal
    return value


def manifest(module: str, class_name: str, bindings: list[dict[str, object]],
             *, constructors: list[dict[str, object]] | None = None,
             static_defs: list[dict[str, object]] | None = None) -> dict[str, object]:
    return {
        "bindings": bindings,
        "class": class_name,
        "constructors": constructors or [],
        "format": "ghc-jvm-link",
        "imports": [{"id": ident("Unused", "slot"), "arity": 1,
                     "arg_reps": ["lifted"], "result_reps": ["lifted"]}],
        "module": module,
        "rts_abi": RTS_ABI,
        "statics": [{"id": ident(module, "static"), "kind": "static"}],
        "static_defs": static_defs or [],
        "unit": "main",
        "version": 2,
    }


def sample_entries() -> list[tuple[str, bytes]]:
    root_id = ident(":Main", "main")
    flush_id = {
        "entity": "binding", "unit": "ghc-internal",
        "module": "GHC.Internal.TopHandler", "name": "flushStdHandles", "ns": "v",
    }
    leaf_id = ident("Main", "leaf")
    static_id = ident("Main", "static")
    dead_id = ident("Main", "dead")
    ctor_id = {
        "entity": "constructor", "unit": "main", "module": "Main",
        "name": "Pair", "ns": "d",
    }
    root = {"id": root_id, "kind": "function", "label": 0, "arity": 1,
            "arg_reps": [], "result_reps": ["lifted"],
            "refs": [static_id, leaf_id, ctor_id]}
    flush = {"id": flush_id, "kind": "function", "label": 1, "arity": 1,
             "arg_reps": [], "result_reps": ["lifted"], "refs": []}
    leaf = {"id": leaf_id, "kind": "function", "label": 2, "arity": 0,
            "arg_reps": [], "result_reps": [], "refs": []}
    static = {"id": static_id, "kind": "static", "refs": []}
    dead = {"id": dead_id, "kind": "function", "label": 3, "arity": 0,
            "arg_reps": [], "result_reps": [], "refs": []}
    main = manifest(
        "Main", "hs/main/Main", [root, leaf, static, dead],
        constructors=[{"id": ctor_id, "tag": 1, "field_reps": ["lifted"]}],
        static_defs=[
            {"id": static_id, "con": ctor_id,
             "args": [{"static": leaf_id, "kind": "binding"}]},
            {"id": dead_id, "con": ctor_id, "args": [{"word": "7"}]},
        ],
    )
    runtime = manifest(
        "GHC.Internal.TopHandler", "hs/main/GHC/Internal/TopHandler", [flush])
    return [
        ("META-INF/ghcjvm/entry.json", pruner._canonical(ENTRY).encode()),
        ("hs/main/Main.class", b"unchanged-main-class-payload"),
        ("hs/main/Main.link.json", pruner._canonical(main).encode()),
        ("hs/main/GHC/Internal/TopHandler.class", b"unchanged-flush-class-payload"),
        ("hs/main/GHC/Internal/TopHandler.link.json",
         pruner._canonical(runtime).encode()),
        ("NATIVE/native.json", b"unchanged-native-payload"),
        ("NATIVE/unused-stored.bin", b"unused-stored-payload-0123456789abcdef"),
        ("NATIVE/unused-deflated.bin",
         b"unused-deflated-payload-0123456789abcdef-" * 8),
        ("META-INF/ghcjvm/licenses/README.md", b"license payload"),
    ]


def write_jar(path: Path, entries: list[tuple[str, bytes]],
              stored: set[str] | None = None) -> None:
    stored = stored or set()
    with zipfile.ZipFile(path, "w", compression=zipfile.ZIP_DEFLATED) as jar:
        for name, payload in entries:
            if name in stored:
                info = zipfile.ZipInfo(name)
                info.compress_type = zipfile.ZIP_STORED
                jar.writestr(info, payload)
            else:
                jar.writestr(name, payload)


def read_entries(path: Path) -> dict[str, bytes]:
    with zipfile.ZipFile(path) as jar:
        return {name: jar.read(name) for name in jar.namelist()}


def entry_names(path: Path) -> list[str]:
    with zipfile.ZipFile(path) as jar:
        return jar.namelist()


def corrupt_payload_byte(path: Path, entry_name: str) -> None:
    """Flip one data byte of ``entry_name`` inside the raw archive bytes."""
    with zipfile.ZipFile(path) as jar:
        info = jar.getinfo(entry_name)
        offset = info.header_offset
        data_length = info.compress_size
    if not data_length:
        raise AssertionError(f"no payload byte to corrupt in {entry_name}")
    raw = bytearray(path.read_bytes())
    file_name_length, extra_length = struct.unpack_from("<HH", raw, offset + 26)
    data_offset = offset + 30 + file_name_length + extra_length
    if data_offset + data_length > len(raw):
        raise AssertionError(f"payload out of range in {entry_name}")
    raw[data_offset] ^= 0xFF
    path.write_bytes(bytes(raw))


def corrupt_crc_field(path: Path, entry_name: str) -> None:
    """Replace the recorded CRC-32 of ``entry_name`` with a wrong value.

    The compressed data stays intact, so both implementations decompress
    cleanly and then fail their CRC check deterministically (a flipped
    DEFLATED data byte instead tends to break decompression itself, which
    the Python oracle surfaces as a raw ``zlib.error`` rather than the
    attributed ``corrupt ZIP payload`` refusal this regression pins).
    """
    raw = bytearray(path.read_bytes())
    name_bytes = entry_name.encode("utf-8")
    patched = 0
    cursor = 0
    while True:
        cursor = bytes(raw).find(b"\x50\x4b\x01\x02", cursor)
        if cursor < 0:
            break
        file_name_length = struct.unpack_from("<H", raw, cursor + 28)[0]
        base = cursor + 46
        if (file_name_length == len(name_bytes)
                and raw[base:base + len(name_bytes)] == name_bytes):
            crc_offset = cursor + 16
            wrong = struct.unpack_from("<I", raw, crc_offset)[0] ^ 0xFFFFFFFF
            struct.pack_into("<I", raw, crc_offset, wrong)
            patched += 1
        cursor += 1
    cursor = 0
    while True:
        cursor = bytes(raw).find(b"\x50\x4b\x03\x04", cursor)
        if cursor < 0:
            break
        file_name_length = struct.unpack_from("<H", raw, cursor + 26)[0]
        base = cursor + 30
        if (file_name_length == len(name_bytes)
                and raw[base:base + len(name_bytes)] == name_bytes):
            crc_offset = cursor + 14
            wrong = struct.unpack_from("<I", raw, crc_offset)[0] ^ 0xFFFFFFFF
            struct.pack_into("<I", raw, crc_offset, wrong)
            patched += 1
        cursor += 1
    if patched != 2:
        raise AssertionError(
            f"expected central+local CRC fields for {entry_name}, got {patched}")
    path.write_bytes(bytes(raw))


def binding_keys(doc: dict[str, object]) -> set[str]:
    return {pruner._identity_key(binding["id"], "test")  # type: ignore[index]
            for binding in doc["bindings"]}  # type: ignore[index]


class JavaPrunerRegressions(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="ghcjvm-java-pruner-", dir="/tmp"))
        cls.classes = cls.work / "classes"
        cls.classes.mkdir()
        sources = sorted(str(path) for path in PRUNE_SRC.glob("*.java"))
        assert sources, f"no prune sources in {PRUNE_SRC}"
        proc = subprocess.run(
            ["javac", "-d", str(cls.classes), *sources],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            timeout=JAVA_TIMEOUT, cwd="/tmp",
        )
        assert proc.returncode == 0, proc.stderr.decode()

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.work, ignore_errors=True)

    def setUp(self) -> None:
        self.temp = tempfile.TemporaryDirectory(
            prefix="ghcjvm-java-pruner-case-", dir="/tmp")
        self.root = Path(self.temp.name)
        self.source = self.root / "program.jar"
        self.env = dict(os.environ)
        self.env["TMPDIR"] = str(self.root)

    def tearDown(self) -> None:
        self.temp.cleanup()

    def run_java(self, program: Path, out: Path,
                 digest: str) -> subprocess.CompletedProcess[bytes]:
        return subprocess.run(
            ["java", JAVA_HEAP, "-cp", str(self.__class__.classes),
             "ghcjvm.compiler.prune.Pruner",
             "--program", str(program), "--out", str(out),
             "--validated-sha256", digest],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            timeout=JAVA_TIMEOUT, cwd="/tmp", env=self.env,
        )

    def prune_python(self, source: Path, out: Path) -> dict[str, int | str]:
        digest = hashlib.sha256(source.read_bytes()).hexdigest()
        return pruner.prune_program_jar(
            source, out, validated_sha256=digest)

    def stray_staging_files(self, directory: Path, stem: str) -> list[str]:
        return [path.name for path in directory.iterdir()
                if path.name.startswith(f".{stem}.") and path.suffix == ".tmp"]

    def test_bad_crc_stored_unused_payload_refuses(self) -> None:
        write_jar(self.source, sample_entries(),
                  stored={"NATIVE/unused-stored.bin"})
        digest = hashlib.sha256(self.source.read_bytes()).hexdigest()
        corrupt_payload_byte(self.source, "NATIVE/unused-stored.bin")
        corrupted_digest = hashlib.sha256(self.source.read_bytes()).hexdigest()
        out = self.root / "pruned.jar"

        with self.assertRaisesRegex(pruner.PruneError, "corrupt ZIP payload"):
            pruner.prune_program_jar(
                self.source, self.root / "ref.jar",
                validated_sha256=corrupted_digest)

        proc = self.run_java(self.source, out, corrupted_digest)
        self.assertEqual(proc.returncode, 1, proc.stderr.decode())
        self.assertIn(b"metadata-prune: refused:", proc.stderr)
        self.assertIn(b"NATIVE/unused-stored.bin", proc.stderr)
        self.assertFalse(out.exists())
        self.assertEqual(self.stray_staging_files(self.root, "pruned.jar"), [])
        self.assertEqual(hashlib.sha256(self.source.read_bytes()).hexdigest(),
                         corrupted_digest)
        self.assertNotEqual(digest, corrupted_digest)

    def test_bad_crc_deflated_unused_payload_refuses(self) -> None:
        write_jar(self.source, sample_entries(),
                  stored={"NATIVE/unused-stored.bin"})
        corrupt_crc_field(self.source, "NATIVE/unused-deflated.bin")
        corrupted_digest = hashlib.sha256(self.source.read_bytes()).hexdigest()
        out = self.root / "pruned.jar"

        with self.assertRaisesRegex(pruner.PruneError, "corrupt ZIP payload"):
            pruner.prune_program_jar(
                self.source, self.root / "ref.jar",
                validated_sha256=corrupted_digest)

        proc = self.run_java(self.source, out, corrupted_digest)
        self.assertEqual(proc.returncode, 1, proc.stderr.decode())
        self.assertIn(b"metadata-prune: refused:", proc.stderr)
        self.assertIn(b"NATIVE/unused-deflated.bin", proc.stderr)
        self.assertFalse(out.exists())
        self.assertEqual(self.stray_staging_files(self.root, "pruned.jar"), [])

    def test_source_symlink_alias_refuses(self) -> None:
        write_jar(self.source, sample_entries())
        original = self.root / "original.jar"
        self.source.rename(original)
        before = original.read_bytes()
        digest = hashlib.sha256(before).hexdigest()
        alias = self.root / "alias.jar"
        try:
            alias.symlink_to(original.name)
        except (OSError, NotImplementedError) as exc:
            self.skipTest(f"symlinks unsupported: {exc}")

        with self.assertRaisesRegex(pruner.PruneError, "different paths"):
            pruner.prune_program_jar(
                alias, original, validated_sha256=digest)

        proc = self.run_java(alias, original, digest)
        self.assertEqual(proc.returncode, 1, proc.stderr.decode())
        self.assertIn(b"metadata-prune: refused:", proc.stderr)
        self.assertIn(b"different paths", proc.stderr)
        self.assertEqual(original.read_bytes(), before)

    def test_parent_dir_alias_refuses(self) -> None:
        real_dir = self.root / "real"
        real_dir.mkdir()
        original = real_dir / "original.jar"
        write_jar(original, sample_entries())
        before = original.read_bytes()
        digest = hashlib.sha256(before).hexdigest()
        alias_dir = self.root / "aliasdir"
        try:
            alias_dir.symlink_to(real_dir.name)
        except (OSError, NotImplementedError) as exc:
            self.skipTest(f"symlinks unsupported: {exc}")
        dest = alias_dir / "original.jar"

        with self.assertRaisesRegex(pruner.PruneError, "different paths"):
            pruner.prune_program_jar(
                original, dest, validated_sha256=digest)

        proc = self.run_java(original, dest, digest)
        self.assertEqual(proc.returncode, 1, proc.stderr.decode())
        self.assertIn(b"metadata-prune: refused:", proc.stderr)
        self.assertIn(b"different paths", proc.stderr)
        self.assertEqual(original.read_bytes(), before)

    def test_valid_prune_preserves_payloads_and_roots(self) -> None:
        write_jar(self.source, sample_entries(),
                  stored={"NATIVE/unused-stored.bin"})
        digest = hashlib.sha256(self.source.read_bytes()).hexdigest()
        ref_out = self.root / "ref.jar"
        java_out = self.root / "java.jar"
        self.prune_python(self.source, ref_out)

        proc = self.run_java(self.source, java_out, digest)
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        report = json.loads(proc.stdout.decode())
        self.assertEqual(report["program_sha256"], digest)

        before = read_entries(self.source)
        ref = read_entries(ref_out)
        actual = read_entries(java_out)
        self.assertEqual(entry_names(self.source), entry_names(java_out))
        self.assertEqual(entry_names(ref_out), entry_names(java_out))
        for name, payload in before.items():
            if not name.endswith(".link.json"):
                self.assertEqual(actual[name], payload, name)
        self.assertEqual(actual[pruner.ENTRY_PATH], before[pruner.ENTRY_PATH])
        self.assertEqual(actual["hs/main/Main.class"], before["hs/main/Main.class"])
        self.assertEqual(
            actual["hs/main/GHC/Internal/TopHandler.class"],
            before["hs/main/GHC/Internal/TopHandler.class"])

        main = json.loads(actual["hs/main/Main.link.json"])
        kept = {binding["id"]["name"] for binding in main["bindings"]}
        self.assertEqual(kept, {"main", "leaf", "static"})
        self.assertEqual(len(main["static_defs"]), 1)
        runtime = json.loads(
            actual["hs/main/GHC/Internal/TopHandler.link.json"])
        self.assertEqual(len(runtime["bindings"]), 1)
        self.assertEqual(
            runtime["bindings"][0]["id"]["name"], "flushStdHandles")

    def test_python_java_transformation_parity(self) -> None:
        write_jar(self.source, sample_entries(),
                  stored={"NATIVE/unused-stored.bin"})
        digest = hashlib.sha256(self.source.read_bytes()).hexdigest()
        ref_out = self.root / "ref.jar"
        java_out = self.root / "java.jar"
        ref_stats = self.prune_python(self.source, ref_out)

        proc = self.run_java(self.source, java_out, digest)
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        java_stats = json.loads(proc.stdout.decode())
        for key in ("modules", "original_bindings", "kept_bindings",
                    "original_static_defs", "kept_static_defs",
                    "program_sha256", "original_bytes"):
            self.assertEqual(java_stats[key], ref_stats[key], key)

        ref = read_entries(ref_out)
        actual = read_entries(java_out)
        self.assertEqual(sorted(ref), sorted(actual))
        for name in ref:
            if name.endswith(".link.json"):
                continue
            self.assertEqual(actual[name], ref[name], name)
        for name in ref:
            if not name.endswith(".link.json"):
                continue
            ref_doc = json.loads(ref[name])
            java_doc = json.loads(actual[name])
            self.assertEqual(set(ref_doc) - {"bindings", "static_defs"},
                             set(java_doc) - {"bindings", "static_defs"}, name)
            for key in set(ref_doc) - {"bindings", "static_defs"}:
                self.assertEqual(java_doc[key], ref_doc[key], f"{name}:{key}")
            self.assertEqual(binding_keys(java_doc), binding_keys(ref_doc), name)
            self.assertEqual(java_doc["static_defs"], ref_doc["static_defs"], name)


if __name__ == "__main__":
    unittest.main()
