#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Pure stdlib unit tests for scripts/emit_boot_archive_manifest.py.

Fixture-driven against tiny synthetic inputs (a minimal zip built with
zipfile, a tiny index JSON). No JVM, no GHC, no make. Runnable as::

    python3 -B tests/e2e/test_boot_archive_manifest_emit.py
"""

from __future__ import annotations

import json
import os
import subprocess
import sys
import tempfile
import unittest
import zipfile

SCRIPT = os.path.join(
    os.path.dirname(os.path.dirname(os.path.abspath(__file__))),
    "..",
    "scripts",
    "emit_boot_archive_manifest.py",
)
SCRIPT = os.path.normpath(SCRIPT)

SHA_A = "a" * 64
SHA_B = "b" * 64
SHA_C = "c" * 64
SHA_D = "d" * 64
SHA_E = "e" * 64
SHA_F = "f" * 64
SHA_R = "9" * 64
SHA_P_BCPROV = "1" * 64
SHA_P_COMPILER = "2" * 64
SHA_P_RTS = "3" * 64

#: Canonical key order: every object level sorts keys by code point, so
#: the top level is fully alphabetical (the Java discovery reader parses
#: canonical JSON only and refuses unsorted keys or any whitespace).
EXPECTED_KEY_ORDER = [
    "archive",
    "classes",
    "docs",
    "feature_manifest_sha256",
    "frontend_sha256",
    "index",
    "licenses",
    "link_metadata",
    "manifest",
    "producer",
    "producer_inputs",
    "producer_receipt_sha256",
    "profile",
    "toolchain",
    "writer_version",
]

#: Deliberately unsorted producer inputs: the emitter must sort by name.
PRODUCER_INPUT_ARGS = (
    "--producer-input",
    "rts.jar=" + SHA_P_RTS,
    "--producer-input",
    "compiler.jar=" + SHA_P_COMPILER,
    "--producer-input",
    "bcprov.jar=" + SHA_P_BCPROV,
)

EXPECTED_PRODUCER_INPUTS = [
    {"name": "bcprov.jar", "sha256": SHA_P_BCPROV},
    {"name": "compiler.jar", "sha256": SHA_P_COMPILER},
    {"name": "rts.jar", "sha256": SHA_P_RTS},
]


def paired_names(*stems: str, with_manifest: bool = True) -> list[str]:
    names: list[str] = []
    for stem in stems:
        names.append(stem + ".class")
        names.append(stem + ".link.json")
    if with_manifest:
        names.append("META-INF/MANIFEST.MF")
    # Deliberately unsorted: emitter must sort.
    return list(reversed(names))


def make_index(entries) -> str:
    return json.dumps({"docs": [{"path": p, "sha256": s} for p, s in entries]})


def make_zip(path: str, names) -> None:
    with zipfile.ZipFile(path, "w", zipfile.ZIP_STORED) as handle:
        for name in names:
            handle.writestr(name, b"class-bytes-" + name.encode("utf-8"))


def base_args(tmp: str, index_path: str, archive_path: str, extra=()) -> list[str]:
    return [
        sys.executable,
        "-B",
        SCRIPT,
        "--index-index-json",
        index_path,
        "--archive",
        archive_path,
        "--archive-sha256",
        SHA_A,
        "--index-sha256",
        SHA_B,
        "--frontend-sha256",
        SHA_C,
        "--ghc-version",
        "9.14.1",
        "--jdk-profile",
        "jdk25",
        "--writer-version",
        "setup-1",
        "--producer",
        "reference-java-bootstrap",
        "--producer-receipt-sha256",
        SHA_R,
        "--feature-sha256",
        SHA_D,
        "--license",
        "Zlib=" + SHA_E,
        "--license",
        "Apache-2.0=" + SHA_F,
        *PRODUCER_INPUT_ARGS,
        "--profile-key",
        "jdk=jdk25",
        "--profile-key",
        "ghc=9.14.1",
        "--out",
        os.path.join(tmp, "boot-archive-manifest.json"),
        *extra,
    ]


class EmitBootArchiveManifestTests(unittest.TestCase):
    def run_emit(self, args: list[str]) -> subprocess.CompletedProcess:
        return subprocess.run(args, capture_output=True, text=True)

    def test_positive_exact_manifest(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            index_path = os.path.join(tmp, "bootlib.index.json")
            archive_path = os.path.join(tmp, "bootlib.jar")
            with open(index_path, "w", encoding="utf-8", newline="\n") as handle:
                handle.write(make_index([("docs/A.hs", SHA_A), ("docs/B.hs", SHA_B)]))
            # Deliberately unsorted: emitter must sort.
            make_zip(archive_path, paired_names("com/example/Z", "a/B"))
            proc = self.run_emit(base_args(tmp, index_path, archive_path))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            out_path = os.path.join(tmp, "boot-archive-manifest.json")
            with open(out_path, "rb") as handle:
                raw = handle.read()
            # Canonical JSON: no whitespace outside strings and no
            # trailing newline, exactly what the Java discovery reader
            # (ghcjvm.rts.Json) parses.
            self.assertNotIn(b"\n", raw)
            self.assertNotIn(b"\r", raw)
            self.assertNotIn(b" ", raw)
            manifest = json.loads(raw.decode("utf-8"))
            self.assertEqual(list(manifest.keys()), EXPECTED_KEY_ORDER)
            self.assertEqual(manifest["manifest"], "boot-archive-manifest/2")
            self.assertEqual(
                manifest["archive"], {"path": archive_path, "sha256": SHA_A}
            )
            self.assertEqual(
                manifest["index"], {"path": index_path, "sha256": SHA_B}
            )
            # Docs keep index order (not sorted).
            self.assertEqual(
                manifest["docs"],
                [
                    {"path": "docs/A.hs", "sha256": SHA_A},
                    {"path": "docs/B.hs", "sha256": SHA_B},
                ],
            )
            # Classes sorted unique.
            self.assertEqual(
                manifest["classes"], ["a/B.class", "com/example/Z.class"]
            )
            # Linker metadata sorted by name, names only like classes.
            self.assertEqual(
                manifest["link_metadata"],
                ["a/B.link.json", "com/example/Z.link.json"],
            )
            # Producer inputs sorted by name though passed rts-first.
            self.assertEqual(manifest["producer_inputs"], EXPECTED_PRODUCER_INPUTS)
            # Licenses sorted by name though passed Zlib-first.
            self.assertEqual(
                manifest["licenses"],
                [
                    {"name": "Apache-2.0", "sha256": SHA_F},
                    {"name": "Zlib", "sha256": SHA_E},
                ],
            )
            self.assertEqual(
                manifest["producer"],
                {"kind": "reference-java-bootstrap", "bootstrap_only": True},
            )
            self.assertEqual(
                manifest["toolchain"],
                {"ghc_version": "9.14.1", "jdk_profile": "jdk25"},
            )
            self.assertEqual(manifest["writer_version"], "setup-1")
            self.assertEqual(manifest["frontend_sha256"], SHA_C)
            self.assertEqual(manifest["feature_manifest_sha256"], SHA_D)
            self.assertEqual(manifest["producer_receipt_sha256"], SHA_R)
            self.assertEqual(manifest["profile"], {"ghc": "9.14.1", "jdk": "jdk25"})
            self.assertNotIn("executable_entry", raw.decode("utf-8"))
            self.assertNotIn("main_class", raw.decode("utf-8"))

    def _refusal(self, zip_names, index_entries, extra_args=()) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            index_path = os.path.join(tmp, "bootlib.index.json")
            archive_path = os.path.join(tmp, "bootlib.jar")
            with open(index_path, "w", encoding="utf-8", newline="\n") as handle:
                handle.write(make_index(index_entries))
            make_zip(archive_path, zip_names)
            out_path = os.path.join(tmp, "boot-archive-manifest.json")
            argv = base_args(tmp, index_path, archive_path, extra_args)
            proc = self.run_emit(argv)
            self.assertEqual(proc.returncode, 2, proc.stdout)
            self.assertIn("refusing", proc.stderr)
            self.assertFalse(os.path.exists(out_path))

    def test_refuse_directory_entry(self) -> None:
        self._refusal(
            [*paired_names("a/B"), "com/example/"],
            [("docs/A.hs", SHA_A)],
        )

    def test_refuse_second_non_class_entry(self) -> None:
        self._refusal(
            [*paired_names("a/B"), "README.txt"],
            [("docs/A.hs", SHA_A)],
        )

    def test_refuse_bad_class_name_backslash(self) -> None:
        self._refusal(
            [*paired_names("a/B"), "com\\example\\A.class"],
            [("docs/A.hs", SHA_A)],
        )

    def test_refuse_empty_docs(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            index_path = os.path.join(tmp, "bootlib.index.json")
            archive_path = os.path.join(tmp, "bootlib.jar")
            with open(index_path, "w", encoding="utf-8", newline="\n") as handle:
                handle.write(make_index([]))
            make_zip(archive_path, paired_names("a/B"))
            argv = base_args(tmp, index_path, archive_path)
            proc = self.run_emit(argv)
            self.assertEqual(proc.returncode, 2)
            self.assertIn("refusing", proc.stderr)
            self.assertFalse(
                os.path.exists(os.path.join(tmp, "boot-archive-manifest.json"))
            )

    def test_refuse_duplicate_license(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            index_path = os.path.join(tmp, "bootlib.index.json")
            archive_path = os.path.join(tmp, "bootlib.jar")
            with open(index_path, "w", encoding="utf-8", newline="\n") as handle:
                handle.write(make_index([("docs/A.hs", SHA_A)]))
            make_zip(archive_path, paired_names("a/B"))
            out_path = os.path.join(tmp, "boot-archive-manifest.json")
            argv = [
                sys.executable,
                "-B",
                SCRIPT,
                "--index-index-json",
                index_path,
                "--archive",
                archive_path,
                "--archive-sha256",
                SHA_A,
                "--index-sha256",
                SHA_B,
                "--frontend-sha256",
                SHA_C,
                "--ghc-version",
                "9.14.1",
                "--jdk-profile",
                "jdk25",
                "--writer-version",
                "setup-1",
                "--producer",
                "native",
                "--producer-receipt-sha256",
                SHA_R,
                "--feature-sha256",
                SHA_D,
                "--license",
                "MIT=" + SHA_E,
                "--license",
                "MIT=" + SHA_F,
                *PRODUCER_INPUT_ARGS,
                "--profile-key",
                "jdk=jdk25",
                "--out",
                out_path,
            ]
            proc = self.run_emit(argv)
            self.assertEqual(proc.returncode, 2)
            self.assertIn("refusing", proc.stderr)
            self.assertFalse(os.path.exists(out_path))

    def test_nested_license_relative_path(self) -> None:
        # Source113 tree inventory: '/'-separated paths relative to the
        # license directory are accepted and sorted with basenames.
        with tempfile.TemporaryDirectory() as tmp:
            index_path = os.path.join(tmp, "bootlib.index.json")
            archive_path = os.path.join(tmp, "bootlib.jar")
            with open(index_path, "w", encoding="utf-8", newline="\n") as handle:
                handle.write(make_index([("docs/A.hs", SHA_A)]))
            make_zip(archive_path, paired_names("a/B"))
            proc = self.run_emit(
                base_args(
                    tmp,
                    index_path,
                    archive_path,
                    ("--license", "ghcjvm/LICENSE=" + SHA_D),
                )
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
            with open(
                os.path.join(tmp, "boot-archive-manifest.json"), encoding="utf-8"
            ) as handle:
                manifest = json.load(handle)
            self.assertEqual(
                manifest["licenses"],
                [
                    {"name": "Apache-2.0", "sha256": SHA_F},
                    {"name": "Zlib", "sha256": SHA_E},
                    {"name": "ghcjvm/LICENSE", "sha256": SHA_D},
                ],
            )

    def test_refuse_license_traversal(self) -> None:
        self._refusal(
            paired_names("a/B"),
            [("docs/A.hs", SHA_A)],
            ("--license", "../evil=" + SHA_E),
        )

    def test_refuse_license_absolute(self) -> None:
        self._refusal(
            paired_names("a/B"),
            [("docs/A.hs", SHA_A)],
            ("--license", "/etc/LICENSE=" + SHA_E),
        )

    def test_executable_entry_never_emitted(self) -> None:
        # No CLI flag can introduce these keys; assert the positive output
        # carries neither spelling.
        with tempfile.TemporaryDirectory() as tmp:
            index_path = os.path.join(tmp, "bootlib.index.json")
            archive_path = os.path.join(tmp, "bootlib.jar")
            with open(index_path, "w", encoding="utf-8", newline="\n") as handle:
                handle.write(make_index([("docs/A.hs", SHA_A)]))
            make_zip(archive_path, paired_names("a/B"))
            proc = self.run_emit(base_args(tmp, index_path, archive_path))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            with open(
                os.path.join(tmp, "boot-archive-manifest.json"), encoding="utf-8"
            ) as handle:
                text = handle.read()
            self.assertNotIn("executable_entry", text)
            self.assertNotIn("main_class", text)

    def test_refuse_unpaired_link(self) -> None:
        # A link entry without a same-stem class entry refuses.
        self._refusal(
            [*paired_names("a/B"), "orphan/C.link.json"],
            [("docs/A.hs", SHA_A)],
        )

    def test_refuse_unpaired_class(self) -> None:
        # A class entry without a same-stem link entry refuses.
        self._refusal(
            ["a/B.class", "a/B.link.json", "orphan/C.class", "META-INF/MANIFEST.MF"],
            [("docs/A.hs", SHA_A)],
        )

    def test_refuse_receipt_entry(self) -> None:
        # Bound archives are lane-free: installer receipts are never
        # silently admitted.
        self._refusal(
            [*paired_names("a/B"), "META-INF/ghcjvm/lowering-receipt.json"],
            [("docs/A.hs", SHA_A)],
        )

    def test_refuse_receipt_jstg_entry(self) -> None:
        self._refusal(
            [*paired_names("a/B"), "META-INF/ghcjvm/jstg.json"],
            [("docs/A.hs", SHA_A)],
        )

    def test_refuse_producer_input_unknown(self) -> None:
        self._refusal(
            paired_names("a/B"),
            [("docs/A.hs", SHA_A)],
            ("--producer-input", "evil.jar=" + SHA_A),
        )

    def test_refuse_producer_input_missing_one(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            index_path = os.path.join(tmp, "bootlib.index.json")
            archive_path = os.path.join(tmp, "bootlib.jar")
            with open(index_path, "w", encoding="utf-8", newline="\n") as handle:
                handle.write(make_index([("docs/A.hs", SHA_A)]))
            make_zip(archive_path, paired_names("a/B"))
            # Rebuild without the bcprov.jar pair (flag plus value).
            argv = base_args(tmp, index_path, archive_path)
            cleaned: list[str] = []
            idx = 0
            while idx < len(argv):
                if (
                    argv[idx] == "--producer-input"
                    and idx + 1 < len(argv)
                    and argv[idx + 1] == "bcprov.jar=" + SHA_P_BCPROV
                ):
                    idx += 2
                    continue
                cleaned.append(argv[idx])
                idx += 1
            proc = self.run_emit(cleaned)
            self.assertEqual(proc.returncode, 2, proc.stdout)
            self.assertIn("refusing", proc.stderr)
            self.assertFalse(
                os.path.exists(os.path.join(tmp, "boot-archive-manifest.json"))
            )

    def test_refuse_producer_input_duplicate(self) -> None:
        self._refusal(
            paired_names("a/B"),
            [("docs/A.hs", SHA_A)],
            ("--producer-input", "compiler.jar=" + SHA_P_COMPILER),
        )

    def test_refuse_bad_link_name_backslash(self) -> None:
        self._refusal(
            [*paired_names("a/B"), "bad\\name.link.json"],
            [("docs/A.hs", SHA_A)],
        )

    def test_refuse_bad_link_name_absolute(self) -> None:
        self._refusal(
            [*paired_names("a/B"), "/abs/B.link.json"],
            [("docs/A.hs", SHA_A)],
        )

    def test_refuse_bad_link_name_traversal(self) -> None:
        self._refusal(
            [*paired_names("a/B"), "a/../evil.link.json"],
            [("docs/A.hs", SHA_A)],
        )


if __name__ == "__main__":
    unittest.main()
