#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Baseline-anchor acceptance comparisons (lane 4, read-only).

Byte-level checks against previously recorded anchors; performs no
compiles, no runs, no sandbox launches, and no network access:

1. manifest hash re-verification: every file listed in
   ``out/assembled-build-20261017/artifact-map.json`` re-hashes to its
   recorded sha256;
2. jar entry classes vs RTS jar bytes: ``ghcjvm/rts/**.class`` entries in
   the retained ``ScalarConsumer.jar`` are byte-identical to the same
   entries in the ``.build/jvm`` RTS jar;
3. recorded outputs vs carried natives: recorded JVM/native stdout bytes
   in ``out/jstg-scalar-control-bound-20261016`` agree with each other
   and with the scalar-control expectations;
4. retained-jar anchor identity: the retained jar's entry record and
   manifest are the accepted scalar values.

Any absent input is a loud skip, never a failure: absence establishes
nothing about acceptance.
"""
from __future__ import annotations

import hashlib
import json
import os
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

ARTIFACT_MAP = Path(os.environ.get(
    "BASELINE_ARTIFACT_MAP",
    str(ROOT / "out/assembled-build-20261017/artifact-map.json")))
RECORDED_DIR = Path(os.environ.get(
    "BASELINE_RECORDED_DIR",
    str(ROOT / "out/jstg-scalar-control-bound-20261016")))
RETAINED_JAR = Path(os.environ.get(
    "BASELINE_SCALAR_JAR", "/tmp/scalar-accept/ScalarConsumer.jar"))

ENTRY_PATH = "META-INF/ghcjvm/entry.json"
EXPECTED_ENTRY = {
    "declaring_module": "Main",
    "entry": {"entity": "binding", "module": ":Main", "name": "main",
              "ns": "v", "unit": "main"},
    "io": True, "schema": 1,
}
EXPECTED_OUTPUTS = (b"jstg-only scalar\n1\n",
                    b"jstg-only scalar\n3\nalpha\nbeta\n")


def sha256_file(path: Path) -> str:
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


def files_table(document) -> dict[str, str]:
    """Accept the bindings-style {files: {path: sha}} or artifact rows."""
    if isinstance(document, dict):
        files = document.get("files")
        if isinstance(files, dict) and files:
            return {str(k): str(v) for k, v in files.items()}
        for key in ("artifacts", "entries", "outputs"):
            rows = document.get(key)
            if isinstance(rows, list) and rows:
                table = {}
                for row in rows:
                    if isinstance(row, dict) and row.get("path") and row.get("sha256"):
                        table[str(row["path"])] = str(row["sha256"])
                if table:
                    return table
    return {}


def find_rts_jar(artifact_map: Path | None) -> Path | None:
    override = os.environ.get("BASELINE_RTS_JAR")
    if override:
        candidate = Path(override)
        return candidate if candidate.is_file() else None
    if artifact_map is not None and artifact_map.is_file():
        try:
            table = files_table(json.loads(artifact_map.read_bytes()))
        except (ValueError, UnicodeDecodeError):
            table = {}
        for hint in ("rts_jar", "rts", "rts_classes", "compiler_rts"):
            if hint in table and Path(table[hint]).is_file():
                return Path(table[hint])
        for name in table:
            lowered = name.lower()
            if lowered.endswith(".jar") and "rts" in lowered \
                    and Path(name).is_file():
                return Path(name)
    build_jvm = ROOT / ".build/jvm"
    if build_jvm.is_dir():
        jars = sorted(build_jvm.glob("*.jar"))
        rts = [p for p in jars if "rts" in p.name.lower()]
        if len(rts) == 1:
            return rts[0]
        if jars:
            return None  # Ambiguous without the artifact map; skip loudly.
    return None


class BaselineAnchorCompare(unittest.TestCase):
    maxDiff = 4096

    def test_manifest_hash_reverification(self):
        if not ARTIFACT_MAP.is_file():
            self.skipTest(
                f"SKIP (NOT ACCEPTANCE): missing artifact map: {ARTIFACT_MAP}")
        try:
            document = json.loads(ARTIFACT_MAP.read_bytes())
        except (ValueError, UnicodeDecodeError) as exc:
            self.fail(f"artifact map is not valid JSON: {ARTIFACT_MAP}: {exc}")
        table = files_table(document)
        if not table:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): artifact map carries no "
                f"{{files: {{path: sha256}}}} or artifact rows: {ARTIFACT_MAP}")
        missing = [n for n in table if not Path(n).is_file()]
        if missing:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): artifact-map inputs absent: "
                + ", ".join(missing))
        mismatches = []
        for name in sorted(table):
            actual = sha256_file(Path(name))
            if actual != table[name]:
                mismatches.append(f"{name}: map={table[name]} disk={actual}")
        self.assertEqual(mismatches, [],
                         "artifact-map hash mismatches:\n" + "\n".join(mismatches))

    def test_jar_entry_classes_vs_rts_jar_bytes(self):
        if not RETAINED_JAR.is_file():
            self.skipTest(
                f"SKIP (NOT ACCEPTANCE): missing retained jar: {RETAINED_JAR}")
        rts_jar = find_rts_jar(ARTIFACT_MAP if ARTIFACT_MAP.is_file() else None)
        if rts_jar is None:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): no RTS jar: set BASELINE_RTS_JAR or "
                "provide .build/jvm with an artifact map")
        with zipfile.ZipFile(RETAINED_JAR) as retained, \
                zipfile.ZipFile(rts_jar) as rts:
            retained_names = {n for n in retained.namelist()
                              if n.startswith("ghcjvm/rts/") and n.endswith(".class")}
            rts_names = {n for n in rts.namelist()
                         if n.startswith("ghcjvm/rts/") and n.endswith(".class")}
            shared = sorted(retained_names & rts_names)
            if not shared:
                self.skipTest(
                    "SKIP (NOT ACCEPTANCE): no shared ghcjvm/rts/ class "
                    f"entries between {RETAINED_JAR.name} and {rts_jar.name}")
            differing = [n for n in shared
                         if retained.read(n) != rts.read(n)]
            self.assertEqual(
                differing, [],
                f"RTS class bytes differ ({len(differing)}/{len(shared)} "
                f"shared entries):\n" + "\n".join(differing[:20]))
            if ENTRY_PATH in retained.namelist() and ENTRY_PATH in rts.namelist():
                self.assertEqual(retained.read(ENTRY_PATH), rts.read(ENTRY_PATH),
                                 "entry.json differs between jars")

    def test_recorded_outputs_vs_carried_natives(self):
        if not RECORDED_DIR.is_dir():
            self.skipTest(
                f"SKIP (NOT ACCEPTANCE): missing recorded dir: {RECORDED_DIR}")
        # Pair ONLY same-index run-stdout blobs: <dir>/native-run-N.stdout
        # vs <dir>/jvm-run-N.stdout. Name-substring zipping across stages
        # (compile/frontend/validator/version logs) is a false pairing and
        # is refused here: unpairable blobs never compare.
        import re
        run_re = re.compile(r"^(native|jvm)-run-(\d+)\.stdout\.bin$")
        natives: dict[tuple[str, str], Path] = {}
        jvms: dict[tuple[str, str], Path] = {}
        for blob in RECORDED_DIR.rglob("*.bin"):
            match = run_re.match(blob.name)
            if not match:
                continue
            key = (str(blob.parent), match.group(2))
            (natives if match.group(1) == "native" else jvms)[key] = blob
        pairs = sorted(set(natives) & set(jvms))
        if not pairs:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): no native-run-N/jvm-run-N stdout "
                f"pairs in {RECORDED_DIR}")
        for key in pairs:
            native_blob, jvm_blob = natives[key], jvms[key]
            self.assertEqual(jvm_blob.read_bytes(), native_blob.read_bytes(),
                             f"recorded differential: {jvm_blob} vs "
                             f"{native_blob}")
            self.assertIn(jvm_blob.read_bytes(), EXPECTED_OUTPUTS,
                          f"recorded bytes outside scalar-control contract: "
                          f"{jvm_blob}")
            for err_name in (str(native_blob)[:-len("stdout.bin")] + "stderr.bin",
                             str(jvm_blob)[:-len("stdout.bin")] + "stderr.bin"):
                err = Path(err_name)
                if err.is_file():
                    self.assertEqual(err.read_bytes(), b"",
                                     f"recorded stderr not empty: {err}")

    def test_retained_jar_anchor_identity(self):
        if not RETAINED_JAR.is_file():
            self.skipTest(
                f"SKIP (NOT ACCEPTANCE): missing retained jar: {RETAINED_JAR}")
        with zipfile.ZipFile(RETAINED_JAR) as archive:
            entry_bytes = archive.read(ENTRY_PATH)
            self.assertEqual(json.loads(entry_bytes), EXPECTED_ENTRY,
                             "retained jar entry record is not the accepted scalar entry")
            manifest = archive.read("META-INF/MANIFEST.MF")
            self.assertIn(b"Main-Class: ghcjvm.rts.JarMain", manifest)


if __name__ == "__main__":
    unittest.main()
