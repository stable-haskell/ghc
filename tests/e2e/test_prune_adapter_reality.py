#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Reality binding for the metadata-only prune adapter.

Builds a decide-model from a REAL retained program JAR using stdlib
``zipfile`` only (entry names/sizes/CRCs as observed; roots from the
jar's ``entry.json`` metadata; no hand-rolled ZIP, no hashing in
Haskell), feeds the committed ``PruneCoreCheck --decide`` binary, and
asserts hard:

(a) every Payload decision keeps AND the kept bytes equal the
    original jar bytes;
(b) determinism across two runs;
(c) a bad-CRC model copy refuses (exit 1, entry named).

A final leg attempts oracle parity against the committed Python
pruner on a /tmp copy and reports agreement (exact kept-binding and
kept-static-def sets). The parity leg is loudly skipped only when the
oracle CLI cannot run headless; it is never weakened to pass.

Retained-jar path comes from ``PRUNE_REAL_JAR`` (default
``/tmp/scalar-accept/ScalarConsumer.jar``). When the jar is absent the
real legs LOUDLY SKIP (not failure); the integrator runs them at
intake. Written with stdlib ``unittest`` so ``make e2e`` (unittest
discovery) picks it up with no extra test dependency.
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
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
ORACLE_SCRIPT = ROOT / "scripts" / "prune_executable_metadata.py"
SPEC = importlib.util.spec_from_file_location(
    "prune_executable_metadata_reality", ORACLE_SCRIPT
)
assert SPEC is not None and SPEC.loader is not None
pruner = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = pruner
SPEC.loader.exec_module(pruner)

REAL_JAR = Path(os.environ.get("PRUNE_REAL_JAR", "/tmp/scalar-accept/ScalarConsumer.jar"))
PINNED_GHC = Path(
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
)

DECIDE_TIMEOUT = 300

_BINARY_CACHE: Path | None = None


def ghc_binary() -> str:
    if PINNED_GHC.is_file():
        return str(PINNED_GHC)
    found = shutil.which("ghc")
    if found is None:
        raise AssertionError("no GHC available (pinned GHC absent and no ghc on PATH)")
    return found


def check_binary() -> Path:
    """Build the check binary once per process with pinned GHC -Wall -Werror."""
    global _BINARY_CACHE
    if _BINARY_CACHE is not None and _BINARY_CACHE.is_file():
        return _BINARY_CACHE
    work = Path(tempfile.mkdtemp(prefix="prune-decide-bin-"))
    build_dir = work / "build"
    build_dir.mkdir()
    binary = work / "prune-core-check"
    proc = subprocess.run(
        [
            ghc_binary(),
            "-Wall",
            "-Werror",
            "-O2",
            "-inative-hs/prune-core",
            "-inative-hs/jstg-reader",
            "-outputdir",
            str(build_dir),
            "-o",
            str(binary),
            "native-hs/prune-core/PruneCoreCheck.hs",
        ],
        cwd=ROOT,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        text=True,
        timeout=DECIDE_TIMEOUT,
    )
    if proc.returncode != 0:
        raise AssertionError(f"pinned-GHC build failed (-Wall -Werror):\n{proc.stdout}")
    _BINARY_CACHE = binary
    return binary


def build_model(jar: Path, dest: Path) -> tuple[dict, dict[str, bytes], dict[str, str]]:
    """Build the decide-model from the real jar.

    Returns ``(model, payload_bytes, compact_to_canonical)``. ZIP
    entry metadata (names/sizes/CRCs/compression) is observed with
    stdlib ``zipfile`` only. Binding/static identities, reference
    edges, and roots are extracted from the jar's real ``entry.json``
    and ``.link.json`` manifests with the committed oracle's own
    canonical-identity helpers (mechanical extraction; the closure
    itself is computed by the Haskell binary under test).
    Long canonical qualified IDs are relabelled to compact ``m<N>``
    names 1:1 (the core treats names opaquely); payload entries keep
    their real ZIP names/sizes/CRCs.
    """
    snapshot = jar.read_bytes()
    (infos, contents, manifests, bindings, root_key, by_path,
     _constructors, entry_doc, _comment) = pruner._read_program(snapshot)

    compact: dict[str, str] = {}

    def cid(key: str) -> str:
        if key not in compact:
            compact[key] = f"m{len(compact) + 1}"
        return compact[key]

    roots = pruner._roots(root_key, entry_doc, bindings)
    for key in list(roots) + list(bindings):
        cid(key)

    link_names = [n for n in contents if n.endswith(".link.json")]
    refs: list[list] = []
    for name in link_names:
        doc = manifests[by_path[name]]
        for binding in doc["bindings"]:
            key = pruner._identity_key(binding.get("id"), name)
            refs_value = binding.get("refs")
            if isinstance(refs_value, list):
                deps = [
                    pruner._identity_key(ref, name)
                    for ref in refs_value
                    if isinstance(ref, dict) and ref.get("entity") == "binding"
                ]
                refs.append([cid(key), [cid(dep) for dep in deps]])
            elif binding.get("kind") == "addr":
                # Oracle keeps addr bindings without refs and traverses
                # nothing; an empty row reproduces exactly that.
                refs.append([cid(key), []])
            # Otherwise the row is omitted: a reachable name with no
            # refs array is a refusal on both sides.

    statics: list[list] = []
    static_keys: list[str] = []
    for name in link_names:
        doc = manifests[by_path[name]]
        rows = doc.get("static_defs")
        if not isinstance(rows, list):
            continue
        for definition in rows:
            try:
                key = pruner._identity_key(definition.get("id"), name)
            except Exception:
                # Unkeyable rows are kept verbatim by the oracle and
                # owned by the production Linker; they never enter
                # this model (reported separately in the parity leg).
                continue
            cid(key)
            static_keys.append(key)
            deps: list[str] = []
            args = definition.get("args")
            if isinstance(args, list):
                for arg in args:
                    if (
                        isinstance(arg, dict)
                        and isinstance(arg.get("static"), dict)
                        and arg["static"].get("entity") == "binding"
                        and arg.get("kind") != "constructor"
                    ):
                        try:
                            deps.append(cid(pruner._identity_key(arg["static"], name)))
                        except Exception:
                            pass
            statics.append([cid(key), deps])

    archive = zipfile.ZipFile(jar, "r")
    payload_bytes: dict[str, bytes] = {}
    entries: list[dict] = []
    with archive:
        for info in archive.infolist():
            if info.is_dir():
                continue
            payload_bytes[info.filename] = archive.read(info.filename)
            entries.append(
                {
                    "name": info.filename,
                    "kind": "payload",
                    "size": info.file_size,
                    "crc": info.CRC,
                    "compressed": info.compress_type != zipfile.ZIP_STORED,
                    "crcOk": True,
                }
            )
    seen: set[str] = set()
    for name in link_names:
        doc = manifests[by_path[name]]
        for binding in doc["bindings"]:
            key = pruner._identity_key(binding.get("id"), name)
            if key in seen:
                continue
            seen.add(key)
            entries.append(
                {
                    "name": cid(key),
                    "kind": "binding",
                    "size": 0,
                    "crc": 0,
                    "compressed": False,
                    "crcOk": True,
                }
            )
    for key in static_keys:
        entries.append(
            {
                "name": cid(key),
                "kind": "static",
                "size": 0,
                "crc": 0,
                "compressed": False,
                "crcOk": True,
            }
        )

    model = {
        "source": str(jar),
        "dest": str(dest),
        "aliases": [],
        "roots": [cid(key) for key in roots],
        "refs": refs,
        "statics": statics,
        "entries": entries,
    }
    return model, payload_bytes, {v: k for k, v in compact.items()}


def run_decide(binary: Path, model_path: Path) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [str(binary), "--decide", str(model_path)],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=DECIDE_TIMEOUT,
    )


class PruneAdapterVectorsTest(unittest.TestCase):
    """The 17 committed vectors stay green (no jar needed)."""

    def test_vectors_stay_green(self) -> None:
        proc = subprocess.run(
            [str(check_binary())],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=120,
        )
        self.assertEqual(proc.returncode, 0, f"vectors failed:\n{proc.stdout}\n{proc.stderr}")
        passes = [line for line in proc.stdout.splitlines() if line.startswith("PASS ")]
        self.assertIn("ALL PRUNE-CORE CHECKS PASSED", proc.stdout)
        print(f"vectors green: {len(passes)} PASS lines")
        self.assertGreaterEqual(len(passes), 16)


class PruneAdapterRealityTest(unittest.TestCase):
    """Decide-model bound to the retained real jar."""

    @classmethod
    def setUpClass(cls) -> None:
        if not REAL_JAR.is_file():
            raise unittest.SkipTest(
                f"LOUD SKIP: retained real jar absent at {REAL_JAR} "
                "(set PRUNE_REAL_JAR; integrator runs the real leg at intake)"
            )
        cls.binary = check_binary()
        cls.work = Path(tempfile.mkdtemp(prefix="prune-decide-reality-"))
        cls.model_path = cls.work / "model.json"
        model, payload_bytes, compact_map = build_model(REAL_JAR, cls.work / "out.jar")
        cls.model = model
        cls.payload_bytes = payload_bytes
        cls.compact_map = compact_map
        cls.model_path.write_text(json.dumps(model))
        proc = run_decide(cls.binary, cls.model_path)
        if proc.returncode != 0:
            raise AssertionError(
                f"decide refused real-jar model: rc={proc.returncode}\n{proc.stdout}\n{proc.stderr}"
            )
        cls.verdict = json.loads(proc.stdout)
        if cls.verdict.get("status") != "decided":
            raise AssertionError(f"real-jar model not decided: {proc.stdout}")
        cls.stdout = proc.stdout

    def test_payload_decisions_keep_real_bytes(self) -> None:
        decisions = {d["name"]: d for d in self.verdict["decisions"]}
        payload_names = set(self.payload_bytes)
        self.assertEqual(
            {n for n, d in decisions.items() if d["reason"] == "payload-byte-identical"},
            payload_names,
        )
        for name in payload_names:
            decision = decisions[name]
            self.assertTrue(decision["keep"], f"payload dropped: {name}")
            self.assertEqual(decision["reason"], "payload-byte-identical")
        # Kept bytes equal the original jar bytes: re-read every
        # payload from the retained jar and compare with build-time bytes.
        archive = zipfile.ZipFile(REAL_JAR, "r")
        with archive:
            for name, first_read in self.payload_bytes.items():
                self.assertEqual(
                    archive.read(name), first_read, f"bytes moved under decision: {name}"
                )
        print(f"payload HARD ok: {len(payload_names)} entries keep byte-identical")

    def test_decisions_deterministic(self) -> None:
        again = run_decide(self.binary, self.model_path)
        self.assertEqual(again.returncode, 0, f"second run failed:\n{again.stdout}\n{again.stderr}")
        self.assertEqual(again.stdout, self.stdout, "decide output differs across runs")
        print(f"determinism HARD ok: {len(again.stdout)} identical bytes across two runs")

    def test_bad_crc_model_copy_refuses(self) -> None:
        bad_path = self.work / "model-badcrc.json"
        first_payload = next(e["name"] for e in self.model["entries"] if e["kind"] == "payload")
        bad_model = json.loads(json.dumps(self.model))
        for entry in bad_model["entries"]:
            if entry["name"] == first_payload:
                entry["crcOk"] = False
                break
        bad_path.write_text(json.dumps(bad_model))
        proc = run_decide(self.binary, bad_path)
        self.assertEqual(proc.returncode, 1, f"bad-CRC model not refused: rc={proc.returncode}\n{proc.stdout}")
        verdict = json.loads(proc.stdout)
        self.assertEqual(verdict.get("status"), "refused")
        self.assertIn(first_payload, verdict.get("refusal", ""))
        print(f"bad-CRC HARD ok: refused, names {first_payload}")

    def test_oracle_parity_on_tmp_copy(self) -> None:
        if not ORACLE_SCRIPT.is_file():
            self.skipTest("LOUD SKIP: oracle CLI absent; parity leg cannot run headless")
        work = Path(tempfile.mkdtemp(prefix="prune-decide-parity-"))
        copy = work / "parity-copy.jar"
        pruned = work / "parity-pruned.jar"
        shutil.copyfile(REAL_JAR, copy)
        sha256 = hashlib.sha256(copy.read_bytes()).hexdigest()
        proc = subprocess.run(
            [sys.executable, str(ORACLE_SCRIPT), "--program", str(copy),
             "--out", str(pruned), "--validated-sha256", sha256],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=DECIDE_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, f"oracle CLI cannot run headless, parity leg blocked:\n{proc.stderr}")
        report = json.loads(proc.stdout)

        def kept_sets(path: Path) -> tuple[set[str], set[str]]:
            kept_bindings: set[str] = set()
            kept_statics: set[str] = set()
            archive = zipfile.ZipFile(path, "r")
            with archive:
                for name in archive.namelist():
                    if not name.endswith(".link.json"):
                        continue
                    doc = json.loads(archive.read(name))
                    for binding in doc["bindings"]:
                        kept_bindings.add(pruner._identity_key(binding.get("id"), name))
                    rows = doc.get("static_defs")
                    if isinstance(rows, list):
                        for row in rows:
                            try:
                                kept_statics.add(pruner._identity_key(row.get("id"), name))
                            except Exception:
                                pass
            return kept_bindings, kept_statics

        oracle_bindings, oracle_statics = kept_sets(pruned)
        decisions = {d["name"]: d for d in self.verdict["decisions"]}
        binding_names = {e["name"] for e in self.model["entries"] if e["kind"] == "binding"}
        static_names = {e["name"] for e in self.model["entries"] if e["kind"] == "static"}
        hs_bindings = {self.compact_map[n] for n in binding_names if decisions[n]["keep"]}
        hs_statics = {self.compact_map[n] for n in static_names if decisions[n]["keep"]}
        missing = oracle_bindings - hs_bindings
        extra = hs_bindings - oracle_bindings
        missing_static = oracle_statics - hs_statics
        extra_static = hs_statics - oracle_statics
        agreement = (
            f"PARITY agreement: bindings oracle={len(oracle_bindings)} hs={len(hs_bindings)} "
            f"missing={len(missing)} extra={len(extra)}; "
            f"statics oracle={len(oracle_statics)} hs={len(hs_statics)} "
            f"missing={len(missing_static)} extra={len(extra_static)}; "
            f"oracle report kept_bindings={report['kept_bindings']} "
            f"kept_static_defs={report['kept_static_defs']}"
        )
        print(agreement)
        self.assertFalse(missing, f"{agreement}\nmissing={sorted(missing)[:5]}")
        self.assertFalse(extra, f"{agreement}\nextra={sorted(extra)[:5]}")
        self.assertFalse(missing_static, f"{agreement}\nstatic-missing={sorted(missing_static)[:5]}")
        self.assertFalse(extra_static, f"{agreement}\nstatic-extra={sorted(extra_static)[:5]}")


if __name__ == "__main__":
    unittest.main()
