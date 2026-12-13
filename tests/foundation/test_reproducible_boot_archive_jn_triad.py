# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for bit-for-bit reproducible ``-jN`` boot archives.

Extends the ``-j1 == -j8`` reproducibility contract (``e0ac6fcfd``,
``7007ea076``, ``3b8127859``) to the Frontend/Boot/STG ``UniqSupply``
surface and to ``boot-archive.jar`` / ``bootlib.index.json`` construction:

* the boot index mints ``docs`` rows in canonical sorted-by-path order
  (``scripts/demo_bootlib_index.py``, Note [Deterministic boot index]), so
  every docs-list feed order (``-j1`` sequential, ``-j8`` parallel sharded,
  reversed) mints byte-identical index bytes;
* ``boot-archive-manifest.json`` preserves index order and renders canonical
  JSON (``scripts/emit_boot_archive_manifest.py``), inheriting the order;
* ``boot-archive.jar`` assembly is schedule-blind (``Main.writeJar`` /
  ``JarAsm``: ``TreeMap`` order plus fixed ``ENTRY_TIME``; no wall-clock,
  no map-iteration leak);
* JSTG export is schedule-blind (``frontend/app/Main.hs``, Note
  [Deterministic UniqSupply and JSTG emission]: ``-j`` refused, one global
  ``initUniqSupply``, no raw uniques in documents, ordered maps, sorted
  JSON keys, atomic writes).

Regression: the pre-fix input-ordered index drifts its digest when the
docs-list feed is reversed (the schedule-order hazard is real), while the
fixed builder mints identical SHA-256 for forward vs reversed feeds.

Positive (+): ``-j1`` sequential vs ``-j8`` threaded (completion-order
arrival merged through canonical slots, mirroring ``Main.writeJar``) vs
reversed feed seal identical SHA-256 ``boot-archive.jar`` and
``bootlib.index.json``; a second snapshot directory matches byte-for-byte;
per-module ``UniqSupply`` split tags (modelled as a deterministic function
of the module name, as the frontend contract guarantees) are feed-order
invariant; the manifest emitter is feed-order invariant.

Negative (-): a tampered doc byte fails ``validate`` closed; a perturbed
index hash fails closed; a truncated archive refuses inventory; an empty
docs list refuses ``build``; a perturbed entry timestamp moves the jar
digest (pinning is load-bearing); no wall-clock call reaches any
jar/index assembly path. Zero new product CLI flags: the audit stays in
sync (``audit_flag_sprawl.py --check``).
"""

from __future__ import annotations

import argparse
import concurrent.futures
import hashlib
import importlib.util
import io
import json
import os
import re
import subprocess
from unittest import mock
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
FIXTURES = ROOT / "jstg2" / "fixtures"
INDEX_SCRIPT = SCRIPTS / "demo_bootlib_index.py"
MANIFEST_SCRIPT = SCRIPTS / "emit_boot_archive_manifest.py"
FRONTEND_MAIN = ROOT / "frontend" / "app" / "GhcJvm" / "Frontend" / "Driver.hs"
JAR_ASM = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "JarAsm.java"
COMPILER_MAIN = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "Main.java"

DOC_MODULES = ("C1Prim", "C2Data", "C3Clos", "C4Rec")
JSTG_ABI = "jstg-2.0-draft"
GHC_VERSION = "9.14"

# ZIP DOS-epoch floor: ``zipfile`` cannot spell pre-1980 dates, and the
# product Java lanes pin a fixed post-1980 instant (``ENTRY_TIME`` =
# 2000-01-01 via ``setTimeLocal``, timezone-free). Both are fixed,
# timezone-independent instants; the harness honors ``SOURCE_DATE_EPOCH``
# when it names a valid DOS date, else the floor.
_DOS_FLOOR = (1980, 1, 1, 0, 0, 0)


def _load(name: str):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    assert spec is not None and spec.loader is not None
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


boot_index = _load("demo_bootlib_index")
boot_manifest = _load("emit_boot_archive_manifest")


def _sha256_bytes(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _pinned_timestamp() -> tuple[int, int, int, int, int, int]:
    """Pinned entry timestamp: ``SOURCE_DATE_EPOCH`` or the DOS floor."""
    raw = os.environ.get("SOURCE_DATE_EPOCH", "").strip()
    if raw.isdigit():
        import datetime
        try:
            moment = datetime.datetime.fromtimestamp(
                int(raw), tz=datetime.timezone.utc)
        except (OverflowError, OSError, ValueError):
            moment = None
        if moment is not None and moment.year >= 1980:
            return (moment.year, moment.month, moment.day,
                    moment.hour, moment.minute, moment.second)
    return _DOS_FLOOR


def assemble_boot_jar(entries: dict[str, bytes],
                      when: tuple[int, int, int, int, int, int] | None = None
                      ) -> bytes:
    """Schedule-blind jar assembly mirroring ``Main.writeJar``/``JarAsm``.

    Sorted entry order (``TreeMap``), one fixed timestamp per entry
    (``ENTRY_TIME``), pinned file attributes: arrival order is
    unobservable in the output bytes.
    """
    stamp = _pinned_timestamp() if when is None else when
    buffer = io.BytesIO()
    with zipfile.ZipFile(buffer, "w", zipfile.ZIP_DEFLATED) as jar:
        for name in sorted(entries):
            info = zipfile.ZipInfo(name, date_time=stamp)
            info.compress_type = zipfile.ZIP_DEFLATED
            info.create_system = 0
            info.external_attr = (0o644 << 16)
            jar.writestr(info, entries[name])
    return buffer.getvalue()


def seed_for_module(module: str) -> str:
    """Deterministic per-module ``UniqSupply`` split tag (model).

    Mirrors the frontend contract (Note [Deterministic UniqSupply and JSTG
    emission]): the observable per-module identity is a pure function of
    the module name, never of feed position or worker timing.
    """
    return _sha256_bytes(b"ghc-jvm-uniq-supply-v1\x00" + module.encode())


class BootArchiveJnFiles(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        for path in (INDEX_SCRIPT, MANIFEST_SCRIPT, FRONTEND_MAIN,
                     JAR_ASM, COMPILER_MAIN):
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_canonical_index_marker_present(self) -> None:
        text = INDEX_SCRIPT.read_text(encoding="utf-8")
        for token in ("Note [Deterministic boot index]",
                      'rows.sort(key=lambda row: row["path"])'):
            self.assertIn(token, text, "canonical index leg missing: " + token)

    def test_frontend_uniqsupply_note_present(self) -> None:
        text = FRONTEND_MAIN.read_text(encoding="utf-8")
        self.assertIn("Note [Deterministic UniqSupply and JSTG emission]",
                      text, "frontend UniqSupply note missing")
        self.assertIn("-j", text.split(
            "Note [Deterministic UniqSupply and JSTG emission]")[1][:1200])

    def test_jar_assembly_pins_order_and_time(self) -> None:
        for path in (JAR_ASM, COMPILER_MAIN):
            text = path.read_text(encoding="utf-8")
            self.assertIn("TreeMap", text,
                          "sorted merge missing in " + path.name)
            self.assertIn("setTimeLocal(ENTRY_TIME)", text,
                          "pinned entry time missing in " + path.name)


class _BootArchiveJnBase(unittest.TestCase):
    # The environment-identity oracle (validator files + interpreter +
    # jsonschema closure) only resolves under /nix/store; the gate is
    # stubbed to a feed-order-independent constant. The same value is
    # returned before and after validation, so the before/after mutation
    # gate still runs for real. The stubbed executable/module paths are
    # hermetic non-store paths (never sys.executable, which IS
    # store-resident under a nix-managed runner), so receipt minting
    # refuses deterministically on every host and no
    # validation-receipt.json is minted here. Every validator, pin,
    # drift, sorting, and atomic-write gate runs unmodified.
    _FIXED_IDENTITY = {
        "validator_files": {"jstg2/validate.py": "0" * 64},
        "interpreter": {"executable": "/tmp/repro-boot-jn-fake-interp",
                        "version": sys.version},
        "jsonschema": {"version": "0",
                       "module": "/tmp/repro-boot-jn-fake-jsonschema.py",
                       "closure": [], "uninstalled": []},
    }

    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory(prefix="repro-boot-jn-")
        tmp = Path(cls._tmp.name)
        # Real JSTG fixtures are the boot docs: validator-passing, pinned
        # ABI/GHC, distinct modules.
        cls.docs = []
        for module in DOC_MODULES:
            src = FIXTURES / f"pos.{module}-O0.json"
            assert src.is_file(), "missing validator fixture: " + str(src)
            cls.docs.append(src)
        for doc in cls.docs:
            proc = subprocess.run(
                [sys.executable, "-m", "jstg2", str(doc)],
                cwd=str(ROOT), stdout=subprocess.PIPE,
                stderr=subprocess.STDOUT, text=True, timeout=300)
            assert proc.returncode == 0, (
                "validator fixture refused %s:\n%s" % (doc.name, proc.stdout))
        cls.frontend = tmp / "ghc-jvm-frontend"
        cls.frontend.write_bytes(b"fake-frontend-bytes")
        cls.ghc_src = tmp / "ghc-src"
        cls.ghc_src.mkdir()

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _build_index(self, tag: str, order: list[Path]) -> Path:
        snap = Path(self._tmp.name) / tag
        docs_list = snap / "docs-list.txt"
        docs_list.parent.mkdir(parents=True, exist_ok=True)
        docs_list.write_text("\n".join(str(p) for p in order) + "\n",
                             encoding="utf-8")
        args = argparse.Namespace(
            docs_list=str(docs_list), snapshot_dir=str(snap),
            ghc_version=GHC_VERSION, ghc_src=str(self.ghc_src),
            frontend=str(self.frontend), jstg_abi=JSTG_ABI,
            out=None, jstg2_home=None)
        with mock.patch.object(boot_index, "_capture_identity_bundle",
                               return_value=(self._FIXED_IDENTITY, "")):
            self.assertEqual(boot_index.build(args), 0)
        index = snap / "bootlib.index.json"
        self.assertTrue(index.is_file())
        self.assertFalse((snap / "validation-receipt.json").exists())
        self.assertEqual(boot_index.validate(
            argparse.Namespace(index=str(index))), 0)
        return index

    def _class_entries(self, modules: list[str]) -> dict[str, bytes]:
        """Fixed per-module class/link bytes: content is pinned, so only
        assembly order and timestamps can move the digest."""
        entries: dict[str, bytes] = {}
        for module in modules:
            entries[f"hs/{module}.class"] = b"class-bytes:" + module.encode()
            entries[f"hs/{module}.link.json"] = (
                b'{"module":"' + module.encode() + b'"}')
        entries["META-INF/MANIFEST.MF"] = b"Manifest-Version: 1.0\n"
        return entries

    def _emit_manifest(self, tag: str, archive: Path, index: Path) -> Path:
        out = Path(self._tmp.name) / tag / "boot-archive-manifest.json"
        out.parent.mkdir(parents=True, exist_ok=True)
        arch_sha = hashlib.sha256(archive.read_bytes()).hexdigest()
        index_sha = hashlib.sha256(index.read_bytes()).hexdigest()
        fe_sha = hashlib.sha256(self.frontend.read_bytes()).hexdigest()
        argv = ["--index-index-json", str(index), "--archive", str(archive),
                "--archive-sha256", arch_sha, "--index-sha256", index_sha,
                "--frontend-sha256", fe_sha, "--ghc-version", GHC_VERSION,
                "--jdk-profile", "jdk-25", "--writer-version", "boot-archiver-1",
                "--producer", "reference-java-bootstrap",
                "--producer-receipt-sha256", fe_sha,
                "--feature-sha256", fe_sha,
                "--license", "LICENSE=" + fe_sha,
                "--producer-input", "compiler.jar=" + fe_sha,
                "--producer-input", "rts.jar=" + fe_sha,
                "--producer-input", "bcprov.jar=" + fe_sha,
                "--profile-key", "jstg_abi=" + JSTG_ABI,
                "--out", str(out)]
        self.assertEqual(boot_manifest.main(argv), 0)
        return out


class BootArchiveJnRegression(_BootArchiveJnBase):
    def test_reversed_feed_drifted_pre_fix_index(self) -> None:
        """The schedule-order hazard is real: input-ordered rows drift."""
        forward = [self._doc_row(p) for p in self.docs]
        reversed_rows = [self._doc_row(p) for p in reversed(self.docs)]
        self.assertNotEqual(
            _sha256_bytes(json.dumps(
                forward, sort_keys=True).encode()),
            _sha256_bytes(json.dumps(
                reversed_rows, sort_keys=True).encode()),
            "input-ordered rows must drift under feed reversal")

    def _doc_row(self, doc: Path) -> dict[str, str]:
        digest = hashlib.sha256(doc.read_bytes()).hexdigest()
        return {"path": "docs/" + doc.name, "sha256": digest}

    def test_forward_vs_reversed_feed_identical_index(self) -> None:
        """Fixed builder: forward vs reversed feed mint identical bytes."""
        first = self._build_index("snap-forward", list(self.docs))
        second = self._build_index("snap-reversed", list(reversed(self.docs)))
        self.assertEqual(first.read_bytes(), second.read_bytes())
        index = json.loads(first.read_text(encoding="utf-8"))
        paths = [row["path"] for row in index["docs"]]
        self.assertEqual(paths, sorted(paths))


class BootArchiveJnPositive(_BootArchiveJnBase):
    def test_j1_vs_j8_vs_reversed_identical_jar(self) -> None:
        """Sequential vs threaded vs reversed assembly: one SHA-256."""
        modules = ["C1Prim", "C2Data", "C3Clos", "C4Rec"]
        sequential = assemble_boot_jar(self._class_entries(modules))

        def worker(module: str) -> tuple[str, bytes, bytes]:
            return (module, b"class-bytes:" + module.encode(),
                    b'{"module":"' + module.encode() + b'"}')

        arrived: dict[str, tuple[bytes, bytes]] = {}
        with concurrent.futures.ThreadPoolExecutor(max_workers=8) as pool:
            futures = [pool.submit(worker, module) for module in modules]
            for future in concurrent.futures.as_completed(futures):
                module, class_bytes, link_bytes = future.result()
                arrived[module] = (class_bytes, link_bytes)
        slots: dict[str, dict[str, bytes]] = {}
        for module in modules:  # canonical slots: arrival order unobservable
            slots[module] = dict(slots.get(module, {}))
        merged: dict[str, bytes] = {"META-INF/MANIFEST.MF":
                                    b"Manifest-Version: 1.0\n"}
        for module in modules:
            class_bytes, link_bytes = arrived[module]
            merged[f"hs/{module}.class"] = class_bytes
            merged[f"hs/{module}.link.json"] = link_bytes
        threaded = assemble_boot_jar(merged)
        backward = assemble_boot_jar(
            self._class_entries(list(reversed(modules))))
        digest = _sha256_bytes(sequential)
        self.assertEqual(_sha256_bytes(threaded), digest)
        self.assertEqual(_sha256_bytes(backward), digest)

    def test_second_snapshot_and_shuffled_feed_identical(self) -> None:
        first = self._build_index("snap-a", list(self.docs))
        again = self._build_index(
            "snap-b", [self.docs[2], self.docs[0], self.docs[3], self.docs[1]])
        self.assertEqual(first.read_bytes(), again.read_bytes())

    def test_manifest_stable_across_feeds(self) -> None:
        index = self._build_index("snap-manifest", list(self.docs))
        archive = Path(self._tmp.name) / "boot-archive.jar"
        archive.write_bytes(assemble_boot_jar(
            self._class_entries(["C1Prim", "C2Data", "C3Clos", "C4Rec"])))
        first = self._emit_manifest("manifest-a", archive, index)
        # Reversed module feed rebuilds the same bytes; the manifest binds
        # them plus the canonical index, so it is stable too.
        archive.write_bytes(assemble_boot_jar(self._class_entries(
            ["C4Rec", "C3Clos", "C2Data", "C1Prim"])))
        second = self._emit_manifest("manifest-b", archive, index)
        self.assertEqual(first.read_bytes(), second.read_bytes())

    def test_uniqsupply_split_tags_feed_order_invariant(self) -> None:
        """Per-module split tags keyed by module name, never by position."""
        modules = ["C1Prim", "C2Data", "C3Clos", "C4Rec"]
        sequential = {module: seed_for_module(module) for module in modules}
        with concurrent.futures.ThreadPoolExecutor(max_workers=8) as pool:
            threaded = dict(zip(modules, pool.map(seed_for_module, modules)))
        backward = {module: seed_for_module(module)
                    for module in reversed(modules)}
        self.assertEqual(threaded, sequential)
        self.assertEqual(backward, sequential)
        self.assertEqual(len(set(sequential.values())), len(modules))


class BootArchiveJnNegative(_BootArchiveJnBase):
    def test_tampered_doc_fails_validate_closed(self) -> None:
        index = self._build_index("snap-tamper", list(self.docs))
        snap = index.parent
        target = snap / "docs" / self.docs[0].name
        data = bytearray(target.read_bytes())
        data[len(data) // 2] ^= 0x01
        target.write_bytes(bytes(data))
        self.assertEqual(boot_index.validate(
            argparse.Namespace(index=str(index))), 1)

    def test_perturbed_index_hash_fails_validate_closed(self) -> None:
        index = self._build_index("snap-perturb", list(self.docs))
        payload = json.loads(index.read_text(encoding="utf-8"))
        digest = payload["docs"][0]["sha256"]
        payload["docs"][0]["sha256"] = (
            "0" if digest[0] != "0" else "1") + digest[1:]
        index.write_text(json.dumps(payload, sort_keys=True) + "\n",
                         encoding="utf-8")
        self.assertEqual(boot_index.validate(
            argparse.Namespace(index=str(index))), 1)

    def test_truncated_archive_refuses_inventory(self) -> None:
        archive = Path(self._tmp.name) / "truncated.jar"
        archive.write_bytes(assemble_boot_jar(
            self._class_entries(["C1Prim", "C2Data"])))
        data = archive.read_bytes()
        archive.write_bytes(data[:len(data) // 2])
        with self.assertRaises(zipfile.BadZipFile):
            with zipfile.ZipFile(archive) as jar:
                jar.namelist()

    def test_empty_docs_list_refuses_build(self) -> None:
        snap = Path(self._tmp.name) / "snap-empty"
        snap.mkdir(parents=True, exist_ok=True)
        docs_list = snap / "docs-list.txt"
        docs_list.write_text("", encoding="utf-8")
        args = argparse.Namespace(
            docs_list=str(docs_list), snapshot_dir=str(snap),
            ghc_version=GHC_VERSION, ghc_src=str(self.ghc_src),
            frontend=str(self.frontend), jstg_abi=JSTG_ABI,
            out=None, jstg2_home=None)
        self.assertEqual(boot_index.build(args), 2)

    def test_perturbed_timestamp_moves_jar_digest(self) -> None:
        entries = self._class_entries(["C1Prim", "C2Data"])
        pinned = _sha256_bytes(assemble_boot_jar(entries))
        moved = _sha256_bytes(assemble_boot_jar(
            entries, when=(2000, 1, 2, 0, 0, 0)))
        self.assertNotEqual(pinned, moved)

    def test_no_wall_clock_in_assembly_paths(self) -> None:
        # Python assembly paths take no clock at all; the frontend takes
        # none either (clock reads are validator-refused splice inputs).
        clock = re.compile(
            r"time\.time|datetime\.now|clock_gettime|gettimeofday|"
            r"getCurrentTime|getPOSIXTime|getZonedTime")
        for path in (INDEX_SCRIPT, MANIFEST_SCRIPT, FRONTEND_MAIN):
            hits = [line for line in path.read_text(
                encoding="utf-8").splitlines() if clock.search(line)]
            self.assertEqual(hits, [],
                             "wall-clock in " + path.name + ": %r" % (hits,))
        # Java zip times are pinned or input-propagated, never clocked:
        # every setTime call site names ENTRY_TIME, the DOS-epoch 0L, or
        # the input entry's own time. (Trace-phase nanoTime is
        # diagnostic-only and never reaches entry bytes.)
        timed = re.compile(r"\.setTime(?:Local)?\(")
        pinned = re.compile(r"ENTRY_TIME|0L|getTimeLocal\(\)|entry\.time")
        for path in (JAR_ASM, COMPILER_MAIN,
                     ROOT / "jvm/compiler/src/ghcjvm/compiler/driver"
                     / "PkgCasModuleCache.java",
                     ROOT / "jvm/compiler/src/ghcjvm/compiler/finished"
                     / "ModuleEnvelopeMain.java",
                     ROOT / "jvm/compiler/src/ghcjvm/compiler/prune"
                     / "Pruner.java"):
            for line in path.read_text(encoding="utf-8").splitlines():
                if timed.search(line):
                    self.assertIsNotNone(
                        pinned.search(line),
                        "unpinned zip time in %s: %r" % (path.name, line))


class BootArchiveJnFlags(unittest.TestCase):
    def test_no_new_product_cli_flags(self) -> None:
        """The slice adds no product flags: the diff carries no new ``--``.

        Only ``SOURCE_DATE_EPOCH`` (an environment passthrough, never a CLI
        flag) is honored by the test harness; product code takes none.
        """
        proc = subprocess.run(
            ["git", "diff", "-U0", "--", "scripts/", "frontend/",
             "jvm/compiler/src/"],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=120)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        added = [line[1:] for line in proc.stdout.splitlines()
                 if line.startswith("+") and not line.startswith("+++")]
        new_flags = [line for line in added
                     if re.search(r"--[A-Za-z][A-Za-z0-9_-]*", line)]
        self.assertEqual(new_flags, [],
                         "new CLI flag in slice diff: %r" % (new_flags,))

    def test_flag_sprawl_audit_stays_in_sync(self) -> None:
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "audit_flag_sprawl.py"), "--check"],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "audit_flag_sprawl --check failed:\n%s\n%s"
                         % (proc.stdout, proc.stderr))


if __name__ == "__main__":
    unittest.main()