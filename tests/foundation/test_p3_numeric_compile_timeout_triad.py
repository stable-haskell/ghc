# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the P3 numeric COMPILE_TIMEOUT link-lane boot-recompile stall.

``docs/reports/testsuite-pixel-normal.json`` carries
``FAIL:COMPILE_TIMEOUT`` on the ``jvm-temurin`` matrices (normal,
optasm, O2) for ``numeric/should_run`` ``CarryOverflow``,
``FloatFnInverses``, ``IntegerToFloat``, ``NumDecimals`` and ``T10011``
-- every one ``PASS`` on the stock ``runtests:stock-ghc-9.14.1:normal``
oracle, so the programs are healthy and the stall is structural to
the JVM link lane. The TH triad's sampling measured it: the frontend
export is fast and the user document alone compiles in ~0.5s, but
the link lane recompiles all 207 immutable boot documents per test
(~90s single-threaded codegen against the 30s per-test deadline).

The validation memo (numeric/rts triad) and the buffered assembly
sink (codegen triad) removed two smaller link costs; recompiling the
pinned boot snapshot remains. The fix reuses a bound prebuilt boot
archive on the link lane (``Note [Bound boot archive reuse]`` in
``jvm/compiler/src/ghcjvm/compiler/driver/BootArchive.java``): when
the install tree ships ``share/ghc-jvm/boot-archive.jar`` plus its
``.sha256`` and ``-manifest.json`` bound to the snapshot index and
the producing toolchain, the link lane compiles only the fresh user
documents (the boot snapshot travels as reference-only ``--ref-doc``
inputs, exactly like the compile-only lane) and the assembly merges
the prebuilt boot classes under the first program's entry record.
Every binding check (archive hash, manifest version, snapshot index
hash, every producer tool hash) is fail-open to the ordinary full
compile: a stale or tampered artifact costs wall time, never
correctness, and no deadline is touched. The change is general
(``INV-QUAL-006``): no benchmark-name, symbol, or suite special
casing, no new user-facing flag, and the single-program argv shape
stays byte-identical.

Regression leg: the discover binding (all four checks or absent),
the link-lane fallback to the ordinary full compile, the
byte-identical single-program argv, the ``--require-entry`` default,
and the five pinned stock-PASS / JVM-timeout sample rows.

Positive (+) legs: a bound archive is discovered; the thin
user-only numeric compile finishes in seconds (measured ~1.8s wall
against the 30s deadline, 10x headroom bound); the merged assembly
carries the entry record plus both user and boot classes; the
``compiler_argv`` link/legacy shapes.

Negative (-) legs: every tampered binding (jar bytes, manifest
version, index, producer hash, missing sha record) resolves to
absent; a second entry record, a duplicate class across merged
jars, and an entryless first jar refuse (exit 1) with nothing
published.
"""

import hashlib
import importlib.util as _ilu
import json
import os
import shutil
import subprocess
import sys as _sys
import tempfile
import time
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
BOOT_ARCHIVE = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
                / "driver" / "BootArchive.java")
PIPELINE = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
            / "driver" / "DriverPipeline.java")
ASSEMBLE = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
            / "compiler" / "AssembleExecutable.java")
DRIVER_PY = REPO / "scripts" / "ghc_jvm.py"
PIXEL = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"

COMPILER_CLASSES = REPO / ".build" / "jvm" / "compiler"
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"
VALIDATOR_CLASSES = REPO / ".build" / "jvm" / "validator"
COMPILER_JAR = REPO / ".build" / "jvm" / "ghc-jvm-compiler.jar"
RTS_JAR = REPO / ".build" / "jvm" / "ghc-jvm-rts.jar"
BCPROV = REPO / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
SNAPSHOT = REPO / ".build" / "boot-archive-triage"

# Pinned defect population: healthy on stock, COMPILE_TIMEOUT on JVM.
SAMPLES = [
    "numeric/should_run:CarryOverflow",
    "numeric/should_run:FloatFnInverses",
    "numeric/should_run:IntegerToFloat",
    "numeric/should_run:NumDecimals",
    "numeric/should_run:T10011",
]
STOCK_RUN = "runtests:stock-ghc-9.14.1:normal"
JVM_RUN = "matrix:18550f0b55:jvm-temurin:normal"

# Live thin-compile bound: measured ~1.8s wall here, 10x headroom
# under the 30s per-test deadline the full boot recompile exceeds.
THIN_COMPILE_WALL_BOUND_S = 20.0

MAIN_HS = (
    "module Main (main) where\n"
    "import Helper (scaleWord, toDouble)\n"
    "main :: IO ()\n"
    "main = do\n"
    "  print (toDouble (2 ^ (40 :: Int) + 12345 :: Integer))\n"
    "  print (scaleWord (maxBound `mod` 1000003))\n"
    "  print (sum [1 .. 1000 :: Int])\n"
)
HELPER_HS = (
    "module Helper (scaleWord, toDouble) where\n"
    "scaleWord :: Int -> Int\n"
    "scaleWord w = w * 256 + (w `mod` 17)\n"
    "toDouble :: Integer -> Double\n"
    "toDouble = fromIntegral\n"
)


def _import_ghc_jvm():
    spec = _ilu.spec_from_file_location("ghc_jvm_numeric_probe", str(DRIVER_PY))
    mod = _ilu.module_from_spec(spec)
    _sys.modules["ghc_jvm_numeric_probe"] = mod
    spec.loader.exec_module(mod)
    return mod


def _snapshot_docs():
    return sorted(SNAPSHOT.glob("*.jstg.json")) if SNAPSHOT.is_dir() else []


def _have_binding_tools():
    return (shutil.which("python3") is not None
            and COMPILER_JAR.is_file() and RTS_JAR.is_file()
            and BCPROV.is_file())


def _have_toolchain():
    return (shutil.which("java") is not None
            and FRONTEND.is_file() and os.access(FRONTEND, os.X_OK)
            and COMPILER_CLASSES.is_dir() and RTS_CLASSES.is_dir()
            and VALIDATOR_CLASSES.is_dir() and BCPROV.is_file()
            and len(_snapshot_docs()) >= 200)


def _run(argv, cwd, timeout_s):
    return subprocess.run(
        [str(a) for a in argv], cwd=str(cwd),
        capture_output=True, text=True, timeout=timeout_s)


class BootArchiveReuseSourceTest(unittest.TestCase):
    """Regression + negative legs that need only the sources."""

    def test_regression_discover_binds_every_input(self):
        # Regression: reuse is never assumed -- the archive hash, the
        # manifest version and archive hash, the snapshot index hash,
        # and every producer toolchain hash must bind, or discovery
        # resolves to absent and the link lane falls back.
        text = BOOT_ARCHIVE.read_text(encoding="utf-8")
        self.assertIn("MANIFEST_VERSION", text)
        self.assertIn("producer_inputs", text)
        self.assertIn("toolHashes", text)
        self.assertIn("Optional.empty()", text)
        self.assertIn("return Optional.of(jar.toAbsolutePath())", text)

    def test_regression_link_lane_falls_back_without_archive(self):
        # Regression: with no bound archive the ordinary compile owns
        # the boot documents itself (all positional, empty ref docs),
        # preserving the exact legacy behavior and artifact.
        text = PIPELINE.read_text(encoding="utf-8")
        self.assertIn("userDocs = allDocs;", text)
        self.assertIn("linkRefDocs = List.of();", text)
        self.assertIn("absent or unbound; ordinary compile owns boot docs",
                      text)
        self.assertIn("userDocs = freshDocs;", text)
        self.assertIn("linkRefDocs = bootDocs;", text)

    def test_regression_single_program_argv_byte_identical(self):
        # Regression: the single-program assembly shape is untouched --
        # the legacy 3-arg overloads delegate with an empty boot list,
        # so an unbound install emits byte-identical argv.
        text = PIPELINE.read_text(encoding="utf-8")
        self.assertIn(
            "assembleToolArgv(resources, programJar, building, List.of())",
            text)
        self.assertIn(
            "assembleArgv(resources, programJar, building, List.of())",
            text)

    def test_regression_require_entry_default_preserves_legacy(self):
        # Regression: ``compiler_argv`` defaults to the legacy shape
        # (no ``--require-entry``, no ``--ref-doc``); only the bound
        # link lane opts into the entry + boot-refs form.
        gj = _import_ghc_jvm()
        legacy = gj.compiler_argv("java", "cp", "out.jar", ["u.jstg.json"])
        self.assertNotIn("--require-entry", legacy)
        self.assertNotIn("--ref-doc", legacy)
        self.assertEqual(legacy[-3:], ["--jar", "out.jar", "u.jstg.json"])

    def test_negative_ambiguous_entry_refused_in_source(self):
        # Negative (-): a second entry record is ambiguous even though
        # metadata never copies -- the merge fails closed instead of
        # silently picking one entry source.
        text = ASSEMBLE.read_text(encoding="utf-8")
        self.assertIn("ambiguous entry record", text)
        self.assertIn("!first && name.equals(EntryRecord.ENTRY_PATH)", text)

    def test_negative_duplicate_class_refused_in_source(self):
        # Negative (-): the shared ``seen`` set spans every merged jar,
        # so a class or link record present in two jars refuses as a
        # duplicate instead of silently shadowing.
        text = ASSEMBLE.read_text(encoding="utf-8")
        self.assertIn("duplicate entry", text)
        self.assertIn("Set<String> seen", text)

    def test_positive_samples_pinned_stock_pass_jvm_timeout(self):
        # Positive (+) corpus pin: the five samples are healthy programs
        # (stock PASS) whose JVM link lane times out in compilation --
        # the exact structural stall this slot drains.
        if not PIXEL.is_file():
            self.skipTest("pixel report absent")
        report = json.loads(PIXEL.read_text(encoding="utf-8"))
        runs = {run["run_id"]: run["outcomes"] for run in report["runs"]}
        self.assertIn(STOCK_RUN, runs)
        self.assertIn(JVM_RUN, runs)
        for sample in SAMPLES:
            self.assertEqual(runs[STOCK_RUN][sample], "PASS")
            self.assertEqual(runs[JVM_RUN][sample], "FAIL:COMPILE_TIMEOUT")


def _sha_file(path):
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


def _bound_tools(root, jar_bytes=b"boot-bytes"):
    """Fabricated bound install: archive bits plus a manifest binding
    the real producer jars and a fabricated snapshot index."""
    gj = _import_ghc_jvm()
    share = Path(root) / "share"
    share.mkdir(parents=True)
    jar = share / "boot-archive.jar"
    jar.write_bytes(jar_bytes)
    (share / "boot-archive.jar.sha256").write_text(
        _sha_file(jar) + "\n", encoding="utf-8")
    index = share / "bootlib.index.json"
    index.write_bytes(b'{"schema": 1, "docs": []}')
    manifest = {
        "manifest": gj.BOOT_ARCHIVE_MANIFEST_VERSION,
        "archive": {"sha256": _sha_file(jar)},
        "index": {"sha256": _sha_file(index)},
        "producer_inputs": [
            {"name": "compiler.jar", "sha256": _sha_file(COMPILER_JAR)},
            {"name": "rts.jar", "sha256": _sha_file(RTS_JAR)},
            {"name": "bcprov.jar", "sha256": _sha_file(BCPROV)},
        ],
    }
    (share / "boot-archive-manifest.json").write_text(
        json.dumps(manifest, sort_keys=True), encoding="utf-8")
    tools = {
        "bootlib_index": index,
        "compiler_jar": COMPILER_JAR,
        "rts_jar": RTS_JAR,
        "bcprov_jar": BCPROV,
    }
    return tools, jar


@unittest.skipUnless(_have_binding_tools(),
                     "boot-archive binding legs need the built "
                     "compiler/rts/bcprov jars")
class BootArchiveBindingTest(unittest.TestCase):
    """Positive (+) and negative (-) legs for the cold-lane binding."""

    def test_positive_link_argv_shape(self):
        # Positive (+): the bound link lane compiles user documents
        # positionally with ``--require-entry`` and the boot snapshot
        # as reference-only documents, mirroring the Java link lane.
        gj = _import_ghc_jvm()
        argv = gj.compiler_argv("java", "cp", "prog.jar", ["Main.jstg.json"],
                                ["boot.jstg.json"], require_entry=True)
        self.assertIn("--require-entry", argv)
        self.assertIn("--ref-doc", argv)
        self.assertEqual(
            argv[-5:],
            ["--ref-doc", "boot.jstg.json",
             "--jar", "prog.jar", "Main.jstg.json"])

    def test_positive_bound_archive_discovered(self):
        # Positive (+): a fully bound install resolves to the archive.
        gj = _import_ghc_jvm()
        with tempfile.TemporaryDirectory() as tmp:
            tools, jar = _bound_tools(tmp)
            self.assertEqual(gj.boot_archive_for_link(tools), jar)

    def test_positive_absent_archive_falls_back(self):
        # Positive (+): with no archive shipped, discovery resolves to
        # absent and the link lane keeps the ordinary full compile.
        gj = _import_ghc_jvm()
        with tempfile.TemporaryDirectory() as tmp:
            tools, _ = _bound_tools(tmp)
            (Path(tmp) / "share" / "boot-archive.jar").unlink()
            self.assertIsNone(gj.boot_archive_for_link(tools))

    def test_negative_tampered_jar_refused(self):
        # Negative (-): archive bytes that no longer match the recorded
        # sha resolve to absent -- a stale artifact costs wall time,
        # never correctness.
        gj = _import_ghc_jvm()
        with tempfile.TemporaryDirectory() as tmp:
            tools, jar = _bound_tools(tmp)
            with open(jar, "ab") as handle:
                handle.write(b"tampered")
            self.assertIsNone(gj.boot_archive_for_link(tools))

    def test_negative_manifest_version_refused(self):
        # Negative (-): an archive manifest from an unknown layout is
        # not bound -- discovery refuses instead of guessing.
        gj = _import_ghc_jvm()
        with tempfile.TemporaryDirectory() as tmp:
            tools, _ = _bound_tools(tmp)
            manifest_file = Path(tmp) / "share" / "boot-archive-manifest.json"
            manifest = json.loads(manifest_file.read_text(encoding="utf-8"))
            manifest["manifest"] = "boot-archive-manifest/999"
            manifest_file.write_text(json.dumps(manifest),
                                     encoding="utf-8")
            self.assertIsNone(gj.boot_archive_for_link(tools))

    def test_negative_index_mismatch_refused(self):
        # Negative (-): a snapshot index that drifted from the bound
        # hash unbinds the archive -- the full compile owns the docs.
        gj = _import_ghc_jvm()
        with tempfile.TemporaryDirectory() as tmp:
            tools, _ = _bound_tools(tmp)
            Path(tools["bootlib_index"]).write_bytes(b'{"schema": 1}')
            self.assertIsNone(gj.boot_archive_for_link(tools))

    def test_negative_producer_mismatch_refused(self):
        # Negative (-): a toolchain jar that no longer matches the
        # producing build unbinds the archive.
        gj = _import_ghc_jvm()
        with tempfile.TemporaryDirectory() as tmp:
            tools, _ = _bound_tools(tmp)
            manifest_file = Path(tmp) / "share" / "boot-archive-manifest.json"
            manifest = json.loads(manifest_file.read_text(encoding="utf-8"))
            manifest["producer_inputs"][0]["sha256"] = "0" * 64
            manifest_file.write_text(json.dumps(manifest),
                                     encoding="utf-8")
            self.assertIsNone(gj.boot_archive_for_link(tools))

    def test_negative_missing_sha_record_refused(self):
        # Negative (-): a missing sha sidecar fails closed to absent.
        gj = _import_ghc_jvm()
        with tempfile.TemporaryDirectory() as tmp:
            tools, _ = _bound_tools(tmp)
            (Path(tmp) / "share" / "boot-archive.jar.sha256").unlink()
            self.assertIsNone(gj.boot_archive_for_link(tools))


@unittest.skipUnless(_have_toolchain(),
                     "boot-archive merge legs need java, the built "
                     "frontend+jvm classes, the bcprov dep jar, and the "
                     "207-document boot snapshot")
class BootArchiveMergeLiveTest(unittest.TestCase):
    """Live legs: real numeric program through the fixed link shape."""

    def _export(self, root):
        (root / "Main.hs").write_text(MAIN_HS, encoding="utf-8")
        (root / "Helper.hs").write_text(HELPER_HS, encoding="utf-8")
        jstg = root / "jstg"
        jstg.mkdir()
        proc = _run([FRONTEND, "--jstg-out", jstg,
                     root / "Main.hs", root / "Helper.hs"], root, 300)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        docs = {path.name[:-len(".jstg.json")]: path
                for path in jstg.glob("*.jstg.json")}
        self.assertIn("Main", docs)
        self.assertIn("Helper", docs)
        return docs

    def _compile(self, root, out_name, positional, ref_docs,
                 require_entry):
        cp = os.pathsep.join(
            [str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(VALIDATOR_CLASSES)])
        argv = ["java", "-Xmx1g", "-XX:ActiveProcessorCount=4",
                "-cp", cp, "ghcjvm.compiler.Main"]
        if require_entry:
            argv.append("--require-entry")
        argv += ["--jar", str(root / out_name)]
        for ref in ref_docs:
            argv += ["--ref-doc", str(ref)]
        argv += [str(doc) for doc in positional]
        proc = _run(argv, root, 300)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return root / out_name

    def _build_jars(self, root):
        docs = self._export(root)
        snapshot = _snapshot_docs()
        bootlike = self._compile(
            root, "helper-bootlike.jar", [docs["Helper"]],
            [*snapshot, docs["Main"]], require_entry=False)
        thin = self._compile(
            root, "thin-user.jar", [docs["Main"]],
            [*snapshot, docs["Helper"]], require_entry=True)
        return bootlike, thin

    def _assemble(self, root, programs, out_name):
        cp = os.pathsep.join([str(COMPILER_CLASSES), str(RTS_CLASSES)])
        out = root / out_name
        argv = ["java", "-Xmx1g", "-cp", cp,
                "ghcjvm.compiler.AssembleExecutable"]
        for program in programs:
            argv += ["--program", str(program)]
        argv += ["--rts", str(RTS_CLASSES), "--dep", str(BCPROV),
                 "--out", str(out)]
        proc = _run(argv, root, 300)
        return proc, out

    @staticmethod
    def _zip_names(path):
        import zipfile
        with zipfile.ZipFile(path) as jar:
            return jar.namelist()

    def test_positive_thin_compile_beats_boot_recompile(self):
        # Positive (+): the numeric user document compiles in seconds
        # with the boot snapshot as reference-only inputs (measured
        # ~1.8s wall here) instead of the ~90s full boot recompile
        # that times out every sample against the 30s deadline.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            docs = self._export(root)
            snapshot = _snapshot_docs()
            start = time.monotonic()
            self._compile(root, "thin.jar", [docs["Main"]],
                          [*snapshot, docs["Helper"]], require_entry=True)
            wall = time.monotonic() - start
            self.assertLess(
                wall, THIN_COMPILE_WALL_BOUND_S,
                "thin user compile %.1fs exceeds the %.0fs bound" % (
                    wall, THIN_COMPILE_WALL_BOUND_S))

    def test_positive_merge_carries_entry_and_modules(self):
        # Positive (+): the merged assembly carries the first jar's
        # entry record plus both the thin user classes and the
        # prebuilt boot-like classes.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            bootlike, thin = self._build_jars(root)
            proc, out = self._assemble(root, [thin, bootlike], "merged.jar")
            self.assertEqual(proc.returncode, 0, proc.stderr)
            names = self._zip_names(out)
            self.assertIn("META-INF/ghcjvm/entry.json", names)
            self.assertIn("hs/main/Main.class", names)
            self.assertIn("hs/main/Helper.class", names)

    def test_negative_ambiguous_entry_refuses_without_publish(self):
        # Negative (-): two entry-carrying jars are ambiguous -- the
        # merge refuses (exit 1) and publishes nothing.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _, thin = self._build_jars(root)
            out = root / "dup.jar"
            copy = root / "thin-copy.jar"
            copy.write_bytes(thin.read_bytes())
            proc, _ = self._assemble(root, [thin, copy], "dup.jar")
            self.assertEqual(proc.returncode, 1)
            self.assertIn("ambiguous entry record", proc.stderr)
            self.assertFalse(out.exists())

    def test_negative_duplicate_class_refuses_without_publish(self):
        # Negative (-): a class present in two boot jars refuses as a
        # duplicate instead of silently shadowing -- exit 1, no
        # partial publish.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            bootlike, thin = self._build_jars(root)
            copy = root / "helper-copy.jar"
            copy.write_bytes(bootlike.read_bytes())
            proc, out = self._assemble(
                root, [thin, bootlike, copy], "dup.jar")
            self.assertEqual(proc.returncode, 1)
            self.assertIn("duplicate entry", proc.stderr)
            self.assertFalse(out.exists())

    def test_negative_entryless_first_jar_refuses(self):
        # Negative (-): the first program must carry the entry record;
        # a boot-like jar alone refuses with nothing published.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            bootlike, _ = self._build_jars(root)
            proc, out = self._assemble(root, [bootlike], "none.jar")
            self.assertEqual(proc.returncode, 1)
            self.assertIn("entry", proc.stderr)
            self.assertFalse(out.exists())


if __name__ == "__main__":
    unittest.main()
