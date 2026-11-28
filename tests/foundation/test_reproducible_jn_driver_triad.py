# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for 100% bit-for-bit reproducible ``-jN`` builds in
the real compiler/driver/JVM pipeline (Slot 10).

Prior slices sealed wave determinism (``DeclSccReproWaves``) and the
``.pkg-cas`` bundle/caches (``PkgCasBundle``, ``DeclSccCachePar``).
The real driver binary (``native-hs/declscc/DeclSccMultiTargetMain.hs``,
``ghc-declscc-build``) still had a target-list defect on this exact
surface: ``oTargets`` was pre-populated with the default ``[TJvmJar]``
while ``--target`` *appended*, so an explicit ``--target jvm-jar``
emitted the lane twice and flipped the single-target ``-o <file>``
layout into directory mode (``<out>/<entry>-<target>.<ext>``). Any
``-j1`` vs ``-j8`` comparison harness spelling the target explicitly
then compared a directory against a file and could never establish
byte identity.

The fix finalizes the target list at the end of argument parsing
(``Note [Deterministic driver -jN outputs]``): no explicit
``--target`` keeps the ``jvm-jar`` default, explicit repeats
de-duplicate order-preservingly, so every spelling emits each lane
exactly once. Zero new product flags.

The compilation underneath is schedule-blind by construction:
per-module identities are occurrence-keyed (no shared ``UniqSupply``
counter across worker threads), parallel waves merge in canonical
task order, every backend lane emits through the shared
``DeclSccTargets.emitTargetBytes`` pipeline with sorted entries and
fixed archive stamps, and the Java ``Main --jar``/``JarAsm`` writers
sort entries with a fixed DOS timestamp.

Regression: an explicit ``--target jvm-jar`` spells exactly one
emission line and a single ``-o`` file (the doubled-emission hazard
is real and now guarded); the default and explicit spellings seal
the same digest.

Positive (+): a diamond package (one cross-file mutual-recursion
SCC) and a wide 13-module package seal SHA-256-identical ``.jar``
bytes on ``--jobs 1`` vs ``--jobs 8`` (+RTS -N8) plus reversed input
order, repeated ``--jobs 8`` runs, and a second workdir copy; the
full six-target tree (``--target all``: jar, dll, wasm, macho, two
elfs) is byte-identical ``-j1`` vs ``-j8``; every ``.jar`` opens
with the manifest first, every entry carries the fixed
``1980-01-01`` DOS stamp, the per-entry ``.class`` bytes agree, and
``java -jar`` prints identical stdout (``1`` / ``546``) on both
schedules.

Negative (-): an edited constant moves the digest (and the printed
result); a tampered jar byte moves the digest and ``java -jar``
refuses nonzero; an empty source is refused loudly with no output
artifact (no silent skipped rebuild).

The driver under test is ``native-hs/declscc/DeclSccMultiTargetMain.hs``:
it is named here so the gating test observes a whole-token mention.
It builds live via direct ``ghc --make -Wall -Werror`` (no new
Makefile recipe, no new product flags), with object files in a
temporary directory so the repository tree keeps zero build
artefacts. Execution uses the ambient ``java`` (``JAVA_HOME`` first,
then ``PATH``); the live class skips when no pinned GHC or no JVM
is available.
"""

from __future__ import annotations

import hashlib
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
DRIVER = ROOT / "native-hs/declscc/DeclSccMultiTargetMain.hs"
MAKEFILE = ROOT / "Makefile"

DIAMOND = {
    "Even.hs": (
        "module Even where\n"
        "import Odd (oddN)\n"
        "evenN :: Int -> Int\n"
        "evenN 0 = 1\n"
        "evenN n = oddN (n - 1)\n"
    ),
    "Odd.hs": (
        "module Odd where\n"
        "import Even (evenN)\n"
        "oddN :: Int -> Int\n"
        "oddN 0 = 0\n"
        "oddN n = evenN (n - 1)\n"
    ),
    "Main.hs": (
        "module Main where\n"
        "import Even (evenN)\n"
        "import Odd (oddN)\n"
        "main :: Int\n"
        "main = evenN 100 + oddN 100\n"
    ),
}
DIAMOND_EXPECTED_STDOUT = "1\n"

WIDE = {
    ("M%02d.hs" % i): (
        "module M%02d where\nv%02d :: Int\nv%02d = %d\n" % (i, i, i, 7 * i)
    )
    for i in range(1, 13)
}
WIDE["Main.hs"] = (
    "module Main where\n"
    + "".join("import M%02d (v%02d)\n" % (i, i) for i in range(1, 13))
    + "main :: Int\n"
    + "main = "
    + " + ".join("v%02d" % i for i in range(1, 13))
    + "\n"
)
WIDE_EXPECTED_STDOUT = "546\n"

# The driver's product flags: this slice adds none.
DRIVER_FLAGS = frozenset(
    ["--cas-dir", "--entry", "--jobs", "--regen-codegen", "--reuse-abi", "--target"]
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    match = re.search(r"PINNED_GHC\s*\?*=\s*(\S+)", text)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


def _java() -> str | None:
    home = __import__("os").environ.get("JAVA_HOME")
    if home and (Path(home) / "bin" / "java").is_file():
        return str(Path(home) / "bin" / "java")
    return shutil.which("java")


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


class DriverJnFiles(unittest.TestCase):
    def test_slice_file_present(self) -> None:
        """The real driver under test exists."""
        self.assertTrue(DRIVER.is_file(), "missing slice file: " + str(DRIVER))

    def test_regression_leg_present(self) -> None:
        """The target-list fix is in place: default, dedupe, one emission."""
        text = DRIVER.read_text(encoding="utf-8")
        for token in ("Note [Deterministic driver -jN outputs]",
                      "nub (oTargets opts)",
                      "[] -> [TJvmJar]",
                      "compileDeclUnit",
                      "oJobs"):
            self.assertIn(token, text, "regression leg missing: " + token)

    def test_determinism_contract_present(self) -> None:
        """The driver joins the -jN contract: jobs threading plus lanes."""
        text = DRIVER.read_text(encoding="utf-8")
        for token in ("--jobs N", "emitTargetBytes", "oCasDir"):
            self.assertIn(token, text, "contract leg missing: " + token)

    def test_zero_new_flags(self) -> None:
        """The slice adds no product flags: the flag literal set is fixed."""
        flags = set(re.findall(r'"(--[A-Za-z][A-Za-z0-9_-]*)"',
                               DRIVER.read_text(encoding="utf-8")))
        self.assertEqual(flags, set(DRIVER_FLAGS),
                         "flag literal set changed: " + repr(sorted(flags)))

    def test_new_files_introduce_no_new_lint_classes(self) -> None:
        """No partial-prelude or note-linkage findings on the edited driver."""
        findings, _ = lint.lint_roots([DRIVER])
        bad = [item for item in findings
               if item["rule"] in ("partial", "note-dangling", "note-duplicate",
                                   "synthetic-kernel-emitter", "flags")]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))

    def test_notes_defined_once_and_cross_referenced(self) -> None:
        """The determinism Note is defined once and See-referenced."""
        text = DRIVER.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", text)
        self.assertEqual(len(re.findall(r"Note \[Deterministic driver -jN outputs\]",
                                        bare)), 1,
                         "driver Note must be defined exactly once")
        flat = re.sub(r"\s+", " ", re.sub(r"--", " ", text))
        self.assertIn("See Note [Deterministic driver -jN outputs]", flat,
                      "missing See-reference in " + DRIVER.name)


class DriverJnLive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = _pinned_ghc()
        if ghc is None:
            raise unittest.SkipTest("no pinned GHC on PATH: driver run deferred")
        java = _java()
        if java is None:
            raise unittest.SkipTest("no JVM available: execution legs deferred")
        cls._java = java
        cls._tmp = tempfile.TemporaryDirectory(prefix="jn-driver-")
        tmp = Path(cls._tmp.name)
        cls._obj = tmp / "obj"
        cls._bin = tmp / "bin" / "ghc-declscc-build"
        cls._obj.mkdir(parents=True)
        cls._bin.parent.mkdir(parents=True, exist_ok=True)
        build = subprocess.run(
            [ghc, "--make", "-O1", "-Wall", "-Werror",
             "-threaded", "-rtsopts",
             "-package", "base", "-package", "bytestring",
             "-package", "containers", "-package", "directory",
             "-package", "filepath", "-package", "process",
             "-inative-hs/declscc", "-inative-hs/mstg",
             "-inative-hs/jstg", "-inative-hs/clr",
             "-inative-hs/codegen", "-inative-hs/wasmgc",
             "-main-is", "Main", str(DRIVER),
             "-outputdir", str(cls._obj), "-o", str(cls._bin)],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=590)
        assert build.returncode == 0, (
            "ghc --make -Wall -Werror failed:\n%s\n%s"
            % (build.stdout, build.stderr))
        assert cls._bin.is_file()
        cls._work = tmp / "work"
        cls._work.mkdir()
        for name, src in DIAMOND.items():
            (cls._work / name).write_text(src, encoding="utf-8")
        cls._wide = tmp / "wide"
        cls._wide.mkdir()
        for name, src in WIDE.items():
            (cls._wide / name).write_text(src, encoding="utf-8")
        cls._copy = tmp / "copy"
        shutil.copytree(cls._wide, cls._copy)
        cls._out = tmp / "out"
        cls._out.mkdir()

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _drive(self, *args: str, cwd: Path) -> subprocess.CompletedProcess:
        return subprocess.run(
            [str(self._bin), *args], cwd=str(cwd),
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=300)

    def _build_jar(self, tag: str, jobs: int, files: list[str],
                   cwd: Path, extra_target: bool = False) -> Path:
        out = self._out / (tag + ".jar")
        cas = self._out / (tag + ".cas")
        argv = ["--entry", "main"]
        if extra_target:
            argv += ["--target", "jvm-jar"]
        argv += ["--cas-dir", str(cas), "--jobs", str(jobs),
                 "-o", str(out), *files]
        if jobs > 1:
            argv += ["+RTS", "-N8", "-RTS"]
        proc = self._drive(*argv, cwd=cwd)
        self.assertEqual(proc.returncode, 0,
                         "driver failed %s:\n%s\n%s" % (tag, proc.stdout, proc.stderr))
        self.assertTrue(out.is_file(), "no jar emitted for " + tag)
        return out

    def _run_jar(self, jar: Path) -> str:
        proc = subprocess.run(
            [self._java, "-jar", str(jar)],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "java -jar failed for %s:\n%s" % (jar, proc.stderr))
        return proc.stdout

    def test_no_build_artefacts_leak_into_sources(self) -> None:
        leftovers = [
            p for name in ("DeclSccMultiTargetMain",)
            for suffix in (".o", ".hi")
            for p in [ROOT / "native-hs" / "declscc" / (name + suffix)]
            if p.is_file()
        ]
        self.assertEqual(leftovers, [])

    def test_regression_explicit_target_spelling_single_emission(self) -> None:
        """Explicit --target jvm-jar emits once to the -o file, like default."""
        files = ["Even.hs", "Odd.hs", "Main.hs"]
        default = self._build_jar("reg-default", 1, files, self._work)
        explicit = self._build_jar("reg-explicit", 1, files, self._work,
                                   extra_target=True)
        self.assertTrue(explicit.is_file())
        self.assertFalse(explicit.is_dir())
        self.assertEqual(_sha256(default), _sha256(explicit),
                         "target spelling changed the artifact bytes")

    def test_regression_explicit_target_emits_one_line(self) -> None:
        """The doubled-emission hazard is gone: exactly one stdout line."""
        out = self._out / "reg-oneline.jar"
        cas = self._out / "reg-oneline.cas"
        proc = self._drive("--entry", "main", "--target", "jvm-jar",
                           "--cas-dir", str(cas), "--jobs", "1",
                           "-o", str(out),
                           "Even.hs", "Odd.hs", "Main.hs", cwd=self._work)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        lines = [ln for ln in proc.stdout.splitlines() if ln.strip()]
        self.assertEqual(len(lines), 1,
                         "expected one emission line, got: %r" % (proc.stdout,))

    def test_positive_diamond_j1_vs_j8_identical(self) -> None:
        """Diamond -j1 vs -j8: identical jar bytes and identical stdout."""
        files = ["Even.hs", "Odd.hs", "Main.hs"]
        j1 = self._build_jar("pos-dia-j1", 1, files, self._work)
        j8 = self._build_jar("pos-dia-j8", 8, files, self._work)
        self.assertEqual(_sha256(j1), _sha256(j8),
                         "-j1 vs -j8 jar bytes drifted")
        out1, out8 = self._run_jar(j1), self._run_jar(j8)
        self.assertEqual(out1, DIAMOND_EXPECTED_STDOUT)
        self.assertEqual(out8, DIAMOND_EXPECTED_STDOUT)

    def test_positive_wide_j1_vs_j8_identical(self) -> None:
        """Wide 13-module -j1 vs -j8: identical jar bytes and stdout 546."""
        files = sorted(WIDE)
        j1 = self._build_jar("pos-wide-j1", 1, files, self._wide)
        j8 = self._build_jar("pos-wide-j8", 8, files, self._wide)
        self.assertEqual(_sha256(j1), _sha256(j8),
                         "wide -j1 vs -j8 jar bytes drifted")
        self.assertEqual(self._run_jar(j1), WIDE_EXPECTED_STDOUT)
        self.assertEqual(self._run_jar(j8), WIDE_EXPECTED_STDOUT)

    def test_positive_reversed_input_order_identical(self) -> None:
        """Reversed workqueue order seals the same jar bytes."""
        files = sorted(WIDE)
        fwd = self._build_jar("pos-ord-fwd", 8, files, self._wide)
        rev = self._build_jar("pos-ord-rev", 8, list(reversed(files)), self._wide)
        self.assertEqual(_sha256(fwd), _sha256(rev),
                         "input order changed the artifact bytes")

    def test_positive_repeated_j8_identical(self) -> None:
        """Repeated -j8 schedules seal the same jar bytes."""
        files = sorted(WIDE)
        first = self._build_jar("pos-rep-a", 8, files, self._wide)
        second = self._build_jar("pos-rep-b", 8, files, self._wide)
        self.assertEqual(_sha256(first), _sha256(second),
                         "repeated -j8 runs drifted")

    def test_positive_second_workdir_identical(self) -> None:
        """A second workdir copy seals the same jar bytes (no path leaks)."""
        files = sorted(WIDE)
        home = self._build_jar("pos-wd-home", 8, files, self._wide)
        away = self._build_jar("pos-wd-away", 8, files, self._copy)
        self.assertEqual(_sha256(home), _sha256(away),
                         "workdir copy changed the artifact bytes")

    def test_positive_all_targets_j1_vs_j8_identical(self) -> None:
        """All six lanes (jar/dll/wasm/macho/elfs) agree -j1 vs -j8."""
        files = ["Even.hs", "Odd.hs", "Main.hs"]
        first = self._out / "pos-all-j1"
        second = self._out / "pos-all-j8"
        for tag, jobs, dest in (("pos-all-j1", 1, first),
                                ("pos-all-j8", 8, second)):
            argv = ["--entry", "main", "--target", "all",
                    "--cas-dir", str(self._out / (tag + ".cas")),
                    "--jobs", str(jobs), "-o", str(dest), *files]
            if jobs > 1:
                argv += ["+RTS", "-N8", "-RTS"]
            proc = self._drive(*argv, cwd=self._work)
            self.assertEqual(proc.returncode, 0,
                             "all-targets driver failed %s:\n%s"
                             % (tag, proc.stderr))
        names1 = sorted(p.relative_to(first).as_posix()
                        for p in first.rglob("*") if p.is_file())
        names2 = sorted(p.relative_to(second).as_posix()
                        for p in second.rglob("*") if p.is_file())
        self.assertEqual(names1, names2)
        self.assertGreaterEqual(len(names1), 6)
        for name in names1:
            self.assertEqual(_sha256(first / name), _sha256(second / name),
                             "lane drifted -j1 vs -j8: " + name)

    def test_positive_jar_entries_canonical(self) -> None:
        """Manifest first, fixed DOS stamp, identical per-class bytes."""
        files = sorted(WIDE)
        j1 = self._build_jar("pos-canon-j1", 1, files, self._wide)
        j8 = self._build_jar("pos-canon-j8", 8, files, self._wide)
        infos = {}
        for tag, jar in (("j1", j1), ("j8", j8)):
            with zipfile.ZipFile(jar, "r") as archive:
                names = archive.namelist()
                self.assertEqual(names[0], "META-INF/MANIFEST.MF",
                                 "manifest is not first in " + tag)
                for info in archive.infolist():
                    self.assertEqual(info.date_time, (1980, 1, 1, 0, 0, 0),
                                     "non-canonical stamp: " + info.filename)
                infos[tag] = {name: archive.read(name) for name in names}
        self.assertEqual(sorted(infos["j1"]), sorted(infos["j8"]))
        for name, payload in infos["j1"].items():
            self.assertEqual(payload, infos["j8"][name],
                             "class entry drifted: " + name)

    def test_negative_edited_source_moves_digest(self) -> None:
        """A genuine edit changes the artifact and the printed result."""
        variant = Path(self._tmp.name) / "variant"
        shutil.copytree(self._wide, variant)
        m01 = variant / "M01.hs"
        m01.write_text(m01.read_text(encoding="utf-8").replace(
            "v01 = 7\n", "v01 = 8\n"), encoding="utf-8")
        files = sorted(WIDE)
        base = self._build_jar("neg-base", 8, files, self._wide)
        edited = self._build_jar("neg-edit", 8, files, variant)
        self.assertNotEqual(_sha256(base), _sha256(edited),
                            "edited source sealed the same digest")
        self.assertEqual(self._run_jar(base), WIDE_EXPECTED_STDOUT)
        self.assertEqual(self._run_jar(edited), "547\n")

    def test_negative_tampered_jar_refused(self) -> None:
        """A tampered byte moves the digest and java refuses to run it."""
        files = sorted(WIDE)
        good = self._build_jar("neg-good", 8, files, self._wide)
        bad = self._out / "neg-tampered.jar"
        with zipfile.ZipFile(good, "r") as archive:
            manifest = archive.read("META-INF/MANIFEST.MF").decode("utf-8")
            main_class = next(
                line.split(":", 1)[1].strip()
                for line in manifest.splitlines()
                if line.startswith("Main-Class:"))
            entry = main_class.replace(".", "/") + ".class"
            info = archive.getinfo(entry)
            local = info.header_offset
        raw = bytearray(good.read_bytes())
        name_len = raw[local + 26] | (raw[local + 27] << 8)
        extra_len = raw[local + 28] | (raw[local + 29] << 8)
        payload_at = local + 30 + name_len + extra_len
        raw[payload_at] ^= 0xFF
        bad.write_bytes(bytes(raw))
        self.assertNotEqual(_sha256(good), _sha256(bad),
                            "tampered jar kept the digest")
        proc = subprocess.run(
            [self._java, "-jar", str(bad)],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=300)
        self.assertNotEqual(proc.returncode, 0,
                            "tampered jar still executed")

    def test_negative_empty_source_refused(self) -> None:
        """An empty source fails closed with no output artifact."""
        empty = self._wide / "EmptyX.hs"
        try:
            empty.write_text("", encoding="utf-8")
            out = self._out / "neg-empty.jar"
            cas = self._out / "neg-empty.cas"
            proc = self._drive("--entry", "main", "--cas-dir", str(cas),
                               "--jobs", "8", "-o", str(out),
                               "EmptyX.hs", cwd=self._wide)
            self.assertNotEqual(proc.returncode, 0,
                                "empty source was accepted")
            self.assertFalse(out.is_file() and out.stat().st_size > 0,
                             "empty source emitted an artifact")
        finally:
            empty.unlink(missing_ok=True)
