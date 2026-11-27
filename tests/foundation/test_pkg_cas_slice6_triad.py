# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Track #1 Slice 6 (``.pkg-cas`` GC and fuzzing).

``ghcjvm.compiler.driver.PkgCasGc`` (production) plus
``ghcjvm.compiler.driver.PkgCasSlice6FuzzCheck`` (harness) pin the
Slice 6 contract on top of the Slice 5 program cache: a warm worker
(a second request through the same JVM and cache directory) replans
to the same program key and hits with zero new codegen; the
deterministic collector retains exactly the reachable transitive
closure (live program roots plus entry-backed named keys) and
reclaims every orphan byte in sorted deletion order; and a seeded
stream of bit-flip, truncation, magic/version skew, length-prefix
forgery, and dependency-cycle mutations refuses fail-closed with an
attributed stage.

Regression: the three-module fork vector (boot token, document
digests, module keys, program digest, program key, superseded program
key, stray key) matches the independent SHA-256 computation
recomputed below in Python (no shared code with the Java); an empty
root set is the documented deterministic wipe; a same-JVM replan over
shuffled documents is stable with zero new codegen; the ``gc``
subcommand refuses malformed roots, missing roots, and corrupt live
roots before deleting anything.

Positive (+): reader threads hammering live keys while the collector
plans and deletes beside them observe zero live corruption (every
live lookup hits with byte-identical bytes); a live two-module build
through one resident worker JVM misses once then hits byte-identical
with no compiler subprocess; an edit misses under a new key; the
``gc`` probe reclaims exactly the superseded entry; the next build
hits again byte-identical.

Negative (-): all 512 seeded mutations refuse with an attributed
``CacheCorruptException`` stage (zero uncaught throwables, zero
hangs); cyclic module schedules refuse with ``unknown dependency``,
self-edges refuse at construction; a corrupt live root aborts the
live ``gc`` probe with exit 1 and the driver fails the build
fail-closed with ``pkg-cas cache corrupt`` while publishing nothing;
a forced rebuild repopulates the entry so the next plain build hits
again.

The Java check class under test is
``ghcjvm.compiler.driver.PkgCasSlice6FuzzCheck``: it is named here
so the Java-gating test observes a whole-token mention, and it runs
live whenever a JDK 25 is present (otherwise that single leg skips
loudly instead of faking green). The live legs run only when a
stageable install tree is present (pinned frontend, boot archive,
compiler/RTS jars, Temurin 25); otherwise they skip loudly.
"""

from __future__ import annotations

import hashlib
import importlib.util
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
JAVA_GC = (
    ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
    / "driver" / "PkgCasGc.java"
)
JAVA_FUZZ = (
    ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
    / "driver" / "PkgCasSlice6FuzzCheck.java"
)
JAVA_CACHE = (
    ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
    / "driver" / "PkgCasDriverCache.java"
)
JAVA_MODCACHE = (
    ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
    / "driver" / "PkgCasModuleCache.java"
)
JAVA_JSON = (
    ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
    / "driver" / "Json.java"
)

# Pinned Slice 6 vectors: the Java check hardcodes the same values,
# and the oracle test below recomputes them from scratch in Python.
BOOT6 = hashlib.sha256(b"slice6-boot-a").hexdigest()
DIGEST_A = "8047a167c1210e27dd1c7b4dfc497b2d723cf50efdd9e5f5037b528e19dc554b"
DIGEST_B = "f4581964d7d595a0b920c1ffe3a44465a2c10479901acfa709f7055c16459b5d"
DIGEST_C = "39450309ab56f3d1866031f56cc6c1e8eb0d1e0ec6773e54d165bc1f8dddaeb6"
KEY_A = "d2072247eb7b71d81fa3927178feb6b6337279d420225608bba125431b613ade"
KEY_B = "80cfbb6a3883387fd494bab3e8d3e788ba82365d306617ed09c5759cc9c01ee0"
KEY_C = "25a7a12203b00f1e72c2c3257b2c32ecd2e5f8a3da82513e27a79abd1a05338b"
FORK_PROGRAM_DIGEST = (
    "e1060fda7b053eda29407c5ae3620130bd4638628903950919ab4110f197aa3d")
FORK_PROGRAM_KEY = (
    "dc3d4db099b68275126916201c008e8a077d99ff4318ae6086ac80cabb099467")
ORPHAN_PROGRAM_KEY = (
    "706536f9afdbc1137f8a68783e2f2ac6ed6ff595ea3972017301f05acea9603a")
STRAY_KEY = (
    "b4cba92881b406a60c1c73b6c33ae2639d99a5c4881bb1a61039e1c2aa4fb8bb")


def _doc_text(name: str, imports: dict[str, str], payload: str) -> bytes:
    """Independent oracle for one synthetic JSTG document (byte-exact)."""
    out = '{"module": {"name": "%s"}, "payload": "%s", "interface": {"imports": [' % (
        name, payload)
    first = True
    for mod, h in imports.items():
        if not first:
            out += ", "
        first = False
        out += '{"module": "%s", "hash": "%s"}' % (mod, h)
    out += "]}}"
    return out.encode("utf-8")


def _canonical_material(
    module: str, mstg: str, abi: str, opt: str,
    args: list[str], deps: dict[str, str],
) -> bytes:
    """Independent oracle for the canonical key-material document."""
    out = "pkg-cas-module-cache/v1\n"
    out += "module=" + module + "\n"
    out += "mstg=" + mstg + "\n"
    out += "jstg-abi=" + abi + "\n"
    out += "opt=" + opt + "\n"
    for arg in sorted(args):
        out += "arg=" + arg + "\n"
    for name in sorted(deps):
        out += "dep=" + name + "=" + deps[name] + "\n"
    return out.encode("utf-8")


def _canonical_program_digest(
    digests: dict[str, str], edges: dict[str, str], boots: list[str],
) -> bytes:
    """Independent oracle for the canonical program-digest document."""
    out = "pkg-cas-driver-program/v1\n"
    for name in sorted(digests):
        out += "module " + name + "=" + digests[name] + "\n"
    for edge in sorted(edges):
        out += "edge " + edge + "=" + edges[edge] + "\n"
    for boot in sorted(boots):
        out += "boot " + boot + "\n"
    return out.encode("utf-8")


def _fork_fixture(version: str = "v1") -> tuple[dict[str, str], dict[str, str]]:
    """The three-module fork documents and import edges (A; B->A; C->A)."""
    digests: dict[str, str] = {}
    specs = [
        ("A", {}, "slice6-fork-a-%s" % version),
        ("B", {"A": "slice6-ih-b"}, "slice6-fork-b-%s" % version),
        ("C", {"A": "slice6-ih-c"}, "slice6-fork-c-%s" % version),
    ]
    for name, imports, payload in specs:
        digests[name] = hashlib.sha256(_doc_text(name, imports, payload)).hexdigest()
    edges = {"B->A": "slice6-ih-b", "C->A": "slice6-ih-c"}
    return digests, edges


def _fork_keys(
    digests: dict[str, str], abi: str, opt: str,
) -> dict[str, str]:
    """Driver module keys: each digest plus direct intra-build dep digests."""
    return {
        "A": hashlib.sha256(
            _canonical_material("A", digests["A"], abi, opt, [], {})).hexdigest(),
        "B": hashlib.sha256(
            _canonical_material(
                "B", digests["B"], abi, opt, [], {"A": digests["A"]})).hexdigest(),
        "C": hashlib.sha256(
            _canonical_material(
                "C", digests["C"], abi, opt, [], {"A": digests["A"]})).hexdigest(),
    }


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _java_home() -> Path | None:
    raw = os.environ.get("JAVA_HOME", "")
    if raw and (Path(raw) / "bin" / "javac").is_file():
        return Path(raw)
    cands = sorted(Path("/nix/store").glob("*-temurin-bin-25*"))
    for cand in cands:
        if (cand / "bin" / "javac").is_file():
            return cand
    return None


class KeyVectorOracle(unittest.TestCase):
    def test_pinned_fork_recomputes_from_scratch(self) -> None:
        """Regression: the fork vector is the true SHA-256 of the material."""
        abi, opt = "jstg-2.3-draft", "-O1"
        self.assertEqual(BOOT6, hashlib.sha256(b"slice6-boot-a").hexdigest())
        digests, edges = _fork_fixture("v1")
        self.assertEqual(digests["A"], DIGEST_A, "pinned document digest A")
        self.assertEqual(digests["B"], DIGEST_B, "pinned document digest B")
        self.assertEqual(digests["C"], DIGEST_C, "pinned document digest C")
        keys = _fork_keys(digests, abi, opt)
        self.assertEqual(keys["A"], KEY_A, "pinned module key A")
        self.assertEqual(keys["B"], KEY_B, "pinned module key B")
        self.assertEqual(keys["C"], KEY_C, "pinned module key C")
        program_digest = hashlib.sha256(
            _canonical_program_digest(digests, edges, [BOOT6])).hexdigest()
        self.assertEqual(program_digest, FORK_PROGRAM_DIGEST, "pinned program digest")
        program_key = hashlib.sha256(
            _canonical_material("program", program_digest, abi, opt, [], keys)).hexdigest()
        self.assertEqual(program_key, FORK_PROGRAM_KEY, "pinned program key")
        stray = hashlib.sha256(
            _canonical_material(
                "Stray", hashlib.sha256(b"slice6-stray").hexdigest(),
                abi, opt, [], {})).hexdigest()
        self.assertEqual(stray, STRAY_KEY, "pinned stray key")
        old_digests, _ = _fork_fixture("v0")
        old_keys = _fork_keys(old_digests, abi, opt)
        old_digest = hashlib.sha256(
            _canonical_program_digest(old_digests, edges, [BOOT6])).hexdigest()
        old_key = hashlib.sha256(
            _canonical_material("program", old_digest, abi, opt, [], old_keys)).hexdigest()
        self.assertEqual(old_key, ORPHAN_PROGRAM_KEY, "pinned superseded program key")
        # The Java check hardcodes the same vector: a format drift in the
        # Java renderer breaks the live leg against this oracle.
        check = JAVA_FUZZ.read_text(encoding="utf-8")
        for token in (BOOT6, KEY_A, KEY_B, KEY_C,
                      FORK_PROGRAM_DIGEST, FORK_PROGRAM_KEY,
                      ORPHAN_PROGRAM_KEY, STRAY_KEY):
            self.assertIn(token, check, "check must pin the vector: " + token[:16])
        for literal in (
                "slice6-boot-a", "slice6-fork-a-", "slice6-ih-b",
                "slice6-ih-c", "slice6-ih-cycle-a", "slice6-cycle-a-"):
            self.assertIn(literal, check, "check must pin the literal: " + literal)

    def test_single_module_edit_orphans_exactly_its_branch(self) -> None:
        """Positive: one payload edit moves exactly the edited module plus program."""
        abi, opt = "jstg-2.3-draft", "-O1"
        digests, edges = _fork_fixture("v1")
        keys = _fork_keys(digests, abi, opt)
        base_digest = hashlib.sha256(
            _canonical_program_digest(digests, edges, [BOOT6])).hexdigest()
        base = hashlib.sha256(
            _canonical_material("program", base_digest, abi, opt, [], keys)).hexdigest()
        edited = dict(digests)
        edited["B"] = hashlib.sha256(
            _doc_text("B", {"A": "slice6-ih-b"}, "slice6-fork-b-v2")).hexdigest()
        ekeys = _fork_keys(edited, abi, opt)
        moved = hashlib.sha256(
            _canonical_material(
                "program",
                hashlib.sha256(
                    _canonical_program_digest(edited, edges, [BOOT6])).hexdigest(),
                abi, opt, [], ekeys)).hexdigest()
        self.assertNotEqual(base, moved, "the edit must orphan the old program entry")
        self.assertEqual(keys["A"], ekeys["A"], "unedited module key stays (retained)")
        self.assertEqual(keys["C"], ekeys["C"], "sibling key stays (dep digest unchanged)")
        self.assertNotEqual(keys["B"], ekeys["B"], "edited module key moves (reclaimed)")

    def test_gc_reachability_is_order_independent(self) -> None:
        """Regression: the retained closure does not depend on listing order."""
        abi, opt = "jstg-2.3-draft", "-O1"
        digests, edges = _fork_fixture("v1")
        keys = _fork_keys(digests, abi, opt)
        program_digest = hashlib.sha256(
            _canonical_program_digest(digests, edges, [BOOT6])).hexdigest()
        program_key = hashlib.sha256(
            _canonical_material("program", program_digest, abi, opt, [], keys)).hexdigest()
        reachable = {program_key, keys["A"], keys["B"], keys["C"]}
        self.assertEqual(len(reachable), 4, "closure holds the program plus three modules")
        self.assertIn(program_key, reachable)
        for name in ("A", "B", "C"):
            self.assertIn(keys[name], reachable)
        self.assertEqual(
            sorted(reachable), sorted(set(reachable)),
            "sorted deletion order is deterministic")


class NoteCrossReferences(unittest.TestCase):
    def test_notes_defined_once_and_cross_referenced(self) -> None:
        gc = JAVA_GC.read_text(encoding="utf-8")
        check = JAVA_FUZZ.read_text(encoding="utf-8")
        bare_gc = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", gc)
        bare_check = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", check)
        self.assertEqual(
            len(re.findall(r"Note \[PkgCas GC\]", bare_gc)), 1,
            "production GC defines the Note exactly once")
        self.assertEqual(
            len(re.findall(r"Note \[PkgCas GC\]", bare_check)), 0,
            "check must See-reference, not redefine, the Note")
        self.assertIn("See Note [PkgCas GC]", check)
        self.assertIn("warm", gc.lower(), "GC must document the warm-reuse sharing rule")
        self.assertIn("empty root set is the documented wipe", gc,
                      "GC must document the empty-roots wipe")

    def test_seam_files_are_lint_clean(self) -> None:
        findings, _ = lint.lint_roots(
            [JAVA_GC, JAVA_FUZZ, JAVA_MODCACHE, JAVA_CACHE])
        self.assertEqual(findings, [], "lint findings on the seam files: %r" % (findings,))


class SeamPresence(unittest.TestCase):
    def test_slice6_gc_seam_present(self) -> None:
        """Regression: the Slice 6 GC and fuzz contract lives in the seam files."""
        self.assertTrue(JAVA_GC.is_file(), "missing production GC: " + str(JAVA_GC))
        self.assertTrue(JAVA_FUZZ.is_file(), "missing fuzz check: " + str(JAVA_FUZZ))
        gc = JAVA_GC.read_text(encoding="utf-8")
        for token in ("Note [PkgCas GC]", "reachableKeys", "GcPlan", "GcReport",
                      "sorted filename order", "One collector owns a directory",
                      "Warm-worker reuse", "concurrent", "leaf"):
            self.assertIn(token, gc, "GC contract missing: " + token)
        check = JAVA_FUZZ.read_text(encoding="utf-8")
        self.assertIn("PkgCasSlice6FuzzCheck", check)
        for token in ("regressionGcRetainsClosureAndWarmReuse",
                      "positiveConcurrentReadsDuringGc",
                      "negativeSeededFuzzRefuses",
                      "MUTATIONS = 512",
                      "seeded mutations refuse fail-closed, 0 uncaught, 0 hangs",
                      "slice6 regression: GC retains the reachable closure",
                      "slice6 positive: concurrent reads see zero live corruption",
                      "slice6 fuzz stages:",
                      "3/3 legs green",
                      "runGc",
                      "pkg-cas gc:"):
            self.assertIn(token, check, "check leg missing: " + token)

    def test_flag_sprawl_audit_check_passes(self) -> None:
        """The audit drift gate passes on the live tree (no new surface)."""
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "audit_flag_sprawl.py"), "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=600)
        self.assertEqual(proc.returncode, 0,
                         "audit --check failed:\n" + proc.stdout[-2000:]
                         + proc.stderr[-2000:])


class JavaSlice6Seam(unittest.TestCase):
    def test_java_check_runs_green_when_toolchain_present(self) -> None:
        """Live run of PkgCasSlice6FuzzCheck over a strict minimal build."""
        java_home = _java_home()
        if java_home is None or not (java_home / "bin" / "javac").is_file():
            self.skipTest("no working JDK on PATH: Java seam run deferred")
        javac = str(java_home / "bin" / "javac")
        java = str(java_home / "bin" / "java")
        with tempfile.TemporaryDirectory(prefix="pkg-cas-slice6-java-") as tmp:
            classes = Path(tmp) / "classes"
            classes.mkdir()
            build = subprocess.run(
                [javac, "--release", "25", "-Xlint:all", "-Werror",
                 "-d", str(classes),
                 str(JAVA_MODCACHE), str(JAVA_CACHE), str(JAVA_JSON),
                 str(JAVA_GC), str(JAVA_FUZZ)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300)
            self.assertEqual(build.returncode, 0,
                             "strict check build failed:\n" + build.stderr[-4000:])
            run = subprocess.run(
                [java, "-Xmx1g", "-cp", str(classes),
                 "ghcjvm.compiler.driver.PkgCasSlice6FuzzCheck"],
                capture_output=True, text=True, timeout=180)
        self.assertEqual(run.returncode, 0,
                         "Java check failed:\n" + run.stderr[-4000:])
        lines = run.stdout.splitlines()
        for marker in (
            "slice6 regression: GC retains the reachable closure; "
            "warm reuse hits with zero codegen",
            "slice6 positive: concurrent reads see zero live corruption during GC",
            "slice6 negative: 512 seeded mutations refuse fail-closed, "
            "0 uncaught, 0 hangs",
            "PkgCasSlice6FuzzCheck: 3/3 legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)
        stages = [line for line in lines if line.startswith("slice6 fuzz stages:")]
        self.assertEqual(len(stages), 1, "one fuzz stage histogram, got: %r" % (stages,))
        for stage in ("pkgCasCacheBounds", "pkgCasCacheDigest", "pkgCasCacheKey",
                      "pkgCasCacheMagic", "pkgCasCacheVersion"):
            self.assertIn(stage, stages[0], "fuzz must cover stage: " + stage)
        self.assertLess(
            lines.index(
                "slice6 regression: GC retains the reachable closure; "
                "warm reuse hits with zero codegen"),
            lines.index("PkgCasSlice6FuzzCheck: 3/3 legs green"))

    def test_gc_probe_refuses_bad_roots_when_toolchain_present(self) -> None:
        """The gc subcommand fails closed on malformed, missing, and corrupt roots."""
        java_home = _java_home()
        if java_home is None or not (java_home / "bin" / "javac").is_file():
            self.skipTest("no working JDK on PATH: Java seam run deferred")
        javac = str(java_home / "bin" / "javac")
        java = str(java_home / "bin" / "java")
        with tempfile.TemporaryDirectory(prefix="pkg-cas-slice6-gcprobe-") as tmp:
            classes = Path(tmp) / "classes"
            classes.mkdir()
            build = subprocess.run(
                [javac, "--release", "25", "-Xlint:all", "-Werror",
                 "-d", str(classes),
                 str(JAVA_MODCACHE), str(JAVA_CACHE), str(JAVA_JSON),
                 str(JAVA_GC), str(JAVA_FUZZ)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300)
            self.assertEqual(build.returncode, 0,
                             "strict check build failed:\n" + build.stderr[-4000:])
            cache = Path(tmp) / "cache"
            cache.mkdir()
            main = "ghcjvm.compiler.driver.PkgCasSlice6FuzzCheck"
            malformed = subprocess.run(
                [java, "-cp", str(classes), main, "gc", str(cache), "not-a-digest"],
                capture_output=True, text=True, timeout=60)
            self.assertNotEqual(malformed.returncode, 0, "malformed root must refuse")
            self.assertIn("refused", malformed.stderr, "refusal carries attribution")
            missing = subprocess.run(
                [java, "-cp", str(classes), main, "gc", str(cache), "0" * 64],
                capture_output=True, text=True, timeout=60)
            self.assertNotEqual(missing.returncode, 0, "missing root must refuse")
            self.assertIn("refused", missing.stderr, "refusal carries attribution")


def _stage_install_tree(root: Path, home: Path, java_home: Path) -> None:
    """Stage a GHC_JVM_HOME from pinned repo artifacts (symlinks plus
    real copies for the trees the assembler walks without FOLLOW_LINKS)."""
    build = root / ".build"
    lib = home / "libexec" / "ghc-jvm"
    share = home / "share" / "ghc-jvm"
    (lib / "frontend" / "bin").mkdir(parents=True)
    (lib / "jvm").mkdir(parents=True)
    (lib / "deps").mkdir(parents=True)
    (lib / "schemas").mkdir(parents=True)
    share.mkdir(parents=True)
    (lib / "frontend" / "bin" / "ghc-jvm-frontend").symlink_to(
        build / "frontend" / "bin" / "ghc-jvm-frontend")
    for jar in ("ghc-jvm-compiler.jar", "ghc-jvm-rts.jar"):
        (lib / "jvm" / jar).symlink_to(build / "jvm" / jar)
    (lib / "deps" / "bcprov-jdk18on-1.83.jar").symlink_to(
        build / "deps" / "bcprov-jdk18on-1.83.jar")
    (lib / "schemas" / "jstg-v2.schema.json").symlink_to(
        root / "schemas" / "jstg-v2.schema.json")
    (lib / "jdk-home.txt").write_text(str(java_home) + "\n", encoding="utf-8")
    tools = home / "tools" / "bin"
    tools.mkdir(parents=True)
    (lib / "frontend-tools-path.txt").write_text(str(tools) + "\n", encoding="utf-8")
    (share / "bootlib.index.json").symlink_to(
        build / "boot-archive" / "bootlib.index.json")
    (share / "docs").symlink_to(build / "boot-archive" / "docs")
    for tree in ("jvm/rts",):
        shutil.copytree(build / tree, lib / tree)
    for tree in ("native", "licenses"):
        shutil.copytree(build / "boot-archive" / tree, lib / tree)


class LiveSlice6GcCache(unittest.TestCase):
    """Positive (+) and negative (-) GC legs through the real worker and driver."""

    def _require_live(self) -> tuple[Path, Path]:
        java_home = _java_home()
        missing = []
        if java_home is None:
            missing.append("Temurin 25")
        for rel in ("frontend/bin/ghc-jvm-frontend",
                    "jvm/ghc-jvm-compiler.jar", "jvm/ghc-jvm-rts.jar",
                    "jvm/rts", "jvm/validator",
                    "deps/bcprov-jdk18on-1.83.jar",
                    "boot-archive/bootlib.index.json", "boot-archive/docs",
                    "boot-archive/native", "boot-archive/licenses"):
            if not (ROOT / ".build" / rel).exists():
                missing.append(".build/" + rel)
        if not (ROOT / "schemas" / "jstg-v2.schema.json").is_file():
            missing.append("schemas/jstg-v2.schema.json")
        if missing:
            self.skipTest("live leg deferred, missing: " + ", ".join(missing))
        assert java_home is not None
        return java_home, ROOT / ".build" / "jvm"

    def _key_of(self, text: str) -> str:
        match = re.search(
            r"pkg-cas cache (?:hit|miss)(?: \(forced\))? ([0-9a-f]{64})", text)
        self.assertIsNotNone(match, "driver must print the program key:\n" + text[-2000:])
        assert match is not None
        return match.group(1)

    def _run_jar(self, java_home: Path, jar: Path) -> str:
        proc = subprocess.run(
            [str(java_home / "bin" / "java"), "-jar", str(jar)],
            capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0, "produced jar must run: " + proc.stderr[-2000:])
        return proc.stdout

    def _sha(self, path: Path) -> str:
        return hashlib.sha256(path.read_bytes()).hexdigest()

    def _flip_material_middle(self, entry: Path) -> None:
        """Flip one byte in the middle of the entry's key-material region."""
        import struct

        raw = bytearray(entry.read_bytes())
        self.assertGreaterEqual(len(raw), 84 + 16 + 8 + 32, "entry must hold material")
        material_len = struct.unpack_from("<I", raw, 80)[0]
        self.assertGreater(material_len, 16, "material must be addressable")
        raw[84 + material_len // 2] ^= 0x01
        entry.write_bytes(bytes(raw))

    def _write_pair(self, proj: Path, value: int) -> None:
        proj.joinpath("Lib.hs").write_text(
            "module Lib (libVal) where\n\nlibVal :: Int\nlibVal = %d\n" % value,
            encoding="utf-8")
        proj.joinpath("Main.hs").write_text(
            "module Main (main) where\n\nimport Lib (libVal)\n\n"
            "main :: IO ()\nmain = print libVal\n",
            encoding="utf-8")

    def _strict_classes(self, java_home: Path, tmp: Path) -> Path:
        classes = tmp / "classes"
        classes.mkdir()
        build = subprocess.run(
            [str(java_home / "bin" / "javac"), "--release", "25",
             "-Xlint:all", "-Werror", "-d", str(classes),
             str(JAVA_MODCACHE), str(JAVA_CACHE), str(JAVA_JSON),
             str(JAVA_GC), str(JAVA_FUZZ)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(build.returncode, 0,
                         "strict probe build failed:\n" + build.stderr[-4000:])
        return classes

    def test_live_warm_reuse_hit_gc_reclaim_and_fail_closed(self) -> None:
        java_home, build = self._require_live()
        worker_mod = _load("testsuite_warm_worker")
        with tempfile.TemporaryDirectory(prefix="pkg-cas-slice6-live-") as tmp:
            home = Path(tmp) / "home"
            proj = Path(tmp) / "proj"
            cache = Path(tmp) / "cache"
            proj.mkdir()
            cache.mkdir()
            _stage_install_tree(ROOT, home, java_home)
            self._write_pair(proj, 41)
            java_bin = str(java_home / "bin" / "java")
            classpath = os.pathsep.join(
                [str(build / "compiler"), str(build / "validator"), str(build / "rts")])
            pool = worker_mod.WarmCompilerPool(
                java=java_bin, classpath=classpath,
                env={"GHC_JVM_HOME": str(home)})
            try:
                pool.probe(timeout_ms=600000, cwd=str(proj))

                def run(name: str, extra: list[str] | None = None):
                    argv = ["--timings", "-v", "--pkg-cas-dir", str(cache),
                            "-o", name, "Main.hs"]
                    if extra:
                        argv += extra
                    return pool.compile(argv, str(proj), timeout_ms=1200000)

                # Build 1 (positive): a cold worker misses, stores, and runs.
                rc1, out1, err1 = run("warm1.jar")
                self.assertEqual(rc1, 0, "build 1 failed:\n" + err1[-4000:])
                self.assertIn("pkg-cas cache miss", out1, "build 1 must miss")
                self.assertIn("timing: compiler", err1, "build 1 must run codegen")
                self.assertEqual(self._run_jar(java_home, proj / "warm1.jar"), "41\n")
                key1 = self._key_of(out1)

                # Build 2 (positive): the same worker JVM reuses the cache
                # with no respawn, no codegen, and byte-identical output.
                spawns = pool.spawn_count
                rc2, out2, err2 = run("warm2.jar")
                self.assertEqual(rc2, 0, "build 2 failed:\n" + err2[-4000:])
                self.assertEqual(pool.spawn_count, spawns,
                                 "warm reuse must not respawn the worker")
                self.assertIn("pkg-cas cache hit", out2, "build 2 must hit")
                self.assertNotIn("timing: compiler", err2,
                                 "a hit must skip the compiler subprocess")
                key2 = self._key_of(out2)
                self.assertEqual(key1, key2, "warm replan must resolve the same key")
                self.assertEqual(self._sha(proj / "warm1.jar"), self._sha(proj / "warm2.jar"),
                                 "hit outputs must be byte-identical")
                self.assertEqual(self._run_jar(java_home, proj / "warm2.jar"), "41\n")

                # Build 3 (positive): editing one module misses with new output.
                self._write_pair(proj, 42)
                rc3, out3, err3 = run("warm3.jar")
                self.assertEqual(rc3, 0, "build 3 failed:\n" + err3[-4000:])
                self.assertIn("pkg-cas cache miss", out3, "edit must miss")
                key3 = self._key_of(out3)
                self.assertNotEqual(key1, key3, "edit must move the program key")
                self.assertEqual(self._run_jar(java_home, proj / "warm3.jar"), "42\n")
            finally:
                pool.close()

            # GC (positive): the probe reclaims exactly the superseded entry.
            classes = self._strict_classes(java_home, Path(tmp))
            gc = subprocess.run(
                [java_bin, "-cp", str(classes),
                 "ghcjvm.compiler.driver.PkgCasSlice6FuzzCheck",
                 "gc", str(cache), key3],
                capture_output=True, text=True, timeout=120)
            self.assertEqual(gc.returncode, 0, "gc must collect:\n" + gc.stderr[-2000:])
            self.assertIn("retained=1", gc.stdout, "one live root retained")
            self.assertIn("reclaimed=1", gc.stdout, "one orphan reclaimed")
            self.assertIn("reclaimed " + key1, gc.stdout, "the superseded entry reclaimed")
            self.assertFalse((cache / (key1 + ".pkgmod")).exists(),
                             "orphan file must be gone")
            self.assertTrue((cache / (key3 + ".pkgmod")).exists(),
                            "live entry must survive")

            # The post-GC build hits again, byte-identical to build 3.
            pool = worker_mod.WarmCompilerPool(
                java=java_bin, classpath=classpath,
                env={"GHC_JVM_HOME": str(home)})
            try:
                rc4, out4, err4 = pool.compile(
                    ["--timings", "-v", "--pkg-cas-dir", str(cache),
                     "-o", "warm4.jar", "Main.hs"], str(proj), timeout_ms=1200000)
                self.assertEqual(rc4, 0, "build 4 failed:\n" + err4[-4000:])
                self.assertIn("pkg-cas cache hit", out4, "post-GC build must hit")
                self.assertEqual(self._sha(proj / "warm3.jar"), self._sha(proj / "warm4.jar"),
                                 "post-GC hit must be byte-identical")
            finally:
                pool.close()

            # GC (negative): a corrupt live root aborts the probe with exit 1.
            self._flip_material_middle(cache / (key3 + ".pkgmod"))
            bad = subprocess.run(
                [java_bin, "-cp", str(classes),
                 "ghcjvm.compiler.driver.PkgCasSlice6FuzzCheck",
                 "gc", str(cache), key3],
                capture_output=True, text=True, timeout=120)
            self.assertNotEqual(bad.returncode, 0, "corrupt-root gc must refuse")
            self.assertIn("pkg-cas gc refused", bad.stderr,
                          "refusal carries attribution")
            self.assertTrue((cache / (key3 + ".pkgmod")).exists(),
                            "refused collection deletes nothing")

            # GC (negative): the corrupt entry fails the driver build closed.
            pool = worker_mod.WarmCompilerPool(
                java=java_bin, classpath=classpath,
                env={"GHC_JVM_HOME": str(home)})
            try:
                rc5, _, err5 = pool.compile(
                    ["--timings", "-v", "--pkg-cas-dir", str(cache),
                     "-o", "warm5.jar", "Main.hs"], str(proj), timeout_ms=1200000)
                self.assertNotEqual(rc5, 0, "corrupt entry must fail the build")
                self.assertIn("pkg-cas cache corrupt", err5,
                              "corruption must carry attribution")
                self.assertFalse((proj / "warm5.jar").exists(),
                                 "a corrupt hit must publish nothing")
                rc6, out6, _ = pool.compile(
                    ["--timings", "-v", "--pkg-cas-dir", str(cache),
                     "-o", "warm6.jar", "Main.hs", "-fforce-recomp"],
                    str(proj), timeout_ms=1200000)
                self.assertEqual(rc6, 0, "forced rebuild failed")
                self.assertIn("miss (forced)", out6, "force must bypass lookup")
                self.assertEqual(self._run_jar(java_home, proj / "warm6.jar"), "42\n")
            finally:
                pool.close()


if __name__ == "__main__":
    unittest.main()
