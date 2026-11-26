# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Track #1 Slice 4 (live-driver ``.pkg-cas`` cache).

``ghcjvm.compiler.driver.PkgCasDriverCache`` (production) plus
``ghcjvm.compiler.driver.PkgCasDriverCacheCheck`` (harness) wire the
Slice 3 content-addressed module cache into the live
``SourceDriver`` / ``DriverPipeline`` compilation as an opt-in,
default-off program cache: the whole compiled program jar is keyed on
the exact fresh JSTG document bytes plus the boot snapshot, the JSTG
ABI, the opt level, and the effective frontend flags.

Regression: an unset or blank cache directory is the identity opt-out
(``resolveCacheDir`` empty on both spells, default builds
byte-identical), ``-fforce-recomp`` bypasses lookup while staying out
of key material, and the pinned program-key vector matches the
independent SHA-256 computation recomputed in Python below (no shared
code with the Java).

Positive (+): the first live multi-module ``.hs`` build through the
real ``SourceDriver`` misses and stores one program entry; the second
build is a verified hit with no compiler subprocess (no ``timing:
compiler`` phase) and a byte-identical ``.jar`` that runs to
byte-identical stdout; editing the imported module misses under a new
key with updated downstream output; a forced rebuild repopulates the
corrupt entry and the next plain build hits again.

Negative (-): bit-flips, truncation, magic/version/key skew, malformed
documents, and illegal inputs all fail closed with an attributed
``CacheCorruptException`` stage or a loud construction error, and a
corrupt live program entry fails the whole ``SourceDriver`` build with
``pkg-cas cache corrupt`` while publishing nothing.

The Java check class under test is
``ghcjvm.compiler.driver.PkgCasDriverCacheCheck``: it is named here so
the Java-gating test observes a whole-token mention, and it runs live
whenever a JDK 25 is present (otherwise that single leg skips loudly
instead of faking green). The live-driver leg runs only when a stageable
install tree is present (pinned frontend, boot archive, compiler/RTS
jars, Temurin 25); otherwise it skips loudly.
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
JAVA_CHECK = (
    ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"
    / "driver" / "PkgCasDriverCacheCheck.java"
)
JAVA_PIPELINE = (
    ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
    / "driver" / "DriverPipeline.java"
)
JAVA_SOURCE = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "SourceDriver.java"

# Pinned Slice 4 key vector: the Java check hardcodes the same values,
# and the oracle test below recomputes them from scratch in Python.
VECTOR_UTIL = hashlib.sha256(b"driver-util-1").hexdigest()
VECTOR_LIB = hashlib.sha256(b"driver-lib-1").hexdigest()
VECTOR_MAIN = hashlib.sha256(b"driver-main-1").hexdigest()
VECTOR_IH_LIB_UTIL = hashlib.md5(b"iface-lib-util").hexdigest()
VECTOR_IH_MAIN_LIB = hashlib.md5(b"iface-main-lib").hexdigest()
VECTOR_BOOT = hashlib.sha256(b"boot-a").hexdigest()
VECTOR_KUTIL = "3933ae2c541d08f42aa23b4024fce50f89ad114108680c465555912eb27b382e"
VECTOR_KLIB = "badfb3943610334ba542e720552ab6688179f9e8b013ade75478b42ae2f040ee"
VECTOR_KMAIN = "5db980dcb082b4f7db9dc333b7da24a3f609812e481163b9fc9ef7757a54328c"
VECTOR_PROGRAM_DIGEST = (
    "17475e5e4fddce9b08cc046f6f5eb84c94a8bb0c0d2aadeeb4fa89fa77a8ede7")
VECTOR_PROGRAM_KEY = (
    "b9577b693d77f763d99b662ace3aa893936d0228e110658b3f0267f58b3ea5a7")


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
    def test_pinned_vector_recomputes_from_scratch(self) -> None:
        """Regression: the pinned vector is the true SHA-256 of the material."""
        abi, opt = "jstg-2.3-draft", "-O1"
        self.assertEqual(
            VECTOR_UTIL, hashlib.sha256(b"driver-util-1").hexdigest())
        self.assertEqual(
            VECTOR_IH_LIB_UTIL, hashlib.md5(b"iface-lib-util").hexdigest())
        self.assertEqual(len(VECTOR_IH_LIB_UTIL), 32,
                         "interface hashes are the opaque 32-hex token, not SHA-256")
        keys = {
            "Util": hashlib.sha256(
                _canonical_material("Util", VECTOR_UTIL, abi, opt, [], {})).hexdigest(),
            "Lib": hashlib.sha256(
                _canonical_material(
                    "Lib", VECTOR_LIB, abi, opt, [], {"Util": VECTOR_UTIL})).hexdigest(),
            "Main": hashlib.sha256(
                _canonical_material(
                    "Main", VECTOR_MAIN, abi, opt, [], {"Lib": VECTOR_LIB})).hexdigest(),
        }
        self.assertEqual(keys["Util"], VECTOR_KUTIL, "pinned Util module key")
        self.assertEqual(keys["Lib"], VECTOR_KLIB, "pinned Lib module key")
        self.assertEqual(keys["Main"], VECTOR_KMAIN, "pinned Main module key")
        digests = {"Lib": VECTOR_LIB, "Main": VECTOR_MAIN, "Util": VECTOR_UTIL}
        edges = {"Lib->Util": VECTOR_IH_LIB_UTIL, "Main->Lib": VECTOR_IH_MAIN_LIB}
        program_digest = hashlib.sha256(
            _canonical_program_digest(digests, edges, [VECTOR_BOOT])).hexdigest()
        self.assertEqual(program_digest, VECTOR_PROGRAM_DIGEST, "pinned program digest")
        program_key = hashlib.sha256(
            _canonical_material("program", program_digest, abi, opt, [], keys)).hexdigest()
        self.assertEqual(program_key, VECTOR_PROGRAM_KEY, "pinned program key")
        # The Java check hardcodes the same vector: a format drift in the
        # Java renderer breaks the live leg against this oracle.
        check = JAVA_CHECK.read_text(encoding="utf-8")
        for token in (VECTOR_UTIL, VECTOR_LIB, VECTOR_MAIN,
                      VECTOR_IH_LIB_UTIL, VECTOR_IH_MAIN_LIB, VECTOR_BOOT,
                      VECTOR_KUTIL, VECTOR_KLIB, VECTOR_KMAIN,
                      VECTOR_PROGRAM_DIGEST, VECTOR_PROGRAM_KEY):
            self.assertIn(token, check, "check must pin the vector: " + token[:16])


class NoteCrossReferences(unittest.TestCase):
    def test_notes_defined_once_and_cross_referenced(self) -> None:
        cache = JAVA_CACHE.read_text(encoding="utf-8")
        check = JAVA_CHECK.read_text(encoding="utf-8")
        bare_cache = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", cache)
        bare_check = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", check)
        self.assertEqual(
            len(re.findall(r"Note \[PkgCas Driver Cache\]", bare_cache)), 1,
            "production cache defines the Note exactly once")
        self.assertEqual(
            len(re.findall(r"Note \[PkgCas Driver Cache\]", bare_check)), 0,
            "check must See-reference, not redefine, the Note")
        self.assertIn("See Note [PkgCas Driver Cache]", check)
        titles = set(re.findall(r"See\s+Note\s*\[([^\]\n]+)\]", cache + check))
        self.assertIn("PkgCas Driver Cache", titles)
        self.assertNotIn("PkgCas Module Cache", titles,
                         "Slice 4 owns its Note; Slice 3 keeps its own file")

    def test_seam_files_are_lint_clean(self) -> None:
        findings, _ = lint.lint_roots(
            [JAVA_CACHE, JAVA_CHECK, JAVA_PIPELINE, JAVA_SOURCE])
        self.assertEqual(findings, [], "lint findings on the seam files: %r" % (findings,))


class SeamPresence(unittest.TestCase):
    def test_driver_cache_seam_present(self) -> None:
        """Regression: the wiring exists in exactly the three seam files."""
        for path in (JAVA_CACHE, JAVA_CHECK, JAVA_PIPELINE, JAVA_SOURCE):
            self.assertTrue(path.is_file(), "missing seam file: " + str(path))
        cache = JAVA_CACHE.read_text(encoding="utf-8")
        for token in ("ENV_DIR", "PROP_DIR", "CLI_FLAG", "FORCE_RECOMP",
                      "PROGRAM_MODULE", "PROGRAM_DOMAIN",
                      "GHC_JVM_PKG_CAS_DIR", "ghcjvm.pkgCasDir", "--pkg-cas-dir",
                      "-fforce-recomp", "resolveCacheDir", "isForceRecomp",
                      "cacheExtraArgs", "planForDocuments", "moduleKeys",
                      "moduleNameOf", "importsOf", "programDigestHex",
                      "lookupProgram", "storeProgram", "ProgramEntry",
                      "ProgramPlan", "CacheCorruptException",
                      "Note [PkgCas Driver Cache]"):
            self.assertIn(token, cache, "cache seam missing: " + token)
        # Interface hashes ride as opaque tokens, never redefined digests.
        self.assertIn("opaque", cache, "interface-hash opacity must be documented")
        pipeline = JAVA_PIPELINE.read_text(encoding="utf-8")
        for token in ("pkgCasBefore", "pkgCasRestore", "pkgCasStore",
                      "PkgCasReady", "PkgCasAttempt", "pkg-cas cache ",
                      "pkg-cas cache corrupt"):
            self.assertIn(token, pipeline, "pipeline wiring missing: " + token)
        source = JAVA_SOURCE.read_text(encoding="utf-8")
        for token in ("--pkg-cas-dir", "PkgCasDriverCache", "PROP_DIR"):
            self.assertIn(token, source, "CLI wiring missing: " + token)
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertIn("PkgCasDriverCacheCheck", check)
        for token in ("emptyCacheMissesAndVectorPinned",
                      "secondProgramCompileHitsWithoutCodegen",
                      "upstreamEditInvalidatesProgramButKeepsUtilKey",
                      "bitFlipAndTruncationRefuse",
                      "forceRecompBypassesButRepopulatesAndBadInputsThrow",
                      "magicAndVersionSkewRefuseAndConcurrentStable",
                      "CacheCorruptException",
                      "6/6 legs green"):
            self.assertIn(token, check, "check leg missing: " + token)

    def test_default_builds_ignore_the_cache(self) -> None:
        """Regression: with no directory configured the driver is untouched."""
        pipeline = JAVA_PIPELINE.read_text(encoding="utf-8")
        self.assertIn("PkgCasReady(null, null)", pipeline,
                      "unset directory must be the identity opt-out")
        cache = JAVA_CACHE.read_text(encoding="utf-8")
        self.assertIn("Optional.empty()", cache, "blank spells the opt-out")
        # The hit path never runs without a directory: lookup and store
        # both sit behind the pkgCasBefore gate.
        self.assertLess(pipeline.index("PkgCasReady pkgCasReady = pkgCasBefore"),
                        pipeline.index("pkgCasRestore("))

    def test_flag_sprawl_registry_names_the_new_surface(self) -> None:
        """Regression: the registerable surface (env + sysprop) is present.

        Bare ``--`` driver spellings are not a registry kind (precedent:
        ``--frontend-cotune`` and friends are absent); the environment
        and the system property are the tracked surface.
        """
        import json
        registry = json.loads(
            (ROOT / "docs" / "reports" / "flag-sprawl-registry.json").read_text(
                encoding="utf-8"))
        by_name = {flag["name"]: flag for flag in registry["flags"]}
        for name in ("GHC_JVM_PKG_CAS_DIR", "ghcjvm.pkgCasDir"):
            self.assertIn(name, by_name, "registry must name the new surface: " + name)
        # The env rides harness plumbing (FRONTEND_COTUNE precedent); the
        # property is a real production-read toggle, so it must not sit
        # in retire-dead with the mention-only phantoms.
        self.assertEqual(by_name["GHC_JVM_PKG_CAS_DIR"]["bucket"], "keep-diagnostic")
        self.assertEqual(by_name["ghcjvm.pkgCasDir"]["bucket"], "retire-commit-default")
        self.assertGreater(by_name["ghcjvm.pkgCasDir"]["production_reads"], 0,
                           "the property must have a production reader")

    def test_flag_sprawl_audit_check_passes(self) -> None:
        """The audit drift gate passes on the live tree."""
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "audit_flag_sprawl.py"), "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=600)
        self.assertEqual(proc.returncode, 0,
                         "audit --check failed:\n" + proc.stdout[-2000:]
                         + proc.stderr[-2000:])


class JavaDriverCacheSeam(unittest.TestCase):
    def test_java_check_runs_green_when_toolchain_present(self) -> None:
        """Live run of PkgCasDriverCacheCheck over a strict minimal build."""
        java_home = _java_home()
        if java_home is None or not (java_home / "bin" / "javac").is_file():
            self.skipTest("no working JDK on PATH: Java seam run deferred")
        javac = str(java_home / "bin" / "javac")
        java = str(java_home / "bin" / "java")
        with tempfile.TemporaryDirectory(prefix="pkg-cas-driver-cache-java-") as tmp:
            classes = Path(tmp) / "classes"
            classes.mkdir()
            build = subprocess.run(
                [javac, "--release", "25", "-Xlint:all", "-Werror",
                 "-d", str(classes),
                 str(JAVA_MODCACHE), str(JAVA_CACHE), str(JAVA_JSON),
                 str(JAVA_CHECK)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300)
            self.assertEqual(build.returncode, 0,
                             "strict check build failed:\n" + build.stderr[-4000:])
            run = subprocess.run(
                [java, "-Xmx1g", "-cp", str(classes),
                 "ghcjvm.compiler.driver.PkgCasDriverCacheCheck"],
                capture_output=True, text=True, timeout=120)
        self.assertEqual(run.returncode, 0,
                         "Java check failed:\n" + run.stderr[-4000:])
        lines = run.stdout.splitlines()
        for marker in (
            "regression: empty cache misses and the program key vector is pinned",
            "positive: second program plan hits with zero codegen calls",
            "positive: upstream edit invalidates exactly the edited closure",
            "negative: bit-flip and truncation refuse fail-closed",
            "negative: forced rebuilds repopulate and bad inputs throw",
            "negative: magic and version skew refuse; concurrent lookups stay stable",
            "PkgCasDriverCacheCheck: 6/6 legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)
        self.assertLess(
            lines.index("regression: empty cache misses and the program key vector is pinned"),
            lines.index("PkgCasDriverCacheCheck: 6/6 legs green"))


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


class LiveDriverProgramCache(unittest.TestCase):
    """Positive (+) and negative (-) legs through the real driver."""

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
            self.skipTest("live-driver leg deferred, missing: " + ", ".join(missing))
        assert java_home is not None
        return java_home, ROOT / ".build" / "jvm"

    def _driver(self, java_home: Path, build: Path, home: Path, proj: Path,
                args: list[str], timeout: int = 1500):
        cp = os.pathsep.join(
            [str(build / "compiler"), str(build / "validator"), str(build / "rts")])
        env = dict(os.environ)
        env["JAVA_HOME"] = str(java_home)
        env["GHC_JVM_HOME"] = str(home)
        env["PATH"] = str(java_home / "bin") + os.pathsep + env.get("PATH", "")
        return subprocess.run(
            [str(java_home / "bin" / "java"), "-Xmx1g", "-cp", cp,
             "ghcjvm.compiler.SourceDriver", *args],
            cwd=str(proj), env=env,
            capture_output=True, text=True, timeout=timeout)

    def _run_jar(self, java_home: Path, jar: Path) -> str:
        proc = subprocess.run(
            [str(java_home / "bin" / "java"), "-jar", str(jar)],
            capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0, "produced jar must run: " + proc.stderr[-2000:])
        return proc.stdout

    def _sha(self, path: Path) -> str:
        return hashlib.sha256(path.read_bytes()).hexdigest()

    def test_live_multi_module_hit_invalidation_and_fail_closed(self) -> None:
        java_home, build = self._require_live()
        with tempfile.TemporaryDirectory(prefix="pkg-cas-slice4-live-") as tmp:
            home = Path(tmp) / "home"
            proj = Path(tmp) / "proj"
            cache = Path(tmp) / "cache"
            proj.mkdir()
            cache.mkdir()
            _stage_install_tree(ROOT, home, java_home)
            (proj / "Lib.hs").write_text(
                "module Lib (greet) where\n\ngreet :: String\n"
                "greet = \"hello-pkgcas-1\"\n", encoding="utf-8")
            (proj / "Main.hs").write_text(
                "module Main (main) where\n\nimport Lib (greet)\n\n"
                "main :: IO ()\nmain = putStrLn greet\n", encoding="utf-8")

            # Build 1: miss, store, publish, run.
            first = self._driver(java_home, build, home, proj,
                                 ["--timings", "-v", "--pkg-cas-dir", str(cache),
                                  "-o", "hello1.jar", "Main.hs"])
            self.assertEqual(first.returncode, 0, "build 1 failed:\n" + first.stderr[-4000:])
            self.assertIn("pkg-cas cache miss", first.stdout, "build 1 must miss")
            self.assertIn("timing: compiler", first.stderr, "build 1 must run codegen")
            self.assertEqual(len(list(cache.glob("*.pkgmod"))), 1, "build 1 must store one entry")
            self.assertEqual(self._run_jar(java_home, proj / "hello1.jar"), "hello-pkgcas-1\n")

            # Build 2: verified hit, no codegen, byte-identical jar and stdout.
            second = self._driver(java_home, build, home, proj,
                                  ["--timings", "-v", "--pkg-cas-dir", str(cache),
                                   "-o", "hello2.jar", "Main.hs"])
            self.assertEqual(second.returncode, 0, "build 2 failed:\n" + second.stderr[-4000:])
            self.assertIn("pkg-cas cache hit", second.stdout, "build 2 must hit")
            self.assertNotIn("timing: compiler", second.stderr,
                             "a hit must skip the compiler subprocess")
            self.assertEqual(self._sha(proj / "hello1.jar"), self._sha(proj / "hello2.jar"),
                             "hit outputs must be byte-identical")
            self.assertEqual(self._run_jar(java_home, proj / "hello2.jar"), "hello-pkgcas-1\n")

            # Build 3: editing the imported module misses under a new key.
            (proj / "Lib.hs").write_text(
                "module Lib (greet) where\n\ngreet :: String\n"
                "greet = \"hello-pkgcas-2\"\n", encoding="utf-8")
            third = self._driver(java_home, build, home, proj,
                                 ["--timings", "-v", "--pkg-cas-dir", str(cache),
                                  "-o", "hello3.jar", "Main.hs"])
            self.assertEqual(third.returncode, 0, "build 3 failed:\n" + third.stderr[-4000:])
            self.assertIn("pkg-cas cache miss", third.stdout, "edit must miss")
            self.assertNotEqual(self._sha(proj / "hello1.jar"), self._sha(proj / "hello3.jar"),
                                "edit must change the published jar")
            self.assertEqual(self._run_jar(java_home, proj / "hello3.jar"), "hello-pkgcas-2\n")

            # Build 4 (negative): a bit-flipped entry fails closed, publishing nothing.
            entries = sorted(cache.glob("*.pkgmod"))
            self.assertTrue(entries, "cache must hold entries before corruption")
            newest = max(entries, key=lambda p: p.stat().st_mtime)
            raw = bytearray(newest.read_bytes())
            raw[len(raw) - 40] ^= 0x01
            newest.write_bytes(bytes(raw))
            fourth = self._driver(java_home, build, home, proj,
                                  ["--timings", "-v", "--pkg-cas-dir", str(cache),
                                   "-o", "hello4.jar", "Main.hs"])
            self.assertNotEqual(fourth.returncode, 0, "corrupt entry must fail the build")
            self.assertIn("pkg-cas cache corrupt", fourth.stderr,
                          "corruption must carry attribution")
            self.assertFalse((proj / "hello4.jar").exists(),
                             "a corrupt hit must publish nothing")

            # Build 5 (positive): -fforce-recomp bypasses lookup and repopulates.
            fifth = self._driver(java_home, build, home, proj,
                                 ["--timings", "-v", "--pkg-cas-dir", str(cache),
                                  "-fforce-recomp", "-o", "hello5.jar", "Main.hs"])
            self.assertEqual(fifth.returncode, 0, "build 5 failed:\n" + fifth.stderr[-4000:])
            self.assertIn("miss (forced)", fifth.stdout, "force must bypass lookup")
            self.assertIn("timing: compiler", fifth.stderr, "force must run codegen")
            self.assertEqual(self._run_jar(java_home, proj / "hello5.jar"), "hello-pkgcas-2\n")

            # Build 6: the repopulated entry hits again, byte-identical to build 5.
            sixth = self._driver(java_home, build, home, proj,
                                 ["--timings", "-v", "--pkg-cas-dir", str(cache),
                                  "-o", "hello6.jar", "Main.hs"])
            self.assertEqual(sixth.returncode, 0, "build 6 failed:\n" + sixth.stderr[-4000:])
            self.assertIn("pkg-cas cache hit", sixth.stdout, "repopulated entry must hit")
            self.assertEqual(self._sha(proj / "hello5.jar"), self._sha(proj / "hello6.jar"),
                             "post-force hit must be byte-identical")

            # Default-off lane still builds when the cache is unset.
            plain = self._driver(java_home, build, home, proj,
                                 ["-o", "hello0.jar", "Main.hs"])
            self.assertEqual(plain.returncode, 0,
                             "unset cache must not break default builds:\n"
                             + plain.stderr[-4000:])
            self.assertEqual(self._run_jar(java_home, proj / "hello0.jar"), "hello-pkgcas-2\n")


if __name__ == "__main__":
    unittest.main()
