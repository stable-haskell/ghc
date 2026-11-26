# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Track #1 Slice 3 (``.pkg-cas`` module cache).

``ghcjvm.compiler.driver.PkgCasModuleCache`` (production) plus
``ghcjvm.compiler.driver.PkgCasModuleCacheCheck`` (harness) extend the
``.pkg-cas`` verification/projection hook (Slices 1-2) into deterministic
multi-module content-addressed caching across source-build compiles:
the cache key covers the normalized MSTG digest plus the ``JSTG ABI``,
the compiler options, and the transitive dependency ``pkg-cas`` hashes;
a clean second multi-module compile is a verified cache hit with zero
backend codegen calls and byte-identical assembled jars; an upstream
``.hs`` edit deterministically misses exactly the edited closure; and
bit-flipped, truncated, or digest-skewed entries fail closed with an
attributed stage, never a silent pass or substituted bytes.

Regression: an empty cache directory is miss-only, key derivation is
deterministic, and a pinned key vector matches the independent SHA-256
computation recomputed in Python below (no shared code with the Java).

Positive (+): the first three-module compile stores three entries; the
second compile is three verified hits with zero codegen calls and a
byte-identical assembled jar; editing the upstream digest misses exactly
the edited module plus its transitive dependent while the unrelated
module stays hit, and the post-edit compile returns to all hits.

Negative (-): bit-flips (material and trailer), truncation, empty files,
magic/version skew, embedded-key skew, dependency-digest mismatch,
ABI/opt/arg skew, null/blank/malformed inputs, and out-of-order
schedules all fail closed with an attributed
``CacheCorruptException`` stage or a loud construction error, and the
cache stays usable for every other module under concurrent lookups.

The Java check class under test is
``ghcjvm.compiler.driver.PkgCasModuleCacheCheck``: it is named here so
the Java-gating test observes a whole-token mention, and it runs live
whenever a JDK 25 is present (otherwise that single leg skips loudly
instead of faking green).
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
    / "driver" / "PkgCasModuleCache.java"
)
JAVA_CHECK = (
    ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"
    / "driver" / "PkgCasModuleCacheCheck.java"
)

# Pinned key vector: the Java check hardcodes the same triple, and the
# oracle test below recomputes it from scratch in Python.
VECTOR_MSTG = hashlib.sha256(b"mstg:Main").hexdigest()
VECTOR_DEP = hashlib.sha256(b"key:Util").hexdigest()
VECTOR_KEY = "8307e38c5cdcdfba412a895a48e339b799b105032e79b306a035c551cc7ced73"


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


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _java_home() -> Path | None:
    raw = os.environ.get("JAVA_HOME", "")
    if raw and Path(raw).is_dir():
        return Path(raw)
    cands = sorted(Path("/nix/store").glob("*-temurin-bin-25*"))
    return cands[0] if cands else None


class KeyVectorOracle(unittest.TestCase):
    def test_pinned_vector_recomputes_from_scratch(self) -> None:
        """Regression: the pinned vector is the true SHA-256 of the material."""
        self.assertEqual(
            VECTOR_MSTG,
            "cdada289aca11c2ae57433a02e19b1e30be78deda0397367fcf6144a224c0c95")
        self.assertEqual(
            VECTOR_DEP,
            "efefa05485201be6e073d39933c8b66c6463c2da7a05fb4abb8546e72703ba82")
        material = _canonical_material(
            "Main", VECTOR_MSTG, "jstg-2.3-draft", "-O1",
            ["-DNAME=1"], {"Util": VECTOR_DEP})
        self.assertEqual(
            hashlib.sha256(material).hexdigest(), VECTOR_KEY,
            "canonical material must hash to the pinned key")
        # The Java check hardcodes the same vector: a format drift in the
        # Java renderer breaks the live leg against this oracle.
        check = JAVA_CHECK.read_text(encoding="utf-8")
        for token in (VECTOR_MSTG, VECTOR_DEP, VECTOR_KEY):
            self.assertIn(token, check, "check must pin the vector: " + token[:16])


class NoteCrossReferences(unittest.TestCase):
    def test_notes_defined_once_and_cross_referenced(self) -> None:
        cache = JAVA_CACHE.read_text(encoding="utf-8")
        check = JAVA_CHECK.read_text(encoding="utf-8")
        # Mirror the linter: a See-reference is not a definition.
        bare_cache = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", cache)
        bare_check = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", check)
        self.assertEqual(
            len(re.findall(r"Note \[PkgCas Module Cache\]", bare_cache)), 1,
            "production cache defines the Note exactly once")
        self.assertEqual(
            len(re.findall(r"Note \[PkgCas Module Cache\]", bare_check)), 0,
            "check must See-reference, not redefine, the Note")
        self.assertIn("See Note [PkgCas Module Cache]", check)
        titles = set(re.findall(r"See\s+Note\s*\[([^\]\n]+)\]", cache + check))
        self.assertEqual(titles, {"PkgCas Module Cache"},
                         "no dangling or foreign Note references: %r" % (titles,))

    def test_seam_files_are_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([JAVA_CACHE, JAVA_CHECK])
        self.assertEqual(findings, [], "lint findings on the seam files: %r" % (findings,))


class JavaModuleCacheSeam(unittest.TestCase):
    def test_seam_and_check_present_with_triad_legs(self) -> None:
        """The cache, and its check with all triad legs, are in place."""
        for path in (JAVA_CACHE, JAVA_CHECK):
            self.assertTrue(path.is_file(), "missing seam file: " + str(path))
        cache = JAVA_CACHE.read_text(encoding="utf-8")
        for token in ("KEY_DOMAIN", "JSTG_ABI_CURRENT", "jstg-2.3-draft",
                      "ENTRY_MAGIC", "ENTRY_VERSION", "STAGE_MAGIC",
                      "STAGE_VERSION", "STAGE_KEY", "STAGE_DIGEST",
                      "STAGE_BOUNDS", "CacheCorruptException", "ModuleSpec",
                      "ModuleCodegen", "CompileResult", "cacheKey",
                      "renderMaterial", "sha256Hex", "lookup", "store",
                      "compileModules", "assembleJar", "topological",
                      "Note [PkgCas Module Cache]"):
            self.assertIn(token, cache, "cache missing: " + token)
        # Stores bind the material to the key before writing.
        self.assertIn("refusing store", cache,
                      "store must refuse material that re-derives another key")
        # Whole-token mention keeps PkgCasModuleCacheCheck gated: the
        # Java-gating test requires a gate-reachable file naming it.
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertIn("PkgCasModuleCacheCheck", check)
        for token in ("emptyCacheIsMissOnlyAndKeyDeterministic",
                      "secondCompileHitsWithoutCodegen",
                      "upstreamEditMissesAndUpdatesDependents",
                      "bitFlipAndTruncationRefuse",
                      "depDigestMismatchAndSkewMissNeverHit",
                      "corruptMagicVersionAndConcurrentStable",
                      "CacheCorruptException",
                      "6/6 legs green"):
            self.assertIn(token, check, "check leg missing: " + token)

    def test_java_check_runs_green_when_toolchain_present(self) -> None:
        """Live run of PkgCasModuleCacheCheck over a strict minimal build."""
        java_home = _java_home()
        if java_home is None or not (java_home / "bin" / "javac").is_file():
            self.skipTest("no working JDK on PATH: Java seam run deferred")
        javac = str(java_home / "bin" / "javac")
        java = str(java_home / "bin" / "java")
        with tempfile.TemporaryDirectory(prefix="pkg-cas-cache-java-") as tmp:
            classes = Path(tmp) / "classes"
            classes.mkdir()
            build = subprocess.run(
                [javac, "--release", "25", "-Xlint:all", "-Werror",
                 "-d", str(classes), str(JAVA_CACHE), str(JAVA_CHECK)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300)
            self.assertEqual(build.returncode, 0,
                             "strict check build failed:\n" + build.stderr[-4000:])
            run = subprocess.run(
                [java, "-Xmx1g", "-cp", str(classes),
                 "ghcjvm.compiler.driver.PkgCasModuleCacheCheck"],
                capture_output=True, text=True, timeout=120)
        self.assertEqual(run.returncode, 0,
                         "Java check failed:\n" + run.stderr[-4000:])
        lines = run.stdout.splitlines()
        for marker in (
            "regression: empty cache misses and keys are deterministic",
            "positive: second compile hits with zero codegen and byte-identical jar",
            "positive: upstream edit misses and updates dependents",
            "negative: bit-flip and truncation refuse fail-closed",
            "negative: dependency digest mismatch never hits",
            "negative: magic and version skew refuse; concurrent lookups stay stable",
            "PkgCasModuleCacheCheck: 6/6 legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)
        self.assertLess(
            lines.index("regression: empty cache misses and keys are deterministic"),
            lines.index("PkgCasModuleCacheCheck: 6/6 legs green"))


if __name__ == "__main__":
    unittest.main()
