# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Track #1 Slice 5 (multi-module closure ``.pkg-cas``).

``ghcjvm.compiler.driver.PkgCasDriverCache`` (production) plus
``ghcjvm.compiler.driver.PkgCasDriverCacheSlice5Check`` (harness)
pin the multi-module closure contract on top of the Slice 4
program cache: the whole compiled program jar stays keyed on the
exact fresh JSTG document bytes plus the boot snapshot, the JSTG ABI,
the opt level, and the effective frontend flags, and Slice 5 proves
that contract across real ``-XCPP`` + ``PureTH`` + ``.hs-boot``
module graphs.

Regression: CPP flags ride the program key (a ``-D`` change is a
deterministic miss, flag order does not move the key,
``-fforce-recomp`` stays out of key material), ``{-# SOURCE #-}``
import cycles plan without a topological order, and the pinned
eight-module chain vector matches the independent SHA-256 computation
recomputed in Python below (no shared code with the Java).

Positive (+): the first live eight-module ``.hs`` build through the
real ``SourceDriver`` misses and stores one program entry; the clean
second build is a verified hit with no compiler subprocess (no
``timing: compiler`` phase) and a byte-identical ``.jar`` that runs to
byte-identical stdout; a ``-D`` flag change, an included ``.h``
header edit, a PureTH splice-module edit, and a ``.hs-boot``
companion-graph edit each miss under a new key with updated
downstream output; the post-edit build hits again byte-identical.

Negative (-): manifest-region and artifact-region bit-flips refuse
fail-closed with an attributed ``CacheCorruptException`` stage (a
re-trailered manifest flip names the key stage, a raw flip names the
digest stage), truncation refuses, a corrupt live program entry fails
the whole ``SourceDriver`` build with ``pkg-cas cache corrupt``
while publishing nothing, and a forced rebuild repopulates the entry
so the next plain build hits again.

The Java check class under test is
``ghcjvm.compiler.driver.PkgCasDriverCacheSlice5Check``: it is named
here so the Java-gating test observes a whole-token mention, and it
runs live whenever a JDK 25 is present (otherwise that single leg
skips loudly instead of faking green). The live-driver legs run only
when a stageable install tree is present (pinned frontend, boot
archive, compiler/RTS jars, Temurin 25); otherwise they skip loudly.
"""

from __future__ import annotations

import hashlib
import importlib.util
import os
import re
import shutil
import struct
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
JAVA_CHECK5 = (
    ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"
    / "driver" / "PkgCasDriverCacheSlice5Check.java"
)
JAVA_PIPELINE = (
    ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
    / "driver" / "DriverPipeline.java"
)
JAVA_SOURCE = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "SourceDriver.java"

# Pinned Slice 5 vectors: the Java check hardcodes the same values,
# and the oracle test below recomputes them from scratch in Python.
BOOT5 = hashlib.sha256(b"slice5-boot-a").hexdigest()
FLAG_KEY_D1 = "3d0c7d1722457dca697e361605b05f516ba1793667ed255d25c229e01d1a9ba2"
CHAIN_PROGRAM_DIGEST = (
    "5a3336e614e6b16f08a877c3c8db551012da9365714f6fbadc4bde2ef9366172")
CHAIN_PROGRAM_KEY = (
    "a1c672dd195d16e1483afdfbea5221855dd64f8f0f97cb5ecddf2919cf06526d")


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


def _chain_fixture(version: str = "v1") -> tuple[dict[str, str], dict[str, str]]:
    """The eight-module chain documents and import edges (M1..M8)."""
    digests: dict[str, str] = {}
    for k in range(1, 9):
        name = "M%d" % k
        imports = {} if k == 1 else {"M%d" % (k - 1): "slice5-ih-m%d" % k}
        digests[name] = hashlib.sha256(
            _doc_text(name, imports, "slice5-chain-m%d-%s" % (k, version))).hexdigest()
    edges = {"M%d->M%d" % (k, k - 1): "slice5-ih-m%d" % k for k in range(2, 9)}
    return digests, edges


def _chain_keys(
    digests: dict[str, str], abi: str, opt: str, args: list[str],
) -> dict[str, str]:
    """Driver module keys bind each module's digest plus direct dep digests."""
    keys = {"M1": hashlib.sha256(
        _canonical_material("M1", digests["M1"], abi, opt, args, {})).hexdigest()}
    for k in range(2, 9):
        name = "M%d" % k
        keys[name] = hashlib.sha256(
            _canonical_material(
                name, digests[name], abi, opt, args,
                {"M%d" % (k - 1): digests["M%d" % (k - 1)]})).hexdigest()
    return keys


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
    def test_pinned_chain_recomputes_from_scratch(self) -> None:
        """Regression: the chain vector is the true SHA-256 of the material."""
        abi, opt = "jstg-2.3-draft", "-O1"
        self.assertEqual(BOOT5, hashlib.sha256(b"slice5-boot-a").hexdigest())
        digests, edges = _chain_fixture("v1")
        keys = _chain_keys(digests, abi, opt, [])
        program_digest = hashlib.sha256(
            _canonical_program_digest(digests, edges, [BOOT5])).hexdigest()
        self.assertEqual(program_digest, CHAIN_PROGRAM_DIGEST, "pinned program digest")
        program_key = hashlib.sha256(
            _canonical_material("program", program_digest, abi, opt, [], keys)).hexdigest()
        self.assertEqual(program_key, CHAIN_PROGRAM_KEY, "pinned program key")
        flag_key = hashlib.sha256(
            _canonical_material(
                "Flag", hashlib.sha256(b"slice5-flag-1").hexdigest(),
                abi, opt, ["-DVERSION=1", "-XCPP"], {})).hexdigest()
        self.assertEqual(flag_key, FLAG_KEY_D1, "pinned CPP flag module key")
        # The Java check hardcodes the same vector: a format drift in the
        # Java renderer breaks the live leg against this oracle.
        check = JAVA_CHECK5.read_text(encoding="utf-8")
        for token in (BOOT5, FLAG_KEY_D1, CHAIN_PROGRAM_DIGEST, CHAIN_PROGRAM_KEY):
            self.assertIn(token, check, "check must pin the vector: " + token[:16])
        for literal in (
                "slice5-boot-a", "slice5-flag-1", "-DVERSION=1", "-XCPP",
                "slice5-chain-m", "slice5-ih-m"):
            self.assertIn(literal, check, "check must pin the literal: " + literal)

    def test_flag_change_misses_but_order_does_not(self) -> None:
        """Regression: -D rides the key; order is canonicalized away."""
        abi, opt = "jstg-2.3-draft", "-O1"
        digests, edges = _chain_fixture("v1")
        keys = _chain_keys(digests, abi, opt, [])
        digest = hashlib.sha256(
            _canonical_program_digest(digests, edges, [BOOT5])).hexdigest()
        d1 = ["-DVERSION=1", "-XCPP"]
        d2 = ["-DVERSION=2", "-XCPP"]
        k1 = hashlib.sha256(
            _canonical_material("program", digest, abi, opt, d1, keys)).hexdigest()
        k2 = hashlib.sha256(
            _canonical_material("program", digest, abi, opt, d2, keys)).hexdigest()
        self.assertNotEqual(k1, k2, "a -D change must miss")
        k1r = hashlib.sha256(
            _canonical_material(
                "program", digest, abi, opt, ["-XCPP", "-DVERSION=1"], keys)).hexdigest()
        self.assertEqual(k1, k1r, "flag order must not move the key")

    def test_header_splice_boot_edits_move_the_program_key(self) -> None:
        """Positive: header/splice/boot content edits invalidate transitively."""
        abi, opt = "jstg-2.3-draft", "-O1"
        digests, edges = _chain_fixture("v1")
        keys = _chain_keys(digests, abi, opt, [])
        base = hashlib.sha256(
            _canonical_material(
                "program",
                hashlib.sha256(
                    _canonical_program_digest(digests, edges, [BOOT5])).hexdigest(),
                abi, opt, [], keys)).hexdigest()
        # A mid-chain document edit (what a .h header change, a splice
        # re-expansion, or a .hs-boot companion change all reduce to at
        # the JSTG layer: the frontend reruns, so a fresh document moves).
        edited, _ = _chain_fixture("v1")
        edited["M3"] = hashlib.sha256(
            _doc_text("M3", {"M2": "slice5-ih-m3"},
                      "slice5-chain-m3-v2")).hexdigest()
        ekeys = _chain_keys(edited, abi, opt, [])
        moved = hashlib.sha256(
            _canonical_material(
                "program",
                hashlib.sha256(
                    _canonical_program_digest(edited, edges, [BOOT5])).hexdigest(),
                abi, opt, [], ekeys)).hexdigest()
        self.assertNotEqual(base, moved, "an edit anywhere in the closure must miss")
        self.assertEqual(keys["M1"], ekeys["M1"], "unrelated module key stays")
        self.assertEqual(keys["M2"], ekeys["M2"], "upstream-of-edit key stays")
        self.assertNotEqual(keys["M3"], ekeys["M3"], "edited module key moves")
        self.assertNotEqual(keys["M4"], ekeys["M4"], "direct dependent key moves")


class NoteCrossReferences(unittest.TestCase):
    def test_notes_defined_once_and_cross_referenced(self) -> None:
        cache = JAVA_CACHE.read_text(encoding="utf-8")
        check = JAVA_CHECK5.read_text(encoding="utf-8")
        bare_cache = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", cache)
        bare_check = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", check)
        self.assertEqual(
            len(re.findall(r"Note \[PkgCas Driver Cache\]", bare_cache)), 1,
            "production cache defines the Note exactly once")
        self.assertEqual(
            len(re.findall(r"Note \[PkgCas Driver Cache\]", bare_check)), 0,
            "check must See-reference, not redefine, the Note")
        self.assertIn("See Note [PkgCas Driver Cache]", check)
        self.assertIn("Slice 5 multi-module closure", cache,
                      "Slice 5 must document the closure in the Note")

    def test_seam_files_are_lint_clean(self) -> None:
        findings, _ = lint.lint_roots(
            [JAVA_CACHE, JAVA_CHECK5, JAVA_PIPELINE, JAVA_SOURCE])
        self.assertEqual(findings, [], "lint findings on the seam files: %r" % (findings,))


class SeamPresence(unittest.TestCase):
    def test_slice5_closure_seam_present(self) -> None:
        """Regression: the Slice 5 closure contract lives in the seam files."""
        self.assertTrue(JAVA_CHECK5.is_file(), "missing Slice 5 check: " + str(JAVA_CHECK5))
        cache = JAVA_CACHE.read_text(encoding="utf-8")
        for token in ("Slice 5 multi-module closure", "-XTemplateHaskell", "hs-boot",
                      "PureTH", "SOURCE", "program digest, which binds every module"):
            self.assertIn(token, cache, "closure contract missing: " + token)
        check = JAVA_CHECK5.read_text(encoding="utf-8")
        self.assertIn("PkgCasDriverCacheSlice5Check", check)
        for token in ("regressionFlagsCycleAndVectorPinned",
                      "positiveEightModuleHitAndClosureInvalidation",
                      "negativeManifestAndArtifactRefuse",
                      "slice5 regression: CPP flags key the closure",
                      "slice5 positive: 8-module second plan hits",
                      "slice5 negative: manifest and artifact flips refuse",
                      "3/3 legs green"):
            self.assertIn(token, check, "check leg missing: " + token)
        pipeline = JAVA_PIPELINE.read_text(encoding="utf-8")
        for token in ("pkgCasBefore", "pkgCasRestore", "pkgCasStore",
                      "PkgCasReady", "pkg-cas cache corrupt"):
            self.assertIn(token, pipeline, "pipeline wiring missing: " + token)

    def test_flag_sprawl_audit_check_passes(self) -> None:
        """The audit drift gate passes on the live tree (no new surface)."""
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "audit_flag_sprawl.py"), "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=600)
        self.assertEqual(proc.returncode, 0,
                         "audit --check failed:\n" + proc.stdout[-2000:]
                         + proc.stderr[-2000:])


class JavaSlice5Seam(unittest.TestCase):
    def test_java_check_runs_green_when_toolchain_present(self) -> None:
        """Live run of PkgCasDriverCacheSlice5Check over a strict minimal build."""
        java_home = _java_home()
        if java_home is None or not (java_home / "bin" / "javac").is_file():
            self.skipTest("no working JDK on PATH: Java seam run deferred")
        javac = str(java_home / "bin" / "javac")
        java = str(java_home / "bin" / "java")
        with tempfile.TemporaryDirectory(prefix="pkg-cas-slice5-java-") as tmp:
            classes = Path(tmp) / "classes"
            classes.mkdir()
            build = subprocess.run(
                [javac, "--release", "25", "-Xlint:all", "-Werror",
                 "-d", str(classes),
                 str(JAVA_MODCACHE), str(JAVA_CACHE), str(JAVA_JSON),
                 str(JAVA_CHECK5)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300)
            self.assertEqual(build.returncode, 0,
                             "strict check build failed:\n" + build.stderr[-4000:])
            run = subprocess.run(
                [java, "-Xmx1g", "-cp", str(classes),
                 "ghcjvm.compiler.driver.PkgCasDriverCacheSlice5Check"],
                capture_output=True, text=True, timeout=120)
        self.assertEqual(run.returncode, 0,
                         "Java check failed:\n" + run.stderr[-4000:])
        lines = run.stdout.splitlines()
        for marker in (
            "slice5 regression: CPP flags key the closure; cycles plan; vector pinned",
            "slice5 positive: 8-module second plan hits; edits invalidate exactly the closure",
            "slice5 negative: manifest and artifact flips refuse fail-closed",
            "PkgCasDriverCacheSlice5Check: 3/3 legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)
        self.assertLess(
            lines.index(
                "slice5 regression: CPP flags key the closure; cycles plan; vector pinned"),
            lines.index("PkgCasDriverCacheSlice5Check: 3/3 legs green"))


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


class LiveSlice5ClosureCache(unittest.TestCase):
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

    def _flip_material_middle(self, entry: Path) -> None:
        """Flip one byte in the middle of the entry's key-material region."""
        raw = bytearray(entry.read_bytes())
        self.assertGreaterEqual(len(raw), 84 + 16 + 8 + 32, "entry must hold material")
        material_len = struct.unpack_from("<I", raw, 80)[0]
        self.assertGreater(material_len, 16, "material must be addressable")
        raw[84 + material_len // 2] ^= 0x01
        entry.write_bytes(bytes(raw))

    def _write_chain(self, proj: Path, bump_m3: bool = False) -> None:
        for k in range(1, 8):
            inc = "+ 10" if (bump_m3 and k == 3) else "+ 1"
            proj.joinpath("M%d.hs" % k).write_text(
                "module M%d (v%d) where\n" % (k, k)
                + ("" if k == 1 else "import M%d (v%d)\n" % (k - 1, k - 1))
                + "v%d :: Int\nv%d = %s\n" % (k, k, "1" if k == 1 else "v%d %s" % (k - 1, inc)),
                encoding="utf-8")
        proj.joinpath("Main.hs").write_text(
            "module Main (main) where\n\nimport M7 (v7)\n\n"
            "main :: IO ()\nmain = print v7\n",
            encoding="utf-8")

    def test_live_8_module_hit_invalidation_and_fail_closed(self) -> None:
        java_home, build = self._require_live()
        with tempfile.TemporaryDirectory(prefix="pkg-cas-slice5-chain-") as tmp:
            home = Path(tmp) / "home"
            proj = Path(tmp) / "proj"
            cache = Path(tmp) / "cache"
            proj.mkdir()
            cache.mkdir()
            _stage_install_tree(ROOT, home, java_home)
            self._write_chain(proj)

            def run(name: str, extra: list[str] | None = None):
                args = ["--timings", "-v", "--pkg-cas-dir", str(cache),
                        "-o", name, "Main.hs"]
                if extra:
                    args += extra
                return self._driver(java_home, build, home, proj, args)

            # Build 1: miss, store, publish, run.
            first = run("chain1.jar")
            self.assertEqual(first.returncode, 0, "build 1 failed:\n" + first.stderr[-4000:])
            self.assertIn("pkg-cas cache miss", first.stdout, "build 1 must miss")
            self.assertIn("timing: compiler", first.stderr, "build 1 must run codegen")
            self.assertEqual(len(list(cache.glob("*.pkgmod"))), 1, "build 1 stores one entry")
            self.assertEqual(self._run_jar(java_home, proj / "chain1.jar"), "7\n")

            # Build 2: clean second compile hits with no codegen, byte-identical.
            second = run("chain2.jar")
            self.assertEqual(second.returncode, 0, "build 2 failed:\n" + second.stderr[-4000:])
            self.assertIn("pkg-cas cache hit", second.stdout, "build 2 must hit")
            self.assertNotIn("timing: compiler", second.stderr,
                             "a hit must skip the compiler subprocess")
            self.assertEqual(self._sha(proj / "chain1.jar"), self._sha(proj / "chain2.jar"),
                             "hit outputs must be byte-identical")
            self.assertEqual(self._run_jar(java_home, proj / "chain2.jar"), "7\n")

            # Build 3: editing one mid-chain module misses with updated output.
            self._write_chain(proj, bump_m3=True)
            third = run("chain3.jar")
            self.assertEqual(third.returncode, 0, "build 3 failed:\n" + third.stderr[-4000:])
            self.assertIn("pkg-cas cache miss", third.stdout, "edit must miss")
            self.assertNotEqual(self._sha(proj / "chain1.jar"), self._sha(proj / "chain3.jar"),
                                "edit must change the published jar")
            self.assertEqual(self._run_jar(java_home, proj / "chain3.jar"), "16\n")

            # Build 4 (negative): a manifest-region bit-flip fails closed.
            entries = sorted(cache.glob("*.pkgmod"))
            self.assertTrue(entries, "cache must hold entries before corruption")
            newest = max(entries, key=lambda p: p.stat().st_mtime)
            self._flip_material_middle(newest)
            fourth = run("chain4.jar")
            self.assertNotEqual(fourth.returncode, 0, "corrupt entry must fail the build")
            self.assertIn("pkg-cas cache corrupt", fourth.stderr,
                          "corruption must carry attribution")
            self.assertFalse((proj / "chain4.jar").exists(),
                             "a corrupt hit must publish nothing")

            # Build 5 (positive): -fforce-recomp bypasses lookup and repopulates.
            fifth = run("chain5.jar", ["-fforce-recomp"])
            self.assertEqual(fifth.returncode, 0, "build 5 failed:\n" + fifth.stderr[-4000:])
            self.assertIn("miss (forced)", fifth.stdout, "force must bypass lookup")
            self.assertIn("timing: compiler", fifth.stderr, "force must run codegen")
            self.assertEqual(self._run_jar(java_home, proj / "chain5.jar"), "16\n")

            # Build 6: the repopulated entry hits again, byte-identical to build 5.
            sixth = run("chain6.jar")
            self.assertEqual(sixth.returncode, 0, "build 6 failed:\n" + sixth.stderr[-4000:])
            self.assertIn("pkg-cas cache hit", sixth.stdout, "repopulated entry must hit")
            self.assertEqual(self._sha(proj / "chain5.jar"), self._sha(proj / "chain6.jar"),
                             "post-force hit must be byte-identical")

            # Default-off lane still builds when the cache is unset.
            plain = self._driver(java_home, build, home, proj, ["-o", "chain0.jar", "Main.hs"])
            self.assertEqual(plain.returncode, 0,
                             "unset cache must not break default builds:\n"
                             + plain.stderr[-4000:])
            self.assertEqual(self._run_jar(java_home, proj / "chain0.jar"), "16\n")

    def test_live_cpp_flag_and_header_miss(self) -> None:
        java_home, build = self._require_live()
        with tempfile.TemporaryDirectory(prefix="pkg-cas-slice5-cpp-") as tmp:
            home = Path(tmp) / "home"
            proj = Path(tmp) / "proj"
            cache = Path(tmp) / "cache"
            proj.mkdir()
            cache.mkdir()
            _stage_install_tree(ROOT, home, java_home)
            proj.joinpath("cfg.h").write_text('#define GREET "cpp-hi"\n', encoding="utf-8")
            proj.joinpath("Lib.hs").write_text(
                "{-# LANGUAGE CPP #-}\n"
                "module Lib (greet) where\n"
                '#include "cfg.h"\n'
                "\n"
                "greet :: String\n"
                "#ifdef USE_TWO\n"
                'greet = "two"\n'
                "#else\n"
                "greet = GREET\n"
                "#endif\n",
                encoding="utf-8")
            proj.joinpath("Main.hs").write_text(
                "module Main (main) where\n\nimport Lib (greet)\n\n"
                "main :: IO ()\nmain = putStrLn greet\n",
                encoding="utf-8")

            def run(name: str, extra: list[str]):
                return self._driver(
                    java_home, build, home, proj,
                    ["--timings", "-v", "--pkg-cas-dir", str(cache),
                     "-o", name, "Main.hs", *extra])

            # Build 1 (-D set): miss, store, run the active branch.
            first = run("cpp1.jar", ["-XCPP", "-DUSE_TWO"])
            self.assertEqual(first.returncode, 0, "build 1 failed:\n" + first.stderr[-4000:])
            self.assertIn("pkg-cas cache miss", first.stdout, "build 1 must miss")
            self.assertEqual(self._run_jar(java_home, proj / "cpp1.jar"), "two\n")

            # Build 2 (same flags): verified hit, no codegen, byte-identical.
            second = run("cpp2.jar", ["-XCPP", "-DUSE_TWO"])
            self.assertEqual(second.returncode, 0, "build 2 failed:\n" + second.stderr[-4000:])
            self.assertIn("pkg-cas cache hit", second.stdout, "same flags must hit")
            self.assertNotIn("timing: compiler", second.stderr,
                             "a hit must skip the compiler subprocess")
            self.assertEqual(self._sha(proj / "cpp1.jar"), self._sha(proj / "cpp2.jar"),
                             "hit outputs must be byte-identical")

            # Build 3 (flag dropped): the macro change misses with new output.
            third = run("cpp3.jar", ["-XCPP"])
            self.assertEqual(third.returncode, 0, "build 3 failed:\n" + third.stderr[-4000:])
            self.assertIn("pkg-cas cache miss", third.stdout, "a -D change must miss")
            self.assertEqual(self._run_jar(java_home, proj / "cpp3.jar"), "cpp-hi\n")

            # Build 4 (header edited): the .h change misses with new output.
            proj.joinpath("cfg.h").write_text(
                '#define GREET "cpp-hi-v2"\n', encoding="utf-8")
            fourth = run("cpp4.jar", ["-XCPP"])
            self.assertEqual(fourth.returncode, 0, "build 4 failed:\n" + fourth.stderr[-4000:])
            self.assertIn("pkg-cas cache miss", fourth.stdout, "a header edit must miss")
            self.assertNotEqual(self._sha(proj / "cpp3.jar"), self._sha(proj / "cpp4.jar"),
                                "header edit must change the published jar")
            self.assertEqual(self._run_jar(java_home, proj / "cpp4.jar"), "cpp-hi-v2\n")

            # Build 5: clean rebuild hits again, byte-identical to build 4.
            fifth = run("cpp5.jar", ["-XCPP"])
            self.assertEqual(fifth.returncode, 0, "build 5 failed:\n" + fifth.stderr[-4000:])
            self.assertIn("pkg-cas cache hit", fifth.stdout, "post-edit build must hit")
            self.assertEqual(self._sha(proj / "cpp4.jar"), self._sha(proj / "cpp5.jar"),
                             "post-edit hit must be byte-identical")

    def test_live_pureth_splice_miss(self) -> None:
        java_home, build = self._require_live()
        with tempfile.TemporaryDirectory(prefix="pkg-cas-slice5-th-") as tmp:
            home = Path(tmp) / "home"
            proj = Path(tmp) / "proj"
            cache = Path(tmp) / "cache"
            proj.mkdir()
            cache.mkdir()
            _stage_install_tree(ROOT, home, java_home)
            proj.joinpath("Splice.hs").write_text(
                "{-# LANGUAGE TemplateHaskell #-}\n"
                "module Splice (mkVal) where\n"
                "import Language.Haskell.TH\n"
                "mkVal :: Int\n"
                "mkVal = $(litE (integerL 41))\n",
                encoding="utf-8")
            proj.joinpath("Main.hs").write_text(
                "{-# LANGUAGE TemplateHaskell #-}\n"
                "module Main (main) where\n\nimport Splice (mkVal)\n\n"
                "main :: IO ()\nmain = print mkVal\n",
                encoding="utf-8")

            def run(name: str):
                return self._driver(
                    java_home, build, home, proj,
                    ["--timings", "-v", "--pkg-cas-dir", str(cache),
                     "-o", name, "Main.hs", "-XTemplateHaskell"])

            # Build 1: miss, store, run the spliced value.
            first = run("th1.jar")
            self.assertEqual(first.returncode, 0, "build 1 failed:\n" + first.stderr[-4000:])
            self.assertIn("pkg-cas cache miss", first.stdout, "build 1 must miss")
            self.assertIn("timing: compiler", first.stderr, "build 1 must run codegen")
            self.assertEqual(self._run_jar(java_home, proj / "th1.jar"), "41\n")

            # Build 2: verified hit with no codegen.
            second = run("th2.jar")
            self.assertEqual(second.returncode, 0, "build 2 failed:\n" + second.stderr[-4000:])
            self.assertIn("pkg-cas cache hit", second.stdout, "build 2 must hit")
            self.assertNotIn("timing: compiler", second.stderr,
                             "a hit must skip the compiler subprocess")
            self.assertEqual(self._sha(proj / "th1.jar"), self._sha(proj / "th2.jar"),
                             "hit outputs must be byte-identical")

            # Build 3: editing the splice module misses downstream, cleanly.
            proj.joinpath("Splice.hs").write_text(
                "{-# LANGUAGE TemplateHaskell #-}\n"
                "module Splice (mkVal) where\n"
                "import Language.Haskell.TH\n"
                "mkVal :: Int\n"
                "mkVal = $(litE (integerL 42))\n",
                encoding="utf-8")
            third = run("th3.jar")
            self.assertEqual(third.returncode, 0, "build 3 failed:\n" + third.stderr[-4000:])
            self.assertIn("pkg-cas cache miss", third.stdout, "splice edit must miss")
            self.assertNotEqual(self._sha(proj / "th1.jar"), self._sha(proj / "th3.jar"),
                                "splice edit must change the published jar")
            self.assertEqual(self._run_jar(java_home, proj / "th3.jar"), "42\n")

            # Build 4: the re-expanded splice hits again, byte-identical.
            fourth = run("th4.jar")
            self.assertEqual(fourth.returncode, 0, "build 4 failed:\n" + fourth.stderr[-4000:])
            self.assertIn("pkg-cas cache hit", fourth.stdout, "post-edit build must hit")
            self.assertEqual(self._sha(proj / "th3.jar"), self._sha(proj / "th4.jar"),
                             "post-edit hit must be byte-identical")

    def test_live_hs_boot_hit_and_invalidation(self) -> None:
        java_home, build = self._require_live()
        with tempfile.TemporaryDirectory(prefix="pkg-cas-slice5-boot-") as tmp:
            home = Path(tmp) / "home"
            proj = Path(tmp) / "proj"
            cache = Path(tmp) / "cache"
            proj.mkdir()
            cache.mkdir()
            _stage_install_tree(ROOT, home, java_home)
            proj.joinpath("A.hs-boot").write_text(
                "module A where\nf :: Int -> Int\n", encoding="utf-8")
            proj.joinpath("A.hs").write_text(
                "module A where\nimport B (g)\n"
                "f :: Int -> Int\nf 0 = 0\nf n = g (n - 1) + 1\n",
                encoding="utf-8")
            proj.joinpath("B.hs").write_text(
                "module B where\nimport {-# SOURCE #-} A (f)\n"
                "g :: Int -> Int\ng 0 = 0\ng n = f (n - 1) + 2\n",
                encoding="utf-8")
            proj.joinpath("Main.hs").write_text(
                "module Main (main) where\n\nimport A (f)\n\n"
                "main :: IO ()\nmain = print (f 10)\n",
                encoding="utf-8")

            def run(name: str):
                return self._driver(
                    java_home, build, home, proj,
                    ["--timings", "-v", "--pkg-cas-dir", str(cache),
                     "-o", name, "Main.hs"])

            # Build 1: the recursive graph misses, stores, and runs.
            first = run("boot1.jar")
            self.assertEqual(first.returncode, 0, "build 1 failed:\n" + first.stderr[-4000:])
            self.assertIn("pkg-cas cache miss", first.stdout, "build 1 must miss")
            self.assertEqual(self._run_jar(java_home, proj / "boot1.jar"), "15\n")

            # Build 2: clean second compile hits with no codegen.
            second = run("boot2.jar")
            self.assertEqual(second.returncode, 0, "build 2 failed:\n" + second.stderr[-4000:])
            self.assertIn("pkg-cas cache hit", second.stdout, "build 2 must hit")
            self.assertNotIn("timing: compiler", second.stderr,
                             "a hit must skip the compiler subprocess")
            self.assertEqual(self._sha(proj / "boot1.jar"), self._sha(proj / "boot2.jar"),
                             "hit outputs must be byte-identical")

            # Build 3: editing the companion module misses with new output.
            proj.joinpath("B.hs").write_text(
                "module B where\nimport {-# SOURCE #-} A (f)\n"
                "g :: Int -> Int\ng 0 = 0\ng n = f (n - 1) + 5\n",
                encoding="utf-8")
            third = run("boot3.jar")
            self.assertEqual(third.returncode, 0, "build 3 failed:\n" + third.stderr[-4000:])
            self.assertIn("pkg-cas cache miss", third.stdout, "companion edit must miss")
            self.assertEqual(self._run_jar(java_home, proj / "boot3.jar"), "30\n")

            # Build 4: the re-planned graph hits again, byte-identical.
            fourth = run("boot4.jar")
            self.assertEqual(fourth.returncode, 0, "build 4 failed:\n" + fourth.stderr[-4000:])
            self.assertIn("pkg-cas cache hit", fourth.stdout, "post-edit build must hit")
            self.assertEqual(self._sha(proj / "boot3.jar"), self._sha(proj / "boot4.jar"),
                             "post-edit hit must be byte-identical")


if __name__ == "__main__":
    unittest.main()
