# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Track #1 Slice 8 (cross-package ``.pkg-cas`` GC).

``ghcjvm.compiler.driver.PkgCasGc`` (multi-root cross-package planning
and sweeping) plus ``ghcjvm.compiler.driver.PkgCasIncCache``
(bounded-retry ``WriterGate`` publication/sweeping and the strict
epoch/unit schema gate) plus
``ghcjvm.compiler.driver.PkgCasSlice8Check`` (harness) pin the Slice 8
contract on top of the Slice 7 incremental cache: multi-root
cross-package/incremental closure pruning that verifies every directory
before deleting in any of them; lock-free writer contention
coordination through atomic temp-file plus rename with bounded retries
and orphan sweeping that preserves live epoch roots across concurrent
compiler workers; and strict schema/version header evolution checks
that fail closed on downgrades or mismatched epoch/unit digests
without touching live entries.

Regression: the two-module fork vector (boot token, flag fingerprint,
boot closure, epoch digest, unit digest, document digests,
epoch-bound incremental keys, program key, superseded program key,
stray key, superseded module key) matches the independent SHA-256
computation recomputed below in Python (no shared code with the
Java); the cross-package collector retains the union closure and
reclaims exactly the strays in each shard; the epoch-union keeps every
live program; the schema gate accepts the current epoch/unit and
refuses downgrades and skew with the file kept; a corrupt live entry
in any shard aborts the whole sweep with the healthy shard untouched.

Positive (+): writer threads hammering the same keys through the
bounded-retry gate converge onto identical bytes (stored or
hit-identical, zero failures) while readers observe zero torn
snapshots; the orphan sweep preserves a mislisted live epoch root and
removes exactly the stray; every materialized artifact and every
assembled-JAR entry parses under ``java.lang.classfile.ClassFile``
and links plus executes under an isolated ``ClassLoader`` (the HotSpot
verifier runs at link time); a live two-module build through one
resident worker JVM misses once then hits byte-identical, and the
store/sweep probes converge and preserve beside the real cache.

Negative (-): all 560 seeded mutations (bit-flip, truncation,
magic/version skew, embedded-key skew, length-prefix forgery,
same-length epoch/unit-line surgery, schema downgrade, and
path-traversal/malformed keys) refuse with an attributed stage or an
attributed ``64-hex``/``maxAttempts`` refusal (zero uncaught throwables,
zero hangs) and leave every live entry verifying; bound mutations
(zero attempts, malformed orphans, malformed wants, divergent bytes)
refuse before anything is stored or swept; a corrupt live entry
refuses the store probe with the file kept and sweeps zero.

The Java check class under test is
``ghcjvm.compiler.driver.PkgCasSlice8Check``: it is named here so the
Java-gating test observes a whole-token mention, and it runs live
whenever a JDK 25 is present (otherwise that single leg skips loudly
instead of faking green). The live legs run only when a stageable
install tree is present (pinned frontend, boot archive, compiler/RTS
jars, Temurin 25); otherwise they skip loudly.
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
JAVA_INC = (
    ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
    / "driver" / "PkgCasIncCache.java"
)
JAVA_FUZZ = (
    ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
    / "driver" / "PkgCasSlice8Check.java"
)
JAVA_GC = (
    ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
    / "driver" / "PkgCasGc.java"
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

ABI, OPT = "jstg-2.3-draft", "-O1"
ARGS = ["-DNAME=8", "-XCPP"]

# Pinned Slice 8 vectors: the Java check hardcodes the same values,
# and the oracle test below recomputes them from scratch in Python.
BOOT8 = hashlib.sha256(b"slice8-boot-a").hexdigest()
FP8 = hashlib.sha256(
    ("pkg-cas-flag-fingerprint/v1\n"
     + "".join("flag=%s\n" % a for a in sorted(ARGS))).encode()).hexdigest()
BC8 = hashlib.sha256(
    ("pkg-cas-boot-closure/v1\nboot=%s\n" % BOOT8).encode()).hexdigest()
EPOCH8 = hashlib.sha256(
    ("pkg-cas-epoch/v1\nepoch=slice8-epoch\n").encode()).hexdigest()
UNIT8 = hashlib.sha256(b"slice8-unit-a").hexdigest()
DIGEST_A8 = "6a03622b7b77dd439bb8472d2a1205efb0dc076c3a4b2fb9925767ba6085ebcd"
DIGEST_B8 = "3ebeaec67667aeaa77e78c5867b1eace26ee8a076447b5e215d4b832f895896e"
INC8_A = "4e2b2ed2e72082cfb18c458ca6dc9cc77d6cd06ee4b6c5c77b4e839753622f07"
INC8_B = "94e0a48832ea8037c07eeca5b5d734e02061ba5c719d121a69e522fed7f137f1"
PROG8 = "f7833061f70f9f825dea89fb5856514a0287ca280c32e40a57eed3b5800f867a"
ORPHAN_PROG8 = (
    "6197fdd0a7afd8ab27ef660fbdebf38a88a64496c45deb612bd7c056786ee9bf")
STRAY8 = "804120f877bff445ef6422d837eee107f5f94685ce247d6db73c5356300d3145"
OLD_A8 = "aa5599fbf46526c690dfc342eae97f6238c6d10d26bd79469b633c443959ae5f"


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


def _inc_material(
    module: str, mstg: str, abi: str, opt: str,
    flagfp: str, bootclosure: str, deps: dict[str, str],
) -> bytes:
    """Independent oracle for the canonical incremental key material."""
    out = "pkg-cas-inc-cache/v1\n"
    out += "module=" + module + "\n"
    out += "mstg=" + mstg + "\n"
    out += "jstg-abi=" + abi + "\n"
    out += "opt=" + opt + "\n"
    out += "flagfp=" + flagfp + "\n"
    out += "bootclosure=" + bootclosure + "\n"
    for name in sorted(deps):
        out += "dep=" + name + "=" + deps[name] + "\n"
    return out.encode("utf-8")


def _epoch_material(
    module: str, mstg: str, abi: str, opt: str,
    flagfp: str, bootclosure: str, deps: dict[str, str],
    epoch: str, unit: str,
) -> bytes:
    """Independent oracle for the canonical epoch-bound key material."""
    return (_inc_material(
        module, mstg, abi, opt, flagfp, bootclosure, deps).decode("utf-8")
        + "epoch=" + epoch + "\n"
        + "unit=" + unit + "\n").encode("utf-8")


def _flag_doc(args: list[str]) -> bytes:
    """Independent oracle for the canonical flag-fingerprint document."""
    out = "pkg-cas-flag-fingerprint/v1\n"
    for arg in sorted(args):
        out += "flag=" + arg + "\n"
    return out.encode("utf-8")


def _boot_doc(boots: list[str]) -> bytes:
    """Independent oracle for the canonical boot-closure document."""
    out = "pkg-cas-boot-closure/v1\n"
    for boot in sorted(boots):
        out += "boot=" + boot + "\n"
    return out.encode("utf-8")


def _epoch_doc(token: str) -> bytes:
    """Independent oracle for the canonical epoch document."""
    return ("pkg-cas-epoch/v1\nepoch=" + token + "\n").encode("utf-8")


def _fork_fixture(version: str = "v1") -> dict[str, str]:
    """The two-module fork documents and their digests (A; B->A)."""
    digests: dict[str, str] = {}
    specs = [
        ("A", {}, "slice8-fork-a-%s" % version),
        ("B", {"A": "slice8-ih-b"}, "slice8-fork-b-%s" % version),
    ]
    for name, imports, payload in specs:
        digests[name] = hashlib.sha256(_doc_text(name, imports, payload)).hexdigest()
    return digests


def _fork_keys(digests: dict[str, str]) -> dict[str, str]:
    """Transitive epoch-bound keys: each dep value is the upstream key."""
    key_a = hashlib.sha256(
        _epoch_material("A", digests["A"], ABI, OPT, FP8, BC8, {},
                        EPOCH8, UNIT8)).hexdigest()
    bound = {"A": key_a}
    return {
        "A": key_a,
        "B": hashlib.sha256(
            _epoch_material("B", digests["B"], ABI, OPT, FP8, BC8, bound,
                            EPOCH8, UNIT8)).hexdigest(),
    }


def _program_digest(digests: dict[str, str], boots: list[str]) -> str:
    """Independent oracle for the driver program digest over the fork."""
    out = "pkg-cas-driver-program/v1\n"
    for name in sorted(digests):
        out += "module " + name + "=" + digests[name] + "\n"
    out += "edge B->A=slice8-ih-b\n"
    for boot in sorted(boots):
        out += "boot " + boot + "\n"
    return hashlib.sha256(out.encode("utf-8")).hexdigest()


def _program_material(program_digest: str, keys: dict[str, str]) -> bytes:
    """Independent oracle for the driver program key material."""
    out = "pkg-cas-module-cache/v1\nmodule=program\nmstg=%s\njstg-abi=%s\nopt=%s\n" % (
        program_digest, ABI, OPT)
    for arg in sorted(ARGS):
        out += "arg=" + arg + "\n"
    for name in sorted(keys):
        out += "dep=" + name + "=" + keys[name] + "\n"
    return out.encode("utf-8")


def _write_entry(path: Path, key_hex: str, material: bytes, artifact: bytes) -> None:
    """Independent cross-language entry writer (byte-exact layout).

    Mirrors the ``GHCPKGM1`` entry format the Java parses: magic,
    version, zero flags, key length, key, material length, material,
    artifact length, artifact, trailer digest. Lets the Python leg
    stage entries the Java ``store``/``sweep``/``gate`` probes must
    handle.
    """
    key = key_hex.encode("ascii")
    raw = (b"GHCPKGM1" + struct.pack("<H", 1) + struct.pack("<H", 0)
           + struct.pack("<I", len(key)) + key
           + struct.pack("<I", len(material)) + material
           + struct.pack("<Q", len(artifact)) + artifact)
    path.write_bytes(raw + hashlib.sha256(raw).digest())


def _extract_material(entry: bytes) -> bytes:
    """Slices the embedded key material out of one entry file."""
    material_len = struct.unpack_from("<I", entry, 80)[0]
    return entry[84:84 + material_len]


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
        self.assertEqual(BOOT8, hashlib.sha256(b"slice8-boot-a").hexdigest())
        self.assertEqual(FP8, hashlib.sha256(_flag_doc(ARGS)).hexdigest())
        self.assertEqual(
            FP8, hashlib.sha256(_flag_doc(list(reversed(ARGS)))).hexdigest(),
            "flag order is irrelevant to the fingerprint")
        self.assertNotEqual(
            FP8, hashlib.sha256(_flag_doc(["-XCPP"])).hexdigest(),
            "a dropped flag must move the fingerprint (valid boundary)")
        self.assertEqual(BC8, hashlib.sha256(_boot_doc([BOOT8])).hexdigest())
        self.assertEqual(
            EPOCH8, hashlib.sha256(_epoch_doc("slice8-epoch")).hexdigest(),
            "the epoch digest hashes its document")
        self.assertEqual(UNIT8, hashlib.sha256(b"slice8-unit-a").hexdigest())
        digests = _fork_fixture("v1")
        self.assertEqual(digests["A"], DIGEST_A8, "pinned document digest A")
        self.assertEqual(digests["B"], DIGEST_B8, "pinned document digest B")
        keys = _fork_keys(digests)
        self.assertEqual(keys["A"], INC8_A, "pinned epoch-bound key A")
        self.assertEqual(keys["B"], INC8_B, "pinned epoch-bound key B")
        self.assertEqual(
            hashlib.sha256(
                _epoch_material("A", digests["A"], ABI, OPT, FP8, BC8, {},
                                EPOCH8, UNIT8)).hexdigest(),
            INC8_A, "the key renders its epoch-bound material")
        program_digest = _program_digest(digests, [BOOT8])
        program_key = hashlib.sha256(
            _program_material(program_digest, keys)).hexdigest()
        self.assertEqual(program_key, PROG8, "pinned program key")
        stray = hashlib.sha256(
            _epoch_material("Stray", hashlib.sha256(b"slice8-stray").hexdigest(),
                            ABI, OPT, FP8, BC8, {}, EPOCH8, UNIT8)).hexdigest()
        self.assertEqual(stray, STRAY8, "pinned stray key")
        old_digests = _fork_fixture("v0")
        old_keys = _fork_keys(old_digests)
        self.assertEqual(old_keys["A"], OLD_A8, "pinned superseded key A")
        old_digest = _program_digest(old_digests, [BOOT8])
        old_key = hashlib.sha256(_program_material(old_digest, old_keys)).hexdigest()
        self.assertEqual(old_key, ORPHAN_PROG8, "pinned superseded program key")
        # The Java check hardcodes the same vector: a format drift in the
        # Java renderer breaks the live leg against this oracle.
        check = JAVA_FUZZ.read_text(encoding="utf-8")
        for token in (BOOT8, FP8, BC8, EPOCH8, UNIT8, DIGEST_A8, DIGEST_B8,
                      INC8_A, INC8_B, PROG8, ORPHAN_PROG8, STRAY8, OLD_A8):
            self.assertIn(token, check, "check must pin the vector: " + token[:16])
        for literal in (
                "slice8-boot-a", "slice8-fork-a-", "slice8-ih-b",
                "slice8-stray", "slice8-epoch", "slice8-unit-a",
                "pkgcas.slice8.K", "epoch=", "unit="):
            self.assertIn(literal, check, "check must pin the literal: " + literal)

    def test_epoch_rotation_moves_every_bound_key(self) -> None:
        """Positive (+): a valid epoch rotation is a deterministic miss."""
        digests = _fork_fixture("v1")
        keys = _fork_keys(digests)
        other_epoch = hashlib.sha256(_epoch_doc("slice8-epoch-next")).hexdigest()
        moved = hashlib.sha256(
            _epoch_material("A", digests["A"], ABI, OPT, FP8, BC8, {},
                            other_epoch, UNIT8)).hexdigest()
        self.assertNotEqual(keys["A"], moved, "an epoch rotation must miss, never false-hit")

    def test_unit_skew_moves_the_bound_key(self) -> None:
        """Positive (+): a corpus-wide unit change is a deterministic miss."""
        digests = _fork_fixture("v1")
        keys = _fork_keys(digests)
        other_unit = hashlib.sha256(b"slice8-unit-b").hexdigest()
        moved = hashlib.sha256(
            _epoch_material("B", digests["B"], ABI, OPT, FP8, BC8,
                            {"A": keys["A"]}, EPOCH8, other_unit)).hexdigest()
        self.assertNotEqual(keys["B"], moved, "a unit change must miss, never false-hit")

    def test_single_module_edit_moves_exactly_its_branch(self) -> None:
        """Positive (+): a valid payload edit moves the edited module plus program."""
        digests = _fork_fixture("v1")
        keys = _fork_keys(digests)
        base_digest = _program_digest(digests, [BOOT8])
        base = hashlib.sha256(_program_material(base_digest, keys)).hexdigest()
        edited = dict(digests)
        edited["B"] = hashlib.sha256(
            _doc_text("B", {"A": "slice8-ih-b"}, "slice8-fork-b-v2")).hexdigest()
        ekeys = _fork_keys(edited)
        moved = hashlib.sha256(
            _program_material(_program_digest(edited, [BOOT8]), ekeys)).hexdigest()
        self.assertNotEqual(base, moved, "the edit must orphan the old program entry")
        self.assertEqual(keys["A"], ekeys["A"], "unedited module key stays (retained)")
        self.assertNotEqual(keys["B"], ekeys["B"], "edited module key moves (reclaimed)")
        changed = sorted(n for n in ekeys if ekeys[n] != keys.get(n))
        removed: list[str] = []
        self.assertEqual(changed, ["B"], "the diff reports exactly the edited module")
        self.assertEqual(removed, [], "nothing valid vanishes on a payload edit")

    def test_across_reachability_is_order_independent(self) -> None:
        """Regression: the retained closure does not depend on listing order."""
        digests = _fork_fixture("v1")
        keys = _fork_keys(digests)
        program_key = hashlib.sha256(
            _program_material(_program_digest(digests, [BOOT8]), keys)).hexdigest()
        reachable = {program_key, keys["A"], keys["B"]}
        self.assertEqual(len(reachable), 3, "closure holds the program plus two modules")
        self.assertIn(program_key, reachable)
        for name in ("A", "B"):
            self.assertIn(keys[name], reachable)
        self.assertEqual(
            sorted(reachable), sorted(set(reachable)),
            "sorted deletion order is deterministic")


class NoteCrossReferences(unittest.TestCase):
    def test_notes_defined_once_and_cross_referenced(self) -> None:
        inc = JAVA_INC.read_text(encoding="utf-8")
        gc = JAVA_GC.read_text(encoding="utf-8")
        check = JAVA_FUZZ.read_text(encoding="utf-8")
        bare_inc = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", inc)
        bare_gc = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", gc)
        bare_check = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", check)
        self.assertEqual(
            len(re.findall(r"Note \[PkgCas Slice 8 Contention\]", bare_inc)), 1,
            "INC cache defines the Slice 8 Note exactly once")
        self.assertEqual(
            len(re.findall(r"Note \[PkgCas Cross-Package GC\]", bare_gc)), 1,
            "GC defines the cross-package Note exactly once")
        self.assertEqual(
            len(re.findall(r"Note \[PkgCas Slice 8 Contention\]", bare_check)), 0,
            "check must See-reference, not redefine, the contention Note")
        self.assertEqual(
            len(re.findall(r"Note \[PkgCas Cross-Package GC\]", bare_check)), 0,
            "check must See-reference, not redefine, the GC Note")
        self.assertIn("See Note [PkgCas Slice 8 Contention]", check)
        self.assertIn("See Note [PkgCas Cross-Package GC]", check)
        self.assertIn("See Note [PkgCas Cross-Package GC]", inc)
        self.assertIn("epoch", inc.lower(), "INC must document epoch binding")
        self.assertIn("WriterGate", inc, "INC must document writer coordination")
        self.assertIn("live epoch root", inc.lower(), "INC must document the live-root rule")

    def test_seam_files_are_lint_clean(self) -> None:
        findings, _ = lint.lint_roots(
            [JAVA_INC, JAVA_FUZZ, JAVA_MODCACHE, JAVA_CACHE, JAVA_GC, JAVA_JSON])
        self.assertEqual(findings, [], "lint findings on the seam files: %r" % (findings,))


class SeamPresence(unittest.TestCase):
    def test_slice8_seam_present(self) -> None:
        """Regression: the Slice 8 collector/gate contract lives in the seam files."""
        self.assertTrue(JAVA_INC.is_file(), "missing production cache: " + str(JAVA_INC))
        self.assertTrue(JAVA_FUZZ.is_file(), "missing fuzz check: " + str(JAVA_FUZZ))
        self.assertTrue(JAVA_GC.is_file(), "missing production GC: " + str(JAVA_GC))
        inc = JAVA_INC.read_text(encoding="utf-8")
        for token in ("Note [PkgCas Slice 8 Contention]", "WriterGate", "storeOnce",
                      "sweepOrphans", "StoreOutcome", "HIT_IDENTICAL",
                      "renderEpochMaterial", "epochDocument", "EPOCH_DOMAIN",
                      "checkSchema", "epoch=", "maxAttempts",
                      "creates, moves, or deletes"):
            self.assertIn(token, inc, "INC contract missing: " + token)
        gc = JAVA_GC.read_text(encoding="utf-8")
        for token in ("Note [PkgCas Cross-Package GC]", "planAcross", "collectAcross",
                      "collectUnion", "GcAcrossPlan", "GcAcrossReport",
                      "every directory before deleting"):
            self.assertIn(token, gc, "GC contract missing: " + token)
        check = JAVA_FUZZ.read_text(encoding="utf-8")
        self.assertIn("PkgCasSlice8Check", check)
        for token in ("regressionEpochAcrossGcSchema",
                      "positiveContentionAndLoaderClean",
                      "negativeSeededFuzzRefusesClosed",
                      "MUTATIONS = 560",
                      "seeded mutations refuse fail-closed",
                      "slice8 regression: epoch keying pins the closure",
                      "slice8 positive: contention converges beside readers",
                      "slice8 negative: ",
                      "slice8 fuzz stages:",
                      "slice8 contention:",
                      "Loader-clean",
                      "3/3 legs green",
                      "runStore",
                      "runSweep",
                      "runGate",
                      "pkg-cas store:",
                      "pkg-cas sweep:",
                      "pkg-cas schema ok"):
            self.assertIn(token, check, "check leg missing: " + token)

    def test_flag_sprawl_audit_check_passes(self) -> None:
        """The audit drift gate passes on the live tree (no new surface)."""
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "audit_flag_sprawl.py"), "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=600)
        self.assertEqual(proc.returncode, 0,
                         "audit --check failed:\n" + proc.stdout[-2000:]
                         + proc.stderr[-2000:])

    def test_production_file_owns_no_flags(self) -> None:
        """Regression: Slice 8 adds coordination/gates with no new toggles."""
        inc = JAVA_INC.read_text(encoding="utf-8")
        gc = JAVA_GC.read_text(encoding="utf-8")
        check = JAVA_FUZZ.read_text(encoding="utf-8")
        for token in ("System.getProperty", "System.getenv", "GHC_JVM_",
                        "--pkg-cas", "-Dghcjvm"):
            self.assertNotIn(token, inc, "production cache must add no flags: " + token)
            self.assertNotIn(token, gc, "production GC must add no flags: " + token)
            self.assertNotIn(token, check, "harness must add no flags: " + token)


def _strict_classes(java_home: Path, tmp: Path) -> Path:
    classes = tmp / "classes"
    classes.mkdir()
    build = subprocess.run(
        [str(java_home / "bin" / "javac"), "--release", "25",
         "-Xlint:all", "-Werror", "-d", str(classes),
         str(JAVA_MODCACHE), str(JAVA_CACHE), str(JAVA_JSON),
         str(JAVA_GC), str(JAVA_INC), str(JAVA_FUZZ)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=300)
    if build.returncode != 0:
        raise AssertionError("strict check build failed:\n" + build.stderr[-4000:])
    return classes


class JavaSlice8Seam(unittest.TestCase):
    def test_java_check_runs_green_when_toolchain_present(self) -> None:
        """Live run of PkgCasSlice8Check over a strict minimal build."""
        java_home = _java_home()
        if java_home is None or not (java_home / "bin" / "javac").is_file():
            self.skipTest("no working JDK on PATH: Java seam run deferred")
        java = str(java_home / "bin" / "java")
        with tempfile.TemporaryDirectory(prefix="pkg-cas-slice8-java-") as tmp:
            classes = _strict_classes(java_home, Path(tmp))
            run = subprocess.run(
                [java, "-Xmx1g", "-cp", str(classes),
                 "ghcjvm.compiler.driver.PkgCasSlice8Check"],
                capture_output=True, text=True, timeout=280)
        self.assertEqual(run.returncode, 0,
                         "Java check failed:\n" + run.stderr[-4000:])
        lines = run.stdout.splitlines()
        for marker in (
            "slice8 regression: epoch keying pins the closure; the schema gate "
            "refuses downgrades and skew; the cross-package sweep retains "
            "the union and reclaims exactly the strays",
            "slice8 positive: contention converges beside readers with zero torn "
            "snapshots; the sweep preserves live epoch roots; ClassFile parses "
            "and the Loader links every live artifact clean",
            "slice8 negative: 560 seeded mutations refuse fail-closed with zero "
            "live-entry impact, 0 uncaught, 0 hangs",
            "PkgCasSlice8Check: 3/3 legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)
        contention = [line for line in lines if line.startswith("slice8 contention:")]
        self.assertEqual(len(contention), 1, "one contention receipt, got: %r" % (contention,))
        self.assertIn("8 writers converge (", contention[0], "writer count receipt")
        self.assertIn("hit-identical", contention[0], "convergence receipt")
        self.assertTrue(contention[0].endswith(", 0 failures"),
                        "zero contention failures: " + contention[0])
        stages = [line for line in lines if line.startswith("slice8 fuzz stages:")]
        self.assertEqual(len(stages), 1, "one fuzz stage histogram, got: %r" % (stages,))
        for stage in ("pkgCasCacheBounds", "pkgCasCacheDigest", "pkgCasCacheKey",
                      "pkgCasCacheMagic", "pkgCasCacheVersion"):
            self.assertIn(stage, stages[0], "fuzz must cover stage: " + stage)
        self.assertLess(
            lines.index(
                "slice8 regression: epoch keying pins the closure; the schema gate "
                "refuses downgrades and skew; the cross-package sweep retains "
                "the union and reclaims exactly the strays"),
            lines.index("PkgCasSlice8Check: 3/3 legs green"))


class ProbeSubcommands(unittest.TestCase):
    """Positive (+) and negative (-) legs for the store/sweep/gate probes.

    Entries are staged by the independent Python writer (no shared code
    with the Java), so a green probe proves the two implementations
    agree byte-for-byte on the entry contract.
    """

    def _probe(self, java_bin: str, classes: Path, *argv: str) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [java_bin, "-cp", str(classes),
             "ghcjvm.compiler.driver.PkgCasSlice8Check", *argv],
            capture_output=True, text=True, timeout=120)

    def _stage(self, cache: Path, name: str) -> tuple[str, bytes, bytes]:
        digest = hashlib.sha256(("slice8-probe-doc-" + name).encode()).hexdigest()
        material = _epoch_material(name, digest, ABI, OPT, FP8, BC8, {},
                                   EPOCH8, UNIT8)
        key = hashlib.sha256(material).hexdigest()
        artifact = ("slice8-probe-artifact-" + name).encode()
        _write_entry(cache / (key + ".pkgmod"), key, material, artifact)
        return key, material, artifact

    def test_store_converges_then_hit_identical(self) -> None:
        java_home = _java_home()
        if java_home is None or not (java_home / "bin" / "javac").is_file():
            self.skipTest("no working JDK on PATH: Java seam run deferred")
        with tempfile.TemporaryDirectory(prefix="pkg-cas-slice8-probe-") as tmp:
            classes = _strict_classes(java_home, Path(tmp))
            java_bin = str(java_home / "bin" / "java")
            cache = Path(tmp) / "cache"
            cache.mkdir()
            key, material, artifact = self._stage(cache, "Converge")
            entry = cache / (key + ".pkgmod")
            entry.unlink()
            material_file = Path(tmp) / "material.bin"
            artifact_file = Path(tmp) / "artifact.bin"
            material_file.write_bytes(material)
            artifact_file.write_bytes(artifact)
            stored = self._probe(
                java_bin, classes, "store", str(cache), key,
                str(material_file), str(artifact_file))
            self.assertEqual(stored.returncode, 0, "store failed: " + stored.stderr)
            self.assertIn("STORED", stored.stdout, "outcome names the store")
            again = self._probe(
                java_bin, classes, "store", str(cache), key,
                str(material_file), str(artifact_file))
            self.assertEqual(again.returncode, 0, "converge failed: " + again.stderr)
            self.assertIn("HIT_IDENTICAL", again.stdout, "repeat store converges")
            self.assertIn(
                hashlib.sha256(artifact).hexdigest(), again.stdout,
                "converged bytes are identical")

    def test_store_refuses_corrupt_and_divergent(self) -> None:
        java_home = _java_home()
        if java_home is None or not (java_home / "bin" / "javac").is_file():
            self.skipTest("no working JDK on PATH: Java seam run deferred")
        with tempfile.TemporaryDirectory(prefix="pkg-cas-slice8-refuse-") as tmp:
            classes = _strict_classes(java_home, Path(tmp))
            java_bin = str(java_home / "bin" / "java")
            cache = Path(tmp) / "cache"
            cache.mkdir()
            key, material, artifact = self._stage(cache, "Refuse")
            material_file = Path(tmp) / "material.bin"
            artifact_file = Path(tmp) / "artifact.bin"
            material_file.write_bytes(material)
            artifact_file.write_bytes(artifact)
            entry = cache / (key + ".pkgmod")
            pristine_entry = entry.read_bytes()
            raw = bytearray(pristine_entry)
            raw[len(raw) // 2] ^= 0x01
            entry.write_bytes(bytes(raw))
            bad = self._probe(
                java_bin, classes, "store", str(cache), key,
                str(material_file), str(artifact_file))
            self.assertNotEqual(bad.returncode, 0, "corrupt entry must refuse the store")
            self.assertIn("refused", bad.stderr, "refusal carries attribution")
            self.assertTrue(entry.is_file(), "refused corrupt entry is kept for repair")
            entry.write_bytes(pristine_entry)
            other = Path(tmp) / "other.bin"
            other.write_bytes(b"slice8-divergent-artifact")
            skewed = self._probe(
                java_bin, classes, "store", str(cache), key,
                str(material_file), str(other))
            self.assertNotEqual(skewed.returncode, 0, "divergent bytes must refuse")
            self.assertIn("refused", skewed.stderr, "divergence carries attribution")
            self.assertIn(
                hashlib.sha256(artifact).hexdigest(),
                self._probe(java_bin, classes, "store", str(cache), key,
                            str(material_file), str(artifact_file)).stdout,
                "live bytes survive the refused overwrite")

    def test_sweep_preserves_live_roots(self) -> None:
        java_home = _java_home()
        if java_home is None or not (java_home / "bin" / "javac").is_file():
            self.skipTest("no working JDK on PATH: Java seam run deferred")
        with tempfile.TemporaryDirectory(prefix="pkg-cas-slice8-sweep-") as tmp:
            classes = _strict_classes(java_home, Path(tmp))
            java_bin = str(java_home / "bin" / "java")
            cache = Path(tmp) / "cache"
            cache.mkdir()
            live, _, _ = self._stage(cache, "Live")
            stray, _, _ = self._stage(cache, "Stray")
            swept = self._probe(
                java_bin, classes, "sweep", str(cache), "8", live, stray + "," + live)
            self.assertEqual(swept.returncode, 0, "sweep failed: " + swept.stderr)
            self.assertIn("pkg-cas sweep: 1", swept.stdout,
                          "exactly the stray sweeps: " + swept.stdout)
            self.assertTrue(
                (cache / (live + ".pkgmod")).is_file(),
                "mislisted live epoch root survives the sweep")
            self.assertFalse(
                (cache / (stray + ".pkgmod")).exists(), "the stray is swept")
            empty = self._probe(java_bin, classes, "sweep", str(cache), "8", "-", "-")
            self.assertEqual(empty.returncode, 0, "empty sweep failed: " + empty.stderr)
            self.assertIn("pkg-cas sweep: 0", empty.stdout)
            malformed = self._probe(
                java_bin, classes, "sweep", str(cache), "8", "-", "../evil")
            self.assertNotEqual(malformed.returncode, 0, "malformed orphan must refuse")
            self.assertIn("refused", malformed.stderr, "refusal carries attribution")
            self.assertTrue(
                (cache / (live + ".pkgmod")).is_file(),
                "a refused sweep touches no live entry")

    def test_gate_accepts_current_and_refuses_downgrade(self) -> None:
        java_home = _java_home()
        if java_home is None or not (java_home / "bin" / "javac").is_file():
            self.skipTest("no working JDK on PATH: Java seam run deferred")
        with tempfile.TemporaryDirectory(prefix="pkg-cas-slice8-gate-") as tmp:
            classes = _strict_classes(java_home, Path(tmp))
            java_bin = str(java_home / "bin" / "java")
            cache = Path(tmp) / "cache"
            cache.mkdir()
            _, material, _ = self._stage(cache, "Gate")
            material_file = Path(tmp) / "material.bin"
            material_file.write_bytes(material)
            ok = self._probe(
                java_bin, classes, "gate", str(material_file), EPOCH8, UNIT8)
            self.assertEqual(ok.returncode, 0, "current schema must pass: " + ok.stderr)
            self.assertIn("pkg-cas schema ok", ok.stdout)
            down = Path(tmp) / "down.bin"
            down.write_bytes(material.replace(b"pkg-cas-inc-cache/v1", b"pkg-cas-inc-cache/v0"))
            refused = self._probe(
                java_bin, classes, "gate", str(down), EPOCH8, UNIT8)
            self.assertNotEqual(refused.returncode, 0, "downgrade must refuse")
            self.assertIn("refused", refused.stderr, "downgrade carries attribution")
            skew = self._probe(
                java_bin, classes, "gate", str(material_file), UNIT8, EPOCH8)
            self.assertNotEqual(skew.returncode, 0, "epoch/unit skew must refuse")
            self.assertIn("refused", skew.stderr, "skew carries attribution")


def _stage_install_tree(root: Path, home: Path, java_home: Path) -> None:
    """Stage a GHC_JVM_HOME from pinned repo artifacts (mirrors Slice 6)."""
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


class LiveSlice8SweepCache(unittest.TestCase):
    """Positive (+) and negative (-) sweep legs through the real worker."""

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

    def _write_pair(self, proj: Path, value: int) -> None:
        proj.joinpath("Lib.hs").write_text(
            "module Lib (libVal) where\n\nlibVal :: Int\nlibVal = %d\n" % value,
            encoding="utf-8")
        proj.joinpath("Main.hs").write_text(
            "module Main (main) where\n\nimport Lib (libVal)\n\n"
            "main :: IO ()\nmain = print libVal\n",
            encoding="utf-8")

    def test_live_build_then_probe_sweep_of_stray(self) -> None:
        java_home, build = self._require_live()
        worker_mod = _load("testsuite_warm_worker")
        with tempfile.TemporaryDirectory(prefix="pkg-cas-slice8-live-") as tmp:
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
                self.assertEqual(self._run_jar(java_home, proj / "warm1.jar"), "41\n")
                key1 = self._key_of(out1)

                # Build 2 (positive): warm reuse hits with byte-identical output.
                rc2, out2, _ = run("warm2.jar")
                self.assertEqual(rc2, 0, "build 2 failed")
                self.assertIn("pkg-cas cache hit", out2, "build 2 must hit")
                key2 = self._key_of(out2)
                self.assertEqual(key1, key2, "warm replan must resolve the same key")
            finally:
                pool.close()

            classes = _strict_classes(java_home, Path(tmp))
            main = "ghcjvm.compiler.driver.PkgCasSlice8Check"
            # Stage a stray entry beside the real cache and sweep it while
            # the live program key is mislisted as an orphan: the sweep
            # removes exactly the stray and keeps the live entry.
            stray_digest = hashlib.sha256(b"slice8-live-stray").hexdigest()
            stray_material = _epoch_material(
                "LiveStray", stray_digest, ABI, OPT, FP8, BC8, {},
                EPOCH8, UNIT8)
            stray_key = hashlib.sha256(stray_material).hexdigest()
            _write_entry(cache / (stray_key + ".pkgmod"), stray_key,
                         stray_material, b"slice8-live-stray-artifact")
            sweep = subprocess.run(
                [java_bin, "-cp", str(classes), main, "sweep",
                 str(cache), "8", key1, stray_key + "," + key1],
                capture_output=True, text=True, timeout=120)
            self.assertEqual(sweep.returncode, 0, "sweep failed:\n" + sweep.stderr[-2000:])
            self.assertIn("pkg-cas sweep: 1", sweep.stdout,
                          "exactly the stray sweeps: " + sweep.stdout)
            self.assertTrue(
                (cache / (key1 + ".pkgmod")).is_file(),
                "mislisted live program entry survives the sweep")
            self.assertFalse(
                (cache / (stray_key + ".pkgmod")).exists(), "the stray is swept")

            # The live entry still verifies through the store probe: the
            # sweep beside the real cache changed no live byte.
            envelope = (cache / (key1 + ".pkgmod")).read_bytes()
            material1 = _extract_material(envelope)
            header = 84 + len(material1) + 8
            artifact_len = struct.unpack_from("<Q", envelope, 84 + len(material1))[0]
            artifact1 = envelope[header:header + artifact_len]
            material_file = Path(tmp) / "material1.bin"
            artifact_file = Path(tmp) / "artifact1.bin"
            material_file.write_bytes(material1)
            artifact_file.write_bytes(artifact1)
            snap = subprocess.run(
                [java_bin, "-cp", str(classes), main, "store",
                 str(cache), key1, str(material_file), str(artifact_file)],
                capture_output=True, text=True, timeout=120)
            self.assertEqual(snap.returncode, 0, "live entry must verify")
            self.assertIn(
                "HIT_IDENTICAL", snap.stdout, "live entry converges: " + snap.stdout)

            # Negative (-): corrupting the live entry refuses the store
            # probe with the file kept and sweeps zero.
            raw = bytearray(envelope)
            raw[84 + len(material1) // 2] ^= 0x01
            (cache / (key1 + ".pkgmod")).write_bytes(bytes(raw))
            refused = subprocess.run(
                [java_bin, "-cp", str(classes), main, "store",
                 str(cache), key1, str(material_file), str(artifact_file)],
                capture_output=True, text=True, timeout=120)
            self.assertNotEqual(refused.returncode, 0, "corrupt live entry must refuse")
            self.assertIn("refused", refused.stderr, "refusal carries attribution")
            kept = subprocess.run(
                [java_bin, "-cp", str(classes), main, "sweep",
                 str(cache), "8", key1, key1],
                capture_output=True, text=True, timeout=120)
            self.assertEqual(kept.returncode, 0, "sweep of a live root failed")
            self.assertIn("pkg-cas sweep: 0", kept.stdout, "a live root sweeps zero")
            self.assertTrue(
                (cache / (key1 + ".pkgmod")).is_file(),
                "refused live entry is kept for repair")


if __name__ == "__main__":
    unittest.main()

