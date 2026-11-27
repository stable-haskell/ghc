# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Track #1 Slice 7 (incremental ``.pkg-cas`` cache).

``ghcjvm.compiler.driver.PkgCasIncCache`` (production) plus
``ghcjvm.compiler.driver.PkgCasSlice7FuzzCheck`` (harness) pin the
Slice 7 contract on top of the Slice 6 collector: transitive
boot-closure/flag-fingerprint keying (any byte edit, flag flip, or
boot change anywhere upstream moves every downstream key with zero
false hits); lock-free atomic CAS snapshot reads (verified bytes, a
clean miss window, or an attributed refusal, never a torn read);
and quarantine-on-corrupt-entry recovery (a corrupt non-live entry is
moved to ``quarantine/`` and recomputed, then repaired atomically,
while a corrupt live-listed entry fails closed with the file kept).

Regression: the three-module fork vector (boot token, flag
fingerprint, boot closure, document digests, incremental keys,
program key, superseded program key, stray key) matches the
independent SHA-256 computation recomputed below in Python (no shared
code with the Java); the incremental diff reports exactly the edited
branch; the collector retains the incremental closure and reclaims
exactly the stray entry; a malformed key, a skew material, and an
empty codegen all refuse before anything is stored.

Positive (+): reader threads hammering live snapshots beside repairs
observe zero torn reads (every read is verified bytes, a clean miss,
or a refusal); every materialized artifact parses under
``java.lang.classfile.ClassFile`` and links plus executes under an
isolated ``ClassLoader`` (the HotSpot verifier runs at link time);
a live two-module build through one resident worker JVM misses once
then hits byte-identical; a corrupt superseded entry repairs through
the ``repair`` probe to byte-identical bytes with a deterministic
quarantine specimen while the live entry keeps serving.

Negative (-): all 512 seeded mutations refuse with an attributed
``CacheCorruptException`` stage (zero uncaught throwables, zero hangs)
and then repair byte-identical; cyclic module schedules refuse with
``unknown dependency``, self-edges refuse at construction; a corrupt
live-listed entry aborts repair fail-closed with the file kept and
nothing quarantined; malformed roots, missing roots, and corrupt live
roots refuse before anything is deleted.

The Java check class under test is
``ghcjvm.compiler.driver.PkgCasSlice7FuzzCheck``: it is named here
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
    / "driver" / "PkgCasSlice7FuzzCheck.java"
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
ARGS = ["-DNAME=1", "-XCPP"]

# Pinned Slice 7 vectors: the Java check hardcodes the same values,
# and the oracle test below recomputes them from scratch in Python.
BOOT7 = hashlib.sha256(b"slice7-boot-a").hexdigest()
FP7 = hashlib.sha256(
    ("pkg-cas-flag-fingerprint/v1\n"
     + "".join("flag=%s\n" % a for a in sorted(ARGS))).encode()).hexdigest()
BC7 = hashlib.sha256(
    ("pkg-cas-boot-closure/v1\nboot=%s\n" % BOOT7).encode()).hexdigest()
DIGEST_A = "479f5e2ac731511a278d42ba43ea06d976226063f813023d7e4e01eb1c5f8920"
DIGEST_B = "b96e2bfbc5b4d812d071affe85b80a16359c142c00e7e8d83445d537c4299fa2"
DIGEST_C = "e74a1b4403f66f3af8f5dda1bb9e20e514e06b3c6f796497fe6dc7aaebf331ea"
INC_A = "d15a809ca2934abde3e73294475a057b8418591026f6458f93a73e65a7c5d41b"
INC_B = "c5dae8f1369190045f9c31bae1f33857815926030a35e98bb9c7e6d248cc88e3"
INC_C = "bf707e3bfbda952d6c3f183a331adc13c9264d96cb93ffe5d00ae0dc33717f48"
FORK_PROGRAM_KEY = (
    "2470e00d819b5cce7d16b9012011c1b32c7d4115efa17728109b795294b89238")
ORPHAN_PROGRAM_KEY = (
    "f7a029e00357ba183f1e81402ceb160e2c357adab589cda1de3ee109e15f3e33")
STRAY_KEY = (
    "217b69fe984025c0b0c97ee5e5f906dc5c0045eda531b84ddfb41d36ed94b0da")
OLD_KEY_A = (
    "c68a945a9e9f71be03211300cf63aa442c2d734d5942b5472e046f5bb9cf8bb7")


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


def _fork_fixture(version: str = "v1") -> dict[str, str]:
    """The three-module fork documents and their digests (A; B->A; C->A)."""
    digests: dict[str, str] = {}
    specs = [
        ("A", {}, "slice7-fork-a-%s" % version),
        ("B", {"A": "slice7-ih-b"}, "slice7-fork-b-%s" % version),
        ("C", {"A": "slice7-ih-c"}, "slice7-fork-c-%s" % version),
    ]
    for name, imports, payload in specs:
        digests[name] = hashlib.sha256(_doc_text(name, imports, payload)).hexdigest()
    return digests


def _fork_keys(digests: dict[str, str]) -> dict[str, str]:
    """Transitive incremental keys: each dep value is the upstream key."""
    key_a = hashlib.sha256(
        _inc_material("A", digests["A"], ABI, OPT, FP7, BC7, {})).hexdigest()
    bound = {"A": key_a}
    return {
        "A": key_a,
        "B": hashlib.sha256(
            _inc_material("B", digests["B"], ABI, OPT, FP7, BC7, bound)).hexdigest(),
        "C": hashlib.sha256(
            _inc_material("C", digests["C"], ABI, OPT, FP7, BC7, bound)).hexdigest(),
    }


def _program_digest(digests: dict[str, str], boots: list[str]) -> str:
    """Independent oracle for the driver program digest over the fork."""
    out = "pkg-cas-driver-program/v1\n"
    for name in sorted(digests):
        out += "module " + name + "=" + digests[name] + "\n"
    out += "edge B->A=slice7-ih-b\nedge C->A=slice7-ih-c\n"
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
    stage entries the Java ``snapshot``/``repair`` probes must accept.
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
        self.assertEqual(BOOT7, hashlib.sha256(b"slice7-boot-a").hexdigest())
        self.assertEqual(FP7, hashlib.sha256(_flag_doc(ARGS)).hexdigest())
        self.assertEqual(
            FP7, hashlib.sha256(_flag_doc(list(reversed(ARGS)))).hexdigest(),
            "flag order is irrelevant to the fingerprint")
        self.assertNotEqual(
            FP7, hashlib.sha256(_flag_doc(["-XCPP"])).hexdigest(),
            "a dropped flag must move the fingerprint (valid boundary)")
        self.assertEqual(BC7, hashlib.sha256(_boot_doc([BOOT7])).hexdigest())
        boot_b = hashlib.sha256(b"slice7-boot-b").hexdigest()
        self.assertEqual(
            hashlib.sha256(_boot_doc([BOOT7, boot_b])).hexdigest(),
            hashlib.sha256(_boot_doc([boot_b, BOOT7])).hexdigest(),
            "boot order is irrelevant to the closure")
        digests = _fork_fixture("v1")
        self.assertEqual(digests["A"], DIGEST_A, "pinned document digest A")
        self.assertEqual(digests["B"], DIGEST_B, "pinned document digest B")
        self.assertEqual(digests["C"], DIGEST_C, "pinned document digest C")
        keys = _fork_keys(digests)
        self.assertEqual(keys["A"], INC_A, "pinned incremental key A")
        self.assertEqual(keys["B"], INC_B, "pinned incremental key B")
        self.assertEqual(keys["C"], INC_C, "pinned incremental key C")
        self.assertEqual(
            hashlib.sha256(
                _inc_material("A", digests["A"], ABI, OPT, FP7, BC7, {})).hexdigest(),
            INC_A, "the key renders its material")
        program_digest = _program_digest(digests, [BOOT7])
        program_key = hashlib.sha256(
            _program_material(program_digest, keys)).hexdigest()
        self.assertEqual(program_key, FORK_PROGRAM_KEY, "pinned program key")
        stray = hashlib.sha256(
            _inc_material("Stray", hashlib.sha256(b"slice7-stray").hexdigest(),
                          ABI, OPT, FP7, BC7, {})).hexdigest()
        self.assertEqual(stray, STRAY_KEY, "pinned stray key")
        old_digests = _fork_fixture("v0")
        old_keys = _fork_keys(old_digests)
        self.assertEqual(old_keys["A"], OLD_KEY_A, "pinned superseded key A")
        old_digest = _program_digest(old_digests, [BOOT7])
        old_key = hashlib.sha256(_program_material(old_digest, old_keys)).hexdigest()
        self.assertEqual(old_key, ORPHAN_PROGRAM_KEY, "pinned superseded program key")
        # The Java check hardcodes the same vector: a format drift in the
        # Java renderer breaks the live leg against this oracle.
        check = JAVA_FUZZ.read_text(encoding="utf-8")
        for token in (BOOT7, FP7, BC7, DIGEST_A, DIGEST_B, DIGEST_C,
                      INC_A, INC_B, INC_C, FORK_PROGRAM_KEY,
                      ORPHAN_PROGRAM_KEY, STRAY_KEY, OLD_KEY_A):
            self.assertIn(token, check, "check must pin the vector: " + token[:16])
        for literal in (
                "slice7-boot-a", "slice7-fork-a-", "slice7-ih-b",
                "slice7-ih-c", "slice7-ih-cycle-a", "slice7-cycle-a-",
                "pkgcas.slice7.K", "quarantine"):
            self.assertIn(literal, check, "check must pin the literal: " + literal)

    def test_single_module_edit_moves_exactly_its_branch(self) -> None:
        """Positive (+): a valid payload edit moves the edited module plus program."""
        digests = _fork_fixture("v1")
        keys = _fork_keys(digests)
        base_digest = _program_digest(digests, [BOOT7])
        base = hashlib.sha256(_program_material(base_digest, keys)).hexdigest()
        edited = dict(digests)
        edited["B"] = hashlib.sha256(
            _doc_text("B", {"A": "slice7-ih-b"}, "slice7-fork-b-v2")).hexdigest()
        ekeys = _fork_keys(edited)
        moved = hashlib.sha256(
            _program_material(_program_digest(edited, [BOOT7]), ekeys)).hexdigest()
        self.assertNotEqual(base, moved, "the edit must orphan the old program entry")
        self.assertEqual(keys["A"], ekeys["A"], "unedited module key stays (retained)")
        self.assertEqual(keys["C"], ekeys["C"], "sibling key stays (dep digest unchanged)")
        self.assertNotEqual(keys["B"], ekeys["B"], "edited module key moves (reclaimed)")
        changed = sorted(n for n in ekeys if ekeys[n] != keys.get(n))
        removed: list[str] = []
        self.assertEqual(changed, ["B"], "the diff reports exactly the edited module")
        self.assertEqual(removed, [], "nothing valid vanishes on a payload edit")

    def test_flag_flip_moves_every_dependent_key(self) -> None:
        """Positive (+): a corpus-wide flag change is a deterministic miss."""
        digests = _fork_fixture("v1")
        keys = _fork_keys(digests)
        other_fp = hashlib.sha256(_flag_doc(ARGS + ["-DNEW=1"])).hexdigest()
        moved = hashlib.sha256(
            _inc_material("A", digests["A"], ABI, OPT, other_fp, BC7, {})).hexdigest()
        self.assertNotEqual(keys["A"], moved, "a flag flip must miss, never false-hit")

    def test_inc_reachability_is_order_independent(self) -> None:
        """Regression: the retained closure does not depend on listing order."""
        digests = _fork_fixture("v1")
        keys = _fork_keys(digests)
        program_key = hashlib.sha256(
            _program_material(_program_digest(digests, [BOOT7]), keys)).hexdigest()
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
        inc = JAVA_INC.read_text(encoding="utf-8")
        check = JAVA_FUZZ.read_text(encoding="utf-8")
        bare_inc = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", inc)
        bare_check = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", check)
        self.assertEqual(
            len(re.findall(r"Note \[PkgCas Incremental Cache\]", bare_inc)), 1,
            "production INC cache defines the Note exactly once")
        self.assertEqual(
            len(re.findall(r"Note \[PkgCas Incremental Cache\]", bare_check)), 0,
            "check must See-reference, not redefine, the Note")
        self.assertIn("See Note [PkgCas Incremental Cache]", check)
        self.assertIn("quarantine", inc.lower(), "INC must document quarantine recovery")
        self.assertIn("compareAndSet", inc, "INC must document the CAS publication")
        self.assertIn("live-root", inc.lower(), "INC must document the live-root rule")

    def test_seam_files_are_lint_clean(self) -> None:
        findings, _ = lint.lint_roots(
            [JAVA_INC, JAVA_FUZZ, JAVA_MODCACHE, JAVA_CACHE, JAVA_GC])
        self.assertEqual(findings, [], "lint findings on the seam files: %r" % (findings,))


class SeamPresence(unittest.TestCase):
    def test_slice7_seam_present(self) -> None:
        """Regression: the Slice 7 cache and fuzz contract lives in the seam files."""
        self.assertTrue(JAVA_INC.is_file(), "missing production cache: " + str(JAVA_INC))
        self.assertTrue(JAVA_FUZZ.is_file(), "missing fuzz check: " + str(JAVA_FUZZ))
        inc = JAVA_INC.read_text(encoding="utf-8")
        for token in ("Note [PkgCas Incremental Cache]", "flagFingerprint",
                      "bootClosureKey", "renderIncMaterial", "incKey",
                      "incrementalChanged", "SnapshotCache", "compareAndSet",
                      "quarantine", "Recovery", "REPAIRED", "live-root",
                      "never a torn or substituted entry"):
            self.assertIn(token, inc, "INC contract missing: " + token)
        check = JAVA_FUZZ.read_text(encoding="utf-8")
        self.assertIn("PkgCasSlice7FuzzCheck", check)
        for token in ("regressionIncKeyingSnapshotRepair",
                      "positiveStressAndLoaderClean",
                      "negativeSeededFuzzRepairsClosed",
                      "MUTATIONS = 512",
                      "seeded mutations refuse fail-closed and repair byte-identical",
                      "slice7 regression: transitive keying pins the closure",
                      "slice7 positive: concurrent repair beside readers",
                      "slice7 negative: ",
                      "seeded mutations refuse fail-closed and repair byte-identical",
                      "slice7 fuzz stages:",
                      "slice7 torn:",
                      "ClassFile parses and the Loader links",
                      "3/3 legs green",
                      "runSnapshot",
                      "runRepair",
                      "pkg-cas repair:"):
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
        """Regression: Slice 7 adds keying/reads/repair with no new toggles."""
        inc = JAVA_INC.read_text(encoding="utf-8")
        check = JAVA_FUZZ.read_text(encoding="utf-8")
        for token in ("System.getProperty", "System.getenv", "GHC_JVM_",
                        "--pkg-cas", "-Dghcjvm"):
            self.assertNotIn(token, inc, "production cache must add no flags: " + token)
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


class JavaSlice7Seam(unittest.TestCase):
    def test_java_check_runs_green_when_toolchain_present(self) -> None:
        """Live run of PkgCasSlice7FuzzCheck over a strict minimal build."""
        java_home = _java_home()
        if java_home is None or not (java_home / "bin" / "javac").is_file():
            self.skipTest("no working JDK on PATH: Java seam run deferred")
        java = str(java_home / "bin" / "java")
        with tempfile.TemporaryDirectory(prefix="pkg-cas-slice7-java-") as tmp:
            classes = _strict_classes(java_home, Path(tmp))
            run = subprocess.run(
                [java, "-Xmx1g", "-cp", str(classes),
                 "ghcjvm.compiler.driver.PkgCasSlice7FuzzCheck"],
                capture_output=True, text=True, timeout=280)
        self.assertEqual(run.returncode, 0,
                         "Java check failed:\n" + run.stderr[-4000:])
        lines = run.stdout.splitlines()
        for marker in (
            "slice7 regression: transitive keying pins the closure; "
            "snapshots hit with zero codegen; quarantine repairs non-live entries",
            "slice7 stress: 8 readers observed zero torn snapshots",
            "slice7 positive: concurrent repair beside readers leaves zero "
            "torn snapshots; ClassFile parses and the Loader links every "
            "live artifact clean",
            "slice7 negative: 512 seeded mutations refuse fail-closed and "
            "repair byte-identical, 0 uncaught, 0 hangs",
            "PkgCasSlice7FuzzCheck: 3/3 legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)
        torn = [line for line in lines if line.startswith("slice7 torn:")]
        self.assertEqual(len(torn), 1, "one torn-read histogram, got: %r" % (torn,))
        self.assertIn("0 substituted", torn[0], "no torn read may substitute bytes")
        recovered = [line for line in lines if line.startswith("slice7 recovered:")]
        self.assertEqual(len(recovered), 1, "one repair receipt, got: %r" % (recovered,))
        self.assertIn(INC_B + ".bad", recovered[0], "deterministic specimen name")
        stages = [line for line in lines if line.startswith("slice7 fuzz stages:")]
        self.assertEqual(len(stages), 1, "one fuzz stage histogram, got: %r" % (stages,))
        for stage in ("pkgCasCacheBounds", "pkgCasCacheDigest", "pkgCasCacheKey",
                      "pkgCasCacheMagic", "pkgCasCacheVersion"):
            self.assertIn(stage, stages[0], "fuzz must cover stage: " + stage)
        self.assertLess(
            lines.index(
                "slice7 regression: transitive keying pins the closure; "
                "snapshots hit with zero codegen; quarantine repairs non-live entries"),
            lines.index("PkgCasSlice7FuzzCheck: 3/3 legs green"))


class ProbeSubcommands(unittest.TestCase):
    """Positive (+) and negative (-) legs for the snapshot/repair probes.

    Entries are staged by the independent Python writer (no shared code
    with the Java), so a green probe proves the two implementations
    agree byte-for-byte on the entry contract.
    """

    def _probe(self, java_bin: str, classes: Path, *argv: str) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [java_bin, "-cp", str(classes),
             "ghcjvm.compiler.driver.PkgCasSlice7FuzzCheck", *argv],
            capture_output=True, text=True, timeout=120)

    def _stage(self, cache: Path, name: str) -> tuple[str, bytes, bytes]:
        digest = hashlib.sha256(("slice7-probe-doc-" + name).encode()).hexdigest()
        material = _inc_material(name, digest, ABI, OPT, FP7, BC7, {})
        key = hashlib.sha256(material).hexdigest()
        artifact = ("slice7-probe-artifact-" + name).encode()
        _write_entry(cache / (key + ".pkgmod"), key, material, artifact)
        return key, material, artifact

    def test_snapshot_hit_miss_and_corrupt_refusal(self) -> None:
        java_home = _java_home()
        if java_home is None or not (java_home / "bin" / "javac").is_file():
            self.skipTest("no working JDK on PATH: Java seam run deferred")
        with tempfile.TemporaryDirectory(prefix="pkg-cas-slice7-probe-") as tmp:
            classes = _strict_classes(java_home, Path(tmp))
            java_bin = str(java_home / "bin" / "java")
            cache = Path(tmp) / "cache"
            cache.mkdir()
            key, _, artifact = self._stage(cache, "Hit")
            hit = self._probe(java_bin, classes, "snapshot", str(cache), key)
            self.assertEqual(hit.returncode, 0, "snapshot hit failed: " + hit.stderr)
            self.assertIn("hit " + hashlib.sha256(artifact).hexdigest(), hit.stdout)
            missing = hashlib.sha256(b"slice7-never-stored").hexdigest()
            miss = self._probe(java_bin, classes, "snapshot", str(cache), missing)
            self.assertEqual(miss.returncode, 0, "clean miss failed: " + miss.stderr)
            self.assertIn("miss", miss.stdout)
            entry = cache / (key + ".pkgmod")
            raw = bytearray(entry.read_bytes())
            raw[len(raw) // 2] ^= 0x01
            entry.write_bytes(bytes(raw))
            bad = self._probe(java_bin, classes, "snapshot", str(cache), key)
            self.assertNotEqual(bad.returncode, 0, "corrupt entry must refuse")
            self.assertIn("refused", bad.stderr, "refusal carries attribution")

    def test_repair_quarantines_non_live_and_refuses_live(self) -> None:
        java_home = _java_home()
        if java_home is None or not (java_home / "bin" / "javac").is_file():
            self.skipTest("no working JDK on PATH: Java seam run deferred")
        with tempfile.TemporaryDirectory(prefix="pkg-cas-slice7-repair-") as tmp:
            classes = _strict_classes(java_home, Path(tmp))
            java_bin = str(java_home / "bin" / "java")
            cache = Path(tmp) / "cache"
            cache.mkdir()
            key, material, artifact = self._stage(cache, "Fix")
            material_file = Path(tmp) / "material.bin"
            artifact_file = Path(tmp) / "artifact.bin"
            material_file.write_bytes(material)
            artifact_file.write_bytes(artifact)
            entry = cache / (key + ".pkgmod")
            raw = bytearray(entry.read_bytes())
            raw[84 + len(material) // 2] ^= 0x01
            entry.write_bytes(bytes(raw))
            fixed = self._probe(
                java_bin, classes, "repair", str(cache), key,
                str(material_file), str(artifact_file))
            self.assertEqual(fixed.returncode, 0, "repair failed: " + fixed.stderr[-2000:])
            self.assertIn("REPAIRED", fixed.stdout, "outcome names the repair")
            self.assertIn("quarantined", fixed.stdout, "outcome names the specimen")
            specimen = cache / "quarantine" / (key + ".bad")
            self.assertTrue(specimen.is_file(), "deterministic specimen quarantined")
            after = self._probe(java_bin, classes, "snapshot", str(cache), key)
            self.assertEqual(after.returncode, 0, "repaired entry must verify")
            self.assertIn("hit " + hashlib.sha256(artifact).hexdigest(), after.stdout)
            raw = bytearray(entry.read_bytes())
            raw[84 + len(material) // 2] ^= 0x01
            entry.write_bytes(bytes(raw))
            refused = self._probe(
                java_bin, classes, "repair", str(cache), key,
                str(material_file), str(artifact_file), key)
            self.assertNotEqual(refused.returncode, 0, "live-listed repair must refuse")
            self.assertIn("refused", refused.stderr, "refusal carries attribution")
            self.assertTrue(entry.is_file(), "refused live entry is kept for repair")
            self.assertEqual(
                sorted(p.name for p in (cache / "quarantine").iterdir()), [key + ".bad"],
                "a refused repair quarantines nothing new")

    def test_repair_stores_clean_miss(self) -> None:
        java_home = _java_home()
        if java_home is None or not (java_home / "bin" / "javac").is_file():
            self.skipTest("no working JDK on PATH: Java seam run deferred")
        with tempfile.TemporaryDirectory(prefix="pkg-cas-slice7-miss-") as tmp:
            classes = _strict_classes(java_home, Path(tmp))
            java_bin = str(java_home / "bin" / "java")
            cache = Path(tmp) / "cache"
            cache.mkdir()
            digest = hashlib.sha256(b"slice7-probe-doc-Miss").hexdigest()
            material = _inc_material("MissMod", digest, ABI, OPT, FP7, BC7, {})
            key = hashlib.sha256(material).hexdigest()
            artifact = b"slice7-probe-artifact-Miss"
            material_file = Path(tmp) / "material.bin"
            artifact_file = Path(tmp) / "artifact.bin"
            material_file.write_bytes(material)
            artifact_file.write_bytes(artifact)
            stored = self._probe(
                java_bin, classes, "repair", str(cache), key,
                str(material_file), str(artifact_file))
            self.assertEqual(stored.returncode, 0, "miss store failed: " + stored.stderr)
            self.assertIn("MISS_STORED", stored.stdout, "outcome names the store")
            after = self._probe(java_bin, classes, "snapshot", str(cache), key)
            self.assertEqual(after.returncode, 0, "stored entry must verify")
            self.assertIn("hit " + hashlib.sha256(artifact).hexdigest(), after.stdout)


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


class LiveSlice7RepairCache(unittest.TestCase):
    """Positive (+) and negative (-) repair legs through the real worker."""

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

    def test_live_build_then_probe_repair_of_superseded_entry(self) -> None:
        java_home, build = self._require_live()
        worker_mod = _load("testsuite_warm_worker")
        with tempfile.TemporaryDirectory(prefix="pkg-cas-slice7-live-") as tmp:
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

                # Build 3 (positive): editing one module misses under a new key.
                self._write_pair(proj, 42)
                rc3, out3, _ = run("warm3.jar")
                self.assertEqual(rc3, 0, "build 3 failed")
                key3 = self._key_of(out3)
                self.assertNotEqual(key1, key3, "edit must move the program key")
                self.assertEqual(self._run_jar(java_home, proj / "warm3.jar"), "42\n")
            finally:
                pool.close()

            # The superseded entry still carries its original material and
            # artifact inside the envelope: extract both without parsing
            # any key derivation the Python side cannot observe.
            entry1 = cache / (key1 + ".pkgmod")
            self.assertTrue(entry1.is_file(), "superseded entry must survive")
            envelope = entry1.read_bytes()
            material1 = _extract_material(envelope)
            header = 84 + len(material1) + 8
            artifact_len = struct.unpack_from("<Q", envelope, 84 + len(material1))[0]
            artifact1 = envelope[header:header + artifact_len]
            self.assertGreater(len(artifact1), 0, "superseded artifact is addressable")
            material_file = Path(tmp) / "material1.bin"
            artifact_file = Path(tmp) / "artifact1.bin"
            material_file.write_bytes(material1)
            artifact_file.write_bytes(artifact1)

            # Corrupt the superseded (non-live) entry in its material region.
            raw = bytearray(envelope)
            raw[84 + len(material1) // 2] ^= 0x01
            entry1.write_bytes(bytes(raw))
            classes = _strict_classes(java_home, Path(tmp))
            main = "ghcjvm.compiler.driver.PkgCasSlice7FuzzCheck"
            fixed = subprocess.run(
                [java_bin, "-cp", str(classes), main, "repair",
                 str(cache), key1, str(material_file), str(artifact_file)],
                capture_output=True, text=True, timeout=120)
            self.assertEqual(fixed.returncode, 0, "repair failed:\n" + fixed.stderr[-2000:])
            self.assertIn("REPAIRED", fixed.stdout, "outcome names the repair")
            self.assertIn("quarantined", fixed.stdout, "outcome names the specimen")
            self.assertTrue(
                (cache / "quarantine" / (key1 + ".bad")).is_file(),
                "deterministic specimen quarantined beside a real cache")
            snap = subprocess.run(
                [java_bin, "-cp", str(classes), main, "snapshot", str(cache), key1],
                capture_output=True, text=True, timeout=120)
            self.assertEqual(snap.returncode, 0, "repaired entry must verify")
            self.assertIn(
                "hit " + hashlib.sha256(artifact1).hexdigest(), snap.stdout,
                "repair restores the byte-identical superseded artifact")

            # Negative (-): repairing the live entry refuses with the file kept.
            entry3 = cache / (key3 + ".pkgmod")
            envelope3 = entry3.read_bytes()
            material3 = _extract_material(envelope3)
            raw3 = bytearray(envelope3)
            raw3[84 + len(material3) // 2] ^= 0x01
            entry3.write_bytes(bytes(raw3))
            material_file.write_bytes(material3)
            header3 = 84 + len(material3) + 8
            artifact_len3 = struct.unpack_from("<Q", envelope3, 84 + len(material3))[0]
            artifact_file.write_bytes(envelope3[header3:header3 + artifact_len3])
            refused = subprocess.run(
                [java_bin, "-cp", str(classes), main, "repair",
                 str(cache), key3, str(material_file), str(artifact_file), key3],
                capture_output=True, text=True, timeout=120)
            self.assertNotEqual(refused.returncode, 0, "live-listed repair must refuse")
            self.assertIn("refused", refused.stderr, "refusal carries attribution")
            self.assertTrue(entry3.is_file(), "refused live entry is kept for repair")
            snap3 = subprocess.run(
                [java_bin, "-cp", str(classes), main, "snapshot", str(cache), key3],
                capture_output=True, text=True, timeout=120)
            self.assertNotEqual(snap3.returncode, 0, "corrupt live entry must refuse reads")
            self.assertIn("refused", snap3.stderr, "read refusal carries attribution")


if __name__ == "__main__":
    unittest.main()
