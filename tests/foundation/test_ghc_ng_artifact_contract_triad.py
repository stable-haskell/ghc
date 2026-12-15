# SPDX-License-Identifier: Apache-2.0
"""ADR 0034. Exercise actual target artifacts without measuring host products.

A four-byte class magic is not verification. Every ``hs/**`` class in a
real bound module or executable jar is checked through the existing
``Goal0037VerifyLibrary`` under ``java -Xverify:all``: that helper runs
``ghcjvm.rts.Loader.check`` on the exact bytes, then loads the class
through the JVM verifier from this exact archive. Package accounting
derives the expected package names from the pinned upstream ``all.T``
recipes and reports units the installed archive does not contain as
uncovered; upstream recipes, raw results and the overlay stay intact.
"""
import gzip
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import unittest
import zipfile

from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import production_boot_closure as closure
from testsuite_pixel_matrix import artifact_contracts
from unified_testsuite_argv import production_argv

CASE = Path(os.environ.get("GHC_SRC", "/nonexistent")) / "testsuite/tests/perf/size"
VERIFIER_SRC = ROOT / "tests/foundation/Goal0037VerifyLibrary.java"
MAGIC = bytes.fromhex("cafebabe")


def hs_inventory(jar):
    """unit -> {module: owner} for every paired hs/** class+link in jar.

    Fails closed (ValueError) on duplicate members, unpaired hs entries,
    malformed manifests (via production_boot_closure) or a class whose
    bytes do not even carry the class magic. Counting a unit here only
    accounts for its pairs; verification is verify_hs_jar's job.
    """
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        if len(names) != len(set(names)):
            raise ValueError("duplicate archive member")
        links = {n: archive.read(n) for n in names if n.endswith(".link.json")}
        closure.validate_link_manifests(links, str(jar))
        classes = {n[: -len(".class")] for n in names
                   if n.startswith("hs/") and n.endswith(".class")}
        owners = {n[: -len(".link.json")] for n in links if n.startswith("hs/")}
        if classes != owners:
            raise ValueError("unpaired hs entries: classes without link "
                             f"{sorted(classes - owners)[:3]}, links without "
                             f"class {sorted(owners - classes)[:3]}")
        by_unit = {}
        for name, raw in links.items():
            if not name.startswith("hs/"):
                continue
            owner = name[: -len(".link.json")]
            doc = json.loads(raw)
            segments = owner.split("/")
            unit = doc.get("unit") or segments[1]
            module = doc.get("module") or ".".join(segments[2:])
            body = archive.read(owner + ".class")
            if not body.startswith(MAGIC):
                raise ValueError("bad class header")
            by_unit.setdefault(unit, {})[module] = owner
        return by_unit


def unit_members(jar, unit):
    """Module -> paired byte count for one exact unit (inventory only)."""
    by_unit = hs_inventory(jar)
    if unit not in by_unit:
        raise ValueError("no target records for " + unit)
    with zipfile.ZipFile(jar) as archive:
        return {module: len(archive.read(owner + ".class"))
                + len(archive.read(owner + ".link.json"))
                for module, owner in by_unit[unit].items()}


def package_base(unit):
    """Strip a trailing -<version> (digit-led, digits/dots) from a unit id."""
    head, sep, tail = unit.rpartition("-")
    if sep and head and tail[:1].isdigit() and all(c.isdigit() or c == "." for c in tail):
        return head
    return unit


def expected_packages():
    """Package names requested by the pinned upstream size recipes."""
    text = (CASE / "all.T").read_text(encoding="utf-8")
    names = set(re.findall(r"collect_size_ghc_pkg\([^)]*,\s*'([^']+)'", text))
    names |= set(re.findall(r'collect_object_size\([^)]*,\s*"([^"]+)"', text))
    return names


def package_inventory(jar):
    """(covered, uncovered, by_base) against the pinned upstream recipes.

    by_base maps a covered package's base name to its units' module
    owners. Uncovered packages are reported, never counted as built.
    """
    by_base = {}
    for unit, modules in hs_inventory(jar).items():
        by_base.setdefault(package_base(unit), {})[unit] = modules
    expected = expected_packages()
    return set(by_base) & expected, expected - set(by_base), by_base


def build_verifier(jdk, rts_classes, dest):
    """Compile the existing Goal0037VerifyLibrary against the installed RTS."""
    if not VERIFIER_SRC.is_file():
        raise unittest.SkipTest(f"missing verifier source: {VERIFIER_SRC}")
    dest.mkdir(parents=True, exist_ok=True)
    res = subprocess.run([str(jdk / "javac"), "-cp", str(rts_classes),
                          "-d", str(dest), str(VERIFIER_SRC)],
                         capture_output=True, text=True, timeout=300)
    if res.returncode != 0:
        raise AssertionError(res.stdout[-1000:] + res.stderr[-1000:])
    return dest


def verify_hs_jar(jdk, rts_classes, verifier_classes, jar, dest, runner):
    """Loader.check + JVM -Xverify:all every hs/** pair in jar; return owners.

    The candidate archive handed to the verifier contains exactly the
    jar's hs/** pairs, so cross-unit references inside the jar resolve
    while executable-only entries (manifest, entry.json) stay out of the
    library checker's fail-closed inventory.
    """
    dest.mkdir(parents=True, exist_ok=True)
    filtered = dest / ("filtered-" + Path(jar).name)
    with zipfile.ZipFile(jar) as src, zipfile.ZipFile(filtered, "w") as out:
        kept = [n for n in src.namelist() if n.startswith("hs/")
                and (n.endswith(".class") or n.endswith(".link.json"))]
        if not kept:
            raise ValueError(f"no hs/** pairs in {jar}")
        for name in kept:
            out.writestr(name, src.read(name))
    cmd = [str(jdk / "java"), "-Xverify:all", "-Xmx512m",
           "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData",
           "-cp", f"{verifier_classes}:{rts_classes}",
           "Goal0037VerifyLibrary", str(filtered)]
    res = runner(cmd)
    text = res.stdout.decode("utf-8", "replace")
    fails = [ln for ln in text.splitlines() if ln.startswith("FAIL\t")]
    if res.returncode != 0 or fails:
        detail = fails[:3] or [res.stderr.decode("utf-8", "replace")[-500:]]
        raise ValueError(f"JVM verification refused {jar} (rc={res.returncode}): {detail}")
    return {ln.split("\t", 1)[1] for ln in text.splitlines() if ln.startswith("OK\t")}


@unittest.skipUnless(CASE.is_dir(), "set GHC_SRC to the pinned raw GHC 9.14.1 source")
class InstalledArtifacts(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        cls.rts_classes = cls.libexec / "rts-classes"
        cls.verifier_classes = build_verifier(cls.jdk, cls.rts_classes,
                                              cls.cwd / "verifier-classes")

    def verify(self, jar, tag):
        return verify_hs_jar(self.jdk, self.rts_classes, self.verifier_classes,
                             jar, self.cwd / f"verify-{tag}", self.run_program)

    def setUp(self):
        spec, _ = artifact_contracts(ROOT / "docs/testing/testsuite-catalog.json")
        self.assertEqual(hashlib.sha256((CASE / "all.T").read_bytes()).hexdigest(),
                         spec["source_sha256"])

    def test_regression_size_hello_obj_is_verified_as_a_module_jar(self):
        land = self.workdir("object")
        name = "size_hello_obj.hs"
        (land / name).write_bytes((CASE / name).read_bytes())
        argv = production_argv(["-c", name, "-o", "unit.jar"], self.libexec / "boot.jar")
        self.compile(self.ghc, argv, "unit.jar", land)
        owners = set(hs_inventory(land / "unit.jar")["main"].values())
        self.assertGreater(unit_members(land / "unit.jar", "main")["Main"], 0)
        verified = self.verify(land / "unit.jar", "object")
        self.assertTrue(owners <= verified, owners - verified)
        self.assertIn("hs/main/Main", verified)
        self.assert_cold(land)

    def test_positive_same_sources_verified_and_lossless_gzip(self):
        for stem, expected in (("size_hello_artifact", b'"Hello World!"\n'),
                               ("size_hello_unicode", b"1337\n")):
            with self.subTest(stem=stem):
                land = self.workdir(stem)
                src = stem + ".hs"
                (land / src).write_bytes((CASE / src).read_bytes())
                args = production_argv([src, "-o", "app.jar"], self.libexec / "boot.jar")
                self.compile(self.ghc, args, "app.jar", land)
                data = (land / "app.jar").read_bytes()
                restored = gzip.decompress(gzip.compress(data, mtime=0))
                self.assertEqual(restored, data)
                jar = land / "restored.jar"
                jar.write_bytes(restored)
                run = self.run_jar(jar)  # fixture runs java -Xverify:all -jar
                self.assertEqual((run.returncode, run.stdout, run.stderr), (0, expected, b""))
                owners = set(hs_inventory(jar)["main"].values())
                self.assertTrue(owners <= self.verify(jar, stem), owners)
                self.assert_cold(land)

    def test_positive_boot_package_inventory_verified_unbuilt_uncovered(self):
        boot = self.libexec / "boot.jar"
        covered, uncovered, by_base = package_inventory(boot)
        self.assertIn("ghc-internal", covered)
        self.assertTrue(covered, f"no upstream package built; uncovered={sorted(uncovered)}")
        self.assertTrue(covered.isdisjoint(uncovered))
        self.assertEqual(covered | uncovered, expected_packages())
        verified = self.verify(boot, "boot")
        accounted = set()
        for base in covered:
            for unit, modules in by_base[base].items():
                accounted.update(modules.values())
        self.assertTrue(accounted <= verified)
        ghc_internal = by_base["ghc-internal"]["ghc-internal"]
        self.assertEqual(len(ghc_internal), 208)
        self.assertIn("GHC.Internal.Prim.Panic", ghc_internal)
        self.assertIn("GHC.Internal.Base", ghc_internal)
        self.assertGreater(unit_members(boot, "ghc-internal")["GHC.Internal.Base"], 0)

    def test_negative_host_missing_magic_and_swapped_units_never_count(self):
        with self.assertRaisesRegex(ValueError, "no target records"):
            unit_members(self.libexec / "boot.jar", "no-such-package")
        land = self.workdir("wrong")
        with zipfile.ZipFile(land / "host.jar", "w") as archive:
            archive.writestr("libHSghc-internal.so", b"not target code")
        with self.assertRaises(ValueError):
            unit_members(land / "host.jar", "ghc-internal")
        with zipfile.ZipFile(self.libexec / "boot.jar") as boot:
            name = next(n for n in boot.namelist() if n.endswith(".link.json"))
            owner = name[: -len(".link.json")]
            link = boot.read(name)
            other = next(n for n in boot.namelist()
                         if n.endswith(".class") and n != owner + ".class")
            swapped_class, real_class = boot.read(other), boot.read(owner + ".class")
        with zipfile.ZipFile(land / "partial.jar", "w") as archive:
            archive.writestr(name, link)
        with self.assertRaisesRegex(ValueError, "unpaired hs entries"):
            unit_members(land / "partial.jar", "ghc-internal")
        # Regression: correct magic alone (the old contract) must not pass.
        magic_only = land / "magic-only.jar"
        with zipfile.ZipFile(magic_only, "w") as archive:
            archive.writestr(owner + ".class", MAGIC + b"\x00\x00\x00\x41")
            archive.writestr(name, link)
        self.assertTrue((MAGIC + b"\x00\x00\x00\x41").startswith(MAGIC))
        with self.assertRaises(ValueError):
            self.verify(magic_only, "magic-only")
        # Real bytes naming a different class must fail Loader.check.
        swapped = land / "swapped.jar"
        with zipfile.ZipFile(swapped, "w") as archive:
            archive.writestr(owner + ".class", swapped_class)
            archive.writestr(name, link)
        with self.assertRaises(ValueError):
            self.verify(swapped, "swapped")
        self.assertGreater(len(real_class), 8)


class SyntheticInventory(unittest.TestCase):
    """Inventory helpers without GHC_SRC/JDK: counting only, never verifying.

    Paired hs/** entries with a legacy ``{}`` link manifest inventory to
    their path-derived unit/module. Verification stays with the skipped
    installed-compiler class above; a magic header alone proves nothing.
    """

    def jar(self, entries):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        path = Path(tmp.name) / "synthetic.jar"
        with zipfile.ZipFile(path, "w") as archive:
            for name, body in entries:
                archive.writestr(name, body)
        return path

    def paired(self):
        return self.jar([("hs/main/Main.class", MAGIC + b"\x00" * 8),
                         ("hs/main/Main.link.json", b"{}")])

    def test_positive_paired_inventory_and_package_base(self):
        jar = self.paired()
        self.assertEqual(hs_inventory(jar), {"main": {"Main": "hs/main/Main"}})
        self.assertGreater(unit_members(jar, "main")["Main"], 0)
        for unit, base in (("base-4.22.0.0", "base"), ("ghc-internal-9.14", "ghc-internal"),
                           ("ghc-internal", "ghc-internal"), ("x-1a", "x-1a")):
            self.assertEqual(package_base(unit), base, unit)

    def test_negative_unpaired_duplicate_host_and_bad_magic_refused(self):
        unpaired = self.jar([("hs/main/Main.class", MAGIC + b"\x00" * 8)])
        with self.assertRaisesRegex(ValueError, "unpaired"):
            hs_inventory(unpaired)
        import warnings
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            dup = self.jar([("hs/main/Main.class", MAGIC), ("hs/main/Main.class", MAGIC),
                            ("hs/main/Main.link.json", b"{}")])
        with self.assertRaisesRegex(ValueError, "duplicate"):
            hs_inventory(dup)
        host = self.jar([("libHSbase.so", b"not target code")])
        with self.assertRaisesRegex(ValueError, "no target records"):
            unit_members(host, "base")
        bad = self.jar([("hs/main/Main.class", b"NOPE" + b"\x00" * 8),
                        ("hs/main/Main.link.json", b"{}")])
        with self.assertRaisesRegex(ValueError, "bad class header"):
            hs_inventory(bad)


class PinnedSizeSource(unittest.TestCase):
    @unittest.skipUnless(CASE.is_dir(), "requires pinned GHC testsuite")
    def test_reviewed_recipe_digest(self):
        spec, _ = artifact_contracts(ROOT / "docs/testing/testsuite-catalog.json")
        self.assertEqual(hashlib.sha256((CASE / "all.T").read_bytes()).hexdigest(),
                         spec["source_sha256"])
