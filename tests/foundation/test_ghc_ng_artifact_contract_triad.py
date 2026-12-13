# SPDX-License-Identifier: Apache-2.0
"""ADR 0034. Exercise actual target artifacts without measuring host products."""
import gzip
import hashlib
import json
import os
from pathlib import Path
import sys
import unittest
import zipfile

from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import production_boot_closure as closure
from testsuite_pixel_matrix import artifact_contracts
from unified_testsuite_argv import production_argv

CASE = Path(os.environ.get("GHC_SRC", "/nonexistent")) / "testsuite/tests/perf/size"


def unit_members(jar, unit):
    """Only count paired class and manifest bytes belonging to this exact unit."""
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        if len(names) != len(set(names)):
            raise ValueError("duplicate archive member")
        links = {n: archive.read(n) for n in names if n.endswith(".link.json")}
        closure.validate_link_manifests(links, str(jar))
        members = {}
        for name, raw in links.items():
            doc = json.loads(raw)
            if doc.get("unit") != unit:
                continue
            owner = name.removesuffix(".link.json") + ".class"
            if owner not in names:
                raise ValueError("unpaired target class " + owner)
            body = archive.read(owner)
            if not body.startswith(bytes.fromhex("cafebabe")):
                raise ValueError("bad class header")
            members[doc["module"]] = len(body) + len(raw)
        if not members:
            raise ValueError("no target records for " + unit)
        return members


@unittest.skipUnless(CASE.is_dir(), "set GHC_SRC to the pinned raw GHC 9.14.1 source")
class InstalledArtifacts(InstalledCompilerFixture):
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
        self.assertGreater(unit_members(land / "unit.jar", "main")["Main"], 0)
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
                run = self.run_jar(jar)
                self.assertEqual((run.returncode, run.stdout, run.stderr), (0, expected, b""))
                self.assert_cold(land)

    def test_positive_boot_and_ghc_internal_package(self):
        members = unit_members(self.libexec / "boot.jar", "ghc-internal")
        self.assertEqual(len(members), 208)
        self.assertIn("GHC.Internal.Prim.Panic", members)
        self.assertGreater(members["GHC.Internal.Base"], 0)

    def test_negative_host_and_missing_units_never_count(self):
        with self.assertRaisesRegex(ValueError, "no target records"):
            unit_members(self.libexec / "boot.jar", "no-such-package")
        land = self.workdir("wrong")
        with zipfile.ZipFile(land / "host.jar", "w") as archive:
            archive.writestr("libHSghc-internal.so", b"not target code")
        with self.assertRaises(ValueError):
            unit_members(land / "host.jar", "ghc-internal")
        with zipfile.ZipFile(self.libexec / "boot.jar") as boot:
            name = next(n for n in boot.namelist() if n.endswith(".link.json"))
            with zipfile.ZipFile(land / "partial.jar", "w") as archive:
                archive.writestr(name, boot.read(name))
        with self.assertRaisesRegex(ValueError, "unpaired target class"):
            unit_members(land / "partial.jar", "ghc-internal")


class PinnedSizeSource(unittest.TestCase):
    @unittest.skipUnless(CASE.is_dir(), "requires pinned GHC testsuite")
    def test_reviewed_recipe_digest(self):
        spec, _ = artifact_contracts(ROOT / "docs/testing/testsuite-catalog.json")
        self.assertEqual(hashlib.sha256((CASE / "all.T").read_bytes()).hexdigest(),
                         spec["source_sha256"])
