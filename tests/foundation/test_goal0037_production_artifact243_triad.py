# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 artifact243 triad: magic-only class bytes are not verification.

Regression: a paired class truncated to the CAFEBABE magic plus a version
word passed the old four-byte check; Loader.check under -Xverify:all must
refuse it deterministically. Positive (+): one real bound boot module
(GHC.Internal.Prim.Panic from the installed boot.jar) verifies with its
exact owner, and the upstream package inventory names ghc-internal as
covered while unbuilt packages stay uncovered. Negative (-): real class
bytes filed under another module's owner, and an unpaired manifest, are
refused before any OK line is claimed.
"""
import unittest
import zipfile

from tests.foundation.test_ghc_ng_artifact_contract_triad import (
    CASE, MAGIC, build_verifier, expected_packages, hs_inventory, package_base,
    package_inventory, verify_hs_jar)
from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture)

PANIC_LINK = "hs/ghc-internal/GHC/Internal/Prim/Panic.link.json"
PANIC_OWNER = PANIC_LINK[: -len(".link.json")]
BASE_CLASS = "hs/ghc-internal/GHC/Internal/Base.class"


@unittest.skipUnless(CASE.is_dir(), "set GHC_SRC to the pinned raw GHC 9.14.1 source")
class Artifact243Triad(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        cls.rts_classes = cls.libexec / "rts-classes"
        cls.verifier_classes = build_verifier(cls.jdk, cls.rts_classes,
                                              cls.cwd / "verifier243-classes")

    def verify(self, jar, tag):
        return verify_hs_jar(self.jdk, self.rts_classes, self.verifier_classes,
                             jar, self.cwd / f"verify243-{tag}", self.run_program)

    def boot_pair(self):
        with zipfile.ZipFile(self.libexec / "boot.jar") as boot:
            return boot.read(PANIC_OWNER + ".class"), boot.read(PANIC_LINK), \
                boot.read(BASE_CLASS)

    def pair_jar(self, land, class_bytes, link_bytes):
        jar = land / "pair.jar"
        with zipfile.ZipFile(jar, "w") as archive:
            if class_bytes is not None:
                archive.writestr(PANIC_OWNER + ".class", class_bytes)
            if link_bytes is not None:
                archive.writestr(PANIC_LINK, link_bytes)
        return jar

    def test_regression_magic_only_class_is_refused(self):
        real_class, link, _ = self.boot_pair()
        self.assertTrue(real_class.startswith(MAGIC))
        land = self.workdir("magic243")
        jar = self.pair_jar(land, MAGIC + b"\x00\x00\x00\x41", link)
        with self.assertRaises(ValueError):
            self.verify(jar, "magic243")

    def test_positive_real_bound_module_and_package_inventory(self):
        real_class, link, _ = self.boot_pair()
        land = self.workdir("panic243")
        jar = self.pair_jar(land, real_class, link)
        self.assertEqual(self.verify(jar, "panic243"), {PANIC_OWNER})
        covered, uncovered, by_base = package_inventory(self.libexec / "boot.jar")
        self.assertIn("ghc-internal", covered)
        self.assertIn("GHC.Internal.Prim.Panic",
                      by_base["ghc-internal"]["ghc-internal"])
        self.assertTrue(covered.isdisjoint(uncovered)
                        and covered | uncovered == expected_packages())
        self.assertEqual(package_base("ghc-boot-th-9.14"), "ghc-boot-th")
        self.assertEqual(package_base("ghc-internal"), "ghc-internal")
        self.assertEqual(package_base("base-4.22.0.0"), "base")

    def test_negative_swapped_and_unpaired_refused(self):
        _, link, other_class = self.boot_pair()
        land = self.workdir("swapped243")
        swapped = self.pair_jar(land, other_class, link)
        with self.assertRaises(ValueError):
            self.verify(swapped, "swapped243")
        unpaired = self.pair_jar(land, None, link)
        with self.assertRaises(ValueError):
            hs_inventory(unpaired)
        with self.assertRaises(ValueError):
            self.verify(unpaired, "unpaired243")


if __name__ == "__main__":
    unittest.main()
