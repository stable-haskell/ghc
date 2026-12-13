# SPDX-License-Identifier: Apache-2.0
"""Exercise class-bound forwarding through a real installed executable and Linker."""
import hashlib
import json
import os
import zipfile

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)
from tests.foundation.test_goal0037_production_prune243_triad import payloads, prune

SOURCE = """module Main where
main :: IO ()
main = print (((flip div) 2 10) + twice)
twice :: Int
twice = 1
deadValue :: Int
deadValue = 98765
"""
BASE = "hs/ghc-internal/GHC/Internal/Base"
ENTRY = "META-INF/ghcjvm/entry.json"


class InstalledPrune247(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        # Share one cold compilation and the attested source across the triad.
        case = cls()
        land = case.workdir("flip")
        (land / "Main.hs").write_text(SOURCE, encoding="utf-8")
        case.compile(cls.ghc, ["--target=jvm", "-O0", "Main.hs", "-o", "in.jar"],
                     "in.jar", land)
        cls.src = land / "in.jar"
        cls.dst = land / "pruned.jar"
        cls.counts = prune.prune_program_jar(cls.src, cls.dst,
                                            validated_sha256=case.attest(cls.src))

    def validate(self, jar):
        cp = os.pathsep.join(map(str, (self.libexec / "rts-classes",
                                       self.libexec / "deps/bcprov-jdk18on-1.83.jar")))
        return self.run_program([str(self.jdk / "java"), "-Xverify:all", "-Xmx1g",
                                 "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData",
                                 "--enable-native-access=ALL-UNNAMED",
                                 f"-Djava.io.tmpdir={self.cwd}", "-cp", cp,
                                 "ghcjvm.rts.PrePruneValidate", "--jar", str(jar)])

    def attest(self, jar):
        result = self.validate(jar)
        self.assertEqual(result.returncode, 0, result.stderr[-1000:])
        receipt = json.loads(result.stdout)
        self.assertIs(receipt["validated"], True)
        self.assertEqual(receipt["sha256"], hashlib.sha256(jar.read_bytes()).hexdigest())
        return receipt["sha256"]

    def test_regression_installed_flip_pair_preserved_raw(self):
        with zipfile.ZipFile(self.src) as original, zipfile.ZipFile(self.dst) as pruned:
            for member in (BASE + ".class", BASE + ".link.json", ENTRY):
                self.assertEqual(pruned.read(member), original.read(member), member)
            raw = pruned.read(BASE + ".link.json")
            flip = [b for b in json.loads(raw)["bindings"] if b["id"]["name"] == "flip"]
            self.assertTrue(any(b.get("forwarded") is True for b in flip))
            self.assertEqual(payloads(pruned.read(BASE + ".class")),
                             [hashlib.sha256(raw).digest()])
            entry = json.loads(pruned.read(ENTRY))
            self.assertEqual((entry["declaring_module"], entry["entry"]["module"],
                              entry["entry"]["name"]), ("Main", ":Main", "main"))
            main = json.loads(pruned.read("hs/main/Main.link.json"))
            self.assertNotIn("deadValue", [b["id"]["name"] for b in main["bindings"]])
        self.assertLess(self.counts["kept_bindings"], self.counts["original_bindings"])

    def test_positive_installed_pruned_replays_linker_and_runs(self):
        self.attest(self.dst)
        result = self.run_jar(self.dst)
        self.assertEqual((result.returncode, result.stdout), (0, b"6\n"), result.stderr[-800:])

    def test_negative_semantically_identical_json_with_stale_proof(self):
        # Preserve every binding and all class bytes. Only the digest should change.
        bad = self.cwd / "tampered.jar"
        with zipfile.ZipFile(self.dst) as src, zipfile.ZipFile(bad, "w") as target:
            for item in src.infolist():
                raw = src.read(item)
                if item.filename == BASE + ".link.json":
                    raw += b" "
                target.writestr(item, raw)
        result = self.validate(bad)
        self.assertNotEqual(result.returncode, 0)
        self.assertIn(b"GhcForwarders payload mismatch", result.stderr)
