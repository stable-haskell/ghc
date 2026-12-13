# SPDX-License-Identifier: Apache-2.0
"""The installed frontend resolves the companion of the pinned GHC."""
from tests.foundation.test_goal0037_production_installedcold78_triad import (
    HELLO, InstalledCompilerFixture,
)


class LiterateSources(InstalledCompilerFixture):
    def test_regression_bird_track(self):
        land = self.workdir("literate")
        (land / "Hello.hs").unlink()
        (land / "Hello.lhs").write_text(
            "Literate example.\n\n" + "".join("> " + line for line in HELLO.splitlines(True)))
        self.compile(self.ghc, ["--target=jvm", "Hello.lhs", "-o", "App.jar"], "App.jar", land)
        self.assert_jar(land / "App.jar")

    def test_positive_ordinary_source(self):
        land = self.workdir("ordinary")
        self.compile(self.ghc, ["--target=jvm", "Hello.hs", "-o", "App.jar"], "App.jar", land)
        self.assert_jar(land / "App.jar")

    def test_negative_custom_tool(self):
        land = self.workdir("refusal")
        tool = self.shims / "python"
        for flags in (["-pgmL", tool], ["-pgmL" + str(tool)]):
            with self.subTest(flags=flags):
                self.compile(self.ghc, ["--target=jvm", *flags, "Hello.hs", "-o", "Bad.jar"],
                             "Bad.jar", land, ok=False)
