# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Exercise actual downsweep, unit-qualified graph matching and publication."""
from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)


class SingleUnitGraph(InstalledCompilerFixture):
    def build_unit(self, name, unit, *, header=True, ok=True):
        land = self.workdir(name)
        inc = land / "include"
        inc.mkdir()
        if header:
            (inc / "header.h").write_text("#define VALUE 23\n")
        (land / "Down.hs").write_text(
            '{-# LANGUAGE CPP #-}\nmodule Down where\n#include "header.h"\nx = VALUE\n')
        (land / "Top.hs").write_text("module Top where\nimport Down\ny = x\n")
        args = ["--make", "-c", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar"),
                "--ghc-jvm-mhu-unit-begin", "-i", "-i.", "Top",
                "-this-unit-id", unit, "-Iinclude", "--ghc-jvm-mhu-unit-end"]
        return self.compile(self.ghc, args, unit + "-Top.jar", land, ok=ok)

    def test_regression_multiple_home_units_cpp(self):
        self.build_unit("singleCpp", "cpp")

    def test_positive_qualified_publication(self):
        self.build_unit("qualifiedCpp", "my-lib-1")

    def test_negative_missing_downsweep_header(self):
        result = self.build_unit("missingCpp", "cpp", header=False, ok=False)
        self.assertIn(b"header.h", result.stderr)
