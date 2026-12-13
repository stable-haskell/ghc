# SPDX-License-Identifier: Apache-2.0
"""An executable MSTG stream must preserve the synthetic IO entry point."""
import hashlib
import subprocess

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    BOOT, HELLO, InstalledCompilerFixture,
)


class ExecutableStreams(InstalledCompilerFixture):
    def invoke(self, *args, stream=b"", ok=True):
        result = subprocess.run([self.ghc, *args], input=stream, cwd=self.cwd,
                                env=self.child, capture_output=True, timeout=240)
        self.assertFalse(self.hits.exists(), "unexpected tool invocation")
        self.assertEqual(result.returncode == 0, ok, result.stderr[-1000:])
        if not ok:
            self.assertEqual(result.stdout, b"")
            self.assertNotIn(b"CallStack", result.stderr)
        return result.stdout

    def options(self):
        return ["--rts-abi=production", "--boot-jar", str(self.libexec / "boot.jar")]

    def test_regression_canonical_binary_reentry_matches_executable(self):
        (self.cwd / "Main.hs").write_text(HELLO)
        self.invoke("--target=jvm", *self.options(), "Main.hs", "-o", "direct.jar")
        source = self.invoke("--dump-bmstg", "-", *self.options(), "Main.hs")
        self.assertTrue(source.startswith(b"BMSTG\x03"))
        (self.cwd / "main.bmstg").write_bytes(source)
        for flags, data in ((["--from-bmstg", "-"], source), (["--from-bmstg=main.bmstg"], b"")):
            with self.subTest(flags=flags):
                resumed = self.invoke(*flags, *self.options(), "--to-target=jvm", stream=data)
                expected = (self.cwd / "direct.jar").read_bytes()
                self.assertEqual(hashlib.sha256(resumed).digest(), hashlib.sha256(expected).digest())
                path = self.cwd / "resumed.jar"
                path.write_bytes(resumed)
                self.assert_jar(path)

    def test_positive_text_to_binary_to_jar(self):
        (self.cwd / "Text.hs").write_text(HELLO)
        flags = ["--rts-abi=production", f"--boot-jar={BOOT}", "--entry", "main"]
        text = self.invoke("--dump-mstg", "-", *flags, "Text.hs")
        binary = self.invoke("--from-mstg", "-", "--dump-bmstg", "-", *flags, stream=text)
        self.assertTrue(binary.startswith(b"BMSTG\x03"))
        output = self.invoke("--from-bmstg", "-", *flags, "--to-target=jvm", stream=binary)
        path = self.cwd / "text.jar"
        path.write_bytes(output)
        self.assert_jar(path)

    def test_negative_malformed_and_invalid_combinations(self):
        (self.cwd / "Bad.hs").write_text(HELLO)
        binary = self.invoke("--dump-bmstg", "-", *self.options(), "Bad.hs")
        start = ["--from-bmstg", "-"]
        args = self.options()
        for other in (args + ["--boot-jar", BOOT], args + ["--entry", "noSuchName"],
                      ["--boot-jar", BOOT, "--rts-abi=bridge"], args[:-1],
                      args[:-1] + ["missing.jar"], args + ["--dump-mstg", "-"]):
            with self.subTest(flags=other):
                self.invoke(*start, "--to-target=jvm", *other, stream=binary, ok=False)
        self.invoke(*start, "--to-target=llvm", *args, stream=binary, ok=False)
        for bad in (b"", binary[:-1], b"XXXXX" + binary[5:], binary + b"extra"):
            with self.subTest(size=len(bad)):
                self.invoke(*start, "--to-target=jvm", *args, stream=bad, ok=False)
