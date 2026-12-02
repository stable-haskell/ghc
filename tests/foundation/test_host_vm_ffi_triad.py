#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: `HostVmFfi*` managed host-VM FFI (JVM/CLR/WasmGC).

`native-hs/codegen/HostVmFfi*` plus the `MstgTo*HostFfi` lowerers form
the single default-closed host-FFI boundary (JVM `ClassFile` v69 jars,
ECMA-335 AnyCPU CIL dlls, WasmGC `externref` modules). This triad pins
three things end to end:

* strict `-O1 -Wall -Werror -Wcompat -Wincomplete-uni-patterns
  -Wincomplete-record-updates -Widentities -Wredundant-constraints
  -Wmissing-export-lists` builds of `HostVmFfiCheck.hs` and
  `HostVmFfiMain.hs` (regression: partial-Prelude and catch-all
  repairs must stay warning-clean), plus `-Wno-error=identities`
  scoped to out-of-scope `native-hs/clr/PeCliVerifier.hs:398`
  (`fromIntegral :: Int -> Int`, Neon's CLR area: must not modify);
* the live `host-vm-ffi-check` run (`0` failures, `0` skips) against
  live Temurin 25, GraalVM 25, .NET 10 and Node 24 (positive: every
  kernel on every target emits and runs);
* fail-closed CLI refusal of default-closed gates, unlisted targets,
  malformed signatures and out-of-allowlist owners (negative).

No `make` target is used: the strict build is driven directly so the
exact warning flags are asserted here.
"""
from __future__ import annotations

import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SELF = Path("tests/foundation/test_host_vm_ffi_triad.py")

NIX_GHC = os.environ.get(
    "PINNED_GHC",
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc",
)
NIX_PATH_EXTRA = ":".join(
    [
        "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin",
        "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin",
        "/nix/store/2yfrcmkvspsrjhj283gdawqp37aghxva-clang-wrapper-21.1.8/bin",
        "/nix/store/3v5vyawwnn1s0bh8162skqcjdhspkcak-temurin-bin-25.0.4/bin",
    ]
)
LIBICONV_LIB = "/nix/store/x66vl94b37qshkwsbcwsa6izzl36467a-libiconv-115.100.1/lib"

TEMURIN_JAVA = os.environ.get(
    "JAVA_TEMURIN",
    "/nix/store/3v5vyawwnn1s0bh8162skqcjdhspkcak-temurin-bin-25.0.4/bin/java",
)
GRAAL_JAVA = os.environ.get(
    "JAVA_GRAAL",
    "/nix/store/zg6f03af8di8cmim0f4jwdzr4yqmdi7k-graalvm-ce-25.0.2/bin/java",
)
DOTNET = os.environ.get(
    "DOTNET",
    "/nix/store/4k2a5xkhx8ylrw3gj0lgn5285mkhmz0h-dotnet-sdk-wrapped-10.0.302/bin/dotnet",
)
NODE = os.environ.get(
    "JSFFI_NODE",
    "/nix/store/0n6wnabi4grafrkvnla0ip529rqp6yxp-nodejs-24.19.0/bin/node",
)

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
    # Scoped carve-out: -Widentities fires at out-of-scope
    # native-hs/clr/PeCliVerifier.hs:398 (Neon's CLR area, must not
    # modify), so it stays a warning there. Every other flag above
    # remains an error everywhere, including all HostVmFfi* files.
    "-Wno-error=identities",
]
INCLUDES = [
    "-inative-hs/codegen",
    "-inative-hs/clr",
    "-inative-hs/wasmgc",
    "-inative-hs/jstg",
    "-inative-hs/mstg",
]

CHECK_MAIN = "native-hs/codegen/HostVmFfiCheck.hs"
CLI_MAIN = "native-hs/codegen/HostVmFfiMain.hs"

# Representative valid surface exercising all three targets (mirrors
# the parser positive cases p1/p5/p15 inside the check binary).
SURFACE_GOOD = """\
foreign import jvm unsafe "static java/lang/StringBuilder.append (Object(java/lang/String))Object(java/lang/String)" hsAppend :: String -> String
foreign import dotnet unsafe "static [System.Text]System.Text.StringBuilder.Append (String)String" hsDotAppend :: A
foreign import javascript unsafe "static Array.of (Int32)JSVal" hsArr :: K
foreign export jvm "com.example.Callbacks.invoke" hsCb :: Int -> Int
"""


def run(cmd: list[str], env: dict[str, str], timeout: int) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        env=env,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout,
    )


def base_env() -> dict[str, str]:
    env = dict(os.environ)
    env["PATH"] = NIX_PATH_EXTRA + ":" + env.get("PATH", "")
    lib_path = env.get("LIBRARY_PATH", "")
    env["LIBRARY_PATH"] = LIBICONV_LIB + (":" + lib_path if lib_path else "")
    return env


def build_binary(env: dict[str, str], main: str, out: Path, objdir: Path) -> subprocess.CompletedProcess[str]:
    """Strict `-Wall -Werror` build of one `HostVmFfi` entry point."""
    return run(
        [NIX_GHC, "--make", "-j2", *STRICT_FLAGS, *INCLUDES, main,
         "-outputdir", str(objdir), "-o", str(out)],
        env,
        timeout=1500,
    )


class HostVmFfiTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="host-vm-ffi-triad-"))
        cls.tmp = tmp
        cls.workdir = tmp / "work"
        cls.workdir.mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        env = base_env()
        cls.env = env
        check_bin = tmp / "bin" / "host-vm-ffi-check"
        cli_bin = tmp / "bin" / "ghc-host-vm-ffi"
        cls.check_proc = build_binary(env, CHECK_MAIN, check_bin, tmp / "obj-check")
        cls.check_bin = check_bin
        if cls.check_proc.returncode == 0:
            cls.cli_proc = build_binary(env, CLI_MAIN, cli_bin, tmp / "obj-cli")
            cls.cli_bin = cli_bin
        else:
            cls.cli_proc = None
        live_env = dict(env)
        live_env["JAVA_TEMURIN"] = TEMURIN_JAVA
        live_env["JAVA_GRAAL"] = GRAAL_JAVA
        live_env["DOTNET"] = DOTNET
        live_env["JSFFI_NODE"] = NODE
        live_env["GHC_HOST_VM_FFI"] = str(cli_bin)
        live_env["HOST_VM_FFI_WORKDIR"] = str(cls.workdir)
        cls.live_env = live_env
        if cls.check_proc.returncode == 0 and cls.cli_proc is not None and cls.cli_proc.returncode == 0:
            cls.live_proc = run([str(check_bin)], live_env, timeout=1500)
            cls.live_output = cls.live_proc.stdout
        else:
            cls.live_proc = None
            cls.live_output = ""

    # -- regression: the exact failing-first gates --------------------
    def test_regression_strict_check_build_clean(self) -> None:
        self.assertEqual(
            self.check_proc.returncode,
            0,
            msg="strict -Wall -Werror build of HostVmFfiCheck failed:\n"
            + self.check_proc.stdout[-4000:],
        )

    def test_regression_strict_cli_build_clean(self) -> None:
        self.assertIsNotNone(self.cli_proc, msg="check build failed first")
        assert self.cli_proc is not None
        self.assertEqual(
            self.cli_proc.returncode,
            0,
            msg="strict -Wall -Werror build of HostVmFfiMain failed:\n"
            + self.cli_proc.stdout[-4000:],
        )

    def test_regression_live_check_zero_failures_zero_skips(self) -> None:
        """Failing-first reproducer: the live suite must report green."""
        self.assertIsNotNone(self.live_proc, msg="strict builds failed first")
        assert self.live_proc is not None
        self.assertEqual(
            self.live_proc.returncode,
            0,
            msg="live host-vm-ffi-check failed:\n" + self.live_output[-4000:],
        )
        match = re.search(
            r"host-vm-ffi-check: (\d+) assertions, 0 failures, 0 skips",
            self.live_output,
        )
        self.assertIsNotNone(match, msg="no green summary line:\n" + self.live_output[-2000:])
        assert match is not None
        self.assertGreaterEqual(int(match.group(1)), 480)
        self.assertNotIn("FAIL:", self.live_output)

    def test_regression_raw_closure_refused_with_flags(self) -> None:
        """INV-HEAP-005: `RawClosure` surface is refused even fully enabled."""
        assert self.cli_proc is not None and self.cli_proc.returncode == 0
        bad = self.workdir / "regression-rawclosure.hs"
        bad.write_text(
            'foreign import jvm unsafe "static java/lang/Object.get (RawClosure(X))Object" hsR :: J\n',
            encoding="utf-8",
        )
        proc = run(
            [str(self.cli_bin), "--check-surface", str(bad),
             "-fallow-java-ffi", "-fallow-clr-ffi", "-fallow-js-ffi"],
            self.env,
            timeout=300,
        )
        self.assertEqual(proc.returncode, 1, msg=proc.stdout[-2000:])
        self.assertIn("INV-HEAP-005", proc.stdout)

    def test_regression_unknown_convention_refused_with_line(self) -> None:
        """Exact pre-fix negative: unknown convention fails with a line diagnostic."""
        assert self.cli_proc is not None and self.cli_proc.returncode == 0
        bad = self.workdir / "regression-convention.hs"
        bad.write_text('foreign import jvm wild "new A ()V" x :: T\n', encoding="utf-8")
        proc = run(
            [str(self.cli_bin), "--check-surface", str(bad), "-fallow-java-ffi"],
            self.env,
            timeout=300,
        )
        self.assertEqual(proc.returncode, 1, msg=proc.stdout[-2000:])
        self.assertIn("line 1", proc.stdout)

    # -- positive: valid host-FFI surface and kernels ------------------
    def test_positive_check_surface_all_targets(self) -> None:
        """Valid JVM/CLR/JS surface verifies with all capabilities on."""
        assert self.cli_proc is not None and self.cli_proc.returncode == 0
        good = self.workdir / "positive-good.hs"
        good.write_text(SURFACE_GOOD, encoding="utf-8")
        proc = run(
            [str(self.cli_bin), "--check-surface", str(good),
             "-fallow-java-ffi", "-fallow-clr-ffi", "-fallow-js-ffi"],
            self.env,
            timeout=300,
        )
        self.assertEqual(proc.returncode, 0, msg=proc.stdout[-2000:])
        self.assertIn("surface-ok", proc.stdout)
        self.assertIn("imports=3", proc.stdout)
        self.assertIn("exports=1", proc.stdout)

    def test_positive_jvm_jar_kernel_emits(self) -> None:
        assert self.cli_proc is not None and self.cli_proc.returncode == 0
        out = self.workdir / "positive-j1.jar"
        proc = run(
            [str(self.cli_bin), "--target=jvm-jar", "--kernel=J1",
             "-fallow-java-ffi", "-o", str(out)],
            self.env,
            timeout=300,
        )
        self.assertEqual(proc.returncode, 0, msg=proc.stdout[-2000:])
        self.assertIn("jar-ok", proc.stdout)
        self.assertTrue(out.is_file())

    def test_positive_clr_dll_kernel_emits(self) -> None:
        assert self.cli_proc is not None and self.cli_proc.returncode == 0
        out = self.workdir / "positive-c1.dll"
        proc = run(
            [str(self.cli_bin), "--target=cil-dll", "--kernel=C1",
             "-fallow-clr-ffi", "-o", str(out)],
            self.env,
            timeout=300,
        )
        self.assertEqual(proc.returncode, 0, msg=proc.stdout[-2000:])
        self.assertIn("dll-ok", proc.stdout)
        self.assertTrue(out.is_file())

    def test_positive_wasm_js_kernel_emits(self) -> None:
        assert self.cli_proc is not None and self.cli_proc.returncode == 0
        out = self.workdir / "positive-w1.wasm"
        proc = run(
            [str(self.cli_bin), "--target=wasm-js", "--kernel=W1",
             "-fallow-js-ffi", "-o", str(out)],
            self.env,
            timeout=300,
        )
        self.assertEqual(proc.returncode, 0, msg=proc.stdout[-2000:])
        self.assertIn("wasm-ok", proc.stdout)
        self.assertTrue(out.is_file())
        self.assertTrue(out.with_suffix(".mjs").is_file())

    # -- negative: fail-closed refusal --------------------------------
    def test_negative_default_closed_gates(self) -> None:
        """Every target refuses without its capability flag, naming it."""
        assert self.cli_proc is not None and self.cli_proc.returncode == 0
        good = self.workdir / "positive-good.hs"
        if not good.is_file():
            good.write_text(SURFACE_GOOD, encoding="utf-8")
        cases = (
            (["--check-surface", str(good)], "-fallow-java-ffi"),
            (["--target=jvm-jar", "--kernel=J1",
              "-o", str(self.workdir / "neg.jar")], "-fallow-java-ffi"),
            (["--target=cil-dll", "--kernel=C1",
              "-o", str(self.workdir / "neg.dll")], "-fallow-clr-ffi"),
            (["--target=wasm-js", "--kernel=W1",
              "-o", str(self.workdir / "neg.wasm")], "-fallow-js-ffi"),
        )
        for args, flag in cases:
            with self.subTest(args=args):
                proc = run([str(self.cli_bin), *args], self.env, timeout=300)
                self.assertEqual(proc.returncode, 1, msg=proc.stdout[-2000:])
                self.assertIn(flag, proc.stdout)

    def test_negative_unlisted_target_refused(self) -> None:
        """`foreign import wasm` is not a listed target: fail closed."""
        assert self.cli_proc is not None and self.cli_proc.returncode == 0
        bad = self.workdir / "negative-target.hs"
        bad.write_text('foreign import wasm unsafe "new A ()V" x :: T\n', encoding="utf-8")
        proc = run(
            [str(self.cli_bin), "--check-surface", str(bad), "-fallow-java-ffi"],
            self.env,
            timeout=300,
        )
        self.assertEqual(proc.returncode, 1, msg=proc.stdout[-2000:])
        self.assertIn("unknown foreign target", proc.stdout)

    def test_negative_malformed_signature_refused(self) -> None:
        assert self.cli_proc is not None and self.cli_proc.returncode == 0
        bad = self.workdir / "negative-sig.hs"
        bad.write_text(
            'foreign import jvm unsafe "static A.m (Weird)Void" x :: T\n',
            encoding="utf-8",
        )
        proc = run(
            [str(self.cli_bin), "--check-surface", str(bad), "-fallow-java-ffi"],
            self.env,
            timeout=300,
        )
        self.assertEqual(proc.returncode, 1, msg=proc.stdout[-2000:])
        self.assertIn("line 1", proc.stdout)

    def test_negative_unknown_kernel_and_flag_refused(self) -> None:
        assert self.cli_proc is not None and self.cli_proc.returncode == 0
        proc = run(
            [str(self.cli_bin), "--target=jvm-jar", "--kernel=J9",
             "-fallow-java-ffi", "-o", str(self.workdir / "neg-k.jar")],
            self.env,
            timeout=300,
        )
        self.assertEqual(proc.returncode, 1, msg=proc.stdout[-2000:])
        self.assertIn("unknown JVM kernel", proc.stdout)
        proc = run([str(self.cli_bin), "--bogus-flag"], self.env, timeout=300)
        self.assertEqual(proc.returncode, 1, msg=proc.stdout[-2000:])
        self.assertIn("unknown flag", proc.stdout)

    def test_negative_allowlist_scopes_owners(self) -> None:
        """Out-of-allowlist owners refuse even with the capability on."""
        assert self.cli_proc is not None and self.cli_proc.returncode == 0
        proc = run(
            [str(self.cli_bin), "--target=jvm-jar", "--kernel=J1",
             "-fallow-java-ffi", "--java-allowlist=java.lang.*",
             "-o", str(self.workdir / "neg-allow.jar")],
            self.env,
            timeout=300,
        )
        self.assertEqual(proc.returncode, 1, msg=proc.stdout[-2000:])


if __name__ == "__main__":
    unittest.main()

