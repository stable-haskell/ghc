#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 Phase C1 (w256): all five backend legs + LSP/DAP/MCP in one binary.

Hadrian-free Cabal/Makefile two-stage build (``cabal.project.stage1``,
``cabal.project.stage2``, ``mk/goal0037-stage12.mk``) of
``native-hs/unified-ghc`` with its linked-in leg packages
(``unified-ghc-backend`` for NCG/JVM/CLR/WasmGC descriptors,
``unified-ghc-targets`` for LLVM/NCG/Registry, ``unified-ghc-services``
for ``UnifiedLsp``, ``unified-ghc-mcp`` for ``UnifiedDapMcp``):
``--list-targets`` (and ``--list-backends``) renders every linked-in
leg in-process, ``--target LEG...`` (and ``--backend LEG...``)
negotiates one dispatch through the linked-in backend descriptor, and
every other argv keeps its Phase-A meaning via
``GHC.Driver.UnifiedCli.runUnified`` (``--daemon`` / ``serve`` /
``--lsp`` / ``--dap`` / ``--mcp`` served in-process, normal modes
forwarded). Zero Python in the built artifacts.

INV-QUAL-007 ``+`` / ``-`` / regression triad mapping (all legs live in
this module):

* regression: the exact pre-slice failure (no in-process backend
  surface: legs lived in unlinked packages, ``--target`` /
  ``--list-targets`` unknown to the binary) is repaired: stage files
  declare the five-package closure, ``unified-ghc.cabal`` links all
  four leg libraries, ``app/Main.hs`` classifies the C1 shapes, both
  stage binaries serve ``--list-targets`` with byte-exact plan bytes,
  ``--target jvm`` renders the single-leg dispatch, and repeated
  probes are byte-stable across CWDs.
* positive (+): strict ``-Wall -Werror`` compilation is proved by the
  green stage build plus a static 8-flag gate on the ``.cabal`` file;
  the exact ``--list-targets`` plan bytes (five dispatch rows,
  registry order, per-leg capabilities, service names, live linkage
  flags) are pinned; ``--target`` / ``--backend`` single, multi-leg,
  canonical-order, and alias spellings dispatch in-process; every
  Phase-A resident surface stays byte-identical; compile modes forward
  byte-identically to the real driver; the stage-2 bootstrap wiring is
  pinned; and every probe passes with ``python``/``python3`` shadowed
  by failing shims (zero-Python runtime).
* negative (-): a Hadrian gate refuses any non-``Hadrian-free``
  ``hadrian`` reference in the owned build files; the make entrypoint
  uses no Python; missing/unknown/duplicated/empty legs, mixed
  daemon-token operands, and ``--list-targets`` with operands all fail
  closed (nonzero exit, zero leaked plan bytes on stdout, diagnostic
  on stderr).
"""

from __future__ import annotations

import os
import re
import shutil
import stat
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
UNIFIED_DIR = ROOT / "native-hs" / "unified-ghc"
STAGE_FILES = [ROOT / "cabal.project.stage1", ROOT / "cabal.project.stage2"]
MK_FILE = ROOT / "mk" / "goal0037-stage12.mk"
CABAL_FILE = UNIFIED_DIR / "unified-ghc.cabal"
MAIN_SRC = UNIFIED_DIR / "app" / "Main.hs"
DAEMON_SRC = ROOT / "native-hs" / "ghcd" / "GHC" / "Driver" / "Daemon.hs"
BUILD_DIR = ROOT / ".build" / "goal0037"
STAGE1_BIN = BUILD_DIR / "stage1" / "unified-ghc"
STAGE2_BIN = BUILD_DIR / "stage2" / "unified-ghc"

OWNED_BUILD_FILES = STAGE_FILES + [MK_FILE, CABAL_FILE, MAIN_SRC]

LEG_PACKAGES = [
    "native-hs/unified-ghc",
    "native-hs/unified-ghc-backend",
    "native-hs/unified-ghc-targets",
    "native-hs/unified-ghc-services",
    "native-hs/unified-ghc-mcp",
]

LEG_LIBRARIES = [
    "unified-ghc-backend",
    "unified-ghc-targets",
    "unified-ghc-services",
    "unified-ghc-mcp",
]

STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

EXPECTED_LIST_TARGETS = (
    b"backends:\n"
    b"ncg  aarch64-apple-darwin  native\n"
    b"llvm  llvm-bitcode  bc\n"
    b"jvm  jvm-unknown-java25  jar\n"
    b"clr  clr-unknown-clr10  dll\n"
    b"wasmgc  wasm32-unknown-wasmgc  wasm\n"
    b"registry: ncg llvm jvm clr wasmgc\n"
    b"llvm-archs: aarch64 armv7 x86_64 wasm32\n"
    b"ncg-archs: aarch64 x86_64\n"
    b"clr-runtimes: net10.0\n"
    b"wasmgc-abis: wasi0.2\n"
    b"services: unified-ghc-dap unified-ghc-mcp\n"
    b"dap-capabilities: supportsEvaluateForHovers\n"
    b"mcp-tools: compile-status protocol-version\n"
    b"lsp-frame-limit: 67108864\n"
    b"legs-linked: 5\n"
    b"spawns-subprocess: no\n"
)

EXPECTED_TARGET_JVM = b"jvm  jvm-unknown-java25  jar\n"

MAKE_TIMEOUT = 900
PROBE_TIMEOUT = 30


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    home_ghcup = Path.home() / ".ghcup" / "bin" / "ghc"
    if home_ghcup.exists():
        return str(home_ghcup)
    found = shutil.which("ghc")
    if found is None:
        raise unittest.SkipTest("no GHC available on PATH")
    return found


def run_probe(binary: Path, args: list[str], input_bytes: bytes | None = None,
              timeout: int = PROBE_TIMEOUT, env: dict | None = None,
              cwd: Path | None = None) -> subprocess.CompletedProcess:
    run_env = dict(os.environ)
    if env is not None:
        run_env.update(env)
    return subprocess.run(
        [str(binary), *args],
        input=input_bytes,
        capture_output=True,
        timeout=timeout,
        env=run_env,
        cwd=str(cwd) if cwd is not None else str(ROOT),
    )


def frame(body: bytes) -> bytes:
    return b"Content-Length: %d\r\n\r\n%s" % (len(body), body)


def read_frames(data: bytes) -> list[bytes]:
    bodies: list[bytes] = []
    rest = data
    while rest:
        head, sep, tail = rest.partition(b"\r\n\r\n")
        if not sep:
            raise AssertionError(f"unframed trailing bytes: {rest!r}")
        length: int | None = None
        for line in head.split(b"\r\n"):
            name, colon, value = line.partition(b":")
            if colon and name.strip().lower() == b"content-length":
                length = int(value.strip())
        if length is None:
            raise AssertionError(f"frame without Content-Length: {head!r}")
        bodies.append(tail[:length])
        rest = tail[length:]
    return bodies


def frozen_ghcd_version() -> str:
    text = DAEMON_SRC.read_text(encoding="utf-8")
    match = re.search(r'ghcdVersion\s*=\s*"((?:[^"\\]|\\.)*)"', text)
    if match is None:
        raise AssertionError("frozen ghcdVersion contract not found")
    return match.group(1).replace('\\"', '"').replace("\\\\", "\\")


class UnifiedBuildSetup(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = ghc_binary()
        env = dict(os.environ)
        env["PINNED_GHC"] = ghc
        ghcup_bin = str(Path.home() / ".ghcup" / "bin")
        env["PATH"] = ghcup_bin + os.pathsep + env.get("PATH", "")
        if shutil.which("make") is None:
            raise unittest.SkipTest("no make available on PATH")
        proc = subprocess.run(
            ["make", "-f", str(MK_FILE), "stage1", "stage2"],
            capture_output=True,
            timeout=MAKE_TIMEOUT,
            env=env,
            cwd=str(ROOT),
        )
        if proc.returncode != 0:
            raise AssertionError(
                "make stage1 stage2 failed:\n"
                + proc.stdout.decode("utf-8", "replace")[-4000:]
                + "\n"
                + proc.stderr.decode("utf-8", "replace")[-4000:]
            )
        for binary in (STAGE1_BIN, STAGE2_BIN):
            if not (binary.exists() and os.access(binary, os.X_OK)):
                raise AssertionError(f"stage binary missing: {binary}")


class TestGoal0037Regression(UnifiedBuildSetup):
    """Regression: the pre-slice binary had no in-process backend surface."""

    def test_regression_stage_files_declare_five_package_closure(self) -> None:
        for project in STAGE_FILES:
            text = project.read_text(encoding="utf-8")
            for package in LEG_PACKAGES:
                self.assertIn(package, text, f"{project}: missing {package}")

    def test_regression_cabal_links_all_leg_libraries(self) -> None:
        text = CABAL_FILE.read_text(encoding="utf-8")
        for library in LEG_LIBRARIES:
            self.assertIn(library, text, f"cabal missing {library}")

    def test_regression_main_classifies_c1_shapes(self) -> None:
        text = MAIN_SRC.read_text(encoding="utf-8")
        for token in ('"--list-targets"', '"--list-backends"', '"--target"', '"--backend"'):
            self.assertIn(token, text, f"Main.hs missing {token}")
        for module in (
            "GHC.Driver.Backend.JVM",
            "GHC.Driver.Backend.CLR",
            "GHC.Driver.Backend.WasmGC",
            "GHC.Driver.Backend.LLVM",
            "GHC.Driver.Backend.NCG",
            "GHC.Driver.Backend.Registry",
            "GHC.Driver.UnifiedLsp",
            "GHC.Driver.UnifiedDapMcp",
        ):
            self.assertIn(module, text, f"Main.hs unlinked {module}")

    def test_regression_stage_binaries_serve_list_targets(self) -> None:
        for binary in (STAGE1_BIN, STAGE2_BIN):
            proc = run_probe(binary, ["--list-targets"])
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stdout, EXPECTED_LIST_TARGETS)
            self.assertEqual(proc.stderr, b"")

    def test_regression_target_jvm_single_dispatch(self) -> None:
        for binary in (STAGE1_BIN, STAGE2_BIN):
            proc = run_probe(binary, ["--target", "jvm"])
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stdout, EXPECTED_TARGET_JVM)

    def test_regression_list_targets_byte_stable_across_cwds(self) -> None:
        first = run_probe(STAGE2_BIN, ["--list-targets"], cwd=ROOT)
        second = run_probe(STAGE2_BIN, ["--list-targets"], cwd=UNIFIED_DIR)
        self.assertEqual(first.stdout, second.stdout)
        self.assertEqual(first.stdout, EXPECTED_LIST_TARGETS)


class TestGoal0037Positive(UnifiedBuildSetup):
    """Positive (+): exact plan bytes, dispatch shapes, intact residents."""

    def test_plus_cabal_carries_all_strict_flags(self) -> None:
        text = CABAL_FILE.read_text(encoding="utf-8")
        for flag in STRICT_FLAGS:
            self.assertIn(flag, text, f"strict flag missing: {flag}")

    def test_plus_list_backends_alias_matches(self) -> None:
        proc = run_probe(STAGE2_BIN, ["--list-backends"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, EXPECTED_LIST_TARGETS)

    def test_plus_backend_alias_matches_target(self) -> None:
        want = run_probe(STAGE2_BIN, ["--target", "llvm", "ncg"])
        got = run_probe(STAGE2_BIN, ["--backend", "llvm", "ncg"])
        self.assertEqual(want.returncode, 0, want.stderr)
        self.assertEqual(got.stdout, want.stdout)
        self.assertEqual(
            got.stdout,
            b"ncg  aarch64-apple-darwin  native\nllvm  llvm-bitcode  bc\n",
        )

    def test_plus_multi_leg_dispatch_is_canonical_order(self) -> None:
        forward = run_probe(STAGE2_BIN, ["--target", "ncg", "llvm"])
        reversed_args = run_probe(STAGE2_BIN, ["--target", "llvm", "ncg"])
        self.assertEqual(forward.returncode, 0, forward.stderr)
        self.assertEqual(reversed_args.returncode, 0, reversed_args.stderr)
        self.assertEqual(forward.stdout, reversed_args.stdout)
        self.assertEqual(
            forward.stdout,
            b"ncg  aarch64-apple-darwin  native\nllvm  llvm-bitcode  bc\n",
        )

    def test_plus_target_alias_spellings(self) -> None:
        cases = {
            "jvm25": b"jvm  jvm-unknown-java25  jar\n",
            "clr10": b"clr  clr-unknown-clr10  dll\n",
            "wasmgc": b"wasmgc  wasm32-unknown-wasmgc  wasm\n",
            "llvm-phaseB": b"llvm  llvm-bitcode  bc\n",
            "ncg": b"ncg  aarch64-apple-darwin  native\n",
        }
        for spelling, expected in cases.items():
            proc = run_probe(STAGE2_BIN, ["--target", spelling])
            self.assertEqual(proc.returncode, 0, f"{spelling}: {proc.stderr}")
            self.assertEqual(proc.stdout, expected, spelling)

    def test_plus_all_five_legs_dispatch(self) -> None:
        proc = run_probe(STAGE2_BIN, ["--target", "ncg", "llvm", "jvm", "clr", "wasmgc"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(
            proc.stdout,
            b"ncg  aarch64-apple-darwin  native\n"
            b"llvm  llvm-bitcode  bc\n"
            b"jvm  jvm-unknown-java25  jar\n"
            b"clr  clr-unknown-clr10  dll\n"
            b"wasmgc  wasm32-unknown-wasmgc  wasm\n",
        )

    def test_plus_resident_version_health_self_check_intact(self) -> None:
        expected = frozen_ghcd_version().encode("utf-8") + b"\n"
        proc = run_probe(STAGE2_BIN, ["--version"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, expected)
        self.assertEqual(proc.stderr, b"")
        proc = run_probe(STAGE2_BIN, ["--health"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, b"ghcd health: ok (lsp dap mcp)\n")
        proc = run_probe(STAGE2_BIN, ["--self-check"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertRegex(proc.stdout.decode("utf-8"), r"self-check: ok \(\d+ checks\)\n")

    def test_plus_daemon_and_serve_loops_intact(self) -> None:
        proc = run_probe(
            STAGE2_BIN, ["--daemon"],
            input_bytes=b"version\nhealth\nping\nbogus\nquit\n",
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        expected = frozen_ghcd_version().encode("utf-8") + b"\n"
        self.assertEqual(
            proc.stdout,
            expected + b"ghcd health: ok (lsp dap mcp)\n" + b"pong\n" + b"error: unknown command\n",
        )
        proc = run_probe(STAGE2_BIN, ["serve"], input_bytes=b"ping")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, b"pong\n")

    def test_plus_lsp_dap_mcp_sessions_intact(self) -> None:
        init = b'{"jsonrpc":"2.0","id":1,"method":"initialize"}'
        shut = b'{"jsonrpc":"2.0","id":2,"method":"shutdown"}'
        exitm = b'{"jsonrpc":"2.0","method":"exit"}'
        proc = run_probe(STAGE2_BIN, ["--lsp"], input_bytes=frame(init) + frame(shut) + frame(exitm))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 2)
        self.assertIn(b'"capabilities"', bodies[0])
        disc = b'{"jsonrpc":"2.0","id":9,"method":"disconnect"}'
        proc = run_probe(STAGE2_BIN, ["--dap"], input_bytes=frame(init) + frame(disc))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 2)
        self.assertIn(b'"supportsConfigurationDoneRequest"', bodies[0])
        lines = [
            b'{"jsonrpc":"2.0","id":1,"method":"initialize"}',
            b'{"jsonrpc":"2.0","id":2,"method":"tools/list"}',
            b'{"jsonrpc":"2.0","id":3,"method":"ping"}',
        ]
        proc = run_probe(STAGE2_BIN, ["--mcp"], input_bytes=b"\n".join(lines) + b"\n")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        replies = proc.stdout.split(b"\n")
        self.assertIn(b'"protocolVersion":"2025-06-18"', replies[0])
        self.assertIn(b'"tools":[]', replies[1])

    def test_plus_compile_passthrough_matches_real_driver(self) -> None:
        ghc = ghc_binary()
        env = {"UNIFIED_GHC_REAL_GHC": ghc}
        want = subprocess.run([ghc, "--numeric-version"], capture_output=True, timeout=PROBE_TIMEOUT)
        got = run_probe(STAGE2_BIN, ["--numeric-version"], env=env)
        self.assertEqual(got.returncode, 0, got.stderr)
        self.assertEqual(got.stdout, want.stdout)

    def test_plus_stage2_bootstrap_wiring(self) -> None:
        text = MK_FILE.read_text(encoding="utf-8")
        self.assertIn("--with-compiler=$(STAGE1_BIN)", text)
        self.assertIn("UNIFIED_GHC_REAL_GHC", text)
        self.assertIn("legs-linked: 5", text)
        self.assertIn("spawns-subprocess: no", text)
        for binary in (STAGE1_BIN, STAGE2_BIN):
            proc = run_probe(binary, ["--list-targets"])
            self.assertEqual(proc.returncode, 0)

    def test_plus_zero_python_at_runtime(self) -> None:
        import tempfile
        with tempfile.TemporaryDirectory() as shims:
            for name in ("python", "python3"):
                shim = Path(shims) / name
                shim.write_text("#!/bin/sh\necho 'shadowed python invoked' >&2\nexit 3\n", encoding="utf-8")
                shim.chmod(shim.stat().st_mode | stat.S_IEXEC | stat.S_IXGRP | stat.S_IXOTH)
            env = {"PATH": shims, "UNIFIED_GHC_REAL_GHC": ghc_binary()}
            for args in (["--version"], ["--self-check"], ["--list-targets"],
                         ["--target", "jvm"], ["--mcp"], ["--lsp"]):
                feed = None
                if args == ["--mcp"]:
                    feed = b'{"jsonrpc":"2.0","id":1,"method":"ping"}\n'
                elif args == ["--lsp"]:
                    feed = frame(b'{"jsonrpc":"2.0","id":1,"method":"initialize"}')
                proc = run_probe(STAGE2_BIN, args, input_bytes=feed, env=env)
                self.assertEqual(proc.returncode, 0, f"{args}: {proc.stderr}")
                self.assertNotEqual(proc.stdout, b"", str(args))

    def test_plus_binary_links_no_python(self) -> None:
        if shutil.which("strings") is None:
            self.skipTest("no strings tool available")
        for binary in (STAGE1_BIN, STAGE2_BIN):
            out = subprocess.run(
                ["strings", str(binary)], capture_output=True, timeout=PROBE_TIMEOUT
            ).stdout.lower()
            self.assertNotIn(b"python", out, f"{binary} references python")


class TestGoal0037Negative(UnifiedBuildSetup):
    """Negative (-): misuse and corrupt-input gates fail closed."""

    def test_minus_owned_build_files_are_hadrian_free(self) -> None:
        for path in OWNED_BUILD_FILES:
            text = path.read_text(encoding="utf-8")
            for match in re.finditer(r"hadrian", text, re.IGNORECASE):
                context = text[max(0, match.start() - 8):match.end() + 8]
                self.assertIn(
                    "hadrian-free",
                    context.lower(),
                    f"{path}: non-Hadrian-free hadrian reference: {context!r}",
                )

    def test_minus_make_entrypoint_uses_no_python(self) -> None:
        text = MK_FILE.read_text(encoding="utf-8")
        self.assertNotIn("python", text.lower())

    def assert_refused(self, args: list[str], input_bytes: bytes | None = None,
                       env: dict | None = None) -> subprocess.CompletedProcess:
        proc = run_probe(STAGE2_BIN, args, input_bytes=input_bytes, env=env)
        self.assertNotEqual(proc.returncode, 0, f"{args} unexpectedly passed")
        self.assertEqual(proc.stdout, b"", f"{args} leaked stdout bytes")
        self.assertNotEqual(proc.stderr, b"", f"{args} gave no diagnostic")
        return proc

    def test_minus_target_missing_operand(self) -> None:
        proc = self.assert_refused(["--target"])
        self.assertIn(b"--target", proc.stderr)
        proc = self.assert_refused(["--backend"])
        self.assertIn(b"--backend", proc.stderr)

    def test_minus_unknown_leg(self) -> None:
        for spelling in ("jvm99", "JVM", "x86", "llvm-phaseC"):
            proc = self.assert_refused(["--target", spelling])
            self.assertIn(b"unknown", proc.stderr)

    def test_minus_duplicate_legs(self) -> None:
        proc = self.assert_refused(["--target", "jvm", "jvm"])
        self.assertIn(b"duplicate", proc.stderr)
        proc = self.assert_refused(["--target", "jvm", "jvm25"])
        self.assertIn(b"duplicate", proc.stderr)

    def test_minus_empty_leg(self) -> None:
        proc = self.assert_refused(["--target", ""])
        self.assertIn(b"empty", proc.stderr)

    def test_minus_mixed_valid_and_daemon_token(self) -> None:
        proc = self.assert_refused(["--target", "jvm", "--lsp"])
        self.assertIn(b"unknown", proc.stderr)

    def test_minus_list_targets_with_operands_prints_no_plan(self) -> None:
        proc = run_probe(
            STAGE2_BIN, ["--list-targets", "extra"],
            env={"UNIFIED_GHC_REAL_GHC": ghc_binary()},
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertNotIn(b"backends:", proc.stdout)


if __name__ == "__main__":
    unittest.main()
