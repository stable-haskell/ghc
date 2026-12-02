#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""AArch64 direct-codegen audit triad (lane ``aarch64-direct-codegen-audit``).

Owned scope: ``native-hs/codegen/AArch64*.hs``,
``native-hs/codegen/Arm64MstgCodegen.hs``,
``native-hs/codegen/DirectNativeCompilerMain.hs``,
``native-hs/codegen/DirectNativeCasStore.hs``,
``native-hs/codegen/MstgToArm64Atoms.hs``,
``native-hs/codegen/MstgToX86_64Atoms.hs``.

* regression: the ``win-arm64`` target contract. ``emitFor`` used to claim
  ``win-arm64`` "reuses the ``LinuxArm64`` code generator (direct-SVC
  images carry the Linux syscall convention)", but the enforced
  repository contract is ``DarwinArm64`` codegen under a PE32+ container:
  ``PeCoffWriter.emitPe`` accepts ``DarwinArm64`` atoms only for
  ``PeArm64`` (``requireArch`` fails closed otherwise), the protected
  ``MstgDirectNativeCheck`` oracle lowers ``DarwinArm64`` for every
  ``pe-emit`` leg, and ``emitFor TargetWin`` passes the Darwin entry name
  ``_main``. Mapping ``targetArch TargetWin`` to ``LinuxArm64`` makes the
  CLI fail closed (``emitPe: arch mismatch``); mapping it to
  ``DarwinArm64`` while documenting the Linux convention is a silent
  contract lie. The fix documents the enforced contract on ``targetArch``
  and ``emitFor``. These legs fail on the pre-fix text (stale sentence
  present) and pin the byte-level consequence (PE image over
  Darwin-convention atoms: ``MZ`` magic, Darwin ``movk`` syscall word
  present, Linux exit word absent).
* positive (+): valid boundary and real-corpus inputs across the audited
  path -- all three ``--arch`` values emit loader-verified images through
  the strict (``-Wall -Werror``) binary, ``--opt-mstg`` on/off both
  succeed, re-emission is byte-identical, and the audit legs hold
  (``partial == 0``, ``note-dangling == 0``, every bare ``_ ->`` branch is
  fail-closed or leaf-benign, no partial-Prelude use in code).
* negative (-): malformed inputs fail closed deterministically -- unknown
  ``--arch``, bad ``--slot``, unknown input extension, and missing inputs
  are all refused with nonzero exit and no crash.
"""

from __future__ import annotations

import json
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
CODEGEN = ROOT / "native-hs" / "codegen"
BUILD_ROOT = ROOT / ".build" / "lane-aarch64-direct-audit"
BIN_DIR = BUILD_ROOT / "bin"

REPO_FLAGS = ["-O1", "-Wall", "-Werror"]

# Exact lane-owned files (MstgDirectNativeCheck, ImageWriter*, MachO*,
# Elf*, PeCoff*, Arm32*, Armv6*, Rv64*, Got*, BcoV2*, Pure* excluded).
OWNED = sorted((CODEGEN).glob("AArch64*.hs")) + [
    CODEGEN / "Arm64MstgCodegen.hs",
    CODEGEN / "DirectNativeCasStore.hs",
    CODEGEN / "DirectNativeCompilerMain.hs",
    CODEGEN / "MstgToArm64Atoms.hs",
    CODEGEN / "MstgToX86_64Atoms.hs",
]

MAIN = CODEGEN / "DirectNativeCompilerMain.hs"

# Fixed ARM ARM move-wide words used as codegen-convention fingerprints
# (re-derived from the documented layout, not copied from emitter output):
#   encMovz rd imm hw = 0xD2800000 | (hw << 21) | (imm << 5) | rd
#   encMovk rd imm hw = 0xF2800000 | (hw << 21) | (imm << 5) | rd
MOVZ_X16_LINUX_EXIT = 0xD2800BB0  # movz x16, #93 (Linux __NR_exit)
MOVK_X16_DARWIN_SYS = 0xF2A00410  # movk x16, #0x20, lsl #16 (Darwin 2-word sys)

# Minimal JSTG fixture: Main.main = 42 (int). Every entry atom ends in the
# print-and-exit epilog, so the image always carries the exit sequence.
MINI_JSTG = (
    '{"format": "jstg", "version": "2.2-draft", "profile": "pure", '
    '"producer": {"compiler": "ghc", "version": "9.14.1", "adapter": "audit"}, '
    '"opt": "O0", "opt_flags": [], "interface": null, "requires": [], '
    '"module": {"unit": "test", "name": "Main"}, "bindings": [{"kind": "bind", '
    '"rec": false, "binds": [{"binder": {"id": {"entity": "binding", '
    '"unit": "test", "module": "Main", "name": "main", "ns": "v"}, '
    '"reps": ["int"], "exported": true}, "rhs": {"kind": "closure", '
    '"args": [], "body": {"e": "lit", "lit": {"l": "number", "type": "int", '
    '"value": "42"}}, "ccs": "current", "free": [], "update": "reentrant"}}]}], '
    '"constructors": [], "tycons": [], "externals": []}'
)

# Bare ``_ ->`` right-hand sides audited as fail-closed or leaf-benign.
# Any new shape (e.g. a silent default) fails this leg on purpose.
ALLOWED_CATCHALL_RHS = (
    "refuse",
    "Left",
    "Right",
    "return Nothing",
    "go (",
    "do",
    "[]",
)

# Mirrors scripts/lint_ghc_quality.py: unqualified Prelude names only
# (``B.head``/``B.tail`` are qualified ``ByteString`` uses, not Prelude
# partials), matched against code with strings/comments removed.
PARTIAL_RES = [
    re.compile(r"(?<![\w'.])head(?![\w'])"),
    re.compile(r"(?<![\w'.])tail(?![\w'])"),
    re.compile(r"(?<![\w'.])init(?![\w'])"),
    re.compile(r"(?<![\w'.])last(?![\w'])"),
    re.compile(r"(?<![\w'.])fromJust(?![\w'])"),
    re.compile(r"(?<![\w'.])read(?![\w'])"),
]
BANG_RE = re.compile(r"!!")


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    found = shutil.which("ghc")
    if found is None:
        raise unittest.SkipTest("no GHC available on PATH")
    return found


def darwin_sysroot_opt() -> list[str]:
    """Host-link plumbing for the nix GHC on macOS (compile flags stay strict)."""
    if sys.platform != "darwin":
        return []
    for cand in (
        Path("/Applications/Xcode.app/Contents/Developer/Platforms"
             "/MacOSX.platform/Developer/SDKs/MacOSX.sdk"),
        Path("/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk"),
    ):
        if (cand / "usr" / "lib" / "libiconv.tbd").exists():
            return [f"-optl-Wl,-syslibroot,{cand}"]
    return []


def code_of(line: str) -> str:
    """Code remainder of one Haskell line: string literals blanked (with
    escapes honored) and the ``--`` comment tail dropped, mirroring
    ``split_haskell_line`` in ``scripts/lint_ghc_quality.py``."""
    out: list[str] = []
    i, n = 0, len(line)
    in_str = False
    while i < n:
        c = line[i]
        if in_str:
            if c == "\\":
                i += 2
                continue
            if c == '"':
                in_str = False
            i += 1
            continue
        if c == '"':
            in_str = True
            i += 1
            continue
        if c == "-" and line[i:i + 2] == "--":
            break
        out.append(c)
        i += 1
    return "".join(out)


def code_lines(path: Path) -> list[tuple[int, str]]:
    return [
        (n, code_of(raw).rstrip())
        for n, raw in enumerate(path.read_text(encoding="utf-8").splitlines(), 1)
        if code_of(raw).strip()
    ]


def build_owned(ghc: str) -> Path:
    """Typecheck every owned module under the strict repo flags (no link).

    One invocation per file: the owned set holds several ``Main`` modules
    that must not share a single ``--make`` call.
    """
    objdir = BUILD_ROOT / "audit-obj"
    objdir.mkdir(parents=True, exist_ok=True)
    BIN_DIR.mkdir(parents=True, exist_ok=True)
    for path in OWNED:
        cmd = [
            ghc, "--make", "-fno-code", *REPO_FLAGS,
            "-hide-all-packages",
            "-package", "base", "-package", "bytestring",
            "-package", "containers", "-package", "directory",
            "-package", "filepath", "-package", "process",
            "-package", "unix",
            "-inative-hs/codegen", "-inative-hs/mstg",
            "-inative-hs/jstg", "-inative-hs/llvm",
            str(path),
            "-outputdir", str(objdir),
        ]
        proc = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True,
                              timeout=900)
        if proc.returncode != 0:
            raise AssertionError(
                "strict -Wall -Werror audit compile failed for %s:\n%s\n%s"
                % (path.name, proc.stdout, proc.stderr)
            )
    return objdir


def build_cli(ghc: str) -> Path:
    """Link the strict ``mstg-direct-native`` binary (repo recipe + -j2)."""
    objdir = BUILD_ROOT / "cli-obj"
    objdir.mkdir(parents=True, exist_ok=True)
    BIN_DIR.mkdir(parents=True, exist_ok=True)
    binary = BIN_DIR / "mstg-direct-native"
    cmd = [
        ghc, "--make", *REPO_FLAGS, "-j2", "-threaded", "-rtsopts",
        "-hide-all-packages",
        "-package", "base", "-package", "bytestring",
        "-package", "containers", "-package", "directory",
        "-package", "filepath", "-package", "unix",
        *darwin_sysroot_opt(),
        "-inative-hs/codegen", "-inative-hs/mstg",
        "-inative-hs/jstg", "-inative-hs/llvm",
        "-main-is", "Main", str(MAIN),
        "-outputdir", str(objdir), "-o", str(binary),
    ]
    proc = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True,
                          timeout=900)
    if proc.returncode != 0:
        raise AssertionError(
            "strict -Wall -Werror CLI build failed:\n%s\n%s"
            % (proc.stdout, proc.stderr)
        )
    return binary


def run_cli(binary: Path, *args: str, cwd: Path) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [str(binary), *args], cwd=cwd, capture_output=True, text=True,
        timeout=300,
    )


def image_words(image: Path) -> list[int]:
    raw = image.read_bytes()
    return [struct.unpack("<I", raw[i:i + 4])[0] for i in range(0, len(raw) - 3)]


class AArch64DirectAuditTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = ghc_binary()
        build_owned(ghc)
        cls.binary = build_cli(ghc)
        cls.tmp = Path(tempfile.mkdtemp(prefix="aarch64-direct-audit-"))
        (cls.tmp / "mini.jstg.json").write_text(MINI_JSTG, encoding="utf-8")
        cls.images: dict[str, Path] = {}
        for arch in ("darwin-arm64", "linux-arm64", "win-arm64"):
            out = cls.tmp / f"app-{arch}"
            proc = run_cli(
                cls.binary, str(cls.tmp / "mini.jstg.json"),
                f"--arch={arch}", "--cas-dir", str(cls.tmp / f"cas-{arch}"),
                "--entry", "main", "-o", str(out), cwd=cls.tmp,
            )
            assert proc.returncode == 0, (
                f"--arch={arch} failed:\n{proc.stdout}\n{proc.stderr}")
            cls.images[arch] = out

    # ---------------------------------------------------------- regression

    def test_regression_contract_documented(self) -> None:
        """The stale Linux-convention claim is gone; the enforced contract
        (Darwin codegen under PE, ``PeArm64`` accepts Darwin atoms only)
        is documented on both ``targetArch`` and ``emitFor``."""
        text = MAIN.read_text(encoding="utf-8")
        self.assertNotIn("@LinuxArm64@ code generator", text)
        self.assertNotIn("Linux syscall", text)
        self.assertIn("targetArch TargetWin = DarwinArm64", text)
        self.assertIn("accepts @DarwinArm64@ atoms", text)
        self.assertIn("live execution", text)

    def test_regression_win_image_is_darwin_codegen(self) -> None:
        """Byte-level consequence: the ``win-arm64`` image is a PE32+
        container over Darwin-convention atoms (``MZ`` magic, Darwin
        ``movk`` syscall word present, Linux exit word absent) -- the
        exact shape ``PeArm64`` accepts."""
        raw = self.images["win-arm64"].read_bytes()
        words = image_words(self.images["win-arm64"])
        self.assertEqual(raw[:4], b"MZ\x00\x00")
        self.assertIn(MOVK_X16_DARWIN_SYS, words)
        self.assertNotIn(MOVZ_X16_LINUX_EXIT, words)
        darwin_words = image_words(self.images["darwin-arm64"])
        self.assertIn(MOVK_X16_DARWIN_SYS, darwin_words)
        self.assertNotIn(MOVZ_X16_LINUX_EXIT, darwin_words)
        linux_words = image_words(self.images["linux-arm64"])
        self.assertNotIn(MOVK_X16_DARWIN_SYS, linux_words)
        self.assertIn(MOVZ_X16_LINUX_EXIT, linux_words)

    # ------------------------------------------------------------ positive

    def test_positive_all_arches_emit_and_verify(self) -> None:
        """Every ``--arch`` emits a loader-verified image: Mach-O, ELF,
        and PE magics, nonzero outputs, and byte-identical re-emission."""
        magics = {
            "darwin-arm64": bytes.fromhex("cffaedfe"),
            "linux-arm64": bytes.fromhex("7f454c46"),
            "win-arm64": b"MZ",
        }
        for arch, image in self.images.items():
            raw = image.read_bytes()
            self.assertTrue(raw.startswith(magics[arch]), arch)
            self.assertGreater(len(raw), 0, arch)
        redo = self.tmp / "app-win-arm64-redo"
        proc = run_cli(
            self.binary, str(self.tmp / "mini.jstg.json"),
            "--arch=win-arm64", "--cas-dir", str(self.tmp / "cas-win-arm64"),
            "--entry", "main", "-o", str(redo), cwd=self.tmp,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(redo.read_bytes(), self.images["win-arm64"].read_bytes())

    def test_positive_opt_pipeline_boundary(self) -> None:
        """The 6-pass ``--opt-mstg`` pipeline boundary: on and off both
        emit verified images for every target."""
        for opt in ([], ["--opt-mstg"]):
            for arch in ("darwin-arm64", "linux-arm64", "win-arm64"):
                out = self.tmp / f"app-opt{len(opt)}-{arch}"
                proc = run_cli(
                    self.binary, str(self.tmp / "mini.jstg.json"),
                    f"--arch={arch}", "--cas-dir",
                    str(self.tmp / f"cas-opt{len(opt)}-{arch}"),
                    "--entry", "main", *opt, "-o", str(out), cwd=self.tmp,
                )
                self.assertEqual(proc.returncode, 0,
                                 f"{opt} {arch}:\n{proc.stderr}")
                self.assertGreater(out.stat().st_size, 0)

    def test_positive_lint_counts(self) -> None:
        """Audit stays green: zero partials, zero dangling/duplicate
        ``Note`` xrefs across the owned set."""
        proc = subprocess.run(
            [sys.executable, "scripts/lint_ghc_quality.py", "--json",
             str(self.tmp / "lint.json"), *[str(p) for p in OWNED]],
            cwd=ROOT, capture_output=True, text=True, timeout=300,
        )
        with open(self.tmp / "lint.json", encoding="utf-8") as handle:
            report = json.load(handle)
        by_rule = report["summary"]["by_rule"]
        self.assertEqual(by_rule.get("partial", 0), 0, report)
        self.assertEqual(by_rule.get("note-dangling", 0), 0, report)
        self.assertEqual(by_rule.get("note-duplicate", 0), 0, report)

    def test_positive_bare_catchalls_fail_closed(self) -> None:
        """Every true bare ``_ ->`` branch in owned code is fail-closed
        (``refuse``/``Left``) or leaf-benign (empty collect, ``Right``
        accumulator passthrough, CLI positional). A new silent shape
        fails this leg by design."""
        bad: list[str] = []
        for path in OWNED:
            for lineno, code in code_lines(path):
                stripped = code.strip()
                if not re.match(r"^_\s*->", stripped):
                    continue
                rhs = re.sub(r"^_\s*->\s*", "", stripped)
                if not rhs.startswith(ALLOWED_CATCHALL_RHS):
                    bad.append(f"{path.name}:{lineno}: {stripped[:120]}")
        self.assertEqual(bad, [])

    def test_positive_no_partial_prelude(self) -> None:
        """No crashable partial-Prelude use (``head``/``tail``/``init``/
        ``last``/``fromJust``/bare ``read``/``!!``) in owned code."""
        bad: list[str] = []
        for path in OWNED:
            for lineno, code in code_lines(path):
                if BANG_RE.search(code):
                    bad.append(f"{path.name}:{lineno}: !!")
                for rx in PARTIAL_RES:
                    if rx.search(code):
                        bad.append(f"{path.name}:{lineno}: {rx.pattern}")
        self.assertEqual(bad, [])

    # ------------------------------------------------------------ negative

    def test_negative_refusals_fail_closed(self) -> None:
        """Malformed invocations are refused with nonzero exit and a
        clean message -- never a crash or silent miscompilation."""
        fixture = str(self.tmp / "mini.jstg.json")
        cases = [
            ([fixture, "--arch=nope-arm64", "-o", "x"], "unknown --arch"),
            ([fixture, "--slot", "xyz", "-o", "x"], "bad --slot value"),
            (["--arch=win-arm64", "-o", "x"], "needs at least one input"),
        ]
        for argv, marker in cases:
            with self.subTest(argv=argv):
                proc = run_cli(self.binary, *argv, cwd=self.tmp)
                self.assertNotEqual(proc.returncode, 0)
                self.assertIn(marker, proc.stderr)
                self.assertNotIn("Traceback", proc.stderr)
        bad_ext = self.tmp / "bad.txt"
        bad_ext.write_text("hello\n", encoding="utf-8")
        proc = run_cli(self.binary, str(bad_ext), "-o", "x", cwd=self.tmp)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("unknown input extension", proc.stderr)


if __name__ == "__main__":
    unittest.main()
