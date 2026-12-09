# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Phase-C2 native GHC-compatible CLI flags
and response-file parser (Goal 0037, ``GHC.Driver.UnifiedFlags``).

The slice implements the closed Phase-C2 flag surface (``--make``,
``--show-iface``, ``--info``, ``--print-libdir``,
``--supported-extensions``, ``--numeric-version``, ``-B``, ``-o``,
``-outputdir``, ``-odir``, ``-hidir``, ``-O`` levels and ``@file``
response files with a hard nesting bound plus cycle refusal) in
``native-hs/unified-ghc-flags/``, built Hadrian-free via ``cabal
build`` (``-Wall -Werror`` on every new ``.hs`` file).

Regression: the exact ``ghc-9.14.1`` diagnostic shapes transcribed from
live probes of the real compiler (unrecognised flag, missing argument
for a flag, malformed integer argument) are reproduced byte-for-byte
by the driver (modulo the program-name prefix, checked differentially
against live ``ghc`` where the oracle is suggestion-free), ``-O3``
clamps to ``O2`` exactly as the real compiler accepts it, and the
self-include response-file cycle that real GHC mishandles now fails
closed with a cycle diagnostic instead of looping or panicking.

Positive (+): the full flag surface parses in one argv (separate and
attached path forms, ``--show-iface=``, last-occurrence wins, bare
``--``/``-`` skipped), ``-O``/``-O0``/``-O1``/``-O2`` select levels,
basic and nested ``@file`` splicing works with both quote flavours,
the stable ``key=value`` summary renders, and ``cabal build
--offline`` stays green.

Negative (-): unknown long/short flags, every missing-argument form,
malformed ``-O`` suffixes, a missing response file, a two-file include
cycle, and a chain deeper than ``maxResponseDepth`` all fail closed
with the exact ``<prog>: <detail>`` plus usage-hint shape and exit 1;
no Hadrian/build-description residue may appear in the owned sources.
"""

from __future__ import annotations

import glob
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PKG = ROOT / "native-hs" / "unified-ghc-flags"
SRC = PKG / "src"
LIB = SRC / "GHC" / "Driver" / "UnifiedFlags.hs"
CHECK_MAIN = SRC / "UnifiedFlagsCheck.hs"
CABAL = PKG / "unified-ghc-flags.cabal"
BUILD_ROOT = ROOT / ".build" / "unified-ghc-flags-w256"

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
]

# Exact goldens transcribed from live ghc-9.14.1 probes (see module
# docstring); "{prog}" is the "<prog>:" prefix of whichever binary
# emitted the diagnostic.
GOLDEN_UNRECOGNISED = (
    "{prog}: unrecognised flag: --nonexistent-flag-xyz\n"
    "\n"
    "Usage: For basic information, try the `--help' option."
)
GOLDEN_MISSING = (
    "{prog}: on the commandline: missing argument for flag: -odir\n"
    "Usage: For basic information, try the `--help' option."
)
GOLDEN_MALFORMED = (
    "{prog}: on the commandline: malformed integer argument in -On\n"
    "Usage: For basic information, try the `--help' option."
)

FULL_SUMMARY = """\
make=yes
show-iface=A.hi
info=yes
print-libdir=yes
supported-extensions=yes
numeric-version=yes
basedir=/libdir
output=out2
outputdir=od
odir=obj2
hidir=hi2
opt=O2
source=Main.hs
source=Aux.hs
"""

FULL_ARGV = [
    "--make",
    "--show-iface", "A.hi",
    "--info",
    "--print-libdir",
    "--supported-extensions",
    "--numeric-version",
    "-B", "/libdir",
    "-oout1", "-o", "out2",
    "-outputdir", "od",
    "-odirobj", "-odir", "obj2",
    "-hidirhi", "-hidir", "hi2",
    "-O0", "-O2",
    "--", "Main.hs", "Aux.hs",
]


def _probe_version(binary: str, marker: str) -> tuple[int, ...] | None:
    """Probe ``binary --version``: version tuple when it names the tool.

    Returns ``None`` when the candidate is unusable, which rejects the
    ``dummy-ghc``/``ghc-shell-for-packages`` wrappers that print a
    plausible ``--version`` line but cannot compile.
    """
    if "dummy" in binary or "shell-for-packages" in binary:
        return None
    try:
        proc = subprocess.run(
            [binary, "--version"], capture_output=True, text=True, timeout=60
        )
    except (OSError, subprocess.SubprocessError):
        return None
    output = proc.stdout + proc.stderr
    if proc.returncode != 0 or marker not in output:
        return None
    match = re.search(r"version (\d+(?:\.\d+)+)", output)
    if match is None:
        return ()
    try:
        return tuple(int(part) for part in match.group(1).split("."))
    except ValueError:
        return ()


def tool_binary(
    names: list[str], envs: list[str], store_pat: str, marker: str
) -> str | None:
    """Resolve a helper binary without ever invoking Nix.

    Order: explicit environment override, ``PATH``, then every
    ``/nix/store`` match (bounded single-directory glob, offline, no
    evaluation). Every candidate passes a ``--version`` probe and the
    newest passing version wins, so ``dummy-ghc`` wrappers are never
    selected. ``nix develop`` is never spawned from here: ``javac`` is
    present at ``/usr/bin/javac``, so per the lane rules a nested Nix
    evaluation must not be started from inside this test.
    """
    candidates: list[str] = []
    for env in envs:
        override = os.environ.get(env, "").strip()
        if override and Path(override).is_file():
            candidates.append(override)
    for name in names:
        found = shutil.which(name)
        if found is not None:
            candidates.append(found)
    candidates.extend(sorted(glob.glob(store_pat)))
    best: str | None = None
    best_version: tuple[int, ...] = ()
    best_seen = False
    for candidate in candidates:
        if not (os.path.isfile(candidate) and os.access(candidate, os.X_OK)):
            continue
        version = _probe_version(candidate, marker)
        if version is None:
            continue
        if not best_seen or version > best_version:
            best = candidate
            best_version = version
            best_seen = True
    return best


def ghc_binary() -> str:
    found = tool_binary(
        ["ghc"],
        ["PINNED_GHC"],
        "/nix/store/*ghc-9*/bin/ghc",
        "Glorious Glasgow Haskell",
    )
    if found is None:
        raise unittest.SkipTest("no GHC available (PATH/PINNED_GHC//nix/store)")
    return found


def cabal_binary() -> str:
    found = tool_binary(
        ["cabal"],
        ["CABAL"],
        "/nix/store/*cabal-install*/bin/cabal",
        "cabal-install version",
    )
    if found is None:
        raise unittest.SkipTest("no cabal available (PATH/CABAL//nix/store)")
    return found


def build_check(binary: Path) -> None:
    objdir = BUILD_ROOT / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    binary.parent.mkdir(parents=True, exist_ok=True)
    cmd = [
        ghc_binary(),
        "--make",
        *STRICT_FLAGS,
        "-isrc",
        str(CHECK_MAIN),
        "-outputdir",
        str(objdir),
        "-o",
        str(binary),
    ]
    proc = subprocess.run(cmd, cwd=PKG, capture_output=True, text=True, timeout=300)
    if proc.returncode != 0:
        raise AssertionError(
            "strict -Wall -Werror build failed:\n%s\n%s" % (proc.stdout, proc.stderr)
        )


def check_binary() -> Path:
    binary = BUILD_ROOT / "bin" / "unified-flags-check"
    if not binary.is_file():
        build_check(binary)
    return binary


def run_driver(args: list[str], cwd: Path | None = None) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [str(check_binary()), *args],
        cwd=cwd if cwd is not None else ROOT,
        capture_output=True,
        text=True,
        timeout=120,
    )


def live_ghc(args: list[str]) -> subprocess.CompletedProcess[str] | None:
    """Run the real GHC oracle; None when it is unavailable."""
    try:
        ghc = ghc_binary()
    except unittest.SkipTest:
        return None
    return subprocess.run([ghc, *args], capture_output=True, text=True, timeout=120)


def normalise_prog(line: str) -> str:
    """Replace a "<prog>:" diagnostic prefix with "{prog}:"."""
    head, sep, _ = line.partition(":")
    if sep and head and " " not in head.strip():
        return "{prog}:" + line[len(head) + 1 :]
    return line


class StaticSurfaceTest(unittest.TestCase):
    """Everywhere legs: the owned tree carries the required surface."""

    def test_owned_files_exist(self) -> None:
        for path in (LIB, CHECK_MAIN, CABAL):
            self.assertTrue(path.is_file(), "missing owned file: %s" % path)

    def test_strict_flags_declared(self) -> None:
        text = CABAL.read_text(encoding="utf-8")
        for flag in ("-Wall", "-Werror"):
            self.assertIn(flag, text, "cabal file must declare %s" % flag)

    def test_no_hadrian_residue(self) -> None:
        # The owned sources must carry no Hadrian tool coupling: the
        # only permitted "hadrian" lines are the Hadrian-free refusal
        # guards themselves ("no Hadrian", "Hadrian-free", ...). Any
        # build-rule reference (hadrian/ paths, Shake modules) fails.
        for path in (LIB, CHECK_MAIN, CABAL):
            text = path.read_text(encoding="utf-8")
            lowered = text.lower()
            for token in ("hadrian/", "shake", "rules/generate", "build.mk"):
                self.assertNotIn(token, lowered, "%s mentions %s" % (path.name, token))
            for line in text.splitlines():
                if "hadrian" not in line.lower():
                    continue
                self.assertRegex(
                    line.lower(),
                    r"no hadrian|hadrian-free|zero hadrian",
                    "%s has non-guard Hadrian mention: %s" % (path.name, line.strip()),
                )

    def test_note_discipline(self) -> None:
        text = LIB.read_text(encoding="utf-8")
        sees = set(re.findall(r"See Note \[(.*?)\]", text))
        notes = set(re.findall(r"-- Note \[(.*?)\]", text))
        self.assertTrue(sees, "library must reference at least one Note")
        for name in sees:
            self.assertIn(name, notes, "See Note [%s] has no Note [%s]" % (name, name))

    def test_usage_covers_surface(self) -> None:
        text = LIB.read_text(encoding="utf-8")
        for flag in (
            "--make", "--show-iface", "--info", "--print-libdir",
            "--supported-extensions", "--numeric-version", "-B", "-o",
            "-outputdir", "-odir", "-hidir", "-O", "@FILE",
        ):
            self.assertIn(flag, text, "surface flag %s undocumented" % flag)


class RegressionTest(unittest.TestCase):
    """Regression: GHC-exact diagnostics and adversarial response files."""

    def test_regression_self_check_green(self) -> None:
        proc = run_driver([])
        self.assertEqual(proc.returncode, 0, "self-check failed:\n%s" % proc.stdout)
        lines = [line for line in proc.stdout.splitlines() if line.strip()]
        self.assertTrue(lines, "self-check printed nothing")
        for line in lines:
            self.assertTrue(line.endswith("-ok"), "self-check leg not ok: %s" % line)

    def test_regression_unrecognised_matches_live_ghc(self) -> None:
        proc = run_driver(["--nonexistent-flag-xyz"])
        self.assertEqual(proc.returncode, 1)
        self.assertEqual(
            proc.stderr.strip(),
            GOLDEN_UNRECOGNISED.format(prog="unified-ghc"),
        )
        live = live_ghc(["--nonexistent-flag-xyz"])
        if live is None:
            raise unittest.SkipTest("no live GHC oracle")
        self.assertNotIn("did you mean", live.stderr)
        self.assertEqual(
            normalise_prog(live.stderr.strip()),
            GOLDEN_UNRECOGNISED.format(prog="{prog}"),
        )

    def test_regression_missing_matches_live_ghc(self) -> None:
        proc = run_driver(["--show-iface"])
        self.assertEqual(proc.returncode, 1)
        self.assertEqual(
            proc.stderr.strip(),
            GOLDEN_MISSING.format(prog="unified-ghc").replace("-odir", "--show-iface"),
        )
        live = live_ghc(["--show-iface"])
        if live is None:
            raise unittest.SkipTest("no live GHC oracle")
        self.assertEqual(
            normalise_prog(live.stderr.strip()),
            GOLDEN_MISSING.format(prog="{prog}").replace("-odir", "--show-iface"),
        )

    def test_regression_malformed_golden(self) -> None:
        proc = run_driver(["-On"])
        self.assertEqual(proc.returncode, 1)
        self.assertEqual(
            proc.stderr.strip(),
            GOLDEN_MALFORMED.format(prog="unified-ghc"),
        )

    def test_regression_o3_clamps_like_ghc(self) -> None:
        proc = run_driver(["-O3", "--numeric-version"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("opt=O2", proc.stdout.splitlines())

    def test_regression_cycle_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            cyc = Path(tmp) / "cyc.rsp"
            cyc.write_text("@%s\n" % cyc, encoding="utf-8")
            proc = run_driver(["@%s" % cyc])
        self.assertEqual(proc.returncode, 1)
        self.assertIn("response file cycle detected: ", proc.stderr)
        self.assertIn(str(cyc), proc.stderr)
        self.assertIn("Usage: For basic information", proc.stderr)


class PositiveTest(unittest.TestCase):
    """Positive (+): valid flag forms, response files, cabal build."""

    def test_positive_full_surface_summary(self) -> None:
        proc = run_driver(FULL_ARGV)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, FULL_SUMMARY)

    def test_positive_response_file_roundtrip(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            inner = Path(tmp) / "inner.rsp"
            outer = Path(tmp) / "outer.rsp"
            inner.write_text('-odir "my obj"\n', encoding="utf-8")
            outer.write_text("@%s\n--info 'My Main.hs'\n" % inner, encoding="utf-8")
            proc = run_driver(["@%s" % outer, "--make"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("odir=my obj", proc.stdout.splitlines())
        self.assertIn("info=yes", proc.stdout.splitlines())
        self.assertIn("source=My Main.hs", proc.stdout.splitlines())
        self.assertIn("make=yes", proc.stdout.splitlines())

    def test_positive_cabal_build_offline(self) -> None:
        cabal = cabal_binary()
        ghc = ghc_binary()
        env = dict(os.environ)
        env["PATH"] = "%s%s%s" % (
            str(Path(ghc).parent), os.pathsep, env.get("PATH", "")
        )
        proc = subprocess.run(
            [cabal, "build", "--offline"],
            cwd=PKG,
            capture_output=True,
            text=True,
            timeout=600,
            env=env,
        )
        self.assertEqual(
            proc.returncode, 0,
            "cabal build --offline failed:\n%s\n%s" % (proc.stdout, proc.stderr),
        )


class NegativeTest(unittest.TestCase):
    """Negative (-): every refusal fails closed with exit 1."""

    def check_refusal(self, args: list[str], needle: str) -> None:
        proc = run_driver(args)
        self.assertEqual(proc.returncode, 1, "accepted: %r" % (args,))
        self.assertEqual(proc.stdout, "")
        self.assertIn(needle, proc.stderr)
        self.assertIn("Usage: For basic information", proc.stderr)

    def test_negative_unknown_flags(self) -> None:
        self.check_refusal(["--frobnicate"], "unrecognised flag: --frobnicate")
        self.check_refusal(["-Z"], "unrecognised flag: -Z")

    def test_negative_missing_arguments(self) -> None:
        self.check_refusal(["-o"], "missing argument for flag: -o")
        self.check_refusal(["-odir"], "missing argument for flag: -odir")
        self.check_refusal(["-hidir"], "missing argument for flag: -hidir")
        self.check_refusal(["-outputdir"], "missing argument for flag: -outputdir")
        self.check_refusal(["-B"], "missing argument for flag: -B")

    def test_negative_malformed_int(self) -> None:
        self.check_refusal(["-O2x"], "malformed integer argument in -O2x")

    def test_negative_missing_response_file(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            missing = str(Path(tmp) / "absent.rsp")
            self.check_refusal(["@%s" % missing], "response file not found: %s" % missing)

    def test_negative_two_file_cycle(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            first = Path(tmp) / "one.rsp"
            second = Path(tmp) / "two.rsp"
            first.write_text("@%s\n" % second, encoding="utf-8")
            second.write_text("@%s\n" % first, encoding="utf-8")
            self.check_refusal(["@%s" % first], "response file cycle detected: ")

    def test_negative_over_depth_chain(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            count = 20
            paths = [Path(tmp) / ("deep%d.rsp" % i) for i in range(count)]
            for i, path in enumerate(paths):
                if i + 1 < count:
                    path.write_text("@%s\n" % paths[i + 1], encoding="utf-8")
                else:
                    path.write_text("--make\n", encoding="utf-8")
            self.check_refusal(
                ["@%s" % paths[0]], "response file nesting too deep"
            )


if __name__ == "__main__":
    unittest.main()

