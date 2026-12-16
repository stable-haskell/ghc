#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 baked-RTS-options triad (wave94): checked ``-with-rtsopts``.

The production link lane encodes the checked launch policy and the
baked RTS defaults in the executable JAR at
``META-INF/ghc-jvm-rts-options``: exactly three LF-terminated ASCII
lines ``GHCRTS1\\n<policy>\\n<payload>\\n`` with policy one of
``all/some/none/ignore/ignoreAll`` and a payload of at most 16384
bytes of HT or ASCII 32..126 (spaces significant, non-blank unless
empty denotes an explicit policy only).  A missing row preserves the
legacy launcher behaviour.  Pinned GHC ``Session.setRtsOpts`` is
LAST-wins for the payload (and the mode flag likewise); the mode
defaults to ``some`` when only a payload is given, bare ``-rtsopts``
means ``all``.  The runtime parses baked defaults always, then
``GHCRTS``, then ``+RTS`` brackets.

Regression: malformed baked sizes (``-AturtlesM``, ``-A64z``) compile
successfully, then fail at startup with exit 1 and exactly the pinned
native diagnostic bytes for the actual output basename.
Positive: exact marker path/bytes incl. mixed spaces/tabs and repeated
payload last-wins, payload-only default policy, explicit-policy-only
empty payload, no-marker default path, ``-rtsopts=ignoreAll`` retaining
``+RTS`` program args and suppressing ``GHCRTS``, and ``GHCRTS`` being
parsed after a valid baked payload (env tier reached).
Negative: bad in-JAR metadata (wrong version, truncated, invalid
policy, CR line endings, oversize payload) refuses at load with
``EXIT_LOAD`` 5; invalid payload shapes (oversize, blank-only, CR/LF)
refuse at compile time leaving no JAR.

Uses ``InstalledCompilerFixture`` (actual unified compiler + jar
sandbox). The installed binary and JDK are selected by the shared
fixture, never by a developer's scratch paths.
"""
from __future__ import annotations

import os
import unittest
import zipfile
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    EXE,
    InstalledCompilerFixture,
)

MARKER = "META-INF/ghc-jvm-rts-options"
ARGS_SRC = (
    "module Main (main) where\n"
    "import System.Environment (getArgs)\n"
    "main :: IO ()\n"
    "main = getArgs >>= print\n"
)
EXIT_LOAD = 5


def marker_bytes(policy: str, payload: str) -> bytes:
    return f"GHCRTS1\n{policy}\n{payload}\n".encode("ascii")


class BakedRts94Triad(InstalledCompilerFixture):
    def land(self, name: str) -> Path:
        d = self.cwd / name
        d.mkdir(parents=True, exist_ok=True)
        (d / "Prog.hs").write_text(ARGS_SRC, encoding="utf-8")
        return d

    def build(self, name: str, out: str, *extra: str) -> Path:
        land = self.land(name)
        self.compile(self.ghc, ["--target=jvm", "Prog.hs", "-o", out, *extra], out, land)
        return land / out

    def run_env(self, jar: Path, args=(), ghcrts=None):
        saved = self.child.get("GHCRTS")
        if ghcrts is None:
            self.child.pop("GHCRTS", None)
        else:
            self.child["GHCRTS"] = ghcrts
        try:
            return self.run_jar(jar, *args)
        finally:
            if saved is None:
                self.child.pop("GHCRTS", None)
            else:
                self.child["GHCRTS"] = saved

    @staticmethod
    def read_marker(jar: Path):
        with zipfile.ZipFile(jar) as z:
            return z.read(MARKER) if MARKER in z.namelist() else None

    def assert_runs_clean(self, jar: Path, args=(), ghcrts=None, stdout=b"[]\n"):
        res = self.run_env(jar, args, ghcrts)
        self.assertEqual((res.returncode, res.stdout, res.stderr), (0, stdout, b""))
        return res

    def test_fixture_actually_picks_installed_compiler(self):
        env_exe = os.environ.get("GHC_JVM_EXE_GHC")
        if env_exe:
            self.assertEqual(Path(EXE).resolve(), Path(env_exe).resolve())
        self.assertEqual(self.ghc, self.prefix / "bin/ghc")
        self.assertTrue(self.ghc.is_file() and not self.ghc.is_symlink())
        self.assertEqual(self.ghc.read_bytes(), Path(EXE).read_bytes())

    def test_regression_malformed_baked_sizes_native_startup_error(self):
        cases = (
            ("turtles", "-AturtlesM",
             "error in RTS option -AturtlesM: unable to parse number 'turtlesM'\n"),
            ("suffixz", "-A64z",
             "error in RTS option -A64z: unknown unit suffix 'z'\n"),
        )
        for tag, payload, tail in cases:
            with self.subTest(tag=tag):
                out = f"BakedBad{tag}.jar"
                jar = self.build(f"bad-{tag}", out, f"-with-rtsopts={payload}")
                self.assertEqual(self.read_marker(jar), marker_bytes("some", payload))
                res = self.run_env(jar)
                prog = Path(out).stem
                self.assertEqual(res.returncode, 1)
                self.assertEqual(res.stdout, b"")
                self.assertEqual(res.stderr, f"{prog}: {tail}".encode("ascii"))

    def test_fractional_exponent_alloc_sizes_and_range(self):
        # Pinned decodeSize is strtod-based, so these
        # baked allocation sizes run; before the fix they exited 5.
        for tag, payload in (
            ("frac", "-A1.2M -AL1.5M"),
            ("exp", "-A1e3K"),
            ("dot", "-A.5M -AL8192b"),
            ("bounds", "-A8192 -AL9223372036854774784"),
        ):
            with self.subTest(tag=tag):
                out = f"Alloc{tag}.jar"
                jar = self.build(f"alloc-{tag}", out, f"-with-rtsopts={payload}")
                self.assertEqual(self.read_marker(jar), marker_bytes("some", payload))
                self.assert_runs_clean(jar)
        # Real range diagnostics: below the 8192 minimum, negative, above
        # HS_INT_MAX (signed 64-bit max, not the unsigned word max), and
        # exponent overflow all exit 1 with the pinned bytes.
        tail = ": size outside allowed range (8192 - 9223372036854775807)\n"
        for tag, payload in (
            ("below", "-A1"),
            ("neg", "-A-1M"),
            ("rounded", "-AL9223372036854775807"),
            ("over", "-AL9223372036854775808"),
            ("huge", "-A1e999"),
        ):
            with self.subTest(tag=tag):
                out = f"AllocBad{tag}.jar"
                jar = self.build(f"allocbad-{tag}", out, f"-with-rtsopts={payload}")
                res = self.run_env(jar)
                self.assertEqual(res.returncode, 1)
                self.assertEqual(res.stdout, b"")
                self.assertEqual(
                    res.stderr,
                    f"{Path(out).stem}: error in RTS option {payload}{tail}".encode("ascii"),
                )
        # Strict invalid shapes: unknown suffix keeps its pinned bytes;
        # trailing junk after a valid suffix refuses at load, never runs.
        jar = self.build("allocz", "AllocZ.jar", "-with-rtsopts=-A1.2z")
        res = self.run_env(jar)
        self.assertEqual((res.returncode, res.stdout, res.stderr), (
            1, b"",
            b"AllocZ: error in RTS option -A1.2z: unknown unit suffix 'z'\n"))
        jar = self.build("alloctrail", "AllocTrail.jar", "-with-rtsopts=-A1.2MM")
        res = self.run_env(jar)
        self.assertEqual(res.returncode, EXIT_LOAD)
        self.assertEqual(res.stdout, b"")
        self.assertNotEqual(res.stderr, b"")

    def test_positive_exact_marker_last_wins_mixed_spaces_and_defaults(self):
        mixed = "-G3  \t -A64k"
        jar = self.build(
            "mixed", "Mixed.jar",
            "-rtsopts=none", "-with-rtsopts=-G9", "-rtsopts",
            f"-with-rtsopts={mixed}",
        )
        # LAST payload and LAST mode win; spaces/tab preserved byte-exact.
        self.assertEqual(self.read_marker(jar), marker_bytes("all", mixed))
        self.assert_runs_clean(jar)

        # Payload only (space form): mode defaults to some.
        jar2 = self.build("payload-only", "PayloadOnly.jar", "-with-rtsopts", "-G5")
        self.assertEqual(self.read_marker(jar2), marker_bytes("some", "-G5"))
        self.assert_runs_clean(jar2)

        # Explicit policy only: empty third line, no default options.
        jar3 = self.build("policy-only", "PolicyOnly.jar", "-rtsopts=none")
        self.assertEqual(self.read_marker(jar3), marker_bytes("none", ""))
        self.assert_runs_clean(jar3)

        # No rtsopts flags at all: no marker row, legacy behaviour.
        jar4 = self.build("plain", "Plain.jar")
        self.assertIsNone(self.read_marker(jar4))
        self.assert_runs_clean(jar4, args=("arg1",), stdout=b'["arg1"]\n')

    def test_linked_policy_matches_pinned_argument_and_environment_tiers(self):
        # Same getArgs program and argv boundaries as upstream T12870a-f.
        argv = ("+RTS", "-G2", "-RTS", "arg1", "--RTS", "+RTS", "arg2")
        args = b'["+RTS","-G2","-RTS","arg1","--RTS","+RTS","arg2"]\n'
        advice = b"Link with -rtsopts to enable them.\n"
        for policy in ("none", "some", "all", "ignore", "ignoreAll"):
            with self.subTest(policy=policy):
                flag = "-rtsopts" if policy == "all" else "-rtsopts=" + policy
                jar = self.build(policy, policy + ".jar", flag,
                                 "-with-rtsopts=-G3")
                name = policy.encode() + b": "
                self.assert_runs_clean(jar, ("-rtsopts=all", "prog"),
                                       stdout=b'["-rtsopts=all","prog"]\n')
                if policy in ("ignore", "ignoreAll"):
                    self.assert_runs_clean(jar, argv, stdout=args)
                    result = self.run_env(jar, ghcrts="-A64z")
                    expected = ((0, b"[]\n", b"") if policy == "ignoreAll" else
                                (1, b"", name + b"error in RTS option -A64z: unknown unit suffix 'z'\n"))
                    self.assertEqual((result.returncode, result.stdout, result.stderr), expected)
                    continue
                self.assert_runs_clean(jar, ("+RTS", "-RTS", "x"), stdout=b'["x"]\n')
                if policy == "all":
                    self.assert_runs_clean(jar, argv, stdout=b'["arg1","+RTS","arg2"]\n')
                    continue
                result = self.run_env(jar, argv)
                msg = b"Most RTS options are disabled. " if policy == "some" else b"RTS options are disabled. "
                self.assertEqual((result.returncode, result.stdout, result.stderr),
                                 (1, b"", name + msg + advice))
                result = self.run_env(jar, ghcrts="-G7")
                if policy == "some":
                    self.assertEqual((result.returncode, result.stdout, result.stderr),
                                     (1, b"", name + msg + advice))
                    self.assert_runs_clean(jar, ("+RTS", "-T", "-RTS", "x"), stdout=b'["x"]\n')
                else:
                    warning = b"Warning: Ignoring GHCRTS variable as RTS options are disabled.\n         "
                    self.assertEqual((result.returncode, result.stdout, result.stderr),
                                     (0, b"[]\n", name + warning + advice))

    def test_positive_ignoreall_retains_brackets_and_env_tier(self):
        jar = self.build(
            "ignoreall", "IgnoreAll.jar",
            "-rtsopts=ignoreAll", "-with-rtsopts=-G3",
        )
        self.assertEqual(self.read_marker(jar), marker_bytes("ignoreAll", "-G3"))
        # ignoreAll: +RTS tokens reach the program verbatim.
        self.assert_runs_clean(
            jar, args=("+RTS", "-G2", "-RTS", "arg1"),
            stdout=b'["+RTS","-G2","-RTS","arg1"]\n',
        )
        # ignoreAll also suppresses GHCRTS entirely.
        self.assert_runs_clean(jar, ghcrts="-A64z")

        # Env precedence tier: policy all parses a valid baked payload,
        # then GHCRTS is parsed and its malformed size fails startup
        # with the pinned native bytes for the actual output basename.
        jar2 = self.build(
            "envtier", "EnvTier.jar", "-rtsopts", "-with-rtsopts=-G3",
        )
        self.assert_runs_clean(jar2, ghcrts="-G7")
        res = self.run_env(jar2, ghcrts="-A64z")
        self.assertEqual(res.returncode, 1)
        self.assertEqual(res.stdout, b"")
        self.assertEqual(
            res.stderr,
            b"EnvTier: error in RTS option -A64z: unknown unit suffix 'z'\n",
        )

    def test_negative_bad_metadata_refuses_exit_load(self):
        jar = self.build("meta", "Meta.jar", "-with-rtsopts=-G3")
        good = self.read_marker(jar)
        self.assertEqual(good, marker_bytes("some", "-G3"))
        lines = good.split(b"\n")
        cases = {
            "wrong-version": b"GHCRTS2\n" + b"\n".join(lines[1:]),
            "truncated-no-final-lf": good[:-1],
            "truncated-two-lines": b"GHCRTS1\nsome\n",
            "invalid-policy": marker_bytes("bogus", "-G3"),
            "cr-line-endings": good.replace(b"\n", b"\r\n"),
            "oversize-payload": marker_bytes("some", "-G3 " + "A" * 16384),
        }
        for tag, bad in cases.items():
            with self.subTest(tag=tag):
                dest = jar.parent / f"Meta-{tag}.jar"
                with zipfile.ZipFile(jar) as zin, \
                        zipfile.ZipFile(dest, "w", zipfile.ZIP_DEFLATED) as zout:
                    for item in zin.infolist():
                        data = bad if item.filename == MARKER else zin.read(item.filename)
                        zout.writestr(item, data)
                res = self.run_env(dest)
                self.assertEqual(res.returncode, EXIT_LOAD)
                self.assertEqual(res.stdout, b"")
                self.assertNotEqual(res.stderr, b"")

    def test_negative_invalid_payload_shapes_refused_at_compile(self):
        cases = {
            "oversize": "-with-rtsopts=" + ("-G3 " + "A" * 16384),
            "blank-only": "-with-rtsopts=  \t ",
            "cr-payload": "-with-rtsopts=-G3\r-G5",
            "lf-payload": "-with-rtsopts=-G3\n-G5",
        }
        for tag, flag in cases.items():
            with self.subTest(tag=tag):
                land = self.land(f"shape-{tag}")
                self.compile(
                    self.ghc, ["--target=jvm", "Prog.hs", "-o", "Shape.jar", flag],
                    "Shape.jar", land, ok=False,
                )


if __name__ == "__main__":
    unittest.main()
