# SPDX-License-Identifier: Apache-2.0
"""Goal 0031 S0 preparation check: S0Profile renderer outputs and refusals.

RUNNABLE LATER, NOT NOW. This check never ran in the source-prep worktree:
no compilation happened there. To run it later (needs the pinned GHC on
PATH, or pass --ghc)::

    python3 frontend/test/s0-profile/check.py [--ghc GHC]

It compiles a throwaway driver against ``frontend/src`` (plain base-only
modules ``GhcJvm.Frontend.Json`` and ``GhcJvm.Frontend.S0Profile``; no GHC
API package needed), then asserts:

* ``render (renderS0Profile nativeProfile)`` equals ``native-profile.json``
  (and therefore stays byte-identical to the existing ``profileJ`` shape),
* ``render (renderS0Profile hostedJdk25v1)`` equals
  ``hosted-jdk25-v1.json``,
* ``render (renderS0Requires hostedJdk25v1)`` equals
  ``requires-hosted-jdk25-v1.json``,
* ``parseProfileId``/``checkFeature`` refuse every unknown input
  (fail closed: ``Left``, never a default or fallback).
"""

import argparse
import os
import subprocess
import sys
import tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
SRC = os.path.join(HERE, "..", "..", "src")

DRIVER = """\
module Main (main) where

import GhcJvm.Frontend.Json (render)
import GhcJvm.Frontend.S0Profile

main :: IO ()
main = do
  putStrLn ("NATIVE=" ++ render (renderS0Profile nativeProfile))
  putStrLn ("HOSTED=" ++ render (renderS0Profile hostedJdk25v1))
  putStrLn ("REQUIRES=" ++ render (renderS0Requires hostedJdk25v1))
  mapM_ probeParse
    ["", "stable-ghc-9.15", "HOSTED-JDK25-V1", "hosted-jdk25-v2",
     " stable-ghc-9.14", "stable-ghc-9.14 "]
  mapM_ probeFeature
    ["", "managed-snapshot-v2", "Managed-Snapshot-v1", "managed-snapshot-v1 "]
  mapM_ probeParse ["stable-ghc-9.14", "hosted-jdk25-v1"]
  mapM_ probeFeature ["managed-snapshot-v1"]
  where
    probeParse s = putStrLn ("PARSE:" ++ s ++ "=" ++ verdict (parseProfileId s))
    probeFeature s = putStrLn ("FEAT:" ++ s ++ "=" ++ verdict (checkFeature s))
    verdict (Left _) = "REFUSED"
    verdict (Right _) = "OK"
"""

# Inputs the validators must refuse. The one known-good feature is
# exercised through the hosted requires rendering, not here.
EXPECT_REFUSED_PARSE = [
    "",
    "stable-ghc-9.15",
    "HOSTED-JDK25-V1",
    "hosted-jdk25-v2",
    " stable-ghc-9.14",
    "stable-ghc-9.14 ",
]
EXPECT_REFUSED_FEAT = [
    "",
    "managed-snapshot-v2",
    "Managed-Snapshot-v1",
    "managed-snapshot-v1 ",
]


def read_fixture(name):
    with open(os.path.join(HERE, name), encoding="utf-8") as fh:
        return fh.read().strip()


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--ghc", default="ghc")
    args = ap.parse_args()

    failures = []
    with tempfile.TemporaryDirectory(prefix="s0-profile-check") as tmp:
        driver = os.path.join(tmp, "Driver.hs")
        with open(driver, "w", encoding="utf-8") as fh:
            fh.write(DRIVER)
        exe = os.path.join(tmp, "driver")
        build = subprocess.run(
            [args.ghc, "-O0", "-isrc", "-outputdir", tmp,
             "-o", exe, driver],
            cwd=os.path.join(HERE, "..", ".."),
            capture_output=True, text=True)
        if build.returncode != 0:
            print(build.stdout)
            print(build.stderr, file=sys.stderr)
            sys.exit("check.py: driver build failed; refusing PASS")
        run = subprocess.run([exe], capture_output=True, text=True)
        if run.returncode != 0:
            print(run.stdout)
            print(run.stderr, file=sys.stderr)
            sys.exit("check.py: driver failed; refusing PASS")
        got = {}
        for line in run.stdout.splitlines():
            key, _, value = line.partition("=")
            got[key] = value

    def check(label, actual, expected):
        if actual != expected:
            failures.append("%s: got %r, want %r" % (label, actual, expected))

    check("native profile", got.get("NATIVE"), read_fixture("native-profile.json"))
    check("hosted profile", got.get("HOSTED"), read_fixture("hosted-jdk25-v1.json"))
    check("hosted requires", got.get("REQUIRES"),
          read_fixture("requires-hosted-jdk25-v1.json"))
    for s in EXPECT_REFUSED_PARSE:
        check("parse %r" % s, got.get("PARSE:" + s), "REFUSED")
    for s in EXPECT_REFUSED_FEAT:
        check("feature %r" % s, got.get("FEAT:" + s), "REFUSED")
    # Admittance is asserted explicitly too: absence of a refusal line
    # for an unknown input is not evidence that known inputs parse.
    for s in ["stable-ghc-9.14", "hosted-jdk25-v1"]:
        check("parse %r" % s, got.get("PARSE:" + s), "OK")
    check("feature admittance", got.get("FEAT:managed-snapshot-v1"), "OK")

    if failures:
        for f in failures:
            print("FAIL: " + f)
        sys.exit(1)
    print("s0-profile check: all renderer and refusal assertions hold")


if __name__ == "__main__":
    main()
