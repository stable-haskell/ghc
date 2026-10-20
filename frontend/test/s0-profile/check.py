# SPDX-License-Identifier: Apache-2.0
"""Goal 0031 S0 preparation check: S0Profile renderer outputs and refusals.

RUNNABLE LATER, NOT NOW. This check never ran in the source-prep worktree:
no compilation happened there. To run it later (needs the pinned GHC on
PATH, or pass --ghc)::

    python3 frontend/test/s0-profile/check.py [--ghc GHC]

It compiles a throwaway driver against ``frontend/src`` (plain base-only
modules ``GhcJvm.Frontend.Json`` and ``GhcJvm.Frontend.S0Profile``; no GHC
API package needed), then asserts over parsed JSON values, never over
fixture text:

* ``render (renderS0Profile nativeProfile)`` parses to the same object as
  ``native-profile.json``,
* ``render (renderS0Profile hostedJdk25v1)`` parses to the same object as
  ``hosted-jdk25-v1.json``,
* ``render (renderS0Requires nativeProfile)`` parses to ``["ffi"]``
  (native ffi preserved),
* ``render (renderS0Requires hostedJdk25v1)`` parses to the same array as
  ``requires-hosted-jdk25-v1.json`` (hosted ffi plus managed cases),
* ``parseProfileId``/``checkFeature`` refuse every unknown input
  (fail closed: ``Left``, never a default or fallback), while the known
  profile ids and the hosted ffi plus managed features are admitted.

Which profile fixture a rendered document is compared against is selected
by comparing its ``profile_id`` value as a plain string, not by parsing
JSON to decide. Object comparison is order-insensitive on keys, so
whitespace or key-order drift in a fixture file is not a renderer
finding — and such text drift never proves exporter drift either. The
five-native-key agreement with the existing ``profileJ`` shape is kept as
a separate source read: ``native-profile.json`` must parse to exactly the
five ``profileJ`` keys and values carried literally in
``frontend/src/GhcJvm/Frontend/Export.hs``.
"""

import argparse
import json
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
  putStrLn ("NATIVE_REQUIRES=" ++ render (renderS0Requires nativeProfile))
  putStrLn ("REQUIRES=" ++ render (renderS0Requires hostedJdk25v1))
  mapM_ probeParse
    ["", "stable-ghc-9.15", "HOSTED-JDK25-V1", "hosted-jdk25-v2",
     " stable-ghc-9.14", "stable-ghc-9.14 "]
  mapM_ probeFeature
    ["", "managed-snapshot-v2", "Managed-Snapshot-v1", "managed-snapshot-v1 "]
  mapM_ probeParse ["stable-ghc-9.14", "hosted-jdk25-v1"]
  mapM_ probeFeature ["managed-snapshot-v1", "ffi"]
  where
    probeParse s = putStrLn ("PARSE:" ++ s ++ "=" ++ verdict (parseProfileId s))
    probeFeature s = putStrLn ("FEAT:" ++ s ++ "=" ++ verdict (checkFeature s))
    verdict (Left _) = "REFUSED"
    verdict (Right _) = "OK"
"""

# Inputs the validators must refuse. The known-good ids and the hosted
# ffi plus managed features are exercised as admittance cases below.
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

# profile_id string -> profile-document fixture. Selection below compares
# these ids as plain strings; no JSON parsing decides the dispatch.
PROFILE_FIXTURES = {
    "stable-ghc-9.14": "native-profile.json",
    "hosted-jdk25-v1": "hosted-jdk25-v1.json",
}

# profileJ as carried literally in Export.hs: (key, JSON value) pairs.
# The native fixture must parse to exactly this object, and each pair's
# source spelling must still be present in Export.hs by read.
PROFILEJ_PAIRS = [
    ("profile_id", "stable-ghc-9.14"),
    ("source_profile", "stable-ghc-9.14"),
    ("jstg_abi", "jstg-2.2-draft"),
    ("machine_model", "jvm64"),
    ("word_bits", 64),
]
PROFILEJ_SPELLINGS = [
    '("profile_id", JStr "stable-ghc-9.14")',
    '("source_profile", JStr "stable-ghc-9.14")',
    '("jstg_abi", JStr "jstg-2.2-draft")',
    '("machine_model", JStr "jvm64")',
    '("word_bits", JNum 64)',
]


def read_fixture(name):
    with open(os.path.join(HERE, name), encoding="utf-8") as fh:
        return fh.read().strip()


def parse(label, text, failures):
    try:
        return json.loads(text)
    except json.JSONDecodeError as exc:
        failures.append("%s: output is not JSON: %s" % (label, exc))
        return None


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

    def check_profile(label, rendered_key):
        rendered = got.get(rendered_key)
        if rendered is None:
            failures.append("%s: driver emitted no %s line" % (label, rendered_key))
            return
        obj = parse(label, rendered, failures)
        if obj is None:
            return
        pid = obj.get("profile_id") if isinstance(obj, dict) else None
        fixture = None
        if isinstance(pid, str):
            for known_id, name in PROFILE_FIXTURES.items():
                if pid == known_id:
                    fixture = name
                    break
        if fixture is None:
            failures.append("%s: unknown profile_id %r; refusing match"
                            % (label, pid))
            return
        expected = parse(fixture, read_fixture(fixture), failures)
        if expected is None:
            return
        check(label, obj, expected)

    def check_requires(label, rendered_key, fixture):
        rendered = got.get(rendered_key)
        if rendered is None:
            failures.append("%s: driver emitted no %s line" % (label, rendered_key))
            return
        obj = parse(label, rendered, failures)
        expected = parse(fixture, read_fixture(fixture), failures)
        if obj is None or expected is None:
            return
        check(label, obj, expected)

    check_profile("native profile", "NATIVE")
    check_profile("hosted profile", "HOSTED")
    if "NATIVE_REQUIRES" not in got:
        failures.append("native requires: driver emitted no NATIVE_REQUIRES line")
        native_req = None
    else:
        native_req = parse("native requires", got["NATIVE_REQUIRES"], failures)
    if native_req is not None:
        check("native requires", native_req, ["ffi"])
    check_requires("hosted requires", "REQUIRES", "requires-hosted-jdk25-v1.json")

    # The native fixture keeps matching the existing Export profileJ by
    # read: exactly the five profileJ keys and values, each still carried
    # literally in Export.hs. This is a source-read agreement check, not
    # a compiled-exporter proof: fixture text drift alone proves nothing
    # about exporter drift.
    export_path = os.path.join(SRC, "GhcJvm", "Frontend", "Export.hs")
    with open(export_path, encoding="utf-8") as fh:
        export_src = fh.read()
    native_obj = parse("native-profile.json",
                       read_fixture("native-profile.json"), failures)
    if native_obj is not None:
        check("native profileJ keys", native_obj, dict(PROFILEJ_PAIRS))
    for spelling in PROFILEJ_SPELLINGS:
        if spelling not in export_src:
            failures.append("Export.hs profileJ no longer carries %r by read"
                            % spelling)

    for s in EXPECT_REFUSED_PARSE:
        check("parse %r" % s, got.get("PARSE:" + s), "REFUSED")
    for s in EXPECT_REFUSED_FEAT:
        check("feature %r" % s, got.get("FEAT:" + s), "REFUSED")
    # Admittance is asserted explicitly too: absence of a refusal line
    # for an unknown input is not evidence that known inputs parse.
    for s in ["stable-ghc-9.14", "hosted-jdk25-v1"]:
        check("parse %r" % s, got.get("PARSE:" + s), "OK")
    check("feature admittance managed", got.get("FEAT:managed-snapshot-v1"), "OK")
    check("feature admittance ffi", got.get("FEAT:ffi"), "OK")

    if failures:
        for f in failures:
            print("FAIL: " + f)
        sys.exit(1)
    print("s0-profile check: all renderer and refusal assertions hold")


if __name__ == "__main__":
    main()
