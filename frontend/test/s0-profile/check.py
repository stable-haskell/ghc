# SPDX-License-Identifier: Apache-2.0
"""Check the unwired S0 profile helper with a compiled Haskell driver.

SOURCE PREP ONLY, UNRUN until the qualification owner admits execution::

    python3 frontend/test/s0-profile/check.py --ghc PINNED_GHC

Dependencies are Python 3, the pinned GHC, and base. The driver compiles
GhcJvm.Frontend.Json and S0Profile from frontend/src with -Wall -Werror.
It calls composeS0Requires, renderS0Requires, and checkRequires on actual
feature lists: empty, ffi, other computed features, unsorted duplicates,
hosted minimum insertion, and unknown computed/minimum entries.

Each profile row has an independently fixed expected id and fixture;
the renderer's returned id never selects its expected result. The native
helper's five keys, values, and canonical bytes are checked against the
literal current profile contract. Fixture whitespace/key ordering is
irrelevant. This does not execute Export.hs or prove exporter agreement;
the producer remains unwired and needs its own export-path check later.
"""

import argparse
import json
import os
import subprocess
import sys
import tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
FRONTEND = os.path.abspath(os.path.join(HERE, "..", ".."))

DRIVER = """\
module Main (main) where

import GhcJvm.Frontend.Json (J (..), render)
import GhcJvm.Frontend.S0Profile

main :: IO ()
main = do
  putStrLn ("NATIVE=" ++ render (renderS0Profile nativeProfile))
  putStrLn ("HOSTED=" ++ render (renderS0Profile hostedJdk25v1))
  probeRequires "native-empty" nativeProfile []
  probeRequires "native-ffi" nativeProfile ["ffi"]
  probeRequires "native-other" nativeProfile ["vec", "ticks"]
  probeRequires "native-duplicates" nativeProfile ["vec", "ffi", "ticks", "vec", "ffi"]
  probeRequires "hosted-empty" hostedJdk25v1 []
  probeRequires "hosted-ffi" hostedJdk25v1 ["ffi"]
  probeRequires "hosted-other" hostedJdk25v1 ["vec", "ticks"]
  probeRequires "hosted-duplicates" hostedJdk25v1
    ["vec", "managed-snapshot-v1", "ffi", "ticks", "vec", "ffi"]
  probeRequires "native-unknown" nativeProfile ["ffi", "future-feature"]
  probeRequires "hosted-unknown" hostedJdk25v1 ["vec", "future-feature"]
  probeRequires "unknown-minimum"
    (hostedJdk25v1 { s0Requires = ["managed-snapshot-v1", "future-feature"] }) []
  probeCheckRequires "empty" []
  probeCheckRequires "all-known"
    ["bignat", "ffi", "managed-snapshot-v1", "prim-call", "profiling", "rubbish", "ticks", "vec"]
  probeCheckRequires "preserves-input" ["vec", "ffi", "vec"]
  probeCheckRequires "unknown" ["ffi", "future-feature"]
  mapM_ probeParse
    ["", "stable-ghc-9.15", "HOSTED-JDK25-V1", "hosted-jdk25-v2",
     " stable-ghc-9.14", "stable-ghc-9.14 ", "stable-ghc-9.14", "hosted-jdk25-v1"]
  mapM_ probeFeature
    ["", "managed-snapshot-v2", "Managed-Snapshot-v1", "managed-snapshot-v1 ",
     "bignat", "ffi", "managed-snapshot-v1", "prim-call", "profiling", "rubbish", "ticks", "vec"]

emit :: String -> Either String J -> IO ()
emit label result = putStrLn (label ++ "=" ++ either (const "REFUSED") render result)

probeRequires :: String -> S0Profile -> [String] -> IO ()
probeRequires label profile computed = do
  emit ("COMPOSE:" ++ label)
    (JArr . map JStr <$> composeS0Requires profile computed)
  emit ("RENDER:" ++ label) (renderS0Requires profile computed)

probeCheckRequires :: String -> [String] -> IO ()
probeCheckRequires label features = emit ("CHECK:" ++ label) $
  case checkRequires features of
    Left err -> Left (show err)
    Right checked -> Right (JArr (map JStr checked))

probeParse :: String -> IO ()
probeParse value = emit ("PARSE:" ++ value) $
  case parseProfileId value of
    Left err -> Left (show err)
    Right profile -> Right (renderS0Profile profile)

probeFeature :: String -> IO ()
probeFeature value = putStrLn ("FEAT:" ++ value ++ "=" ++ verdict (checkFeature value))

verdict :: Either a b -> String
verdict (Left _) = "REFUSED"
verdict (Right _) = "OK"
"""

KNOWN_FEATURES = [
    "bignat", "ffi", "managed-snapshot-v1", "prim-call",
    "profiling", "rubbish", "ticks", "vec",
]
EXPECTED_REQUIRES = {
    "native-empty": [],
    "native-ffi": ["ffi"],
    "native-other": ["ticks", "vec"],
    "native-duplicates": ["ffi", "ticks", "vec"],
    "hosted-empty": ["managed-snapshot-v1"],
    "hosted-ffi": ["ffi", "managed-snapshot-v1"],
    "hosted-other": ["managed-snapshot-v1", "ticks", "vec"],
    "hosted-duplicates": ["ffi", "managed-snapshot-v1", "ticks", "vec"],
}
REFUSED_REQUIRES = ["native-unknown", "hosted-unknown", "unknown-minimum"]
REFUSED_PROFILES = [
    "", "stable-ghc-9.15", "HOSTED-JDK25-V1", "hosted-jdk25-v2",
    " stable-ghc-9.14", "stable-ghc-9.14 ",
]
REFUSED_FEATURES = [
    "", "managed-snapshot-v2", "Managed-Snapshot-v1", "managed-snapshot-v1 ",
]
NATIVE_PROFILE = {
    "profile_id": "stable-ghc-9.14",
    "source_profile": "stable-ghc-9.14",
    "jstg_abi": "jstg-2.2-draft",
    "machine_model": "jvm64",
    "word_bits": 64,
}
HOSTED_PROFILE = dict(NATIVE_PROFILE, profile_id="hosted-jdk25-v1")


def read_fixture(name):
    with open(os.path.join(HERE, name), encoding="utf-8") as handle:
        return json.load(handle)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--ghc", default="ghc")
    args = parser.parse_args()

    with tempfile.TemporaryDirectory(prefix="s0-profile-check") as tmp:
        driver = os.path.join(tmp, "Driver.hs")
        with open(driver, "w", encoding="utf-8") as handle:
            handle.write(DRIVER)
        executable = os.path.join(tmp, "driver")
        build = subprocess.run(
            [args.ghc, "-O0", "-Wall", "-Werror", "-hide-all-packages",
             "-package", "base", "-isrc", "-outputdir", tmp,
             "-o", executable, driver],
            cwd=FRONTEND, capture_output=True, text=True, timeout=120)
        if build.returncode != 0:
            print(build.stdout)
            print(build.stderr, file=sys.stderr)
            sys.exit("check.py: driver build failed; refusing PASS")
        run = subprocess.run(
            [executable], capture_output=True, text=True, timeout=10)
        if run.returncode != 0:
            print(run.stdout)
            print(run.stderr, file=sys.stderr)
            sys.exit("check.py: driver failed; refusing PASS")

    failures = []
    got = {}
    for line in run.stdout.splitlines():
        key, separator, value = line.partition("=")
        if not separator or key in got:
            failures.append("malformed or duplicate driver output: %r" % line)
        else:
            got[key] = value

    def check(label, actual, expected):
        if actual != expected:
            failures.append("%s: got %r, want %r" % (label, actual, expected))

    def check_json(key, expected):
        rendered = got.get(key)
        if rendered is None:
            failures.append("driver emitted no %s line" % key)
            return
        try:
            actual = json.loads(rendered)
        except json.JSONDecodeError as error:
            failures.append("%s: output is not JSON: %s" % (key, error))
            return
        check(key, actual, expected)

    # Each expected id/fixture is fixed independently of returned values.
    profile_rows = [
        ("NATIVE", "native-profile.json", NATIVE_PROFILE),
        ("HOSTED", "hosted-jdk25-v1.json", HOSTED_PROFILE),
        ("PARSE:stable-ghc-9.14", "native-profile.json", NATIVE_PROFILE),
        ("PARSE:hosted-jdk25-v1", "hosted-jdk25-v1.json", HOSTED_PROFILE),
    ]
    for key, fixture, expected in profile_rows:
        check(fixture, read_fixture(fixture), expected)
        check_json(key, expected)
    check("canonical native helper bytes", got.get("NATIVE"),
          json.dumps(NATIVE_PROFILE, sort_keys=True, separators=(",", ":")))

    for label, expected in EXPECTED_REQUIRES.items():
        for operation in ["COMPOSE", "RENDER"]:
            check_json(operation + ":" + label, expected)
    check("hosted minimum fixture", read_fixture("requires-hosted-jdk25-v1.json"),
          EXPECTED_REQUIRES["hosted-empty"])
    for label in REFUSED_REQUIRES:
        for operation in ["COMPOSE", "RENDER"]:
            check(operation + ":" + label, got.get(operation + ":" + label), "REFUSED")

    check_json("CHECK:empty", [])
    check_json("CHECK:all-known", KNOWN_FEATURES)
    check_json("CHECK:preserves-input", ["vec", "ffi", "vec"])
    check("checkRequires unknown", got.get("CHECK:unknown"), "REFUSED")
    for value in REFUSED_PROFILES:
        check("parse %r" % value, got.get("PARSE:" + value), "REFUSED")
    for value in REFUSED_FEATURES:
        check("feature %r" % value, got.get("FEAT:" + value), "REFUSED")
    for value in KNOWN_FEATURES:
        check("feature %r" % value, got.get("FEAT:" + value), "OK")

    if failures:
        for failure in failures:
            print("FAIL: " + failure)
        sys.exit(1)
    print("s0-profile check: profile identities, composition, rendering and refusals hold")


if __name__ == "__main__":
    main()
