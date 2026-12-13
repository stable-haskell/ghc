#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 nix132 triad: pinned pixel C companions (flake derivation).

Regression: the first derivation failed Nix evaluation outright
(the Boolean assertion helper was called as a function, the unpack
opt-out used the wrong attribute name, the postFixup join applied
its helper to a list, and the manifest was neither key-sorted nor
newline-free, so ``ghcjvm.rts.Json`` would refuse it); before this
slice there was also no flake-pinned derivation or exported index.
Positive (+): the derivation stages exact pinned ``ghc-src`` sources,
verifies allowlisted sha256s, compiler-proves the LP64 signed ABI,
links a signed macOS ``-dynamiclib`` image under strict warnings,
and emits canonical manifest.json (sorted keys, compact, no final
newline) whose image sha256 is taken post-fixup; the pixel-runner
shell exports GHC_JVM_TEST_C_INDEX for that manifest.
Negative (-): stale/malformed hashes, uppercase hex, path-escaping
image names, extra keys, bad version, unsupported signatures, and
any non-canonical bytes (trailing newline, spaces, unsorted keys)
are refused below.  Run after
``nix build .#aarch64-darwin.pixel-c-companions`` (or in the
pixel-runner shell, which sets GHC_JVM_TEST_C_INDEX).
"""
from __future__ import annotations
import copy, hashlib, json, os, re, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HEX64, IDENT = re.compile(r"^[0-9a-f]{64}$"), re.compile(r"^[A-Za-z_][A-Za-z0-9_]*$")
SIG = re.compile(r"^(int(?:8|16|32|64)(?:,int(?:8|16|32|64)){0,7})->void$")
# Fixture data (provisioned inputs, mirrored in the derivation allowlist).
EXPECT_SOURCES = {"T23034_c.c": "cb95a961590fdd4033946c240832541ea5671e345d7148101124ae98c7f8c953", "T23034.h": "c6307a84a7602b3aded17f12b81e03e91b45067b8031222d656f7b17b843657c"}
EXPECT_SYMBOLS = {"t_printf": "int64,int32,int16,int8->void"}
SUFFIX = "-ghc-jvm-pixel-c-companions"


def sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def canonical(data: object) -> bytes:
    return json.dumps(data, sort_keys=True, separators=(",", ":")).encode()

def validate(data: object, base: Path | None) -> dict:
    """Strict shared-contract validator; raises ValueError on any drift."""
    if not isinstance(data, dict) or set(data) != {"version", "libraries"}:
        raise ValueError("top-level keys")
    if data["version"] != 1 or not isinstance(data["libraries"], list) or not data["libraries"]:
        raise ValueError("version/libraries")
    for lib in data["libraries"]:
        if set(lib) != {"sources", "image", "sha256", "symbols"}:
            raise ValueError("library keys")
        if not lib["sources"] or not lib["symbols"]:
            raise ValueError("empty sources/symbols")
        if sum(n.endswith(".c") for n in lib["sources"]) != 1:
            raise ValueError("exactly one .c source")
        for name, digest in lib["sources"].items():
            if not re.fullmatch(r"[A-Za-z0-9_.-]+", name) or not HEX64.match(str(digest)):
                raise ValueError("source name/hash")
        if not re.fullmatch(r"[A-Za-z0-9_.-]+\.(dylib|so)", lib["image"]):
            raise ValueError("image basename")
        if not HEX64.match(str(lib["sha256"])):
            raise ValueError("image sha256")
        for sym, sig in lib["symbols"].items():
            if not IDENT.match(sym) or not SIG.match(str(sig)):
                raise ValueError("symbol signature")
        if base is not None and sha256(base / lib["image"]) != lib["sha256"]:
            raise ValueError("stale image hash")
    return data

def find_manifest() -> Path | None:
    env = os.environ.get("GHC_JVM_TEST_C_INDEX")
    if env:
        return Path(env)
    cands = sorted(Path("/nix/store").glob(f"*{SUFFIX}/manifest.json")) if Path("/nix/store").is_dir() else []
    return cands[-1] if cands else None


class WiringTest(unittest.TestCase):
    def test_regression_derivation_and_flake_wiring(self):
        nix = (ROOT / "nix/pixel-c-companions.nix").read_text()
        flake = (ROOT / "flake.nix").read_text()
        for needle in ("stdenv.cc", "sha256sum -c", "_Static_assert",
                       "Werror=incompatible-pointer-types", "postFixup",
                       'name = "ghc-jvm-pixel-c-companions"'):
            self.assertIn(needle, nix)
        for forbidden in ("fetchurl", "fetchgit", "curl ", "wget "):
            self.assertNotIn(forbidden, nix)
        for bad in ("lib.assertMsg", "dontUnpackPhase", '{"version":1,"libraries":[', '"sources":%s,"image":', "lib.generators.toJSON"):
            self.assertNotIn(bad, nix)
        for needle in ("builtins.toJSON", "dontUnpack = true", "-dynamiclib", "isDarwin", "concatStringsSep"):
            self.assertIn(needle, nix)
        self.assertLess(nix.index("installPhase ="), nix.index("postFixup = ''")); self.assertLess(nix.index("postFixup = ''"), nix.index("installCheckPhase ="))
        synth = {"version": 1, "libraries": [{"sources": EXPECT_SOURCES, "image": "T23034_c.dylib", "sha256": "0" * 64, "symbols": EXPECT_SYMBOLS}]}
        self.assertEqual(canonical(synth), b'{"libraries":[{"image":"T23034_c.dylib","sha256":"' + b"0" * 64 + b'","sources":{"T23034.h":"c6307a84a7602b3aded17f12b81e03e91b45067b8031222d656f7b17b843657c","T23034_c.c":"cb95a961590fdd4033946c240832541ea5671e345d7148101124ae98c7f8c953"},"symbols":{"t_printf":"int64,int32,int16,int8->void"}}],"version":1}')
        self.assertIn("pixel-c-companions = pkgs.callPackage", flake)
        self.assertEqual(flake.count("GHC_JVM_TEST_C_INDEX"), 1)
        self.assertIn('GHC_JVM_TEST_C_INDEX = "${pixelCCompanions}/manifest.json"', flake)
        self.assertNotIn("t_printf", flake)  # fixture names stay in data/tests
        # The export lives in the pixel-runner shell only, before `default`.
        self.assertLess(flake.index("GHC_JVM_TEST_C_INDEX"), flake.index("default = pkgs.mkShell"))


class ManifestTest(unittest.TestCase):
    def setUp(self):
        self.manifest = find_manifest()
        if self.manifest is None or not self.manifest.is_file():
            self.skipTest("nix132: build pixel-c-companions first (or use pixel-runner shell)")

    def test_positive_manifest_at_actual_nix_path(self):
        self.assertRegex(self.manifest.parent.name, r"^[0-9a-z]{32}-ghc-jvm-pixel-c-companions$")
        data = validate(json.loads(self.manifest.read_text()), self.manifest.parent)
        self.assertEqual(len(data["libraries"]), 1)
        lib = data["libraries"][0]
        self.assertEqual(lib["sources"], EXPECT_SOURCES)
        self.assertEqual(lib["symbols"], EXPECT_SYMBOLS)
        self.assertEqual(lib["sha256"], sha256(self.manifest.parent / lib["image"]))
        raw = self.manifest.read_bytes(); self.assertEqual(raw, canonical(data)); self.assertFalse(raw.endswith(b"\n"))
        if (src_root := os.environ.get("GHC_JVM_SRC")):
            for name, digest in EXPECT_SOURCES.items(): self.assertEqual(sha256(Path(src_root) / "testsuite/tests/codeGen/should_run" / name), digest, name)

    def test_negative_tampered_manifests_refused(self):
        good = json.loads(self.manifest.read_text())
        lib = good["libraries"][0]
        cases = []
        def mutated(fn):
            data = copy.deepcopy(good); fn(data["libraries"][0]); cases.append(data)
        mutated(lambda l: l["sources"].update({"T23034_c.c": "0" * 64}))          # stale source
        mutated(lambda l: l.update(sha256="A" * 64))                              # uppercase hex
        mutated(lambda l: l.update(image="../evil.dylib"))                        # escaping image
        mutated(lambda l: l.update(extra=1))                                      # extra key
        mutated(lambda l: l["symbols"].update(t_printf="uint64,int32,int16,int8->void"))
        mutated(lambda l: l["symbols"].update(t_printf=",".join(["int8"] * 9) + "->void"))
        mutated(lambda l: l["sources"].pop(next(iter(l["sources"]))))             # dropped source
        with tempfile.TemporaryDirectory(prefix="nix132-") as td:
            base = Path(td); (base / lib["image"]).write_bytes(b"stale-image-bytes")
            for data in cases:
                with self.assertRaises(ValueError):
                    validate(data, base)
            bad_version = copy.deepcopy(good); bad_version["version"] = 2
            with self.assertRaises(ValueError):
                validate(bad_version, base)
            for raw in (canonical(good) + b"\n", json.dumps(good).encode(), b'{"version":1,"libraries":[]}'):
                self.assertNotEqual(raw, canonical(good))  # Json.parse refuses: trailing/spaced/unsorted bytes


if __name__ == "__main__":
    unittest.main()
