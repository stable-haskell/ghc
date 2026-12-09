#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for w262-10 Stackage L1/L2 audit & shard planner.

``scripts/stackage_l1_audit.py`` reuses the layer/package definitions
of ``scripts/run_stackage_matrix.py`` and the variant registry of
``scripts/compiler_variants.py`` (never duplicated tables), audits
L1/L2 (and L0/L3) packages against the offline tarball pins in
``nix/hackage-tarballs.nix`` and the Nix-flake C-library closure
(``INV-FFI-004``: ``zlib``, ``pcre``, ``openssl``, ``sqlite``,
``libsodium``, ``secp256k1``, ``blst``; non-Nix ``/usr/local`` /
Homebrew paths refused), and emits a deterministic ``x86_64-linux-9``
sharded wave plan (``--layer L1 --shards N --json-out``).

(+) Positive: tarball-pin parsing (synthetic + real
``hackage-tarballs.nix``); Nix provisioning of zlib/sqlite (nixpkgs
flake) and libsodium-vrf/secp256k1/blst (iohk-nix crypto schema),
openssl/pcre honestly absent; a pinned pure/zlib package is ``ready``
for ``stock-stable-ghc``/``ghc-ng-ncg``/``ghc-ng-llvm``/``temurin-jar``;
missing tarball / unprovisioned clib classify blocked with reasons;
deterministic round-robin sharding mirrors
``run_stackage_matrix.select_packages``; CLI end-to-end writes a
partitioning JSON plan and is byte-identical across runs.

(-) Negative (fail closed, exit 2): unknown variant, cyclic
dependencies under ``--check``, refused non-Nix clib paths
(``/usr/local``, ``/opt/homebrew``), unknown C library (outside the
INV-FFI-004 closure), duplicate packages, bad ``--shards``/``--layer``.

(regression): before this slice ``scripts/stackage_l1_audit.py`` did
not exist, so no audit could fail closed; the maintained guard is
that the audit *imports* the matrix/variant registries and its
sharding agrees with ``select_packages`` rather than drifting copies.

100% hermetic: synthetic pins/packages in temp dirs, no network, no
builds, no Java (``cached_javac`` not needed).
"""

from __future__ import annotations

import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import stackage_l1_audit as audit
import run_stackage_matrix as matrix
from compiler_variants import VARIANT_BY_KEY, VARIANT_ORDER

WANT_VARIANTS = ("stock-stable-ghc", "ghc-ng-ncg", "ghc-ng-llvm", "temurin-jar")

PINS_TEXT = """\
{ fetchurl }:
{
  "text-2.1.3" = fetchurl {
    url = "https://hackage.haskell.org/package/text-2.1.3/text-2.1.3.tar.gz";
    sha256 = "17gqrvcw7hsm64560dypvmvpqfn1zwb772fllwbn9b4x7vj1xfxi";
  };
  "zlib-0.7.1.1" = fetchurl {
    url = "https://hackage.haskell.org/package/zlib-0.7.1.1/zlib-0.7.1.1.tar.gz";
    sha256 = "0abc";
  };
}
"""

FLAKE_TEXT = """{ } // { devShells.x = pkgs.mkShell { packages = with pkgs; [ zlib sqlite pkg-config ]; }; }
"""
FLAGSHIP_TEXT = """{ lib, pkgs, iohkNix ? null }:
let commonNative = { zlib = nixpkgsLib "zlib"; sqlite = nixpkgsLib "sqlite"; };
pinnedCryptoStorePaths = { libsodium-vrf = [ "x-libsodium-vrf-1.0.18" ]; secp256k1 = [ "y-secp256k1-0.3.2" ]; blst = [ "z-blst-0.3.15" ]; };
in { }
"""


def _pkgsfile(tmp: str, pkgs: list[dict]) -> str:
    path = Path(tmp) / "pkgs.json"
    path.write_text(json.dumps(pkgs), encoding="utf-8")
    return str(path)


def _pinsfile(tmp: str) -> str:
    path = Path(tmp) / "hackage-tarballs.nix"
    path.write_text(PINS_TEXT, encoding="utf-8")
    return str(path)


def _cli(tmp: str, pkgs: list[dict], extra: list[str]) -> tuple[int, Path]:
    out = Path(tmp) / "plan.json"
    argv = ["--packages-file", _pkgsfile(tmp, pkgs),
            "--tarballs", _pinsfile(tmp),
            "--flake", str(Path(tmp) / "flake.nix"),
            "--flagship-nix", str(Path(tmp) / "deps.nix"),
            "--json-out", str(out)] + extra
    Path(tmp, "flake.nix").write_text(FLAKE_TEXT, encoding="utf-8")
    Path(tmp, "deps.nix").write_text(FLAGSHIP_TEXT, encoding="utf-8")
    return audit.main(argv), out


class PositiveTests(unittest.TestCase):
    def test_parse_tarball_pins_synthetic_and_real(self) -> None:
        pins = audit.parse_tarball_pins(PINS_TEXT)
        self.assertEqual(pins["text-2.1.3"]["sha256"],
                         "17gqrvcw7hsm64560dypvmvpqfn1zwb772fllwbn9b4x7vj1xfxi")
        self.assertTrue(pins["zlib-0.7.1.1"]["url"].endswith(".tar.gz"))
        real = audit.parse_tarball_pins(
            (ROOT / "nix/hackage-tarballs.nix").read_text(encoding="utf-8"))
        self.assertGreaterEqual(len(real), 30)
        for key, pin in real.items():
            self.assertTrue(pin["url"].endswith(".tar.gz"), key)
            self.assertTrue(pin["sha256"], key)

    def test_nix_provisioned_clibs_from_real_flake(self) -> None:
        prov = audit.nix_provisioned_clibs(
            (ROOT / "flake.nix").read_text(encoding="utf-8"),
            (ROOT / "nix/flagship-native-deps.nix").read_text(encoding="utf-8"))
        self.assertIn("zlib", prov)
        self.assertIn("sqlite", prov)
        self.assertIn("secp256k1", prov)
        self.assertIn("blst", prov)
        self.assertEqual(prov["libsodium"]["provider_lib"], "libsodium-vrf")
        self.assertIn("iohk", prov["libsodium"]["provenance"])
        # Honestly absent from the pinned closure today.
        self.assertNotIn("openssl", prov)
        self.assertNotIn("pcre", prov)

    def test_ready_and_blocked_classification(self) -> None:
        doc = audit.build_audit(
            packages=[
                {"name": "text", "version": "2.1.3", "layer": "L1", "wave": 1},
                {"name": "missing", "version": "9.9", "layer": "L1", "wave": 1},
                {"name": "zlib", "version": "0.7.1.1", "layer": "L1", "wave": 0,
                 "clibs": ["zlib"]},
                {"name": "tlsish", "version": "2.1.3", "layer": "L1", "wave": 2,
                 "clibs": ["openssl"]},
            ],
            layer="L1", shards=2, variants=list(WANT_VARIANTS),
            pins=audit.parse_tarball_pins(PINS_TEXT),
            provisioned=audit.nix_provisioned_clibs(FLAKE_TEXT, FLAGSHIP_TEXT))
        by_name = {p["name"]: p for p in doc["packages"]}
        self.assertEqual(doc["problems"], [])
        self.assertEqual(by_name["text"]["readiness"],
                         {v: "ready" for v in WANT_VARIANTS})
        self.assertEqual(by_name["zlib"]["readiness"]["temurin-jar"], "ready")
        self.assertEqual(by_name["missing"]["readiness"]["ghc-ng-llvm"],
                         "blocked")
        self.assertIn("missing-tarball", by_name["missing"]["reasons"])
        self.assertIn("missing-clib:openssl",
                      by_name["tlsish"]["reasons"])
        self.assertEqual(by_name["tlsish"]["readiness"]["stock-stable-ghc"],
                         "blocked")
        # Shard plan partitions the selected set, deterministically.
        flat = [n for s in doc["shard_plan"] for n in s["packages"]]
        self.assertEqual(sorted(flat), sorted(by_name))
        self.assertEqual(len(flat), len(set(flat)))

    def test_cli_end_to_end_and_deterministic_bytes(self) -> None:
        pkgs = [{"name": "text", "version": "2.1.3", "wave": 1},
                {"name": "zlib", "version": "0.7.1.1", "wave": 0,
                 "clibs": ["zlib"]}]
        with tempfile.TemporaryDirectory() as tmp:
            rc, out = _cli(tmp, pkgs, ["--layer", "L1", "--shards", "2",
                                       "--check"])
            self.assertEqual(rc, 0)
            first = out.read_bytes()
            doc = json.loads(first)
            self.assertEqual(doc["host"], "x86_64-linux-9")
            self.assertEqual(doc["layer"], "L1")
            self.assertEqual(doc["summary"]["ready"], 2)
            rc2, out2 = _cli(tmp, pkgs, ["--layer", "L1", "--shards", "2",
                                         "--check"])
            self.assertEqual(rc2, 0)
            self.assertEqual(out2.read_bytes(), first)

    def test_real_smoke_set_text_is_pinned(self) -> None:
        smoke = matrix.load_smoke_set(ROOT)
        pins = audit.parse_tarball_pins(
            (ROOT / "nix/hackage-tarballs.nix").read_text(encoding="utf-8"))
        prov = audit.nix_provisioned_clibs(
            (ROOT / "flake.nix").read_text(encoding="utf-8"),
            (ROOT / "nix/flagship-native-deps.nix").read_text(encoding="utf-8"))
        doc = audit.build_audit(packages=smoke, layer="L0", shards=3,
                                variants=list(WANT_VARIANTS), pins=pins,
                                provisioned=prov)
        by_name = {p["name"]: p for p in doc["packages"]}
        self.assertIn("text", by_name)
        self.assertTrue(by_name["text"]["tarball"]["pinned"])


class NegativeTests(unittest.TestCase):
    def test_unknown_variant_fails_closed_no_output(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rc, out = _cli(tmp, [{"name": "text", "version": "2.1.3"}],
                           ["--layer", "L1", "--variant", "bogus-variant"])
            self.assertEqual(rc, 2)
            self.assertFalse(out.exists())

    def test_cycle_fails_check(self) -> None:
        pkgs = [{"name": "text", "version": "2.1.3", "depends": ["zlib"]},
                {"name": "zlib", "version": "0.7.1.1", "depends": ["text"]}]
        with tempfile.TemporaryDirectory() as tmp:
            rc, out = _cli(tmp, pkgs, ["--layer", "L1", "--check"])
            self.assertEqual(rc, 2)
            doc = json.loads(out.read_text(encoding="utf-8"))
            self.assertTrue(any("cyclic" in p for p in doc["problems"]))
            self.assertFalse(doc["ok"])

    def test_refused_non_nix_paths_and_unknown_clib(self) -> None:
        pkgs = [{"name": "text", "version": "2.1.3", "clibs": ["zlib"],
                 "clibPaths": {"zlib": "/usr/local/lib/libz.dylib"}},
                {"name": "zlib", "version": "0.7.1.1",
                 "clibs": ["libevil"]}]
        with tempfile.TemporaryDirectory() as tmp:
            rc, out = _cli(tmp, pkgs, ["--layer", "L1", "--check"])
            self.assertEqual(rc, 2)
            doc = json.loads(out.read_text(encoding="utf-8"))
            joined = " ".join(doc["problems"])
            self.assertIn("/usr/local", joined)
            self.assertIn("libevil", joined)
            by_name = {p["name"]: p for p in doc["packages"]}
            self.assertEqual(by_name["text"]["readiness"]["ghc-ng-ncg"],
                             "blocked")

    def test_homebrew_path_refused(self) -> None:
        doc = audit.build_audit(
            packages=[{"name": "text", "version": "2.1.3", "layer": "L1",
                       "clibPaths": {"sqlite": "/opt/homebrew/lib/libsqlite3.dylib"}}],
            layer="L1", shards=1, variants=list(WANT_VARIANTS),
            pins=audit.parse_tarball_pins(PINS_TEXT),
            provisioned=audit.nix_provisioned_clibs(FLAKE_TEXT, FLAGSHIP_TEXT))
        self.assertTrue(any("/opt/homebrew" in p for p in doc["problems"]))

    def test_duplicate_bad_shards_bad_layer(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rc, _ = _cli(tmp, [{"name": "text", "version": "2.1.3"},
                               {"name": "text", "version": "2.1.3"}],
                         ["--layer", "L1", "--check"])
            self.assertEqual(rc, 2)
            rc, _ = _cli(tmp, [{"name": "text", "version": "2.1.3"}],
                         ["--layer", "L1", "--shards", "0"])
            self.assertEqual(rc, 2)
            rc, _ = _cli(tmp, [{"name": "text", "version": "2.1.3"}],
                         ["--layer", "L9"])
            self.assertEqual(rc, 2)


class RegressionTests(unittest.TestCase):
    """Guard against the pre-fix absence and against table duplication."""

    def test_reuses_matrix_and_variant_registries(self) -> None:
        src = (ROOT / "scripts/stackage_l1_audit.py").read_text(
            encoding="utf-8")
        self.assertIn("run_stackage_matrix", src)
        self.assertIn("compiler_variants", src)
        self.assertIs(audit.layer_definitions(),
                      audit.matrix.STACKAGE_LAYERS)
        self.assertEqual(audit.layer_definitions(), matrix.STACKAGE_LAYERS)
        self.assertEqual(tuple(audit.AUDIT_VARIANTS), WANT_VARIANTS)
        for key in audit.AUDIT_VARIANTS:
            self.assertIn(key, VARIANT_BY_KEY)
        self.assertTrue(set(audit.AUDIT_VARIANTS) <= set(VARIANT_ORDER))

    def test_sharding_matches_matrix_select_packages(self) -> None:
        synthetic = [
            {"name": n, "version": "1", "wave": w, "layer": "L1"}
            for n, w in [("b", 1), ("a", 0), ("d", 1), ("c", 0), ("e", 2)]
        ]
        for k in (1, 2, 3):
            want = [p["name"] for p in matrix.select_packages(
                synthetic, packages=None, waves=None, shard=(k, 3),
                layer="L1")]
            got = audit.plan_shards(
                sorted(synthetic, key=lambda p: (p["wave"], p["name"])), 3
            )[k - 1]
            self.assertEqual([p["name"] for p in got], want)


if __name__ == "__main__":
    unittest.main()
