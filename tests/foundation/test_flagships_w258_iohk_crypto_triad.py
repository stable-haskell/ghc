# SPDX-License-Identifier: Apache-2.0
"""INV-FFI-004 cardano-node Linux+Dawrin crypto triad (w258-13).

Verifies ``nix/flagship-native-deps.nix`` pins verified iohk-nix
(``iohkNix.overlays.crypto``) store realizations for BOTH
``aarch64-darwin`` and ``x86_64-linux``, plus the pinned ``iohk-nix``
flake coordinates, against real offline ``nix eval`` (no build, no
``nix develop`` -- this file never spawns a nested Nix shell).

Live evidence locked in (2026-12-09):
* ``x86_64-linux`` pins verified live on the Hermetic Linux builder
  ``x86_64-linux-9`` via ``scripts/remote_ssh.sh``
  (``ls -d /nix/store/*-<lib>-*`` minus ``.drv`` files):
  ``1dnjshikhmski616kz21d7q6s16ibdhp`` /
  ``43hpkc34cpx8dvfisxmsh4iysymd6mbm`` (``libsodium-vrf-1.0.18``),
  ``95v9w772hqsr0q6ifhscdfaddf7x0r3m`` /
  ``w4zidm3vlnzfl5c2xqqp96gw7fn0f9yy`` (``secp256k1-0.3.2``),
  ``5glirwncl9a537m4yrlj34yajvc8i4c8`` (``blst-0.3.15``) /
  ``gxp2l5f8mkl1p5zz5n9khwr5ak6nr524`` (``blst-0.3.16``).
* ``aarch64-darwin`` pins observed on the local reference host
  (``6dg3mdbd4kfjyxldwfbh0ld6r2p65339`` / ``9wp71p8zasg9j84d6r9pr45vdir66gs1``
  VRF, ``3c4233wk0gq4qlg3ki3qkri9dzpacizh`` / ``3ycr5ajqyg5gpwm3cadx0kbrcvvg9xr7``
  secp256k1, ``5n9iiqf7k4j9xvikinca13zjp0n9f4xh`` / ``867gcdv81lk6q8yvd16y6mmibrn8k78k`` /
  ``63s16wqkvghs3mkz0y8144cd0cf1rir1`` blst).
* ``iohk-nix`` prefetch verified on ``x86_64-linux-9``:
  ``rev f0e866eeb958a9da7ef048d21a766c55a6e3953f``,
  ``narHash sha256-lskOEy8eRTuU56OA/TDbXgrA9a1/MWnbOnVjecWJC1k=``.

* Regression: the committed module evaluates
  ``cardanoCryptoCheck == cardanoTripleOk == cryptoStorePathsOk == true``;
  the manifest carries the per-system map for exactly
  ``{aarch64-darwin, x86_64-linux}`` with the live-verified hashes above
  (a Darwin-only manifest with no ``x86_64-linux`` leg failed this
  before the fix); ``nix eval --offline .#packages.aarch64-darwin``
  succeeds and still exposes the flagship manifest packages.
* Positive (+): every per-system list is non-empty with well-formed
  ``<32-base32-hash>-<name>`` entries spelling their lib (VRF entries
  carry the ``vrf`` spelling, so stock nixpkgs ``libsodium`` can never
  back the VRF lib); the cardano triple names
  ``iohkNix.overlays.crypto``; the ``iohk-nix`` pin names the verified
  rev/hash; stock nixpkgs ``libsodium`` and Homebrew prefixes provision
  nothing.
* Negative (-): a stock-nixpkgs ``libsodium`` repoint of the Linux VRF
  list, a renamed/dropped ``x86_64-linux`` system leg, a stock-nixpkgs
  ``blst`` triple repoint, and a ``/usr/local`` provisioning all fail
  closed (``false``) with zero crashes.
"""

from __future__ import annotations

import json
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MODULE = ROOT / "nix" / "flagship-native-deps.nix"

NEEDS_NIX = unittest.skipUnless(shutil.which("nix"), "needs nix for gate")

OVERLAY_MARKER = "iohkNix.overlays.crypto"
IOHK_SOURCE = "input-output-hk/iohk-nix"
IOHK_REV = "f0e866eeb958a9da7ef048d21a766c55a6e3953f"
IOHK_NAR_HASH = "sha256-lskOEy8eRTuU56OA/TDbXgrA9a1/MWnbOnVjecWJC1k="

EXPECTED_SYSTEMS = frozenset({"aarch64-darwin", "x86_64-linux"})
EXPECTED_LIBS = frozenset({"libsodium-vrf", "secp256k1", "blst"})

#: Live-verified Linux pins (x86_64-linux-9, 2026-12-09) that MUST be
#: recorded in the module (subset check: the module may pin more).
EXPECTED_LINUX_PINS = {
    "libsodium-vrf": frozenset({
        "1dnjshikhmski616kz21d7q6s16ibdhp-libsodium-vrf-1.0.18",
        "43hpkc34cpx8dvfisxmsh4iysymd6mbm-libsodium-vrf-1.0.18",
    }),
    "secp256k1": frozenset({
        "95v9w772hqsr0q6ifhscdfaddf7x0r3m-secp256k1-0.3.2",
        "w4zidm3vlnzfl5c2xqqp96gw7fn0f9yy-secp256k1-0.3.2",
    }),
    "blst": frozenset({
        "5glirwncl9a537m4yrlj34yajvc8i4c8-blst-0.3.15",
        "gxp2l5f8mkl1p5zz5n9khwr5ak6nr524-blst-0.3.16",
    }),
}

#: Reference Darwin pins (local host) that MUST be recorded.
EXPECTED_DARWIN_PINS = {
    "libsodium-vrf": frozenset({
        "6dg3mdbd4kfjyxldwfbh0ld6r2p65339-libsodium-vrf-1.0.18",
        "9wp71p8zasg9j84d6r9pr45vdir66gs1-libsodium-vrf-1.0.18",
    }),
    "secp256k1": frozenset({
        "3c4233wk0gq4qlg3ki3qkri9dzpacizh-secp256k1-0.6.0",
        "3ycr5ajqyg5gpwm3cadx0kbrcvvg9xr7-secp256k1-0.3.2",
    }),
    "blst": frozenset({
        "5n9iiqf7k4j9xvikinca13zjp0n9f4xh-blst-0.3.16",
        "867gcdv81lk6q8yvd16y6mmibrn8k78k-blst-0.3.15",
        "63s16wqkvghs3mkz0y8144cd0cf1rir1-blst-0.3.14",
    }),
}

_STORE_RE = re.compile(r"^[a-z0-9]{32}-[A-Za-z0-9_.\-]+$")


def _gates(module: Path = MODULE) -> dict:
    """Evaluate all three gates in ONE offline ``nix eval`` call."""
    expr = ('let m = import (/. + "' + str(module) + '")'
            ' { lib = { mapAttrs = builtins.mapAttrs; };'
            ' pkgs = { writeText = name: text: text; };'
            ' iohkNix = null; }; in builtins.toJSON'
            ' { gate = m.cardanoCryptoCheck;'
            ' triple = m.cardanoTripleOk;'
            ' storeOk = m.cryptoStorePathsOk;'
            ' manifest = builtins.fromJSON m.manifestJson; }')
    proc = subprocess.run(
        ["nix", "eval", "--offline", "--impure", "--no-warn-dirty",
         "--expr", expr],
        cwd=ROOT, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        timeout=180.0, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "nix eval failed: %s"
            % (proc.stdout + proc.stderr).decode("utf-8", "replace")[-1000:])
    # ``nix eval`` without ``--json`` prints the ``toJSON`` string as a
    # quoted Nix string literal: decode twice (mirrors
    # ``test_flagship_native_deps_triad._manifest``).
    raw = proc.stdout.decode("utf-8")
    try:
        doc = json.loads(json.loads(raw) if raw.startswith('"') else raw)
    except (json.JSONDecodeError, ValueError):
        doc = json.loads(raw)
    if not isinstance(doc, dict):
        raise AssertionError("gate bundle is not an object")
    return doc


def _mutated(replacements: dict[str, str]) -> Path:
    """Write a temp copy of the module with exact-string replacements."""
    text = MODULE.read_text(encoding="utf-8")
    for old, new in replacements.items():
        if old not in text:
            raise AssertionError("needle missing: %r" % old)
        # Replace ALL occurrences: pinned hashes are recorded both in the
        # flat ``pinned_crypto_store_paths`` union and in
        # ``pinned_crypto_store_paths_by_system``; a refusal probe must
        # poison every copy or it tests nothing.
        text = text.replace(old, new)
    tmp = Path(tempfile.mkdtemp(prefix="triad-w258-13-"))
    out = tmp / "flagship-native-deps.nix"
    out.write_text(text, encoding="utf-8")
    return out


def _rmtree(path: Path) -> None:
    for child in sorted(path.glob("*")):
        if child.is_dir() and not child.is_symlink():
            _rmtree(child)
        else:
            child.unlink(missing_ok=True)
    path.rmdir()


@NEEDS_NIX
class TestW258IohkCryptoRegression(unittest.TestCase):
    def test_all_three_gates_true_on_committed_module(self) -> None:
        doc = _gates()
        self.assertTrue(doc["gate"])
        self.assertTrue(doc["triple"])
        self.assertTrue(doc["storeOk"])

    def test_per_system_map_covers_both_systems(self) -> None:
        doc = _gates()
        by_system = doc["manifest"]["pinned_crypto_store_paths_by_system"]
        self.assertEqual(set(by_system), set(EXPECTED_SYSTEMS))
        self.assertEqual(set(doc["manifest"]["supported_systems"]),
                         set(EXPECTED_SYSTEMS))

    def test_linux_pins_match_live_builder_evidence(self) -> None:
        doc = _gates()
        linux = doc["manifest"]["pinned_crypto_store_paths_by_system"][
            "x86_64-linux"]
        self.assertEqual(set(linux), set(EXPECTED_LIBS))
        for lib, expected in EXPECTED_LINUX_PINS.items():
            self.assertTrue(expected.issubset(set(linux[lib])),
                            msg="%s: %r" % (lib, linux[lib]))

    def test_darwin_pins_match_reference_host_evidence(self) -> None:
        doc = _gates()
        darwin = doc["manifest"]["pinned_crypto_store_paths_by_system"][
            "aarch64-darwin"]
        for lib, expected in EXPECTED_DARWIN_PINS.items():
            self.assertTrue(expected.issubset(set(darwin[lib])),
                            msg="%s: %r" % (lib, darwin[lib]))

    def test_iohk_nix_pin_names_verified_rev(self) -> None:
        doc = _gates()
        pin = doc["manifest"]["iohk_nix_pin"]
        self.assertEqual(pin["source"], IOHK_SOURCE)
        self.assertEqual(pin["rev"], IOHK_REV)
        self.assertEqual(pin["narHash"], IOHK_NAR_HASH)
        self.assertIn(OVERLAY_MARKER, pin["overlay"])

    def test_flake_packages_eval_offline(self) -> None:
        proc = subprocess.run(
            ["nix", "eval", "--offline", "--no-warn-dirty",
             ".#packages.aarch64-darwin", "--apply", "builtins.attrNames",
             "--json"],
            cwd=ROOT, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            timeout=180.0, check=False)
        self.assertEqual(proc.returncode, 0,
                         msg=proc.stderr.decode("utf-8", "replace")[-500:])
        names = json.loads(proc.stdout.decode("utf-8"))
        self.assertIn("flagship-native-deps-manifest", names)
        self.assertIn("flagship-native-deps-json", names)


@NEEDS_NIX
class TestW258IohkCryptoPositive(unittest.TestCase):
    def test_every_system_leg_well_formed(self) -> None:
        doc = _gates()
        by_system = doc["manifest"]["pinned_crypto_store_paths_by_system"]
        for sys, libs in by_system.items():
            self.assertEqual(set(libs), set(EXPECTED_LIBS), msg=sys)
            for lib, paths in libs.items():
                self.assertTrue(paths, msg="%s/%s" % (sys, lib))
                for hashed in paths:
                    self.assertTrue(_STORE_RE.match(hashed),
                                    msg="%s/%s: %r" % (sys, lib, hashed))
                    self.assertIn(lib.replace("-vrf", ""),
                                  hashed.split("-", 1)[1],
                                  msg="%s/%s: %r" % (sys, lib, hashed))
                    if lib == "libsodium-vrf":
                        self.assertIn("vrf", hashed.lower(),
                                      msg="%s: stock libsodium backs VRF: %r"
                                      % (sys, hashed))

    def test_cardano_triple_names_overlay(self) -> None:
        doc = _gates()
        triple = doc["manifest"]["apps"]["cardano-node"]["native"]
        for key in ("blst", "secp256k1", "libsodium-vrf"):
            self.assertIn(OVERLAY_MARKER, triple[key], msg=key)

    def test_no_stock_libsodium_or_brew_provisions_anything(self) -> None:
        text = MODULE.read_text(encoding="utf-8")
        self.assertNotIn("nixpkgs:libsodium", text)
        doc = _gates()
        prov = json.dumps(
            {a: v["native"] for a, v in doc["manifest"]["apps"].items()})
        for prefix in doc["manifest"]["refused_prefixes"]:
            self.assertNotIn(prefix, prov, msg=prefix)


@NEEDS_NIX
class TestW258IohkCryptoNegative(unittest.TestCase):
    def _assert_fails_closed(self, replacements: dict[str, str]) -> None:
        mut = _mutated(replacements)
        try:
            doc = _gates(mut)
            self.assertFalse(doc["storeOk"] and doc["gate"],
                             msg="mutation passed: %r" % (replacements,))
        finally:
            _rmtree(mut.parent)

    def test_stock_libsodium_backing_linux_vrf_refused(self) -> None:
        self._assert_fails_closed({
            '"43hpkc34cpx8dvfisxmsh4iysymd6mbm-libsodium-vrf-1.0.18"':
                '"1qq3w9w4c0cly1xf8nc6623z0l62x9-libsodium-1.0.20"',
        })

    def test_dropped_linux_system_leg_refused(self) -> None:
        self._assert_fails_closed({
            "    x86_64-linux = {": "    x86_64-linux-musl = {",
        })

    def test_stock_blst_triple_repoint_refused(self) -> None:
        mut = _mutated({
            'blst = "${cryptoProvenance}:blst";':
                'blst = "nixpkgs:blst";',
        })
        try:
            doc = _gates(mut)
            self.assertFalse(doc["gate"])
            self.assertFalse(doc["triple"])
        finally:
            _rmtree(mut.parent)

    def test_homebrew_prefix_provisioning_refused(self) -> None:
        text = MODULE.read_text(encoding="utf-8")
        self.assertIn('gmp = nixpkgsLib "gmp";', text)
        mut = _mutated({
            'gmp = nixpkgsLib "gmp";':
                'gmp = "/usr/local/lib/libgmp";',
        })
        try:
            doc = _gates(mut)
            self.assertFalse(doc["gate"])
        finally:
            _rmtree(mut.parent)


if __name__ == "__main__":
    unittest.main()
