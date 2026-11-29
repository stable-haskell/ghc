# SPDX-License-Identifier: Apache-2.0
"""INV-FFI-004 flagship native-deps triad (``nix/flagship-native-deps.nix``).

Verifies the ``iohkNix.overlays.crypto`` (``blst``, ``secp256k1``,
``libsodium`` VRF) Nix schema + native C library provisioning against
real Nix evaluation (offline, no build), with an ``INV-QUAL-007``
``+`` / ``-`` / regression triad.

Scope is deliberately disjoint from
``tests/foundation/test_flagship_real_builds_triad.py`` (owned by
another lane): that file owns the ``cardanoCryptoCheck`` Homebrew
refusal leg and the real-builds driver.  This file owns the
per-triple provisioning gate (``cardanoTripleOk``), the nine wave-1/2
app coverage match, and the pinned-store manifest shape.

* Regression: the committed module evaluates ``gate == triple == true``;
  repointing cardano ``blst`` at stock nixpkgs evaluated ``true`` before
  the ``cardanoTripleOk`` fix (fail-open) and ``false`` after; the
  manifest app keys match the nine wave apps built by
  ``scripts/run_flagship_real_builds.py`` (``PINNED_VERSIONS`` minus the
  ``happy-lib`` helper library): ``alex``, ``happy``, ``hscolour``,
  ``ShellCheck``, ``cabal-install``, ``pandoc``, ``ghcup``,
  ``simplex-chat``, ``cardano-node``.  (``hlint``/``crypton`` are not
  flagship apps in that script, so the manifest correctly omits them.)
* Positive (+): every cardano triple value names the iohk-nix crypto
  overlay, every pinned ``/nix/store`` path is well-formed, all common
  native libs are ``nixpkgs``-pinned, and no refused prefix provisions
  any app.
* Negative (-): stock-nixpkgs ``libsodium-vrf``/``secp256k1`` repoints,
  ``/usr/local`` provisioning, and an emptied triple value all fail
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

#: The nine wave-1/2 flagship apps (mirrors ``PINNED_VERSIONS`` in
#: ``scripts/run_flagship_real_builds.py``; ``happy-lib`` is a library
#: dep of ``happy``, not an app).  Hardcoded (not imported) to stay
#: hermetic and disjoint from the lane editing that script.
EXPECTED_APPS = frozenset({
    "alex", "happy", "hscolour", "ShellCheck", "cabal-install",
    "pandoc", "ghcup", "simplex-chat", "cardano-node",
})

NEEDS_NIX = unittest.skipUnless(shutil.which("nix"), "needs nix for gate")

_STORE_RE = re.compile(r"^[a-z0-9]{32}-[A-Za-z0-9_.\-]+$")


def _eval(attr: str, module: Path = MODULE) -> str:
    """Evaluate ``m.<attr>`` on ``module`` via real offline ``nix eval``."""
    expr = ('let m = import (/. + "' + str(module) + '")'
            ' { lib = { mapAttrs = builtins.mapAttrs; };'
            ' pkgs = { writeText = name: text: text; };'
            ' iohkNix = null; }; in m.' + attr)
    proc = subprocess.run(
        ["nix", "eval", "--offline", "--impure", "--no-warn-dirty",
         "--expr", expr],
        cwd=ROOT, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        timeout=180.0, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "nix eval of %s failed: %s" % (
                attr,
                (proc.stdout + proc.stderr).decode(
                    "utf-8", "replace")[-1000:]))
    return proc.stdout.decode("utf-8").strip()


def _manifest(module: Path = MODULE) -> dict:
    """Evaluate and parse ``m.manifestJson`` on ``module``."""
    raw = _eval("manifestJson", module)
    try:
        doc = json.loads(json.loads(raw) if raw.startswith('"') else raw)
    except (json.JSONDecodeError, ValueError):
        doc = json.loads(raw)
    if not isinstance(doc, dict):
        raise AssertionError("manifestJson is not an object")
    return doc


def _mutated(replacements: dict[str, str]) -> Path:
    """Write a temp copy of the module with exact-string replacements.

    Returns the temp path (caller owns cleanup via ``TemporaryDirectory``).
    """
    text = MODULE.read_text(encoding="utf-8")
    for old, new in replacements.items():
        if old not in text:
            raise AssertionError("needle missing: %r" % old)
        text = text.replace(old, new, 1)
    tmp = Path(tempfile.mkdtemp(prefix="triad-nativedeps-"))
    out = tmp / "flagship-native-deps.nix"
    out.write_text(text, encoding="utf-8")
    return out


@NEEDS_NIX
class TestNativeDepsRegression(unittest.TestCase):
    def test_gate_and_triple_true_on_committed_module(self) -> None:
        self.assertEqual(_eval("cardanoCryptoCheck"), "true")
        self.assertEqual(_eval("cardanoTripleOk"), "true")

    def test_stock_nixpkgs_blst_repoint_fails_closed(self) -> None:
        """Fail-open closure: stock-nixpkgs ``blst`` once passed (``true``).

        Before ``cardanoTripleOk`` the whole-manifest match still saw the
        provenance declaration strings, so this mutation evaluated
        ``true``.  It must now evaluate ``false``.
        """
        needle = 'blst = "${cryptoProvenance}:blst";'
        mut = _mutated({needle: 'blst = "nixpkgs:blst";'})
        try:
            self.assertEqual(_eval("cardanoCryptoCheck", mut), "false")
            self.assertEqual(_eval("cardanoTripleOk", mut), "false")
        finally:
            shutil.rmtree(mut.parent, ignore_errors=True)

    def test_app_coverage_matches_nine_wave_apps(self) -> None:
        doc = _manifest()
        self.assertEqual(set(doc["apps"]), set(EXPECTED_APPS))

    def test_manifest_schema_fields(self) -> None:
        doc = _manifest()
        self.assertEqual(doc["schema"], 1)
        self.assertEqual(doc["inv"], "INV-FFI-004")
        self.assertEqual(doc["iohk_nix_input"], "absent-offline")
        self.assertIn("iohkNix.overlays.crypto", doc["crypto_provenance"])
        self.assertIn("stock nixpkgs libsodium", doc["refused_libsodium"])
        pinned = doc["pinned_crypto_store_paths"]
        self.assertEqual(set(pinned),
                         {"libsodium-vrf", "secp256k1", "blst"})
        for kind, paths in pinned.items():
            self.assertTrue(paths, msg=kind)
            for hashed in paths:
                name = hashed.split("-", 1)[1] if "-" in hashed else hashed
                self.assertTrue(
                    _STORE_RE.match(hashed), msg="%s: %r" % (kind, hashed))
                self.assertIn(kind.replace("-vrf", ""), name)


@NEEDS_NIX
class TestNativeDepsPositive(unittest.TestCase):
    def test_cardano_triple_names_overlay(self) -> None:
        doc = _manifest()
        triple = doc["apps"]["cardano-node"]["native"]
        for key in ("blst", "secp256k1", "libsodium-vrf"):
            self.assertIn("iohkNix.overlays.crypto", triple[key],
                           msg=key)

    def test_common_native_all_nixpkgs_pinned(self) -> None:
        doc = _manifest()
        triple = doc["apps"]["cardano-node"]["native"]
        for key in ("zlib", "gmp", "ncurses", "libffi"):
            self.assertTrue(triple[key].startswith("nixpkgs:"),
                            msg="%s: %r" % (key, triple[key]))

    def test_pure_apps_have_no_native_libs(self) -> None:
        doc = _manifest()
        for app in ("alex", "happy", "hscolour", "ShellCheck"):
            self.assertEqual(doc["apps"][app]["native"], {}, msg=app)

    def test_no_refused_prefix_provisions_any_app(self) -> None:
        doc = _manifest()
        # Provisioning values only: ``notes`` deliberately *mention*
        # refusals (``openssl refused ...``), which is not provisioning.
        prov = json.dumps({a: v["native"] for a, v in doc["apps"].items()})
        for prefix in doc["refused_prefixes"]:
            self.assertNotIn(prefix, prov, msg=prefix)
        self.assertNotIn("openssl", prov.lower())


@NEEDS_NIX
class TestNativeDepsNegative(unittest.TestCase):
    def _assert_fails_closed(self, replacements: dict[str, str]) -> None:
        mut = _mutated(replacements)
        try:
            self.assertEqual(_eval("cardanoCryptoCheck", mut), "false")
        finally:
            shutil.rmtree(mut.parent, ignore_errors=True)

    def test_stock_libsodium_vrf_refused(self) -> None:
        self._assert_fails_closed({
            '"${cryptoProvenance}:libsodium-vrf (VRF; NEVER stock nixpkgs libsodium)"':  # noqa: E501
                '"nixpkgs:libsodium"',
        })

    def test_stock_secp256k1_refused(self) -> None:
        self._assert_fails_closed({
            'secp256k1 = "${cryptoProvenance}:secp256k1";':
                'secp256k1 = "nixpkgs:secp256k1";',
        })

    def test_usr_local_provisioning_refused(self) -> None:
        text = MODULE.read_text(encoding="utf-8")
        self.assertIn('gmp = nixpkgsLib "gmp";', text)
        self._assert_fails_closed({
            'gmp = nixpkgsLib "gmp";': 'gmp = "/usr/local/lib/libgmp";',
        })

    def test_emptied_triple_value_refused(self) -> None:
        self._assert_fails_closed({
            'blst = "${cryptoProvenance}:blst";': 'blst = "";',
        })


if __name__ == "__main__":
    unittest.main()
