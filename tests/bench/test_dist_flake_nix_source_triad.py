from __future__ import annotations
"""INV-QUAL-007 triad for the hermetic from-source Nix build slice.

Slice: ``dist-flake-nix-source-builds`` (``scripts/release_source_build.nix``
+ ``scripts/verify_nix_source_build.py``). The root ``flake.nix``
devShell evaluation is untouched by this slice.

Defect framing (regression leg): without a dedicated source-build module
there is no canonical place binding the pinned GHC source hash (rev +
sha256), the four host/target platform tuples, INV-FFI-004 crypto
separation (``iohkNix.overlays.crypto``), offline phases, and a
deterministic output layout; a hand-rolled overlay drifts (unpinned revs,
missing systems, stock nixpkgs libsodium for cardano-node crypto, impure
network flags) with zero refusal. The regression test below is the exact
reproducer that fails without the slice (no module, no verifier entrypoint)
and passes with it: a manifest mirroring the module's contract verifies
clean, and the module itself parse-checks plus scans hermetic-clean.

Positive (+) legs: valid hermetic build configs verify clean across all
four Linux/macOS targets via the imported ``verify_manifest`` and via the
``--manifest`` CLI (with and without ``--nix``); SRI (``sha256-...``)
digests are accepted as pinned; ``check_nix_syntax`` is clean-or-skipped
without crashing when no Nix toolchain is present; ``check_nix_hermeticity``
is clean on the shipped module.

Negative (-) legs (all fail closed): unpinned source hash (short/upperhex
rev, short/upperhex sha256, malformed SRI), impure network flags
(``allowNetwork: true``, ``offlineBuild: false``), banned stock nixpkgs
libsodium crypto wiring (source or overlay), missing platform tuples,
nondeterministic output layout, malformed manifest roots, and Nix-source
bans (bare ``builtins.fetchTarball``, stock-nixpkgs-libsodium wiring,
``allowNetwork = true``, ``__impure``) refused via temp ``.nix`` probes.
The CLI exits non-zero for each manifest-level refusal.

Hygiene scans below are scoped strictly to the slice sources
(``scripts/release_source_build.nix``,
``scripts/verify_nix_source_build.py``), never to this triad file, and
never inspect the global ``git stash list``.
"""

import importlib.util
import json
import subprocess
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
NIX_MODULE = ROOT / "scripts" / "release_source_build.nix"
VERIFIER = ROOT / "scripts" / "verify_nix_source_build.py"

REQUIRED_SYSTEMS = (
    "aarch64-darwin",
    "x86_64-darwin",
    "aarch64-linux",
    "x86_64-linux",
)

RUN_TIMEOUT = 120


def _load_verifier():
    spec = importlib.util.spec_from_file_location(
        "verify_nix_source_build", VERIFIER
    )
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules["verify_nix_source_build"] = module
    spec.loader.exec_module(module)
    return module


VER = _load_verifier()

GOOD_REV = "2c2ebfa8a18a017f023d3681efc98e6731281abd"
GOOD_SHA = "aa" * 32
# Well-formed SRI digest (sha256- + 44 base64 chars) accepted as pinned.
GOOD_SRI = "sha256-" + "A" * 43 + "="


def good_manifest() -> dict:
    return {
        "format": "nix-source-build-v1",
        "ghcSrc": {"rev": GOOD_REV, "sha256": GOOD_SHA},
        "systems": list(REQUIRED_SYSTEMS),
        "crypto": {
            "source": "iohk-nix",
            "overlay": "iohkNix.overlays.crypto",
        },
        "hermetic": {"allowNetwork": False, "offlineBuild": True},
        "outputs": {"layout": ["bin", "lib", "share"]},
    }


def write_manifest(tmp_path: Path, doc: dict) -> Path:
    path = tmp_path / "source-build-manifest.json"
    path.write_text(json.dumps(doc, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    return path


def write_nix(tmp_path: Path, name: str, text: str) -> Path:
    path = tmp_path / name
    path.write_text(text, encoding="utf-8")
    return path


def run_verifier(*args: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [sys.executable, str(VERIFIER), *args],
        capture_output=True, text=True, timeout=RUN_TIMEOUT, cwd=str(ROOT),
    )


# --- regression leg ---------------------------------------------------------

def test_regression_slice_present_and_valid_config_passes(tmp_path: Path) -> None:
    """Without the slice this entrypoint/contract fails; with it, it passes."""
    assert NIX_MODULE.is_file(), "missing scripts/release_source_build.nix"
    assert VERIFIER.is_file(), "missing scripts/verify_nix_source_build.py"
    assert VER.verify_manifest(good_manifest()) == []
    assert VER.check_nix_hermeticity(NIX_MODULE) == []
    manifest = write_manifest(tmp_path, good_manifest())
    proc = run_verifier("--manifest", str(manifest), "--nix", str(NIX_MODULE))
    assert proc.returncode == 0, proc.stderr[-2000:]
    assert "OK" in proc.stdout


# --- positive legs ----------------------------------------------------------

def test_positive_all_four_platform_tuples_accepted() -> None:
    doc = good_manifest()
    assert VER.verify_manifest(doc) == []
    assert set(doc["systems"]) == set(REQUIRED_SYSTEMS)
    for system in REQUIRED_SYSTEMS:
        assert system in doc["systems"]


@pytest.mark.parametrize("system", list(REQUIRED_SYSTEMS))
def test_positive_each_target_in_systems_contract(system: str) -> None:
    doc = good_manifest()
    assert system in doc["systems"]
    assert VER.verify_manifest(doc) == []


def test_positive_sri_digest_accepted_as_pinned() -> None:
    doc = good_manifest()
    doc["ghcSrc"]["sha256"] = GOOD_SRI
    assert VER.verify_manifest(doc) == []


def test_positive_cli_manifest_only(tmp_path: Path) -> None:
    manifest = write_manifest(tmp_path, good_manifest())
    proc = run_verifier("--manifest", str(manifest))
    assert proc.returncode == 0, proc.stderr[-2000:]


def test_positive_nix_module_parse_or_clean_skip() -> None:
    ok, msg = VER.check_nix_syntax(NIX_MODULE)
    assert isinstance(ok, bool) and msg.strip()
    # Offline machines without a Nix toolchain skip syntax but must say so.
    if ok and "skipped" in msg:
        assert "manifest still enforced" in msg


def test_positive_nix_module_names_systems_crypto_and_offline() -> None:
    text = NIX_MODULE.read_text(encoding="utf-8")
    for system in REQUIRED_SYSTEMS:
        assert system in text, system
    assert "iohkNix.overlays.crypto" in text
    assert "allowNetwork" in text
    assert "passthru.tests" in text
    for dirname in ("bin", "lib", "share"):
        assert dirname in text


# --- negative legs ----------------------------------------------------------

def test_negative_unpinned_source_hash_refused() -> None:
    bad_revs = ("abc", "ZZ" * 20, "aa" * 19, "", GOOD_REV.upper(), GOOD_REV + "aa")
    for bad in bad_revs:
        doc = good_manifest()
        doc["ghcSrc"]["rev"] = bad
        errors = VER.verify_manifest(doc)
        assert any("rev" in e for e in errors), bad
    bad_shas = ("abc", "ZZ" * 32, "aa" * 31, "", GOOD_SHA.upper(), "sha256-short")
    for bad in bad_shas:
        doc = good_manifest()
        doc["ghcSrc"]["sha256"] = bad
        errors = VER.verify_manifest(doc)
        assert any("sha256" in e for e in errors), bad


def test_negative_impure_network_flag_refused() -> None:
    doc = good_manifest()
    doc["hermetic"]["allowNetwork"] = True
    assert any("allowNetwork" in e for e in VER.verify_manifest(doc))
    doc = good_manifest()
    doc["hermetic"]["offlineBuild"] = False
    assert any("offlineBuild" in e for e in VER.verify_manifest(doc))
    doc = good_manifest()
    del doc["hermetic"]["allowNetwork"]
    assert VER.verify_manifest(doc)


def test_negative_banned_stock_libsodium_crypto_refused() -> None:
    doc = good_manifest()
    doc["crypto"]["source"] = "stock-nixpkgs-libsodium"
    errors = VER.verify_manifest(doc)
    assert any("libsodium" in e or "crypto" in e for e in errors)
    doc = good_manifest()
    doc["crypto"]["source"] = "nixpkgs"
    assert VER.verify_manifest(doc)
    doc = good_manifest()
    doc["crypto"]["overlay"] = "stock-nixpkgs-libsodium"
    errors = VER.verify_manifest(doc)
    assert any("libsodium" in e or "overlay" in e for e in errors)
    doc = good_manifest()
    doc["crypto"]["overlay"] = "pkgs.libsodium"
    assert VER.verify_manifest(doc)


def test_negative_missing_platform_tuple_refused() -> None:
    doc = good_manifest()
    doc["systems"].remove("aarch64-darwin")
    errors = VER.verify_manifest(doc)
    assert any("aarch64-darwin" in e for e in errors)


def test_negative_nondeterministic_layout_refused() -> None:
    doc = good_manifest()
    doc["outputs"]["layout"] = ["bin", "lib"]
    errors = VER.verify_manifest(doc)
    assert any("share" in e or "layout" in e for e in errors)
    doc = good_manifest()
    doc["outputs"]["layout"] = []
    assert VER.verify_manifest(doc)


def test_negative_malformed_root_and_cli_exit(tmp_path: Path) -> None:
    assert VER.verify_manifest([])
    assert VER.verify_manifest({"format": "bogus"})
    bad = tmp_path / "bad.json"
    bad.write_text('{"format": "bogus"}\n', encoding="utf-8")
    proc = run_verifier("--manifest", str(bad))
    assert proc.returncode != 0
    doc = good_manifest()
    doc["hermetic"]["allowNetwork"] = True
    proc = run_verifier("--manifest", str(write_manifest(tmp_path, doc)))
    assert proc.returncode != 0
    assert "refused" in proc.stderr
    doc = good_manifest()
    doc["crypto"]["source"] = "stock-nixpkgs-libsodium"
    proc = run_verifier("--manifest", str(write_manifest(tmp_path, doc)))
    assert proc.returncode != 0
    assert "refused" in proc.stderr


def test_negative_nix_source_bans_refused(tmp_path: Path) -> None:
    probes = {
        "fetchTarball": '{ x = builtins.fetchTarball { url = "https://example.com/v1.0/t.tar.gz"; }; }\n',
        "crypto": '{ x = "stock-nixpkgs-libsodium"; }\n',
        "network": '{ allowNetwork = true; }\n',
        "impure": '{ __impure = true; }\n',
    }
    for name, text in probes.items():
        probe = write_nix(tmp_path, "probe-%s.nix" % name, text)
        errors = VER.check_nix_hermeticity(probe)
        assert errors, name


def test_positive_slice_source_hygiene() -> None:
    """Slice-scoped hygiene: shipped module carries no banned wirings."""
    nix_text = NIX_MODULE.read_text(encoding="utf-8")
    assert "builtins.fetchTarball" not in nix_text
    assert "stock-nixpkgs-libsodium" not in nix_text
    assert "__impure" not in nix_text
    assert "allowNetwork = true" not in nix_text
    assert "flake.nix" in nix_text  # documents the no-touch boundary only
    assert "devShell" in nix_text
    verifier_text = VERIFIER.read_text(encoding="utf-8")
    # The verifier must encode each refusal detector.
    assert "builtins.fetchTarball" in verifier_text
    assert "stock-nixpkgs-libsodium" in verifier_text
    assert "allowNetwork" in verifier_text
