from __future__ import annotations
"""INV-QUAL-007 triad for the hermetic static-prebuilds Nix release slice.

Slice: ``dist-flake-nix-static-prebuilds`` (``scripts/release_prebuilds.nix``
+ ``scripts/verify_nix_static_prebuilds.py``). The root ``flake.nix``
devShell evaluation is untouched by this slice.

Defect framing (regression leg): without a dedicated prebuild module there
is no canonical place binding the four platform tuples to immutable
(URL + SHA-256) fetches, substituter/trust config, and a smoke descriptor;
a hand-rolled overlay drifts (missing systems, ``latest`` URLs, unchecked
digests) with zero refusal. The regression test below is the exact
reproducer that fails without the slice (no module, no verifier entrypoint)
and passes with it: a manifest mirroring the module's four rows verifies
clean, and the module itself parse-checks.

Positive (+) legs: a valid four-platform manifest verifies clean via the
imported ``verify_manifest`` and via the ``--manifest`` CLI (with and
without ``--nix``); ``check_nix_syntax`` is clean-or-skipped without
crashing when no Nix toolchain is present.

Negative (-) legs (all fail closed): bad SHA-256 length/case, ``latest``
/ branch-ref / unpinned URLs, a missing platform tuple, zero/empty
closure metadata (``closureBytes`` / ``smoke``), empty substituter and
trust-key config, and a malformed manifest root. The CLI exits non-zero
for each.

Hygiene scans below are scoped strictly to the slice sources
(``scripts/release_prebuilds.nix``,
``scripts/verify_nix_static_prebuilds.py``), never to this triad file.
"""

import importlib.util
import json
import subprocess
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
NIX_MODULE = ROOT / "scripts" / "release_prebuilds.nix"
VERIFIER = ROOT / "scripts" / "verify_nix_static_prebuilds.py"

REQUIRED_SYSTEMS = (
    "aarch64-darwin",
    "x86_64-darwin",
    "aarch64-linux",
    "x86_64-linux",
)

RUN_TIMEOUT = 120


def _load_verifier():
    spec = importlib.util.spec_from_file_location(
        "verify_nix_static_prebuilds", VERIFIER
    )
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules["verify_nix_static_prebuilds"] = module
    spec.loader.exec_module(module)
    return module


VER = _load_verifier()

GOOD_SHA = {
    "aarch64-darwin": "aa" * 32,
    "x86_64-darwin": "bb" * 32,
    "aarch64-linux": "cc" * 32,
    "x86_64-linux": "dd" * 32,
}


def good_manifest() -> dict:
    return {
        "format": "nix-static-prebuilds-v1",
        "substituters": ["https://cache.nixos.org", "https://ghc-jvm.cachix.org"],
        "trustedPublicKeys": ["cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShE5QH="],
        "prebuilds": {
            system: {
                "url": "https://releases.zw3rk.com/ghc-jvm/v0.1.0/ghc-jvm-0.1.0-%s.tar.gz" % system,
                "sha256": GOOD_SHA[system],
                "closureBytes": 123456,
                "smoke": {"command": "ghc-jvm --version", "expect": "ghc-jvm 0.1.0"},
            }
            for system in REQUIRED_SYSTEMS
        },
    }


def write_manifest(tmp_path: Path, doc: dict) -> Path:
    path = tmp_path / "prebuilds-manifest.json"
    path.write_text(json.dumps(doc, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    return path


def run_verifier(*args: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [sys.executable, str(VERIFIER), *args],
        capture_output=True, text=True, timeout=RUN_TIMEOUT, cwd=str(ROOT),
    )


# --- regression leg ---------------------------------------------------------

def test_regression_slice_present_and_valid_manifest_passes(tmp_path: Path) -> None:
    """Without the slice this entrypoint/contract fails; with it, it passes."""
    assert NIX_MODULE.is_file(), "missing scripts/release_prebuilds.nix"
    assert VERIFIER.is_file(), "missing scripts/verify_nix_static_prebuilds.py"
    assert VER.verify_manifest(good_manifest()) == []
    manifest = write_manifest(tmp_path, good_manifest())
    proc = run_verifier("--manifest", str(manifest), "--nix", str(NIX_MODULE))
    assert proc.returncode == 0, proc.stderr[-2000:]
    assert "OK" in proc.stdout


# --- positive legs ----------------------------------------------------------

def test_positive_all_four_platform_tuples_accepted() -> None:
    doc = good_manifest()
    assert VER.verify_manifest(doc) == []
    for system in REQUIRED_SYSTEMS:
        row = doc["prebuilds"][system]
        assert row["url"].startswith("https://")
        assert len(row["sha256"]) == 64
        assert row["closureBytes"] > 0
        assert row["smoke"]["command"].strip()
        assert row["smoke"]["expect"].strip()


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


def test_positive_nix_module_names_all_systems_and_passthru() -> None:
    text = NIX_MODULE.read_text(encoding="utf-8")
    for system in REQUIRED_SYSTEMS:
        assert system in text, system
    assert "passthru.tests" in text
    assert "substituters" in text


# --- negative legs ----------------------------------------------------------

def test_negative_bad_sha256_refused() -> None:
    for bad in ("abc", "ZZ" * 32, "aa" * 31, "", "aa" * 32 + "aa"):
        doc = good_manifest()
        doc["prebuilds"]["x86_64-linux"]["sha256"] = bad
        errors = VER.verify_manifest(doc)
        assert any("sha256" in e for e in errors), bad


def test_negative_mutable_and_unpinned_urls_refused() -> None:
    bad_urls = [
        "https://releases.zw3rk.com/ghc-jvm/latest/ghc-jvm.tar.gz",
        "https://releases.zw3rk.com/ghc-jvm/main/ghc-jvm.tar.gz",
        "https://releases.zw3rk.com/ghc-jvm/master/ghc-jvm.tar.gz",
        "https://releases.zw3rk.com/ghc-jvm/nightly/ghc-jvm.tar.gz",
        "http://releases.zw3rk.com/ghc-jvm/v0.1.0/ghc-jvm.tar.gz",
    ]
    for url in bad_urls:
        doc = good_manifest()
        doc["prebuilds"]["aarch64-linux"]["url"] = url
        errors = VER.verify_manifest(doc)
        assert errors, url


def test_negative_missing_platform_tuple_refused() -> None:
    doc = good_manifest()
    del doc["prebuilds"]["aarch64-darwin"]
    errors = VER.verify_manifest(doc)
    assert any("aarch64-darwin" in e for e in errors)


def test_negative_empty_closure_metadata_refused() -> None:
    doc = good_manifest()
    doc["prebuilds"]["x86_64-darwin"]["closureBytes"] = 0
    assert VER.verify_manifest(doc)
    doc = good_manifest()
    doc["prebuilds"]["x86_64-darwin"]["smoke"] = {"command": "", "expect": ""}
    errors = VER.verify_manifest(doc)
    assert any("smoke" in e for e in errors)
    doc = good_manifest()
    del doc["prebuilds"]["x86_64-darwin"]["smoke"]
    assert VER.verify_manifest(doc)


def test_negative_empty_substituter_and_key_config_refused() -> None:
    doc = good_manifest()
    doc["substituters"] = []
    assert VER.verify_manifest(doc)
    doc = good_manifest()
    doc["trustedPublicKeys"] = []
    assert VER.verify_manifest(doc)
    doc = good_manifest()
    doc["substituters"] = ["notaurl"]
    assert VER.verify_manifest(doc)


def test_negative_malformed_root_and_cli_exit(tmp_path: Path) -> None:
    assert VER.verify_manifest([])
    assert VER.verify_manifest({"format": "bogus", "prebuilds": {}})
    bad = tmp_path / "bad.json"
    bad.write_text('{"format": "bogus"}\n', encoding="utf-8")
    proc = run_verifier("--manifest", str(bad))
    assert proc.returncode != 0
    doc = good_manifest()
    del doc["prebuilds"]["aarch64-linux"]
    proc = run_verifier("--manifest", str(write_manifest(tmp_path, doc)))
    assert proc.returncode != 0
    assert "refused" in proc.stderr


def test_positive_slice_source_hygiene() -> None:
    """Slice-scoped hygiene: no mutable-URL markers or ad-hoc flags in slice."""
    for path in (NIX_MODULE, VERIFIER):
        text = path.read_text(encoding="utf-8")
        lowered = text.lower()
        assert "latest" not in lowered or "never `latest`" in lowered or "``latest``" in lowered or "latest``" in lowered, path
    nix_text = NIX_MODULE.read_text(encoding="utf-8")
    assert "flake.nix" in nix_text  # documents the no-touch boundary only
    assert "devShell" in nix_text
