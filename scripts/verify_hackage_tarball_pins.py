#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Offline Hackage tarball pin verifier (``INV-FFI-004``).

Audits ``nix/hackage-tarballs.nix`` plus the flagship runner tarball
pins (``alex``, ``happy``, ``hscolour``, ``ShellCheck``,
``cabal-install``, ``pandoc``, ``ghcup``, ``simplex-chat``,
``cardano-node``) without evaluating Nix, touching the network, or
requiring a toolchain: pure text audit, so it runs inside an active
Nix shell as well as outside it.

Checks per pin entry:

1. SHA-256 format: exactly 52 chars from the nix base32 alphabet,
   decoding LSB-first to exactly 32 bytes.
2. Version uniqueness and key/URL consistency: no duplicate keys, no
   duplicate ``(package, version)`` pairs, no duplicate
   ``(url, sha256)`` pairs, and every key ``<pkg>-<ver>`` matches its
   ``url`` (``.../package/<key>/<key>.tar.gz``).
3. Zero mutable URLs / floating refs: ``https://hackage.haskell.org``
   only; any ``github.com``/``gitlab``/``archive/``/``tarball/``,
   query/fragment, ``.git``, branch word (``master``/``main``/
   ``HEAD``/``latest``/``trunk``/``nightly``), or nix git-fetcher
   attribute (``fetchgit``/``fetchFromGitHub``/``rev``/``ref``/
   ``branch``/``allRefs``) fails closed.

Fail-closed refusal: ``verify()`` returns a non-empty error list on
any corrupt entry, ``resolve()`` raises ``PinError`` on corrupt or
unpinned entries, and ``--check`` exits 2. Apps with no offline sdist
by runner design (``ShellCheck``, ``cabal-install``, ``pandoc``,
``ghcup``, ``simplex-chat``, ``cardano-node``) report
``HONEST-GAP`` -- the documented ``MISSING_OFFLINE_SOURCE`` /
prebuilt-store-binary contract -- and fail only under
``--require-all``. Entries that must resolve offline (``alex``,
``happy``, ``happy-lib``, ``hscolour``) fail when unpinned.

Only the standard library is used. No subprocess, no network.
"""
from __future__ import annotations

import argparse
import json
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
DEFAULT_PINS_FILE = ROOT / "nix" / "hackage-tarballs.nix"

#: Nix base32 alphabet (fixed-output derivations).
_NIX_B32 = "0123456789abcdfghijklmnpqrsvwxyz"
_NIX_B32_SET = frozenset(_NIX_B32)

#: Flagship apps and their canonical pinned versions from the audit.
#: Provenance: ``scripts/run_flagship_tools_real.py`` ``TOOLS``
#: (alex 3.5.4.0, happy 2.1.7, hscolour 1.25, ShellCheck 0.11.0),
#: ``scripts/run_flagship_wave2_real.py`` ``TOOLS`` (ShellCheck 0.11.0,
#: cabal-install 3.17.0.1), ``scripts/run_flagship_real_builds.py``
#: ``PINNED`` (pandoc 3.7.0.2, ghcup 0.2.6.2, simplex-chat 6.2.0,
#: cardano-node 10.5.2), ``scripts/run_flagship_wave4_real.py``
#: ``TOOLS`` (simplex-chat 6.2.0, cardano-node 10.5.2),
#: ``nix/cabal-install-317.nix`` + ``scripts/verify_cabal_install_317.py``
#: (cabal-install 3.17.0.1, built from flake-locked cabal-src).
#: ``None`` version means the runner declares no pinned offline sdist
#: (glob/prebuilt-binary or honest-gap contract).
EXPECTED_FLAGSHIP: dict[str, dict[str, object]] = {
    "alex": {"version": "3.5.4.0", "pin": "alex-3.5.4.0",
             "required": True},
    "happy": {"version": "2.1.7", "pin": "happy-2.1.7",
              "required": True},
    "happy-lib": {"version": "2.1.7", "pin": "happy-lib-2.1.7",
                  "required": True},
    "hscolour": {"version": "1.25", "pin": "hscolour-1.25",
                 "required": True},
    "ShellCheck": {"version": "0.11.0", "pin": None,
                   "required": False,
                   "note": "no sdist by design; prebuilt store binary"},
    "cabal-install": {"version": "3.17.0.1", "pin": None,
                      "required": False,
                      "note": "offline build from flake-locked cabal-src, "
                      "not a Hackage sdist pin"},
    "pandoc": {"version": "3.7.0.2", "pin": None, "required": False,
               "note": "honest MISSING_OFFLINE_SOURCE until pins appear"},
    "ghcup": {"version": "0.2.6.2", "pin": None, "required": False,
              "note": "honest MISSING_OFFLINE_SOURCE until pins appear"},
    "simplex-chat": {"version": "6.2.0", "pin": None, "required": False,
                     "note": "honest MISSING_OFFLINE_SOURCE; matches "
                     "wave4 TOOLS and real-builds PINNED"},
    "cardano-node": {"version": "10.5.2", "pin": None, "required": False,
                     "note": "honest MISSING_OFFLINE_SOURCE; matches "
                     "wave4 TOOLS and real-builds PINNED"},
}

#: Cross-track version note found during the audit (informational, not
#: an error): the probe/matrix track pins ``cabal-install 3.17.0.0``
#: (``scripts/run_flagship_apps_matrix.py`` plan seeds,
#: ``scripts/eco_ghcup.py``, ``scripts/run_flagship_real_builds.py``
#: ``PINNED``) while the offline-built artifact track pins
#: ``3.17.0.1`` (``nix/cabal-install-317.nix``,
#: ``scripts/verify_cabal_install_317.py``,
#: ``scripts/run_flagship_wave2_real.py``). Owned by other lanes;
#: recorded here so the drift cannot silently widen.
CROSS_TRACK_NOTES = (
    "cabal-install: probe/matrix track pins 3.17.0.0 "
    "(run_flagship_apps_matrix.py, eco_ghcup.py, "
    "run_flagship_real_builds.py PINNED) vs offline-built 3.17.0.1 "
    "(nix/cabal-install-317.nix, verify_cabal_install_317.py, "
    "run_flagship_wave2_real.py)",
)

#: Substrings that mark a mutable / floating upstream reference.
_MUTABLE_MARKERS = ("github.com", "gitlab.com", "/archive/", "/tarball/",
                    "?", "#", ".git", "/master", "/main", "/HEAD",
                    "=master", "=main", "=HEAD", "latest", "trunk",
                    "nightly", "fetchgit", "fetchFromGitHub", "allRefs")

_PINS_RE = re.compile(
    r'"([^"]+)"\s*=\s*fetchurl\s*\{\s*url\s*=\s*"([^"]+)"\s*;\s*'
    r'sha256\s*=\s*"([^"]+)"\s*;\s*\}', re.DOTALL)
_KEY_RE = re.compile(r'"([^"]+)"\s*=')
_ATTR_RE = re.compile(r"\b(rev|ref|branch)\b\s*=")
_URL_RE = re.compile(
    r"^https://hackage\.haskell\.org/package/([^/]+)/\1\.tar\.gz$")


class PinError(Exception):
    """Fail-closed refusal to resolve a corrupt or unpinned entry."""


def nix_b32_decode(digest: str) -> bytes:
    """Decode nix base32 (LSB-first, string-reversed) to raw bytes."""
    bits = 0
    nbits = 0
    out = bytearray()
    for ch in digest.strip()[::-1]:
        idx = _NIX_B32.find(ch)
        if idx < 0:
            raise ValueError(f"bad nix base32 char: {ch!r}")
        bits |= idx << nbits
        nbits += 5
        while nbits >= 8:
            out.append(bits & 0xFF)
            bits >>= 8
            nbits -= 8
    return bytes(out)


def parse_pins(text: str) -> tuple[dict[str, dict[str, str]], list[str]]:
    """Parse pins text; return ``(pins, errors)`` (never raises)."""
    pins: dict[str, dict[str, str]] = {}
    errors: list[str] = []
    for name, url, digest in _PINS_RE.findall(text):
        if name in pins:
            errors.append(f"duplicate pin key: {name}")
            continue
        pins[name] = {"url": url, "nix_sha256": digest}
    if not pins:
        errors.append("no fetchurl pins parsed")
    return pins, errors


def check_hash_format(name: str, digest: str) -> list[str]:
    """Check one nix sha256 (format leg)."""
    errors = []
    if len(digest) != 52 or any(c not in _NIX_B32_SET for c in digest):
        return [f"{name}: sha256 is not 52-char nix base32: "
                f"{digest!r}"]
    try:
        raw = nix_b32_decode(digest)
    except ValueError as exc:
        return [f"{name}: sha256 undecodable: {exc}"]
    if len(raw) != 32:
        errors.append(f"{name}: sha256 decodes to {len(raw)} bytes, "
                      "not 32")
    return errors


def check_url_hygiene(name: str, url: str) -> list[str]:
    """Check one URL (mutable/floating-ref leg)."""
    lowered = url.lower()
    for marker in _MUTABLE_MARKERS:
        if marker.lower() in lowered:
            return [f"{name}: mutable/floating URL marker "
                    f"{marker!r} in {url!r}"]
    if not _URL_RE.match(url):
        return [f"{name}: URL is not a pinned Hackage sdist URL: "
                f"{url!r}"]
    stem = url.rsplit("/", 1)[-1].removesuffix(".tar.gz")
    if stem != name:
        return [f"{name}: URL stem {stem!r} does not match key"]
    return []


def verify_text(text: str) -> list[str]:
    """Verify pins-file text; return error list (empty when clean)."""
    errors: list[str] = []
    if re.search(r"\b(fetchgit|fetchFromGitHub|allRefs)\b", text):
        errors.append("git-fetcher attribute refused "
                      "(INV-FFI-004: Nix flakes / fixed-output only)")
    if _ATTR_RE.search(text):
        errors.append("git-revision attribute (rev/ref/branch) refused "
                      "(INV-FFI-004: no floating refs)")
    pins, parse_errors = parse_pins(text)
    errors.extend(parse_errors)
    seen_pairs: dict[str, str] = {}
    seen_digests: dict[str, str] = {}
    for name, pin in pins.items():
        errors.extend(check_hash_format(name, pin["nix_sha256"]))
        errors.extend(check_url_hygiene(name, pin["url"]))
        pair = f"{pin['url']}\x00{pin['nix_sha256']}"
        if pair in seen_pairs:
            errors.append(f"{name}: duplicate (url, sha256) of "
                          f"{seen_pairs[pair]}")
        else:
            seen_pairs[pair] = name
        digest = pin["nix_sha256"]
        if digest in seen_digests:
            errors.append(f"{name}: duplicate sha256 of "
                          f"{seen_digests[digest]}")
        else:
            seen_digests[digest] = name
    keys = _KEY_RE.findall(text)
    if len(keys) != len(set(keys)):
        dupes = sorted({k for k in keys if keys.count(k) > 1})
        errors.append(f"duplicate attribute keys: {dupes}")
    return errors


def verify_file(pins_file: Path) -> tuple[dict[str, dict[str, str]],
                                          list[str]]:
    """Verify a pins file; return ``(pins, errors)``."""
    if not pins_file.is_file():
        return {}, [f"pins file missing: {pins_file}"]
    try:
        text = pins_file.read_text(encoding="utf-8")
    except OSError as exc:
        return {}, [f"cannot read pins file: {exc}"]
    errors = verify_text(text)
    pins, _ = parse_pins(text)
    return pins, errors


def flagship_coverage(pins: dict[str, dict[str, str]],
                      require_all: bool = False) -> tuple[list[dict], list[str]]:
    """Map flagship apps to PINNED / HONEST-GAP; gaps fail iff required."""
    rows: list[dict] = []
    errors: list[str] = []
    for app, spec in EXPECTED_FLAGSHIP.items():
        stem = spec["pin"]
        if isinstance(stem, str) and stem in pins:
            rows.append({"app": app, "status": "PINNED",
                         "version": spec["version"], "pin": stem})
        elif spec.get("required") or require_all:
            errors.append(f"{app}: unpinned offline tarball "
                          f"(expected {spec['version']})")
            rows.append({"app": app, "status": "UNPINNED",
                         "version": spec["version"], "pin": stem})
        else:
            rows.append({"app": app, "status": "HONEST-GAP",
                         "version": spec["version"], "pin": stem,
                         "note": spec.get("note", "")})
    return rows, errors


def resolve(pins: dict[str, dict[str, str]], app: str,
            version: str | None = None) -> dict[str, str]:
    """Resolve one app's offline pin; raise ``PinError`` fail-closed."""
    spec = EXPECTED_FLAGSHIP.get(app)
    if spec is None:
        raise PinError(f"unknown flagship app: {app!r}")
    want = version or spec["version"]
    if not isinstance(want, str):
        raise PinError(f"{app}: no pinned version declared")
    stem = f"{app}-{want}" if app != "happy-lib" else f"happy-lib-{want}"
    pin = pins.get(stem)
    if pin is None:
        raise PinError(f"{app}: unpinned offline tarball "
                       f"(expected {stem})")
    if check_hash_format(stem, pin["nix_sha256"]):
        raise PinError(f"{app}: corrupt sha256 for {stem}")
    if check_url_hygiene(stem, pin["url"]):
        raise PinError(f"{app}: mutable URL for {stem}")
    return {"app": app, "pin": stem, "url": pin["url"],
            "nix_sha256": pin["nix_sha256"],
            "sha256": nix_b32_decode(pin["nix_sha256"]).hex()}


def build_report(pins_file: Path = DEFAULT_PINS_FILE,
                 require_all: bool = False) -> dict:
    """Full verification report (JSON-serializable, sorted keys)."""
    pins, errors = verify_file(pins_file)
    coverage, coverage_errors = flagship_coverage(pins, require_all)
    errors.extend(coverage_errors)
    return {"tool": "verify_hackage_tarball_pins.py",
            "schema": 1,
            "pins_file": str(pins_file),
            "pin_count": len(pins),
            "coverage": coverage,
            "cross_track_notes": list(CROSS_TRACK_NOTES),
            "problems": sorted(errors),
            "overall": "pass" if not errors else "fail"}


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Verify offline Hackage tarball pins (INV-FFI-004).")
    parser.add_argument("--check", action="store_true",
                        help="verify pins file and flagship coverage")
    parser.add_argument("--require-all", action="store_true",
                        help="fail when any flagship app lacks a pin")
    parser.add_argument("--pins-file", default=str(DEFAULT_PINS_FILE),
                        help="alternate nix/hackage-tarballs.nix path")
    parser.add_argument("--resolve", metavar="APP",
                        help="resolve one flagship app pin or refuse")
    parser.add_argument("--json", action="store_true",
                        help="print the JSON report (with --check)")
    args = parser.parse_args(argv)
    pins_file = Path(args.pins_file)

    if args.resolve is not None:
        pins, errors = verify_file(pins_file)
        if errors:
            print(f"refused: pins file corrupt "
                  f"({len(errors)} problem(s))", file=sys.stderr)
            for item in errors:
                print(f"- {item}", file=sys.stderr)
            return 2
        try:
            pin = resolve(pins, args.resolve)
        except PinError as exc:
            print(f"refused: {exc}", file=sys.stderr)
            return 2
        print(json.dumps(pin, indent=2, sort_keys=True))
        return 0

    if args.check:
        report = build_report(pins_file, args.require_all)
        if args.json:
            print(json.dumps(report, indent=2, sort_keys=True))
        elif report["overall"] == "pass":
            print(f"tarball pins passed: {report['pin_count']} pins, "
                  f"{len(report['coverage'])} flagship apps covered "
                  f"({sum(1 for r in report['coverage'] if r['status'] == 'PINNED')} "
                  f"pinned, {sum(1 for r in report['coverage'] if r['status'] != 'PINNED')} "
                  f"honest gaps)")
        else:
            print("tarball pins FAILED", file=sys.stderr)
            for item in report["problems"]:
                print(f"- {item}", file=sys.stderr)
        return 0 if report["overall"] == "pass" else 2

    parser.print_usage(sys.stderr)
    return 1


if __name__ == "__main__":
    sys.exit(main())
