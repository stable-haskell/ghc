# SPDX-License-Identifier: Apache-2.0
"""``+`` / ``-`` / regression triad for offline Hackage tarball pins.

``scripts/verify_hackage_tarball_pins.py`` audits
``nix/hackage-tarballs.nix`` and the flagship runner tarball pins
(``alex``, ``happy``, ``hscolour``, ``ShellCheck``, ``cabal-install``,
``pandoc``, ``ghcup``, ``simplex-chat``, ``cardano-node``) for
``INV-FFI-004``: SHA-256 format, version uniqueness, zero mutable URLs
/ git-HEAD floating refs, and fail-closed refusal on corrupt/unpinned
entries.

``+`` legs verify the live pins file is clean (41 pins, required
offline sdists resolve, honest gaps stay documented).

``-`` legs verify fail-closed refusal: corrupt hashes, mutable URLs,
git-fetcher attributes, duplicate keys, key/URL mismatches, unpinned
resolution, and ``--require-all`` strictness.

Regression legs pin harness defects repaired during implementation
(``findall``-based parsing silently drops duplicate keys, so a
separate key-count check is required; short versions such as
``containers-0.8`` / ``hscolour-1.25`` must stay accepted) and the
cross-track ``cabal-install`` version note found by the audit.

Pure standard library, no subprocess, no network, no Nix evaluation:
safe inside an active Nix shell.
"""
from __future__ import annotations

import json
import sys
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from io import StringIO
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import verify_hackage_tarball_pins as V

PINS_FILE = ROOT / "nix" / "hackage-tarballs.nix"

#: Known-good nix base32 digests lifted from the live pins file.
ALEX_HASH = "1plasa0h85dfcga2h4yd1bqfi8smx4ghscyg299nh3lhqkr71sm9"
HSCOLOUR_HASH = "0z679khnmb6as1zcdb44n9qjk7in32jpm4ldscpqg7jrapd31kjl"
#: Independent oracle from the ``hscolour-1.25`` comment in the pins
#: file (corroborated two ways from the nixpkgs fixed-output
#: derivation): nix base32 -> hex sha256.
HSCOLOUR_HEX = ("54ce30da55599e872fd38d927aa518369e2971b284acc67ed0ca"
                "ac6ae14cc77c")


def _doc(*entries: str) -> str:
    return "{ " + " ".join(entries) + " }"


def _entry(name: str, url: str | None = None,
           digest: str = ALEX_HASH) -> str:
    url = url or (f"https://hackage.haskell.org/package/{name}/"
                  f"{name}.tar.gz")
    return (f'"{name}" = fetchurl {{ url = "{url}"; '
            f'sha256 = "{digest}"; }};')


class TestPinFormatPositive(unittest.TestCase):
    def test_live_pins_file_fully_clean(self) -> None:
        pins, errors = V.verify_file(PINS_FILE)
        self.assertEqual(errors, [])
        self.assertGreaterEqual(len(pins), 40)

    def test_required_offline_sdists_resolve(self) -> None:
        pins, errors = V.verify_file(PINS_FILE)
        self.assertEqual(errors, [])
        for app, stem in (("alex", "alex-3.5.4.0"),
                          ("happy", "happy-2.1.7"),
                          ("hscolour", "hscolour-1.25")):
            with self.subTest(app=app):
                pin = V.resolve(pins, app)
                self.assertEqual(pin["pin"], stem)
                self.assertRegex(pin["sha256"], r"^[0-9a-f]{64}$")

    def test_hscolour_digest_matches_nixpkgs_oracle(self) -> None:
        self.assertEqual(V.nix_b32_decode(HSCOLOUR_HASH).hex(),
                         HSCOLOUR_HEX)

    def test_nix_base32_decoder_rejects_bad_chars(self) -> None:
        with self.assertRaises(ValueError):
            V.nix_b32_decode("!!!!" + "0" * 48)

    def test_coverage_four_pinned_six_honest_gaps(self) -> None:
        report = V.build_report(PINS_FILE)
        self.assertEqual(report["overall"], "pass")
        self.assertEqual(report["problems"], [])
        statuses = {r["app"]: r["status"] for r in report["coverage"]}
        for app in ("alex", "happy", "happy-lib", "hscolour"):
            self.assertEqual(statuses[app], "PINNED")
        for app in ("ShellCheck", "cabal-install", "pandoc", "ghcup",
                    "simplex-chat", "cardano-node"):
            self.assertEqual(statuses[app], "HONEST-GAP")

    def test_check_exits_zero(self) -> None:
        buf = StringIO()
        with redirect_stdout(buf):
            code = V.main(["--check"])
        self.assertEqual(code, 0)
        self.assertIn("tarball pins passed", buf.getvalue())


class TestPinRefusalNegative(unittest.TestCase):
    def _errors(self, text: str) -> list[str]:
        return V.verify_text(text)

    def test_bad_hash_char_fails_closed(self) -> None:
        errs = self._errors(_doc(_entry("synth-a-1.0", digest="!" * 52)))
        self.assertTrue(any("nix base32" in e for e in errs))

    def test_short_hash_fails_closed(self) -> None:
        errs = self._errors(_doc(_entry("synth-a-1.0", digest="abc")))
        self.assertTrue(any("nix base32" in e for e in errs))

    def test_github_master_url_refused(self) -> None:
        errs = self._errors(_doc(_entry(
            "synth-a-1.0",
            url="https://github.com/example/synth-a/archive/master.tar.gz")))
        self.assertTrue(any("mutable/floating" in e for e in errs))

    def test_archive_head_and_dotgit_urls_refused(self) -> None:
        for url in ("https://hackage.haskell.org/package/x-1/x-1.tar.gz?rev=HEAD",
                    "https://example.com/x/archive/HEAD.tar.gz",
                    "https://example.com/x.git"):
            with self.subTest(url=url):
                errs = self._errors(_doc(_entry("x-1", url=url)))
                self.assertTrue(errs, url)

    def test_git_fetcher_attributes_refused(self) -> None:
        text = ('{ "x-1.0" = fetchgit { url = "https://example.com/x"; '
                'rev = "HEAD"; allRefs = true; }; }')
        errs = self._errors(text)
        self.assertTrue(any("git-fetcher" in e or "git-revision" in e
                            for e in errs))

    def test_duplicate_key_fails_closed(self) -> None:
        text = _doc(_entry("synth-a-1.0"), _entry("synth-a-1.0",
                                                 digest=HSCOLOUR_HASH))
        errs = self._errors(text)
        self.assertTrue(any("duplicate" in e for e in errs))

    def test_duplicate_url_hash_pair_fails_closed(self) -> None:
        text = _doc(_entry("synth-a-1.0"),
                    _entry("synth-b-1.0", digest=ALEX_HASH,
                           url="https://hackage.haskell.org/package/"
                               "synth-a-1.0/synth-a-1.0.tar.gz"))
        errs = self._errors(text)
        self.assertTrue(any("duplicate" in e for e in errs))

    def test_key_url_stem_mismatch_refused(self) -> None:
        errs = self._errors(_doc(_entry(
            "synth-a-1.0",
            url="https://hackage.haskell.org/package/synth-b-2.0/"
                "synth-b-2.0.tar.gz")))
        self.assertTrue(any("does not match key" in e for e in errs))

    def test_unpinned_app_resolve_raises(self) -> None:
        pins, errors = V.verify_file(PINS_FILE)
        self.assertEqual(errors, [])
        with self.assertRaises(V.PinError):
            V.resolve(pins, "cardano-node")
        with self.assertRaises(V.PinError):
            V.resolve(pins, "pandoc")

    def test_unknown_app_resolve_raises(self) -> None:
        with self.assertRaises(V.PinError):
            V.resolve({}, "not-a-flagship-app")

    def test_tampered_live_copy_fails_check(self) -> None:
        text = PINS_FILE.read_text(encoding="utf-8")
        tampered = text.replace(ALEX_HASH, "!" * 52, 1)
        self.assertNotEqual(tampered, text)
        with tempfile.TemporaryDirectory() as tmp:
            probe = Path(tmp) / "hackage-tarballs.nix"
            probe.write_text(tampered, encoding="utf-8")
            report = V.build_report(probe)
            self.assertEqual(report["overall"], "fail")
            self.assertTrue(report["problems"])
            buf, err = StringIO(), StringIO()
            with redirect_stdout(buf), redirect_stderr(err):
                code = V.main(["--check", "--pins-file", str(probe)])
            self.assertEqual(code, 2)

    def test_require_all_fails_on_honest_gaps(self) -> None:
        buf, err = StringIO(), StringIO()
        with redirect_stdout(buf), redirect_stderr(err):
            code = V.main(["--check", "--require-all"])
        self.assertEqual(code, 2)
        self.assertIn("unpinned", err.getvalue())

    def test_resolve_cli_refuses_unpinned(self) -> None:
        buf, err = StringIO(), StringIO()
        with redirect_stdout(buf), redirect_stderr(err):
            code = V.main(["--resolve", "cardano-node"])
        self.assertEqual(code, 2)
        self.assertIn("refused", err.getvalue())


class TestPinAuditRegression(unittest.TestCase):
    def test_duplicate_key_detected_despite_findall_dedup(self) -> None:
        # Regression guard: ``re.findall``-based parsing keeps only the
        # first of two identical keys, so the separate attribute
        # key-count check must catch the duplication.
        text = _doc(_entry("synth-a-1.0"), _entry("synth-a-1.0",
                                                 digest=HSCOLOUR_HASH))
        pins, _ = V.parse_pins(text)
        self.assertIn("synth-a-1.0", pins)
        self.assertTrue(any("duplicate attribute keys" in e
                            for e in V.verify_text(text)))

    def test_short_versions_stay_accepted(self) -> None:
        # Regression guard: versions are not always dotted triples
        # (``containers-0.8``, ``hscolour-1.25``, ``random-1.1``).
        pins, errors = V.verify_file(PINS_FILE)
        self.assertEqual(errors, [])
        for stem in ("containers-0.8", "hscolour-1.25", "random-1.1"):
            with self.subTest(stem=stem):
                self.assertIn(stem, pins)

    def test_cabal_install_cross_track_note_recorded(self) -> None:
        # Audit finding (w257-13): probe/matrix track pins 3.17.0.0
        # while the offline-built track pins 3.17.0.1. The report must
        # keep surfacing the note until the owning lanes converge.
        report = V.build_report(PINS_FILE)
        notes = report["cross_track_notes"]
        self.assertTrue(any("3.17.0.0" in n and "3.17.0.1" in n
                            for n in notes))

    def test_report_json_shape_stable(self) -> None:
        report = V.build_report(PINS_FILE)
        raw = json.dumps(report, indent=2, sort_keys=True) + "\n"
        self.assertEqual(json.loads(raw)["overall"], "pass")
        self.assertEqual(report["tool"],
                         "verify_hackage_tarball_pins.py")
        self.assertEqual(report["schema"], 1)


if __name__ == "__main__":
    unittest.main()
