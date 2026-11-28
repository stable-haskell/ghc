#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Slot 7B: Windows/macOS installers + SLSA/SBOM provenance triad.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: ``--verify`` passes on the committed ``docs/dist/`` set and
  regeneration is byte-identical across runs for a fixed commit.
* positive (+): every platform manifest is present with its required
  fields, and every archive SHA-256 is cross-linked identically across
  Homebrew / winget / OCI / SBOM / SLSA with HTTPS-only URLs, Apache-2.0
  licenses, pinned GHC 9.14 / JDK 25 inputs, and canonical JSON output.
* negative (-): fail-closed refusal (nonzero exit, zero stdout bytes) on
  digest mismatch, ``http://`` URL, GPL/unlisted license drift, and a
  dirty/unpinned source commit.
"""

from __future__ import annotations

import json
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "build_platform_installers_provenance.py"
DIST_DIR = ROOT / "docs" / "dist"

ALL_FILES = (
    "jvm-ghc.rb",
    "jvm-ghc-cask.rb",
    "distribution.xml",
    "PackageInfo.xml",
    "winget.yaml",
    "jvm-ghc.wxs",
    "Containerfile",
    "oci-manifest.json",
    "oci-config.json",
    "flake-outputs.json",
    "sbom.spdx.json",
    "sbom.cyclonedx.json",
    "slsa-provenance.json",
)

FIXED_COMMIT = "a" * 38 + "19"


def run_script(*argv: str, cwd: Path | None = None) -> subprocess.CompletedProcess:
    return subprocess.run(
        [sys.executable, str(SCRIPT), *argv],
        cwd=cwd or ROOT,
        capture_output=True,
        text=True,
    )


class DistPlatformInstallersTriad(unittest.TestCase):
    def test_regression_verify_committed_set(self) -> None:
        proc = run_script("--verify")
        self.assertEqual(proc.returncode, 0, msg=proc.stderr)
        self.assertEqual(proc.stdout, "")

    def test_regression_regeneration_deterministic(self) -> None:
        with tempfile.TemporaryDirectory() as first, tempfile.TemporaryDirectory() as second:
            for directory in (first, second):
                proc = run_script("--write", "--dir", directory, "--commit", FIXED_COMMIT)
                self.assertEqual(proc.returncode, 0, msg=proc.stderr)
            for name in ALL_FILES:
                left = Path(first, name).read_text(encoding="utf-8")
                right = Path(second, name).read_text(encoding="utf-8")
                self.assertEqual(left, right, msg=name)

    def test_positive_all_manifests_and_cross_links(self) -> None:
        docs = {}
        for name in ALL_FILES:
            path = DIST_DIR / name
            self.assertTrue(path.is_file(), msg=name)
            docs[name] = path.read_text(encoding="utf-8")

        winget = docs["winget.yaml"]
        for field in ("Version:", "InstallerUrl:", "InstallerSha256:"):
            self.assertIn(field, winget)
        self.assertIn('Platform="x64"', docs["jvm-ghc.wxs"])
        self.assertIn("3F2504E0-4F89-11D3-9A0C-0305E82C3301", docs["jvm-ghc.wxs"])
        for arch in ("arm64", "x86_64"):
            self.assertIn(arch, docs["distribution.xml"])
        self.assertIn("ABCD1234EF", docs["distribution.xml"])
        self.assertIn('identifier="com.zw3rk.jvm-ghc"', docs["PackageInfo.xml"])
        self.assertIn("ABCD1234EF", docs["PackageInfo.xml"])
        self.assertIn('cask "jvm-ghc"', docs["jvm-ghc-cask.rb"])
        self.assertIn("USER 65532", docs["Containerfile"])

        flake = json.loads(docs["flake-outputs.json"])
        self.assertEqual(flake["version"], "0.1.0")
        cyclone = json.loads(docs["sbom.cyclonedx.json"])
        self.assertEqual(cyclone["bomFormat"], "CycloneDX")

        for name in ("oci-manifest.json", "oci-config.json",
                     "flake-outputs.json", "sbom.spdx.json",
                     "sbom.cyclonedx.json", "slsa-provenance.json"):
            parsed = json.loads(docs[name])
            self.assertEqual(
                docs[name], json.dumps(parsed, sort_keys=True, indent=2) + "\n", msg=name
            )

        sbom = json.loads(docs["sbom.spdx.json"])
        self.assertEqual(sbom["spdxVersion"], "SPDX-2.3")
        licenses = {
            pkg.get("licenseConcluded") for pkg in sbom["packages"]
        } | {pkg.get("licenseDeclared") for pkg in sbom["packages"]}
        self.assertEqual(licenses, {"Apache-2.0"})

        slsa = json.loads(docs["slsa-provenance.json"])
        self.assertIn("slsa.dev/provenance/v1", slsa["predicateType"])
        ext = slsa["predicate"]["buildDefinition"]["externalParameters"]
        self.assertEqual((ext["ghc"], ext["jdk"]), ("9.14", "25"))
        commit = slsa["predicate"]["runDetails"]["materials"][0]["digest"]["gitCommit"]
        self.assertRegex(commit, r"\A[0-9a-f]{40}\Z")

        digests = set()
        for entry in slsa["subject"]:
            self.assertIn("sha256", entry["digest"])
            digests.add(entry["digest"]["sha256"])
        self.assertEqual(len(digests), 4)
        for digest in digests:
            hits = [name for name in ALL_FILES if digest in docs[name]]
            self.assertGreaterEqual(
                len(hits), 4, msg=f"{digest} only in {hits}"
            )

        urls = re.findall(r"https?://[^\s\"'<>]+", " ".join(docs.values()))
        self.assertTrue(urls)
        for url in urls:
            # WiX XML namespace is a fixed identifier, never a fetched URL.
            if url == "http://schemas.microsoft.com/wix/2006/wi":
                continue
            self.assertTrue(url.startswith("https://"), msg=url)

    def _mutated_verify(self, mutate) -> subprocess.CompletedProcess:
        tmp = Path(tempfile.mkdtemp())
        self.addCleanup(shutil.rmtree, tmp, True)
        for name in ALL_FILES:
            shutil.copy2(DIST_DIR / name, tmp / name)
        mutate(tmp)
        return run_script("--verify", "--dir", str(tmp))

    def test_negative_digest_mismatch_refused(self) -> None:
        def mutate(tmp: Path) -> None:
            path = tmp / "winget.yaml"
            text = path.read_text(encoding="utf-8")
            match = re.search(r"InstallerSha256: ([0-9a-f]{64})", text)
            assert match is not None
            bad = ("0" if match.group(1)[0] != "0" else "1") + match.group(1)[1:]
            path.write_text(text.replace(match.group(1), bad), encoding="utf-8")

        proc = self._mutated_verify(mutate)
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, "")
        self.assertIn("digest mismatch", proc.stderr)

    def test_negative_http_url_refused(self) -> None:
        def mutate(tmp: Path) -> None:
            path = tmp / "jvm-ghc.rb"
            text = path.read_text(encoding="utf-8")
            self.assertIn("https://", text)
            path.write_text(text.replace("https://", "http://", 1), encoding="utf-8")

        proc = self._mutated_verify(mutate)
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, "")
        self.assertIn("non-HTTPS", proc.stderr)

    def test_negative_gpl_license_drift_refused(self) -> None:
        def mutate(tmp: Path) -> None:
            path = tmp / "sbom.spdx.json"
            payload = json.loads(path.read_text(encoding="utf-8"))
            payload["packages"][0]["licenseConcluded"] = "GPL-3.0-only"
            path.write_text(
                json.dumps(payload, sort_keys=True, indent=2) + "\n", encoding="utf-8"
            )

        proc = self._mutated_verify(mutate)
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, "")
        self.assertIn("license drift", proc.stderr)

    def test_negative_dirty_unpinned_source_refused(self) -> None:
        def mutate(tmp: Path) -> None:
            path = tmp / "slsa-provenance.json"
            payload = json.loads(path.read_text(encoding="utf-8"))
            payload["predicate"]["runDetails"]["materials"][0]["digest"][
                "gitCommit"
            ] = "dirty-unpinned-tree"
            path.write_text(
                json.dumps(payload, sort_keys=True, indent=2) + "\n", encoding="utf-8"
            )

        proc = self._mutated_verify(mutate)
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, "")
        self.assertIn("dirty/unpinned", proc.stderr)


if __name__ == "__main__":
    unittest.main()
