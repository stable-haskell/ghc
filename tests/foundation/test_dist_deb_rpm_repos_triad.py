# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 + / - / regression triad for release-distribution deb/rpm repos.

Covers ``scripts/build_linux_pkg_repos.py``, the reproducible Linux
packaging and repository metadata builder for ``jvm-ghc`` and ``ghcd``.

Regression (repro of INV-QUAL-007 class defect: silently drifting release
artefacts): building the same version twice must yield byte-identical
``.deb`` archives (exact SHA-256 match) and byte-identical APT ``Packages``
+ ``Release``, YUM ``primary.xml`` / ``repomd.xml``, and top-level
``SHA256SUMS`` indexes. A tampered byte anywhere must break manifest
consistency deterministically.

Positive (+): valid multi-arch repository corpus for both ``x86_64`` and
``aarch64`` -- every ``.deb``/``.rpm`` present, Debian ``control`` Depends
pinned to Temurin/glibc, the ``ghcd`` systemd user unit carrying its
hardening keys (``ExecStart=/usr/bin/ghcd --daemon``), APT/RPM indexes
matching exact SHA-256 digests, the ``SHA256SUMS`` signature manifest
covering every file, ``relocatable-sources.txt`` pinning the real
``build_relocatable_archive.py`` Linux tarballs
(``x86_64-linux-gnu``/``aarch64-linux-gnu``), and the ``--verify`` audit
exiting zero on the boundary version ``0.1.0``.

Negative (-): adversarial inputs fail closed. A forged payload leaking a
writable ``/tmp`` path or a ``/root`` path is refused even when its
checksums (including ``SHA256SUMS``) were recomputed to match; an unlisted
(unsigned) file dropped into the tree is refused; a systemd unit with
missing hardening keys (``NoNewPrivileges``) is refused; a tampered
SHA-256 digest is refused; a missing or tampered backing relocatable
tarball fails the build closed with no repository tree written; malformed
version or arch strings are rejected with no output tree written. No
corrupt input may pass the audit silently.
"""

from __future__ import annotations

import gzip
import hashlib
import importlib.util
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
SCRIPT = REPO_ROOT / "scripts" / "build_linux_pkg_repos.py"
VERSION = "0.1.0"


def _load_builder():
    spec = importlib.util.spec_from_file_location("build_linux_pkg_repos", SCRIPT)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules["build_linux_pkg_repos"] = module
    spec.loader.exec_module(module)
    return module


B = _load_builder()


def _build_tree(tmp: Path, version: str = VERSION):
    out = tmp / "repo"
    B.build_tree(out, version, B.RPM_ARCHES)
    return out


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _forge_deb(package: str, version: str, rpm_arch: str,
                extra_files: list[tuple[str, int, bytes]] | None = None,
                unit_override: bytes | None = None) -> bytes:
    """Forge a .deb reusing the builder's deterministic writers.

    Used for adversarial negative (-) cases: injects out-of-contract
    payload members or a weakened systemd unit while keeping the
    surrounding structure well-formed.
    """
    files = list(B.payload_files(package, version))
    if unit_override is not None:
        files = [(p, m, unit_override if p == B.UNIT_PATH else d) for p, m, d in files]
    if extra_files:
        files = sorted(files + extra_files)
    deb_arch = B.DEB_ARCH_OF[rpm_arch]
    control_blob = B.make_tar_gz(
        [
            ("control", 0o644, B.control_text(package, version, deb_arch).encode()),
            ("md5sums", 0o644, B.md5sums_text(files).encode()),
        ]
    )
    return B.make_ar(
        [
            ("debian-binary", b"2.0\n"),
            ("control.tar.gz", control_blob),
            ("data.tar.gz", B.make_tar_gz(files)),
        ]
    )


def _repoint_sums(out: Path) -> None:
    """Recompute the SHA256SUMS signature manifest from on-disk files."""
    records = sorted(
        (
            hashlib.sha256(path.read_bytes()).hexdigest(),
            path.relative_to(out).as_posix(),
        )
        for path in out.rglob("*")
        if path.is_file() and path.name != "SHA256SUMS"
    )
    (out / "SHA256SUMS").write_bytes(B.sha256sums_text(records).encode())


def _repoint_apt_indexes(out: Path, version: str, arches) -> None:
    """Recompute APT Packages/Release indexes from on-disk .debs.

    Also refreshes SHA256SUMS, modelling an adversary who recomputed
    every recomputable digest: path-policy violations must still fail.
    """
    dist_files = []
    for arch in arches:
        deb_arch = B.DEB_ARCH_OF[arch]
        stanzas = []
        for package in B.PACKAGES:
            relpath = "pool/%s" % B.deb_filename(package, version, arch)
            blob = (out / relpath).read_bytes()
            stanzas.append(
                B.packages_entry(
                    package, version, arch, relpath, len(blob),
                    hashlib.sha256(blob).hexdigest(),
                )
            )
        packages_relpath = "apt/dists/stable/main/binary-%s/Packages" % deb_arch
        (out / packages_relpath).write_bytes(B.packages_text(stanzas).encode())
        blob = (out / packages_relpath).read_bytes()
        dist_files.append((packages_relpath, len(blob), hashlib.sha256(blob).hexdigest()))
    (out / "apt/dists/stable/Release").write_bytes(
        B.release_text(dist_files, sorted({B.DEB_ARCH_OF[a] for a in arches})).encode()
    )
    _repoint_sums(out)


def _load_relocatable_builder():
    relocatable = REPO_ROOT / "scripts" / "build_relocatable_archive.py"
    spec = importlib.util.spec_from_file_location(
        "build_relocatable_archive", relocatable
    )
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules["build_relocatable_archive"] = module
    spec.loader.exec_module(module)
    return module


def _build_real_tarballs(dist: Path, version: str = VERSION):
    """Build the real Linux relocatable archives under ``dist``."""
    builder = _load_relocatable_builder()
    for arch in B.RPM_ARCHES:
        archive = dist / B.relocatable_archive_name(version, arch)
        rc = builder.main(
            [
                "--version", version,
                "--target", B.RELOCATABLE_TARGET_OF[arch],
                "--archive", str(archive),
            ]
        )
        assert rc == 0, "relocatable archive build failed for %s" % arch
    return dist


class RegressionReproducibleBytes(unittest.TestCase):
    """Regression: identical inputs must yield byte-identical artefacts."""

    def test_deb_bytes_reproducible(self) -> None:
        for package in B.PACKAGES:
            for arch in B.RPM_ARCHES:
                first = B.build_deb_bytes(package, VERSION, arch)
                second = B.build_deb_bytes(package, VERSION, arch)
                self.assertEqual(
                    hashlib.sha256(first).hexdigest(),
                    hashlib.sha256(second).hexdigest(),
                )
                self.assertEqual(first, second)

    def test_rpm_bytes_reproducible(self) -> None:
        for package in B.PACKAGES:
            for arch in B.RPM_ARCHES:
                self.assertEqual(
                    B.build_rpm_bytes(package, VERSION, arch),
                    B.build_rpm_bytes(package, VERSION, arch),
                )

    def test_tree_reproducible_across_builds(self) -> None:
        with tempfile.TemporaryDirectory() as first, tempfile.TemporaryDirectory() as second:
            out_a = _build_tree(Path(first))
            out_b = _build_tree(Path(second))
            hashes_a = {p.relative_to(out_a).as_posix(): _sha256(p) for p in sorted(out_a.rglob("*")) if p.is_file()}
            hashes_b = {p.relative_to(out_b).as_posix(): _sha256(p) for p in sorted(out_b.rglob("*")) if p.is_file()}
            self.assertEqual(hashes_a, hashes_b)
            self.assertGreater(len(hashes_a), 0)

    def test_tampered_byte_breaks_manifest(self) -> None:
        # Repro: a single flipped byte must fail the audit deterministically.
        with tempfile.TemporaryDirectory() as tmp:
            out = _build_tree(Path(tmp))
            target = out / ("pool/%s" % B.deb_filename("jvm-ghc", VERSION, "x86_64"))
            blob = bytearray(target.read_bytes())
            blob[len(blob) // 2] ^= 0x01
            target.write_bytes(bytes(blob))
            failures = B.verify_tree(out, VERSION, B.RPM_ARCHES)
            self.assertTrue(failures, "tampered deb must fail verification")


class PositiveMultiArchRepos(unittest.TestCase):
    """Positive (+): valid multi-arch corpus with pinned deps and indexes."""

    def test_both_arches_all_packages_present(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = _build_tree(Path(tmp))
            for arch in B.RPM_ARCHES:
                for package in B.PACKAGES:
                    self.assertTrue(
                        (out / ("pool/%s" % B.deb_filename(package, VERSION, arch))).is_file()
                    )
                    self.assertTrue(
                        (out / ("rpm/repo/%s/%s" % (arch, B.rpm_filename(package, VERSION, arch)))).is_file()
                    )
                    self.assertTrue(
                        (out / ("rpm/SPECS/%s-%s.spec" % (package, arch))).is_file()
                    )
                self.assertTrue((out / ("rpm/repo/%s/repodata/primary.xml" % arch)).is_file())
                self.assertTrue((out / ("rpm/repo/%s/repodata/repomd.xml" % arch)).is_file())

    def test_control_depends_pinned(self) -> None:
        for package in B.PACKAGES:
            for arch in B.RPM_ARCHES:
                members = dict(B.read_ar(B.build_deb_bytes(package, VERSION, arch)))
                control = B.parse_control(
                    {
                        name.lstrip("./"): data
                        for name, _mode, data in B.read_tar_gz(members["control.tar.gz"])
                    }["control"].decode()
                )
                self.assertIn("temurin-25-jdk (>= 25", control["Depends"])
                self.assertIn("libc6 (>= 2.34)", control["Depends"])

    def test_systemd_unit_hardened(self) -> None:
        text = B.unit_text()
        self.assertIn("ExecStart=/usr/bin/ghcd --daemon", text)
        self.assertIn("Restart=on-failure", text)
        self.assertIn("NoNewPrivileges=yes", text)
        self.assertNotIn("User=", text)

    def test_verify_cli_passes_boundary_version(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "repo"
            proc = subprocess.run(
                [sys.executable, str(SCRIPT), "--out", str(out), "--version", VERSION, "--verify"],
                capture_output=True,
                text=True,
                timeout=300,
            )
            self.assertEqual(proc.returncode, 0, msg=proc.stderr)
            self.assertIn("verify: OK", proc.stdout)

    def test_apt_and_rpm_indexes_match(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = _build_tree(Path(tmp))
            self.assertEqual(B.verify_tree(out, VERSION, B.RPM_ARCHES), [])

    def test_signature_manifest_covers_tree(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = _build_tree(Path(tmp))
            sums = (out / "SHA256SUMS").read_text().splitlines()
            on_disk = {
                p.relative_to(out).as_posix()
                for p in out.rglob("*")
                if p.is_file() and p.name != "SHA256SUMS"
            }
            listed = {line.split()[-1] for line in sums if line.strip()}
            self.assertEqual(listed, on_disk)
            self.assertEqual(B.verify_tree(out, VERSION, B.RPM_ARCHES), [])


class PositiveRelocatableWiring(unittest.TestCase):
    """Positive (+): repositories build atop real relocatable tarballs."""

    def test_tree_pins_real_linux_tarballs(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            dist = _build_real_tarballs(Path(tmp) / "dist")
            out = Path(tmp) / "repo"
            B.build_tree(
                out, VERSION, B.RPM_ARCHES,
                relocatable_dir=dist, require_tarballs=True,
            )
            sources = (out / "relocatable-sources.txt").read_text()
            for arch in B.RPM_ARCHES:
                self.assertIn(B.LINUX_TARGET_TRIPLE_OF[arch], sources)
                archive = dist / B.relocatable_archive_name(VERSION, arch)
                self.assertIn(_sha256(archive), sources)
            self.assertEqual(
                B.verify_tree(out, VERSION, B.RPM_ARCHES, dist), []
            )

    def test_cli_end_to_end_with_tarballs(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            dist = _build_real_tarballs(Path(tmp) / "dist")
            out = Path(tmp) / "repo"
            proc = subprocess.run(
                [sys.executable, str(SCRIPT),
                 "--out", str(out), "--version", VERSION,
                 "--relocatable-dir", str(dist),
                 "--require-tarballs", "--verify"],
                capture_output=True,
                text=True,
                timeout=300,
            )
            self.assertEqual(proc.returncode, 0, msg=proc.stderr)
            self.assertIn("verify: OK", proc.stdout)


class NegativeFailClosed(unittest.TestCase):
    """Negative (-): corrupt/adversarial inputs are refused, never silent."""

    def test_tmp_path_leak_refused_despite_matching_checksums(self) -> None:
        # Adversarial: forged .deb embeds a writable /tmp path, and the
        # APT index was recomputed to bless its SHA-256. The audit must
        # still refuse the leak (fail closed on path, not on digest).
        with tempfile.TemporaryDirectory() as tmp:
            out = _build_tree(Path(tmp))
            forged = _forge_deb(
                "jvm-ghc", VERSION, "x86_64",
                extra_files=[("tmp/evil", 0o755, b"#!/bin/sh\n")],
            )
            target = out / ("pool/%s" % B.deb_filename("jvm-ghc", VERSION, "x86_64"))
            target.write_bytes(forged)
            _repoint_apt_indexes(out, VERSION, B.RPM_ARCHES)
            failures = B.verify_tree(out, VERSION, B.RPM_ARCHES)
            self.assertTrue(
                any("tmp" in failure for failure in failures),
                msg="expected a /tmp leak refusal, got: %s" % failures,
            )

    def test_root_path_leak_and_traversal_refused(self) -> None:
        for bad in ("root/evil", "../escape", "etc/cron.d/evil"):
            with tempfile.TemporaryDirectory() as tmp:
                out = _build_tree(Path(tmp))
                forged = _forge_deb(
                    "ghcd", VERSION, "aarch64",
                    extra_files=[(bad, 0o644, b"evil")],
                )
                (out / ("pool/%s" % B.deb_filename("ghcd", VERSION, "aarch64"))).write_bytes(forged)
                failures = B.verify_tree(out, VERSION, B.RPM_ARCHES)
                self.assertTrue(failures, msg="path %r must be refused" % bad)

    def test_missing_hardening_key_refused(self) -> None:
        weakened = B.unit_text().replace("NoNewPrivileges=yes\n", "")
        self.assertNotIn("NoNewPrivileges", weakened)
        with tempfile.TemporaryDirectory() as tmp:
            out = _build_tree(Path(tmp))
            forged = _forge_deb("ghcd", VERSION, "x86_64", unit_override=weakened.encode())
            (out / ("pool/%s" % B.deb_filename("ghcd", VERSION, "x86_64"))).write_bytes(forged)
            _repoint_apt_indexes(out, VERSION, B.RPM_ARCHES)
            failures = B.verify_tree(out, VERSION, B.RPM_ARCHES)
            self.assertTrue(
                any("NoNewPrivileges" in failure for failure in failures),
                msg="expected a hardening-key refusal, got: %s" % failures,
            )

    def test_unsigned_file_refused(self) -> None:
        # An extra file dropped into the tree is unsigned: no manifest
        # covers it, so the audit must refuse it.
        with tempfile.TemporaryDirectory() as tmp:
            out = _build_tree(Path(tmp))
            (out / "pool" / "backdoor.sh").write_bytes(b"#!/bin/sh\n")
            failures = B.verify_tree(out, VERSION, B.RPM_ARCHES)
            self.assertTrue(
                any("unsigned" in failure for failure in failures),
                msg="expected an unsigned-file refusal, got: %s" % failures,
            )

    def test_missing_tarball_fails_closed_without_tree(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            dist = Path(tmp) / "dist"
            dist.mkdir()
            out = Path(tmp) / "repo"
            with self.assertRaises(ValueError):
                B.build_tree(
                    out, VERSION, B.RPM_ARCHES,
                    relocatable_dir=dist, require_tarballs=True,
                )
            self.assertFalse(out.exists() and any(out.rglob("*")))

    def test_tampered_tarball_fails_closed_without_tree(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            dist = _build_real_tarballs(Path(tmp) / "dist")
            target = dist / B.relocatable_archive_name(VERSION, "x86_64")
            blob = bytearray(target.read_bytes())
            blob[len(blob) // 2] ^= 0x01
            target.write_bytes(bytes(blob))
            out = Path(tmp) / "repo"
            with self.assertRaises(ValueError):
                B.build_tree(
                    out, VERSION, B.RPM_ARCHES,
                    relocatable_dir=dist, require_tarballs=True,
                )
            self.assertFalse(out.exists() and any(out.rglob("*")))

    def test_tampered_sha256_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = _build_tree(Path(tmp))
            target = out / ("rpm/repo/x86_64/%s" % B.rpm_filename("ghcd", VERSION, "x86_64"))
            blob = bytearray(target.read_bytes())
            blob[-8] ^= 0xFF
            target.write_bytes(bytes(blob))
            failures = B.verify_tree(out, VERSION, B.RPM_ARCHES)
            self.assertTrue(failures, "corrupt rpm payload must fail verification")

    def test_malformed_version_and_arch_rejected(self) -> None:
        for bad_version in ("", "nope", "1.0", "0.1.0\n", "../evil", "1.0.0; rm -rf /"):
            with self.assertRaises(ValueError, msg="version %r" % bad_version):
                B.build_deb_bytes("jvm-ghc", bad_version, "x86_64")
            with self.assertRaises(ValueError, msg="version %r" % bad_version):
                B.check_version(bad_version)
        for bad_arch in ("mips", "amd64", "", "x86_64 "):
            with self.assertRaises(ValueError, msg="arch %r" % bad_arch):
                B.check_rpm_arch(bad_arch)

    def test_cli_refuses_malformed_version_without_tree(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "repo"
            proc = subprocess.run(
                [sys.executable, str(SCRIPT), "--out", str(out), "--version", "bogus!!"],
                capture_output=True,
                text=True,
                timeout=300,
            )
            self.assertNotEqual(proc.returncode, 0)
            self.assertFalse(out.exists() and any(out.rglob("*")))


if __name__ == "__main__":
    unittest.main()

