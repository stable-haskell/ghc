# SPDX-License-Identifier: Apache-2.0
"""BATCH 133 perf slice triad (`perf/scripts-driver-b3`).

Linearized Python tooling hot paths in ``scripts/build_testsuite_closure.py``,
``scripts/verify_release_smoke_install.py``, and
``scripts/build_platform_installers_provenance.py`` (dict/set lookups,
precompiled regexes, single-pass file walks) with zero CLI, schema,
checksum, signature-gate, or refusal-behavior change
(``INV-TEST-001`` .. ``INV-TEST-004`` untouched).

regression: exact previously-quadratic behaviors pinned — the manifest
missing-row refusal names the exact file, ``sums_entry`` keeps
first-row-wins order through the cache, the closure same-unit drift
report keeps its exact message, and the CLI surfaces (``add_argument``
inventory, defaults, exit codes) plus the single ``os.environ.get``
toggle are frozen verbatim.

positive (+): valid release smoke-manifest verification (clean staged
tree, empty-tree boundary, many-file boundary), valid closure agreement
over an agreeing synthetic program (cross-unit drift ignored, unknown
deps ignored), valid installer/provenance roundtrip
(``build_docs``/``verify_docs`` clean, expect-commit match, real-bundle
binding clean), and O(N) scaling guards (4x input must stay well under
a 2x-quadratic blowup) across closure agreement, manifest
recomputation, payload scanning, and prefix-leak auditing.

negative (-): corrupt checksums (manifest digest mismatch, tampered
installer digest, SLSA bundle drift), conflicting duplicate platform
archives, missing artifacts (missing MANIFEST row, missing document,
missing platform archive, unbound SLSA/SPDX/CycloneDX/flake bundle),
dirty/unpinned commits, malformed manifests, non-relative paths, and
INV-COMP-006 payload leaks all fail closed deterministically with the
historical messages.
"""
from __future__ import annotations

import hashlib
import json
import py_compile
import re
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import build_testsuite_closure as btc
import build_platform_installers_provenance as prov
import verify_release_smoke_install as smoke

OWNED_SOURCES = [
    SCRIPTS / "build_testsuite_closure.py",
    SCRIPTS / "verify_release_smoke_install.py",
    SCRIPTS / "build_platform_installers_provenance.py",
]

COMMIT = "a" * 40
OTHER_COMMIT = "b" * 40

SMOKE_FLAGS = {
    "--dist-dir", "--version", "--targets",
    "--work-dir", "--receipt", "--verify-only",
}
PROVENANCE_FLAGS = {
    "--write", "--verify", "--dir",
    "--commit", "--expect-commit", "--dist-dir",
}


def _add_argument_flags(source: str) -> set[str]:
    """Long flags declared via ``add_argument`` in a slice source."""
    return set(re.findall(r'add_argument\(\s*"([^"]+)"', source))


def _env_get_toggles(source: str) -> set[str]:
    """``os.environ.get`` toggle names in a slice source."""
    return set(re.findall(r'os\.environ\.get\(\s*"([^"]+)"', source))


def _assert_subquadratic(
    case: unittest.TestCase,
    t_small: float, t_large: float, factor: int, label: str,
) -> None:
    """4x input must stay far below a quadratic 16x blowup (bound 2x)."""
    case.assertGreater(t_small, 0.0, label)
    if t_small < 0.02:
        return  # Noise floor: clean completion alone proves no hang.
    case.assertLess(
        t_large / t_small, float(factor * 2), "%s took %.3fs -> %.3fs"
        % (label, t_small, t_large))


def _write_jstg(
    directory: Path, stem: str, mod: str, unit: str,
    digest: str, imports: list[dict[str, str]],
) -> None:
    """One synthetic closure document."""
    doc = {
        "module": {"name": mod, "unit": unit},
        "interface": {"hash": digest, "imports": imports},
    }
    (directory / stem).write_text(json.dumps(doc), encoding="utf-8")


def _stage_manifest_tree(
    top: Path, count: int, payload_size: int = 32,
) -> list[str]:
    """Stage ``count`` files plus a matching MANIFEST.sha256; return rels."""
    rows: list[str] = []
    for i in range(count):
        rel = "pkg/file-%04d.dat" % i
        path = top / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        data = b"payload-%d:" % i + b"x" * payload_size
        path.write_bytes(data)
        rows.append("%s  %s" % (hashlib.sha256(data).hexdigest(), rel))
    (top / "MANIFEST.sha256").write_text(
        "\n".join(rows) + "\n", encoding="utf-8")
    return [row.split()[1] for row in rows]


def _write_text_payloads(directory: Path, count: int) -> None:
    """Clean text payloads with no forbidden markers."""
    for i in range(count):
        (directory / ("doc-%04d.txt" % i)).write_text(
            "release notes %d: relocatable prefix ${dbroot}/lib entry\n" % i,
            encoding="utf-8")


class CliSurfaceFrozen(unittest.TestCase):
    """Regression: every CLI flag, default, and env toggle frozen verbatim."""

    def test_smoke_cli_flags_frozen(self) -> None:
        text = (SCRIPTS / "verify_release_smoke_install.py").read_text(
            encoding="utf-8")
        self.assertEqual(_add_argument_flags(text), SMOKE_FLAGS)
        args = smoke.parse_args(["--dist-dir", "dist"])
        self.assertEqual(args.version, "0.1.0")
        self.assertEqual(list(args.targets), list(smoke.TARGETS))
        self.assertIsNone(args.work_dir)
        self.assertIsNone(args.receipt)
        self.assertFalse(args.verify_only)

    def test_provenance_cli_flags_frozen(self) -> None:
        text = (SCRIPTS / "build_platform_installers_provenance.py").read_text(
            encoding="utf-8")
        self.assertEqual(_add_argument_flags(text), PROVENANCE_FLAGS)
        with self.assertRaises(SystemExit) as ctx:
            prov.main([])
        # Exactly one of --write/--verify is required (argparse error).
        self.assertEqual(ctx.exception.code, 2)
        with self.assertRaises(SystemExit) as ctx2:
            prov.main(["--write", "--verify"])
        self.assertNotEqual(ctx2.exception.code, 0)

    def test_closure_cli_flagless(self) -> None:
        text = (SCRIPTS / "build_testsuite_closure.py").read_text(
            encoding="utf-8")
        self.assertEqual(_add_argument_flags(text), set())

    def test_no_new_env_toggles(self) -> None:
        toggles: set[str] = set()
        for path in OWNED_SOURCES:
            toggles |= _env_get_toggles(
                path.read_text(encoding="utf-8"))
        self.assertEqual(toggles, {"HACKAGE_TARBALL_DIR"})

    def test_perf_notes_present(self) -> None:
        for path in OWNED_SOURCES:
            with self.subTest(path=path.name):
                self.assertIn(
                    "See Note [B3 Python Tooling Perf]",
                    path.read_text(encoding="utf-8"))


def _make_agree_build(parent: Path, count: int) -> Path:
    """Synthetic build tree whose same-unit imports all agree."""
    build = parent / ("build-%d" % count)
    boot = build / "boot-archive" / "docs"
    closure = build / "testsuite-closure"
    boot.mkdir(parents=True)
    closure.mkdir(parents=True)
    digest = "d" * 64
    for i in range(count):
        imports = (
            [] if i == 0
            else [{"module": "Mod%04d" % (i - 1), "hash": digest}]
        )
        target = boot if i % 2 == 0 else closure
        _write_jstg(
            target, "Mod%04d.jstg.json" % i, "Mod%04d" % i,
            "base-9.9", digest, imports)
    return build


class ClosureAgreement(unittest.TestCase):
    """Closure agreement: regression + valid programs + linear scaling."""

    def test_regression_same_unit_drift_exact_message(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-agree-") as tmp:
            build = Path(tmp) / "build"
            boot = build / "boot-archive" / "docs"
            boot.mkdir(parents=True)
            _write_jstg(boot, "B.jstg.json", "B", "u", "e" * 64, [])
            _write_jstg(
                boot, "A.jstg.json", "A", "u", "f" * 64,
                [{"module": "B", "hash": "0" * 64}])
            mismatches = btc.check_closure_agrees(build)
            self.assertEqual(
                mismatches,
                ["A: compiled against another version of module B "
                 "(records %s, document has %s)" % ("0" * 64, "e" * 64)])

    def test_positive_agreeing_program_clean(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-agree-") as tmp:
            build = _make_agree_build(Path(tmp), 24)
            self.assertEqual(btc.check_closure_agrees(build), [])

    def test_positive_cross_unit_and_unknown_deps_ignored(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-agree-") as tmp:
            build = Path(tmp) / "build"
            boot = build / "boot-archive" / "docs"
            boot.mkdir(parents=True)
            _write_jstg(boot, "B.jstg.json", "B", "other-unit", "e" * 64, [])
            _write_jstg(
                boot, "A.jstg.json", "A", "u", "f" * 64,
                [{"module": "B", "hash": "0" * 64},
                 {"module": "Ghost", "hash": "1" * 64}])
            self.assertEqual(btc.check_closure_agrees(build), [])

    def test_positive_empty_and_corrupt_docs_tolerated(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-agree-") as tmp:
            build = Path(tmp) / "build"
            (build / "boot-archive" / "docs").mkdir(parents=True)
            (build / "testsuite-closure").mkdir(parents=True)
            self.assertEqual(btc.check_closure_agrees(build), [])
            (build / "boot-archive" / "docs" / "junk.jstg.json").write_text(
                "{not json", encoding="utf-8")
            self.assertEqual(btc.check_closure_agrees(build), [])

    def test_stale_batch_units_transitions(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-stale-") as tmp:
            closure = Path(tmp)
            stale = btc._stale_batch_units(closure)
            # Every canary unit (w182 added array/pretty, w252 a second
            # pretty marker) flags an empty closure dir as stale.
            self.assertEqual(
                stale, {"bytestring-0.12.2.0", "containers-0.8",
                        "array-0.5.8.0", "pretty-1.1.3.6"})
            for unit, markers in btc.OOT_REQUIRED_CONTENT.items():
                for filename, substring in markers:
                    # Several markers may share one document (both pretty
                    # canaries live on the HughesPJ doc), so content
                    # accumulates per file instead of overwriting.
                    target = closure / filename
                    prev = (target.read_text(encoding="utf-8")
                            if target.is_file() else "")
                    target.write_text(
                        prev + "x" + substring + "y", encoding="utf-8")
            self.assertEqual(btc._stale_batch_units(closure), set())

    def test_closure_agreement_scales_linearly(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-agree-") as tmp:
            small = _make_agree_build(Path(tmp), 150)
            large = _make_agree_build(Path(tmp), 600)
            start = time.perf_counter()
            self.assertEqual(btc.check_closure_agrees(small), [])
            t_small = time.perf_counter() - start
            start = time.perf_counter()
            self.assertEqual(btc.check_closure_agrees(large), [])
            t_large = time.perf_counter() - start
            _assert_subquadratic(self, t_small, t_large, 4, "agree-check")

    def test_batch_unit_index(self) -> None:
        self.assertTrue(btc._is_batch_unit("ghc-boot-9.14"))
        for unit in btc.OOT_SOURCES:
            with self.subTest(unit=unit):
                self.assertTrue(btc._is_batch_unit(unit))
        self.assertFalse(btc._is_batch_unit("base-4.22.0.0"))


def _fake_frontend_run(argv: list[str], **kwargs: object) -> object:
    """Fake ``ghc-jvm-frontend``: emit one minimal doc per ``.hs`` target."""
    import subprocess as sp

    args = list(argv)
    out_dir = Path(args[args.index("--jstg-out") + 1])
    unit = args[args.index("-this-unit-id") + 1]
    for target in args:
        if not str(target).endswith(".hs"):
            continue
        mod = Path(str(target)).stem
        doc = {
            "module": {"name": mod, "unit": unit},
            "interface": {"hash": "9" * 64, "imports": []},
        }
        (out_dir / ("%s.jstg.json" % mod)).write_text(
            json.dumps(doc), encoding="utf-8")
    return sp.CompletedProcess(args, 0)


class ClosureDispatch(unittest.TestCase):
    """Regression: missing/rebuild partition dispatches every spec once."""

    def _scaffold(self, tmp: str) -> tuple[Path, Path]:
        build = Path(tmp) / "build"
        frontend = (build / "boot-archive" / "frontend" / "bin"
                    / "ghc-jvm-frontend")
        frontend.parent.mkdir(parents=True)
        frontend.write_text("", encoding="utf-8")
        src = Path(tmp) / "src"
        (src / "libraries" / "base" / "src").mkdir(parents=True)
        return build, src

    def test_plain_dispatch_emits_all_missing(self) -> None:
        specs = [
            ("Alpha.jstg.json", "base-4.22.0.0", "libraries/base/src", "Alpha"),
            ("Beta.jstg.json", "base-4.22.0.0", "libraries/base/src", "Beta"),
        ]
        with tempfile.TemporaryDirectory(prefix="b3-dispatch-") as tmp:
            build, src = self._scaffold(tmp)
            for mod in ("Alpha", "Beta"):
                (src / "libraries" / "base" / "src" / (mod + ".hs")).write_text(
                    "module %s where\n" % mod, encoding="utf-8")
            with (mock.patch.object(btc, "CLOSURE_SPECS", specs),
                  mock.patch.object(btc, "PINNED_SOURCE", src),
                  mock.patch("subprocess.run",
                             side_effect=_fake_frontend_run)):
                out = btc.ensure_testsuite_closure(build)
            for stem, _unit, _rel, mod in specs:
                doc = json.loads((out / stem).read_text(encoding="utf-8"))
                self.assertEqual(doc["module"]["name"], mod)

    def test_batch_dispatch_rebuilds_whole_unit(self) -> None:
        unit = "fakebatch-9.9.9"
        specs = [
            ("fake_Gamma.jstg.json", unit, "libraries/fake", "Gamma"),
            ("fake_Delta.jstg.json", unit, "libraries/fake", "Delta"),
        ]
        with tempfile.TemporaryDirectory(prefix="b3-dispatch-") as tmp:
            build, src = self._scaffold(tmp)
            pkg = Path(tmp) / "pkg"
            pkg.mkdir()
            for mod in ("Gamma", "Delta"):
                (pkg / (mod + ".hs")).write_text(
                    "module %s where\n" % mod, encoding="utf-8")
            oot = dict(btc.OOT_SOURCES)
            oot[unit] = [pkg]
            with (mock.patch.object(btc, "CLOSURE_SPECS", specs),
                  mock.patch.object(btc, "PINNED_SOURCE", src),
                  mock.patch.object(btc, "OOT_SOURCES", oot),
                  mock.patch("subprocess.run",
                             side_effect=_fake_frontend_run)):
                out = btc.ensure_testsuite_closure(build)
            for stem, _u, _rel, mod in specs:
                doc = json.loads((out / stem).read_text(encoding="utf-8"))
                self.assertEqual(doc["module"]["name"], mod)
                self.assertEqual(doc["module"]["unit"], unit)


class SmokeManifest(unittest.TestCase):
    """Release smoke manifest + payload scan: + / - / regression."""

    def test_positive_valid_manifest_verifies(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-manifest-") as tmp:
            top = Path(tmp) / "top"
            top.mkdir()
            rels = _stage_manifest_tree(top, 40)
            ok, detail = smoke.recompute_manifest(top)
            self.assertTrue(ok, detail)
            self.assertIn("recomputed 40 manifest rows", detail)
            self.assertEqual(len(rels), 40)

    def test_positive_empty_tree_boundary(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-manifest-") as tmp:
            top = Path(tmp) / "top"
            top.mkdir()
            (top / "MANIFEST.sha256").write_text("", encoding="utf-8")
            ok, detail = smoke.recompute_manifest(top)
            self.assertTrue(ok, detail)
            self.assertIn("recomputed 0 manifest rows", detail)

    def test_regression_missing_row_names_exact_file(self) -> None:
        # The linearized single-set pass must still name the exact
        # missing row (previously found by the per-row set rebuild).
        with tempfile.TemporaryDirectory(prefix="b3-manifest-") as tmp:
            top = Path(tmp) / "top"
            top.mkdir()
            _stage_manifest_tree(top, 25)
            victim = top / "pkg" / "file-0007.dat"
            victim.unlink()
            ok, detail = smoke.recompute_manifest(top)
            self.assertFalse(ok)
            self.assertEqual(
                detail, "MANIFEST.sha256 lists missing file: pkg/file-0007.dat")

    def test_negative_digest_mismatch(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-manifest-") as tmp:
            top = Path(tmp) / "top"
            top.mkdir()
            _stage_manifest_tree(top, 5)
            (top / "pkg" / "file-0002.dat").write_bytes(b"tampered")
            ok, detail = smoke.recompute_manifest(top)
            self.assertFalse(ok)
            self.assertEqual(
                detail, "MANIFEST.sha256 digest mismatch: pkg/file-0002.dat")

    def test_negative_extra_file_omitted(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-manifest-") as tmp:
            top = Path(tmp) / "top"
            top.mkdir()
            _stage_manifest_tree(top, 5)
            (top / "pkg" / "rogue.dat").write_bytes(b"rogue")
            ok, detail = smoke.recompute_manifest(top)
            self.assertFalse(ok)
            self.assertEqual(
                detail, "MANIFEST.sha256 omits staged file: pkg/rogue.dat")

    def test_negative_malformed_and_refusals(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-manifest-") as tmp:
            top = Path(tmp) / "top"
            top.mkdir()
            manifest = top / "MANIFEST.sha256"
            manifest.write_text("not-a-manifest-line\n", encoding="utf-8")
            ok, detail = smoke.recompute_manifest(top)
            self.assertFalse(ok)
            self.assertTrue(
                detail.startswith("malformed MANIFEST.sha256 line 1"), detail)
            manifest.write_text(
                "%s  /abs/path.dat\n" % ("0" * 64), encoding="utf-8")
            ok, detail = smoke.recompute_manifest(top)
            self.assertFalse(ok)
            self.assertTrue("non-relative path" in detail, detail)
            manifest.unlink()
            ok, detail = smoke.recompute_manifest(top)
            self.assertFalse(ok)
            self.assertIn("missing checksum manifest", detail)
            manifest.write_bytes(b"\xff\xfe\x00bad")
            ok, detail = smoke.recompute_manifest(top)
            self.assertFalse(ok)
            self.assertIn("non-UTF-8 checksum manifest", detail)

    def test_regression_sums_first_row_wins(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-sums-") as tmp:
            dist = Path(tmp)
            (dist / "SHA256SUMS").write_text(
                "%s  dup.tar.gz\n%s  dup.tar.gz\n%s  other.tar.gz\n"
                % ("a" * 64, "b" * 64, "c" * 64), encoding="utf-8")
            self.assertEqual(
                smoke.sums_entry(dist, "dup.tar.gz"), "a" * 64)
            self.assertEqual(
                smoke.sums_entry(dist, "other.tar.gz"), "c" * 64)
            self.assertIsNone(smoke.sums_entry(dist, "absent.tar.gz"))

    def test_regression_sums_unbound_and_cached(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-sums-") as tmp:
            dist = Path(tmp)
            self.assertIsNone(smoke.sums_entry(dist, "x.tar.gz"))
            rows = "".join(
                "%s  file-%03d.tar.gz\n" % ("d" * 64, i) for i in range(50))
            (dist / "SHA256SUMS").write_text(rows, encoding="utf-8")
            start = time.perf_counter()
            for _ in range(200):
                self.assertEqual(
                    smoke.sums_entry(dist, "file-007.tar.gz"), "d" * 64)
            elapsed = time.perf_counter() - start
            self.assertLess(elapsed, 5.0, "cached sums lookups too slow")
            (dist / "SHA256SUMS").write_text(
                "%s  file-007.tar.gz\n" % ("e" * 64), encoding="utf-8")
            # Content change (size differs) invalidates the cache entry.
            self.assertEqual(
                smoke.sums_entry(dist, "file-007.tar.gz"), "e" * 64)

    def test_positive_clean_payloads_scan(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-scan-") as tmp:
            top = Path(tmp)
            _write_text_payloads(top, 10)
            ok, detail = smoke.scan_zero_python(top)
            self.assertTrue(ok, detail)
            self.assertIn("scanned 10 text payloads", detail)

    def test_positive_empty_payload_scan(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-scan-") as tmp:
            top = Path(tmp)
            top.mkdir(exist_ok=True)
            ok, detail = smoke.scan_zero_python(top)
            self.assertTrue(ok, detail)
            self.assertIn("scanned 0 text payloads", detail)

    def test_negative_python_path_refused(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-scan-") as tmp:
            top = Path(tmp)
            evil = top / "evil.sh"
            evil.write_text("#!/bin/sh\nexec /usr/bin/python tool.py\n",
                            encoding="utf-8")
            ok, detail = smoke.scan_zero_python(top)
            self.assertFalse(ok)
            self.assertIn("(INV-COMP-006)", detail)
            self.assertIn("evil.sh", detail)

    def test_negative_nix_prefix_refused(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-scan-") as tmp:
            top = Path(tmp)
            evil = top / "paths.txt"
            evil.write_text("store at /nix/store/abc-def\n", encoding="utf-8")
            ok, detail = smoke.scan_zero_python(top)
            self.assertFalse(ok)
            self.assertIn("non-relocatable absolute path", detail)

    def test_negative_launcher_python_refused(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-scan-") as tmp:
            top = Path(tmp)
            launcher = top / "bin" / "jvm-unknown-java25-ghc"
            launcher.parent.mkdir(parents=True)
            launcher.write_text("#!/bin/sh\npython loader.py\n",
                                encoding="utf-8")
            ok, detail = smoke.scan_zero_python(top)
            self.assertFalse(ok)
            self.assertIn("launcher depends on Python", detail)

    def test_manifest_scales_linearly(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-manifest-") as tmp:
            small = Path(tmp) / "small"
            large = Path(tmp) / "large"
            small.mkdir()
            large.mkdir()
            _stage_manifest_tree(small, 120)
            _stage_manifest_tree(large, 480)
            start = time.perf_counter()
            self.assertTrue(smoke.recompute_manifest(small)[0])
            t_small = time.perf_counter() - start
            start = time.perf_counter()
            self.assertTrue(smoke.recompute_manifest(large)[0])
            t_large = time.perf_counter() - start
            _assert_subquadratic(self, t_small, t_large, 4, "manifest")

    def test_payload_scan_scales_linearly(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-scan-") as tmp:
            small = Path(tmp) / "small"
            large = Path(tmp) / "large"
            small.mkdir()
            large.mkdir()
            _write_text_payloads(small, 100)
            _write_text_payloads(large, 400)
            start = time.perf_counter()
            self.assertTrue(smoke.scan_zero_python(small)[0])
            t_small = time.perf_counter() - start
            start = time.perf_counter()
            self.assertTrue(smoke.scan_zero_python(large)[0])
            t_large = time.perf_counter() - start
            _assert_subquadratic(self, t_small, t_large, 4, "payload-scan")


def _stage_dist_dir(parent: Path, payloads: dict[str, bytes] | None = None) -> Path:
    """Dist dir with one bundle per real target (default tiny payloads)."""
    dist = parent / "dist"
    dist.mkdir(parents=True, exist_ok=True)
    for target in prov.REAL_TARGETS:
        name = "ghc-jvm-%s-%s.tar.gz" % (prov.VERSION, target)
        data = (payloads or {}).get(name, b"bundle-bytes-%s" % target.encode())
        (dist / name).write_bytes(data)
    return dist


class ProvenanceBinding(unittest.TestCase):
    """Installer/SLSA/SBOM provenance: + / - / regression."""

    def test_positive_roundtrip_clean(self) -> None:
        docs = prov.build_docs(COMMIT)
        self.assertEqual(set(docs), set(prov.ALL_FILES))
        self.assertEqual(prov.verify_docs(dict(docs)), [])

    def test_positive_expect_commit_match(self) -> None:
        docs = prov.build_docs(COMMIT)
        self.assertEqual(
            prov.verify_docs(dict(docs), expect_commit=COMMIT), [])

    def test_positive_bundle_binding_clean(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-bundle-") as tmp:
            dist = _stage_dist_dir(Path(tmp))
            real = prov.read_bundle_digests(dist, prov.VERSION)
            self.assertEqual(len(real), len(prov.REAL_TARGETS))
            docs = prov.build_docs(COMMIT, bundle_digests=dict(real))
            self.assertEqual(
                prov.verify_docs(dict(docs), dist_dir=dist), [])

    def test_regression_tampered_digest_exact_refusal(self) -> None:
        docs = prov.build_docs(COMMIT)
        bad = dict(docs)
        victim = prov.ARTIFACTS[0]
        expected = prov.archive_digest(victim, COMMIT)
        bad[prov.FORMULA_PATH] = bad[prov.FORMULA_PATH].replace(
            expected, "0" * 64)
        errors = prov.verify_docs(bad)
        self.assertTrue(
            any("digest mismatch" in error and prov.FORMULA_PATH in error
                for error in errors),
            errors)

    def test_negative_missing_document(self) -> None:
        docs = prov.build_docs(COMMIT)
        bad = dict(docs)
        del bad[prov.WXS_PATH]
        errors = prov.verify_docs(bad)
        self.assertTrue(
            any("missing documents" in error for error in errors), errors)

    def test_negative_expect_commit_mismatch(self) -> None:
        docs = prov.build_docs(COMMIT)
        errors = prov.verify_docs(dict(docs), expect_commit=OTHER_COMMIT)
        self.assertTrue(
            any("!= expected" in error for error in errors), errors)

    def test_negative_dirty_commit_refused(self) -> None:
        docs = prov.build_docs(COMMIT)
        bad = dict(docs)
        slsa = json.loads(bad[prov.SLSA_PATH])
        slsa["predicate"]["runDetails"]["materials"][0]["digest"][
            "gitCommit"] = "dirty"
        bad[prov.SLSA_PATH] = prov.canonical_json(slsa)
        errors = prov.verify_docs(bad)
        self.assertTrue(
            any("dirty/unpinned" in error for error in errors), errors)

    def test_negative_prefix_leak_refused(self) -> None:
        docs = prov.build_docs(COMMIT)
        bad = dict(docs)
        bad[prov.CASK_PATH] = bad[prov.CASK_PATH] + "\n/tmp/leak\n"
        errors = prov.verify_docs(bad)
        self.assertTrue(
            any("non-relocatable build prefix" in error
                and prov.CASK_PATH in error for error in errors),
            errors)

    def test_negative_malformed_json_refused(self) -> None:
        docs = prov.build_docs(COMMIT)
        bad = dict(docs)
        bad[prov.SLSA_PATH] = "{not json"
        errors = prov.verify_docs(bad)
        self.assertTrue(
            any("invalid JSON" in error for error in errors), errors)

    def test_negative_missing_platform_archive(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-bundle-") as tmp:
            dist = Path(tmp) / "dist"
            dist.mkdir()
            with self.assertRaisesRegex(ValueError, "missing platform archive"):
                prov.resolve_bundle_path(dist, prov.VERSION, "darwin-arm64")

    def test_negative_duplicate_archive_conflict(self) -> None:
        # The repository name and the GNU-triple alias holding different
        # bytes is the ambiguous-closure refusal (fail closed, no pick).
        with tempfile.TemporaryDirectory(prefix="b3-bundle-") as tmp:
            dist = Path(tmp) / "dist"
            dist.mkdir()
            repo = "ghc-jvm-%s-darwin-arm64.tar.gz" % prov.VERSION
            gnu = "ghc-jvm-%s-aarch64-apple-darwin.tar.gz" % prov.VERSION
            (dist / repo).write_bytes(b"bytes-a")
            (dist / gnu).write_bytes(b"bytes-b")
            with self.assertRaisesRegex(
                    ValueError, "duplicate platform archive"):
                prov.resolve_bundle_path(dist, prov.VERSION, "darwin-arm64")

    def test_positive_alias_same_bytes_resolves(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-bundle-") as tmp:
            dist = Path(tmp) / "dist"
            dist.mkdir()
            repo = "ghc-jvm-%s-darwin-arm64.tar.gz" % prov.VERSION
            gnu = "ghc-jvm-%s-aarch64-apple-darwin.tar.gz" % prov.VERSION
            (dist / repo).write_bytes(b"same-bytes")
            (dist / gnu).write_bytes(b"same-bytes")
            resolved = prov.resolve_bundle_path(
                dist, prov.VERSION, "darwin-arm64")
            self.assertEqual(resolved, dist / repo)

    def test_negative_bundle_binding_drift(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-bundle-") as tmp:
            dist = _stage_dist_dir(Path(tmp))
            real = prov.read_bundle_digests(dist, prov.VERSION)
            docs = prov.build_docs(COMMIT, bundle_digests=dict(real))
            victim = sorted(real)[0]
            (dist / victim).write_bytes(b"drifted-bytes")
            errors = prov.verify_docs(dict(docs), dist_dir=dist)
            self.assertTrue(
                any("digest mismatch" in error or "missing platform binding"
                    in error for error in errors),
                errors)

    def test_negative_unbound_bundles_refused(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-bundle-") as tmp:
            dist = _stage_dist_dir(Path(tmp))
            docs = prov.build_docs(COMMIT)
            errors = prov.verify_docs(dict(docs), dist_dir=dist)
            self.assertTrue(
                any("missing platform binding" in error for error in errors),
                errors)

    def test_prefix_leak_scan_scales_linearly(self) -> None:
        docs = prov.build_docs(COMMIT)
        small = dict(docs)
        large = dict(docs)
        for i in range(39):
            large["extra-%02d.txt" % i] = (
                "generated installer note %d\n" % i) * 200
        start = time.perf_counter()
        self.assertEqual(prov.audit_doc_prefix_leaks(small), [])
        t_small = time.perf_counter() - start
        start = time.perf_counter()
        self.assertEqual(prov.audit_doc_prefix_leaks(large), [])
        t_large = time.perf_counter() - start
        _assert_subquadratic(self, t_small, t_large, 4, "prefix-leak")


class SliceHygiene(unittest.TestCase):
    """Slice-scoped hygiene: compile-clean sources, no drift elsewhere."""

    def test_scripts_compile_clean(self) -> None:
        for path in OWNED_SOURCES:
            with self.subTest(path=path.name):
                compiled = py_compile.compile(str(path), doraise=True)
                self.assertTrue(str(compiled).endswith(".pyc"), compiled)

    def test_no_untouched_file_diffs(self) -> None:
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no", "--",
             "jvm", "native-hs", "scripts", "tests"],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT),
        )
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        allowed = {str(p.relative_to(ROOT)) for p in OWNED_SOURCES}
        allowed.add(str(Path(__file__).resolve().relative_to(ROOT)))
        for line in proc.stdout.splitlines():
            with self.subTest(line=line):
                _status, _sep, name = line[:2], line[2:3], line[3:].strip()
                name = name.strip('"')
                self.assertIn(name, allowed, "unexpected dirty file: %s" % line)


if __name__ == "__main__":
    unittest.main()
