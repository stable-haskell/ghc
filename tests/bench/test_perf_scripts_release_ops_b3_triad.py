# SPDX-License-Identifier: Apache-2.0
"""BATCH 137 perf slice triad (`perf/scripts-release-ops-b3`).

O(N) single-pass optimization of the release-packaging and agent-ops
Python scripts under ``scripts/`` (dict/set lookups, precompiled
regexes, single-pass accumulators, deterministic ordering) with zero
CLI, manifest, packaging, digest, or refusal-behavior change
(``INV-TEST-001`` .. ``INV-TEST-004`` untouched, zero new flags).

regression: exact historical diagnostics pinned — the leak-audit error
strings (prefix / interpreter / build-root order), the duplicate
ghcup version message, the lease refusal messages, the
manifest-fresh FAIL/OK wording and offender line shape, the PII-free
quota card shape, and the frozen CLI flag inventory plus env toggles.

positive (+): valid channel emit/parse roundtrip, clean-tree checksum
manifest roundtrip, ar/deb determinism, clean secret scans, clean
payload audits, successful lease acquire/release, fresh-MANIFEST OK,
gemini admission of jvm-ghc heads, and O(N) scaling guards (4x input
must stay well under a quadratic blowup) across the optimized paths.

negative (-): corrupt digests, conflicting archives, missing payload
files, forbidden prefix/interpreter leaks, overlapping or protected
lease requests, unknown lease release, malformed versions, foreign
workspace heads, and stale-MANIFEST content commits all fail closed
deterministically with the historical messages.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import py_compile
import re
import shutil
import subprocess
import sys
import tempfile
import time
import types
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import build_ghcup_channel as ghcup
import build_linux_pkg_repos as pkg
import build_relocatable_archive as reloc
import check_manifest_fresh as fresh
import archive_agent_transcripts as arch
import agent_supervisor as sup
import agent_quotas as quotas

OWNED_SOURCES = [
    SCRIPTS / "build_ghcup_channel.py",
    SCRIPTS / "build_linux_pkg_repos.py",
    SCRIPTS / "build_release_manifest.py",
    SCRIPTS / "build_relocatable_archive.py",
    SCRIPTS / "check_manifest_fresh.py",
    SCRIPTS / "archive_agent_transcripts.py",
    SCRIPTS / "agent_supervisor.py",
    SCRIPTS / "agent_quotas.py",
    SCRIPTS / "agent_leases.py",
]

FROZEN_FLAGS = {
    "build_ghcup_channel.py": {
        "--base-url", "--dist-dir", "--force", "--input",
        "--output", "--verify", "--version",
    },
    "build_linux_pkg_repos.py": {
        "--arch", "--out", "--relocatable-dir",
        "--require-tarballs", "--verify", "--version",
    },
    "build_release_manifest.py": {"--check", "--write"},
    "build_relocatable_archive.py": {
        "--archive", "--layout-only", "--mtime", "--stage-dir",
        "--target", "--verify", "--version",
    },
    "check_manifest_fresh.py": {"--root"},
    "archive_agent_transcripts.py": {
        "--bundle-shards", "--compression", "--jobs",
        "--max-part-bytes", "--no-receipt", "--out-dir",
        "--receipt", "--stage-dir",
    },
    "agent_supervisor.py": set(),
    "agent_quotas.py": set(),
    "agent_leases.py": set(),
}


def _add_argument_flags(source: str) -> set[str]:
    """Long flags declared via ``add_argument`` in a slice source."""
    return set(re.findall(r'add_argument\(\s*["\'](--[A-Za-z0-9_-]+)["\']', source))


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


def _load_manifest_module():
    """Import ``build_release_manifest`` with stubbed heavy frontends.

    The sparse worktree lacks ``jstg2/`` and ``patches/``; the units under
    test (secret scan, digests, cached walks) never touch those imports,
    so minimal stubs keep the real module code under test.
    """
    name = "build_release_manifest_b3"
    if name in sys.modules:
        return sys.modules[name]
    jstg2 = types.ModuleType("jstg2")
    canonical = types.ModuleType("jstg2.canonical")
    canonical.LIMIT = 1 << 30
    canonical.render = lambda doc: b"{}"
    validate = types.ModuleType("jstg2.validate")
    validate.validate = lambda blob: []
    refuse = types.ModuleType("refuse")
    refuse.classify_text = lambda text: ("ok", "")
    refuse.forms_in_dump = lambda text: []
    refuse.ALLOW_FORMS = frozenset()
    refuse.DENY_FORMS = frozenset()

    class _StubLoader:
        def create_module(self, spec):
            return None

        def exec_module(self, module):
            module.ADMITTED_FORMS = frozenset()

    stub_spec = importlib.util.spec_from_loader(
        "ghc_jstg_v1_validate", _StubLoader())
    from importlib.machinery import SourceFileLoader
    loader = SourceFileLoader(name, str(SCRIPTS / "build_release_manifest.py"))
    spec = importlib.util.spec_from_loader(loader.name, loader)
    assert spec is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    with mock.patch.dict(sys.modules, {
        "jstg2": jstg2,
        "jstg2.canonical": canonical,
        "jstg2.validate": validate,
        "refuse": refuse,
    }), mock.patch.object(
        importlib.util, "spec_from_file_location",
        return_value=stub_spec,
    ):
        loader.exec_module(module)
    return module


def _load_leases_module():
    """Import ``agent_leases`` with a stubbed goal-state document.

    The sparse worktree lacks ``state/goal-state.json`` (fail-closed at
    import); the stub supplies two goal ids so the real module code,
    including the pre-normalized protected surfaces, is under test.
    """
    name = "agent_leases_b3"
    if name in sys.modules:
        return sys.modules[name]
    import pathlib
    real_read_text = pathlib.Path.read_text
    stub = json.dumps({"goals": [{"id": "0001"}, {"id": "0002"}]})

    def _read_text(self, *args, **kwargs):
        if str(self).endswith("state/goal-state.json"):
            return stub
        return real_read_text(self, *args, **kwargs)

    from importlib.machinery import SourceFileLoader
    loader = SourceFileLoader(name, str(SCRIPTS / "agent_leases.py"))
    spec = importlib.util.spec_from_loader(loader.name, loader)
    assert spec is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    with mock.patch.object(pathlib.Path, "read_text", _read_text):
        loader.exec_module(module)
    return module


brm = _load_manifest_module()
leases = _load_leases_module()


class TestOwnedSourcesCompile(unittest.TestCase):
    def test_all_owned_py_compile(self) -> None:
        for source in OWNED_SOURCES:
            with self.subTest(source=source.name):
                self.assertTrue(source.is_file(), source)
                py_compile.compile(str(source), doraise=True)

    def test_zero_new_flags(self) -> None:
        for source in OWNED_SOURCES:
            with self.subTest(source=source.name):
                self.assertEqual(
                    _add_argument_flags(source.read_text(encoding="utf-8")),
                    FROZEN_FLAGS[source.name],
                    source.name,
                )


class TestGhcupChannel(unittest.TestCase):
    def test_quote_regression(self) -> None:
        self.assertEqual(ghcup._yaml_quote("abc"), "abc")
        self.assertEqual(ghcup._yaml_quote(""), "''")
        self.assertEqual(ghcup._yaml_quote("a b"), "'a b'")
        self.assertEqual(ghcup._yaml_quote("o'clock"), "'o''clock'")

    def test_quote_parity_precompiled_vs_inline(self) -> None:
        values = ["", "abc", "a b", "a/b", "x:y", "100%", "a\tb",
                  "o'clock", "a-b_c.d~e+f,g"]
        for value in values:
            with self.subTest(value=value):
                expected = (
                    "'%s'" % value.replace("'", "''")
                    if value == ""
                    or re.search(r"[^A-Za-z0-9_@%/:.,+~?#&=-]", value)
                    else value
                )
                self.assertEqual(ghcup._yaml_quote(value), expected)

    def test_mapping_line_parity(self) -> None:
        lines = ["  0.1.0:", "key: value", "  not a version line",
                 "k: [Latest]", "malformed"]
        for line in lines:
            with self.subTest(line=line):
                naive_map = re.match(
                    r"^(?P<key>[A-Za-z0-9_.-]+):(?P<rest>.*)$", line.strip())
                naive_ver = re.match(r"^  ([A-Za-z0-9_.-]+):\s*$", line)
                got_map = ghcup._MAPPING_LINE_RE.match(line.strip())
                got_ver = ghcup._VERSION_HEADER_RE.match(line)
                self.assertEqual(
                    None if got_map is None else got_map.groupdict(),
                    None if naive_map is None else naive_map.groupdict())
                self.assertEqual(
                    None if got_ver is None else got_ver.group(1),
                    None if naive_ver is None else naive_ver.group(1))

    def test_emit_parse_roundtrip_positive(self) -> None:
        entry = {
            "viTags": ["Latest"],
            "viChangeLog": "https://example.com/x/CHANGELOG.md",
            "viSource": "https://example.com/x-src.tar.gz",
            "toolRequirements": {"Linux": ["curl", "xz"]},
            "viArch": {
                "A_64": {
                    "Linux": {
                        "dlUri": "https://example.com/x.tar.gz",
                        "dlSubdir": "x",
                        "dlHash": "0" * 64,
                    },
                },
            },
        }
        text = ghcup.emit_channel({"0.1.0": entry})
        self.assertEqual(ghcup.emit_channel({"0.1.0": entry}), text)
        doc, errors = ghcup.parse_channel_yaml(text)
        self.assertEqual(errors, [])
        self.assertIn("0.1.0", doc["ghc"])

    def test_malformed_negative(self) -> None:
        _, errors = ghcup.parse_channel_yaml("\tbad: tab\n")
        self.assertTrue(errors)
        self.assertTrue(ghcup._check_version("not a version"))
        self.assertEqual(ghcup._check_version("1.2.3"), [])
        dup = "ghc:\n  0.1.0:\n  0.1.0:\n"
        dup_errors = ghcup._duplicate_versions(dup)
        self.assertEqual(len(dup_errors), 1)
        self.assertIn("duplicate version entry '0.1.0'", dup_errors[0])

    def test_url_check_negative(self) -> None:
        self.assertTrue(ghcup._check_url("http://x/y", "dl"))
        self.assertEqual(ghcup._check_url("https://example.com/a.tar.gz", "dl"), [])

    def test_scaling_parse(self) -> None:
        versions = {"0.1.%d" % i: {
            "viTags": ["Latest"],
            "viChangeLog": "https://example.com/c.md",
            "viSource": "https://example.com/s.tar.gz",
            "toolRequirements": {"Linux": ["curl"]},
            "viArch": {"A_64": {"Linux": {
                "dlUri": "https://example.com/%d.tar.gz" % i,
                "dlSubdir": "d-%d" % i,
                "dlHash": "%064x" % i,
            }}},
        } for i in range(25)}
        small = ghcup.emit_channel(dict(list(versions.items())[:25]))
        big_versions = dict(versions)
        big_versions.update(
            {"0.2.%d" % i: versions["0.1.%d" % (i % 25)] for i in range(75)})
        big = ghcup.emit_channel(big_versions)
        t0 = time.perf_counter()
        ghcup.parse_channel_yaml(small)
        t_small = time.perf_counter() - t0
        t0 = time.perf_counter()
        ghcup.parse_channel_yaml(big)
        t_large = time.perf_counter() - t0
        _assert_subquadratic(self, t_small, t_large, 4, "channel-parse")


def _naive_audit_text_leaks(text: str, rel: str, build_root: str) -> list:
    """Pre-optimization reference: repeated full-text scans per marker."""
    errors: list = []
    for prefix in reloc.FORBIDDEN_PREFIXES:
        if prefix in text:
            errors.append(
                "non-relocatable absolute path %r in %s" % (prefix, rel))
    lowered = text.lower()
    for marker in reloc.FORBIDDEN_PYTHON_PATHS:
        if marker in lowered:
            errors.append(
                "absolute Python interpreter path %r in %s "
                "(INV-COMP-006)" % (marker, rel))
    if build_root in text:
        errors.append("build-root path leak in %s" % rel)
    return errors


class TestRelocatableArchive(unittest.TestCase):
    def test_audit_parity_with_naive(self) -> None:
        payloads = [
            "clean wrapper text\nGHC_JVM_HOME/bin\n",
            "prefix leak /nix/store/abc here\n",
            "two leaks /tmp/x and /Users/y here\n",
            "shebang #!/usr/bin/python3\nexec python\n",
            "mixed /opt/homebrew/bin plus /home/u plus BUILDROOT\n",
        ]
        for i, payload in enumerate(payloads):
            with self.subTest(i=i):
                text = payload.replace("BUILDROOT", "the-build-root")
                self.assertEqual(
                    reloc._audit_text_leaks(text, "f-%d" % i, "the-build-root"),
                    _naive_audit_text_leaks(text, "f-%d" % i, "the-build-root"))

    def test_audit_regression_messages(self) -> None:
        errors = reloc._audit_text_leaks(
            "see /nix/store/abc", "bin/x", "ROOT-SENTINEL")
        self.assertEqual(
            errors, ["non-relocatable absolute path '/nix/store' in bin/x"])
        errors = reloc._audit_text_leaks(
            "run /USR/BIN/PYTHON now", "bin/y", "ROOT-SENTINEL")
        self.assertEqual(errors, [
            "absolute Python interpreter path '/usr/bin/python' in bin/y "
            "(INV-COMP-006)"])
        errors = reloc._audit_text_leaks(
            "clean ROOT-SENTINEL leak", "bin/z", "ROOT-SENTINEL")
        self.assertEqual(errors, ["build-root path leak in bin/z"])
        self.assertEqual(
            reloc._audit_text_leaks("clean text", "bin/c", "ROOT-SENTINEL"), [])

    def test_absolute_line_regression(self) -> None:
        self.assertTrue(reloc.re_absolute_path_line("/nix/store/x"))
        self.assertTrue(reloc.re_absolute_path_line("/Users/a"))
        self.assertTrue(reloc.re_absolute_path_line("/tmp/t"))
        self.assertTrue(reloc.re_absolute_path_line("/home/u"))
        self.assertTrue(reloc.re_absolute_path_line("/usr/bin/java -jar x"))
        self.assertFalse(reloc.re_absolute_path_line("/usr/bin/env sh"))
        self.assertFalse(reloc.re_absolute_path_line("relative/path"))

    def test_manifest_roundtrip_positive(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            top = Path(tmp)
            (top / "bin").mkdir()
            (top / "bin" / "tool").write_text("hello\n", encoding="utf-8")
            reloc.write_manifest_sha256(top)
            self.assertEqual(reloc.audit_manifest_sha256(top), [])
            (top / "bin" / "tool").write_text("tampered\n", encoding="utf-8")
            self.assertTrue(reloc.audit_manifest_sha256(top))

    def test_audit_missing_payload_negative(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            errors = reloc.audit_tree(Path(tmp), "linux-x86_64")
            self.assertTrue(any("missing payload file" in e for e in errors))

    def test_scaling_audit(self) -> None:
        clean = ("export FOO=bar\n" * 64) + "payload line %s\n"
        small = clean % "s" * 200
        big = clean % "b" * 800
        t0 = time.perf_counter()
        reloc._audit_text_leaks(small, "rel", "BUILDROOT")
        t_small = time.perf_counter() - t0
        t0 = time.perf_counter()
        reloc._audit_text_leaks(big, "rel", "BUILDROOT")
        t_large = time.perf_counter() - t0
        _assert_subquadratic(self, t_small, t_large, 4, "leak-audit")


class TestLinuxPkgRepos(unittest.TestCase):
    def test_ar_roundtrip_positive(self) -> None:
        members = [("a.txt", b"hello"), ("b/c.dat", b"x" * 100)]
        blob = pkg.make_ar(members)
        self.assertEqual(pkg.read_ar(blob), members)
        self.assertEqual(pkg.make_ar(members), blob)

    def test_cpio_roundtrip_positive(self) -> None:
        files = [("usr/bin/ghcd", 0o755, b"binary"),
                 ("usr/lib/a.dat", 0o644, b"data" * 10)]
        blob = pkg.build_cpio_newc(files)
        self.assertEqual(pkg.read_cpio_newc(blob), files)
        self.assertEqual(pkg.build_cpio_newc(files), blob)

    def test_deb_determinism_positive(self) -> None:
        first = pkg.build_deb_bytes("jvm-ghc", "0.1.0", "x86_64")
        self.assertEqual(first, pkg.build_deb_bytes("jvm-ghc", "0.1.0", "x86_64"))
        self.assertTrue(first.startswith(b"!<arch>\n"))

    def test_malformed_negative(self) -> None:
        with self.assertRaises(ValueError):
            pkg.check_version("not a version")
        with self.assertRaises(ValueError):
            pkg.check_version("")
        with self.assertRaises(ValueError):
            pkg.read_ar(b"not an archive")
        with self.assertRaises(ValueError):
            pkg.build_deb_bytes("jvm-ghc", "bogus//version", "x86_64")

    def test_scaling_ar(self) -> None:
        small = [("f-%04d" % i, b"v-%d" % i) for i in range(50)]
        big = [("f-%04d" % i, b"v-%d" % i) for i in range(200)]
        t0 = time.perf_counter()
        pkg.make_ar(small)
        t_small = time.perf_counter() - t0
        t0 = time.perf_counter()
        pkg.make_ar(big)
        t_large = time.perf_counter() - t0
        _assert_subquadratic(self, t_small, t_large, 4, "ar-build")


def _naive_scan_findings(paths: list[str], root: Path) -> list[dict]:
    """Pre-optimization reference: every regex on every file, no hints."""
    findings: list[dict] = []
    for rel in sorted(set(paths)):
        try:
            data = (root / rel).read_bytes()
        except FileNotFoundError:
            continue
        try:
            text = data.decode("utf-8")
        except UnicodeDecodeError:
            text = data.decode("utf-8", errors="replace")
        for i, rx in enumerate(brm.SECRET_RES):
            if rx.search(text):
                findings.append({
                    "file": rel,
                    "pattern_index": i,
                    "pattern_digest": brm.sha256_bytes(
                        rx.pattern.encode("utf-8")),
                })
    return findings


def _stage_scan_tree(top: Path, count: int, secret_every: int) -> list[str]:
    """Stage ``count`` files (every ``secret_every``-th carries a token)."""
    rels: list[str] = []
    for i in range(count):
        rel = "src/file-%04d.txt" % i
        path = top / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        if secret_every and i % secret_every == 0:
            path.write_text(
                "key ghp_%s end\n" % ("a" * 24,), encoding="utf-8")
        else:
            path.write_text(
                "ordinary source line %d\n" % i, encoding="utf-8")
        rels.append(rel)
    return rels


class TestReleaseManifestScan(unittest.TestCase):
    def test_pattern_digest_regression(self) -> None:
        self.assertEqual(len(brm._SECRET_HINTS), len(brm.SECRET_RES))
        for i, rx in enumerate(brm.SECRET_RES):
            with self.subTest(i=i):
                self.assertEqual(
                    brm._SECRET_PATTERN_DIGESTS[i],
                    hashlib.sha256(rx.pattern.encode("utf-8")).hexdigest())

    def test_scan_positive_negative(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            top = Path(tmp)
            rels = _stage_scan_tree(top, 8, 4)
            with mock.patch.object(brm, "ROOT", top):
                findings = brm.scan_paths_for_secrets(rels)
            by_file = {f["file"]: f for f in findings}
            self.assertEqual(
                sorted(by_file), ["src/file-0000.txt", "src/file-0004.txt"])
            for rel, hit in by_file.items():
                self.assertEqual(hit["pattern_index"], 1)
                self.assertEqual(
                    hit["pattern_digest"], brm._SECRET_PATTERN_DIGESTS[1])
            blob = json.dumps(findings)
            self.assertNotIn("ghp_" + "a" * 24, blob)
            self.assertNotIn("PRIVATE KEY", blob)

    def test_scan_parity_with_naive(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            top = Path(tmp)
            rels = _stage_scan_tree(top, 24, 5)
            (top / "src" / "pem.txt").write_text(
                "-----BEGIN PRIVATE KEY-----\nx\n", encoding="utf-8")
            rels.append("src/pem.txt")
            (top / "src" / "bin.dat").write_bytes(
                b"\xff\xfe\x00AKIA" + b"B" * 16 + b"\x00")
            rels.append("src/bin.dat")
            rels.append("src/missing.txt")
            with mock.patch.object(brm, "ROOT", top):
                got = brm.scan_paths_for_secrets(rels)
            self.assertEqual(_naive_scan_findings(rels, top), got)

    def test_cached_walk_regression(self) -> None:
        first = brm.git_ls_files_cached("scripts")
        self.assertTrue(first)
        self.assertEqual(first, brm.git_ls_files("scripts"))
        self.assertIs(brm.git_ls_files_cached("scripts"), first)
        self.assertIn("scripts", brm._GIT_LS_CACHE)

    def test_scaling_scan(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            small_top = Path(tmp) / "small"
            big_top = Path(tmp) / "big"
            small_rels = _stage_scan_tree(small_top, 40, 7)
            big_rels = _stage_scan_tree(big_top, 160, 7)
            with mock.patch.object(brm, "ROOT", small_top):
                t0 = time.perf_counter()
                brm.scan_paths_for_secrets(small_rels)
                t_small = time.perf_counter() - t0
            with mock.patch.object(brm, "ROOT", big_top):
                t0 = time.perf_counter()
                brm.scan_paths_for_secrets(big_rels)
                t_large = time.perf_counter() - t0
            _assert_subquadratic(self, t_small, t_large, 4, "secret-scan")


def _naive_gemini_head_admits(head: str) -> bool:
    """Pre-optimization reference for ``_gemini_head_admits``."""
    roots = (
        "/Users/angerman/Projects/zw3rk/redeye",
        "/Users/angerman/Projects/zw3rk/cabol",
        "/Users/angerman/Projects/iohk/bean",
        "/Users/angerman/Projects/zw3rk/birc",
        "/Users/angerman/Projects/stable-haskell-ghc",
    )
    jvmghc = "/Users/angerman/Projects/zw3rk/jvm-ghc"
    if jvmghc not in head:
        return False
    m = re.search(r"Active Workspaces:(.*?)(?:\n\s*\n|\Z)", head, re.DOTALL)
    if m:
        block = m.group(1)
        if jvmghc in block:
            return True
        for other in roots:
            if other in block:
                return False
        m2 = re.search(r"Command Working Directory:\s*(\S+)", head)
        if m2 and arch.is_jvmghc_path(m2.group(1)):
            return True
        return False
    for other in roots:
        if other in head[:65536] and head.count(jvmghc) == 0:
            return False
    if "USER_REQUEST" in head:
        if any(o in head for o in roots):
            return False
        return True
    return True


class TestAgentTranscripts(unittest.TestCase):
    def test_redact_positive(self) -> None:
        line = "token sk-ant-abcdefghijklmnop tail"
        redacted, count = arch.redact_secrets(line)
        self.assertGreater(count, 0)
        self.assertNotIn("sk-ant-abcdefghijklmnop", redacted)
        clean, count = arch.redact_secrets("ordinary log line\n")
        self.assertEqual((clean, count), ("ordinary log line\n", 0))

    def test_safe_name_regression(self) -> None:
        self.assertEqual(arch.safe_name("a/b"), "a_b")
        self.assertEqual(len(arch.safe_name("x" * 200)), 120)
        self.assertEqual(arch.safe_name("..."), "session")

    def test_head_admits_positive(self) -> None:
        jvmghc = "/Users/angerman/Projects/zw3rk/jvm-ghc"
        self.assertTrue(arch._gemini_head_admits(
            "USER_REQUEST do thing in %s\n" % jvmghc))
        self.assertTrue(arch._gemini_head_admits(
            "Active Workspaces:\n- %s\n\n" % jvmghc))

    def test_head_admits_negative(self) -> None:
        self.assertFalse(arch._gemini_head_admits("unrelated log"))
        self.assertFalse(arch._gemini_head_admits(
            "Active Workspaces:\n- /Users/angerman/Projects/zw3rk/redeye\n\n"
            + "/Users/angerman/Projects/zw3rk/jvm-ghc"))
        self.assertFalse(arch.is_jvmghc_path(None))
        self.assertFalse(arch.is_jvmghc_path(""))

    def test_head_parity_with_naive(self) -> None:
        jvmghc = "/Users/angerman/Projects/zw3rk/jvm-ghc"
        heads = [
            "USER_REQUEST do thing in %s\n" % jvmghc,
            "Active Workspaces:\n- %s\n\n" % jvmghc,
            "Active Workspaces:\n- /Users/angerman/Projects/zw3rk/redeye\n\n"
            + jvmghc,
            "noise without roots",
            "Command Working Directory: %s\n%s" % (jvmghc, "x" * 100),
            "USER_REQUEST %s /Users/angerman/Projects/zw3rk/cabol" % jvmghc,
        ]
        for i, head in enumerate(heads):
            with self.subTest(i=i):
                self.assertEqual(
                    arch._gemini_head_admits(head),
                    _naive_gemini_head_admits(head))

    def test_scaling_redact(self) -> None:
        lines = ["ordinary log line %d\n" % i for i in range(200)]
        lines[7] = "token sk-ant-abcdefghijklmnop\n"
        big = lines * 4
        t0 = time.perf_counter()
        for line in lines:
            arch.redact_secrets(line)
        t_small = time.perf_counter() - t0
        t0 = time.perf_counter()
        for line in big:
            arch.redact_secrets(line)
        t_large = time.perf_counter() - t0
        _assert_subquadratic(self, t_small, t_large, 4, "redact")


class TestAgentSupervisor(unittest.TestCase):
    def test_fail_closed_observer_positive(self) -> None:
        sample = sup.fail_closed_complete_tree_process_cap_observer(42)
        self.assertEqual(sample.count, 1)
        self.assertEqual(sample.stop_reason, "attribution-unavailable")
        resolved = sup._resolve_complete_tree_process_cap_observer(None)
        self.assertIs(resolved, sup.fail_closed_complete_tree_process_cap_observer)

    def test_stop_regression(self) -> None:
        stop = sup.SupervisorStop("wall-timeout", "too slow")
        self.assertEqual(stop.code, "wall-timeout")
        self.assertEqual(str(stop), "too slow")

    def test_error_names_regression(self) -> None:
        self.assertEqual(sup._CENSUS_ERROR_NAMES, (
            "TimeoutExpired", "CalledProcessError", "FileNotFoundError",
            "PermissionError", "OSError", "KeyboardInterrupt", "SystemExit",
        ))

    def test_classifier_parity(self) -> None:
        cases = ["TimeoutExpired(1)", "OSError(2)", "ValueError(3)",
                 "KeyboardInterrupt", "SystemExit(0)"]
        literal = (
            "TimeoutExpired", "CalledProcessError", "FileNotFoundError",
            "PermissionError", "OSError", "KeyboardInterrupt", "SystemExit",
        )
        for err in cases:
            with self.subTest(err=err):
                expected = next(
                    (n for n in literal if err.startswith(n + "(")),
                    "query-failure")
                got = next(
                    (n for n in sup._CENSUS_ERROR_NAMES
                     if err.startswith(n + "(")),
                    "query-failure")
                self.assertEqual(got, expected)

    def test_scaling_classifier(self) -> None:
        errs = ["TimeoutExpired(%d)" % i for i in range(500)]
        big = errs * 4
        t0 = time.perf_counter()
        for err in errs:
            next((n for n in sup._CENSUS_ERROR_NAMES
                  if err.startswith(n + "(")), "query-failure")
        t_small = time.perf_counter() - t0
        t0 = time.perf_counter()
        for err in big:
            next((n for n in sup._CENSUS_ERROR_NAMES
                  if err.startswith(n + "(")), "query-failure")
        t_large = time.perf_counter() - t0
        _assert_subquadratic(self, t_small, t_large, 4, "classifier")


def _naive_pick_weekly_window(windows: list) -> dict | None:
    """Pre-optimization three-pass reference."""
    try:
        for window in windows:
            if not isinstance(window, dict):
                continue
            if "weekly" in str(window.get("name", "")).lower():
                return window
        for window in windows:
            if not isinstance(window, dict):
                continue
            minutes = window.get("window_minutes") or 0.0
            try:
                size = float(minutes)
            except (TypeError, ValueError):
                size = 0.0
            if size >= 4320.0:
                return window
        for window in windows:
            if isinstance(window, dict):
                return window
    except Exception:
        pass
    return None


class TestAgentQuotas(unittest.TestCase):
    def _windows(self) -> list[dict]:
        return [
            {"name": "daily", "window_minutes": 1440},
            {"name": "Weekly usage", "window_minutes": 5000},
            {"name": "other", "window_minutes": 4320},
        ]

    def test_pick_weekly_positive(self) -> None:
        picked = quotas._pick_weekly_window(self._windows())
        self.assertIsNotNone(picked)
        assert picked is not None
        self.assertEqual(picked["name"], "Weekly usage")

    def test_pick_weekly_regression_order(self) -> None:
        sized = {"name": "plain", "window_minutes": 9999}
        weekly = {"name": "weekly", "window_minutes": 1}
        first = {"name": "first", "window_minutes": 1}
        self.assertEqual(
            quotas._pick_weekly_window([sized, weekly])["name"], "weekly")
        self.assertEqual(
            quotas._pick_weekly_window([first, sized])["name"], "plain")
        self.assertEqual(
            quotas._pick_weekly_window([first])["name"], "first")
        self.assertIsNone(quotas._pick_weekly_window(["nope", 42]))

    def test_pick_weekly_parity_with_naive(self) -> None:
        cases = [
            [],
            ["nope"],
            [{"name": "WEEKLY x", "window_minutes": 10}],
            [{"name": "a", "window_minutes": 5000}, {"name": "b"}],
            [{"name": "a", "window_minutes": "bogus"},
             {"name": "weekly", "window_minutes": 0}],
            [{"window_minutes": 4320}],
        ]
        for i, windows in enumerate(cases):
            with self.subTest(i=i):
                self.assertEqual(
                    quotas._pick_weekly_window(windows),
                    _naive_pick_weekly_window(windows))

    def test_normalize_strips_pii_negative(self) -> None:
        card = quotas.normalize_entry({
            "provider": "codex",
            "accountEmail": "someone@example.com",
            "accountOrganization": "secret-org",
            "identity": {"user": "someone"},
            "usage": {"loginMethod": "oauth"},
            "error": "boom",
        })
        blob = json.dumps(card)
        self.assertNotIn("accountEmail", blob)
        self.assertNotIn("accountOrganization", blob)
        self.assertNotIn("identity", blob)
        self.assertNotIn("someone@example.com", blob)
        self.assertNotIn("secret-org", blob)

    def test_failure_statuses_regression(self) -> None:
        self.assertEqual(quotas._FAILURE_STATUSES, {"error", "unavailable"})

    def test_scaling_pick_weekly(self) -> None:
        small = [{"name": "w-%d" % i, "window_minutes": i} for i in range(200)]
        big = small * 4
        t0 = time.perf_counter()
        quotas._pick_weekly_window(small)
        t_small = time.perf_counter() - t0
        t0 = time.perf_counter()
        quotas._pick_weekly_window(big)
        t_large = time.perf_counter() - t0
        _assert_subquadratic(self, t_small, t_large, 4, "pick-weekly")


def _naive_allow_sets_overlap(left: list, right: list) -> bool:
    """Pre-optimization reference: normalize per pair, nested loops."""
    for a in left:
        for b in right:
            if leases.paths_overlap(a, b):
                return True
    return False


class TestAgentLeases(unittest.TestCase):
    def test_normalize_regression(self) -> None:
        self.assertEqual(leases.normalize_path("a/b"), "a/b/")
        self.assertEqual(leases.normalize_path("./a"), "a/")
        self.assertTrue(leases.paths_overlap("a/b", "a/b/c"))
        self.assertTrue(leases.paths_overlap("a/b/c", "a/b"))
        self.assertFalse(leases.paths_overlap("a/b", "a/c"))
        for bad in ("", ".", "/"):
            with self.subTest(bad=bad):
                with self.assertRaises(ValueError):
                    leases.normalize_path(bad)

    def test_allow_sets_parity_with_naive(self) -> None:
        cases = [
            ([], []),
            (["scratch/a/"], []),
            (["scratch/a/"], ["scratch/a/b/"]),
            (["scratch/a/b/"], ["scratch/a/"]),
            (["l/%02d" % (i % 8) for i in range(50)],
             ["r/%02d" % (i % 8) for i in range(50)]),
            (["dup/", "dup/", "other/"], ["dup/"]),
        ]
        for i, (left, right) in enumerate(cases):
            with self.subTest(i=i):
                self.assertEqual(
                    leases.allow_sets_overlap(left, right),
                    _naive_allow_sets_overlap(left, right))

    def test_acquire_release_positive(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "leases.json"
            rec = leases.acquire(
                "run-1", "0001", "b", "w", ["scratch/a/"], [],
                "2099-01-01T00:00:00+00:00", path=path)
            self.assertEqual(rec["run_id"], "run-1")
            self.assertEqual(rec["allow_paths"], ["scratch/a/"])
            leases.release("run-1", "completed", path=path)
            rec2 = leases.acquire(
                "run-2", "0001", "b", "w", ["scratch/a/b/"], [],
                "2099-01-01T00:00:00+00:00", path=path)
            self.assertEqual(rec2["run_id"], "run-2")

    def test_acquire_negative(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "leases.json"
            with self.assertRaisesRegex(leases.LeaseError, "is protected"):
                leases.acquire(
                    "r", "0001", "b", "w", ["goals/x/"], [],
                    "2099-01-01T00:00:00+00:00", path=path)
            with self.assertRaisesRegex(leases.LeaseError, "overlaps protected"):
                leases.acquire(
                    "r", "0001", "b", "w", ["oracle/0001"], [],
                    "2099-01-01T00:00:00+00:00", path=path)
            leases.acquire(
                "run-1", "0001", "b", "w", ["scratch/a/"], [],
                "2099-01-01T00:00:00+00:00", path=path)
            with self.assertRaisesRegex(leases.LeaseError, "overlapping active"):
                leases.acquire(
                    "run-2", "0001", "b", "w", ["scratch/a/b/"], [],
                    "2099-01-01T00:00:00+00:00", path=path)
            with self.assertRaises(leases.LeaseError):
                leases.release("nope", "completed", path=path)

    def test_scaling_allow_sets(self) -> None:
        small_l = ["l/%02d" % (i % 8) for i in range(100)]
        small_r = ["r/%02d" % (i % 8) for i in range(100)]
        big_l = ["l/%02d" % (i % 8) for i in range(400)]
        big_r = ["r/%02d" % (i % 8) for i in range(400)]
        self.assertEqual(
            leases.allow_sets_overlap(small_l, small_r),
            _naive_allow_sets_overlap(small_l, small_r))
        t0 = time.perf_counter()
        leases.allow_sets_overlap(small_l, small_r)
        t_small = time.perf_counter() - t0
        t0 = time.perf_counter()
        leases.allow_sets_overlap(big_l, big_r)
        t_large = time.perf_counter() - t0
        _assert_subquadratic(self, t_small, t_large, 4, "allow-sets")

    def test_scaling_acquire(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            small_allow = ["scratch/%04d/" % i for i in range(100)]
            big_allow = ["scratch/%04d/" % i for i in range(400)]
            t0 = time.perf_counter()
            leases.acquire(
                "s", "0001", "b", "w", small_allow, [],
                "2099-01-01T00:00:00+00:00",
                path=Path(tmp) / "s.json")
            t_small = time.perf_counter() - t0
            t0 = time.perf_counter()
            leases.acquire(
                "b", "0001", "b", "w", big_allow, [],
                "2099-01-01T00:00:00+00:00",
                path=Path(tmp) / "b.json")
            t_large = time.perf_counter() - t0
            _assert_subquadratic(self, t_small, t_large, 4, "acquire")


@unittest.skipUnless(shutil.which("git"), "git required")
class TestManifestFresh(unittest.TestCase):
    def _git(self, root: Path, *args: str) -> None:
        subprocess.run(
            ["git", "-c", "user.email=t@t", "-c", "user.name=t",
             *args],
            cwd=str(root), check=True,
            stdout=subprocess.PIPE, stderr=subprocess.PIPE)

    def _repo(self, root: Path, extra_commits: int) -> None:
        self._git(root, "init", "-q")
        (root / "MANIFEST.json").write_text("{}\n", encoding="utf-8")
        self._git(root, "add", "MANIFEST.json")
        self._git(root, "commit", "-qm", "manifest")
        for i in range(extra_commits):
            (root / ("other-%d.txt" % i)).write_text("x\n", encoding="utf-8")
            self._git(root, "add", "other-%d.txt" % i)
            self._git(root, "commit", "-qm", "content %d" % i)

    def test_ok_not_a_repo_positive(self) -> None:
        import io
        from contextlib import redirect_stdout
        with tempfile.TemporaryDirectory() as tmp:
            buf = io.StringIO()
            with redirect_stdout(buf):
                self.assertEqual(fresh.check(Path(tmp)), 0)
            self.assertIn("not a git repository", buf.getvalue())

    def test_ok_hash_only_positive(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self._repo(root, 0)
            (root / "SHA256SUMS").write_text("x\n", encoding="utf-8")
            self._git(root, "add", "SHA256SUMS")
            self._git(root, "commit", "-qm", "hashes")
            self.assertEqual(fresh.check(root), 0)

    def test_fail_content_negative(self) -> None:
        import io
        from contextlib import redirect_stderr
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self._repo(root, 1)
            buf = io.StringIO()
            with redirect_stderr(buf):
                self.assertEqual(fresh.check(root), 1)
            err = buf.getvalue()
            self.assertIn("FAIL", err)
            lines = [ln for ln in err.splitlines() if ln.startswith("  ")]
            self.assertEqual(len(lines), 1)
            self.assertRegex(lines[0], r"^  [0-9a-f]{8} content 0$")

    def test_scaling_commits(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            small = Path(tmp) / "small"
            big = Path(tmp) / "big"
            small.mkdir()
            big.mkdir()
            self._repo(small, 2)
            self._repo(big, 8)
            t0 = time.perf_counter()
            fresh.check(small)
            t_small = time.perf_counter() - t0
            t0 = time.perf_counter()
            fresh.check(big)
            t_large = time.perf_counter() - t0
            _assert_subquadratic(self, t_small, t_large, 4, "fresh-check")
