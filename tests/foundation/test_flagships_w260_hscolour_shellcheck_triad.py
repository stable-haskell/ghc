# SPDX-License-Identifier: Apache-2.0
"""``+`` / ``-`` / regression triad for hscolour + ShellCheck harness
fixes (w260, senior RCA from ``job-1709`` on ``x86_64-linux-9``).

Real ``hscolour 1.25`` prints ``hscolour 1.25`` (lowercase) for
``--version`` and requires the attached output flag
``-html -o<path>``; the harness once asserted case-sensitive
``'HsColour' in version`` and passed ``['-o', '<path>']`` as two
separate args, failing a healthy binary closed. Both
``_check_hscolour`` and the Wave 1 ``--wave1-e2e`` probe
(``_run_wave1_e2e``) must use the case-insensitive version check and
the attached ``-html``/``-o<path>`` form, and the rendered output
must be verified as HTML.

On ``x86_64-linux-9`` ShellCheck 0.11.0 may not be pre-realized in
``/nix/store``. Discovery (store glob under ``NIX_STORE_DIR``, then a
store-resolved ``shellcheck`` on ``PATH``) must record honest
``MISSING_OFFLINE_SOURCE`` without failing the Wave 1
``alex``/``happy``/``hscolour`` gate when ShellCheck is absent,
unless ShellCheck was explicitly requested (``--require-shellcheck``
or a non-Wave-1 selection). Whenever a real 0.11.0 binary IS present,
the live functional corpus still runs.

Hermetic by design: child runs are stubbed with a fake that mimics
real ``hscolour`` refusal of the bare ``-o`` form; no Nix store, no
compilers, no network.
"""
from __future__ import annotations

import hashlib
import io
import json
import os
import sys
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_flagship_tools_real as M  # noqa: E402

SHA_A = "a" * 64
SHA_B = "b" * 64

HS_VERSION = "hscolour 1.25\n"
HS_HTML = ('<html><head><title>Sample.hs</title></head><body>'
           '<span class="hs-keyword">module</span> Sample '
           '<span class="hs-var">hello</span></body></html>\n')
SHELLCHECK_VERSION = ("ShellCheck - shell script analysis tool\n"
                      "version: 0.11.0\nlicense: GNU General Public "
                      "License, version 3\n")


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _rec(args: list[str], exit_code: int = 0, stdout: str = "",
         stderr: str = "") -> dict:
    return {"command": args, "exit_code": exit_code, "stdout": stdout,
            "stderr": stderr, "wall_seconds": 0.1, "timed_out": False}


def _fake_hscolour(version: str = HS_VERSION, html: str = HS_HTML,
                   render_exit: int = 0):
    """Fake mimicking real hscolour 1.25 argv handling.

    The bare two-arg ``-o <path>`` form is refused (exit 2), exactly
    as real ``HsColour`` refuses it; only ``-html`` plus the attached
    ``-o<path>`` writes the HTML product.
    """
    def fake_run(argv: list[str], **kwargs: object) -> dict:
        args = [str(a) for a in argv]
        if "--version" in args:
            return _rec(args, stdout=version)
        if "-o" in args:
            return _rec(args, exit_code=2,
                        stderr="HsColour: -o requires an attached "
                               "argument (-o<file>)\n")
        attached = [a for a in args
                    if a.startswith("-o") and len(a) > 2]
        if "-html" not in args or not attached:
            return _rec(args, exit_code=2,
                        stderr="HsColour: -html -o<file> required\n")
        if render_exit != 0:
            return _rec(args, exit_code=render_exit,
                        stderr="render failed\n")
        Path(attached[0][2:]).write_text(html, encoding="utf-8")
        return _rec(args)
    return fake_run


def _fake_hscolour_binary(tmp: str) -> Path:
    work = Path(tmp) / "hsbin"
    work.mkdir(parents=True, exist_ok=True)
    binary = work / "hscolour"
    binary.write_bytes(b"fake-hscolour-1.25-binary")
    return binary


class HscolourBase(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        for patcher in (
                mock.patch.object(M, "_store_hash",
                                  return_value="unknown"),
                mock.patch.object(M, "_system_libs",
                                  return_value=([], "stub-inspector"))):
            patcher.start()
            self.addCleanup(patcher.stop)


class TestHscolourPositive(HscolourBase):
    def test_check_hscolour_lowercase_version_attached_o(self) -> None:
        binary = _fake_hscolour_binary(self.tmp.name)
        work = Path(self.tmp.name) / "work"
        with mock.patch.object(M, "_run_child",
                               side_effect=_fake_hscolour()):
            functional, problems = M._check_hscolour(
                binary, work, path="")
        self.assertEqual(problems, [])
        self.assertIn("hscolour 1.25", functional["version"])
        cmd = functional["render_record"]["command"]
        self.assertIn("-html", cmd)
        self.assertNotIn("-o", cmd)
        attached = [a for a in cmd if a.startswith("-o")]
        self.assertEqual(len(attached), 1)
        self.assertTrue(attached[0].startswith("-o"))
        self.assertTrue(attached[0][2:].endswith("Sample.html"))
        self.assertEqual(functional["render_sha256"],
                         _sha(HS_HTML.encode("utf-8")))
        self.assertEqual(functional["render_bytes"],
                         len(HS_HTML.encode("utf-8")))
        self.assertGreater(functional["render_bytes"], 0)

    def test_check_hscolour_mixed_case_versions_pass(self) -> None:
        for version in ("HsColour 1.25\n", "HSCOLOUR 1.25\n",
                        "hscolour 1.25\n"):
            with self.subTest(version=version.strip()):
                binary = _fake_hscolour_binary(self.tmp.name)
                work = Path(self.tmp.name) / ("w-" + version.strip()
                                              .split()[0].lower())
                with mock.patch.object(
                        M, "_run_child",
                        side_effect=_fake_hscolour(version=version)):
                    _functional, problems = M._check_hscolour(
                        binary, work, path="")
                self.assertEqual(problems, [])

    def test_wave1_e2e_hscolour_uses_html_attached_o(self) -> None:
        binary = _fake_hscolour_binary(self.tmp.name)
        work = Path(self.tmp.name) / "e2e"
        work.mkdir(parents=True, exist_ok=True)
        input_file = work / "E2ESample.hs"
        input_file.write_text("module E2ESample where\nhello = 1\n",
                              encoding="utf-8")
        with mock.patch.object(M, "_run_child",
                               side_effect=_fake_hscolour()):
            record, problems = M._run_wave1_e2e(
                tool="hscolour", binary=binary, input_file=input_file,
                origin="embedded-fallback", work=work / "out", path="")
        self.assertEqual(problems, [])
        assert record is not None
        self.assertIn("-html", record["command"])
        self.assertNotIn("-o", record["command"])
        attached = [a for a in record["command"]
                    if a.startswith("-o") and len(a) > 2]
        self.assertEqual(len(attached), 1)
        self.assertTrue(record["output_file"].endswith(".html"))
        self.assertEqual(record["output_sha256"],
                         _sha(HS_HTML.encode("utf-8")))
        self.assertEqual(record["input_sha256"],
                         _sha(input_file.read_bytes()))

    def test_ingest_probe_evidence_lowercase_version(self) -> None:
        functional = {"binary_sha256": SHA_A, "version": HS_VERSION,
                      "render_sha256": SHA_B, "render_bytes": 321}
        binary_sha, probe = M._cli_probe_evidence(
            "hscolour", {}, entry_functional=functional)
        self.assertEqual(binary_sha, SHA_A)
        self.assertIn("hscolour 1.25", probe)


class TestHscolourNegative(HscolourBase):
    def test_wrong_version_refused(self) -> None:
        binary = _fake_hscolour_binary(self.tmp.name)
        with mock.patch.object(
                M, "_run_child",
                side_effect=_fake_hscolour(version="othertool 9.9\n")):
            _functional, problems = M._check_hscolour(
                binary, Path(self.tmp.name) / "w1", path="")
        self.assertTrue(any("version" in p for p in problems))

    def test_render_failure_fails_closed(self) -> None:
        binary = _fake_hscolour_binary(self.tmp.name)
        with mock.patch.object(
                M, "_run_child",
                side_effect=_fake_hscolour(render_exit=1)):
            _functional, problems = M._check_hscolour(
                binary, Path(self.tmp.name) / "w2", path="")
        self.assertTrue(any("render" in p for p in problems))

    def test_non_html_render_refused(self) -> None:
        binary = _fake_hscolour_binary(self.tmp.name)
        with mock.patch.object(
                M, "_run_child",
                side_effect=_fake_hscolour(html="hello plain text\n")):
            _functional, problems = M._check_hscolour(
                binary, Path(self.tmp.name) / "w3", path="")
        self.assertTrue(problems)

    def test_wave1_e2e_hscolour_non_html_refused(self) -> None:
        binary = _fake_hscolour_binary(self.tmp.name)
        work = Path(self.tmp.name) / "e2e-neg"
        work.mkdir(parents=True, exist_ok=True)
        input_file = work / "Sample.hs"
        input_file.write_text("module Sample where\nhello = 1\n",
                              encoding="utf-8")
        with mock.patch.object(
                M, "_run_child",
                side_effect=_fake_hscolour(html="not html at all\n")):
            record, problems = M._run_wave1_e2e(
                tool="hscolour", binary=binary, input_file=input_file,
                origin="embedded-fallback", work=work / "out", path="")
        self.assertIsNone(record)
        self.assertTrue(any("HTML" in p for p in problems))


def _fake_shellcheck_run(argv: list[str], **kwargs: object) -> dict:
    args = [str(a) for a in argv]
    if "--version" in args:
        return _rec(args, stdout=SHELLCHECK_VERSION)
    fname = args[-1]
    codes = {"args.sh": [2086], "legacy.sh": [2006, 2086],
             "unused.sh": [2034], "cd.sh": [2164], "clean.sh": [],
             "syntax.sh": [1073]}[fname]
    payload = json.dumps([{"code": c} for c in codes])
    return _rec(args, exit_code=1 if codes else 0, stdout=payload)


class TestShellcheckDiscoveryPositive(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.store = Path(self.tmp.name) / "store"
        env = mock.patch.dict(os.environ,
                              {"NIX_STORE_DIR": str(self.store)})
        env.start()
        self.addCleanup(env.stop)

    def _store_shellcheck(self) -> Path:
        binary = (self.store / "abc-ShellCheck-0.11.0" / "bin"
                  / "shellcheck")
        binary.parent.mkdir(parents=True, exist_ok=True)
        binary.write_bytes(b"fake-shellcheck-0.11.0")
        return binary

    def test_store_glob_discovery(self) -> None:
        expected = self._store_shellcheck()
        with mock.patch.object(M.shutil, "which", return_value=None):
            binary, info = M._discover_shellcheck()
        self.assertEqual(binary, expected.resolve())
        self.assertEqual(info["discovery"], "nix-store")
        self.assertTrue(info["store_globs_attempted"])

    def test_path_store_resolved_discovery(self) -> None:
        # Target deliberately does NOT match the
        # ``*-ShellCheck-0.11.0/bin/shellcheck`` glob, so only the
        # PATH route (store-resolved symlink) can find it.
        real = self.store / "xyz-shellcheck-profile" / "bin" / "shellcheck"
        real.parent.mkdir(parents=True, exist_ok=True)
        real.write_bytes(b"fake-shellcheck-0.11.0")
        linkdir = Path(self.tmp.name) / "profile-bin"
        linkdir.mkdir(parents=True, exist_ok=True)
        link = linkdir / "shellcheck"
        link.symlink_to(real)
        with mock.patch.object(M.shutil, "which",
                               return_value=str(link)):
            binary, info = M._discover_shellcheck()
        self.assertIsNotNone(binary)
        assert binary is not None
        self.assertEqual(binary, real.resolve())
        self.assertEqual(info["discovery"], "path-store-resolved")
        self.assertEqual(info["path_candidate"], str(link))
        self.assertTrue(info["path_store_resolved"])

    def test_shellcheck_required_logic(self) -> None:
        self.assertFalse(M._shellcheck_required(
            M.WAVE1_VARIANTS, wave1_e2e=False, require_shellcheck=False))
        self.assertFalse(M._shellcheck_required(
            None, wave1_e2e=True, require_shellcheck=False))
        self.assertTrue(M._shellcheck_required(
            M.WAVE1_VARIANTS, wave1_e2e=True, require_shellcheck=True))
        self.assertTrue(M._shellcheck_required(
            None, wave1_e2e=False, require_shellcheck=False))
        self.assertTrue(M._shellcheck_required(
            ("stock",), wave1_e2e=False, require_shellcheck=False))

    def test_real_shellcheck_binary_runs_corpus(self) -> None:
        binary = self._store_shellcheck()
        work = Path(self.tmp.name) / "work-shellcheck"
        with mock.patch.object(M, "_run_child",
                               side_effect=_fake_shellcheck_run), \
                mock.patch.object(M, "_system_libs",
                                  return_value=([], "stub-inspector")):
            functional, problems = M._check_shellcheck(
                binary, work, path="")
        self.assertEqual(problems, [])
        self.assertEqual(functional["failed"], 0)
        self.assertEqual(functional["total"],
                         len(M.SHELLCHECK_CORPUS))
        self.assertIn("version: 0.11.0", functional["version"])


class TestShellcheckNegative(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.store = Path(self.tmp.name) / "store"
        self.store.mkdir(parents=True, exist_ok=True)
        env = mock.patch.dict(os.environ,
                              {"NIX_STORE_DIR": str(self.store)})
        env.start()
        self.addCleanup(env.stop)

    def test_absent_everywhere_returns_none(self) -> None:
        with mock.patch.object(M.shutil, "which", return_value=None):
            binary, info = M._discover_shellcheck()
        self.assertIsNone(binary)
        self.assertIsNone(info["discovery"])
        self.assertTrue(info["store_globs_attempted"])

    def test_non_store_path_candidate_refused(self) -> None:
        with mock.patch.object(M.shutil, "which",
                               return_value="/usr/bin/shellcheck"):
            binary, info = M._discover_shellcheck()
        self.assertIsNone(binary)
        self.assertEqual(info["path_candidate"], "/usr/bin/shellcheck")
        self.assertFalse(info["path_store_resolved"])


def _collect_shellcheck_entry(selected, *, wave1_e2e: bool,
                              require_shellcheck: bool):
    """Hermetic ``collect_status`` with ShellCheck absent offline."""
    scratch = Path(tempfile.mkdtemp(prefix="w260-collect-"))
    info = {"discovery": None,
            "store_globs_attempted": ["/nix/store/*-ShellCheck-0.11.0/"
                                      "bin/shellcheck"],
            "path_candidate": None, "path_store_resolved": False}
    patchers = [
        mock.patch.object(M, "_parse_pins", return_value={}),
        mock.patch.object(M, "_resolve_store_bin", return_value=None),
        mock.patch.object(M, "_resolve_store_cc", return_value=None),
        mock.patch.object(M, "_resolve_compiler",
                          side_effect=SystemExit("no store")),
        mock.patch.object(M, "_store_glob", return_value=[]),
        mock.patch.object(M, "_discover_shellcheck",
                          return_value=(None, info)),
        mock.patch.object(M.shutil, "which", return_value=None),
    ]
    for p in patchers:
        p.start()
    try:
        doc, problems = M.collect_status(
            tarball_dir=None, stock_ghc=None, oracle_ghc=None,
            scratch=scratch, selected=selected, wave1_e2e=wave1_e2e,
            require_shellcheck=require_shellcheck)
    finally:
        for p in patchers:
            p.stop()
    return doc, problems


class TestShellcheckCollectStatus(unittest.TestCase):
    def test_wave1_selection_absent_shellcheck_not_a_problem(
            self) -> None:
        doc, problems = _collect_shellcheck_entry(
            M.WAVE1_VARIANTS, wave1_e2e=True, require_shellcheck=False)
        entry = doc["tools"]["ShellCheck"]
        self.assertIsNone(entry["functional"])
        self.assertEqual(entry["source"]["status"],
                         "MISSING_OFFLINE_SOURCE")
        self.assertIn("discovery", entry["source"])
        for variant in M.WAVE1_VARIANTS:
            if variant == "temurin-jar":
                continue
            self.assertEqual(entry["variants"][variant]["status"],
                             "MISSING_OFFLINE_SOURCE")
        self.assertFalse(any("ShellCheck: no 0.11.0" in p
                             for p in problems))

    def test_wave1_e2e_alone_absent_shellcheck_not_a_problem(
            self) -> None:
        _doc, problems = _collect_shellcheck_entry(
            None, wave1_e2e=True, require_shellcheck=False)
        self.assertFalse(any("ShellCheck: no 0.11.0" in p
                             for p in problems))

    def test_explicit_require_shellcheck_fails_closed(self) -> None:
        doc, problems = _collect_shellcheck_entry(
            M.WAVE1_VARIANTS, wave1_e2e=True, require_shellcheck=True)
        self.assertTrue(any("ShellCheck: no 0.11.0" in p
                            for p in problems))
        self.assertEqual(
            doc["tools"]["ShellCheck"]["variants"]["stock"]["status"],
            "MISSING_OFFLINE_SOURCE")

    def test_non_wave1_selection_absent_shellcheck_fails(
            self) -> None:
        _doc, problems = _collect_shellcheck_entry(
            ("stock",), wave1_e2e=False, require_shellcheck=False)
        self.assertTrue(any("ShellCheck: no 0.11.0" in p
                            for p in problems))


class TestRegression(unittest.TestCase):
    def test_source_no_case_sensitive_hscolour_assert(self) -> None:
        text = (ROOT / "scripts" /
                "run_flagship_tools_real.py").read_text(
                    encoding="utf-8")
        self.assertNotIn('"HsColour" in version', text)
        self.assertNotIn("'HsColour' in version", text)
        self.assertGreaterEqual(
            text.count('"hscolour" in version.lower()'), 2)
        self.assertIn('"-html"', text)

    def test_cli_require_shellcheck_round_trip(self) -> None:
        def fake_run(argv: list[str], **kwargs: object) -> dict:
            return _rec([str(a) for a in argv],
                        stdout="The Glorious Glasgow Haskell "
                               "Compilation System, version 9.14.1")

        out = io.StringIO()
        with mock.patch.object(M, "_parse_pins", return_value={}), \
                mock.patch.object(M, "_run_child",
                                  side_effect=fake_run), \
                mock.patch.object(M, "_resolve_compiler",
                                  side_effect=SystemExit("no store")), \
                mock.patch.object(M, "_resolve_tarball_dir",
                                  return_value=None), \
                mock.patch.object(M, "_resolve_store_bin",
                                  return_value=None), \
                mock.patch.object(M, "_resolve_store_cc",
                                  return_value=None), \
                redirect_stdout(out), redirect_stderr(io.StringIO()):
            code = M.main(["--dry-run", "--wave1-e2e",
                           "--require-shellcheck",
                           "--variant", "wave1"])
        self.assertEqual(code, 0)
        plan = json.loads(out.getvalue())
        self.assertTrue(plan["wave1_e2e"])
        self.assertTrue(plan["shellcheck_required"])


if __name__ == "__main__":
    unittest.main()
