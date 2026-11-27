# SPDX-License-Identifier: Apache-2.0
"""Flagship ShellCheck-kernel triad: ``+`` / ``-`` / regression.

Lane 30 wires the ``ShellCheck`` leg into ``run_flagship_apps_matrix.py``
as a tenth live differential kernel probe (``shellcheck-lint``, owner
``ShellCheck``), following the slice 3 (``255a23687``) ``INV-TEST-004``
same-source ``.hs`` differential pattern: a real shell lexer/AST/linter
kernel implementing ``SC2086`` (unquoted expansion), ``SC2006``
(legacy backticks), ``SC2034`` (unused variable) and ``SC2164``
(unchecked ``cd``) with deterministic compact-JSON diagnostic emission.

``+`` legs verify the live matrix: ``--check`` exits 0, all ten probes
pass byte-identical with SHA-256 source provenance pinned to the
standalone ``tests/flagship/ShellCheckProbe.hs`` file, the pinned
``shellcheck-lint`` stdout (ok line plus full JSON document) matches
byte-for-byte, and the Python reference oracle agrees differentially
(identical diagnostic tuples and identical JSON bytes).

``-`` legs verify fail-closed behavior: unterminated single quotes,
double quotes, backticks, ``$(...)`` and ``${...}`` (plus empty/invalid
``${}``) each yield deterministic ``SC1073`` error diagnostics instead
of a silent pass or a crash; tampered probe sources, mutated stdout
and empty-vs-expected comparisons are all refused deterministically.

Regression legs pin the CLI/schema contract for tool 1.3 (document
keys, probe/app identities and owners, deterministic report bytes) and
record the JVM-backend differential status honestly: the
``jvm-unknown-java25-ghc`` leg runs only when that toolchain is
installed, otherwise the skip names the native-oracle-only evidence.
"""
from __future__ import annotations

import copy
import hashlib
import json
import shutil
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_flagship_apps_matrix as M


#: Module-level cache: one live matrix run per test-session process.
_DOC_CACHE: dict | None = None


def _fresh_status() -> dict:
    global _DOC_CACHE
    if _DOC_CACHE is None:
        doc, problems = M.collect_status()
        if problems:
            raise AssertionError(f"live matrix problems: {problems}")
        if M.validate_status(doc):
            raise AssertionError(
                f"live status invalid: {M.validate_status(doc)}")
        _DOC_CACHE = doc
    return copy.deepcopy(_DOC_CACHE)


def _rec_by_probe(doc: dict) -> dict[str, dict]:
    return {r["probe"]: r for r in doc["probes"]}


#: Pinned (file, line, column, code) identity of the seeded diagnostics.
EXPECTED_TUPLES = (
    ("args.sh", 3, 6, "SC2086"),
    ("cd.sh", 4, 1, "SC2164"),
    ("legacy.sh", 3, 5, "SC2006"),
    ("legacy.sh", 3, 11, "SC2086"),
    ("syntax.sh", 2, 6, "SC1073"),
    ("syntax.sh", 3, 6, "SC1073"),
    ("syntax.sh", 4, 6, "SC1073"),
    ("syntax.sh", 5, 6, "SC1073"),
    ("unused.sh", 3, 1, "SC2034"),
    ("unused.sh", 4, 1, "SC2034"),
)

EXPECTED_OK_LINE = (b"shellcheck-lint ok scripts=6 diagnostics=10 "
                    b"sc2086=2 sc2006=1 sc2034=2 sc2164=1 syntax=4")


class TestShellCheckPositive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.doc = _fresh_status()

    def test_check_exit_zero_and_writes_json(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            target = Path(tmp) / "status.json"
            self.assertEqual(M.main(["--check", "--json", str(target)]), 0)
            doc = json.loads(target.read_text(encoding="utf-8"))
            self.assertEqual(M.validate_status(doc), [])

    def test_ten_probes_pass_byte_identical(self) -> None:
        self.assertEqual(self.doc["totals"]["probes_total"], 10)
        self.assertEqual(self.doc["totals"]["probes_pass"], 10)
        rec = _rec_by_probe(self.doc)["shellcheck-lint"]
        self.assertEqual(rec["verdict"], "pass")
        self.assertEqual(rec["compile_rc"], 0)
        self.assertEqual(rec["run_rc"], 0)
        self.assertTrue(rec["stdout"])
        self.assertEqual(self.doc["totals"]["apps_probed_pass"], 6)
        self.assertEqual(self.doc["totals"]["apps_driver_evidence"], 3)

    def test_shellcheck_stdout_pinned_seeded_canary(self) -> None:
        pinned = {pid: exp for pid, _o, _s, exp in M.PROBES}
        raw = pinned["shellcheck-lint"]
        first, sep, second = raw.partition(b"\n")
        self.assertTrue(sep)
        self.assertEqual(first, EXPECTED_OK_LINE)
        self.assertTrue(second.endswith(b"\n"))
        body = json.loads(second.decode("utf-8"))
        self.assertEqual(len(body), 10)
        self.assertEqual(
            sorted((d["file"], d["line"], d["col"], d["code"]) for d in body),
            sorted(EXPECTED_TUPLES))
        codes = sorted(d["code"] for d in body)
        self.assertEqual(codes, sorted(["SC2086"] * 2 + ["SC2006"]
                                       + ["SC2034"] * 2 + ["SC2164"]
                                       + ["SC1073"] * 4))

    def test_shellcheck_promoted_to_live_probe(self) -> None:
        by_name = {a["name"]: a for a in self.doc["apps"]}
        shellcheck = by_name["ShellCheck"]
        self.assertEqual(shellcheck["kind"], "live-probe")
        self.assertEqual(shellcheck["status"], "probed-pass")
        self.assertEqual(shellcheck["probes"], ["shellcheck-lint"])
        self.assertTrue(shellcheck["blocker"])

    def test_probe_source_provenance_mirrors_standalone_file(self) -> None:
        body = (ROOT / "tests" / "flagship" / "ShellCheckProbe.hs").read_text(
            encoding="utf-8")
        self.assertEqual(M.PROBE_SHELLCHECK_LINT, body)
        digest = hashlib.sha256(body.encode("utf-8")).hexdigest()
        rec = _rec_by_probe(self.doc)["shellcheck-lint"]
        self.assertRegex(rec.get("source_sha256", ""), r"^[0-9a-f]{64}$")
        self.assertEqual(rec["source_sha256"], digest)

    def test_python_reference_differential_parity(self) -> None:
        diags = M.shellcheck_lint_all()
        self.assertEqual(
            sorted((d["file"], d["line"], d["col"], d["code"])
                   for d in diags),
            sorted(EXPECTED_TUPLES))
        by_probe = _rec_by_probe(self.doc)
        stdout = by_probe["shellcheck-lint"]["stdout"]
        first, sep, second = stdout.partition("\n")
        self.assertTrue(sep)
        self.assertEqual(first.encode("utf-8"), EXPECTED_OK_LINE)
        self.assertEqual(M.shellcheck_json(diags), second.strip())
        reparsed = json.loads(second)
        self.assertEqual(reparsed, diags)

    def test_jvm_backend_parity_when_available(self) -> None:
        jvm = shutil.which("jvm-unknown-java25-ghc")
        if jvm is None:
            self.skipTest("jvm-unknown-java25-ghc not installed; "
                           "native-oracle parity only (see oracle record)")
        pinned = {pid: exp for pid, _o, _s, exp in M.PROBES}
        with tempfile.TemporaryDirectory() as tmp:
            rec = M.run_probe(Path(jvm), "shellcheck-lint",
                              M.PROBE_SHELLCHECK_LINT,
                              pinned["shellcheck-lint"], Path(tmp))
            self.assertTrue(
                M.compare_stdout(pinned["shellcheck-lint"],
                                 rec["stdout"].encode("utf-8")), rec)


class TestShellCheckNegative(unittest.TestCase):
    def test_unterminated_double_quote_refused(self) -> None:
        diags = M.shellcheck_lint_script("bad.sh", "echo \"oops\n")
        self.assertTrue(diags)
        self.assertTrue(all(d["code"] == "SC1073" for d in diags))
        self.assertTrue(all(d["level"] == "error" for d in diags))
        self.assertEqual([(d["line"], d["col"]) for d in diags], [(1, 6)])

    def test_unterminated_single_quote_refused(self) -> None:
        diags = M.shellcheck_lint_script("bad.sh", "echo 'oops\n")
        self.assertEqual(len(diags), 1)
        self.assertEqual(diags[0]["code"], "SC1073")
        self.assertEqual((diags[0]["line"], diags[0]["col"]), (1, 6))

    def test_unterminated_backtick_refused(self) -> None:
        diags = M.shellcheck_lint_script("bad.sh", "echo `oops\n")
        self.assertEqual(len(diags), 1)
        self.assertEqual(diags[0]["code"], "SC1073")

    def test_unterminated_cmdsubst_refused(self) -> None:
        diags = M.shellcheck_lint_script("bad.sh", "echo $(oops\n")
        self.assertEqual(len(diags), 1)
        self.assertEqual(diags[0]["code"], "SC1073")

    def test_unterminated_brace_refused(self) -> None:
        diags = M.shellcheck_lint_script("bad.sh", "echo ${oops\n")
        self.assertEqual(len(diags), 1)
        self.assertEqual(diags[0]["code"], "SC1073")

    def test_empty_and_invalid_brace_refused(self) -> None:
        for bad in ("echo ${}\n", "echo ${-x}\n", "echo ${}\n"):
            diags = M.shellcheck_lint_script("bad.sh", bad)
            self.assertEqual(len(diags), 1, bad)
            self.assertEqual(diags[0]["code"], "SC1073", bad)

    def test_syntax_error_drops_rest_of_line(self) -> None:
        # The unterminated quote fails closed with exactly one error;
        # no phantom SC2086/SC2034 leaks out of the dropped line.
        diags = M.shellcheck_lint_script(
            "bad.sh", "echo \"oops $leak\nunused2=\"x\"\n")
        self.assertEqual(len(diags), 2)
        self.assertEqual(diags[0]["code"], "SC1073")
        self.assertEqual(diags[1]["code"], "SC2034")

    def test_clean_script_has_no_diagnostics(self) -> None:
        fname, content = M.SHELLCHECK_SCRIPTS[2]
        self.assertEqual(fname, "clean.sh")
        self.assertEqual(M.shellcheck_lint_script(fname, content), [])

    def test_unquoted_expansion_flagged(self) -> None:
        diags = M.shellcheck_lint_script("t.sh", "echo $v\n")
        self.assertEqual(
            [(d["code"], d["line"], d["col"]) for d in diags],
            [("SC2086", 1, 6)])

    def test_tampered_source_sha_refused_by_validator(self) -> None:
        doc = _fresh_status()
        tampered = copy.deepcopy(doc)
        for rec in tampered["probes"]:
            if rec["probe"] == "shellcheck-lint":
                rec["source_sha256"] = "0" * 64
        problems = M.validate_status(tampered)
        self.assertTrue(any("source_sha256 mismatch" in p for p in problems),
                        f"unexpectedly clean: {problems}")

    def test_mutated_stdout_rejected(self) -> None:
        pinned = {pid: exp for pid, _o, _s, exp in M.PROBES}
        good = pinned["shellcheck-lint"]
        self.assertFalse(M.compare_stdout(good, good + b" "))
        self.assertFalse(M.compare_stdout(good, b""))
        self.assertFalse(M.compare_stdout(good, EXPECTED_OK_LINE + b"\n[]\n"))


class TestShellCheckRegression(unittest.TestCase):
    def test_schema_keys_and_tool_version(self) -> None:
        doc = _fresh_status()
        for key in ("schema", "tool", "tool_version", "compat", "oracle",
                    "apps", "probes", "ffm_boundary", "totals"):
            self.assertIn(key, doc)
        self.assertEqual(doc["schema"], 1)
        self.assertEqual(doc["tool"], "run_flagship_apps_matrix.py")
        self.assertEqual(doc["tool_version"], "1.3")

    def test_ten_probe_identities_and_owners_pinned(self) -> None:
        self.assertEqual(tuple(pid for pid, _o, _s, _e in M.PROBES),
                         M.EXPECTED_PROBE_IDS)
        self.assertEqual(M.EXPECTED_PROBE_IDS,
                         ("cabal-solver", "pandoc-render",
                          "simplex-stm-queue", "simplex-smp-frame",
                          "simplex-ratchet",
                          "cardano-cbor-frame", "cardano-whnf",
                          "cardano-ledger", "ghcup-plan", "shellcheck-lint"))
        owners = {pid: owner for pid, owner, _s, _e in M.PROBES}
        self.assertEqual(owners["shellcheck-lint"], "ShellCheck")

    def test_nine_app_identities_stable(self) -> None:
        self.assertEqual(tuple(a["name"] for a in M.APPS),
                         M.EXPECTED_APP_NAMES)
        self.assertEqual(M.EXPECTED_APP_NAMES,
                         ("cabal-install", "ghcup", "pandoc", "simplex-chat",
                          "cardano-node", "alex", "happy", "hscolour",
                          "ShellCheck"))

    def test_stale_tool_version_refused(self) -> None:
        doc = _fresh_status()
        tampered = copy.deepcopy(doc)
        tampered["tool_version"] = "1.2"
        problems = M.validate_status(tampered)
        self.assertTrue(any("tool_version" in p for p in problems),
                        f"unexpectedly clean: {problems}")

    def test_report_deterministic(self) -> None:
        doc = _fresh_status()
        first = M.render_report(doc)
        second = M.render_report(_fresh_status())
        digest = M.status_digest(doc)
        self.assertIn(digest, first)
        self.assertRegex(digest, r"^[0-9a-f]{64}$")
        self.assertIn("Totals:", first)
        lines1 = [ln for ln in first.splitlines() if "digest" not in ln]
        lines2 = [ln for ln in second.splitlines() if "digest" not in ln]
        self.assertEqual(lines1, lines2)


if __name__ == "__main__":
    unittest.main()
