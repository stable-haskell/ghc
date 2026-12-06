# SPDX-License-Identifier: Apache-2.0
"""PERFORMANCE SLICE triad (`perf/scripts-runners-infra-b3`).

O(N) single-pass optimization of the runners/infra Python tooling under
``scripts/`` with byte-identical CLI/JSON/HTML/Markdown outputs, zero
relaxed checks, and zero new flags:

- ``scripts/agent_env.py`` (precompiled deny regexes + compile-once cache;
  per-call compiled list, hoisted ``upper()``),
- ``scripts/job_rca.py`` (single-pass signature/head scan; ordered-set
  ``*Check``/``*Test`` dedup),
- ``scripts/job_log_store.py`` (single ``splitlines`` feeding count + tail),
- ``scripts/lint_ghc_quality.py`` (hoisted ``ghc-options`` regex + partial
  frozenset; single-pass per-leg triad alternations; single-pass triad
  summary fold; component-boundary ``oracle`` match; char-class frozensets),
- ``scripts/measure_jar_startup.py`` (hoisted size multipliers),
- ``scripts/muse_session_log.py`` (id-keyed pending queue; single telemetry
  fold),
- ``scripts/next_goal.py`` (active-goal dict index),
- ``scripts/nix_tree_attribution.py`` (base32 frozensets; prefix branch),
- ``scripts/perf_nofib_scaling.py`` (allocation-free iterable geomean),
- ``scripts/profile_wheel_first_force.py`` (single trace partition),
- ``scripts/prune_executable_metadata.py`` (fused name/dup scan; precompiled
  hex regex),
- ``scripts/refresh_boot_archive.py`` (inventory dedup set; single staging
  partition; staging dedup set),
- ``scripts/remote_queue.py`` (membership frozensets; single prune/dispatch
  partitions),
- ``scripts/supervise_nix_realization.py`` (envelope membership set),
- ``scripts/tmux_roles.py`` (single role/title resolve sweep),
- parity-covered without behavior change: ``scripts/compiler_variants.py``,
  ``scripts/doctor.py``, ``scripts/mint_native_receipt_publish.py``,
  ``scripts/nix_realization_evaluate.py``, ``scripts/remote_ssh.py``,
  ``scripts/resources.py``, ``scripts/review_status.py``,
  ``scripts/verify_native_ghc_provenance.py``.

regression: exact historical diagnostics and refusal strings pinned --
masked-failure summaries, triad gate text, prune/envelope/dispatch
refusals, tmux precedence, geomean values, and golden JSON payloads.

positive (+): valid inputs across every touched module, including
boundary inputs (empty logs, single-entry queues, comment-only
inventories, duplicate-stem refusal ordering, FIFO tool pairing) and
real-corpus shapes (session.jsonl, cabal stanzas, link manifests).

negative (-): malformed inputs fail closed deterministically -- bad job
ids, corrupt archives, unsafe zip names, non-canonical JSON, malformed
stems, unknown panes/roles, invalid priorities/hosts, envelope
violations -- with the historical messages.

parity: golden byte-identical outputs (sanitizer dicts, RCA dicts,
triage text, snapshots, rendered reports, canonical JSON).

scaling: O(N) proofs are deterministic operation counts, never wall
clock -- single input iterations, one regex search per triad leg, and a
compile-once deny cache.
"""
from __future__ import annotations

import json
import py_compile
import re
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import agent_env
import compiler_variants as cv
import job_log_store as jls
import job_rca
import lint_ghc_quality as lint
import measure_jar_startup as mjs
import muse_session_log as msl
import nix_tree_attribution as nta
import perf_nofib_scaling as pns
import profile_wheel_first_force as pwff
import prune_executable_metadata as prune
import refresh_boot_archive as rba
import remote_queue as rq
import remote_ssh
import review_status
import supervise_nix_realization as snr
import tmux_roles
import verify_native_ghc_provenance as vngp

OWNED_SOURCES = [
    SCRIPTS / "agent_env.py",
    SCRIPTS / "compiler_variants.py",
    SCRIPTS / "doctor.py",
    SCRIPTS / "job_log_store.py",
    SCRIPTS / "job_rca.py",
    SCRIPTS / "lint_ghc_quality.py",
    SCRIPTS / "measure_jar_startup.py",
    SCRIPTS / "mint_native_receipt_publish.py",
    SCRIPTS / "muse_session_log.py",
    SCRIPTS / "next_goal.py",
    SCRIPTS / "nix_realization_evaluate.py",
    SCRIPTS / "nix_tree_attribution.py",
    SCRIPTS / "perf_nofib_scaling.py",
    SCRIPTS / "profile_wheel_first_force.py",
    SCRIPTS / "prune_executable_metadata.py",
    SCRIPTS / "refresh_boot_archive.py",
    SCRIPTS / "remote_queue.py",
    SCRIPTS / "remote_ssh.py",
    SCRIPTS / "resources.py",
    SCRIPTS / "review_status.py",
    SCRIPTS / "supervise_nix_realization.py",
    SCRIPTS / "tmux_roles.py",
    SCRIPTS / "verify_native_ghc_provenance.py",
]

SELF_TEST = Path(__file__).resolve()


def _git(*args: str) -> str:
    proc = subprocess.run(
        ["git", *args],
        cwd=str(ROOT),
        capture_output=True,
        text=True,
        timeout=60,
    )
    if proc.returncode != 0:
        raise unittest.SkipTest(f"git unavailable: {proc.stderr.strip()[:200]}")
    return proc.stdout


def _cli_flags(source: Path) -> set[str]:
    one_line = re.sub(r"\s+", " ", source.read_text(encoding="utf-8"))
    return set(
        re.findall(r'add_argument\(\s*["\'](--[A-Za-z0-9_-]+)["\']', one_line)
    )


def _subcommands(source: Path) -> set[str]:
    one_line = re.sub(r"\s+", " ", source.read_text(encoding="utf-8"))
    return set(re.findall(r'add_parser\(\s*["\']([A-Za-z0-9_-]+)["\']', one_line))


FROZEN_FLAGS: dict[str, set[str]] = {
    "remote_queue.py": {
        "--cmd", "--dry-run", "--host", "--id", "--json", "--label",
        "--priority", "--quiet-on-success", "--rc", "--remote-log",
        "--remotes-json", "--state-file", "--timeout-s",
    },
    "lint_ghc_quality.py": {
        "--baseline", "--check", "--check-fix-triad", "--json", "--repo",
        "--report", "--require-triad", "--since", "--staged",
        "--strict-paths",
    },
    "refresh_boot_archive.py": {
        "--frontend", "--frontend-cotune", "--frontend-flags", "--ghc",
        "--ghc-root", "--o2-unfoldings", "--reexport-docs", "--root",
        "--stage-list", "--stage-module", "--stage-th-support",
    },
    "measure_jar_startup.py": {
        "--cpu-cap", "--driver-lifecycle-timings", "--heap-cap", "--jar",
        "--java", "--output", "--rss-cap-mib", "--runs", "--timeout",
    },
    "profile_wheel_first_force.py": {
        "--build-timeout", "--jar", "--java", "--json-out", "--limit",
        "--opt", "--out-dir", "--run-timeout", "--seed", "--skip-native",
    },
    "prune_executable_metadata.py": {
        "--out", "--program", "--validated-sha256",
    },
    "supervise_nix_realization.py": {
        "--cores", "--drv", "--dry-run", "--evidence-dir", "--expected-out",
        "--gate", "--max-jobs", "--no-output-cap", "--out-link",
        "--poll-interval", "--wall-cap",
    },
    "mint_native_receipt_publish.py": {
        "--java", "--log", "--mint", "--prefix", "--sha256sum",
        "--supervisor",
    },
    "next_goal.py": {"--list"},
}

FROZEN_FLAGLESS = {
    "remote_ssh.py",
    "tmux_roles.py",
    "verify_native_ghc_provenance.py",
    "review_status.py",
    "muse_session_log.py",
    "job_log_store.py",
    "job_rca.py",
    "agent_env.py",
    "compiler_variants.py",
    "doctor.py",
    "nix_realization_evaluate.py",
    "nix_tree_attribution.py",
    "perf_nofib_scaling.py",
    "resources.py",
}

FROZEN_SUBCOMMANDS: dict[str, set[str]] = {
    "remote_queue.py": {
        "enqueue", "cancel", "list", "status", "dispatch-once",
        "complete", "_supervise",
    },
    "tmux_roles.py": {"list", "tag", "tag-self", "resolve"},
}


class SliceHygiene(unittest.TestCase):
    def test_all_owned_sources_compile(self) -> None:
        for src in OWNED_SOURCES:
            with self.subTest(source=src.name):
                self.assertTrue(src.is_file(), f"missing owned source {src}")
                py_compile.compile(str(src), doraise=True)

    def test_zero_new_flags_cli_inventory_frozen(self) -> None:
        for name, frozen in FROZEN_FLAGS.items():
            with self.subTest(source=name):
                self.assertEqual(_cli_flags(SCRIPTS / name), frozen)
        for name in FROZEN_FLAGLESS:
            with self.subTest(source=name):
                self.assertEqual(_cli_flags(SCRIPTS / name), set())
        for name, frozen in FROZEN_SUBCOMMANDS.items():
            with self.subTest(source=name):
                self.assertEqual(_subcommands(SCRIPTS / name), frozen)

    def test_owned_files_scope_guard(self) -> None:
        """Only owned scripts (and this triad file) may differ from HEAD.

        Uses the sparse-worktree-safe status form (tracked files only,
        scoped to the four top-level trees).
        """
        status = _git(
            "status", "--porcelain", "--untracked-files=no", "--",
            "jvm", "native-hs", "scripts", "tests",
        )
        allowed = {f"scripts/{src.name}" for src in OWNED_SOURCES}
        allowed.add("tests/bench/test_perf_scripts_runners_infra_b3_triad.py")
        stray = []
        for line in status.splitlines():
            parts = line.split()
            if len(parts) < 2:
                continue
            name = parts[-1].strip().strip('"')
            if name not in allowed:
                stray.append(line)
        self.assertEqual(
            stray, [],
            f"out-of-owned-lane tracked changes: {stray!r}; "
            "this slice must not touch files outside its owned list",
        )


class Regression(unittest.TestCase):
    """Exact historical diagnostics and refusal strings, unchanged."""

    def test_agent_env_matches_deny_exact(self) -> None:
        self.assertTrue(agent_env.matches_deny("MY_API_KEY", agent_env.DEFAULT_DENY_PATTERNS))
        self.assertTrue(agent_env.matches_deny("github_token", agent_env.DEFAULT_DENY_PATTERNS))
        self.assertTrue(agent_env.matches_deny("AWS_SECRET_X", agent_env.DEFAULT_DENY_PATTERNS))
        self.assertFalse(agent_env.matches_deny("PATH", agent_env.DEFAULT_DENY_PATTERNS))
        self.assertFalse(agent_env.matches_deny("NIX_LDFLAGS", agent_env.DEFAULT_DENY_PATTERNS))
        # R02 subtlety: NIX_CONFIG is a value-carrier, stripped via
        # deliberately_excluded, not via the name patterns.
        self.assertFalse(agent_env.matches_deny("NIX_CONFIG", agent_env.DEFAULT_DENY_PATTERNS))
        self.assertTrue(agent_env.deliberately_excluded("NIX_CONFIG"))
        self.assertTrue(agent_env.matches_deny("CUSTOM_TOKEN", ("CUSTOM_TOKEN",)))
        self.assertFalse(agent_env.matches_deny("CUSTOM_OK", ("CUSTOM_TOKEN",)))

    def test_agent_env_sanitize_env_golden(self) -> None:
        env = {
            "PATH": "/usr/bin:/bin",
            "HOME": "/root",
            "MY_SECRET": "s3cr3t",
            "GITHUB_TOKEN": "t",
            "NIX_LDFLAGS": "-liconv",
            "NIX_CONFIG": "access-tokens = x",
            "NIX_CC_WRAPPER_TARGET_HOST_arm64_apple_darwin": "1",
            "LC_ALL": "C",
            "UNRELATED_FOO": "bar",
        }
        self.assertEqual(
            agent_env.sanitize_env(dict(env)),
            {
                "PATH": "/usr/bin:/bin",
                "HOME": "/root",
                "NIX_LDFLAGS": "-liconv",
                "NIX_CC_WRAPPER_TARGET_HOST_arm64_apple_darwin": "1",
                "LC_ALL": "C",
            },
        )
        # extra_deny is honored on top of the defaults.
        out = agent_env.sanitize_env(dict(env), extra_deny=["HOME"])
        self.assertNotIn("HOME", out)
        self.assertIn("PATH", out)

    def test_job_rca_clean_and_timeout_golden(self) -> None:
        clean = job_rca.analyze_log_text("job-0001", 0, "hello\nworld\n")
        self.assertEqual(clean["severity"], "ok")
        self.assertEqual(clean["category"], "clean")
        self.assertEqual(clean["summary"], "clean run: rc=0 with no failure signatures")
        timeout = job_rca.analyze_log_text("job-0002", 124, "\n  first line  \n")
        self.assertEqual(timeout["category"], "timeout")
        self.assertEqual(timeout["severity"], "error")
        self.assertEqual(timeout["summary"], "timeout: rc=124 :: first line")
        self.assertEqual(timeout["signatures"], ["first line"])
        oom = job_rca.analyze_log_text("job-0003", 1, "x\nOutOfMemoryError: heap\n")
        self.assertEqual(oom["category"], "oom-resource")

    def test_job_rca_masked_failure_golden(self) -> None:
        log = "ok line\nFAIL_OR_MISSING in FooCheck\nnoise\nFAIL_OR_MISSING in BarTest\n"
        masked = job_rca.analyze_log_text("job-0004", 0, log)
        self.assertEqual(masked["severity"], "warn")
        self.assertTrue(masked["masked_failure"])
        self.assertEqual(masked["category"], "masked-test-failure")
        self.assertEqual(masked["fail_count"], 2)
        self.assertEqual(
            masked["summary"],
            "2 masked failures found in log despite rc=0 (e.g., FooCheck, BarTest)",
        )
        self.assertEqual(masked["signatures"], [
            "FAIL_OR_MISSING in FooCheck", "FAIL_OR_MISSING in BarTest"])
        # Order-preserving dedup with the historical limit of 3.
        self.assertEqual(
            job_rca._example_checks(["A in ZCheck", "B in ZCheck C in ATest D in BTest E in CTest"]),
            ["ZCheck", "ATest", "BTest"],
        )

    def test_job_log_store_ids_and_tail(self) -> None:
        self.assertTrue(jls._valid_job_id("job-0001"))
        self.assertTrue(jls._valid_job_id("a" * 80))
        self.assertFalse(jls._valid_job_id("../evil"))
        self.assertFalse(jls._valid_job_id(""))
        self.assertFalse(jls._valid_job_id("a" * 81))
        self.assertEqual(jls.cache_format(None), "none")
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            (base / "job-0007.log").write_text("l1\nl2\nl3\n", encoding="utf-8")
            text, path, total, truncated = jls.read_cached_log(
                "job-0007", tail_lines=2, log_dir=base)
            self.assertEqual(text, "l2\nl3\n")
            self.assertEqual(total, 3)
            self.assertTrue(truncated)
            text, _, total, truncated = jls.read_cached_log(
                "job-0007", tail_lines=None, log_dir=base)
            self.assertEqual(text, "l1\nl2\nl3\n")
            self.assertEqual((total, truncated), (3, False))
            self.assertEqual(
                jls.read_cached_log("no-such", log_dir=base), (None, None, 0, False))
            self.assertEqual(
                jls.read_cached_log("../evil", log_dir=base), (None, None, 0, False))
            # Round trip through the real writer (zstd or gzip fallback).
            dest = jls.save_full_log("job-0007", b"hello log\n", base)
            text, _, total, truncated = jls.read_cached_log("job-0007", log_dir=base)
            self.assertEqual((text, total, truncated), ("hello log\n", 1, False))
            self.assertTrue(str(dest).endswith((".log.zst", ".log.gz")))

    def test_lint_pragma_allows_exact(self) -> None:
        self.assertFalse(lint.pragma_allows("x = head xs", "head"))
        self.assertTrue(lint.pragma_allows(
            "x = head xs -- lint:allow-partial(head)", "head"))
        self.assertFalse(lint.pragma_allows(
            "x = head xs -- lint:allow-partial(tail)", "head"))
        self.assertTrue(lint.pragma_allows(
            "x = head xs -- lint:allow-partial", "head"))
        self.assertTrue(lint.pragma_allows(
            "x = f xs -- lint:allow-partial(frobnicate)", "head"))
        self.assertTrue(lint.pragma_allows("x = xs !! 0 -- lint:allow-partial", "!!"))

    def test_lint_triad_legs_golden(self) -> None:
        text = ("regression repro for P12-34 bug (INV-QUAL-007): "
                "positive valid boundary corpus (+) "
                "negative reject refusal corrupt invalid adversarial malformed race (-)")
        self.assertEqual(
            lint.check_triad_legs(text),
            {"regression": True, "positive": True, "negative": True},
        )
        self.assertEqual(
            lint.check_triad_legs("nothing here"),
            {"regression": False, "positive": False, "negative": False},
        )
        # The "invalid" negative marker must never count as positive.
        self.assertEqual(
            lint.check_triad_legs("invalid corrupt input rejected"),
            {"regression": False, "positive": False, "negative": True},
        )

    def test_lint_cabal_option_blocks(self) -> None:
        text = "library\n  ghc-options:-Wall -Werror\n    -Wcompat\nother: x\n"
        self.assertEqual(
            lint._cabal_option_blocks(text),
            [(2, "-Wall -Werror -Wcompat")],
        )
        with tempfile.TemporaryDirectory() as tmp:
            bare = Path(tmp) / "bare.cabal"
            bare.write_text("cabal-version: 3\n", encoding="utf-8")
            self.assertEqual(
                lint.scan_cabal_flags(bare, "bare.cabal"),
                [{
                    "path": "bare.cabal",
                    "line": 1,
                    "rule": "flags",
                    "name": "no-ghc-options",
                    "message": "no ghc-options stanza found",
                }],
            )
            missing = Path(tmp) / "missing.cabal"
            missing.write_text(
                "library\n  ghc-options: -Werror\n", encoding="utf-8")
            names = [f["name"] for f in lint.scan_cabal_flags(missing, "m.cabal")]
            self.assertIn("-Wall", names)
            self.assertNotIn("-Werror", names)
        # Missing file reads as no findings (fail-open for absent input).
        self.assertEqual(lint.scan_cabal_flags(Path("x.cabal"), "x.cabal"), [])

    def test_lint_vendored_oracle_boundaries(self) -> None:
        for yes in ("oracle/x.json", "a/oracle/b", "/abs/oracle/z",
                    "oracle", "a/oracle", "x/oracle/"):
            with self.subTest(path=yes):
                self.assertTrue(lint._is_vendored_oracle(yes))
        for no in ("docs/oracle-notes/y", "src/foo.py", "x/oracle2/y",
                   "myoracle/x", "", "src/oracleish.py"):
            with self.subTest(path=no):
                self.assertFalse(lint._is_vendored_oracle(no))

    def test_lint_render_triad_text_golden(self) -> None:
        results = [
            {"sha": "aaa", "commit": "aaa", "subject": "docs: tweak",
             "is_fix": False, "required": False, "test_files": [],
             "legs": {"regression": False, "positive": False, "negative": False},
             "missing": [], "passed": True},
            {"sha": "bbb", "commit": "bbb", "subject": "fix: x",
             "is_fix": True, "required": True, "test_files": ["tests/t.py"],
             "legs": {"regression": True, "positive": True, "negative": True},
             "missing": [], "passed": True},
            {"sha": "ccc", "commit": "ccc", "subject": "fix: y",
             "is_fix": True, "required": True, "test_files": [],
             "legs": {"regression": True, "positive": False, "negative": False},
             "missing": ["positive", "negative"], "passed": False},
        ]
        self.assertEqual(
            lint.render_triad_text(results),
            "fix-triad SKIP aaa docs: tweak (not a defect-fix commit)\n"
            "fix-triad PASS bbb fix: x (regression+positive+negative triad complete)\n"
            "fix-triad FAIL ccc fix: y missing leg(s): positive, negative\n"
            "fix-triad: 2 defect-fix commit(s) checked, 1 passed, 1 failed",
        )
        payload = lint.triad_payload(results)
        self.assertEqual(
            (payload["mode"], payload["ok"], len(payload["failures"])),
            ("fix-triad", False, 1),
        )

    def test_lint_added_test_text_golden(self) -> None:
        diff = ("diff --git a/tests/t.py b/tests/t.py\n"
                "+++ b/tests/t.py\n"
                "+regression repro for the defect\n"
                "+positive boundary case\n"
                " context stays out\n"
                "+++ b/docs/note.md\n"
                "+negative refusal case\n")
        chunks, files = lint._added_test_text(diff)
        self.assertEqual(files, ["tests/t.py"])
        self.assertIn("regression repro", chunks)
        self.assertIn("positive boundary", chunks)
        self.assertNotIn("negative refusal", chunks)
        self.assertNotIn("context stays out", chunks)

    def test_measure_cap_bytes_golden(self) -> None:
        self.assertEqual(mjs.cap_bytes("1g"), 1024**3)
        self.assertEqual(mjs.cap_bytes("512m"), 512 * 1024**2)
        self.assertEqual(mjs.cap_bytes("2k"), 2048)
        self.assertEqual(mjs.cap_bytes("3t"), 3 * 1024**4)
        self.assertEqual(mjs.cap_bytes("42"), 42)
        self.assertEqual(mjs.cap_bytes(" 1G "), 1024**3)
        self.assertEqual(mjs.effective_cpu_limits(60, (100, 200)), (60, 60))

    def _session_log_lines(self) -> list[str]:
        def rec(payload: dict, recorded_at: int = 1700000000000000) -> str:
            return json.dumps({"payload_type": "runtime.session",
                               "recorded_at": recorded_at,
                               "payload": payload})
        call_a = {"call_id": "c1", "name": "bash",
                  "args": json.dumps({"command": "ls", "description": "list"})}
        call_b = {"call_id": "c2", "name": "read",
                  "args": {"path": "src/Main.hs"}}
        res_b = {"tool_call_id": "c2", "text": "ok"}
        res_orphan = {"tool_call_id": "zzz", "text": "late"}
        lines = [
            rec({"kind": "run", "event": {"kind": "started", "prompt": "do it"}}),
            rec({"kind": "x",
                 "event": {"kind": "assistant_tool_calls_committed",
                           "tool_calls": [call_a, call_b]}}),
            rec({"kind": "x",
                 "event": {"kind": "tool_result_batch_committed",
                           "results": [res_b, res_orphan]}}),
            rec({"kind": "x",
                 "event": {"kind": "model_completed", "model": "m",
                           "usage": {"input_tokens": 10, "output_tokens": 20}}}),
        ]
        return lines

    def test_muse_session_log_pairing_golden(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            log = Path(tmp) / "session.jsonl"
            log.write_text("\n".join(self._session_log_lines()) + "\n",
                           encoding="utf-8")
            pretty = msl.prettify_muse_session_jsonl(log)
        self.assertTrue(pretty["ok"])
        pairs = [e for e in pretty["events"] if e.get("k") == "tool_pair"]
        self.assertEqual(len(pairs), 2)
        # c2 answered in order; the orphan result falls back to FIFO (c1).
        by_tool = {e["tool"]: e for e in pairs}
        self.assertEqual(by_tool["read"]["out"], "ok")
        self.assertEqual(by_tool["read"]["exit"], 0)
        self.assertEqual(by_tool["bash"]["out"], "late")
        self.assertEqual(pretty["tool_calls"], 2)
        self.assertEqual(pretty["turns"], 1)
        self.assertEqual(pretty["model"], "m")
        self.assertEqual(
            (pretty["input_tokens"], pretty["output_tokens"]), (10, 20))
        tele = pretty["events"][-1]
        self.assertEqual(tele["k"], "telemetry")
        kv = dict(tele["kv"])
        self.assertEqual(
            (kv["Turns"], kv["Tools"], kv["Failed"]), ("1", "2", "0"))
        self.assertIn("Wall", kv)
        self.assertIn("Slowest", kv)
        self.assertIn("=== PROMPT ===", pretty["log"])
        self.assertIn("TOOL CALLS (2):", pretty["log"])

    def test_muse_session_log_validators(self) -> None:
        self.assertEqual(msl.validate_worktree_name("wt-perf-x"), "wt-perf-x")
        self.assertIsNone(msl.validate_worktree_name("../evil"))
        self.assertIsNone(msl.validate_worktree_name(""))
        self.assertEqual(msl._infer_lang_from_arg("bash", "ls -la"), "text")
        self.assertEqual(msl._infer_lang_from_arg("read", "src/Main.hs"), "haskell")
        self.assertEqual(msl._infer_lang_from_arg("read", "A.java"), "java")
        self.assertEqual(msl._clip("abcdef", 4), "abcdef"[:4] + " ... (+2 chars)")

    def test_nix_tree_attribution_norms(self) -> None:
        self.assertEqual(nta.normalize_nix_comm("nix"), "nix")
        self.assertEqual(nta.normalize_nix_comm("nix-daemon"), "nix-daemon")
        self.assertIsNone(nta.normalize_nix_comm("bash"))
        good_hash = "0" * 32
        good = f"/nix/store/{good_hash}-foo/bin/nix"
        self.assertEqual(nta.normalize_nix_comm(good), "nix")
        bad_hash = "e" * 32  # 'e' is outside the nix base32 alphabet
        self.assertIsNone(nta.normalize_nix_comm(f"/nix/store/{bad_hash}-foo/bin/nix"))
        self.assertIsNone(nta.normalize_nix_comm(f"/nix/store/{good_hash}-foo/bin/bash"))
        self.assertTrue(nta.is_plausible_truncated_nix_store_comm("/nix/store/abc12"))
        self.assertFalse(nta.is_plausible_truncated_nix_store_comm(good))
        self.assertFalse(nta.is_plausible_truncated_nix_store_comm("nix"))
        self.assertEqual(nta.recover_canonical_nix_executable(comm="nix"), ("nix", None))
        self.assertEqual(
            nta.recover_canonical_nix_executable(comm=good[:20], args=good + " --opt"),
            ("nix", good),
        )
        self.assertEqual(nta._NIX_BASE32_SET, set(nta.NIX_BASE32_ALPHABET))
        self.assertEqual(nta._NIX_TRUNCATED_SET, set(nta.NIX_BASE32_ALPHABET + "-."))

    def test_perf_geomean_values(self) -> None:
        self.assertAlmostEqual(pns._geometric_mean([1.0, 100.0]), 10.0)
        self.assertAlmostEqual(
            pns._geometric_mean(v for v in (2.0, 8.0)), 4.0)
        self.assertAlmostEqual(pns._geometric_mean({"a": 9.0}.values()), 9.0)
        self.assertAlmostEqual(pns._geometric_mean([3.0]), 3.0)
        with self.assertRaises(ZeroDivisionError):
            pns._geometric_mean([])
        self.assertTrue(pns._is_good(1.5))
        self.assertFalse(pns._is_good(0.0))
        self.assertFalse(pns._is_good(float("nan")))
        self.assertFalse(pns._is_good("x"))

    def test_profile_wheel_helpers(self) -> None:
        self.assertEqual(pwff.primes_below(10), 4)
        self.assertEqual(pwff.primes_below(2), 0)
        self.assertEqual(pwff.seed_for(0, 0), 1)
        self.assertEqual(pwff.expected_result(10, 1, 1), pwff.primes_below(11))
        checked = pwff.check_stdout(["7 4", "checksum abc"], seed=7, reps=1, limit=10)
        self.assertEqual(checked, {"seed": 7, "result": 4, "checksum": "abc"})
        with self.assertRaises(ValueError):
            pwff.check_stdout(["7 12", "checksum abc"], seed=7, reps=1, limit=10)
        with self.assertRaises(ValueError):
            pwff.check_stdout(["only-one"], seed=7, reps=1, limit=10)
        self.assertEqual(pwff.campaign_jvm_defaults()[:2],
                         ["-XX:-DontCompileHugeMethods", "-XX:ActiveProcessorCount=4"])

    def test_prune_canonical_and_names(self) -> None:
        self.assertEqual(prune._canonical({"b": 1, "a": True}), '{"a":true,"b":1}')
        self.assertEqual(prune._canonical(["x", 7]), '["x",7]')
        self.assertEqual(prune._canonical('a"b\\c\x01d'), '"a\\"b\\\\c\\u0001d"')
        with self.assertRaises(prune.PruneError):
            prune._no_duplicate_keys([("a", 1), ("a", 2)])
        with self.assertRaises(prune.PruneError):
            prune._safe_name("../evil")
        with self.assertRaises(prune.PruneError):
            prune._safe_name("/abs")
        prune._safe_name("a/b/c.link.json")  # must not raise
        self.assertTrue(prune._HEX64_RE.fullmatch("ab" * 32))
        self.assertFalse(prune._HEX64_RE.fullmatch("AB" * 32))
        self.assertFalse(prune._HEX64_RE.fullmatch("ab" * 31))
        with self.assertRaises(prune.PruneError):
            prune._canonical({"f": 1.5})
        with self.assertRaises(prune.PruneError):
            prune._parse_canonical(b'{"a":1,"a":2}', "w")
        self.assertEqual(prune._parse_canonical(b'{"a":1}', "w"), {"a": 1})

    def _program_jar_bytes(self) -> tuple[bytes, str]:
        root_id = {"entity": "binding", "module": ":Main",
                   "name": "main", "ns": "v", "unit": "main"}
        entry = {"declaring_module": "Main", "entry": root_id,
                 "io": True, "schema": 1}
        live = {"id": dict(root_id), "kind": "thunk", "refs": []}
        dead = {"id": {"entity": "binding", "module": "M",
                       "name": "dead", "ns": "v", "unit": "main"},
                "kind": "thunk", "refs": []}
        manifest = {"module": "Main", "format": "ghc-jvm-link",
                    "version": 2, "rts_abi": "x",
                    "bindings": [live, dead], "constructors": []}
        import io as _io
        bio = _io.BytesIO()
        with zipfile.ZipFile(bio, "w") as zf:
            zf.writestr(prune.ENTRY_PATH,
                        prune._canonical(entry).encode("utf-8"))
            zf.writestr("Main.link.json",
                        prune._canonical(manifest).encode("utf-8"))
        return bio.getvalue(), prune._canonical(root_id)

    def test_prune_program_jar_golden(self) -> None:
        import hashlib
        snapshot, _root = self._program_jar_bytes()
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "prog.jar"
            src.write_bytes(snapshot)
            out = Path(tmp) / "pruned.jar"
            result = prune.prune_program_jar(
                src, out, validated_sha256=hashlib.sha256(snapshot).hexdigest())
            self.assertEqual(result["modules"], 1)
            self.assertEqual(result["original_bindings"], 2)
            self.assertEqual(result["kept_bindings"], 1)
            self.assertEqual(result["original_static_defs"], 0)
            with zipfile.ZipFile(out, "r") as zf:
                kept = json.loads(zf.read("Main.link.json").decode("utf-8"))
            self.assertEqual(len(kept["bindings"]), 1)
            self.assertEqual(kept["bindings"][0]["id"]["name"], "main")

    def test_prune_refusals(self) -> None:
        import hashlib
        import io as _io
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "prog.jar"
            out = Path(tmp) / "o.jar"
            # Wrong digest refuses before parsing.
            src.write_bytes(b"pk\x03\x04junk")
            with self.assertRaisesRegex(prune.PruneError, "changed after"):
                prune.prune_program_jar(src, out, validated_sha256="ab" * 32)
            # Duplicate entry names refuse.
            bio = _io.BytesIO()
            with zipfile.ZipFile(bio, "w") as zf:
                zf.writestr("dup", b"1")
                zf.writestr("dup", b"2")
            src.write_bytes(bio.getvalue())
            with self.assertRaisesRegex(prune.PruneError, "duplicate ZIP entry"):
                prune.prune_program_jar(
                    src, out, validated_sha256=hashlib.sha256(bio.getvalue()).hexdigest())
            # Unsafe names refuse.
            bio = _io.BytesIO()
            with zipfile.ZipFile(bio, "w") as zf:
                zf.writestr("../evil", b"1")
            src.write_bytes(bio.getvalue())
            with self.assertRaisesRegex(prune.PruneError, "unsafe ZIP"):
                prune.prune_program_jar(
                    src, out, validated_sha256=hashlib.sha256(bio.getvalue()).hexdigest())
            with self.assertRaisesRegex(prune.PruneError, "different paths"):
                prune.prune_program_jar(
                    src, src, validated_sha256="ab" * 32)
            with self.assertRaisesRegex(prune.PruneError, "64 lowercase"):
                prune.prune_program_jar(src, out, validated_sha256="zz")

    def test_refresh_inventory_and_staging(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            inv = Path(tmp) / "inv.txt"
            inv.write_text(
                "# comment\n\nGHC.List\n  GHC.Maybe  # trailing\n", encoding="utf-8")
            self.assertEqual(rba.load_inventory_list(inv), ["GHC.List", "GHC.Maybe"])
            dup = Path(tmp) / "dup.txt"
            dup.write_text("A.B\nA.B\n", encoding="utf-8")
            with self.assertRaisesRegex(SystemExit, "duplicate stem"):
                rba.load_inventory_list(dup)
            bad = Path(tmp) / "bad.txt"
            bad.write_text("not a stem!!\n", encoding="utf-8")
            with self.assertRaisesRegex(SystemExit, "malformed module stem"):
                rba.load_inventory_list(bad)
            empty = Path(tmp) / "empty.txt"
            empty.write_text("# only comments\n", encoding="utf-8")
            with self.assertRaisesRegex(SystemExit, "is empty"):
                rba.load_inventory_list(empty)
            with self.assertRaisesRegex(SystemExit, "unreadable"):
                rba.load_inventory_list(Path(tmp) / "missing.txt")
        self.assertEqual(rba.doc_stem("GHC.List.jstg.json"), "GHC.List")
        self.assertEqual(rba.doc_stem("weird"), "weird")
        self.assertEqual(rba.check_module_stem("GHC.List", "--f"), "GHC.List")
        with self.assertRaisesRegex(SystemExit, "malformed"):
            rba.check_module_stem("bad stem", "--f")

    def test_refresh_plan_and_resolve_staging(self) -> None:
        self.assertEqual(
            rba.plan_staging({"a", "b"}, ["a", "c", "b"]),
            (["a", "b"], ["c"]),
        )
        self.assertEqual(rba.plan_staging(set(), []), ([], []))
        self.assertEqual(
            rba.resolve_staging_request(
                stage_th_support=False, stage_lists=None,
                stage_modules=["B.C", "A.B", "B.C"]),
            ["B.C", "A.B"],
        )
        with tempfile.TemporaryDirectory() as tmp:
            inv = Path(tmp) / "inv.txt"
            inv.write_text("L.M\n", encoding="utf-8")
            self.assertEqual(
                rba.resolve_staging_request(
                    stage_th_support=False, stage_lists=[str(inv)],
                    stage_modules=["L.M", "N.O"]),
                ["L.M", "N.O"],
            )
        self.assertEqual(rba.frontend_flags(False), ["-O1"])
        self.assertEqual(
            rba.frontend_flags(True),
            ["-O1", "-fdicts-strict", "-fspec-constr", "-flate-dmd-anal"],
        )
        o2 = rba.frontend_flags(False, o2_unfoldings=True)
        self.assertEqual(o2[0], rba.FRONTEND_O2_OPT)
        self.assertIn("-fdicts-strict", o2)

    def test_remote_queue_validate_and_ids(self) -> None:
        self.assertIsNone(rq._validate_enqueue("l", "echo hi", "any", "P0", 60.0))
        self.assertIn("invalid --priority",
                      rq._validate_enqueue("l", "c", "any", "P9", 1.0) or "")
        self.assertIn("want one of ['P0', 'P1', 'P2']",
                      rq._validate_enqueue("l", "c", "any", "P9", 1.0) or "")
        self.assertIn("want 'any' or one of",
                      rq._validate_enqueue("l", "c", "nope", "P0", 1.0) or "")
        self.assertIn("invalid --timeout-s",
                      rq._validate_enqueue("l", "c", "any", "P0", -1.0) or "")
        self.assertIn("refusing empty --label",
                      rq._validate_enqueue("", "c", "any", "P0", 1.0) or "")
        self.assertEqual(rq._next_id([]), "job-0001")
        self.assertEqual(rq._next_id([{"id": "job-0009"}, {"id": "xx"}]), "job-0010")
        self.assertIsNone(rq._find({"jobs": []}, "job-1"))
        self.assertEqual(
            rq._find({"jobs": [{"id": "job-1"}]}, "job-1"), {"id": "job-1"})

    def test_remote_queue_prune_golden(self) -> None:
        jobs = [{"id": f"job-{i:04d}", "status": "done", "finished_at": float(i)}
                for i in range(1, 26)]
        jobs.insert(3, {"id": "job-keep", "status": "queued"})
        jobs.append("corrupt-entry")
        state = {"jobs": jobs}
        rq._prune_completed(state)
        ids = [j["id"] if isinstance(j, dict) else j for j in state["jobs"]]
        self.assertIn("job-keep", ids)
        self.assertIn("corrupt-entry", ids)
        done_ids = [i for i in ids if i not in ("job-keep", "corrupt-entry")]
        self.assertEqual(len(done_ids), 20)
        self.assertEqual(done_ids, [f"job-{i:04d}" for i in range(6, 26)])

    def test_remote_queue_pick_and_snapshot(self) -> None:
        queued = [
            {"id": "job-2", "host_affinity": "any", "priority": "P1",
             "enqueued_at": 2.0},
            {"id": "job-1", "host_affinity": "any", "priority": "P0",
             "enqueued_at": 3.0},
            {"id": "job-3", "host_affinity": "other", "priority": "P0",
             "enqueued_at": 1.0},
        ]
        pick = rq._pick_job(queued, "h")
        assert pick is not None
        self.assertEqual(pick["id"], "job-1")
        self.assertIsNone(rq._pick_job([], "h"))
        state = {"schema_version": 1, "updated_at": 0.0, "jobs": [
            {"id": "job-1", "label": "l", "priority": "P0",
             "assigned_host": None, "host_affinity": "any",
             "status": "queued", "rc": None, "started_at": None,
             "finished_at": None, "remote_log": None, "cmd": "echo hi"},
            {"id": "job-2", "label": "m", "priority": "P1",
             "assigned_host": "h", "host_affinity": "h",
             "status": "running", "rc": None, "started_at": 10.0,
             "finished_at": None, "remote_log": None, "cmd": "echo yo"},
            {"id": "job-3", "label": "n", "priority": "P2",
             "assigned_host": "h", "host_affinity": "h",
             "status": "done", "rc": 0, "started_at": 1.0,
             "finished_at": 2.0, "remote_log": None, "cmd": "true"},
        ]}
        with tempfile.TemporaryDirectory() as tmp:
            sf = Path(tmp) / "q.json"
            sf.write_text(json.dumps(state), encoding="utf-8")
            view = rq.snapshot(str(sf))
        self.assertEqual(view["counts"]["queued"], 1)
        self.assertEqual(view["counts"]["running"], 1)
        self.assertEqual(view["counts"]["done"], 1)
        self.assertEqual([r["id"] for r in view["recent"]], ["job-3"])
        self.assertEqual(view["recent"][0]["elapsed_s"], 1.0)

    def test_remote_queue_dispatch_dry_run(self) -> None:
        state = {"schema_version": 1, "updated_at": 0.0, "jobs": [
            {"id": "job-0001", "label": "a", "cmd": "echo a",
             "host_affinity": "any", "priority": "P1", "status": "queued",
             "assigned_host": None, "remote_log": None,
             "enqueued_at": 2.0, "started_at": None, "finished_at": None,
             "rc": None, "timeout_s": 60, "quiet_on_success": False},
            {"id": "job-0002", "label": "b", "cmd": "echo b",
             "host_affinity": "aarch64-darwin-3.lan", "priority": "P0",
             "status": "queued", "assigned_host": None, "remote_log": None,
             "enqueued_at": 1.0, "started_at": None, "finished_at": None,
             "rc": None, "timeout_s": 60, "quiet_on_success": False},
        ]}
        hosts = [
            {"host": "aarch64-darwin-3.lan", "state": "idle"},
            {"host": "unknown-host", "state": "idle"},
            {"host": "aarch64-darwin-4.lan", "state": "busy"},
        ]
        with tempfile.TemporaryDirectory() as tmp:
            sf = str(Path(tmp) / "q.json")
            Path(sf).write_text(json.dumps(state), encoding="utf-8")
            assignments = rq.dispatch_once(hosts, state_file=sf, dry_run=True)
            self.assertEqual(
                assignments,
                [{"id": "job-0002", "host": "aarch64-darwin-3.lan",
                  "dry_run": True}],
            )
            # Dry runs never mutate the queue file.
            reread = json.loads(Path(sf).read_text(encoding="utf-8"))
            self.assertTrue(all(j["status"] == "queued"
                                for j in reread["jobs"]))

    def test_remote_ssh_parse_and_hosts(self) -> None:
        self.assertEqual(
            remote_ssh.parse_cli(["--timeout", "10", "h", "uptime"]),
            (10.0, None, False, ["h", "uptime"]),
        )
        self.assertEqual(
            remote_ssh.parse_cli(["--timeout=5", "--bg", "r.log", "h", "make"]),
            (5.0, "r.log", False, ["h", "make"]),
        )
        self.assertEqual(
            remote_ssh.parse_cli(["--rsync", "-az", "src/", "h:dst/"])[2], True)
        self.assertEqual(
            remote_ssh.parse_cli(["--", "-x"])[3], ["-x"])
        with self.assertRaisesRegex(ValueError, "unknown wrapper option"):
            remote_ssh.parse_cli(["--nope"])
        with self.assertRaisesRegex(ValueError, "--timeout requires a value"):
            remote_ssh.parse_cli(["--timeout"])
        self.assertEqual(
            remote_ssh.find_raw_ip_violation(["ssh", "10.0.0.34"]), "10.0.0.34")
        self.assertIsNone(
            remote_ssh.find_raw_ip_violation(["aarch64-darwin-3.lan"]))
        self.assertIsNone(remote_ssh.find_raw_ip_violation(["127.0.0.1"]))
        script = remote_ssh.build_remote_bg_script(["make", "-j4"], "/tmp/r.log")
        self.assertIn("REMOTE_PID=$!", script)
        self.assertIn("nohup", script)

    def test_review_status_waiver(self) -> None:
        self.assertTrue(review_status.waiver_still_active(
            {"since_review_tag": "review-1"}, None))
        self.assertTrue(review_status.waiver_still_active(
            {"since_review_tag": "review-1"}, "review-1"))
        self.assertFalse(review_status.waiver_still_active(
            {"since_review_tag": "review-1"}, "review-2"))
        self.assertIsNone(review_status.load_waiver())
        for proc in (review_status.run("true"),):
            self.assertEqual(proc.returncode, 0)

    def test_supervise_envelope_and_progress(self) -> None:
        argv = snr.build_argv("drv-path", Path("/tmp/out-link"),
                              max_jobs=1, cores=4)
        self.assertEqual(
            argv,
            ["nix", "build", "drv-path^out", "-L",
             "--max-jobs", "1", "--cores", "4",
             "--offline", "--option", "substitute", "false",
             "--out-link", "/tmp/out-link"],
        )
        snr.assert_envelope(argv)  # must not raise
        with self.assertRaisesRegex(ValueError, "envelope violation: '--store'"):
            snr.assert_envelope(["nix", "build", "--store", "x"])
        with self.assertRaisesRegex(ValueError, r"\.nix"):
            snr.assert_envelope(["nix", "build", "x.nix"])
        # Flag checks run before flake checks: the store error wins.
        with self.assertRaisesRegex(ValueError, "envelope violation: '--store'"):
            snr.assert_envelope(["--store", "x.nix"])
        now = 1000.0
        st = snr.initial_state(now)
        st = snr.poll_progress(st, now + 1, 100, {"a/b.log": 50})
        self.assertEqual(st.last_nix_size, 100)
        st2 = snr.poll_progress(st, now + 2, 100, {"a/b.log": 50})
        self.assertEqual(st2.last_growth, st.last_growth)
        self.assertIsNone(snr.stop_reason(st2, now + 3, 100.0, 100.0))
        self.assertEqual(snr.stop_reason(st2, now + 200, 100.0, 1000.0), "wall_cap")
        self.assertEqual(
            snr.stop_reason(st2, now + 50, 10000.0, 10.0), "no_output_cap")

    def test_tmux_roles_resolution(self) -> None:
        self.assertEqual(tmux_roles.canonical_role("neon"), tmux_roles.ROLE_SUPERVISOR)
        self.assertEqual(tmux_roles.canonical_role("tier2"), tmux_roles.ROLE_COORDINATOR)
        # Well-formed unknown roles pass through; malformed ones refuse.
        self.assertEqual(tmux_roles.canonical_role("no-such-role"), "no-such-role")
        self.assertEqual(tmux_roles.canonical_role("bad role!"), "")
        self.assertEqual(tmux_roles.canonical_role(""), "")
        panes = [
            {"pane_id": "%1", "role": "", "title": tmux_roles.ROLE_COORDINATOR,
             "addr": "s:0.0"},
            {"pane_id": "%2", "role": tmux_roles.ROLE_SUPERVISOR, "title": "",
             "addr": "s:0.1"},
        ]
        # Role hits beat earlier title hits (two-pass precedence kept).
        self.assertEqual(
            tmux_roles.resolve_pane_from_list("neon-supervisor", panes), "%2")
        self.assertEqual(
            tmux_roles.resolve_pane_from_list("coordinator", panes), "%1")
        self.assertEqual(tmux_roles.resolve_pane_from_list("%9", panes), "%9")
        self.assertEqual(
            tmux_roles.resolve_pane_from_list("", panes, fallback="fb"), "fb")
        self.assertEqual(
            tmux_roles.resolve_pane_from_list("nope", panes, fallback="fb"), "fb")
        self.assertIsNone(tmux_roles.resolve_pane_from_list("nope", panes))
        listing = tmux_roles.parse_pane_listing(
            "%1\tjvm-ghc-neon-supervisor\tt\t s:0.0\n"
            "bogus\trole\tt\ts:0.1\n"
            "\n"
            "%2\t\t\t s:0.2\n"
        )
        self.assertEqual([p["pane_id"] for p in listing], ["%1", "%2"])
        self.assertEqual(listing[0]["role"], "jvm-ghc-neon-supervisor")

    def test_verify_provenance_helpers(self) -> None:
        self.assertTrue(vngp.placeholder_is_sole_bind({"project_git_commit_id": "GIT_COMMIT_ID"}))
        self.assertFalse(vngp.placeholder_is_sole_bind(
            {"project_git_commit_id": "GIT_COMMIT_ID", "binary_sha256": "x",
             "nix_output_hash": "y", "ghc_rev": "r", "ghc_nar_hash": "n"}))
        self.assertFalse(vngp.placeholder_is_sole_bind(
            {"project_git_commit_id": "abc"}))
        self.assertTrue(vngp.is_host_cache_binary("/x/.cache/ghc-native/bin/ghc"))
        self.assertFalse(vngp.is_host_cache_binary("/nix/store/abc/bin/ghc"))
        manifest = {"binary_path": "rel/bin/ghc"}
        self.assertEqual(
            vngp.manifest_binary_path(manifest), vngp.ROOT / "rel/bin/ghc")
        self.assertEqual(
            vngp.verify(Path("/nonexistent-manifest.json")),
            ["missing artifact manifest /nonexistent-manifest.json"],
        )

    def test_compiler_variants_registry(self) -> None:
        dicts = cv.variant_dicts()
        self.assertEqual([d["key"] for d in dicts], list(cv.VARIANT_ORDER))
        self.assertEqual(dicts[0]["key"], "stock")
        self.assertIs(cv.VARIANT_BY_KEY["temurin-jar"],
                      cv.COMPILER_VARIANTS[list(cv.VARIANT_ORDER).index("temurin-jar")])
        for d in dicts:
            self.assertEqual(set(d), {"key", "label", "short_label",
                                      "source_tree", "host_runtime", "backend",
                                      "target_output", "description"})

    def test_nix_realization_exact_line(self) -> None:
        import nix_realization_evaluate as nre
        self.assertTrue(nre._exact_line_present("a\n/out\n", "/out"))
        self.assertFalse(nre._exact_line_present("a\n/out/extra\n", "/out"))
        self.assertFalse(nre._exact_line_present("", "/out"))
        ok, detail = nre.path_info_ok("/nonexistent-store-path", run=subprocess.run)
        self.assertFalse(ok)
        self.assertIsInstance(detail, str)

    def test_next_goal_single_pass_structure(self) -> None:
        # next_goal.py runs argparse + file IO at import, so the slice pins
        # its selection logic structurally: one dict serves the preferred
        # lookup (no any()/next() double scan), with unchanged output shape.
        src = (SCRIPTS / "next_goal.py").read_text(encoding="utf-8")
        self.assertIn("active_by_id", src)
        self.assertIn("if preferred and preferred in active_by_id:", src)
        self.assertNotIn("any(g[\"id\"] == preferred", src)


class Positive(unittest.TestCase):
    """Valid general, boundary, and real-corpus inputs across the slice."""

    def test_agent_env_home_and_keepers(self) -> None:
        out = agent_env.sanitize_env({"PATH": "/bin", "USER": "u"}, home="/tmp/h")
        self.assertEqual(out["HOME"], "/tmp/h")
        self.assertEqual(out["XDG_CONFIG_HOME"], "/tmp/h/.config")
        self.assertEqual(out["XDG_CACHE_HOME"], "/tmp/h/.cache")
        self.assertEqual(out["GNUPGHOME"], "/tmp/h/.gnupg-disabled")
        self.assertNotIn("SSH_AUTH_SOCK", out)
        self.assertTrue(agent_env.keeps_by_family("NIX_LDFLAGS"))
        self.assertTrue(agent_env.keeps_by_family(
            "NIX_CC_WRAPPER_TARGET_HOST_x86_64_linux"))
        self.assertFalse(agent_env.keeps_by_family("NIX_CONFIG"))
        self.assertFalse(agent_env.keeps_by_family("TOTALLY_UNRELATED"))

    def test_job_rca_classification_matrix(self) -> None:
        cases = [
            (1, "javac failed: error: cannot find symbol", "build-compile"),
            (1, "usage: prog [options]\nrequired: --foo", "cli-contract"),
            (1, "ssh: Connection refused by host", "infra-env"),
            (1, "some FAILED assertion here", "test-failure"),
            (1, "Failure with capital F and FAILED", "test-failure"),
            (3, "mysterious output", "unknown"),
        ]
        for rc, log, want in cases:
            with self.subTest(rc=rc, want=want):
                got = job_rca.analyze_log_text("j", rc, log)
                self.assertEqual(got["category"], want)
        weird = job_rca.analyze_log_text("j", 3, "zzz")
        self.assertEqual(weird["severity"], "fail")
        self.assertEqual(weird["summary"], "unknown: rc=3 :: zzz")
        none_rc = job_rca.analyze_log_text("j", None, "FAIL_OR_MISSING x")
        self.assertEqual(none_rc["category"], "masked-test-failure")
        empty = job_rca.analyze_log_text("j", 1, "")
        self.assertEqual(empty["signatures"], [])
        self.assertEqual(empty["category"], "unknown")

    def test_job_rca_save_load_roundtrip(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rca = job_rca.analyze_log_text("job-rt", 0, "clean\n")
            dest = job_rca.save_rca("job-rt", rca, rca_dir=tmp)
            self.assertIsNotNone(dest)
            self.assertEqual(job_rca.load_rca("job-rt", rca_dir=tmp), rca)
            self.assertIsNone(job_rca.load_rca("missing", rca_dir=tmp))

    def test_job_log_store_cache_format_names(self) -> None:
        self.assertEqual(jls.cache_format(Path("a.log.zst")), "zstd")
        self.assertEqual(jls.cache_format(Path("a.log.gz")), "gzip")
        self.assertEqual(jls.cache_format(Path("a.log")), "none")

    def test_lint_haskell_scans_on_corpus(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            hs = Path(tmp) / "M.hs"
            hs.write_text(
                "module M where\n"
                "f xs = head xs -- lint:allow-partial(head)\n"
                "g xs = tail xs\n"
                "h x = case x of\n"
                "  _ -> 1\n",
                encoding="utf-8")
            partials = lint.scan_haskell_partials(hs, "M.hs")
            self.assertEqual([p["name"] for p in partials], ["tail"])
            catchalls = lint.scan_haskell_catchalls(hs, "M.hs")
            self.assertEqual(len(catchalls), 1)
            self.assertEqual(catchalls[0]["rule"], "catchall")
            blocked, _refs = lint.scan_notes(hs, "M.hs", ".hs")
            self.assertEqual(blocked, [])
            quoted = Path(tmp) / "Q.hs"
            quoted.write_text('s = "head tail -- Note [X]"\n', encoding="utf-8")
            defs, refs = lint.scan_notes(quoted, "Q.hs", ".hs")
            self.assertEqual((defs, refs), ([], []))
            emitter = Path(tmp) / "LiveKernelsFoo.hs"
            emitter.write_text("module A where\n", encoding="utf-8")
            hits = lint.scan_synthetic_kernel_emitters(emitter, "native-hs/LiveKernelsFoo.hs")
            self.assertEqual(len(hits), 1)
            self.assertEqual(hits[0]["rule"], "synthetic-kernel-emitter")
            self.assertEqual(
                lint.scan_synthetic_kernel_emitters(emitter, "jvm/LiveKernelsFoo.hs"), [])
            cold = Path(tmp) / "Cold.hs"
            cold.write_text("-- See Note [B3 single-pass]\n", encoding="utf-8")
            defs, refs = lint.scan_notes(cold, "Cold.hs", ".hs")
            self.assertEqual([r["title"] for r in refs], ["B3 single-pass"])

    def test_lint_makefile_flags(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            mk = Path(tmp) / "Makefile"
            mk.write_text("all:\n\tghc -Wall --make M.hs\n", encoding="utf-8")
            names = [f["name"] for f in lint.scan_makefile_flags(mk, "Makefile")]
            self.assertIn("-Werror", names)
            self.assertNotIn("-Wall", names)
            plain = Path(tmp) / "Makefile2"
            plain.write_text("all:\n\techo hi\n", encoding="utf-8")
            self.assertEqual(lint.scan_makefile_flags(plain, "Makefile"), [])

    def test_remote_queue_enqueue_cancel_complete(self) -> None:
        import argparse as _ap
        with tempfile.TemporaryDirectory() as tmp:
            sf = str(Path(tmp) / "q.json")
            ns = _ap.Namespace(state_file=sf, label="l", cmd="echo hi",
                               host="any", priority="P0", timeout_s=60,
                               quiet_on_success=False)
            self.assertEqual(rq.cmd_enqueue(ns), 0)
            state = json.loads(Path(sf).read_text(encoding="utf-8"))
            jid = state["jobs"][0]["id"]
            self.assertEqual(jid, "job-0001")
            cancel = _ap.Namespace(state_file=sf, id=jid)
            self.assertEqual(rq.cmd_cancel(cancel), 0)
            self.assertEqual(rq.cmd_complete(
                _ap.Namespace(state_file=sf, id=jid, rc=0)), 2)  # not running
            self.assertEqual(rq.cmd_cancel(cancel), 2)  # already terminal
            self.assertEqual(rq.cmd_complete(
                _ap.Namespace(state_file=sf, id="job-9999", rc=0)), 2)
            self.assertEqual(rq.cmd_complete(
                _ap.Namespace(state_file=sf, id=jid, rc="xx")), 2)

    def test_refresh_profile_entries(self) -> None:
        rows = rba.profile_entries({"a": "1", "frontend_flags": "old"},
                                   ["-O1"], ["core"])
        self.assertIn(("a", "1"), rows)
        self.assertIn(("frontend_flags", "-O1"), rows)
        self.assertIn(("inventory_classes", "core"), rows)
        self.assertEqual(
            rba.profile_entries({"a": "1"}, None, None), [("a", "1")])
        with tempfile.TemporaryDirectory() as tmp:
            boot = Path(tmp)
            target = rba._resolve_index_doc(boot, "docs/a.jstg.json")
            self.assertEqual(target, boot / "docs/a.jstg.json")

    def test_measure_driver_lifecycle(self) -> None:
        stages = mjs.driver_lifecycle_stages(
            0, {"spawn_return": 1, "streams_drained": 2, "sampler_joined": 3,
                "cleanup_done": 4, "orphan_check_done": 5})
        self.assertEqual(stages["elapsed_ns"], 5)
        self.assertEqual(stages["stages_ns"]["spawn_call"], 1)
        with self.assertRaisesRegex(ValueError, "moved backwards"):
            mjs.driver_lifecycle_stages(
                10, {"spawn_return": 1, "streams_drained": 2,
                     "sampler_joined": 3, "cleanup_done": 4,
                     "orphan_check_done": 5})

    def test_profile_metrics_sample(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            metrics = Path(tmp) / "m.metrics"
            metrics.write_text(
                "noise line\n"
                "sample i=0 seed=9 result=4 wall_ns=1500000\n",
                encoding="utf-8")
            self.assertAlmostEqual(
                pwff.parse_metrics_sample(metrics, seed=9, reps=1, limit=10), 1.5)
            with self.assertRaises(ValueError):
                pwff.parse_metrics_sample(metrics, seed=8, reps=1, limit=10)

    def test_supervise_samples(self) -> None:
        self.assertEqual(snr.sample_nix_log(Path("/nonexistent-nix.log")), 0)
        self.assertEqual(snr.sample_out_logs(None), {})
        self.assertEqual(snr.sample_out_logs("/nonexistent-out"), {})
        with tempfile.TemporaryDirectory() as tmp:
            log = Path(tmp) / "n.log"
            log.write_bytes(b"12345")
            self.assertEqual(snr.sample_nix_log(log), 5)
            ok, detail = snr.evaluate_success(str(Path(tmp) / "nope"))
            self.assertEqual((ok, detail), (False, "out absent"))

    def test_nix_legacy_path_info_with_stub(self) -> None:
        import nix_realization_evaluate as nre

        class Proc:
            returncode = 0
            stdout = "/nix/store/x-out\n"
            stderr = ""

        ok, detail = nre.legacy_path_info_ok(
            "/nix/store/x-out", run=lambda *a, **k: Proc())
        self.assertEqual((ok, detail), (True, ""))

        class Bad:
            returncode = 1
            stdout = ""
            stderr = "boom"

        ok, _detail = nre.legacy_path_info_ok(
            "/nix/store/x-out", run=lambda *a, **k: Bad())
        self.assertFalse(ok)

    def test_nix_identity_rows_and_tree(self) -> None:
        rows = nta._parse_identity_rows(
            "1 0 1 0 Mon Jan  1 00:00:00 2024 nix --opt\n", with_args=True)
        self.assertEqual(len(rows), 1)
        self.assertEqual(rows[0].pid, 1)
        with self.assertRaises(nta._BoundedParseError):
            nta._parse_identity_rows("garbage\n", with_args=True)
        with self.assertRaises(nta._BoundedParseError):
            nta._parse_comm_discovery("notanint rawcomm\n")
        with self.assertRaises(nta._BoundedParseError):
            nta._parse_comm_discovery("5 nix\n5 nix\n")
        tree_rows = [nta.PsRow(pid=1, ppid=0, pgid=1, comm="nix", args=""),
                     nta.PsRow(pid=2, ppid=1, pgid=1, comm="bash", args="")]
        members = nta._client_pgid_rows(1, tree_rows)
        self.assertEqual({r.pid for r in members}, {1, 2})
        self.assertEqual(nta._client_pgid_rows(99, tree_rows), [])
        obs = nta.observe_nix_build_tree(1, tree_rows, drv_token=None)
        self.assertEqual(obs.worst_state, nta.AttributionState.UNAVAILABLE)


class Negative(unittest.TestCase):
    """Malformed, out-of-range, and adversarial inputs fail closed."""

    def test_agent_env_strips_credentials(self) -> None:
        nasty = {
            "PATH": "/bin",
            "OPENAI_API_KEY": "x",
            "ANTHROPIC_X": "y",
            "XAI_API": "z",
            "GROK_API": "w",
            "BROWSER": "v",
            "CHROME_BIN": "u",
            "GNUPGHOME": "/tmp/g",
            "SSH_AUTH_SOCK": "/tmp/s",
            "NIX_USER_CONF": "t",
            "CACHIX_AUTH": "s",
        }
        out = agent_env.sanitize_env(nasty)
        self.assertEqual(out, {"PATH": "/bin"})
        self.assertFalse(agent_env.matches_deny("PATH", ()))
        self.assertFalse(agent_env.matches_deny("", ()))

    def test_job_ids_reject_traversal(self) -> None:
        for bad in ("../x", "a/b", "", "x" * 81, "semi;colon", "dq\"q"):
            with self.subTest(bad=bad):
                self.assertIsNone(job_rca.save_rca(bad, {}, rca_dir="/tmp"))
                self.assertIsNone(job_rca.load_rca(bad, rca_dir="/tmp"))
                self.assertIsNone(jls.read_cached_log(bad, log_dir="/tmp")[0])
                with self.assertRaises(ValueError):
                    jls.save_full_log(bad, b"x", "/tmp")

    def test_prune_malformed_manifests(self) -> None:
        import hashlib
        import io as _io

        def wrap(files: dict[str, bytes]) -> bytes:
            bio = _io.BytesIO()
            with zipfile.ZipFile(bio, "w") as zf:
                for name, payload in files.items():
                    zf.writestr(name, payload)
            return bio.getvalue()

        def run(payloads: dict[str, bytes]) -> prune.PruneError:
            snapshot = wrap(payloads)
            with tempfile.TemporaryDirectory() as tmp:
                src = Path(tmp) / "p.jar"
                src.write_bytes(snapshot)
                with self.assertRaises(prune.PruneError) as ctx:
                    prune.prune_program_jar(
                        src, Path(tmp) / "o.jar",
                        validated_sha256=hashlib.sha256(snapshot).hexdigest())
            return ctx.exception

        root_id = {"entity": "binding", "module": ":Main",
                   "name": "main", "ns": "v", "unit": "main"}
        canon = prune._canonical
        good_manifest = {"module": "Main", "format": "ghc-jvm-link",
                         "version": 2, "rts_abi": "x",
                         "bindings": [{"id": dict(root_id), "kind": "thunk",
                                       "refs": []}],
                         "constructors": []}
        good_entry = {"declaring_module": "Main", "entry": dict(root_id),
                      "io": True, "schema": 1}
        self.assertIn("no compiler-recorded entry",
                      str(run({})))
        self.assertIn("unsupported executable-entry",
                      str(run({prune.ENTRY_PATH: canon({"a": 1}).encode()})))
        self.assertIn("only the recorded unnumbered",
                      str(run({prune.ENTRY_PATH: canon({
                          "declaring_module": "Main", "entry": {"entity": "x"},
                          "io": True, "schema": 1}).encode()})))
        self.assertIn("no link manifests",
                      str(run({prune.ENTRY_PATH: canon(good_entry).encode()})))
        bad_refs = dict(good_manifest)
        bad_refs["bindings"] = [{"id": dict(root_id), "kind": "thunk"}]
        self.assertIn("no refs array",
                      str(run({prune.ENTRY_PATH: canon(good_entry).encode(),
                               "M.link.json": canon(bad_refs).encode()})))
        noncanon = b'{"b" : 1}'
        self.assertIn("not canonical",
                      str(run({prune.ENTRY_PATH: noncanon})))

    def test_refresh_index_doc_confinement(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            boot = Path(tmp)
            with self.assertRaisesRegex(SystemExit, "absolute"):
                rba._resolve_index_doc(boot, "/abs/doc.jstg.json")
            with self.assertRaisesRegex(SystemExit, "escapes boot dir"):
                rba._resolve_index_doc(boot, "../evil.jstg.json")
            with self.assertRaisesRegex(SystemExit, "non-string"):
                rba._resolve_index_doc(boot, None)

    def test_remote_queue_refusals(self) -> None:
        self.assertIn("positive number",
                      rq._validate_enqueue("l", "c", "any", "P0", True) or "")
        self.assertIn("positive number",
                      rq._validate_enqueue("l", "c", "any", "P0", float("nan")) or "")
        self.assertIsNone(rq._load_hosts("/nonexistent-remotes.json"))
        with tempfile.TemporaryDirectory() as tmp:
            bad = Path(tmp) / "r.json"
            bad.write_text("{not json", encoding="utf-8")
            self.assertIsNone(rq._load_hosts(str(bad)))
            empty = Path(tmp) / "e.json"
            empty.write_text("{}", encoding="utf-8")
            self.assertIsNone(rq._load_hosts(str(empty)))
        # Unknown hosts never dispatch, even against an empty queue.
        missing = str(Path(tmp) / "sub" / "q.json")
        self.assertEqual(
            rq.dispatch_once([{"host": "h", "state": "idle"}],
                             state_file=missing), [])

    def test_tmux_malformed_ids(self) -> None:
        self.assertIsNone(tmux_roles.resolve_pane_from_list("%", []))
        self.assertIsNone(tmux_roles.resolve_pane_from_list("%x", []))
        self.assertEqual(tmux_roles.parse_pane_listing(""), [])

    def test_verify_missing_manifest(self) -> None:
        # Fail closed on an absent manifest (the recorded error names it).
        with self.assertRaises(vngp.OracleGhcError):
            vngp.resolve_oracle_ghc(manifest_path=Path("/nonexistent.json"))
        self.assertEqual(
            vngp.manifest_binary_path({"binary_path": "/abs/bin/ghc"}),
            Path("/abs/bin/ghc"),
        )

    def test_supervise_missing_out(self) -> None:
        ok, detail = snr.evaluate_success("/nonexistent-expected-out")
        self.assertEqual((ok, detail), (False, "out absent"))

    def test_lint_ghc_options_case_insensitive(self) -> None:
        self.assertIsNotNone(lint._GHC_OPTIONS_RE.match("GHC-OPTIONS: -Wall"))
        self.assertIsNotNone(lint._GHC_OPTIONS_RE.match("ghc-options : -Wall"))
        self.assertIsNone(lint._GHC_OPTIONS_RE.match("xghc-options: -Wall"))
        self.assertEqual(lint._GHC_OPTIONS_RE.pattern, r"ghc-options\s*:")

    def test_muse_session_log_empty_and_broken(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            empty = Path(tmp) / "e.jsonl"
            empty.write_text("", encoding="utf-8")
            pretty = msl.prettify_muse_session_jsonl(empty)
            self.assertTrue(pretty["ok"])
            self.assertEqual(pretty["log"], "(no conversation events recorded yet)")
            broken = Path(tmp) / "b.jsonl"
            broken.write_text("{not json\n[1,2]\n", encoding="utf-8")
            pretty = msl.prettify_muse_session_jsonl(broken)
            self.assertTrue(pretty["ok"])
            self.assertEqual(pretty["total_events"], 0)
            missing = msl.prettify_muse_session_jsonl(Path(tmp) / "nope.jsonl")
            self.assertFalse(missing["ok"])


class _CountIters(list):
    """List counting how many full iterations callers perform."""

    def __init__(self, values: list) -> None:
        super().__init__(values)
        self.iter_calls = 0

    def __iter__(self):  # type: ignore[override]
        self.iter_calls += 1
        return super().__iter__()


class Scaling(unittest.TestCase):
    """O(N) proofs as deterministic operation counts (never wall clock)."""

    def test_deny_cache_compiles_once(self) -> None:
        before = len(agent_env._DENY_RE_CACHE)
        env = {f"KEY_{i:04d}": "v" for i in range(2000)}
        env.update({"MY_SECRET": "x", "PATH": "/bin"})
        agent_env.sanitize_env(dict(env))
        agent_env.sanitize_env(dict(env))
        self.assertEqual(len(agent_env._DENY_RE_CACHE), before)

    def test_triad_legs_single_search_each(self) -> None:
        # re.Pattern instances are immutable, so call counts are observed
        # through a tiny proxy swapped in for one call (restored after).
        class CountingRE:
            def __init__(self, rx: re.Pattern[str]) -> None:
                self._rx = rx
                self.calls = 0

            def search(self, text: str, *args: object, **kwargs: object):
                self.calls += 1
                return self._rx.search(text, *args, **kwargs)  # type: ignore[arg-type]

        saved = (lint._REGRESSION_RE, lint._POSITIVE_RE, lint._NEGATIVE_RE)
        counters = [CountingRE(rx) for rx in saved]
        lint._REGRESSION_RE, lint._POSITIVE_RE, lint._NEGATIVE_RE = counters  # type: ignore[misc]
        try:
            legs = lint.check_triad_legs(
                "regression (+) positive (-) negative bug corrupt race")
        finally:
            lint._REGRESSION_RE, lint._POSITIVE_RE, lint._NEGATIVE_RE = saved
        self.assertEqual([c.calls for c in counters], [1, 1, 1])
        self.assertEqual(legs, {"regression": True, "positive": True,
                                "negative": True})

    def test_render_triad_text_single_fold(self) -> None:
        results = _CountIters([
            {"sha": str(i), "subject": "s", "is_fix": True, "required": True,
             "test_files": [], "legs": {}, "missing": [], "passed": True}
            for i in range(500)
        ])
        out = lint.render_triad_text(results)
        self.assertEqual(results.iter_calls, 1)
        self.assertIn("500 defect-fix commit(s) checked, 500 passed, 0 failed", out)

    def test_prune_completed_single_partition(self) -> None:
        jobs = _CountIters(
            [{"id": f"job-{i:04d}", "status": "done", "finished_at": float(i)}
             for i in range(5000)])
        state = {"jobs": jobs}
        rq._prune_completed(state)
        self.assertEqual(jobs.iter_calls, 1)
        self.assertEqual(len(state["jobs"]), 20)

    def test_tmux_resolve_single_sweep(self) -> None:
        panes = _CountIters(
            [{"pane_id": f"%{i}", "role": "", "title": "", "addr": ""}
             for i in range(1, 200)] +
            [{"pane_id": "%t", "role": "", "title": tmux_roles.ROLE_COORDINATOR,
              "addr": ""}])
        self.assertEqual(
            tmux_roles.resolve_pane_from_list("coordinator", panes), "%t")
        self.assertEqual(panes.iter_calls, 1)

    def test_geomean_accepts_one_shot_iterables(self) -> None:
        # A list-based mean would fail here (len() / double iteration).
        self.assertAlmostEqual(
            pns._geometric_mean(v for v in (2.0, 8.0, 32.0)), 8.0)
        self.assertAlmostEqual(pns._geometric_mean(iter([16.0])), 16.0)

    def test_muse_pending_fifo_at_scale(self) -> None:
        def rec(payload: dict) -> str:
            return json.dumps({"payload_type": "runtime.session",
                               "recorded_at": 1700000000000000,
                               "payload": payload})
        calls = [{"call_id": f"c{i}", "name": "bash",
                  "args": json.dumps({"command": f"cmd{i}"})} for i in range(200)]
        results = [{"tool_call_id": f"c{i}", "text": f"out{i}"} for i in range(200)]
        lines = [rec({"kind": "x", "event": {"kind": "assistant_tool_calls_committed",
                                             "tool_calls": calls}}),
                 rec({"kind": "x", "event": {"kind": "tool_result_batch_committed",
                                             "results": results}})]
        with tempfile.TemporaryDirectory() as tmp:
            log = Path(tmp) / "s.jsonl"
            log.write_text("\n".join(lines) + "\n", encoding="utf-8")
            pretty = msl.prettify_muse_session_jsonl(log, full=True)
        pairs = [e for e in pretty["events"] if e.get("k") == "tool_pair"]
        self.assertEqual(len(pairs), 200)
        for i, pair in enumerate(pairs):
            self.assertEqual(pair["out"], f"out{i}")
        self.assertEqual(pretty["tool_calls"], 200)

    def test_inventory_single_scan_at_scale(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            inv = Path(tmp) / "big.txt"
            stems = [f"P{i}.Q{i}" for i in range(5000)]
            inv.write_text("\n".join(stems) + "\n", encoding="utf-8")
            self.assertEqual(rba.load_inventory_list(inv), stems)
            dup = Path(tmp) / "dup.txt"
            dup.write_text("\n".join(stems + ["P0.Q0"]) + "\n", encoding="utf-8")
            with self.assertRaisesRegex(SystemExit, "duplicate stem"):
                rba.load_inventory_list(dup)

    def test_rca_single_scan_large_log(self) -> None:
        lines = ["filler line %d" % i for i in range(20000)]
        lines[19999] = "FAIL_OR_MISSING in TailCheck"
        got = job_rca.analyze_log_text("j", 0, "\n".join(lines) + "\n")
        self.assertEqual(got["fail_count"], 1)
        self.assertIn("TailCheck", got["summary"])


class Parity(unittest.TestCase):
    """Golden byte-identical outputs: the folds change cost, not content."""

    def test_sanitize_matches_naive_oracle(self) -> None:
        import re as _re

        def naive(name: str, patterns: list[str]) -> bool:
            upper = name.upper()
            for pat in patterns:
                if _re.search(pat.upper(), upper):
                    return True
            return False

        names = ["PATH", "HOME", "AWS_SECRET", "gh_token", "Nix_Ld_Flags",
                 "LC_CTYPE", "NIX_CC_WRAPPER_TARGET_HOST_a_b", "X", "NIX_CONFIG",
                 "UNRELATED", "MY_PASSWORD", "SSH_AGENT_PID", "a" * 200]
        for name in names:
            with self.subTest(name=name):
                self.assertEqual(
                    agent_env.matches_deny(name, agent_env.DEFAULT_DENY_PATTERNS),
                    naive(name, list(agent_env.DEFAULT_DENY_PATTERNS)),
                )
        env = {n: "v" for n in names}
        expected = {k: v for k, v in env.items()
                    if not naive(k, list(agent_env.DEFAULT_DENY_PATTERNS))
                    and (k in agent_env.KEEP or agent_env.keeps_by_family(k))}
        self.assertEqual(agent_env.sanitize_env(dict(env)), expected)
        # Custom patterns take the same code path with identical outcomes.
        customs = ["FROB[a-z]+", "WIBBLE"]
        for name in ["frobnicator", "WIBBLE2", "clean"]:
            with self.subTest(name=name):
                self.assertEqual(agent_env.matches_deny(name, customs),
                                 naive(name, customs))

    def test_triad_combined_matches_tuple_or(self) -> None:
        corpus = ["", "regression", "RePro P1-2", "INV-QUAL-007 x",
                  "positive (+) boundary valid corpus", "invalid",
                  "negative (-) reject refusal corrupt adversarial malformed race",
                  "random chatter (no legs)", "BUGFIX issue repro",
                  "VALID", "inVALID", "unrelated (+) text", "(-) mark"]
        for text in corpus:
            with self.subTest(text=text):
                self.assertEqual(
                    lint.check_triad_legs(text),
                    {
                        "regression": any(rx.search(text) for rx in lint._REGRESSION_RES),
                        "positive": any(rx.search(text) for rx in lint._POSITIVE_RES),
                        "negative": any(rx.search(text) for rx in lint._NEGATIVE_RES),
                    },
                )

    def test_signature_head_matches_naive(self) -> None:
        logs = ["", "\n\n", "a\n\n  b  \nFAIL_OR_MISSING\n",
                "  \nfirst\nsecond FAIL_OR_MISSING x\n"]
        for log in logs:
            with self.subTest(log=log[:20]):
                hits, head = job_rca._signature_lines(log)
                naive_head = next(
                    (ln.strip()[:200] for ln in log.splitlines() if ln.strip()), "")
                self.assertEqual(head, naive_head)
                naive_hits = [ln.strip()[:500] for ln in log.splitlines()
                              if ln.strip() and any(s in ln for s in job_rca.MASKED_SIGNATURES)]
                self.assertEqual(hits, naive_hits)

    def test_snapshot_json_golden(self) -> None:
        state = {"schema_version": 1, "updated_at": 0.0, "jobs": [
            {"id": "job-0001", "label": "l", "priority": "P0",
             "assigned_host": None, "host_affinity": "any",
             "status": "queued", "rc": None, "started_at": None,
             "finished_at": None, "remote_log": None, "cmd": "echo hi"},
        ]}
        with tempfile.TemporaryDirectory() as tmp:
            sf = str(Path(tmp) / "q.json")
            Path(sf).write_text(json.dumps(state), encoding="utf-8")
            view = rq.snapshot(sf)
        self.assertEqual(
            json.dumps(view, indent=2, sort_keys=True),
            json.dumps({"counts": {"queued": 1, "running": 0, "done": 0,
                                   "failed": 0, "cancelled": 0},
                        "running": [], "queued": [view["queued"][0]],
                        "recent": []}, indent=2, sort_keys=True),
        )
        row = view["queued"][0]
        self.assertEqual(
            row, {"id": "job-0001", "label": "l", "priority": "P0",
                  "host": "any", "status": "queued", "rc": None,
                  "elapsed_s": None, "remote_log": None, "cmd": "echo hi"})

    def test_wrap_remote_cmd_carries_identity(self) -> None:
        job = {"id": "job-0042", "label": "lbl", "cmd": "make check",
               "timeout_s": 60, "remote_log": "/tmp/x.log",
               "quiet_on_success": False}
        wrapped = rq._wrap_remote_cmd(job, "/tmp/q.json")
        self.assertIn("id=job-0042", wrapped)
        self.assertIn("make check", wrapped)
        self.assertIn("REMOTE_QUEUE_DONE", wrapped)

    def test_summarize_golden(self) -> None:
        findings = [
            {"path": "a.hs", "line": 1, "rule": "partial", "name": "head",
             "message": "m"},
            {"path": "a.hs", "line": 2, "rule": "partial", "name": "head",
             "message": "m"},
            {"path": "b.hs", "line": 1, "rule": "catchall", "name": "_ ->",
             "message": "m"},
        ]
        summary = lint.summarize(findings)
        self.assertEqual(summary["total"], 3)
        self.assertEqual(summary["by_rule"], {"partial": 2, "catchall": 1})
        self.assertEqual(summary["top_files"], [("a.hs", 2), ("b.hs", 1)])
        self.assertEqual(summary["top_partials"], [("head", 2)])


if __name__ == "__main__":
    unittest.main(verbosity=2)
