# SPDX-License-Identifier: Apache-2.0
"""BATCH B3 PERFORMANCE SLICE triad (`perf/scripts-flagship-runs-b3`).

O(N) single-pass optimization of the flagship-runs Python tooling under
``scripts/`` with byte-identical CLI/JSON/HTML/Markdown outputs, zero
relaxed checks, and zero new flags:

- ``scripts/build_platform_installers_provenance.py``: ``build_docs``
  computes ``sbom_bundle_entries`` once (``bundle_entries``) instead of
  re-sorting per SPDX/flake/CycloneDX section.
- ``scripts/flagship_telemetry.py``: ``sanitized_env`` uses one
  precompiled ``_SECRET_ENV_RE`` alternation instead of seven substring
  probes per variable.
- ``scripts/jarhello_case_export.py``: precompiled ``_MODULE_DECL_RE``
  (was ``re.match`` inline per line); ``find_extra_collisions`` computes
  each docname once in a single pass (was two comprehensions).
- ``scripts/package_release_bundle.py``: ``_TARGETS_SET`` frozenset
  probe; ``collect_bundle`` sorts staged rows once; ``verify_codesign``
  binds each row's relpath/path once in a single pass.
- ``scripts/package_surface_scanner.py``: precompiled ``_NORM_KEY_RE`` /
  ``_LIST_SPLIT_RE`` / ``_WS_RUN_RE`` (were inline ``re.sub``/``re.split``
  per token/row/match).
- ``scripts/run_flagship_apps_ecosystem_real.py``: precompiled
  ``_SECRET_ENV_RE``; ``check_offline_only`` hoists bad-root prefixes and
  ``str(ROOT)``; ``_version_from_cabal_file`` lowers once per line.
- ``scripts/run_flagship_apps_matrix.py``: ``ghcup_resolve_plan`` parses
  each distinct version once via a memo (same cand-before-best evaluation
  order, so refusal strings are identical); ``shellcheck_lint_script``
  tracks ``used`` names in a set (was a list: O(A*U) probes).
- ``scripts/run_flagship_cardano_probe.py``: precompiled
  ``_SECRET_ENV_RE``; frozenset FFM mirrors; ``fork_choice`` is one
  dispatch pass (was two ``branches`` scans).
- ``scripts/run_flagship_real_builds.py``: precompiled ``_LIST_SPLIT_RE``
  and ``_SECRET_ENV_RE``; ``units_importing`` caches its per-module
  pattern; ``parse_apps`` probes ``_ALL_APPS_SET`` and dedups via a set.
- ``scripts/run_flagship_simplex_probe.py``: precompiled
  ``_SEED_TEXT_RE`` / ``_FFM_SYMBOL_RE`` / ``_SECRET_ENV_RE``; ``_SEEDS_SET``
  and ``_FFM_ALLOWLIST_SET`` frozenset probes.
- ``scripts/run_flagship_tools_real.py``: precompiled ``_SECRET_ENV_RE``;
  ``_parse_pins`` uses module-level ``_PINS_RE`` (was per-call compile).
- ``scripts/dashboard_chrome.py`` / ``scripts/verify_cabal_install_317.py``:
  audited, already O(N) (frozenset id probe; straight-line verifier);
  pinned by regression tests, no code change needed.

regression: exact previously-quadratic behaviors pinned — ghcup plan
selection/conflict/sha verdicts and malformed-version report order,
fork-choice winner order, SC2034 diagnostics, ``--app`` order/dedup/errors,
extra-collision duplicate preservation, cockpit nav refusal, cabal guard
missing-manifest error.

positive (+): valid inputs across every owned script (env scrubs, seed
economics/chain tips, seed/symbol allowlists, offline roots, cabal version
fields, pragma/cabal findings, pins triples, bundle naming, telemetry
records, nav pills, file hashing).

negative (-): malformed inputs fail closed deterministically — bad
versions, sha conflicts/mismatches, bad seeds/symbols, bad ``--main-is`` /
``--extra-module`` / ``--app`` / dashboard ids, tampered digests,
non-allowlisted symbols, unknown inputs — with the historical messages.

parity: golden byte-identical outputs (naive inline ``re`` vs hoisted
patterns, twin-comprehension vs single-pass collisions, double-scan vs
single-pass fork choice, per-call vs hoisted pins grammar, scrub
any-scan vs alternation).

scaling: O(N) proofs are deterministic operation counts, never wall
clock — ``re.compile`` calls during hot paths, version-parse counts,
docname evaluations, ``sbom_bundle_entries`` evaluations.
"""
from __future__ import annotations

import hashlib
import json
import os
import py_compile
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))

import build_platform_installers_provenance as prov
import dashboard_chrome as dc
import flagship_telemetry as tel
import jarhello_case_export as casex
import package_release_bundle as bundle
import package_surface_scanner as scan
import run_flagship_apps_ecosystem_real as eco
import run_flagship_apps_matrix as matrix
import run_flagship_cardano_probe as cardano
import run_flagship_real_builds as builds
import run_flagship_simplex_probe as simplex
import run_flagship_tools_real as tools
import verify_cabal_install_317 as cabal317

OWNED_SOURCES = [
    SCRIPTS / "build_platform_installers_provenance.py",
    SCRIPTS / "dashboard_chrome.py",
    SCRIPTS / "flagship_telemetry.py",
    SCRIPTS / "jarhello_case_export.py",
    SCRIPTS / "package_release_bundle.py",
    SCRIPTS / "package_surface_scanner.py",
    SCRIPTS / "run_flagship_apps_ecosystem_real.py",
    SCRIPTS / "run_flagship_apps_matrix.py",
    SCRIPTS / "run_flagship_cardano_probe.py",
    SCRIPTS / "run_flagship_real_builds.py",
    SCRIPTS / "run_flagship_simplex_probe.py",
    SCRIPTS / "run_flagship_tools_real.py",
    SCRIPTS / "verify_cabal_install_317.py",
]

OWNED_BASENAMES = {p.name for p in OWNED_SOURCES}

FROZEN_FLAGS = {
    "build_platform_installers_provenance.py": {
        "--commit", "--dir", "--dist-dir", "--expect-commit",
        "--verify", "--write",
    },
    "dashboard_chrome.py": set(),
    "flagship_telemetry.py": set(),
    "jarhello_case_export.py": {
        "--base-docs", "--docs-list", "--extra-module", "--extra-opt",
        "--fixture", "--frontend", "--ghc", "--ghc-internal-src",
        "--main-is", "--opt", "--out",
    },
    "package_release_bundle.py": {
        "--bundle-dir", "--collect", "--dist-dir", "--extra",
        "--targets", "--verify", "--version",
    },
    "package_surface_scanner.py": {"--json"},
    "run_flagship_apps_ecosystem_real.py": {"--check", "--workdir", "--write"},
    "run_flagship_apps_matrix.py": {"--check", "--json", "--report"},
    "run_flagship_cardano_probe.py": {"--check", "--json", "--seeds", "--work"},
    "run_flagship_real_builds.py": {
        "--app", "--check", "--json", "--no-builds", "--status",
    },
    "run_flagship_simplex_probe.py": {"--check", "--json"},
    "run_flagship_tools_real.py": {
        "--check", "--oracle-ghc", "--receipt", "--stock-ghc",
        "--tarball-dir",
    },
    "verify_cabal_install_317.py": set(),
}


def _add_argument_flags(source: str) -> set[str]:
    """Long flags declared via ``add_argument`` in a slice source."""
    return set(re.findall(r'add_argument\(\s*[\"\'](--[A-Za-z0-9_-]+)[\"\']',
                          source))


def _counting_wrapper(real):
    """Wrap ``real`` counting invocations; ``calls[0]`` is the count."""
    calls = [0]

    def wrap(*args, **kwargs):
        calls[0] += 1
        return real(*args, **kwargs)

    wrap.calls = calls  # type: ignore[attr-defined]
    return wrap


class SliceHygiene(unittest.TestCase):
    def test_all_owned_sources_compile(self) -> None:
        for src in OWNED_SOURCES:
            with self.subTest(source=src.name):
                self.assertTrue(src.is_file(), f"missing owned source {src}")
                py_compile.compile(str(src), doraise=True)

    def test_zero_new_flags(self) -> None:
        for src in OWNED_SOURCES:
            with self.subTest(source=src.name):
                self.assertEqual(
                    _add_argument_flags(src.read_text(encoding="utf-8")),
                    FROZEN_FLAGS[src.name],
                    src.name,
                )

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
                name = line[3:].strip().strip('"')
                self.assertIn(name, allowed, "unexpected dirty file: %s" % line)


def _naive_scrub(env: dict[str, str]) -> dict[str, str]:
    """Pre-optimization scrub: seven substring probes per variable."""
    subs = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD",
            "PRIVATE", "KEY", "AUTH")
    return {k: v for k, v in env.items()
            if not any(s in k.upper() for s in subs)}


class EnvScrubParity(unittest.TestCase):
    SCRUBS = (
        ("telemetry", tel.sanitized_env, tel._SECRET_ENV_SUBSTRINGS),
        ("matrix", matrix._sanitized_env, matrix._SECRET_ENV_SUBSTRINGS),
        ("cardano", cardano._sanitized_env, cardano._SECRET_SUBSTRINGS),
        ("builds", builds._sanitized_env, builds._SECRET_ENV_SUBSTRINGS),
        ("simplex", simplex._sanitized_env, simplex._SECRET_ENV_SUBSTRINGS),
        ("tools", tools._sanitized_env, tools._SECRET_ENV_SUBSTRINGS),
        ("ecosystem", eco.child_env, eco._SECRET_SUBSTRINGS),
    )

    ENV_FIXTURE = {
        "PATH": "/usr/bin:/bin",
        "HOME": "/root",
        "GITHUB_TOKEN": "sekrit",
        "MY_SECRET_KEY": "sekrit",
        "AWS_CREDENTIALS_FILE": "x",
        "DB_PASSWORD": "x",
        "PRIVATE_REGISTRY": "x",
        "AUTH_TOKEN": "x",
        "LC_ALL": "C",
        "EMPTY_OK": "",
        "lower_token": "case-folds-to-secret",
        "TOKENIZER": "contains-token-substring",
    }

    def test_precompiled_alternation_shape(self) -> None:
        mods = {"telemetry": tel, "matrix": matrix, "cardano": cardano,
                "builds": builds, "simplex": simplex, "tools": tools,
                "ecosystem": eco}
        for label, _fn, subs in self.SCRUBS:
            with self.subTest(label=label):
                mod = mods[label]
                self.assertIsInstance(mod._SECRET_ENV_RE, re.Pattern)
                self.assertEqual(mod._SECRET_ENV_RE.pattern, "|".join(subs))

    def test_scrub_parity_with_naive_any_scan(self) -> None:
        for label, fn, _subs in self.SCRUBS:
            with self.subTest(label=label):
                with mock.patch.dict(os.environ, self.ENV_FIXTURE, clear=True):
                    got = fn()
                want = _naive_scrub(dict(self.ENV_FIXTURE))
                want["LC_ALL"] = "C"
                want["TZ"] = "UTC"
                self.assertEqual(got, want)
                self.assertNotIn("GITHUB_TOKEN", got)
                self.assertNotIn("lower_token", got)
                self.assertNotIn("TOKENIZER", got)
                self.assertEqual(got["PATH"], "/usr/bin:/bin")

    def test_scrub_no_recompile_in_hot_path(self) -> None:
        real_compile = re.compile
        for label, fn, _subs in self.SCRUBS:
            with self.subTest(label=label):
                with mock.patch.dict(os.environ, self.ENV_FIXTURE, clear=True):
                    with mock.patch("re.compile",
                                    side_effect=real_compile) as comp:
                        fn()
                        self.assertEqual(comp.call_count, 0, label)


def _brute_ghcup_plan(
        index: list[tuple[str, str, str, str]]) -> list[tuple[str, str]]:
    """Pre-optimization reference: re-parses on every comparison."""
    groups: dict[str, list[tuple[str, str, str, str]]] = {}
    for entry in index:
        groups.setdefault(entry[0], []).append(entry)
    plan: list[tuple[str, str]] = []
    for name, entries in groups.items():
        best = entries[0]
        for cand in entries[1:]:
            c = matrix.ghcup_cmp_versions(
                matrix.ghcup_parse_version(cand[1]),
                matrix.ghcup_parse_version(best[1]))
            if c > 0:
                best = cand
        for cand in entries:
            if (matrix.ghcup_cmp_versions(
                    matrix.ghcup_parse_version(cand[1]),
                    matrix.ghcup_parse_version(best[1])) == 0
                    and cand[3] != best[3]):
                raise matrix.FrameError("sha-conflict: %s" % name)
        if matrix.ghcup_sha256hex(best[2]) != best[3]:
            raise matrix.FrameError("sha-mismatch: %s" % name)
        plan.append((name, best[1]))
    return plan


def _ghcup_entry(name: str, ver: str) -> tuple[str, str, str, str]:
    payload = ("%s-%s-payload" % (name, ver)).encode()
    return (name, ver, payload.decode(), hashlib.sha256(payload).hexdigest())


class GhcupPlanTriad(unittest.TestCase):
    def test_plan_regression_happy_path(self) -> None:
        index = [_ghcup_entry("ghc", "9.14.1"),
                 _ghcup_entry("ghc", "9.12.2"),
                 _ghcup_entry("cabal", "3.12.1.0")]
        self.assertEqual(matrix.ghcup_resolve_plan(index),
                         [("ghc", "9.14.1"), ("cabal", "3.12.1.0")])

    def test_plan_regression_sha_conflict(self) -> None:
        good = _ghcup_entry("ghc", "9.14.1")
        evil = ("ghc", "9.14.1", "tampered-payload", "0" * 63 + "1")
        with self.assertRaisesRegex(matrix.FrameError, r"^sha-conflict: ghc$"):
            matrix.ghcup_resolve_plan([good, evil])

    def test_plan_regression_sha_mismatch(self) -> None:
        entry = ("ghc", "9.14.1", "payload", "f" * 64)
        with self.assertRaisesRegex(matrix.FrameError, r"^sha-mismatch: ghc$"):
            matrix.ghcup_resolve_plan([entry])

    def test_plan_negative_bad_version(self) -> None:
        entry = ("ghc", "9", "payload", "f" * 64)
        with self.assertRaisesRegex(matrix.FrameError, r"^bad-version"):
            matrix.ghcup_resolve_plan([entry])

    def test_plan_regression_malformed_report_order(self) -> None:
        # Two malformed versions: the old code evaluated the candidate
        # before ``best`` on every comparison, so the second entry's
        # version is reported. The memo preserves that exact order.
        entries = [("ghc", "bogus-first", "p", "f" * 64),
                   ("ghc", "bogus-second", "p", "f" * 64)]
        with self.assertRaisesRegex(matrix.FrameError,
                                    r"^bad-version 'bogus-second'$"):
            matrix.ghcup_resolve_plan(entries)

    def test_plan_positive_prerelease_order(self) -> None:
        index = [_ghcup_entry("ghc", "9.14.1-rc1"),
                 _ghcup_entry("ghc", "9.14.1")]
        self.assertEqual(matrix.ghcup_resolve_plan(index),
                         [("ghc", "9.14.1")])

    def test_plan_parity_with_brute_force(self) -> None:
        import random
        rng = random.Random(20261206)
        versions = ["%d.%d.%d" % (rng.randint(8, 9), rng.randint(0, 14),
                                  rng.randint(0, 3)) for _ in range(30)]
        index = [_ghcup_entry(rng.choice(["ghc", "cabal", "hls"]), v)
                 for v in versions]
        self.assertEqual(matrix.ghcup_resolve_plan(index),
                         _brute_ghcup_plan(index))

    def test_plan_parity_conflict_with_brute_force(self) -> None:
        good = _ghcup_entry("ghc", "9.14.1")
        last = good[3][-1]
        evil = ("ghc", "9.14.1", "other",
                good[3][:-1] + ("0" if last != "0" else "1"))
        for fn in (matrix.ghcup_resolve_plan, _brute_ghcup_plan):
            with self.assertRaises(matrix.FrameError) as ctx:
                fn([good, evil])
            self.assertEqual(str(ctx.exception), "sha-conflict: ghc")

    def test_plan_scaling_one_parse_per_version(self) -> None:
        names = ["tool-%d" % (i % 4) for i in range(40)]
        index = [_ghcup_entry(n, "9.%d.%d" % (i // 4, i % 4)) for i, n in
                 enumerate(names)]
        real_parse = matrix.ghcup_parse_version
        wrapped = _counting_wrapper(real_parse)
        with mock.patch.object(matrix, "ghcup_parse_version", wrapped):
            matrix.ghcup_resolve_plan(index)
        distinct = {e[1] for e in index}
        self.assertEqual(wrapped.calls[0], len(distinct))


class ShellcheckTriad(unittest.TestCase):
    def test_used_names_tracked_in_set(self) -> None:
        import inspect
        src = inspect.getsource(matrix.shellcheck_lint_script)
        self.assertIn("used: set[str]", src)

    def test_positive_unused_assign_flagged(self) -> None:
        diags = matrix.shellcheck_lint_script(
            "t.sh", "foo=1\nbar=2\necho $foo\n")
        by_line = {(d["line"], d["code"]) for d in diags}
        self.assertIn((2, "SC2034"), by_line)
        self.assertNotIn((1, "SC2034"), by_line)

    def test_negative_used_assign_clean(self) -> None:
        diags = matrix.shellcheck_lint_script(
            "t.sh", "foo=1\necho ${foo}\n")
        self.assertEqual(
            [d for d in diags if d["code"] == "SC2034"], [])

    def test_regression_many_assigns_parity(self) -> None:
        lines = ["v%d=%d\n" % (i, i) for i in range(60)]
        lines += ["echo $v%d\n" % i for i in range(0, 60, 2)]
        diags = matrix.shellcheck_lint_script("bulk.sh", "".join(lines))
        flagged = sorted(d["line"] for d in diags if d["code"] == "SC2034")
        self.assertEqual(flagged, [2 * i for i in range(1, 31)])


class ParseAppsTriad(unittest.TestCase):
    def test_regression_identity_specs(self) -> None:
        self.assertEqual(builds.parse_apps(None), list(builds.ALL_APPS))
        self.assertEqual(builds.parse_apps("all"), list(builds.ALL_APPS))
        self.assertEqual(builds.parse_apps(""), list(builds.ALL_APPS))

    def test_positive_subset_order_and_dedup(self) -> None:
        self.assertEqual(
            builds.parse_apps("pandoc,cabal-install,pandoc"),
            ["pandoc", "cabal-install"])

    def test_negative_unknown_app(self) -> None:
        with self.assertRaisesRegex(ValueError,
                                    r"^unknown app\(s\): no-such-app$"):
            builds.parse_apps("pandoc,no-such-app")

    def test_set_mirror_shape(self) -> None:
        self.assertIsInstance(builds._ALL_APPS_SET, frozenset)
        self.assertEqual(set(builds._ALL_APPS_SET), set(builds.ALL_APPS))


class CardanoForkTriad(unittest.TestCase):
    def test_regression_canonical_wins(self) -> None:
        branches = {"forked": b"f" * 32, "canonical": b"c" * 32,
                    "replayed": b"c" * 32}
        self.assertEqual(cardano.fork_choice(b"c" * 32, branches), "canonical")

    def test_regression_first_fallback_wins(self) -> None:
        branches = {"alpha": b"x" * 32, "beta": b"x" * 32}
        self.assertEqual(cardano.fork_choice(b"x" * 32, branches), "alpha")

    def test_negative_no_convergence(self) -> None:
        branches = {"canonical": b"a" * 32, "forked": b"b" * 32}
        self.assertEqual(cardano.fork_choice(b"z" * 32, branches),
                         "no-convergence")

    def test_parity_with_double_scan_oracle(self) -> None:
        tips = [bytes([i]) * 32 for i in range(6)]
        cases = [
            (tips[0], {"canonical": tips[0], "a": tips[1], "b": tips[0]}),
            (tips[2], {"a": tips[2], "canonical": tips[3]}),
            (tips[4], {"a": tips[4], "b": tips[4]}),
            (tips[5], {"canonical": tips[0]}),
            (tips[1], {}),
        ]
        for canonical_tip, branches in cases:
            with self.subTest(branches=list(branches)):
                first = next(
                    (label for label, tip in branches.items()
                     if tip == canonical_tip and label == "canonical"),
                    None)
                if first is not None:
                    want = first
                else:
                    want = next(
                        (label for label, tip in branches.items()
                         if tip == canonical_tip), "no-convergence")
                self.assertEqual(cardano.fork_choice(canonical_tip, branches),
                                 want)

    def test_ffm_verdicts(self) -> None:
        self.assertEqual(cardano.ffm_symbol_verdict("libsodium-vrf"),
                         "allowlisted")
        self.assertEqual(cardano.ffm_symbol_verdict("libsecp256k1"),
                         "allowlisted")
        self.assertEqual(cardano.ffm_symbol_verdict("libblst"), "allowlisted")
        self.assertEqual(cardano.ffm_symbol_verdict("iomux"), "pure-haskell")
        self.assertEqual(cardano.ffm_symbol_verdict("lmdb"),
                         "refused-profile")
        self.assertEqual(cardano.ffm_symbol_verdict("libc"),
                         "refused-unknown")
        self.assertEqual(cardano.ffm_symbol_verdict(""), "refused-unknown")
        self.assertEqual(cardano.ffm_symbol_verdict(None), "refused-unknown")

    def test_ffm_sets_are_frozensets(self) -> None:
        self.assertIsInstance(cardano._FFM_CRYPTO_ALLOWLIST_SET, frozenset)
        self.assertIsInstance(cardano._FFM_CRYPTO_REFUSED_SET, frozenset)
        self.assertIsInstance(cardano._FFM_PURE_HASKELL_SET, frozenset)

    def test_chain_tip_deterministic(self) -> None:
        first = cardano.chain_tip(7)
        second = cardano.chain_tip(7)
        self.assertEqual(first, second)
        tip, final, applied = first
        self.assertEqual(applied, cardano.SLOTS)
        self.assertEqual(len(tip), 32)
        out = cardano.expected_stdout(7)
        self.assertTrue(out.startswith(b"cardano-kernel ok seed=7 "))
        self.assertIn(("lovelace=%d" % final).encode(), out)


class SimplexSeedTriad(unittest.TestCase):
    def test_positive_pinned_seeds(self) -> None:
        for seed in (7, 42, 1337):
            self.assertEqual(simplex.parse_seed_text(str(seed)), seed)

    def test_negative_unpinned_seed(self) -> None:
        with self.assertRaisesRegex(ValueError, r"^seed: unpinned seed 8 "):
            simplex.parse_seed_text("8")

    def test_negative_bad_texts(self) -> None:
        for bad in ("", "-1", "4.5", "0x10", "seven"):
            with self.subTest(bad=bad):
                with self.assertRaises(ValueError):
                    simplex.parse_seed_text(bad)

    def test_seed_regex_parity_ascii_only(self) -> None:
        # ``[0-9]`` is ASCII-only: unicode digits refuse identically.
        for text in ("123", "007", "１２３", "١٢٣"):
            with self.subTest(text=text):
                naive = re.fullmatch(r"[0-9]+", text) is not None
                self.assertEqual(
                    simplex._SEED_TEXT_RE.fullmatch(text) is not None, naive)

    def test_ffm_allowlist_positive(self) -> None:
        for sym in simplex.FFM_ALLOWLIST:
            self.assertTrue(simplex.ffm_symbol_allowed(sym))

    def test_ffm_allowlist_negative(self) -> None:
        for evil in ("crypto_pwn", "", "sqlite3_open_v2;rm", "system",
                     "malloc", "memcpy", "open", "read", "1abc", "a-b"):
            self.assertFalse(simplex.ffm_symbol_allowed(evil), evil)

    def test_sets_are_frozensets(self) -> None:
        self.assertIsInstance(simplex._SEEDS_SET, frozenset)
        self.assertEqual(set(simplex._SEEDS_SET), set(simplex.SEEDS))
        self.assertIsInstance(simplex._FFM_ALLOWLIST_SET, frozenset)


class JarhelloTriad(unittest.TestCase):
    def test_module_decl_parity_with_inline_match(self) -> None:
        lines = ["module Main where", "module Foo.Bar (x) where",
                 "  module  Spaced  where", "-- module Commented where",
                 "{-# LANGUAGE X #-}", "module bad-mod where", "x = 1"]
        for line in lines:
            with self.subTest(line=line):
                s = line.strip()
                if not s or s.startswith("--") or s.startswith("{-#"):
                    continue
                naive = re.match(r"module\s+([A-Za-z][A-Za-z0-9_.']*)\b", s)
                got = casex._MODULE_DECL_RE.match(s)
                self.assertEqual(
                    None if got is None else got.group(1),
                    None if naive is None else naive.group(1))

    def test_module_decl_precompiled(self) -> None:
        self.assertIsInstance(casex._MODULE_DECL_RE, re.Pattern)

    def test_collisions_regression_duplicates_preserved(self) -> None:
        hits = casex.find_extra_collisions(
            ["A.jstg.json", "B.jstg.json"], ["C.jstg.json"],
            ["A", "A", "C", "Z"])
        self.assertEqual(hits["base"], ["A.jstg.json", "A.jstg.json"])
        self.assertEqual(hits["case"], ["C.jstg.json"])

    def test_collisions_parity_with_twin_comprehension(self) -> None:
        base = ["M%d.jstg.json" % i for i in range(25)]
        case = ["N%d.jstg.json" % i for i in range(25)]
        mods = ["M%d" % (i % 30) for i in range(60)] + ["N3", "N3", "Qx"]
        base_set, case_set = set(base), set(case)
        want_base = sorted(
            [d for m in mods for d in [casex.extra_module_docname(m)]
             if d in base_set], key=casex.c_sort_key)
        want_case = sorted(
            [d for m in mods for d in [casex.extra_module_docname(m)]
             if d in case_set], key=casex.c_sort_key)
        got = casex.find_extra_collisions(base, case, mods)
        self.assertEqual(got, {"base": want_base, "case": want_case})

    def test_collisions_scaling_single_docname_eval(self) -> None:
        mods = ["M%d" % i for i in range(50)]
        real = casex.extra_module_docname
        wrapped = _counting_wrapper(real)
        with mock.patch.object(casex, "extra_module_docname", wrapped):
            casex.find_extra_collisions([], [], mods)
        self.assertEqual(wrapped.calls[0], len(mods))

    def test_positive_parse_main_is(self) -> None:
        self.assertEqual(casex.parse_main_is("Foo.Bar.fn"), ("Foo.Bar", "fn"))

    def test_negative_parse_main_is(self) -> None:
        for bad in ("foo.fn", "Foo.", ".fn", "Foo.Bar.", ""):
            with self.subTest(bad=bad):
                with self.assertRaises(casex.UsageError):
                    casex.parse_main_is(bad)

    def test_negative_duplicate_extra_module(self) -> None:
        with self.assertRaises(casex.UsageError):
            casex.validate_extra_modules(["A.B", "A.B"])

    def test_negative_bad_extra_module(self) -> None:
        with self.assertRaises(casex.UsageError):
            casex.validate_extra_modules(["not-a-module!"])

    def test_positive_validate_extra_modules_sorted(self) -> None:
        self.assertEqual(casex.validate_extra_modules(["B.A", "A.B"]),
                         ["A.B", "B.A"])


class ScannerTriad(unittest.TestCase):
    SAMPLE_HS = (
        "{-# LANGUAGE TemplateHaskell #-}\n"
        "module M where\n"
        "import Language.Haskell.TH\n"
        "foreign import ccall foo :: Int -> IO Int\n"
        "x = $(bar 1)\n"
    )
    SAMPLE_CABAL = (
        "library\n"
        "  default-extensions: TemplateHaskell,  CPP\n"
        "  c-sources: cbits/foo.c\n"
        "  asm-sources: asm/bar.s\n"
        "  cmm-sources: Cmm/Baz.cmm\n"
    )

    def test_precompiled_shapes(self) -> None:
        for attr, pat in (("_NORM_KEY_RE", r"[\s_-]+"),
                          ("_LIST_SPLIT_RE", r"[,\s]+"),
                          ("_WS_RUN_RE", r"\s+")):
            with self.subTest(attr=attr):
                compiled = getattr(scan, attr)
                self.assertIsInstance(compiled, re.Pattern)
                self.assertEqual(compiled.pattern, pat)

    def test_positive_haskell_findings(self) -> None:
        findings = scan.scan_source_text("M.hs", self.SAMPLE_HS)
        surfaces = {f["surface"] for f in findings}
        self.assertIn("template_haskell", surfaces)
        self.assertIn("ordinary_ffi", surfaces)
        self.assertEqual(findings, sorted(
            findings, key=lambda f: (f["file"], f["line"], f["surface"],
                                     f["match"])))

    def test_positive_cabal_findings(self) -> None:
        findings = scan.scan_source_text("p.cabal", self.SAMPLE_CABAL)
        surfaces = {f["surface"] for f in findings}
        self.assertIn("template_haskell", surfaces)
        self.assertIn("ordinary_ffi", surfaces)
        self.assertIn("inline_or_external_asm", surfaces)
        self.assertIn("handwritten_cmm", surfaces)

    def test_parity_normalizer_with_inline_sub(self) -> None:
        tokens = ["TemplateHaskell", "ForeignFunctionInterface",
                  "GHC2021-x", "  spaced name  ", "a_b-c d"]
        for token in tokens:
            with self.subTest(token=token):
                name = token.strip().strip("\"'")
                self.assertEqual(scan._NORM_KEY_RE.sub("", name).lower(),
                                 re.sub(r"[\s_-]+", "", name).lower())

    def test_parity_splitter_with_inline_split(self) -> None:
        values = ["a, b  c", " x", "a,,b", "", "TemplateHaskell, CPP"]
        for value in values:
            with self.subTest(value=value):
                self.assertEqual(scan._LIST_SPLIT_RE.split(value),
                                 re.split(r"[,\s]+", value))

    def test_no_recompile_in_scan_hot_path(self) -> None:
        real_compile = re.compile
        with mock.patch("re.compile", side_effect=real_compile) as comp:
            scan.scan_source_text("M.hs", self.SAMPLE_HS)
            scan.scan_source_text("p.cabal", self.SAMPLE_CABAL)
            self.assertEqual(comp.call_count, 0)


class RealBuildsHelpersTriad(unittest.TestCase):
    def test_split_cabal_list_positive(self) -> None:
        self.assertEqual(builds.split_cabal_list("a, b  c,, "), ["a", "b", "c"])
        self.assertEqual(builds.split_cabal_list(""), [])

    def test_split_cabal_list_parity_with_inline(self) -> None:
        for value in ("a,b c", "  x  ", "A,  B\tC", ""):
            self.assertEqual(
                builds.split_cabal_list(value),
                [t for t in re.split(r"[,\s]+", value.strip()) if t])

    def test_split_no_recompile(self) -> None:
        real_compile = re.compile
        with mock.patch("re.compile", side_effect=real_compile) as comp:
            builds.split_cabal_list("a, b, c")
            self.assertEqual(comp.call_count, 0)

    def test_units_importing_cache(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            unit = Path(td) / "A.hs"
            unit.write_text("module A where\nimport Paths_pkg\n",
                            encoding="utf-8")
            other = Path(td) / "B.hs"
            other.write_text("module B where\n", encoding="utf-8")
            units = [unit, other]
            builds._UNITS_IMPORTING_RES.clear()
            try:
                self.assertEqual(builds.units_importing(units, "Paths_pkg"),
                                 [unit])
                self.assertIn("Paths_pkg", builds._UNITS_IMPORTING_RES)
                before = len(builds._UNITS_IMPORTING_RES)
                self.assertEqual(builds.units_importing(units, "Paths_pkg"),
                                 [unit])
                self.assertEqual(len(builds._UNITS_IMPORTING_RES), before)
            finally:
                builds._UNITS_IMPORTING_RES.clear()

    def test_units_importing_negative_missing(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            unit = Path(td) / "A.hs"
            unit.write_text("module A where\n", encoding="utf-8")
            builds._UNITS_IMPORTING_RES.clear()
            try:
                self.assertEqual(builds.units_importing([unit], "Paths_pkg"),
                                 [])
            finally:
                builds._UNITS_IMPORTING_RES.clear()


class ToolsPinsTriad(unittest.TestCase):
    PINS_TEXT = (
        '{ "cabal-install-3.12.1.0" = fetchurl '
        '{ url = "https://hackage/x.tar.gz"; sha256 = "aaaa"; }; }\n'
    )

    def test_pins_precompiled(self) -> None:
        self.assertIsInstance(tools._PINS_RE, re.Pattern)

    def test_pins_positive(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            pins = Path(td) / "pins.nix"
            pins.write_text(self.PINS_TEXT, encoding="utf-8")
            got = tools._parse_pins(pins)
        self.assertIn("cabal-install-3.12.1.0", got)
        self.assertEqual(got["cabal-install-3.12.1.0"]["url"],
                         "https://hackage/x.tar.gz")

    def test_pins_parity_with_inline_compile(self) -> None:
        naive = re.compile(
            r'"([^"]+)"\s*=\s*fetchurl\s*\{\s*url\s*=\s*"([^"]+)"\s*;\s*'
            r'sha256\s*=\s*"([^"]+)"\s*;\s*\}', re.DOTALL)
        self.assertEqual(tools._PINS_RE.findall(self.PINS_TEXT),
                         naive.findall(self.PINS_TEXT))

    def test_pins_no_recompile(self) -> None:
        real_compile = re.compile
        with tempfile.TemporaryDirectory() as td:
            pins = Path(td) / "pins.nix"
            pins.write_text(self.PINS_TEXT, encoding="utf-8")
            with mock.patch("re.compile", side_effect=real_compile) as comp:
                tools._parse_pins(pins)
                self.assertEqual(comp.call_count, 0)

    def test_targets_set_shape(self) -> None:
        self.assertIsInstance(bundle._TARGETS_SET, frozenset)
        self.assertEqual(set(bundle._TARGETS_SET), set(bundle.TARGETS))


class EcosystemTriad(unittest.TestCase):
    def test_offline_positive_repo_roots(self) -> None:
        rec = eco.check_offline_only({"scripts": str(ROOT / "scripts")})
        self.assertTrue(rec["ok"], rec)
        self.assertEqual(rec["violations"], [])
        self.assertEqual(rec["roots"], sorted(rec["roots"]))

    def test_offline_negative_bad_root(self) -> None:
        rec = eco.check_offline_only({"tool": "/opt/homebrew/bin/ghc"})
        self.assertFalse(rec["ok"])
        self.assertTrue(any(r.startswith("non-nix-root:") for r in
                            rec["violations"]), rec)

    def test_offline_negative_outside_store(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            outside = Path(td) / "tool"
            outside.write_text("x", encoding="utf-8")
            rec = eco.check_offline_only({"tool": str(outside)})
            self.assertFalse(rec["ok"])
            self.assertTrue(any(r.startswith("non-nix-input:") for r in
                                rec["violations"]), rec)

    def test_offline_dedup_and_sorted(self) -> None:
        rec = eco.check_offline_only(
            {"a": str(ROOT / "scripts"), "b": str(ROOT / "scripts")})
        self.assertTrue(rec["ok"], rec)
        self.assertEqual(len(rec["roots"]), 1)

    def test_cabal_version_positive(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            cabal = Path(td) / "p.cabal"
            cabal.write_text("cabal-version: 3.0\nname: p\nversion: 1.2.3\n",
                             encoding="utf-8")
            self.assertEqual(eco._version_from_cabal_file(cabal, [0]),
                             [1, 2, 3])

    def test_cabal_version_negative_malformed(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            cabal = Path(td) / "p.cabal"
            cabal.write_text("version: not-a-version\n", encoding="utf-8")
            self.assertEqual(eco._version_from_cabal_file(cabal, [9]), [9])


class BundleCodesignTriad(unittest.TestCase):
    MACHO_MAGIC = b"\xcf\xfa\xed\xfe" + b"\x00" * 28

    def _staged(self, tmp: Path) -> Path:
        exe = tmp / "tool"
        exe.write_bytes(self.MACHO_MAGIC)
        return tmp

    def test_codesign_subject_parity_single_pass(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            self._staged(tmp)
            (tmp / "plain.txt").write_text("x", encoding="utf-8")
            manifest = {"artifacts": [
                {"relpath": "tool"},
                {"relpath": "plain.txt"},
                {"relpath": "missing"},
            ]}
            rows = manifest["artifacts"]
            want = sorted(
                row.get("relpath", "") for row in rows
                if (tmp / row.get("relpath", "")).is_file()
                and bundle.is_macho(tmp / row.get("relpath", "")))
            self.assertEqual(want, ["tool"])
            errors: list = []
            notes: list = []
            with mock.patch.object(bundle.shutil, "which", return_value=None):
                bundle.verify_codesign(tmp, manifest, errors, notes)
            self.assertEqual(errors, [])
            self.assertTrue(any("tool" in n for n in notes), notes)

    def test_archive_name_and_target(self) -> None:
        name = bundle.archive_name("0.1.0", "darwin-arm64")
        self.assertTrue(name.startswith("ghc-jvm-0.1.0-darwin-arm64"))
        self.assertIn("darwin-arm64", bundle.target_of_archive(name, "0.1.0"))


class ProvenanceEntriesTriad(unittest.TestCase):
    def test_bundle_entries_sorted(self) -> None:
        digests = {"b-2.tar.gz": "d2", "a-1.tar.gz": "d1"}
        self.assertEqual(prov.sbom_bundle_entries(digests),
                         [("a-1.tar.gz", "d1"), ("b-2.tar.gz", "d2")])
        self.assertEqual(prov.sbom_bundle_entries(None), [])
        self.assertEqual(prov.sbom_bundle_entries({}), [])

    def test_build_docs_evaluates_entries_once(self) -> None:
        real = prov.sbom_bundle_entries
        wrapped = _counting_wrapper(real)
        with mock.patch.object(prov, "sbom_bundle_entries", wrapped):
            docs = prov.build_docs("0" * 40, {"x.tar.gz": "d" * 64})
        self.assertEqual(wrapped.calls[0], 1)
        self.assertTrue(docs)

    def test_audit_prefix_leaks(self) -> None:
        self.assertEqual(
            prov.audit_doc_prefix_leaks({"a.txt": "clean content\n"}), [])
        errors = prov.audit_doc_prefix_leaks(
            {"a.txt": "prefix /tmp/build-leak staged\n"})
        self.assertEqual(len(errors), 1)
        self.assertIn("/tmp/", errors[0])


class TelemetryCabalDashboardTriad(unittest.TestCase):
    def test_empty_telemetry_shape(self) -> None:
        rec = tel.empty_telemetry()
        self.assertEqual(rec["samples"], [])
        self.assertIsNone(rec["wall_seconds"])
        self.assertIsNone(rec["peak_rss_mb"])
        self.assertEqual(rec["reason"], "not-yet-run")

    def test_validate_telemetry_positive(self) -> None:
        rec = tel.empty_telemetry()
        rec.update({"wall_seconds": 1.0, "peak_rss_mb": 2.0,
                    "avg_cpu_pct": 3.0, "peak_cpu_pct": 4.0,
                    "samples": [{"t": 0.0, "rss_mb": 1.0, "cpu_pct": 1.0}]})
        self.assertEqual(tel.validate_telemetry(rec), [])

    def test_validate_telemetry_negative(self) -> None:
        self.assertTrue(tel.validate_telemetry({"wall_seconds": "x"}))

    def test_cabal_missing_manifest(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            missing = Path(td) / "manifest.json"
            errors = cabal317.verify(manifest_path=missing)
            self.assertEqual(errors, ["missing artifact manifest %s" % missing])

    def test_cabal_file_helpers(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            blob = Path(td) / "blob.bin"
            blob.write_bytes(b"abc" * 1000)
            self.assertEqual(cabal317.sha256_file(blob),
                             hashlib.sha256(b"abc" * 1000).hexdigest())
            doc = Path(td) / "doc.json"
            doc.write_text(json.dumps({"a": 1}), encoding="utf-8")
            self.assertEqual(cabal317.load_json(doc), {"a": 1})

    def test_dashboard_unknown_id_refuses(self) -> None:
        with self.assertRaisesRegex(ValueError, r"^unknown dashboard id"):
            dc.render_cockpit_nav("no-such-page")

    def test_dashboard_pills_shape(self) -> None:
        from dashboard_chrome import DASHBOARD_PAGES
        first_id = DASHBOARD_PAGES[0][0]
        html = dc.render_cockpit_nav(first_id)
        self.assertIn('aria-current="page"', html)
        self.assertEqual(html.count('class="nav-pill active"'), 1)


if __name__ == "__main__":
    unittest.main()
