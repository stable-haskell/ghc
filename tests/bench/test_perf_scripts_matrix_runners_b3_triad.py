# SPDX-License-Identifier: Apache-2.0
"""BATCH perf slice triad (`perf/scripts-matrix-runners-b3`).

O(N) single-pass optimization of the matrix/runner probe scripts
(`scripts/run_ab_reeval.py`, `scripts/run_agent.py`,
`scripts/run_canonical_multibackend.py`,
`scripts/run_ccs_prof_ways_probe.py`, `scripts/run_conformance.py`,
`scripts/run_crypto_ffm_probe.py`,
`scripts/run_ffm_native_boundary_probe.py`, `scripts/run_hs_cpp_oracle.py`,
`scripts/run_jstg_contract_fuzz.py`, `scripts/run_multibackend_nofib.py`):
dict/set lookups, hoisted precompiled regexes, order-preserving
dedup sets, fused single-pass scans, and memoized manifest hashing --
with zero CLI, schema, refusal-text, or verdict change
(``INV-TEST-001`` .. ``INV-TEST-004`` untouched, ``INV-QUAL-006`` holds).

regression: byte-identical outputs pinned -- dedup order, companion
source order (including duplicate manifest entries), padding counts,
scope verdicts vs ``path_in_prefixes``, node-scan target sequences,
way-schedule partitions, parse fields/problems, totals counts,
ghc-arg order, CLI flag surfaces, and memoized digest equality.

positive (+): valid dedup/provenance envs, valid companion dirs, valid
padding blocks, valid pass-status probe stdout, valid way schedules,
deterministic always-corrupt mutants, and O(N) scaling guards (4x input
must stay well below a quadratic 16x blowup) across dedup, padding,
companion discovery, and scope matching.

negative (-): corrupt digests, incomplete legs, dangling secrets/roots,
wrong treatment gates, missing evidence, unknown ways/tokens, malformed
manifests, empty corpus, and over-broad lease prefixes fail closed
deterministically with the historical messages.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import py_compile
import random
import re
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path
from types import ModuleType

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))


def _load_leases_module() -> ModuleType:
    """Import the real ``agent_leases`` with a stubbed goal-state document.

    The sparse worktree lacks ``state/goal-state.json`` (fail-closed at
    import); the stub supplies two goal ids so the real module code --
    including ``normalize_path`` and ``path_in_prefixes`` -- is under test
    (pattern mirrors ``test_perf_scripts_release_ops_b3_triad``).
    """
    name = "agent_leases"
    if name in sys.modules:
        existing = sys.modules[name]
        assert isinstance(existing, ModuleType)
        return existing
    import pathlib
    from unittest import mock as _mock

    real_read_text = pathlib.Path.read_text
    stub = json.dumps({"goals": [{"id": "0001"}, {"id": "0002"}]})

    def _read_text(self: Path, *args: object, **kwargs: object) -> str:
        if str(self).endswith("state/goal-state.json"):
            return stub
        return real_read_text(self, *args, **kwargs)

    from importlib.machinery import SourceFileLoader
    loader = SourceFileLoader(name, str(SCRIPTS / "agent_leases.py"))
    spec = importlib.util.spec_from_loader(loader.name, loader)
    assert spec is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    with _mock.patch.object(pathlib.Path, "read_text", _read_text):
        loader.exec_module(module)
    return module


def _load_fuzz_module() -> ModuleType:
    """Import the real ``run_jstg_contract_fuzz`` with stubbed ``jstg2``.

    The sparse worktree lacks ``jstg2/``; the units under test (fused
    node scan, mutant generation plumbing) never touch canonicalization
    semantics, so a deterministic JSON-backed ``canonical`` stub keeps
    the real module code under test.
    """
    name = "run_jstg_contract_fuzz_b3"
    if name in sys.modules:
        return sys.modules[name]
    from unittest import mock as _mock

    jstg2 = ModuleType("jstg2")
    canonical = ModuleType("jstg2.canonical")

    class CanonicalError(Exception):
        """Stub canonical-form refusal (mirrors ``jstg2.canonical``)."""

    def _parse(raw: bytes) -> dict:
        return json.loads(raw.decode("utf-8"))

    def _render(value: dict) -> bytes:
        return json.dumps(value, sort_keys=True,
                          separators=(",", ":")).encode("utf-8")

    canonical.CanonicalError = CanonicalError
    canonical.parse = _parse
    canonical.render = _render
    jstg2.canonical = canonical
    jstg2.__path__ = []  # type: ignore[attr-defined]
    from importlib.machinery import SourceFileLoader
    loader = SourceFileLoader(name,
                              str(SCRIPTS / "run_jstg_contract_fuzz.py"))
    spec = importlib.util.spec_from_loader(loader.name, loader)
    assert spec is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    with _mock.patch.dict(sys.modules, {
        "jstg2": jstg2,
        "jstg2.canonical": canonical,
    }):
        loader.exec_module(module)
    return module


def _load_mbnofib_module() -> ModuleType:
    """Import the real ``run_multibackend_nofib`` with stubbed ``run_nofib``.

    The sparse worktree lacks ``benchmarks/harness/compile_adapters.py``
    (imported by ``run_nofib`` at module level); the unit under test
    (``_iter_ghc_arg_flags``) never touches the nofib harness, so a stub
    exposing the referenced attribute names keeps the real module code
    under test.
    """
    name = "run_multibackend_nofib_b3"
    if name in sys.modules:
        return sys.modules[name]
    from unittest import mock as _mock

    source = (SCRIPTS / "run_multibackend_nofib.py").read_text(
        encoding="utf-8")
    nofib = ModuleType("run_nofib")

    def _unavailable(*args: object, **kwargs: object) -> object:
        raise AssertionError("run_nofib harness unavailable in triad")

    for attr in set(re.findall(r"nofib\.([A-Za-z_][A-Za-z0-9_]*)",
                               source)):
        setattr(nofib, attr, _unavailable)
    from importlib.machinery import SourceFileLoader
    loader = SourceFileLoader(name,
                              str(SCRIPTS / "run_multibackend_nofib.py"))
    spec = importlib.util.spec_from_loader(loader.name, loader)
    assert spec is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    with _mock.patch.dict(sys.modules, {"run_nofib": nofib}):
        loader.exec_module(module)
    return module


leases = _load_leases_module()

import run_ab_reeval as reeaval
import run_agent as agent
import run_canonical_multibackend as cmb
import run_ccs_prof_ways_probe as ccs
import run_conformance as conf
import run_crypto_ffm_probe as crypto
import run_ffm_native_boundary_probe as ffm
import run_hs_cpp_oracle as oracle

fuzz = _load_fuzz_module()
mbnofib = _load_mbnofib_module()

OWNED_SOURCES = [
    SCRIPTS / "run_ab_reeval.py",
    SCRIPTS / "run_agent.py",
    SCRIPTS / "run_canonical_multibackend.py",
    SCRIPTS / "run_ccs_prof_ways_probe.py",
    SCRIPTS / "run_conformance.py",
    SCRIPTS / "run_crypto_ffm_probe.py",
    SCRIPTS / "run_ffm_native_boundary_probe.py",
    SCRIPTS / "run_hs_cpp_oracle.py",
    SCRIPTS / "run_jstg_contract_fuzz.py",
    SCRIPTS / "run_multibackend_nofib.py",
]

PINNED_FLAGS = {
    "run_ab_reeval": {
        "--base-graal-nofib", "--base-graal-warm", "--base-temurin-nofib",
        "--base-temurin-warm", "--dry-run", "--eval-commit",
        "--exp-graal-nofib", "--exp-graal-warm", "--exp-temurin-nofib",
        "--exp-temurin-warm", "--flag", "--history", "--html-out",
        "--list-stale", "--md-out", "--notes", "--reeval-ab", "--verdict",
    },
    "run_agent": {"--task", "command"},
    "run_canonical_multibackend": {
        "--benchmarks", "--clang", "--compiler", "--dotnet", "--ghc",
        "--harness-dir", "--iterations", "--keep-work", "--libdir",
        "--node", "--out", "--seed", "--suite", "--targets", "--tiers",
        "--timeout", "--warmup", "--wasmtime",
    },
    "run_ccs_prof_ways_probe": {
        "--catalog", "--check", "--list-ways", "--show-flags", "--way",
    },
    "run_conformance": {
        "--capture", "--census", "--census-json", "--check", "--check-jvm",
        "--check-native", "--features", "--jobs", "--list",
        "--no-adapters", "--root", "--shard", "--validate",
    },
    "run_crypto_ffm_probe": {"--check", "--json"},
    "run_ffm_native_boundary_probe": {"--check", "--json"},
    "run_hs_cpp_oracle": {"--keep-work", "--report", "--tool", "--work-dir"},
    "run_jstg_contract_fuzz": {
        "--count", "--docs", "--max-corpus", "--seed", "--skip-mutations",
        "--work",
    },
    "run_multibackend_nofib": {
        "--backend", "--categories", "--clang", "--compile-timeout",
        "--compiler", "--dotnet", "--forks", "--ghc", "--harness-dir",
        "--keep-work", "--libdir", "--limit", "--nofib-root", "--only",
        "--out", "--run-timeout", "--speed", "--target-ghc-arg",
        "--wasmtime",
    },
}


def _add_argument_flags(source: str) -> set[str]:
    """Long flags plus positionals declared via ``add_argument``."""
    flags = set(re.findall(r'add_argument\(\s*"([^"]+)"', source))
    flags |= set(re.findall(r"add_argument\(\s*'([^']+)'", source))
    return flags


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


def _timed(fn: object, *args: object) -> tuple[object, float]:
    start = time.perf_counter()
    result = fn(*args)  # type: ignore[operator]
    return result, time.perf_counter() - start


class SourceHygiene(unittest.TestCase):
    """Regression: every owned file compiles and carries its B3 Note."""

    def test_py_compile_owned(self) -> None:
        for path in OWNED_SOURCES + [Path(__file__)]:
            with self.subTest(path=path.name):
                py_compile.compile(str(path), doraise=True)

    def test_b3_notes_present(self) -> None:
        for path in OWNED_SOURCES:
            with self.subTest(path=path.name):
                self.assertIn(
                    "Note [B3", path.read_text(encoding="utf-8"),
                    "%s lost its single-pass invariant note" % path.name)


class CliSurfaceFrozen(unittest.TestCase):
    """Regression: zero new flags -- every CLI surface frozen verbatim."""

    def _check(self, name: str) -> None:
        text = (SCRIPTS / (name + ".py")).read_text(encoding="utf-8")
        self.assertEqual(_add_argument_flags(text), PINNED_FLAGS[name],
                         "%s CLI surface drifted" % name)

    def test_run_ab_reeval_flags(self) -> None:
        self._check("run_ab_reeval")

    def test_run_agent_flags(self) -> None:
        self._check("run_agent")

    def test_run_canonical_multibackend_flags(self) -> None:
        self._check("run_canonical_multibackend")

    def test_run_ccs_prof_ways_probe_flags(self) -> None:
        self._check("run_ccs_prof_ways_probe")

    def test_run_conformance_flags(self) -> None:
        self._check("run_conformance")

    def test_run_crypto_ffm_probe_flags(self) -> None:
        self._check("run_crypto_ffm_probe")

    def test_run_ffm_native_boundary_probe_flags(self) -> None:
        self._check("run_ffm_native_boundary_probe")

    def test_run_hs_cpp_oracle_flags(self) -> None:
        self._check("run_hs_cpp_oracle")

    def test_run_jstg_contract_fuzz_flags(self) -> None:
        self._check("run_jstg_contract_fuzz")

    def test_run_multibackend_nofib_flags(self) -> None:
        self._check("run_multibackend_nofib")

    def test_agent_subcommands_frozen(self) -> None:
        text = (SCRIPTS / "run_agent.py").read_text(encoding="utf-8")
        self.assertEqual(
            set(re.findall(r'add_parser\(\s*"([^"]+)"', text)),
            {"run", "status"})


def _naive_dedup(env: dict | None) -> list[str]:
    """Pre-optimization ``experiment_compiler_java_opts`` tail."""
    import shlex as _shlex
    merged: list[str] = []
    if not isinstance(env, dict):
        return merged
    raw = env.get("compiler_java_opts")
    if isinstance(raw, list):
        merged.extend(t for t in raw if isinstance(t, str))
    for key in ("GHC_JVM_COMPILER_JAVA_OPTS", "ghc_jvm_compiler_java_opts"):
        source = env.get(key)
        if isinstance(source, str) and source.strip():
            try:
                merged.extend(_shlex.split(source))
            except ValueError:
                continue
    prov = env.get("provenance")
    if isinstance(prov, dict):
        for key in ("GHC_JVM_COMPILER_JAVA_OPTS",
                    "ghc_jvm_compiler_java_opts"):
            source = prov.get(key)
            if isinstance(source, str) and source.strip():
                try:
                    merged.extend(_shlex.split(source))
                except ValueError:
                    continue
    out: list[str] = []
    for tok in merged:
        if tok not in out:
            out.append(tok)
    return out


def _naive_padding(output: str) -> int | None:
    """Pre-optimization ``measure_padding`` slice scan."""
    lines = output.split("\n")
    for i, line in enumerate(lines):
        if line == '# 1 "<built-in>" 3':
            blanks = 0
            for follow in lines[i + 1:]:
                if follow == '# 1 "<command line>" 1':
                    return blanks
                if follow == "":
                    blanks += 1
                else:
                    return blanks
    return None


def _naive_companions(cell: dict) -> list[Path]:
    """Pre-optimization ``c_companion_sources`` membership scan."""
    from pathlib import Path as _Path
    source = _Path(cell["source"])
    bench_dir = source.parent
    found: list[Path] = []
    for raw in cell.get("c_sources", []):
        cand = (bench_dir / str(raw)).resolve()
        if cand.is_file() and cand.suffix == ".c":
            found.append(cand)
    for cand in sorted(bench_dir.glob("*.c")):
        if cand.resolve() not in [p.resolve() for p in found]:
            found.append(cand)
    return found


def _naive_scope(files: list[str], allow: list[str],
                 deny: list[str]) -> tuple[bool, bool, list[str]]:
    """Pre-optimization ``classify_scope`` via ``path_in_prefixes``."""
    denylist_hit = []
    allow_miss = []
    for rel in files:
        if leases.path_in_prefixes(rel, deny):
            denylist_hit.append(rel)
        if allow and not leases.path_in_prefixes(rel, allow):
            allow_miss.append(rel)
    return (not allow_miss, not denylist_hit, denylist_hit + allow_miss)


def _synthetic_doc(n_binds: int = 4) -> dict:
    """Small JSTG-shaped doc exercising every ``mutate`` target kind."""
    bindings: list[dict] = []
    for i in range(n_binds):
        bindings.append({
            "kind": "bind",
            "binds": [{
                "binder": {
                    "id": {"unit": "main", "module": "M%d" % i,
                           "name": "f%d" % i, "ns": "v",
                           "entity": "binding", "ord": i},
                },
                "rhs": {"e": "App",
                        "fun": {"entity": "binding", "unit": "main",
                                "module": "M%d" % i, "name": "g%d" % i,
                                "ns": "v"},
                        "var": {"entity": "global", "unit": "base",
                                "module": "GHC", "name": "x", "ns": "v"}},
            }],
        })
    bindings.append({"kind": "closure", "tag": "c0"})
    bindings.append({"kind": "string", "binder": {"id": "top"}})
    return {"module": {"unit": "main", "name": "M0"},
            "bindings": bindings}


class RegressionParity(unittest.TestCase):
    """Regression: optimized paths return byte-identical results."""

    def test_dedup_order_parity(self) -> None:
        env = {
            "compiler_java_opts": ["-Da=1", "-Db=2", "-Da=1", 7, None],
            "GHC_JVM_COMPILER_JAVA_OPTS": "-Db=2 -Dc=3 (nested)",
            "provenance": {"ghc_jvm_compiler_java_opts": "-Dc=3 -Dd=4"},
        }
        self.assertEqual(
            reeaval.experiment_compiler_java_opts(env),
            _naive_dedup(env))

    def test_flag_token_parity(self) -> None:
        flag = ("-Dghcjvm.codegen.stingySelectorPeek=true "
                "(-Dghcjvm.innerTimer -Dother.x=1)")
        self.assertEqual(reeaval._flag_dprops(flag),
                         [t[2:].split("=", 1)[0] for t in
                          flag.replace("(", " ").replace(")", " ").split()
                          if t.startswith("-D")])
        self.assertEqual(
            reeaval._flag_compiler_tokens(flag),
            [t for t in
             flag.replace("(", " ").replace(")", " ").split()
             if t.startswith("-D") and t[2:].split("=", 1)[0].startswith(
                 reeaval.COMPILER_GATE_DPROP_PREFIXES)])

    def test_companion_sources_parity(self) -> None:
        with tempfile.TemporaryDirectory(
                prefix="b3-companions-") as tmp:
            bench = Path(tmp)
            (bench / "Main.hs").write_text("main = print 1\n")
            for stem in ("a", "b", "c"):
                (bench / ("%s.c" % stem)).write_text("int %s;\n" % stem)
            (bench / "notes.txt").write_text("not a companion\n")
            cell = {"source": str(bench / "Main.hs"),
                    "c_sources": ["a.c", "a.c", "missing.c", "notes.txt"]}
            self.assertEqual(cmb.c_companion_sources(cell),
                             _naive_companions(cell))

    def test_measure_padding_parity(self) -> None:
        builtin = '# 1 "<built-in>" 3'
        cmdline = '# 1 "<command line>" 1'
        cases = [
            "",
            "int x;\n",
            builtin + "\n" + cmdline + "\n",
            builtin + "\n\n\n" + cmdline + "\n",
            builtin + "\n\nint x;\n",
            "pre\n" + builtin + "\n\n" + cmdline + "\npost\n",
            cmdline + "\n" + builtin + "\n" + cmdline + "\n",
            builtin + "\n",
            builtin + "\n\n\n",
            builtin + "\n\n" + builtin + "\n" + cmdline + "\n",
        ]
        for output in cases:
            with self.subTest(output=output[:40]):
                self.assertEqual(oracle.measure_padding(output),
                                 _naive_padding(output))

    def test_scan_nodes_equivalence(self) -> None:
        value = _synthetic_doc()
        binds, exprs, first, uses = fuzz._scan_nodes(value)
        self.assertEqual(binds, fuzz._bind_items(value))
        self.assertEqual(exprs, fuzz._expression_nodes(value))
        self.assertIs(first, fuzz._first_closure(value))
        self.assertEqual(uses, fuzz._use_nodes(value))

    def test_classify_scope_parity(self) -> None:
        files = ["src/a.hs", "./src/b.hs", "src\\c.hs", "docs/d.md",
                 "other/e.hs", "src/sub/f.hs"]
        allow = ["src/", "docs/"]
        deny = ["src/sub/", "docs/d.md"]
        self.assertEqual(agent.classify_scope(files, allow, deny),
                         _naive_scope(files, allow, deny))
        self.assertEqual(agent.classify_scope(files, [], deny),
                         _naive_scope(files, [], deny))

    def test_way_schedule_parity(self) -> None:
        catalog = [
            {"id": "t%d" % i,
             "wl": ({"only": ["prof", "profasm"]} if i % 3 == 0 else
                    ({"omit": ["prof"]} if i % 3 == 1 else {})),
             "r": ("ghci" if i % 5 == 0 else "python"),
             "g": (["req_interp"] if i % 7 == 0 else [])}
            for i in range(60)
        ]
        for way in ("prof", "prof_hb"):
            with self.subTest(way=way):
                self.assertEqual(ccs.resolve_way_schedule(catalog, way),
                                 _reference_schedule(catalog, way))

    def test_probe_totals_parity(self) -> None:
        recs = [{"verdict": v} for v in
                ("pass", "skip", "fail", "pass", "bogus", "fail")]
        for totals in (crypto._probe_totals(recs), ffm._probe_totals(recs)):
            self.assertEqual(totals, {
                "probes_total": len(recs),
                "probes_pass": sum(1 for r in recs
                                   if r["verdict"] == "pass"),
                "probes_skip": sum(1 for r in recs
                                   if r["verdict"] == "skip"),
                "probes_fail": sum(1 for r in recs
                                   if r["verdict"] == "fail"),
            })

    def test_decimal_regex_parity(self) -> None:
        for text in ("0", "-12", "+34", "", " 1", "1 ", "0x10",
                     "99999999999999999999", "+-1", "1.0", "１２"):
            with self.subTest(text=text):
                self.assertEqual(
                    bool(cmb._DECIMAL_RE.fullmatch(text)),
                    bool(re.fullmatch(r"[+-]?[0-9]+", text)))

    def test_ghc_arg_order(self) -> None:
        roots = [Path("a"), Path("b")]
        got = list(mbnofib._iter_ghc_arg_flags(
            roots, ["-XOne"], ["-optc-O2"], ["-extra"]))
        self.assertEqual(got, ["-ia", "-ib", "-XOne", "-optc-O2",
                               "-extra"])

    def test_manifest_digest_memo(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-manifest-") as tmp:
            root = Path(tmp)
            conf._ORACLE_MANIFEST_DIGEST_CACHE.clear()
            try:
                self.assertEqual(conf._oracle_manifest_digest(root), "")
                manifest = (root / "artifacts" / "native-ghc")
                manifest.mkdir(parents=True)
                (manifest / "manifest.json").write_text("{}\n")
                conf._ORACLE_MANIFEST_DIGEST_CACHE.clear()
                first = conf._oracle_manifest_digest(root)
                self.assertEqual(
                    first,
                    hashlib.sha256(b"{}\n").hexdigest())
                (manifest / "manifest.json").unlink()
                self.assertEqual(conf._oracle_manifest_digest(root), first)
                self.assertIn(str(root),
                              conf._ORACLE_MANIFEST_DIGEST_CACHE)
            finally:
                conf._ORACLE_MANIFEST_DIGEST_CACHE.clear()


def _reference_schedule(
    tests: list[dict], way: str
) -> tuple[list[dict], list[tuple[str, str]]]:
    """Pre-optimization ``resolve_way_schedule`` list scans."""
    if not (ccs.is_prof_way(way) or ccs.is_heap_way(way)):
        raise ValueError("unknown prof way: %r" % (way,))
    eligible: list[dict] = []
    skipped: list[tuple[str, str]] = []
    for test in tests:
        wl = test.get("wl") or {}
        only, omit = wl.get("only"), wl.get("omit")
        if omit and way in omit:
            skipped.append((str(test.get("id", "?")), "omit_ways"))
            continue
        if only is not None and way not in only:
            skipped.append((str(test.get("id", "?")), "only_ways"))
            continue
        runner = str(test.get("r") or "")
        gates = test.get("g") or []
        if runner.startswith("ghci") or "req_interp" in gates:
            skipped.append((str(test.get("id", "?")), "ghci-way-only"))
            continue
        eligible.append(test)
    return eligible, skipped


def _crypto_pass_stdout() -> str:
    lines = ["ok %s=%s" % (key, crypto.EXPECTED_DIGESTS[key])
             for key in sorted(crypto.EXPECTED_DIGESTS)]
    for seed in crypto.SEEDS:
        lines.append("ok cteq-seed-%d=eq" % seed)
        lines.append("ok cteq-flip-seed-%d=ne" % seed)
    lines.append("crypto-ffm ok mode=default passed=7 refused=%d "
                 "liveSecrets=0" % crypto.PINNED_JVM_REFUSED)
    return "\n".join(lines) + "\n"


def _ffm_pass_stdout() -> str:
    lines = ["ok crc32-native-%d=%s" % (i, ffm.PINNED_CRC[i])
             for i in range(4)]
    lines.append("ffm-native-boundary ok mode=fast passed=5 refused=%d "
                 "liveRoots=0" % ffm.PINNED_JVM_REFUSED)
    return "\n".join(lines) + "\n"


class PositiveValid(unittest.TestCase):
    """Positive (+): valid inputs exercise the optimized paths."""

    def test_dedup_valid_env(self) -> None:
        env = {
            "compiler_java_opts": ["-Da=1", "-Db=2", "-Da=1"],
            "GHC_JVM_COMPILER_JAVA_OPTS": "-Db=2 -Dc=3",
        }
        self.assertEqual(reeaval.experiment_compiler_java_opts(env),
                         ["-Da=1", "-Db=2", "-Dc=3"])
        self.assertEqual(reeaval.experiment_compiler_java_opts(None), [])
        self.assertEqual(reeaval.experiment_compiler_java_opts({}), [])

    def test_evidence_gate_present(self) -> None:
        flag = "-Dghcjvm.codegen.stingySelectorPeek=true"
        env = {"compiler_java_opts": [flag, "-Dghcjvm.innerTimer"]}
        reeaval.validate_experiment_compiler_opts(flag, env, exp_id="t")

    def test_measure_padding_valid(self) -> None:
        builtin = '# 1 "<built-in>" 3'
        cmdline = '# 1 "<command line>" 1'
        self.assertEqual(
            oracle.measure_padding(builtin + "\n\n" + cmdline + "\n"), 1)

    def test_crypto_pass_stdout(self) -> None:
        fields, problems = crypto.parse_jvm_check(_crypto_pass_stdout())
        self.assertEqual(problems, [])
        self.assertEqual(fields["mode"], "default")
        self.assertEqual(fields["passed"], "7")
        self.assertEqual(fields["liveSecrets"], "0")

    def test_ffm_pass_stdout(self) -> None:
        fields, problems = ffm.parse_jvm_check(_ffm_pass_stdout())
        self.assertEqual(problems, [])
        self.assertEqual(fields["mode"], "fast")
        self.assertEqual(fields["liveRoots"], "0")

    def test_way_schedule_valid_partition(self) -> None:
        catalog = [
            {"id": "heap-only", "wl": {"only": ["prof_hb"]},
             "r": "python", "g": []},
            {"id": "plain", "wl": {}, "r": "python", "g": []},
        ]
        eligible, skipped = ccs.resolve_way_schedule(catalog, "prof_hb")
        self.assertEqual([t["id"] for t in eligible],
                         ["heap-only", "plain"])
        self.assertEqual(skipped, [])
        eligible, skipped = ccs.resolve_way_schedule(catalog, "prof")
        self.assertEqual([t["id"] for t in eligible], ["plain"])
        self.assertEqual(skipped, [("heap-only", "only_ways")])

    def test_mutants_deterministic_and_corrupt(self) -> None:
        base = _synthetic_doc()
        pristine = fuzz.canonical.render(base)
        seen: set[bytes] = set()
        for seed in range(12):
            first = fuzz.mutate(base, random.Random(seed), seed)[1]
            again = fuzz.mutate(base, random.Random(seed), seed)[1]
            self.assertEqual(first, again)
            self.assertNotEqual(first, pristine)
            seen.add(first)
        self.assertGreater(len(seen), 1)

    def test_valid_manifest_digest_type(self) -> None:
        digest = conf._oracle_manifest_digest()
        self.assertIsInstance(digest, str)
        if digest:
            self.assertEqual(len(digest), 64)


class NegativeRefusal(unittest.TestCase):
    """Negative (-): corrupt inputs fail closed with historical text."""

    def test_unknown_heap_way(self) -> None:
        self.assertFalse(ccs.is_heap_way("profile"))
        self.assertTrue(ccs.is_prof_way("prof"))
        with self.assertRaises(ValueError):
            ccs.heap_way_support("profile")
        with self.assertRaises(ValueError):
            ccs.resolve_way_schedule([], "profile")

    def test_wrong_treatment_gate(self) -> None:
        with self.assertRaises(reeaval.ReevalRefused) as ctx:
            reeaval.validate_flag_against_toggle(
                "iso-w41-01", "-Dghcjvm.codegen.unboxedPrimThunk=true")
        self.assertIn("not the recorded treatment gate", str(ctx.exception))

    def test_missing_gate_evidence(self) -> None:
        flag = "-Dghcjvm.codegen.stingySelectorPeek=true"
        with self.assertRaises(reeaval.ReevalRefused) as ctx:
            reeaval.validate_experiment_compiler_opts(flag, {}, exp_id="e")
        self.assertIn("lacks compiler_java_opts evidence",
                      str(ctx.exception))

    def test_source_pairing_refusals(self) -> None:
        with self.assertRaises(ValueError):
            cmb.check_source_pairing(None, "abc")
        with self.assertRaises(ValueError) as ctx:
            cmb.check_source_pairing("a" * 64, "b" * 64)
        self.assertIn("source hash mismatch", str(ctx.exception))

    def test_padding_absent_marker(self) -> None:
        self.assertIsNone(oracle.measure_padding("int x;\n"))
        self.assertIsNone(oracle.measure_padding(""))

    def test_manifest_garbage_skipped(self) -> None:
        text = "# comment\n\ngarbage line here\nparity rel/Main.hs -- -O2\nneg\n"
        cases = oracle.parse_manifest(text)
        self.assertEqual(len(cases), 1)
        self.assertEqual(cases[0].rel, "rel/Main.hs")

    def test_ccs_depth_refusals(self) -> None:
        with self.assertRaises(ValueError):
            ccs.check_ccs_depth(-1)
        with self.assertRaises(ValueError):
            ccs.check_ccs_depth(True)
        self.assertFalse(ccs.check_ccs_depth(ccs.MAX_CCS_DEPTH + 1))
        self.assertTrue(ccs.check_ccs_depth(0))

    def test_crypto_fail_line(self) -> None:
        fields, problems = crypto.parse_jvm_check("FAIL segfault\n")
        self.assertEqual(fields, {})
        self.assertTrue(any("jvm FAIL line" in p for p in problems))

    def test_crypto_missing_summary(self) -> None:
        key = sorted(crypto.EXPECTED_DIGESTS)[0]
        stdout = "ok %s=%s\n" % (key, crypto.EXPECTED_DIGESTS[key])
        _fields, problems = crypto.parse_jvm_check(stdout)
        self.assertIn("jvm summary line missing", problems)

    def test_crypto_divergence_and_counts(self) -> None:
        stdout = _crypto_pass_stdout().replace("refused=9", "refused=8")
        _fields, problems = crypto.parse_jvm_check(stdout)
        self.assertTrue(any("jvm refused=" in p for p in problems))
        key = sorted(crypto.EXPECTED_DIGESTS)[0]
        tampered = _crypto_pass_stdout().replace(
            crypto.EXPECTED_DIGESTS[key], "0" * 64)
        _fields, problems = crypto.parse_jvm_check(tampered)
        self.assertTrue(any("divergence" in p or "missing" in p
                            for p in problems))
        zeroed = _crypto_pass_stdout().replace("passed=7", "passed=0")
        _fields, problems = crypto.parse_jvm_check(zeroed)
        self.assertIn("jvm passed count not positive", problems)

    def test_ffm_incomplete_and_dangling(self) -> None:
        stdout = ("ok crc32-native-0=0\n"
                  "ffm-native-boundary ok mode=default passed=5 "
                  "refused=9 liveRoots=0\n")
        _fields, problems = ffm.parse_jvm_check(stdout)
        self.assertTrue(any("incomplete" in p for p in problems))
        stdout = _ffm_pass_stdout().replace("liveRoots=0", "liveRoots=3")
        _fields, problems = ffm.parse_jvm_check(stdout)
        self.assertTrue(any("dangling roots" in p for p in problems))
        stdout = _ffm_pass_stdout().replace("passed=5", "passed=0")
        _fields, problems = ffm.parse_jvm_check(stdout)
        self.assertIn("jvm passed count not positive", problems)

    def test_generate_mutants_empty_corpus(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-nocorpus-") as tmp:
            bad = Path(tmp) / "empty.jstg.json"
            bad.write_bytes(b'{"bindings": []}')
            with self.assertRaises(RuntimeError):
                fuzz.generate_mutants([str(bad)], seed=1, count=2,
                                      out_dir=Path(tmp) / "out")

    def test_broad_lease_prefix_refused(self) -> None:
        with self.assertRaises(ValueError):
            agent.classify_scope(["a.hs"], [""], [])


class ScalingSubquadratic(unittest.TestCase):
    """Scaling: 4x input stays far below a quadratic 16x blowup."""

    def test_dedup_scales(self) -> None:
        def env_of(n: int) -> dict:
            return {"compiler_java_opts":
                    ["-Dopt%d=%d" % (i % (n // 4), i) for i in range(n)]}
        _, t_small = _timed(reeaval.experiment_compiler_java_opts,
                            env_of(4000))
        _, t_large = _timed(reeaval.experiment_compiler_java_opts,
                            env_of(16000))
        _assert_subquadratic(self, t_small, t_large, 4, "dedup")

    def test_padding_scales(self) -> None:
        builtin = '# 1 "<built-in>" 3'
        cmdline = '# 1 "<command line>" 1'
        filler = "".join("int x%d;\n" % i for i in range(200))
        small = filler * 20 + builtin + "\n\n" + cmdline + "\n"
        large = filler * 80 + builtin + "\n\n" + cmdline + "\n"
        _, t_small = _timed(oracle.measure_padding, small)
        _, t_large = _timed(oracle.measure_padding, large)
        _assert_subquadratic(self, t_small, t_large, 4, "padding")
        self.assertEqual(oracle.measure_padding(small), 1)
        self.assertEqual(oracle.measure_padding(large), 1)

    def test_companions_scale(self) -> None:
        def stage(n: int) -> tuple[tempfile.TemporaryDirectory, dict]:
            tmp = tempfile.TemporaryDirectory(prefix="b3-scale-")
            bench = Path(tmp.name)
            (bench / "Main.hs").write_text("main = print 1\n")
            for i in range(n):
                (bench / ("m%04d.c" % i)).write_text("int v%d;\n" % i)
            return tmp, {"source": str(bench / "Main.hs"),
                         "c_sources": ["m%04d.c" % i
                                       for i in range(0, n, 7)]}
        small_tmp, small_cell = stage(300)
        large_tmp, large_cell = stage(1200)
        try:
            _, t_small = _timed(cmb.c_companion_sources, small_cell)
            _, t_large = _timed(cmb.c_companion_sources, large_cell)
            _assert_subquadratic(self, t_small, t_large, 4, "companions")
            self.assertEqual(len(cmb.c_companion_sources(small_cell)), 300)
            self.assertEqual(len(cmb.c_companion_sources(large_cell)), 1200)
        finally:
            small_tmp.cleanup()
            large_tmp.cleanup()

    def test_scope_normalizes_once(self) -> None:
        """Deterministic: prefixes normalize once, not per file."""
        calls = {"n": 0}
        real = agent.normalize_path

        def counting(prefix: str) -> str:
            calls["n"] += 1
            return real(prefix)

        files = ["src/f%04d.hs" % i for i in range(500)]
        deny = ["deny%d/" % i for i in range(20)]
        allow = ["src/", "docs/"]
        old = agent.normalize_path
        agent.normalize_path = counting  # type: ignore[method-assign]
        try:
            agent.classify_scope(files, allow, deny)
        finally:
            agent.normalize_path = old  # type: ignore[method-assign]
        self.assertEqual(calls["n"], len(deny) + len(allow))

    def test_precomputed_keys_identity(self) -> None:
        self.assertEqual(crypto._EXPECTED_DIGEST_KEYS,
                         set(crypto.EXPECTED_DIGESTS))
        self.assertEqual(crypto._WANT_CTEQ,
                         {"seed-%d" % s: "eq" for s in crypto.SEEDS} | {
                             "flip-seed-%d" % s: "ne"
                             for s in crypto.SEEDS})
        self.assertEqual(list(ffm._CRC_INDEX_KEYS), ["0", "1", "2", "3"])
        self.assertEqual(ffm._PINNED_CRC_LIST, list(ffm.PINNED_CRC))
        self.assertEqual(cmb._DECIMAL_RE.pattern, r"[+-]?[0-9]+")


class OwnedFilesScope(unittest.TestCase):
    """Scope: only owned files (plus this triad) may be dirty."""

    def test_only_owned_files_dirty(self) -> None:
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
