#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Conformance harness library: case discovery, observes checks, census, adapters.

Layout (native cases)::

    conformance/<feature>/<Case>/TEST.toml
    conformance/<feature>/<Case>/*.hs
    conformance/<feature>/<Case>/expected/   # written only by capture

Legacy Goal 0005..0007 corpora are discovered via ``conformance/adapters.toml``
and point at ``oracle/<goal>/{corpus,expected}`` without copying or editing
expected outputs.
"""
from __future__ import annotations

import hashlib
import json
import os
import re
import tempfile
from concurrent.futures import ThreadPoolExecutor, as_completed
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Callable, Sequence

try:
    import tomllib
except ModuleNotFoundError:  # pragma: no cover — system Python 3.9
    tomllib = None  # type: ignore[assignment]

ROOT = Path(__file__).resolve().parents[1]
CONFORMANCE_ROOT = ROOT / "conformance"
ADAPTERS_PATH = CONFORMANCE_ROOT / "adapters.toml"
LEVELS_DEFAULT = ("-O0", "-O1")
ARGS_RE = re.compile(r"-?(0|[1-9][0-9]*)")
INT64 = (-(2 ** 63), 2 ** 63 - 1)
PRAGMA_RE = re.compile(r"\{-#\s*OPTIONS(_GHC)?\b", re.I)
MODULE_RE = re.compile(r"\bmodule\s+\S+")
INT_LIT_RE = re.compile(r"(?<![\w'])-?\d+#?")

# Observation kinds and source/output evidence that can make them appear.
# A case declaring an observation without any matching evidence is refused.
# When expected output exists and a kind lists non-empty output patterns,
# those patterns must match the expected output (TI-8 / wave-plan): source-only
# markers cannot excuse an integer-only (or otherwise silent) oracle stdout.
# Before capture (no expected files yet), source evidence still admits the case.
OBSERVATION_EVIDENCE: dict[str, dict[str, tuple[re.Pattern[str], ...]]] = {
    "value": {
        # Integer / printed-value cases: any non-empty program body is enough.
        "source": (re.compile(r"."),),
        "output": (),
    },
    "arith": {
        "source": (re.compile(r"[+\-*/%#]|quot|rem|add|mul|sub"),),
        "output": (re.compile(r"-?\d+"),),
    },
    "sharing": {
        "source": (
            re.compile(r"unsafePerformIO"),
            re.compile(r"\bIORef\b"),
            re.compile(r"OBSERVE_SHARE"),
            re.compile(r"noDuplicate#"),
            re.compile(r"traceEvent"),
            re.compile(r"traceMarker"),
        ),
        "output": (
            re.compile(r"share\s*="),
            re.compile(r"OBSERVE_SHARE"),
            re.compile(r"evaluated\s*=\s*\d+"),
        ),
    },
    "exception": {
        "source": (
            re.compile(r"catch#"),
            re.compile(r"raise#"),
            re.compile(r"raiseIO#"),
            re.compile(r"\bthrow\b"),
            re.compile(r"SomeException"),
            re.compile(r"Control\.Exception"),
            re.compile(r"\berror\b"),
        ),
        "output": (
            re.compile(r"Exception"),
            re.compile(r"error:"),
            re.compile(r"CallStack"),
        ),
    },
    "bottom": {
        "source": (
            re.compile(r"\bbot\b"),
            re.compile(r"\bundefined\b"),
            re.compile(r"\berror\b"),
        ),
        "output": (),
    },

    "stack": {
        "source": (
            re.compile(r"sumTo"),
            re.compile(r"recurs", re.I),
            re.compile(r"deep", re.I),
            re.compile(r"overflow", re.I),
            re.compile(r"stack", re.I),
        ),
        "output": (),
    },
    "partial": {
        "source": (
            re.compile(r"\bPap\b"),
            re.compile(r"partial", re.I),
            re.compile(r"apply", re.I),
        ),
        "output": (),
    },
    "lazy": {
        "source": (
            re.compile(r"\bcaf\b", re.I),
            re.compile(r"\bthunk\b", re.I),
            re.compile(r"\blazy\b", re.I),
            re.compile(r"NOINLINE"),
        ),
        "output": (),
    },
}


class ConformanceError(Exception):
    """Refused or invalid conformance case."""


@dataclass(frozen=True)
class Case:
    """One conformance case, native or adapter-backed."""

    feature: str
    name: str
    case_dir: Path | None
    source_dir: Path
    expected_root: Path
    opt_levels: tuple[str, ...]
    args: str
    timeout_s: int
    oracle_mode: str  # "stdout" | "status"
    observes: tuple[str, ...]
    owner_goal: str
    expected_exit: int | None = None
    adapter: str | None = None
    category: str = ""
    imported: str | None = None

    @property
    def case_id(self) -> str:
        return f"{self.feature}/{self.name}"

    def hs_sources(self) -> list[Path]:
        return sorted(p for p in self.source_dir.glob("*.hs") if p.is_file())

    def expected_path(self, level: str) -> Path:
        suffix = ".status" if self.oracle_mode == "status" else ".out"
        return self.expected_root / f"{self.name}{level}{suffix}"


@dataclass
class AdapterSpec:
    feature: str
    oracle_goal: str
    corpus_rel: str
    expected_rel: str
    category_prefix: str
    category_exclude: tuple[str, ...]
    oracle_mode: str
    observes: tuple[str, ...]
    opt_levels: tuple[str, ...]
    owner_goal: str
    timeout_s: int


def load_toml(path: Path) -> dict[str, Any]:
    raw = path.read_bytes()
    if tomllib is not None:
        return tomllib.loads(raw.decode("utf-8"))
    return _minimal_toml(raw.decode("utf-8"))


def _minimal_toml(text: str) -> dict[str, Any]:
    """Parse the small TEST.toml / adapters.toml subset without tomllib."""
    data: dict[str, Any] = {}
    tables: list[dict[str, Any]] = []
    current: dict[str, Any] | None = None
    array_key: str | None = None
    for line in text.splitlines():
        s = line.strip()
        if not s or s.startswith("#"):
            continue
        if s == "[[adapter]]":
            current = {}
            tables.append(current)
            array_key = "adapter"
            continue
        if s.startswith("[") and s.endswith("]"):
            current = None
            continue
        if "=" not in s:
            continue
        key, _, val = s.partition("=")
        key = key.strip()
        val = val.strip()
        parsed = _parse_toml_value(val)
        target = current if current is not None else data
        target[key] = parsed
    if array_key and tables:
        data[array_key] = tables
    return data


def _parse_toml_value(val: str) -> Any:
    if val.startswith("[") and val.endswith("]"):
        inner = val[1:-1].strip()
        if not inner:
            return []
        parts = [p.strip() for p in inner.split(",")]
        return [_parse_toml_value(p) for p in parts]
    if val.startswith('"') and val.endswith('"'):
        return bytes(val[1:-1], "utf-8").decode("unicode_escape")
    if val.startswith("'") and val.endswith("'"):
        return val[1:-1]
    if val in ("true", "false"):
        return val == "true"
    if re.fullmatch(r"-?\d+", val):
        return int(val)
    return val


def outside_tempdir(prefix: str) -> Path:
    """Create a temporary directory that is not inside the repository tree."""
    candidates = []
    env_tmp = os.environ.get("TMPDIR")
    if env_tmp:
        candidates.append(Path(env_tmp))
    candidates.append(Path(tempfile.gettempdir()))
    candidates.append(Path("/tmp"))
    root = ROOT.resolve()
    for base in candidates:
        try:
            base = base.resolve()
        except OSError:
            continue
        if root == base or root in base.parents or base == root or str(base).startswith(str(root) + os.sep):
            continue
        path = Path(tempfile.mkdtemp(prefix=prefix, dir=str(base)))
        return path
    raise ConformanceError("cannot create TMPDIR outside the repository tree")


def oracle_ghc(root: Path = ROOT) -> Path:
    manifest = root / "artifacts" / "native-ghc" / "manifest.json"
    path = json.loads(manifest.read_text(encoding="utf-8"))["nix_output_path"]
    return Path(path) / "bin" / "ghc"


def read_category(program: Path) -> str:
    cat = program / "CATEGORY"
    return cat.read_text(encoding="utf-8").strip() if cat.is_file() else ""


def read_args(program: Path, default: str = "0") -> str:
    args_file = program / "ARGS"
    if args_file.is_file():
        return args_file.read_text(encoding="utf-8").strip()
    return default


def admission_errors(program: Path) -> list[str]:
    errors: list[str] = []
    text = read_args(program, default="")
    if not ARGS_RE.fullmatch(text) or not INT64[0] <= int(text) <= INT64[1]:
        errors.append(f"{program.name}: ARGS {text!r} is not a signed 64-bit decimal integer")
    for src in sorted(program.glob("*.hs")):
        if src.name != "Main.hs" and PRAGMA_RE.search(src.read_text(encoding="utf-8", errors="replace")):
            errors.append(f"{program.name}: {src.name} carries an OPTIONS pragma")
    return errors


def source_blob(case: Case) -> str:
    parts: list[str] = []
    for src in case.hs_sources():
        parts.append(src.read_text(encoding="utf-8", errors="replace"))
    return "\n".join(parts)


def expected_blob(case: Case) -> str:
    parts: list[str] = []
    for level in case.opt_levels:
        path = case.expected_path(level)
        if path.is_file():
            parts.append(path.read_text(encoding="utf-8", errors="replace"))
    return "\n".join(parts)


def expected_present(case: Case) -> bool:
    """True when at least one declared opt-level expected file exists."""
    return any(case.expected_path(level).is_file() for level in case.opt_levels)


def observation_can_appear(
    kind: str,
    source: str,
    output: str,
    oracle_mode: str,
    expected_exit: int | None,
    *,
    expect_present: bool,
) -> bool:
    if kind not in OBSERVATION_EVIDENCE:
        raise ConformanceError(f"unknown observation {kind!r}")
    spec = OBSERVATION_EVIDENCE[kind]
    if kind == "exception" and oracle_mode == "status" and expected_exit not in (None, 0):
        return True
    if kind == "value":
        return bool(source.strip())
    source_hit = any(pat.search(source) for pat in spec["source"])
    output_hit = any(pat.search(output) for pat in spec["output"])
    # Wave plan / TI-8: when expected output exists and this kind has output
    # evidence patterns, the declaration must be able to appear in that output.
    if expect_present and spec["output"]:
        return output_hit
    return source_hit or output_hit


def refuse_unobservable(case: Case) -> None:
    source = source_blob(case)
    output = expected_blob(case)
    present = expected_present(case)
    missing: list[str] = []
    for kind in case.observes:
        if not observation_can_appear(
            kind,
            source,
            output,
            case.oracle_mode,
            case.expected_exit,
            expect_present=present,
        ):
            missing.append(kind)
    if missing:
        if present:
            raise ConformanceError(
                f"{case.case_id}: observes {missing} cannot appear in expected output"
            )
        raise ConformanceError(
            f"{case.case_id}: observes {missing} cannot appear in source or expected output"
        )


def structural_shape(case: Case) -> str:
    """Literal-stripped hash of non-Main sources (TI-4 census)."""
    chunks: list[str] = []
    for src in case.hs_sources():
        if src.name == "Main.hs":
            continue
        text = src.read_text(encoding="utf-8", errors="replace")
        text = MODULE_RE.sub("module _", text)
        text = INT_LIT_RE.sub("N", text)
        chunks.append(text)
    digest = hashlib.sha256("\n".join(chunks).encode("utf-8")).hexdigest()
    return digest


def load_adapters(path: Path = ADAPTERS_PATH) -> list[AdapterSpec]:
    if not path.is_file():
        return []
    data = load_toml(path)
    out: list[AdapterSpec] = []
    for row in data.get("adapter", []):
        excludes = row.get("category_exclude", [])
        if isinstance(excludes, str):
            excludes = [excludes]
        levels = row.get("opt_levels", list(LEVELS_DEFAULT))
        observes = row.get("observes", ["value"])
        out.append(
            AdapterSpec(
                feature=str(row["feature"]),
                oracle_goal=str(row["oracle_goal"]),
                corpus_rel=str(row["corpus_rel"]),
                expected_rel=str(row["expected_rel"]),
                category_prefix=str(row["category_prefix"]),
                category_exclude=tuple(str(x) for x in excludes),
                oracle_mode=str(row.get("oracle_mode", "stdout")),
                observes=tuple(str(x) for x in observes),
                opt_levels=tuple(str(x) for x in levels),
                owner_goal=str(row.get("owner_goal", row["oracle_goal"])),
                timeout_s=int(row.get("timeout_s", 600)),
            )
        )
    return out


def cases_from_adapter(spec: AdapterSpec, root: Path = ROOT) -> list[Case]:
    corpus = root / spec.corpus_rel
    expected = root / spec.expected_rel
    if not corpus.is_dir():
        raise ConformanceError(f"adapter {spec.feature}: missing corpus {corpus}")
    cases: list[Case] = []
    for program in sorted(p for p in corpus.iterdir() if p.is_dir()):
        cat = read_category(program)
        if not cat.startswith(spec.category_prefix):
            continue
        if cat in spec.category_exclude or any(cat.startswith(x) for x in spec.category_exclude if x.endswith("*")):
            continue
        if cat in spec.category_exclude:
            continue
        cases.append(
            Case(
                feature=spec.feature,
                name=program.name,
                case_dir=None,
                source_dir=program,
                expected_root=expected,
                opt_levels=spec.opt_levels,
                args=read_args(program),
                timeout_s=spec.timeout_s,
                oracle_mode=spec.oracle_mode,
                observes=spec.observes,
                owner_goal=spec.owner_goal,
                adapter=spec.oracle_goal,
                category=cat,
            )
        )
    return cases


def parse_test_toml(case_dir: Path, feature: str) -> Case:
    toml_path = case_dir / "TEST.toml"
    if not toml_path.is_file():
        raise ConformanceError(f"missing TEST.toml in {case_dir}")
    data = load_toml(toml_path)
    source_rel = data.get("source_dir")
    source_dir = (ROOT / source_rel).resolve() if source_rel else case_dir
    expected_rel = data.get("expected_root")
    if expected_rel:
        expected_root = (ROOT / expected_rel).resolve()
    else:
        expected_root = case_dir / "expected"
    observes = data.get("observes")
    if observes is None:
        raise ConformanceError(f"{feature}/{case_dir.name}: TEST.toml must declare observes = [...]")
    if isinstance(observes, str):
        observes = [observes]
    levels = data.get("opt_levels", list(LEVELS_DEFAULT))
    args = str(data.get("args", read_args(source_dir)))
    mode = str(data.get("oracle_mode", "stdout"))
    if mode not in ("stdout", "status"):
        raise ConformanceError(f"{feature}/{case_dir.name}: oracle_mode must be stdout or status")
    expected_exit = data.get("expected_exit")
    return Case(
        feature=feature,
        name=case_dir.name,
        case_dir=case_dir,
        source_dir=source_dir,
        expected_root=expected_root,
        opt_levels=tuple(str(x) for x in levels),
        args=args,
        timeout_s=int(data.get("timeout_s", 600)),
        oracle_mode=mode,
        observes=tuple(str(x) for x in observes),
        owner_goal=str(data.get("owner_goal", "w0.6")),
        expected_exit=int(expected_exit) if expected_exit is not None else None,
        imported=str(data["imported"]) if "imported" in data else None,
        category=str(data.get("category", "")),
    )


def discover_native_cases(conformance_root: Path = CONFORMANCE_ROOT) -> list[Case]:
    if not conformance_root.is_dir():
        return []
    cases: list[Case] = []
    for feature_dir in sorted(p for p in conformance_root.iterdir() if p.is_dir()):
        if feature_dir.name.startswith("."):
            continue
        for case_dir in sorted(p for p in feature_dir.iterdir() if p.is_dir()):
            if not (case_dir / "TEST.toml").is_file():
                continue
            cases.append(parse_test_toml(case_dir, feature_dir.name))
    return cases


def discover_all_cases(
    root: Path = ROOT,
    conformance_root: Path | None = None,
    adapters_path: Path | None = None,
    include_adapters: bool = True,
) -> list[Case]:
    conf = conformance_root if conformance_root is not None else root / "conformance"
    cases = discover_native_cases(conf)
    if include_adapters:
        path = adapters_path if adapters_path is not None else conf / "adapters.toml"
        for spec in load_adapters(path):
            cases.extend(cases_from_adapter(spec, root=root))
    cases.sort(key=lambda c: (c.feature, c.name))
    return cases


def filter_features(cases: Sequence[Case], features: Sequence[str] | None) -> list[Case]:
    if not features:
        return list(cases)
    wanted = {f.strip() for f in features if f.strip()}
    return [c for c in cases if c.feature in wanted]


def shard_cases(cases: Sequence[Case], shard: str | None) -> list[Case]:
    if not shard:
        return list(cases)
    if "/" not in shard:
        raise ConformanceError(f"shard must be k/n, got {shard!r}")
    k_s, n_s = shard.split("/", 1)
    k, n = int(k_s), int(n_s)
    if n < 1 or k < 1 or k > n:
        raise ConformanceError(f"shard k/n out of range: {shard!r}")
    ordered = sorted(cases, key=lambda c: c.case_id)
    return [c for i, c in enumerate(ordered) if i % n == (k - 1)]


def validate_cases(cases: Sequence[Case]) -> list[str]:
    """Return refusal messages; empty means all cases are admissible."""
    errors: list[str] = []
    for case in cases:
        try:
            if not case.hs_sources():
                raise ConformanceError(f"{case.case_id}: no .hs sources in {case.source_dir}")
            if not case.observes:
                raise ConformanceError(f"{case.case_id}: observes must be non-empty")
            for kind in case.observes:
                if kind not in OBSERVATION_EVIDENCE:
                    raise ConformanceError(f"{case.case_id}: unknown observation {kind!r}")
            refuse_unobservable(case)
            if case.adapter is None and case.imported is None:
                if not ARGS_RE.fullmatch(case.args) or not INT64[0] <= int(case.args) <= INT64[1]:
                    errors.append(
                        f"{case.case_id}: ARGS {case.args!r} is not a signed 64-bit decimal integer"
                    )
                for src in case.hs_sources():
                    if src.name != "Main.hs" and PRAGMA_RE.search(
                        src.read_text(encoding="utf-8", errors="replace")
                    ):
                        errors.append(f"{case.case_id}: {src.name} carries an OPTIONS pragma")
        except ConformanceError as exc:
            errors.append(str(exc))
    return errors


def census(cases: Sequence[Case]) -> dict[str, Any]:
    by_feature: dict[str, dict[str, list[str]]] = {}
    for case in cases:
        shape = structural_shape(case)
        bucket = by_feature.setdefault(case.feature, {})
        bucket.setdefault(shape, []).append(case.name)
    summary = {
        "features": {},
        "total_cases": len(cases),
        "total_shapes": 0,
    }
    shape_ids: set[str] = set()
    for feature, shapes in sorted(by_feature.items()):
        shape_ids.update(shapes)
        summary["features"][feature] = {
            "cases": sum(len(v) for v in shapes.values()),
            "shapes": len(shapes),
            "shape_hashes": {h: names for h, names in sorted(shapes.items())},
        }
    summary["total_shapes"] = len(shape_ids)
    return summary


def map_jobs(
    cases: Sequence[Case],
    fn: Callable[[Case], Any],
    jobs: int = 1,
) -> list[tuple[Case, Any, BaseException | None]]:
    jobs = max(1, int(jobs))
    results: list[tuple[Case, Any, BaseException | None]] = []
    if jobs == 1 or len(cases) <= 1:
        for case in cases:
            try:
                results.append((case, fn(case), None))
            except BaseException as exc:  # noqa: BLE001 — surface to caller
                results.append((case, None, exc))
        return results
    with ThreadPoolExecutor(max_workers=jobs) as pool:
        futures = {pool.submit(fn, case): case for case in cases}
        for fut in as_completed(futures):
            case = futures[fut]
            try:
                results.append((case, fut.result(), None))
            except BaseException as exc:  # noqa: BLE001
                results.append((case, None, exc))
    results.sort(key=lambda row: row[0].case_id)
    return results
