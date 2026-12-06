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
except ModuleNotFoundError as _tomllib_exc:  # pragma: no cover — use nix Python ≥3.11
    raise SystemExit(
        "conformance_lib requires tomllib (Python ≥3.11); run inside nix develop"
    ) from _tomllib_exc

ROOT = Path(__file__).resolve().parents[1]
CONFORMANCE_ROOT = ROOT / "conformance"
ADAPTERS_PATH = CONFORMANCE_ROOT / "adapters.toml"
LEVELS_DEFAULT = ("-O0", "-O1")
# Operator decision 2026-09-23: differential oracle is GHC threaded RTS only.
RTS_THREADED = "threaded"
RTS_ALLOWED = frozenset({RTS_THREADED})
ARGS_RE = re.compile(r"-?(0|[1-9][0-9]*)")
# RT-3: explicit -N<k> (bare -N is host-dependent) and -K<size> (stack limit).
RUNTIME_FLAG_ALLOWLIST_RE = re.compile(r"-N[0-9]+|-K[0-9]+[kKmMgG]?")
_K_FLAG_RE = re.compile(r"-K([0-9]+)([kKmMgG])?")
_WS_RE = re.compile(r"\s+")

# Note [B3 Python Tooling Perf]
# Single-pass O(N) validation and census: whitespace canonicalisation
# uses one module-level precompiled pattern, ``+RTS``/``-RTS`` bookends
# are counted in a single scan, adapter category excludes are indexed
# once per spec (exact set plus prefix tuple), and each case's
# ``.hs`` sources are globbed once per validation pass. Refusal
# messages and census output are unchanged.
# See Note [B3 Python Tooling Perf].
_K_MULT = {None: 1, "k": 1024, "K": 1024, "m": 1024 * 1024, "M": 1024 * 1024, "g": 1024 ** 3, "G": 1024 ** 3}
INT64 = (-(2 ** 63), 2 ** 63 - 1)
PRAGMA_RE = re.compile(r"\{-#\s*OPTIONS(_GHC)?\b", re.I)
MODULE_RE = re.compile(r"\bmodule\s+\S+")
INT_LIT_RE = re.compile(r"(?<![\w'])-?\d+#?")
# Strip line comments and {- -} blocks before provisional source greps (C6-2).
LINE_COMMENT_RE = re.compile(r"--[^\n]*")
BLOCK_COMMENT_RE = re.compile(r"\{-(?:[^-]|-(?!\}))*-\}", re.S)
STRING_LIT_RE = re.compile(r"\"(?:[^\"\\]|\\.)*\"")

# Observation kinds: evidence is about OUTPUT (stdout / status / declared
# trace channel), never comments in source. Kinds with an empty ``output``
# tuple are refused until real patterns are defined (C6-2).
# When expected output exists, matching output patterns are required.
# Before capture, kinds with defined output patterns may be admitted
# provisionally only when non-comment source markers are present.
OBSERVATION_EVIDENCE: dict[str, dict[str, tuple[re.Pattern[str], ...]]] = {
    "value": {
        # Integer / printed-value cases: non-empty source; any stdout once captured.
        "source": (re.compile(r"."),),
        "output": (re.compile(r"."),),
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
    # Refused until output / status evidence is defined (C6-2).
    "bottom": {"source": (), "output": ()},
    "stack": {"source": (), "output": ()},
    "partial": {"source": (), "output": ()},
    "lazy": {"source": (), "output": ()},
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
    # JVM differential entry (Module.name). When set, --check-jvm builds all
    # *.hs except Main.hs via ghc_jvm and runs this Int# entry.
    jvm_entry: str | None = None
    # Oracle RTS flavour (W1.RO-RTS / OPERATOR-DECISION-RTS-FLAVOUR-2026-09-23).
    # Default and only admitted value is "threaded". Other flavours are refused
    # at validate; capture always links with -threaded.
    rts: str = RTS_THREADED
    # Extra argv after the program path / case.args when running the oracle
    # binary (e.g. ["+RTS", "-N2", "-RTS"]). Empty unless the case declares them.
    # BoundThread* / registerDelay cases may return under threaded via this.
    # Must be exactly +RTS … -RTS with an allowlisted body (RT-3).
    runtime_flags: tuple[str, ...] = ()

    @property
    def case_id(self) -> str:
        return f"{self.feature}/{self.name}"

    def hs_sources(self) -> list[Path]:
        return sorted(p for p in self.source_dir.glob("*.hs") if p.is_file())

    def jvm_hs_sources(self) -> list[Path]:
        """Sources for the JVM path: exclude native-only Main.hs wrappers."""
        return [p for p in self.hs_sources() if p.name != "Main.hs"]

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
    return tomllib.loads(path.read_bytes().decode("utf-8"))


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
            if not base.is_dir():
                continue
            base = base.resolve()
        except OSError:
            continue
        if root == base or root in base.parents or base == root or str(base).startswith(str(root) + os.sep):
            continue
        path = Path(tempfile.mkdtemp(prefix=prefix, dir=str(base)))
        return path
    raise ConformanceError("cannot create TMPDIR outside the repository tree")


def strip_haskell_noise(text: str) -> str:
    """Remove comments and string literals before provisional source greps."""
    text = BLOCK_COMMENT_RE.sub(" ", text)
    text = LINE_COMMENT_RE.sub(" ", text)
    text = STRING_LIT_RE.sub('""', text)
    return text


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
    # C6-2: kinds without defined output evidence are refused until defined.
    if not spec["output"]:
        return False
    output_hit = any(pat.search(output) for pat in spec["output"])
    if expect_present:
        # Observes is about OUTPUT once an oracle exists (TI-8 / wave plan).
        return output_hit
    if kind == "value":
        return bool(source.strip())
    # Pre-capture: provisional admit only from non-comment source markers.
    cleaned = strip_haskell_noise(source)
    return any(pat.search(cleaned) for pat in spec["source"])


def refuse_unobservable(case: Case) -> None:
    source = source_blob(case)
    output = expected_blob(case)
    present = expected_present(case)
    missing: list[str] = []
    undefined: list[str] = []
    for kind in case.observes:
        if kind in OBSERVATION_EVIDENCE and not OBSERVATION_EVIDENCE[kind]["output"]:
            if not (
                kind == "exception"
                and case.oracle_mode == "status"
                and case.expected_exit not in (None, 0)
            ):
                undefined.append(kind)
                continue
        if not observation_can_appear(
            kind,
            source,
            output,
            case.oracle_mode,
            case.expected_exit,
            expect_present=present,
        ):
            missing.append(kind)
    if undefined:
        raise ConformanceError(
            f"{case.case_id}: observes {undefined} have no defined output evidence "
            f"(stdout/exit/trace); refuse until patterns are defined"
        )
    if missing:
        if present:
            raise ConformanceError(
                f"{case.case_id}: observes {missing} cannot appear in expected output"
            )
        raise ConformanceError(
            f"{case.case_id}: observes {missing} cannot appear in source or expected output"
        )


def structural_shape(case: Case) -> str:
    """Structural census hash (TI-4).

    Prefer a sibling ``*.jstg`` document when present. Otherwise hash
    literal-stripped Haskell: non-``Main.hs`` bodies when they exist (clone
    shape), else ``Main.hs`` so single-module cases are not one empty shape.
    """
    jstg_chunks: list[str] = []
    for src in case.hs_sources():
        sibling = src.with_suffix(".jstg")
        if sibling.is_file():
            jstg_chunks.append(sibling.read_text(encoding="utf-8", errors="replace"))
    if jstg_chunks:
        digest = hashlib.sha256("\n".join(jstg_chunks).encode("utf-8")).hexdigest()
        return f"jstg:{digest}"
    sources = case.hs_sources()
    non_main = [s for s in sources if s.name != "Main.hs"]
    to_hash = non_main if non_main else sources
    chunks: list[str] = []
    for src in to_hash:
        text = src.read_text(encoding="utf-8", errors="replace")
        text = strip_haskell_noise(text)
        text = MODULE_RE.sub("module _", text)
        text = INT_LIT_RE.sub("N", text)
        text = _WS_RE.sub(" ", text).strip()
        chunks.append(text)
    digest = hashlib.sha256("\n".join(chunks).encode("utf-8")).hexdigest()
    return f"hs:{digest}"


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
    # Indexed once per spec: exact set plus one tuple-tested prefix scan.
    # Star entries keep their literal "*" so matching is identical to the
    # historical per-program ``any(cat.startswith(x) ...)`` scan.
    exclude_exact = frozenset(spec.category_exclude)
    exclude_prefixes = tuple(
        x for x in spec.category_exclude if x.endswith("*")
    )
    for program in sorted(p for p in corpus.iterdir() if p.is_dir()):
        cat = read_category(program)
        if not cat.startswith(spec.category_prefix):
            continue
        if cat in exclude_exact or cat.startswith(exclude_prefixes):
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
                rts=RTS_THREADED,
                runtime_flags=(),
            )
        )
    return cases


def parse_rts_field(data: dict[str, Any], _case_label: str) -> str:
    """Read rts; default threaded. Non-threaded values are refused at validate."""
    raw = data.get("rts", RTS_THREADED)
    return str(raw).strip() if raw is not None else RTS_THREADED


def parse_runtime_flags(data: dict[str, Any], case_label: str) -> tuple[str, ...]:
    """Optional post-program argv: exactly ``+RTS … -RTS`` with allowlisted body.

    RT-3: drop the undocumented ``rts_flags`` alias; refuse non-string entries;
    require ``+RTS`` / ``-RTS`` bookends; admit only ``-N<k>`` with explicit k
    (refuse bare ``-N``, which is host-dependent).
    """
    if "rts_flags" in data:
        raise ConformanceError(
            f"{case_label}: rts_flags is not admitted; use runtime_flags "
            f"(+RTS … -RTS allowlist)"
        )
    if "runtime_flags" not in data:
        return ()
    raw = data.get("runtime_flags")
    if raw is None:
        return ()
    if isinstance(raw, str):
        raise ConformanceError(
            f"{case_label}: runtime_flags must be a TOML array of strings, not a string"
        )
    if not isinstance(raw, (list, tuple)):
        raise ConformanceError(
            f"{case_label}: runtime_flags must be a TOML array of strings"
        )
    flags: list[str] = []
    for i, entry in enumerate(raw):
        if not isinstance(entry, str):
            raise ConformanceError(
                f"{case_label}: runtime_flags[{i}] must be a string, got {entry!r}"
            )
        if entry == "" or "\x00" in entry:
            raise ConformanceError(f"{case_label}: invalid runtime_flags entry {entry!r}")
        flags.append(entry)
    validate_runtime_flags_content(tuple(flags), case_label)
    return tuple(flags)


def validate_runtime_flags_content(flags: tuple[str, ...], case_label: str) -> None:
    """Refuse malformed or non-allowlisted ``runtime_flags`` (RT-3)."""
    if not flags:
        return
    if flags[0] != "+RTS" or flags[-1] != "-RTS":
        raise ConformanceError(
            f"{case_label}: runtime_flags must be exactly +RTS … -RTS, got {list(flags)!r}"
        )
    # Single scan for both bookends (replaces two list.count passes).
    n_open = n_close = 0
    for flag in flags:
        n_open += flag == "+RTS"
        n_close += flag == "-RTS"
    if n_open != 1 or n_close != 1:
        raise ConformanceError(
            f"{case_label}: runtime_flags must contain a single +RTS … -RTS pair, "
            f"got {list(flags)!r}"
        )
    for flag in flags[1:-1]:
        if flag == "-N":
            raise ConformanceError(
                f"{case_label}: bare -N refused (host-dependent); use -N<k> "
                f"with explicit k (e.g. -N2)"
            )
        if flag == "-K":
            raise ConformanceError(
                f"{case_label}: plain -K refused; use -K<size> with an explicit "
                f"size (e.g. -K8m)"
            )
        if not RUNTIME_FLAG_ALLOWLIST_RE.fullmatch(flag):
            raise ConformanceError(
                f"{case_label}: runtime_flags entry {flag!r} outside allowlist "
                f"(admitted: -N<k> with explicit decimal k, or -K<size>[k|m|g])"
            )


def k_flag_slots(flag: str) -> int:
    """Map one GHC ``-K`` flag to explicit-stack slots (8-byte words)."""
    match = _K_FLAG_RE.fullmatch(flag)
    if match is None:
        raise ConformanceError(f"not a -K flag: {flag!r}")
    nbytes = int(match.group(1)) * _K_MULT[match.group(2)]
    slots = nbytes // 8
    if slots < 1:
        slots = 1
    if slots > 2**31 - 1:
        raise ConformanceError(f"{flag} is larger than a JVM stack-slot limit")
    return slots


def stack_slots_from_runtime_flags(flags: tuple[str, ...]) -> int | None:
    """The single ``-K`` in ``flags``, as slots. None when ``-K`` is absent."""
    # Single scan without building a throwaway list.
    seen: str | None = None
    n_found = 0
    for flag in flags:
        if flag.startswith("-K"):
            seen = flag
            n_found += 1
    if n_found == 0:
        return None
    if n_found != 1:
        raise ConformanceError(
            f"runtime_flags has {n_found} -K options; admit one"
        )
    assert seen is not None
    return k_flag_slots(seen)


def jvm_unsupported_runtime_flags(flags: tuple[str, ...]) -> list[str]:
    """Flags check-jvm cannot honour. ``-K`` maps to ``--stack-limit``."""
    bad: list[str] = []
    for flag in flags:
        if flag in ("+RTS", "-RTS") or _K_FLAG_RE.fullmatch(flag):
            continue
        bad.append(flag)
    return bad


# Every run the harness starts (oracle build, native run, each JVM build step,
# JVM run, tool probes) carries a wall timeout of at most this many seconds.
# A TEST.toml or adapter timeout_s above it is refused at validate and at
# run time, so no harness-started run can outlive `timeout 600`.
HARNESS_TIMEOUT_MAX_S = 600


def check_timeout_bound(case: Case) -> None:
    """Refuse a case whose ``timeout_s`` exceeds the harness run bound."""
    if case.timeout_s > HARNESS_TIMEOUT_MAX_S:
        raise ConformanceError(
            f"{case.case_id}: timeout_s={case.timeout_s} exceeds the harness "
            f"bound of {HARNESS_TIMEOUT_MAX_S} s: every run the harness "
            f"starts must stay within timeout 600"
        )


# RX-3: uncaught-exception stderr is compared as BYTES against the native
# oracle run, after canonicalising ONLY the argv[0]-derived `<prog>:` prefix.
#
# Program-name rule (harness-defined; both names are chosen by this harness):
# the native oracle binary is linked as `prog` (run_conformance.native_capture
# passes `-o prog`, so GHC's errorBelch prints `prog: ...`), while the JVM
# launcher reports the program-jar basename without `.jar` (Main.jarBase over
# the `program.jar` the driver writes), so it prints `program: ...`. The
# canonical form is the oracle's `prog:`: the JVM side is normalised toward
# the native oracle, never the reverse.
#
# The comparison is exact bytes after that one substitution. It is NOT a
# substring or "contains" check: extra, missing, or reordered bytes anywhere
# else — including a second `...:` line or trailing output — are a mismatch.
UNCAUGHT_PROG_PREFIX_RE = re.compile(rb"\A[^\x00:\n]*:")
UNCAUGHT_PROG_CANON = b"prog:"


def normalize_uncaught_stderr(data: bytes) -> bytes:
    """Canonicalise the leading `<prog>:` prefix of an uncaught-exception record.

    Only the first line's up-to-first-colon span is rewritten, and only when
    the record starts with one; anything else (empty input, no colon, a NUL or
    newline before the colon) passes through unchanged. Operates on bytes with
    no decoding, so the result is locale-independent.
    """
    return UNCAUGHT_PROG_PREFIX_RE.sub(UNCAUGHT_PROG_CANON, data, count=1)


def uncaught_stderr_equal(native_stderr: bytes, jvm_stderr: bytes) -> bool:
    """True when both stderr records are byte-equal after RX-3 normalisation."""
    return normalize_uncaught_stderr(native_stderr) == normalize_uncaught_stderr(jvm_stderr)


def parse_test_toml(case_dir: Path, feature: str) -> Case:
    toml_path = case_dir / "TEST.toml"
    if not toml_path.is_file():
        raise ConformanceError(f"missing TEST.toml in {case_dir}")
    data = load_toml(toml_path)
    label = f"{feature}/{case_dir.name}"
    source_rel = data.get("source_dir")
    source_dir = (ROOT / source_rel).resolve() if source_rel else case_dir
    expected_rel = data.get("expected_root")
    if expected_rel:
        expected_root = (ROOT / expected_rel).resolve()
    else:
        expected_root = case_dir / "expected"
    observes = data.get("observes")
    if observes is None:
        raise ConformanceError(f"{label}: TEST.toml must declare observes = [...]")
    if isinstance(observes, str):
        observes = [observes]
    levels = data.get("opt_levels", list(LEVELS_DEFAULT))
    args = str(data.get("args", read_args(source_dir)))
    mode = str(data.get("oracle_mode", "stdout"))
    if mode not in ("stdout", "status"):
        raise ConformanceError(f"{label}: oracle_mode must be stdout or status")
    expected_exit = data.get("expected_exit")
    jvm_entry = data.get("jvm_entry")
    if jvm_entry is not None:
        jvm_entry = str(jvm_entry).strip()
        if not jvm_entry or "." not in jvm_entry:
            raise ConformanceError(
                f"{label}: jvm_entry must be Module.name, got {jvm_entry!r}"
            )
    rts = parse_rts_field(data, label)
    runtime_flags = parse_runtime_flags(data, label)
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
        jvm_entry=jvm_entry,
        rts=rts,
        runtime_flags=runtime_flags,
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
            # Glob once per case; reuse for the emptiness check and the
            # pragma scan instead of walking the source dir twice.
            sources = case.hs_sources()
            if not sources:
                raise ConformanceError(f"{case.case_id}: no .hs sources in {case.source_dir}")
            if not case.observes:
                raise ConformanceError(f"{case.case_id}: observes must be non-empty")
            for kind in case.observes:
                if kind not in OBSERVATION_EVIDENCE:
                    raise ConformanceError(f"{case.case_id}: unknown observation {kind!r}")
            if case.rts not in RTS_ALLOWED:
                raise ConformanceError(
                    f"{case.case_id}: rts={case.rts!r} refused; only "
                    f"{sorted(RTS_ALLOWED)} admitted "
                    f"(OPERATOR-DECISION-RTS-FLAVOUR-2026-09-23)"
                )
            check_timeout_bound(case)
            validate_runtime_flags_content(case.runtime_flags, case.case_id)
            refuse_unobservable(case)
            if case.adapter is None and case.imported is None:
                if not ARGS_RE.fullmatch(case.args) or not INT64[0] <= int(case.args) <= INT64[1]:
                    errors.append(
                        f"{case.case_id}: ARGS {case.args!r} is not a signed 64-bit decimal integer"
                    )
                for src in sources:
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
