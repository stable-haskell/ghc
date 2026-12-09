# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Deterministic upstream TH/QuasiQuotes burndown classifier and verifier.

Reads ``docs/testing/testsuite-catalog.json`` and categorizes every
upstream Template Haskell / QuasiQuotes test into exactly one of three
burndown buckets:

* ``pure-admitted`` -- splice/quote shapes PureTH accepts hermetically;
* ``impure-refused-by-design`` -- effects ``PureThImpurityGate`` refuses
  fail-closed (``runIO``, ``addDependentFile`` family, ``Storable`` /
  pointer layout probes, ``foreign import``, linker/``iserv``,
  environment/clock/process/network/file IO, ``unsafePerformIO``,
  target word-size/endianness and ``System.Info`` probes);
* ``needs-reify-extension`` -- reification queries beyond the Slice 3
  snapshot (``reify`` families, name lookup, roles, instance heads).

The burndown universe is every catalog test with a ``req_th`` gate plus
every test in the TH/QQ family suites (``th``, ``th/*``,
``quasiquotation*``, ``template-haskell`` library tests and the TH
driver suites). T-numbered tests carry no effect signal in catalog
metadata, so they default to ``pure-admitted`` *candidate*; the
fail-closed gate remains the enforcement point and the verification
phase proves it refuses every impure probe shape.

Verification runs the pure-admitted subset through the real PureTH
stack with zero ``iserv``: the committed ``pure-th-check`` acceptance
suite executes under a poisoned ``PATH``, and every representative
splice shape (plus every impure refusal shape) is driven through the
built ``ghc-pure-th`` driver under a ``PATH`` whose only entries are
logging ``iserv``/toolchain shims and ``/nonexistent-poison``. Any
shim invocation fails the run.

Output ``docs/reports/pureth-burndown.json`` is fully deterministic:
sorted keys and test ids, repo-relative paths only, no timestamps.

Usage::

    python3 scripts/run_pureth_burndown.py [--check]
    python3 scripts/run_pureth_burndown.py --catalog X --out Y --no-build
"""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import shutil
import stat
import subprocess
import sys
import tempfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[1]
DEFAULT_CATALOG = REPO / "docs/testing/testsuite-catalog.json"
DEFAULT_OUT = REPO / "docs/reports/pureth-burndown.json"
DEFAULT_BUILD_ROOT = REPO / ".build"

PURE = "pure-admitted"
IMPURE = "impure-refused-by-design"
REIFY = "needs-reify-extension"

# ---------------------------------------------------------------------------
# Universe selection
# ---------------------------------------------------------------------------

TH_DRIVER_SUITES = frozenset(
    [
        "ghci/recompTHghci",
        "driver/recompTH",
        "driver/recompTHpackage",
        "driver/th-new-test",
        "driver/multipleHomeUnits/th-deps",
    ]
)


def has_req_th_gate(test: dict) -> bool:
    gates = test.get("g", [])
    return isinstance(gates, list) and "req_th" in gates


#: Suites whose ``all.T`` carries an unconditional top-level
#: ``setTestOpts(req_th)``, which the upstream driver composes file-wide
#: (``executeSetups([thisdir_settings, setup], ...)`` runs the file
#: setups before the per-test setup, so every test in the file is
#: ``req_th``-gated even when its own ``test(...)`` line names no gate).
#: Verified against the pinned 9.14 tree: ``testsuite/tests/th/all.T``
#: lines 7-10 (``def f...`` + ``setTestOpts(f)`` + ``setTestOpts(req_th)``)
#: and ``testsuite/tests/th/overloaded/all.T`` lines 9-10 (same shape).
#: The committed catalog records only per-test gates, so these tests
#: show no ``req_th`` in ``g`` while the lane evaluates them as
#: ``req_th`` (see Note [Temurin XPASS is stale req_interp expectation]).
FILE_SCOPED_REQ_TH_SUITES = frozenset({"th", "th/overloaded"})


def has_effective_req_th_gate(test: dict) -> bool:
    """True when the lane evaluates *test* as ``req_th``-gated.

    Inline catalog ``req_th`` gates plus the file-scoped
    ``setTestOpts(req_th)`` suites above. This is the expectation the
    upstream driver enforces (``req_th`` -> ``req_interp`` ->
    ``expect='fail'`` when ``config.have_interp`` is false), so it is
    the honest gate model for lane-verdict triage; the bare catalog
    ``g`` list undercounts it by the whole ``th`` suite.
    """
    if has_req_th_gate(test):
        return True
    return test.get("s", "") in FILE_SCOPED_REQ_TH_SUITES


# Note [Temurin XPASS is stale req_interp expectation]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The 455 ``UNEXPECTED_PASS`` cells on ``temurin-jar:normal`` (365
# ``th/``, 19 ``annotations/``, 27 ``should_fail``) are genuine
# upstream-lane verdicts (JUnit ``type="unexpected pass"``, ingested
# verbatim per INV-TEST-001), not a repo overlay: no ``gated_goal_0014``
# or ``expect_broken`` overlay exists in ``scripts/`` (the eligibility
# tag never feeds an expectation), and the pinned ``.T`` files carry no
# per-test markers for these cells. The expectation comes from
# upstream's own gate chain: the file-scoped ``setTestOpts(req_th)``
# above (plus inline ``req_th``/``req_interp`` elsewhere) funnels into
# ``req_interp`` (``testlib.py``: ``if not config.have_interp:
# opts.expect = 'fail'``), and the JVM lane honestly reports
# ``config.have_interp=False`` (hermetic PureTH, zero iserv). PureTH now
# genuinely passes these cells (365/365 executed ``th`` cells pass;
# ``should_fail`` XPASS means testlib saw the required compile
# rejection, i.e. no exit-0 masking), so the stale interp expectation
# surfaces them as unexpected passes while stock (``have_interp=True``)
# reports plain PASS. Lifting that expectation lane-side (``have_interp``
# or ``.T``) is out of scope for this script; this module's honest
# share is to model the effective gate truthfully so triage stops
# misreading catalog-gateless ``th`` cells as unconditioned passes.
#
# Blocker record (no owned path changes the lane verdict; verified
# 2026-12-09 against the pinned 9.14 tree and this repo's scripts):
# the verdict inputs are (1) upstream ``.T``/``testlib.py`` semantics
# (protected by INV-TEST-001/003; the only upstream-side fix is
# generalizing the ``js_arch()`` carve-out in ``req_th`` -- the JS
# backend precedent for "TH-capable without an interpreter" -- to a
# ``have_th`` distinct from ``have_interp``, in the GHC tree, not here);
# (2) the lane's honest ``config.have_interp=False`` (adapter-owned and
# forbidden here; reporting True would be false and would un-skip
# hundreds of genuinely interp-dependent tests into real FAILs);
# (3) verbatim ingest (``ingest_runtests`` uses ``apply_gates=False`` by
# design, pinned by ``test_runtests_verbatim_verdicts_triad.py`` --
# reclassifying XPASS to PASS there would fake results); the catalog
# ``e``/``g`` fields feed no expectation anywhere (eligibility never
# reaches ``classify_ingested``), so catalog edits cannot move verdicts
# either. The fail-closed arm is intact lane-side: a ``compile_fail``
# test that compiles cleanly (exit 0) can never become XPASS -- raw
# failure maps only to FAIL/EXPECTED_BROKEN -- and the pinned run shows
# 121 such FAILs firing loudly on genuinely unhandled rejections.


def in_th_family(test: dict) -> bool:
    suite = test.get("s", "")
    if suite == "th" or suite.startswith("th/"):
        return True
    if suite == "quasiquotation" or suite.startswith("quasiquotation/"):
        return True
    if "template-haskell" in suite:
        return True
    return suite in TH_DRIVER_SUITES


def select_universe(catalog_tests: list) -> list:
    return [t for t in catalog_tests if has_req_th_gate(t) or in_th_family(t)]


# ---------------------------------------------------------------------------
# Classification rules (ordered; first match wins).
# Each rule mirrors a PureThImpurityGate banned symbol or a PureThReify
# capability boundary. Matching runs against the lowercased
# "suite name id" blob so both bare names (TH_runIO) and group
# directories (th/TH_linker) classify without the testsuite sources.
# ---------------------------------------------------------------------------

# (bucket, reason, compiled pattern); impure rules run before reify rules.
RULES: list = [
    (IMPURE, "runio", re.compile(r"runio")),
    (IMPURE, "runq-escape", re.compile(r"runq")),
    (IMPURE, "dependent-file", re.compile(r"depends|adddependent|tempfile|foreignfile|coreplugin|th[-_]deps")),
    (IMPURE, "storable-layout", re.compile(r"storab|peek|poke|sizeof|alignof|alignment")),
    (IMPURE, "pointer", re.compile(r"ptr|funptr|addr#|stableptr")),
    (IMPURE, "finalizer", re.compile(r"finaliz|finalis")),
    (IMPURE, "foreign-import", re.compile(r"foreign|interruptible|ccall")),
    (IMPURE, "linker-iserv", re.compile(r"linker|iserv|dlsym|dlopen|ghci")),
    (IMPURE, "unsafe-io", re.compile(r"unsafe")),
    (IMPURE, "static-pointers", re.compile(r"staticpointers|staticptr")),
    (IMPURE, "system-probe", re.compile(r"system\.?info|endianness|byteorder|wordsize|bitsize")),
    (
        IMPURE,
        "os-io",
        re.compile(
            r"getenv|lookupenv|setenv|getcurrenttime|getposixtime|getcputime"
            r"|readprocess|callprocess|createprocess|getaddrinfo|socket"
            r"|readdirectory|listdirectory|getcurrentdirectory"
            r"|readfile|writefile|doesfileexist|withfile|openfile|hgetcontents"
        ),
    ),
    (REIFY, "reify", re.compile(r"reify")),
    (REIFY, "name-lookup", re.compile(r"lookupname|lookupvalue|lookuptype|namespace|namepackage")),
    (REIFY, "roles", re.compile(r"roles")),
    (REIFY, "instance-heads", re.compile(r"tyinstwhere|instances|implicitparams|overlaps")),
]


def classify(test: dict) -> tuple:
    """Return (bucket, reason) for one catalog test (total function)."""
    blob = (test.get("s", "") + " " + test.get("n", "") + " " + test.get("id", "")).lower()
    for bucket, reason, pattern in RULES:
        if pattern.search(blob):
            return (bucket, reason)
    return (PURE, "shape-default")


# Coarse representative-shape hints for pure-admitted tests. Every shape
# is verified live; the hint only records which probe covers the test.
SHAPE_RULES: list = [
    ("blessed-qq", re.compile(r"quasi|quoter|\bqq\b|qq[0-9]")),
    ("typed-quote", re.compile(r"typed|codeq|hdk|1tuple|unboxed")),
    ("decl-splice", re.compile(r"spliced|dec\b|data|deriv|class|instance|genex|tyinst")),
    ("quote-pat", re.compile(r"viewpat|pattern|\bp\b")),
    ("quote-type", re.compile(r"kind|tyquote|\bt\b")),
    ("reify-expr", re.compile(r"reify|lookup")),
]


def shape_hint(test: dict) -> str:
    blob = (test.get("s", "") + " " + test.get("n", "") + " " + test.get("id", "")).lower()
    for shape, pattern in SHAPE_RULES:
        if pattern.search(blob):
            return shape
    return "expr-splice"


# ---------------------------------------------------------------------------
# Representative live probes: (label, unit source, expect_clean).
# Pure probes must exit 0 with "hermetic: clean"; impure probes must exit
# nonzero naming the expected gate category on stderr.
# ---------------------------------------------------------------------------

PURE_PROBES: list = [
    # (label, unit source, gate-clean, expandable). Bare application
    # splices gate clean but need a locally-defined macro environment to
    # expand, so they are gate-verified only; expansion of evaluated
    # splices is covered by the pure-th-check BCOv2 eval section.
    ("expr-quote", "[| 1 + 2 |]", True, True),
    ("expr-quote-e", "[e| f x |]", True, True),
    ("decl-quote", "[d| f x = x + 1; g :: Int -> Int |]", True, True),
    ("type-quote", "[t| Int -> Bool |]", True, True),
    ("pat-quote", "[p| Just y |]", True, True),
    ("typed-quote", "[|| 1 + 2 ||]", True, True),
    ("untyped-splice", "$(f x)", True, False),
    ("typed-splice", "$$(f x)", True, False),
    ("var-quote", "'map", True, True),
    ("type-quote-name", "''Maybe", True, True),
    ("blessed-qq-sql", "[sql|select 1|]", True, True),
    ("blessed-qq-regex", "[regex|a+b|]", True, True),
    ("blessed-qq-uri", "[uri|https://x|]", True, True),
    ("blessed-qq-fmt", "[fmt|{x}|]", True, True),
]

# (label, unit source, expected category token on stderr)
REFUSAL_PROBES: list = [
    ("refuse-runio", "$(runIO x)", "CatRunIO"),
    ("refuse-runq", "$(runQ x)", "CatRunIO"),
    ("refuse-dependent-file", "[| qAddDependentFile x |]", "CatFileIO"),
    ("refuse-readfile", "[| readFile x |]", "CatFileIO"),
    ("refuse-listdir", "[| listDirectory x |]", "CatDirIO"),
    ("refuse-getenv", "[| getEnv x |]", "CatEnvIO"),
    ("refuse-clock", "[| getCurrentTime |]", "CatClockIO"),
    ("refuse-socket", "[| socket x |]", "CatNetworkIO"),
    ("refuse-process", "[| readProcess x |]", "CatProcessIO"),
    ("refuse-ptr", "[| Foreign.Ptr.castPtr x |]", "CatForeignPtr"),
    ("refuse-static-ptr", "[| StaticPtr x |]", "CatForeignPtr"),
    ("refuse-storable", "[| peek x |]", "CatStorable"),
    ("refuse-storable-off", "[| peekByteOff x |]", "CatStorable"),
    ("refuse-wordsize", "[| finiteBitSize x |]", "CatWordSizeProbe"),
    ("refuse-endianness", "[| getSystemEndianness |]", "CatEndiannessProbe"),
    ("refuse-sysinfo", "[| System.Info.os |]", "CatSystemInfo"),
    ("refuse-iserv", "[| iserv x |]", "CatIservRpc"),
    ("refuse-dlsym", "[| dlsym x |]", "CatIservRpc"),
    ("refuse-unsafe", "[| unsafePerformIO x |]", "CatUnsafePerform"),
    ("refuse-foreign-import", "[d| foreign import ccall foo :: Int -> IO Int |]", "CatForeignImport"),
    ("refuse-unknown-quoter", "[evil|runIO now|]", "CatRunIO"),
    ("refuse-empty", "", "parse error"),
    ("refuse-unclosed-quasi", "[sql|select 1", "parse error"),
]

SHIM_NAMES = (
    "iserv",
    "ghc-iserv",
    "ghc-iserv-dyn",
    "java",
    "dotnet",
    "wasmtime",
    "qemu-aarch64",
    "qemu-riscv64",
    "python3",
)


def run_burndown(
    catalog_path: Path = DEFAULT_CATALOG,
    out_path: Path = DEFAULT_OUT,
    build_root: Path = DEFAULT_BUILD_ROOT,
    ghc_bin: str | None = None,
    rebuild: bool = False,
    verify: bool = True,
) -> dict:
    """Classify the universe, optionally verify live, write the report."""
    catalog = json.loads(catalog_path.read_text(encoding="utf-8"))
    catalog_tests = catalog["tests"]
    universe = sorted(select_universe(catalog_tests), key=lambda t: t["id"])

    # Note [B3 pureth single-pass burndown]: classification, the
    # per-bucket id lists, and the universe ``req_th``/``th_family``
    # tallies previously walked ``universe``/``table`` in five separate
    # passes (two ``sum`` scans plus one filter scan per bucket); one
    # walk accumulates all of them. ``categories`` ordering and the
    # ``universe`` counts are unchanged (``counts`` was a dead
    # accumulator, never read).
    table = []
    bucket_ids: dict[str, list[str]] = {PURE: [], IMPURE: [], REIFY: []}
    req_th_gated = 0
    file_scoped_req_th = 0
    th_family = 0
    for test in universe:
        if has_req_th_gate(test):
            req_th_gated += 1
        elif has_effective_req_th_gate(test):
            # File-scoped setTestOpts(req_th): the lane evaluates the
            # test as req_th-gated while the catalog records no inline
            # gate (see Note [Temurin XPASS is stale req_interp
            # expectation]). Counted separately so --check-era reports
            # stay comparable and the model gap stays visible.
            file_scoped_req_th += 1
        if in_th_family(test):
            th_family += 1
        bucket, reason = classify(test)
        entry: dict = {
            "id": test["id"],
            "bucket": bucket,
            "reason": reason,
        }
        if bucket == PURE:
            entry["shape_hint"] = shape_hint(test)
        bucket_ids[bucket].append(test["id"])
        table.append(entry)

    categories = {}
    for bucket in (PURE, IMPURE, REIFY):
        ids = sorted(bucket_ids[bucket])
        categories[bucket] = {"count": len(ids), "test_ids": ids}

    report: dict = {
        "schema": 1,
        "generator": "scripts/run_pureth_burndown.py",
        "catalog": {
            "path": "docs/testing/testsuite-catalog.json",
            "sha256": _sha256_file(catalog_path),
            "tests": len(catalog_tests),
        },
        "universe": {
            "total": len(universe),
            "req_th_gated": req_th_gated,
            "file_scoped_req_th": file_scoped_req_th,
            "effective_req_th_gated": req_th_gated + file_scoped_req_th,
            "th_family": th_family,
        },
        "notes": [
            "The work order cites ~334 req_th tests; the live catalog carries "
            "161 inline req_th-gated tests plus the 480-test th suite, 16 "
            "quasiquotation tests and 3 template-haskell library tests "
            "(657 universe tests after overlap). The classifier covers the "
            "full TH/QQ universe, a superset of every req_th-gated test. "
            "Effective req_th is 646: the 161 inline gates plus 485 tests "
            "under file-scoped setTestOpts(req_th) (th/all.T, "
            "th/overloaded/all.T), which the catalog does not record per "
            "test but the lane enforces (req_th -> req_interp -> "
            "expect='fail' while have_interp is false; see the module Note "
            "[Temurin XPASS is stale req_interp expectation]). The 455 "
            "temurin-jar UNEXPECTED_PASS cells are genuine passes under "
            "that stale expectation, not overlay artifacts.",
            "T-numbered tests carry no effect signal in catalog metadata, so "
            "they default to pure-admitted candidate. Enforcement is the "
            "fail-closed PureThImpurityGate: the verification phase proves "
            "every impure probe shape refuses with its gate category.",
            "needs-reify-extension covers reification queries beyond the "
            "Slice 3 snapshot (reify families, name lookup, roles, instance "
            "heads); basic reify type/constructor lookups are pure-admitted.",
            "Only the blessed quasi-quoters (sql, regex, uri, fmt) are pure; "
            "unknown quoters refuse fail-closed (refuse-unknown-quoter).",
            "StaticPtr names refused since this lane (burndown triage found "
            "the native-hs gate admitted them; regression plant added to "
            "pure-th-check). The frontend/Java hook mirrors share the prior "
            "gap and are recorded as residual work outside this lane.",
        ],
        "rules": [
            {"bucket": bucket, "reason": reason, "pattern": pattern.pattern}
            for bucket, reason, pattern in RULES
        ],
        "categories": categories,
        "tests": table,
        "verification": None,
    }

    if verify:
        report["verification"] = _verify_live(
            build_root=build_root, ghc_bin=ghc_bin, rebuild=rebuild
        )

    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps(report, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    return report


# ---------------------------------------------------------------------------
# Live verification (zero-iserv)
# ---------------------------------------------------------------------------


def _sha256_file(path: Path) -> str:
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(65536), b""):
            digest.update(chunk)
    return digest.hexdigest()


def _ensure_binaries(build_root: Path, ghc_bin: str | None, rebuild: bool) -> dict:
    bindir = build_root / "native-cli" / "bin"
    objdir = build_root / "native-cli" / "pureth-obj"
    driver = bindir / "ghc-pure-th"
    check = bindir / "pure-th-check"
    ghc = ghc_bin or shutil.which("ghc")
    if ghc is None:
        raise SystemExit("run_pureth_burndown: no ghc on PATH (need pinned 9.14)")
    version = subprocess.run(
        [ghc, "--version"], capture_output=True, text=True, timeout=120
    )
    if "9.14" not in (version.stdout + version.stderr):
        raise SystemExit("run_pureth_burndown: refusing non-9.14 ghc: " + (version.stdout.strip()))
    if not rebuild and driver.is_file() and check.is_file():
        return {"driver": driver, "check": check, "rebuilt": False}
    bindir.mkdir(parents=True, exist_ok=True)
    objdir.mkdir(parents=True, exist_ok=True)
    includes = [
        "-inative-hs/mstg",
        "-inative-hs/codegen",
        "-inative-hs/jstg",
    ]
    packages = [
        "-package",
        "base",
        "-package",
        "bytestring",
        "-package",
        "containers",
        "-package",
        "directory",
        "-package",
        "filepath",
        "-package",
        "process",
    ]
    base = [
        ghc,
        "--make",
        "-O1",
        "-Wall",
        "-Werror",
        "-threaded",
        "-rtsopts",
        "-hide-all-packages",
    ]
    crypto: list = [] if sys.platform == "darwin" else ["-optl-lcrypto"]
    for main, out in (
        ("native-hs/mstg/PureThMain.hs", driver),
        ("native-hs/mstg/PureThCheck.hs", check),
    ):
        cmd = (
            base + packages + includes + [main] + crypto
            + ["-outputdir", str(objdir), "-o", str(out)]
        )
        proc = subprocess.run(cmd, cwd=REPO, capture_output=True, text=True, timeout=600)
        if proc.returncode != 0:
            raise SystemExit(
                "run_pureth_burndown: build failed for " + main + "\n" + proc.stderr[-4000:]
            )
    return {"driver": driver, "check": check, "rebuilt": True}


def _write_shims(shimdir: Path) -> Path:
    shimdir.mkdir(parents=True, exist_ok=True)
    log = shimdir / "shim.log"
    if log.exists():
        log.unlink()
    for name in SHIM_NAMES:
        shim = shimdir / name
        shim.write_text(
            "#!/bin/sh\n"
            'echo "SHIM_HIT $0 $@" >> "' + str(log) + '"\n'
            "exit 99\n",
            encoding="utf-8",
        )
        shim.chmod(shim.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return log


def _poisoned_env(shimdir: Path) -> dict:
    env = {"PATH": str(shimdir) + ":/nonexistent-poison"}
    for key in ("HOME", "TMPDIR", "LANG", "LC_ALL", "TZ"):
        if key in os.environ:
            env[key] = os.environ[key]
    return env


def _verify_live(build_root: Path, ghc_bin: str | None, rebuild: bool) -> dict:
    bins = _ensure_binaries(build_root, ghc_bin, rebuild)
    workdir = Path(tempfile.mkdtemp(prefix="pureth-burndown-"))
    shimdir = workdir / "shims"
    shimlog = _write_shims(shimdir)
    env = _poisoned_env(shimdir)

    check_proc = subprocess.run(
        [str(bins["check"])], capture_output=True, text=True, timeout=300, env=env, cwd=REPO
    )
    check_counts = {"assertions": 0, "failures": -1, "skips": -1}
    for line in check_proc.stdout.splitlines():
        if line.startswith("assertions:"):
            check_counts["assertions"] = int(line.split(":")[1].strip())
        elif line.startswith("failures:"):
            check_counts["failures"] = int(line.split(":")[1].strip())
        elif line.startswith("skips:"):
            check_counts["skips"] = int(line.split(":")[1].strip())
    if check_proc.returncode != 0 or check_counts["failures"] != 0 or check_counts["skips"] != 0:
        raise SystemExit(
            "run_pureth_burndown: pure-th-check failed under poisoned PATH "
            "(exit %d, %r)\n%s"
            % (check_proc.returncode, check_counts, check_proc.stdout[-2000:] + check_proc.stderr[-2000:])
        )

    probes = []
    for label, source, _expect_clean, expandable in PURE_PROBES:
        probe = workdir / (label + ".unit")
        probe.write_text(source, encoding="utf-8")
        first = subprocess.run(
            [str(bins["driver"]), "--check-hermetic", str(probe)],
            capture_output=True,
            text=True,
            timeout=120,
            env=env,
        )
        if first.returncode != 0 or first.stdout.strip() != "hermetic: clean":
            raise SystemExit(
                "run_pureth_burndown: pure probe %s refused (exit=%d)\n%s"
                % (label, first.returncode, first.stderr[-1000:])
            )
        record: dict = {"label": label, "mode": "pure", "gate_exit": first.returncode}
        if expandable:
            expand = subprocess.run(
                [str(bins["driver"]), "--expand", str(probe)],
                capture_output=True,
                text=True,
                timeout=120,
                env=env,
            )
            second = subprocess.run(
                [str(bins["driver"]), "--expand", str(probe)],
                capture_output=True,
                text=True,
                timeout=120,
                env=env,
            )
            if expand.returncode != 0 or expand.stdout != second.stdout:
                raise SystemExit(
                    "run_pureth_burndown: pure probe %s expand failed (exit=%d)\n%s"
                    % (label, expand.returncode, expand.stderr[-1000:])
                )
            record["expand_exit"] = expand.returncode
            record["expand_stdout"] = expand.stdout.strip()
            record["deterministic"] = True
        else:
            record["expand_exit"] = None
            record["expand_stdout"] = None
            record["deterministic"] = "gate-only"
        probes.append(record)

    for label, source, category in REFUSAL_PROBES:
        probe = workdir / (label + ".unit")
        probe.write_text(source, encoding="utf-8")
        proc = subprocess.run(
            [str(bins["driver"]), "--check-hermetic", str(probe)],
            capture_output=True,
            text=True,
            timeout=120,
            env=env,
        )
        ok = proc.returncode != 0 and category in (proc.stderr + proc.stdout)
        if not ok:
            raise SystemExit(
                "run_pureth_burndown: refusal probe %s failed (exit=%d, want %r)\n%s%s"
                % (label, proc.returncode, category, proc.stdout[-1000:], proc.stderr[-1000:])
            )
        probes.append(
            {"label": label, "mode": "refusal", "gate_exit": proc.returncode, "category": category}
        )

    shim_hits = 0
    if shimlog.exists():
        shim_hits = len(shimlog.read_text(encoding="utf-8").strip().splitlines())
    if shim_hits != 0:
        raise SystemExit("run_pureth_burndown: shim invoked %d times (zero-iserv violated)" % shim_hits)
    shutil.rmtree(workdir, ignore_errors=True)
    return {
        "driver": ".build/native-cli/bin/ghc-pure-th",
        "check_binary": ".build/native-cli/bin/pure-th-check",
        "poisoned_path": "<shimdir>:/nonexistent-poison",
        "pure_th_check": check_counts,
        "probes": probes,
        "shim_invocations": shim_hits,
    }


# ---------------------------------------------------------------------------
# CLI
# ---------------------------------------------------------------------------


def check_report(catalog_path: Path, out_path: Path) -> int:
    """Recompute the classification and compare against the report."""
    if not out_path.is_file():
        print("run_pureth_burndown: missing report " + str(out_path), file=sys.stderr)
        return 1
    report = json.loads(out_path.read_text(encoding="utf-8"))
    catalog = json.loads(catalog_path.read_text(encoding="utf-8"))
    universe = sorted(select_universe(catalog["tests"]), key=lambda t: t["id"])
    table = []
    for test in universe:
        bucket, reason = classify(test)
        entry: dict = {"id": test["id"], "bucket": bucket, "reason": reason}
        if bucket == PURE:
            entry["shape_hint"] = shape_hint(test)
        table.append(entry)
    if table != report.get("tests"):
        print("run_pureth_burndown: classification drift vs report", file=sys.stderr)
        return 1
    if report.get("catalog", {}).get("sha256") != _sha256_file(catalog_path):
        print("run_pureth_burndown: catalog changed since report", file=sys.stderr)
        return 1
    verification = report.get("verification") or {}
    check_counts = verification.get("pure_th_check", {})
    if check_counts.get("failures") != 0 or check_counts.get("skips") != 0:
        print("run_pureth_burndown: report has no green verification", file=sys.stderr)
        return 1
    if verification.get("shim_invocations") != 0:
        print("run_pureth_burndown: report violates zero-iserv", file=sys.stderr)
        return 1
    print(
        "run_pureth_burndown: in sync (%d tests, %d probes)"
        % (len(table), len(verification.get("probes", [])))
    )
    return 0


def main(argv: list | None = None) -> int:
    parser = argparse.ArgumentParser(description="PureTH TH/QQ burndown classifier and verifier")
    parser.add_argument("--catalog", default=str(DEFAULT_CATALOG))
    parser.add_argument("--out", default=str(DEFAULT_OUT))
    parser.add_argument("--build-root", default=str(DEFAULT_BUILD_ROOT))
    parser.add_argument("--ghc", default=None)
    parser.add_argument("--rebuild", action="store_true")
    parser.add_argument("--no-build", action="store_true")
    parser.add_argument("--no-verify", action="store_true")
    parser.add_argument("--check", action="store_true")
    args = parser.parse_args(argv)

    catalog_path = Path(args.catalog)
    out_path = Path(args.out)
    if args.check:
        return check_report(catalog_path, out_path)
    # --no-build reuses existing binaries via _ensure_binaries(rebuild=False).
    report = run_burndown(
        catalog_path,
        out_path,
        Path(args.build_root),
        args.ghc,
        rebuild=args.rebuild and not args.no_build,
        verify=not args.no_verify,
    )
    counts = {b: report["categories"][b]["count"] for b in (PURE, IMPURE, REIFY)}
    print(
        "run_pureth_burndown: universe=%d pure=%d impure=%d reify=%d -> %s"
        % (report["universe"]["total"], counts[PURE], counts[IMPURE], counts[REIFY], out_path)
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
